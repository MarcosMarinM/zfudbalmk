"""Phase 5 tests: CI workflows, firebase.json, fingerprint determinism, DB cache guards, and pure RDS import."""

from __future__ import annotations

import json
import re
from pathlib import Path

import pytest

from zfudbalmk.cli import main as cli_main
from zfudbalmk.clock import Clock
from zfudbalmk.db import (
    Database,
    canonical_payload_hash,
    check_cached_db,
    compute_schedule_signature,
    create_db_snapshot,
    migrate_from_rds_python,
    restore_db_snapshot,
)
from zfudbalmk.site import compute_site_fingerprint, inject_cdn_search_url

REPO_ROOT = Path(__file__).resolve().parents[2]
WORKFLOWS_DIR = REPO_ROOT / ".github" / "workflows"
PROD_WF = WORKFLOWS_DIR / "scrape_and_deploy.yml"
SHADOW_WF = WORKFLOWS_DIR / "shadow_preview.yml"
LEGACY_FULL_WF = WORKFLOWS_DIR / "update_and_deploy.yml"
LEGACY_INC_WF = WORKFLOWS_DIR / "incremental_build_and_deploy.yml"
FIREBASE_JSON = REPO_ROOT / "firebase.json"
DB_PATH = REPO_ROOT / "data" / "zfudbalmk.sqlite"
ACTAS_RDS = REPO_ROOT / "actas_cache.rds"
TRACKING_RDS = REPO_ROOT / "tracking.rds"


def test_clock_live_and_system_construct() -> None:
    c1 = Clock.system()
    c2 = Clock.live()
    assert c1.now_skopje.tzinfo is not None
    assert c2.now_skopje.tzinfo is not None
    assert c1.current_season() == c2.current_season()


def test_firebase_json_headers_and_redirects() -> None:
    cfg = json.loads(FIREBASE_JSON.read_text(encoding="utf-8"))
    hosting = cfg["hosting"]
    assert hosting["site"] == "zfudbalmk"
    assert hosting["public"] == "docs"
    assert len(hosting["redirects"]) == 7
    for redir in hosting["redirects"]:
        assert redir["type"] == 301
        assert redir["source"].startswith("/timovi/")
        assert redir["destination"].startswith("/timovi/")

    headers_by_src = {h["source"]: h["headers"] for h in hosting["headers"]}
    assert "/assets/style.css" in headers_by_src
    assert "/assets/script.js" in headers_by_src
    assert "/assets/build-meta.js" in headers_by_src
    assert "/favicon.png" in headers_by_src
    assert "/assets/logos/**" in headers_by_src

    bm_cc = {x["key"]: x["value"] for x in headers_by_src["/assets/build-meta.js"]}["Cache-Control"]
    assert "max-age=300" in bm_cc


def test_workflow_files_exist_and_legacy_preserved() -> None:
    assert PROD_WF.is_file()
    assert SHADOW_WF.is_file()
    # Legacy R workflows MUST remain intact during Phase 5 (4-week post-cutover safety window)
    assert LEGACY_FULL_WF.is_file()
    assert LEGACY_INC_WF.is_file()


def test_production_workflow_invariants() -> None:
    text = PROD_WF.read_text(encoding="utf-8")

    # Basic YAML sanity: no tabs, balanced quotes on single-line expressions, no secrets in `if:`
    assert "\t" not in text
    for line_no, line in enumerate(text.splitlines(), start=1):
        if re.match(r"^\s*if:\s*", line):
            assert "secrets." not in line, f"Line {line_no}: GitHub Actions forbids secrets.* inside if:"
            # On push/schedule, unset inputs coerce to false in GitHub Actions expressions
            assert "!= false" not in line, f"Line {line_no}: avoid '!= false' on inputs (fails on push)"

    # Triggers: weekend 10-min cron, weekday cron, off-season cron, main push with paths, workflow_dispatch
    assert "*/10 10-19 * 2-5,8-11 0,5,6" in text
    assert "9 6,15,21 * 2-5,8-11 1-4" in text
    assert "9 9,21 * 1,6,7,12 *" in text
    assert "workflow_dispatch:" in text
    assert "overrides/**" in text

    # Concurrency & safety
    assert "group: zfudbalmk-build-and-deploy" in text
    assert "cancel-in-progress: false" in text
    assert "timeout-minutes: 15" in text

    # Pipeline ordering: validate BEFORE build, build BEFORE deploy, docs/assets/search_data.json for CDN
    idx_validate = text.index("zfudbalmk validate")
    idx_build = text.index("zfudbalmk build")
    idx_deploy = text.index("FirebaseExtended/action-hosting-deploy@v0")
    assert idx_validate < idx_build < idx_deploy
    assert "docs/assets/search_data.json" in text
    assert "cp search_data.json " not in text
    assert "zfudbalmk inject-cdn" in text
    assert "projectId: zfudbalmk-mmm" in text

    # Atomic DB snapshot rotation (.prev + .next + meta.json) and monotonic generation guard
    assert "db-cache.prev.tar.gz" in text
    assert "db-cache.next.tar.gz" in text
    assert "db-cache.meta.json" in text
    assert "zfudbalmk db-check-cache" in text
    assert "zfudbalmk db-restore" in text


def test_shadow_preview_workflow_isolation_invariants() -> None:
    text = SHADOW_WF.read_text(encoding="utf-8")

    assert "\t" not in text
    for line_no, line in enumerate(text.splitlines(), start=1):
        if re.match(r"^\s*if:\s*", line):
            assert "secrets." not in line, f"Line {line_no}: GitHub Actions forbids secrets.* inside if:"
            # On push/schedule, unset inputs coerce to false in GitHub Actions expressions
            assert "!= false" not in line, f"Line {line_no}: avoid '!= false' on inputs (fails on push)"

    # Must run on refactor/python-sqlite + workflow_dispatch only (no schedule on branch)
    assert "refactor/python-sqlite" in text
    assert "workflow_dispatch:" in text
    assert "schedule:" not in text

    # Strict production isolation:
    # 1. Never uploads or deletes anything in actas-cache (read-only downloads only!)
    assert "gh release upload actas-cache" not in text
    assert "gh release create actas-cache" not in text
    assert "gh release delete-asset actas-cache" not in text
    # 2. Never pushes to data-cdn
    assert "data-cdn" not in text
    assert "git push" not in text
    # 3. Never deploys to live channel (explicitly guards against channel_id == live and uses expires: 7d)
    assert 'if [ "$PREVIEW_CHANNEL" = "live" ]' in text
    assert "channelId: live" not in text
    assert "expires: 7d" in text
    assert "projectId: zfudbalmk-mmm" in text
    # 4. Uses pure-Python RDS import (no R install, no FFM scrape) & separate db-cache-shadow release
    assert "zfudbalmk migrate" in text
    assert "--from-rds-py" in text
    assert "zfudbalmk scrape" not in text
    assert "db-cache-shadow" in text
    assert "zfudbalmk parity" in text


def test_site_fingerprint_determinism_and_cdn_injection(tmp_path: Path) -> None:
    docs = tmp_path / "docs"
    (docs / "assets").mkdir(parents=True)
    (docs / "index.html").write_text("<html><body>hello</body></html>", encoding="utf-8")
    (docs / "assets" / "search_data.json").write_text('{"v":2,"items":[]}\n', encoding="utf-8")
    (docs / "assets" / "script.js").write_text(
        'const cdnUrl = "__CDN_SEARCH_DATA_URL__";\n', encoding="utf-8"
    )
    (docs / "assets" / "build-meta.js").write_text(
        'var i="2026-12-28T12:00:00+01:00";\n', encoding="utf-8"
    )

    fp1 = compute_site_fingerprint(docs)
    assert fp1.file_count == 3  # excludes assets/build-meta.js
    assert fp1.search_data_sha256 is not None

    # Updating build-meta.js MUST NOT change site_fingerprint (Decision D1)
    (docs / "assets" / "build-meta.js").write_text(
        'var i="2026-12-28T12:10:00+01:00";\n', encoding="utf-8"
    )
    fp2 = compute_site_fingerprint(docs)
    assert fp2.site_fingerprint == fp1.site_fingerprint
    assert fp2.search_data_sha256 == fp1.search_data_sha256

    # Changing any HTML file MUST change site_fingerprint
    (docs / "index.html").write_text("<html><body>updated</body></html>", encoding="utf-8")
    fp3 = compute_site_fingerprint(docs)
    assert fp3.site_fingerprint != fp1.site_fingerprint
    assert fp3.search_data_sha256 == fp1.search_data_sha256

    # Safe CDN URL injection
    url = "https://cdn.jsdelivr.net/gh/MarcosMarinM/zfudbalmk@deadbeef/search_data.json"
    assert inject_cdn_search_url(docs / "assets" / "script.js", url) is True
    assert url in (docs / "assets" / "script.js").read_text(encoding="utf-8")
    # Second call finds no placeholder -> returns False
    assert inject_cdn_search_url(docs / "assets" / "script.js", url) is False


def test_db_check_cache_and_cli_meta_commands(tmp_path: Path) -> None:
    db_file = tmp_path / "test.sqlite"
    with Database(db_file) as db:
        db.init_schema()
        with db.conn:
            db.set_meta("db_generation", "5")
            db.set_meta("last_site_fingerprint", "fp-aaa")
            db.set_meta("last_search_data_sha256", "sh-111")
            db.set_meta("last_cdn_hash", "cdn-001")

    snap = tmp_path / "db-cache.tar.gz"
    meta_p = tmp_path / "db-cache.meta.json"
    meta = create_db_snapshot(db_file, snap, meta_out=meta_p, run_id="run-42")
    assert meta["generation"] == 5
    assert meta["site_fingerprint"] == "fp-aaa"
    assert meta["search_data_sha256"] == "sh-111"
    assert meta["cdn_hash"] == "cdn-001"

    # Case 1: Missing local DB -> needs release download
    c_miss = check_cached_db(tmp_path / "missing.sqlite", release_meta_path=meta_p)
    assert c_miss["needs_release_download"] is True
    assert c_miss["min_generation"] == 5
    assert c_miss["last_site_fingerprint"] == "fp-aaa"

    # Case 2: Corrupted local DB -> needs release download
    corrupt = tmp_path / "corrupt.sqlite"
    corrupt.write_bytes(b"not a sqlite file")
    c_bad = check_cached_db(corrupt, release_meta_path=meta_p)
    assert c_bad["db_valid"] is False
    assert c_bad["needs_release_download"] is True

    # Case 3: Fresh local DB matching release -> no download needed
    c_ok = check_cached_db(db_file, release_meta_path=meta_p)
    assert c_ok["db_valid"] is True
    assert c_ok["needs_release_download"] is False
    assert c_ok["local_generation"] == 5

    # Case 4: Release newer than local cache -> must download release
    meta_newer = tmp_path / "newer.meta.json"
    meta_newer.write_text(
        json.dumps({**meta, "generation": 6, "site_fingerprint": "fp-bbb"}),
        encoding="utf-8",
    )
    c_stale = check_cached_db(db_file, release_meta_path=meta_newer)
    assert c_stale["needs_release_download"] is True
    assert c_stale["last_site_fingerprint"] == "fp-bbb"

    # CLI db-meta --set + --bump-generation + db-check-cache --github-output
    rc = cli_main(
        [
            "db-meta",
            "--db",
            str(db_file),
            "--set",
            "last_site_fingerprint=fp-ccc",
            "--bump-generation",
        ]
    )
    assert rc == 0
    with Database(db_file, read_only=True) as db:
        assert db.get_meta("db_generation") == "6"
        assert db.get_meta("last_site_fingerprint") == "fp-ccc"

    gh_out = tmp_path / "gh_output.txt"
    rc2 = cli_main(
        [
            "db-check-cache",
            "--db",
            str(db_file),
            "--release-meta",
            str(meta_p),
            "--github-output",
            str(gh_out),
        ]
    )
    assert rc2 == 0
    gh_lines = dict(
        line.split("=", 1) for line in gh_out.read_text(encoding="utf-8").splitlines() if "=" in line
    )
    assert gh_lines["needs_release_download"] == "false"
    assert gh_lines["local_generation"] == "6"
    assert gh_lines["last_site_fingerprint"] == "fp-ccc"

    # Restore verification
    restored = tmp_path / "restored.sqlite"
    r = restore_db_snapshot(snap, restored, expected_sha256=meta["sha256"], min_generation=5)
    assert r["generation"] == 5


@pytest.mark.slow
@pytest.mark.skipif(
    not (DB_PATH.exists() and ACTAS_RDS.exists() and TRACKING_RDS.exists()),
    reason="RDS or reference SQLite missing",
)
def test_pure_python_rds_migration_exact_parity(tmp_path: Path) -> None:
    """Pure-Python `rdata` migrator must produce 100% identical data to the R-exported SQLite DB."""
    py_db = tmp_path / "from_rds_py.sqlite"
    res = migrate_from_rds_python(ACTAS_RDS, TRACKING_RDS, py_db)
    assert res["imported_matches"] == 3947
    assert res["imported_tracking"] == 4198

    with Database(DB_PATH, read_only=True) as ref_db, Database(py_db, read_only=True) as new_db:
        assert new_db.counts() == ref_db.counts()
        ref_matches = list(ref_db.iter_matches(order_by_cache_ord=True))
        new_matches = list(new_db.iter_matches(order_by_cache_ord=True))
        assert len(new_matches) == len(ref_matches) == 3947
        for rm, nm in zip(ref_matches, new_matches, strict=True):
            assert nm == rm, f"Mismatch on match {rm['id_partido']}"
            assert canonical_payload_hash(nm) == canonical_payload_hash(rm)
            assert compute_schedule_signature(nm) == compute_schedule_signature(rm)

        ref_tr = list(ref_db.iter_tracking())
        new_tr = list(new_db.iter_tracking())
        assert len(new_tr) == len(ref_tr) == 4198
        for rt, nt in zip(ref_tr, new_tr, strict=True):
            for col in (
                "id_partido",
                "estado",
                "intentos_izvestaj",
                "tiene_datos_completos",
                "competicion_nombre",
                "competicion_temporada",
                "fecha_str",
                "hora_str",
                "estadio",
                "jornada",
            ):
                assert nt[col] == rt[col], f"Tracking {rt['id_partido']}.{col} mismatch"
            # Compare timestamps to sub-millisecond precision
            from datetime import UTC, datetime

            for ts_col in ("fecha_partido", "ultima_consulta"):
                if rt[ts_col] is None:
                    assert nt[ts_col] is None
                else:
                    assert nt[ts_col] is not None
                    t1 = datetime.fromisoformat(rt[ts_col]).astimezone(UTC).timestamp()
                    t2 = datetime.fromisoformat(nt[ts_col]).astimezone(UTC).timestamp()
                    assert abs(t1 - t2) < 1e-4
