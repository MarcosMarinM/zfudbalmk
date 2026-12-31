"""CI workflow, firebase.json, fingerprint determinism, and DB cache guard tests."""

from __future__ import annotations

import json
import re
from pathlib import Path

from zfudbalmk.cli import main as cli_main
from zfudbalmk.clock import Clock
from zfudbalmk.db import (
    Database,
    check_cached_db,
    create_db_snapshot,
    restore_db_snapshot,
)
from zfudbalmk.site import compute_site_fingerprint, inject_cdn_search_url

REPO_ROOT = Path(__file__).resolve().parents[2]
WORKFLOWS_DIR = REPO_ROOT / ".github" / "workflows"
PROD_WF = WORKFLOWS_DIR / "scrape_and_deploy.yml"
LEGACY_FULL_WF = WORKFLOWS_DIR / "update_and_deploy.yml"
LEGACY_INC_WF = WORKFLOWS_DIR / "incremental_build_and_deploy.yml"
FIREBASE_JSON = REPO_ROOT / "firebase.json"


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
    club_redirects = [r for r in hosting["redirects"] if r["source"].startswith("/timovi/")]
    assert len(club_redirects) >= 8
    for redir in club_redirects:
        assert redir["type"] == 301
        assert redir["destination"].startswith("/timovi/")
    assert any(
        r["source"] == "/timovi/kul-zdravje.html"
        and r["destination"] == "/timovi/cool-zdravje.html"
        and r["type"] == 301
        for r in club_redirects
    )
    assert any(
        r["source"] == "/stadioni/igraliste_pavel_satev_bitola.html"
        and r["destination"] == "/stadioni/igraliste_pavel_satev_vo_kjumurno_bitola.html"
        and r["type"] == 301
        for r in hosting["redirects"]
    )

    player_redirects = [r for r in hosting["redirects"] if r["source"].startswith("/igracki/")]
    assert any(
        r["source"] == "/igracki/aleyna_yldz.html"
        and r["destination"] == "/igracki/aleyna_yildiz.html"
        and r["type"] == 301
        for r in player_redirects
    )

    admin_redirects = [r for r in hosting["redirects"] if r["source"].startswith("/admin")]
    assert len(admin_redirects) == 1
    assert admin_redirects[0]["destination"] == "https://zfudbalmk-admin.web.app/"
    assert admin_redirects[0]["type"] == 302

    headers_by_src = {h["source"]: h["headers"] for h in hosting["headers"]}
    assert "**" in headers_by_src
    assert "**/*.html" in headers_by_src
    assert "/assets/style.css" in headers_by_src
    assert "/assets/script.js" in headers_by_src
    assert "/assets/snapshots.js" in headers_by_src
    assert "/assets/build-meta.js" in headers_by_src
    assert "/assets/cal/**" in headers_by_src
    assert "/favicon.png" in headers_by_src

    sec_hdrs = {x["key"]: x["value"] for x in headers_by_src["**"]}
    assert sec_hdrs["X-Content-Type-Options"] == "nosniff"
    assert "Referrer-Policy" in sec_hdrs

    bm_cc = {x["key"]: x["value"] for x in headers_by_src["/assets/build-meta.js"]}["Cache-Control"]
    assert "max-age=300" in bm_cc


def test_production_workflow_active_and_legacy_r_removed() -> None:
    assert PROD_WF.is_file()
    assert not LEGACY_FULL_WF.exists()
    assert not LEGACY_INC_WF.exists()
    assert not (REPO_ROOT / "scrape.R").exists()
    assert not (REPO_ROOT / "buildhtml.R").exists()
    assert not (REPO_ROOT / "R").exists()


def test_production_workflow_invariants() -> None:
    text = PROD_WF.read_text(encoding="utf-8")

    assert "\t" not in text
    for line_no, line in enumerate(text.splitlines(), start=1):
        if re.match(r"^\s*if:\s*", line):
            assert "secrets." not in line, f"Line {line_no}: GitHub Actions forbids secrets.* inside if:"
            assert "!= false" not in line, f"Line {line_no}: avoid '!= false' on inputs (fails on push)"

    assert "*/10 10-19 * 2-5,8-11 0,5,6" in text
    assert "9 6,15,21 * 2-5,8-11 1-4" in text
    assert "9 9,21 * 1,6,7,12 *" in text
    assert "workflow_dispatch:" in text
    assert "overrides/**" in text

    assert "group: zfudbalmk-build-and-deploy" in text
    assert "cancel-in-progress: false" in text
    assert "timeout-minutes: 15" in text

    idx_validate = text.index("zfudbalmk validate")
    idx_build = text.index("zfudbalmk build")
    idx_deploy = text.index("FirebaseExtended/action-hosting-deploy@v0")
    assert idx_validate < idx_build < idx_deploy
    assert "docs/assets/search_data.json" in text
    assert "cp search_data.json " not in text
    assert "zfudbalmk inject-cdn" in text
    assert "projectId: zfudbalmk-mmm" in text
    assert "--no-admin" in text
    assert "zfudbalmk build-admin" in text
    assert "firebase.admin.json" in text
    assert "zfudbalmk-admin" in text

    assert "db-cache.prev.tar.gz" in text
    assert "db-cache.next.tar.gz" in text
    assert "db-cache.meta.json" in text
    assert "zfudbalmk db-check-cache" in text
    assert "zfudbalmk db-restore" in text
    assert "--summary-out" in text
    assert "should_save_cache" in text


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
    assert fp1.file_count == 3
    assert fp1.search_data_sha256 is not None

    (docs / "assets" / "build-meta.js").write_text(
        'var i="2026-12-28T12:10:00+01:00";\n', encoding="utf-8"
    )
    fp2 = compute_site_fingerprint(docs)
    assert fp2.site_fingerprint == fp1.site_fingerprint
    assert fp2.search_data_sha256 == fp1.search_data_sha256

    (docs / "index.html").write_text("<html><body>updated</body></html>", encoding="utf-8")
    fp3 = compute_site_fingerprint(docs)
    assert fp3.site_fingerprint != fp1.site_fingerprint
    assert fp3.search_data_sha256 == fp1.search_data_sha256

    url = "https://cdn.jsdelivr.net/gh/MarcosMarinM/zfudbalmk@deadbeef/search_data.json"
    assert inject_cdn_search_url(docs / "assets" / "script.js", url) is True
    assert url in (docs / "assets" / "script.js").read_text(encoding="utf-8")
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

    c_miss = check_cached_db(tmp_path / "missing.sqlite", release_meta_path=meta_p)
    assert c_miss["needs_release_download"] is True
    assert c_miss["min_generation"] == 5
    assert c_miss["last_site_fingerprint"] == "fp-aaa"

    corrupt = tmp_path / "corrupt.sqlite"
    corrupt.write_bytes(b"not a sqlite file")
    c_bad = check_cached_db(corrupt, release_meta_path=meta_p)
    assert c_bad["db_valid"] is False
    assert c_bad["needs_release_download"] is True

    c_ok = check_cached_db(db_file, release_meta_path=meta_p)
    assert c_ok["db_valid"] is True
    assert c_ok["needs_release_download"] is False
    assert c_ok["local_generation"] == 5

    meta_newer = tmp_path / "newer.meta.json"
    meta_newer.write_text(
        json.dumps({**meta, "generation": 6, "site_fingerprint": "fp-bbb"}),
        encoding="utf-8",
    )
    c_stale = check_cached_db(db_file, release_meta_path=meta_newer)
    assert c_stale["needs_release_download"] is True
    assert c_stale["last_site_fingerprint"] == "fp-bbb"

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

    restored = tmp_path / "restored.sqlite"
    r = restore_db_snapshot(snap, restored, expected_sha256=meta["sha256"], min_generation=5)
    assert r["generation"] == 5
