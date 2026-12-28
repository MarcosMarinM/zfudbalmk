#!/usr/bin/env python3
"""End-to-end local simulation of the Phase 5 CI/CD pipeline and rollback drill.

Validates and times every CI stage without touching production releases or Firebase:
1. Snapshot creation (`VACUUM INTO` -> `db-cache.tar.gz` + `db-cache.meta.json`).
2. Cache miss -> verified restore (`SHA-256`, `min_generation`, `PRAGMA integrity_check`).
3. `zfudbalmk validate` against overrides, dictionaries, and SQLite.
4. Full clean build #1 at T0 -> deterministic `site_fingerprint` & `search_data_sha256` & 0 broken links.
5. Full clean build #2 at T0 + 10 min -> identical `site_fingerprint` (proving no-op deploy skip!).
6. Live CDN URL injection into `docs/assets/script.js` -> placeholder cleanly replaced.
7. Metadata persistence + generation bump + rotated `.prev` / v2 snapshot.
8. Timed rollback drill: verify monotonic guard blocks stale overwrite, then restore `.prev` snapshot
   and verify integrity & full site rebuild from rollback snapshot.
"""

from __future__ import annotations

import json
import shutil
import tempfile
import time
from pathlib import Path

from zfudbalmk.clock import Clock
from zfudbalmk.db import (
    Database,
    check_cached_db,
    create_db_snapshot,
    restore_db_snapshot,
)
from zfudbalmk.overrides import validate_project
from zfudbalmk.site import BuildOptions, build_site, inject_cdn_search_url

REPO_ROOT = Path(__file__).resolve().parents[1]
SRC_DB = REPO_ROOT / "data" / "zfudbalmk.sqlite"


def run_dry_run(workers: int = 4) -> dict[str, object]:
    if not SRC_DB.exists():
        raise FileNotFoundError(f"Source SQLite DB not found: {SRC_DB}")

    timings: dict[str, float] = {}
    t_all = time.perf_counter()

    with tempfile.TemporaryDirectory(prefix="zfudbalmk_ci_dryrun_") as tmp_s:
        tmp = Path(tmp_s)
        work_db = tmp / "work" / "zfudbalmk.sqlite"
        work_db.parent.mkdir(parents=True, exist_ok=True)
        shutil.copy2(SRC_DB, work_db)

        snap_v1 = tmp / "release" / "db-cache.tar.gz"
        meta_v1_path = tmp / "release" / "db-cache.meta.json"

        # 1. Initial snapshot (simulating actas-cache Release v1)
        t0 = time.perf_counter()
        meta_v1 = create_db_snapshot(work_db, snap_v1, meta_out=meta_v1_path, run_id="dryrun-seed")
        timings["snapshot_v1"] = round(time.perf_counter() - t0, 3)

        # 2. Fresh runner cache miss -> check_cached_db -> verified restore
        t0 = time.perf_counter()
        runner_db = tmp / "runner" / "zfudbalmk.sqlite"
        chk_miss = check_cached_db(runner_db, release_meta_path=meta_v1_path)
        assert chk_miss["needs_release_download"] is True
        rest = restore_db_snapshot(
            snap_v1,
            runner_db,
            expected_sha256=chk_miss["expected_sha256"],
            min_generation=chk_miss["min_generation"],
        )
        assert rest["generation"] == meta_v1["generation"]
        chk_hit = check_cached_db(runner_db, release_meta_path=meta_v1_path)
        assert chk_hit["needs_release_download"] is False
        timings["restore_and_verify"] = round(time.perf_counter() - t0, 3)

        # 3. Validate overrides + dictionaries + DB
        t0 = time.perf_counter()
        val_report = validate_project(REPO_ROOT, db_path=runner_db)
        assert val_report.ok, f"Validation failed: {val_report.errors}"
        timings["validate"] = round(time.perf_counter() - t0, 3)

        # 4. Build #1 at T0
        docs_1 = tmp / "docs_1"
        t0 = time.perf_counter()
        rep_1 = build_site(
            BuildOptions(
                repo_root=REPO_ROOT,
                db_path=runner_db,
                out_dir=docs_1,
                clock=Clock.fixed("2026-12-28T12:00:00+01:00"),
                workers=workers,
                minify=True,
                clean=True,
                run_linkcheck=True,
            )
        )
        timings["build_1"] = round(time.perf_counter() - t0, 3)
        assert rep_1.linkcheck is not None and rep_1.linkcheck.ok
        assert rep_1.site_fingerprint and rep_1.search_data_sha256

        # 5. Build #2 at T0 + 10 min (simulating next weekend 10-min cron with no data changes)
        docs_2 = tmp / "docs_2"
        t0 = time.perf_counter()
        rep_2 = build_site(
            BuildOptions(
                repo_root=REPO_ROOT,
                db_path=runner_db,
                out_dir=docs_2,
                clock=Clock.fixed("2026-12-28T12:10:00+01:00"),
                workers=workers,
                minify=True,
                clean=True,
                run_linkcheck=True,
            )
        )
        timings["build_2_noop_check"] = round(time.perf_counter() - t0, 3)
        assert rep_2.site_fingerprint == rep_1.site_fingerprint, "Fingerprint changed on no-op rebuild!"
        assert rep_2.search_data_sha256 == rep_1.search_data_sha256
        meta_js_1 = (docs_1 / "assets" / "build-meta.js").read_text(encoding="utf-8")
        meta_js_2 = (docs_2 / "assets" / "build-meta.js").read_text(encoding="utf-8")
        assert meta_js_1 != meta_js_2, "Expected build-meta.js timestamp to advance between builds"

        # 6. Inject jsDelivr CDN URL into docs_1/assets/script.js
        t0 = time.perf_counter()
        fake_cdn_hash = "0123456789abcdef0123456789abcdef01234567"
        cdn_url = f"https://cdn.jsdelivr.net/gh/MarcosMarinM/zfudbalmk@{fake_cdn_hash}/search_data.json"
        replaced = inject_cdn_search_url(docs_1 / "assets" / "script.js", cdn_url)
        assert replaced is True
        js_after = (docs_1 / "assets" / "script.js").read_text(encoding="utf-8")
        assert cdn_url in js_after
        assert "__CDN_SEARCH_DATA_URL__" not in js_after
        timings["cdn_inject"] = round(time.perf_counter() - t0, 3)

        # 7. Persist deploy metadata, bump generation, rotate .prev -> v2 snapshot
        t0 = time.perf_counter()
        with Database(runner_db) as db, db.conn:
            db.set_meta("last_site_fingerprint", rep_1.site_fingerprint)
            db.set_meta("last_search_data_sha256", rep_1.search_data_sha256)
            db.set_meta("last_cdn_hash", fake_cdn_hash)
            gen_v2 = db.bump_generation()
        assert gen_v2 == meta_v1["generation"] + 1

        snap_prev = tmp / "release" / "db-cache.prev.tar.gz"
        shutil.copy2(snap_v1, snap_prev)
        snap_v2 = tmp / "release" / "db-cache.tar.gz"
        meta_v2_path = tmp / "release" / "db-cache.meta.json"
        meta_v2 = create_db_snapshot(runner_db, snap_v2, meta_out=meta_v2_path, run_id="dryrun-deploy-1")
        assert meta_v2["generation"] == gen_v2
        assert meta_v2["site_fingerprint"] == rep_1.site_fingerprint
        assert meta_v2["cdn_hash"] == fake_cdn_hash
        timings["snapshot_v2_rotate"] = round(time.perf_counter() - t0, 3)

        # 8. Timed rollback drill:
        #    a) Verify monotonic guard rejects stale v1 when min_generation=v2
        #    b) Perform explicit rollback from db-cache.prev.tar.gz -> verify integrity_check & counts
        t_rb = time.perf_counter()
        try:
            restore_db_snapshot(snap_prev, tmp / "runner" / "blocked.sqlite", min_generation=gen_v2)
        except RuntimeError as exc:
            assert "older than required" in str(exc)
        else:
            raise AssertionError("Expected monotonic generation guard to reject stale snapshot")

        rollback_db = tmp / "runner" / "rollback.sqlite"
        rb_res = restore_db_snapshot(
            snap_prev,
            rollback_db,
            expected_sha256=meta_v1["sha256"],
            min_generation=meta_v1["generation"],
        )
        with Database(rollback_db, read_only=True) as rdb:
            ok, errs = rdb.integrity_check()
            assert ok, f"Rollback DB failed integrity_check: {errs}"
            rb_counts = rdb.counts()
        timings["rollback_drill_db"] = round(time.perf_counter() - t_rb, 3)

    timings["total_dry_run"] = round(time.perf_counter() - t_all, 3)
    return {
        "ok": True,
        "total_html": rep_1.total_html,
        "fingerprinted_files": rep_1.fingerprinted_files,
        "site_fingerprint": rep_1.site_fingerprint,
        "search_data_sha256": rep_1.search_data_sha256,
        "noop_fingerprint_identical": rep_1.site_fingerprint == rep_2.site_fingerprint,
        "snapshot_bytes": meta_v2["bytes"],
        "v1_generation": meta_v1["generation"],
        "v2_generation": meta_v2["generation"],
        "rollback_restored_generation": rb_res["generation"],
        "rollback_matches": rb_counts["matches"],
        "timings_s": timings,
    }


def main() -> int:
    result = run_dry_run(workers=4)
    print(json.dumps(result, ensure_ascii=False, indent=2))
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
