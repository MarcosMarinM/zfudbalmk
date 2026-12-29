"""Command-line interface for zfudbalmk."""
from __future__ import annotations

import argparse
import functools
import http.server
import json
import subprocess
import tempfile
import time
from datetime import datetime
from pathlib import Path

from .admin import build_admin_bundle, run_admin_server
from .bio_store import DEFAULT_FIREBASE_PROJECT, fetch_private_bio_from_firestore
from .clock import Clock
from .db import (
    Database,
    check_cached_db,
    create_db_snapshot,
    migrate_from_rds_python,
    restore_db_snapshot,
)
from .db.repo import SKOPJE_TZ
from .overrides import export_json_schemas, validate_project
from .parity import compare_docs_trees, write_parity_report_html
from .pipeline import run_pipeline
from .scraper.runner import ScrapeOptions, run_scrape
from .scraper.state_machine import IdRange
from .site import BuildOptions, build_site, inject_cdn_search_url
from .stats import run_stats


def migrate_from_jsonl(
    matches_jsonl: Path,
    tracking_jsonl: Path,
    out_db: Path,
    *,
    source_label: str = "actas_cache.rds+tracking.rds",
) -> dict:
    t0 = time.perf_counter()
    if out_db.exists():
        out_db.unlink()
    for suffix in ("-wal", "-shm"):
        p = Path(str(out_db) + suffix)
        if p.exists():
            p.unlink()

    now_iso = datetime.now(SKOPJE_TZ).isoformat(timespec="seconds")
    n_matches = 0
    n_tracking = 0
    with Database(out_db) as db:
        db.init_schema()
        with db.conn:
            with matches_jsonl.open("r", encoding="utf-8") as fm:
                for idx, line in enumerate(fm, start=1):
                    line = line.strip()
                    if not line:
                        continue
                    rec = json.loads(line)
                    ord_val = int(rec.get("cache_ord") or idx)
                    db.upsert_match_in_tx(rec, cache_ord=ord_val, updated_at=now_iso)
                    n_matches += 1
            with tracking_jsonl.open("r", encoding="utf-8") as ft:
                for idx, line in enumerate(ft, start=1):
                    line = line.strip()
                    if not line:
                        continue
                    row = json.loads(line)
                    ord_val = int(row.get("track_ord") or idx)
                    db.upsert_tracking_in_tx(row, track_ord=ord_val)
                    n_tracking += 1
            db.set_meta("migrated_from", source_label)
            db.set_meta("migrated_at", now_iso)
            db.set_meta("db_generation", "1")
        ok, errs = db.integrity_check()
        if not ok:
            raise RuntimeError(f"Migrated DB failed integrity_check: {errs}")
        counts = db.counts()

    elapsed = round(time.perf_counter() - t0, 3)
    return {
        "db_path": str(out_db),
        "db_bytes": out_db.stat().st_size,
        "elapsed_s": elapsed,
        "imported_matches": n_matches,
        "imported_tracking": n_tracking,
        "counts": counts,
    }


def export_db_to_jsonl(db_path: Path, out_dir: Path) -> dict:
    out_dir.mkdir(parents=True, exist_ok=True)
    m_path = out_dir / "matches.jsonl"
    t_path = out_dir / "tracking.jsonl"
    n_m = 0
    n_t = 0
    with Database(db_path, read_only=True) as db:
        with m_path.open("w", encoding="utf-8") as fm:
            for rec in db.iter_matches(order_by_cache_ord=True):
                fm.write(json.dumps(rec, ensure_ascii=False, separators=(",", ":")) + "\n")
                n_m += 1
        with t_path.open("w", encoding="utf-8") as ft:
            for row in db.iter_tracking():
                ft.write(json.dumps(row, ensure_ascii=False, separators=(",", ":")) + "\n")
                n_t += 1
    return {"matches_jsonl": str(m_path), "tracking_jsonl": str(t_path), "matches": n_m, "tracking": n_t}


def _cmd_migrate(args: argparse.Namespace) -> int:
    if args.from_jsonl:
        m_path, t_path = Path(args.from_jsonl[0]), Path(args.from_jsonl[1])
        res = migrate_from_jsonl(m_path, t_path, Path(args.out), source_label=f"{m_path.name}+{t_path.name}")
    elif args.from_rds_py:
        actas_rds, tracking_rds = Path(args.from_rds_py[0]), Path(args.from_rds_py[1])
        res = migrate_from_rds_python(actas_rds, tracking_rds, Path(args.out))
    elif args.from_rds:
        actas_rds, tracking_rds = Path(args.from_rds[0]), Path(args.from_rds[1])
        exporter = Path(args.r_exporter)
        with tempfile.TemporaryDirectory() as tmp:
            subprocess.run(
                ["Rscript", str(exporter), str(actas_rds), str(tracking_rds), tmp],
                check=True,
            )
            res = migrate_from_jsonl(
                Path(tmp) / "matches.jsonl",
                Path(tmp) / "tracking.jsonl",
                Path(args.out),
                source_label=f"{actas_rds.name}+{tracking_rds.name}",
            )
    else:
        raise SystemExit(
            "Provide --from-rds ACTAS TRACKING, --from-rds-py ACTAS TRACKING, or --from-jsonl MATCHES TRACKING"
        )

    print(json.dumps(res, ensure_ascii=False, indent=2))
    return 0


def _cmd_export_jsonl(args: argparse.Namespace) -> int:
    res = export_db_to_jsonl(Path(args.db), Path(args.out_dir))
    print(json.dumps(res, ensure_ascii=False, indent=2))
    return 0


def _cmd_db_snapshot(args: argparse.Namespace) -> int:
    extra: dict[str, str] = {}
    if args.site_fingerprint:
        extra["site_fingerprint"] = args.site_fingerprint
    if args.search_data_sha256:
        extra["search_data_sha256"] = args.search_data_sha256
    if args.cdn_hash:
        extra["cdn_hash"] = args.cdn_hash
    meta = create_db_snapshot(
        Path(args.db),
        Path(args.out),
        meta_out=Path(args.meta) if args.meta else None,
        run_id=args.run_id,
        extra_meta=extra or None,
    )
    print(json.dumps(meta, ensure_ascii=False, indent=2))
    return 0


def _cmd_db_restore(args: argparse.Namespace) -> int:
    res = restore_db_snapshot(
        Path(args.archive),
        Path(args.out),
        expected_sha256=args.sha256 or None,
        min_generation=args.min_generation,
    )
    print(json.dumps(res, ensure_ascii=False, indent=2))
    return 0


def _cmd_db_check_cache(args: argparse.Namespace) -> int:
    res = check_cached_db(
        Path(args.db),
        release_meta_path=Path(args.release_meta) if args.release_meta else None,
    )
    if args.github_output:
        gh_out = Path(args.github_output)
        with gh_out.open("a", encoding="utf-8") as f:
            for k, v in res.items():
                val = "true" if v is True else ("false" if v is False else str(v))
                f.write(f"{k}={val}\n")
    print(json.dumps(res, ensure_ascii=False, indent=2))
    return 0


def _cmd_db_meta(args: argparse.Namespace) -> int:
    db_path = Path(args.db)
    if args.set:
        with Database(db_path) as db, db.conn:
            for item in args.set:
                if "=" not in item:
                    raise SystemExit(f"Invalid --set entry (expected KEY=VALUE): {item!r}")
                k, v = item.split("=", 1)
                db.set_meta(k.strip(), v)
            if args.bump_generation:
                db.bump_generation()
    with Database(db_path, read_only=True) as db:
        if args.get:
            val = db.get_meta(args.get)
            print("" if val is None else val)
            return 0
        rows = db.conn.execute("SELECT key, value FROM meta ORDER BY key").fetchall()
        data = {str(r[0]): str(r[1]) for r in rows}
    print(json.dumps(data, ensure_ascii=False, indent=2))
    return 0


def _cmd_db_stats(args: argparse.Namespace) -> int:
    with Database(Path(args.db), read_only=True) as db:
        ok, errs = db.integrity_check()
        info = {"integrity_ok": ok, "errors": errs, "counts": db.counts()}
    print(json.dumps(info, ensure_ascii=False, indent=2))
    return 0 if ok else 1


def _parse_ids_override(specs: list[str]) -> list[IdRange]:
    ranges: list[IdRange] = []
    for spec in specs:
        s = spec.strip()
        if "-" in s:
            a, b = s.split("-", 1)
            start, end = int(a.strip()), int(b.strip())
        else:
            start = end = int(s)
        ranges.append(IdRange(label=f"Rango_{start}-{end}", start=start, end=end))
    return ranges


def _cmd_scrape(args: argparse.Namespace) -> int:
    now_dt = datetime.fromisoformat(args.now) if args.now else None
    opts = ScrapeOptions(
        db_path=Path(args.db),
        raw_pages_db=Path(args.raw_pages_db) if args.raw_pages_db else None,
        rangos_path=Path(args.rangos),
        cancelled_path=Path(args.cancelled),
        official_path=Path(args.official),
        id_ranges_override=_parse_ids_override(args.ids) if args.ids else None,
        max_minutes=args.max_minutes,
        force_schedule_check=args.force_schedule_check,
        dry_run=args.dry_run,
        now=now_dt,
        trigger=args.trigger,
    )
    summary = run_scrape(opts)
    print(json.dumps(summary.__dict__, ensure_ascii=False, indent=2))
    return 0


def _cmd_validate(args: argparse.Namespace) -> int:
    root = Path(args.root).resolve()
    ov_dir = Path(args.overrides) if args.overrides else (root / "overrides")
    if args.export_schemas:
        p1, p2 = export_json_schemas(ov_dir / "schemas")
        print(f"Exported schemas: {p1}, {p2}")
    db_path = Path(args.db) if args.db else None
    report = validate_project(
        root,
        db_path=db_path,
        overrides_dir=ov_dir,
        strict_legacy=args.strict_legacy,
    )
    print(json.dumps(report.to_dict(), ensure_ascii=False, indent=2))
    return 0 if report.ok else 1


def _cmd_build(args: argparse.Namespace) -> int:
    root = Path(args.root).resolve()
    clk = Clock.fixed(args.now) if args.now else Clock.system()
    opts = BuildOptions(
        repo_root=root,
        db_path=Path(args.db).resolve(),
        out_dir=Path(args.out).resolve(),
        clock=clk,
        cdn_search_data_url=args.cdn_url,
        minify=not args.no_minify,
        minify_assets=args.minify_assets,
        workers=args.workers,
        clean=not args.no_clean,
        run_linkcheck=not args.skip_linkcheck,
        use_build_meta_js=not args.legacy_inline_ts,
        fix_broken_links=not args.keep_legacy_404s,
        include_admin=not args.no_admin,
        private_bio_path=Path(args.private_bio).resolve() if args.private_bio else None,
    )
    report = build_site(opts)
    payload = report.to_dict()
    if args.manifest_out:
        mp = Path(args.manifest_out)
        mp.parent.mkdir(parents=True, exist_ok=True)
        mp.write_text(json.dumps(payload, ensure_ascii=False, indent=2) + "\n", encoding="utf-8")
    print(json.dumps(payload, ensure_ascii=False, indent=2))
    if report.linkcheck is not None and not report.linkcheck.ok:
        return 1
    return 0


def _cmd_inject_cdn(args: argparse.Namespace) -> int:
    replaced = inject_cdn_search_url(Path(args.script), args.url)
    print(json.dumps({"script": str(args.script), "url": args.url, "replaced": replaced}, indent=2))
    return 0 if replaced else 1


def _cmd_build_admin(args: argparse.Namespace) -> int:
    root = Path(args.root).resolve()
    db_path = Path(args.db).resolve()
    out_dir = Path(args.out).resolve()
    clk = Clock.fixed(args.now) if args.now else Clock.system()
    pb_path = Path(args.private_bio).resolve() if args.private_bio else None
    pipe = run_pipeline(db_path, root, private_bio_path=pb_path)
    stats = run_stats(pipe, clk)
    summary = build_admin_bundle(
        root,
        out_dir,
        pipe=pipe,
        stats=stats,
        db_path=db_path,
        current_season=clk.current_season(),
    )
    print(json.dumps(summary, ensure_ascii=False, indent=2))
    return 0


def _cmd_fetch_private_bio(args: argparse.Namespace) -> int:
    out_p = Path(args.out).resolve()
    cred_p = Path(args.credentials).resolve() if args.credentials else None
    try:
        bios = fetch_private_bio_from_firestore(
            project_id=args.project,
            credentials_path=cred_p,
            out_path=out_p,
        )
    except Exception as exc:
        if args.allow_missing:
            print(json.dumps({"ok": False, "count": 0, "warning": str(exc)}, ensure_ascii=False))
            return 0
        raise
    print(json.dumps({"ok": True, "count": len(bios), "out": str(out_p)}, ensure_ascii=False))
    return 0


def _cmd_admin(args: argparse.Namespace) -> int:
    root = Path(args.root).resolve()
    db_path = Path(args.db).resolve()
    docs_dir = Path(args.docs).resolve()
    meta_file = docs_dir / "admin" / "data" / "meta.json"
    if not args.skip_data_export and db_path.exists() and (args.refresh_data or not meta_file.exists()):
        clk = Clock.system()
        pipe = run_pipeline(db_path, root)
        stats = run_stats(pipe, clk)
        build_admin_bundle(
            root,
            docs_dir / "admin",
            pipe=pipe,
            stats=stats,
            db_path=db_path,
            current_season=clk.current_season(),
        )
    run_admin_server(repo_root=root, db_path=db_path, docs_dir=docs_dir, port=args.port)
    return 0


def _cmd_parity(args: argparse.Namespace) -> int:
    sections = set(args.section) if args.section else None
    report = compare_docs_trees(
        Path(args.golden),
        Path(args.docs),
        sections=sections,
        workers=args.workers,
    )
    print(report.summary_text())
    if args.out:
        out_p = Path(args.out)
        write_parity_report_html(report, out_p)
        print(f"HTML report written: {out_p}")
    return 0 if report.ok else 1


def _cmd_serve(args: argparse.Namespace) -> int:
    serve_dir = Path(args.dir).resolve()
    if not serve_dir.exists():
        raise SystemExit(f"Directory does not exist: {serve_dir}")
    handler = functools.partial(http.server.SimpleHTTPRequestHandler, directory=str(serve_dir))
    server = http.server.ThreadingHTTPServer((args.host, args.port), handler)
    print(f"Serving {serve_dir} at http://{args.host}:{args.port}/ (Ctrl+C to stop)")
    try:
        server.serve_forever()
    except KeyboardInterrupt:
        print("\nStopped.")
    finally:
        server.server_close()
    return 0


def _cmd_bench(args: argparse.Namespace) -> int:
    root = Path(args.root).resolve()
    clk = Clock.fixed(args.now) if args.now else Clock.fixed("2026-12-28T12:00:00+01:00")
    out_dir = Path(args.out).resolve() if args.out else Path(tempfile.mkdtemp(prefix="zfudbalmk_bench_"))
    opts = BuildOptions(
        repo_root=root,
        db_path=Path(args.db).resolve(),
        out_dir=out_dir,
        clock=clk,
        workers=args.workers,
        minify=True,
        clean=True,
        run_linkcheck=True,
    )
    report = build_site(opts)
    data = report.to_dict()
    data["within_45s_target"] = report.timings_s.get("total", 999.0) <= 45.0
    print(json.dumps(data, ensure_ascii=False, indent=2))
    return 0 if data["within_45s_target"] and (report.linkcheck is None or report.linkcheck.ok) else 1


def build_parser() -> argparse.ArgumentParser:
    ap = argparse.ArgumentParser(prog="zfudbalmk")
    sub = ap.add_subparsers(dest="command", required=True)

    p_mig = sub.add_parser("migrate", help="Migrate actas_cache.rds + tracking.rds into SQLite")
    p_mig.add_argument("--from-rds", nargs=2, metavar=("ACTAS_RDS", "TRACKING_RDS"))
    p_mig.add_argument(
        "--from-rds-py",
        nargs=2,
        metavar=("ACTAS_RDS", "TRACKING_RDS"),
        help="Pure-Python RDS import via rdata (no R installation required)",
    )
    p_mig.add_argument("--from-jsonl", nargs=2, metavar=("MATCHES_JSONL", "TRACKING_JSONL"))
    p_mig.add_argument("--r-exporter", default="tools/r_export/export_cache.R")
    p_mig.add_argument("--out", default="data/zfudbalmk.sqlite")
    p_mig.set_defaults(func=_cmd_migrate)

    p_exp = sub.add_parser("export-jsonl", help="Export SQLite matches and tracking to JSONL")
    p_exp.add_argument("--db", default="data/zfudbalmk.sqlite")
    p_exp.add_argument("--out-dir", required=True)
    p_exp.set_defaults(func=_cmd_export_jsonl)

    p_snap = sub.add_parser("db-snapshot", help="Create compressed tar.gz snapshot via VACUUM INTO")
    p_snap.add_argument("--db", default="data/zfudbalmk.sqlite")
    p_snap.add_argument("--out", default="data/db-cache.tar.gz")
    p_snap.add_argument("--meta", default="data/db-cache.meta.json")
    p_snap.add_argument("--run-id", default=None)
    p_snap.add_argument("--site-fingerprint", default=None)
    p_snap.add_argument("--search-data-sha256", default=None)
    p_snap.add_argument("--cdn-hash", default=None)
    p_snap.set_defaults(func=_cmd_db_snapshot)

    p_rest = sub.add_parser("db-restore", help="Restore SQLite DB from tar.gz snapshot")
    p_rest.add_argument("--archive", required=True)
    p_rest.add_argument("--out", default="data/zfudbalmk.sqlite")
    p_rest.add_argument("--sha256", default=None)
    p_rest.add_argument("--min-generation", type=int, default=None)
    p_rest.set_defaults(func=_cmd_db_restore)

    p_chk = sub.add_parser("db-check-cache", help="Compare cached SQLite DB against release meta.json")
    p_chk.add_argument("--db", default="data/zfudbalmk.sqlite")
    p_chk.add_argument("--release-meta", default=None)
    p_chk.add_argument("--github-output", default=None)
    p_chk.set_defaults(func=_cmd_db_check_cache)

    p_meta = sub.add_parser("db-meta", help="Read or update SQLite meta key-value entries")
    p_meta.add_argument("--db", default="data/zfudbalmk.sqlite")
    p_meta.add_argument("--get", default=None)
    p_meta.add_argument("--set", action="append", default=None, metavar="KEY=VALUE")
    p_meta.add_argument("--bump-generation", action="store_true")
    p_meta.set_defaults(func=_cmd_db_meta)

    p_stats = sub.add_parser("db-stats", help="Print SQLite row counts and integrity check")
    p_stats.add_argument("--db", default="data/zfudbalmk.sqlite")
    p_stats.set_defaults(func=_cmd_db_stats)

    p_scr = sub.add_parser("scrape", help="Run FFM scraper against SQLite")
    p_scr.add_argument("--db", default="data/zfudbalmk.sqlite")
    p_scr.add_argument("--raw-pages-db", default=None)
    p_scr.add_argument("--rangos", default="rangos_ids.txt")
    p_scr.add_argument("--cancelled", default="cancelled_matches.txt")
    p_scr.add_argument("--official", default="official_results.txt")
    p_scr.add_argument("--ids", nargs="+", help="Override ranges, e.g. 11930666-11930800")
    p_scr.add_argument("--max-minutes", type=float, default=None)
    p_scr.add_argument("--force-schedule-check", action="store_true")
    p_scr.add_argument("--dry-run", action="store_true")
    p_scr.add_argument("--now", default=None, help="Fixed ISO timestamp (Europe/Skopje)")
    p_scr.add_argument("--trigger", default="local")
    p_scr.set_defaults(func=_cmd_scrape)

    p_val = sub.add_parser("validate", help="Validate overrides, dictionaries, and conflict rules")
    p_val.add_argument("--root", default=".")
    p_val.add_argument("--db", default="data/zfudbalmk.sqlite")
    p_val.add_argument("--overrides", default=None)
    p_val.add_argument("--export-schemas", action="store_true")
    p_val.add_argument("--strict-legacy", action="store_true")
    p_val.set_defaults(func=_cmd_validate)

    p_bld = sub.add_parser("build", help="Generate full static site into docs/")
    p_bld.add_argument("--root", default=".")
    p_bld.add_argument("--db", default="data/zfudbalmk.sqlite")
    p_bld.add_argument("--out", default="docs")
    p_bld.add_argument("--now", default=None, help="Fixed ISO timestamp (Europe/Skopje)")
    p_bld.add_argument("--cdn-url", default=None, help="Override search_data.json CDN URL")
    p_bld.add_argument("--no-minify", action="store_true")
    p_bld.add_argument("--minify-assets", action="store_true", help="Use rcssmin/rjsmin on CSS/JS")
    p_bld.add_argument("--no-clean", action="store_true")
    p_bld.add_argument("--skip-linkcheck", action="store_true")
    p_bld.add_argument("--legacy-inline-ts", action="store_true")
    p_bld.add_argument("--keep-legacy-404s", action="store_true")
    p_bld.add_argument("--no-admin", action="store_true", help="Skip generating docs/admin/ bundle")
    p_bld.add_argument("--private-bio", default=None, help="Path to private approved player bio JSON")
    p_bld.add_argument("--workers", type=int, default=4)
    p_bld.add_argument("--manifest-out", default=None, help="Write BuildReport JSON to path")
    p_bld.set_defaults(func=_cmd_build)

    p_fb = sub.add_parser(
        "fetch-private-bio",
        help="Fetch private player_bio_approved collection from Cloud Firestore into a 0600 JSON file",
    )
    p_fb.add_argument("--project", default=DEFAULT_FIREBASE_PROJECT)
    p_fb.add_argument("--credentials", default=None, help="Path to service account JSON")
    p_fb.add_argument("--out", required=True, help="Output temporary JSON path (outside git)")
    p_fb.add_argument("--allow-missing", action="store_true", help="Exit 0 with empty data on missing/disabled Firestore")
    p_fb.set_defaults(func=_cmd_fetch_private_bio)

    p_cdn = sub.add_parser("inject-cdn", help="Replace __CDN_SEARCH_DATA_URL__ in built script.js")
    p_cdn.add_argument("--script", default="docs/assets/script.js")
    p_cdn.add_argument("--url", required=True)
    p_cdn.set_defaults(func=_cmd_inject_cdn)

    p_ba = sub.add_parser(
        "build-admin",
        help="Build standalone /admin/ bundle (e.g. docs_admin/ for isolated zfudbalmk-admin.web.app)",
    )
    p_ba.add_argument("--root", default=".")
    p_ba.add_argument("--db", default="data/zfudbalmk.sqlite")
    p_ba.add_argument("--out", default="docs_admin")
    p_ba.add_argument("--now", default=None)
    p_ba.add_argument("--private-bio", default=None, help="Path to private approved player bio JSON")
    p_ba.set_defaults(func=_cmd_build_admin)

    p_adm = sub.add_parser("admin", help="Start local authenticated /admin/ server on 127.0.0.1")
    p_adm.add_argument("--root", default=".")
    p_adm.add_argument("--db", default="data/zfudbalmk.sqlite")
    p_adm.add_argument("--docs", default="docs")
    p_adm.add_argument("--port", type=int, default=8765)
    p_adm.add_argument("--refresh-data", action="store_true", help="Regenerate admin data JSON on startup")
    p_adm.add_argument("--skip-data-export", action="store_true")
    p_adm.set_defaults(func=_cmd_admin)

    p_par = sub.add_parser("parity", help="Compare generated docs/ against R golden/docs/")
    p_par.add_argument("--golden", default="golden/docs")
    p_par.add_argument("--docs", default="docs")
    p_par.add_argument("--out", default=None, help="Write HTML parity report path")
    p_par.add_argument("--section", action="append", default=None)
    p_par.add_argument("--workers", type=int, default=4)
    p_par.set_defaults(func=_cmd_parity)

    p_srv = sub.add_parser("serve", help="Serve generated static site locally")
    p_srv.add_argument("--dir", default="docs")
    p_srv.add_argument("--host", default="127.0.0.1")
    p_srv.add_argument("--port", type=int, default=8000)
    p_srv.set_defaults(func=_cmd_serve)

    p_bnch = sub.add_parser("bench", help="Benchmark clean full site rebuild against 45s target")
    p_bnch.add_argument("--root", default=".")
    p_bnch.add_argument("--db", default="data/zfudbalmk.sqlite")
    p_bnch.add_argument("--out", default=None)
    p_bnch.add_argument("--now", default="2026-12-28T12:00:00+01:00")
    p_bnch.add_argument("--workers", type=int, default=4)
    p_bnch.set_defaults(func=_cmd_bench)

    return ap


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    return int(args.func(args))


if __name__ == "__main__":
    raise SystemExit(main())
