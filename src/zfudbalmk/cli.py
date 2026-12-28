"""Command-line interface for zfudbalmk."""
from __future__ import annotations

import argparse
import json
import subprocess
import tempfile
import time
from datetime import datetime
from pathlib import Path

from .db import Database, create_db_snapshot, restore_db_snapshot
from .db.repo import SKOPJE_TZ
from .overrides import export_json_schemas, validate_project
from .scraper.runner import ScrapeOptions, run_scrape
from .scraper.state_machine import IdRange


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
        raise SystemExit("Provide either --from-rds ACTAS TRACKING or --from-jsonl MATCHES TRACKING")

    print(json.dumps(res, ensure_ascii=False, indent=2))
    return 0


def _cmd_export_jsonl(args: argparse.Namespace) -> int:
    res = export_db_to_jsonl(Path(args.db), Path(args.out_dir))
    print(json.dumps(res, ensure_ascii=False, indent=2))
    return 0


def _cmd_db_snapshot(args: argparse.Namespace) -> int:
    meta = create_db_snapshot(
        Path(args.db),
        Path(args.out),
        meta_out=Path(args.meta) if args.meta else None,
        run_id=args.run_id,
    )
    print(json.dumps(meta, ensure_ascii=False, indent=2))
    return 0


def _cmd_db_restore(args: argparse.Namespace) -> int:
    res = restore_db_snapshot(
        Path(args.archive),
        Path(args.out),
        expected_sha256=args.sha256,
        min_generation=args.min_generation,
    )
    print(json.dumps(res, ensure_ascii=False, indent=2))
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


def build_parser() -> argparse.ArgumentParser:
    ap = argparse.ArgumentParser(prog="zfudbalmk")
    sub = ap.add_subparsers(dest="command", required=True)

    p_mig = sub.add_parser("migrate", help="Migrate actas_cache.rds + tracking.rds into SQLite")
    p_mig.add_argument("--from-rds", nargs=2, metavar=("ACTAS_RDS", "TRACKING_RDS"))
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
    p_snap.set_defaults(func=_cmd_db_snapshot)

    p_rest = sub.add_parser("db-restore", help="Restore SQLite DB from tar.gz snapshot")
    p_rest.add_argument("--archive", required=True)
    p_rest.add_argument("--out", default="data/zfudbalmk.sqlite")
    p_rest.add_argument("--sha256", default=None)
    p_rest.add_argument("--min-generation", type=int, default=None)
    p_rest.set_defaults(func=_cmd_db_restore)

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

    return ap


def main(argv: list[str] | None = None) -> int:
    parser = build_parser()
    args = parser.parse_args(argv)
    return int(args.func(args))


if __name__ == "__main__":
    raise SystemExit(main())
