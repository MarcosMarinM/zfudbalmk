"""Unit tests for SQLite schema integrity, JSONL round-trip, idempotent upserts, and snapshots."""
from __future__ import annotations

from pathlib import Path

import pytest

from zfudbalmk.cli import export_db_to_jsonl, migrate_from_jsonl
from zfudbalmk.db import (
    Database,
    canonical_payload_hash,
    compute_schedule_signature,
    create_db_snapshot,
    restore_db_snapshot,
)

REPO_ROOT = Path(__file__).resolve().parents[2]
DB_PATH = REPO_ROOT / "data" / "zfudbalmk.sqlite"


def test_sqlite_integrity_and_exact_counts() -> None:
    assert DB_PATH.exists(), f"Missing SQLite database at {DB_PATH}"
    with Database(DB_PATH, read_only=True) as db:
        ok, errs = db.integrity_check()
        assert ok, f"Integrity errors: {errs}"
        c = db.counts()

    assert c["matches"] >= 3947
    assert c["matches_by_shape"]["withdrawn"] >= 68
    assert c["match_lineups"] >= 100000
    assert c["match_goals"] >= 18000
    assert c["match_cards"] >= 4000
    assert c["match_substitutions"] >= 14000
    assert c["match_delegation"] >= 14000
    assert c["match_staff"] >= 23000
    assert c["tracking"] >= 4190
    assert c["tracking_by_estado"]["Archived"] >= 3949


def test_jsonl_roundtrip_and_snapshot_restore(tmp_path: Path) -> None:
    exp_dir = tmp_path / "exp"
    export_db_to_jsonl(DB_PATH, exp_dir)
    db2_path = tmp_path / "reimported.sqlite"
    migrate_from_jsonl(exp_dir / "matches.jsonl", exp_dir / "tracking.jsonl", db2_path)

    with Database(DB_PATH, read_only=True) as db1, Database(db2_path, read_only=True) as db2:
        ignore_keys = {"db_generation", "scrape_runs", "match_change_log"}
        c1 = {k: v for k, v in db1.counts().items() if k not in ignore_keys}
        c2 = {k: v for k, v in db2.counts().items() if k not in ignore_keys}
        assert c1 == c2
        m1 = list(db1.iter_matches(order_by_cache_ord=True))
        m2 = list(db2.iter_matches(order_by_cache_ord=True))
        assert len(m1) == len(m2) >= 3947
        for a, b in zip(m1, m2, strict=True):
            assert a == b
            assert canonical_payload_hash(a) == canonical_payload_hash(b)
            assert compute_schedule_signature(a) == compute_schedule_signature(b)
        assert list(db1.iter_tracking()) == list(db2.iter_tracking())

    with Database(db2_path) as db2:
        sample = db2.get_match(1002364)
        assert sample is not None
        changed, h1 = db2.upsert_match(sample)
        assert changed is False
        sample["partido_info"]["hora"] = "19:30"
        changed2, h2 = db2.upsert_match(sample)
        assert changed2 is True
        assert h2 != h1
        assert db2.bump_generation() == 2

    snap_tar = tmp_path / "db-cache.tar.gz"
    snap_meta = tmp_path / "db-cache.meta.json"
    meta = create_db_snapshot(db2_path, snap_tar, meta_out=snap_meta, run_id="test-run")
    assert meta["generation"] == 2

    restored = tmp_path / "restored.sqlite"
    res = restore_db_snapshot(snap_tar, restored, expected_sha256=meta["sha256"], min_generation=2)
    assert res["generation"] == 2

    with pytest.raises(ValueError, match="SHA-256 mismatch"):
        restore_db_snapshot(snap_tar, tmp_path / "bad.sqlite", expected_sha256="0" * 64)

    with pytest.raises(RuntimeError, match="older than required"):
        restore_db_snapshot(snap_tar, tmp_path / "stale.sqlite", min_generation=3)
