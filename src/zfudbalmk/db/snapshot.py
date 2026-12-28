"""Atomic SQLite snapshot creation (VACUUM INTO -> tar.gz) and verified restore."""
from __future__ import annotations

import hashlib
import json
import os
import sqlite3
import tarfile
import tempfile
from datetime import UTC, datetime
from pathlib import Path
from typing import Any

from .repo import SCHEMA_VERSION, Database


def _sha256_file(path: Path) -> str:
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


def create_db_snapshot(
    db_path: str | Path,
    out_tar_gz: str | Path,
    *,
    meta_out: str | Path | None = None,
    run_id: str | None = None,
) -> dict[str, Any]:
    """Create a clean, self-contained db-cache.tar.gz via VACUUM INTO."""
    src = Path(db_path)
    dst = Path(out_tar_gz)
    dst.parent.mkdir(parents=True, exist_ok=True)

    with Database(src, read_only=True) as db:
        ok, errs = db.integrity_check()
        if not ok:
            raise RuntimeError(f"Source DB failed integrity_check: {errs}")
        generation = int(db.get_meta("db_generation") or "0")

    with tempfile.TemporaryDirectory() as tmp:
        snap_sqlite = Path(tmp) / "zfudbalmk.sqlite"
        conn = sqlite3.connect(str(src))
        try:
            conn.execute(f"VACUUM INTO '{str(snap_sqlite).replace(chr(39), chr(39)*2)}'")
        finally:
            conn.close()

        # Verify compacted snapshot
        with Database(snap_sqlite, read_only=True) as sdb:
            ok, errs = sdb.integrity_check()
            if not ok:
                raise RuntimeError(f"Snapshot DB failed integrity_check: {errs}")

        tmp_tar = dst.with_suffix(dst.suffix + ".tmp")
        with tarfile.open(tmp_tar, "w:gz", compresslevel=6) as tf:
            info = tf.gettarinfo(str(snap_sqlite), arcname="zfudbalmk.sqlite")
            info.uid = 0
            info.gid = 0
            info.uname = ""
            info.gname = ""
            with snap_sqlite.open("rb") as f:
                tf.addfile(info, f)
        os.replace(tmp_tar, dst)

    meta = {
        "schema_version": SCHEMA_VERSION,
        "generation": generation,
        "sha256": _sha256_file(dst),
        "bytes": dst.stat().st_size,
        "run_id": run_id,
        "created_at": datetime.now(UTC).strftime("%Y-%m-%dT%H:%M:%SZ"),
    }
    if meta_out is not None:
        mp = Path(meta_out)
        mp.parent.mkdir(parents=True, exist_ok=True)
        mp.write_text(json.dumps(meta, indent=2) + "\n", encoding="utf-8")
    return meta


def restore_db_snapshot(
    tar_gz: str | Path,
    dest_db: str | Path,
    *,
    expected_sha256: str | None = None,
    min_generation: int | None = None,
) -> dict[str, Any]:
    """Verify and atomically restore zfudbalmk.sqlite from a tar.gz snapshot."""
    src_tar = Path(tar_gz)
    dst = Path(dest_db)
    dst.parent.mkdir(parents=True, exist_ok=True)

    actual_sha = _sha256_file(src_tar)
    if expected_sha256 and actual_sha != expected_sha256:
        raise ValueError(f"Snapshot SHA-256 mismatch: expected {expected_sha256}, got {actual_sha}")

    with tempfile.TemporaryDirectory(dir=str(dst.parent)) as tmp:
        extracted = Path(tmp) / "zfudbalmk.sqlite"
        with tarfile.open(src_tar, "r:gz") as tf:
            member = tf.getmember("zfudbalmk.sqlite")
            fobj = tf.extractfile(member)
            if fobj is None:
                raise RuntimeError("zfudbalmk.sqlite missing from archive")
            extracted.write_bytes(fobj.read())

        with Database(extracted, read_only=True) as db:
            ok, errs = db.integrity_check()
            if not ok:
                raise RuntimeError(f"Restored DB failed integrity_check: {errs}")
            gen = int(db.get_meta("db_generation") or "0")
            if min_generation is not None and gen < min_generation:
                raise RuntimeError(
                    f"Restored DB generation {gen} is older than required {min_generation}"
                )

        # Remove stale WAL/SHM sidecars before replacing
        for suffix in ("-wal", "-shm"):
            sidecar = Path(str(dst) + suffix)
            if sidecar.exists():
                sidecar.unlink()
        os.replace(extracted, dst)

    return {"db_path": str(dst), "generation": gen, "sha256": actual_sha}
