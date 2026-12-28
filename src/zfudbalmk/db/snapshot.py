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
    extra_meta: dict[str, Any] | None = None,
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
        db_site_fp = db.get_meta("last_site_fingerprint")
        db_search_sha = db.get_meta("last_search_data_sha256")
        db_cdn_hash = db.get_meta("last_cdn_hash")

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

    meta: dict[str, Any] = {
        "schema_version": SCHEMA_VERSION,
        "generation": generation,
        "sha256": _sha256_file(dst),
        "bytes": dst.stat().st_size,
        "run_id": run_id,
        "site_fingerprint": db_site_fp,
        "search_data_sha256": db_search_sha,
        "cdn_hash": db_cdn_hash,
        "created_at": datetime.now(UTC).strftime("%Y-%m-%dT%H:%M:%SZ"),
    }
    if extra_meta:
        for k, v in extra_meta.items():
            if v is not None:
                meta[k] = v
    if meta_out is not None:
        mp = Path(meta_out)
        mp.parent.mkdir(parents=True, exist_ok=True)
        mp.write_text(json.dumps(meta, indent=2) + "\n", encoding="utf-8")
    return meta


def check_cached_db(
    db_path: str | Path,
    *,
    release_meta_path: str | Path | None = None,
) -> dict[str, Any]:
    """Compare a local/cached SQLite DB against ``db-cache.meta.json`` from the Release.

    Implements §2.5 monotonic generation guard: if the cached DB is missing, fails
    ``PRAGMA integrity_check``, or has ``db_generation < release.generation``,
    signals ``needs_release_download = True``.
    """
    local_p = Path(db_path)
    rel_meta: dict[str, Any] = {}
    if release_meta_path is not None:
        mp = Path(release_meta_path)
        if mp.exists():
            rel_meta = json.loads(mp.read_text(encoding="utf-8"))

    release_gen = int(rel_meta.get("generation") or 0)
    release_sha = rel_meta.get("sha256") or ""

    db_valid = False
    local_gen = 0
    local_fp = ""
    local_search_sha = ""
    local_cdn_hash = ""
    if local_p.exists():
        try:
            with Database(local_p, read_only=True) as db:
                ok, _errs = db.integrity_check()
                if ok:
                    db_valid = True
                    local_gen = int(db.get_meta("db_generation") or "0")
                    local_fp = db.get_meta("last_site_fingerprint") or ""
                    local_search_sha = db.get_meta("last_search_data_sha256") or ""
                    local_cdn_hash = db.get_meta("last_cdn_hash") or ""
        except (sqlite3.Error, OSError, ValueError):
            db_valid = False

    needs_release = (not db_valid) or (release_gen > local_gen)
    # Prefer metadata from the authoritative source (release if downloading, else local)
    eff_fp = (rel_meta.get("site_fingerprint") or "") if needs_release else (
        local_fp or (rel_meta.get("site_fingerprint") or "")
    )
    eff_search = (rel_meta.get("search_data_sha256") or "") if needs_release else (
        local_search_sha or (rel_meta.get("search_data_sha256") or "")
    )
    eff_cdn = (rel_meta.get("cdn_hash") or "") if needs_release else (
        local_cdn_hash or (rel_meta.get("cdn_hash") or "")
    )
    return {
        "db_valid": db_valid,
        "local_generation": local_gen,
        "release_generation": release_gen,
        "needs_release_download": needs_release,
        "expected_sha256": release_sha,
        "min_generation": release_gen,
        "last_site_fingerprint": eff_fp,
        "last_search_data_sha256": eff_search,
        "last_cdn_hash": eff_cdn,
    }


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
