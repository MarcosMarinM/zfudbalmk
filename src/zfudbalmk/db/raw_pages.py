"""Optional compressed raw-page store (data/raw_pages.sqlite, decision D4)."""
from __future__ import annotations

import hashlib
import sqlite3
import zlib
from datetime import datetime
from importlib import resources
from pathlib import Path
from typing import Self
from zoneinfo import ZoneInfo

SKOPJE_TZ = ZoneInfo("Europe/Skopje")


class RawPagesStore:
    """Append-only zlib-compressed archive of raw FFM HTML/JSON responses."""

    def __init__(self, path: str | Path) -> None:
        self.path = Path(path)
        self.path.parent.mkdir(parents=True, exist_ok=True)
        self.conn = sqlite3.connect(str(self.path))
        self.conn.execute("PRAGMA journal_mode = WAL")
        sql = resources.files("zfudbalmk.db").joinpath("raw_pages_schema.sql").read_text(encoding="utf-8")
        self.conn.executescript(sql)

    def close(self) -> None:
        self.conn.close()

    def __enter__(self) -> Self:
        return self

    def __exit__(self, *exc: object) -> None:
        self.close()

    def record(
        self,
        id_partido: int,
        kind: str,
        body: bytes | str,
        *,
        http_status: int | None = 200,
        fetched_at: str | None = None,
    ) -> str:
        raw = body.encode("utf-8") if isinstance(body, str) else body
        digest = hashlib.sha256(raw).hexdigest()
        compressed = zlib.compress(raw, level=6)
        ts = fetched_at or datetime.now(SKOPJE_TZ).isoformat(timespec="microseconds")
        with self.conn:
            self.conn.execute(
                """
                INSERT OR REPLACE INTO raw_pages(id_partido, kind, fetched_at, http_status, sha256, body_zlib)
                VALUES (?, ?, ?, ?, ?, ?)
                """,
                (int(id_partido), kind, ts, http_status, digest, compressed),
            )
        return digest

    def count(self) -> int:
        return int(self.conn.execute("SELECT COUNT(*) FROM raw_pages").fetchone()[0])
