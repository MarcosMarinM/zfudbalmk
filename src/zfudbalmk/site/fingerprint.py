"""Deterministic site fingerprint computation and safe CDN URL injection."""

from __future__ import annotations

import hashlib
from dataclasses import dataclass
from pathlib import Path

DEFAULT_EXCLUDED_PATHS: tuple[str, ...] = ("assets/build-meta.js",)
CDN_PLACEHOLDER = "__CDN_SEARCH_DATA_URL__"


def sha256_file(path: Path) -> str:
    """Compute hex SHA-256 of a file using 1 MiB chunks."""
    h = hashlib.sha256()
    with path.open("rb") as f:
        for chunk in iter(lambda: f.read(1 << 20), b""):
            h.update(chunk)
    return h.hexdigest()


@dataclass(frozen=True)
class SiteFingerprint:
    site_fingerprint: str
    search_data_sha256: str | None
    file_count: int
    excluded_paths: tuple[str, ...]

    def to_dict(self) -> dict[str, object]:
        return {
            "site_fingerprint": self.site_fingerprint,
            "search_data_sha256": self.search_data_sha256,
            "file_count": self.file_count,
            "excluded_paths": list(self.excluded_paths),
        }


def compute_site_fingerprint(
    out_dir: str | Path,
    *,
    exclude_paths: tuple[str, ...] = DEFAULT_EXCLUDED_PATHS,
) -> SiteFingerprint:
    """Compute a deterministic SHA-256 fingerprint over all generated site files.

    Excludes ``assets/build-meta.js`` by default (Decision D1) so two builds with
    different clocks over identical data/code/overrides produce the exact same
    ``site_fingerprint`` and CI can safely skip redundant deploys.
    """
    root = Path(out_dir).resolve()
    if not root.is_dir():
        raise FileNotFoundError(f"Output directory does not exist: {root}")

    excluded = set(exclude_paths)
    rel_files: list[tuple[str, Path]] = []
    for p in root.rglob("*"):
        if not p.is_file():
            continue
        rel = p.relative_to(root).as_posix()
        if rel in excluded:
            continue
        rel_files.append((rel, p))
    rel_files.sort(key=lambda item: item[0])

    master = hashlib.sha256()
    search_sha: str | None = None
    for rel, path in rel_files:
        fsha = sha256_file(path)
        if rel == "assets/search_data.json":
            search_sha = fsha
        master.update(rel.encode("utf-8"))
        master.update(b"\x00")
        master.update(fsha.encode("ascii"))
        master.update(b"\n")

    return SiteFingerprint(
        site_fingerprint=master.hexdigest(),
        search_data_sha256=search_sha,
        file_count=len(rel_files),
        excluded_paths=tuple(exclude_paths),
    )


def inject_cdn_search_url(script_js_path: str | Path, cdn_url: str) -> bool:
    """Replace ``__CDN_SEARCH_DATA_URL__`` in built ``docs/assets/script.js`` safely."""
    path = Path(script_js_path)
    text = path.read_text(encoding="utf-8")
    if CDN_PLACEHOLDER not in text:
        return False
    updated = text.replace(CDN_PLACEHOLDER, cdn_url)
    path.write_text(updated, encoding="utf-8")
    return True
