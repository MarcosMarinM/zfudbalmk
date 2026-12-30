"""Zero-404 internal link auditor and firebase.json redirect consistency checker."""

from __future__ import annotations

import collections
import json
import os
import posixpath
import re
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any

RE_HREF = re.compile(r'href="([^"#?:]+\.html)(?:[?#][^"]*)?"')
RE_HUB_JSON = re.compile(
    r'<script[^>]*\bid="competition-hub-data"[^>]*>(.*?)</script>', re.DOTALL
)

_SEARCH_FOLDER_MAP = {
    "p": "igracki",
    "t": "timovi",
    "r": "sudii",
    "c": "natprevaruvanja",
    "s": "stadioni",
    "f": "staff",
}


def _resolve_rel_link(page_rel: str, href: str) -> str:
    if href.startswith("/"):
        return posixpath.normpath(href.lstrip("/"))
    base_dir = posixpath.dirname(page_rel)
    joined = posixpath.join(base_dir, href) if base_dir else href
    return posixpath.normpath(joined)


@dataclass
class LinkCheckReport:
    docs_dir: Path
    total_files: int = 0
    total_html: int = 0
    broken_html_links: list[dict[str, str]] = field(default_factory=list)
    broken_json_links: list[dict[str, str]] = field(default_factory=list)
    broken_search_targets: list[dict[str, str]] = field(default_factory=list)
    broken_firebase_redirects: list[dict[str, str]] = field(default_factory=list)

    @property
    def ok(self) -> bool:
        return (
            not self.broken_html_links
            and not self.broken_json_links
            and not self.broken_search_targets
            and not self.broken_firebase_redirects
        )

    def to_dict(self) -> dict[str, Any]:
        html_by_t = collections.Counter(x["target"] for x in self.broken_html_links)
        json_by_t = collections.Counter(x["target"] for x in self.broken_json_links)
        return {
            "ok": self.ok,
            "total_files": self.total_files,
            "total_html": self.total_html,
            "broken_html_links": len(self.broken_html_links),
            "broken_html_by_target": dict(html_by_t.most_common(25)),
            "broken_json_links": len(self.broken_json_links),
            "broken_json_by_target": dict(json_by_t.most_common(25)),
            "broken_search_targets": len(self.broken_search_targets),
            "broken_firebase_redirects": self.broken_firebase_redirects,
        }


def check_site_links(
    docs_dir: Path,
    *,
    firebase_json_path: Path | None = None,
) -> LinkCheckReport:
    """Verify every HTML href, embedded hub JSON link, search_data target, and firebase.json redirect."""
    docs_dir = docs_dir.resolve()
    all_files: list[str] = []
    for root, dirs, files in os.walk(docs_dir):
        dirs.sort()
        files.sort()
        for f in files:
            if f == ".DS_Store":
                continue
            all_files.append(Path(root, f).relative_to(docs_dir).as_posix())

    file_set = set(all_files)
    report = LinkCheckReport(
        docs_dir=docs_dir,
        total_files=len(all_files),
        total_html=sum(1 for r in all_files if r.endswith(".html")),
    )

    for rel in all_files:
        if not rel.endswith(".html"):
            continue
        txt = (docs_dir / rel).read_text(encoding="utf-8")

        # 1. HTML href="*.html"
        for m in RE_HREF.finditer(txt):
            href = m.group(1)
            if href.startswith(("http://", "https://", "//", "mailto:")):
                continue
            target = _resolve_rel_link(rel, href)
            if target not in file_set:
                report.broken_html_links.append({"source": rel, "href": href, "target": target})

        # 2. Embedded competition-hub-data JSON links
        if rel.startswith("natprevaruvanja/"):
            mh = RE_HUB_JSON.search(txt)
            if mh:
                try:
                    hub = json.loads(mh.group(1))
                except (ValueError, TypeError):
                    hub = None
                if isinstance(hub, dict):
                    links = hub.get("links")
                    if isinstance(links, dict):
                        for v in links.values():
                            if isinstance(v, str) and v.endswith(".html"):
                                target = _resolve_rel_link(rel, v)
                                if target not in file_set:
                                    report.broken_json_links.append(
                                        {"source": rel, "href": v, "target": target}
                                    )
                    for stat_key in ("stats_goleadoras", "stats_tarjetas", "stats_porteras"):
                        rows = hub.get(stat_key)
                        if isinstance(rows, list):
                            for row in rows:
                                if isinstance(row, dict):
                                    for lk in ("link_jugadora", "link_equipo"):
                                        v = row.get(lk)
                                        if isinstance(v, str) and v.endswith(".html"):
                                            target = _resolve_rel_link(rel, v)
                                            if target not in file_set:
                                                report.broken_json_links.append(
                                                    {"source": rel, "href": v, "target": target}
                                                )

    # 3. search_data.json targets
    search_path = docs_dir / "assets" / "search_data.json"
    if search_path.exists():
        sd = json.loads(search_path.read_text(encoding="utf-8"))
        for item in sd.get("items", []):
            if isinstance(item, list) and len(item) >= 2:
                typ, eid = item[0], item[1]
                folder = _SEARCH_FOLDER_MAP.get(str(typ))
                if folder:
                    target = f"{folder}/{eid}.html"
                    if target not in file_set:
                        report.broken_search_targets.append(
                            {"type": str(typ), "id": str(eid), "target": target}
                        )

    # 4. firebase.json redirects consistency
    if firebase_json_path is not None and firebase_json_path.exists():
        fb = json.loads(firebase_json_path.read_text(encoding="utf-8"))
        redirects = fb.get("hosting", {}).get("redirects", [])
        for red in redirects:
            src = str(red.get("source") or "").lstrip("/")
            raw_dst = str(red.get("destination") or "")
            if raw_dst.startswith(("http://", "https://")):
                continue
            dst = raw_dst.lstrip("/")
            if dst and dst not in file_set:
                report.broken_firebase_redirects.append(
                    {"source": src, "destination": dst, "reason": "missing_destination"}
                )

    return report
