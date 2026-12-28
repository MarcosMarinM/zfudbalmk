#!/usr/bin/env python3
"""Build a golden manifest for a generated docs/ tree and compare manifests.

Uses only the Python standard library so it works in Phase 0 with zero extra installs.
Produces:
  - complete sorted URL list & section counts
  - per-file raw_sha256 (exact bytes) and dom_sha256 (normalized DOM/JSON/CSS/JS,
    excluding #site-last-updated timestamp and SITE_LAST_UPDATED_* constants)
  - complete internal link & JSON/search_data link audit (404 catalog)
"""
from __future__ import annotations

import argparse
import collections
import hashlib
import json
import os
import posixpath
import re
import sys
from html.parser import HTMLParser
from pathlib import Path
from typing import Any

VOID_TAGS = frozenset({
    "area", "base", "br", "col", "embed", "hr", "img", "input",
    "link", "meta", "param", "source", "track", "wbr",
})
RAW_TAGS = frozenset({"script", "style", "pre", "textarea"})
JSON_DATA_ATTRS = frozenset({
    "data-page-title",
    "data-search-results-title",
    "data-no-search-results-msg",
    "data-search-prompt-msg",
    "data-search-close-label",
    "data-placeholders",
})

RE_WS = re.compile(r"\s+")
RE_HREF = re.compile(r'href="([^"#?:]+\.html)(?:[?#][^"]*)?"')
RE_JS_TS = re.compile(r'const\s+SITE_LAST_UPDATED_(?:ISO|SKOPJE)\s*=\s*"[^"]*";')


def canonicalize_json_str(raw: str) -> str:
    try:
        parsed = json.loads(raw)
        return json.dumps(parsed, ensure_ascii=False, sort_keys=True, separators=(",", ":"))
    except Exception:
        return raw.strip()


class DOMNormalizer(HTMLParser):
    """Deterministic HTML normalizer that ignores #site-last-updated timestamp."""

    def __init__(self) -> None:
        super().__init__(convert_charrefs=True)
        self.tokens: list[str] = []
        self._raw_stack: list[tuple[str, bool]] = []  # (tag, is_json_script)
        self._raw_buf: list[str] = []
        self._skip_time_depth = 0
        self.json_scripts: dict[str, Any] = {}
        self._cur_script_id: str | None = None

    def handle_decl(self, decl: str) -> None:
        self.tokens.append(f"<!{decl.strip().upper()}>")

    def handle_starttag(self, tag: str, attrs: list[tuple[str, str | None]]) -> None:
        t = tag.lower()
        attr_map = {k.lower(): ("" if v is None else v) for k, v in attrs}

        if t == "time" and attr_map.get("id") == "site-last-updated":
            self._skip_time_depth += 1
            attr_map["datetime"] = "__NORMALIZED_TS__"

        norm_attrs: list[str] = []
        for k in sorted(attr_map):
            v = attr_map[k]
            if k in JSON_DATA_ATTRS:
                v = canonicalize_json_str(v)
            norm_attrs.append(f'{k}={json.dumps(v, ensure_ascii=False)}')
        self.tokens.append(f"<{t}" + (" " + " ".join(norm_attrs) if norm_attrs else "") + ">")

        if t in RAW_TAGS:
            is_json = t == "script" and attr_map.get("type", "").lower() == "application/json"
            self._raw_stack.append((t, is_json))
            self._raw_buf = []
            self._cur_script_id = attr_map.get("id") if is_json else None

    def handle_startendtag(self, tag: str, attrs: list[tuple[str, str | None]]) -> None:
        self.handle_starttag(tag, attrs)
        t = tag.lower()
        if t not in VOID_TAGS:
            self.handle_endtag(t)

    def handle_endtag(self, tag: str) -> None:
        t = tag.lower()
        if self._raw_stack and self._raw_stack[-1][0] == t:
            _, is_json = self._raw_stack.pop()
            content = "".join(self._raw_buf)
            self._raw_buf = []
            if is_json:
                canon = canonicalize_json_str(content)
                self.tokens.append(canon)
                if self._cur_script_id:
                    try:
                        self.json_scripts[self._cur_script_id] = json.loads(content)
                    except Exception:
                        pass
                self._cur_script_id = None
            else:
                self.tokens.append(content.strip())
        if t == "time" and self._skip_time_depth > 0:
            self._skip_time_depth -= 1
        if t not in VOID_TAGS:
            self.tokens.append(f"</{t}>")

    def handle_data(self, data: str) -> None:
        if self._raw_stack:
            self._raw_buf.append(data)
            return
        if self._skip_time_depth > 0:
            self.tokens.append("__NORMALIZED_TS__")
            return
        collapsed = RE_WS.sub(" ", data).strip()
        if collapsed:
            self.tokens.append(collapsed)

    def digest(self) -> str:
        h = hashlib.sha256()
        for tok in self.tokens:
            h.update(tok.encode("utf-8"))
            h.update(b"\n")
        return h.hexdigest()


def normalize_non_html(rel_path: str, raw_bytes: bytes) -> str:
    if rel_path.endswith(".json"):
        canon = canonicalize_json_str(raw_bytes.decode("utf-8"))
        return hashlib.sha256(canon.encode("utf-8")).hexdigest()
    if rel_path == "assets/script.js":
        txt = raw_bytes.decode("utf-8")
        txt = RE_JS_TS.sub('const SITE_LAST_UPDATED="__NORMALIZED_TS__";', txt)
        return hashlib.sha256(txt.encode("utf-8")).hexdigest()
    return hashlib.sha256(raw_bytes).hexdigest()


def section_of(rel_path: str) -> str:
    parts = rel_path.split("/")
    if len(parts) == 1:
        return "root_html" if rel_path.endswith(".html") else "root_other"
    return parts[0]


def resolve_rel_link(page_rel: str, href: str) -> str:
    base_dir = posixpath.dirname(page_rel)
    joined = posixpath.join(base_dir, href) if base_dir else href
    return posixpath.normpath(joined)


def collect_json_links(page_rel: str, json_scripts: dict[str, Any]) -> list[str]:
    found: list[str] = []
    hub = json_scripts.get("competition-hub-data")
    if isinstance(hub, dict):
        links = hub.get("links")
        if isinstance(links, dict):
            for v in links.values():
                if isinstance(v, str) and v.endswith(".html"):
                    found.append(v)
        for stat_key in ("stats_goleadoras", "stats_tarjetas", "stats_porteras"):
            rows = hub.get(stat_key)
            if isinstance(rows, list):
                for row in rows:
                    if isinstance(row, dict):
                        for lk in ("link_jugadora", "link_equipo"):
                            v = row.get(lk)
                            if isinstance(v, str) and v.endswith(".html"):
                                found.append(v)
    return found


def build_manifest(docs_dir: Path, out_path: Path) -> dict[str, Any]:
    docs_dir = docs_dir.resolve()
    all_files: list[str] = []
    for root, dirs, files in os.walk(docs_dir):
        dirs.sort()
        files.sort()
        for f in files:
            if f == ".DS_Store":
                continue
            rel = Path(root, f).relative_to(docs_dir).as_posix()
            all_files.append(rel)

    file_set = set(all_files)
    counts = collections.Counter()
    files_entry: dict[str, dict[str, Any]] = {}
    broken_html_links: list[dict[str, str]] = []
    broken_json_links: list[dict[str, str]] = []

    for rel in all_files:
        sec = section_of(rel)
        counts[sec] += 1
        p = docs_dir / rel
        raw = p.read_bytes()
        raw_sha = hashlib.sha256(raw).hexdigest()

        if rel.endswith(".html"):
            txt = raw.decode("utf-8")
            norm = DOMNormalizer()
            norm.feed(txt)
            norm.close()
            dom_sha = norm.digest()

            # Check HTML href links
            for m in RE_HREF.finditer(txt):
                href = m.group(1)
                if href.startswith(("http://", "https://", "//", "mailto:")):
                    continue
                target = resolve_rel_link(rel, href)
                if target not in file_set:
                    broken_html_links.append({"source": rel, "href": href, "target": target})

            # Check JSON-embedded links
            for href in collect_json_links(rel, norm.json_scripts):
                target = resolve_rel_link(rel, href)
                if target not in file_set:
                    broken_json_links.append({"source": rel, "href": href, "target": target})
        else:
            dom_sha = normalize_non_html(rel, raw)

        files_entry[rel] = {
            "bytes": len(raw),
            "raw_sha256": raw_sha,
            "dom_sha256": dom_sha,
        }

    # Check search_data.json targets
    broken_search_targets: list[dict[str, str]] = []
    search_path = docs_dir / "assets" / "search_data.json"
    if search_path.exists():
        sd = json.loads(search_path.read_text(encoding="utf-8"))
        folder_map = {
            "p": "igracki",
            "t": "timovi",
            "r": "sudii",
            "c": "natprevaruvanja",
            "s": "stadioni",
            "f": "staff",
        }
        for item in sd.get("items", []):
            if isinstance(item, list) and len(item) >= 2:
                typ, eid = item[0], item[1]
                folder = folder_map.get(typ)
                if folder:
                    target = f"{folder}/{eid}.html"
                    if target not in file_set:
                        broken_search_targets.append({"type": typ, "id": str(eid), "target": target})

    # Summarize broken links by target
    broken_html_by_target = collections.Counter(x["target"] for x in broken_html_links)
    broken_json_by_target = collections.Counter(x["target"] for x in broken_json_links)

    manifest = {
        "total_files": len(all_files),
        "total_html": sum(1 for r in all_files if r.endswith(".html")),
        "total_bytes": sum(v["bytes"] for v in files_entry.values()),
        "counts_by_section": dict(sorted(counts.items())),
        "broken_links_summary": {
            "html_href_total": len(broken_html_links),
            "html_href_unique_targets": len(broken_html_by_target),
            "html_href_by_target": dict(broken_html_by_target.most_common()),
            "json_links_total": len(broken_json_links),
            "json_links_unique_targets": len(broken_json_by_target),
            "json_links_by_target": dict(broken_json_by_target.most_common()),
            "search_data_missing_total": len(broken_search_targets),
            "search_data_missing_sample": broken_search_targets[:25],
        },
        "files": files_entry,
    }
    out_path.parent.mkdir(parents=True, exist_ok=True)
    out_path.write_text(json.dumps(manifest, ensure_ascii=False, indent=2), encoding="utf-8")
    return manifest


def compare_manifests(path1: Path, path2: Path, mode: str) -> int:
    m1 = json.loads(path1.read_text(encoding="utf-8"))
    m2 = json.loads(path2.read_text(encoding="utf-8"))
    f1, f2 = m1["files"], m2["files"]
    k1, k2 = set(f1), set(f2)
    only1 = sorted(k1 - k2)
    only2 = sorted(k2 - k1)
    key = "raw_sha256" if mode == "raw" else "dom_sha256"
    diffs = [k for k in sorted(k1 & k2) if f1[k][key] != f2[k][key]]
    print(f"Compare ({mode}): total1={len(k1)} total2={len(k2)} only1={len(only1)} only2={len(only2)} diffs={len(diffs)}")
    if only1:
        print("  Only in 1 (first 10):", only1[:10])
    if only2:
        print("  Only in 2 (first 10):", only2[:10])
    if diffs:
        print("  Diffs (first 20):", diffs[:20])
    return 0 if (not only1 and not only2 and not diffs) else 1


def main() -> int:
    ap = argparse.ArgumentParser()
    ap.add_argument("--docs", type=Path, help="docs/ directory to index")
    ap.add_argument("--out", type=Path, help="output manifest.json path")
    ap.add_argument("--compare", nargs=2, type=Path, metavar=("M1", "M2"), help="compare two manifests")
    ap.add_argument("--mode", choices=("raw", "dom"), default="raw")
    args = ap.parse_args()

    if args.compare:
        return compare_manifests(args.compare[0], args.compare[1], args.mode)
    if not args.docs or not args.out:
        ap.error("--docs and --out are required unless --compare is used")
    m = build_manifest(args.docs, args.out)
    print(f"Manifest written: {args.out}")
    print(f"  Files: {m['total_files']} (HTML: {m['total_html']}, {m['total_bytes'] / (1024*1024):.1f} MB)")
    print(f"  Sections: {m['counts_by_section']}")
    bs = m["broken_links_summary"]
    print(f"  Broken links: HTML href={bs['html_href_total']} ({bs['html_href_unique_targets']} targets), "
          f"JSON={bs['json_links_total']} ({bs['json_links_unique_targets']} targets), "
          f"search_data={bs['search_data_missing_total']}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
