"""Deterministic HTML DOM normalizer and semantic diffing for R vs Python parity."""

from __future__ import annotations

import hashlib
import json
import re
from dataclasses import dataclass, field
from html.parser import HTMLParser
from typing import Any

VOID_TAGS = frozenset(
    {
        "area",
        "base",
        "br",
        "col",
        "embed",
        "hr",
        "img",
        "input",
        "link",
        "meta",
        "param",
        "source",
        "track",
        "wbr",
    }
)
RAW_TAGS = frozenset({"script", "style", "pre", "textarea"})
JSON_DATA_ATTRS = frozenset(
    {
        "data-page-title",
        "data-search-results-title",
        "data-no-search-results-msg",
        "data-search-prompt-msg",
        "data-search-close-label",
        "data-placeholders",
    }
)

RE_WS = re.compile(r"\s+")
RE_BUILD_META_SRC = re.compile(r"^(?:\.\.?/)?assets/build-meta\.js$")

# Approved Decision D2 broken targets from R golden snapshot
D2_BROKEN_MATCH_HREFS = frozenset({"../natprevari/9950208.html", "natprevari/9950208.html"})
D2_BROKEN_STADIUM_HREFS = frozenset(
    {"../stadioni/gradski_stadion_kumanovo.html", "stadioni/gradski_stadion_kumanovo.html"}
)
RE_D2_BROKEN_CUP_LINK = re.compile(r"^kup_na_rm_[^/]+_(?:disciplinska|golmanki)\.html$")


def canonicalize_json_str(raw: str) -> str:
    try:
        parsed = json.loads(raw)
        return json.dumps(parsed, ensure_ascii=False, sort_keys=True, separators=(",", ":"))
    except (ValueError, TypeError):
        return raw.strip()


class DOMNormalizer(HTMLParser):
    """Deterministic HTML normalizer compatible with ``tools/r_export/build_manifest.py``.

    Options:
      - ``strip_build_meta``: ignores ``<script defer src="...assets/build-meta.js"></script>``
        (Approved Decision D1) and records ``has_build_meta_script``.
      - ``normalize_d2``: unwraps links to the approved D2 broken targets and strips
        broken ``kup_na_rm_*_{disciplinska,golmanki}.html`` links in ``competition-hub-data``.
    """

    def __init__(
        self,
        *,
        strip_build_meta: bool = True,
        normalize_d2: bool = False,
    ) -> None:
        super().__init__(convert_charrefs=True)
        self.strip_build_meta = strip_build_meta
        self.normalize_d2 = normalize_d2

        self.tokens: list[str] = []
        self._raw_stack: list[tuple[str, bool, bool]] = []  # (tag, is_json, skip)
        self._raw_buf: list[str] = []
        self._skip_time_depth = 0
        self._skip_d2_anchor_stack: list[str] = []
        self._in_d2_cancelled_tr = False
        self._in_d2_sp_result = False
        self._d2_sp_result_depth = 0

        self.json_scripts: dict[str, Any] = {}
        self._cur_script_id: str | None = None
        self.has_build_meta_script: bool = False
        self.d2_adjustments: list[str] = []
        self.lang_spans: dict[str, int] = {"mk": 0, "sq": 0, "es": 0, "en": 0}

    def handle_decl(self, decl: str) -> None:
        self.tokens.append(f"<!{decl.strip().upper()}>")

    def handle_starttag(self, tag: str, attrs: list[tuple[str, str | None]]) -> None:
        t = tag.lower()
        attr_map = {k.lower(): ("" if v is None else v) for k, v in attrs}

        # Track 4-language spans
        if t == "span":
            cls = attr_map.get("class", "")
            for tok in cls.split():
                if tok.startswith("lang-"):
                    code = tok[5:]
                    if code in self.lang_spans:
                        self.lang_spans[code] += 1

        # Approved Decision D1: build-meta.js external timestamp loader
        if (
            self.strip_build_meta
            and t == "script"
            and RE_BUILD_META_SRC.match(attr_map.get("src", ""))
        ):
            self.has_build_meta_script = True
            self._raw_stack.append((t, False, True))
            self._raw_buf = []
            return

        # Approved Decision D2.1: staff/player rows referencing cancelled match 9950208
        # R emitted <tr class="sp-clickable-row" data-href="../natprevari/9950208.html">
        # with <a href="../natprevari/9950208.html" class="sp-match-cell sp-match-link"> and "NA-NA";
        # Python fixes the broken 404 by emitting <tr class="sp-match-row-cancelled"> with
        # <span class="sp-match-cell"> and match_cancelled spans.
        if self.normalize_d2 and t == "tr":
            if attr_map.get("data-href") in D2_BROKEN_MATCH_HREFS:
                attr_map.pop("data-href", None)
                attr_map["class"] = "sp-match-row-cancelled"
                self._in_d2_cancelled_tr = True
                self.d2_adjustments.append("d2_cancelled_tr_9950208")
            elif attr_map.get("class") == "sp-match-row-cancelled":
                self._in_d2_cancelled_tr = True

        if self.normalize_d2 and self._in_d2_cancelled_tr:
            if t == "a" and attr_map.get("href") in D2_BROKEN_MATCH_HREFS:
                if "sp-match-cell" in attr_map.get("class", ""):
                    attr_map.pop("href", None)
                    attr_map["class"] = "sp-match-cell"
                    t = "span"
                    self._skip_d2_anchor_stack.append("to_span")
                    self.d2_adjustments.append("d2_a_to_span_9950208")
                else:
                    self._skip_d2_anchor_stack.append("unwrap")
                    self.d2_adjustments.append(f"unwrap_a:{attr_map.get('href')}")
                    return
            elif t == "a":
                self._skip_d2_anchor_stack.append("keep")
            elif t == "span" and attr_map.get("class") == "sp-result":
                self._in_d2_sp_result = True
                self._d2_sp_result_depth = 1
                self.tokens.append('<span class="sp-result">')
                self.tokens.append("__D2_CANCELLED_RESULT__")
                return
            elif self._in_d2_sp_result:
                self._d2_sp_result_depth += 1
                return

        # Approved Decision D2: unwrap broken <a href="../natprevari/9950208.html">
        # and <a href="../stadioni/gradski_stadion_kumanovo.html">
        if self.normalize_d2 and t == "a" and not self._in_d2_cancelled_tr:
            href = attr_map.get("href", "")
            if href in D2_BROKEN_MATCH_HREFS or href in D2_BROKEN_STADIUM_HREFS:
                self._skip_d2_anchor_stack.append("unwrap")
                self.d2_adjustments.append(f"unwrap_a:{href}")
                return
            self._skip_d2_anchor_stack.append("keep")

        if t == "time" and attr_map.get("id") == "site-last-updated":
            self._skip_time_depth += 1
            attr_map["datetime"] = "__NORMALIZED_TS__"

        norm_attrs: list[str] = []
        for k in sorted(attr_map):
            v = attr_map[k]
            if k in JSON_DATA_ATTRS:
                v = canonicalize_json_str(v)
            norm_attrs.append(f"{k}={json.dumps(v, ensure_ascii=False)}")
        self.tokens.append(f"<{t}" + (" " + " ".join(norm_attrs) if norm_attrs else "") + ">")

        if t in RAW_TAGS:
            is_json = t == "script" and attr_map.get("type", "").lower() == "application/json"
            self._raw_stack.append((t, is_json, False))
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
            _, is_json, skip = self._raw_stack.pop()
            content = "".join(self._raw_buf)
            self._raw_buf = []
            if skip:
                return
            if is_json:
                parsed: Any = None
                try:
                    parsed = json.loads(content)
                except (ValueError, TypeError):
                    parsed = None
                if (
                    self.normalize_d2
                    and self._cur_script_id == "competition-hub-data"
                    and isinstance(parsed, dict)
                ):
                    links = parsed.get("links")
                    if isinstance(links, dict):
                        for lk in ("tarjetas", "sanciones", "porteras"):
                            val = links.get(lk)
                            if isinstance(val, str) and RE_D2_BROKEN_CUP_LINK.match(val):
                                links[lk] = None
                                self.d2_adjustments.append(f"hub_link:{lk}:{val}")
                if parsed is not None:
                    canon = json.dumps(
                        parsed, ensure_ascii=False, sort_keys=True, separators=(",", ":")
                    )
                    if self._cur_script_id:
                        self.json_scripts[self._cur_script_id] = parsed
                else:
                    canon = content.strip()
                self.tokens.append(canon)
                self._cur_script_id = None
            else:
                self.tokens.append(content.strip())

        if self.normalize_d2 and self._in_d2_sp_result:
            self._d2_sp_result_depth -= 1
            if self._d2_sp_result_depth == 0:
                self._in_d2_sp_result = False
                self.tokens.append("</span>")
            return

        if self.normalize_d2 and t == "tr" and self._in_d2_cancelled_tr:
            self._in_d2_cancelled_tr = False

        if self.normalize_d2 and t == "a" and self._skip_d2_anchor_stack:
            mode = self._skip_d2_anchor_stack.pop()
            if mode == "unwrap":
                return
            if mode == "to_span":
                self.tokens.append("</span>")
                return

        if t == "time" and self._skip_time_depth > 0:
            self._skip_time_depth -= 1

        if t not in VOID_TAGS:
            self.tokens.append(f"</{t}>")

    def handle_data(self, data: str) -> None:
        if self.normalize_d2 and self._in_d2_sp_result:
            return
        if self._raw_stack:
            if not self._raw_stack[-1][2]:
                self._raw_buf.append(data)
            return
        if self._skip_time_depth > 0:
            # With D1, #site-last-updated is empty in HTML (populated by build-meta.js)
            # and has timestamp text in R golden HTML; omit inner text in both so they match.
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


def normalize_html(
    html_text: str,
    *,
    strip_build_meta: bool = True,
    normalize_d2: bool = False,
) -> DOMNormalizer:
    norm = DOMNormalizer(strip_build_meta=strip_build_meta, normalize_d2=normalize_d2)
    norm.feed(html_text)
    norm.close()
    return norm


def diff_json_values(
    expected: Any,
    actual: Any,
    path: str = "$",
    *,
    max_diffs: int = 10,
) -> list[str]:
    """Return human-readable paths where two JSON structures diverge."""
    diffs: list[str] = []

    def _walk(a: Any, b: Any, p: str) -> None:
        if len(diffs) >= max_diffs:
            return
        if type(a) is not type(b):
            # Allow int vs float equality if numerically identical (e.g. 1 vs 1.0)
            if (
                isinstance(a, (int, float))
                and isinstance(b, (int, float))
                and not isinstance(a, bool)
                and not isinstance(b, bool)
                and a == b
            ):
                return
            diffs.append(f"{p}: type {type(a).__name__} ({a!r}) != {type(b).__name__} ({b!r})")
            return
        if isinstance(a, dict):
            ka = set(a.keys())
            kb = set(b.keys())
            for k in sorted(ka - kb):
                if len(diffs) >= max_diffs:
                    return
                diffs.append(f"{p}.{k}: missing in candidate (golden={a[k]!r})")
            for k in sorted(kb - ka):
                if len(diffs) >= max_diffs:
                    return
                diffs.append(f"{p}.{k}: extra in candidate ({b[k]!r})")
            for k in sorted(ka & kb):
                _walk(a[k], b[k], f"{p}.{k}")
        elif isinstance(a, list):
            if len(a) != len(b):
                diffs.append(f"{p}: len {len(a)} != {len(b)}")
            for i in range(min(len(a), len(b))):
                _walk(a[i], b[i], f"{p}[{i}]")
        else:
            if a != b:
                sa = repr(a)
                sb = repr(b)
                if len(sa) > 120:
                    sa = sa[:120] + "..."
                if len(sb) > 120:
                    sb = sb[:120] + "..."
                diffs.append(f"{p}: {sa} != {sb}")

    _walk(expected, actual, path)
    return diffs


@dataclass
class PageDiff:
    rel_path: str
    strict_match: bool
    approved_match: bool
    d1_used: bool = False
    d2_adjustments: list[str] = field(default_factory=list)
    first_diff_index: int | None = None
    golden_context: list[str] = field(default_factory=list)
    candidate_context: list[str] = field(default_factory=list)
    json_diffs: dict[str, list[str]] = field(default_factory=dict)
    lang_span_mismatch: dict[str, tuple[int, int]] = field(default_factory=dict)


def compare_html_pages(
    rel_path: str,
    golden_html: str,
    candidate_html: str,
) -> PageDiff:
    """Compare one HTML page against R golden, distinguishing approved D1/D2 deviations."""
    g_strict = normalize_html(golden_html, strip_build_meta=True, normalize_d2=False)
    c_strict = normalize_html(candidate_html, strip_build_meta=True, normalize_d2=False)

    strict_match = g_strict.tokens == c_strict.tokens
    d1_used = c_strict.has_build_meta_script

    lang_mismatch: dict[str, tuple[int, int]] = {}
    for lang in ("mk", "sq", "es", "en"):
        if g_strict.lang_spans[lang] != c_strict.lang_spans[lang]:
            lang_mismatch[lang] = (g_strict.lang_spans[lang], c_strict.lang_spans[lang])

    if strict_match:
        return PageDiff(
            rel_path=rel_path,
            strict_match=True,
            approved_match=True,
            d1_used=d1_used,
            lang_span_mismatch=lang_mismatch,
        )

    # Check whether the ONLY difference is an approved D2 404-fix
    g_d2 = normalize_html(golden_html, strip_build_meta=True, normalize_d2=True)
    c_d2 = normalize_html(candidate_html, strip_build_meta=True, normalize_d2=True)
    approved_match = g_d2.tokens == c_d2.tokens

    if approved_match:
        return PageDiff(
            rel_path=rel_path,
            strict_match=False,
            approved_match=True,
            d1_used=d1_used,
            d2_adjustments=g_d2.d2_adjustments + c_d2.d2_adjustments,
            lang_span_mismatch=lang_mismatch,
        )

    # Unexpected diff: locate first differing token + JSON diffs
    gt, ct = g_d2.tokens, c_d2.tokens
    first_idx = 0
    lim = min(len(gt), len(ct))
    while first_idx < lim and gt[first_idx] == ct[first_idx]:
        first_idx += 1

    lo = max(0, first_idx - 2)
    hi_g = min(len(gt), first_idx + 4)
    hi_c = min(len(ct), first_idx + 4)

    def _clip(tok: str) -> str:
        return tok if len(tok) <= 220 else tok[:220] + f"...({len(tok)} chars)"

    json_diffs: dict[str, list[str]] = {}
    all_script_ids = sorted(set(g_d2.json_scripts) | set(c_d2.json_scripts))
    for sid in all_script_ids:
        if sid not in g_d2.json_scripts:
            json_diffs[sid] = ["extra JSON script in candidate"]
        elif sid not in c_d2.json_scripts:
            json_diffs[sid] = ["missing JSON script in candidate"]
        else:
            jd = diff_json_values(g_d2.json_scripts[sid], c_d2.json_scripts[sid])
            if jd:
                json_diffs[sid] = jd

    return PageDiff(
        rel_path=rel_path,
        strict_match=False,
        approved_match=False,
        d1_used=d1_used,
        d2_adjustments=g_d2.d2_adjustments + c_d2.d2_adjustments,
        first_diff_index=first_idx,
        golden_context=[_clip(t) for t in gt[lo:hi_g]],
        candidate_context=[_clip(t) for t in ct[lo:hi_c]],
        json_diffs=json_diffs,
        lang_span_mismatch=lang_mismatch,
    )
