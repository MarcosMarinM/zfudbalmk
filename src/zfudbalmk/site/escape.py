"""HTML escaping, JSON serialization, and whitespace compaction matching R htmltools/jsonlite."""
from __future__ import annotations

import json
import math
import re
from datetime import date, datetime
from typing import Any

_RE_RAW_TAG = re.compile(r"(?is)<(script|style|pre|textarea)\b[^>]*>.*?</\1>")
_RE_LINE_LEAD = re.compile(r"(?m)^[ \t]+")
_RE_MULTI_NL = re.compile(r"\n{2,}")


def escape_html_text(val: Any) -> str:
    """Escape text content matching htmltools::htmlEscape(x, attribute = FALSE)."""
    if val is None:
        return ""
    s = str(val)
    if "&" in s:
        s = s.replace("&", "&amp;")
    if "<" in s:
        s = s.replace("<", "&lt;")
    if ">" in s:
        s = s.replace(">", "&gt;")
    return s


def escape_html_attr(val: Any) -> str:
    """Escape HTML attribute value matching htmltools::htmlEscape(x, attribute = TRUE)."""
    if val is None:
        return ""
    s = escape_html_text(val)
    if '"' in s:
        s = s.replace('"', "&quot;")
    if "'" in s:
        s = s.replace("'", "&#39;")
    return s


def _normalize_for_json(obj: Any, *, digits: int | None = 4) -> Any:
    if obj is None or isinstance(obj, (bool, str, int)):
        return obj
    if isinstance(obj, float):
        if math.isnan(obj) or math.isinf(obj):
            return None
        if obj.is_integer():
            return int(obj)
        if digits is not None:
            return round(obj, digits)
        return obj
    if isinstance(obj, datetime):
        return obj.isoformat()
    if isinstance(obj, date):
        return obj.isoformat()
    if isinstance(obj, dict):
        return {str(k): _normalize_for_json(v, digits=digits) for k, v in obj.items()}
    if isinstance(obj, (list, tuple)):
        return [_normalize_for_json(v, digits=digits) for v in obj]
    return str(obj)


def json_dumps_r(obj: Any, *, digits: int | None = 4) -> str:
    """Serialize to compact JSON matching jsonlite::toJSON(..., auto_unbox = TRUE)."""
    norm = _normalize_for_json(obj, digits=digits)
    return json.dumps(norm, ensure_ascii=False, separators=(",", ":"))


def compact_html_whitespace(html_str: str) -> str:
    """Exact port of R/13_html_generation.R::compact_html_whitespace (L149-185)."""
    if not html_str:
        return html_str

    def _clean_chunk(ch: str) -> str:
        ch = _RE_LINE_LEAD.sub("", ch)
        return _RE_MULTI_NL.sub("\n", ch)

    parts: list[str] = []
    pos = 0
    for m in _RE_RAW_TAG.finditer(html_str):
        st, en = m.span()
        if st > pos:
            parts.append(_clean_chunk(html_str[pos:st]))
        parts.append(html_str[st:en])
        pos = en
    if pos < len(html_str):
        parts.append(_clean_chunk(html_str[pos:]))
    return "".join(parts)
