"""Transliteration and minute parsing helpers matching scrape.R."""
from __future__ import annotations

import re

_DIGRAPH_MAP: tuple[tuple[str, str], ...] = (
    ("zh", "ж"),
    ("sh", "ш"),
    ("ch", "ч"),
    ("nj", "њ"),
    ("lj", "љ"),
    ("kj", "ќ"),
    ("gj", "ѓ"),
    ("dz", "ѕ"),
    ("dj", "џ"),
)

_SIMPLE_MAP: tuple[tuple[str, str], ...] = (
    ("a", "а"),
    ("b", "б"),
    ("c", "ц"),
    ("d", "д"),
    ("e", "е"),
    ("f", "ф"),
    ("g", "г"),
    ("h", "х"),
    ("i", "и"),
    ("j", "ј"),
    ("k", "к"),
    ("l", "л"),
    ("m", "м"),
    ("n", "н"),
    ("o", "о"),
    ("p", "п"),
    ("r", "р"),
    ("s", "с"),
    ("t", "т"),
    ("u", "у"),
    ("v", "в"),
    ("z", "з"),
    ("w", "в"),
    ("q", "к"),
    ("x", "кс"),
    ("y", "ј"),
    ("\u010d", "\u0447"),  # č -> ч
    ("\u0161", "\u0448"),  # š -> ш
    ("\u017e", "\u0436"),  # ž -> ж
    ("\u0111", "\u0453"),  # đ -> ѓ
    ("\u0107", "\u045c"),  # ć -> ќ
    ("\u00e7", "\u0447"),  # ç -> ч
)

# Matches R's `(?<=[[:alpha:]]{2}-)[[:lower:]]` (letters only, excluding digits/underscore).
_RE_HYPHEN_CAP = re.compile(r"(?<=[^\W\d_]{2}-)[^\W\d_]")


def _upper_match(m: re.Match[str]) -> str:
    ch = m.group(0)
    return ch.upper() if ch.islower() else ch


def latin_to_cyrillic_scrape(text: str | None) -> str | None:
    """Exact port of scrape.R::latin_to_cyrillic (L48-79)."""
    if text is None or text == "":
        return text
    txt = text.lower()
    for src, dst in _DIGRAPH_MAP:
        txt = txt.replace(src, dst)
    for src, dst in _SIMPLE_MAP:
        txt = txt.replace(src, dst)
    partes = [p for p in txt.split(" ") if p != ""]
    if not partes:
        return ""
    res = " ".join(p[0].upper() + p[1:] for p in partes)
    return _RE_HYPHEN_CAP.sub(_upper_match, res)


def parsear_minuto_web(minuto_str: str | int | None) -> int | None:
    """Exact port of scrape.R::parsear_minuto_web (L84-98).

    Encodes stoppage time as concatenated integers (e.g. "90+5" -> 905, "120+2" -> 1202).
    """
    if minuto_str is None:
        return None
    s = str(minuto_str)
    if s == "":
        return None
    # R's str_remove(x, "'") removes the first single quote, then str_trim()
    m = s.replace("'", "", 1).strip()
    if "+" in m:
        parts = m.split("+")
        if len(parts) == 2:
            try:
                return int(parts[0] + parts[1])
            except ValueError:
                return None
    try:
        return int(m)
    except ValueError:
        return None
