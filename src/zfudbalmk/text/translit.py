"""Cyrillic <-> Latin transliteration helpers matching R/08_functions.R and R/10_data_processing.R."""
from __future__ import annotations

import re
from functools import lru_cache

MAP_CYR_TO_LAT_DIACRITICS: dict[str, str] = {
    "\u0430": "a",
    "\u0431": "b",
    "\u0432": "v",
    "\u0433": "g",
    "\u0434": "d",
    "\u0453": "gj",
    "\u0435": "e",
    "\u0436": "\u017e",  # ž
    "\u0437": "z",
    "\u0455": "dz",
    "\u0438": "i",
    "\u0458": "j",
    "\u043a": "k",
    "\u043b": "l",
    "\u0459": "lj",
    "\u043c": "m",
    "\u043d": "n",
    "\u045a": "nj",
    "\u043e": "o",
    "\u043f": "p",
    "\u0440": "r",
    "\u0441": "s",
    "\u0442": "t",
    "\u045c": "kj",
    "\u0443": "u",
    "\u0444": "f",
    "\u0445": "h",
    "\u0446": "c",
    "\u0447": "\u010d",  # č
    "\u045f": "d\u017e",  # dž
    "\u0448": "\u0161",  # š
}

_CYR_TO_LAT_TABLE = str.maketrans(MAP_CYR_TO_LAT_DIACRITICS)

_RE_IS_LATIN = re.compile(r"[A-Za-z\u00C0-\u017F]")
# Matches R's `(?<=[[:alpha:]]{2}-)[[:lower:]]` (letters only, excluding digits/underscore).
_RE_HYPHEN_CAP = re.compile(r"(?<=[^\W\d_]{2}-)[^\W\d_]")

_PIPELINE_DIGRAPHS: tuple[tuple[str, str], ...] = (
    ("zh", "\u0436"),
    ("sh", "\u0448"),
    ("ch", "\u0447"),
    ("nj", "\u045a"),
    ("lj", "\u0459"),
    ("kj", "\u045c"),
    ("gj", "\u0453"),
    ("dz", "\u0455"),
    ("dj", "\u045f"),
)

_PIPELINE_SIMPLE_TABLE = str.maketrans(
    {
        "a": "\u0430",
        "b": "\u0431",
        "c": "\u0446",
        "d": "\u0434",
        "e": "\u0435",
        "f": "\u0444",
        "g": "\u0433",
        "h": "\u0445",
        "i": "\u0438",
        "j": "\u0458",
        "k": "\u043a",
        "l": "\u043b",
        "m": "\u043c",
        "n": "\u043d",
        "o": "\u043e",
        "p": "\u043f",
        "r": "\u0440",
        "s": "\u0441",
        "t": "\u0442",
        "u": "\u0443",
        "v": "\u0432",
        "z": "\u0437",
        "w": "\u0432",
        "q": "\u043a",
        "x": "\u043a\u0441",
        "y": "\u0458",
        "\u010d": "\u0447",  # č -> ч
        "\u0161": "\u0448",  # š -> ш
        "\u017e": "\u0436",  # ž -> ж
        "\u0111": "\u0453",  # đ -> ѓ
        "\u0107": "\u045c",  # ć -> ќ
        "\u00e7": "\u0447",  # ç -> ч
    }
)


@lru_cache(maxsize=16384)
def is_latin(text: str | None) -> bool:
    """Exact port of R/10_data_processing.R::is_latin (L33-39)."""
    if text is None or text == "":
        return False
    return bool(_RE_IS_LATIN.search(text))


def _upper_if_lower(match: re.Match[str]) -> str:
    ch = match.group(0)
    return ch.upper() if ch.islower() else ch


@lru_cache(maxsize=16384)
def latin_to_cyrillic_pipeline(text: str | None) -> str | None:
    """Exact port of R/10_data_processing.R::latin_to_cyrillic (L41-64)."""
    if text is None or text.strip() == "":
        return text
    s = text.lower()
    for src, dst in _PIPELINE_DIGRAPHS:
        s = s.replace(src, dst)
    s = s.translate(_PIPELINE_SIMPLE_TABLE)
    parts = s.split(" ")
    res = " ".join((p[0].upper() + p[1:]) if p else "" for p in parts)
    return _RE_HYPHEN_CAP.sub(_upper_if_lower, res)


# ICU UAX #29 word-boundary title-casing: MidLetter / MidNumLet characters
# ('.', "'", '’', ':') between alphanumeric runs stay inside the same word,
# while hyphens/spaces/punctuation start a new word.
_RE_WORD_TITLE = re.compile(r"[^\W_]+(?:[.':\u2019][^\W_]+)*")


def icu_title_case(text: str) -> str:
    """Title-case string matching stringr::str_to_title (ICU default locale)."""
    if not text:
        return text

    def _cap_word(m: re.Match[str]) -> str:
        word = m.group(0)
        first = word[0]
        if first.isalpha():
            return first.upper() + word[1:].lower()
        return word.lower()

    return _RE_WORD_TITLE.sub(_cap_word, text)


def cyr_to_lat_diacritics(text: str | None) -> str | None:
    """Match `stringr::str_to_title(str_replace_all(tolower(x), MAP_CYR_TO_LAT_DIACRITICS))`."""
    if text is None:
        return None
    trans = text.replace("\u0130", "i").lower().translate(_CYR_TO_LAT_TABLE)
    return icu_title_case(trans)
