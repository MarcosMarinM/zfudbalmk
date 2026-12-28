"""Macedonian (mk) ICU-compatible collation matching stringr::str_sort(locale='mk')."""
from __future__ import annotations

import unicodedata
from collections.abc import Iterable

# Official Macedonian Cyrillic alphabet order (ICU locale `mk`):
# А Б В Г Д Ѓ Е Ж З Ѕ И Ј К Л Љ М Н Њ О П Р С Т Ќ У Ф Х Ц Ч Џ Ш
_MK_ALPHABET = (
    "\u0430\u0431\u0432\u0433\u0434\u0453\u0435\u0436\u0437\u0455"
    "\u0438\u0458\u043a\u043b\u0459\u043c\u043d\u045a\u043e\u043f"
    "\u0440\u0441\u0442\u045c\u0443\u0444\u0445\u0446\u0447\u045f\u0448"
)

# Primary weight buckets following ICU UCA for `mk`:
# 0: whitespace & punctuation (space < hyphen < other punct)
# 1: digits ('0'..'9')
# 2: Latin letters ('a'..'z', with diacritics folded to base letter for primary weight)
# 3: Macedonian Cyrillic letters in exact `mk` order (plus fallback Cyrillic)
# 4: other codepoints
_PRIMARY_MAP: dict[str, tuple[int, int]] = {}

# Whitespace & common punctuation
_PUNCT_ORDER = " \t\n\r-–—_.,;:!?/'\"()[]{}"
for _idx, _ch in enumerate(_PUNCT_ORDER):
    _PRIMARY_MAP[_ch] = (0, _idx)

# Digits
for _idx, _ch in enumerate("0123456789"):
    _PRIMARY_MAP[_ch] = (1, _idx)

# Latin base letters
for _idx, _ch in enumerate("abcdefghijklmnopqrstuvwxyz"):
    _PRIMARY_MAP[_ch] = (2, _idx)

# Macedonian Cyrillic letters
for _idx, _ch in enumerate(_MK_ALPHABET):
    _PRIMARY_MAP[_ch] = (3, _idx * 2)

# Extra non-Macedonian Cyrillic letters positioned relative to UCA Cyrillic weights
_EXTRA_CYR: dict[str, int] = {
    "\u0451": 6 * 2 + 1,   # ё after е
    "\u0452": 5 * 2 + 1,   # ђ near ѓ
    "\u0439": 10 * 2 + 1,  # й after и
    "\u045b": 23 * 2 + 1,  # ћ near ќ
    "\u0449": 30 * 2 + 1,  # щ after ш
    "\u044a": 31 * 2,      # ъ
    "\u044b": 32 * 2,      # ы
    "\u044c": 33 * 2,      # ь
    "\u044d": 34 * 2,      # э
    "\u044e": 35 * 2,      # ю
    "\u044f": 36 * 2,      # я
}
for _ch, _w in _EXTRA_CYR.items():
    _PRIMARY_MAP[_ch] = (3, _w)


def _char_weights(ch: str) -> tuple[tuple[int, int], int, int]:
    low = ch.lower()
    # Tertiary: lowercase (0) before uppercase (1) per UCA default
    tert = 1 if ch != low else 0
    w = _PRIMARY_MAP.get(low)
    if w is not None:
        return w, 0, tert
    # Decompose accented Latin/other letters for primary/secondary weights
    decomp = unicodedata.normalize("NFD", low)
    if decomp:
        base = decomp[0]
        bw = _PRIMARY_MAP.get(base)
        if bw is not None:
            sec = ord(decomp[1]) if len(decomp) > 1 else 0
            return bw, sec, tert
    cat = unicodedata.category(ch)
    if cat.startswith(("Z", "P", "S")):
        return (0, 1000 + ord(low)), 0, tert
    return (4, ord(low)), 0, tert


def mk_sort_key(text: str) -> tuple[list[tuple[int, int]], list[int], list[int], str]:
    """Multi-level UCA-style sort key for Macedonian (`locale='mk'`)."""
    primary: list[tuple[int, int]] = []
    secondary: list[int] = []
    tertiary: list[int] = []
    for ch in text:
        p, s, t = _char_weights(ch)
        primary.append(p)
        secondary.append(s)
        tertiary.append(t)
    return (primary, secondary, tertiary, text)


def sort_mk(items: Iterable[str]) -> list[str]:
    """Sort strings according to Macedonian (`mk`) collation."""
    return sorted(items, key=mk_sort_key)


# ICU CLDR root collation (DUCET) used by base R `sort()`, `split()`, and `<`
# under `C.UTF-8` with ICU: unlike `mk`, `Ѓ` decomposes to `Г + acute` (before `Д`)
# and `Ќ` decomposes to `К + acute` (after `К`, before `Л`).
_UCA_ROOT_CYR = (
    "\u0430\u0431\u0432\u0433\u0434\u0435\u0436\u0437\u0455"
    "\u0438\u0458\u043a\u043b\u0459\u043c\u043d\u045a\u043e\u043f"
    "\u0440\u0441\u0442\u0443\u0444\u0445\u0446\u0447\u045f\u0448"
)
_UCA_ROOT_MAP: dict[str, tuple[int, int]] = {}
for _idx, _ch in enumerate(_PUNCT_ORDER):
    _UCA_ROOT_MAP[_ch] = (0, _idx)
for _idx, _ch in enumerate("0123456789"):
    _UCA_ROOT_MAP[_ch] = (1, _idx)
for _idx, _ch in enumerate("abcdefghijklmnopqrstuvwxyz"):
    _UCA_ROOT_MAP[_ch] = (2, _idx)
for _idx, _ch in enumerate(_UCA_ROOT_CYR):
    _UCA_ROOT_MAP[_ch] = (3, _idx * 2)
for _ch, _w in _EXTRA_CYR.items():
    if _ch not in _UCA_ROOT_MAP:
        _UCA_ROOT_MAP[_ch] = (3, _w)


def uca_root_sort_key(text: str) -> tuple[list[tuple[int, int]], list[int], list[int], str]:
    """ICU CLDR root (DUCET) sort key matching base R `sort()` / `split()` / `<`."""
    primary: list[tuple[int, int]] = []
    secondary: list[int] = []
    tertiary: list[int] = []
    for ch in text:
        low = ch.lower()
        tert = 1 if ch != low else 0
        decomp = unicodedata.normalize("NFD", low)
        base = decomp[0] if decomp else low
        w = _UCA_ROOT_MAP.get(base)
        if w is None:
            cat = unicodedata.category(ch)
            w = (0, 1000 + ord(base)) if cat.startswith(("Z", "P", "S")) else (4, ord(base))
        sec = ord(decomp[1]) if len(decomp) > 1 else 0
        primary.append(w)
        secondary.append(sec)
        tertiary.append(tert)
    return (primary, secondary, tertiary, text)
