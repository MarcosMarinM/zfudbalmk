"""Name normalization and reordering helpers."""
from __future__ import annotations

import re
from functools import lru_cache

_RE_WHITESPACE = re.compile(r"\s+")
_RE_MK_SURNAME_SUFFIX = re.compile(
    r"(?:ска|ски|ова|ева|ов|ев|иќ|ич|енко)$",
    re.IGNORECASE,
)
_GIVEN_NAME_EXCEPTIONS: frozenset[str] = frozenset({"љубов", "јаков"})


def _looks_like_surname(word: str) -> bool:
    w = word.strip(".,-").lower()
    if not w or w in _GIVEN_NAME_EXCEPTIONS:
        return False
    return bool(_RE_MK_SURNAME_SUFFIX.search(w))


@lru_cache(maxsize=16384)
def str_squish(text: str | None) -> str | None:
    """Strip leading/trailing whitespace and collapse internal whitespace runs."""
    if text is None:
        return None
    return " ".join(text.split())


@lru_cache(maxsize=16384)
def normalize_for_join(text: str | None) -> str | None:
    """Lowercase and normalize NBSP and whitespace for dictionary joins."""
    if text is None:
        return None
    return " ".join(text.replace("\u00A0", " ").split()).lower()


@lru_cache(maxsize=16384)
def reordenar_nombre_idempotente(nombre: str | None) -> str | None:
    """Convert FFM `SURNAME FIRST` format into `FIRST SURNAME`.

    Handles 3+ word names intelligently:
    - `SURNAME FIRST1 FIRST2` (e.g. `Цветкоска Ана Марија`, `Марковска Симона Јована`,
      `Зврлевска Јана Љуба`) -> `FIRST1 FIRST2 SURNAME` when the first token has a
      Macedonian/Slavic surname suffix and the second token does not.
    - `SURNAME1 SURNAME2 FIRST` (e.g. `Ѓорѓиоска Блажеска Јована`,
      `Соклевска Илиевски Елена`, `Поп Костов Илија`) -> `FIRST SURNAME1 SURNAME2`.
    """
    if nombre is None or not _RE_WHITESPACE.search(nombre):
        return nombre
    palabras = _RE_WHITESPACE.split(nombre)
    if len(palabras) == 2:
        return f"{palabras[1]} {palabras[0]}"
    if _looks_like_surname(palabras[0]) and not _looks_like_surname(palabras[1]):
        return f"{' '.join(palabras[1:])} {palabras[0]}"
    primer_nombre = palabras[-1]
    apellido = " ".join(palabras[:-1])
    return f"{primer_nombre} {apellido}"
