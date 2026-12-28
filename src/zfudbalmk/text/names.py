"""Name normalization and reordering helpers matching R/08_functions.R."""
from __future__ import annotations

import re
from functools import lru_cache

_RE_WHITESPACE = re.compile(r"\s+")


@lru_cache(maxsize=16384)
def str_squish(text: str | None) -> str | None:
    """Match stringr::str_squish (strip leading/trailing and collapse internal whitespace)."""
    if text is None:
        return None
    return " ".join(text.split())


@lru_cache(maxsize=16384)
def normalize_for_join(text: str | None) -> str | None:
    """Match R/08_functions.R::normalize_for_join (L261-268)."""
    if text is None:
        return None
    return " ".join(text.replace("\u00A0", " ").split()).lower()


@lru_cache(maxsize=16384)
def reordenar_nombre_idempotente(nombre: str | None) -> str | None:
    """Exact port of R/08_functions.R::reordenar_nombre_idempotente (L505-518).

    PARITY-BUG-D9: despite its name, unconditionally moves the last
    whitespace-separated word to the front.
    """
    if nombre is None or not _RE_WHITESPACE.search(nombre):
        return nombre
    palabras = _RE_WHITESPACE.split(nombre)
    primer_nombre = palabras[-1]
    apellido = " ".join(palabras[:-1])
    return f"{primer_nombre} {apellido}"
