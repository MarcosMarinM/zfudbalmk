"""Safe URL/filename slug generator."""
from __future__ import annotations

import re
from collections.abc import Mapping

MAP_ID_PLAIN: dict[str, str] = {
    "\u0430": "a",
    "\u0431": "b",
    "\u0432": "v",
    "\u0433": "g",
    "\u0434": "d",
    "\u0453": "gj",
    "\u0435": "e",
    "\u0436": "z",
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
    "\u0447": "c",
    "\u045f": "dz",
    "\u0448": "s",
}

MAP_LATIN_DIACRITICS: dict[str, str] = {
    "\u00e0": "a",
    "\u00e1": "a",
    "\u00e2": "a",
    "\u00e3": "a",
    "\u00e4": "a",
    "\u00e5": "a",
    "\u0101": "a",
    "\u0103": "a",
    "\u0105": "a",
    "\u00e7": "c",
    "\u0107": "c",
    "\u010d": "c",
    "\u010f": "d",
    "\u0111": "d",
    "\u00e8": "e",
    "\u00e9": "e",
    "\u00ea": "e",
    "\u00eb": "e",
    "\u0113": "e",
    "\u0117": "e",
    "\u0119": "e",
    "\u0123": "g",
    "\u011f": "g",
    "\u01f5": "g",
    "\u0127": "h",
    "\u00ec": "i",
    "\u00ed": "i",
    "\u00ee": "i",
    "\u00ef": "i",
    "\u012b": "i",
    "\u012f": "i",
    "\u0131": "i",
    "\u0137": "k",
    "\u013a": "l",
    "\u013c": "l",
    "\u013e": "l",
    "\u0142": "l",
    "\u00f1": "n",
    "\u0144": "n",
    "\u0148": "n",
    "\u0146": "n",
    "\u00f2": "o",
    "\u00f3": "o",
    "\u00f4": "o",
    "\u00f5": "o",
    "\u00f6": "o",
    "\u00f8": "o",
    "\u014d": "o",
    "\u0151": "o",
    "\u0153": "oe",
    "\u0155": "r",
    "\u0159": "r",
    "\u015b": "s",
    "\u0161": "s",
    "\u015f": "s",
    "\u0219": "s",
    "\u0165": "t",
    "\u0163": "t",
    "\u021b": "t",
    "\u00f9": "u",
    "\u00fa": "u",
    "\u00fb": "u",
    "\u00fc": "u",
    "\u016b": "u",
    "\u016f": "u",
    "\u0171": "u",
    "\u0175": "w",
    "\u0177": "y",
    "\u00fd": "y",
    "\u00ff": "y",
    "\u017e": "z",
    "\u017a": "z",
    "\u017c": "z",
}

_MAP_ID_PLAIN_TABLE = str.maketrans(MAP_ID_PLAIN)
_SINGLE_CHAR_DIACRITICS = str.maketrans(MAP_LATIN_DIACRITICS)

_RE_SPACES_SLASH = re.compile(r"[\s/]+")
_RE_INVALID_ID = re.compile(r"[^a-z0-9_\-]+")
_RE_MULTI_UNDERSCORE = re.compile(r"_{2,}")
_RE_EDGE_UNDERSCORE = re.compile(r"^_+|_+$")


def _lower_latin(text: str) -> str:
    # Handle Turkish dotted capital İ (`\u0130`) before `.lower()` to avoid trailing U+0307.
    return text.replace("\u0130", "i").lower()


def generar_id_seguro(
    nombre: str | None,
    mapa_nombres_latinos: Mapping[str, str] | None = None,
) -> str | None:
    """Generate a URL- and filename-safe ASCII slug from a Cyrillic or Latin name."""
    if nombre is None:
        return None
    nombre_latin: str
    if mapa_nombres_latinos:
        clave = " ".join(nombre.split()).lower()
        matched = mapa_nombres_latinos.get(clave)
        if matched is not None and matched.strip() != "":
            nombre_latin = _lower_latin(matched)
        else:
            nombre_latin = _lower_latin(nombre).translate(_MAP_ID_PLAIN_TABLE)
    else:
        nombre_latin = _lower_latin(nombre).translate(_MAP_ID_PLAIN_TABLE)

    nombre_latin = nombre_latin.translate(_SINGLE_CHAR_DIACRITICS)

    s = _RE_SPACES_SLASH.sub("_", nombre_latin)
    s = _RE_INVALID_ID.sub("", s)
    s = _RE_MULTI_UNDERSCORE.sub("_", s)
    s = _RE_EDGE_UNDERSCORE.sub("", s)
    return s
