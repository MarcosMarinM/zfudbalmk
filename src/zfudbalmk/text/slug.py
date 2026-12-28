"""Safe URL/filename slug generator matching R/08_functions.R::generar_id_seguro."""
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

# PARITY-BUG-D10: preserves R's exact diacritic map including `\u017bc` -> `z`
# (2-char key instead of `\u017c`), `\u0177` -> `w` (ŷ -> w instead of ŵ), and
# omitting Turkish dotless `ı` (`\u0131`), which gets stripped by `[^a-z0-9_-]+`.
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
    "\u0177": "w",  # PARITY-BUG-D10
    "\u00fd": "y",
    "\u00ff": "y",
    "\u017e": "z",
    "\u017a": "z",
    "\u017bc": "z",  # PARITY-BUG-D10
}

_MAP_ID_PLAIN_TABLE = str.maketrans(MAP_ID_PLAIN)
_SINGLE_CHAR_DIACRITICS = str.maketrans({k: v for k, v in MAP_LATIN_DIACRITICS.items() if len(k) == 1})

_RE_SPACES_SLASH = re.compile(r"[\s/]+")
_RE_INVALID_ID = re.compile(r"[^a-z0-9_\-]+")
_RE_MULTI_UNDERSCORE = re.compile(r"_{2,}")
_RE_EDGE_UNDERSCORE = re.compile(r"^_+|_+$")


def generar_id_seguro(
    nombre: str | None,
    mapa_nombres_latinos: Mapping[str, str] | None = None,
) -> str | None:
    """Exact port of R/08_functions.R::generar_id_seguro (L93-146)."""
    if nombre is None:
        return None
    nombre_latin: str
    if mapa_nombres_latinos:
        clave = " ".join(nombre.split()).lower()
        matched = mapa_nombres_latinos.get(clave)
        if matched is not None and matched.strip() != "":
            nombre_latin = matched.lower()
        else:
            nombre_latin = nombre.lower().translate(_MAP_ID_PLAIN_TABLE)
    else:
        nombre_latin = nombre.lower().translate(_MAP_ID_PLAIN_TABLE)

    # Apply the 2-char PARITY-BUG-D10 pattern `\u017bc` -> `z` before single-char map
    # (note: `\u017b` is uppercase Ż and lowercase `\u017c` is not in the single-char map).
    if "\u017bc" in nombre_latin:
        nombre_latin = nombre_latin.replace("\u017bc", "z")
    nombre_latin = nombre_latin.translate(_SINGLE_CHAR_DIACRITICS)

    s = _RE_SPACES_SLASH.sub("_", nombre_latin)
    s = _RE_INVALID_ID.sub("", s)
    s = _RE_MULTI_UNDERSCORE.sub("_", s)
    s = _RE_EDGE_UNDERSCORE.sub("", s)
    return s
