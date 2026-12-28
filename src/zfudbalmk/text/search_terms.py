"""Search-term normalizer matching R/08_functions.R::generar_terminos_busqueda."""
from __future__ import annotations

_SEARCH_CYR_TABLE = str.maketrans(
    {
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
        "\u0448": "s",
        "\u045f": "dz",
    }
)

_SEARCH_DIACRITICS_TABLE = str.maketrans(
    {
        "\u010d": "c",
        "\u0161": "s",
        "\u017e": "z",
        "\u0111": "d",
        "\u0107": "c",
        "\u01f5": "g",
        "\u1e31": "k",
        "\u0144": "n",
        "\u013a": "l",
        "\u00f1": "n",
        "\u00eb": "e",
        "\u00e7": "c",
        "\u00df": "s",
        "\u00fc": "u",
        "\u00f6": "o",
        "\u00e4": "a",
        "\u00e1": "a",
        "\u00e9": "e",
        "\u00ed": "i",
        "\u00f3": "o",
        "\u00fa": "u",
        "\u00e0": "a",
        "\u00e8": "e",
        "\u00ec": "i",
        "\u00f2": "o",
        "\u00f9": "u",
        "\u00e2": "a",
        "\u00ea": "e",
        "\u00ee": "i",
        "\u00f4": "o",
        "\u00fb": "u",
    }
)

_TRIGRAPHS: tuple[tuple[str, str], ...] = (
    ("dzh", "z"),
    ("sch", "s"),
    ("tch", "c"),
    ("dgh", "g"),
)

_DIGRAPHS: tuple[tuple[str, str], ...] = (
    ("xh", "z"),
    ("sh", "s"),
    ("ch", "c"),
    ("zh", "z"),
    ("gj", "g"),
    ("kj", "k"),
    ("nj", "n"),
    ("lj", "l"),
    ("dj", "d"),
    ("dz", "z"),
    ("dh", "d"),
    ("th", "t"),
    ("ah", "a"),
    ("ph", "f"),
)

_DOUBLES: tuple[tuple[str, str], ...] = (
    ("ll", "l"),
    ("ss", "s"),
    ("rr", "r"),
    ("tt", "t"),
    ("ff", "f"),
    ("nn", "n"),
    ("mm", "m"),
    ("pp", "p"),
    ("bb", "b"),
    ("dd", "d"),
    ("gg", "g"),
    ("cc", "c"),
    ("zz", "z"),
)


def generar_terminos_busqueda(nombre: str | None) -> str:
    """Exact port of R/08_functions.R::generar_terminos_busqueda (L21-86)."""
    if nombre is None or nombre.strip() == "":
        return ""
    # R's tolower() uses 1:1 Unicode case folding (U+0130 İ -> 'i', not 'i\u0307').
    s = nombre.replace("\u0130", "i").lower()
    s = s.translate(_SEARCH_CYR_TABLE)
    s = s.translate(_SEARCH_DIACRITICS_TABLE)
    for src, dst in _TRIGRAPHS:
        if src in s:
            s = s.replace(src, dst)
    for src, dst in _DIGRAPHS:
        if src in s:
            s = s.replace(src, dst)
    for src, dst in _DOUBLES:
        if src in s:
            s = s.replace(src, dst)
    return s
