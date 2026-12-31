"""Competition category, round ordering, and Baraz season helpers."""
from __future__ import annotations

import math
import re
from collections.abc import Iterable
from datetime import datetime

from ..text.collation import uca_root_sort_key
from ..text.names import str_squish

# Category normalization regexes
_RE_CAT_POMALI_PETLINJA = re.compile(
    r"(\u043f\u043e\u043c\u0430\u043b\u0438|pomali).{0,10}(\u043f\u0435\u0442\u043b\u0438|petli)"
    r"|(\u043f\u0435\u0442\u043b\u0438|petli).{0,10}(\u043f\u043e\u043c\u0430\u043b\u0438|pomali)"
)
_RE_CAT_PETLINJA = re.compile(r"\u043f\u0435\u0442\u043b\u0438\u045a\u0430|petlinja|petlinj\u00eb")
_RE_CAT_MLADI_PIONERI = re.compile(
    r"(\u043c\u043b\u0430\u0434\u0438|\u043f\u043e\u043c\u043b\u0430\u0434\u0438|mladi|young)"
    r".{0,10}(\u043f\u0438\u043e\u043d\u0435\u0440|pioner)"
)
_RE_CAT_PIONERI = re.compile(r"\u043f\u0438\u043e\u043d\u0435\u0440|pioner|pioneer")
_RE_CAT_KADETI = re.compile(r"\u043a\u0430\u0434\u0435\u0442|kadet|cadet")
_RE_CAT_MLADINCI = re.compile(r"\u043c\u043b\u0430\u0434\u0438\u043d|mladin|youth|juven")
_RE_CAT_DETSKA = re.compile(r"\u0434\u0435\u0442\u0441\u043a\u0430|kids?|child")
_RE_CAT_SENIORI = re.compile(r"\u0441\u0435\u043d\u0438\u043e\u0440|senior")

# Category key regexes
_RE_KEY_POMALI_PETLINJA = re.compile(
    r"\u043f\u043e\u043c\u0430\u043b\u0438\s*\u043f\u0435\u0442\u043b\u0438\u045a\u0430"
    r"|\u043f\u043e\u043c\u0430\u043b\u0438\s*\u043f\u0435\u0442\u043b\u0438\u043d\u0458\u0430"
    r"|pomali\s*petlinj",
    re.IGNORECASE,
)
_RE_KEY_PETLINJA = re.compile(
    r"\u043f\u0435\u0442\u043b\u0438\u045a\u0430|petlinja|petlinj\u00eb|kids|child|children"
    r"|(^|\s)\u0434\u0435\u0442\u0441\u043a\u0430(\s|$)|(^|\s)detska(\s|$)",
    re.IGNORECASE,
)
_RE_KEY_MLADI_PIONERI_CAT = re.compile(r"\u043c\u043b\u0430\u0434\u0438.*\u043f\u0438\u043e\u043d\u0435\u0440|mladi.*pioner", re.IGNORECASE)
_RE_KEY_PIONERI_CAT = re.compile(r"\u043f\u0438\u043e\u043d\u0435\u0440|pioner|pioneer", re.IGNORECASE)
_RE_KEY_YOUTH_CAT = re.compile(r"\u043c\u043b\u0430\u0434\u0438\u043d|mladin|youth", re.IGNORECASE)
_RE_KEY_CADET_CAT = re.compile(r"\u043a\u0430\u0434\u0435\u0442|kadet|cadet", re.IGNORECASE)

_RE_KEY_MLADI_PIONERI_COMP = re.compile(
    r"\u041f\u043e\u043c\u043b\u0430\u0434.*\u041f\u0438\u043e\u043d\u0435\u0440"
    r"|\u041c\u043b\u0430\u0434\u0438 \u041f\u0438\u043e\u043d\u0435\u0440\u0438"
    r"|Mladi Pioneri|Mladi Pioner",
    re.IGNORECASE,
)
_RE_KEY_PIONERI_COMP = re.compile(r"\u041f\u0438\u043e\u043d\u0435\u0440|Pioner|Pioneer", re.IGNORECASE)
_RE_KEY_YOUTH_COMP = re.compile(r"\u041c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430|Mladinska|Mladin", re.IGNORECASE)
_RE_KEY_CADET_COMP = re.compile(r"\u041a\u0430\u0434\u0435\u0442\u0441\u043a\u0430|Kadetksa|Kadet", re.IGNORECASE)

_RE_CUP = re.compile(r"\u043a\u0443\u043f|kup")
_RE_ELIMINAC = re.compile(r"\u0435\u043b\u0438\u043c\u0438\u043d\u0430\u0446|eliminac")
_RE_JORNADA_FINAL = re.compile(r"\u0424$|\u0444$|final")
_RE_DIGITS_ONLY = re.compile(r"^\d+$")
_RE_HORA = re.compile(r"^(\d{1,2}):(\d{2})(?::(\d{2}))?$")
_RE_BARAZ = re.compile(r"\b\u0431\u0430\u0440\u0430\u0436\b", re.IGNORECASE)
_RE_SEASON_2 = re.compile(r"^\d{2}/\d{2}$")


def normalizar_categoria_competicion(
    categoria_raw: str | None,
    nombre_comp: str | None = "",
) -> str:
    """Normalize a competition's age/tier category label."""
    cat_chr = str_squish(str(categoria_raw)) if categoria_raw is not None else ""
    comp_chr = str_squish(str(nombre_comp)) if nombre_comp is not None else ""
    assert cat_chr is not None and comp_chr is not None
    texto = f"{cat_chr} {comp_chr}".lower()

    if _RE_CAT_POMALI_PETLINJA.search(texto):
        return "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430"
    if _RE_CAT_PETLINJA.search(texto):
        return "\u041f\u0435\u0442\u043b\u0438\u045a\u0430"
    if _RE_CAT_MLADI_PIONERI.search(texto):
        return "\u041c\u043b\u0430\u0434\u0438 \u041f\u0438\u043e\u043d\u0435\u0440\u0438"
    if _RE_CAT_PIONERI.search(texto):
        return "\u041f\u0438\u043e\u043d\u0435\u0440\u0438"
    if _RE_CAT_KADETI.search(texto):
        return "\u041a\u0430\u0434\u0435\u0442\u0438"
    if _RE_CAT_MLADINCI.search(texto):
        return "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438"
    if _RE_CAT_DETSKA.search(texto):
        return "\u0414\u0435\u0442\u0441\u043a\u0430 \u043b\u0438\u0433\u0430"
    if _RE_CAT_SENIORI.search(texto):
        return "\u0421\u0435\u043d\u0438\u043e\u0440\u0438"
    return cat_chr


def obtener_clave_categoria_partido(
    categoria: str | None,
    competicion_nombre: str | None,
) -> str:
    """Return the canonical category key (`senior`, `youth`, `cadet`, etc.) for a match."""
    if categoria is not None:
        cat_chr = str(categoria)
        if _RE_KEY_POMALI_PETLINJA.search(cat_chr):
            return "category_pomali_petlinja"
        if _RE_KEY_PETLINJA.search(cat_chr):
            return "category_petlinja"
        if _RE_KEY_MLADI_PIONERI_CAT.search(cat_chr):
            return "category_mladi_pioneri"
        if _RE_KEY_PIONERI_CAT.search(cat_chr):
            return "category_pioneri"
        if _RE_KEY_YOUTH_CAT.search(cat_chr):
            return "category_youth"
        if _RE_KEY_CADET_CAT.search(cat_chr):
            return "category_cadet"
        if cat_chr.strip() != "":
            return "category_senior"
    if competicion_nombre is not None:
        comp_chr = str(competicion_nombre)
        if _RE_KEY_POMALI_PETLINJA.search(comp_chr):
            return "category_pomali_petlinja"
        if _RE_KEY_PETLINJA.search(comp_chr):
            return "category_petlinja"
        if _RE_KEY_MLADI_PIONERI_COMP.search(comp_chr):
            return "category_mladi_pioneri"
        if _RE_KEY_PIONERI_COMP.search(comp_chr):
            return "category_pioneri"
        if _RE_KEY_YOUTH_COMP.search(comp_chr):
            return "category_youth"
        if _RE_KEY_CADET_COMP.search(comp_chr):
            return "category_cadet"
    return "category_senior"


def es_competicion_copa(nombre_competicion: str | None) -> bool:
    """Return True if the competition name denotes a cup competition."""
    if nombre_competicion is None:
        return False
    norm = " ".join(str(nombre_competicion).split()).lower()
    return bool(_RE_CUP.search(norm)) and not bool(_RE_ELIMINAC.search(norm))


def es_eliminatoria_copa(nombre_competicion: str | None) -> bool:
    """Return True if the competition name denotes a Cup preliminary elimination phase."""
    if nombre_competicion is None:
        return False
    norm = " ".join(str(nombre_competicion).split()).lower()
    return bool(_RE_CUP.search(norm)) and bool(_RE_ELIMINAC.search(norm))


def jornada_order_key(jornada: str) -> float:
    """Return a chronological sort key for league round numbers and cup round labels."""
    if "1/64" in jornada:
        return 1.0
    if "1/32" in jornada:
        return 2.0
    if "1/16" in jornada:
        return 3.0
    if "1/8" in jornada:
        return 4.0
    if "1/4" in jornada:
        return 5.0
    if "1/2" in jornada:
        return 6.0
    if "3/4" in jornada:
        return 6.5
    if _RE_JORNADA_FINAL.search(jornada):
        return 7.0
    if _RE_DIGITS_ONLY.match(jornada):
        return float(jornada)
    return 99.0


def ordenar_jornadas(
    jornadas: Iterable[str | None],
    descendente: bool = False,
) -> list[str]:
    """Sort round labels chronologically (ascending or descending)."""
    valid = [str(j) for j in jornadas if j is not None]
    if descendente:
        return sorted(valid, key=lambda j: -jornada_order_key(j))
    return sorted(valid, key=jornada_order_key)


def ajustar_temporada_baraz(
    nombre_competicion: str | None,
    temporada: str | None,
) -> str | None:
    """Adjust Baraz playoff season label so it aligns with the season it concludes."""
    if (
        nombre_competicion is not None
        and temporada is not None
        and _RE_BARAZ.search(str(nombre_competicion))
        and _RE_SEASON_2.match(str(temporada))
    ):
        t = str(temporada)
        y1 = int(t[:2]) - 1
        y2 = int(t[3:5]) - 1
        return f"{y1:02d}/{y2:02d}"
    return temporada


def _parse_date_ddmmyyyy_epoch_days(val: str | None) -> float:
    if not val:
        return math.inf
    try:
        dt = datetime.strptime(val.strip(), "%d.%m.%Y").date()
        return float(dt.toordinal())
    except ValueError:
        return math.inf


def _parse_hora_seconds(val: str | None) -> float | None:
    if not val:
        return None
    m = _RE_HORA.match(val.strip())
    if not m:
        return None
    h, mn, sc = int(m.group(1)), int(m.group(2)), int(m.group(3) or "0")
    if not (0 <= h <= 23 and 0 <= mn <= 59 and 0 <= sc <= 59):
        return None
    sec = float(h * 3600 + mn * 60 + sc)
    return None if sec == 0.0 else sec


def ordenar_partidos_jornada(rows: list[dict]) -> list[dict]:
    """Sort matches within a round by date, kick-off time, and match ID."""
    if len(rows) <= 1:
        return list(rows)

    def _key(row: dict) -> tuple[int, float, float, float, str, str]:
        fecha_sort = _parse_date_ddmmyyyy_epoch_days(row.get("fecha"))
        hora_sec = _parse_hora_seconds(row.get("hora"))
        oficial = bool(row.get("es_resultado_oficial"))
        bucket = 1 if (oficial and hora_sec is None) else 0
        hora_sort = hora_sec if hora_sec is not None else math.inf
        id_raw = str(row.get("id_partido") or "").strip()
        try:
            id_sort = float(id_raw) if id_raw else math.inf
        except ValueError:
            id_sort = math.inf
        local_sort = uca_root_sort_key(str(row.get("local") or ""))
        visit_sort = uca_root_sort_key(str(row.get("visitante") or ""))
        return (bucket, fecha_sort, hora_sort, id_sort, local_sort, visit_sort)

    return sorted(rows, key=_key)
