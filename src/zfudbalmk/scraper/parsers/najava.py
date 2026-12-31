"""Parser for ffm.mk match preview (najava) HTML pages and enrichment helpers."""
from __future__ import annotations

import logging
import re
from collections.abc import Callable
from datetime import datetime, timedelta
from typing import Any

import lxml.html

logger = logging.getLogger(__name__)

from ...db.repo import REFEREE_FIELDS
from ..state_machine import (
    SKOPJE_TZ,
    VENTANA_AJAX_DELEGIRANJE_DIAS,
    normalizar_hora_cmp,
    normalizar_texto_cmp,
    parse_dmy_date,
)
from ..translit import latin_to_cyrillic_scrape

_RE_KOLO = re.compile(r"коло", re.IGNORECASE)
_RE_DIGITS = re.compile(r"\d+")
_RE_CUP_ROUND = re.compile(r"1/\d+|полуфинале|финале|четвртфинале|3/4", re.IGNORECASE)
_RE_ESTADIO_SPAN = re.compile(r"\U0001F4CD|Стадион:", re.IGNORECASE)
_RE_ESTADIO_STRIP = re.compile(r"^.*?(?:\U0001F4CD|Стадион:)\s*", re.IGNORECASE)
_RE_ESTADIO_META = re.compile(r"(?:\U0001F4CD|Стадион:)\s*(.+)$", re.IGNORECASE)
_RE_DATE = re.compile(r"\d{2}\.\d{2}\.\d{4}")
_RE_TIME = re.compile(r"\d{2}:\d{2}")
_RE_SEASON = re.compile(r"(\d{4}/\d{2}|\d{2}/\d{2})")
_RE_EMPTY_PARENS = re.compile(r"\(\s*\)")
_RE_MULTI_SPACE = re.compile(r"\s{2,}")
_RE_HAS_LATIN = re.compile(r"[A-Za-z\u00C0-\u017F]")

_STAFF_ROLE_MAP: dict[str, str] = {
    "Главен тренер": "head_coach",
    "Помошен тренер": "assistant_coach",
    "Физиотерапевт": "physiotherapist",
    "Доктор": "doctor",
    "Клупски претставник": "club_representative",
    "Администратор": "administrator",
    "Кондициски тренер": "fitness_coach",
    "Безбедносно лице": "security_commissioner",
    "Тренер на голмани": "goalkeeping_coach",
    # English staff role labels used by ffm.mk on international matches
    "Head Coach": "head_coach",
    "Assistant Coach": "assistant_coach",
    "Goalkeeping Coach": "goalkeeping_coach",
    "Goalkeeper Coach": "goalkeeping_coach",
    "Fitness Coach": "fitness_coach",
    "Physiotherapist": "physiotherapist",
    "Doctor": "doctor",
    "Team Doctor": "doctor",
    "Team Manager": "administrator",
    "Administrator": "administrator",
    "Team Official": "club_representative",
    "Club Representative": "club_representative",
    "Security Officer": "security_commissioner",
    "Kit Manager": "administrator",
}
_STAFF_ROLE_MAP_LOWER: dict[str, str] = {k.lower(): v for k, v in _STAFF_ROLE_MAP.items()}

_HTML_OFFICIAL_PATTERNS: tuple[tuple[str, re.Pattern[str]], ...] = (
    ("arbitro_principal_nombre", re.compile(r"^Главен\s+судија$")),
    ("arbitro_asist_1_nombre", re.compile(r"^1\.\s*помошен\s+судија$")),
    ("arbitro_asist_2_nombre", re.compile(r"^2\.\s*помошен\s+судија$")),
    ("arbitro_asist_4_nombre", re.compile(r"^Четврти\s+судија$")),
    ("kontrolor", re.compile(r"^Контролор$")),
    ("delegado_nombre", re.compile(r"^Делегат$")),
    ("var_1_nombre", re.compile(r"^ВАР судија$")),
    ("var_2_nombre", re.compile(r"^АВАР судија$")),
    ("var_3_nombre", re.compile(r"^ВАР оператор$")),
)

_DELEG_ROLE_PATTERNS: tuple[tuple[str, re.Pattern[str]], ...] = (
    ("arbitro_principal_nombre", re.compile(r"Главен судија", re.IGNORECASE)),
    ("arbitro_asist_1_nombre", re.compile(r"1\. помошен", re.IGNORECASE)),
    ("arbitro_asist_2_nombre", re.compile(r"2\. помошен", re.IGNORECASE)),
    ("arbitro_asist_4_nombre", re.compile(r"Четврти судија", re.IGNORECASE)),
    ("delegado_nombre", re.compile(r"Делегат", re.IGNORECASE)),
    ("kontrolor", re.compile(r"Контролор", re.IGNORECASE)),
    ("var_1_nombre", re.compile(r"ВАР судија", re.IGNORECASE)),
    ("var_2_nombre", re.compile(r"АВАР судија", re.IGNORECASE)),
    ("var_3_nombre", re.compile(r"ВАР оператор", re.IGNORECASE)),
)


def _text(el: lxml.html.HtmlElement | None) -> str | None:
    if el is None:
        return None
    return el.text_content().strip()


def _squish(s: str) -> str:
    return re.sub(r"\s+", " ", s).strip()


def _to_int(s: str | None) -> int | None:
    if s is None or s == "":
        return None
    try:
        return int(s)
    except ValueError:
        return None


def _parse_dmy_hm_skopje(fecha_s: str, hora_s: str) -> datetime | None:
    try:
        dt = datetime.strptime(f"{fecha_s} {hora_s}", "%d.%m.%Y %H:%M")
        return dt.replace(tzinfo=SKOPJE_TZ)
    except ValueError:
        return None


def parse_najava_html(
    html_text: str,
    id_partido: int | str,
    *,
    consultar_delegiranje: bool = True,
    ahora: datetime | None = None,
    delegiranje_fetcher: Callable[[bool, bool], list[dict[str, Any]] | None] | None = None,
) -> dict[str, Any]:
    """Exact port of scrape.R::parsear_najava (L1129-1521) operating on HTML text."""
    _ = id_partido
    ahora_sk = (ahora or datetime.now(SKOPJE_TZ)).astimezone(SKOPJE_TZ)
    doc = lxml.html.fromstring(html_text)

    home_els = doc.cssselect(".ffm-najava__team-home")
    away_els = doc.cssselect(".ffm-najava__team-away")
    comp_els = doc.cssselect(".ffm-najava__competition")

    equipo_local_cyr = _text(home_els[0]) if home_els else None
    equipo_visitante_cyr = _text(away_els[0]) if away_els else None
    competicion_najava_raw = _text(comp_els[0]) if comp_els else None

    if equipo_local_cyr is None and equipo_visitante_cyr is None:
        return {"equipo_local_cyr": None, "equipo_visitante_cyr": None}

    # --- Jornada & estadio ---
    jornada_najava: str | None = None
    estadio_najava: str | None = None
    try:
        info_text_najava = [
            _text(el)
            for el in doc.cssselect(
                ".ffm-najava__meta span, .ffm-match-meta__details span, .ffm-najava__info span"
            )
        ]
        meta_full_najava = [
            _text(el) for el in doc.cssselect(".ffm-najava__meta, .ffm-match-meta__details")
        ]
        textos_meta = [t for t in (info_text_najava + meta_full_najava) if t and t.strip()]

        kolo_texts = [t for t in textos_meta if _RE_KOLO.search(t)]
        if kolo_texts:
            m = _RE_DIGITS.search(kolo_texts[0])
            if m:
                jornada_najava = m.group(0)
        else:
            cup_texts = [t for t in textos_meta if _RE_CUP_ROUND.search(t)]
            if cup_texts:
                jornada_najava = cup_texts[0].strip()

        estadio_spans = [t for t in info_text_najava if t and _RE_ESTADIO_SPAN.search(t)]
        if estadio_spans:
            estadio_najava = _squish(_RE_ESTADIO_STRIP.sub("", estadio_spans[0], count=1))
        elif meta_full_najava and meta_full_najava[0]:
            m_est = _RE_ESTADIO_META.search(meta_full_najava[0])
            if m_est:
                estadio_najava = _squish(m_est.group(1))
        estadio_najava = normalizar_texto_cmp(estadio_najava)
    except Exception as exc:  # noqa: BLE001
        logger.debug("najava meta parse fallback: %s", exc)

    # --- Date and time ---
    fecha_partido_str: str | None = None
    hora_partido_str: str | None = None
    hora_limpia: str | None = None
    tiene_hora_exacta = False
    fecha_hora_partido: datetime | None = None
    try:
        info_spans = [
            _text(el)
            for el in doc.cssselect(
                ".ffm-najava__info span, .ffm-najava__date, .ffm-najava__time, "
                ".ffm-najava__meta span, .ffm-najava__details span, .ffm-match-meta__details span"
            )
        ]
        info_bloques = [
            _text(el)
            for el in doc.cssselect(
                ".ffm-najava__meta, .ffm-najava__header span, .ffm-najava__header, .ffm-najava span"
            )
        ]
        candidatos_dt = [t for t in (info_spans + info_bloques) if t and t.strip()]
        for c in candidatos_dt:
            m = _RE_DATE.search(c)
            if m:
                fecha_partido_str = m.group(0)
                break
        for c in candidatos_dt:
            m = _RE_TIME.search(c)
            if m:
                hora_partido_str = m.group(0)
                break

        hora_limpia = normalizar_hora_cmp(hora_partido_str)
        tiene_hora_exacta = hora_limpia is not None
        if fecha_partido_str and hora_limpia:
            fecha_hora_partido = _parse_dmy_hm_skopje(fecha_partido_str, hora_limpia)
        elif fecha_partido_str:
            fecha_hora_partido = _parse_dmy_hm_skopje(fecha_partido_str, "15:00")
    except Exception as exc:  # noqa: BLE001
        logger.debug("najava meta parse fallback: %s", exc)

    # --- Competition name & season ---
    competicion_season: str | None = None
    competicion_najava: str | None = None
    if competicion_najava_raw:
        sm = _RE_SEASON.search(competicion_najava_raw)
        if sm:
            competicion_season = sm.group(1)
            cleaned = competicion_najava_raw.replace(competicion_season, "")
            cleaned = _RE_EMPTY_PARENS.sub("", cleaned)
            competicion_najava = _RE_MULTI_SPACE.sub(" ", cleaned).strip()
        else:
            competicion_najava = competicion_najava_raw

    # --- Optional sections ---
    jugadoras_local: list[dict[str, Any]] = []
    jugadoras_visitante: list[dict[str, Any]] = []
    staff_local: list[dict[str, Any]] = []
    staff_visitante: list[dict[str, Any]] = []
    entrenador_local: str | None = None
    entrenador_visitante: str | None = None
    refs: dict[str, str | None] = {rf: None for rf in REFEREE_FIELDS}
    delegacion_oficiales: list[dict[str, Any]] = []
    delegiranje_consultado_flag = False

    def _buscar_seccion(substr: str) -> lxml.html.HtmlElement | None:
        for sec in doc.cssselect(".ffm-najava__section"):
            t_els = sec.cssselect(".ffm-najava__section-title")
            titulo = _text(t_els[0]) if t_els else None
            if titulo and substr in titulo:
                return sec
        return None

    def _extraer_jugadoras(col_node: lxml.html.HtmlElement) -> list[dict[str, Any]]:
        out: list[dict[str, Any]] = []
        for nodo in col_node.cssselect(".ffm-najava__player"):
            shirt_els = nodo.cssselect(".ffm-najava__shirt")
            out.append(
                {
                    "dorsal": _to_int(_text(shirt_els[0]) if shirt_els else None),
                    "es_portera": len(nodo.cssselect(".ffm-najava__pos-g")) > 0,
                    "es_capitana": len(nodo.cssselect(".ffm-najava__captain")) > 0,
                }
            )
        return out

    def _extraer_staff(col_node: lxml.html.HtmlElement) -> list[dict[str, Any]]:
        out: list[dict[str, Any]] = []
        for item in col_node.cssselect(".ffm-najava__staff"):
            role_els = item.cssselect(".ffm-najava__staff-role")
            name_els = item.cssselect(".ffm-najava__staff-name")
            rol_raw = _text(role_els[0]) if role_els else None
            nombre = _text(name_els[0]) if name_els else None
            if rol_raw is None or nombre is None:
                continue
            rol_limpio = rol_raw.replace(":", "").strip()
            rol_key = _STAFF_ROLE_MAP.get(rol_limpio) or _STAFF_ROLE_MAP_LOWER.get(rol_limpio.lower())
            if rol_key is None:
                rol_key = rol_limpio.replace(" ", "_").lower()
            out.append({"rol": rol_key, "nombre": nombre})
        return out

    try:
        sec_sostav = _buscar_seccion("Состав")
        if sec_sostav is not None:
            cols = sec_sostav.cssselect(".ffm-najava__team-col")
            if len(cols) >= 2:
                jugadoras_local = _extraer_jugadoras(cols[0])
                jugadoras_visitante = _extraer_jugadoras(cols[1])

        sec_staff = _buscar_seccion("Стручен штаб")
        if sec_staff is not None:
            for col in sec_staff.cssselect(".ffm-najava__team-col"):
                cls_str = col.get("class") or ""
                if "away" in cls_str:
                    staff_visitante = _extraer_staff(col)
                    for r in staff_visitante:
                        if r["rol"] == "head_coach":
                            entrenador_visitante = r["nombre"]
                            break
                else:
                    staff_local = _extraer_staff(col)
                    for r in staff_local:
                        if r["rol"] == "head_coach":
                            entrenador_local = r["nombre"]
                            break

        oficiales_najava: list[dict[str, Any]] = []
        sec_oficiales = _buscar_seccion("Судии и делегати")
        if sec_oficiales is not None:
            for of in sec_oficiales.cssselect(".ffm-najava__official"):
                r_els = of.cssselect(".ffm-najava__official-role")
                n_els = of.cssselect(".ffm-najava__official-name")
                role_raw = (_text(r_els[0]) or "").strip() if r_els else ""
                nombre = _text(n_els[0]) if n_els else None
                oficiales_najava.append({"role": role_raw, "nombre": nombre})
            for row in oficiales_najava:
                rol = row["role"]
                nombre = row["nombre"]
                if not nombre:
                    continue
                for field_name, pat in _HTML_OFFICIAL_PATTERNS:
                    if pat.search(rol):
                        refs[field_name] = nombre
                        break

        fecha_d_najava = parse_dmy_date(fecha_partido_str)
        hoy_skopje_ajax = ahora_sk.date()
        dentro_ventana_ajax = (
            fecha_d_najava is not None
            and fecha_d_najava <= hoy_skopje_ajax + timedelta(days=VENTANA_AJAX_DELEGIRANJE_DIAS)
        )
        ya_inicio_ajax = fecha_hora_partido is not None and ahora_sk >= fecha_hora_partido
        tiene_bloque_oficiales_html = sec_oficiales is not None or len(oficiales_najava) > 0

        debe_consultar_ajax = bool(consultar_delegiranje) and (
            ya_inicio_ajax or dentro_ventana_ajax or tiene_bloque_oficiales_html
        )

        if debe_consultar_ajax and delegiranje_fetcher is not None:
            es_futuro_ajax = fecha_hora_partido is None or ahora_sk < fecha_hora_partido
            es_pasado_ajax = fecha_hora_partido is not None and ahora_sk >= (
                fecha_hora_partido + timedelta(minutes=120)
            )
            del_res = delegiranje_fetcher(not es_pasado_ajax, es_futuro_ajax)
            delegiranje_consultado_flag = del_res is not None
            if del_res is not None:
                delegacion_oficiales = list(del_res)

        if not delegacion_oficiales and oficiales_najava:
            for row in oficiales_najava:
                nom = (row.get("nombre") or "").strip()
                if nom:
                    delegacion_oficiales.append(
                        {"rol": re.sub(r":$", "", row["role"]).strip(), "nombre": nom}
                    )

        if delegacion_oficiales:
            for field_name, pat in _DELEG_ROLE_PATTERNS:
                for row in delegacion_oficiales:
                    if pat.search(str(row.get("rol") or "")):
                        refs[field_name] = row.get("nombre")
                        break
    except Exception as exc:  # noqa: BLE001
        logger.debug("najava meta parse fallback: %s", exc)

    result: dict[str, Any] = {
        "equipo_local_cyr": equipo_local_cyr if equipo_local_cyr else None,
        "equipo_visitante_cyr": equipo_visitante_cyr if equipo_visitante_cyr else None,
        "competicion_najava": competicion_najava if competicion_najava else None,
        "competicion_season": competicion_season if competicion_season else None,
        "jugadoras_local": jugadoras_local,
        "jugadoras_visitante": jugadoras_visitante,
        "staff_local": staff_local,
        "staff_visitante": staff_visitante,
        "entrenador_local": entrenador_local,
        "entrenador_visitante": entrenador_visitante,
        "fecha_hora_partido": fecha_hora_partido,
        "fecha_str": fecha_partido_str,
        "hora_str": hora_limpia,
        "tiene_hora_exacta": tiene_hora_exacta,
        "estadio": estadio_najava,
        "jornada": jornada_najava,
        "competicion_completa": competicion_najava_raw,
        "oficiales_delegacion": delegacion_oficiales,
        "delegiranje_consultado": delegiranje_consultado_flag,
    }
    for rf in REFEREE_FIELDS:
        result[rf] = refs[rf]
    return result


def enriquecer_con_najava(
    resultado: dict[str, Any],
    najava: dict[str, Any] | None,
    *,
    is_international: bool = False,
) -> dict[str, Any]:
    """Exact port of scrape.R::enriquecer_con_najava (L1526-1608)."""
    if not resultado or not najava:
        return resultado
    pi = resultado["partido_info"]

    # For international matches, izvestaj has clean English country names (Macedonia, France, ...)
    # whereas najava mechanically transliterates English into garbled Cyrillic (Мацедониа, Франце).
    if not is_international:
        if najava.get("equipo_local_cyr"):
            pi["local"] = najava["equipo_local_cyr"]
        if najava.get("equipo_visitante_cyr"):
            pi["visitante"] = najava["equipo_visitante_cyr"]
        if najava.get("competicion_najava"):
            pi["competicion_nombre"] = najava["competicion_najava"]
    else:
        if not pi.get("local") and najava.get("equipo_local_cyr"):
            pi["local"] = najava["equipo_local_cyr"]
        if not pi.get("visitante") and najava.get("equipo_visitante_cyr"):
            pi["visitante"] = najava["equipo_visitante_cyr"]
        if not pi.get("competicion_nombre") and najava.get("competicion_najava"):
            pi["competicion_nombre"] = najava["competicion_najava"]
    if not pi.get("competicion_temporada") and najava.get("competicion_season"):
        pi["competicion_temporada"] = najava["competicion_season"]

    def _merge_lineup(lineup: list[dict[str, Any]], naj_jug: list[dict[str, Any]]) -> list[dict[str, Any]]:
        if not lineup or not naj_jug:
            return lineup
        # Mirror dplyr left_join by dorsal (preserving multiplicity if duplicate dorsals exist)
        by_dorsal: dict[int | None, list[dict[str, Any]]] = {}
        for nj in naj_jug:
            by_dorsal.setdefault(nj.get("dorsal"), []).append(nj)
        merged: list[dict[str, Any]] = []
        for row in lineup:
            matches = by_dorsal.get(row.get("dorsal"))
            if not matches:
                merged.append(dict(row))
            else:
                for m in matches:
                    nr = dict(row)
                    if m.get("es_portera") is not None:
                        nr["es_portera"] = bool(m["es_portera"])
                    if m.get("es_capitana") is not None:
                        nr["es_capitana"] = bool(m["es_capitana"])
                    merged.append(nr)
        return merged

    resultado["alineacion_local"] = _merge_lineup(
        resultado.get("alineacion_local") or [], najava.get("jugadoras_local") or []
    )
    resultado["alineacion_visitante"] = _merge_lineup(
        resultado.get("alineacion_visitante") or [], najava.get("jugadoras_visitante") or []
    )

    resultado["staff_local"] = list(najava.get("staff_local") or [])
    resultado["staff_visitante"] = list(najava.get("staff_visitante") or [])
    resultado["entrenador_local"] = najava.get("entrenador_local")
    resultado["entrenador_visitante"] = najava.get("entrenador_visitante")

    # Top-level referees overwritten by najava (raw Latin); partido_info referees untouched!
    for rf in REFEREE_FIELDS:
        val = najava.get(rf)
        if val:
            resultado[rf] = val

    deleg = najava.get("oficiales_delegacion") or []
    if deleg:
        resultado["oficiales_delegacion"] = list(deleg)
        resultado["delegation_state"] = "rows"

    # Fallback stadium from najava if missing in izvestaj (L1600-1607)
    est_naj = najava.get("estadio")
    if est_naj:
        if not pi.get("estadio"):
            pi["estadio"] = est_naj
        if not resultado.get("estadio"):
            resultado["estadio"] = est_naj

    shape_flags = dict(resultado.get("shape_flags") or {})
    if not resultado["staff_local"]:
        shape_flags["staff_local"] = "0x0"
    else:
        shape_flags.pop("staff_local", None)
    if not resultado["staff_visitante"]:
        shape_flags["staff_visitante"] = "0x0"
    else:
        shape_flags.pop("staff_visitante", None)
    resultado["shape_flags"] = shape_flags
    return resultado


def construir_registro_programado(
    id_chr: str,
    najava: dict[str, Any],
    *,
    is_international: bool = False,
) -> dict[str, Any]:
    """Exact port of scrape.R::construir_registro_programado (L892-984)."""

    def _conv_oficial(val: Any) -> str | None:
        v = normalizar_texto_cmp(val)
        if v is None:
            return None
        if is_international:
            return v
        return latin_to_cyrillic_scrape(v) if _RE_HAS_LATIN.search(v) else v

    comp_nombre_p = normalizar_texto_cmp(najava.get("competicion_najava"))
    comp_temp_p = normalizar_texto_cmp(najava.get("competicion_season"))
    jornada_p = normalizar_texto_cmp(najava.get("jornada"))
    fecha_p = normalizar_texto_cmp(najava.get("fecha_str"))
    hora_p = normalizar_hora_cmp(najava.get("hora_str"))
    estadio_p = normalizar_texto_cmp(najava.get("estadio"))

    conv_refs = {rf: _conv_oficial(najava.get(rf)) for rf in REFEREE_FIELDS}
    deleg = list(najava.get("oficiales_delegacion") or [])

    pi: dict[str, Any] = {
        "id_partido": str(id_chr),
        "competicion_nombre": comp_nombre_p,
        "competicion_temporada": comp_temp_p,
        "jornada": jornada_p,
        "fecha": fecha_p,
        "hora": hora_p,
        "local": normalizar_texto_cmp(najava.get("equipo_local_cyr")),
        "visitante": normalizar_texto_cmp(najava.get("equipo_visitante_cyr")),
        "goles_local": None,
        "goles_visitante": None,
        "penales_local": None,
        "penales_visitante": None,
        "es_resultado_oficial": False,
        "es_cancelado": False,
        "es_programado": True,
        "estadio": estadio_p,
        **conv_refs,
    }
    rec: dict[str, Any] = {
        "id_partido": str(id_chr),
        "record_shape": "standard",
        "pi_ncols": 25,
        "delegation_state": "rows" if deleg else "empty",
        "shape_flags": {},
        "partido_info": pi,
        "goles": [],
        "tarjetas": [],
        "alineacion_local": [],
        "alineacion_visitante": [],
        "cambios_local": [],
        "cambios_visitante": [],
        "estadio": estadio_p,
        "oficiales_delegacion": deleg,
        "staff_local": [],
        "staff_visitante": [],
        "entrenador_local": None,
        "entrenador_visitante": None,
        **conv_refs,
    }
    return rec
