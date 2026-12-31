"""Parser for ffm.mk match report (izvestaj) HTML pages."""
from __future__ import annotations

import re
from collections.abc import Callable
from typing import Any

import lxml.html

from ...db.repo import REFEREE_FIELDS
from ..translit import latin_to_cyrillic_scrape, parsear_minuto_web

_RE_KOLO = re.compile(r"коло", re.IGNORECASE)
_RE_DIGITS = re.compile(r"\d+")
_RE_DATE = re.compile(r"\d{2}\.\d{2}\.\d{4}")
_RE_TIME = re.compile(r"\d{2}:\d{2}")
_RE_STADION = re.compile(r"Стадион:", re.IGNORECASE)
_RE_STADION_PREFIX = re.compile(r"Стадион:\s*", re.IGNORECASE)

_RE_REF_MAIN = re.compile(r"(?:Главен\s+)?[Сс]удија:\s*([^,]+)")
_RE_REF_AS1 = re.compile(r"1\.\s*помошен судија:\s*([^,]+)")
_RE_REF_AS2 = re.compile(r"2\.\s*помошен судија:\s*([^,]+)")

_RE_SEASON = re.compile(r"(\d{4}/\d{2}|\d{2}/\d{2})")
_RE_EMPTY_PARENS = re.compile(r"\(\s*\)")
_RE_MULTI_SPACE = re.compile(r"\s{2,}")

_DELEG_ROLE_PATTERNS: tuple[tuple[str, re.Pattern[str]], ...] = (
    ("arbitro_principal_nombre", re.compile(r"Главен судија", re.IGNORECASE)),
    ("arbitro_asist_1_nombre", re.compile(r"1\. помошен", re.IGNORECASE)),
    ("arbitro_asist_2_nombre", re.compile(r"2\. помошен", re.IGNORECASE)),
    ("delegado_nombre", re.compile(r"Делегат", re.IGNORECASE)),
    ("arbitro_asist_4_nombre", re.compile(r"Четврти судија", re.IGNORECASE)),
    ("kontrolor", re.compile(r"Контролор", re.IGNORECASE)),
    ("var_1_nombre", re.compile(r"ВАР судија", re.IGNORECASE)),
    ("var_2_nombre", re.compile(r"АВАР судија", re.IGNORECASE)),
    ("var_3_nombre", re.compile(r"ВАР оператор", re.IGNORECASE)),
)

_EVENT_CLASS_MAP: dict[str, str] = {
    "goal": "goal",
    "penalty": "penalty",
    "own_goal": "own_goal",
    "yellow": "yellow",
    "red": "red",
    "second_yellow": "second_yellow",
    "substitution": "substitution_in",
    "substitution_out": "substitution_out",
}


def _text(el: lxml.html.HtmlElement | None) -> str | None:
    if el is None:
        return None
    return el.text_content().strip()


def _to_int(s: str | None) -> int | None:
    if s is None or s == "":
        return None
    try:
        return int(s)
    except ValueError:
        return None


def _extraer_info_basica_jugadoras(
    col_node: lxml.html.HtmlElement,
    tipo_jugadoras: str,
) -> list[dict[str, Any]]:
    nodos = col_node.cssselect(".ffm-rez__start")
    out: list[dict[str, Any]] = []
    for n in nodos:
        first_spans = n.cssselect(".ffm-rez__name span:first-child")
        last_spans = n.cssselect(".ffm-rez__name span:last-child")
        nombre_latin = _text(first_spans[0]) if first_spans else None
        dorsal = _to_int(_text(last_spans[0]) if last_spans else None)
        out.append(
            {
                "nombre_latin": nombre_latin,
                "dorsal": dorsal,
                "tipo_jugadoras": tipo_jugadoras,
            }
        )
    return out


def _extraer_eventos(col_node: lxml.html.HtmlElement, equipo: str) -> list[dict[str, Any]]:
    nodos = col_node.cssselect(".ffm-rez__start")
    out: list[dict[str, Any]] = []
    for n in nodos:
        first_spans = n.cssselect(".ffm-rez__name span:first-child")
        last_spans = n.cssselect(".ffm-rez__name span:last-child")
        nombre_latin = _text(first_spans[0]) if first_spans else None
        dorsal = _to_int(_text(last_spans[0]) if last_spans else None)
        ev_nodos = n.cssselect(".ffm-rez__evts > div")
        for ev in ev_nodos:
            clase = (ev.get("class") or "").strip()
            parts = clase.split()
            raw_type = parts[-1] if parts else ""
            tipo_evento = _EVENT_CLASS_MAP.get(raw_type)
            if tipo_evento is None:
                continue
            min_spans = ev.cssselect("span:last-child")
            minuto_raw = _text(min_spans[0]) if min_spans else None
            out.append(
                {
                    "nombre_latin": nombre_latin,
                    "dorsal": dorsal,
                    "tipo_evento": tipo_evento,
                    "minuto_raw": minuto_raw,
                    "equipo": equipo,
                    "minuto": parsear_minuto_web(minuto_raw),
                    "nombre": latin_to_cyrillic_scrape(nombre_latin),
                }
            )
    return out


def _first_deleg_match(deleg: list[dict[str, Any]], pattern: re.Pattern[str]) -> str | None:
    for row in deleg:
        rol = str(row.get("rol") or "")
        if pattern.search(rol):
            return row.get("nombre")
    return None


def _r_fmt(val: Any) -> str:
    return "NA" if val is None else str(val)


def _procesar_cambios(
    subs_in: list[dict[str, Any]],
    subs_out: list[dict[str, Any]],
) -> list[dict[str, Any]]:
    if not subs_in or not subs_out or len(subs_in) != len(subs_out):
        return []
    # Match R's arrange(minuto): numeric ascending, NA/None at the end, stable.
    in_ord = sorted(subs_in, key=lambda r: (r["minuto"] is None, r["minuto"] if r["minuto"] is not None else 0))
    out_ord = sorted(subs_out, key=lambda r: (r["minuto"] is None, r["minuto"] if r["minuto"] is not None else 0))
    res: list[dict[str, Any]] = []
    for r_in, r_out in zip(in_ord, out_ord, strict=True):
        m_in = r_in["minuto"]
        m_txt = parsear_minuto_web(m_in) if m_in is not None else None
        texto = (
            f"  - Min {_r_fmt(m_txt)}: Entra {_r_fmt(r_in['nombre'])} ({_r_fmt(r_in['dorsal'])}) "
            f"por {_r_fmt(r_out['nombre'])} ({_r_fmt(r_out['dorsal'])})"
        )
        res.append({"minuto": m_in, "texto": texto})
    return res


def _parse_goal_header(s: str | None) -> int | None:
    """Parse score integer from `.ffm-match-header__goal`, rejecting PHP warning garbage."""
    if s is None or s == "":
        return None
    if "warning" in s.lower() or "undefined array key" in s.lower():
        return None
    return _to_int(s)


def parse_izvestaj_html(
    html_text: str,
    id_partido: int | str,
    competicion_info: dict[str, Any] | None = None,
    *,
    delegacion_precargada: list[dict[str, Any]] | None = None,
    delegiranje_ya_consultado: bool = False,
    delegiranje_fetcher: Callable[[], list[dict[str, Any]] | None] | None = None,
    is_international: bool = False,
) -> dict[str, Any] | None:
    """Exact port of scrape.R::parsear_informe_web (L297-575) operating on HTML text."""
    doc = lxml.html.fromstring(html_text)

    if doc.xpath("//*[contains(text(), 'Натпреварот не е одигран')]"):
        return None

    equipos_nodos = doc.cssselect(".ffm-match-header__name")
    if len(equipos_nodos) < 2:
        raise ValueError("No se encontraron dos nombres de equipo en la cabecera")
    equipo_local = _text(equipos_nodos[0]) or ""
    equipo_visitante = _text(equipos_nodos[1]) or ""

    goles_nodos = doc.cssselect(".ffm-match-header__goal")
    if len(goles_nodos) < 2:
        raise ValueError("No se encontraron dos marcadores en la cabecera")
    goles_local = _parse_goal_header(_text(goles_nodos[0]))
    goles_visitante = _parse_goal_header(_text(goles_nodos[1]))

    info_text = [t for t in (_text(el) for el in doc.cssselect(".ffm-match-meta__details span")) if t is not None]

    jornada: str | None = None
    for s in info_text:
        if _RE_KOLO.search(s):
            m = _RE_DIGITS.search(s)
            if m:
                jornada = m.group(0)
            break

    fecha: str | None = None
    for s in info_text:
        m = _RE_DATE.search(s)
        if m:
            fecha = m.group(0)
            break

    hora: str | None = None
    for s in info_text:
        m = _RE_TIME.search(s)
        if m:
            hora = m.group(0)
            break

    estadio_raw: str | None = None
    for s in info_text:
        if _RE_STADION.search(s):
            estadio_raw = _RE_STADION_PREFIX.sub("", s, count=1)
            break

    if delegiranje_ya_consultado:
        delegacion_oficiales: list[dict[str, Any]] | None = (
            list(delegacion_precargada) if delegacion_precargada is not None else []
        )
    elif delegiranje_fetcher is not None:
        delegacion_oficiales = delegiranje_fetcher()
    else:
        delegacion_oficiales = delegacion_precargada

    refs_el = doc.cssselect(".ffm-match-meta__refs")
    arbitros_raw = _text(refs_el[0]) if refs_el else None

    def _match_ref(pat: re.Pattern[str]) -> str | None:
        if not arbitros_raw:
            return None
        m = pat.search(arbitros_raw)
        return m.group(1).strip() if m else None

    refs_map: dict[str, str | None] = {rf: None for rf in REFEREE_FIELDS}
    refs_map["arbitro_principal_nombre"] = _match_ref(_RE_REF_MAIN)
    refs_map["arbitro_asist_1_nombre"] = _match_ref(_RE_REF_AS1)
    refs_map["arbitro_asist_2_nombre"] = _match_ref(_RE_REF_AS2)

    if delegacion_oficiales is not None:
        for field_name, pat in _DELEG_ROLE_PATTERNS:
            val = _first_deleg_match(delegacion_oficiales, pat)
            if val is not None:
                refs_map[field_name] = val

    cinfo = competicion_info or {}
    comp_nombre_val: str | None = cinfo.get("competition_name")
    comp_temp_val: str | None = cinfo.get("season")
    if comp_nombre_val:
        sm = _RE_SEASON.search(comp_nombre_val)
        if sm:
            extracted_season = sm.group(1)
            if not comp_temp_val:
                comp_temp_val = extracted_season
            comp_nombre_val = comp_nombre_val.replace(extracted_season, "")
            comp_nombre_val = _RE_EMPTY_PARENS.sub("", comp_nombre_val)
            comp_nombre_val = _RE_MULTI_SPACE.sub(" ", comp_nombre_val).strip()

    def _conv_main_ref(v: str | None) -> str:
        if not v:
            return "Desconocido"
        return latin_to_cyrillic_scrape(v) or "Desconocido"

    def _conv_opt_ref(v: str | None) -> str | None:
        if v is None:
            return None
        return latin_to_cyrillic_scrape(v)

    id_chr = str(id_partido)
    partido_info: dict[str, Any] = {
        "id_partido": id_chr,
        "competicion_nombre": comp_nombre_val,
        "competicion_temporada": comp_temp_val,
        "jornada": jornada,
        "fecha": fecha,
        "hora": hora,
        "local": equipo_local,
        "visitante": equipo_visitante,
        "goles_local": goles_local,
        "goles_visitante": goles_visitante,
        "penales_local": None,
        "penales_visitante": None,
        "es_resultado_oficial": False,
        "es_cancelado": False,
        "es_programado": False,
        "estadio": estadio_raw,
        "arbitro_principal_nombre": _conv_main_ref(refs_map["arbitro_principal_nombre"]),
        "arbitro_asist_1_nombre": _conv_main_ref(refs_map["arbitro_asist_1_nombre"]),
        "arbitro_asist_2_nombre": _conv_main_ref(refs_map["arbitro_asist_2_nombre"]),
        "arbitro_asist_4_nombre": _conv_opt_ref(refs_map["arbitro_asist_4_nombre"]),
        "delegado_nombre": _conv_opt_ref(refs_map["delegado_nombre"]),
        "kontrolor": _conv_opt_ref(refs_map["kontrolor"]),
        "var_1_nombre": _conv_opt_ref(refs_map["var_1_nombre"]),
        "var_2_nombre": _conv_opt_ref(refs_map["var_2_nombre"]),
        "var_3_nombre": _conv_opt_ref(refs_map["var_3_nombre"]),
    }

    columnas_equipos = doc.cssselect(".ffm-rez__oneteam")
    n_cols = len(columnas_equipos)
    if n_cols < 2:
        raise ValueError("No se hallaron suficientes columnas de alineación")

    if n_cols >= 4:
        tit_l = _extraer_info_basica_jugadoras(columnas_equipos[0], "Titular")
        tit_v = _extraer_info_basica_jugadoras(columnas_equipos[1], "Titular")
        sup_l = _extraer_info_basica_jugadoras(columnas_equipos[2], "Suplente")
        sup_v = _extraer_info_basica_jugadoras(columnas_equipos[3], "Suplente")
        cols_ev = [
            (columnas_equipos[0], equipo_local),
            (columnas_equipos[1], equipo_visitante),
            (columnas_equipos[2], equipo_local),
            (columnas_equipos[3], equipo_visitante),
        ]
    else:
        tit_l = _extraer_info_basica_jugadoras(columnas_equipos[0], "Titular")
        sup_l = _extraer_info_basica_jugadoras(columnas_equipos[1], "Suplente")
        tit_v = []
        sup_v = []
        cols_ev = [
            (columnas_equipos[0], equipo_local),
            (columnas_equipos[1], equipo_local),
        ]

    def _build_lineup(tit: list[dict[str, Any]], sup: list[dict[str, Any]]) -> list[dict[str, Any]]:
        rows = tit + sup
        out: list[dict[str, Any]] = []
        for idx, r in enumerate(rows):
            out.append(
                {
                    "dorsal": r["dorsal"],
                    "nombre": latin_to_cyrillic_scrape(r["nombre_latin"]),
                    "nombre_latin": r["nombre_latin"],
                    "es_portera": (idx == 0 and r["tipo_jugadoras"] == "Titular"),
                    "es_capitana": False,
                    "tipo": r["tipo_jugadoras"],
                }
            )
        return out

    alineacion_local = _build_lineup(tit_l, sup_l)
    alineacion_visitante = _build_lineup(tit_v, sup_v)

    eventos_todos: list[dict[str, Any]] = []
    for col_node, eq in cols_ev:
        eventos_todos.extend(_extraer_eventos(col_node, eq))

    subs_in = [e for e in eventos_todos if e["tipo_evento"] == "substitution_in"]
    subs_out = [e for e in eventos_todos if e["tipo_evento"] == "substitution_out"]
    cambios_local = _procesar_cambios(
        [e for e in subs_in if e["equipo"] == equipo_local],
        [e for e in subs_out if e["equipo"] == equipo_local],
    )
    cambios_visitante = _procesar_cambios(
        [e for e in subs_in if e["equipo"] == equipo_visitante],
        [e for e in subs_out if e["equipo"] == equipo_visitante],
    )

    goles: list[dict[str, Any]] = []
    for e in eventos_todos:
        if e["tipo_evento"] in ("goal", "penalty", "own_goal"):
            is_og = e["tipo_evento"] == "own_goal"
            eq = e["equipo"]
            eq_acred = (equipo_visitante if eq == equipo_local else equipo_local) if is_og else eq
            goles.append(
                {
                    "id_partido": id_chr,
                    "jugadora": e["nombre"],
                    "equipo_jugadora": eq,
                    "equipo_acreditado": eq_acred,
                    "minuto": e["minuto"],
                    "minuto_raw": e["minuto_raw"],
                    "dorsal": e["dorsal"],
                    "tipo": "Autogol" if is_og else "Normal",
                    "evento_raw": e["tipo_evento"],
                }
            )

    if goles and not (is_international and goles_local is not None and goles_visitante is not None):
        partido_info["goles_local"] = sum(1 for g in goles if g["equipo_acreditado"] == equipo_local)
        partido_info["goles_visitante"] = sum(1 for g in goles if g["equipo_acreditado"] == equipo_visitante)

    tarjetas_norm: list[dict[str, Any]] = []
    tarjetas_2a_y: list[dict[str, Any]] = []
    tarjetas_2a_r: list[dict[str, Any]] = []
    for e in eventos_todos:
        te = e["tipo_evento"]
        if te in ("yellow", "red"):
            tarjetas_norm.append(
                {
                    "id_partido": id_chr,
                    "jugadora": e["nombre"],
                    "equipo": e["equipo"],
                    "dorsal": e["dorsal"],
                    "minuto": e["minuto"],
                    "minuto_raw": e["minuto_raw"],
                    "tipo": "Amarilla" if te == "yellow" else "Roja",
                    "motivo": "Falta (Web)",
                }
            )
        elif te == "second_yellow":
            tarjetas_2a_y.append(
                {
                    "id_partido": id_chr,
                    "jugadora": e["nombre"],
                    "equipo": e["equipo"],
                    "dorsal": e["dorsal"],
                    "minuto": e["minuto"],
                    "minuto_raw": e["minuto_raw"],
                    "tipo": "Amarilla",
                    "motivo": "Falta (Web)",
                }
            )
            tarjetas_2a_r.append(
                {
                    "id_partido": id_chr,
                    "jugadora": e["nombre"],
                    "equipo": e["equipo"],
                    "dorsal": e["dorsal"],
                    "minuto": e["minuto"],
                    "minuto_raw": e["minuto_raw"],
                    "tipo": "Roja",
                    "motivo": "Doble amarilla",
                }
            )
    tarjetas = tarjetas_norm + tarjetas_2a_y + tarjetas_2a_r

    shape_flags: dict[str, str] = {}
    if not eventos_todos:
        shape_flags["goles"] = "0x0"
        shape_flags["tarjetas"] = "0x0"

    deleg_state = (
        "null" if delegacion_oficiales is None else ("rows" if len(delegacion_oficiales) > 0 else "empty")
    )

    rec: dict[str, Any] = {
        "id_partido": id_chr,
        "record_shape": "standard",
        "pi_ncols": 25,
        "delegation_state": deleg_state,
        "shape_flags": shape_flags,
        "partido_info": partido_info,
        "goles": goles,
        "tarjetas": tarjetas,
        "alineacion_local": alineacion_local,
        "alineacion_visitante": alineacion_visitante,
        "cambios_local": cambios_local,
        "cambios_visitante": cambios_visitante,
        "estadio": partido_info["estadio"],
        "oficiales_delegacion": delegacion_oficiales,
        "staff_local": [],
        "staff_visitante": [],
        "entrenador_local": None,
        "entrenador_visitante": None,
    }
    for rf in REFEREE_FIELDS:
        rec[rf] = partido_info[rf]
    return rec
