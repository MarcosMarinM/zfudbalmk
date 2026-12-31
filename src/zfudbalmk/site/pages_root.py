"""Generators for root-level HTML pages: index, arhiva, klubovi, fudbalerki, za-proektot."""

from __future__ import annotations

import datetime as dt
import re
from collections import defaultdict
from typing import Any

from ..dictionaries import (
    es_competicion_copa,
    normalizar_categoria_competicion,
    obtener_aliases_club,
    ordenar_jornadas,
    ordenar_partidos_jornada,
    resolver_club_canonico,
)
from ..stats.champions import obtener_campeon_competicion
from ..stats.cup_bracket import crear_mapa_claves_ronda_copa
from ..text.collation import mk_sort_key
from ..text.names import str_squish
from ..text.search_terms import generar_terminos_busqueda
from .calendars import render_cal_subscribe_widget
from .context import ARCHIVOS, CARPETAS, SiteContext
from .escape import escape_html_attr, escape_html_text, json_dumps_safe
from .helpers import (
    comp_name_spans,
    crear_pagina_html,
    entity_name_spans,
    etiqueta_jornada_por_clave,
    fmt_int,
    get_club_logo_path,
    get_entity_name,
    get_logo_tag,
    get_national_team_iso,
    obtener_clase_zona_clasificacion,
    pjoin,
    t_html,
    t_text,
    title_map_for_key,
)
from .seo import (
    meta_404,
    meta_about,
    meta_archive,
    meta_home,
    meta_players_directory,
    meta_schedule,
    meta_teams_directory,
)

COMPETICIONES_EN_PORTADA_MK = (
    "\u041f\u0440\u0432\u0430 \u0416\u0424\u041b",
    "\u0412\u0442\u043e\u0440\u0430 \u0416\u0424\u041b",
    "\u041c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430 \u0416\u0435\u043d\u0441\u043a\u0430 \u0424\u0443\u0434\u0431\u0430\u043b\u0441\u043a\u0430 \u041b\u0438\u0433\u0430",
    "\u041a\u0430\u0434\u0435\u0442\u0441\u043a\u0430 \u0416\u0435\u043d\u0441\u043a\u0430 \u0424\u0443\u0434\u0431\u0430\u043b\u0441\u043a\u0430 \u041b\u0438\u0433\u0430",
)

_RE_DMY = re.compile(r"^\d{2}\.\d{2}\.\d{4}$")
_RE_BARAZ_WORD = re.compile(r"\b\u0431\u0430\u0440\u0430\u0436\b", re.IGNORECASE)
_RE_BARAZ_PREFIX = re.compile(r"^\s*\u0431\u0430\u0440\u0430\u0436\s+\u0437\u0430\s+", re.IGNORECASE)
_RE_TRAIL_SEASON = re.compile(r"\s*\d{2}/\d{2}\s*$")
_RE_TWO_DIGITS = re.compile(r"^(\d{2})")


def _parse_dmy(val: Any) -> dt.date | None:
    if val is None:
        return None
    s = str(val).strip()
    if not _RE_DMY.match(s):
        return None
    try:
        return dt.datetime.strptime(s, "%d.%m.%Y").date()
    except ValueError:
        return None


def _try_float(val: Any) -> float | None:
    if val is None:
        return None
    try:
        return float(val)
    except (TypeError, ValueError):
        return None


def _crear_bloque_resultados_competicion(
    ctx: SiteContext,
    comp_info: dict[str, Any],
    partidos_jornada: list[dict[str, Any]] | None,
    ancho_ficha_px: int,
    *,
    partidos_proxima: list[dict[str, Any]] | None = None,
    proxima_inicio_ymd: str | None = None,
) -> str | None:
    has_latest = bool(partidos_jornada)
    has_next = bool(partidos_proxima)
    if not has_latest and not has_next:
        return None

    cid = str(comp_info["competicion_id"])
    cname = str(comp_info["competicion_nombre"])
    ctemp = str(comp_info["competicion_temporada"])

    ruta_competicion = pjoin(CARPETAS["competiciones"], f"{cid}.html")
    ruta_raspored = pjoin(CARPETAS["competiciones"], f"{cid}_{ARCHIVOS['partidos']}.html")

    is_cup_comp = es_competicion_copa(cname)
    mapa_claves_ronda_copa: dict[str, str] = (
        crear_mapa_claves_ronda_copa(ctx.matches_by_comp_key.get((cname, ctemp), []))
        if is_cup_comp
        else {}
    )

    def _crear_item_partido_vertical(partido: dict[str, Any]) -> str:
        logo_local_src = get_club_logo_path(ctx, partido.get("local"), size="sm")
        logo_visit_src = get_club_logo_path(ctx, partido.get("visitante"), size="sm")

        is_cancelled = bool(partido.get("es_cancelado"))
        is_official = bool(partido.get("es_resultado_oficial"))
        is_scheduled = bool(partido.get("es_programado"))
        pid = partido.get("id_partido")
        pid_str = str(pid) if pid is not None else ""
        has_link = (
            bool(pid_str)
            and (not is_cancelled or is_official)
            and (pid_str in ctx.generated_match_ids)
        )
        ruta_partido_html = pjoin(CARPETAS["partidos"], f"{pid_str}.html") if has_link else ""

        fecha_raw = partido.get("fecha")
        fecha_limpia: str | None = str(fecha_raw).strip() if fecha_raw is not None else None
        if fecha_limpia and fecha_limpia.upper() == "NA":
            fecha_limpia = None
        if not fecha_limpia:
            fecha_limpia = None
        fecha_corta = (
            fecha_limpia[:5] if (fecha_limpia and _RE_DMY.match(fecha_limpia)) else fecha_limpia
        )

        hora_raw = partido.get("hora")
        hora_limpia: str | None = str(hora_raw).strip() if hora_raw is not None else None
        if not hora_limpia or hora_limpia == "00:00" or hora_limpia.upper() == "NA":
            hora_limpia = None

        gl = partido.get("goles_local")
        gv = partido.get("goles_visitante")
        show_score = (not is_scheduled) and has_link and gl is not None and gv is not None
        pl = partido.get("penales_local")
        pv = partido.get("penales_visitante")
        has_pen = show_score and pl is not None and pv is not None
        score_suffix = "*" if is_official else ""

        cls_local = "match-row"
        cls_visit = "match-row"
        if show_score:
            gl_n = _try_float(gl)
            gv_n = _try_float(gv)
            if gl_n is not None and gv_n is not None:
                if gl_n > gv_n:
                    cls_local = "match-row is-winner"
                    cls_visit = "match-row is-loser"
                elif gv_n > gl_n:
                    cls_local = "match-row is-loser"
                    cls_visit = "match-row is-winner"
                elif has_pen:
                    pl_n = _try_float(pl)
                    pv_n = _try_float(pv)
                    if pl_n is not None and pv_n is not None and pl_n != pv_n:
                        if pl_n > pv_n:
                            cls_local = "match-row is-winner"
                            cls_visit = "match-row is-loser"
                        else:
                            cls_local = "match-row is-loser"
                            cls_visit = "match-row is-winner"

        score_local_txt = f"{fmt_int(gl)} ({fmt_int(pl)})" if has_pen else fmt_int(gl)
        score_visit_txt = (
            f"{fmt_int(gv)} ({fmt_int(pv)}){score_suffix}"
            if has_pen
            else f"{fmt_int(gv)}{score_suffix}"
        )

        score_local_html = (
            f'<span class="score">{escape_html_text(score_local_txt)}</span>'
            if show_score
            else ""
        )
        score_visit_html = (
            f'<span class="score">{escape_html_text(score_visit_txt)}</span>'
            if show_score
            else ""
        )

        fila_local = (
            f'<div class="{cls_local}">'
            f'<div class="team-info">'
            f'<img src="{escape_html_attr(logo_local_src)}" class="logo" width="20" height="20" loading="lazy" decoding="async"/>'
            f'<span class="name">{entity_name_spans(ctx, partido.get("local"))}</span>'
            f"</div>{score_local_html}</div>"
        )
        fila_visitante = (
            f'<div class="{cls_visit}">'
            f'<div class="team-info">'
            f'<img src="{escape_html_attr(logo_visit_src)}" class="logo" width="20" height="20" loading="lazy" decoding="async"/>'
            f'<span class="name">{entity_name_spans(ctx, partido.get("visitante"))}</span>'
            f"</div>{score_visit_html}</div>"
        )

        jornada_val = partido.get("jornada")
        if is_cup_comp:
            clave_j = mapa_claves_ronda_copa.get(str_squish(str(jornada_val or "")))
            round_label = etiqueta_jornada_por_clave(ctx, clave_j, jornada_val)
        else:
            round_label = f'{t_html(ctx, "round_prefix_short")} {escape_html_text(str(jornada_val or ""))}'

        if is_scheduled and fecha_corta:
            if hora_limpia:
                round_meta = f"{round_label} \u00b7 {escape_html_text(fecha_corta)} \u00b7 {escape_html_text(hora_limpia)}"
            else:
                round_meta = f"{round_label} \u00b7 {escape_html_text(fecha_corta)}"
        elif fecha_corta:
            round_meta = f"{round_label} \u00b7 {escape_html_text(fecha_corta)}"
        else:
            round_meta = round_label

        if is_cancelled and not is_official:
            card_cls = "match-block cancelled"
        elif is_scheduled:
            card_cls = "match-block scheduled"
        elif pid is None:
            card_cls = "match-block placeholder"
        else:
            card_cls = "match-block"

        if is_cancelled and not is_official:
            sep_html = f'<span class="score-separator-cancelled">{t_html(ctx, "match_cancelled")}</span>'
        elif is_scheduled or pid is None or gl is None or gv is None:
            sep_html = '<span class="score-separator-scheduled">vs</span>'
        else:
            sep_html = '<span class="score-separator">-</span>'

        tag = "a" if has_link else "div"
        href_attr = f' href="{escape_html_attr(ruta_partido_html)}"' if has_link else ""
        return (
            f'<{tag} class="{card_cls}"{href_attr} style="width: {ancho_ficha_px}px;">'
            f'<div class="match-round">{round_meta}</div>'
            f'<div class="match-content">{fila_local}{sep_html}{fila_visitante}</div>'
            f"</{tag}>"
        )

    def _render_carousel(df_matches: list[dict[str, Any]], panel_name: str, is_active: bool) -> str:
        df_ord = ordenar_partidos_jornada(df_matches)
        items_html = "".join(_crear_item_partido_vertical(m) for m in df_ord)
        panel_cls = "home-results-panel active" if is_active else "home-results-panel "
        return (
            f'<div class="{panel_cls}" data-home-panel="{panel_name}">'
            '<div class="results-carousel-wrap">'
            '<div class="results-scroll-container">'
            f'<div class="results-row">{items_html}</div>'
            "</div></div></div>"
        )

    toggle_html = ""
    if has_latest and has_next:
        toggle_html = (
            '<div class="segmented-control home-round-toggle" role="group">'
            f'<button type="button" class="seg-btn active" data-home-target="latest">{t_html(ctx, "latest_results_title")}</button>'
            f'<button type="button" class="seg-btn" data-home-target="next">{t_html(ctx, "next_round_title")}</button>'
            "</div>"
        )

    carousel_nav_html = (
        '<div class="results-carousel-nav">'
        '<button type="button" class="results-scroll-btn results-scroll-prev" aria-label="Anterior">&#8249;</button>'
        '<button type="button" class="results-scroll-btn results-scroll-next" aria-label="Siguiente">&#8250;</button>'
        "</div>"
    )

    next_attr = (
        f' data-next-start-ymd="{escape_html_attr(proxima_inicio_ymd)}"'
        if (has_next and proxima_inicio_ymd)
        else ""
    )

    latest_panel = _render_carousel(partidos_jornada, "latest", True) if (has_latest and partidos_jornada) else ""
    next_panel = (
        _render_carousel(partidos_proxima, "next", not has_latest)
        if (has_next and partidos_proxima)
        else ""
    )

    return (
        f'<div class="competition-results-block"{next_attr}>'
        '<div class="results-header">'
        f'<a href="{escape_html_attr(ruta_competicion)}" class="competition-title-link">'
        f'<h2 class="competition-title">{comp_name_spans(ctx, comp_info)}</h2>'
        "</a>"
        '<div class="results-header-actions">'
        f"{toggle_html}{carousel_nav_html}"
        f'<a href="{escape_html_attr(ruta_raspored)}" class="results-link">{t_html(ctx, "all_results_link")} &gt;</a>'
        "</div></div>"
        '<hr class="separator"/>'
        f"{latest_panel}{next_panel}"
        "</div>"
    )


def _crear_tabla_clasificacion_portada(
    ctx: SiteContext,
    comp_info: dict[str, Any],
) -> str | None:
    cid = str(comp_info["competicion_id"])
    clasificacion_comp = ctx.standings_by_comp_id.get(cid, [])
    if not clasificacion_comp:
        return None

    cname = str(comp_info["competicion_nombre"])
    ctemp = str(comp_info["competicion_temporada"])
    clave_estilo = f"{cname} {ctemp}"
    estilos_comp = ctx.pipe.dictionaries.estilos_clasificacion.get(clave_estilo)

    # Pre-index rules by puesto
    regla_by_pos: dict[int, Any] = {}
    if estilos_comp is not None:
        for reg in estilos_comp.reglas:
            if reg.puesto not in regla_by_pos:
                regla_by_pos[reg.puesto] = reg

    ruta_tabla_completa = pjoin(CARPETAS["competiciones"], f"{cid}_{ARCHIVOS['clasificacion']}.html")
    langs = ctx.pipe.dictionaries.idiomas_soportados
    abbr_map = ctx.abbr_by_mk_lang

    rows_html: list[str] = []
    for fila in clasificacion_comp:
        team_mk = str(fila["team"])
        pos_val = int(fila["Pos"])
        logo_src = get_club_logo_path(ctx, team_mk, size="sm")

        clase_zona: str | None = None
        estilo_borde: str | None = None
        reg = regla_by_pos.get(pos_val)
        if reg is not None:
            clase_zona = obtener_clase_zona_clasificacion(reg.texto_key, reg.color)
            if clase_zona is None and reg.color:
                estilo_borde = f"border-left: 3px solid {reg.color};"

        club_slug = ctx.club_slug(team_mk)
        club_href = pjoin(CARPETAS["timovi"], f"{club_slug}.html")
        club_title = get_entity_name(ctx, team_mk, "mk")

        pos_cls = f"pos-cell {clase_zona}" if clase_zona else "pos-cell"
        style_attr = f' style="{escape_html_attr(estilo_borde)}"' if estilo_borde else ""

        abbr_spans: list[str] = []
        team_abbrs = abbr_map.get(team_mk, {})
        for lg in langs:
            ab = team_abbrs.get(lg)
            if not ab:
                ab = get_entity_name(ctx, team_mk, lg)[:3].upper()
            abbr_spans.append(f'<span class="lang-{lg}">{escape_html_text(ab)}</span>')

        rows_html.append(
            f'<tr class="clickable-row" data-href="{escape_html_attr(club_href)}">'
            f'<td{style_attr} class="{pos_cls}">{pos_val}</td>'
            f'<td class="logo-cell"><img class="mini-logo" src="{escape_html_attr(logo_src)}" width="16" height="16" loading="lazy" decoding="async"/></td>'
            f'<td class="abbr-cell"><a href="{escape_html_attr(club_href)}" class="mini-standings-club-link" title="{escape_html_attr(club_title)}">{"".join(abbr_spans)}</a></td>'
            f'<td class="pj-cell">{fmt_int(fila["P"])}</td>'
            f'<td class="pts-cell">{fmt_int(fila["Pts"])}</td>'
            "</tr>"
        )

    return (
        '<div class="mini-standings-container">'
        f'<a href="{escape_html_attr(ruta_tabla_completa)}" class="mini-standings-title-link">'
        f'<h4 class="mini-standings-title">{comp_name_spans(ctx, comp_info)}</h4>'
        "</a>"
        '<table class="mini-standings-table">'
        "<thead><tr>"
        f'<th>{t_html(ctx, "mini_standings_pos")}</th>'
        f'<th colspan="2">{t_html(ctx, "mini_standings_team")}</th>'
        f'<th>{t_html(ctx, "mini_standings_p")}</th>'
        f'<th>{t_html(ctx, "mini_standings_pts")}</th>'
        "</tr></thead>"
        f'<tbody>{"".join(rows_html)}</tbody>'
        "</table></div>"
    )


def render_index_page(ctx: SiteContext) -> str:
    """Render docs/index.html (portal with latest/next results and mini-standings)."""
    temporada_actual_str = ctx.temporada_actual
    hoy_skopje = ctx.clock.now_skopje.date()

    equipos_en_portada: set[str] = set()
    for p in ctx.pipe.partidos_df:
        if (
            p.get("competicion_temporada") == temporada_actual_str
            and p.get("competicion_nombre") in COMPETICIONES_EN_PORTADA_MK
        ):
            if p.get("local"):
                equipos_en_portada.add(str(p["local"]))
            if p.get("visitante"):
                equipos_en_portada.add(str(p["visitante"]))

    if equipos_en_portada:
        translated_lens: list[int] = []
        langs = ctx.pipe.dictionaries.idiomas_soportados
        for eq in equipos_en_portada:
            ent = ctx.entity_by_mk.get(eq)
            if ent is None:
                continue
            for lg in langs:
                v = ent.get(f"translated_name_{lg}")
                if v is not None and str(v).strip():
                    translated_lens.append(len(str(v)))
        long_max = max(translated_lens) if translated_lens else 18
        ancho_ficha_px = max(210, min(280, round(long_max * 8.2) + 64))
    else:
        ancho_ficha_px = 230

    resultados_blocks: list[str] = []
    clasificacion_blocks: list[str] = []

    for nombre_comp_mk in COMPETICIONES_EN_PORTADA_MK:
        comp_info = ctx.comp_by_name_season.get((nombre_comp_mk, temporada_actual_str))
        if comp_info is None:
            continue

        partidos_comp = ctx.matches_by_comp_key.get((nombre_comp_mk, temporada_actual_str), [])

        ultima_jugada = [
            p
            for p in partidos_comp
            if p.get("id_partido") is not None
            and p.get("goles_local") is not None
            and not (bool(p.get("es_cancelado")) and not bool(p.get("es_resultado_oficial")))
            and not bool(p.get("es_programado"))
        ]

        ultima_jornada_num: float | None = None
        partidos_para_mostrar: list[dict[str, Any]] | None = None
        if ultima_jugada:
            nums = [
                n for n in (_try_float(p.get("jornada")) for p in ultima_jugada) if n is not None
            ]
            if nums:
                ultima_jornada_num = max(nums)
                cand = [
                    p
                    for p in partidos_comp
                    if _try_float(p.get("jornada")) == ultima_jornada_num
                ]
                if cand:
                    partidos_para_mostrar = cand

        partidos_proxima: list[dict[str, Any]] | None = None
        proxima_inicio_ymd: str | None = None
        uniq_jornadas: list[str] = []
        seen_j: set[str] = set()
        for p in partidos_comp:
            jv = p.get("jornada")
            if jv is not None and str(jv) not in seen_j:
                seen_j.add(str(jv))
                uniq_jornadas.append(str(jv))
        for j_cand in ordenar_jornadas(uniq_jornadas, descendente=False):
            j_num = _try_float(j_cand)
            if ultima_jornada_num is not None and j_num is not None and j_num <= ultima_jornada_num:
                continue
            df_j = [p for p in partidos_comp if str(p.get("jornada")) == j_cand]
            df_j_pending = [
                p
                for p in df_j
                if not (bool(p.get("es_cancelado")) and not bool(p.get("es_resultado_oficial")))
                and (
                    bool(p.get("es_programado"))
                    or p.get("id_partido") is None
                    or p.get("goles_local") is None
                )
            ]
            if not df_j_pending:
                continue
            partidos_proxima = df_j
            fechas_j = [
                d
                for p in df_j_pending
                if bool(p.get("es_programado"))
                for d in (_parse_dmy(p.get("fecha")),)
                if d is not None
            ]
            if fechas_j and max(fechas_j) >= (hoy_skopje - dt.timedelta(days=2)):
                proxima_inicio_ymd = min(fechas_j).strftime("%Y-%m-%d")
            break

        bloque_res = (
            _crear_bloque_resultados_competicion(
                ctx,
                comp_info,
                partidos_para_mostrar,
                ancho_ficha_px,
                partidos_proxima=partidos_proxima,
                proxima_inicio_ymd=proxima_inicio_ymd,
            )
            if (partidos_para_mostrar is not None or partidos_proxima is not None)
            else None
        )
        if bloque_res:
            resultados_blocks.append(bloque_res)

        tabla_cls = _crear_tabla_clasificacion_portada(ctx, comp_info)
        if tabla_cls:
            clasificacion_blocks.append(tabla_cls)

    today_section_html = (
        '<section id="today-on-this-day" class="today-section" style="display:none;"'
        f' data-lbl-bday="{escape_html_attr(json_dumps_safe({lg: t_text(ctx, "today_birthdays_title", lg) for lg in ctx.pipe.dictionaries.idiomas_soportados}))}"'
        f' data-lbl-bday-up="{escape_html_attr(json_dumps_safe({lg: t_text(ctx, "today_upcoming_birthdays_title", lg) for lg in ctx.pipe.dictionaries.idiomas_soportados}))}"'
        f' data-lbl-matches="{escape_html_attr(json_dumps_safe({lg: t_text(ctx, "today_matches_title", lg) for lg in ctx.pipe.dictionaries.idiomas_soportados}))}"'
        f' data-lbl-age="{escape_html_attr(json_dumps_safe({lg: t_text(ctx, "today_turns_age", lg) for lg in ctx.pipe.dictionaries.idiomas_soportados}))}">'
        f'<h3 class="main-content-title today-section-title">{t_html(ctx, "today_section_title")}</h3>'
        '<div id="today-grid" class="today-grid"></div>'
        "</section>"
    )

    contenido = (
        f'<h3 class="main-content-title">{t_html(ctx, "latest_results_title")}</h3>'
        f'{"".join(resultados_blocks)}'
        f'<h3 class="main-content-title standings-grid-title">{t_html(ctx, "standings_main_title")}</h3>'
        f'<div class="standings-grid-container">{"".join(clasificacion_blocks)}</div>'
        f"{today_section_html}"
    )
    home_titles = {
        "mk": "@zfudbalmk — Женски фудбал во Македонија · Women's Football in Macedonia",
        "sq": "@zfudbalmk — Futbolli i femrave në Maqedoni",
        "es": "@zfudbalmk — Fútbol femenino de Macedonia",
        "en": "@zfudbalmk — Women's Football in Macedonia",
    }
    return crear_pagina_html(
        ctx,
        contenido,
        home_titles["mk"],
        path_to_assets=".",
        current_page_id="home",
        title_by_lang=home_titles,
        page_meta=meta_home(ctx),
    )


def _archive_category_label(ctx: SiteContext, cat_key: str) -> str:
    mapping = {
        "senior": "category_senior",
        "mladinski": "nav.mladinci_cat_base",
        "kadeti": "nav.kadeti_cat_base",
        "pioneri": "nav.pioneri_cat_base",
        "mladi_pioneri": "nav.ppioneri_cat_base",
        "pomali_petlinja": "nav.pomali_petlinja_cat_base",
        "petlinja": "nav.petlinja_cat_base",
    }
    return t_html(ctx, mapping.get(cat_key, "category_other"))


def _archive_comp_sort_meta(comp: dict[str, Any]) -> dict[str, Any]:
    cname = str(comp.get("competicion_nombre") or "")
    ctemp = str(comp.get("competicion_temporada") or "")
    nombre_sort_ref = str(comp.get("nombre_completo_mk") or cname)
    es_baraz = bool(_RE_BARAZ_WORD.search(cname))
    m_t = _RE_TWO_DIGITS.search(ctemp)
    temporada_num = float(m_t.group(1)) if m_t else 0.0
    if es_baraz:
        tmp = _RE_BARAZ_PREFIX.sub("", cname)
        tmp = _RE_TRAIL_SEASON.sub("", tmp)
        nombre_baraz_obj = str_squish(tmp)
    else:
        nombre_baraz_obj = ""

    cat_norm = normalizar_categoria_competicion(comp.get("categoria"), cname)
    cat_key_map = {
        "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430": ("pomali_petlinja", 7),
        "\u041f\u0435\u0442\u043b\u0438\u045a\u0430": ("petlinja", 6),
        "\u041c\u043b\u0430\u0434\u0438 \u041f\u0438\u043e\u043d\u0435\u0440\u0438": ("mladi_pioneri", 5),
        "\u041f\u0438\u043e\u043d\u0435\u0440\u0438": ("pioneri", 4),
        "\u041a\u0430\u0434\u0435\u0442\u0438": ("kadeti", 3),
        "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438": ("mladinski", 2),
    }
    cat_key, cat_order = cat_key_map.get(cat_norm or "", ("senior", 1))

    ns_low = nombre_sort_ref.lower()
    has_kup = "\u043a\u0443\u043f" in ns_low
    has_ofs = "\u043e\u0444\u0441" in ns_low
    has_elim = bool(re.search(r"(\u0435\u043b\u0438\u043c\u0438\u043d\u0430\u0446|\u0435\u043b\u0438\u043c\.)", ns_low))
    if "\u0441\u0443\u043f\u0435\u0440\u043b\u0438\u0433\u0430" in ns_low:
        within = 1.0
    elif "\u043f\u0440\u0432\u0430" in ns_low:
        within = 2.0
    elif has_kup and not has_ofs and not has_elim:
        within = 3.0
    elif has_kup and not has_ofs and has_elim:
        within = 3.1
    elif "\u0432\u0442\u043e\u0440\u0430" in ns_low:
        within = 4.0
    elif "\u0442\u0440\u0435\u0442\u0430" in ns_low:
        within = 5.0
    elif "\u043e\u0444\u043b" in ns_low:
        within = 6.0
    elif has_kup and has_ofs:
        within = 8.0
    else:
        within = 7.0

    bo_low = nombre_baraz_obj.lower()
    if es_baraz:
        if "\u043f\u0440\u0432\u0430" in bo_low:
            eff = 2.2
        elif "\u043a\u0443\u043f" in bo_low:
            eff = 3.2
        elif "\u0432\u0442\u043e\u0440\u0430" in bo_low:
            eff = 4.2
        elif "\u0442\u0440\u0435\u0442\u0430" in bo_low:
            eff = 5.2
        elif "\u043e\u0444\u043b" in bo_low:
            eff = 6.2
        else:
            eff = within + 0.2
    else:
        eff = within

    return {
        "comp": comp,
        "temporada": ctemp,
        "temporada_num": temporada_num,
        "cat_key": cat_key,
        "cat_order": cat_order,
        "eff_order": eff,
        "nombre_sort_ref": nombre_sort_ref,
    }


def render_archive_page(ctx: SiteContext) -> str:
    """Render docs/arhiva.html."""
    cancelled_ids = set(ctx.pipe.dictionaries.cancelled_competition_ids)
    items = [
        _archive_comp_sort_meta(c)
        for c in ctx.pipe.competiciones_unicas_df
        if c.get("competicion_id") != "reprezentacija"
    ]
    items.sort(
        key=lambda x: (
            -x["temporada_num"],
            x["cat_order"],
            x["eff_order"],
            mk_sort_key(x["nombre_sort_ref"]),
        )
    )

    by_season: dict[tuple[str, float], list[dict[str, Any]]] = defaultdict(list)
    for it in items:
        by_season[(it["temporada"], it["temporada_num"])].append(it)
    seasons_ordered = sorted(by_season.keys(), key=lambda kv: (-kv[1], mk_sort_key(kv[0])))

    def _render_comp_list(cat_items: list[dict[str, Any]]) -> str:
        lis: list[str] = []
        for it in cat_items:
            comp = it["comp"]
            cid = str(comp["competicion_id"])
            cn = str(comp["competicion_nombre"])
            ct = str(comp["competicion_temporada"])
            champ = obtener_campeon_competicion(
                comp,
                ctx.matches_by_comp_key.get((cn, ct), []),
                ctx.standings_by_comp_id.get(cid, []),
                cancelled_ids,
                ctx.temporada_actual,
            )
            champ_html = ""
            if champ is not None and champ.get("status_key"):
                champ_html = f'<span class="archive-status-badge">{t_html(ctx, str(champ["status_key"]))}</span>'
            elif champ is not None and champ.get("team"):
                team_mk = str(champ["team"])
                team_href = pjoin(CARPETAS["timovi"], f"{ctx.club_slug(team_mk)}.html")
                champ_html = (
                    f'<a class="archive-champ-link" href="{escape_html_attr(team_href)}">'
                    f'<span class="archive-champ-label">{t_html(ctx, str(champ["label_key"]))}</span>'
                    f'{get_logo_tag(ctx, team_mk, css_class="mini-logo", width=16, height=16)}'
                    f'<span class="archive-champ-name">{entity_name_spans(ctx, team_mk)}</span>'
                    "</a>"
                )
            comp_href = pjoin(CARPETAS["competiciones"], f"{cid}.html")
            lis.append(
                '<li class="archive-comp-item">'
                f'<a class="archive-comp-link" href="{escape_html_attr(comp_href)}">{comp_name_spans(ctx, comp)}</a>'
                f"{champ_html}"
                "</li>"
            )
        return f'<ul class="archive-comp-list">{"".join(lis)}</ul>'

    accordions: list[str] = []
    for s_idx, (temporada, temp_num) in enumerate(seasons_ordered, start=1):
        s_items = by_season[(temporada, temp_num)]
        is_latest = s_idx == 1

        by_cat: dict[tuple[int, str], list[dict[str, Any]]] = defaultdict(list)
        for it in s_items:
            by_cat[(it["cat_order"], it["cat_key"])].append(it)
        cats_ordered = sorted(by_cat.keys(), key=lambda kv: (kv[0], mk_sort_key(kv[1])))

        if len(cats_ordered) > 1:
            inner_html = "".join(
                '<div class="archive-cat-group">'
                f'<div class="archive-cat-heading">{_archive_category_label(ctx, ck)}</div>'
                f"{_render_comp_list(by_cat[(co, ck)])}"
                "</div>"
                for co, ck in cats_ordered
            )
        else:
            inner_html = _render_comp_list(by_cat[cats_ordered[0]])

        acc_cls = (
            "season-accordion archive-season-accordion active"
            if is_latest
            else "season-accordion archive-season-accordion"
        )
        body_style = "display: block;" if is_latest else "display: none;"
        accordions.append(
            f'<div class="{acc_cls}">'
            '<div class="season-header">'
            f'<h3>{t_html(ctx, "player_season")} {escape_html_text(temporada)}</h3>'
            '<span class="season-arrow"></span>'
            "</div>"
            f'<div class="season-content archive-season-body" style="{body_style}">'
            f'<div class="archive-season-container">{inner_html}</div>'
            "</div></div>"
        )

    contenido = f'<h2>{t_html(ctx, "archive_page_title")}</h2>{"".join(accordions)}'
    return crear_pagina_html(
        ctx,
        contenido,
        t_text(ctx, "site_title", "mk"),
        path_to_assets=".",
        current_page_id="archive",
        title_by_lang=title_map_for_key(ctx, "archive_page_title"),
        page_meta=meta_archive(ctx),
    )


def render_teams_page(ctx: SiteContext) -> str:
    """Render docs/klubovi.html."""
    dicts = ctx.pipe.dictionaries
    continuity = dicts.club_continuity
    skip_set = set(ctx.stats.team_names_to_skip_mk)

    # All distinct club names appearing in matches
    nombres_equipos: set[str] = set()
    seasons_set: set[str] = set()
    for p in ctx.pipe.partidos_df:
        if p.get("local"):
            nombres_equipos.add(str(p["local"]))
        if p.get("visitante"):
            nombres_equipos.add(str(p["visitante"]))
        s = str(p.get("competicion_temporada") or "")
        if s:
            seasons_set.add(s)

    equipos_dir: list[tuple[str, str]] = []
    for ent in ctx.pipe.entidades_maestro_df:
        orig = str(ent.get("original_name") or "")
        if orig not in nombres_equipos:
            continue
        if orig != resolver_club_canonico(orig, continuity):
            continue
        if orig in skip_set:
            continue
        if get_national_team_iso(ctx, orig) is not None:
            continue
        mk_name = str(ent.get("translated_name_mk") or orig)
        equipos_dir.append((orig, mk_name))

    equipos_dir.sort(key=lambda pair: mk_sort_key(pair[1]))

    recent_2_seasons = set(sorted(seasons_set, reverse=True)[:2])
    active_clubs_mk: set[str] = set()
    for p in ctx.pipe.partidos_df:
        if str(p.get("competicion_temporada") or "") in recent_2_seasons:
            if p.get("local"):
                active_clubs_mk.add(resolver_club_canonico(str(p["local"]), continuity))
            if p.get("visitante"):
                active_clubs_mk.add(resolver_club_canonico(str(p["visitante"]), continuity))

    langs = dicts.idiomas_soportados
    clubs_ph_json = json_dumps_safe(
        {lg: dicts.textos.get(lg, {}).get("clubs_search_placeholder") or "Filter club..." for lg in langs}
    )

    cards_html: list[str] = []
    for eq_mk, _ in equipos_dir:
        eq_slug = ctx.club_slug(eq_mk)
        is_act = eq_mk in active_clubs_mk
        names_all = {lg: get_entity_name(ctx, eq_mk, lg) for lg in langs}
        aliases_all = obtener_aliases_club(eq_mk, continuity)
        alias_names_all: list[str] = []
        seen_an: set[str] = set()
        for al in aliases_all:
            for lg in langs:
                nm = get_entity_name(ctx, al, lg)
                if nm and nm not in seen_an:
                    seen_an.add(nm)
                    alias_names_all.append(nm)
        q_joined = " ".join(generar_terminos_busqueda(nm) for nm in alias_names_all)
        q_terms: list[str] = []
        seen_qt: set[str] = set()
        for tok in q_joined.split():
            if tok and tok not in seen_qt:
                seen_qt.add(tok)
                q_terms.append(tok)
        q_str = " ".join(q_terms)

        href = pjoin(CARPETAS["timovi"], f"{eq_slug}.html")
        cards_html.append(
            f'<a href="{escape_html_attr(href)}" class="club-dir-card"'
            f' data-active="{"1" if is_act else "0"}"'
            f' data-q="{escape_html_attr(q_str)}"'
            f' data-sort-mk="{escape_html_attr(names_all["mk"])}"'
            f' data-sort-lat="{escape_html_attr(names_all["en"])}">'
            f'{get_logo_tag(ctx, eq_mk, css_class="club-dir-logo", size="sm", width=32, height=32)}'
            f'<span class="club-dir-name">{entity_name_spans(ctx, eq_mk)}</span>'
            "</a>"
        )

    placeholder_mk = dicts.textos.get("mk", {}).get("clubs_search_placeholder") or "\u0424\u0438\u043b\u0442\u0440\u0438\u0440\u0430\u0458 \u043a\u043b\u0443\u0431..."
    contenido = (
        f'<h2>{t_html(ctx, "teams_list_title")}</h2>'
        '<div class="directory-toolbar">'
        '<div class="segmented-control" id="clubs-scope-toggle" role="group">'
        f'<button type="button" class="seg-btn active" data-clubs-scope="all">{t_html(ctx, "clubs_filter_all")}</button>'
        f'<button type="button" class="seg-btn" data-clubs-scope="active">{t_html(ctx, "clubs_filter_active")}</button>'
        "</div>"
        f'<input type="text" id="clubs-filter-input" class="directory-filter-input" autocomplete="off"'
        f' data-placeholders="{escape_html_attr(clubs_ph_json)}"'
        f' placeholder="{escape_html_attr(placeholder_mk)}"/>'
        f'<span id="clubs-count-meta" class="directory-count-meta">{len(equipos_dir)}</span>'
        "</div>"
        f'<div id="clubs-directory-grid" class="clubs-grid">{"".join(cards_html)}</div>'
    )
    return crear_pagina_html(
        ctx,
        contenido,
        t_text(ctx, "site_title", "mk"),
        path_to_assets=".",
        current_page_id="teams",
        title_by_lang=title_map_for_key(ctx, "teams_list_title"),
        page_meta=meta_teams_directory(ctx, len(equipos_dir)),
    )


def render_players_page(ctx: SiteContext) -> str:
    """Render docs/fudbalerki.html with quick scope/position/club filters."""
    dicts = ctx.pipe.dictionaries
    langs = dicts.idiomas_soportados
    temp_actual = ctx.temporada_actual
    continuity = dicts.club_continuity

    def _coalesce_nz(val: Any, fallback: str) -> str:
        s = str(val).strip() if val is not None else ""
        return s if s else fallback

    pos_code_map = {
        "goalkeeper": "gk",
        "defender": "def",
        "midfielder": "mid",
        "forward": "fwd",
    }

    # Precompute current-season activity & canonical clubs per player
    active_pids: set[str] = set()
    active_club_by_pid: dict[str, set[str]] = defaultdict(set)
    career_clubs_by_pid: dict[str, set[str]] = defaultdict(set)
    for cr in ctx.stats.career_summary_jugadoras_df:
        pid_c = str(cr.get("id") or "").strip()
        eq_c = str(cr.get("equipo") or "").strip()
        ct_c = str(cr.get("competicion_temporada") or "").strip()
        if not pid_c or not eq_c or eq_c == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430":
            continue
        canon_c = resolver_club_canonico(eq_c, continuity) or eq_c
        career_clubs_by_pid[pid_c].add(canon_c)
        if ct_c == temp_actual and int(cr.get("Played") or 0) > 0:
            active_pids.add(pid_c)
            active_club_by_pid[pid_c].add(canon_c)

    all_club_mks = sorted(
        {c for cs in career_clubs_by_pid.values() for c in cs},
        key=mk_sort_key,
    )
    club_idx_map = {cmk: idx for idx, cmk in enumerate(all_club_mks)}
    club_opt_html: list[str] = [
        (
            f'<option value="" data-label-mk="{escape_html_attr(t_text(ctx, "players_filter_club_all", "mk"))}"'
            f' data-label-sq="{escape_html_attr(t_text(ctx, "players_filter_club_all", "sq"))}"'
            f' data-label-es="{escape_html_attr(t_text(ctx, "players_filter_club_all", "es"))}"'
            f' data-label-en="{escape_html_attr(t_text(ctx, "players_filter_club_all", "en"))}">'
            f'{escape_html_text(t_text(ctx, "players_filter_club_all", "mk"))}</option>'
        )
    ]
    for idx, cmk in enumerate(all_club_mks):
        c_mk = get_entity_name(ctx, cmk, "mk")
        c_sq = get_entity_name(ctx, cmk, "sq")
        c_es = get_entity_name(ctx, cmk, "es")
        c_en = get_entity_name(ctx, cmk, "en")
        club_opt_html.append(
            f'<option value="{idx}" data-label-mk="{escape_html_attr(c_mk)}"'
            f' data-label-sq="{escape_html_attr(c_sq)}"'
            f' data-label-es="{escape_html_attr(c_es)}"'
            f' data-label-en="{escape_html_attr(c_en)}">{escape_html_text(c_mk)}</option>'
        )

    pos_opts_spec = (
        ("", "players_filter_pos_all"),
        ("gk", "position_goalkeeper"),
        ("def", "position_defender"),
        ("mid", "position_midfielder"),
        ("fwd", "position_forward"),
    )
    pos_opt_html: list[str] = []
    for code, tkey in pos_opts_spec:
        pos_opt_html.append(
            f'<option value="{code}" data-label-mk="{escape_html_attr(t_text(ctx, tkey, "mk"))}"'
            f' data-label-sq="{escape_html_attr(t_text(ctx, tkey, "sq"))}"'
            f' data-label-es="{escape_html_attr(t_text(ctx, tkey, "es"))}"'
            f' data-label-en="{escape_html_attr(t_text(ctx, tkey, "en"))}">'
            f'{escape_html_text(t_text(ctx, tkey, "mk"))}</option>'
        )

    items: list[list[Any]] = []
    seen_ids: set[str] = set()
    for pr in ctx.stats.jugadoras_stats_df:
        raw_id = pr.get("id")
        pid = str(raw_id).strip() if raw_id is not None else ""
        if not pid or pid in seen_ids:
            continue
        seen_ids.add(pid)
        mk_n = _coalesce_nz(pr.get("PlayerName_mk"), pid)
        sq_n = _coalesce_nz(pr.get("PlayerName_sq"), mk_n)
        es_n = _coalesce_nz(pr.get("PlayerName_es"), mk_n)
        en_n = _coalesce_nz(pr.get("PlayerName_en"), mk_n)
        lat_v: Any = sq_n if (sq_n == es_n == en_n) else [sq_n, es_n, en_n]
        is_act = 1 if pid in active_pids else 0
        pos_c = pos_code_map.get(str(pr.get("posicion_final_unificada") or "").strip().lower(), "")
        c_idxs = sorted(club_idx_map[c] for c in career_clubs_by_pid.get(pid, ()) if c in club_idx_map)
        act_c_idxs = sorted(club_idx_map[c] for c in active_club_by_pid.get(pid, ()) if c in club_idx_map)
        items.append([pid, mk_n, lat_v, is_act, pos_c, c_idxs, act_c_idxs])

    players_ph_json = json_dumps_safe(
        {lg: dicts.textos.get(lg, {}).get("players_search_placeholder") or "Filter player..." for lg in langs}
    )
    placeholder_mk = dicts.textos.get("mk", {}).get("players_search_placeholder") or "\u0424\u0438\u043b\u0442\u0440\u0438\u0440\u0430\u0458 \u0444\u0443\u0434\u0431\u0430\u043b\u0435\u0440\u043a\u0430..."

    contenido = (
        f'<h2>{t_html(ctx, "players_list_title")}</h2>'
        '<div class="directory-toolbar players-directory-toolbar">'
        '<div class="segmented-control" id="players-scope-toggle" role="group">'
        f'<button type="button" class="seg-btn active" data-players-scope="all">{t_html(ctx, "players_filter_all")}</button>'
        f'<button type="button" class="seg-btn" data-players-scope="active">{t_html(ctx, "players_filter_active")}</button>'
        "</div>"
        f'<select id="players-pos-filter" class="directory-select" aria-label="Position">{"".join(pos_opt_html)}</select>'
        f'<select id="players-club-filter" class="directory-select" aria-label="Club">{"".join(club_opt_html)}</select>'
        f'<input type="text" id="players-filter-input" class="directory-filter-input" autocomplete="off"'
        f' data-placeholders="{escape_html_attr(players_ph_json)}"'
        f' placeholder="{escape_html_attr(placeholder_mk)}"/>'
        f'<span id="players-count-meta" class="directory-count-meta">{len(items)}</span>'
        "</div>"
        '<div id="players-letter-nav" class="letter-nav"></div>'
        '<div id="players-directory-list" class="player-list"></div>'
        f'<script id="players-directory-data" type="application/json">{json_dumps_safe(items)}</script>'
    )
    return crear_pagina_html(
        ctx,
        contenido,
        t_text(ctx, "site_title", "mk"),
        path_to_assets=".",
        current_page_id="players",
        title_by_lang=title_map_for_key(ctx, "players_list_title"),
        page_meta=meta_players_directory(ctx, len(items)),
    )


def render_about_page(ctx: SiteContext) -> str:
    """Render docs/za-proektot.html."""
    contenido = (
        f'<h2>{t_html(ctx, "about_page_title")}</h2>'
        f'<div class="about-content">{t_html(ctx, "about_page_content")}</div>'
    )
    return crear_pagina_html(
        ctx,
        contenido,
        t_text(ctx, "site_title", "mk"),
        path_to_assets=".",
        current_page_id="about",
        title_by_lang=title_map_for_key(ctx, "about_page_title"),
        page_meta=meta_about(ctx),
    )


def _collect_upcoming_season_matches(ctx: SiteContext) -> list[dict[str, Any]]:
    """Return all non-cancelled scheduled club matches of the current season, deterministically ordered."""
    season = ctx.temporada_actual
    out: list[dict[str, Any]] = []
    for p in ctx.pipe.partidos_df:
        if str(p.get("competicion_temporada") or "") != season:
            continue
        if bool(p.get("es_partido_seleccion")):
            continue
        if bool(p.get("es_cancelado")):
            continue
        if not bool(p.get("es_programado")):
            continue
        out.append(p)

    def _sort_key(m: dict[str, Any]) -> tuple[int, int, str, str]:
        f_dt = _parse_dmy(m.get("fecha"))
        h_s = str(m.get("hora") or "").strip()
        if not h_s or h_s == "00:00" or h_s.upper() == "NA":
            h_s = "99:99"
        return (
            0 if f_dt is not None else 1,
            f_dt.toordinal() if f_dt is not None else 9999999,
            h_s,
            str(m.get("id_partido") or ""),
        )

    out.sort(key=_sort_key)
    return out


def _render_agenda_match_card(ctx: SiteContext, p: dict[str, Any], *, path_to_root: str = ".") -> str:
    pid_s = str(p.get("id_partido") or "")
    cn = str(p.get("competicion_nombre") or "")
    ct = str(p.get("competicion_temporada") or "")
    c_ref = ctx.comp_by_name_season.get((cn, ct))
    cid = str(c_ref.get("competicion_id") or "") if c_ref else ""
    comp_lbl = comp_name_spans(ctx, c_ref, season_override="") if c_ref else escape_html_text(cn)

    f_dt = _parse_dmy(p.get("fecha"))
    ymd = f_dt.strftime("%Y-%m-%d") if f_dt is not None else ""
    fecha_txt = str(p.get("fecha") or "").strip()
    if fecha_txt.upper() == "NA":
        fecha_txt = ""
    hora_txt = str(p.get("hora") or "").strip()
    if not hora_txt or hora_txt == "00:00" or hora_txt.upper() == "NA":
        hora_txt = ""

    est_mk = ctx.estadio_by_match_id.get(pid_s) if pid_s else None
    stad_html = (
        f'<span class="agenda-stadium">{entity_name_spans(ctx, est_mk)}</span>'
        if est_mk
        else ""
    )
    has_link = bool(pid_s) and pid_s in ctx.generated_match_ids
    tag = "a" if has_link else "div"
    href_attr = (
        f' href="{escape_html_attr(pjoin(path_to_root, CARPETAS["partidos"], f"{pid_s}.html"))}"'
        if has_link
        else ""
    )
    time_badge = escape_html_text(hora_txt) if hora_txt else "—"
    return (
        f'<{tag} class="agenda-match-row{" is-link" if has_link else ""}"{href_attr} '
        f'data-comp-id="{escape_html_attr(cid)}" data-ymd="{escape_html_attr(ymd)}">'
        f'<div class="agenda-row-meta">'
        f'<span class="agenda-time">{time_badge}</span>'
        f'<span class="agenda-comp-pill">{comp_lbl}</span>'
        f"{stad_html}"
        "</div>"
        '<div class="agenda-row-teams">'
        '<span class="agenda-team agenda-team--home">'
        f'<span class="agenda-team-name">{entity_name_spans(ctx, p.get("local"))}</span>'
        f'{get_logo_tag(ctx, p.get("local"), css_class="mini-logo", size="sm", width=18, height=18)}'
        "</span>"
        '<span class="agenda-vs">vs</span>'
        '<span class="agenda-team agenda-team--away">'
        f'{get_logo_tag(ctx, p.get("visitante"), css_class="mini-logo", size="sm", width=18, height=18)}'
        f'<span class="agenda-team-name">{entity_name_spans(ctx, p.get("visitante"))}</span>'
        "</span>"
        "</div>"
        f"</{tag}>"
    )


def render_schedule_page(ctx: SiteContext) -> str:
    """Render docs/raspored.html — unified upcoming schedule across all current-season competitions."""
    upcoming = _collect_upcoming_season_matches(ctx)
    season = ctx.temporada_actual
    dated = [p for p in upcoming if _parse_dmy(p.get("fecha")) is not None]
    undated = [p for p in upcoming if _parse_dmy(p.get("fecha")) is None]

    # Unique competitions present in upcoming list
    comps_present: list[dict[str, Any]] = []
    seen_cids: set[str] = set()
    for p in upcoming:
        c_ref = ctx.comp_by_name_season.get((str(p.get("competicion_nombre") or ""), season))
        if c_ref and str(c_ref["competicion_id"]) not in seen_cids:
            seen_cids.add(str(c_ref["competicion_id"]))
            comps_present.append(c_ref)

    comp_pills = [
        (
            '<button type="button" class="agenda-comp-btn active" data-agenda-comp="all">'
            '<span class="lang-mk">Сите</span><span class="lang-sq">Të gjitha</span>'
            '<span class="lang-es">Todas</span><span class="lang-en">All</span></button>'
        )
    ]
    for c_ref in comps_present:
        cid = str(c_ref["competicion_id"])
        comp_pills.append(
            f'<button type="button" class="agenda-comp-btn" data-agenda-comp="{escape_html_attr(cid)}">'
            f'{comp_name_spans(ctx, c_ref, season_override="")}</button>'
        )

    day_names_i18n = {
        "mk": ("Пон", "Вто", "Сре", "Чет", "Пет", "Саб", "Нед"),
        "sq": ("Hën", "Mar", "Mër", "Enj", "Pre", "Sht", "Die"),
        "es": ("Lun", "Mar", "Mié", "Jue", "Vie", "Sáb", "Dom"),
        "en": ("Mon", "Tue", "Wed", "Thu", "Fri", "Sat", "Sun"),
    }

    dated_blocks: list[str] = []
    by_day: dict[dt.date, list[dict[str, Any]]] = defaultdict(list)
    for p in dated:
        d = _parse_dmy(p.get("fecha"))
        if d is not None:
            by_day[d].append(p)

    for d in sorted(by_day.keys()):
        wd = d.weekday()
        d_str = d.strftime("%d.%m.%Y")
        ymd = d.strftime("%Y-%m-%d")
        day_lbl = "".join(
            f'<span class="lang-{lg}">{day_names_i18n[lg][wd]}, {d_str}</span>'
            for lg in ("mk", "sq", "es", "en")
        )
        rows_html = "".join(_render_agenda_match_card(ctx, p, path_to_root=".") for p in by_day[d])
        dated_blocks.append(
            f'<div class="agenda-day-group" data-ymd="{ymd}">'
            f'<h3 class="agenda-day-heading">{day_lbl}</h3>'
            f'<div class="agenda-day-matches">{rows_html}</div>'
            "</div>"
        )

    undated_section = ""
    if undated:
        # Group undated by competition + next round only (limit noise while showing full upcoming rounds)
        by_comp_u: dict[str, list[dict[str, Any]]] = defaultdict(list)
        for p in undated:
            c_ref = ctx.comp_by_name_season.get((str(p.get("competicion_nombre") or ""), season))
            cid = str(c_ref["competicion_id"]) if c_ref else str(p.get("competicion_nombre") or "")
            by_comp_u[cid].append(p)

        u_blocks: list[str] = []
        for cid, plist in by_comp_u.items():
            # Show next 2 scheduled rounds per competition cleanly
            uniq_j = ordenar_jornadas(list({str(x.get("jornada") or "") for x in plist}), descendente=False)
            next_rounds = set(uniq_j[:2])
            subset = [x for x in plist if str(x.get("jornada") or "") in next_rounds]
            c_ref = ctx.comp_by_id.get(cid)
            chdr = comp_name_spans(ctx, c_ref) if c_ref else escape_html_text(cid)
            cards_u = "".join(_render_agenda_match_card(ctx, x, path_to_root=".") for x in subset)
            u_blocks.append(
                f'<div class="agenda-day-group agenda-tbc-group" data-comp-id="{escape_html_attr(cid)}">'
                f'<h4 class="agenda-tbc-comp">{chdr}</h4>'
                f'<div class="agenda-day-matches">{cards_u}</div>'
                "</div>"
            )
        tbc_hdr = (
            '<span class="lang-mk">Следни кола (термин дополнително)</span>'
            '<span class="lang-sq">Xhirot e ardhshme (orari do të konfirmohet)</span>'
            '<span class="lang-es">Próximas jornadas (fecha por confirmar)</span>'
            '<span class="lang-en">Upcoming rounds (date TBC)</span>'
        )
        undated_section = (
            '<section class="agenda-tbc-section">'
            f'<h3 class="agenda-section-sub">{tbc_hdr}</h3>'
            f'{"".join(u_blocks)}</section>'
        )

    cal_widget = render_cal_subscribe_widget("assets/cal/all.ics", path_to_root=".")
    week_toggle = ""
    if dated:
        week_toggle = (
            '<div class="segmented-control agenda-window-toggle" role="group">'
            '<button type="button" class="seg-btn active" data-agenda-window="all">'
            '<span class="lang-mk">Сите закажани</span><span class="lang-sq">Të gjitha</span>'
            '<span class="lang-es">Todos</span><span class="lang-en">All scheduled</span></button>'
            '<button type="button" class="seg-btn" data-agenda-window="week">'
            '<span class="lang-mk">Оваа недела</span><span class="lang-sq">Këtë javë</span>'
            '<span class="lang-es">Esta semana</span><span class="lang-en">This week</span></button>'
            "</div>"
        )

    empty_msg = ""
    if not dated and not undated:
        empty_msg = (
            '<p class="muted">'
            '<span class="lang-mk">Моментално нема закажани натпревари.</span>'
            '<span class="lang-sq">Aktualisht nuk ka ndeshje të planifikuara.</span>'
            '<span class="lang-es">No hay partidos programados actualmente.</span>'
            '<span class="lang-en">No scheduled fixtures at the moment.</span></p>'
        )

    contenido = (
        '<div class="agenda-page" id="agenda-page">'
        '<div class="agenda-page-head">'
        f'<h2 class="main-content-title">{t_html(ctx, "schedule_title")} ({escape_html_text(season)})</h2>'
        f'<div class="agenda-head-actions">{week_toggle}{cal_widget}</div>'
        "</div>"
        f'<div class="agenda-comp-filters">{"".join(comp_pills)}</div>'
        f'{empty_msg}'
        f'<div id="agenda-dated-container">{"".join(dated_blocks)}</div>'
        f"{undated_section}"
        "</div>"
    )

    site_title_mk = t_text(ctx, "site_title", "mk")
    titles = {
        "mk": f"Распоред ({season}) · {site_title_mk}",
        "sq": f"Orari ({season}) · {site_title_mk}",
        "es": f"Agenda de partidos ({season}) · {site_title_mk}",
        "en": f"Fixtures ({season}) · {site_title_mk}",
    }
    return crear_pagina_html(
        ctx,
        contenido,
        titles["mk"],
        path_to_assets=".",
        current_page_id="schedule",
        title_by_lang=titles,
        page_meta=meta_schedule(ctx),
    )


def render_404_page(ctx: SiteContext) -> str:
    """Render root-relative multilingual docs/404.html for Firebase Hosting."""
    heading = (
        '<span class="lang-mk">Страницата не е пронајдена</span>'
        '<span class="lang-sq">Faqja nuk u gjet</span>'
        '<span class="lang-es">Página no encontrada</span>'
        '<span class="lang-en">Page not found</span>'
    )
    body_txt = (
        '<span class="lang-mk">Оваа адреса можеби е променета или повеќе не постои. '
        'Користи го пребарувачот погоре или врати се на главните секции.</span>'
        '<span class="lang-sq">Kjo adresë mund të ketë ndryshuar ose nuk ekziston më. '
        'Përdor kërkimin më lart ose kthehu te seksionet kryesore.</span>'
        '<span class="lang-es">Esta dirección puede haber cambiado o ya no existir. '
        'Usa el buscador superior o vuelve a las secciones principales.</span>'
        '<span class="lang-en">This address may have moved or no longer exists. '
        'Use the search bar above or jump back to the main sections.</span>'
    )
    contenido = (
        '<section class="error-404-card">'
        '<div class="error-404-code" aria-hidden="true">404</div>'
        f'<h2 class="error-404-title">{heading}</h2>'
        f'<p class="error-404-desc">{body_txt}</p>'
        '<div class="error-404-actions">'
        f'<a class="error-404-btn error-404-btn--primary" href="/index.html">{t_html(ctx, "menu_home")}</a>'
        f'<a class="error-404-btn" href="/{ARCHIVOS["archive"]}.html">{t_html(ctx, "menu_archive")}</a>'
        f'<a class="error-404-btn" href="/{ARCHIVOS["teams"]}.html">{t_html(ctx, "menu_teams")}</a>'
        f'<a class="error-404-btn" href="/{ARCHIVOS["players"]}.html">{t_html(ctx, "menu_players")}</a>'
        "</div>"
        "</section>"
    )
    site_title_mk = t_text(ctx, "site_title", "mk")
    titles = {
        "mk": f"404 · Страницата не е пронајдена — {site_title_mk}",
        "sq": f"404 · Faqja nuk u gjet — {site_title_mk}",
        "es": f"404 · Página no encontrada — {site_title_mk}",
        "en": f"404 · Page not found — {site_title_mk}",
    }
    return crear_pagina_html(
        ctx,
        contenido,
        titles["mk"],
        path_to_assets="/",
        current_page_id="",
        title_by_lang=titles,
        page_meta=meta_404(),
    )
