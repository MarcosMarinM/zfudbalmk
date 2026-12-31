"""Generators for referee (sudii/), stadium (stadioni/), and staff (staff/) profile pages."""

from __future__ import annotations

import datetime as dt
import re
from collections import Counter, defaultdict
from typing import Any

from ..dictionaries import (
    MAKEDONIJA_MK,
    nt_category_sort_rank,
    obtener_clave_categoria_partido,
    resolver_club_canonico,
)
from ..text.collation import uca_root_sort_key
from ..text.slug import generar_id_seguro
from .context import CARPETAS, SiteContext
from .escape import escape_html_attr, escape_html_text, json_dumps_safe
from .helpers import (
    comp_name_spans,
    crear_migas_pan,
    crear_pagina_html,
    entity_name_spans,
    fmt_int,
    get_logo_tag,
    get_national_team_iso,
    nt_category_spans,
    nt_tournament_spans,
    ordenar_nombres_club_cronologico,
    pjoin,
    render_club_spans_unificados,
    render_person_role_links,
    render_role_label,
    t_html,
    t_text,
    title_map_for_entity,
)
from .seo import meta_referee, meta_stadium, meta_staff

_RE_DMY = re.compile(r"^\d{2}\.\d{2}\.\d{4}$")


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


def _date_desc_key(d: dt.date | None) -> tuple[int, int]:
    """Match R's arrange(desc(fecha_date)): valid dates descending, NAs last."""
    if d is None:
        return (1, 0)
    return (0, -d.toordinal())


def _match_score_and_link(
    ctx: SiteContext,
    partido: dict[str, Any],
    *,
    wrap_result_in_span: bool = False,
) -> tuple[bool, bool, str | None, str]:
    is_cancelled = bool(partido.get("es_cancelado"))
    is_official = bool(partido.get("es_resultado_oficial"))
    if is_cancelled and not is_official:
        res_html = t_html(ctx, "match_cancelled")
    else:
        res_txt = f"{fmt_int(partido.get('goles_local'))}-{fmt_int(partido.get('goles_visitante'))}"
        pl = partido.get("penales_local")
        pv = partido.get("penales_visitante")
        if pl is not None and pv is not None:
            res_txt = f"{res_txt} ({fmt_int(pl)}-{fmt_int(pv)})"
        if is_official:
            res_txt = f"{res_txt}*"
        res_esc = escape_html_text(res_txt)
        res_html = f"<span>{res_esc}</span>" if wrap_result_in_span else res_esc

    pid = partido.get("id_partido")
    pid_s = str(pid) if pid is not None else ""
    has_link = (not is_cancelled or is_official) and bool(pid_s) and pid_s in ctx.generated_match_ids
    href = pjoin("..", CARPETAS["partidos"], f"{pid_s}.html") if has_link else None
    return is_cancelled, is_official, href, res_html


def _render_sp_match_cell(
    ctx: SiteContext,
    partido: dict[str, Any],
    href: str | None,
    res_html: str,
) -> str:
    local = partido.get("local")
    visit = partido.get("visitante")
    inner = (
        '<span class="sp-team-side sp-team-home">'
        f'<span class="sp-team-name">{entity_name_spans(ctx, local)}</span>'
        f'{get_logo_tag(ctx, local, css_class="sp-table-logo")}'
        "</span>"
        f'<span class="sp-result">{res_html}</span>'
        '<span class="sp-team-side sp-team-away">'
        f'{get_logo_tag(ctx, visit, css_class="sp-table-logo")}'
        f'<span class="sp-team-name">{entity_name_spans(ctx, visit)}</span>'
        "</span>"
    )
    if href is not None:
        return f'<a href="{escape_html_attr(href)}" class="sp-match-cell sp-match-link">{inner}</a>'
    return f'<span class="sp-match-cell">{inner}</span>'


# ---------------------------------------------------------------------------
# 1. Referee profiles (sudii/<id>.html)
# ---------------------------------------------------------------------------
def _render_profile_history_filters(
    ctx: SiteContext,
    seasons: list[str],
    cat_keys: list[str],
) -> str:
    """Render compact season + category filter bar when a referee/staff profile spans multiple entries."""
    if len(seasons) <= 1 and len(cat_keys) <= 1:
        return ""
    all_lbl = (
        f'{t_text(ctx, "filter_all", "mk")}'
        if "filter_all" in ctx.pipe.dictionaries.textos.get("mk", {})
        else "Сите"
    )
    all_map = {
        "mk": ctx.pipe.dictionaries.textos.get("mk", {}).get("filter_all") or "Сите",
        "sq": ctx.pipe.dictionaries.textos.get("sq", {}).get("filter_all") or "Të gjitha",
        "es": ctx.pipe.dictionaries.textos.get("es", {}).get("filter_all") or "Todas",
        "en": ctx.pipe.dictionaries.textos.get("en", {}).get("filter_all") or "All",
    }
    cat_order = ("category_senior", "category_youth", "category_cadet", "category_other")
    ordered_cats = [c for c in cat_order if c in cat_keys] + [c for c in cat_keys if c not in cat_order]

    controls: list[str] = []
    if len(seasons) > 1:
        s_opts = [
            f'<option value="all" data-i18n-labels="{escape_html_attr(json_dumps_safe(all_map))}">{escape_html_text(all_lbl)}</option>'
        ]
        for s in seasons:
            s_opts.append(f'<option value="{escape_html_attr(s)}">{escape_html_text(s)}</option>')
        controls.append(
            '<div class="filter-group">'
            f'<label>{t_html(ctx, "player_season")}</label>'
            f'<select class="sp-hist-season-filter">{"".join(s_opts)}</select>'
            "</div>"
        )
    if len(ordered_cats) > 1:
        c_opts = [
            f'<option value="all" data-i18n-labels="{escape_html_attr(json_dumps_safe(all_map))}">{escape_html_text(all_lbl)}</option>'
        ]
        textos = ctx.pipe.dictionaries.textos
        for ck in ordered_cats:
            lbls = {lg: textos.get(lg, {}).get(ck) or ck for lg in ("mk", "sq", "es", "en")}
            c_opts.append(
                f'<option value="{escape_html_attr(ck)}" data-i18n-labels="{escape_html_attr(json_dumps_safe(lbls))}">'
                f'{escape_html_text(lbls["mk"])}</option>'
            )
        controls.append(
            '<div class="filter-group">'
            f'<label>{t_html(ctx, "category_header")}</label>'
            f'<select class="sp-hist-cat-filter">{"".join(c_opts)}</select>'
            "</div>"
        )
    return (
        '<div class="sp-history-filters">'
        f'{"".join(controls)}'
        '<span class="sp-hist-count-badge" aria-live="polite"></span>'
        "</div>"
    )


def list_referees_to_generate(ctx: SiteContext) -> list[tuple[str, str]]:
    """Return list of (arb_mk, slug) for all referee profiles (deterministic: most matches wins slug collision)."""
    mapa_lat = ctx.pipe.dictionaries.mapa_nombres_latinos
    skip_ids = set(ctx.stats.referee_ids_to_skip)
    by_slug: dict[str, tuple[str, int]] = {}
    seen_names: set[str] = set()
    for a in ctx.pipe.arbitros_df:
        nm = a.get("ime")
        if not nm or nm in seen_names:
            continue
        seen_names.add(nm)
        sl = generar_id_seguro(nm, mapa_lat)
        if sl and sl not in skip_ids:
            cnt = len(ctx.arbitros_by_name.get(str(nm), ()))
            prev = by_slug.get(sl)
            if prev is None or cnt > prev[1]:
                by_slug[sl] = (str(nm), cnt)
    return [(nm, sl) for sl, (nm, _) in by_slug.items()]


def render_referee_page(ctx: SiteContext, arb_mk: str, id_a: str) -> str:
    """Render docs/sudii/<id_a>.html."""
    arb_name_spans = entity_name_spans(ctx, arb_mk)
    arb_rows = ctx.arbitros_by_name.get(arb_mk, [])
    temporadas_summary = ctx.stats_arb_by_name.get(arb_mk, [])

    # Join arb_rows with valid_partidos_df (id_partido not None)
    joined_all: list[tuple[dict[str, Any], dict[str, Any]]] = []
    for ar in arb_rows:
        mid = ar.get("id_partido")
        p = ctx.partidos_by_id.get(str(mid)) if mid is not None else None
        if p is not None:
            joined_all.append((ar, p))

    by_comp: dict[tuple[str, str], list[tuple[dict[str, Any], dict[str, Any]]]] = defaultdict(list)
    for ar, p in joined_all:
        by_comp[(str(p.get("competicion_temporada") or ""), str(p.get("competicion_nombre") or ""))].append((ar, p))

    tbody_parts: list[str] = []
    seen_seasons: list[str] = []
    seen_cats: list[str] = []
    if temporadas_summary:
        for j, stage in enumerate(temporadas_summary, start=1):
            st_temp = str(stage.get("competicion_temporada") or "")
            st_comp = str(stage.get("competicion_nombre") or "")
            details_id = f"details-arbitro-{id_a}-{j}"
            stage_rows = list(by_comp.get((st_temp, st_comp), []))
            stage_rows.sort(key=lambda pair: _date_desc_key(_parse_dmy(pair[1].get("fecha"))))
            comp_ref = ctx.comp_by_name_season.get((st_comp, st_temp))
            if stage_rows and bool(stage_rows[0][1].get("es_partido_seleccion")):
                nombre_comp_html = nt_tournament_spans(ctx, stage_rows[0][1])
                cat_key = "category_other"
            else:
                nombre_comp_html = comp_name_spans(ctx, comp_ref) if comp_ref else escape_html_text(st_comp)
                cat_key = obtener_clave_categoria_partido(
                    comp_ref.get("categoria") if comp_ref else None, st_comp
                )
            if st_temp and st_temp not in seen_seasons:
                seen_seasons.append(st_temp)
            if cat_key and cat_key not in seen_cats:
                seen_cats.append(cat_key)

            det_rows_html: list[str] = []
            for ar, p in stage_rows:
                is_canc, is_off, href, res_html = _match_score_and_link(ctx, p, wrap_result_in_span=False)
                match_cell = _render_sp_match_cell(ctx, p, href, res_html)
                row_cls = "sp-match-row-cancelled" if (is_canc and not is_off) else "sp-clickable-row"
                href_attr = f' data-href="{escape_html_attr(href)}"' if href is not None else ""
                role_html = render_role_label(ctx, ar.get("uloga"), ar.get("uloga_raw"))
                det_rows_html.append(
                    f'<tr class="{row_cls}"{href_attr}>'
                    f'<td>{escape_html_text(str(p.get("fecha") or ""))}</td>'
                    f'<td>{escape_html_text(str(p.get("jornada") or ""))}</td>'
                    f"<td>{match_cell}</td>"
                    f"<td>{role_html}</td>"
                    "</tr>"
                )

            tabla_detalles = (
                '<div class="table-scroll-wrapper"><table class="sp-table">'
                "<thead><tr>"
                f'<th>{t_html(ctx, "team_header_date")}</th>'
                f'<th>{t_html(ctx, "round_prefix")}</th>'
                f'<th class="sp-col-match">{t_html(ctx, "match_header_match")}</th>'
                f'<th>{t_html(ctx, "referee_header_role")}</th>'
                "</tr></thead>"
                f'<tbody>{"".join(det_rows_html)}</tbody></table></div>'
            )

            n_m_stage = fmt_int(stage.get("num_matches"))
            tbody_parts.append(
                f'<tr class="summary-row" data-season="{escape_html_attr(st_temp)}" '
                f'data-cat="{escape_html_attr(cat_key)}" data-matches="{escape_html_attr(n_m_stage)}" '
                f'data-details-id="{escape_html_attr(details_id)}" '
                f'onclick="toggleDetails(\'{escape_html_attr(details_id)}\')">'
                f"<td>{escape_html_text(st_temp)}</td>"
                f"<td>{nombre_comp_html}</td>"
                f"<td>{n_m_stage}</td>"
                "</tr>"
                f'<tr id="{escape_html_attr(details_id)}" class="details-row" '
                f'data-season="{escape_html_attr(st_temp)}" data-cat="{escape_html_attr(cat_key)}">'
                f'<td colspan="3"><div class="details-content">{tabla_detalles}</div></td>'
                "</tr>"
            )
    else:
        tbody_parts.append(f'<tr><td colspan="3">{t_html(ctx, "player_no_matches")}</td></tr>')
    ref_filters_html = _render_profile_history_filters(ctx, seen_seasons, seen_cats)

    ciudad = arb_rows[0].get("ciudad") if arb_rows else None
    ciudad_sub_html = ""
    if ciudad and str(ciudad).strip():
        ciudad_s = str(ciudad)
        langs = ctx.pipe.dictionaries.idiomas_soportados
        city_trans = ctx.ciudades_by_mk_lang.get(ciudad_s, {})
        c_spans: list[str] = []
        for lg in langs:
            txt = city_trans.get(lg, ciudad_s) if lg != "mk" else ciudad_s
            c_spans.append(f'<span class="lang-{lg}">({escape_html_text(txt)})</span>')
        ciudad_sub_html = f'<span class="sp-city-subtitle">{"".join(c_spans)}</span>'

    titulo_html = f"<h2>{arb_name_spans}{ciudad_sub_html}</h2>"

    # Career summary strip (non-scheduled valid matches)
    hist_valid = [(ar, p) for ar, p in joined_all if not bool(p.get("es_programado"))]
    n_arb_total = len({str(p["id_partido"]) for _, p in hist_valid})
    n_arb_main = sum(1 for ar, _ in hist_valid if ar.get("uloga") == "referee_main")
    n_arb_asst = sum(
        1 for ar, _ in hist_valid if ar.get("uloga") in {"referee_asst1", "referee_asst2", "referee_asst4"}
    )
    n_arb_off = sum(
        1 for ar, _ in hist_valid if ar.get("uloga") in {"match_delegate", "match_kontrolor"}
    )
    n_arb_var = sum(
        1 for ar, _ in hist_valid if ar.get("uloga") in {"var_referee", "var_assistant", "var_operator"}
    )

    arb_cards_kpis = ""
    if n_arb_main > 0 and ctx.pipe.tarjetas_df_unificado:
        main_ids_played = {
            str(p["id_partido"])
            for ar, p in hist_valid
            if ar.get("uloga") == "referee_main"
            and not (bool(p.get("es_cancelado")) and not bool(p.get("es_resultado_oficial")))
        }
        if main_ids_played:
            n_y = 0
            n_da = 0
            n_dr = 0
            for mid in main_ids_played:
                for tj in ctx.tarjetas_by_match_id.get(mid, ()):
                    if bool(tj.get("es_cancelado")):
                        continue
                    tipo = tj.get("tipo")
                    motivo = str(tj.get("motivo") or "")
                    if tipo == "Amarilla":
                        n_y += 1
                    elif tipo == "Roja":
                        if motivo == "Doble amarilla":
                            n_da += 1
                        else:
                            n_dr += 1
            cards_pm_val = f"{round((n_y + n_dr) / len(main_ids_played), 2):.2f}"
            da_html = (
                f'<span class="sp-card-stat"><span class=\'card-icon-table yellow-red\'></span>{n_da}</span>'
                if n_da > 0
                else ""
            )
            arb_cards_kpis = (
                '<div class="sp-summary-kpi">'
                '<span class="sp-kpi-val sp-kpi-cards">'
                f'<span class="sp-card-stat"><span class=\'card-icon-table yellow\'></span>{n_y}</span>'
                f"{da_html}"
                f'<span class="sp-card-stat"><span class=\'card-icon-table red\'></span>{n_dr}</span>'
                "</span>"
                f'<span class="sp-kpi-lbl">{t_html(ctx, "referee_cards_shown")}</span>'
                "</div>"
                '<div class="sp-summary-kpi">'
                f'<span class="sp-kpi-val">{cards_pm_val}</span>'
                f'<span class="sp-kpi-lbl">{t_html(ctx, "referee_cards_per_match")}</span>'
                "</div>"
            )

    summary_strip = ""
    if n_arb_total > 0:
        kpis = [
            f'<div class="sp-summary-kpi"><span class="sp-kpi-val">{n_arb_total}</span><span class="sp-kpi-lbl">{t_html(ctx, "referee_header_matches")}</span></div>'
        ]
        if n_arb_main > 0:
            kpis.append(
                f'<div class="sp-summary-kpi"><span class="sp-kpi-val">{n_arb_main}</span><span class="sp-kpi-lbl">{t_html(ctx, "referee_as_main")}</span></div>'
            )
        if n_arb_asst > 0:
            kpis.append(
                f'<div class="sp-summary-kpi"><span class="sp-kpi-val">{n_arb_asst}</span><span class="sp-kpi-lbl">{t_html(ctx, "referee_as_assistant")}</span></div>'
            )
        if n_arb_off > 0:
            kpis.append(
                f'<div class="sp-summary-kpi"><span class="sp-kpi-val">{n_arb_off}</span><span class="sp-kpi-lbl">{t_html(ctx, "referee_as_official")}</span></div>'
            )
        if n_arb_var > 0:
            kpis.append(
                f'<div class="sp-summary-kpi"><span class="sp-kpi-val">{n_arb_var}</span><span class="sp-kpi-lbl">VAR</span></div>'
            )
        if arb_cards_kpis:
            kpis.append(arb_cards_kpis)
        summary_strip = f'<div class="sp-summary-strip"><div class="sp-summary-kpis">{"".join(kpis)}</div></div>'

    migas = crear_migas_pan(
        [(t_html(ctx, "referee_type"), None), (arb_name_spans, None)]
    )
    contenido = (
        f"{migas}"
        '<div class="sp-container">'
        f'<div class="sp-header">{titulo_html}{render_person_role_links(ctx, arb_mk, "referee", "..")}</div>'
        f"{summary_strip}"
        '<section class="sp-history-section">'
        f'<h3 class="sp-section-title">{t_html(ctx, "referee_history_by_competition")}</h3>'
        f"{ref_filters_html}"
        '<div class="table-scroll-wrapper"><table class="sp-table">'
        "<thead><tr>"
        f'<th>{t_html(ctx, "player_season")}</th>'
        f'<th>{t_html(ctx, "player_competition")}</th>'
        f'<th>{t_html(ctx, "referee_header_matches")}</th>'
        "</tr></thead>"
        f'<tbody>{"".join(tbody_parts)}</tbody>'
        "</table></div></section></div>"
    )
    return crear_pagina_html(
        ctx,
        contenido,
        t_text(ctx, "site_title", "mk"),
        path_to_assets="..",
        title_by_lang=title_map_for_entity(ctx, arb_mk),
        page_meta=meta_referee(ctx, arb_mk, id_a, total_matches=n_arb_total),
    )


# ---------------------------------------------------------------------------
# 2. Stadium profiles (stadioni/<id>.html)
# ---------------------------------------------------------------------------
def list_stadiums_to_generate(ctx: SiteContext) -> list[tuple[str, str]]:
    """Return list of (est_mk, slug) for all stadium profiles to generate (last-wins on slug collision)."""
    mapa_lat = ctx.pipe.dictionaries.mapa_nombres_latinos
    skip_ids = set(ctx.stats.stadium_ids_to_skip)
    by_slug: dict[str, str] = {}
    seen_names: set[str] = set()
    for e in ctx.pipe.estadios_df:
        if bool(e.get("es_programado")):
            continue
        nm = e.get("estadio")
        if not nm or nm in seen_names:
            continue
        seen_names.add(nm)
        sl = generar_id_seguro(nm, mapa_lat)
        if sl and sl not in skip_ids:
            by_slug[sl] = str(nm)
    return [(nm, sl) for sl, nm in by_slug.items()]


def render_stadium_page(ctx: SiteContext, est_mk: str, id_e: str) -> str:
    """Render docs/stadioni/<id_e>.html."""
    est_name_spans = entity_name_spans(ctx, est_mk)
    est_rows = ctx.estadios_by_name.get(est_mk, [])

    # Build match history rows
    historial: list[dict[str, Any]] = []
    for er in est_rows:
        mid = er.get("id_partido")
        if mid is None:
            continue
        p = ctx.partidos_by_id.get(str(mid))
        if p is not None and bool(p.get("es_programado")):
            p = None
        f_dt = _parse_dmy(er.get("fecha"))
        cn = str(er.get("competicion_nombre") or "")
        ct = str(er.get("competicion_temporada") or "")
        comp_ref = ctx.comp_by_name_season.get((cn, ct))
        temp_grp = ct.strip() if ct.strip() else (f_dt.strftime("%Y") if f_dt else "")
        historial.append(
            {
                "id_partido": str(mid),
                "fecha": er.get("fecha"),
                "fecha_date": f_dt,
                "local": er.get("local"),
                "visitante": er.get("visitante"),
                "competicion_nombre": cn,
                "competicion_temporada": ct,
                "comp_ref": comp_ref,
                "temporada_grupo": temp_grp,
                "goles_local": p.get("goles_local") if p else None,
                "goles_visitante": p.get("goles_visitante") if p else None,
                "penales_local": p.get("penales_local") if p else None,
                "penales_visitante": p.get("penales_visitante") if p else None,
                "jornada": p.get("jornada") if p else None,
                "es_cancelado": bool(p.get("es_cancelado")) if p else False,
                "es_resultado_oficial": bool(p.get("es_resultado_oficial")) if p else False,
                "partido": p,
            }
        )
    historial.sort(key=lambda r: _date_desc_key(r["fecha_date"]))

    by_temp: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for row in historial:
        by_temp[row["temporada_grupo"]].append(row)

    def _season_sort_key(tg: str) -> tuple[int, int, str]:
        dates = [r["fecha_date"] for r in by_temp[tg] if r["fecha_date"] is not None]
        if dates:
            max_ord = max(d.toordinal() for d in dates)
            return (0, -max_ord, tg)
        return (1, 0, tg)

    # Secondary desc on temporada_grupo: sort by max_fecha desc, then temporada_grupo desc
    seasons_meta = []
    for tg, rows in by_temp.items():
        dates = [r["fecha_date"] for r in rows if r["fecha_date"] is not None]
        max_ord = max(d.toordinal() for d in dates) if dates else None
        seasons_meta.append((tg, len(rows), max_ord))
    # Sort desc by temporada_grupo first (stable), then desc by max_ord (None last)
    seasons_meta.sort(key=lambda x: uca_root_sort_key(x[0]), reverse=True)
    seasons_meta.sort(key=lambda x: (1, 0) if x[2] is None else (0, -x[2]))

    tbody_parts: list[str] = []
    if seasons_meta:
        for j, (tg, num_m, _) in enumerate(seasons_meta, start=1):
            details_id = f"details-estadio-{id_e}-{j}"
            stage_rows = list(by_temp[tg])
            stage_rows.sort(key=lambda r: _date_desc_key(r["fecha_date"]))

            det_rows_html: list[str] = []
            for m in stage_rows:
                comp_ref = m["comp_ref"]
                p_ref = m.get("partido")
                if p_ref is not None and bool(p_ref.get("es_partido_seleccion")):
                    comp_el = nt_tournament_spans(ctx, p_ref)
                elif comp_ref is not None:
                    comp_el = comp_name_spans(ctx, comp_ref)
                else:
                    comp_el = escape_html_text(m["competicion_nombre"])
                is_canc, is_off, href, res_html = _match_score_and_link(ctx, m, wrap_result_in_span=True)
                match_cell = _render_sp_match_cell(ctx, m, href, res_html)
                row_cls = "sp-match-row-cancelled" if (is_canc and not is_off) else "sp-clickable-row"
                href_attr = f' data-href="{escape_html_attr(href)}"' if href is not None else ""
                det_rows_html.append(
                    f'<tr class="{row_cls}"{href_attr}>'
                    f'<td>{escape_html_text(str(m["fecha"] or ""))}</td>'
                    f"<td>{comp_el}</td>"
                    f'<td>{escape_html_text(str(m["jornada"] or ""))}</td>'
                    f"<td>{match_cell}</td>"
                    "</tr>"
                )

            tabla_det = (
                '<div class="table-scroll-wrapper"><table class="sp-table">'
                "<thead><tr>"
                f'<th>{t_html(ctx, "team_header_date")}</th>'
                f'<th>{t_html(ctx, "player_competition")}</th>'
                f'<th>{t_html(ctx, "round_prefix")}</th>'
                f'<th class="sp-col-match">{t_html(ctx, "match_header_match")}</th>'
                "</tr></thead>"
                f'<tbody>{"".join(det_rows_html)}</tbody></table></div>'
            )

            tbody_parts.append(
                f'<tr class="summary-row" onclick="toggleDetails(\'{escape_html_attr(details_id)}\')">'
                f"<td>{escape_html_text(tg)}</td>"
                f"<td>{num_m}</td>"
                "</tr>"
                f'<tr id="{escape_html_attr(details_id)}" class="details-row">'
                f'<td colspan="2"><div class="details-content">{tabla_det}</div></td>'
                "</tr>"
            )
    else:
        tbody_parts.append(f'<tr><td colspan="2">{t_html(ctx, "player_no_matches")}</td></tr>')

    # Summary strip
    est_total_matches = len(historial)
    est_total_seasons = len(seasons_meta)
    continuity = ctx.pipe.dictionaries.club_continuity
    skip_teams = set(ctx.stats.team_names_to_skip_mk)

    home_match_ids: dict[str, set[str]] = defaultdict(set)
    home_names_used: dict[str, list[str]] = defaultdict(list)
    for row in historial:
        loc = row.get("local")
        if not loc or not str(loc).strip():
            continue
        loc_s = str(loc)
        canon = resolver_club_canonico(loc_s, continuity) or loc_s
        home_match_ids[canon].add(row["id_partido"])
        if loc_s not in home_names_used[canon]:
            home_names_used[canon].append(loc_s)

    home_teams = [
        (canon, len(mids), home_names_used[canon])
        for canon, mids in home_match_ids.items()
        if get_national_team_iso(ctx, canon) is None and canon not in skip_teams
    ]
    home_teams.sort(key=lambda t: (-t[1], t[0]))
    home_teams = home_teams[:6]

    summary_strip = ""
    if est_total_matches > 0:
        chips_block = ""
        if home_teams:
            chips: list[str] = []
            for canon, n_cnt, names_used in home_teams:
                t_names_ord = ordenar_nombres_club_cronologico(ctx, names_used, canon)
                t_logo_mk = t_names_ord[-1]
                href_c = pjoin("..", CARPETAS["timovi"], f"{ctx.club_slug(canon)}.html")
                chips.append(
                    f'<a href="{escape_html_attr(href_c)}" class="sp-entity-chip">'
                    f'{get_logo_tag(ctx, t_logo_mk, css_class="mini-logo", size="sm", width=16, height=16)}'
                    f"{render_club_spans_unificados(ctx, t_names_ord)}"
                    f'<span class="sp-chip-count">({n_cnt})</span>'
                    "</a>"
                )
            chips_block = (
                '<div class="sp-summary-meta">'
                f'<span class="sp-summary-meta-lbl">{t_html(ctx, "stadium_teams")}</span>'
                f'<div class="sp-summary-chips">{"".join(chips)}</div>'
                "</div>"
            )
        summary_strip = (
            '<div class="sp-summary-strip">'
            '<div class="sp-summary-kpis">'
            f'<div class="sp-summary-kpi"><span class="sp-kpi-val">{est_total_matches}</span><span class="sp-kpi-lbl">{t_html(ctx, "stadium_total_matches")}</span></div>'
            f'<div class="sp-summary-kpi"><span class="sp-kpi-val">{est_total_seasons}</span><span class="sp-kpi-lbl">{t_html(ctx, "stadium_seasons")}</span></div>'
            "</div>"
            f"{chips_block}"
            "</div>"
        )

    migas = crear_migas_pan(
        [(t_html(ctx, "stadium_type"), None), (est_name_spans, None)]
    )
    contenido = (
        f"{migas}"
        '<div class="sp-container">'
        f'<div class="sp-header"><h2>{est_name_spans}</h2></div>'
        f"{summary_strip}"
        '<section class="sp-history-section">'
        f'<h3 class="sp-section-title">{t_html(ctx, "stadium_match_history")}</h3>'
        '<div class="table-scroll-wrapper"><table class="sp-table">'
        "<thead><tr>"
        f'<th>{t_html(ctx, "player_season")}</th>'
        f'<th>{t_html(ctx, "referee_header_matches")}</th>'
        "</tr></thead>"
        f'<tbody>{"".join(tbody_parts)}</tbody>'
        "</table></div></section></div>"
    )
    return crear_pagina_html(
        ctx,
        contenido,
        t_text(ctx, "site_title", "mk"),
        path_to_assets="..",
        title_by_lang=title_map_for_entity(ctx, est_mk),
        page_meta=meta_stadium(ctx, est_mk, id_e, total_matches=est_total_matches),
    )


# ---------------------------------------------------------------------------
# 3. Staff profiles (staff/<id>.html)
# ---------------------------------------------------------------------------
def list_staff_to_generate(ctx: SiteContext) -> list[tuple[str, str]]:
    """Return list of (staff_mk, slug) for all staff profiles (deterministic: most matches wins slug collision)."""
    mapa_lat = ctx.pipe.dictionaries.mapa_nombres_latinos
    skip_slugs = {generar_id_seguro(nm, mapa_lat) or "" for nm in ctx.stats.staff_names_to_skip}
    by_slug: dict[str, tuple[str, int]] = {}
    seen_names: set[str] = set()
    for s in ctx.pipe.staff_df:
        nm = s.get("nombre")
        if not nm or nm in seen_names:
            continue
        seen_names.add(nm)
        sl = generar_id_seguro(nm, mapa_lat)
        if sl and sl not in skip_slugs:
            cnt = len(ctx.staff_by_name.get(str(nm), ()))
            prev = by_slug.get(sl)
            if prev is None or cnt > prev[1]:
                by_slug[sl] = (str(nm), cnt)
    return [(nm, sl) for sl, (nm, _) in by_slug.items()]


def render_staff_page(ctx: SiteContext, staff_mk: str, id_s: str) -> str:
    """Render docs/staff/<id_s>.html."""
    staff_name_spans = entity_name_spans(ctx, staff_mk)
    staff_rows = ctx.staff_by_name.get(staff_mk, [])
    temporadas_summary = ctx.stats_staff_by_name.get(staff_mk, [])

    joined_all: list[tuple[dict[str, Any], dict[str, Any]]] = []
    for sr in staff_rows:
        mid = sr.get("id_partido")
        p = ctx.partidos_by_id.get(str(mid)) if mid is not None else None
        if p is not None:
            joined_all.append((sr, p))

    dom_joined = [(sr, p) for sr, p in joined_all if not bool(p.get("es_partido_seleccion"))]
    nt_joined = [
        (sr, p)
        for sr, p in joined_all
        if bool(p.get("es_partido_seleccion")) and sr.get("equipo") == MAKEDONIJA_MK
    ]
    dom_temporadas = [st for st in temporadas_summary if str(st.get("competicion_nombre") or "") != "\u0420\u0435\u043f\u0440\u0435\u0437\u0435\u043d\u0442\u0430\u0446\u0438\u0458\u0430"]

    by_comp: dict[tuple[str, str], list[tuple[dict[str, Any], dict[str, Any]]]] = defaultdict(list)
    for sr, p in dom_joined:
        by_comp[(str(p.get("competicion_temporada") or ""), str(p.get("competicion_nombre") or ""))].append((sr, p))

    tbody_parts: list[str] = []
    seen_seasons_s: list[str] = []
    seen_cats_s: list[str] = []
    if dom_temporadas:
        for j, stage in enumerate(dom_temporadas, start=1):
            st_temp = str(stage.get("competicion_temporada") or "")
            st_comp = str(stage.get("competicion_nombre") or "")
            details_id = f"details-staff-{id_s}-{j}"
            comp_ref = ctx.comp_by_name_season.get((st_comp, st_temp))
            nombre_comp_html = comp_name_spans(ctx, comp_ref) if comp_ref else escape_html_text(st_comp)
            cat_key = obtener_clave_categoria_partido(
                comp_ref.get("categoria") if comp_ref else None, st_comp
            )
            if st_temp and st_temp not in seen_seasons_s:
                seen_seasons_s.append(st_temp)
            if cat_key and cat_key not in seen_cats_s:
                seen_cats_s.append(cat_key)

            stage_rows = list(by_comp.get((st_temp, st_comp), []))
            stage_rows.sort(key=lambda pair: _date_desc_key(_parse_dmy(pair[1].get("fecha"))))

            det_rows_html: list[str] = []
            for sr, p in stage_rows:
                is_canc, is_off, href, res_html = _match_score_and_link(ctx, p, wrap_result_in_span=False)
                match_cell = _render_sp_match_cell(ctx, p, href, res_html)
                row_cls = "sp-match-row-cancelled" if (is_canc and not is_off) else "sp-clickable-row"
                href_attr = f' data-href="{escape_html_attr(href)}"' if href is not None else ""
                eq = sr.get("equipo")
                eq_html = entity_name_spans(ctx, eq) if eq is not None else ""
                rol = sr.get("rol")
                det_rows_html.append(
                    f'<tr class="{row_cls}"{href_attr}>'
                    f'<td>{escape_html_text(str(p.get("fecha") or ""))}</td>'
                    f"<td>{eq_html}</td>"
                    f"<td>{match_cell}</td>"
                    f'<td>{t_html(ctx, str(rol or ""))}</td>'
                    "</tr>"
                )

            tabla_det = (
                '<div class="table-scroll-wrapper"><table class="sp-table">'
                "<thead><tr>"
                f'<th>{t_html(ctx, "team_header_date")}</th>'
                f'<th>{t_html(ctx, "staff_header_team")}</th>'
                f'<th class="sp-col-match">{t_html(ctx, "match_header_match")}</th>'
                f'<th>{t_html(ctx, "staff_header_role")}</th>'
                "</tr></thead>"
                f'<tbody>{"".join(det_rows_html)}</tbody></table></div>'
            )

            n_m_st = fmt_int(stage.get("num_matches"))
            tbody_parts.append(
                f'<tr class="summary-row" data-season="{escape_html_attr(st_temp)}" '
                f'data-cat="{escape_html_attr(cat_key)}" data-matches="{escape_html_attr(n_m_st)}" '
                f'data-details-id="{escape_html_attr(details_id)}" '
                f'onclick="toggleDetails(\'{escape_html_attr(details_id)}\')">'
                f"<td>{escape_html_text(st_temp)}</td>"
                f"<td>{nombre_comp_html}</td>"
                f"<td>{n_m_st}</td>"
                "</tr>"
                f'<tr id="{escape_html_attr(details_id)}" class="details-row" '
                f'data-season="{escape_html_attr(st_temp)}" data-cat="{escape_html_attr(cat_key)}">'
                f'<td colspan="3"><div class="details-content">{tabla_det}</div></td>'
                "</tr>"
            )
    else:
        tbody_parts.append(f'<tr><td colspan="3">{t_html(ctx, "player_no_matches")}</td></tr>')
    staff_filters_html = _render_profile_history_filters(ctx, seen_seasons_s, seen_cats_s)

    # Summary strip (domestic clubs only; NT has its own dedicated block below)
    hist_valid = [(sr, p) for sr, p in dom_joined if not bool(p.get("es_programado"))]
    n_staff_dom = len({str(p["id_partido"]) for _, p in hist_valid})
    nt_valid = [(sr, p) for sr, p in nt_joined if not bool(p.get("es_programado"))]
    n_staff_nt = len({str(p["id_partido"]) for _, p in nt_valid})
    n_staff_total = n_staff_dom + n_staff_nt

    role_counts: Counter[str] = Counter()
    for sr, _ in hist_valid:
        rol = sr.get("rol")
        if rol and str(rol).strip():
            role_counts[str(rol)] += 1
    roles_sorted = sorted(role_counts.items(), key=lambda kv: (-kv[1], kv[0]))

    continuity = ctx.pipe.dictionaries.club_continuity
    skip_teams = set(ctx.stats.team_names_to_skip_mk)

    club_mids: dict[str, set[str]] = defaultdict(set)
    club_names_used: dict[str, list[str]] = defaultdict(list)
    for sr, p in hist_valid:
        eq = sr.get("equipo")
        if not eq or not str(eq).strip():
            continue
        eq_s = str(eq)
        canon = resolver_club_canonico(eq_s, continuity) or eq_s
        club_mids[canon].add(str(p["id_partido"]))
        if eq_s not in club_names_used[canon]:
            club_names_used[canon].append(eq_s)
    clubs_sorted = sorted(
        [(c, len(mids), club_names_used[c]) for c, mids in club_mids.items()],
        key=lambda t: (-t[1], t[0]),
    )[:8]

    # Head coach record
    hc_seen: set[tuple[str, str]] = set()
    hc_w = hc_d = hc_l = 0
    for sr, p in hist_valid:
        if sr.get("rol") != "head_coach":
            continue
        eq = sr.get("equipo")
        if not eq:
            continue
        if bool(p.get("es_cancelado")) and not bool(p.get("es_resultado_oficial")):
            continue
        gl = p.get("goles_local")
        gv = p.get("goles_visitante")
        if gl is None or gv is None:
            continue
        loc = p.get("local")
        vis = p.get("visitante")
        if eq != loc and eq != vis:
            continue
        key_hc = (str(p["id_partido"]), str(eq))
        if key_hc in hc_seen:
            continue
        hc_seen.add(key_hc)
        gf = float(gl) if eq == loc else float(gv)
        ga = float(gv) if eq == loc else float(gl)
        if gf > ga:
            hc_w += 1
        elif gf == ga:
            hc_d += 1
        else:
            hc_l += 1
    hc_p = hc_w + hc_d + hc_l
    hc_kpi = ""
    if hc_p > 0:
        hc_pct = f"{round(100.0 * hc_w / hc_p, 1):.1f}"
        hc_kpi = (
            '<div class="sp-summary-kpi">'
            f'<span class="sp-kpi-val">{hc_w}-{hc_d}-{hc_l}'
            f'<span class="sp-kpi-sub"> ({hc_pct}%)</span></span>'
            f'<span class="sp-kpi-lbl">{t_html(ctx, "staff_hc_record")} \u00b7 {hc_p} {t_html(ctx, "player_apps_short")}</span>'
            "</div>"
        )

    summary_strip = ""
    if n_staff_dom > 0:
        roles_block = ""
        if roles_sorted:
            r_chips = "".join(
                f'<span class="sp-role-tag">{t_html(ctx, r)}<span class="sp-chip-count">({n})</span></span>'
                for r, n in roles_sorted
            )
            roles_block = (
                '<div class="sp-summary-meta">'
                f'<span class="sp-summary-meta-lbl">{t_html(ctx, "staff_roles_label")}</span>'
                f'<div class="sp-summary-chips">{r_chips}</div>'
                "</div>"
            )
        clubs_block = ""
        if clubs_sorted:
            c_chips: list[str] = []
            for canon, n_cnt, names_used in clubs_sorted:
                c_names_ord = ordenar_nombres_club_cronologico(ctx, names_used, canon)
                c_logo_mk = c_names_ord[-1]
                is_link = get_national_team_iso(ctx, canon) is None and canon not in skip_teams
                inner = (
                    f'{get_logo_tag(ctx, c_logo_mk, css_class="mini-logo", size="sm", width=16, height=16)}'
                    f"{render_club_spans_unificados(ctx, c_names_ord)}"
                    f'<span class="sp-chip-count">({n_cnt})</span>'
                )
                if is_link:
                    href_c = pjoin("..", CARPETAS["timovi"], f"{ctx.club_slug(canon)}.html")
                    c_chips.append(f'<a href="{escape_html_attr(href_c)}" class="sp-entity-chip">{inner}</a>')
                else:
                    c_chips.append(f'<span class="sp-entity-chip">{inner}</span>')
            clubs_block = (
                '<div class="sp-summary-meta">'
                f'<span class="sp-summary-meta-lbl">{t_html(ctx, "staff_clubs_label")}</span>'
                f'<div class="sp-summary-chips">{"".join(c_chips)}</div>'
                "</div>"
            )
        summary_strip = (
            '<div class="sp-summary-strip">'
            '<div class="sp-summary-kpis">'
            f'<div class="sp-summary-kpi"><span class="sp-kpi-val">{n_staff_dom}</span><span class="sp-kpi-lbl">{t_html(ctx, "staff_header_matches")}</span></div>'
            f"{hc_kpi}"
            "</div>"
            f"{roles_block}{clubs_block}"
            "</div>"
        )

    # Dedicated National Team coaching/staff section (strictly separated from domestic clubs)
    nt_staff_section_html = ""
    if nt_valid:
        nt_roles: Counter[str] = Counter()
        nt_hc_seen: set[str] = set()
        nt_hc_w = nt_hc_d = nt_hc_l = 0
        nt_by_cat: dict[str, list[tuple[dict[str, Any], dict[str, Any]]]] = defaultdict(list)
        for sr, p in nt_valid:
            rol = sr.get("rol")
            if rol and str(rol).strip():
                nt_roles[str(rol)] += 1
            cat = str(p.get("categoria") or "A")
            nt_by_cat[cat].append((sr, p))
            if rol == "head_coach":
                mid_s = str(p["id_partido"])
                if mid_s not in nt_hc_seen and not (bool(p.get("es_cancelado")) and not bool(p.get("es_resultado_oficial"))):
                    gl = p.get("goles_local")
                    gv = p.get("goles_visitante")
                    if gl is not None and gv is not None:
                        nt_hc_seen.add(mid_s)
                        mk_h = p.get("local") == MAKEDONIJA_MK
                        gf = float(gl) if mk_h else float(gv)
                        ga = float(gv) if mk_h else float(gl)
                        if gf > ga:
                            nt_hc_w += 1
                        elif gf == ga:
                            nt_hc_d += 1
                        else:
                            nt_hc_l += 1

        nt_hc_p = nt_hc_w + nt_hc_d + nt_hc_l
        nt_hc_kpi = ""
        if nt_hc_p > 0:
            nt_hc_pct = f"{round(100.0 * nt_hc_w / nt_hc_p, 1):.1f}"
            nt_hc_kpi = (
                '<div class="sp-summary-kpi">'
                f'<span class="sp-kpi-val">{nt_hc_w}-{nt_hc_d}-{nt_hc_l}'
                f'<span class="sp-kpi-sub"> ({nt_hc_pct}%)</span></span>'
                f'<span class="sp-kpi-lbl">{t_html(ctx, "staff_hc_record")} \u00b7 {nt_hc_p} {t_html(ctx, "player_apps_short")}</span>'
                "</div>"
            )
        nt_role_chips = "".join(
            f'<span class="sp-role-tag">{t_html(ctx, r)}<span class="sp-chip-count">({n})</span></span>'
            for r, n in sorted(nt_roles.items(), key=lambda kv: (-kv[1], kv[0]))
        )
        nt_cats_sorted = sorted(nt_by_cat.keys(), key=nt_category_sort_rank)
        nt_tbody_parts: list[str] = []
        for idx_nc, cat in enumerate(nt_cats_sorted, start=1):
            det_id = f"details-staff-nt-{id_s}-{idx_nc}"
            rows_c = sorted(nt_by_cat[cat], key=lambda pair: _date_desc_key(_parse_dmy(pair[1].get("fecha"))))
            uniq_m_cat = len({str(p["id_partido"]) for _, p in rows_c})
            det_trs: list[str] = []
            for sr, p in rows_c:
                is_canc, is_off, href, res_html = _match_score_and_link(ctx, p, wrap_result_in_span=False)
                match_cell = _render_sp_match_cell(ctx, p, href, res_html)
                row_cls = "sp-match-row-cancelled" if (is_canc and not is_off) else "sp-clickable-row"
                href_attr = f' data-href="{escape_html_attr(href)}"' if href is not None else ""
                rol = sr.get("rol")
                det_trs.append(
                    f'<tr class="{row_cls}"{href_attr}>'
                    f'<td>{escape_html_text(str(p.get("fecha") or ""))}</td>'
                    f'<td>{nt_tournament_spans(ctx, p)}</td>'
                    f"<td>{match_cell}</td>"
                    f'<td>{t_html(ctx, str(rol or ""))}</td>'
                    "</tr>"
                )
            det_tbl = (
                '<div class="table-scroll-wrapper"><table class="sp-table">'
                "<thead><tr>"
                f'<th>{t_html(ctx, "team_header_date")}</th>'
                f'<th>{t_html(ctx, "nt_col_tournament")}</th>'
                f'<th class="sp-col-match">{t_html(ctx, "match_header_match")}</th>'
                f'<th>{t_html(ctx, "staff_header_role")}</th>'
                f'</tr></thead><tbody>{"".join(det_trs)}</tbody></table></div>'
            )
            nt_tbody_parts.append(
                f'<tr class="summary-row" onclick="toggleDetails(\'{escape_html_attr(det_id)}\')">'
                f"<td>{nt_category_spans(ctx, cat)}</td>"
                f"<td>{uniq_m_cat}</td>"
                "</tr>"
                f'<tr id="{escape_html_attr(det_id)}" class="details-row">'
                f'<td colspan="2"><div class="details-content">{det_tbl}</div></td>'
                "</tr>"
            )

        nt_hub_href = pjoin("..", CARPETAS["competiciones"], "reprezentacija.html")
        nt_staff_section_html = (
            '<section class="sp-history-section sp-nt-section">'
            f'<h3 class="sp-section-title sp-nt-title">{get_logo_tag(ctx, MAKEDONIJA_MK, css_class="mini-logo", width=20, height=20)}'
            f'<a href="{escape_html_attr(nt_hub_href)}">{t_html(ctx, "nt_staff_section_title")}</a></h3>'
            '<div class="sp-summary-strip sp-summary-strip--nt">'
            '<div class="sp-summary-kpis">'
            f'<div class="sp-summary-kpi"><span class="sp-kpi-val">{n_staff_nt}</span><span class="sp-kpi-lbl">{t_html(ctx, "staff_header_matches")}</span></div>'
            f"{nt_hc_kpi}"
            "</div>"
            '<div class="sp-summary-meta">'
            f'<span class="sp-summary-meta-lbl">{t_html(ctx, "staff_roles_label")}</span>'
            f'<div class="sp-summary-chips">{nt_role_chips}</div>'
            "</div></div>"
            '<div class="table-scroll-wrapper"><table class="sp-table">'
            "<thead><tr>"
            f'<th>{t_html(ctx, "category_header")}</th>'
            f'<th>{t_html(ctx, "staff_header_matches")}</th>'
            f'</tr></thead><tbody>{"".join(nt_tbody_parts)}</tbody>'
            "</table></div></section>"
        )

    # Current club (ONLY if participated in club matches in current season)
    temp_actual = ctx.temporada_actual
    curr_candidates: list[tuple[dt.date | None, float, str]] = []
    for sr, p in joined_all:
        eq = sr.get("equipo")
        if not eq or not str(eq).strip() or eq == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430":
            continue
        if str(p.get("competicion_temporada") or "") != temp_actual:
            continue
        if bool(p.get("es_partido_seleccion")):
            continue
        if str(eq) in skip_teams:
            continue
        if get_national_team_iso(ctx, str(eq)) is not None:
            continue
        f_dt = _parse_dmy(p.get("fecha"))
        try:
            id_num = float(p["id_partido"])
        except (TypeError, ValueError):
            id_num = float("-inf")
        curr_candidates.append((f_dt, id_num, str(eq)))

    staff_current_club_html = ""
    if curr_candidates:
        curr_candidates.sort(key=lambda t: (_date_desc_key(t[0]), -t[1]))
        st_club_mk = curr_candidates[0][2]
        club_href = pjoin("..", CARPETAS["timovi"], f"{ctx.club_slug(st_club_mk)}.html")
        staff_current_club_html = (
            '<div class="sp-current-club">'
            f'<span class="sp-current-club-lbl">{t_html(ctx, "team_type")} ({escape_html_text(temp_actual)})</span>'
            f'<a href="{escape_html_attr(club_href)}" class="sp-current-club-link">'
            f'{get_logo_tag(ctx, st_club_mk, css_class="mini-logo", size="sm", width=20, height=20)}'
            f"{entity_name_spans(ctx, st_club_mk)}"
            "</a></div>"
        )

    club_history_section_html = ""
    if dom_temporadas or not nt_staff_section_html:
        club_history_section_html = (
            '<section class="sp-history-section">'
            f'<h3 class="sp-section-title">{t_html(ctx, "staff_history_by_competition")}</h3>'
            f"{staff_filters_html}"
            '<div class="table-scroll-wrapper"><table class="sp-table">'
            "<thead><tr>"
            f'<th>{t_html(ctx, "player_season")}</th>'
            f'<th>{t_html(ctx, "player_competition")}</th>'
            f'<th>{t_html(ctx, "staff_header_matches")}</th>'
            "</tr></thead>"
            f'<tbody>{"".join(tbody_parts)}</tbody>'
            "</table></div></section>"
        )

    migas = crear_migas_pan(
        [(t_html(ctx, "staff_type"), None), (staff_name_spans, None)]
    )
    contenido = (
        f"{migas}"
        '<div class="sp-container">'
        f'<div class="sp-header"><h2>{staff_name_spans}</h2>{staff_current_club_html}{render_person_role_links(ctx, staff_mk, "staff", "..")}</div>'
        f"{summary_strip}"
        f"{club_history_section_html}"
        f"{nt_staff_section_html}"
        "</div>"
    )
    return crear_pagina_html(
        ctx,
        contenido,
        t_text(ctx, "site_title", "mk"),
        path_to_assets="..",
        title_by_lang=title_map_for_entity(ctx, staff_mk),
        page_meta=meta_staff(ctx, staff_mk, id_s, total_matches=n_staff_total),
    )
