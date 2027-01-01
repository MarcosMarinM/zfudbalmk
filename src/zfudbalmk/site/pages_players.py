"""Generator for individual player profile pages (igracki/<id>.html)."""

from __future__ import annotations

import datetime as dt
import re
from collections import defaultdict
from typing import Any

from ..bio_store import is_under_16, parse_iso_date_strict
from ..dictionaries import obtener_clave_categoria_partido, resolver_club_canonico
from .charts import render_player_career_chart
from .context import ARCHIVOS, CARPETAS, SiteContext
from .escape import escape_html_attr, escape_html_text, json_dumps_safe
from .helpers import (
    comp_name_spans,
    crear_migas_pan,
    crear_pagina_html,
    entity_name_spans,
    fmt_int,
    get_club_logo_path,
    get_entity_name,
    get_logo_tag,
    get_national_team_iso,
    ordenar_nombres_club_cronologico,
    pjoin,
    player_name_spans,
    render_club_spans_unificados,
    render_person_role_links,
    t_html,
    t_text,
    title_map_for_player,
)
from .seo import meta_player

_RE_DMY = re.compile(r"^\d{2}\.\d{2}\.\d{4}$")
_RE_EXCLUDE_CURRENT_COMP = re.compile(r"\u041f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438|\u0411\u0430\u0440\u0430\u0436")
_RE_FRIENDLY_COMP = re.compile(r"\u043f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438", re.IGNORECASE)
_RE_NON_ALNUM = re.compile(r"[^a-z0-9]")

_GLOBE_SVG = (
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="currentColor" width="24" height="24">'
    '<path d="M12 2C6.48 2 2 6.48 2 12s4.48 10 10 10 10-4.48 10-10S17.52 2 12 2zm-1 17.93c-3.95-.49-7-3.85-7-7.93 0-.62.08-1.21.21-1.79L8.35 12H11v7.93zM13 19.93V12h2.65l4.14 2.21c-.43 3.32-3.26 5.95-6.79 6.72zM13 4.07V10h2.65l4.14-2.21C19.37 4.56 16.54 2 13 2.07zM11 4.07c3.53 0 6.37 2.49 6.79 5.72L13 10H11V4.07zM4.26 8.21C4.08 7.43 4 6.64 4 5.86c0-1.03.24-2 .66-2.87l4.14 2.22H4.26zm.43 7.58c.2.6.46 1.17.78 1.7L9.61 14H4.69z"/></svg>'
)
_POS_SVG = (
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="currentColor" width="24" height="24">'
    '<path d="M12 2C6.48 2 2 6.48 2 12s4.48 10 10 10 10-4.48 10-10S17.52 2 12 2zm0 18c-4.41 0-8-3.59-8-8s3.59-8 8-8 8 3.59 8 8-3.59 8-8 8zm-1-13h2v6h-2zm0 8h2v2h-2z"/></svg>'
)
_DOB_SVG = (
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="currentColor" width="24" height="24">'
    '<path d="M19 3h-1V1h-2v2H8V1H6v2H5c-1.11 0-1.99.9-1.99 2L3 19c0 1.1.89 2 2 2h14c1.1 0 2-.9 2-2V5c0-1.1-.9-2-2-2zm0 16H5V8h14v11zM7 10h5v5H7z"/></svg>'
)
_PLACE_SVG = (
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="currentColor" width="24" height="24">'
    '<path d="M12 2C8.13 2 5 5.13 5 9c0 5.25 7 13 7 13s7-7.75 7-13c0-3.87-3.13-7-7-7zm0 9.5c-1.38 0-2.5-1.12-2.5-2.5s1.12-2.5 2.5-2.5 2.5 1.12 2.5 2.5-1.12 2.5-2.5 2.5z"/></svg>'
)
_STAT_APPS_SVG = '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" class="stat-icon"><path d="M17 21v-2a4 4 0 0 0-4-4H5a4 4 0 0 0-4 4v2"></path><circle cx="9" cy="7" r="4"></circle><path d="M23 21v-2a4 4 0 0 0-3-3.87"></path><path d="M16 3.13a4 4 0 0 1 0 7.75"></path></svg>'
_STAT_STARTER_SVG = '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" class="stat-icon"><circle cx="12" cy="12" r="10"></circle><polyline points="12 6 12 12 16 14"></polyline></svg>'
_STAT_SUBON_SVG = '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" class="stat-icon"><polyline points="15 3 21 3 21 9"></polyline><polyline points="9 21 3 21 3 15"></polyline><line x1="21" y1="3" x2="14" y2="10"></line><line x1="3" y1="21" x2="10" y2="14"></line></svg>'
_STAT_GOALS_SVG = '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" class="stat-icon"><circle cx="12" cy="12" r="2"></circle><path d="M16.24 7.76l-2.12 2.12M12 2v2M7.76 7.76l2.12 2.12M2 12h2M7.76 16.24l2.12-2.12M12 22v-2M16.24 16.24l-2.12-2.12M22 12h-2"></path></svg>'
_STAT_GA_SVG = '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" class="stat-icon"><circle cx="12" cy="12" r="9"/><line x1="15" y1="9" x2="9" y2="15"/><line x1="9" y1="9" x2="15" y2="15"/></svg>'
_STAT_CS_SVG = '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" class="stat-icon"><path d="M12 22s8-4 8-10V5l-8-3-8 3v7c0 6 8 10 8 10z"/><polyline points="9 12 11 14 15 10"/></svg>'
_CONTRIB_SVG = '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" width="15" height="15" aria-hidden="true"><path d="M12 20h9"/><path d="M16.5 3.5a2.121 2.121 0 1 1 3 3L7 19l-4 1 1-4Z"/></svg>'
_STORY_SVG = '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" width="15" height="15" aria-hidden="true"><rect x="6" y="2" width="12" height="20" rx="2"/><line x1="10" y1="18" x2="14" y2="18"/></svg>'
_LINK_SVG = '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" width="15" height="15" aria-hidden="true"><path d="M10 13a5 5 0 0 0 7.54.54l3-3a5 5 0 0 0-7.07-7.07l-1.72 1.71"/><path d="M14 11a5 5 0 0 0-7.54-.54l-3 3a5 5 0 0 0 7.07 7.07l1.71-1.71"/></svg>'

_COMPARE_SUMMARY_LABELS: dict[str, str] = {
    "mk": "Спореди со друга фудбалерка",
    "sq": "Krahaso me lojtare tjetër",
    "es": "Comparar con otra jugadora",
    "en": "Compare with another player",
}

_COMPARE_ICON_SVG = (
    '<svg class="player-compare-icon" viewBox="0 0 24 24" width="16" height="16" '
    'fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" '
    'stroke-linejoin="round" aria-hidden="true">'
    '<path d="M16 3l4 4-4 4"/><path d="M20 7H4"/>'
    '<path d="M8 21l-4-4 4-4"/><path d="M4 17h16"/>'
    "</svg>"
)

_COMPARE_CHEVRON_SVG = (
    '<svg class="player-compare-chevron" viewBox="0 0 24 24" width="16" height="16" '
    'fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" '
    'stroke-linejoin="round" aria-hidden="true"><polyline points="6 9 12 15 18 9"/></svg>'
)

_PITCH_COORDS: tuple[tuple[str, int, int], ...] = (
    ("SC", 50, 13),
    ("AML", 20, 27),
    ("AMC", 50, 27),
    ("AMR", 80, 27),
    ("ML", 20, 44),
    ("MC", 50, 44),
    ("MR", 80, 44),
    ("WBL", 15, 60),
    ("DM", 50, 60),
    ("WBR", 85, 60),
    ("DL", 20, 76),
    ("DC", 50, 76),
    ("DR", 80, 76),
    ("GK", 50, 90),
)

_CONTRIB_BTN_LABELS: dict[str, str] = {
    "mk": "Предложи или корегирај податоци",
    "sq": "Sugjero ose korrigjo të dhënat",
    "es": "Aportar o corregir datos",
    "en": "Suggest or correct info",
}


def _render_player_mini_pitch(primary_pos: str | None, secondary_pos: list[str]) -> str:
    """Render a compact, crisp football pitch SVG showing primary and secondary positions."""
    prim = (primary_pos or "").strip().upper()
    secs = {str(p).strip().upper() for p in (secondary_pos or ()) if p and str(p).strip().upper() != prim}
    if not prim and not secs:
        return ""
    dots: list[str] = []
    for code, cx, cy in _PITCH_COORDS:
        if code == prim:
            dots.append(
                f'<g class="pmp-node pmp-primary"><title>{code}</title>'
                f'<circle cx="{cx}" cy="{cy}" r="8.2"/>'
                f'<text x="{cx}" y="{cy + 2.4}" text-anchor="middle">{code}</text></g>'
            )
        elif code in secs:
            dots.append(
                f'<g class="pmp-node pmp-secondary"><title>{code}</title>'
                f'<circle cx="{cx}" cy="{cy}" r="7.2"/>'
                f'<text x="{cx}" y="{cy + 2.2}" text-anchor="middle">{code}</text></g>'
            )
        else:
            dots.append(f'<circle class="pmp-dot-off" cx="{cx}" cy="{cy}" r="1.4"/>')
    return (
        '<div class="player-pitch-mini" aria-label="Positions">'
        '<svg viewBox="0 0 100 104" width="118" height="124" role="img">'
        '<rect class="pmp-turf" x="0" y="0" width="100" height="104" rx="4"/>'
        '<rect class="pmp-stripe" x="0" y="13" width="100" height="13"/>'
        '<rect class="pmp-stripe" x="0" y="39" width="100" height="13"/>'
        '<rect class="pmp-stripe" x="0" y="65" width="100" height="13"/>'
        '<rect class="pmp-stripe" x="0" y="91" width="100" height="13"/>'
        '<rect class="pmp-line" x="4" y="4" width="92" height="96" rx="1"/>'
        '<line class="pmp-line" x1="4" y1="52" x2="96" y2="52"/>'
        '<circle class="pmp-line" cx="50" cy="52" r="11"/>'
        '<circle class="pmp-spot" cx="50" cy="52" r="1.1"/>'
        '<rect class="pmp-line" x="23" y="4" width="54" height="16"/>'
        '<rect class="pmp-line" x="36" y="4" width="28" height="6"/>'
        '<rect class="pmp-line" x="23" y="84" width="54" height="16"/>'
        '<rect class="pmp-line" x="36" y="94" width="28" height="6"/>'
        f'{"".join(dots)}'
        "</svg></div>"
    )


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
    return (1, 0) if d is None else (0, -d.toordinal())


def _season_start_int(s: str) -> int | None:
    try:
        return int(s[:2])
    except ValueError:
        return None


def list_players_to_generate(ctx: SiteContext) -> list[dict[str, Any]]:
    """Return list of player rows from jugadoras_stats_df (deduped by id, last-wins like R)."""
    skip_ids = set(ctx.stats.player_ids_to_skip)
    by_id: dict[str, dict[str, Any]] = {}
    for pl in ctx.stats.jugadoras_stats_df:
        pid = str(pl.get("id") or "")
        if not pid or pid in skip_ids:
            continue
        by_id[pid] = pl
    return list(by_id.values())


def render_player_page(ctx: SiteContext, jugadora: dict[str, Any]) -> str:
    """Render docs/igracki/<id>.html."""
    id_j = str(jugadora["id"])
    dicts = ctx.pipe.dictionaries
    langs = dicts.idiomas_soportados
    textos = dicts.textos
    temp_actual = ctx.temporada_actual
    skip_teams = set(ctx.stats.team_names_to_skip_mk)

    ap_rows = ctx.apariciones_by_player_id.get(id_j, [])

    # --- 1. BIO HEADER ITEMS ---
    info_items: list[str] = []

    # Current club (ONLY if played club matches in current season)
    curr_cands: list[tuple[dt.date | None, float, str]] = []
    for ap in ap_rows:
        eq = ap.get("equipo")
        if not eq or not str(eq).strip() or eq == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430":
            continue
        mid = ap.get("id_partido")
        p = ctx.partidos_by_id.get(str(mid)) if mid is not None else None
        temp_eff = (p.get("competicion_temporada") if p and p.get("competicion_temporada") is not None else ap.get("competicion_temporada"))
        if str(temp_eff or "") != temp_actual:
            continue
        if p is not None and bool(p.get("es_partido_seleccion")):
            continue
        if str(eq) in skip_teams:
            continue
        f_dt = _parse_dmy(p.get("fecha") if p else None)
        try:
            id_num = float(mid) if mid is not None else float("-inf")
        except (TypeError, ValueError):
            id_num = float("-inf")
        curr_cands.append((f_dt, id_num, str(eq)))

    curr_club_mk = ""
    if curr_cands:
        curr_cands.sort(key=lambda t: (_date_desc_key(t[0]), -t[1]))
        curr_club_mk = curr_cands[0][2]
        club_href = pjoin("..", CARPETAS["timovi"], f"{ctx.club_slug(curr_club_mk)}.html")
        info_items.append(
            '<div class="bio-item">'
            f'<div class="bio-icon">{get_logo_tag(ctx, curr_club_mk, css_class="player-bio-club-logo", size="sm", width=24, height=24)}</div>'
            '<div class="bio-text">'
            f'<span class="bio-label">{t_html(ctx, "team_type")} ({escape_html_text(temp_actual)})</span>'
            f'<span class="bio-value"><a href="{escape_html_attr(club_href)}" class="player-bio-club-link">{entity_name_spans(ctx, curr_club_mk)}</a></span>'
            "</div></div>"
        )

    # Nationality
    nac = jugadora.get("nacionalidad")
    if nac is not None and str(nac):
        nac_s = str(nac)
        iso = jugadora.get("codigo_iso")
        has_iso = iso is not None and bool(str(iso))
        if has_iso:
            icon_nac = f'<img src="https://kapowaz.github.io/square-flags/flags/{escape_html_attr(str(iso))}.svg" width="24" height="24" style="border-radius:2px;" loading="lazy"/>'
        else:
            icon_nac = _GLOBE_SVG

        lookup_key = str(iso).lower() if has_iso else nac_s
        p_row_match: dict[str, str | None] | None = None
        for pr in dicts.mapa_traducciones_paises:
            if pr.get("key") == lookup_key or pr.get("mk") == lookup_key:
                p_row_match = pr
                break
        nac_spans = []
        for lg in langs:
            val = p_row_match.get(lg) if p_row_match else None
            txt = str(val) if (val is not None and str(val)) else nac_s
            nac_spans.append(f'<span class="lang-{lg}">{escape_html_text(txt)}</span>')
        info_items.append(
            '<div class="bio-item">'
            f'<div class="bio-icon">{icon_nac}</div>'
            '<div class="bio-text">'
            f'<span class="bio-label">{t_html(ctx, "player_nationality")}</span>'
            f'<span class="bio-value">{"".join(nac_spans)}</span>'
            "</div></div>"
        )

    # Position
    pos_val = jugadora.get("posicion_final_unificada")
    if pos_val is not None and str(pos_val):
        pos_s = str(pos_val)
        pos_key = f"position_{pos_s}"
        pos_spans = "".join(
            f'<span class="lang-{lg}">{escape_html_text(textos.get(lg, {}).get(pos_key) or pos_s)}</span>'
            for lg in langs
        )
        info_items.append(
            '<div class="bio-item">'
            f'<div class="bio-icon">{_POS_SVG}</div>'
            '<div class="bio-text">'
            f'<span class="bio-label">{t_html(ctx, "player_position")}</span>'
            f'<span class="bio-value">{pos_spans}</span>'
            "</div></div>"
        )

    # Date of birth & age + Birth city (NEVER emitted publicly for players under 16)
    dob = jugadora.get("fecha_nacimiento")
    dob_date_obj: dt.date | None = None
    if dob is not None:
        try:
            dob_date_obj = parse_iso_date_strict(dob)
        except ValueError:
            dob_date_obj = None
    hide_minor_personal = is_under_16(dob_date_obj, ctx.clock.today)

    if dob is not None and not hide_minor_personal:
        if dob_date_obj is not None:
            dob_str = dob_date_obj.strftime("%d.%m.%Y")
        else:
            dob_str = str(dob)
        edad = jugadora.get("edad")
        edad_html = ""
        if edad is not None:
            e_spans = "".join(
                f'<span class="lang-{lg}">({fmt_int(edad)} {escape_html_text(textos.get(lg, {}).get("player_age_suffix") or "\u0433\u043e\u0434.")})</span>'
                for lg in langs
            )
            edad_html = f" {e_spans}"
        info_items.append(
            '<div class="bio-item">'
            f'<div class="bio-icon">{_DOB_SVG}</div>'
            '<div class="bio-text">'
            f'<span class="bio-label">{t_html(ctx, "player_birth_date")}</span>'
            f'<span class="bio-value">{escape_html_text(dob_str)}{edad_html}</span>'
            "</div></div>"
        )

    # Birth city (NEVER emitted publicly for players under 16)
    ciudad = jugadora.get("ciudad_nacimiento")
    if ciudad is not None and str(ciudad) and not hide_minor_personal:
        ciudad_s = str(ciudad)
        city_map = ctx.ciudades_by_mk_lang.get(ciudad_s, {})
        c_spans = []
        for lg in langs:
            txt = ciudad_s if lg == "mk" else city_map.get(lg, ciudad_s)
            c_spans.append(f'<span class="lang-{lg}">{escape_html_text(txt)}</span>')
        info_items.append(
            '<div class="bio-item">'
            f'<div class="bio-icon">{_PLACE_SVG}</div>'
            '<div class="bio-text">'
            f'<span class="bio-label">{t_html(ctx, "player_birth_place")}</span>'
            f'<span class="bio-value">{"".join(c_spans)}</span>'
            "</div></div>"
        )

    # --- 2. CURRENT SEASON SUMMARY CARD ---
    player_career = ctx.career_by_player_id.get(id_j, [])
    gk_player_comp = ctx.gk_stats_by_player_id.get(id_j, [])
    use_gk_metrics = str(pos_val or "") == "goalkeeper" and len(gk_player_comp) > 0

    stats_summary_card_html = ""
    if player_career:
        cur_rows = [
            r
            for r in player_career
            if str(r.get("competicion_temporada") or "") == temp_actual
            and str(r.get("equipo") or "") != "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430"
            and not _RE_EXCLUDE_CURRENT_COMP.search(str(r.get("competicion_nombre") or ""))
        ]
        if cur_rows:
            p_sum = sum(int(r.get("Played") or 0) for r in cur_rows)
            st_sum = sum(int(r.get("Starter") or 0) for r in cur_rows)
            g_sum = sum(int(r.get("Goals") or 0) for r in cur_rows)
            y_sum = sum(int(r.get("Yellows") or 0) for r in cur_rows)
            r_sum = sum(int(r.get("Reds") or 0) for r in cur_rows)
            p_sum = max(p_sum, st_sum)
            sub_on = max(0, p_sum - st_sum)

            gk_cur = (
                [
                    r
                    for r in gk_player_comp
                    if str(r.get("competicion_temporada") or "") == temp_actual
                    and not _RE_EXCLUDE_CURRENT_COMP.search(str(r.get("competicion_nombre") or ""))
                ]
                if use_gk_metrics
                else []
            )
            show_gk_card = use_gk_metrics and len(gk_cur) > 0
            if p_sum > 0:
                if show_gk_card:
                    ga_sum = sum(int(r.get("GA") or 0) for r in gk_cur)
                    cs_sum = sum(int(r.get("CS") or 0) for r in gk_cur)
                    mid_two = (
                        f'<div class="stat-item">{_STAT_GA_SVG}<span class="stat-value">{ga_sum}</span><span class="stat-label">{t_html(ctx, "gk_goals_conceded")}</span></div>'
                        f'<div class="stat-item">{_STAT_CS_SVG}<span class="stat-value">{cs_sum}</span><span class="stat-label">{t_html(ctx, "gk_clean_sheets_short")}</span></div>'
                    )
                else:
                    mid_two = (
                        f'<div class="stat-item">{_STAT_SUBON_SVG}<span class="stat-value">{sub_on}</span><span class="stat-label">{t_html(ctx, "player_sub_on")}</span></div>'
                        f'<div class="stat-item">{_STAT_GOALS_SVG}<span class="stat-value">{g_sum}</span><span class="stat-label">{t_html(ctx, "player_goals")}</span></div>'
                    )
                stats_summary_card_html = (
                    '<div class="stats-summary-card">'
                    f'<div class="season-tag">{escape_html_text(temp_actual)}</div>'
                    '<div class="stats-grid">'
                    f'<div class="stat-item">{_STAT_APPS_SVG}<span class="stat-value">{p_sum}</span><span class="stat-label">{t_html(ctx, "player_apps")}</span></div>'
                    f'<div class="stat-item">{_STAT_STARTER_SVG}<span class="stat-value">{st_sum}</span><span class="stat-label">{t_html(ctx, "player_starter")}</span></div>'
                    f"{mid_two}"
                    f'<div class="stat-item"><div class="stat-icon card-icon yellow"></div><span class="stat-value">{y_sum}</span><span class="stat-label">{t_html(ctx, "player_yellow_cards_short")}</span></div>'
                    f'<div class="stat-item"><div class="stat-icon card-icon red"></div><span class="stat-value">{r_sum}</span><span class="stat-label">{t_html(ctx, "player_red_cards_short")}</span></div>'
                    "</div></div>"
                )

    # --- 2b. COMPACT CAREER SUMMARY TABLE BY SEASON ---
    def _small_logo(tm: str) -> str:
        return get_logo_tag(ctx, tm, css_class="team-logo-small")

    club_grp: dict[tuple[str, str], dict[str, Any]] = {}
    for r in player_career:
        eq = str(r.get("equipo") or "")
        ct = str(r.get("competicion_temporada") or "")
        if eq == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430" or not ct or not eq.strip():
            continue
        k = (ct, eq)
        if k not in club_grp:
            club_grp[k] = {
                "competicion_temporada": ct,
                "equipo": eq,
                "Played": 0,
                "Starter": 0,
                "Minutes": 0.0,
                "Goals": 0,
                "Yellows": 0,
                "Reds": 0,
                "start_year": _season_start_int(ct),
            }
        g = club_grp[k]
        g["Played"] += int(r.get("Played") or 0)
        g["Starter"] += int(r.get("Starter") or 0)
        g["Minutes"] += float(r.get("Minutes") or 0)
        g["Goals"] += int(r.get("Goals") or 0)
        g["Yellows"] += int(r.get("Yellows") or 0)
        g["Reds"] += int(r.get("Reds") or 0)

    club_career_rows = sorted(
        club_grp.values(),
        key=lambda r: (
            (1, 0) if r["start_year"] is None else (0, -r["start_year"]),
            -r["Played"],
            r["equipo"],
        ),
    )

    career_summary_table_html = ""
    if club_career_rows:
        if use_gk_metrics:
            gk_st: dict[tuple[str, str], list[int]] = defaultdict(lambda: [0, 0])
            gk_s: dict[str, list[int]] = defaultdict(lambda: [0, 0])
            for gkr in gk_player_comp:
                ct = str(gkr.get("competicion_temporada") or "")
                tn = str(gkr.get("TeamNames_mk") or "")
                ga_v = int(gkr.get("GA") or 0)
                cs_v = int(gkr.get("CS") or 0)
                gk_st[(ct, tn)][0] += ga_v
                gk_st[(ct, tn)][1] += cs_v
                gk_s[ct][0] += ga_v
                gk_s[ct][1] += cs_v
            clubs_per_season: dict[str, int] = defaultdict(int)
            for cr in club_career_rows:
                clubs_per_season[cr["competicion_temporada"]] += 1

            gk_has_goals = sum(cr["Goals"] for cr in club_career_rows) > 0
            hdr_cells = [
                t_html(ctx, "player_season"),
                t_html(ctx, "team_type"),
                t_html(ctx, "player_apps"),
                t_html(ctx, "player_starter"),
                t_html(ctx, "player_mins"),
                t_html(ctx, "gk_ga"),
                t_html(ctx, "gk_cs"),
            ]
            if gk_has_goals:
                hdr_cells.append(t_html(ctx, "player_goals"))
            hdr_cells.extend(
                [
                    '<span class="card-icon-header yellow"></span>',
                    '<span class="card-icon-header red"></span>',
                ]
            )
            body_trs: list[str] = []
            for cr in club_career_rows:
                ct = cr["competicion_temporada"]
                eq = cr["equipo"]
                if (ct, eq) in gk_st:
                    ga_val: int | None = gk_st[(ct, eq)][0]
                    cs_val: int | None = gk_st[(ct, eq)][1]
                elif clubs_per_season[ct] == 1 and ct in gk_s:
                    ga_val = gk_s[ct][0]
                    cs_val = gk_s[ct][1]
                else:
                    ga_val = None
                    cs_val = None
                t_url = pjoin("..", CARPETAS["timovi"], f"{ctx.club_slug(eq)}.html")
                goals_td = f'<td>{cr["Goals"]}</td>' if gk_has_goals else ""
                body_trs.append(
                    "<tr>"
                    f'<td class="career-season-cell">{escape_html_text(ct)}</td>'
                    f'<td class="team-cell-with-logo">{_small_logo(eq)}<a href="{escape_html_attr(t_url)}">{entity_name_spans(ctx, eq)}</a></td>'
                    f'<td>{cr["Played"]}</td><td>{cr["Starter"]}</td><td>{fmt_int(cr["Minutes"])}</td>'
                    f'<td>{"-" if ga_val is None else ga_val}</td>'
                    f'<td>{"-" if cs_val is None else cs_val}</td>'
                    f'{goals_td}<td>{cr["Yellows"]}</td><td>{cr["Reds"]}</td>'
                    "</tr>"
                )
            tfoot_html = ""
            if len(club_career_rows) >= 2:
                tot_ga = sum(int(r.get("GA") or 0) for r in gk_player_comp)
                tot_cs = sum(int(r.get("CS") or 0) for r in gk_player_comp)
                tot_goals_td = f'<td>{sum(r["Goals"] for r in club_career_rows)}</td>' if gk_has_goals else ""
                tfoot_html = (
                    "<tfoot><tr>"
                    f'<td colspan="2">{t_html(ctx, "player_career_total")}</td>'
                    f'<td>{sum(r["Played"] for r in club_career_rows)}</td>'
                    f'<td>{sum(r["Starter"] for r in club_career_rows)}</td>'
                    f'<td>{fmt_int(sum(r["Minutes"] for r in club_career_rows))}</td>'
                    f"<td>{tot_ga}</td><td>{tot_cs}</td>{tot_goals_td}"
                    f'<td>{sum(r["Yellows"] for r in club_career_rows)}</td>'
                    f'<td>{sum(r["Reds"] for r in club_career_rows)}</td>'
                    "</tr></tfoot>"
                )
        else:
            hdr_cells = [
                t_html(ctx, "player_season"),
                t_html(ctx, "team_type"),
                t_html(ctx, "player_apps"),
                t_html(ctx, "player_starter"),
                t_html(ctx, "player_mins"),
                t_html(ctx, "player_goals"),
                '<span class="card-icon-header yellow"></span>',
                '<span class="card-icon-header red"></span>',
            ]
            body_trs = []
            for cr in club_career_rows:
                eq = cr["equipo"]
                t_url = pjoin("..", CARPETAS["timovi"], f"{ctx.club_slug(eq)}.html")
                body_trs.append(
                    "<tr>"
                    f'<td class="career-season-cell">{escape_html_text(cr["competicion_temporada"])}</td>'
                    f'<td class="team-cell-with-logo">{_small_logo(eq)}<a href="{escape_html_attr(t_url)}">{entity_name_spans(ctx, eq)}</a></td>'
                    f'<td>{cr["Played"]}</td><td>{cr["Starter"]}</td><td>{fmt_int(cr["Minutes"])}</td>'
                    f'<td>{cr["Goals"]}</td><td>{cr["Yellows"]}</td><td>{cr["Reds"]}</td>'
                    "</tr>"
                )
            tfoot_html = ""
            if len(club_career_rows) >= 2:
                tfoot_html = (
                    "<tfoot><tr>"
                    f'<td colspan="2">{t_html(ctx, "player_career_total")}</td>'
                    f'<td>{sum(r["Played"] for r in club_career_rows)}</td>'
                    f'<td>{sum(r["Starter"] for r in club_career_rows)}</td>'
                    f'<td>{fmt_int(sum(r["Minutes"] for r in club_career_rows))}</td>'
                    f'<td>{sum(r["Goals"] for r in club_career_rows)}</td>'
                    f'<td>{sum(r["Yellows"] for r in club_career_rows)}</td>'
                    f'<td>{sum(r["Reds"] for r in club_career_rows)}</td>'
                    "</tr></tfoot>"
                )

        ths = "".join(f"<th>{c}</th>" for c in hdr_cells)
        gk_cs_by_season: dict[str, int] = defaultdict(int)
        if use_gk_metrics:
            for gkr in gk_player_comp:
                ct_gk = str(gkr.get("competicion_temporada") or "").strip()
                if ct_gk and gkr.get("CS") is not None:
                    gk_cs_by_season[ct_gk] += int(gkr["CS"])
        player_career_chart_html = render_player_career_chart(
            ctx,
            player_career,
            gk_cs_by_season,
            use_gk_metrics=use_gk_metrics,
        )
        career_summary_table_html = (
            '<section class="career-summary-section">'
            f'<h3 class="career-summary-title">{t_html(ctx, "player_career_summary")}</h3>'
            f"{player_career_chart_html}"
            '<div class="table-scroll-wrapper">'
            '<table class="stats-table-season career-summary-table">'
            f'<thead><tr>{ths}</tr></thead><tbody>{"".join(body_trs)}</tbody>{tfoot_html}'
            "</table></div></section>"
        )

    # --- 2c. TOP SCORED RIVALS ---
    top_opponents_html = ""
    if not use_gk_metrics:
        g_player = [
            g
            for g in ctx.goles_by_player_id.get(id_j, ())
            if g.get("tipo") == "Normal" and not bool(g.get("es_cancelado"))
        ]
        if len(g_player) >= 3:
            ap_team_map: dict[str, str] = {}
            for ap in ap_rows:
                if ap.get("id_partido") is not None and ap.get("equipo") is not None:
                    mid_s = str(ap["id_partido"])
                    if mid_s not in ap_team_map:
                        ap_team_map[mid_s] = str(ap["equipo"])

            continuity = dicts.club_continuity
            opp_goals: dict[str, int] = defaultdict(int)
            opp_matches: dict[str, set[str]] = defaultdict(set)
            opp_names: dict[str, list[str]] = defaultdict(list)

            for g in g_player:
                mid = g.get("id_partido")
                if mid is None:
                    continue
                mid_s = str(mid)
                p = ctx.partidos_by_id.get(mid_s)
                if p is None:
                    continue
                if bool(p.get("es_partido_seleccion")):
                    continue
                if bool(p.get("es_cancelado")) and not bool(p.get("es_resultado_oficial")):
                    continue
                sc_team = ap_team_map.get(mid_s) or g.get("equipo_jugadora") or g.get("equipo_acreditado")
                loc = p.get("local")
                vis = p.get("visitante")
                if sc_team == loc:
                    opp_raw = vis
                elif sc_team == vis:
                    opp_raw = loc
                else:
                    opp_raw = None
                if not opp_raw or not str(opp_raw).strip():
                    continue
                opp_raw_s = str(opp_raw)
                opp_canon = resolver_club_canonico(opp_raw_s, continuity) or opp_raw_s
                opp_goals[opp_canon] += 1
                opp_matches[opp_canon].add(mid_s)
                if opp_raw_s not in opp_names[opp_canon]:
                    opp_names[opp_canon].append(opp_raw_s)

            opp_list = sorted(
                [(c, opp_goals[c], len(opp_matches[c]), opp_names[c]) for c in opp_goals],
                key=lambda t: (-t[1], -t[2], t[0]),
            )[:8]

            if len(opp_list) >= 2:
                r_rows: list[str] = []
                for opp_mk, g_cnt, _, names_used in opp_list:
                    names_ord = ordenar_nombres_club_cronologico(ctx, names_used, opp_mk)
                    logo_mk = names_ord[-1]
                    if get_national_team_iso(ctx, opp_mk) is None:
                        opp_href = pjoin("..", CARPETAS["timovi"], f"{ctx.club_slug(opp_mk)}.html")
                        name_el = f'<a href="{escape_html_attr(opp_href)}" class="player-rival-name">{render_club_spans_unificados(ctx, names_ord)}</a>'
                    else:
                        name_el = f'<span class="player-rival-name">{render_club_spans_unificados(ctx, names_ord)}</span>'
                    r_rows.append(
                        '<div class="player-rival-row">'
                        f'<span class="player-rival-left">{get_logo_tag(ctx, logo_mk, css_class="mini-logo", size="sm", width=18, height=18)}{name_el}</span>'
                        f'<span class="player-rival-val">{g_cnt}</span>'
                        "</div>"
                    )
                top_opponents_html = (
                    '<details class="player-rivals-details">'
                    f'<summary class="player-rivals-summary">{t_html(ctx, "player_top_opponents")}</summary>'
                    f'<div class="player-rivals-grid">{"".join(r_rows)}</div>'
                    "</details>"
                )

    # --- 2c. SENIOR CAREER MILESTONES (debut, first goal, 50/100+ apps, hat-tricks, scoring streak) ---
    milestones_html = ""
    if ap_rows:
        sen_by_mid: dict[str, dict[str, Any]] = {}
        for ap in ap_rows:
            mid = ap.get("id_partido")
            if mid is None:
                continue
            mid_s = str(mid)
            if mid_s in sen_by_mid:
                continue
            p = ctx.partidos_by_id.get(mid_s)
            if p is None:
                continue
            if bool(p.get("es_partido_seleccion")):
                continue
            if bool(p.get("es_cancelado")) or bool(p.get("es_resultado_oficial")) or bool(p.get("es_programado")):
                continue
            cn = str(p.get("competicion_nombre") or "")
            if _RE_FRIENDLY_COMP.search(cn):
                continue
            if obtener_clave_categoria_partido(p.get("categoria"), cn) != "category_senior":
                continue
            eq = str(ap.get("equipo") or "").strip()
            loc = str(p.get("local") or "")
            vis = str(p.get("visitante") or "")
            opp = vis if eq == loc else (loc if eq == vis else (vis or loc))
            ct = str(p.get("competicion_temporada") or "")
            f_str = str(p.get("fecha") or "").strip()
            f_dt = _parse_dmy(f_str)
            g_list_m = [
                g for g in ctx.goles_by_match_player.get((mid_s, id_j), ())
                if g.get("tipo") == "Normal" and not bool(g.get("es_cancelado"))
            ]
            sen_by_mid[mid_s] = {
                "id_partido": mid_s,
                "equipo": eq,
                "opponent": opp,
                "fecha": f_str,
                "fecha_date": f_dt,
                "season": ct,
                "season_num": _season_start_int(ct) or 9999,
                "goals": len(g_list_m),
                "goal_mins": sorted(
                    int(float(g["minuto"])) for g in g_list_m if g.get("minuto") is not None
                ),
            }

        sen_matches = sorted(
            sen_by_mid.values(),
            key=lambda m: (
                1 if m["fecha_date"] is None else 0,
                m["fecha_date"] or dt.date.max,
                m["season_num"],
                int(m["id_partido"]) if m["id_partido"].isdigit() else 0,
            ),
        )

        if sen_matches:
            def _ms_match_link(m: dict[str, Any]) -> str:
                mid_s = m["id_partido"]
                opp_sp = entity_name_spans(ctx, m["opponent"])
                label = f"vs {opp_sp}"
                if mid_s in ctx.generated_match_ids:
                    href = pjoin("..", CARPETAS["partidos"], f"{mid_s}.html")
                    return f'<a href="{escape_html_attr(href)}" class="ms-match-link">{label}</a>'
                return label

            def _age_at_date_spans(on_date: dt.date | None) -> str:
                if dob_date_obj is None or hide_minor_personal or on_date is None:
                    return ""
                age_d = on_date.year - dob_date_obj.year - (
                    (on_date.month, on_date.day) < (dob_date_obj.month, dob_date_obj.day)
                )
                if age_d < 10 or age_d > 65:
                    return ""
                spans = "".join(
                    f'<span class="lang-{lg}">({age_d} {escape_html_text(textos.get(lg, {}).get("today_turns_age") or "years old")})</span>'
                    for lg in langs
                )
                return f' <span class="ms-age">{spans}</span>'

            ms_cards: list[str] = []

            # 1. Senior debut
            deb = sen_matches[0]
            deb_date = escape_html_text(deb["fecha"] or deb["season"])
            deb_club = (
                f'<span class="ms-club">{get_logo_tag(ctx, deb["equipo"], css_class="mini-logo", size="sm", width=15, height=15)}'
                f'{entity_name_spans(ctx, deb["equipo"])}</span>'
                if deb["equipo"]
                else ""
            )
            ms_cards.append(
                '<div class="player-milestone-item">'
                f'<span class="ms-label">{t_html(ctx, "milestone_senior_debut")}</span>'
                f'<span class="ms-main">{deb_date}{_age_at_date_spans(deb["fecha_date"])}</span>'
                f'<span class="ms-sub">{deb_club}{" · " if deb_club else ""}{_ms_match_link(deb)}</span>'
                "</div>"
            )

            # 2. First senior goal
            first_goal_m = next((m for m in sen_matches if m["goals"] > 0), None)
            if first_goal_m is not None:
                fg_date = escape_html_text(first_goal_m["fecha"] or first_goal_m["season"])
                fg_min = ""
                if first_goal_m["goal_mins"]:
                    m0 = first_goal_m["goal_mins"][0]
                    fg_min_sp = "".join(
                        f'<span class="lang-{lg}">{m0} {"мин" if lg == "mk" else "min"}</span>'
                        for lg in langs
                    )
                    fg_min = f" · {fg_min_sp}"
                ms_cards.append(
                    '<div class="player-milestone-item">'
                    f'<span class="ms-label">{t_html(ctx, "milestone_first_senior_goal")}</span>'
                    f'<span class="ms-main">{fg_date}{fg_min}</span>'
                    f'<span class="ms-sub">{_ms_match_link(first_goal_m)}</span>'
                    "</div>"
                )

            # 3. 50 / 100 / 150 / 200 senior appearance milestone
            if len(sen_matches) >= 50:
                step_n = (len(sen_matches) // 50) * 50
                m_step = sen_matches[step_n - 1]
                st_date = escape_html_text(m_step["fecha"] or m_step["season"])
                ord_spans = (
                    f'<span class="lang-mk">{step_n}.</span>'
                    f'<span class="lang-sq">{step_n}.</span>'
                    f'<span class="lang-es">{step_n}.º</span>'
                    f'<span class="lang-en">{step_n}th</span>'
                )
                ms_cards.append(
                    '<div class="player-milestone-item">'
                    f'<span class="ms-label">{ord_spans} {t_html(ctx, "milestone_senior_apps")}</span>'
                    f'<span class="ms-main">{st_date}</span>'
                    f'<span class="ms-sub">{_ms_match_link(m_step)}</span>'
                    "</div>"
                )

            # 4. Senior hat-tricks (3+ goals in one match)
            ht_matches = [m for m in sen_matches if m["goals"] >= 3]
            if ht_matches:
                best_ht = max(
                    ht_matches,
                    key=lambda m: (
                        m["goals"],
                        -(m["fecha_date"].toordinal() if m["fecha_date"] is not None else 9999999),
                    ),
                )
                max_lbl = (
                    f'<span class="lang-mk">макс. {best_ht["goals"]}</span>'
                    f'<span class="lang-sq">maks. {best_ht["goals"]}</span>'
                    f'<span class="lang-es">máx. {best_ht["goals"]}</span>'
                    f'<span class="lang-en">best {best_ht["goals"]}</span>'
                )
                ms_cards.append(
                    '<div class="player-milestone-item">'
                    f'<span class="ms-label">{t_html(ctx, "milestone_hat_tricks")}</span>'
                    f'<span class="ms-main">{len(ht_matches)}</span>'
                    f'<span class="ms-sub">{max_lbl} · {_ms_match_link(best_ht)}</span>'
                    "</div>"
                )

            # 5. Longest senior scoring streak (>= 3 consecutive played senior matches)
            best_run_len = 0
            best_run_goals = 0
            best_run_period = ""
            cur_len = 0
            cur_goals = 0
            cur_start_s = ""
            for m in sen_matches:
                if m["goals"] > 0:
                    if cur_len == 0:
                        cur_start_s = m["season"]
                    cur_len += 1
                    cur_goals += m["goals"]
                    if cur_len > best_run_len or (cur_len == best_run_len and cur_goals > best_run_goals):
                        best_run_len = cur_len
                        best_run_goals = cur_goals
                        s_end = m["season"]
                        best_run_period = cur_start_s if cur_start_s == s_end else f"{cur_start_s}\u2013{s_end}"
                else:
                    cur_len = 0
                    cur_goals = 0
            if best_run_len >= 3:
                run_sub = (
                    f'<span class="lang-mk">{best_run_len} натп. по ред · {best_run_goals} гола</span>'
                    f'<span class="lang-sq">{best_run_len} ndeshje radhazi · {best_run_goals} gola</span>'
                    f'<span class="lang-es">{best_run_len} partidos seguidos · {best_run_goals} goles</span>'
                    f'<span class="lang-en">{best_run_len} matches in a row · {best_run_goals} goals</span>'
                )
                per_txt = f" ({escape_html_text(best_run_period)})" if best_run_period else ""
                ms_cards.append(
                    '<div class="player-milestone-item">'
                    f'<span class="ms-label">{t_html(ctx, "milestone_scoring_streak")}</span>'
                    f'<span class="ms-main">{best_run_len}{per_txt}</span>'
                    f'<span class="ms-sub">{run_sub}</span>'
                    "</div>"
                )

            if ms_cards:
                milestones_html = (
                    '<section class="player-milestones-section">'
                    f'<h3 class="player-milestones-title">{t_html(ctx, "player_milestones_title")}</h3>'
                    f'<div class="player-milestones-grid">{"".join(ms_cards)}</div>'
                    "</section>"
                )

    # --- 3. SEASON ACCORDION ---
    career_accordion_html = ""
    if player_career:
        # Enrich apariciones with match details
        partidos_det: list[dict[str, Any]] = []
        for ap in ap_rows:
            mid = ap.get("id_partido")
            mid_s = str(mid) if mid is not None else None
            p = ctx.partidos_by_id.get(mid_s) if mid_s is not None else None
            cn = (p.get("competicion_nombre") if p and p.get("competicion_nombre") is not None else ap.get("competicion_nombre"))
            ct = (p.get("competicion_temporada") if p and p.get("competicion_temporada") is not None else ap.get("competicion_temporada"))
            comp_ref = ctx.comp_by_name_season.get((str(cn or ""), str(ct or "")))
            partidos_det.append(
                {
                    "id_partido": mid_s,
                    "equipo": ap.get("equipo"),
                    "minutos_jugados": ap.get("minutos_jugados"),
                    "local": p.get("local") if p else None,
                    "visitante": p.get("visitante") if p else None,
                    "goles_local": p.get("goles_local") if p else None,
                    "goles_visitante": p.get("goles_visitante") if p else None,
                    "penales_local": p.get("penales_local") if p else None,
                    "penales_visitante": p.get("penales_visitante") if p else None,
                    "fecha": p.get("fecha") if p else None,
                    "fecha_date": _parse_dmy(p.get("fecha") if p else None),
                    "es_partido_seleccion": bool(p.get("es_partido_seleccion")) if p else False,
                    "categoria": p.get("categoria") if p else None,
                    "es_cancelado": bool(p.get("es_cancelado")) if p else False,
                    "es_resultado_oficial": bool(p.get("es_resultado_oficial")) if p else False,
                    "competicion_nombre": str(cn or ""),
                    "competicion_temporada": str(ct or ""),
                    "comp_ref": comp_ref,
                }
            )

        # Distinct club seasons preserving order from player_career
        seasons_list: list[tuple[str, str, int]] = []
        seen_club_s: set[str] = set()
        for r in player_career:
            ct = str(r.get("competicion_temporada") or "")
            if ct and ct not in seen_club_s:
                seen_club_s.add(ct)
                seasons_list.append((ct, "club", _season_start_int(ct) or 0))
        seasons_list.sort(key=lambda t: -t[2])

        default_open_idx = 1

        def _render_match_row(row_m: dict[str, Any], *, is_nt: bool) -> str:
            mid_s = row_m["id_partido"]
            g_pl = ctx.goles_by_match_player.get((mid_s, id_j), ()) if mid_s else ()
            t_pl = ctx.tarjetas_by_match_player.get((mid_s, id_j), ()) if mid_s else ()

            is_canc = row_m["es_cancelado"] and not row_m["es_resultado_oficial"]
            has_link = bool(mid_s) and not is_canc and mid_s in ctx.generated_match_ids
            row_cls = "match-list-row cancelled" if is_canc else ("match-list-row clickable-row" if has_link else "match-list-row")

            score_suf = "*" if row_m["es_resultado_oficial"] else ""
            pen_suf = (
                f" ({fmt_int(row_m['penales_local'])}-{fmt_int(row_m['penales_visitante'])})"
                if row_m["penales_local"] is not None and row_m["penales_visitante"] is not None
                else ""
            )
            if is_canc:
                score_html = t_html(ctx, "match_cancelled")
            else:
                gl_s = fmt_int(row_m["goles_local"])
                gv_s = fmt_int(row_m["goles_visitante"])
                score_html = f"<span>{escape_html_text(f'{gl_s}-{gv_s}{pen_suf}{score_suf}')}</span>"

            cards_html = ""
            if t_pl:
                has_da = any(
                    tj.get("tipo") == "Roja" and str(tj.get("motivo") or "") == "Doble amarilla"
                    for tj in t_pl
                )
                has_dr = any(
                    tj.get("tipo") == "Roja" and str(tj.get("motivo") or "") != "Doble amarilla"
                    for tj in t_pl
                )
                has_y_only = not has_da and any(tj.get("tipo") == "Amarilla" for tj in t_pl)
                c_parts = []
                if has_y_only:
                    c_parts.append('<span class="card-icon-table yellow"></span>')
                if has_da:
                    c_parts.append('<span class="card-icon-table yellow-red"></span>')
                if has_dr:
                    c_parts.append('<span class="card-icon-table red"></span>')
                cards_html = "".join(c_parts)

            cat_cell = (
                f'<div class="cell-competition">{t_html(ctx, str(row_m["categoria"] or ""))}</div>'
                if is_nt
                else ""
            )
            mins_txt = "0" if row_m["minutos_jugados"] is None else fmt_int(row_m["minutos_jugados"])
            inner = (
                f'<div class="cell-date">{escape_html_text(str(row_m["fecha"] or ""))}</div>'
                '<div class="cell-match">'
                f'<span class="team-home">{entity_name_spans(ctx, row_m["local"])}{_small_logo(str(row_m["local"] or ""))}</span>'
                f'<span class="match-score">{score_html}</span>'
                f'<span class="team-away">{_small_logo(str(row_m["visitante"] or ""))}{entity_name_spans(ctx, row_m["visitante"])}</span>'
                "</div>"
                f"{cat_cell}"
                f'<div class="cell-goals">{len(g_pl)}</div>'
                f'<div class="cell-cards">{cards_html}</div>'
                f'<div class="cell-minutes">{escape_html_text(mins_txt)}</div>'
            )
            if has_link and mid_s:
                href = pjoin("..", CARPETAS["partidos"], f"{mid_s}.html")
                return f'<a class="{row_cls}" href="{escape_html_attr(href)}">{inner}</a>'
            return f'<div class="{row_cls}">{inner}</div>'

        gk_by_comp_temp: dict[tuple[str, str], dict[str, Any]] = {}
        for gkr in gk_player_comp:
            k_gk = (str(gkr.get("competicion_nombre") or ""), str(gkr.get("competicion_temporada") or ""))
            if k_gk not in gk_by_comp_temp:
                gk_by_comp_temp[k_gk] = gkr

        acc_items: list[str] = []
        for s_idx, (s_name, _s_type, _) in enumerate(seasons_list, start=1):
            is_open = s_idx == default_open_idx
            season_id_safe = f"{_RE_NON_ALNUM.sub('-', s_name.lower())}-{s_idx}"

            st_season_rows = [
                r for r in player_career if str(r.get("competicion_temporada") or "") == s_name
            ]
            if use_gk_metrics:
                trs_s: list[str] = []
                for st in st_season_rows:
                    cn = str(st.get("competicion_nombre") or "")
                    eq = str(st.get("equipo") or "")
                    comp_ref = ctx.comp_by_name_season.get((cn, s_name))
                    cid = str(comp_ref["competicion_id"]) if comp_ref else ""
                    comp_url = pjoin("..", CARPETAS["competiciones"], f"{cid}.html")
                    team_url = pjoin("..", CARPETAS["timovi"], f"{ctx.club_slug(eq)}.html")
                    gk_m = gk_by_comp_temp.get((cn, s_name))
                    ga_s = "-" if (gk_m is None or gk_m.get("GA") is None) else fmt_int(gk_m.get("GA"))
                    cs_s = "-" if (gk_m is None or gk_m.get("CS") is None) else fmt_int(gk_m.get("CS"))
                    comp_lbl = comp_name_spans(ctx, comp_ref) if comp_ref else escape_html_text(cn)
                    trs_s.append(
                        "<tr>"
                        f'<td><a href="{escape_html_attr(comp_url)}">{comp_lbl}</a></td>'
                        f'<td class="team-cell-with-logo">{_small_logo(eq)}<a href="{escape_html_attr(team_url)}">{entity_name_spans(ctx, eq)}</a></td>'
                        f'<td>{fmt_int(st.get("Played"))}</td><td>{fmt_int(st.get("Starter"))}</td>'
                        f"<td>{ga_s}</td><td>{cs_s}</td>"
                        f'<td>{fmt_int(st.get("Yellows"))}</td><td>{fmt_int(st.get("Reds"))}</td>'
                        f'<td>{fmt_int(st.get("Minutes"))}</td></tr>'
                    )
                stats_tab = (
                    '<div class="table-scroll-wrapper"><table class="stats-table-season">'
                    "<thead><tr>"
                    f'<th>{t_html(ctx, "player_competition")}</th><th>{t_html(ctx, "team_type")}</th>'
                    f'<th>{t_html(ctx, "player_apps")}</th><th>{t_html(ctx, "player_starter")}</th>'
                    f'<th>{t_html(ctx, "gk_ga")}</th><th>{t_html(ctx, "gk_cs")}</th>'
                    '<th><span class="card-icon-header yellow"></span></th>'
                    '<th><span class="card-icon-header red"></span></th>'
                    f'<th>{t_html(ctx, "player_mins")}</th>'
                    f'</tr></thead><tbody>{"".join(trs_s)}</tbody></table></div>'
                )
            else:
                trs_s = []
                for st in st_season_rows:
                    cn = str(st.get("competicion_nombre") or "")
                    eq = str(st.get("equipo") or "")
                    comp_ref = ctx.comp_by_name_season.get((cn, s_name))
                    cid = str(comp_ref["competicion_id"]) if comp_ref else ""
                    comp_url = pjoin("..", CARPETAS["competiciones"], f"{cid}.html")
                    team_url = pjoin("..", CARPETAS["timovi"], f"{ctx.club_slug(eq)}.html")
                    comp_lbl = comp_name_spans(ctx, comp_ref) if comp_ref else escape_html_text(cn)
                    trs_s.append(
                        "<tr>"
                        f'<td><a href="{escape_html_attr(comp_url)}">{comp_lbl}</a></td>'
                        f'<td class="team-cell-with-logo">{_small_logo(eq)}<a href="{escape_html_attr(team_url)}">{entity_name_spans(ctx, eq)}</a></td>'
                        f'<td>{fmt_int(st.get("Played"))}</td><td>{fmt_int(st.get("Starter"))}</td>'
                        f'<td>{fmt_int(st.get("Goals"))}</td>'
                        f'<td>{fmt_int(st.get("Yellows"))}</td><td>{fmt_int(st.get("Reds"))}</td>'
                        f'<td>{fmt_int(st.get("Minutes"))}</td></tr>'
                    )
                stats_tab = (
                    '<div class="table-scroll-wrapper"><table class="stats-table-season">'
                    "<thead><tr>"
                    f'<th>{t_html(ctx, "player_competition")}</th><th>{t_html(ctx, "team_type")}</th>'
                    f'<th>{t_html(ctx, "player_apps")}</th><th>{t_html(ctx, "player_starter")}</th>'
                    f'<th>{t_html(ctx, "player_goals")}</th>'
                    '<th><span class="card-icon-header yellow"></span></th>'
                    '<th><span class="card-icon-header red"></span></th>'
                    f'<th>{t_html(ctx, "player_mins")}</th>'
                    f'</tr></thead><tbody>{"".join(trs_s)}</tbody></table></div>'
                )

            m_season = [m for m in partidos_det if m["competicion_temporada"] == s_name]
            comps_in_s: list[tuple[str, dict[str, Any]]] = []
            seen_cid: set[str] = set()
            for m in m_season:
                cr = m["comp_ref"]
                if cr is None:
                    continue
                cid = str(cr["competicion_id"])
                if cid and cid not in seen_cid:
                    seen_cid.add(cid)
                    comps_in_s.append((cid, cr))

            if comps_in_s:
                sub_btns = "".join(
                    f'<button class="{"sub-tab-button active" if ci == 1 else "sub-tab-button"}"'
                    f' data-season-id="{escape_html_attr(season_id_safe)}"'
                    f' data-subtab-target="{escape_html_attr(cid)}">{comp_name_spans(ctx, cr)}</button>'
                    for ci, (cid, cr) in enumerate(comps_in_s, start=1)
                )
                sub_panels = []
                for ci, (cid, _) in enumerate(comps_in_s, start=1):
                    m_c = [
                        m for m in m_season
                        if m["comp_ref"] is not None and str(m["comp_ref"]["competicion_id"]) == cid
                    ]
                    m_c.sort(key=lambda m: _date_desc_key(m["fecha_date"]))
                    rows_html = "".join(_render_match_row(m, is_nt=False) for m in m_c)
                    p_cls = "sub-tab-panel active" if ci == 1 else "sub-tab-panel"
                    sub_panels.append(
                        f'<div id="matches-{escape_html_attr(season_id_safe)}-{escape_html_attr(cid)}" class="{p_cls}">'
                        '<div class="match-list-container match-list--club">'
                        '<div class="match-list-header">'
                        f'<div>{t_html(ctx, "team_header_date")}</div><div>{t_html(ctx, "match_header_match")}</div>'
                        f'<div>{t_html(ctx, "player_goals")}</div><div>{t_html(ctx, "match_header_card")}</div>'
                        f'<div>{t_html(ctx, "player_mins")}</div>'
                        f"</div>{rows_html}</div></div>"
                    )
                matches_tab = f'<div class="sub-tab-nav">{sub_btns}</div>{"".join(sub_panels)}'
            else:
                matches_tab = f'<p style="text-align:center;">{t_html(ctx, "player_no_matches")}</p>'

            acc_cls = "season-accordion active" if is_open else "season-accordion"
            c_style = "display: block;" if is_open else "display: none;"
            s_title_html = escape_html_text(s_name)
            acc_items.append(
                f'<div class="{acc_cls}">'
                f'<div class="season-header"><span class="season-header-title">{s_title_html}</span><span class="season-arrow"></span></div>'
                f'<div class="season-content" style="{c_style}">'
                '<div class="tab-nav">'
                f'<button class="tab-button active" data-season-id="{escape_html_attr(season_id_safe)}" data-tab-target="stats">{t_html(ctx, "tab_stats")}</button>'
                f'<button class="tab-button" data-season-id="{escape_html_attr(season_id_safe)}" data-tab-target="matches">{t_html(ctx, "tab_matches")}</button>'
                f'<button type="button" class="player-contribute-btn zf-action-btn season-story-btn" data-season="{escape_html_attr(s_name)}">'
                f'{_STORY_SVG}<span>{t_html(ctx, "share_story_btn")}</span>'
                "</button>"
                "</div>"
                f'<div id="stats-{escape_html_attr(season_id_safe)}" class="tab-panel active">{stats_tab}</div>'
                f'<div id="matches-{escape_html_attr(season_id_safe)}" class="tab-panel">{matches_tab}</div>'
                "</div></div>"
            )

        career_accordion_html = (
            '<div class="season-accordion-container">'
            f'<h3>{t_html(ctx, "player_stats_by_season")}</h3>'
            f'{"".join(acc_items)}'
            "</div>"
        )

    # --- 4. ASSEMBLE PAGE ---
    p_spans = player_name_spans(ctx, id_j)
    migas = crear_migas_pan(
        [
            (t_html(ctx, "menu_players"), f"../{ARCHIVOS['players']}.html"),
            (p_spans, None),
        ]
    )
    bio_html = f'<div class="player-bio">{"".join(info_items)}</div>' if info_items else ""
    mini_pitch_html = _render_player_mini_pitch(
        jugadora.get("primary_position"),
        list(jugadora.get("secondary_positions") or ()),
    )
    contrib_spans = "".join(
        f'<span class="lang-{lg}">{escape_html_text(_CONTRIB_BTN_LABELS.get(lg, _CONTRIB_BTN_LABELS["en"]))}</span>'
        for lg in langs
    )
    contrib_btn_html = (
        '<div class="player-contribute-inline player-action-bar">'
        f'<button type="button" id="player-story-btn" class="player-contribute-btn zf-action-btn">'
        f'{_STORY_SVG}<span>{t_html(ctx, "share_story_btn")}</span>'
        "</button>"
        f'<button type="button" class="player-contribute-btn zf-action-btn zf-copy-link-btn"'
        f' data-copied-mk="{escape_html_attr(t_text(ctx, "link_copied_msg", "mk"))}"'
        f' data-copied-sq="{escape_html_attr(t_text(ctx, "link_copied_msg", "sq"))}"'
        f' data-copied-es="{escape_html_attr(t_text(ctx, "link_copied_msg", "es"))}"'
        f' data-copied-en="{escape_html_attr(t_text(ctx, "link_copied_msg", "en"))}">'
        f'{_LINK_SVG}<span>{t_html(ctx, "copy_link_btn")}</span>'
        "</button>"
        f'<button type="button" id="player-contribute-btn" class="player-contribute-btn"'
        f' data-player-id="{escape_html_attr(id_j)}"'
        f' data-player-name="{escape_html_attr(str(jugadora.get("PlayerName_mk") or ""))}"'
        ' data-assets-base="../assets">'
        f"{_CONTRIB_SVG}<span>{contrib_spans}</span>"
        "</button></div>"
    )
    # Compact JSON for 9:16 Player Story PNG snapshot
    p_career_rows = ctx.career_by_player_id.get(id_j, [])
    p_meta_apps = sum(int(r.get("Played") or 0) for r in p_career_rows)
    p_meta_starts = sum(int(r.get("Starter") or 0) for r in p_career_rows)
    p_meta_mins = sum(float(r.get("Minutes") or 0) for r in p_career_rows)
    p_meta_goals = sum(int(r.get("Goals") or 0) for r in p_career_rows)
    p_meta_yellows = sum(int(r.get("Yellows") or 0) for r in p_career_rows)
    p_meta_reds = sum(int(r.get("Reds") or 0) for r in p_career_rows)
    p_meta_clubs: list[str] = []
    for r in p_career_rows:
        eq = str(r.get("equipo") or "").strip()
        if eq and eq != "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430" and eq not in p_meta_clubs:
            p_meta_clubs.append(eq)

    latest_club_mk = curr_club_mk if curr_club_mk else (club_career_rows[0]["equipo"] if club_career_rows else "")
    era_logo_urls: list[str] = []
    seen_canon_story: set[str] = set()
    for cr in club_career_rows:
        eq_c = str(cr["equipo"])
        canon_c = resolver_club_canonico(eq_c, dicts.club_continuity) or eq_c
        if canon_c in seen_canon_story:
            continue
        seen_canon_story.add(canon_c)
        era_logo_urls.append(get_club_logo_path(ctx, eq_c, size="lg"))

    cur_season_rows_s = [
        r for r in p_career_rows
        if str(r.get("competicion_temporada") or "") == temp_actual
        and str(r.get("equipo") or "") != "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430"
    ]
    cur_apps_s = sum(int(r.get("Played") or 0) for r in cur_season_rows_s)
    cur_goals_s = sum(int(r.get("Goals") or 0) for r in cur_season_rows_s)
    cur_mins_s = round(sum(float(r.get("Minutes") or 0) for r in cur_season_rows_s))
    cur_cs_s = sum(
        int(r.get("CS") or 0)
        for r in gk_player_comp
        if str(r.get("competicion_temporada") or "") == temp_actual
    )
    tot_gk_ga = sum(int(r.get("GA") or 0) for r in gk_player_comp)
    tot_gk_cs = sum(int(r.get("CS") or 0) for r in gk_player_comp)

    def _tr_map(key: str, fb: str) -> dict[str, str]:
        return {lg: textos.get(lg, {}).get(key) or fb for lg in langs}

    pos_map_story: dict[str, str] = {}
    if pos_val is not None and str(pos_val):
        pk = f"position_{pos_val}"
        pos_map_story = {lg: textos.get(lg, {}).get(pk) or str(pos_val) for lg in langs}

    # Per-season breakdown for season summary image cards
    gk_by_comp_temp_snap: dict[tuple[str, str], dict[str, Any]] = {}
    for gkr in gk_player_comp:
        k_gk = (str(gkr.get("competicion_nombre") or ""), str(gkr.get("competicion_temporada") or ""))
        if k_gk not in gk_by_comp_temp_snap:
            gk_by_comp_temp_snap[k_gk] = gkr

    def _strip_season_suffix(full_nm: str, seas_str: str) -> str:
        s = full_nm.strip()
        if seas_str:
            s2 = re.sub(rf"\s+(?:20)?{re.escape(seas_str)}$", "", s).strip()
            if s2:
                return s2
        return s

    seasons_snap: dict[str, dict[str, Any]] = {}
    season_order_snap: list[str] = []
    for r in player_career:
        ct = str(r.get("competicion_temporada") or "")
        if ct and ct not in seasons_snap:
            seasons_snap[ct] = {}
            season_order_snap.append(ct)
    for ct in season_order_snap:
        s_rows = [r for r in player_career if str(r.get("competicion_temporada") or "") == ct]
        s_clubs_list: list[dict[str, Any]] = []
        seen_s_clubs: set[str] = set()
        s_comps_list: list[dict[str, Any]] = []
        s_gk_ga = 0
        s_gk_cs = 0
        s_has_gk = False
        for sr in s_rows:
            cn = str(sr.get("competicion_nombre") or "")
            eq = str(sr.get("equipo") or "").strip()
            if eq and eq != "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430" and eq not in seen_s_clubs:
                seen_s_clubs.add(eq)
                s_clubs_list.append(
                    {
                        "names": {lg: get_entity_name(ctx, eq, lg) for lg in langs},
                        "logo": get_club_logo_path(ctx, eq, size="lg"),
                    }
                )
            comp_ref = ctx.comp_by_name_season.get((cn, ct))
            gk_m = gk_by_comp_temp_snap.get((cn, ct))
            ga_val = int(gk_m.get("GA") or 0) if (gk_m is not None and gk_m.get("GA") is not None) else None
            cs_val = int(gk_m.get("CS") or 0) if (gk_m is not None and gk_m.get("CS") is not None) else None
            if ga_val is not None or cs_val is not None:
                s_has_gk = True
                s_gk_ga += ga_val or 0
                s_gk_cs += cs_val or 0
            s_comps_list.append(
                {
                    "names": {
                        lg: _strip_season_suffix(str(comp_ref.get(f"nombre_completo_{lg}") or cn), ct)
                        if comp_ref is not None
                        else cn
                        for lg in langs
                    },
                    "club": {lg: get_entity_name(ctx, eq, lg) for lg in langs} if eq else {},
                    "played": int(sr.get("Played") or 0),
                    "starter": int(sr.get("Starter") or 0),
                    "goals": int(sr.get("Goals") or 0),
                    "minutes": round(float(sr.get("Minutes") or 0)),
                    "gk_ga": ga_val,
                    "gk_cs": cs_val,
                }
            )
        s_comps_list.sort(key=lambda c: (-c["played"], -c["minutes"]))
        seasons_snap[ct] = {
            "season": ct,
            "use_gk": bool(use_gk_metrics and s_has_gk),
            "apps": sum(int(sr.get("Played") or 0) for sr in s_rows),
            "starts": sum(int(sr.get("Starter") or 0) for sr in s_rows),
            "minutes": round(sum(float(sr.get("Minutes") or 0) for sr in s_rows)),
            "goals": sum(int(sr.get("Goals") or 0) for sr in s_rows),
            "yellows": sum(int(sr.get("Yellows") or 0) for sr in s_rows),
            "reds": sum(int(sr.get("Reds") or 0) for sr in s_rows),
            "gk_ga": s_gk_ga,
            "gk_cs": s_gk_cs,
            "clubs": s_clubs_list[:4],
            "comps": s_comps_list[:4],
        }

    player_snap_payload = {
        "id": id_j,
        "names": {
            "mk": str(jugadora.get("PlayerName_mk") or id_j),
            "sq": str(jugadora.get("PlayerName_sq") or jugadora.get("PlayerName_mk") or id_j),
            "es": str(jugadora.get("PlayerName_es") or jugadora.get("PlayerName_mk") or id_j),
            "en": str(jugadora.get("PlayerName_en") or jugadora.get("PlayerName_mk") or id_j),
        },
        "club_names": {lg: get_entity_name(ctx, latest_club_mk, lg) for lg in langs} if latest_club_mk else {},
        "club_logo_url": get_club_logo_path(ctx, latest_club_mk, size="lg") if latest_club_mk else "",
        "era_logo_urls": era_logo_urls[:6],
        "position": pos_map_story,
        "dob_iso": dob_date_obj.isoformat() if (dob_date_obj is not None and not hide_minor_personal) else "",
        "use_gk": use_gk_metrics,
        "apps": p_meta_apps,
        "starts": p_meta_starts,
        "minutes": round(p_meta_mins),
        "goals": p_meta_goals,
        "yellows": p_meta_yellows,
        "reds": p_meta_reds,
        "gk_ga": tot_gk_ga,
        "gk_cs": tot_gk_cs,
        "cur_season": temp_actual if cur_apps_s > 0 else "",
        "cur_apps": cur_apps_s,
        "cur_goals": cur_goals_s,
        "cur_cs": cur_cs_s,
        "cur_minutes": cur_mins_s,
        "seasons": seasons_snap,
        "translations": {
            "season": _tr_map("player_season", "Season"),
            "apps": _tr_map("player_apps", "Matches"),
            "starts": _tr_map("player_starter", "Starts"),
            "goals": _tr_map("player_goals", "Goals"),
            "minutes": _tr_map("player_mins", "Minutes"),
            "goals90": {
                "mk": "Голови / 90 мин",
                "sq": "Gola / 90 min",
                "es": "Goles / 90 min",
                "en": "Goals / 90 min",
            },
            "cards": _tr_map("match_header_card", "Cards"),
            "clean_sheets": _tr_map("gk_clean_sheets_short", "Clean sheets"),
            "goals_conceded": _tr_map("gk_goals_conceded", "Conceded"),
            "min_unit": {"mk": "мин", "sq": "min", "es": "min", "en": "min"},
            "years_old": _tr_map("today_turns_age", "years old"),
            "apps_sg": {"mk": "натпревар", "sq": "ndeshje", "es": "partido", "en": "match"},
            "apps_pl": {"mk": "натпревари", "sq": "ndeshje", "es": "partidos", "en": "matches"},
            "goals_sg": {"mk": "гол", "sq": "gol", "es": "gol", "en": "goal"},
            "goals_pl": {"mk": "гола", "sq": "gola", "es": "goles", "en": "goals"},
            "cs_sg": {"mk": "без примен гол", "sq": "portë e paprekur", "es": "portería a cero", "en": "clean sheet"},
            "cs_pl": {"mk": "без примен гол", "sq": "porta të paprekura", "es": "porterías a cero", "en": "clean sheets"},
        },
    }
    player_snap_script = (
        f'<script type="application/json" id="player-snapshot-data">'
        f"{json_dumps_safe(player_snap_payload)}</script>"
    )
    compare_spans = "".join(
        f'<span class="lang-{lg}">{escape_html_text(_COMPARE_SUMMARY_LABELS.get(lg, _COMPARE_SUMMARY_LABELS["en"]))}</span>'
        for lg in langs
    )
    player_compare_html = (
        f'<details class="player-compare-box" id="player-compare-box"'
        f' data-player-id="{escape_html_attr(id_j)}" data-assets-base="../assets">'
        '<summary class="player-compare-summary">'
        f'<span class="player-compare-summary-left">{_COMPARE_ICON_SVG}<span>{compare_spans}</span></span>'
        f"{_COMPARE_CHEVRON_SVG}"
        "</summary>"
        '<div class="player-compare-body" id="player-compare-body"></div>'
        "</details>"
    )
    header_cls = "player-profile-header-new has-pitch" if mini_pitch_html else "player-profile-header-new"
    contenido = (
        f"{player_snap_script}{migas}"
        f'<div class="{header_cls}">'
        '<div class="player-name-container">'
        f'<h2 class="player-name-new">{p_spans}</h2>'
        f'{render_person_role_links(ctx, jugadora.get("PlayerName_mk"), "player", "..", current_slug=str(jugadora["id"]))}'
        f"{contrib_btn_html}"
        "</div>"
        f"{bio_html}"
        f"{mini_pitch_html}"
        "</div>"
        f"{stats_summary_card_html}"
        f"{career_summary_table_html}"
        f"{milestones_html}"
        f"{top_opponents_html}"
        f"{career_accordion_html}"
        f"{player_compare_html}"
    )

    return crear_pagina_html(
        ctx,
        contenido,
        t_text(ctx, "site_title", "mk"),
        path_to_assets="..",
        current_page_id="players",
        title_by_lang=title_map_for_player(ctx, jugadora),
        page_meta=meta_player(
            ctx,
            jugadora,
            apps=p_meta_apps,
            goals=p_meta_goals,
            clubs_mk=p_meta_clubs,
        ),
    )
