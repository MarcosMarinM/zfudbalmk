"""Generators for competition hubs and all subpages in natprevaruvanja/."""

from __future__ import annotations

import datetime as dt
import re
from collections import defaultdict
from typing import Any

from ..dictionaries import (
    MAKEDONIJA_MK,
    es_competicion_copa,
    normalizar_categoria_competicion,
    nt_category_sort_rank,
    obtener_clave_categoria_partido,
    ordenar_jornadas,
    ordenar_partidos_jornada,
)
from ..stats.aggregations import _orden_cronologico_forma_key
from ..stats.cup_bracket import crear_mapa_claves_ronda_copa
from ..stats.default_round import seleccionar_jornada_por_defecto_hub
from ..text.minutes import calcular_minuto_sort, formatear_minuto_partido
from ..text.names import str_squish
from ..text.slug import generar_id_seguro
from .calendars import render_cal_subscribe_widget
from .context import ARCHIVOS, CARPETAS, SiteContext
from .escape import escape_html_attr, escape_html_text, json_dumps_safe
from .helpers import (
    comp_name_spans,
    crear_migas_pan,
    crear_pagina_html,
    entity_name_spans,
    etiqueta_jornada_por_clave,
    fmt_int,
    get_club_logo_path,
    get_entity_name,
    get_logo_tag,
    nt_category_spans,
    nt_tournament_spans,
    obtener_clase_zona_clasificacion,
    pjoin,
    player_name_spans_from_row,
    render_team_names,
    render_team_names_text,
    t_html,
    t_text,
    tema_tarjeta_clasificacion,
    tema_tarjeta_goleadoras,
    tema_tarjeta_partido,
    tema_tarjeta_porteras,
    tema_tarjeta_proxima,
    title_map_for_comp,
)
from .seo import meta_competition, meta_reprezentacija

_RE_SERIES_SEASON = re.compile(r"\s+(?:\d{4}/\d{4}|\d{4}/\d{2}|\d{2}/\d{2})\s*$")
_RE_SHORT_SEASON = re.compile(r"^([0-9]{2})/([0-9]{2})$")
_RE_DMY = re.compile(r"^\d{2}\.\d{2}\.\d{4}$")
_RE_CLUB_PREFIX_1 = re.compile(
    r"^(?:zhfk|zfk|shfk|fk|\u0436\u0444\u043a|\u0448\u0444\u043a|\u0444\u043a)\s+"
)
_RE_CLUB_PREFIX_2 = re.compile(r"^(?:\u0436\u0444\u043a|\u0448\u0444\u043a|\u0444\u043a)\s+")
_HUB_DIGRAPHS = (
    ("zh", "\u0436"),
    ("sh", "\u0448"),
    ("ch", "\u0447"),
    ("nj", "\u045a"),
    ("lj", "\u0459"),
    ("kj", "\u045c"),
    ("gj", "\u0453"),
    ("dz", "\u0455"),
    ("dj", "\u045f"),
)
_HUB_SINGLE = str.maketrans(
    {
        "a": "\u0430",
        "b": "\u0431",
        "c": "\u0446",
        "d": "\u0434",
        "e": "\u0435",
        "f": "\u0444",
        "g": "\u0433",
        "h": "\u0445",
        "i": "\u0438",
        "j": "\u0458",
        "k": "\u043a",
        "l": "\u043b",
        "m": "\u043c",
        "n": "\u043d",
        "o": "\u043e",
        "p": "\u043f",
        "r": "\u0440",
        "s": "\u0441",
        "t": "\u0442",
        "u": "\u0443",
        "v": "\u0432",
        "z": "\u0437",
        "\u010d": "\u0447",
        "\u0161": "\u0448",
        "\u017e": "\u0436",
        "\u0111": "\u0453",
        "\u0107": "\u045c",
        "\u00e7": "\u0447",
    }
)
_SHARE_SVG_SUBPAGE = (
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" '
    'stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">'
    '<circle cx="18" cy="5" r="3"/><circle cx="6" cy="12" r="3"/><circle cx="18" cy="19" r="3"/>'
    '<line x1="8.59" y1="13.51" x2="15.42" y2="17.49"/>'
    '<line x1="15.41" y1="6.51" x2="8.59" y2="10.49"/></svg>'
)
_SHARE_SVG_HUB = (
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" '
    'stroke-width="2" stroke-linecap="round" stroke-linejoin="round">'
    '<circle cx="18" cy="5" r="3"></circle><circle cx="6" cy="12" r="3"></circle>'
    '<circle cx="18" cy="19" r="3"></circle>'
    '<line x1="8.59" y1="13.51" x2="15.42" y2="17.49"></line>'
    '<line x1="15.41" y1="6.51" x2="8.59" y2="10.49"></line></svg>'
)
_STANDINGS_KEYS = (
    "standings_pos",
    "standings_team",
    "standings_p",
    "standings_w",
    "standings_d",
    "standings_l",
    "standings_gf",
    "standings_ga",
    "standings_gd",
    "standings_pts",
    "standings_form",
)


def _norm_club_hub(x: Any) -> str:
    if x is None:
        return ""
    y = str_squish(str(x)).lower()
    y = _RE_CLUB_PREFIX_1.sub("", y)
    for src, dst in _HUB_DIGRAPHS:
        if src in y:
            y = y.replace(src, dst)
    y = y.translate(_HUB_SINGLE)
    return str_squish(_RE_CLUB_PREFIX_2.sub("", y))


def _non_empty_or_none(val: Any) -> str | None:
    if val is None:
        return None
    s = str_squish(str(val))
    if not s or s.lower() == "na":
        return None
    return s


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


def _series_key(comp_row: dict[str, Any]) -> str:
    base = str(comp_row.get("nombre_completo_mk") or comp_row.get("competicion_nombre") or "")
    return str_squish(_RE_SERIES_SEASON.sub("", base))


def _build_comp_editions_index(ctx: SiteContext) -> dict[str, list[dict[str, Any]]]:
    groups: dict[str, list[tuple[int | None, str, dict[str, Any]]]] = defaultdict(list)
    for c in ctx.pipe.competiciones_unicas_df:
        if c.get("competicion_id") == "reprezentacija":
            continue
        sk = _series_key(c)
        temp = str(c.get("competicion_temporada") or "")
        try:
            snum: int | None = int(temp[:2])
        except ValueError:
            snum = None
        groups[sk].append((snum, temp, c))
    out: dict[str, list[dict[str, Any]]] = {}
    for sk, items in groups.items():
        items.sort(key=lambda t: ((1, 0) if t[0] is None else (0, -t[0]), t[1]))
        out[sk] = [t[2] for t in items]
    return out


def _crear_cabecera_competicion(
    ctx: SiteContext,
    comp_row: dict[str, Any],
    editions_by_series: dict[str, list[dict[str, Any]]],
    active_tab: str,
    *,
    has_standings: bool,
    has_scorers: bool,
    has_cards: bool,
    has_goalkeepers: bool,
) -> str:
    cid = str(comp_row["competicion_id"])
    editions = editions_by_series.get(_series_key(comp_row), [])
    season_switcher: str | None = None
    if len(editions) > 1:
        opts: list[str] = []
        for ed in editions:
            eid = str(ed["competicion_id"])
            sel = ' selected="selected"' if eid == cid else ""
            opts.append(
                f'<option value="{escape_html_attr(eid + ".html")}"{sel}>'
                f'{escape_html_text(str(ed.get("competicion_temporada") or ""))}</option>'
            )
        season_switcher = (
            '<div class="comp-season-switch-wrap">'
            f'<label class="comp-season-switch-lbl" for="comp-season-select">{t_html(ctx, "player_season")}</label>'
            '<select id="comp-season-select" class="comp-season-select"'
            ' onchange="if(this.value)window.location.href=this.value;">'
            f'{"".join(opts)}</select></div>'
        )

    bc = crear_migas_pan(
        [
            (t_html(ctx, "menu_competitions"), f"../{ARCHIVOS['archive']}.html"),
            (comp_name_spans(ctx, comp_row), None),
        ],
        right_el=season_switcher,
    )

    def _tab(tid: str, href: str, lbl: str) -> str:
        cls = "comp-subnav-link active" if active_tab == tid else "comp-subnav-link"
        return f'<a href="{escape_html_attr(href)}" class="{cls}">{lbl}</a>'

    tabs = [
        _tab("hub", f"{cid}.html", t_html(ctx, "comp_tab_overview")),
        _tab("schedule", f"{cid}_{ARCHIVOS['partidos']}.html", t_html(ctx, "schedule_title")),
    ]
    if has_standings:
        tabs.append(_tab("standings", f"{cid}_{ARCHIVOS['clasificacion']}.html", t_html(ctx, "standings_title")))
    if has_scorers:
        tabs.append(_tab("scorers", f"{cid}_{ARCHIVOS['goleadoras']}.html", t_html(ctx, "scorers_title")))
    if has_cards:
        tabs.append(_tab("cards", f"{cid}_{ARCHIVOS['sanciones']}.html", t_html(ctx, "disciplinary_title")))
    if has_goalkeepers:
        tabs.append(_tab("goalkeepers", f"{cid}_golmanki.html", t_html(ctx, "gk_stats_short")))

    abandoned_html = ""
    if cid in ctx.pipe.dictionaries.cancelled_competition_ids:
        abandoned_html = f'<div class="comp-abandoned-notice">{t_html(ctx, "comp_abandoned_notice")}</div>'

    return (
        f"{bc}"
        f'<nav class="comp-subnav" aria-label="Competition sections">{"".join(tabs)}</nav>'
        f"{abandoned_html}"
    )


def renderizar_chips_forma_clasificacion(
    ctx: SiteContext,
    forma_rows: list[dict[str, Any]],
    path_to_root: str = "..",
) -> str:
    """Render compact W/D/L recent-form chips for a league standings row."""
    n_show = min(len(forma_rows), 5)
    chips: list[str] = []
    t_key_map = {"W": "form_w", "D": "form_d", "L": "form_l"}
    round_pref_mk = t_text(ctx, "round_prefix_short", "mk")

    for row_m in forma_rows[:n_show]:
        res_code = str(row_m.get("result") or "")
        res_lower = res_code.lower()
        t_key = t_key_map.get(res_code, "form_d")
        chip_cls = f"form-chip form-chip--{res_lower}"

        local_disp = get_entity_name(ctx, row_m.get("local_team"), "mk")
        visit_disp = get_entity_name(ctx, row_m.get("away_team"), "mk")
        score_suf = "*" if bool(row_m.get("es_resultado_oficial")) else ""
        score_str = f"{fmt_int(row_m.get('gl_calc'))}-{fmt_int(row_m.get('gv_calc'))}{score_suf}"
        fecha_raw = row_m.get("fecha")
        fecha_str = str(fecha_raw) if (fecha_raw is not None and str(fecha_raw).strip()) else ""
        j_raw = row_m.get("jornada")
        j_str = f"{round_pref_mk} {j_raw}" if (j_raw is not None and str(j_raw).strip()) else ""
        meta_parts = [x for x in (j_str, fecha_str) if x]
        meta_part = " \u00b7 ".join(meta_parts)
        tip_text = f"{meta_part} \u00b7 {local_disp} {score_str} {visit_disp}" if meta_part else f"{local_disp} {score_str} {visit_disp}"
        tip_esc = escape_html_attr(tip_text)

        id_p = row_m.get("id_partido")
        id_s = str(id_p).strip() if id_p is not None else ""
        has_link = bool(id_s) and id_s in ctx.generated_match_ids
        if has_link:
            href_p = pjoin(path_to_root, CARPETAS["partidos"], f"{id_s}.html")
            chips.append(
                f'<a class="{chip_cls}" href="{escape_html_attr(href_p)}" title="{tip_esc}" aria-label="{tip_esc}">{t_html(ctx, t_key)}</a>'
            )
        else:
            chips.append(f'<span class="{chip_cls}" title="{tip_esc}">{t_html(ctx, t_key)}</span>')

    for _ in range(5 - n_show):
        chips.append('<span class="form-chip form-chip--empty" aria-hidden="true">\u00b7</span>')

    return f'<div class="form-chips">{"".join(chips)}</div>'


def _render_bloque_clasificacion_con_splits(
    ctx: SiteContext,
    comp_info: dict[str, Any],
    comp_id: str,
) -> str:
    clasificacion_all = ctx.standings_by_comp_id.get(comp_id, [])
    if not clasificacion_all:
        return f'<p>{t_html(ctx, "standings_no_data_message")}</p>'

    forma_all = ctx.forma_by_comp_id.get(comp_id, [])
    cname = str(comp_info["competicion_nombre"])
    ctemp = str(comp_info["competicion_temporada"])
    clave_estilo = f"{cname} {ctemp}"
    estilos_comp = (
        None
        if comp_id in ctx.pipe.dictionaries.cancelled_competition_ids
        else ctx.pipe.dictionaries.estilos_clasificacion.get(clave_estilo)
    )

    regla_by_pos: dict[int, Any] = {}
    if estilos_comp is not None:
        for reg in estilos_comp.reglas:
            if reg.puesto not in regla_by_pos:
                regla_by_pos[reg.puesto] = reg

    # Compute home/away split tables from played matches
    partidos_comp = ctx.matches_by_comp_key.get((cname, ctemp), [])
    played_rows: list[dict[str, Any]] = []
    for p in partidos_comp:
        if p.get("id_partido") is None:
            continue
        if bool(p.get("es_cancelado")) or bool(p.get("es_retirado")) or bool(p.get("es_programado")):
            continue
        gl_raw = p.get("goles_local")
        gv_raw = p.get("goles_visitante")
        is_off = bool(p.get("es_resultado_oficial"))
        if is_off and gl_raw is not None and gv_raw is not None:
            if float(gl_raw) > float(gv_raw):
                gl_c, gv_c = 3.0, 0.0
            elif float(gv_raw) > float(gl_raw):
                gl_c, gv_c = 0.0, 3.0
            else:
                gl_c, gv_c = float(gl_raw), float(gv_raw)
        else:
            gl_c = float(gl_raw) if gl_raw is not None else 0.0
            gv_c = float(gv_raw) if gv_raw is not None else 0.0
        played_rows.append(
            {
                "p": p,
                "gl_calc": gl_c,
                "gv_calc": gv_c,
                "es_resultado_oficial": is_off,
            }
        )
    played_rows.sort(key=lambda item: _orden_cronologico_forma_key(item["p"]))

    all_teams = [str(r["team"]) for r in clasificacion_all]

    def _compute_table_and_form(
        by_team_rows: dict[str, list[dict[str, Any]]],
    ) -> tuple[list[dict[str, Any]], dict[str, list[dict[str, Any]]]]:
        tbl: list[dict[str, Any]] = []
        forma_map: dict[str, list[dict[str, Any]]] = {}
        for tm in all_teams:
            rows_t = by_team_rows.get(tm, [])
            p_cnt = len(rows_t)
            w_cnt = sum(1 for r in rows_t if r["result"] == "W")
            d_cnt = sum(1 for r in rows_t if r["result"] == "D")
            l_cnt = sum(1 for r in rows_t if r["result"] == "L")
            gf_sum = sum(r["GF"] for r in rows_t)
            ga_sum = sum(r["GA"] for r in rows_t)
            pts = w_cnt * 3 + d_cnt
            tbl.append(
                {
                    "team": tm,
                    "P": p_cnt,
                    "W": w_cnt,
                    "D": d_cnt,
                    "L": l_cnt,
                    "GF": gf_sum,
                    "GA": ga_sum,
                    "GD": gf_sum - ga_sum,
                    "Pts": pts,
                    "puntos_deducidos": 0,
                }
            )
            forma_map[tm] = rows_t[-5:]

        tbl.sort(key=lambda r: (-r["Pts"], -r["GD"], -r["GF"], -r["W"], r["team"]))
        for idx, row in enumerate(tbl, start=1):
            row["Pos"] = idx
        return tbl, forma_map

    def _build_filtered_split(
        side: str,
        leg_bounds: tuple[int, int] | None = None,
    ) -> tuple[list[dict[str, Any]], dict[str, list[dict[str, Any]]]]:
        """Build standings & form for any combination of venue (`all`|`home`|`away`) and round interval."""
        by_team_rows: dict[str, list[dict[str, Any]]] = defaultdict(list)
        for item in played_rows:
            p = item["p"]
            if leg_bounds is not None:
                js = str(p.get("jornada") or "").strip()
                if not js.isdigit():
                    continue
                ji = int(js)
                if not (leg_bounds[0] <= ji <= leg_bounds[1]):
                    continue
            gl_c = item["gl_calc"]
            gv_c = item["gv_calc"]
            base_rec = {
                "id_partido": str(p["id_partido"]),
                "fecha": p.get("fecha"),
                "jornada": p.get("jornada"),
                "local_team": p.get("local"),
                "away_team": p.get("visitante"),
                "gl_calc": gl_c,
                "gv_calc": gv_c,
                "es_resultado_oficial": item["es_resultado_oficial"],
            }
            if side in ("all", "home"):
                loc_tm = str(p["local"])
                res_l = "W" if gl_c > gv_c else ("L" if gl_c < gv_c else "D")
                by_team_rows[loc_tm].append({**base_rec, "team": loc_tm, "GF": gl_c, "GA": gv_c, "result": res_l})
            if side in ("all", "away"):
                vis_tm = str(p["visitante"])
                res_v = "W" if gv_c > gl_c else ("L" if gv_c < gl_c else "D")
                by_team_rows[vis_tm].append({**base_rec, "team": vis_tm, "GF": gv_c, "GA": gl_c, "result": res_v})
        return _compute_table_and_form(by_team_rows)

    def _detect_started_legs() -> list[tuple[int, int, int]]:
        """Detect round-robin leg boundaries (1st, 2nd, 3rd) and return only legs with >= 1 played match."""
        by_j_pairs: dict[int, list[tuple[str, str]]] = defaultdict(list)
        for p in partidos_comp:
            if bool(p.get("es_cancelado")) or bool(p.get("es_retirado")):
                continue
            js = str(p.get("jornada") or "").strip()
            if not js.isdigit():
                continue
            ji = int(js)
            loc_s = str(p.get("local") or "")
            vis_s = str(p.get("visitante") or "")
            pair = (loc_s, vis_s) if loc_s <= vis_s else (vis_s, loc_s)
            by_j_pairs[ji].append(pair)
        if not by_j_pairs:
            return []

        played_js = {
            int(str(item["p"].get("jornada") or "").strip())
            for item in played_rows
            if str(item["p"].get("jornada") or "").strip().isdigit()
        }
        if not played_js:
            return []

        seen_pair_counts: dict[tuple[str, str], int] = defaultdict(int)
        leg_starts: dict[int, int] = {1: min(by_j_pairs.keys())}
        for ji in sorted(by_j_pairs.keys()):
            max_occ = 0
            for pair in by_j_pairs[ji]:
                seen_pair_counts[pair] += 1
                max_occ = max(max_occ, seen_pair_counts[pair])
            if max_occ >= 2 and 2 not in leg_starts:
                leg_starts[2] = ji
            if max_occ >= 3 and 3 not in leg_starts:
                leg_starts[3] = ji

        if len(leg_starts) < 2:
            return []

        max_all_j = max(by_j_pairs.keys())
        sorted_legs = sorted(leg_starts.items())
        started: list[tuple[int, int, int]] = []
        for idx, (leg_num, start_j) in enumerate(sorted_legs):
            if leg_num > 3:
                break
            end_j = (sorted_legs[idx + 1][1] - 1) if idx + 1 < len(sorted_legs) else max_all_j
            if any(start_j <= j <= end_j for j in played_js):
                started.append((leg_num, start_j, end_j))
        # Only show leg tabs once at least the 2nd leg has actually started
        return started if len(started) >= 2 else []

    forma_all_by_team: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for fr in forma_all:
        forma_all_by_team[str(fr["team"])].append(fr)
    for rows_f in forma_all_by_team.values():
        rows_f.sort(key=lambda r: int(r.get("pos_in_form") or 0))

    thead_ths = "".join(f"<th>{t_html(ctx, k)}</th>" for k in _STANDINGS_KEYS)

    def _render_one_table(
        df_tbl: list[dict[str, Any]],
        form_by_team: dict[str, list[dict[str, Any]]],
        *,
        show_zones: bool,
    ) -> str:
        trs: list[str] = []
        for fila in df_tbl:
            tm = str(fila["team"])
            pos_val = int(fila["Pos"])
            logo_src = get_club_logo_path(ctx, tm, size="sm")
            clase_zona: str | None = None
            estilo_fb: str | None = None
            if show_zones and estilos_comp is not None:
                reg = regla_by_pos.get(pos_val)
                if reg is not None:
                    clase_zona = obtener_clase_zona_clasificacion(reg.texto_key, reg.color)
                    if clase_zona is None and reg.color:
                        estilo_fb = f"border-left: 5px solid {reg.color}; font-weight: bold;"
            pos_cls = f"st-pos-col {clase_zona}" if clase_zona else "st-pos-col"
            style_attr = f' style="{escape_html_attr(estilo_fb)}"' if estilo_fb else ""

            ded_raw = fila.get("puntos_deducidos") if show_zones else 0
            ded_html = ""
            if ded_raw is not None and float(ded_raw) > 0:
                ded_html = f'<span class="points-deducted"> (\u2013{fmt_int(ded_raw)})</span>'

            team_href = pjoin("..", CARPETAS["timovi"], f"{ctx.club_slug(tm)}.html")
            chips_html = renderizar_chips_forma_clasificacion(ctx, form_by_team.get(tm, []), "..")

            trs.append(
                "<tr>"
                f'<td class="{pos_cls}"{style_attr}>{pos_val}</td>'
                f'<td class="team-cell st-team-col">'
                f'<img class="team-logo" src="{escape_html_attr(logo_src)}" alt="Logo" width="24" height="24" loading="lazy" decoding="async"/>'
                f'<a href="{escape_html_attr(team_href)}">{entity_name_spans(ctx, tm)}</a>'
                f"{ded_html}</td>"
                f'<td>{fmt_int(fila["P"])}</td>'
                f'<td>{fmt_int(fila["W"])}</td>'
                f'<td>{fmt_int(fila["D"])}</td>'
                f'<td>{fmt_int(fila["L"])}</td>'
                f'<td>{fmt_int(fila["GF"])}</td>'
                f'<td>{fmt_int(fila["GA"])}</td>'
                f'<td>{fmt_int(fila["GD"])}</td>'
                f'<td class="st-pts-col">{fmt_int(fila["Pts"])}</td>'
                f'<td class="form-cell">{chips_html}</td>'
                "</tr>"
            )
        return (
            '<div class="table-scroll-wrapper"><table class="standings-table">'
            f"<thead><tr>{thead_ths}</tr></thead>"
            f'<tbody>{"".join(trs)}</tbody></table></div>'
        )

    legend_html = ""
    if estilos_comp is not None and estilos_comp.leyenda:
        leg_items: list[str] = []
        for it in estilos_comp.leyenda:
            cz = obtener_clase_zona_clasificacion(it.texto_key, it.color)
            box_cls = f"legend-color-box {cz}" if cz else "legend-color-box"
            st_attr = f' style="background-color: {escape_html_attr(it.color)};"' if cz is None else ""
            leg_items.append(
                f'<div class="legend-item"><span class="{box_cls}"{st_attr}></span>'
                f"<span>{t_html(ctx, it.texto_key)}</span></div>"
            )
        legend_html = f'<div class="legend">{"".join(leg_items)}</div>'

    started_legs = _detect_started_legs()
    if not started_legs:
        home_tbl, home_form = _build_filtered_split("home")
        away_tbl, away_form = _build_filtered_split("away")
        return (
            '<div class="standings-split-widget">'
            '<div class="standings-toolbar">'
            '<div class="segmented-control standings-split-toggle" role="group">'
            f'<button type="button" class="seg-btn active" data-standings-split="all">{t_html(ctx, "standings_split_all")}</button>'
            f'<button type="button" class="seg-btn" data-standings-split="home">{t_html(ctx, "standings_split_home")}</button>'
            f'<button type="button" class="seg-btn" data-standings-split="away">{t_html(ctx, "standings_split_away")}</button>'
            "</div></div>"
            f'<div class="standings-split-panel active" data-split-panel="all">{_render_one_table(clasificacion_all, forma_all_by_team, show_zones=True)}{legend_html}</div>'
            f'<div class="standings-split-panel" data-split-panel="home">{_render_one_table(home_tbl, home_form, show_zones=False)}</div>'
            f'<div class="standings-split-panel" data-split-panel="away">{_render_one_table(away_tbl, away_form, show_zones=False)}</div>'
            "</div>"
        )

    # Independent combinable Venue (all|home|away) x Leg (all|leg1|leg2[|leg3]) filters
    leg_defs: list[tuple[str, tuple[int, int] | None]] = [("all", None)] + [
        (f"leg{leg_num}", (start_j, end_j)) for leg_num, start_j, end_j in started_legs
    ]
    leg_btns: list[str] = [
        f'<button type="button" class="seg-btn active" data-standings-split="all">{t_html(ctx, "standings_split_leg_all")}</button>'
    ]
    for leg_num, _, _ in started_legs:
        lk = f"leg{leg_num}"
        leg_btns.append(
            f'<button type="button" class="seg-btn" data-standings-split="{lk}">'
            f'{t_html(ctx, f"standings_split_{lk}")}</button>'
        )

    panels_html: list[str] = []
    for v_key in ("all", "home", "away"):
        for l_key, bounds in leg_defs:
            pkey = f"{v_key}|{l_key}"
            if v_key == "all" and l_key == "all":
                panels_html.append(
                    f'<div class="standings-split-panel active" data-split-panel="{pkey}">'
                    f"{_render_one_table(clasificacion_all, forma_all_by_team, show_zones=True)}{legend_html}</div>"
                )
            else:
                tbl_c, form_c = _build_filtered_split(v_key, bounds)
                panels_html.append(
                    f'<div class="standings-split-panel" data-split-panel="{pkey}">'
                    f"{_render_one_table(tbl_c, form_c, show_zones=False)}</div>"
                )

    return (
        '<div class="standings-split-widget">'
        '<div class="standings-toolbar">'
        '<div class="segmented-control" data-split-dim="venue" role="group">'
        f'<button type="button" class="seg-btn active" data-standings-split="all">{t_html(ctx, "standings_split_all")}</button>'
        f'<button type="button" class="seg-btn" data-standings-split="home">{t_html(ctx, "standings_split_home")}</button>'
        f'<button type="button" class="seg-btn" data-standings-split="away">{t_html(ctx, "standings_split_away")}</button>'
        "</div>"
        f'<div class="segmented-control" data-split-dim="leg" role="group">{"".join(leg_btns)}</div>'
        "</div>"
        f'{"".join(panels_html)}'
        "</div>"
    )


def _construir_cuadro_copa_html(
    ctx: SiteContext,
    partidos_comp: list[dict[str, Any]],
    mapa_claves_copa: dict[str, str],
) -> str:
    if not partidos_comp or not mapa_claves_copa:
        return ""

    def _get_round(key: str) -> list[dict[str, Any]]:
        j_vals = {r for r, k in mapa_claves_copa.items() if k == key}
        if not j_vals:
            return []
        return [p for p in partidos_comp if str_squish(str(p.get("jornada") or "")) in j_vals]

    r16 = _get_round("cup_round_1_8")
    qf = _get_round("cup_round_1_4")
    sf = _get_round("cup_round_1_2")
    fin = _get_round("cup_round_final")

    if not r16 and qf:
        r32 = _get_round("cup_round_1_16")
        if r32:
            qf_all_teams = {str(p["local"]) for p in qf} | {str(p["visitante"]) for p in qf}
            cand_r16 = [p for p in r32 if str(p["local"]) in qf_all_teams or str(p["visitante"]) in qf_all_teams]
            if 0 < len(cand_r16) <= 8:
                r16 = cand_r16

    if sum(1 for grp in (r16, qf, sf, fin) if grp) < 2:
        return ""

    def _order_by_targets(rows: list[dict[str, Any]], targets: list[str]) -> list[dict[str, Any]]:
        if len(rows) <= 1 or not targets:
            return rows
        used = [False] * len(rows)
        ordered: list[dict[str, Any]] = []
        for tgt in targets:
            if not tgt:
                continue
            for idx, r in enumerate(rows):
                if not used[idx] and (str(r["local"]) == tgt or str(r["visitante"]) == tgt):
                    ordered.append(r)
                    used[idx] = True
                    break
        for idx, r in enumerate(rows):
            if not used[idx]:
                ordered.append(r)
        return ordered

    if fin and sf:
        sf = _order_by_targets(sf, [str(fin[0]["local"]), str(fin[0]["visitante"])])
    if sf and qf:
        sf_targets = [x for r in sf for x in (str(r["local"]), str(r["visitante"]))]
        qf = _order_by_targets(qf, sf_targets)
    if qf and r16:
        qf_targets = [x for r in qf for x in (str(r["local"]), str(r["visitante"]))]
        r16 = _order_by_targets(r16, qf_targets)

    def _render_match_card(row_m: dict[str, Any], next_teams: set[str]) -> str:
        is_prog = bool(row_m.get("es_programado"))
        is_canc = bool(row_m.get("es_cancelado"))
        is_ofic = bool(row_m.get("es_resultado_oficial"))
        gl = row_m.get("goles_local")
        gv = row_m.get("goles_visitante")
        pl = row_m.get("penales_local")
        pv = row_m.get("penales_visitante")
        has_score = not is_prog and not (is_canc and not is_ofic) and gl is not None and gv is not None
        has_pen = has_score and pl is not None and pv is not None
        pid = row_m.get("id_partido")
        pid_s = str(pid) if pid is not None else ""
        has_link = bool(pid_s) and (not is_canc or is_ofic) and pid_s in ctx.generated_match_ids

        winner_side: str | None = None
        if has_score:
            if float(gl) > float(gv):
                winner_side = "home"
            elif float(gv) > float(gl):
                winner_side = "away"
            elif has_pen and int(pl) != int(pv):
                winner_side = "home" if int(pl) > int(pv) else "away"
            elif next_teams:
                l_adv = str(row_m["local"]) in next_teams
                v_adv = str(row_m["visitante"]) in next_teams
                if l_adv and not v_adv:
                    winner_side = "home"
                elif v_adv and not l_adv:
                    winner_side = "away"

        def _team_row(team_mk: str, goals_val: Any, pen_val: Any, side: str) -> str:
            if winner_side == side:
                rcls = "bracket-team is-winner"
            elif winner_side is not None:
                rcls = "bracket-team is-loser"
            else:
                rcls = "bracket-team"
            if has_score:
                pen_el = f'<span class="bracket-pen-val">({fmt_int(pen_val)})</span>' if has_pen else ""
                score_el = f'<span class="bracket-score-val">{fmt_int(goals_val)}</span>{pen_el}'
            else:
                score_el = '<span class="bracket-score-val is-empty">-</span>'
            return (
                f'<div class="{rcls}">'
                '<span class="bracket-team-left">'
                f'{get_logo_tag(ctx, team_mk, css_class="bracket-crest", size="sm", width=16, height=16)}'
                f'<span class="bracket-team-name">{entity_name_spans(ctx, team_mk)}</span>'
                "</span>"
                f'<span class="bracket-team-score">{score_el}</span>'
                "</div>"
            )

        fecha = row_m.get("fecha")
        meta_html = (
            f'<div class="bracket-match-meta">{escape_html_text(str(fecha))}</div>'
            if (fecha is not None and str(fecha).strip())
            else ""
        )
        inner = (
            f"{meta_html}"
            f'{_team_row(str(row_m["local"]), gl, pl, "home")}'
            f'{_team_row(str(row_m["visitante"]), gv, pv, "away")}'
        )
        if has_link:
            href = pjoin("..", CARPETAS["partidos"], f"{pid_s}.html")
            return f'<a class="bracket-match is-clickable" href="{escape_html_attr(href)}">{inner}</a>'
        return f'<div class="bracket-match">{inner}</div>'

    qf_teams = {str(r["local"]) for r in qf} | {str(r["visitante"]) for r in qf}
    sf_teams = {str(r["local"]) for r in sf} | {str(r["visitante"]) for r in sf}
    fin_teams = {str(r["local"]) for r in fin} | {str(r["visitante"]) for r in fin}

    cols: list[str] = []
    for cls_suf, title_key, rows_r, nxt in (
        ("r16", "cup_round_1_8", r16, qf_teams),
        ("qf", "cup_round_1_4", qf, sf_teams),
        ("sf", "cup_round_1_2", sf, fin_teams),
        ("final", "cup_round_final", fin, set()),
    ):
        if rows_r:
            cards = "".join(_render_match_card(r, nxt) for r in rows_r)
            cols.append(
                f'<div class="bracket-round bracket-round-{cls_suf}">'
                f'<div class="bracket-round-title">{t_html(ctx, title_key)}</div>'
                f'<div class="bracket-round-matches">{cards}</div>'
                "</div>"
            )

    return (
        '<div class="comp-hub-bottom-row cup-bracket-section">'
        f'<div class="comp-hub-section-header"><h3 class="comp-hub-section-title">{t_html(ctx, "cup_bracket_title")}</h3></div>'
        '<div class="cup-bracket-scroll">'
        f'<div class="cup-bracket-grid cols-{len(cols)}">{"".join(cols)}</div>'
        "</div></div>"
    )


def _compute_round_label_snapshot(
    ctx: SiteContext,
    comp_info: dict[str, Any],
    partidos_comp: list[dict[str, Any]],
) -> tuple[str, str]:
    temp_raw = str(comp_info.get("competicion_temporada") or "")
    season_disp = _RE_SHORT_SEASON.sub(r"20\1-\2", temp_raw)
    is_ongoing = (
        temp_raw == ctx.temporada_actual
        or any(bool(p.get("es_programado")) for p in partidos_comp)
        or any(p.get("id_partido") is None and not bool(p.get("es_cancelado")) for p in partidos_comp)
    )
    round_label = ""
    if is_ongoing:
        j_nums: list[int] = []
        for p in partidos_comp:
            if bool(p.get("es_programado")):
                continue
            if bool(p.get("es_cancelado")) and not bool(p.get("es_resultado_oficial")):
                continue
            if p.get("goles_local") is None or p.get("goles_visitante") is None:
                continue
            try:
                j_nums.append(int(str(p.get("jornada") or "").strip()))
            except ValueError:
                pass
        if j_nums:
            max_j = max(j_nums)
            langs = ctx.pipe.dictionaries.idiomas_soportados
            textos = ctx.pipe.dictionaries.textos
            spans: list[str] = []
            for lg in langs:
                pw = (textos.get(lg, {}).get("round_prefix") or "").lower()
                val = f"{max_j}. {pw}" if lg == "mk" else f"{pw} {max_j}"
                spans.append(f'<span class="lang-{lg}">{escape_html_text(val)}</span>')
            round_label = "\n".join(spans)
    return season_disp, round_label


def _lang_dict(ctx: SiteContext, key: str, fallback: str) -> dict[str, str]:
    textos = ctx.pipe.dictionaries.textos
    return {lg: (textos.get(lg, {}).get(key) or fallback) for lg in ctx.pipe.dictionaries.idiomas_soportados}


def _enrich_stat_rows_for_comp(
    ctx: SiteContext,
    comp_id: str,
    raw_rows: list[dict[str, Any]],
) -> list[dict[str, Any]]:
    """Join player names + goal_team_fallback, filter PlayerName_mk not None."""
    out: list[dict[str, Any]] = []
    for r in raw_rows:
        pid = str(r["id"])
        pl = ctx.player_by_id.get(pid)
        if pl is None or not pl.get("PlayerName_mk"):
            continue
        fb = ctx.goal_team_fallback.get((comp_id, pid))
        fb_names = fb[0] if fb else None
        fb_last = fb[1] if fb else None
        tn_clean = _non_empty_or_none(r.get("TeamNames_mk"))
        lt_clean = _non_empty_or_none(r.get("LastTeam_mk"))
        team_names = tn_clean or lt_clean or fb_names
        first_part = team_names.split("/")[0].strip() if team_names else ""
        last_team_snap = lt_clean or fb_last or first_part
        last_team_hub = lt_clean or fb_last or fb_names
        merged = dict(r)
        merged["player_row"] = pl
        merged["TeamNames_resolved"] = team_names
        merged["LastTeam_snap"] = last_team_snap
        merged["LastTeam_hub"] = last_team_hub
        out.append(merged)
    return out


def _render_reprezentacija_pages(ctx: SiteContext, comp_info: dict[str, Any]) -> dict[str, str]:
    """Generate the modern tabbed National Team hub (natprevaruvanja/reprezentacija.html)."""
    out: dict[str, str] = {}
    cid = str(comp_info["competicion_id"])

    nt_matches = [p for p in ctx.pipe.partidos_df if bool(p.get("es_partido_seleccion"))]
    cats = sorted(
        {str(p["categoria"]) for p in nt_matches if p.get("categoria") is not None},
        key=nt_category_sort_rank,
    )
    if not cats:
        cats = ["A"]

    # Index NT player stats by category
    nt_players_by_cat: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for row in ctx.stats.national_team_career_by_category_df:
        c = str(row.get("categoria") or "A")
        nt_players_by_cat[c].append(row)

    def _match_date_desc(p: dict[str, Any]) -> tuple[int, int, str]:
        d = _parse_dmy(p.get("fecha"))
        return (1, 0, str(p.get("id_partido") or "")) if d is None else (0, -d.toordinal(), str(p.get("id_partido") or ""))

    def _match_date_asc(p: dict[str, Any]) -> tuple[int, int, str]:
        d = _parse_dmy(p.get("fecha"))
        return (1, 0, str(p.get("id_partido") or "")) if d is None else (0, d.toordinal(), str(p.get("id_partido") or ""))

    cat_tabs_html: list[str] = []
    cat_panels_html: list[str] = []

    for idx_c, cat in enumerate(cats):
        is_first = idx_c == 0
        cat_slug = cat.lower().replace(" ", "-")
        cat_all = [p for p in nt_matches if str(p.get("categoria") or "A") == cat]
        upcoming = sorted(
            [p for p in cat_all if bool(p.get("es_programado")) and not bool(p.get("es_cancelado"))],
            key=_match_date_asc,
        )
        played_all = sorted(
            [
                p
                for p in cat_all
                if not bool(p.get("es_programado"))
                and not (bool(p.get("es_cancelado")) and not bool(p.get("es_resultado_oficial")))
            ],
            key=_match_date_desc,
        )

        # Category KPIs
        kpi_p = kpi_w = kpi_d = kpi_l = kpi_gf = kpi_ga = 0
        n_official = 0
        n_friendly = 0
        h2h_map: dict[str, list[int]] = {}  # opp_mk -> [P, W, D, L, GF, GA]
        for p in played_all:
            if str(p.get("nt_tipo") or "official") == "friendly":
                n_friendly += 1
            else:
                n_official += 1
            gl = p.get("goles_local")
            gv = p.get("goles_visitante")
            if gl is None or gv is None:
                continue
            gl_i, gv_i = int(float(gl)), int(float(gv))
            loc = str(p.get("local") or "")
            vis = str(p.get("visitante") or "")
            mk_home = loc == MAKEDONIJA_MK
            gf = gl_i if mk_home else gv_i
            ga = gv_i if mk_home else gl_i
            opp = vis if mk_home else loc
            kpi_p += 1
            kpi_gf += gf
            kpi_ga += ga
            if gf > ga:
                kpi_w += 1
            elif gf == ga:
                kpi_d += 1
            else:
                kpi_l += 1
            if opp and opp != MAKEDONIJA_MK:
                st = h2h_map.get(opp)
                if st is None:
                    st = [0, 0, 0, 0, 0, 0]
                    h2h_map[opp] = st
                st[0] += 1
                if gf > ga:
                    st[1] += 1
                elif gf == ga:
                    st[2] += 1
                else:
                    st[3] += 1
                st[4] += gf
                st[5] += ga

        win_pct = f"{(100.0 * kpi_w / kpi_p):.1f}%" if kpi_p > 0 else "—"
        gd_val = kpi_gf - kpi_ga
        gd_str = f"+{gd_val}" if gd_val > 0 else str(gd_val)

        cat_tabs_html.append(
            f'<button type="button" class="nt-cat-tab{" active" if is_first else ""}" '
            f'data-nt-cat="{escape_html_attr(cat_slug)}" role="tab" '
            f'aria-selected="{"true" if is_first else "false"}">'
            f'<span class="nt-cat-tab-label">{nt_category_spans(ctx, cat)}</span>'
            f'<span class="nt-cat-tab-count">{len(played_all)}</span>'
            "</button>"
        )

        # Upcoming fixtures block (if any)
        upcoming_html = ""
        if upcoming:
            up_cards: list[str] = []
            for p in upcoming:
                loc = str(p.get("local") or "")
                vis = str(p.get("visitante") or "")
                fecha_s = escape_html_text(str(p.get("fecha") or ""))
                hora_s = str(p.get("hora") or "").strip()
                time_s = f" · {escape_html_text(hora_s)}" if hora_s and hora_s != "00:00" else ""
                tipo_key = "nt_badge_friendly" if str(p.get("nt_tipo") or "") == "friendly" else "nt_badge_official"
                up_cards.append(
                    '<div class="nt-upcoming-card">'
                    f'<div class="nt-upcoming-meta"><span>{fecha_s}{time_s}</span>'
                    f'<span class="nt-type-pill">{nt_tournament_spans(ctx, p)}</span>'
                    f'<span class="nt-badge nt-badge--{escape_html_attr(str(p.get("nt_tipo") or "official"))}">{t_html(ctx, tipo_key)}</span>'
                    "</div>"
                    '<div class="nt-upcoming-teams">'
                    f'<span class="nt-match-team nt-match-team--home">{entity_name_spans(ctx, loc)}{get_logo_tag(ctx, loc, css_class="mini-logo", width=20, height=20)}</span>'
                    '<span class="nt-upcoming-vs">vs</span>'
                    f'<span class="nt-match-team nt-match-team--away">{get_logo_tag(ctx, vis, css_class="mini-logo", width=20, height=20)}{entity_name_spans(ctx, vis)}</span>'
                    "</div></div>"
                )
            upcoming_html = (
                '<section class="nt-upcoming-section">'
                f'<h3 class="nt-section-title">{t_html(ctx, "nt_upcoming_title")}</h3>'
                f'<div class="nt-upcoming-grid">{"".join(up_cards)}</div>'
                "</section>"
            )

        # Group played matches by campaign (nt_comp_mk, nt_tipo, nt_year) ordered by newest match
        campaigns: dict[tuple[str, str, int], list[dict[str, Any]]] = defaultdict(list)
        campaign_order: list[tuple[str, str, int]] = []
        for p in played_all:
            c_mk = str(p.get("nt_comp_mk") or t_text(ctx, "competition_reprezentacija", "mk"))
            c_tipo = str(p.get("nt_tipo") or "official")
            yr = int(p["nt_year"]) if p.get("nt_year") else (_parse_dmy(p.get("fecha")).year if _parse_dmy(p.get("fecha")) else 0)  # type: ignore[union-attr]
            # Group friendlies by year cleanly
            ckey = (c_mk, c_tipo, yr if c_tipo == "friendly" else 0)
            if ckey not in campaigns:
                campaign_order.append(ckey)
            campaigns[ckey].append(p)

        campaigns_html: list[str] = []
        for ckey in campaign_order:
            c_rows = campaigns[ckey]
            c_tipo = ckey[1]
            c_yr = ckey[2]
            rep_p = c_rows[0]
            c_title_html = nt_tournament_spans(ctx, rep_p)
            if c_tipo == "friendly":
                if len(c_rows) > 1:
                    c_title_html = t_html(ctx, "nt_filter_friendly")
                if c_yr > 0:
                    c_title_html = f"{c_title_html} {c_yr}"
            tipo_badge_key = "nt_badge_friendly" if c_tipo == "friendly" else "nt_badge_official"

            cw = cd = cl = 0
            m_rows_html: list[str] = []
            for p in c_rows:
                mid_s = str(p.get("id_partido") or "")
                loc = str(p.get("local") or "")
                vis = str(p.get("visitante") or "")
                gl = p.get("goles_local")
                gv = p.get("goles_visitante")
                pl = p.get("penales_local")
                pv = p.get("penales_visitante")
                res_cls = "nt-res--na"
                if gl is not None and gv is not None:
                    gl_i, gv_i = int(float(gl)), int(float(gv))
                    mk_home = loc == MAKEDONIJA_MK
                    gf = gl_i if mk_home else gv_i
                    ga = gv_i if mk_home else gl_i
                    if gf > ga:
                        cw += 1
                        res_cls = "nt-res--w"
                    elif gf == ga:
                        cd += 1
                        res_cls = "nt-res--d"
                    else:
                        cl += 1
                        res_cls = "nt-res--l"
                    score_txt = f"{gl_i}-{gv_i}"
                    if pl is not None and pv is not None:
                        score_txt = f"{score_txt} ({fmt_int(pl)}-{fmt_int(pv)})"
                    if bool(p.get("es_resultado_oficial")):
                        score_txt = f"{score_txt}*"
                else:
                    score_txt = "–"

                has_link = bool(mid_s) and mid_s in ctx.generated_match_ids
                tag = "a" if has_link else "div"
                href_attr = (
                    f' href="{escape_html_attr(pjoin("..", CARPETAS["partidos"], f"{mid_s}.html"))}"'
                    if has_link
                    else ""
                )
                m_rows_html.append(
                    f'<{tag} class="nt-match-row{" is-link" if has_link else ""}"{href_attr} '
                    f'data-nt-type="{escape_html_attr(c_tipo)}">'
                    f'<span class="nt-match-date">{escape_html_text(str(p.get("fecha") or ""))}</span>'
                    '<span class="nt-match-teams">'
                    f'<span class="nt-match-team nt-match-team--home{" is-mk" if loc == MAKEDONIJA_MK else ""}">'
                    f'<span class="nt-team-nm">{entity_name_spans(ctx, loc)}</span>'
                    f'{get_logo_tag(ctx, loc, css_class="mini-logo", width=18, height=18)}'
                    "</span>"
                    f'<span class="nt-score-pill {res_cls}">{escape_html_text(score_txt)}</span>'
                    f'<span class="nt-match-team nt-match-team--away{" is-mk" if vis == MAKEDONIJA_MK else ""}">'
                    f'{get_logo_tag(ctx, vis, css_class="mini-logo", width=18, height=18)}'
                    f'<span class="nt-team-nm">{entity_name_spans(ctx, vis)}</span>'
                    "</span></span>"
                    f"</{tag}>"
                )

            c_rec_html = f'<span class="nt-camp-record">{cw}-{cd}-{cl}</span>' if (cw + cd + cl) > 0 else ""
            campaigns_html.append(
                f'<div class="nt-campaign-card" data-nt-type="{escape_html_attr(c_tipo)}">'
                '<div class="nt-campaign-header">'
                f'<div class="nt-campaign-title">{c_title_html}</div>'
                '<div class="nt-campaign-badges">'
                f'<span class="nt-badge nt-badge--{escape_html_attr(c_tipo)}">{t_html(ctx, tipo_badge_key)}</span>'
                f"{c_rec_html}"
                "</div></div>"
                f'<div class="nt-campaign-matches">{"".join(m_rows_html)}</div>'
                "</div>"
            )

        filter_bar = (
            '<div class="nt-filter-bar">'
            '<div class="segmented-control nt-type-filter" role="group">'
            f'<button type="button" class="seg-btn active" data-nt-filter="all">{t_html(ctx, "nt_filter_all")} <span class="nt-f-cnt">({len(played_all)})</span></button>'
            f'<button type="button" class="seg-btn" data-nt-filter="official">{t_html(ctx, "nt_filter_official")} <span class="nt-f-cnt">({n_official})</span></button>'
            f'<button type="button" class="seg-btn" data-nt-filter="friendly">{t_html(ctx, "nt_filter_friendly")} <span class="nt-f-cnt">({n_friendly})</span></button>'
            "</div></div>"
        )
        no_matches_html = t_html(ctx, "nt_no_matches_filter")
        campaigns_body = "".join(campaigns_html) if campaigns_html else f'<p class="records-empty">{no_matches_html}</p>'
        matches_panel_html = (
            f"{filter_bar}"
            f'<div class="nt-campaigns-list">{campaigns_body}</div>'
            f'<p class="records-empty nt-empty-filter" style="display:none;">{no_matches_html}</p>'
        )

        # Caps & Top Scorers tables for this category
        cat_pl_rows = [r for r in nt_players_by_cat.get(cat, ()) if int(r.get("Played") or 0) > 0]
        caps_sorted = sorted(
            cat_pl_rows,
            key=lambda r: (-int(r.get("Played") or 0), -float(r.get("Minutes") or 0), -int(r.get("Goals") or 0), str(r.get("id") or "")),
        )
        scorers_sorted = sorted(
            [r for r in cat_pl_rows if int(r.get("Goals") or 0) > 0],
            key=lambda r: (-int(r.get("Goals") or 0), int(r.get("Played") or 0), -float(r.get("Minutes") or 0), str(r.get("id") or "")),
        )

        def _render_nt_caps_table(rows_list: list[dict[str, Any]]) -> str:
            if not rows_list:
                return f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>'
            trs: list[str] = []
            prev_val: int | None = None
            cur_rk = 0
            for i_r, r in enumerate(rows_list, start=1):
                val = int(r.get("Played") or 0)
                if prev_val is None or val != prev_val:
                    cur_rk = i_r
                    prev_val = val
                pid_s = str(r["id"])
                p_row = ctx.player_by_id.get(pid_s)
                p_href = pjoin("..", CARPETAS["jugadoras"], f"{pid_s}.html")
                extra_cls = ' class="nt-extra-row" style="display:none;"' if i_r > 20 else ""
                trs.append(
                    f"<tr{extra_cls}>"
                    f'<td class="rec-rank">{cur_rk}</td>'
                    f'<td class="rec-main"><a href="{escape_html_attr(p_href)}">{player_name_spans_from_row(ctx, p_row or {"id": pid_s})}</a></td>'
                    f'<td class="rec-num">{int(r.get("Official_Played") or 0)}</td>'
                    f'<td class="rec-num">{int(r.get("Friendly_Played") or 0)}</td>'
                    f'<td class="rec-val">{val}</td>'
                    f'<td class="rec-num">{fmt_int(round(float(r.get("Minutes") or 0)))}</td>'
                    "</tr>"
                )
            more_btn = (
                f'<button type="button" class="nt-show-all-btn">{t_html(ctx, "h2h_show_all_players")} ({len(rows_list)})</button>'
                if len(rows_list) > 20
                else ""
            )
            return (
                '<div class="table-scroll-wrapper"><table class="records-table nt-lb-table">'
                "<thead><tr>"
                '<th class="rec-rank">#</th>'
                f'<th>{t_html(ctx, "col_player")}</th>'
                f'<th class="rec-num">{t_html(ctx, "nt_col_official")}</th>'
                f'<th class="rec-num">{t_html(ctx, "nt_col_friendly")}</th>'
                f'<th class="rec-val">{t_html(ctx, "player_apps")}</th>'
                f'<th class="rec-num">{t_html(ctx, "player_mins")}</th>'
                f'</tr></thead><tbody>{"".join(trs)}</tbody></table></div>{more_btn}'
            )

        def _render_nt_scorers_table(rows_list: list[dict[str, Any]]) -> str:
            if not rows_list:
                return f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>'
            trs: list[str] = []
            prev_val: int | None = None
            cur_rk = 0
            for i_r, r in enumerate(rows_list, start=1):
                val = int(r.get("Goals") or 0)
                if prev_val is None or val != prev_val:
                    cur_rk = i_r
                    prev_val = val
                pid_s = str(r["id"])
                p_row = ctx.player_by_id.get(pid_s)
                p_href = pjoin("..", CARPETAS["jugadoras"], f"{pid_s}.html")
                extra_cls = ' class="nt-extra-row" style="display:none;"' if i_r > 20 else ""
                trs.append(
                    f"<tr{extra_cls}>"
                    f'<td class="rec-rank">{cur_rk}</td>'
                    f'<td class="rec-main"><a href="{escape_html_attr(p_href)}">{player_name_spans_from_row(ctx, p_row or {"id": pid_s})}</a></td>'
                    f'<td class="rec-num">{int(r.get("Played") or 0)}</td>'
                    f'<td class="rec-num">{int(r.get("Official_Goals") or 0)}</td>'
                    f'<td class="rec-num">{int(r.get("Friendly_Goals") or 0)}</td>'
                    f'<td class="rec-val">{val}</td>'
                    "</tr>"
                )
            more_btn = (
                f'<button type="button" class="nt-show-all-btn">{t_html(ctx, "h2h_show_all_players")} ({len(rows_list)})</button>'
                if len(rows_list) > 20
                else ""
            )
            return (
                '<div class="table-scroll-wrapper"><table class="records-table nt-lb-table">'
                "<thead><tr>"
                '<th class="rec-rank">#</th>'
                f'<th>{t_html(ctx, "col_player")}</th>'
                f'<th class="rec-num">{t_html(ctx, "player_apps")}</th>'
                f'<th class="rec-num">{t_html(ctx, "nt_col_official")}</th>'
                f'<th class="rec-num">{t_html(ctx, "nt_col_friendly")}</th>'
                f'<th class="rec-val">{t_html(ctx, "player_goals")}</th>'
                f'</tr></thead><tbody>{"".join(trs)}</tbody></table></div>{more_btn}'
            )

        players_panel_html = (
            '<div class="nt-leaderboards-grid">'
            f'<div class="records-box"><h4 class="records-box-header">{t_html(ctx, "nt_top_caps")}</h4>{_render_nt_caps_table(caps_sorted)}</div>'
            f'<div class="records-box"><h4 class="records-box-header">{t_html(ctx, "nt_top_scorers")}</h4>{_render_nt_scorers_table(scorers_sorted)}</div>'
            "</div>"
        )

        # H2H vs Countries table
        h2h_rows = sorted(
            h2h_map.items(),
            key=lambda kv: (-kv[1][0], -kv[1][1], -(kv[1][4] - kv[1][5]), kv[0]),
        )
        if h2h_rows:
            h2h_trs: list[str] = []
            for opp_mk, st in h2h_rows:
                gd_o = st[4] - st[5]
                gd_o_str = f"+{gd_o}" if gd_o > 0 else str(gd_o)
                h2h_trs.append(
                    "<tr>"
                    f'<td class="rec-main"><span class="nt-h2h-country">{get_logo_tag(ctx, opp_mk, css_class="mini-logo", width=18, height=18)}{entity_name_spans(ctx, opp_mk)}</span></td>'
                    f'<td class="rec-val">{st[0]}</td>'
                    f'<td class="rec-num">{st[1]}</td>'
                    f'<td class="rec-num">{st[2]}</td>'
                    f'<td class="rec-num">{st[3]}</td>'
                    f'<td class="rec-num">{st[4]}:{st[5]}</td>'
                    f'<td class="rec-num">{gd_o_str}</td>'
                    "</tr>"
                )
            h2h_panel_html = (
                '<div class="records-box"><div class="table-scroll-wrapper"><table class="records-table nt-h2h-table">'
                "<thead><tr>"
                f'<th>{t_html(ctx, "nt_col_country")}</th>'
                f'<th class="rec-val">{t_html(ctx, "standings_p")}</th>'
                f'<th class="rec-num">{t_html(ctx, "standings_w")}</th>'
                f'<th class="rec-num">{t_html(ctx, "standings_d")}</th>'
                f'<th class="rec-num">{t_html(ctx, "standings_l")}</th>'
                f'<th class="rec-num">{t_html(ctx, "h2h_goals_balance")}</th>'
                f'<th class="rec-num">{t_html(ctx, "standings_gd")}</th>'
                f'</tr></thead><tbody>{"".join(h2h_trs)}</tbody></table></div></div>'
            )
        else:
            h2h_panel_html = f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>'

        kpi_strip = (
            '<div class="nt-kpi-grid">'
            f'<div class="nt-kpi-card"><span class="nt-kpi-val">{kpi_p}</span><span class="nt-kpi-lbl">{t_html(ctx, "referee_header_matches")}</span></div>'
            f'<div class="nt-kpi-card"><span class="nt-kpi-val">{kpi_w}-{kpi_d}-{kpi_l}</span><span class="nt-kpi-lbl">{t_html(ctx, "standings_w")}-{t_html(ctx, "standings_d")}-{t_html(ctx, "standings_l")}</span></div>'
            f'<div class="nt-kpi-card"><span class="nt-kpi-val">{kpi_gf}:{kpi_ga} <small>({gd_str})</small></span><span class="nt-kpi-lbl">{t_html(ctx, "h2h_goals_balance")}</span></div>'
            f'<div class="nt-kpi-card"><span class="nt-kpi-val">{win_pct}</span><span class="nt-kpi-lbl">{t_html(ctx, "h2h_win_pct")}</span></div>'
            "</div>"
        )

        subtabs_nav = (
            '<div class="nt-subtabs-nav" role="tablist">'
            f'<button type="button" class="nt-subtab-btn active" data-nt-subtab="matches">{t_html(ctx, "nt_tab_matches")}</button>'
            f'<button type="button" class="nt-subtab-btn" data-nt-subtab="players">{t_html(ctx, "nt_tab_players")}</button>'
            f'<button type="button" class="nt-subtab-btn" data-nt-subtab="h2h">{t_html(ctx, "nt_tab_h2h")}</button>'
            "</div>"
        )

        cat_panels_html.append(
            f'<div class="nt-cat-panel{" active" if is_first else ""}" data-nt-panel="{escape_html_attr(cat_slug)}">'
            f"{kpi_strip}"
            f"{upcoming_html}"
            f"{subtabs_nav}"
            f'<div class="nt-subtab-panel active" data-nt-subpanel="matches">{matches_panel_html}</div>'
            f'<div class="nt-subtab-panel" data-nt-subpanel="players">{players_panel_html}</div>'
            f'<div class="nt-subtab-panel" data-nt-subpanel="h2h">{h2h_panel_html}</div>'
            "</div>"
        )

    cal_widget = render_cal_subscribe_widget("assets/cal/reprezentacija.ics", path_to_root="..", compact=True)
    hub_html = (
        '<div class="nt-hub" id="nt-hub">'
        '<header class="nt-hero">'
        '<div class="nt-hero-left">'
        f'{get_logo_tag(ctx, MAKEDONIJA_MK, css_class="nt-hero-flag", width=48, height=48)}'
        '<div class="nt-hero-text">'
        f'<h2>{comp_name_spans(ctx, comp_info)}</h2>'
        f'<p class="nt-hero-sub">{t_html(ctx, "nt_hub_subtitle")}</p>'
        "</div></div>"
        f'<div class="nt-hero-actions">{cal_widget}</div>'
        "</header>"
        f'<div class="nt-cat-tabs" id="nt-cat-tabs" role="tablist">{"".join(cat_tabs_html)}</div>'
        f'{"".join(cat_panels_html)}'
        "</div>"
    )

    out[f"{cid}.html"] = crear_pagina_html(
        ctx,
        hub_html,
        t_text(ctx, "site_title", "mk"),
        path_to_assets="..",
        current_page_id="national_team",
        title_by_lang=title_map_for_comp(ctx, comp_info),
        page_meta=meta_reprezentacija(
            ctx,
            filename=f"{cid}.html",
            title_mk=str(comp_info.get("nombre_completo_mk") or comp_info.get("competicion_nombre") or ""),
            title_en=str(comp_info.get("nombre_completo_en") or ""),
        ),
    )
    return out


def render_competition_pages(
    ctx: SiteContext,
    comp_info: dict[str, Any],
    editions_by_series: dict[str, list[dict[str, Any]]] | None = None,
) -> dict[str, str]:
    """Render all HTML files under natprevaruvanja/ for one competition.

    Returns ``{filename.html: html_content}`` relative to ``docs/natprevaruvanja/``.
    """
    comp_id = str(comp_info["competicion_id"])
    if comp_id == "reprezentacija":
        return _render_reprezentacija_pages(ctx, comp_info)

    if editions_by_series is None:
        editions_by_series = _build_comp_editions_index(ctx)

    out: dict[str, str] = {}
    cname = str(comp_info["competicion_nombre"])
    ctemp = str(comp_info["competicion_temporada"])
    dicts = ctx.pipe.dictionaries
    langs = dicts.idiomas_soportados
    textos = dicts.textos

    is_cup = es_competicion_copa(cname)
    is_friendly = "\u043f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438" in cname.lower()
    is_baraz = "\u0431\u0430\u0440\u0430\u0436" in cname.lower()
    partidos_comp = ctx.matches_by_comp_key.get((cname, ctemp), [])
    mapa_claves_copa = crear_mapa_claves_ronda_copa(partidos_comp) if is_cup else {}
    is_placeholder_only = all(p.get("id_partido") is None for p in partidos_comp)

    has_standings_sub = not is_cup and not is_friendly and not is_placeholder_only
    has_scorers_sub = not is_placeholder_only
    has_cards_sub = not is_cup and not is_friendly and not is_placeholder_only

    tabla_porteras_comp = [
        r
        for r in _enrich_stat_rows_for_comp(ctx, comp_id, ctx.porteras_by_comp_id.get(comp_id, []))
        if float(r.get("Minutes") or 0) > 0
    ]
    has_goalkeepers_sub = has_standings_sub and len(tabla_porteras_comp) > 0

    uniq_jornadas: list[str] = []
    seen_j: set[str] = set()
    for p in partidos_comp:
        jv = p.get("jornada")
        if jv is not None and str(jv) not in seen_j:
            seen_j.add(str(jv))
            uniq_jornadas.append(str(jv))
    jornadas_comp = ordenar_jornadas(uniq_jornadas, descendente=False) if uniq_jornadas else []

    by_jornada: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for p in partidos_comp:
        if p.get("jornada") is not None:
            by_jornada[str(p["jornada"])].append(p)

    # Pre-build stadium label HTML used in raspored
    stadium_label_html = "".join(
        f'<span class="lang-{lg}">{textos.get(lg, {}).get("match_stadium", "match_stadium")}:</span>'
        for lg in langs
    )

    # -----------------------------------------------------------------------
    # 1. Schedule page (<comp_id>_raspored.html)
    # -----------------------------------------------------------------------
    sched_blocks: list[str] = []
    for j in jornadas_comp:
        pj = ordenar_partidos_jornada(by_jornada.get(j, []))
        clave_jc = mapa_claves_copa.get(str_squish(j))
        if is_friendly:
            hdr_txt = escape_html_text(j)
        elif is_cup:
            hdr_txt = etiqueta_jornada_por_clave(ctx, clave_jc, j)
        else:
            hdr_txt = f'{t_html(ctx, "round_prefix")} {escape_html_text(j)}'
        sched_blocks.append(
            f'<div class="comp-hub-section-header comp-schedule-round-header">'
            f'<h3 class="comp-hub-section-title">{hdr_txt}</h3></div>'
        )
        for p in pj:
            pid = p.get("id_partido")
            pid_s = str(pid) if pid is not None else ""
            is_ph = pid is None
            is_sched = bool(p.get("es_programado"))
            is_canc = bool(p.get("es_cancelado")) and not bool(p.get("es_resultado_oficial"))

            hora_raw = p.get("hora")
            hora_txt = str(hora_raw).strip() if hora_raw is not None else ""
            if not hora_txt or hora_txt == "00:00":
                hora_txt = ""

            if is_canc:
                res_html = t_html(ctx, "match_cancelled")
            elif is_sched:
                res_html = escape_html_text(hora_txt) if hora_txt else " - "
            elif is_ph:
                res_html = " - "
            else:
                rb = f"{fmt_int(p.get('goles_local'))}-{fmt_int(p.get('goles_visitante'))}"
                if p.get("penales_local") is not None:
                    rb = f"{rb} ({fmt_int(p.get('penales_local'))}-{fmt_int(p.get('penales_visitante'))})"
                if bool(p.get("es_resultado_oficial")):
                    rb = f"{rb}*"
                res_html = escape_html_text(rb)

            est_mk = ctx.estadio_by_match_id.get(pid_s) if pid_s else None
            # R checks !is.na(lugar_partido_lang), i.e., est_mk exists in entidades_maestro_df
            has_est = est_mk is not None and (est_mk in ctx.entity_by_mk)
            date_html = (
                f'<div class="comp-hub-match-date">{escape_html_text(str(p["fecha"]))}</div>'
                if p.get("fecha") is not None
                else ""
            )
            stad_html = (
                f'<div class="comp-hub-match-stadium">{stadium_label_html} {entity_name_spans(ctx, est_mk)}</div>'
                if has_est
                else ""
            )
            time_block = f'<div class="comp-hub-match-time">{date_html}{stad_html}</div>' if (date_html or stad_html) else ""

            is_clickable = not is_ph and not is_canc and pid_s in ctx.generated_match_ids
            w_cls = "comp-hub-match-row clickable" if is_clickable else "comp-hub-match-row"
            inner = (
                f"{time_block}"
                '<div class="comp-hub-match-teams">'
                f'<span class="comp-hub-team-home">{entity_name_spans(ctx, p.get("local"))}'
                f'{get_logo_tag(ctx, p.get("local"), css_class="comp-hub-team-logo")}</span>'
                f'<span class="comp-hub-match-score">{res_html}</span>'
                f'<span class="comp-hub-team-away">{get_logo_tag(ctx, p.get("visitante"), css_class="comp-hub-team-logo")}'
                f'{entity_name_spans(ctx, p.get("visitante"))}</span>'
                "</div>"
            )
            if is_clickable:
                href = pjoin("..", CARPETAS["partidos"], f"{pid_s}.html")
                sched_blocks.append(f'<a class="{w_cls}" href="{escape_html_attr(href)}">{inner}</a>')
            else:
                sched_blocks.append(f'<div class="{w_cls}">{inner}</div>')

    nombre_archivo_partidos = f"{comp_id}_{ARCHIVOS['partidos']}.html"
    cab_sched = _crear_cabecera_competicion(
        ctx, comp_info, editions_by_series, "schedule",
        has_standings=has_standings_sub, has_scorers=has_scorers_sub,
        has_cards=has_cards_sub, has_goalkeepers=has_goalkeepers_sub,
    )
    out[nombre_archivo_partidos] = crear_pagina_html(
        ctx,
        f'{cab_sched}<h2>{t_html(ctx, "schedule_title")} - {comp_name_spans(ctx, comp_info)}</h2>{"".join(sched_blocks)}',
        t_text(ctx, "site_title", "mk"),
        path_to_assets="..",
        current_page_id="competitions",
        title_by_lang=title_map_for_comp(ctx, comp_info, "schedule_title"),
        page_meta=meta_competition(ctx, comp_info, filename=nombre_archivo_partidos, section="raspored"),
    )

    nombre_archivo_goleadoras = f"{comp_id}_{ARCHIVOS['goleadoras']}.html"
    nombre_archivo_clasif = f"{comp_id}_{ARCHIVOS['clasificacion']}.html"
    nombre_archivo_porteras = f"{comp_id}_golmanki.html"
    nombre_archivo_sanciones = f"{comp_id}_{ARCHIVOS['sanciones']}.html"

    season_disp, round_label_snap = _compute_round_label_snapshot(ctx, comp_info, partidos_comp)

    # -----------------------------------------------------------------------
    # 2. Top Scorers page (<comp_id>_strelci.html)
    # -----------------------------------------------------------------------
    scorers_enriched = _enrich_stat_rows_for_comp(ctx, comp_id, ctx.scorers_by_comp_id.get(comp_id, []))
    if not is_placeholder_only:
        scorers_snap_script = ""
        scorers_share_btn = ""
        if not is_cup and not is_friendly and not is_baraz and scorers_enriched:
            snap_list = []
            for sr in scorers_enriched[:10]:
                lt_snap = sr["LastTeam_snap"]
                snap_list.append(
                    {
                        "pos": int(sr["Pos"]),
                        "name": player_name_spans_from_row(ctx, sr["player_row"]),
                        "goals": int(sr["Goals"]),
                        "logo_path": get_club_logo_path(ctx, lt_snap, size="lg") if lt_snap else "",
                    }
                )
            payload = {
                "comp_id": comp_id,
                "comp_name": comp_name_spans(ctx, comp_info),
                "comp_name_base": comp_name_spans(ctx, comp_info, season_override=""),
                "season_display": season_disp,
                "round_label": round_label_snap,
                "theme": tema_tarjeta_goleadoras(cname),
                "scorers": snap_list,
                "translations": {
                    "title": _lang_dict(ctx, "scorers_title", "Top scorers"),
                    "season": _lang_dict(ctx, "player_season", "Season"),
                    "goal_singular": _lang_dict(ctx, "snapshot_goal_singular", "goal"),
                    "goal_plural": _lang_dict(ctx, "snapshot_goal_plural", "goals"),
                    "share_label": t_html(ctx, "share_round"),
                },
            }
            scorers_snap_script = f'<script type="application/json" id="scorers-snapshot-data">{json_dumps_safe(payload)}</script>'
            scorers_share_btn = (
                f'<button id="scorers-share-btn" class="comp-hub-share-btn" type="button">'
                f'{_SHARE_SVG_SUBPAGE}<span>{t_html(ctx, "share_round")}</span></button>'
            )

        if scorers_enriched:
            s_trs: list[str] = []
            for g in scorers_enriched:
                pid = str(g["id"])
                am = ctx.career_apps_mins_by_comp_player.get((cname, ctemp, pid))
                played_v = am[0] if am is not None else None
                mins_v = am[1] if am is not None else None
                goals_v = g.get("Goals")
                mpg_str = "-"
                if goals_v is not None and float(goals_v) > 0 and mins_v is not None and mins_v > 0:
                    mpg_str = f"{round(mins_v / float(goals_v), 1):.1f}"
                href_p = pjoin("..", CARPETAS["jugadoras"], f"{pid}.html")
                s_trs.append(
                    "<tr>"
                    f'<td>{fmt_int(g["Pos"])}</td>'
                    f'<td><a href="{escape_html_attr(href_p)}">{player_name_spans_from_row(ctx, g["player_row"])}</a></td>'
                    f'<td>{render_team_names(ctx, g["TeamNames_resolved"])}</td>'
                    f'<td>{"-" if played_v is None else played_v}</td>'
                    f'<td>{"-" if mins_v is None else mins_v}</td>'
                    f'<td>{fmt_int(goals_v)}</td>'
                    f"<td>{mpg_str}</td>"
                    "</tr>"
                )
            s_tbody = "".join(s_trs)
        else:
            s_tbody = f'<tr><td colspan="7">{t_html(ctx, "no_data_in_category")}</td></tr>'

        cab_sc = _crear_cabecera_competicion(
            ctx, comp_info, editions_by_series, "scorers",
            has_standings=has_standings_sub, has_scorers=has_scorers_sub,
            has_cards=has_cards_sub, has_goalkeepers=has_goalkeepers_sub,
        )
        sc_body = (
            f"{scorers_snap_script}{cab_sc}"
            f'<div class="subpage-header-row"><h2>{t_html(ctx, "scorers_title")} - {comp_name_spans(ctx, comp_info)}</h2>{scorers_share_btn}</div>'
            '<div class="table-scroll-wrapper">'
            '<table id="tabla-goleadoras" data-sort-col="0" data-sort-dir="asc">'
            "<thead><tr>"
            f'<th class="sortable-header asc" onclick="sortTable(\'tabla-goleadoras\', 0, \'asc\')">{t_html(ctx, "standings_pos")}</th>'
            f'<th>{t_html(ctx, "player_type")}</th>'
            f'<th>{t_html(ctx, "team_type")}</th>'
            f'<th class="sortable-header" onclick="sortTable(\'tabla-goleadoras\', 3, \'desc\')">{t_html(ctx, "player_apps_short")}</th>'
            f'<th class="sortable-header" onclick="sortTable(\'tabla-goleadoras\', 4, \'desc\')">{t_html(ctx, "player_mins_short")}</th>'
            f'<th class="sortable-header" onclick="sortTable(\'tabla-goleadoras\', 5, \'desc\')">{t_html(ctx, "stats_goals")}</th>'
            f'<th class="sortable-header" onclick="sortTable(\'tabla-goleadoras\', 6, \'asc\')">{t_html(ctx, "scorers_min_per_goal")}</th>'
            f"</tr></thead><tbody>{s_tbody}</tbody></table></div>"
        )
        out[nombre_archivo_goleadoras] = crear_pagina_html(
            ctx,
            sc_body,
            t_text(ctx, "site_title", "mk"),
            path_to_assets="..",
            current_page_id="competitions",
            title_by_lang=title_map_for_comp(ctx, comp_info, "scorers_title"),
            page_meta=meta_competition(ctx, comp_info, filename=nombre_archivo_goleadoras, section="strelci"),
        )

    # -----------------------------------------------------------------------
    # 3, 4, 5. Standings, Goalkeepers, Discipline (leagues only)
    # -----------------------------------------------------------------------
    standings_block_html = ""
    if not is_cup and not is_friendly and not is_placeholder_only:
        standings_block_html = _render_bloque_clasificacion_con_splits(ctx, comp_info, comp_id)

        # Standings snapshot JSON
        st_snap_script = ""
        st_share_btn = ""
        st_rows_snap_src = sorted(
            ctx.standings_by_comp_id.get(comp_id, []),
            key=lambda r: (int(r["Pos"]), -float(r["Pts"]), -float(r["GD"]), -float(r["GF"]), str(r["team"])),
        )
        if not is_baraz and st_rows_snap_src:
            estilos_snap = dicts.estilos_clasificacion.get(f"{cname} {ctemp}")
            reglas_snap = estilos_snap.reglas if estilos_snap is not None else []
            regla_snap_map: dict[int, str] = {}
            for reg in reglas_snap:
                if reg.puesto not in regla_snap_map:
                    regla_snap_map[reg.puesto] = str(reg.color or "").strip().upper()

            def _zone_for_pos(pos_i: int) -> str:
                if reglas_snap:
                    col = regla_snap_map.get(pos_i, "")
                    if col == "#008000" or "GREEN" in col:
                        return "green"
                    if col == "#D4AF37" or "GOLD" in col or "YELLOW" in col:
                        return "yellow"
                    if col == "#FF0000" or "RED" in col:
                        return "red"
                    return ""
                return "green" if pos_i == 1 else ""

            st_snap_rows = []
            for sr in st_rows_snap_src:
                ded = sr.get("puntos_deducidos")
                ded_int = int(abs(float(ded))) if ded is not None else 0
                pos_i = int(sr["Pos"])
                st_snap_rows.append(
                    {
                        "pos": pos_i,
                        "team": entity_name_spans(ctx, sr["team"]),
                        "deduction": ded_int,
                        "pts": int(sr["Pts"]),
                        "p": int(sr["P"]),
                        "w": int(sr["W"]),
                        "d": int(sr["D"]),
                        "l": int(sr["L"]),
                        "gd": int(sr["GD"]),
                        "zone": _zone_for_pos(pos_i),
                        "logo_path": get_club_logo_path(ctx, sr["team"], size="lg"),
                    }
                )
            st_payload = {
                "comp_id": comp_id,
                "comp_name": comp_name_spans(ctx, comp_info),
                "comp_name_base": comp_name_spans(ctx, comp_info, season_override=""),
                "season_display": season_disp,
                "round_label": round_label_snap,
                "theme": tema_tarjeta_clasificacion(cname),
                "rows": st_snap_rows,
                "translations": {
                    "title": _lang_dict(ctx, "standings_title", "Table"),
                    "season": _lang_dict(ctx, "player_season", "Season"),
                    "col_pts": _lang_dict(ctx, "snapshot_col_pts", "PTS"),
                    "col_p": _lang_dict(ctx, "snapshot_col_p", "P"),
                    "col_w": _lang_dict(ctx, "snapshot_col_w", "W"),
                    "col_d": _lang_dict(ctx, "snapshot_col_d", "D"),
                    "col_l": _lang_dict(ctx, "snapshot_col_l", "L"),
                    "col_gd": _lang_dict(ctx, "snapshot_col_gd", "GD"),
                    "share_label": t_html(ctx, "share_round"),
                },
            }
            st_snap_script = f'<script type="application/json" id="standings-snapshot-data">{json_dumps_safe(st_payload)}</script>'
            st_share_btn = (
                f'<button id="standings-share-btn" class="comp-hub-share-btn" type="button">'
                f'{_SHARE_SVG_SUBPAGE}<span>{t_html(ctx, "share_round")}</span></button>'
            )

        cab_st = _crear_cabecera_competicion(
            ctx, comp_info, editions_by_series, "standings",
            has_standings=has_standings_sub, has_scorers=has_scorers_sub,
            has_cards=has_cards_sub, has_goalkeepers=has_goalkeepers_sub,
        )
        out[nombre_archivo_clasif] = crear_pagina_html(
            ctx,
            f'{st_snap_script}{cab_st}<div class="subpage-header-row"><h2>{t_html(ctx, "standings_title")} - {comp_name_spans(ctx, comp_info)}</h2>{st_share_btn}</div>{standings_block_html}',
            t_text(ctx, "site_title", "mk"),
            path_to_assets="..",
            current_page_id="competitions",
            title_by_lang=title_map_for_comp(ctx, comp_info, "standings_title"),
            page_meta=meta_competition(ctx, comp_info, filename=nombre_archivo_clasif, section="tabela"),
        )

        # Goalkeepers page (<comp_id>_golmanki.html)
        if tabla_porteras_comp:
            cat_norm = normalizar_categoria_competicion(comp_info.get("categoria"), cname)
            if cat_norm in {"\u041a\u0430\u0434\u0435\u0442\u0438", "\u041a\u0430\u0434\u0435\u0442\u0441\u043a\u0430"}:
                ga_base = 60
            elif cat_norm in {
                "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438",
                "\u041c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430",
                "\u041f\u0435\u0442\u043b\u0438\u045a\u0430",
                "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430",
            }:
                ga_base = 80
            else:
                ga_base = 90
            ga_header_key = f"gk_ga_{ga_base}"

            gk_snap_script = ""
            gk_share_btn = ""
            if not is_baraz:
                gk_snap_list = []
                for gr in tabla_porteras_comp[:5]:
                    lt_snap = gr["LastTeam_snap"]
                    gk_snap_list.append(
                        {
                            "pos": int(gr["Pos"]),
                            "name": player_name_spans_from_row(ctx, gr["player_row"]),
                            "cs": int(gr["CS"]),
                            "ga90": f"{round(float(gr['GA90']), 2):.2f}",
                            "mins": int(gr["Minutes"]),
                            "logo_path": get_club_logo_path(ctx, lt_snap, size="lg") if lt_snap else "",
                        }
                    )
                gk_payload = {
                    "comp_id": comp_id,
                    "comp_name": comp_name_spans(ctx, comp_info),
                    "comp_name_base": comp_name_spans(ctx, comp_info, season_override=""),
                    "season_display": season_disp,
                    "round_label": round_label_snap,
                    "theme": tema_tarjeta_porteras(cname),
                    "goalkeepers": gk_snap_list,
                    "translations": {
                        "title": _lang_dict(ctx, "gk_stats_short", "Goalkeepers"),
                        "season": _lang_dict(ctx, "player_season", "Season"),
                        "col_cs": _lang_dict(ctx, "snapshot_gk_cs_hdr", "clean|sheets"),
                        "col_ga": _lang_dict(ctx, f"snapshot_gk_ga_hdr_{ga_base}", "goals /|90 min"),
                        "col_mins": _lang_dict(ctx, "snapshot_gk_mins_hdr", "minutes|played"),
                        "footnote": _lang_dict(ctx, "snapshot_gk_footnote", ""),
                        "share_label": t_html(ctx, "share_round"),
                    },
                }
                gk_snap_script = f'<script type="application/json" id="goalkeepers-snapshot-data">{json_dumps_safe(gk_payload)}</script>'
                gk_share_btn = (
                    f'<button id="goalkeepers-share-btn" class="comp-hub-share-btn" type="button">'
                    f'{_SHARE_SVG_SUBPAGE}<span>{t_html(ctx, "share_round")}</span></button>'
                )

            gk_trs: list[str] = []
            for p_gk in tabla_porteras_comp:
                href_p = pjoin("..", CARPETAS["jugadoras"], f"{p_gk['id']}.html")
                gk_trs.append(
                    "<tr>"
                    f'<td>{fmt_int(p_gk["Pos"])}</td>'
                    f'<td><a href="{escape_html_attr(href_p)}">{player_name_spans_from_row(ctx, p_gk["player_row"])}</a></td>'
                    f'<td>{render_team_names(ctx, p_gk["TeamNames_resolved"])}</td>'
                    f'<td>{round(float(p_gk["GA90"]), 2):.2f}</td>'
                    f'<td>{fmt_int(p_gk["GA"])}</td>'
                    f'<td>{fmt_int(p_gk["Minutes"])}</td>'
                    f'<td>{fmt_int(p_gk["CS"])}</td>'
                    "</tr>"
                )
            cab_gk = _crear_cabecera_competicion(
                ctx, comp_info, editions_by_series, "goalkeepers",
                has_standings=has_standings_sub, has_scorers=has_scorers_sub,
                has_cards=has_cards_sub, has_goalkeepers=has_goalkeepers_sub,
            )
            gk_body = (
                f"{gk_snap_script}{cab_gk}"
                f'<div class="subpage-header-row"><h2>{t_html(ctx, "goalkeepers_title")} - {comp_name_spans(ctx, comp_info)}</h2>{gk_share_btn}</div>'
                '<div class="table-scroll-wrapper">'
                '<table id="tabla-porteras" data-sort-col="0" data-sort-dir="asc">'
                "<thead><tr>"
                f'<th class="sortable-header asc" onclick="sortTable(\'tabla-porteras\', 0, \'asc\')">{t_html(ctx, "standings_pos")}</th>'
                f'<th>{t_html(ctx, "player_type")}</th>'
                f'<th>{t_html(ctx, "team_type")}</th>'
                f'<th class="sortable-header" onclick="sortTable(\'tabla-porteras\', 3, \'asc\')">{t_html(ctx, ga_header_key)}</th>'
                f'<th class="sortable-header" onclick="sortTable(\'tabla-porteras\', 4, \'asc\')">{t_html(ctx, "gk_ga")}</th>'
                f'<th class="sortable-header" onclick="sortTable(\'tabla-porteras\', 5, \'desc\')">{t_html(ctx, "stats_minutes")}</th>'
                f'<th class="sortable-header" onclick="sortTable(\'tabla-porteras\', 6, \'desc\')">{t_html(ctx, "gk_cs")}</th>'
                f'</tr></thead><tbody>{"".join(gk_trs)}</tbody></table></div>'
            )
            out[nombre_archivo_porteras] = crear_pagina_html(
                ctx,
                gk_body,
                t_text(ctx, "site_title", "mk"),
                path_to_assets="..",
                current_page_id="competitions",
                title_by_lang=title_map_for_comp(ctx, comp_info, "goalkeepers_title"),
                page_meta=meta_competition(ctx, comp_info, filename=nombre_archivo_porteras, section="golmanki"),
            )

        # Discipline page (<comp_id>_disciplinska.html)
        comp_match_ids = {str(p["id_partido"]) for p in partidos_comp if p.get("id_partido") is not None}
        sec_y_by_pid: dict[str, int] = defaultdict(int)
        dir_r_by_pid: dict[str, int] = defaultdict(int)
        for mid in comp_match_ids:
            for tj in ctx.tarjetas_by_match_id.get(mid, ()):
                if bool(tj.get("es_cancelado")) or tj.get("id") is None:
                    continue
                if tj.get("tipo") == "Roja":
                    pid = str(tj["id"])
                    if str(tj.get("motivo") or "") == "Doble amarilla":
                        sec_y_by_pid[pid] += 1
                    else:
                        dir_r_by_pid[pid] += 1

        sanc_enriched = _enrich_stat_rows_for_comp(ctx, comp_id, ctx.sanciones_by_comp_id.get(comp_id, []))
        if sanc_enriched:
            c_trs: list[str] = []
            for s_row in sanc_enriched:
                pid = str(s_row["id"])
                am = ctx.career_apps_mins_by_comp_player.get((cname, ctemp, pid))
                played_v = am[0] if am is not None else None
                href_p = pjoin("..", CARPETAS["jugadoras"], f"{pid}.html")
                c_trs.append(
                    "<tr>"
                    f'<td>{fmt_int(s_row["Pos"])}</td>'
                    f'<td><a href="{escape_html_attr(href_p)}">{player_name_spans_from_row(ctx, s_row["player_row"])}</a></td>'
                    f'<td>{render_team_names(ctx, s_row["TeamNames_resolved"])}</td>'
                    f'<td>{"-" if played_v is None else played_v}</td>'
                    f'<td>{fmt_int(s_row["YellowCards"])}</td>'
                    f"<td>{sec_y_by_pid.get(pid, 0)}</td>"
                    f"<td>{dir_r_by_pid.get(pid, 0)}</td>"
                    "</tr>"
                )
            c_tbody = "".join(c_trs)
        else:
            c_tbody = f'<tr><td colspan="7">{t_html(ctx, "disciplinary_no_cards_message")}</td></tr>'

        cab_cd = _crear_cabecera_competicion(
            ctx, comp_info, editions_by_series, "cards",
            has_standings=has_standings_sub, has_scorers=has_scorers_sub,
            has_cards=has_cards_sub, has_goalkeepers=has_goalkeepers_sub,
        )
        cd_body = (
            f"{cab_cd}"
            f'<h2>{t_html(ctx, "disciplinary_title")} - {comp_name_spans(ctx, comp_info)}</h2>'
            '<div class="table-scroll-wrapper">'
            '<table id="tabla-disciplina" data-sort-col="0" data-sort-dir="asc">'
            "<thead><tr>"
            f'<th class="sortable-header asc" onclick="sortTable(\'tabla-disciplina\', 0, \'asc\')">{t_html(ctx, "standings_pos")}</th>'
            f'<th>{t_html(ctx, "player_type")}</th>'
            f'<th>{t_html(ctx, "team_type")}</th>'
            f'<th class="sortable-header" onclick="sortTable(\'tabla-disciplina\', 3, \'desc\')">{t_html(ctx, "player_apps_short")}</th>'
            '<th class="sortable-header" onclick="sortTable(\'tabla-disciplina\', 4, \'desc\')"><span class=\'card-yellow\'></span></th>'
            '<th class="sortable-header" onclick="sortTable(\'tabla-disciplina\', 5, \'desc\')"><span class=\'card-yellow-red\'></span></th>'
            '<th class="sortable-header" onclick="sortTable(\'tabla-disciplina\', 6, \'desc\')"><span class=\'card-red\'></span></th>'
            f"</tr></thead><tbody>{c_tbody}</tbody></table></div>"
        )
        out[nombre_archivo_sanciones] = crear_pagina_html(
            ctx,
            cd_body,
            t_text(ctx, "site_title", "mk"),
            path_to_assets="..",
            current_page_id="competitions",
            title_by_lang=title_map_for_comp(ctx, comp_info, "disciplinary_title"),
            page_meta=meta_competition(ctx, comp_info, filename=nombre_archivo_sanciones, section="disciplinska"),
        )

    # -----------------------------------------------------------------------
    # 6. Competition Hub page (<comp_id>.html)
    # -----------------------------------------------------------------------
    jornada_por_defecto_raw = seleccionar_jornada_por_defecto_hub(
        partidos_comp, jornadas_comp, fecha_ref_skopje=ctx.clock.now_skopje.date()
    )

    datos_jornadas_json: list[dict[str, Any]] = []
    for j in jornadas_comp:
        pj = ordenar_partidos_jornada(by_jornada.get(j, []))
        partidos_data: list[dict[str, Any]] = []
        for p in pj:
            pid = p.get("id_partido")
            pid_s = str(pid) if pid is not None else ""
            is_ph = pid is None
            is_sched = bool(p.get("es_programado"))
            is_canc = bool(p.get("es_cancelado"))
            is_off = bool(p.get("es_resultado_oficial"))

            hora_raw = p.get("hora")
            hora_limpia: str | None = str(hora_raw).strip() if hora_raw is not None else None
            if not hora_limpia or hora_limpia == "00:00":
                hora_limpia = None

            if is_canc and not is_off:
                res_txt = t_text(ctx, "match_cancelled", "mk")
            elif is_sched or is_ph:
                res_txt = hora_limpia if hora_limpia else " - "
            else:
                rb = f"{fmt_int(p.get('goles_local'))}-{fmt_int(p.get('goles_visitante'))}"
                if p.get("penales_local") is not None:
                    rb = f"{rb} ({fmt_int(p.get('penales_local'))}-{fmt_int(p.get('penales_visitante'))})"
                if is_off:
                    rb = f"{rb}*"
                res_txt = rb

            est_mk = ctx.estadio_by_match_id.get(pid_s) if pid_s else None

            goles_local_list: list[dict[str, Any]] = []
            goles_visit_list: list[dict[str, Any]] = []
            if pid_s and not is_ph and not is_sched and (not is_canc or is_off):
                g_match = [
                    g
                    for g in ctx.goles_by_match_id.get(pid_s, ())
                    if g.get("tipo") in {"Normal", "Autogol"}
                ]
                if g_match:
                    loc_mk = str(p.get("local") or "")
                    vis_mk = str(p.get("visitante") or "")
                    loc_norm = _norm_club_hub(loc_mk)
                    vis_norm = _norm_club_hub(vis_mk)

                    scored_items: list[tuple[float, int, bool | None, dict[str, Any]]] = []
                    for g_idx, g in enumerate(g_match):
                        g_pid = str(g["id"]) if g.get("id") is not None else None
                        eq_ap = ctx.aparicion_team_by_match_player.get((pid_s, g_pid)) if g_pid else None
                        eq_jug_norm = _norm_club_hub(g.get("equipo_jugadora"))
                        eq_ac = g.get("equipo_acreditado")
                        eq_ac_low = str_squish(str(eq_ac)).lower() if eq_ac is not None else ""
                        orig_ac = ctx.entidad_by_tname_lower.get(eq_ac_low) if eq_ac_low else None
                        eq_ac_norm = _norm_club_hub(orig_ac if orig_ac is not None else eq_ac)
                        is_og = g.get("tipo") == "Autogol"

                        is_pl_local: bool | None = None
                        if eq_ap is not None and eq_ap == loc_mk:
                            is_pl_local = True
                        elif eq_ap is not None and eq_ap == vis_mk:
                            is_pl_local = False
                        elif eq_jug_norm and eq_jug_norm == loc_norm:
                            is_pl_local = True
                        elif eq_jug_norm and eq_jug_norm == vis_norm:
                            is_pl_local = False
                        elif eq_jug_norm and loc_norm and loc_norm in eq_jug_norm:
                            is_pl_local = True
                        elif eq_jug_norm and vis_norm and vis_norm in eq_jug_norm:
                            is_pl_local = False

                        ac_local: bool | None = None
                        if orig_ac is not None and orig_ac == loc_mk:
                            ac_local = True
                        elif orig_ac is not None and orig_ac == vis_mk:
                            ac_local = False
                        elif eq_ac_norm and eq_ac_norm == loc_norm:
                            ac_local = True
                        elif eq_ac_norm and eq_ac_norm == vis_norm:
                            ac_local = False
                        elif eq_ac_norm and loc_norm and loc_norm in eq_ac_norm:
                            ac_local = True
                        elif eq_ac_norm and vis_norm and vis_norm in eq_ac_norm:
                            ac_local = False

                        goal_for_local = (not is_pl_local if is_og else is_pl_local) if is_pl_local is not None else ac_local

                        m_raw = g.get("minuto")
                        try:
                            m_num: float | None = float(m_raw) if m_raw is not None else None
                        except (TypeError, ValueError):
                            m_num = None
                        m_sort = calcular_minuto_sort(m_num)
                        scored_items.append((m_sort, g_idx, goal_for_local, g))

                    scored_items.sort(key=lambda t: (t[0], t[1]))
                    for _, _, gfl, g in scored_items:
                        if gfl is None:
                            continue
                        g_pid = str(g["id"]) if g.get("id") is not None else ""
                        pl_row = ctx.player_by_id.get(g_pid) if g_pid else None
                        if pl_row is not None and pl_row.get("PlayerName_mk") and str(pl_row["PlayerName_mk"]).strip():
                            nombre_html = player_name_spans_from_row(ctx, pl_row)
                        elif g.get("jugadora") and str(g["jugadora"]).strip():
                            nombre_html = entity_name_spans(ctx, g["jugadora"])
                        else:
                            nombre_html = player_name_spans_from_row(ctx, {"id": g_pid})
                        m_raw = g.get("minuto")
                        min_txt = ""
                        if m_raw is not None and str(m_raw).strip():
                            try:
                                m_f = float(m_raw)
                                min_txt = f"{formatear_minuto_partido(m_f)}'"
                            except (TypeError, ValueError):
                                min_txt = f"{m_raw}'"
                        g_item = {"nombre": nombre_html, "minuto": min_txt, "is_autogol": g.get("tipo") == "Autogol"}
                        if gfl:
                            goles_local_list.append(g_item)
                        else:
                            goles_visit_list.append(g_item)

            partidos_data.append(
                {
                    "id_partido": pid,
                    "local_lang": entity_name_spans(ctx, p.get("local")),
                    "visitante_lang": entity_name_spans(ctx, p.get("visitante")),
                    "local_slug": ctx.club_slug(p.get("local")),
                    "visitante_slug": ctx.club_slug(p.get("visitante")),
                    "local_logo_path": get_club_logo_path(ctx, p.get("local"), size="sm"),
                    "visitante_logo_path": get_club_logo_path(ctx, p.get("visitante"), size="sm"),
                    "resultado": res_txt,
                    "lugar_lang": entity_name_spans(ctx, est_mk) if est_mk is not None else None,
                    "fecha": p.get("fecha"),
                    "hora": hora_limpia,
                    "es_programado": is_sched,
                    "has_page": bool(pid) and str(pid) in ctx.generated_match_ids,
                    "es_cancelado": is_canc,
                    "es_resultado_oficial": is_off,
                    "goles_local": goles_local_list,
                    "goles_visitante": goles_visit_list,
                }
            )

        clave_jc = mapa_claves_copa.get(str_squish(j))
        if is_friendly:
            j_nombre = j
            j_label = j
        elif is_cup:
            j_nombre = etiqueta_jornada_por_clave(ctx, clave_jc, j)
            j_label = j_nombre
        else:
            j_nombre = f'{t_html(ctx, "round_prefix")}\n \n{escape_html_text(j)}'
            spans_jl: list[str] = []
            for lg in langs:
                pw = (textos.get(lg, {}).get("round_prefix") or "").lower()
                val = f"{j}. {pw}" if lg == "mk" else f"{pw} {j}"
                spans_jl.append(f'<span class="lang-{lg}">{escape_html_text(val)}</span>')
            j_label = "\n".join(spans_jl)

        datos_jornadas_json.append(
            {
                "jornada_nombre": j_nombre,
                "jornada_id_raw": j,
                "jornada_label": j_label,
                "partidos": partidos_data,
            }
        )

    # Top 5 stats for hub JSON
    top_goleadoras = []
    for r in scorers_enriched[:5]:
        lt = r["LastTeam_hub"]
        top_goleadoras.append(
            {
                "Pos": r["Pos"],
                "PlayerName": player_name_spans_from_row(ctx, r["player_row"]),
                "TeamName": render_team_names_text(ctx, lt),
                "Goals": r["Goals"],
                "id_jugadora": r["id"],
                "id_equipo_mk": lt,
                "link_jugadora": pjoin("..", CARPETAS["jugadoras"], f"{r['id']}.html"),
                "link_equipo": pjoin("..", CARPETAS["timovi"], f"{ctx.club_slug(lt)}.html"),
            }
        )

    sanc_hub_enriched = _enrich_stat_rows_for_comp(ctx, comp_id, ctx.sanciones_by_comp_id.get(comp_id, []))
    top_tarjetas = []
    for r in sanc_hub_enriched[:5]:
        lt = r["LastTeam_hub"]
        top_tarjetas.append(
            {
                "Pos": r["Pos"],
                "PlayerName": player_name_spans_from_row(ctx, r["player_row"]),
                "TeamName": render_team_names_text(ctx, lt),
                "YellowCards": r["YellowCards"],
                "RedCards": r["RedCards"],
                "id_jugadora": r["id"],
                "id_equipo_mk": lt,
                "link_jugadora": pjoin("..", CARPETAS["jugadoras"], f"{r['id']}.html"),
                "link_equipo": pjoin("..", CARPETAS["timovi"], f"{ctx.club_slug(lt)}.html"),
            }
        )

    gk_hub_sorted = sorted(
        tabla_porteras_comp,
        key=lambda r: (-float(r["CS"]), float(r["GA90"]), -float(r["Minutes"])),
    )
    top_porteras = []
    for r in gk_hub_sorted[:5]:
        lt = r["LastTeam_hub"]
        top_porteras.append(
            {
                "Pos": r["Pos"],
                "PlayerName": player_name_spans_from_row(ctx, r["player_row"]),
                "TeamName": render_team_names_text(ctx, lt),
                "GA90": r["GA90"],
                "CS": r["CS"],
                "id_jugadora": r["id"],
                "id_equipo_mk": lt,
                "link_jugadora": pjoin("..", CARPETAS["jugadoras"], f"{r['id']}.html"),
                "link_equipo": pjoin("..", CARPETAS["timovi"], f"{ctx.club_slug(lt)}.html"),
            }
        )

    bloque_html_clasif_hub = ""
    if not is_cup and not is_friendly and not is_placeholder_only:
        bloque_html_clasif_hub = (
            '<div class="comp-hub-section-header">'
            f'<a href="{escape_html_attr(nombre_archivo_clasif)}" class="comp-hub-title-link">'
            f'<h3 class="comp-hub-section-title">{t_html(ctx, "standings_title")}</h3>'
            "</a></div>"
            f"{standings_block_html}"
        )

    hub_links = {
        "goleadoras": nombre_archivo_goleadoras if has_scorers_sub else None,
        "tarjetas": nombre_archivo_sanciones if has_cards_sub else None,
        "porteras": nombre_archivo_porteras if has_goalkeepers_sub else None,
        "clasificacion": nombre_archivo_clasif if bloque_html_clasif_hub else None,
    }

    hub_payload = {
        "jornadas_data": datos_jornadas_json,
        "jornada_por_defecto_raw": jornada_por_defecto_raw,
        "stats_goleadoras": top_goleadoras,
        "stats_tarjetas": top_tarjetas,
        "stats_porteras": top_porteras,
        "comp_name": comp_name_spans(ctx, comp_info),
        "comp_name_base": comp_name_spans(ctx, comp_info, season_override=""),
        "comp_temporada": ctemp,
        "comp_slug": generar_id_seguro(cname, dicts.mapa_nombres_latinos) or "",
        "category_key": obtener_clave_categoria_partido(comp_info.get("categoria"), cname),
        "theme": tema_tarjeta_partido(cname),
        "next_theme": tema_tarjeta_proxima(cname),
        "links": hub_links,
        "translations": {
            "scorers": t_html(ctx, "scorers_title"),
            "cards": t_html(ctx, "disciplinary_title"),
            "goalkeepers": t_html(ctx, "goalkeepers_title"),
            "see_all": t_html(ctx, "see_full_list"),
            "stadium": re.sub(r">\s+<", "><", t_html(ctx, "match_stadium")),
            "match_cancelled": t_html(ctx, "match_cancelled"),
            "no_matches_in_round": t_html(ctx, "match_timeline_no_events"),
            "share_round": t_html(ctx, "share_round"),
            "h2h_label": t_html(ctx, "team_tab_h2h"),
            "results_title": _lang_dict(ctx, "match_header_results", "Results"),
            "next_round_title": _lang_dict(ctx, "next_round_title", "Next round"),
            "own_goal": _lang_dict(ctx, "own_goal_label", "(OG)"),
            "season": t_html(ctx, "player_season"),
        },
    }
    script_hub = f'<script id="competition-hub-data" type="application/json">{json_dumps_safe(hub_payload)}</script>'

    cab_hub = _crear_cabecera_competicion(
        ctx, comp_info, editions_by_series, "hub",
        has_standings=has_standings_sub, has_scorers=has_scorers_sub,
        has_cards=has_cards_sub, has_goalkeepers=has_goalkeepers_sub,
    )
    cal_sub_hub = (
        render_cal_subscribe_widget(f"assets/cal/{comp_id}.ics", path_to_root="..", compact=True)
        if ctemp == ctx.temporada_actual
        else ""
    )
    left_col = (
        '<div class="comp-hub-left-col">'
        '<div class="comp-hub-section-header">'
        f'<a href="{escape_html_attr(nombre_archivo_partidos)}" class="comp-hub-title-link">'
        f'<h3 class="comp-hub-section-title">{t_html(ctx, "schedule_title")}</h3></a>'
        f'<a href="{escape_html_attr(nombre_archivo_partidos)}" class="comp-hub-see-all-link">{t_html(ctx, "all_results_link")} &gt;</a>'
        f"{cal_sub_hub}"
        f'<button id="comp-hub-share-btn" class="comp-hub-share-btn">{_SHARE_SVG_HUB}{t_html(ctx, "share_round")}</button>'
        "</div>"
        '<div class="comp-hub-schedule-nav">'
        '<button id="comp-hub-prev-round" class="comp-hub-nav-arrow">\u2039</button>'
        '<select id="comp-hub-round-select" class="comp-hub-round-select" aria-label="Round" style="display: none;"></select>'
        '<h4 id="comp-hub-round-title"></h4>'
        '<button id="comp-hub-next-round" class="comp-hub-nav-arrow">\u203a</button>'
        "</div>"
        '<div id="comp-hub-schedule-matches"></div>'
        "</div>"
    )

    if is_cup:
        right_col = (
            '<div class="comp-hub-right-col">'
            '<div class="comp-hub-section-header">'
            f'<h3 class="comp-hub-section-title">{t_html(ctx, "scorers_title")}</h3>'
            f'<a href="{escape_html_attr(nombre_archivo_goleadoras)}" class="comp-hub-see-all-link">{t_html(ctx, "all_results_link")} &gt;</a>'
            "</div>"
            '<div id="comp-hub-stats-content-goleadoras" class="comp-hub-tab-panel active"></div>'
            "</div>"
        )
        cuadro_html = _construir_cuadro_copa_html(ctx, partidos_comp, mapa_claves_copa)
        hub_body = (
            f"{cab_hub}<h2>{comp_name_spans(ctx, comp_info)}</h2>"
            f'<div class="comp-hub-container">{left_col}{right_col}</div>'
            f"{cuadro_html}"
        )
    else:
        right_col = (
            '<div class="comp-hub-right-col">'
            '<nav class="comp-hub-stats-tabs">'
            f'<button class="comp-hub-tab-btn active" data-tab="goleadoras">{t_html(ctx, "scorers_title")}</button>'
            f'<button class="comp-hub-tab-btn" data-tab="tarjetas">{t_html(ctx, "disciplinary_title")}</button>'
            f'<button class="comp-hub-tab-btn" data-tab="porteras">{t_html(ctx, "gk_stats_short")}</button>'
            "</nav>"
            '<div id="comp-hub-stats-content-goleadoras" class="comp-hub-tab-panel active"></div>'
            '<div id="comp-hub-stats-content-tarjetas" class="comp-hub-tab-panel"></div>'
            '<div id="comp-hub-stats-content-porteras" class="comp-hub-tab-panel"></div>'
            "</div>"
        )
        hub_body = (
            f"{cab_hub}<h2>{comp_name_spans(ctx, comp_info)}</h2>"
            f'<div class="comp-hub-container">{left_col}{right_col}</div>'
            f'<div class="comp-hub-bottom-row">{bloque_html_clasif_hub}</div>'
        )

    out[f"{comp_id}.html"] = crear_pagina_html(
        ctx,
        hub_body,
        t_text(ctx, "site_title", "mk"),
        path_to_assets="..",
        current_page_id="competitions",
        title_by_lang=title_map_for_comp(ctx, comp_info),
        body_extra_html=script_hub,
        page_meta=meta_competition(ctx, comp_info, filename=f"{comp_id}.html", section="hub"),
    )
    return out


def render_all_competition_pages(ctx: SiteContext) -> dict[str, str]:
    """Render all 339 HTML pages in natprevaruvanja/."""
    editions_by_series = _build_comp_editions_index(ctx)
    all_pages: dict[str, str] = {}
    for comp_info in ctx.pipe.competiciones_unicas_df:
        all_pages.update(render_competition_pages(ctx, comp_info, editions_by_series))
    return all_pages
