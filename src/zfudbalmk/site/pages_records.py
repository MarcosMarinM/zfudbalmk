"""Generator for records and honours page (rekordi.html)."""

from __future__ import annotations

import datetime as dt
from collections import Counter, defaultdict
from typing import Any

from ..dictionaries import MAKEDONIJA_MK, nt_category_sort_rank, resolver_club_canonico
from ..stats.records import compute_nt_streaks, rec_compute_streaks
from ..text.slug import generar_id_seguro
from .context import CARPETAS, SiteContext
from .escape import escape_html_attr, escape_html_text
from .helpers import (
    comp_name_spans,
    crear_pagina_html,
    entity_name_spans,
    fmt_int,
    get_logo_tag,
    nt_category_spans,
    nt_tournament_spans,
    ordenar_nombres_club_cronologico,
    pjoin,
    player_name_spans_from_row,
    t_html,
    t_text,
    title_map_for_key,
)
from .seo import meta_records


def _min_rank_desc(values: list[float | int]) -> list[int]:
    """Exact port of dplyr::min_rank(desc(x)) (1, 2, 2, 4 competition ranking)."""
    ranks: list[int] = []
    prev: float | int | None = None
    cur_rank = 0
    for idx, v in enumerate(values, start=1):
        if prev is None or v != prev:
            cur_rank = idx
            prev = v
        ranks.append(cur_rank)
    return ranks


def _date_asc_key(d: dt.date | None) -> tuple[int, int]:
    """Chronological ascending sort key (earliest date first, None last)."""
    return (1, 0) if d is None else (0, d.toordinal())


def _fmt_minutes_spaced(mins: float | None) -> str:
    val = round(float(mins or 0))
    return f"{val:,}".replace(",", " ")


def render_records_page(ctx: SiteContext) -> str:
    """Render docs/rekordi.html across all 4 scopes (prva, senior, youth, cadet)."""
    dicts = ctx.pipe.dictionaries
    continuity = dicts.club_continuity
    mapa_lat = dicts.mapa_nombres_latinos

    rec_skip_players = set(ctx.stats.player_ids_to_skip)
    rec_skip_staff = set(ctx.stats.staff_names_to_skip)
    rec_skip_refs = set(ctx.stats.referee_ids_to_skip)
    rec_skip_stads = set(ctx.stats.stadium_ids_to_skip)

    rec_partidos_base = ctx.stats.rec_partidos_base
    rec_honours_raw = ctx.stats.rec_honours_raw

    def _rec_club_link(club_mk: str) -> str:
        href = pjoin(CARPETAS["timovi"], f"{ctx.club_slug(club_mk)}.html")
        return (
            f'<a href="{escape_html_attr(href)}" class="records-club-cell">'
            f'{get_logo_tag(ctx, club_mk, css_class="mini-logo", width=18, height=18)}'
            f"{entity_name_spans(ctx, club_mk)}"
            "</a>"
        )

    def _rec_club_crests(clubs_ordered: list[tuple[str, str]]) -> str:
        """Render clickable club crests from `(canon_mk, display_era_mk)` pairs."""
        if not clubs_ordered:
            return ""
        parts: list[str] = []
        for canon_mk, display_mk in clubs_ordered:
            href = pjoin(CARPETAS["timovi"], f"{ctx.club_slug(canon_mk)}.html")
            parts.append(
                f'<a href="{escape_html_attr(href)}" class="records-club-crest-link" '
                f'title="{escape_html_attr(display_mk)}" aria-label="{escape_html_attr(display_mk)}">'
                f'{get_logo_tag(ctx, display_mk, css_class="mini-logo", width=17, height=17)}'
                "</a>"
            )
        return f'<span class="records-club-crests">{"".join(parts)}</span>'

    def _rec_box(title_key: str, inner_html: str) -> str:
        return (
            '<div class="records-box">'
            f'<h4 class="records-box-header">{t_html(ctx, title_key)}</h4>'
            f"{inner_html}</div>"
        )

    def _build_scope_panel(scope_key: str) -> str:
        if scope_key == "prva":
            p_scope = [p for p in rec_partidos_base if bool(p.get("is_prva"))]
        elif scope_key == "senior":
            p_scope = [p for p in rec_partidos_base if p.get("cat_key") == "category_senior"]
        elif scope_key == "youth":
            p_scope = [p for p in rec_partidos_base if p.get("cat_key") == "category_youth"]
        elif scope_key == "cadet":
            p_scope = [p for p in rec_partidos_base if p.get("cat_key") == "category_cadet"]
        else:
            p_scope = list(rec_partidos_base)

        p_clean = [p for p in p_scope if bool(p.get("is_clean_played"))]
        scope_ids_clean = {str(p["id_partido"]) for p in p_clean}
        scope_comp_ids = {str(p["competicion_id"]) for p in p_scope if p.get("competicion_id")}
        p_clean_by_id = {str(p["id_partido"]): p for p in p_clean}

        # --- 1. HONOURS TABLE ---
        honours_block = ""
        if rec_honours_raw:
            if scope_key == "senior":
                h_sen = [h for h in rec_honours_raw if h.get("trophy_type") in {"prva", "cup", "vtora"}]
                if h_sen:
                    by_c: dict[str, dict[str, int]] = defaultdict(
                        lambda: {"prva": 0, "cup": 0, "vtora": 0, "total": 0, "last_season": 0}
                    )
                    for h in h_sen:
                        cl = str(h["club_canon"])
                        tt = str(h["trophy_type"])
                        by_c[cl][tt] += 1
                        by_c[cl]["total"] += 1
                        sn = int(h.get("season_num") or 0)
                        by_c[cl]["last_season"] = max(by_c[cl]["last_season"], sn)
                    h_rows = sorted(
                        [
                            (cl, d["prva"], d["cup"], d["vtora"], d["total"], d["last_season"])
                            for cl, d in by_c.items()
                        ],
                        key=lambda t: (-t[4], -t[1], -t[2], -t[3], t[5] if t[5] > 0 else 9999, t[0]),
                    )
                    ranks = _min_rank_desc([t[4] for t in h_rows])
                    trs = []
                    for rk, (cl, pr_n, cp_n, vt_n, tot_n, _) in zip(ranks, h_rows):
                        trs.append(
                            "<tr>"
                            f'<td class="rec-rank">{rk}</td>'
                            f'<td class="rec-main">{_rec_club_link(cl)}</td>'
                            f'<td class="rec-num">{pr_n if pr_n > 0 else "\u2013"}</td>'
                            f'<td class="rec-num">{cp_n if cp_n > 0 else "\u2013"}</td>'
                            f'<td class="rec-num">{vt_n if vt_n > 0 else "\u2013"}</td>'
                            f'<td class="rec-val">{tot_n}</td>'
                            "</tr>"
                        )
                    honours_block = _rec_box(
                        "records_honours_title",
                        '<div class="table-scroll-wrapper"><table class="records-table">'
                        "<thead><tr>"
                        '<th class="rec-rank">#</th>'
                        f'<th>{t_html(ctx, "records_col_club")}</th>'
                        f'<th class="rec-num">{t_html(ctx, "records_col_first_league")}</th>'
                        f'<th class="rec-num">{t_html(ctx, "records_col_cup")}</th>'
                        f'<th class="rec-num">{t_html(ctx, "records_col_second_league")}</th>'
                        f'<th class="rec-val">{t_html(ctx, "records_col_total")}</th>'
                        f'</tr></thead><tbody>{"".join(trs)}</tbody></table></div>',
                    )
            else:
                h_sub = [h for h in rec_honours_raw if h.get("trophy_type") == scope_key]
                if h_sub:
                    h_sub.sort(key=lambda h: (int(h.get("season_num") or 0), str(h.get("season_lbl") or "")))
                    seasons_by_c: dict[str, list[str]] = defaultdict(list)
                    last_sn_by_c: dict[str, int] = defaultdict(int)
                    for h in h_sub:
                        cl = str(h["club_canon"])
                        seasons_by_c[cl].append(str(h.get("season_lbl") or ""))
                        sn = int(h.get("season_num") or 0)
                        last_sn_by_c[cl] = max(last_sn_by_c[cl], sn)
                    h_rows2 = sorted(
                        [
                            (cl, len(sl), ", ".join(sl), last_sn_by_c[cl])
                            for cl, sl in seasons_by_c.items()
                        ],
                        key=lambda t: (-t[1], t[3] if t[3] > 0 else 9999, t[0]),
                    )
                    ranks2 = _min_rank_desc([t[1] for t in h_rows2])
                    trs2 = []
                    for rk, (cl, cnt, stxt, _) in zip(ranks2, h_rows2):
                        trs2.append(
                            "<tr>"
                            f'<td class="rec-rank">{rk}</td>'
                            f'<td class="rec-main">{_rec_club_link(cl)}</td>'
                            f'<td class="rec-sub" style="display:table-cell;">{escape_html_text(stxt)}</td>'
                            f'<td class="rec-val">{cnt}</td>'
                            "</tr>"
                        )
                    honours_block = _rec_box(
                        "records_honours_title",
                        '<div class="table-scroll-wrapper"><table class="records-table">'
                        "<thead><tr>"
                        '<th class="rec-rank">#</th>'
                        f'<th>{t_html(ctx, "records_col_club")}</th>'
                        f'<th>{t_html(ctx, "records_col_seasons")}</th>'
                        f'<th class="rec-val">{t_html(ctx, "records_col_titles")}</th>'
                        f'</tr></thead><tbody>{"".join(trs2)}</tbody></table></div>',
                    )

        # --- 2. INDIVIDUAL PLAYER RECORDS ---
        club_counts_by_p: dict[str, Counter[str]] = defaultdict(Counter)
        club_era_names_by_p: dict[tuple[str, str], set[str]] = defaultdict(set)
        apps_club_by_p_match: dict[tuple[str, str], str] = {}
        apps_mids_by_p: dict[str, set[str]] = defaultdict(set)
        last_app_date_by_p: dict[str, dt.date] = {}
        mins_by_p: dict[str, float] = defaultdict(float)

        for ap in ctx.pipe.apariciones_df:
            mid = ap.get("id_partido")
            pid = ap.get("id")
            if mid is None or pid is None:
                continue
            mid_s = str(mid)
            if mid_s not in scope_ids_clean:
                continue
            pid_s = str(pid)
            if pid_s in rec_skip_players:
                continue
            apps_mids_by_p[pid_s].add(mid_s)
            m_ref_ap = p_clean_by_id.get(mid_s)
            f_ap = m_ref_ap.get("fecha_date") if m_ref_ap is not None else None
            if f_ap is not None and (pid_s not in last_app_date_by_p or f_ap > last_app_date_by_p[pid_s]):
                last_app_date_by_p[pid_s] = f_ap
            m_val = ap.get("minutos_jugados")
            if m_val is not None:
                mins_by_p[pid_s] += float(m_val)
            eq = ap.get("equipo")
            if eq:
                raw_eq = str(eq).strip()
                ec = resolver_club_canonico(raw_eq, continuity)
                if ec:
                    club_counts_by_p[pid_s][ec] += 1
                    club_era_names_by_p[(pid_s, ec)].add(raw_eq)
                    apps_club_by_p_match[(pid_s, mid_s)] = raw_eq

        goals_by_p: Counter[str] = Counter()
        last_goal_date_by_p: dict[str, dt.date] = {}
        last_goal_date_by_p_comp: dict[tuple[str, str], dt.date] = {}
        goal_clubs_by_p: dict[str, Counter[str]] = defaultdict(Counter)
        goal_era_names_by_p: dict[tuple[str, str], set[str]] = defaultdict(set)
        goal_clubs_by_p_comp: dict[tuple[str, str], Counter[str]] = defaultdict(Counter)
        goal_era_names_by_p_comp: dict[tuple[str, str, str], set[str]] = defaultdict(set)
        goals_by_p_match: Counter[tuple[str, str]] = Counter()
        for g in ctx.pipe.goles_df_unificado:
            if g.get("tipo") != "Normal":
                continue
            mid = g.get("id_partido")
            pid = g.get("id")
            if mid is None or pid is None:
                continue
            mid_s = str(mid)
            if mid_s not in scope_ids_clean:
                continue
            pid_s = str(pid)
            if pid_s in rec_skip_players:
                continue
            goals_by_p[pid_s] += 1
            goals_by_p_match[(pid_s, mid_s)] += 1
            m_ref = p_clean_by_id.get(mid_s)
            m_cid = str(m_ref.get("competicion_id") or "") if m_ref is not None else ""
            f_g = m_ref.get("fecha_date") if m_ref is not None else None
            if f_g is not None:
                if pid_s not in last_goal_date_by_p or f_g > last_goal_date_by_p[pid_s]:
                    last_goal_date_by_p[pid_s] = f_g
                if m_cid and ((pid_s, m_cid) not in last_goal_date_by_p_comp or f_g > last_goal_date_by_p_comp[(pid_s, m_cid)]):
                    last_goal_date_by_p_comp[(pid_s, m_cid)] = f_g
            g_eq = g.get("equipo_jugadora") or g.get("equipo_acreditado") or apps_club_by_p_match.get((pid_s, mid_s))
            if g_eq:
                raw_g_eq = str(g_eq).strip()
                ec = resolver_club_canonico(raw_g_eq, continuity)
                if ec:
                    goal_clubs_by_p[pid_s][ec] += 1
                    goal_era_names_by_p[(pid_s, ec)].add(raw_g_eq)
                    if m_cid:
                        goal_clubs_by_p_comp[(pid_s, m_cid)][ec] += 1
                        goal_era_names_by_p_comp[(pid_s, m_cid, ec)].add(raw_g_eq)

        def _ordered_era_clubs(
            ctr: Counter[str],
            era_lookup: Any,
        ) -> list[tuple[str, str]]:
            out_pairs: list[tuple[str, str]] = []
            for canon_cl, _cnt in sorted(ctr.items(), key=lambda kv: (-kv[1], kv[0])):
                used = list(era_lookup(canon_cl))
                display_cl = ordenar_nombres_club_cronologico(ctx, used, canon_cl)[-1] if used else canon_cl
                out_pairs.append((canon_cl, display_cl))
            return out_pairs

        # 2a. All-time top scorers (earliest to reach total ranks first on ties)
        top_sc_rows: list[tuple[int, int | None, dt.date | None, str, str, dict[str, Any]]] = []
        for pid_s, g_cnt in goals_by_p.items():
            pl = ctx.player_by_id.get(pid_s)
            if pl is None or not pl.get("PlayerName_mk"):
                continue
            played_v = len(apps_mids_by_p[pid_s]) if pid_s in apps_mids_by_p else None
            top_sc_rows.append(
                (g_cnt, played_v, last_goal_date_by_p.get(pid_s), str(pl["PlayerName_mk"]), pid_s, pl)
            )
        top_sc_rows.sort(
            key=lambda t: (-t[0], _date_asc_key(t[2]), (1, 0) if t[1] is None else (0, t[1]), t[3])
        )
        top_sc_rows = top_sc_rows[:10]
        if not top_sc_rows:
            box_top_scorers = _rec_box("records_top_scorers", f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>')
        else:
            rks = _min_rank_desc([t[0] for t in top_sc_rows])
            trs_sc = []
            for rk, (g_cnt, played_v, _, _, pid_s, pl) in zip(rks, top_sc_rows):
                g_ctr = goal_clubs_by_p.get(pid_s)
                if g_ctr:
                    clubs_sc = _ordered_era_clubs(
                        g_ctr,
                        lambda c, p=pid_s: goal_era_names_by_p.get((p, c), set()),
                    )
                else:
                    clubs_sc = _ordered_era_clubs(
                        club_counts_by_p.get(pid_s, Counter()),
                        lambda c, p=pid_s: club_era_names_by_p.get((p, c), set()),
                    )
                crests_html = f'<span class="rec-sub">{_rec_club_crests(clubs_sc)}</span>' if clubs_sc else ""
                href_p = pjoin(CARPETAS["jugadoras"], f"{pid_s}.html")
                trs_sc.append(
                    "<tr>"
                    f'<td class="rec-rank">{rk}</td>'
                    f'<td class="rec-main"><a href="{escape_html_attr(href_p)}">{player_name_spans_from_row(ctx, pl)}</a>{crests_html}</td>'
                    f'<td class="rec-num">{played_v if played_v is not None else 0}</td>'
                    f'<td class="rec-val">{g_cnt}</td>'
                    "</tr>"
                )
            box_top_scorers = _rec_box(
                "records_top_scorers",
                '<table class="records-table"><thead><tr>'
                f'<th class="rec-rank">#</th><th>{t_html(ctx, "menu_players")}</th>'
                f'<th class="rec-num">{t_html(ctx, "records_col_matches")}</th>'
                f'<th class="rec-val">{t_html(ctx, "records_col_goals")}</th>'
                f'</tr></thead><tbody>{"".join(trs_sc)}</tbody></table>',
            )

        # 2b. Most appearances (earliest to reach count ranks first on ties)
        most_apps_rows: list[tuple[int, float, dt.date | None, str, str, dict[str, Any]]] = []
        for pid_s, mids in apps_mids_by_p.items():
            pl = ctx.player_by_id.get(pid_s)
            if pl is None or not pl.get("PlayerName_mk"):
                continue
            most_apps_rows.append(
                (len(mids), mins_by_p.get(pid_s, 0.0), last_app_date_by_p.get(pid_s), str(pl["PlayerName_mk"]), pid_s, pl)
            )
        most_apps_rows.sort(key=lambda t: (-t[0], _date_asc_key(t[2]), -t[1], t[3]))
        most_apps_rows = most_apps_rows[:10]
        if not most_apps_rows:
            box_most_apps = _rec_box("records_most_apps", f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>')
        else:
            rks = _min_rank_desc([t[0] for t in most_apps_rows])
            trs_ap = []
            for rk, (p_cnt, m_tot, _, _, pid_s, pl) in zip(rks, most_apps_rows):
                clubs_ap = _ordered_era_clubs(
                    club_counts_by_p.get(pid_s, Counter()),
                    lambda c, p=pid_s: club_era_names_by_p.get((p, c), set()),
                )
                crests_html = f'<span class="rec-sub">{_rec_club_crests(clubs_ap)}</span>' if clubs_ap else ""
                href_p = pjoin(CARPETAS["jugadoras"], f"{pid_s}.html")
                trs_ap.append(
                    "<tr>"
                    f'<td class="rec-rank">{rk}</td>'
                    f'<td class="rec-main"><a href="{escape_html_attr(href_p)}">{player_name_spans_from_row(ctx, pl)}</a>{crests_html}</td>'
                    f'<td class="rec-num">{escape_html_text(_fmt_minutes_spaced(m_tot))}</td>'
                    f'<td class="rec-val">{p_cnt}</td>'
                    "</tr>"
                )
            box_most_apps = _rec_box(
                "records_most_apps",
                '<table class="records-table"><thead><tr>'
                f'<th class="rec-rank">#</th><th>{t_html(ctx, "menu_players")}</th>'
                f'<th class="rec-num">{t_html(ctx, "player_mins")}</th>'
                f'<th class="rec-val">{t_html(ctx, "records_col_matches")}</th>'
                f'</tr></thead><tbody>{"".join(trs_ap)}</tbody></table>',
            )

        # 2c. Most goals in a single season (earliest season / date first on ties)
        best_season_rows: list[tuple[int, str, dt.date | None, str, dict[str, Any], dict[str, Any], dict[str, Any]]] = []
        for cid in scope_comp_ids:
            comp_ref = ctx.comp_by_id.get(cid)
            if comp_ref is None:
                continue
            for sr in ctx.scorers_by_comp_id.get(cid, ()):
                pid_s = str(sr["id"])
                if pid_s in rec_skip_players:
                    continue
                g_v = int(sr.get("Goals") or 0)
                if g_v <= 0:
                    continue
                pl = ctx.player_by_id.get(pid_s)
                if pl is None or not pl.get("PlayerName_mk"):
                    continue
                ct = str(sr.get("competicion_temporada") or "")
                best_season_rows.append(
                    (g_v, ct, last_goal_date_by_p_comp.get((pid_s, cid)), str(pl["PlayerName_mk"]), sr, pl, comp_ref)
                )
        best_season_rows.sort(key=lambda t: (-t[0], t[1], _date_asc_key(t[2]), t[3]))
        best_season_rows = best_season_rows[:10]
        if not best_season_rows:
            box_best_season = _rec_box("records_best_season_scorers", f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>')
        else:
            rks = _min_rank_desc([t[0] for t in best_season_rows])
            trs_bs = []
            for rk, (g_v, _, _, _, sr, pl, comp_ref) in zip(rks, best_season_rows):
                pid_sr = str(sr["id"])
                cid = str(sr["competicion_id"])
                c_href = pjoin(CARPETAS["competiciones"], f"{cid}.html")
                comp_link = f'<a href="{escape_html_attr(c_href)}">{comp_name_spans(ctx, comp_ref)}</a>'
                season_clubs = _ordered_era_clubs(
                    goal_clubs_by_p_comp.get((pid_sr, cid), Counter()),
                    lambda c, p=pid_sr, comp_i=cid: goal_era_names_by_p_comp.get((p, comp_i, c), set()),
                )
                if not season_clubs:
                    raw_tms = str(sr.get("TeamNames_mk") or sr.get("LastTeam_mk") or "")
                    seen_c: dict[str, set[str]] = defaultdict(set)
                    order_c: list[str] = []
                    for tok in (t.strip() for t in raw_tms.split("/")):
                        if tok:
                            ec = resolver_club_canonico(tok, continuity) or tok
                            if ec not in seen_c:
                                order_c.append(ec)
                            seen_c[ec].add(tok)
                    season_clubs = [
                        (ec, ordenar_nombres_club_cronologico(ctx, list(seen_c[ec]), ec)[-1])
                        for ec in order_c
                    ]
                sub_inner = (
                    f"{_rec_club_crests(season_clubs)}<span>\u00b7</span>{comp_link}"
                    if season_clubs
                    else comp_link
                )
                p_href = pjoin(CARPETAS["jugadoras"], f"{pid_sr}.html")
                trs_bs.append(
                    "<tr>"
                    f'<td class="rec-rank">{rk}</td>'
                    f'<td class="rec-main"><a href="{escape_html_attr(p_href)}">{player_name_spans_from_row(ctx, pl)}</a>'
                    f'<span class="rec-sub records-sub-with-crests">{sub_inner}</span></td>'
                    f'<td class="rec-val">{g_v}</td>'
                    "</tr>"
                )
            box_best_season = _rec_box(
                "records_best_season_scorers",
                '<table class="records-table"><thead><tr>'
                f'<th class="rec-rank">#</th><th>{t_html(ctx, "menu_players")}</th>'
                f'<th class="rec-val">{t_html(ctx, "records_col_goals")}</th>'
                f'</tr></thead><tbody>{"".join(trs_bs)}</tbody></table>',
            )

        # 2d. Most goals in a single match (>= 3)
        mg_rows: list[tuple[int, dt.date | None, str, str, dict[str, Any], dict[str, Any]]] = []
        for (pid_s, mid_s), g_cnt in goals_by_p_match.items():
            if g_cnt < 3:
                continue
            pl = ctx.player_by_id.get(pid_s)
            m = p_clean_by_id.get(mid_s)
            if pl is None or not pl.get("PlayerName_mk") or m is None or not m.get("local"):
                continue
            mg_rows.append((g_cnt, m.get("fecha_date"), str(pl["PlayerName_mk"]), pid_s, pl, m))
        mg_rows.sort(key=lambda t: (-t[0], _date_asc_key(t[1]), t[2]))
        mg_rows = mg_rows[:10]
        if not mg_rows:
            box_match_goals = _rec_box("records_most_goals_match", f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>')
        else:
            rks = _min_rank_desc([t[0] for t in mg_rows])
            trs_mg = []
            for rk, (g_cnt, _, _, pid_s, pl, m) in zip(rks, mg_rows):
                m_href = pjoin(CARPETAS["partidos"], f"{m['id_partido']}.html")
                p_href = pjoin(CARPETAS["jugadoras"], f"{pid_s}.html")
                score_s = f"{fmt_int(m['goles_local'])}-{fmt_int(m['goles_visitante'])}"
                fecha_suf = f" \u00b7 {escape_html_text(str(m['fecha']))}" if m.get("fecha") is not None else ""
                trs_mg.append(
                    "<tr>"
                    f'<td class="rec-rank">{rk}</td>'
                    f'<td class="rec-main"><a href="{escape_html_attr(p_href)}">{player_name_spans_from_row(ctx, pl)}</a>'
                    f'<span class="rec-sub"><a href="{escape_html_attr(m_href)}">'
                    f'{entity_name_spans(ctx, m["local"])} {escape_html_text(score_s)} {entity_name_spans(ctx, m["visitante"])}{fecha_suf}'
                    "</a></span></td>"
                    f'<td class="rec-val">{g_cnt}</td>'
                    "</tr>"
                )
            box_match_goals = _rec_box(
                "records_most_goals_match",
                '<table class="records-table"><thead><tr>'
                f'<th class="rec-rank">#</th><th>{t_html(ctx, "menu_players")}</th>'
                f'<th class="rec-val">{t_html(ctx, "records_col_goals")}</th>'
                f'</tr></thead><tbody>{"".join(trs_mg)}</tbody></table>',
            )

        # --- 3. CLUB & MATCH RECORDS ---
        def _render_match_rec_table(rows_m: list[tuple[int, dict[str, Any]]], val_col: str) -> str:
            if not rows_m:
                return f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>'
            hdr_val = t_html(ctx, "standings_gd") if val_col == "diff" else t_html(ctx, "records_col_goals")
            rks_m = _min_rank_desc([v for v, _ in rows_m])
            trs_m = []
            for rk, (val_i, m) in zip(rks_m, rows_m):
                m_href = pjoin(CARPETAS["partidos"], f"{m['id_partido']}.html")
                score_s = f"{fmt_int(m['goles_local'])}-{fmt_int(m['goles_visitante'])}"
                val_txt = f"+{val_i}" if val_col == "diff" else str(val_i)
                cid = m.get("competicion_id")
                comp_lbl = comp_name_spans(ctx, m) if cid else escape_html_text(str(m.get("competicion_nombre") or ""))
                fecha_suf = f" \u00b7 {escape_html_text(str(m['fecha']))}" if m.get("fecha") is not None else ""
                trs_m.append(
                    "<tr>"
                    f'<td class="rec-rank">{rk}</td>'
                    '<td class="rec-main">'
                    f'<a href="{escape_html_attr(m_href)}" class="records-score-line">'
                    f'{entity_name_spans(ctx, m["local"])}'
                    f'<span class="records-score-num">{escape_html_text(score_s)}</span>'
                    f'{entity_name_spans(ctx, m["visitante"])}</a>'
                    f'<span class="rec-sub">{comp_lbl}{fecha_suf}</span>'
                    "</td>"
                    f'<td class="rec-val">{escape_html_text(val_txt)}</td>'
                    "</tr>"
                )
            return (
                '<table class="records-table"><thead><tr>'
                f'<th class="rec-rank">#</th><th>{t_html(ctx, "match_header_match")}</th>'
                f'<th class="rec-val">{hdr_val}</th>'
                f'</tr></thead><tbody>{"".join(trs_m)}</tbody></table>'
            )

        bw_cands = [
            (int(abs(float(m["goles_local"]) - float(m["goles_visitante"]))), int(float(m["goles_local"]) + float(m["goles_visitante"])), m)
            for m in p_clean
            if abs(float(m["goles_local"]) - float(m["goles_visitante"])) > 0
        ]
        bw_cands.sort(key=lambda t: (-t[0], -t[1], _date_asc_key(t[2].get("fecha_date"))))
        box_biggest_wins = _rec_box("records_biggest_wins", _render_match_rec_table([(t[0], t[2]) for t in bw_cands[:8]], "diff"))

        hs_cands = [
            (int(float(m["goles_local"]) + float(m["goles_visitante"])), m)
            for m in p_clean
            if (float(m["goles_local"]) + float(m["goles_visitante"])) > 0
        ]
        hs_cands.sort(key=lambda t: (-t[0], _date_asc_key(t[1].get("fecha_date"))))
        box_highest_scoring = _rec_box("records_highest_scoring", _render_match_rec_table(hs_cands[:8], "tot"))

        def _render_streak_table(rows_s: list[dict[str, Any]]) -> str:
            if not rows_s:
                return f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>'
            rks_s = _min_rank_desc([int(r["streak"]) for r in rows_s])
            trs_s = []
            for rk, r in zip(rks_s, rows_s):
                trs_s.append(
                    "<tr>"
                    f'<td class="rec-rank">{rk}</td>'
                    f'<td class="rec-main">{_rec_club_link(str(r["club"]))}</td>'
                    f'<td class="rec-sub" style="display:table-cell;">{escape_html_text(str(r["period"]))}</td>'
                    f'<td class="rec-val">{int(r["streak"])}</td>'
                    "</tr>"
                )
            return (
                '<table class="records-table"><thead><tr>'
                f'<th class="rec-rank">#</th><th>{t_html(ctx, "records_col_club")}</th>'
                f'<th>{t_html(ctx, "records_col_period")}</th>'
                f'<th class="rec-val">{t_html(ctx, "records_col_streak")}</th>'
                f'</tr></thead><tbody>{"".join(trs_s)}</tbody></table>'
            )

        box_win_streaks = _rec_box("records_win_streaks", _render_streak_table(rec_compute_streaks(p_scope, "win", 8)))
        box_unbeaten_streaks = _rec_box("records_unbeaten_streaks", _render_streak_table(rec_compute_streaks(p_scope, "unbeaten", 8)))

        # --- 4. COACHES, REFEREES & STADIUMS (earliest to reach count first on ties) ---
        def _last_match_date(mids: set[str]) -> dt.date | None:
            dates = [
                f_dt
                for mid_s in mids
                if (m_r := p_clean_by_id.get(mid_s)) is not None and (f_dt := m_r.get("fecha_date")) is not None
            ]
            return max(dates) if dates else None

        coach_mids: dict[str, set[str]] = defaultdict(set)
        for st in ctx.pipe.staff_df:
            mid = st.get("id_partido")
            nm = st.get("nombre")
            if (
                mid is not None
                and str(mid) in scope_ids_clean
                and st.get("rol") == "head_coach"
                and nm
                and str(nm).strip()
                and str(nm) not in rec_skip_staff
            ):
                coach_mids[str(nm)].add(str(mid))
        coaches_top = [
            (cnt, nm)
            for cnt, _, nm in sorted(
                [(len(ms), _date_asc_key(_last_match_date(ms)), nm) for nm, ms in coach_mids.items()],
                key=lambda t: (-t[0], t[1], t[2]),
            )[:8]
        ]

        ref_mids: dict[str, set[str]] = defaultdict(set)
        for a in ctx.pipe.arbitros_df:
            mid = a.get("id_partido")
            nm = a.get("ime")
            if (
                mid is not None
                and str(mid) in scope_ids_clean
                and a.get("uloga") == "referee_main"
                and nm
                and str(nm).strip()
                and (generar_id_seguro(str(nm), mapa_lat) or "") not in rec_skip_refs
            ):
                ref_mids[str(nm)].add(str(mid))
        refs_top = [
            (cnt, nm)
            for cnt, _, nm in sorted(
                [(len(ms), _date_asc_key(_last_match_date(ms)), nm) for nm, ms in ref_mids.items()],
                key=lambda t: (-t[0], t[1], t[2]),
            )[:8]
        ]

        stad_mids: dict[str, set[str]] = defaultdict(set)
        for e in ctx.pipe.estadios_df:
            mid = e.get("id_partido")
            nm = e.get("estadio")
            if (
                mid is not None
                and str(mid) in scope_ids_clean
                and nm
                and str(nm).strip()
                and str(nm).strip().upper() != "NA"
                and (generar_id_seguro(str(nm), mapa_lat) or "") not in rec_skip_stads
            ):
                stad_mids[str(nm)].add(str(mid))
        stads_top = [
            (cnt, nm)
            for cnt, _, nm in sorted(
                [(len(ms), _date_asc_key(_last_match_date(ms)), nm) for nm, ms in stad_mids.items()],
                key=lambda t: (-t[0], t[1], t[2]),
            )[:8]
        ]

        def _render_ent_table(rows_e: list[tuple[int, str]], folder: str) -> str:
            if not rows_e:
                return f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>'
            rks_e = _min_rank_desc([n for n, _ in rows_e])
            trs_e = []
            for rk, (cnt, nm) in zip(rks_e, rows_e):
                href = pjoin(folder, f"{generar_id_seguro(nm, mapa_lat) or ''}.html")
                trs_e.append(
                    "<tr>"
                    f'<td class="rec-rank">{rk}</td>'
                    f'<td class="rec-main"><a href="{escape_html_attr(href)}">{entity_name_spans(ctx, nm)}</a></td>'
                    f'<td class="rec-val">{cnt}</td>'
                    "</tr>"
                )
            return (
                '<table class="records-table"><thead><tr>'
                f'<th class="rec-rank">#</th><th></th><th class="rec-val">{t_html(ctx, "records_col_matches")}</th>'
                f'</tr></thead><tbody>{"".join(trs_e)}</tbody></table>'
            )

        box_coaches = _rec_box("records_top_coaches", _render_ent_table(coaches_top, CARPETAS["staff"]))
        box_refs = _rec_box("records_top_referees", _render_ent_table(refs_top, CARPETAS["arbitros"]))
        box_stads = _rec_box("records_top_stadiums", _render_ent_table(stads_top, CARPETAS["estadios"]))

        return (
            f"{honours_block}"
            f'<h3 class="records-section-title">{t_html(ctx, "records_section_players")}</h3>'
            f'<div class="records-grid">{box_top_scorers}{box_most_apps}{box_best_season}{box_match_goals}</div>'
            f'<h3 class="records-section-title">{t_html(ctx, "records_section_matches_clubs")}</h3>'
            f'<div class="records-grid">{box_biggest_wins}{box_highest_scoring}{box_win_streaks}{box_unbeaten_streaks}</div>'
            f'<h3 class="records-section-title">{t_html(ctx, "records_section_officials")}</h3>'
            f'<div class="records-grid records-grid--three">{box_coaches}{box_refs}{box_stads}</div>'
        )

    def _build_nt_scope_panel() -> str:
        nt_base = ctx.stats.rec_nt_partidos_base
        if not nt_base:
            return f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>'

        nt_clean = [p for p in nt_base if bool(p.get("is_clean_played"))]
        nt_clean_ids = {str(p["id_partido"]) for p in nt_clean}
        nt_clean_by_id = {str(p["id_partido"]): p for p in nt_clean}

        # Last appearance / goal date per (pid, cat) and overall for earliest-to-reach tie-breaking
        last_app_all: dict[str, dt.date] = {}
        last_app_sen: dict[str, dt.date] = {}
        for ap in ctx.pipe.apariciones_df:
            if ap.get("is_foreign_opponent") or ap.get("equipo") != MAKEDONIJA_MK:
                continue
            mid_s = str(ap.get("id_partido") or "")
            m_r = nt_clean_by_id.get(mid_s)
            if m_r is None:
                continue
            pid_s = str(ap.get("id") or "")
            if not pid_s or pid_s in rec_skip_players:
                continue
            if ap.get("minutos_jugados") is None or float(ap["minutos_jugados"]) <= 0:
                continue
            f_d = m_r.get("fecha_date")
            if f_d is not None:
                if pid_s not in last_app_all or f_d > last_app_all[pid_s]:
                    last_app_all[pid_s] = f_d
                if str(m_r.get("categoria") or "A") == "A" and (pid_s not in last_app_sen or f_d > last_app_sen[pid_s]):
                    last_app_sen[pid_s] = f_d

        last_goal_all: dict[str, dt.date] = {}
        last_goal_sen: dict[str, dt.date] = {}
        nt_goals_by_pm: Counter[tuple[str, str]] = Counter()
        for g in ctx.pipe.goles_df_unificado:
            if g.get("tipo") != "Normal" or g.get("id") is None:
                continue
            mid_s = str(g.get("id_partido") or "")
            m_r = nt_clean_by_id.get(mid_s)
            if m_r is None:
                continue
            pid_s = str(g["id"])
            if pid_s in rec_skip_players or pid_s not in ctx.player_by_id:
                continue
            nt_goals_by_pm[(pid_s, mid_s)] += 1
            f_d = m_r.get("fecha_date")
            if f_d is not None:
                if pid_s not in last_goal_all or f_d > last_goal_all[pid_s]:
                    last_goal_all[pid_s] = f_d
                if str(m_r.get("categoria") or "A") == "A" and (pid_s not in last_goal_sen or f_d > last_goal_sen[pid_s]):
                    last_goal_sen[pid_s] = f_d

        def _render_nt_player_box(
            title_key: str,
            rows_in: list[tuple[int, dt.date | None, str, str, str]],
            val_hdr_key: str,
        ) -> str:
            if not rows_in:
                return _rec_box(title_key, f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>')
            rks = _min_rank_desc([t[0] for t in rows_in])
            trs_p: list[str] = []
            for rk, (val_i, _, _, pid_s, sub_txt) in zip(rks, rows_in):
                pl = ctx.player_by_id.get(pid_s)
                p_href = pjoin(CARPETAS["jugadoras"], f"{pid_s}.html")
                sub_el = f'<span class="rec-sub">{sub_txt}</span>' if sub_txt else ""
                trs_p.append(
                    "<tr>"
                    f'<td class="rec-rank">{rk}</td>'
                    f'<td class="rec-main"><a href="{escape_html_attr(p_href)}">{player_name_spans_from_row(ctx, pl or {"id": pid_s})}</a>{sub_el}</td>'
                    f'<td class="rec-val">{val_i}</td>'
                    "</tr>"
                )
            return _rec_box(
                title_key,
                '<table class="records-table"><thead><tr>'
                f'<th class="rec-rank">#</th><th>{t_html(ctx, "menu_players")}</th>'
                f'<th class="rec-val">{t_html(ctx, val_hdr_key)}</th>'
                f'</tr></thead><tbody>{"".join(trs_p)}</tbody></table>',
            )

        # Senior A caps & scorers
        sen_rows = [r for r in ctx.stats.national_team_career_by_category_df if str(r.get("categoria") or "") == "A"]
        sen_caps = sorted(
            [
                (
                    int(r["Played"]),
                    last_app_sen.get(str(r["id"])),
                    str((ctx.player_by_id.get(str(r["id"])) or {}).get("PlayerName_mk") or r["id"]),
                    str(r["id"]),
                    f"{_fmt_minutes_spaced(r.get('Minutes'))} min",
                )
                for r in sen_rows
                if int(r.get("Played") or 0) > 0 and str(r["id"]) in ctx.player_by_id
            ],
            key=lambda t: (-t[0], _date_asc_key(t[1]), t[2]),
        )[:10]
        sen_scorers = sorted(
            [
                (
                    int(r["Goals"]),
                    last_goal_sen.get(str(r["id"])),
                    str((ctx.player_by_id.get(str(r["id"])) or {}).get("PlayerName_mk") or r["id"]),
                    str(r["id"]),
                    f"{int(r.get('Played') or 0)} {t_html(ctx, 'player_apps_short')}",
                )
                for r in sen_rows
                if int(r.get("Goals") or 0) > 0 and str(r["id"]) in ctx.player_by_id
            ],
            key=lambda t: (-t[0], _date_asc_key(t[1]), t[2]),
        )[:10]

        # All-categories caps & scorers
        all_caps = sorted(
            [
                (
                    int(r["Played"]),
                    last_app_all.get(str(r["id"])),
                    str((ctx.player_by_id.get(str(r["id"])) or {}).get("PlayerName_mk") or r["id"]),
                    str(r["id"]),
                    f"{_fmt_minutes_spaced(r.get('Minutes'))} min",
                )
                for r in ctx.stats.national_team_career_summary_df
                if int(r.get("Played") or 0) > 0 and str(r["id"]) in ctx.player_by_id
            ],
            key=lambda t: (-t[0], _date_asc_key(t[1]), t[2]),
        )[:10]
        all_scorers = sorted(
            [
                (
                    int(r["Goals"]),
                    last_goal_all.get(str(r["id"])),
                    str((ctx.player_by_id.get(str(r["id"])) or {}).get("PlayerName_mk") or r["id"]),
                    str(r["id"]),
                    f"{int(r.get('Played') or 0)} {t_html(ctx, 'player_apps_short')}",
                )
                for r in ctx.stats.national_team_career_summary_df
                if int(r.get("Goals") or 0) > 0 and str(r["id"]) in ctx.player_by_id
            ],
            key=lambda t: (-t[0], _date_asc_key(t[1]), t[2]),
        )[:10]

        box_sen_caps = _render_nt_player_box("records_nt_senior_caps", sen_caps, "records_col_matches")
        box_sen_scorers = _render_nt_player_box("records_nt_senior_scorers", sen_scorers, "records_col_goals")
        box_all_caps = _render_nt_player_box("records_nt_all_caps", all_caps, "records_col_matches")
        box_all_scorers = _render_nt_player_box("records_nt_all_scorers", all_scorers, "records_col_goals")

        # Most goals in a single NT match (>= 2)
        nt_mg_rows = []
        for (pid_s, mid_s), g_cnt in nt_goals_by_pm.items():
            if g_cnt < 2:
                continue
            pl = ctx.player_by_id.get(pid_s)
            m = nt_clean_by_id.get(mid_s)
            if pl is None or m is None:
                continue
            nt_mg_rows.append((g_cnt, m.get("fecha_date"), str(pl.get("PlayerName_mk") or pid_s), pid_s, pl, m))
        nt_mg_rows.sort(key=lambda t: (-t[0], _date_asc_key(t[1]), t[2]))
        nt_mg_rows = nt_mg_rows[:10]
        if not nt_mg_rows:
            box_nt_mg = _rec_box("records_most_goals_match", f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>')
        else:
            rks_mg = _min_rank_desc([t[0] for t in nt_mg_rows])
            trs_mg = []
            for rk, (g_cnt, _, _, pid_s, pl, m) in zip(rks_mg, nt_mg_rows):
                m_href = pjoin(CARPETAS["partidos"], f"{m['id_partido']}.html")
                p_href = pjoin(CARPETAS["jugadoras"], f"{pid_s}.html")
                score_s = f"{fmt_int(m['goles_local'])}-{fmt_int(m['goles_visitante'])}"
                fecha_suf = f" \u00b7 {escape_html_text(str(m['fecha']))}" if m.get("fecha") else ""
                trs_mg.append(
                    "<tr>"
                    f'<td class="rec-rank">{rk}</td>'
                    f'<td class="rec-main"><a href="{escape_html_attr(p_href)}">{player_name_spans_from_row(ctx, pl)}</a>'
                    f'<span class="rec-sub"><a href="{escape_html_attr(m_href)}">'
                    f'{escape_html_text(str(m.get("categoria") or "A"))} \u00b7 '
                    f'{entity_name_spans(ctx, m["local"])} {escape_html_text(score_s)} {entity_name_spans(ctx, m["visitante"])}{fecha_suf}'
                    "</a></span></td>"
                    f'<td class="rec-val">{g_cnt}</td>'
                    "</tr>"
                )
            box_nt_mg = _rec_box(
                "records_most_goals_match",
                '<table class="records-table"><thead><tr>'
                f'<th class="rec-rank">#</th><th>{t_html(ctx, "menu_players")}</th>'
                f'<th class="rec-val">{t_html(ctx, "records_col_goals")}</th>'
                f'</tr></thead><tbody>{"".join(trs_mg)}</tbody></table>',
            )

        # Biggest Macedonia NT wins & highest-scoring matches
        def _render_nt_match_table(rows_m: list[tuple[int, dict[str, Any]]], val_col: str) -> str:
            if not rows_m:
                return f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>'
            hdr_val = t_html(ctx, "standings_gd") if val_col == "diff" else t_html(ctx, "records_col_goals")
            rks_m = _min_rank_desc([v for v, _ in rows_m])
            trs_m = []
            for rk, (val_i, m) in zip(rks_m, rows_m):
                m_href = pjoin(CARPETAS["partidos"], f"{m['id_partido']}.html")
                score_s = f"{fmt_int(m['goles_local'])}-{fmt_int(m['goles_visitante'])}"
                val_txt = f"+{val_i}" if val_col == "diff" else str(val_i)
                fecha_suf = f" \u00b7 {escape_html_text(str(m['fecha']))}" if m.get("fecha") else ""
                trs_m.append(
                    "<tr>"
                    f'<td class="rec-rank">{rk}</td>'
                    '<td class="rec-main">'
                    f'<a href="{escape_html_attr(m_href)}" class="records-score-line">'
                    f'{get_logo_tag(ctx, m["local"], css_class="mini-logo", width=16, height=16)}'
                    f'{entity_name_spans(ctx, m["local"])}'
                    f'<span class="records-score-num">{escape_html_text(score_s)}</span>'
                    f'{entity_name_spans(ctx, m["visitante"])}'
                    f'{get_logo_tag(ctx, m["visitante"], css_class="mini-logo", width=16, height=16)}</a>'
                    f'<span class="rec-sub">{escape_html_text(str(m.get("categoria") or "A"))} \u00b7 {nt_tournament_spans(ctx, m)}{fecha_suf}</span>'
                    "</td>"
                    f'<td class="rec-val">{escape_html_text(val_txt)}</td>'
                    "</tr>"
                )
            return (
                '<table class="records-table"><thead><tr>'
                f'<th class="rec-rank">#</th><th>{t_html(ctx, "match_header_match")}</th>'
                f'<th class="rec-val">{hdr_val}</th>'
                f'</tr></thead><tbody>{"".join(trs_m)}</tbody></table>'
            )

        nt_bw = [
            (int(m["mk_gf"] - m["mk_ga"]), int(m["mk_gf"]), m)
            for m in nt_clean
            if m["mk_gf"] > m["mk_ga"]
        ]
        nt_bw.sort(key=lambda t: (-t[0], -t[1], _date_asc_key(t[2].get("fecha_date"))))
        box_nt_bw = _rec_box("records_biggest_wins", _render_nt_match_table([(t[0], t[2]) for t in nt_bw[:8]], "diff"))

        nt_hs = [
            (int(m["mk_gf"] + m["mk_ga"]), m)
            for m in nt_clean
            if (m["mk_gf"] + m["mk_ga"]) > 0
        ]
        nt_hs.sort(key=lambda t: (-t[0], _date_asc_key(t[1].get("fecha_date"))))
        box_nt_hs = _rec_box("records_highest_scoring", _render_nt_match_table(nt_hs[:8], "tot"))

        def _render_nt_streak_box(title_key: str, rows_s: list[dict[str, Any]]) -> str:
            if not rows_s:
                return _rec_box(title_key, f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>')
            rks_s = _min_rank_desc([int(r["streak"]) for r in rows_s])
            trs_s = []
            for rk, r in zip(rks_s, rows_s):
                trs_s.append(
                    "<tr>"
                    f'<td class="rec-rank">{rk}</td>'
                    f'<td class="rec-main"><span class="records-club-cell">'
                    f'{get_logo_tag(ctx, MAKEDONIJA_MK, css_class="mini-logo", width=16, height=16)}'
                    f'{nt_category_spans(ctx, str(r.get("categoria") or "A"))}</span></td>'
                    f'<td class="rec-sub" style="display:table-cell;">{escape_html_text(str(r["period"]))}</td>'
                    f'<td class="rec-val">{int(r["streak"])}</td>'
                    "</tr>"
                )
            return _rec_box(
                title_key,
                '<table class="records-table"><thead><tr>'
                f'<th class="rec-rank">#</th><th>{t_html(ctx, "category_header")}</th>'
                f'<th>{t_html(ctx, "records_col_period")}</th>'
                f'<th class="rec-val">{t_html(ctx, "records_col_streak")}</th>'
                f'</tr></thead><tbody>{"".join(trs_s)}</tbody></table>',
            )

        nt_str_w = compute_nt_streaks(nt_base, mode="win", top_n=8)
        nt_str_u = compute_nt_streaks(nt_base, mode="unbeaten", top_n=8)
        box_nt_win_s = _render_nt_streak_box("records_win_streaks", nt_str_w)
        box_nt_unb_s = _render_nt_streak_box("records_unbeaten_streaks", nt_str_u)

        # NT Head coaches
        nt_coach_mids: dict[str, set[str]] = defaultdict(set)
        nt_coach_cats: dict[str, set[str]] = defaultdict(set)
        for st in ctx.pipe.staff_df:
            mid = st.get("id_partido")
            nm = st.get("nombre")
            if (
                mid is not None
                and str(mid) in nt_clean_ids
                and st.get("equipo") == MAKEDONIJA_MK
                and st.get("rol") == "head_coach"
                and nm
                and str(nm).strip()
                and str(nm) not in rec_skip_staff
            ):
                nt_coach_mids[str(nm)].add(str(mid))
                nt_coach_cats[str(nm)].add(str(nt_clean_by_id[str(mid)].get("categoria") or "A"))

        def _nt_last_date(mids: set[str]) -> dt.date | None:
            ds = [nt_clean_by_id[m]["fecha_date"] for m in mids if m in nt_clean_by_id and nt_clean_by_id[m].get("fecha_date")]
            return max(ds) if ds else None

        nt_coaches_top = sorted(
            [(len(ms), _date_asc_key(_nt_last_date(ms)), nm) for nm, ms in nt_coach_mids.items()],
            key=lambda t: (-t[0], t[1], t[2]),
        )[:10]
        if not nt_coaches_top:
            box_nt_coaches = _rec_box("records_nt_coaches", f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>')
        else:
            rks_c = _min_rank_desc([t[0] for t in nt_coaches_top])
            trs_c = []
            for rk, (cnt, _, nm) in zip(rks_c, nt_coaches_top):
                href = pjoin(CARPETAS["staff"], f"{generar_id_seguro(nm, mapa_lat) or ''}.html")
                cats_lbl = ", ".join(sorted(nt_coach_cats[nm], key=nt_category_sort_rank))
                trs_c.append(
                    "<tr>"
                    f'<td class="rec-rank">{rk}</td>'
                    f'<td class="rec-main"><a href="{escape_html_attr(href)}">{entity_name_spans(ctx, nm)}</a>'
                    f'<span class="rec-sub">{escape_html_text(cats_lbl)}</span></td>'
                    f'<td class="rec-val">{cnt}</td>'
                    "</tr>"
                )
            box_nt_coaches = _rec_box(
                "records_nt_coaches",
                '<table class="records-table"><thead><tr>'
                f'<th class="rec-rank">#</th><th></th><th class="rec-val">{t_html(ctx, "records_col_matches")}</th>'
                f'</tr></thead><tbody>{"".join(trs_c)}</tbody></table>',
            )

        return (
            f'<h3 class="records-section-title">{t_html(ctx, "records_section_players")}</h3>'
            f'<div class="records-grid">{box_sen_caps}{box_sen_scorers}{box_all_caps}{box_all_scorers}</div>'
            f'<div class="records-grid" style="margin-top:16px;">{box_nt_mg}{box_nt_coaches}</div>'
            f'<h3 class="records-section-title">{t_html(ctx, "records_section_matches_clubs")}</h3>'
            f'<div class="records-grid">{box_nt_bw}{box_nt_hs}{box_nt_win_s}{box_nt_unb_s}</div>'
        )

    has_nt_records = bool(ctx.stats.rec_nt_partidos_base)
    nt_tab_btn = (
        f'<button type="button" class="seg-btn" data-standings-split="national">{t_html(ctx, "records_scope_national")}</button>'
        if has_nt_records
        else ""
    )
    nt_tab_panel = (
        f'<div class="standings-split-panel" data-split-panel="national">{_build_nt_scope_panel()}</div>'
        if has_nt_records
        else ""
    )

    contenido = (
        f'<h2>{t_html(ctx, "records_page_title")}</h2>'
        '<div class="standings-split-widget records-widget">'
        '<div class="records-toolbar">'
        '<div class="segmented-control standings-split-toggle" role="group">'
        f'<button type="button" class="seg-btn active" data-standings-split="prva">{t_html(ctx, "records_scope_prva")}</button>'
        f'<button type="button" class="seg-btn" data-standings-split="senior">{t_html(ctx, "records_scope_senior")}</button>'
        f'<button type="button" class="seg-btn" data-standings-split="youth">{t_html(ctx, "records_scope_youth")}</button>'
        f'<button type="button" class="seg-btn" data-standings-split="cadet">{t_html(ctx, "records_scope_cadet")}</button>'
        f"{nt_tab_btn}"
        "</div></div>"
        f'<div class="standings-split-panel active" data-split-panel="prva">{_build_scope_panel("prva")}</div>'
        f'<div class="standings-split-panel" data-split-panel="senior">{_build_scope_panel("senior")}</div>'
        f'<div class="standings-split-panel" data-split-panel="youth">{_build_scope_panel("youth")}</div>'
        f'<div class="standings-split-panel" data-split-panel="cadet">{_build_scope_panel("cadet")}</div>'
        f"{nt_tab_panel}"
        "</div>"
    )
    return crear_pagina_html(
        ctx,
        contenido,
        t_text(ctx, "site_title", "mk"),
        path_to_assets=".",
        current_page_id="records",
        title_by_lang=title_map_for_key(ctx, "records_page_title"),
        page_meta=meta_records(ctx),
    )
