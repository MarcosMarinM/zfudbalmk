"""Generator for records and honours page (rekordi.html)."""

from __future__ import annotations

import datetime as dt
from collections import Counter, defaultdict
from typing import Any

from ..dictionaries import resolver_club_canonico
from ..stats.records import rec_compute_streaks
from ..text.slug import generar_id_seguro
from .context import CARPETAS, SiteContext
from .escape import escape_html_attr, escape_html_text
from .helpers import (
    comp_name_spans,
    crear_pagina_html,
    entity_name_spans,
    fmt_int,
    get_logo_tag,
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

        # 2e. Longest player scoring streaks (>= 3 consecutive played matches in scope)
        p_streak_runs: list[
            tuple[int, dt.date | None, int, str, str, dict[str, Any], str, list[tuple[str, str]]]
        ] = []
        for pid_s, mids_set in apps_mids_by_p.items():
            if len(mids_set) < 3:
                continue
            pl = ctx.player_by_id.get(pid_s)
            if pl is None or not pl.get("PlayerName_mk"):
                continue
            ordered_mids = sorted(
                mids_set,
                key=lambda ms: (
                    _date_asc_key(p_clean_by_id[ms].get("fecha_date")),
                    int(p_clean_by_id[ms].get("season_num") or 0),
                    int(p_clean_by_id[ms].get("jornada_int") or 0),
                    int(ms) if ms.isdigit() else 0,
                ),
            )
            i_run = 0
            n_run = len(ordered_mids)
            while i_run < n_run:
                if goals_by_p_match.get((pid_s, ordered_mids[i_run]), 0) <= 0:
                    i_run += 1
                    continue
                j_run = i_run
                run_goals = 0
                run_club_cnt: Counter[str] = Counter()
                run_club_eras: dict[str, set[str]] = defaultdict(set)
                while j_run < n_run and goals_by_p_match.get((pid_s, ordered_mids[j_run]), 0) > 0:
                    ms_cur = ordered_mids[j_run]
                    run_goals += goals_by_p_match[(pid_s, ms_cur)]
                    raw_c = apps_club_by_p_match.get((pid_s, ms_cur))
                    if raw_c:
                        ec = resolver_club_canonico(raw_c, continuity) or raw_c
                        run_club_cnt[ec] += 1
                        run_club_eras[ec].add(raw_c)
                    j_run += 1
                run_len = j_run - i_run
                if run_len >= 3:
                    m_first = p_clean_by_id[ordered_mids[i_run]]
                    m_last = p_clean_by_id[ordered_mids[j_run - 1]]
                    s_st = str(m_first.get("competicion_temporada") or "")
                    s_en = str(m_last.get("competicion_temporada") or "")
                    per_s = s_st if s_st == s_en else f"{s_st}\u2013{s_en}"
                    run_clubs = _ordered_era_clubs(
                        run_club_cnt, lambda c, eras=run_club_eras: eras.get(c, set())
                    )
                    p_streak_runs.append(
                        (
                            run_len,
                            m_last.get("fecha_date"),
                            run_goals,
                            str(pl["PlayerName_mk"]),
                            pid_s,
                            pl,
                            per_s,
                            run_clubs,
                        )
                    )
                i_run = j_run

        p_streak_runs.sort(key=lambda t: (-t[0], _date_asc_key(t[1]), -t[2], t[3]))
        p_streak_runs = p_streak_runs[:10]
        if not p_streak_runs:
            box_player_streaks = _rec_box(
                "records_player_scoring_streaks", f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>'
            )
        else:
            rks_ps = _min_rank_desc([t[0] for t in p_streak_runs])
            trs_ps = []
            for rk, (r_len, _, r_g, _, pid_s, pl, per_s, r_clubs) in zip(rks_ps, p_streak_runs):
                p_href = pjoin(CARPETAS["jugadoras"], f"{pid_s}.html")
                sub_parts: list[str] = []
                if r_clubs:
                    sub_parts.append(_rec_club_crests(r_clubs))
                if per_s:
                    if sub_parts:
                        sub_parts.append("<span>\u00b7</span>")
                    sub_parts.append(f"<span>{escape_html_text(per_s)}</span>")
                sub_html = (
                    f'<span class="rec-sub records-sub-with-crests">{"".join(sub_parts)}</span>'
                    if sub_parts
                    else ""
                )
                trs_ps.append(
                    "<tr>"
                    f'<td class="rec-rank">{rk}</td>'
                    f'<td class="rec-main"><a href="{escape_html_attr(p_href)}">{player_name_spans_from_row(ctx, pl)}</a>{sub_html}</td>'
                    f'<td class="rec-num">{r_g}</td>'
                    f'<td class="rec-val">{r_len}</td>'
                    "</tr>"
                )
            box_player_streaks = _rec_box(
                "records_player_scoring_streaks",
                '<table class="records-table"><thead><tr>'
                f'<th class="rec-rank">#</th><th>{t_html(ctx, "menu_players")}</th>'
                f'<th class="rec-num">{t_html(ctx, "records_col_goals")}</th>'
                f'<th class="rec-val">{t_html(ctx, "records_col_streak")}</th>'
                f'</tr></thead><tbody>{"".join(trs_ps)}</tbody></table>',
            )

        # 2f. Most hat-tricks (matches with 3+ normal goals, earliest date to reach count wins ties)
        ht_counts: Counter[str] = Counter()
        ht_last_date: dict[str, dt.date] = {}
        ht_clubs: dict[str, Counter[str]] = defaultdict(Counter)
        ht_eras: dict[tuple[str, str], set[str]] = defaultdict(set)
        for (pid_s, mid_s), g_cnt in goals_by_p_match.items():
            if g_cnt < 3:
                continue
            m = p_clean_by_id.get(mid_s)
            if m is None:
                continue
            ht_counts[pid_s] += 1
            f_dt = m.get("fecha_date")
            if f_dt is not None and (pid_s not in ht_last_date or f_dt > ht_last_date[pid_s]):
                ht_last_date[pid_s] = f_dt
            raw_c = apps_club_by_p_match.get((pid_s, mid_s))
            if raw_c:
                ec = resolver_club_canonico(raw_c, continuity) or raw_c
                ht_clubs[pid_s][ec] += 1
                ht_eras[(pid_s, ec)].add(raw_c)

        ht_rows: list[tuple[int, dt.date | None, str, str, dict[str, Any]]] = []
        for pid_s, cnt_ht in ht_counts.items():
            pl = ctx.player_by_id.get(pid_s)
            if pl is None or not pl.get("PlayerName_mk"):
                continue
            ht_rows.append((cnt_ht, ht_last_date.get(pid_s), str(pl["PlayerName_mk"]), pid_s, pl))
        ht_rows.sort(key=lambda t: (-t[0], _date_asc_key(t[1]), t[2]))
        ht_rows = ht_rows[:10]
        if not ht_rows:
            box_hat_tricks = _rec_box(
                "records_hat_tricks", f'<p class="records-empty">{t_html(ctx, "records_no_data")}</p>'
            )
        else:
            rks_ht = _min_rank_desc([t[0] for t in ht_rows])
            trs_ht = []
            for rk, (cnt_ht, _, _, pid_s, pl) in zip(rks_ht, ht_rows):
                p_href = pjoin(CARPETAS["jugadoras"], f"{pid_s}.html")
                c_ht = _ordered_era_clubs(
                    ht_clubs.get(pid_s, Counter()),
                    lambda c, p=pid_s: ht_eras.get((p, c), set()),
                )
                crests_ht = f'<span class="rec-sub">{_rec_club_crests(c_ht)}</span>' if c_ht else ""
                trs_ht.append(
                    "<tr>"
                    f'<td class="rec-rank">{rk}</td>'
                    f'<td class="rec-main"><a href="{escape_html_attr(p_href)}">{player_name_spans_from_row(ctx, pl)}</a>{crests_ht}</td>'
                    f'<td class="rec-val">{cnt_ht}</td>'
                    "</tr>"
                )
            box_hat_tricks = _rec_box(
                "records_hat_tricks",
                '<table class="records-table"><thead><tr>'
                f'<th class="rec-rank">#</th><th>{t_html(ctx, "menu_players")}</th>'
                '<th class="rec-val">3+</th>'
                f'</tr></thead><tbody>{"".join(trs_ht)}</tbody></table>',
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
        box_scoring_streaks = _rec_box("records_scoring_streaks", _render_streak_table(rec_compute_streaks(p_clean, "scoring", 8)))
        box_clean_sheet_streaks = _rec_box("records_clean_sheet_streaks", _render_streak_table(rec_compute_streaks(p_clean, "clean_sheet", 8)))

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
            f'<div class="records-grid">{box_top_scorers}{box_most_apps}{box_best_season}{box_match_goals}{box_player_streaks}{box_hat_tricks}</div>'
            f'<h3 class="records-section-title">{t_html(ctx, "records_section_matches_clubs")}</h3>'
            f'<div class="records-grid">{box_biggest_wins}{box_highest_scoring}{box_win_streaks}{box_unbeaten_streaks}{box_scoring_streaks}{box_clean_sheet_streaks}</div>'
            f'<h3 class="records-section-title">{t_html(ctx, "records_section_officials")}</h3>'
            f'<div class="records-grid records-grid--three">{box_coaches}{box_refs}{box_stads}</div>'
        )

    link_svg = (
        '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" '
        'stroke-width="2" stroke-linecap="round" stroke-linejoin="round" width="15" height="15" aria-hidden="true">'
        '<path d="M10 13a5 5 0 0 0 7.54.54l3-3a5 5 0 0 0-7.07-7.07l-1.72 1.71"/>'
        '<path d="M14 11a5 5 0 0 0-7.54-.54l-3 3a5 5 0 0 0 7.07 7.07l1.71-1.71"/></svg>'
    )
    records_copy_btn = (
        f'<button type="button" class="player-contribute-btn zf-action-btn zf-copy-link-btn"'
        f' data-copied-mk="{escape_html_attr(t_text(ctx, "link_copied_msg", "mk"))}"'
        f' data-copied-sq="{escape_html_attr(t_text(ctx, "link_copied_msg", "sq"))}"'
        f' data-copied-es="{escape_html_attr(t_text(ctx, "link_copied_msg", "es"))}"'
        f' data-copied-en="{escape_html_attr(t_text(ctx, "link_copied_msg", "en"))}">'
        f'{link_svg}<span>{t_html(ctx, "copy_link_btn")}</span></button>'
    )
    contenido = (
        f'<div class="subpage-header-row"><h2>{t_html(ctx, "records_page_title")}</h2>{records_copy_btn}</div>'
        '<div class="standings-split-widget records-widget">'
        '<div class="records-toolbar">'
        '<div class="segmented-control standings-split-toggle" role="group">'
        f'<button type="button" class="seg-btn active" data-standings-split="prva">{t_html(ctx, "records_scope_prva")}</button>'
        f'<button type="button" class="seg-btn" data-standings-split="senior">{t_html(ctx, "records_scope_senior")}</button>'
        f'<button type="button" class="seg-btn" data-standings-split="youth">{t_html(ctx, "records_scope_youth")}</button>'
        f'<button type="button" class="seg-btn" data-standings-split="cadet">{t_html(ctx, "records_scope_cadet")}</button>'
        "</div></div>"
        f'<div class="standings-split-panel active" data-split-panel="prva">{_build_scope_panel("prva")}</div>'
        f'<div class="standings-split-panel" data-split-panel="senior">{_build_scope_panel("senior")}</div>'
        f'<div class="standings-split-panel" data-split-panel="youth">{_build_scope_panel("youth")}</div>'
        f'<div class="standings-split-panel" data-split-panel="cadet">{_build_scope_panel("cadet")}</div>'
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
