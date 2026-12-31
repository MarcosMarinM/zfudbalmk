"""Generator for club profile pages (timovi/<slug>.html) and historical alias redirect stubs."""

from __future__ import annotations

import re
from collections import Counter, defaultdict
from dataclasses import dataclass
from typing import Any

from ..dictionaries import (
    es_competicion_copa,
    obtener_aliases_club,
    obtener_clave_categoria_partido,
    obtener_historial_nombres_club,
    resolver_club_canonico,
)
from ..stats.cup_bracket import crear_mapa_claves_ronda_copa
from ..text.collation import uca_root_sort_key
from ..text.names import str_squish
from ..text.slug import generar_id_seguro
from .calendars import render_cal_subscribe_widget
from .charts import render_club_trajectory_chart
from .context import ARCHIVOS, CARPETAS, SiteContext
from .escape import escape_html_attr, escape_html_text, json_dumps_safe
from .helpers import (
    comp_name_spans,
    crear_migas_pan,
    crear_pagina_html,
    entity_name_spans,
    fmt_int,
    get_club_logo_path,
    pjoin,
    t_html,
    t_text,
    title_map_for_entity,
)
from .seo import canonical_url, meta_team

_RE_EXCL_MAIN_STAD = re.compile(r"\u041f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438|\u0411\u0430\u0440\u0430\u0436")
_RE_CLUB_PREFIX_H2H = re.compile(r"^\s*(?:fk|\u0444\u043a|\u0436\u0444\u043a|zfk|shfk|\u0448\u0444\u043a)\s+", re.IGNORECASE)
_RE_NON_LEAGUE = re.compile(r"\u043a\u0443\u043f|kup|\u0431\u0430\u0440\u0430\u0436|\u043f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438")
_RE_ELIM_CUP = re.compile(r"\u0435\u043b\u0438\u043c\u0438\u043d\u0430\u0446|elim")
_RE_FINAL_J = re.compile(r"\u0444\u0438\u043d\u0430\u043b|final")

_MAIN_STAD_CAT_PRIORITY = (
    "\u0421\u0435\u043d\u0438\u043e\u0440\u0438",
    "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438",
    "\u041a\u0430\u0434\u0435\u0442\u0438",
    "\u041c\u043b\u0430\u0434\u0438 \u041f\u0438\u043e\u043d\u0435\u0440\u0438",
    "\u041f\u0438\u043e\u043d\u0435\u0440\u0438",
    "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430",
    "\u041f\u0435\u0442\u043b\u0438\u045a\u0430",
)
_HIST_CAT_ORDER = (
    "category_senior",
    "category_youth",
    "category_cadet",
    "category_pioneri",
    "category_mladi_pioneri",
    "category_petlinja",
    "category_pomali_petlinja",
)
_CUP_ROUND_RANK = {
    "cup_round_prelim": 1,
    "cup_round_1_16": 2,
    "cup_round_1_8": 3,
    "cup_round_1_4": 4,
    "cup_round_1_2": 5,
    "cup_round_final": 6,
    "cup_runner_up": 7,
    "archive_champion_label": 8,
}
_STADIUM_ICON_SVG = '<svg xmlns="http://www.w3.org/2000/svg" height="24" viewBox="0 -960 960 960" width="24"><path d="M480-480q33 0 56.5-23.5T560-560q0-33-23.5-56.5T480-640q-33 0-56.5 23.5T400-560q0 33 23.5 56.5T480-480Zm0 400Q319-217 239.5-334.5T160-552q0-150 96.5-239T480-880q127 0 223.5 89T800-552q0 100-79.5 217.5T480-80Z"/></svg>'

_TEAM_TRANSLATION_KEYS: tuple[tuple[str, str], ...] = (
    ("position_goalkeeper", "position_goalkeeper"),
    ("position_defender", "position_defender"),
    ("position_midfielder", "position_midfielder"),
    ("position_forward", "position_forward"),
    ("col_player", "team_roster_player"),
    ("col_apps", "player_apps_short"),
    ("col_mins", "player_mins_short"),
    ("col_goals", "player_goals_short"),
    ("col_cards", "team_roster_cards"),
    ("no_players_found", "team_roster_no_players"),
    ("no_matches_found", "team_schedule_no_matches"),
    ("col_date", "match_date"),
    ("col_match", "match_match"),
    ("col_competition", "player_competition"),
    ("category_senior", "category_senior"),
    ("category_youth", "category_youth"),
    ("category_cadet", "category_cadet"),
    ("category_pioneri", "category_pioneri"),
    ("category_mladi_pioneri", "category_mladi_pioneri"),
    ("category_pomali_petlinja", "category_pomali_petlinja"),
    ("category_petlinja", "category_petlinja"),
    ("match_cancelled", "match_cancelled"),
    ("future_undated_toggle", "team_future_undated_toggle"),
    ("round_prefix_short", "round_prefix_short"),
    ("standings_form", "standings_form"),
    ("standings_p", "standings_p"),
    ("standings_w", "standings_w"),
    ("standings_d", "standings_d"),
    ("standings_l", "standings_l"),
    ("form_w", "form_w"),
    ("form_d", "form_d"),
    ("form_l", "form_l"),
    ("form_last_5", "form_last_5"),
    ("form_last_10", "form_last_10"),
    ("form_home_short", "form_home_short"),
    ("form_away_short", "form_away_short"),
    ("form_current_streak", "form_current_streak"),
    ("form_best_win_streak", "form_best_win_streak"),
    ("form_best_unbeaten", "form_best_unbeaten"),
    ("form_scoring_streak", "form_scoring_streak"),
    ("form_clean_sheet_streak", "form_clean_sheet_streak"),
    ("form_wins_in_row", "form_wins_in_row"),
    ("form_unbeaten_in_row", "form_unbeaten_in_row"),
    ("form_draws_in_row", "form_draws_in_row"),
    ("form_losses_in_row", "form_losses_in_row"),
    ("form_home_away_split", "form_home_away_split"),
    ("form_goal_timing", "form_goal_timing"),
    ("form_goals_scored_label", "form_goals_scored_label"),
    ("form_goals_conceded_label", "form_goals_conceded_label"),
    ("form_all_competitions_cat", "form_all_competitions_cat"),
    ("team_tab_h2h", "team_tab_h2h"),
    ("h2h_opponent", "h2h_opponent"),
    ("h2h_all_opponents", "h2h_all_opponents"),
    ("h2h_back_to_all", "h2h_back_to_all"),
    ("h2h_venue", "h2h_venue"),
    ("h2h_venue_all", "h2h_venue_all"),
    ("h2h_venue_home", "h2h_venue_home"),
    ("h2h_venue_away", "h2h_venue_away"),
    ("h2h_comp_all", "h2h_comp_all"),
    ("h2h_comp_league", "h2h_comp_league"),
    ("h2h_comp_cup", "h2h_comp_cup"),
    ("h2h_wins", "h2h_wins"),
    ("h2h_draws", "h2h_draws"),
    ("h2h_losses", "h2h_losses"),
    ("h2h_goals_balance", "h2h_goals_balance"),
    ("h2h_goals_per_match", "h2h_goals_per_match"),
    ("h2h_clean_sheets", "h2h_clean_sheets"),
    ("h2h_biggest_win", "h2h_biggest_win"),
    ("h2h_biggest_loss", "h2h_biggest_loss"),
    ("h2h_current_h2h_streak", "h2h_current_h2h_streak"),
    ("h2h_top_scorers", "h2h_top_scorers"),
    ("h2h_shared_players", "h2h_shared_players"),
    ("h2h_show_all_players", "h2h_show_all_players"),
    ("h2h_upcoming_match", "h2h_upcoming_match"),
    ("h2h_match_history", "h2h_match_history"),
    ("h2h_no_matches", "h2h_no_matches"),
    ("h2h_win_pct", "h2h_win_pct"),
    ("h2h_recent_form_cat", "h2h_recent_form_cat"),
    ("match_stadium", "match_stadium"),
    ("share_story_btn", "share_story_btn"),
    ("copy_link_btn", "copy_link_btn"),
    ("link_copied_msg", "link_copied_msg"),
    ("story_h2h_title", "story_h2h_title"),
)


def _norm_club_h2h(x: Any) -> str:
    if x is None:
        return ""
    s = _RE_CLUB_PREFIX_H2H.sub("", str(x))
    return str_squish(s.lower())


def _season_int(s: Any) -> int:
    try:
        return int(str(s)[:2])
    except (TypeError, ValueError):
        return -1


@dataclass
class TeamSharedData:
    """Precomputed cross-club tables shared across all 38 team pages."""

    seasons_sorted_desc: list[str]
    comp_category_map: dict[tuple[str, str], str]
    goles_compact_by_match: dict[str, list[dict[str, Any]]]
    # (equipo_canon) -> list of (id, cat, apps, goals)
    ap_cat_by_team: dict[str, list[tuple[str, str, int, int]]]
    # (id, cat) -> list of (equipo_canon, apps, goals)
    ap_cat_by_player_cat: dict[tuple[str, str], list[tuple[str, int, int]]]
    forma_cat_by_team: dict[str, list[dict[str, Any]]]
    league_history_by_team: dict[str, list[dict[str, Any]]]
    cup_history_by_team: dict[str, list[dict[str, Any]]]
    translations_list: dict[str, dict[str, Any]]


def build_team_shared_data(ctx: SiteContext) -> TeamSharedData:
    """Precompute shared team-level match, player, and rivalry tables."""
    dicts = ctx.pipe.dictionaries
    continuity = dicts.club_continuity
    cancelled_ids = set(dicts.cancelled_competition_ids)

    # Valid matches (id_partido not None)
    valid_partidos = [p for p in ctx.pipe.partidos_df if p.get("id_partido") is not None]

    # Seasons sorted desc by start_year
    seen_s: list[str] = []
    seen_s_set: set[str] = set()
    for p in valid_partidos:
        ct = str(p.get("competicion_temporada") or "")
        if ct and ct not in seen_s_set:
            seen_s_set.add(ct)
            seen_s.append(ct)
    seasons_sorted_desc = sorted(seen_s, key=lambda s: -_season_int(s))

    # comp_category_map
    comp_category_map: dict[tuple[str, str], str] = {}
    for p in valid_partidos:
        cat = p.get("categoria")
        ct = str(p.get("competicion_temporada") or "")
        cn = str(p.get("competicion_nombre") or "")
        if cat is not None and ct:
            k = (cn, ct)
            if k not in comp_category_map:
                comp_category_map[k] = str(cat)

    # Valid played non-scheduled match map for goals & appearances
    played_cat_by_id: dict[str, tuple[str, str, str]] = {}
    for p in valid_partidos:
        if bool(p.get("es_programado")):
            continue
        if bool(p.get("es_cancelado")) and not bool(p.get("es_resultado_oficial")):
            continue
        mid_s = str(p["id_partido"])
        cat_k = obtener_clave_categoria_partido(p.get("categoria"), p.get("competicion_nombre"))
        played_cat_by_id[mid_s] = (str(p.get("local") or ""), str(p.get("visitante") or ""), cat_k)

    # goles_equipos_compact_df
    goles_compact_by_match: dict[str, list[dict[str, Any]]] = defaultdict(list)
    goals_non_og_count: Counter[tuple[str, str, str]] = Counter()
    seen_g_dedup: set[tuple[str, str | None, Any, str, str | None]] = set()

    for g in ctx.pipe.goles_df_unificado:
        tipo = g.get("tipo")
        if tipo not in {"Normal", "Autogol"} or bool(g.get("es_cancelado")):
            continue
        mid = g.get("id_partido")
        if mid is None:
            continue
        mid_s = str(mid)
        pm = played_cat_by_id.get(mid_s)
        if pm is None:
            continue
        loc_mk, vis_mk, cat_k = pm

        gid = str(g["id"]) if g.get("id") is not None else None
        eq_jug_chr = str(g["equipo_jugadora"]) if g.get("equipo_jugadora") is not None else None
        dedup_k = (mid_s, gid, g.get("minuto"), str(tipo), eq_jug_chr)
        if dedup_k in seen_g_dedup:
            continue
        seen_g_dedup.add(dedup_k)

        eq_ap = ctx.aparicion_team_by_match_player.get((mid_s, gid)) if gid else None
        eq_ac = g.get("equipo_acreditado")
        eq_ac_low = str_squish(str(eq_ac)).lower() if eq_ac is not None else ""
        orig_ac = ctx.entidad_by_tname_lower.get(eq_ac_low) if eq_ac_low else None

        loc_norm = _norm_club_h2h(loc_mk)
        vis_norm = _norm_club_h2h(vis_mk)
        eq_jug_norm = _norm_club_h2h(eq_jug_chr)
        eq_ac_norm = _norm_club_h2h(orig_ac if orig_ac is not None else eq_ac)
        is_og = tipo == "Autogol"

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
        if goal_for_local is True:
            scoring_team = loc_mk
        elif goal_for_local is False:
            scoring_team = vis_mk
        else:
            continue

        m_raw = g.get("minuto")
        try:
            m_int: int | None = int(float(m_raw)) if m_raw is not None else None
        except (TypeError, ValueError):
            m_int = None

        goles_compact_by_match[mid_s].append(
            {
                "id_partido": mid_s,
                "scoring_team_canon": resolver_club_canonico(scoring_team, continuity) or scoring_team,
                "id": gid,
                "minuto_int": m_int,
                "is_autogol": is_og,
            }
        )
        if not is_og and gid is not None:
            sc_canon = resolver_club_canonico(scoring_team, continuity) or scoring_team
            goals_non_og_count[(gid, sc_canon, cat_k)] += 1

    # apariciones_cat_stats_df
    apps_count: Counter[tuple[str, str, str]] = Counter()
    all_ap_keys: set[tuple[str, str, str]] = set()
    for ap in ctx.pipe.apariciones_df:
        pid = ap.get("id")
        eq = ap.get("equipo")
        mid = ap.get("id_partido")
        if pid is None or eq is None or mid is None or bool(ap.get("es_cancelado")):
            continue
        pm = played_cat_by_id.get(str(mid))
        if pm is None:
            continue
        eq_canon = resolver_club_canonico(str(eq), continuity) or str(eq)
        k = (str(pid), eq_canon, pm[2])
        all_ap_keys.add(k)
        mj = ap.get("minutos_jugados")
        if mj is not None and float(mj) > 0:
            apps_count[k] += 1

    ap_cat_by_team: dict[str, list[tuple[str, str, int, int]]] = defaultdict(list)
    ap_cat_by_player_cat: dict[tuple[str, str], list[tuple[str, int, int]]] = defaultdict(list)
    for k in sorted(all_ap_keys):
        pid_s, eq_c, cat_k = k
        a_cnt = apps_count.get(k, 0)
        g_cnt = goals_non_og_count.get(k, 0)
        if a_cnt > 0 or g_cnt > 0:
            ap_cat_by_team[eq_c].append((pid_s, cat_k, a_cnt, g_cnt))
            ap_cat_by_player_cat[(pid_s, cat_k)].append((eq_c, a_cnt, g_cnt))

    # forma_reciente_por_equipo_cat_df indexed by team
    forma_cat_by_team: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for fr in ctx.stats.forma_reciente_por_equipo_cat_df:
        tm = fr.get("team")
        if tm:
            forma_cat_by_team[str(tm)].append(fr)

    # Current season string for club trajectory (L5210-5218)
    ts_vals = sorted(
        {
            str(c["competicion_temporada"])
            for c in ctx.pipe.competiciones_unicas_df
            if c.get("competicion_temporada") and str(c["competicion_temporada"]).strip()
        },
        key=lambda s: (_season_int(s), uca_root_sort_key(s)),
        reverse=True,
    )
    temp_actual_clubes = ts_vals[0] if ts_vals else ""

    # Finished league IDs
    ligas_finalizadas: set[str] = set()
    for c in ctx.pipe.competiciones_unicas_df:
        cid = str(c["competicion_id"])
        if cid == "reprezentacija" or cid in cancelled_ids:
            continue
        cn = str(c["competicion_nombre"])
        ct = str(c["competicion_temporada"])
        if _RE_NON_LEAGUE.search(cn.lower()) or ct == temp_actual_clubes:
            continue
        p_c = ctx.matches_by_comp_key.get((cn, ct), [])
        if not p_c:
            continue
        if any(bool(p.get("es_programado")) for p in p_c):
            continue
        if any(p.get("id_partido") is None and not bool(p.get("es_cancelado")) for p in p_c):
            continue
        ligas_finalizadas.add(cid)

    # club_league_history_df indexed by team
    league_history_by_team: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for st in ctx.stats.stats_clasificacion_por_comp_df:
        cn = str(st.get("competicion_nombre") or "")
        if _RE_NON_LEAGUE.search(cn.lower()):
            continue
        cid = str(st["competicion_id"])
        comp_ref = ctx.comp_by_id.get(cid)
        cat_raw = comp_ref.get("categoria") if comp_ref else None
        cat_k = obtener_clave_categoria_partido(cat_raw, cn)
        ct = str(st.get("competicion_temporada") or "")
        rec = dict(st)
        if comp_ref:
            for lg in dicts.idiomas_soportados:
                rec[f"nombre_completo_{lg}"] = comp_ref.get(f"nombre_completo_{lg}")
        rec["category_key"] = cat_k
        rec["start_year"] = _season_int(ct)
        rec["is_champion"] = (cid in ligas_finalizadas) and (int(st["Pos"]) == 1)
        league_history_by_team[str(st["team"])].append(rec)

    # club_cup_history_df indexed by team
    cup_raw_by_team_season: dict[tuple[str, str], list[dict[str, Any]]] = defaultdict(list)
    for c in ctx.pipe.competiciones_unicas_df:
        cn = str(c.get("competicion_nombre") or "")
        if not es_competicion_copa(cn):
            continue
        cid = str(c["competicion_id"])
        ct = str(c.get("competicion_temporada") or "")
        p_cup = [
            p
            for p in ctx.matches_by_comp_key.get((cn, ct), [])
            if not (bool(p.get("es_cancelado")) and not bool(p.get("es_resultado_oficial")))
        ]
        if not p_cup:
            continue
        if _RE_ELIM_CUP.search(cn.lower()):
            eqs_elim: list[str] = []
            for p in p_cup:
                for eq in (p.get("local"), p.get("visitante")):
                    if eq and str(eq).strip() and str(eq) not in eqs_elim:
                        eqs_elim.append(str(eq))
            for eq in eqs_elim:
                cup_raw_by_team_season[(eq, ct)].append(
                    {
                        "team": eq,
                        "competicion_temporada": ct,
                        "cup_comp_id": cid,
                        "cup_round_key": "cup_round_1_16",
                        "cup_rank": 1,
                        "cup_is_champion": False,
                    }
                )
        else:
            mapa_k = crear_mapa_claves_ronda_copa(p_cup)
            for mr in p_cup:
                j_clean = str_squish(str(mr.get("jornada") or ""))
                rk = mapa_k.get(j_clean)
                if not rk:
                    rk = "cup_round_final" if _RE_FINAL_J.search(j_clean.lower()) else "cup_round_1_16"
                loc_t = str(mr.get("local") or "")
                vis_t = str(mr.get("visitante") or "")
                gl, gv = mr.get("goles_local"), mr.get("goles_visitante")
                pl, pv = mr.get("penales_local"), mr.get("penales_visitante")
                is_played = not bool(mr.get("es_programado")) and gl is not None and gv is not None
                if rk == "cup_round_final" and is_played and cid not in cancelled_ids:
                    win_t: str | None = None
                    if float(gl) > float(gv):
                        win_t = loc_t
                    elif float(gv) > float(gl):
                        win_t = vis_t
                    elif pl is not None and pv is not None and int(pl) != int(pv):
                        win_t = loc_t if int(pl) > int(pv) else vis_t
                    if win_t is not None:
                        lose_t = vis_t if win_t == loc_t else loc_t
                        cup_raw_by_team_season[(win_t, ct)].append(
                            {
                                "team": win_t,
                                "competicion_temporada": ct,
                                "cup_comp_id": cid,
                                "cup_round_key": "archive_champion_label",
                                "cup_rank": 8,
                                "cup_is_champion": True,
                            }
                        )
                        cup_raw_by_team_season[(lose_t, ct)].append(
                            {
                                "team": lose_t,
                                "competicion_temporada": ct,
                                "cup_comp_id": cid,
                                "cup_round_key": "cup_runner_up",
                                "cup_rank": 7,
                                "cup_is_champion": False,
                            }
                        )
                        continue
                for tm in dict.fromkeys(x for x in (loc_t, vis_t) if x.strip()):
                    cup_raw_by_team_season[(tm, ct)].append(
                        {
                            "team": tm,
                            "competicion_temporada": ct,
                            "cup_comp_id": cid,
                            "cup_round_key": rk,
                            "cup_rank": _CUP_ROUND_RANK.get(rk, 2),
                            "cup_is_champion": False,
                        }
                    )

    cup_history_by_team: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for (tm, _), rows_c in cup_raw_by_team_season.items():
        best_c = max(rows_c, key=lambda r: r["cup_rank"])
        cup_history_by_team[tm].append(best_c)

    # Prebuild translations_list once (identical across all 38 team pages)
    translations_list: dict[str, dict[str, Any]] = {}
    for lg in dicts.idiomas_soportados:
        tmap = dicts.textos.get(lg, {})
        d_lg: dict[str, Any] = {"col_dorsal": "#"}
        for js_k, dict_k in _TEAM_TRANSLATION_KEYS:
            d_lg[js_k] = tmap.get(dict_k)
        translations_list[lg] = d_lg

    return TeamSharedData(
        seasons_sorted_desc=seasons_sorted_desc,
        comp_category_map=comp_category_map,
        goles_compact_by_match=goles_compact_by_match,
        ap_cat_by_team=ap_cat_by_team,
        ap_cat_by_player_cat=ap_cat_by_player_cat,
        forma_cat_by_team=forma_cat_by_team,
        league_history_by_team=league_history_by_team,
        cup_history_by_team=cup_history_by_team,
        translations_list=translations_list,
    )


def _find_main_stadium(
    ctx: SiteContext,
    team_aliases: set[str],
    seasons_sorted_desc: list[str],
) -> str | None:
    est_for_team = [
        e
        for e in ctx.pipe.estadios_df
        if e.get("local") in team_aliases
        and not _RE_EXCL_MAIN_STAD.search(str(e.get("competicion_nombre") or ""))
        and e.get("estadio") is not None
    ]
    if not est_for_team:
        return None
    for cat in _MAIN_STAD_CAT_PRIORITY:
        ctr: Counter[str] = Counter(
            str(e["estadio"]) for e in est_for_team if e.get("categoria") == cat
        )
        if ctr:
            return min(ctr.items(), key=lambda kv: (-kv[1], kv[0]))[0]
    for season in seasons_sorted_desc:
        ctr = Counter(
            str(e["estadio"]) for e in est_for_team if str(e.get("competicion_temporada") or "") == season
        )
        if ctr:
            return min(ctr.items(), key=lambda kv: (-kv[1], kv[0]))[0]
    return None


def list_teams_to_generate(ctx: SiteContext) -> list[str]:
    """Return canonical club names to generate in `timovi/`."""
    continuity = ctx.pipe.dictionaries.club_continuity
    skip_teams = set(ctx.stats.team_names_to_skip_mk)
    seen: set[str] = set()
    out: list[str] = []
    for p in ctx.pipe.partidos_df:
        for side in ("local", "visitante"):
            raw = p.get(side)
            if not raw:
                continue
            canon = resolver_club_canonico(str(raw), continuity) or str(raw)
            if canon not in seen and canon not in skip_teams:
                seen.add(canon)
                out.append(canon)
    return out


def render_team_page(
    ctx: SiteContext,
    team_mk: str,
    shared: TeamSharedData,
) -> str:
    """Render docs/timovi/<slug>.html."""
    dicts = ctx.pipe.dictionaries
    continuity = dicts.club_continuity
    mapa_lat = dicts.mapa_nombres_latinos

    id_t = ctx.club_slug(team_mk)
    team_aliases_list = obtener_aliases_club(team_mk, continuity)
    team_aliases = set(team_aliases_list)
    hist_names = obtener_historial_nombres_club(team_mk, continuity)

    team_name_spans_val = entity_name_spans(ctx, team_mk)
    ruta_logo_principal = get_club_logo_path(ctx, team_mk, size="lg")

    # Main stadium (Decision D2 fix D2: only link if stadium page exists!)
    stad_mk = _find_main_stadium(ctx, team_aliases, shared.seasons_sorted_desc)
    stad_spans = entity_name_spans(ctx, stad_mk) if stad_mk is not None else None
    stad_slug = (generar_id_seguro(stad_mk, mapa_lat) or "") if (stad_mk and stad_mk.strip()) else ""
    stad_href: str | None = None
    if (
        stad_slug
        and stad_slug not in ctx.stats.stadium_ids_to_skip
        and stad_slug in ctx.generated_stadium_slugs
    ):
        stad_href = pjoin("..", CARPETAS["estadios"], f"{stad_slug}.html")

    # Primary dorsal per (id, competicion_temporada, competicion_nombre)
    dorsal_counts: dict[tuple[str, str, str], Counter[int]] = defaultdict(Counter)
    for ap in ctx.pipe.apariciones_df:
        if ap.get("equipo") not in team_aliases:
            continue
        d = ap.get("dorsal")
        pid = ap.get("id")
        if d is None or pid is None:
            continue
        try:
            di = int(float(d))
        except (TypeError, ValueError):
            continue
        k = (str(pid), str(ap.get("competicion_temporada") or ""), str(ap.get("competicion_nombre") or ""))
        dorsal_counts[k][di] += 1
    dorsal_principal: dict[tuple[str, str, str], int] = {
        k: min(ctr.items(), key=lambda kv: (-kv[1], kv[0]))[0]
        for k, ctr in dorsal_counts.items()
    }

    # Roster stats grouped by (id, competicion_temporada, competicion_nombre)
    roster_grp: dict[tuple[str, str, str], dict[str, Any]] = {}
    for sr in ctx.stats.stats_jugadoras_por_equipo_temporada_df:
        if sr.get("equipo") not in team_aliases:
            continue
        pid = str(sr["id"])
        ct = str(sr.get("competicion_temporada") or "")
        cn = str(sr.get("competicion_nombre") or "")
        k = (pid, ct, cn)
        if k not in roster_grp:
            roster_grp[k] = {
                "id": pid,
                "competicion_temporada": ct,
                "competicion_nombre": cn,
                "Played": 0,
                "Minutes": 0,
                "Goals": 0,
                "Yellows": 0,
                "Reds": 0,
            }
        g = roster_grp[k]
        g["Played"] += int(sr.get("Played") or 0)
        g["Minutes"] += int(sr.get("Minutes") or 0)
        g["Goals"] += int(sr.get("Goals") or 0)
        g["Yellows"] += int(sr.get("Yellows") or 0)
        g["Reds"] += int(sr.get("Reds") or 0)

    # dplyr::group_by(id, competicion_temporada, competicion_nombre) sorts keys in C-order
    roster_rows = [roster_grp[k] for k in sorted(roster_grp.keys())]
    roster_compact: list[list[Any]] = []
    comps_used: dict[str, dict[str, Any]] = {}
    roster_seasons: set[str] = set()
    ids_jugadoras_page: list[str] = []
    seen_p_ids: set[str] = set()

    for rr in roster_rows:
        pid, ct, cn = rr["id"], rr["competicion_temporada"], rr["competicion_nombre"]
        roster_seasons.add(ct)
        if pid not in seen_p_ids:
            seen_p_ids.add(pid)
            ids_jugadoras_page.append(pid)
        cat_raw = shared.comp_category_map.get((cn, ct))
        cat_k = obtener_clave_categoria_partido(cat_raw, cn)
        comp_ref = ctx.comp_by_name_season.get((cn, ct))
        cid = str(comp_ref["competicion_id"]) if comp_ref else f"{cn}__{ct}"
        if cid and cid not in comps_used:
            comps_used[cid] = comp_ref if comp_ref else {"competicion_nombre": cn, "competicion_temporada": ct}
        dors = dorsal_principal.get((pid, ct, cn))
        pl = ctx.player_by_id.get(pid)
        pos_s = str(pl.get("posicion_final_unificada") or "") if pl else ""
        # Match R left_join(jugadoras_stats_df %>% select(id, posicion_final_unificada))
        roster_compact.append(
            [
                pid,
                ct,
                cat_k,
                cid,
                dors,
                pos_s,
                rr["Played"],
                rr["Minutes"],
                rr["Goals"],
                rr["Yellows"],
                rr["Reds"],
            ]
        )

    # Team matches
    team_matches = [
        p
        for p in ctx.pipe.partidos_df
        if p.get("id_partido") is not None and (p.get("local") in team_aliases or p.get("visitante") in team_aliases)
    ]

    matches_compact: list[list[Any]] = []
    schedule_seasons: set[str] = set()
    estadios_page_mk: list[str] = []
    seen_est_mk: set[str] = set()
    all_team_mks: list[str] = [team_mk]
    seen_tmk: set[str] = {team_mk}
    rivals_canon: set[str] = set()
    ids_partidos_equipo: list[str] = []
    seen_mids: set[str] = set()

    for p in team_matches:
        mid_s = str(p["id_partido"])
        if mid_s not in seen_mids:
            seen_mids.add(mid_s)
            ids_partidos_equipo.append(mid_s)
        ct = str(p.get("competicion_temporada") or "")
        cn = str(p.get("competicion_nombre") or "")
        schedule_seasons.add(ct)
        cat_k = obtener_clave_categoria_partido(p.get("categoria"), cn)
        comp_ref = ctx.comp_by_name_season.get((cn, ct))
        cid = str(comp_ref["competicion_id"]) if comp_ref else f"{cn}__{ct}"
        if cid and cid not in comps_used:
            comps_used[cid] = comp_ref if comp_ref else {"competicion_nombre": cn, "competicion_temporada": ct}

        loc = str(p.get("local") or "")
        vis = str(p.get("visitante") or "")
        for tmk in (loc, vis):
            if tmk and tmk not in seen_tmk:
                seen_tmk.add(tmk)
                all_team_mks.append(tmk)
            tc = resolver_club_canonico(tmk, continuity) or tmk
            if tc and tc != team_mk:
                rivals_canon.add(tc)

        est_mk = ctx.estadio_by_match_id.get(mid_s)
        st_slug = ""
        if est_mk and est_mk.strip():
            st_slug = generar_id_seguro(est_mk, mapa_lat) or ""
            if est_mk not in seen_est_mk:
                seen_est_mk.add(est_mk)
                estadios_page_mk.append(est_mk)

        flags = (
            (1 if bool(p.get("es_resultado_oficial")) else 0)
            + (2 if bool(p.get("es_cancelado")) else 0)
            + (4 if bool(p.get("es_programado")) else 0)
        )
        gl = int(float(p["goles_local"])) if p.get("goles_local") is not None else None
        gv = int(float(p["goles_visitante"])) if p.get("goles_visitante") is not None else None
        pl = int(float(p["penales_local"])) if p.get("penales_local") is not None else None
        pv = int(float(p["penales_visitante"])) if p.get("penales_visitante") is not None else None
        dur = int(float(p["duracion_partido"])) if p.get("duracion_partido") is not None else None

        matches_compact.append(
            [
                mid_s,
                ct,
                cat_k,
                cid,
                str(p.get("jornada") or ""),
                str(p.get("fecha") or ""),
                str(p.get("hora") or ""),
                generar_id_seguro(loc, mapa_lat) or "",
                generar_id_seguro(vis, mapa_lat) or "",
                gl,
                gv,
                pl,
                pv,
                dur,
                st_slug,
                flags,
            ]
        )

    # Goals compact for this club's matches
    goals_compact: list[list[Any]] = []
    goles_for_club: list[dict[str, Any]] = []
    for mid_s in ids_partidos_equipo:
        goles_for_club.extend(shared.goles_compact_by_match.get(mid_s, ()))
    for g in goles_for_club:
        pid = g["id"]
        if pid is not None and pid not in seen_p_ids:
            seen_p_ids.add(pid)
            ids_jugadoras_page.append(pid)
        goals_compact.append(
            [
                g["id_partido"],
                g["minuto_int"],
                1 if g["scoring_team_canon"] == team_mk else 0,
                pid,
                1 if g["is_autogol"] else 0,
            ]
        )

    # Shared players (played for both this club and a rival in same category)
    shared_rows: list[tuple[int, int, str, str, str, int, int, int, int]] = []
    for pid, cat_k, apps_t, goals_t in shared.ap_cat_by_team.get(team_mk, ()):
        for rival_mk, apps_r, goals_r in shared.ap_cat_by_player_cat.get((pid, cat_k), ()):
            if rival_mk == team_mk:
                continue
            r_slug = ctx.club_slug(rival_mk)
            shared_rows.append((apps_t + apps_r, goals_t + goals_r, cat_k, r_slug, pid, apps_t, goals_t, apps_r, goals_r))
            if pid not in seen_p_ids:
                seen_p_ids.add(pid)
                ids_jugadoras_page.append(pid)
    shared_rows.sort(key=lambda t: (-t[0], -t[1]))
    shared_compact = [[t[2], t[3], t[4], t[5], t[6], t[7], t[8]] for t in shared_rows]

    # Recent form of this club + its rivals
    equipos_forma = [team_mk] + sorted(rivals_canon)
    rivals_form_rows: list[dict[str, Any]] = []
    for eq_f in equipos_forma:
        for fr in shared.forma_cat_by_team.get(eq_f, ()):
            rivals_form_rows.append(
                {
                    "cat": str(fr["category_key"]),
                    "team_slug": ctx.club_slug(str(fr["team"])),
                    "pos_in_form": int(fr["pos_in_form"]),
                    "id_partido": str(fr["id_partido"]),
                    "fecha": str(fr.get("fecha") or ""),
                    "jornada": str(fr.get("jornada") or ""),
                    "result": str(fr["result"]),
                    "gf": int(float(fr["gf"])),
                    "ga": int(float(fr["ga"])),
                    "is_home": 1 if bool(fr.get("is_home")) else 0,
                    "es_resultado_oficial": 1 if bool(fr.get("es_resultado_oficial")) else 0,
                    "opponent": str(fr["opponent"]),
                    "opp_slug": generar_id_seguro(str(fr["opponent"]), mapa_lat) or "",
                }
            )
    rivals_form_rows.sort(key=lambda r: (r["cat"], r["team_slug"], r["pos_in_form"]))
    rivals_form_compact: list[list[Any]] = []
    for fr in rivals_form_rows:
        opp = fr["opponent"]
        if opp and opp not in seen_tmk:
            seen_tmk.add(opp)
            all_team_mks.append(opp)
        rivals_form_compact.append(
            [
                fr["cat"],
                fr["team_slug"],
                fr["id_partido"],
                fr["fecha"],
                fr["jornada"],
                fr["result"],
                fr["gf"],
                fr["ga"],
                fr["is_home"],
                fr["es_resultado_oficial"],
                fr["opp_slug"],
            ]
        )

    # Local dictionaries: teams, comps, stadiums, player_names
    # Also append canonical names of all_team_mks (matching R L5495)
    for tmk in list(all_team_mks):
        tc = resolver_club_canonico(tmk, continuity) or tmk
        if tc and tc not in seen_tmk:
            seen_tmk.add(tc)
            all_team_mks.append(tc)

    teams_dict: dict[str, list[Any]] = {}
    for tmk in all_team_mks:
        sl = generar_id_seguro(tmk, mapa_lat) or ""
        if sl not in teams_dict:
            teams_dict[sl] = [
                tmk,
                entity_name_spans(ctx, tmk),
                get_club_logo_path(ctx, tmk, size="sm"),
                ctx.club_slug(tmk),
            ]

    comps_dict: dict[str, list[Any]] = {}
    for cid, cr in comps_used.items():
        cn = str(cr.get("competicion_nombre") or "")
        comps_dict[cid] = [comp_name_spans(ctx, cr), 1 if es_competicion_copa(cn) else 0]

    stadiums_dict: dict[str, str] = {}
    seen_st_slugs: set[str] = set()
    for smk in estadios_page_mk:
        sl = generar_id_seguro(smk, mapa_lat) or ""
        if sl not in seen_st_slugs:
            seen_st_slugs.add(sl)
            key = sl if sl else str(len(stadiums_dict) + 1)
            stadiums_dict[key] = entity_name_spans(ctx, smk)

    player_names_map: dict[str, list[str]] = {}
    for pid in ids_jugadoras_page:
        pl = ctx.player_by_id.get(pid)
        if pl is None:
            continue
        mk_n = str(pl.get("PlayerName_mk") or pid)
        sq_n = str(pl.get("PlayerName_sq") or mk_n)
        es_n = str(pl.get("PlayerName_es") or mk_n)
        en_n = str(pl.get("PlayerName_en") or mk_n)
        player_names_map[pid] = [mk_n, sq_n] if (sq_n == es_n == en_n) else [mk_n, sq_n, es_n, en_n]

    team_json_payload = {
        "v": 2,
        "team_mk": team_mk,
        "team_slug": id_t,
        "team_lang": team_name_spans_val,
        "team_logo_url": ruta_logo_principal,
        "teams": teams_dict,
        "comps": comps_dict,
        "stadiums": stadiums_dict,
        "roster_data": roster_compact,
        "matches_data": matches_compact,
        "goals_data": goals_compact,
        "player_names": player_names_map,
        "shared_players": shared_compact,
        "rivals_recent_form": rivals_form_compact,
        "translations": shared.translations_list,
    }
    script_team_json = f'<script id="team-page-data" type="application/json">{json_dumps_safe(team_json_payload)}</script>'

    # Formerly note
    formerly_html = ""
    if hist_names:
        h_parts: list[str] = []
        until_html = t_html(ctx, "club_until_season").replace("\r", "").replace("\n", "")
        for row_h in hist_names:
            old_nm = str(row_h.get("old_name") or "")
            nm_html = entity_name_spans(ctx, old_nm).replace("\r", "").replace("\n", "")
            u_s = row_h.get("until_season")
            if u_s:
                h_parts.append(f"{nm_html} ({until_html} {escape_html_text(str(u_s))})")
            else:
                h_parts.append(nm_html)
        lbl_html = t_html(ctx, "club_formerly_label").replace("\r", "").replace("\n", "")
        formerly_html = (
            '<div class="team-formerly-note">'
            f'<span class="team-formerly-label">{lbl_html}:</span> '
            f'{" \u00b7 ".join(h_parts)}</div>'
        )

    stadium_item_html = ""
    if stad_spans is not None:
        if stad_href is not None:
            stad_val = f'<a href="{escape_html_attr(stad_href)}" class="team-stadium-link">{stad_spans}</a>'
        else:
            stad_val = stad_spans
        stadium_item_html = (
            '<div class="info-item">'
            f'<div class="info-icon">{_STADIUM_ICON_SVG}</div>'
            '<div class="info-text">'
            f'<span class="info-label">{t_html(ctx, "match_stadium")}</span>'
            f'<span class="info-value">{stad_val}</span>'
            "</div></div>"
        )

    header_html = (
        '<div class="team-header-container-v5">'
        f'<div class="team-logo-main"><img src="{escape_html_attr(ruta_logo_principal)}" alt="Logo" width="88" height="88" loading="lazy" decoding="async"/></div>'
        '<div class="team-header-info">'
        f'<h2 class="team-name-v3">{team_name_spans_val}</h2>'
        f"{formerly_html}{stadium_item_html}"
        "</div></div>"
    )

    # Club history / trajectory panel
    team_league_hist: list[dict[str, Any]] = []
    for al in team_aliases_list:
        team_league_hist.extend(shared.league_history_by_team.get(al, ()))

    cup_by_season: dict[str, dict[str, Any]] = {}
    for al in team_aliases_list:
        for cr in shared.cup_history_by_team.get(al, ()):
            ct = str(cr["competicion_temporada"])
            prev = cup_by_season.get(ct)
            if prev is None or int(cr["cup_rank"]) > int(prev["cup_rank"]):
                cup_by_season[ct] = cr

    cats_present: list[str] = []
    for lr in team_league_hist:
        ck = str(lr["category_key"])
        if ck not in cats_present:
            cats_present.append(ck)
    if cup_by_season and "category_senior" not in cats_present:
        cats_present.append("category_senior")
    hist_cats = [c for c in _HIST_CAT_ORDER if c in cats_present] + [c for c in cats_present if c not in _HIST_CAT_ORDER]
    has_history_tab = len(hist_cats) > 0

    history_panel_html = ""
    if has_history_tab:
        cat_sw_html = ""
        if len(hist_cats) > 1:
            btns = "".join(
                f'<button type="button" class="{"seg-btn history-cat-btn active" if hci == 1 else "seg-btn history-cat-btn"}"'
                f' data-history-cat="{escape_html_attr(ck)}">{t_html(ctx, ck)}</button>'
                for hci, ck in enumerate(hist_cats, start=1)
            )
            cat_sw_html = f'<div class="history-cat-bar"><div class="segmented-control" role="group">{btns}</div></div>'

        cat_panels: list[str] = []
        for hci, ck in enumerate(hist_cats, start=1):
            is_sen = ck == "category_senior"
            rows_cat = [dict(r) for r in team_league_hist if r["category_key"] == ck]
            if is_sen:
                # Full outer join with cup_by_season by competicion_temporada
                matched_seasons: set[str] = set()
                for r in rows_cat:
                    ct = str(r["competicion_temporada"])
                    c_row = cup_by_season.get(ct)
                    if c_row is not None:
                        matched_seasons.add(ct)
                        r["cup_team"] = c_row["team"]
                        r["cup_comp_id"] = c_row["cup_comp_id"]
                        r["cup_round_key"] = c_row["cup_round_key"]
                        r["cup_is_champion"] = c_row["cup_is_champion"]
                    else:
                        r["cup_team"] = None
                        r["cup_comp_id"] = None
                        r["cup_round_key"] = None
                        r["cup_is_champion"] = False
                for ct, c_row in cup_by_season.items():
                    if ct not in matched_seasons:
                        rows_cat.append(
                            {
                                "competicion_temporada": ct,
                                "competicion_id": None,
                                "team": None,
                                "start_year": _season_int(ct),
                                "is_champion": False,
                                "cup_team": c_row["team"],
                                "cup_comp_id": c_row["cup_comp_id"],
                                "cup_round_key": c_row["cup_round_key"],
                                "cup_is_champion": c_row["cup_is_champion"],
                            }
                        )
            rows_cat.sort(key=lambda r: (r["start_year"], str(r["competicion_temporada"])), reverse=True)

            cup_th = f'<th class="history-cup-cell">{t_html(ctx, "history_col_cup")}</th>' if is_sen else ""
            thead_h = (
                f'<th>{t_html(ctx, "player_season")}</th>'
                f'<th>{t_html(ctx, "history_col_league")}</th>'
                f'<th>{t_html(ctx, "standings_pos")}</th>'
                f'<th>{t_html(ctx, "standings_p")}</th>'
                f'<th>{t_html(ctx, "standings_w")}</th>'
                f'<th>{t_html(ctx, "standings_d")}</th>'
                f'<th>{t_html(ctx, "standings_l")}</th>'
                f'<th>{t_html(ctx, "standings_gf")}</th>'
                f'<th>{t_html(ctx, "standings_ga")}</th>'
                f'<th>{t_html(ctx, "standings_pts")}</th>'
                f"{cup_th}"
            )
            tb_trs: list[str] = []
            for hr in rows_cat:
                has_lg = bool(hr.get("competicion_id"))
                if has_lg:
                    c_href = pjoin("..", CARPETAS["competiciones"], f"{hr['competicion_id']}.html")
                    lg_cell = f'<a href="{escape_html_attr(c_href)}" class="history-comp-link">{comp_name_spans(ctx, hr, season_override="")}</a>'
                else:
                    lg_cell = "-"
                if has_lg and hr.get("Pos") is not None:
                    pos_s = fmt_int(hr["Pos"])
                    pos_cell = f'<span class="history-pos-champ">{pos_s}</span>' if bool(hr.get("is_champion")) else pos_s
                else:
                    pos_cell = "-"

                cup_td = ""
                if is_sen:
                    rk_c = hr.get("cup_round_key")
                    if rk_c:
                        cup_cls = "history-cup-link history-cup-champ" if bool(hr.get("cup_is_champion")) else "history-cup-link"
                        cup_href = pjoin("..", CARPETAS["competiciones"], f"{hr['cup_comp_id']}.html")
                        cup_td = f'<td class="history-cup-cell"><a href="{escape_html_attr(cup_href)}" class="{cup_cls}">{t_html(ctx, str(rk_c))}</a></td>'
                    else:
                        cup_td = '<td class="history-cup-cell">-</td>'

                row_tmk = hr.get("team") or hr.get("cup_team")
                alias_el = (
                    f'<span class="history-alias-note">{entity_name_spans(ctx, str(row_tmk))}</span>'
                    if (row_tmk and str(row_tmk) != team_mk)
                    else ""
                )
                tr_cls = ' class="history-row-champ"' if bool(hr.get("is_champion")) else ""
                pts_cell = f"<strong>{fmt_int(hr['Pts'])}</strong>" if has_lg else "-"
                tb_trs.append(
                    f"<tr{tr_cls}>"
                    f'<td class="history-season-cell">{escape_html_text(str(hr["competicion_temporada"]))}{alias_el}</td>'
                    f"<td>{lg_cell}</td>"
                    f"<td>{pos_cell}</td>"
                    f'<td>{fmt_int(hr["P"]) if has_lg else "-"}</td>'
                    f'<td>{fmt_int(hr["W"]) if has_lg else "-"}</td>'
                    f'<td>{fmt_int(hr["D"]) if has_lg else "-"}</td>'
                    f'<td>{fmt_int(hr["L"]) if has_lg else "-"}</td>'
                    f'<td>{fmt_int(hr["GF"]) if has_lg else "-"}</td>'
                    f'<td>{fmt_int(hr["GA"]) if has_lg else "-"}</td>'
                    f"<td>{pts_cell}</td>"
                    f"{cup_td}</tr>"
                )

            traj_chart_html = render_club_trajectory_chart(ctx, rows_cat, is_senior=is_sen)
            p_cls = "history-cat-panel active" if hci == 1 else "history-cat-panel"
            cat_panels.append(
                f'<div class="{p_cls}" data-history-cat="{escape_html_attr(ck)}">'
                f"{traj_chart_html}"
                '<div class="table-scroll-wrapper"><table class="stats-table-season history-table">'
                f'<thead><tr>{thead_h}</tr></thead><tbody>{"".join(tb_trs)}</tbody>'
                "</table></div></div>"
            )
        history_panel_html = f'<div id="history-panel" class="tab-panel">{cat_sw_html}{"".join(cat_panels)}</div>'

    hist_tab_btn = (
        f'<button class="tab-button-v4" data-tab-target="history-panel">{t_html(ctx, "team_tab_history")}</button>'
        if has_history_tab
        else ""
    )
    tab_nav_html = (
        '<div class="tab-nav-v4">'
        f'<button class="tab-button-v4 active" data-tab-target="roster-panel">{t_html(ctx, "team_tab_roster")}</button>'
        f'<button class="tab-button-v4" data-tab-target="schedule-panel">{t_html(ctx, "team_tab_schedule")}</button>'
        f'<button class="tab-button-v4" data-tab-target="h2h-panel">{t_html(ctx, "team_tab_h2h")}</button>'
        f"{hist_tab_btn}</div>"
    )

    roster_opts = "".join(
        f'<option value="{escape_html_attr(s)}">{escape_html_text(s)}</option>'
        for s in sorted(roster_seasons, reverse=True)
    )
    sched_opts = "".join(
        f'<option value="{escape_html_attr(s)}">{escape_html_text(s)}</option>'
        for s in sorted(schedule_seasons, reverse=True)
    )

    roster_panel_html = (
        '<div id="roster-panel" class="tab-panel active">'
        '<div class="filters-and-pills-container">'
        '<div class="filter-bar-v2">'
        f'<div class="filter-group"><label for="roster-season-filter">{t_html(ctx, "player_season")}</label><select id="roster-season-filter">{roster_opts}</select></div>'
        f'<div class="filter-group"><label for="roster-category-filter">{t_html(ctx, "category_header")}</label><select id="roster-category-filter"></select></div>'
        "</div>"
        '<div id="roster-competition-pills" class="competition-pills-container"></div>'
        "</div>"
        '<div id="roster-table-container"></div></div>'
    )
    club_cal_btn = (
        render_cal_subscribe_widget(
            f"assets/cal/timovi/{ctx.club_slug(team_mk)}.ics",
            path_to_root="..",
            compact=True,
        )
        if ctx.temporada_actual in schedule_seasons
        else ""
    )
    schedule_panel_html = (
        '<div id="schedule-panel" class="tab-panel">'
        '<div class="filters-and-pills-container">'
        '<div class="filter-bar-v2">'
        f'<div class="filter-group"><label for="schedule-season-filter">{t_html(ctx, "player_season")}</label><select id="schedule-season-filter">{sched_opts}</select></div>'
        f'<div class="filter-group"><label for="schedule-category-filter">{t_html(ctx, "category_header")}</label><select id="schedule-category-filter"></select></div>'
        f'{f"<div class=\"filter-group filter-group--cal\">{club_cal_btn}</div>" if club_cal_btn else ""}'
        "</div>"
        '<div id="schedule-competition-pills" class="competition-pills-container"></div>'
        "</div>"
        '<div id="team-form-container"></div>'
        '<div id="schedule-table-container"></div></div>'
    )
    h2h_panel_html = (
        '<div id="h2h-panel" class="tab-panel">'
        '<div class="filters-and-pills-container h2h-controls">'
        '<div class="filter-bar-v2 h2h-toolbar">'
        f'<div class="filter-group"><label for="h2h-category-filter">{t_html(ctx, "category_header")}</label><select id="h2h-category-filter"></select></div>'
        f'<div id="h2h-comp-group" class="filter-group h2h-seg-group"><span class="h2h-seg-label">{t_html(ctx, "player_competition")}</span><div id="h2h-comp-pills" class="segmented-control" role="group"></div></div>'
        f'<div class="filter-group h2h-seg-group"><span class="h2h-seg-label">{t_html(ctx, "h2h_venue")}</span><div id="h2h-venue-pills" class="segmented-control" role="group"></div></div>'
        "</div></div>"
        '<div id="h2h-content-container"></div></div>'
    )

    migas = crear_migas_pan(
        [
            (t_html(ctx, "menu_teams"), f"../{ARCHIVOS['teams']}.html"),
            (team_name_spans_val, None),
        ]
    )
    contenido = (
        f"{migas}{header_html}{tab_nav_html}"
        f"{roster_panel_html}{schedule_panel_html}{h2h_panel_html}{history_panel_html}"
    )
    return crear_pagina_html(
        ctx,
        contenido,
        t_text(ctx, "site_title", "mk"),
        path_to_assets="..",
        current_page_id="teams",
        title_by_lang=title_map_for_entity(ctx, team_mk),
        body_extra_html=script_team_json,
        page_meta=meta_team(
            ctx,
            team_mk,
            ctx.club_slug(team_mk),
            total_matches=len(ids_partidos_equipo),
            aliases_mk=[al for al in team_aliases_list if al != team_mk],
            logo_url=ruta_logo_principal,
        ),
    )


def render_club_redirect_stubs(ctx: SiteContext) -> dict[str, str]:
    """Generate HTML redirect stubs for historical club aliases."""
    continuity = ctx.pipe.dictionaries.club_continuity
    mapa_lat = ctx.pipe.dictionaries.mapa_nombres_latinos
    stubs: dict[str, str] = {}
    seen_old: set[str] = set()
    for rule in continuity:
        old_nm = rule.old_name
        if not old_nm or old_nm in seen_old:
            continue
        seen_old.add(old_nm)
        canon_nm = resolver_club_canonico(old_nm, continuity)
        if not canon_nm or old_nm == canon_nm:
            continue
        old_slug = generar_id_seguro(old_nm, mapa_lat) or ""
        canon_slug = ctx.club_slug(canon_nm)
        if old_slug and canon_slug and old_slug != canon_slug:
            target_file = f"{canon_slug}.html"
            abs_canon = canonical_url(f"{CARPETAS['timovi']}/{target_file}")
            stubs[f"{old_slug}.html"] = (
                '<!DOCTYPE html>\n<html lang="mk">\n<head>\n'
                '  <meta charset="UTF-8">\n'
                '  <meta name="robots" content="noindex">\n'
                f'  <link rel="canonical" href="{abs_canon}">\n'
                f'  <meta http-equiv="refresh" content="0; url={target_file}">\n'
                "  <title>Redirecting\u2026</title>\n"
                f'  <script>window.location.replace("{target_file}" + window.location.search + window.location.hash);</script>\n'
                "</head>\n<body>\n"
                f'  <p><a href="{target_file}">{target_file}</a></p>\n'
                "</body>\n</html>\n"
            )
    return stubs
