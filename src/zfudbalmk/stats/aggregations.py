"""Aggregated player, team, competition, referee, stadium, and staff statistics."""
from __future__ import annotations

import math
import re
from collections import defaultdict
from datetime import date, datetime
from functools import lru_cache
from typing import Any

from ..clock import Clock
from ..dictionaries import (
    normalizar_categoria_competicion,
    nt_category_sort_rank,
    obtener_clave_categoria_partido,
    resolver_club_canonico,
)
from ..pipeline.models import PipelineResult
from ..text.minutes import calcular_minuto_sort
from ..text.slug import generar_id_seguro
from ..text.translit import cyr_to_lat_diacritics

_EPOCH = date(1970, 1, 1)
_RE_HYPHEN_CAP = re.compile(r"(?<=[^\W\d_]{2}-)[^\W\d_]")
_RE_CUP_FILTER = re.compile(r"\u043a\u0443\u043f|kup", re.IGNORECASE)
_RE_HHMM = re.compile(r"^(\d{1,2}):(\d{2})")
_RE_DIGITS = re.compile(r"^[0-9]+$")
_RE_SLASH_SPLIT = re.compile(r"\s*/\s*")
_MAKEDONIJA = "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430"
_REPREZ = "\u0420\u0435\u043f\u0440\u0435\u0437\u0435\u043d\u0442\u0430\u0446\u0438\u0458\u0430"


def _upper_if_lower(m: re.Match[str]) -> str:
    ch = m.group(0)
    return ch.upper() if ch.islower() else ch


@lru_cache(maxsize=4096)
def _parse_ddmmyyyy_str(s: str) -> date | None:
    st = s.strip()
    if len(st) == 10 and st[2] == "." and st[5] == ".":
        try:
            return date(int(st[6:10]), int(st[3:5]), int(st[0:2]))
        except ValueError:
            return None
    return None


def _parse_ddmmyyyy(val: Any) -> date | None:
    if val is None:
        return None
    if isinstance(val, str):
        return _parse_ddmmyyyy_str(val)
    if isinstance(val, date) and not isinstance(val, datetime):
        return val
    return _parse_ddmmyyyy_str(str(val))


def _r_date_int(d: date | None) -> int | None:
    if d is None:
        return None
    return (d - _EPOCH).days


def _desc_str_key(s: str | None) -> tuple[int, list[int]]:
    if s is None:
        return (1, [])
    return (0, [-ord(ch) for ch in s] + [1])


def _normalizar_minuto_evento(val: Any) -> float | None:
    if val is None:
        return None
    try:
        m_num = float(val)
    except (TypeError, ValueError):
        return None
    if math.isnan(m_num):
        return None
    m_int_str = str(int(m_num))
    if m_num > 140 and len(m_int_str) >= 3:
        if m_int_str.startswith(("105", "120")) and len(m_int_str) >= 4:
            return float(m_int_str[:3])
        return float(m_int_str[:2])
    return m_num


def _normalizar_teamnames_mk(team_names: str | None, conv_map: dict[str, str]) -> str | None:
    if team_names is None:
        return None
    s = str(team_names).strip()
    if not s or s.lower() == "na":
        return None
    teams = [t.strip() for t in _RE_SLASH_SPLIT.split(s)]
    teams = [t for t in teams if t and t.lower() != "na"]
    if not teams:
        return None
    if conv_map:
        mapped_teams: list[str] = []
        for t in teams:
            t_norm = t.replace("\u00A0", " ").strip().lower()
            mapped = conv_map.get(t_norm)
            val = mapped.strip() if (mapped is not None and mapped.strip()) else t
            if val and val.lower() != "na":
                mapped_teams.append(val)
        teams = mapped_teams
    if not teams:
        return None
    seen: set[str] = set()
    uniq: list[str] = []
    for t in teams:
        if t not in seen:
            seen.add(t)
            uniq.append(t)
    return " / ".join(uniq)


def _orden_cronologico_forma_key(row: dict[str, Any]) -> tuple[float, float, float, float]:
    dt = _parse_ddmmyyyy(row.get("fecha"))
    fecha_num = float(_r_date_int(dt)) if dt is not None else math.inf

    hora_raw = str(row.get("hora") or "").strip()
    mh = _RE_HHMM.match(hora_raw)
    if mh:
        h_int, m_int = int(mh.group(1)), int(mh.group(2))
        hora_sec = float(h_int * 3600 + m_int * 60) if (h_int > 0 or m_int > 0) else math.inf
    else:
        hora_sec = math.inf

    try:
        j_ord = float(str(row.get("jornada"))) if row.get("jornada") is not None else math.inf
    except ValueError:
        j_ord = math.inf

    try:
        id_ord = float(str(row.get("id_partido"))) if row.get("id_partido") is not None else math.inf
    except ValueError:
        id_ord = math.inf

    return (fecha_num, hora_sec, j_ord, id_ord)


def compute_jugadoras_stats_df(pipe: PipelineResult, clock: Clock) -> list[dict[str, Any]]:
    """Aggregate career statistics and bio metadata per player (club totals separated from NT)."""
    if not pipe.apariciones_df:
        return []

    dicts = pipe.dictionaries
    today = clock.today

    nt_match_ids: set[str] = set()
    nt_cat_by_mid: dict[str, str] = {}
    for p in pipe.partidos_df:
        if p.get("es_partido_seleccion") is True and p.get("id_partido") is not None:
            mid_s = str(p["id_partido"])
            nt_match_ids.add(mid_s)
            nt_cat_by_mid[mid_s] = str(p.get("categoria") or "A")

    # Group appearances by id, excluding foreign opponents and keeping club vs NT separate
    dom_ap_by_id: dict[str, list[dict[str, Any]]] = defaultdict(list)
    nt_ap_by_id: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for ap in pipe.apariciones_df:
        if ap.get("is_foreign_opponent"):
            continue
        pid = ap.get("id")
        if pid is None:
            continue
        pid_s = str(pid)
        mid_s = str(ap.get("id_partido") or "")
        if mid_s in nt_match_ids:
            if ap.get("equipo") == _MAKEDONIJA:
                nt_ap_by_id[pid_s].append(ap)
        else:
            dom_ap_by_id[pid_s].append(ap)

    dom_goals_by_id: dict[str, int] = defaultdict(int)
    nt_goals_by_id: dict[str, int] = defaultdict(int)
    nt_senior_goals_by_id: dict[str, int] = defaultdict(int)
    for g in pipe.goles_df_unificado:
        if g.get("id") is not None and g.get("tipo") == "Normal":
            pid_s = str(g["id"])
            mid_s = str(g.get("id_partido") or "")
            if mid_s in nt_match_ids:
                if pid_s in nt_ap_by_id:
                    nt_goals_by_id[pid_s] += 1
                    if nt_cat_by_mid.get(mid_s) == "A":
                        nt_senior_goals_by_id[pid_s] += 1
            else:
                dom_goals_by_id[pid_s] += 1

    dom_yellows_by_id: dict[str, int] = defaultdict(int)
    dom_reds_by_id: dict[str, int] = defaultdict(int)
    nt_yellows_by_id: dict[str, int] = defaultdict(int)
    nt_reds_by_id: dict[str, int] = defaultdict(int)
    for t in pipe.tarjetas_df_unificado:
        if t.get("id") is not None:
            pid_s = str(t["id"])
            mid_s = str(t.get("id_partido") or "")
            is_nt_t = mid_s in nt_match_ids
            if t.get("tipo") == "Amarilla":
                if is_nt_t:
                    if pid_s in nt_ap_by_id:
                        nt_yellows_by_id[pid_s] += 1
                else:
                    dom_yellows_by_id[pid_s] += 1
            elif t.get("tipo") == "Roja":
                if is_nt_t:
                    if pid_s in nt_ap_by_id:
                        nt_reds_by_id[pid_s] += 1
                else:
                    dom_reds_by_id[pid_s] += 1

    bio_by_id: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for b in pipe.posiciones_procesadas_df:
        if b.get("id") is not None:
            bio_by_id[str(b["id"])].append(b)

    trans_by_mk: dict[str, dict[str, str | None]] = defaultdict(dict)
    for entry in dicts.mapa_nombres_jugadoras_long:
        mk = entry.get("original_mk")
        lg = entry.get("lang")
        if mk is not None and lg is not None and lg not in trans_by_mk[mk]:
            trans_by_mk[mk][lg] = entry.get("translated_name")

    nat_by_lower: dict[str, list[Any]] = defaultdict(list)
    for e in dicts.mapeo_completo:
        nat_by_lower[e.clave_lower].append(e)

    other_langs = [lg for lg in dicts.idiomas_soportados if lg != "mk"]
    rows: list[dict[str, Any]] = []

    all_pids = sorted(set(dom_ap_by_id.keys()) | set(nt_ap_by_id.keys()))
    for pid in all_pids:
        dom_aps = dom_ap_by_id.get(pid, [])
        nt_aps = nt_ap_by_id.get(pid, [])
        ref_aps = dom_aps if dom_aps else nt_aps
        first_nm = str(ref_aps[0]["nombre"])
        pname_mk = _RE_HYPHEN_CAP.sub(_upper_if_lower, first_nm)
        last_team = dom_aps[-1].get("equipo") if dom_aps else None
        called_up = len({a["id_partido"] for a in dom_aps})
        starter = sum(1 for a in dom_aps if a.get("tipo") == "Titular")
        minutes = sum(float(a["minutos_jugados"]) for a in dom_aps if a.get("minutos_jugados") is not None)
        played = sum(1 for a in dom_aps if a.get("minutos_jugados") is not None and float(a["minutos_jugados"]) > 0)
        goals = dom_goals_by_id.get(pid, 0)
        yellows = dom_yellows_by_id.get(pid, 0)
        reds = dom_reds_by_id.get(pid, 0)

        nt_called_up = len({a["id_partido"] for a in nt_aps})
        nt_starter = sum(1 for a in nt_aps if a.get("tipo") == "Titular")
        nt_minutes = sum(float(a["minutos_jugados"]) for a in nt_aps if a.get("minutos_jugados") is not None)
        nt_played = sum(1 for a in nt_aps if a.get("minutos_jugados") is not None and float(a["minutos_jugados"]) > 0)
        nt_senior_played = sum(
            1
            for a in nt_aps
            if a.get("minutos_jugados") is not None
            and float(a["minutos_jugados"]) > 0
            and nt_cat_by_mid.get(str(a.get("id_partido") or "")) == "A"
        )
        nt_cats = sorted(
            {nt_cat_by_mid.get(str(a.get("id_partido") or ""), "A") for a in nt_aps},
            key=nt_category_sort_rank,
        )

        tmap = trans_by_mk.get(pname_mk, {})
        fallback_lat = cyr_to_lat_diacritics(pname_mk)
        names_langs = {"PlayerName_mk": pname_mk}
        for lg in other_langs:
            v = tmap.get(lg)
            names_langs[f"PlayerName_{lg}"] = v if v is not None else fallback_lat

        bios = bio_by_id.get(pid) or [
            {
                "posicion_final_unificada": None,
                "primary_position": None,
                "secondary_positions": [],
                "nacionalidad": None,
                "fecha_nacimiento": None,
                "ciudad_nacimiento": None,
            }
        ]
        b = bios[0]
        dob = b.get("fecha_nacimiento")
        edad = math.floor((today - dob).days / 365.25) if dob is not None else None
        nat = b.get("nacionalidad")
        clave_l = nat.strip().lower() if isinstance(nat, str) else None
        nat_matches = nat_by_lower.get(clave_l) if clave_l is not None else None
        nm_entry = nat_matches[0] if nat_matches else None
        rec: dict[str, Any] = {"id": pid}
        rec["PlayerName_mk"] = names_langs["PlayerName_mk"]
        for lg in other_langs:
            rec[f"PlayerName_{lg}"] = names_langs[f"PlayerName_{lg}"]
        rec.update(
            {
                "Team": last_team,
                "posicion_final_unificada": b.get("posicion_final_unificada"),
                "primary_position": b.get("primary_position"),
                "secondary_positions": list(b.get("secondary_positions") or []),
                "fecha_nacimiento": dob,
                "ciudad_nacimiento": b.get("ciudad_nacimiento"),
                "nacionalidad": nat,
                "edad": edad,
                "codigo_iso": nm_entry.codigo_iso if nm_entry is not None else None,
                "nombre_macedonio": nm_entry.nombre_macedonio if nm_entry is not None else None,
                "CalledUp": called_up,
                "Played": played,
                "Starter": starter,
                "Minutes": minutes,
                "Goals": goals,
                "Yellows": yellows,
                "Reds": reds,
                "NT_CalledUp": nt_called_up,
                "NT_Played": nt_played,
                "NT_Starter": nt_starter,
                "NT_Minutes": nt_minutes,
                "NT_Goals": nt_goals_by_id.get(pid, 0),
                "NT_Yellows": nt_yellows_by_id.get(pid, 0),
                "NT_Reds": nt_reds_by_id.get(pid, 0),
                "NT_Senior_Played": nt_senior_played,
                "NT_Senior_Goals": nt_senior_goals_by_id.get(pid, 0),
                "NT_Categories": nt_cats,
                "is_nt_only": (len(dom_aps) == 0 and len(nt_aps) > 0),
            }
        )
        rows.append(rec)

    # Stable sort: arrange(desc(Goals), desc(Minutes)) for club; NT-only players ordered by NT goals/minutes
    rows.sort(key=lambda r: (-r["Goals"], -r["Minutes"], -r["NT_Goals"], -r["NT_Minutes"]))
    return rows


def compute_standings_and_form(
    pipe: PipelineResult,
) -> tuple[list[dict[str, Any]], list[dict[str, Any]], list[dict[str, Any]]]:
    """Compute league standings, last-5 competition form, and club category form."""
    partidos_by_comp: dict[tuple[str | None, str | None], list[dict[str, Any]]] = defaultdict(list)
    for p in pipe.partidos_df:
        partidos_by_comp[(p.get("competicion_nombre"), p.get("competicion_temporada"))].append(p)

    sanc_by_comp_team: dict[tuple[str, str, str], list[float]] = defaultdict(list)
    for s in pipe.sanciones_clubes_df:
        sanc_by_comp_team[(s["competicion_nombre"], s["competicion_temporada"], str(s["equipo"]))].append(
            float(s["puntos_deducidos"])
        )

    # Filter league competitions (not reprezentacija, not cup) and sort C-locale by (id, nombre, temporada)
    league_groups_seen: set[tuple[str, str, str]] = set()
    league_groups: list[tuple[str, str, str]] = []
    for c in pipe.competiciones_unicas_df:
        cid = str(c["competicion_id"])
        cn = str(c["competicion_nombre"])
        ct = str(c["competicion_temporada"])
        if cid == "reprezentacija" or _RE_CUP_FILTER.search(cn):
            continue
        k = (cid, cn, ct)
        if k not in league_groups_seen:
            league_groups_seen.add(k)
            league_groups.append(k)
    league_groups.sort()

    standings_out: list[dict[str, Any]] = []
    forma_comp_out: list[dict[str, Any]] = []

    for cid, cn, ct in league_groups:
        p_raw = [
            p
            for p in partidos_by_comp.get((cn, ct), ())
            if p.get("id_partido") is not None
            and p.get("es_cancelado") is not True
            and p.get("es_retirado") is not True
            and p.get("es_programado") is not True
        ]
        if not p_raw:
            continue

        # Compute calculated goals (awarded matches become 3-0 / 0-3, official draws preserve gl, gv)
        p_calc: list[tuple[dict[str, Any], float | None, float | None]] = []
        for p in p_raw:
            gl = float(p["goles_local"]) if p.get("goles_local") is not None else None
            gv = float(p["goles_visitante"]) if p.get("goles_visitante") is not None else None
            if p.get("es_resultado_oficial") is True and gl is not None and gv is not None:
                if gl > gv:
                    gl_c, gv_c = 3.0, 0.0
                elif gv > gl:
                    gl_c, gv_c = 0.0, 3.0
                else:
                    gl_c, gv_c = gl, gv
            else:
                gl_c, gv_c = gl, gv
            p_calc.append((p, gl_c, gv_c))

        # 11.2 Standings (ignore unplayed/scoreless matches with missing scores)
        team_stats: dict[str, list[float]] = {}
        # [P, Pts, W, D, L, GF, GA]
        for p, gl_c, gv_c in p_calc:
            for team, gf, ga in ((p.get("local"), gl_c, gv_c), (p.get("visitante"), gv_c, gl_c)):
                if team is None:
                    continue
                t = str(team)
                st = team_stats.get(t)
                if st is None:
                    st = [0.0, 0.0, 0.0, 0.0, 0.0, 0.0, 0.0]
                    team_stats[t] = st
                if gf is None or ga is None:
                    continue
                st[0] += 1.0
                if gf > ga:
                    st[1] += 3.0
                    st[2] += 1.0
                elif gf < ga:
                    st[4] += 1.0
                else:
                    st[1] += 1.0
                    st[3] += 1.0
                st[5] += gf
                st[6] += ga

        comp_standings: list[dict[str, Any]] = []
        for t in sorted(team_stats.keys()):
            p_cnt, pts, w, d, l_cnt, gf, ga = team_stats[t]
            gd = gf - ga
            sancs = sanc_by_comp_team.get((cn, ct, t)) or [0.0]
            for ded in sancs:
                comp_standings.append(
                    {
                        "competicion_id": cid,
                        "competicion_nombre": cn,
                        "competicion_temporada": ct,
                        "team": t,
                        "P": int(p_cnt),
                        "Pts": pts - ded,
                        "W": int(w),
                        "D": int(d),
                        "L": int(l_cnt),
                        "GF": gf,
                        "GA": ga,
                        "GD": gd,
                        "puntos_deducidos": ded,
                    }
                )
        # Stable sort: desc(Pts), desc(GD), desc(GF) (preserving C-locale team order on ties)
        comp_standings.sort(key=lambda r: (-r["Pts"], -r["GD"], -r["GF"]))
        for pos, row in enumerate(comp_standings, start=1):
            row["Pos"] = pos
            standings_out.append(row)

        # 11.2b Last-5 form per competition
        p_calc_ordered = sorted(p_calc, key=lambda item: _orden_cronologico_forma_key(item[0]))
        form_by_team: dict[str, list[dict[str, Any]]] = defaultdict(list)
        for p, gl_c, gv_c in p_calc_ordered:
            if gl_c is None or gv_c is None:
                continue
            mid = str(p["id_partido"])
            fecha = str(p["fecha"]) if p.get("fecha") is not None else None
            jornada = str(p["jornada"]) if p.get("jornada") is not None else None
            loc = str(p["local"])
            vis = str(p["visitante"])
            es_of = p.get("es_resultado_oficial") is True

            res_l = "W" if gl_c > gv_c else ("L" if gl_c < gv_c else "D")
            res_v = "W" if gv_c > gl_c else ("L" if gv_c < gl_c else "D")

            form_by_team[loc].append(
                {
                    "competicion_id": cid,
                    "competicion_nombre": cn,
                    "competicion_temporada": ct,
                    "team": loc,
                    "id_partido": mid,
                    "fecha": fecha,
                    "jornada": jornada,
                    "local_team": loc,
                    "away_team": vis,
                    "opponent": vis,
                    "is_home": True,
                    "gl_calc": gl_c,
                    "gv_calc": gv_c,
                    "gf": gl_c,
                    "ga": gv_c,
                    "es_resultado_oficial": es_of,
                    "result": res_l,
                }
            )
            form_by_team[vis].append(
                {
                    "competicion_id": cid,
                    "competicion_nombre": cn,
                    "competicion_temporada": ct,
                    "team": vis,
                    "id_partido": mid,
                    "fecha": fecha,
                    "jornada": jornada,
                    "local_team": loc,
                    "away_team": vis,
                    "opponent": loc,
                    "is_home": False,
                    "gl_calc": gl_c,
                    "gv_calc": gv_c,
                    "gf": gv_c,
                    "ga": gl_c,
                    "es_resultado_oficial": es_of,
                    "result": res_v,
                }
            )

        for t in sorted(form_by_team.keys()):
            tail5 = form_by_team[t][-5:]
            for idx_f, frow in enumerate(tail5, start=1):
                frow["pos_in_form"] = idx_f
                forma_comp_out.append(frow)

    # 11.2b Recent form by canonical club and category
    continuity = pipe.dictionaries.club_continuity
    p_valid_cat = [
        p
        for p in pipe.partidos_df
        if p.get("id_partido") is not None
        and p.get("es_partido_seleccion") is not True
        and p.get("es_programado") is not True
        and not (p.get("es_cancelado") is True and p.get("es_resultado_oficial") is not True)
        and p.get("goles_local") is not None
        and p.get("goles_visitante") is not None
    ]
    p_valid_cat.sort(key=_orden_cronologico_forma_key)

    cat_form_groups: dict[tuple[str, str], list[dict[str, Any]]] = defaultdict(list)
    for p in p_valid_cat:
        cat_k = obtener_clave_categoria_partido(p.get("categoria"), p.get("competicion_nombre"))
        gl = float(p["goles_local"])
        gv = float(p["goles_visitante"])
        mid = str(p["id_partido"])
        fecha = str(p["fecha"]) if p.get("fecha") is not None else None
        jornada = str(p["jornada"]) if p.get("jornada") is not None else None
        temp = str(p["competicion_temporada"]) if p.get("competicion_temporada") is not None else None
        loc = str(p["local"])
        vis = str(p["visitante"])
        es_of = p.get("es_resultado_oficial") is True
        loc_c = resolver_club_canonico(loc, continuity) or loc
        vis_c = resolver_club_canonico(vis, continuity) or vis

        cat_form_groups[(loc_c, cat_k)].append(
            {
                "team": loc_c,
                "category_key": cat_k,
                "id_partido": mid,
                "fecha": fecha,
                "jornada": jornada,
                "competicion_temporada": temp,
                "opponent": vis,
                "is_home": True,
                "gf": gl,
                "ga": gv,
                "es_resultado_oficial": es_of,
                "result": "W" if gl > gv else ("L" if gl < gv else "D"),
            }
        )
        cat_form_groups[(vis_c, cat_k)].append(
            {
                "team": vis_c,
                "category_key": cat_k,
                "id_partido": mid,
                "fecha": fecha,
                "jornada": jornada,
                "competicion_temporada": temp,
                "opponent": loc,
                "is_home": False,
                "gf": gv,
                "ga": gl,
                "es_resultado_oficial": es_of,
                "result": "W" if gv > gl else ("L" if gv < gl else "D"),
            }
        )

    forma_cat_out: list[dict[str, Any]] = []
    for k in sorted(cat_form_groups.keys()):
        tail5 = cat_form_groups[k][-5:]
        for idx_f, frow in enumerate(tail5, start=1):
            frow["pos_in_form"] = idx_f
            forma_cat_out.append(frow)

    return standings_out, forma_comp_out, forma_cat_out


def compute_comp_player_tables(
    pipe: PipelineResult,
) -> tuple[list[dict[str, Any]], list[dict[str, Any]], list[dict[str, Any]], dict[tuple[str, str, str], tuple[str | None, str | None]]]:
    """Compute scorers, sanctions, and goalkeepers tables per competition."""
    conv = pipe.dictionaries.mapa_conversiones
    partidos_by_id: dict[str, dict[str, Any]] = {}
    for p in pipe.partidos_df:
        mid = p.get("id_partido")
        if mid is not None and mid not in partidos_by_id:
            partidos_by_id[mid] = p

    comp_id_by_key: dict[tuple[str, str], list[str]] = defaultdict(list)
    for c in pipe.competiciones_unicas_df:
        cid = str(c["competicion_id"])
        if cid != "reprezentacija":
            comp_id_by_key[(str(c["competicion_nombre"]), str(c["competicion_temporada"]))].append(cid)

    # equipos_por_jugadora_comp: (id, comp_nombre, comp_temporada) -> (TeamNames_mk, LastTeam_mk)
    ap_team_groups: dict[tuple[str, str, str], list[tuple[date | None, int, str | None]]] = defaultdict(list)
    for idx_ap, ap in enumerate(pipe.apariciones_df):
        if ap.get("is_foreign_opponent"):
            continue
        pid = ap.get("id")
        if pid is None:
            continue
        p = partidos_by_id.get(ap["id_partido"])
        if p is not None and p.get("es_partido_seleccion") is True:
            continue
        cn = (p.get("competicion_nombre") if p is not None else None) or ap.get("competicion_nombre")
        ct = (p.get("competicion_temporada") if p is not None else None) or ap.get("competicion_temporada")
        dt = _parse_ddmmyyyy(p.get("fecha") if p is not None else None)
        ap_team_groups[(str(pid), str(cn or ""), str(ct or ""))].append((dt, idx_ap, ap.get("equipo")))

    equipos_por_jugadora_comp: dict[tuple[str, str, str], tuple[str | None, str | None]] = {}
    for k, items in ap_team_groups.items():
        # TeamNames_mk: unique non-NA in original order
        seen_t: set[str] = set()
        uniq_t: list[str] = []
        for _, _, eq in items:
            if eq is not None and eq not in seen_t:
                seen_t.add(eq)
                uniq_t.append(eq)
        tn_raw = " / ".join(uniq_t)
        tn_norm = _normalizar_teamnames_mk(tn_raw, conv)

        # LastTeam_mk: order(fecha_dt, decreasing=TRUE, na.last=TRUE) -> first non-NA team
        # Stable sort: non-NA descending by date, preserving original order on ties; NAs last
        sorted_items = sorted(
            items,
            key=lambda t: (1, 0, t[1]) if t[0] is None else (0, -t[0].toordinal(), t[1]),
        )
        last_raw = next((eq for _, _, eq in sorted_items if eq is not None), None)
        last_norm = _normalizar_teamnames_mk(last_raw, conv)
        equipos_por_jugadora_comp[k] = (tn_norm, last_norm)

    # --- 1. stats_goleadoras_por_comp_df ---
    goal_groups: dict[tuple[str, str, str], list[tuple[int | None, date | None, float | None, float]]] = defaultdict(list)
    for g in pipe.goles_df_unificado:
        if g.get("tipo") != "Normal" or g.get("id") is None:
            continue
        p = partidos_by_id.get(g["id_partido"])
        if p is None:
            continue
        cn = str(p.get("competicion_nombre") or "")
        ct = str(p.get("competicion_temporada") or "")
        j_trim = str(p.get("jornada") or "").strip()
        j_num = int(j_trim) if _RE_DIGITS.match(j_trim) else None
        f_dt = _parse_ddmmyyyy(p.get("fecha"))
        round_ord = j_num if j_num is not None else _r_date_int(f_dt)

        h_raw = str(p.get("hora") or "").strip()
        mh = _RE_HHMM.match(h_raw)
        h_min = float(int(mh.group(1)) * 60 + int(mh.group(2))) if mh else None
        m_sort = calcular_minuto_sort(g.get("minuto"))
        goal_groups[(str(g["id"]), cn, ct)].append((round_ord, f_dt, h_min, m_sort))

    scorers_out: list[dict[str, Any]] = []
    # R's right_join(equipos_por_jugadora_comp, goal_summary) keeps keys in equipos order then unmatched keys
    goal_keys_ordered: list[tuple[str, str, str]] = []
    seen_gk: set[tuple[str, str, str]] = set()
    for k in sorted(equipos_por_jugadora_comp.keys()):
        if k in goal_groups:
            seen_gk.add(k)
            goal_keys_ordered.append(k)
    for k in sorted(goal_groups.keys()):
        if k not in seen_gk:
            goal_keys_ordered.append(k)

    max_date_sentinel = date(9999, 12, 31)
    for pid, cn, ct in goal_keys_ordered:
        cids = comp_id_by_key.get((cn, ct))
        if not cids:
            continue
        entries = goal_groups[(pid, cn, ct)]
        # order(coalesce(.round_ord, 9999999), coalesce(.f_dt, 9999-12-31), coalesce(.h_min, 9999), coalesce(.m_sort, 999))
        # Take the LAST element (latest goal)
        indexed = list(enumerate(entries))
        indexed.sort(
            key=lambda t: (
                t[1][0] if t[1][0] is not None else 9999999,
                t[1][1] if t[1][1] is not None else max_date_sentinel,
                t[1][2] if t[1][2] is not None else 9999.0,
                t[1][3],
                t[0],
            )
        )
        last_round_ord, last_date, last_h_min, last_m_sort = indexed[-1][1]
        tn_mk, lt_mk = equipos_por_jugadora_comp.get((pid, cn, ct), (None, None))
        for cid in cids:
            scorers_out.append(
                {
                    "id": pid,
                    "competicion_nombre": cn,
                    "competicion_temporada": ct,
                    "TeamNames_mk": tn_mk,
                    "LastTeam_mk": lt_mk,
                    "Goals": len(entries),
                    "last_goal_round_ord": last_round_ord,
                    "last_goal_min_sort": last_m_sort,
                    "last_goal_date": last_date,
                    "last_goal_hora_min": last_h_min,
                    "competicion_id": cid,
                }
            )

    scorers_out.sort(
        key=lambda r: (
            r["competicion_id"],
            -r["Goals"],
            r["last_goal_round_ord"] if r["last_goal_round_ord"] is not None else 9999999,
            r["last_goal_min_sort"] if r["last_goal_min_sort"] is not None else 999.0,
            r["last_goal_date"] if r["last_goal_date"] is not None else max_date_sentinel,
            r["last_goal_hora_min"] if r["last_goal_hora_min"] is not None else 9999.0,
            r["id"],
        )
    )
    # Pos = min_rank(desc(Goals)) per competicion_id
    cur_cid: str | None = None
    rank_in_comp = 0
    prev_goals: int | None = None
    cur_pos = 1
    for r in scorers_out:
        if r["competicion_id"] != cur_cid:
            cur_cid = r["competicion_id"]
            rank_in_comp = 1
            prev_goals = r["Goals"]
            cur_pos = 1
        else:
            rank_in_comp += 1
            if r["Goals"] != prev_goals:
                cur_pos = rank_in_comp
                prev_goals = r["Goals"]
        r["Pos"] = cur_pos

    # --- 2. stats_sanciones_por_comp_df ---
    card_groups: dict[tuple[str, str, str], list[int]] = {}
    for t in pipe.tarjetas_df_unificado:
        if t.get("id") is None:
            continue
        p = partidos_by_id.get(t["id_partido"])
        if p is None:
            continue
        k = (str(t["id"]), str(p.get("competicion_nombre") or ""), str(p.get("competicion_temporada") or ""))
        c = card_groups.get(k)
        if c is None:
            c = [0, 0]
            card_groups[k] = c
        if t.get("tipo") == "Amarilla":
            c[0] += 1
        elif t.get("tipo") == "Roja":
            c[1] += 1

    card_keys_ordered: list[tuple[str, str, str]] = []
    seen_ck: set[tuple[str, str, str]] = set()
    for k in sorted(equipos_por_jugadora_comp.keys()):
        if k in card_groups and (card_groups[k][0] > 0 or card_groups[k][1] > 0):
            seen_ck.add(k)
            card_keys_ordered.append(k)
    for k in sorted(card_groups.keys()):
        if k not in seen_ck and (card_groups[k][0] > 0 or card_groups[k][1] > 0):
            card_keys_ordered.append(k)

    sanc_by_cid: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for pid, cn, ct in card_keys_ordered:
        cids = comp_id_by_key.get((cn, ct))
        if not cids:
            continue
        yc, rc = card_groups[(pid, cn, ct)]
        tn_mk, lt_mk = equipos_por_jugadora_comp.get((pid, cn, ct), (None, None))
        for cid in cids:
            sanc_by_cid[cid].append(
                {
                    "id": pid,
                    "competicion_nombre": cn,
                    "competicion_temporada": ct,
                    "TeamNames_mk": tn_mk,
                    "LastTeam_mk": lt_mk,
                    "YellowCards": yc,
                    "RedCards": rc,
                    "competicion_id": cid,
                }
            )

    sanctions_out: list[dict[str, Any]] = []
    for cid in sorted(sanc_by_cid.keys()):
        grp = sanc_by_cid[cid]
        grp.sort(key=lambda r: (-r["RedCards"], -r["YellowCards"]))
        min_pos_by_pair: dict[tuple[int, int], int] = {}
        for idx_r, r in enumerate(grp, start=1):
            pk = (r["RedCards"], r["YellowCards"])
            if pk not in min_pos_by_pair:
                min_pos_by_pair[pk] = idx_r
            r["Pos"] = min_pos_by_pair[pk]
            sanctions_out.append(r)

    # --- 3. stats_porteras_por_comp_df ---
    # mapa_partido_jugadora_a_equipo_global: (id, id_partido) -> list[distinct equipo]
    ap_team_by_id_match: dict[tuple[str, str], list[str | None]] = defaultdict(list)
    for ap in pipe.apariciones_df:
        pid = ap.get("id")
        mid = ap.get("id_partido")
        if pid is not None and mid is not None:
            eq = ap.get("equipo")
            lst = ap_team_by_id_match[(str(pid), str(mid))]
            if eq not in lst:
                lst.append(eq)

    # goles_recibidos_df: indexed by (id_partido, equipo_conceded) -> list[minuto_gol_normalizado]
    conceded_by_match_team: dict[tuple[str, str], list[float | None]] = defaultdict(list)
    for g in pipe.goles_df_unificado:
        mid = str(g["id_partido"])
        p = partidos_by_id.get(mid)
        if p is None:
            continue
        loc = p.get("local")
        vis = p.get("visitante")
        gid = str(g["id"]) if g.get("id") is not None else None
        eq_list = ap_team_by_id_match.get((gid, mid)) if gid is not None else None
        min_norm = _normalizar_minuto_evento(g.get("minuto"))
        g_tipo = g.get("tipo")
        if eq_list:
            for eq_can in eq_list:
                if eq_can is not None:
                    if g_tipo == "Autogol":
                        conceded = eq_can
                    else:
                        conceded = vis if eq_can == loc else loc
                else:
                    ea = str(g.get("equipo_acreditado") or "").strip().lower()
                    loc_l = str(loc or "").strip().lower()
                    conceded = vis if ea == loc_l else loc
                if conceded is not None:
                    conceded_by_match_team[(mid, str(conceded))].append(min_norm)
        else:
            ea = str(g.get("equipo_acreditado") or "").strip().lower()
            loc_l = str(loc or "").strip().lower()
            conceded = vis if ea == loc_l else loc
            if conceded is not None:
                conceded_by_match_team[(mid, str(conceded))].append(min_norm)

    # porteras_apariciones_df -> join goles_recibidos_df -> group_by(...)
    gk_match_groups: dict[tuple[Any, ...], int] = defaultdict(int)
    for ap in pipe.apariciones_df:
        if ap.get("es_portera") is not True or ap.get("id") is None:
            continue
        mj = ap.get("minutos_jugados")
        if mj is None or float(mj) <= 0:
            continue
        mid = str(ap["id_partido"])
        p = partidos_by_id.get(mid)
        cn = (p.get("competicion_nombre") if p is not None else None) or ap.get("competicion_nombre")
        ct = (p.get("competicion_temporada") if p is not None else None) or ap.get("competicion_temporada")
        dur = float(p["duracion_partido"]) if (p is not None and p.get("duracion_partido") is not None) else 90.0
        cat = p.get("categoria") if p is not None else None
        cat_norm = normalizar_categoria_competicion(cat, ap.get("competicion_nombre"))
        if cat_norm in ("\u041a\u0430\u0434\u0435\u0442\u0438", "\u041a\u0430\u0434\u0435\u0442\u0441\u043a\u0430"):
            ga_base = 60.0
        elif cat_norm in (
            "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438",
            "\u041c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430",
            "\u041f\u0435\u0442\u043b\u0438\u045a\u0430",
            "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430",
        ):
            ga_base = 80.0
        else:
            ga_base = 90.0

        me_n = _normalizar_minuto_evento(ap.get("min_entra"))
        ms_n = _normalizar_minuto_evento(ap.get("min_sale"))
        fue_s = bool(ap.get("fue_sustituido"))

        gkey = (
            str(ap["id"]),
            mid,
            str(cn or ""),
            str(ct or ""),
            me_n,
            ms_n,
            float(mj),
            dur,
            ga_base,
            fue_s,
        )
        # Ensure key exists even if 0 goals conceded
        if gkey not in gk_match_groups:
            gk_match_groups[gkey] = 0

        eq = ap.get("equipo")
        if eq is not None and me_n is not None and ms_n is not None:
            for gm in conceded_by_match_team.get((mid, str(eq)), ()):
                if gm is not None and me_n <= gm <= ms_n:
                    gk_match_groups[gkey] += 1

    # Aggregate per (id, competicion_nombre, competicion_temporada)
    gk_agg: dict[tuple[str, str, str], list[Any]] = {}
    # [Minutes, GA, CS, has_60, has_80]
    for gkey, ga_partido in gk_match_groups.items():
        pid, _, cn, ct, me_n, ms_n, mj, dur, ga_base, fue_s = gkey
        ak = (pid, cn, ct)
        st = gk_agg.get(ak)
        if st is None:
            st = [0.0, 0, 0, False, False]
            gk_agg[ak] = st
        st[0] += mj
        st[1] += ga_partido
        partido_completo = me_n is not None and ms_n is not None and me_n <= 0 and ms_n >= dur and (not fue_s)
        if partido_completo and ga_partido == 0:
            st[2] += 1
        if ga_base == 60.0:
            st[3] = True
        elif ga_base == 80.0:
            st[4] = True

    gk_by_cid: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for pid, cn, ct in sorted(gk_agg.keys()):
        cids = comp_id_by_key.get((cn, ct))
        if not cids:
            continue
        mins, ga_tot, cs_tot, has60, has80 = gk_agg[(pid, cn, ct)]
        base_m = 60.0 if has60 else (80.0 if has80 else 90.0)
        ga90 = (ga_tot / mins) * base_m if mins > 0 else 0.0
        tn_mk, lt_mk = equipos_por_jugadora_comp.get((pid, cn, ct), (None, None))
        for cid in cids:
            gk_by_cid[cid].append(
                {
                    "id": pid,
                    "competicion_nombre": cn,
                    "competicion_temporada": ct,
                    "Minutes": mins,
                    "GA": ga_tot,
                    "CS": cs_tot,
                    "GA90": ga90,
                    "TeamNames_mk": tn_mk,
                    "LastTeam_mk": lt_mk,
                    "competicion_id": cid,
                }
            )

    goalkeepers_out: list[dict[str, Any]] = []
    for cid in sorted(gk_by_cid.keys()):
        grp = gk_by_cid[cid]
        grp.sort(key=lambda r: (-r["CS"], r["GA90"], -r["Minutes"]))
        min_pos_by_triple: dict[tuple[int, float, float], int] = {}
        for idx_r, r in enumerate(grp, start=1):
            tk = (r["CS"], r["GA90"], r["Minutes"])
            if tk not in min_pos_by_triple:
                min_pos_by_triple[tk] = idx_r
            r["Pos"] = min_pos_by_triple[tk]
            goalkeepers_out.append(r)

    return scorers_out, sanctions_out, goalkeepers_out, equipos_por_jugadora_comp


def compute_profile_summaries(
    pipe: PipelineResult,
) -> tuple[
    list[dict[str, Any]],
    list[dict[str, Any]],
    list[dict[str, Any]],
    list[dict[str, Any]],
    list[dict[str, Any]],
    list[dict[str, Any]],
    list[dict[str, Any]],
]:
    """Compute Sections 11.4–11.8b (national team, player career, team, roster, referee, staff)."""
    partidos_by_id: dict[str, dict[str, Any]] = {}
    for p in pipe.partidos_df:
        mid = p.get("id_partido")
        if mid is not None and mid not in partidos_by_id:
            partidos_by_id[mid] = p

    # --- 11.4–11.5 National team career summaries (Macedonia players only) ---
    nt_ap_cat: dict[tuple[str, str], list[Any]] = {}
    # [set(mids), Played, Starter, Minutes, Official_Played, Friendly_Played, min_year, max_year]
    nt_ap_tot: dict[str, list[Any]] = {}
    # [set(mids), Played, Starter, Minutes, Official_Played, Friendly_Played, Senior_Played]
    for ap in pipe.apariciones_df:
        if ap.get("is_foreign_opponent"):
            continue
        pid = ap.get("id")
        if pid is None or ap.get("equipo") != _MAKEDONIJA:
            continue
        mid_s = str(ap.get("id_partido") or "")
        p = partidos_by_id.get(mid_s)
        if p is None or p.get("es_partido_seleccion") is not True:
            continue
        pid_s = str(pid)
        cat = str(p.get("categoria") or "A")
        is_friendly = str(p.get("nt_tipo") or "official") == "friendly"
        f_dt = _parse_ddmmyyyy(p.get("fecha"))
        yr = f_dt.year if f_dt is not None else (int(p["nt_year"]) if p.get("nt_year") else None)
        mj = ap.get("minutos_jugados")
        f_mj = float(mj) if mj is not None else 0.0
        did_play = mj is not None and f_mj > 0
        is_start = ap.get("tipo") == "Titular"

        kc = (pid_s, cat)
        sc = nt_ap_cat.get(kc)
        if sc is None:
            sc = [set(), 0, 0, 0.0, 0, 0, yr, yr]
            nt_ap_cat[kc] = sc
        sc[0].add(mid_s)
        sc[3] += f_mj
        if did_play:
            sc[1] += 1
            if is_friendly:
                sc[5] += 1
            else:
                sc[4] += 1
        if is_start:
            sc[2] += 1
        if yr is not None:
            sc[6] = yr if sc[6] is None else min(sc[6], yr)
            sc[7] = yr if sc[7] is None else max(sc[7], yr)

        st = nt_ap_tot.get(pid_s)
        if st is None:
            st = [set(), 0, 0, 0.0, 0, 0, 0]
            nt_ap_tot[pid_s] = st
        st[0].add(mid_s)
        st[3] += f_mj
        if did_play:
            st[1] += 1
            if is_friendly:
                st[5] += 1
            else:
                st[4] += 1
            if cat == "A":
                st[6] += 1
        if is_start:
            st[2] += 1

    nt_goals_cat: dict[tuple[str, str], list[int]] = defaultdict(lambda: [0, 0, 0])  # [total, off, fr]
    nt_goals_tot: dict[str, list[int]] = defaultdict(lambda: [0, 0, 0, 0])  # [total, off, fr, senior]
    for g in pipe.goles_df_unificado:
        if g.get("id") is None or g.get("tipo") != "Normal":
            continue
        mid_s = str(g.get("id_partido") or "")
        p = partidos_by_id.get(mid_s)
        if p is None or p.get("es_partido_seleccion") is not True:
            continue
        pid_s = str(g["id"])
        if pid_s not in nt_ap_tot:
            continue
        cat = str(p.get("categoria") or "A")
        is_fr = str(p.get("nt_tipo") or "official") == "friendly"
        gc = nt_goals_cat[(pid_s, cat)]
        gc[0] += 1
        gc[2 if is_fr else 1] += 1
        gt = nt_goals_tot[pid_s]
        gt[0] += 1
        gt[2 if is_fr else 1] += 1
        if cat == "A":
            gt[3] += 1

    nt_cards_cat: dict[tuple[str, str], list[int]] = defaultdict(lambda: [0, 0])
    nt_cards_tot: dict[str, list[int]] = defaultdict(lambda: [0, 0])
    for t in pipe.tarjetas_df_unificado:
        if t.get("id") is None:
            continue
        mid_s = str(t.get("id_partido") or "")
        p = partidos_by_id.get(mid_s)
        if p is None or p.get("es_partido_seleccion") is not True:
            continue
        pid_s = str(t["id"])
        if pid_s not in nt_ap_tot:
            continue
        cat = str(p.get("categoria") or "A")
        if t.get("tipo") == "Amarilla":
            nt_cards_cat[(pid_s, cat)][0] += 1
            nt_cards_tot[pid_s][0] += 1
        elif t.get("tipo") == "Roja":
            nt_cards_cat[(pid_s, cat)][1] += 1
            nt_cards_tot[pid_s][1] += 1

    nt_summary: list[dict[str, Any]] = []
    for pid_s, st in nt_ap_tot.items():
        gt = nt_goals_tot.get(pid_s, [0, 0, 0, 0])
        ct_c = nt_cards_tot.get(pid_s, [0, 0])
        nt_summary.append(
            {
                "id": pid_s,
                "CalledUp": len(st[0]),
                "Played": st[1],
                "Starter": st[2],
                "Minutes": st[3],
                "Goals": gt[0],
                "Yellows": ct_c[0],
                "Reds": ct_c[1],
                "Official_Played": st[4],
                "Friendly_Played": st[5],
                "Official_Goals": gt[1],
                "Friendly_Goals": gt[2],
                "Senior_Played": st[6],
                "Senior_Goals": gt[3],
            }
        )
    nt_summary.sort(key=lambda r: (-r["Played"], -r["Goals"], -r["Minutes"], r["id"]))

    nt_by_cat: list[dict[str, Any]] = []
    for (pid_s, cat), sc in nt_ap_cat.items():
        gc = nt_goals_cat.get((pid_s, cat), [0, 0, 0])
        cc = nt_cards_cat.get((pid_s, cat), [0, 0])
        nt_by_cat.append(
            {
                "id": pid_s,
                "categoria": cat,
                "CalledUp": len(sc[0]),
                "Played": sc[1],
                "Starter": sc[2],
                "Minutes": sc[3],
                "Goals": gc[0],
                "Yellows": cc[0],
                "Reds": cc[1],
                "Official_Played": sc[4],
                "Friendly_Played": sc[5],
                "Official_Goals": gc[1],
                "Friendly_Goals": gc[2],
                "First_Year": sc[6],
                "Last_Year": sc[7],
            }
        )
    nt_by_cat.sort(key=lambda r: (r["id"], nt_category_sort_rank(r["categoria"])))

    # Map (id, id_partido) -> list[distinct equipo] for goals/cards canonical team attribution
    ap_team_by_id_match: dict[tuple[str, str], list[str]] = defaultdict(list)
    for ap in pipe.apariciones_df:
        if ap.get("is_foreign_opponent"):
            continue
        pid = ap.get("id")
        mid = ap.get("id_partido")
        eq = ap.get("equipo")
        if pid is not None and mid is not None and eq is not None:
            lst = ap_team_by_id_match[(str(pid), str(mid))]
            if str(eq) not in lst:
                lst.append(str(eq))

    # --- 11.6 career_summary_jugadoras_df (club competitions only) ---
    # Group appearances by (id, competicion_temporada, competicion_nombre, equipo)
    ap_career: dict[tuple[str, str, str, str], list[Any]] = {}
    # [set(id_partido), Played, Starter, Minutes]
    for ap in pipe.apariciones_df:
        if ap.get("is_foreign_opponent"):
            continue
        pid = ap.get("id")
        if pid is None:
            continue
        p = partidos_by_id.get(ap["id_partido"])
        if p is not None and p.get("es_partido_seleccion") is True:
            continue
        cn = str((p.get("competicion_nombre") if p is not None else None) or ap.get("competicion_nombre") or "")
        ct = str((p.get("competicion_temporada") if p is not None else None) or ap.get("competicion_temporada") or "")
        eq = str(ap.get("equipo") or "")
        k = (str(pid), ct, cn, eq)
        st = ap_career.get(k)
        if st is None:
            st = [set(), 0, 0, 0.0]
            ap_career[k] = st
        st[0].add(ap["id_partido"])
        mj = ap.get("minutos_jugados")
        if mj is not None:
            f_mj = float(mj)
            st[3] += f_mj
            if f_mj > 0:
                st[1] += 1
        if ap.get("tipo") == "Titular":
            st[2] += 1

    # Goals per (id, ct, cn, equipo_canonico) — club only
    goals_career_all: dict[tuple[str, str, str, str], int] = defaultdict(int)
    goals_career_present: set[tuple[str, str, str, str]] = set()
    for g in pipe.goles_df_unificado:
        if g.get("id") is None:
            continue
        pid = str(g["id"])
        mid = str(g["id_partido"])
        p = partidos_by_id.get(mid)
        if p is None or p.get("es_partido_seleccion") is True:
            continue
        cn = str(p.get("competicion_nombre") or "")
        ct = str(p.get("competicion_temporada") or "")
        for eq in ap_team_by_id_match.get((pid, mid), ()):
            k = (pid, ct, cn, eq)
            goals_career_present.add(k)
            if g.get("tipo") == "Normal":
                goals_career_all[k] += 1

    cards_career: dict[tuple[str, str, str, str], list[int]] = {}
    for t in pipe.tarjetas_df_unificado:
        if t.get("id") is None:
            continue
        pid = str(t["id"])
        mid = str(t["id_partido"])
        p = partidos_by_id.get(mid)
        if p is None or p.get("es_partido_seleccion") is True:
            continue
        cn = str(p.get("competicion_nombre") or "")
        ct = str(p.get("competicion_temporada") or "")
        for eq in ap_team_by_id_match.get((pid, mid), ()):
            k = (pid, ct, cn, eq)
            c = cards_career.get(k)
            if c is None:
                c = [0, 0]
                cards_career[k] = c
            if t.get("tipo") == "Amarilla":
                c[0] += 1
            elif t.get("tipo") == "Roja":
                c[1] += 1

    all_career_keys = sorted(set(ap_career.keys()) | goals_career_present | set(cards_career.keys()))
    career_rows: list[dict[str, Any]] = []
    for k in all_career_keys:
        pid, ct, cn, eq = k
        ap_st = ap_career.get(k)
        c_st = cards_career.get(k)
        career_rows.append(
            {
                "id": pid,
                "competicion_temporada": ct,
                "competicion_nombre": cn,
                "equipo": eq,
                "CalledUp": len(ap_st[0]) if ap_st is not None else 0,
                "Played": ap_st[1] if ap_st is not None else 0,
                "Starter": ap_st[2] if ap_st is not None else 0,
                "Minutes": ap_st[3] if ap_st is not None else 0.0,
                "Goals": goals_career_all.get(k, 0),
                "Yellows": c_st[0] if c_st is not None else 0,
                "Reds": c_st[1] if c_st is not None else 0,
            }
        )
    career_rows.sort(key=lambda r: (r["id"], _desc_str_key(r["competicion_temporada"])))

    # --- 11.7a stats_equipos_por_temporada_df (clubs only) ---
    team_temp_max_date: dict[tuple[str, str, str], date | None] = {}
    for p in pipe.partidos_df:
        if p.get("es_partido_seleccion") is True:
            continue
        dt = _parse_ddmmyyyy(p.get("fecha"))
        cn = str(p.get("competicion_nombre") or "")
        ct = str(p.get("competicion_temporada") or "")
        for eq_raw in (p.get("local"), p.get("visitante")):
            if eq_raw is None:
                continue
            k = (str(eq_raw), ct, cn)
            prev = team_temp_max_date.get(k)
            if k not in team_temp_max_date or (dt is not None and (prev is None or dt > prev)):
                team_temp_max_date[k] = dt

    equipos_temp_rows: list[dict[str, Any]] = [
        {
            "equipo": eq,
            "competicion_temporada": ct,
            "competicion_nombre": cn,
            "last_match_date": dt,
        }
        for (eq, ct, cn), dt in sorted(team_temp_max_date.items())
    ]
    # arrange(equipo, desc(last_match_date)) — None (or -Inf in R) goes last in desc()
    equipos_temp_rows.sort(
        key=lambda r: (
            r["equipo"],
            1 if r["last_match_date"] is None else 0,
            -(r["last_match_date"].toordinal()) if r["last_match_date"] is not None else 0,
        )
    )

    # --- 11.7b stats_jugadoras_por_equipo_temporada_df ---
    # Group by (id, equipo, competicion_nombre, competicion_temporada) — exact C-locale group_by order!
    roster_keys = sorted(ap_career.keys(), key=lambda k: (k[0], k[3], k[2], k[1]))
    roster_rows: list[dict[str, Any]] = []
    for k in roster_keys:
        pid, ct, cn, eq = k
        ap_st = ap_career[k]
        c_st = cards_career.get(k)
        roster_rows.append(
            {
                "id": pid,
                "equipo": eq,
                "competicion_nombre": cn,
                "competicion_temporada": ct,
                "CalledUp": len(ap_st[0]),
                "Played": ap_st[1],
                "Minutes": ap_st[3],
                "Goals": goals_career_all.get(k, 0),
                "Yellows": c_st[0] if c_st is not None else 0,
                "Reds": c_st[1] if c_st is not None else 0,
            }
        )
    roster_rows.sort(key=lambda r: (r["equipo"], r["competicion_temporada"], -r["Minutes"]))

    # --- 11.8 stats_arbitros_por_temporada_df ---
    ref_groups: dict[tuple[str, str, str], tuple[set[str], date | None]] = {}
    for a in pipe.arbitros_df:
        ime = a.get("ime")
        mid = a.get("id_partido")
        if ime is None or mid is None:
            continue
        p = partidos_by_id.get(str(mid))
        cn = str(p.get("competicion_nombre") or "") if p is not None else ""
        ct = str(p.get("competicion_temporada") or "") if p is not None else ""
        dt = _parse_ddmmyyyy(p.get("fecha") if p is not None else None)
        k = (str(ime), ct, cn)
        entry = ref_groups.get(k)
        if entry is None:
            ref_groups[k] = ({str(mid)}, dt)
        else:
            s_ids, prev_dt = entry
            s_ids.add(str(mid))
            if dt is not None and (prev_dt is None or dt > prev_dt):
                ref_groups[k] = (s_ids, dt)

    ref_rows = [
        {
            "ime": ime,
            "competicion_temporada": ct,
            "competicion_nombre": cn,
            "num_matches": len(mids),
            "last_match_date": dt,
        }
        for (ime, ct, cn), (mids, dt) in sorted(ref_groups.items())
    ]
    ref_rows.sort(
        key=lambda r: (
            r["ime"],
            1 if r["last_match_date"] is None else 0,
            -(r["last_match_date"].toordinal()) if r["last_match_date"] is not None else 0,
        )
    )

    # --- 11.8b stats_staff_por_temporada_df (domestic clubs + Macedonia NT) ---
    staff_groups: dict[tuple[str, str, str], tuple[set[str], date | None]] = {}
    for s in pipe.staff_df:
        nm = s.get("nombre")
        mid = s.get("id_partido")
        if nm is None or mid is None:
            continue
        p = partidos_by_id.get(str(mid))
        if p is not None and p.get("es_partido_seleccion") is True and s.get("equipo") != _MAKEDONIJA:
            continue
        cn = str(p.get("competicion_nombre") or "") if p is not None else ""
        ct = str(p.get("competicion_temporada") or "") if p is not None else ""
        dt = _parse_ddmmyyyy(p.get("fecha") if p is not None else None)
        k = (str(nm), ct, cn)
        entry = staff_groups.get(k)
        if entry is None:
            staff_groups[k] = ({str(mid)}, dt)
        else:
            s_ids, prev_dt = entry
            s_ids.add(str(mid))
            if dt is not None and (prev_dt is None or dt > prev_dt):
                staff_groups[k] = (s_ids, dt)

    staff_rows = [
        {
            "nombre": nm,
            "competicion_temporada": ct,
            "competicion_nombre": cn,
            "num_matches": len(mids),
            "last_match_date": dt,
        }
        for (nm, ct, cn), (mids, dt) in sorted(staff_groups.items())
    ]
    staff_rows.sort(
        key=lambda r: (
            r["nombre"],
            1 if r["last_match_date"] is None else 0,
            -(r["last_match_date"].toordinal()) if r["last_match_date"] is not None else 0,
        )
    )

    return nt_summary, nt_by_cat, career_rows, equipos_temp_rows, roster_rows, ref_rows, staff_rows


def compute_skip_lists(
    pipe: PipelineResult,
) -> tuple[list[str], list[str], list[str], list[str], list[str]]:
    """Compute skip lists via set-difference so domestic entities are NEVER hidden."""
    ids_sel = {
        str(p["id_partido"])
        for p in pipe.partidos_df
        if p.get("es_partido_seleccion") is True and p.get("id_partido") is not None
    }
    if not ids_sel:
        return [], [], [], [], []

    mapa_lat = pipe.dictionaries.mapa_nombres_latinos

    # Teams: skip national teams that never appear as domestic clubs (includes Macedonia + foreign nations)
    dom_teams: set[str] = set()
    nt_teams_ordered: list[str] = []
    seen_nt_t: set[str] = set()
    for p in pipe.partidos_df:
        mid = p.get("id_partido")
        is_nt = mid in ids_sel
        for eq in (p.get("local"), p.get("visitante")):
            if not eq:
                continue
            eq_s = str(eq)
            if is_nt:
                if eq_s not in seen_nt_t:
                    seen_nt_t.add(eq_s)
                    nt_teams_ordered.append(eq_s)
            else:
                dom_teams.add(eq_s)
    teams_skip = [t for t in nt_teams_ordered if t not in dom_teams]

    # Players: ONLY foreign opponents (never domestic or Macedonia NT players)
    dom_or_mk_pids: set[str] = {
        str(ap["id"])
        for ap in pipe.apariciones_df
        if ap.get("id") is not None and not ap.get("is_foreign_opponent")
    }
    players_skip = list(
        dict.fromkeys(
            str(ap["id"])
            for ap in pipe.apariciones_df
            if ap.get("id") is not None
            and (ap.get("is_foreign_opponent") or (ap.get("id_partido") in ids_sel and ap.get("equipo") != _MAKEDONIJA))
            and str(ap["id"]) not in dom_or_mk_pids
        )
    )

    # Referees: ONLY skip refs appearing exclusively in NT matches (keep domestic refs!)
    dom_ref_slugs: set[str] = {
        generar_id_seguro(str(a["ime"]), mapa_lat) or ""
        for a in pipe.arbitros_df
        if a.get("id_partido") not in ids_sel and a.get("ime") is not None
    }
    refs_skip = list(
        dict.fromkeys(
            sl
            for a in pipe.arbitros_df
            if a.get("id_partido") in ids_sel
            and a.get("ime") is not None
            and (sl := generar_id_seguro(str(a["ime"]), mapa_lat) or "")
            and sl not in dom_ref_slugs
        )
    )

    # Stadiums: ONLY skip stadiums appearing exclusively in NT matches (keep domestic venues!)
    dom_stad_slugs: set[str] = {
        generar_id_seguro(str(e["estadio"]), mapa_lat) or ""
        for e in pipe.estadios_df
        if e.get("id_partido") not in ids_sel and e.get("estadio") is not None
    }
    stadiums_skip = list(
        dict.fromkeys(
            sl
            for e in pipe.estadios_df
            if e.get("id_partido") in ids_sel
            and e.get("estadio") is not None
            and (sl := generar_id_seguro(str(e["estadio"]), mapa_lat) or "")
            and sl not in dom_stad_slugs
        )
    )

    # Staff: ONLY skip foreign opponent staff who never appeared domestically or for Macedonia NT
    dom_or_mk_staff: set[str] = {
        str(s["nombre"])
        for s in pipe.staff_df
        if s.get("nombre") is not None
        and (s.get("id_partido") not in ids_sel or s.get("equipo") == _MAKEDONIJA)
    }
    staff_skip = list(
        dict.fromkeys(
            str(s["nombre"])
            for s in pipe.staff_df
            if s.get("id_partido") in ids_sel
            and s.get("equipo") != _MAKEDONIJA
            and s.get("nombre") is not None
            and str(s["nombre"]) not in dom_or_mk_staff
        )
    )
    return teams_skip, players_skip, refs_skip, stadiums_skip, staff_skip
