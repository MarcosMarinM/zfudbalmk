"""Records base tables, honours, and winning/unbeaten streaks."""
from __future__ import annotations

import re
from collections import defaultdict
from datetime import date, datetime
from functools import lru_cache
from typing import Any

from ..dictionaries import (
    MAKEDONIJA_MK,
    es_competicion_copa,
    nt_category_sort_rank,
    obtener_clave_categoria_partido,
    resolver_club_canonico,
)
from ..pipeline.models import PipelineResult

_RE_FRIENDLY = re.compile(r"\u043f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438")
_RE_HONOURS_SKIP = re.compile(
    r"\u0431\u0430\u0440\u0430\u0436|\u043f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438|\u0435\u043b\u0438\u043c\u0438\u043d\u0430\u0446"
)
_RE_GROUP_PAREN = re.compile(r"\(([^)]*)\)\s*$")
_PRVA_ZHFL = "\u041f\u0440\u0432\u0430 \u0416\u0424\u041b"
_VTORA_ZHFL = "\u0412\u0442\u043e\u0440\u0430 \u0416\u0424\u041b"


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


def _safe_int(val: Any, default: int = 0) -> int:
    if val is None:
        return default
    try:
        return int(str(val).strip())
    except ValueError:
        return default


def build_rec_partidos_base(pipe: PipelineResult) -> list[dict[str, Any]]:
    """Build base match records table for all-time record calculations."""
    continuity = pipe.dictionaries.club_continuity
    comp_lookup: dict[tuple[str, str], dict[str, Any]] = {}
    for c in pipe.competiciones_unicas_df:
        if c.get("competicion_id") == "reprezentacija":
            continue
        k = (str(c.get("competicion_nombre") or ""), str(c.get("competicion_temporada") or ""))
        if k not in comp_lookup:
            comp_lookup[k] = c

    out: list[dict[str, Any]] = []
    for p in pipe.partidos_df:
        if p.get("es_partido_seleccion") is True:
            continue
        mid = p.get("id_partido")
        if mid is None or not str(mid).strip():
            continue
        cn = str(p.get("competicion_nombre") or "")
        if _RE_FRIENDLY.search(cn.lower()):
            continue
        if p.get("es_programado") is True:
            continue
        if p.get("goles_local") is None or p.get("goles_visitante") is None:
            continue

        es_canc_eff = bool(p.get("es_cancelado"))
        es_ofic_eff = bool(p.get("es_resultado_oficial"))
        is_official_played = not (es_canc_eff and not es_ofic_eff)
        if not is_official_played:
            continue

        is_clean_played = (not es_canc_eff) and (not es_ofic_eff)
        cat_key = obtener_clave_categoria_partido(p.get("categoria"), cn)
        ct = str(p.get("competicion_temporada") or "")
        c_row = comp_lookup.get((cn, ct))

        rec = dict(p)
        rec.update(
            {
                "es_canc_eff": es_canc_eff,
                "es_ofic_eff": es_ofic_eff,
                "is_official_played": True,
                "is_clean_played": is_clean_played,
                "cat_key": cat_key,
                "is_prva": cn == _PRVA_ZHFL,
                "fecha_date": _parse_ddmmyyyy(p.get("fecha")),
                "season_num": _safe_int(ct[:2], 0),
                "jornada_int": _safe_int(p.get("jornada"), 0),
                "local_canon": resolver_club_canonico(p.get("local"), continuity),
                "visitante_canon": resolver_club_canonico(p.get("visitante"), continuity),
                "competicion_id": c_row.get("competicion_id") if c_row is not None else None,
                "nombre_completo_mk": c_row.get("nombre_completo_mk") if c_row is not None else None,
                "nombre_completo_sq": c_row.get("nombre_completo_sq") if c_row is not None else None,
                "nombre_completo_es": c_row.get("nombre_completo_es") if c_row is not None else None,
                "nombre_completo_en": c_row.get("nombre_completo_en") if c_row is not None else None,
            }
        )
        out.append(rec)
    return out


def build_rec_honours_raw(
    competiciones_archivo: list[dict[str, Any]],
    champions: list[dict[str, Any]],
    pipe: PipelineResult,
) -> list[dict[str, Any]]:
    """Build raw honours table of competition winners."""
    continuity = pipe.dictionaries.club_continuity
    out: list[dict[str, Any]] = []
    for comp_r, ch in zip(competiciones_archivo, champions, strict=True):
        cn = str(comp_r.get("competicion_nombre") or "")
        if _RE_HONOURS_SKIP.search(cn.lower()):
            continue
        if ch.get("status_key") is not None:
            continue
        team = ch.get("team")
        if team is None or not str(team).strip():
            continue
        cat_k = obtener_clave_categoria_partido(comp_r.get("categoria"), cn)
        if es_competicion_copa(cn):
            t_type = "cup"
        elif cn == _PRVA_ZHFL:
            t_type = "prva"
        elif cn == _VTORA_ZHFL:
            t_type = "vtora"
        elif cat_k == "category_youth":
            t_type = "youth"
        elif cat_k == "category_cadet":
            t_type = "cadet"
        else:
            t_type = "other"

        ct = str(comp_r.get("competicion_temporada") or "")
        mg = _RE_GROUP_PAREN.search(cn)
        season_lbl = f"{ct} ({mg.group(1)})" if (mg and mg.group(1)) else ct
        out.append(
            {
                "club_canon": resolver_club_canonico(str(team), continuity),
                "trophy_type": t_type,
                "season": ct,
                "season_lbl": season_lbl,
                "season_num": _safe_int(ct[:2], 0),
            }
        )
    return out


def rec_compute_streaks(
    p_df: list[dict[str, Any]],
    mode: str = "win",
    top_n: int = 8,
) -> list[dict[str, Any]]:
    """Compute all-time winning and unbeaten streaks per scope."""
    if not p_df:
        return []

    all_r: list[dict[str, Any]] = []
    for p in p_df:
        gl = float(p["goles_local"])
        gv = float(p["goles_visitante"])
        ok_l = (gl > gv) if mode == "win" else (gl >= gv)
        ok_v = (gv > gl) if mode == "win" else (gv >= gl)
        common = {
            "fecha_date": p.get("fecha_date"),
            "season": str(p.get("competicion_temporada") or ""),
            "season_num": int(p.get("season_num") or 0),
            "jornada_int": int(p.get("jornada_int") or 0),
            "id_partido": str(p.get("id_partido") or ""),
        }
        loc = p.get("local_canon")
        if loc:
            all_r.append({**common, "club": str(loc), "ok": ok_l})
        vis = p.get("visitante_canon")
        if vis:
            all_r.append({**common, "club": str(vis), "ok": ok_v})

    # arrange(club, fecha_date, season_num, jornada_int, id_partido) — NA dates last
    all_r.sort(
        key=lambda r: (
            r["club"],
            1 if r["fecha_date"] is None else 0,
            r["fecha_date"] or date.max,
            r["season_num"],
            r["jornada_int"],
            r["id_partido"],
        )
    )

    by_club: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for r in all_r:
        by_club[r["club"]].append(r)

    runs: list[dict[str, Any]] = []
    for cl, sub in by_club.items():
        if len(sub) < 3:
            continue
        i = 0
        n = len(sub)
        while i < n:
            val = sub[i]["ok"]
            j = i + 1
            while j < n and sub[j]["ok"] == val:
                j += 1
            length = j - i
            if val and length >= 3:
                s_start = sub[i]["season"]
                s_end = sub[j - 1]["season"]
                d_end = sub[j - 1]["fecha_date"]
                runs.append(
                    {
                        "club": cl,
                        "streak": length,
                        "s_start": s_start,
                        "s_end": s_end,
                        "d_end": d_end,
                        "period": s_start if s_start == s_end else f"{s_start}\u2013{s_end}",
                    }
                )
            i = j

    if not runs:
        return []

    # Earliest streak to reach that length ranks first on ties (NA dates last)
    runs.sort(
        key=lambda r: (
            -r["streak"],
            1 if r["d_end"] is None else 0,
            r["d_end"].toordinal() if r["d_end"] is not None else 0,
            r["club"],
        )
    )
    return runs[:top_n]


def build_rec_nt_partidos_base(pipe: PipelineResult) -> list[dict[str, Any]]:
    """Build base match records table for Macedonia national teams (all played NT matches)."""
    out: list[dict[str, Any]] = []
    for p in pipe.partidos_df:
        if p.get("es_partido_seleccion") is not True:
            continue
        mid = p.get("id_partido")
        if mid is None or not str(mid).strip():
            continue
        if p.get("es_programado") is True:
            continue
        if p.get("goles_local") is None or p.get("goles_visitante") is None:
            continue
        es_canc_eff = bool(p.get("es_cancelado"))
        es_ofic_eff = bool(p.get("es_resultado_oficial"))
        if es_canc_eff and not es_ofic_eff:
            continue

        loc = str(p.get("local") or "")
        vis = str(p.get("visitante") or "")
        gl = float(p["goles_local"])
        gv = float(p["goles_visitante"])
        mk_is_home = loc == MAKEDONIJA_MK
        mk_gf = gl if mk_is_home else gv
        mk_ga = gv if mk_is_home else gl
        opp = vis if mk_is_home else loc
        cat = str(p.get("categoria") or "A")

        rec = dict(p)
        rec.update(
            {
                "es_canc_eff": es_canc_eff,
                "es_ofic_eff": es_ofic_eff,
                "is_official_played": True,
                "is_clean_played": (not es_canc_eff) and (not es_ofic_eff),
                "fecha_date": _parse_ddmmyyyy(p.get("fecha")),
                "mk_is_home": mk_is_home,
                "mk_gf": mk_gf,
                "mk_ga": mk_ga,
                "mk_opponent": opp,
                "cat_rank": nt_category_sort_rank(cat),
                "is_nt_official": str(p.get("nt_tipo") or "official") != "friendly",
            }
        )
        out.append(rec)
    return out


def compute_nt_streaks(
    nt_matches: list[dict[str, Any]],
    mode: str = "win",
    top_n: int = 8,
) -> list[dict[str, Any]]:
    """Compute Macedonia national team winning/unbeaten streaks per category."""
    by_cat: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for p in nt_matches:
        cat = str(p.get("categoria") or "A")
        by_cat[cat].append(p)

    runs: list[dict[str, Any]] = []
    for cat, rows in by_cat.items():
        rows_sorted = sorted(
            rows,
            key=lambda r: (
                1 if r.get("fecha_date") is None else 0,
                r.get("fecha_date") or date.max,
                str(r.get("id_partido") or ""),
            ),
        )
        n = len(rows_sorted)
        i = 0
        while i < n:
            ok_i = (rows_sorted[i]["mk_gf"] > rows_sorted[i]["mk_ga"]) if mode == "win" else (rows_sorted[i]["mk_gf"] >= rows_sorted[i]["mk_ga"])
            j = i + 1
            while j < n:
                ok_j = (rows_sorted[j]["mk_gf"] > rows_sorted[j]["mk_ga"]) if mode == "win" else (rows_sorted[j]["mk_gf"] >= rows_sorted[j]["mk_ga"])
                if ok_j != ok_i:
                    break
                j += 1
            length = j - i
            if ok_i and length >= 2:
                d_start = rows_sorted[i].get("fecha_date")
                d_end = rows_sorted[j - 1].get("fecha_date")
                y_start = str(d_start.year) if d_start else str(rows_sorted[i].get("nt_year") or "")
                y_end = str(d_end.year) if d_end else str(rows_sorted[j - 1].get("nt_year") or "")
                runs.append(
                    {
                        "club": MAKEDONIJA_MK,
                        "categoria": cat,
                        "streak": length,
                        "s_start": y_start,
                        "s_end": y_end,
                        "d_end": d_end,
                        "period": y_start if y_start == y_end else f"{y_start}\u2013{y_end}",
                    }
                )
            i = j

    runs.sort(
        key=lambda r: (
            -r["streak"],
            nt_category_sort_rank(r["categoria"]),
            1 if r["d_end"] is None else 0,
            r["d_end"].toordinal() if r["d_end"] is not None else 0,
        )
    )
    return runs[:top_n]


def compute_all_records_streaks(
    rec_partidos_base: list[dict[str, Any]],
    rec_nt_partidos_base: list[dict[str, Any]] | None = None,
) -> dict[str, dict[str, list[dict[str, Any]]]]:
    scopes = {
        "prva": [p for p in rec_partidos_base if p.get("is_prva")],
        "senior": [p for p in rec_partidos_base if p.get("cat_key") == "category_senior"],
        "youth": [p for p in rec_partidos_base if p.get("cat_key") == "category_youth"],
        "cadet": [p for p in rec_partidos_base if p.get("cat_key") == "category_cadet"],
    }
    res = {
        sc: {
            "win": rec_compute_streaks(rows, mode="win", top_n=8),
            "unbeaten": rec_compute_streaks(rows, mode="unbeaten", top_n=8),
        }
        for sc, rows in scopes.items()
    }
    if rec_nt_partidos_base:
        res["national"] = {
            "win": compute_nt_streaks(rec_nt_partidos_base, mode="win", top_n=8),
            "unbeaten": compute_nt_streaks(rec_nt_partidos_base, mode="unbeaten", top_n=8),
        }
    return res
