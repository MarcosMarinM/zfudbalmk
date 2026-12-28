"""Competition champions and archive logic matching R/13_html_generation.R:656-805."""
from __future__ import annotations

import re
from collections import defaultdict
from typing import Any

from ..clock import Clock
from ..dictionaries import es_competicion_copa
from ..pipeline.models import PipelineResult
from ..text.names import str_squish
from .cup_bracket import crear_mapa_claves_ronda_copa

_RE_FRIENDLY_ELIM = re.compile(r"\u043f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438|\u0435\u043b\u0438\u043c\u0438\u043d\u0430\u0446")
_RE_BARAZ = re.compile(r"\u0431\u0430\u0440\u0430\u0436")
_RE_FINAL = re.compile(r"\u0444\u0438\u043d\u0430\u043b|final")


def _resolver_ganador_partido(row: dict[str, Any]) -> str | None:
    gl = row.get("goles_local")
    gv = row.get("goles_visitante")
    if gl is None or gv is None:
        return None
    if float(gl) > float(gv):
        return str(row["local"])
    if float(gv) > float(gl):
        return str(row["visitante"])
    pl = row.get("penales_local")
    pv = row.get("penales_visitante")
    if pl is not None and pv is not None and int(pl) != int(pv):
        return str(row["local"]) if int(pl) > int(pv) else str(row["visitante"])
    return None


def obtener_campeon_competicion(
    comp_row: dict[str, Any],
    partidos_comp: list[dict[str, Any]],
    standings_comp: list[dict[str, Any]],
    cancelled_competition_ids: set[str],
    temporada_actual_str: str,
) -> dict[str, str | None] | None:
    """Exact port of R/13_html_generation.R::obtener_campeon_competicion (L737-801)."""
    cid = str(comp_row.get("competicion_id") or "")
    cname = str(comp_row.get("competicion_nombre") or "")
    ctemp = comp_row.get("competicion_temporada")
    if ctemp is None:
        return None
    ctemp_s = str(ctemp)
    cname_low = cname.lower()

    if cid in cancelled_competition_ids:
        return {"team": None, "label_key": None, "status_key": "archive_abandoned_label"}
    if _RE_FRIENDLY_ELIM.search(cname_low):
        return None
    if not partidos_comp:
        return None

    has_prog = any(bool(p.get("es_programado")) for p in partidos_comp)
    has_unplayed_ph = any(
        (p.get("id_partido") is None) and (not bool(p.get("es_cancelado"))) for p in partidos_comp
    )

    def _is_played_valid(p: dict[str, Any]) -> bool:
        es_p = bool(p.get("es_programado"))
        es_c = bool(p.get("es_cancelado"))
        es_o = bool(p.get("es_resultado_oficial"))
        return (
            p.get("goles_local") is not None
            and p.get("goles_visitante") is not None
            and not es_p
            and not (es_c and not es_o)
        )

    # Play-offs / Baraž
    if _RE_BARAZ.search(cname_low):
        if has_prog or has_unplayed_ph:
            return None
        played = [p for p in partidos_comp if _is_played_valid(p)]
        if len(played) == 1:
            w = _resolver_ganador_partido(played[0])
            if w:
                return {"team": w, "label_key": "archive_winner_label", "status_key": None}
        elif len(played) == 2:
            eqs: list[str] = []
            for p in played:
                for eq in (str(p["local"]), str(p["visitante"])):
                    if eq not in eqs:
                        eqs.append(eq)
            if len(eqs) == 2:
                g1 = sum(
                    float(p["goles_local"]) if str(p["local"]) == eqs[0] else float(p["goles_visitante"])
                    for p in played
                )
                g2 = sum(
                    float(p["goles_local"]) if str(p["local"]) == eqs[1] else float(p["goles_visitante"])
                    for p in played
                )
                if g1 > g2:
                    w = eqs[0]
                elif g2 > g1:
                    w = eqs[1]
                else:
                    w = _resolver_ganador_partido(played[1])
                if w:
                    return {"team": w, "label_key": "archive_winner_label", "status_key": None}
        return None

    # Cup competitions
    if es_competicion_copa(cname):
        mapa_k = crear_mapa_claves_ronda_copa(partidos_comp)
        final_rounds = {r for r, k in mapa_k.items() if k == "cup_round_final"}
        fin_m = [
            p
            for p in partidos_comp
            if (
                (str_squish(str(p.get("jornada") or "")) in final_rounds)
                or bool(_RE_FINAL.search(str(p.get("jornada") or "").lower()))
            )
            and _is_played_valid(p)
        ]
        if len(fin_m) == 1:
            w = _resolver_ganador_partido(fin_m[0])
            if w:
                return {"team": w, "label_key": "archive_champion_label", "status_key": None}
        return None

    # Regular leagues
    if ctemp_s == temporada_actual_str:
        return None
    if has_prog or has_unplayed_ph:
        return None
    if len(standings_comp) >= 2:
        st_sorted = sorted(standings_comp, key=lambda r: r["Pos"])
        return {"team": str(st_sorted[0]["team"]), "label_key": "archive_champion_label", "status_key": None}
    return None


def compute_archive_and_champions(
    pipe: PipelineResult,
    standings_df: list[dict[str, Any]],
    clock: Clock,
) -> tuple[list[dict[str, Any]], list[dict[str, Any]]]:
    """Build `competiciones_archivo` and `champions` table matching R/13_html_generation.R."""
    competiciones_archivo = [
        dict(c) for c in pipe.competiciones_unicas_df if c.get("competicion_id") != "reprezentacija"
    ]
    partidos_by_comp: dict[tuple[str, str], list[dict[str, Any]]] = defaultdict(list)
    for p in pipe.partidos_df:
        partidos_by_comp[(str(p.get("competicion_nombre") or ""), str(p.get("competicion_temporada") or ""))].append(p)

    standings_by_cid: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for r in standings_df:
        standings_by_cid[str(r["competicion_id"])].append(r)

    cancelled_ids = set(pipe.dictionaries.cancelled_competition_ids)
    temp_actual = clock.current_season()

    champions: list[dict[str, Any]] = []
    for c in competiciones_archivo:
        cid = str(c["competicion_id"])
        cn = str(c["competicion_nombre"])
        ct = str(c["competicion_temporada"])
        res = obtener_campeon_competicion(
            c,
            partidos_by_comp.get((cn, ct), []),
            standings_by_cid.get(cid, []),
            cancelled_ids,
            temp_actual,
        )
        champions.append(
            {
                "competicion_id": cid,
                "competicion_nombre": cn,
                "competicion_temporada": ct,
                "team": res["team"] if res is not None else None,
                "label_key": res["label_key"] if res is not None else None,
                "status_key": res["status_key"] if res is not None else None,
            }
        )
    return competiciones_archivo, champions
