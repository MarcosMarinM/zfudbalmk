"""Deterministic JSON data & static SPA exporter for the /admin/ panel.

Produces:
- ``<out_dir>/data/meta.json``: seasons, competitions, canonical clubs, players index,
  and current editable dictionary / override states.
- ``<out_dir>/data/index-<season_slug>.json``: match list per season.
- ``<out_dir>/data/matches-<season_slug>.json``: raw + effective + override payload per match.
- ``<out_dir>/schemas/*.schema.json``: authoritative JSON Schemas from Pydantic.
- Static SPA assets copied from ``<repo_root>/admin/``.

All outputs are 100% deterministic (no wall-clock timestamps embedded) so repeated
builds over unchanged data yield identical ``site_fingerprint`` hashes.
"""

from __future__ import annotations

import json
import re
import shutil
from collections import defaultdict
from pathlib import Path
from typing import Any

from ..db import Database
from ..dictionaries import (
    CancelledCompetitionsFile,
    CancelledMatchesFile,
    OfficialResultsFile,
    PenaltyResultsFile,
    RefereeNotesFile,
    SanctionsFile,
    obtener_aliases_club,
    resolver_club_canonico,
)
from ..dictionaries.models import CancelledMatchRule
from ..overrides import export_json_schemas, load_overrides
from ..pipeline.models import PipelineResult
from ..stats.models import StatsResult
from ..text.minutes import formatear_minuto_partido
from ..text.slug import generar_id_seguro

_RE_SUB_TEXT = re.compile(
    r"(?:Min\s+[^:]+:\s*)?Entra\s+(.*?)\s*(?:\((\d*)\))?\s+por\s+(.*?)\s*(?:\((\d*)\))?\s*$",
    re.IGNORECASE,
)

_REFEREE_FIELD_TO_ROLE: tuple[tuple[str, str], ...] = (
    ("arbitro_principal_nombre", "Главен судија"),
    ("arbitro_asist_1_nombre", "1. асистент судија"),
    ("arbitro_asist_2_nombre", "2. асистент судија"),
    ("arbitro_asist_4_nombre", "Четврти судија"),
    ("delegado_nombre", "Делегат"),
    ("kontrolor", "Контролор"),
    ("var_1_nombre", "ВАР 1"),
    ("var_2_nombre", "ВАР 2"),
    ("var_3_nombre", "ВАР 3"),
)


def _fmt_editor_minute(val: Any) -> str:
    if val is None or val == "":
        return ""
    if isinstance(val, str):
        s = val.strip().rstrip("'")
        if not s:
            return ""
        if "+" in s:
            return s
        try:
            return formatear_minuto_partido(float(s), after_match_label="")
        except ValueError:
            return s
    return formatear_minuto_partido(val, after_match_label="")


def _parse_sub_row(side: str, row: dict[str, Any]) -> dict[str, Any]:
    texto = str(row.get("texto") or "").strip()
    m = _RE_SUB_TEXT.search(texto)
    entra_nombre = m.group(1).strip() if m else texto
    entra_dorsal = int(m.group(2)) if (m and m.group(2)) else None
    sale_nombre = m.group(3).strip() if m else ""
    sale_dorsal = int(m.group(4)) if (m and m.group(4)) else None
    return {
        "side": side,
        "minuto": _fmt_editor_minute(row.get("minuto")),
        "entra_nombre": entra_nombre,
        "entra_dorsal": entra_dorsal,
        "sale_nombre": sale_nombre,
        "sale_dorsal": sale_dorsal,
    }


def _side_from_team(team: Any, local_name: Any, visit_name: Any) -> str:
    t = str(team or "").strip()
    v = str(visit_name or "").strip()
    loc = str(local_name or "").strip()
    if t and v and t == v and t != loc:
        return "V"
    return "L"


def _build_editor_snapshot(
    idx_item: dict[str, Any],
    post_rec: dict[str, Any] | None,
    eff_refs_list: list[dict[str, Any]],
) -> dict[str, Any]:
    """Build a ready-to-edit structured payload matching MatchOverride / ManualMatch forms."""
    local_nm = idx_item.get("local") or ""
    visit_nm = idx_item.get("visitante") or ""
    rec = post_rec or {}
    pi = rec.get("partido_info") or {}
    rec_local = pi.get("local") or local_nm
    rec_visit = pi.get("visitante") or visit_nm

    goals: list[dict[str, Any]] = []
    for g in rec.get("goles") or ():
        g_tipo = str(g.get("tipo") or "Normal")
        if g_tipo not in ("Normal", "Penal", "Autogol"):
            g_tipo = "Normal"
        goals.append(
            {
                "side": _side_from_team(g.get("equipo_jugadora"), rec_local, rec_visit),
                "jugadora": str(g.get("jugadora") or ""),
                "minuto": _fmt_editor_minute(g.get("minuto")),
                "dorsal": g.get("dorsal"),
                "tipo": g_tipo,
            }
        )

    cards: list[dict[str, Any]] = []
    for c in rec.get("tarjetas") or ():
        c_tipo = str(c.get("tipo") or "Amarilla")
        if c_tipo == "Roja" and str(c.get("motivo") or "").lower() == "doble amarilla":
            c_tipo = "Doble Amarilla"
        if c_tipo not in ("Amarilla", "Roja", "Doble Amarilla"):
            c_tipo = "Amarilla"
        cards.append(
            {
                "side": _side_from_team(c.get("equipo"), rec_local, rec_visit),
                "jugadora": str(c.get("jugadora") or ""),
                "minuto": _fmt_editor_minute(c.get("minuto")),
                "dorsal": c.get("dorsal"),
                "tipo": c_tipo,
            }
        )

    lineups: list[dict[str, Any]] = []
    for side, key in (("L", "alineacion_local"), ("V", "alineacion_visitante")):
        for row in rec.get(key) or ():
            rol = str(row.get("tipo") or "Titular")
            if rol not in ("Titular", "Suplente"):
                rol = "Titular"
            lineups.append(
                {
                    "side": side,
                    "nombre": str(row.get("nombre") or ""),
                    "dorsal": row.get("dorsal"),
                    "rol": rol,
                    "es_portera": bool(row.get("es_portera")),
                    "es_capitana": bool(row.get("es_capitana")),
                }
            )

    substitutions: list[dict[str, Any]] = []
    for side, key in (("L", "cambios_local"), ("V", "cambios_visitante")):
        for row in rec.get(key) or ():
            substitutions.append(_parse_sub_row(side, row))

    referees: dict[str, Any] = {}
    role_to_field = {
        "referee_role_main": "arbitro_principal_nombre",
        "referee_role_asist_1": "arbitro_asist_1_nombre",
        "referee_role_asist_2": "arbitro_asist_2_nombre",
        "referee_role_fourth": "arbitro_asist_4_nombre",
        "referee_role_delegate": "delegado_nombre",
        "referee_role_observer": "kontrolor",
        "referee_role_var_1": "var_1_nombre",
        "referee_role_var_2": "var_2_nombre",
        "referee_role_var_3": "var_3_nombre",
    }
    for r_item in eff_refs_list:
        fk = role_to_field.get(str(r_item.get("rol") or ""))
        if fk and r_item.get("ime") and fk not in referees:
            referees[fk] = str(r_item["ime"])
    for fk, _lbl in _REFEREE_FIELD_TO_ROLE:
        if fk not in referees:
            v = rec.get(fk) or pi.get(fk)
            referees[fk] = str(v) if v else ""

    staff: list[dict[str, Any]] = []
    for side, key in (("L", "staff_local"), ("V", "staff_visitante")):
        for row in rec.get(key) or ():
            nm = str(row.get("nombre") or "").strip()
            if nm:
                staff.append(
                    {
                        "side": side,
                        "rol": str(row.get("rol") or "head_coach"),
                        "nombre": nm,
                    }
                )

    return {
        "match": {
            "fecha": idx_item.get("fecha") or "",
            "hora": idx_item.get("hora") or "",
            "estadio": idx_item.get("estadio") or "",
            "local": local_nm,
            "visitante": visit_nm,
            "jornada": idx_item.get("jornada") or "",
            "es_programado": bool(idx_item.get("es_programado")),
            "es_cancelado": bool(idx_item.get("es_cancelado")),
        },
        "score": {
            "goles_local": idx_item.get("goles_local"),
            "goles_visitante": idx_item.get("goles_visitante"),
            "penales_local": idx_item.get("penales_local"),
            "penales_visitante": idx_item.get("penales_visitante"),
        },
        "goals": goals,
        "cards": cards,
        "lineups": lineups,
        "substitutions": substitutions,
        "referees": referees,
        "staff": staff,
    }


def _season_slug(season: str) -> str:
    return season.strip().replace("/", "_").replace(" ", "_") or "unknown"


def _season_sort_key(season: str) -> tuple[int, str]:
    s = season.strip()
    parts = s.split("/")
    try:
        return (int(parts[0]), s)
    except (ValueError, IndexError):
        return (-1, s)


def _compact_raw_match(rec: dict[str, Any]) -> dict[str, Any]:
    pi = rec.get("partido_info") or {}
    return {
        "id_partido": str(rec.get("id_partido") or pi.get("id_partido") or ""),
        "payload_hash": rec.get("payload_hash"),
        "competicion_nombre": pi.get("competicion_nombre"),
        "competicion_temporada": pi.get("competicion_temporada"),
        "jornada": pi.get("jornada"),
        "fecha": pi.get("fecha"),
        "hora": pi.get("hora"),
        "estadio": rec.get("estadio") or pi.get("estadio"),
        "local": pi.get("local"),
        "visitante": pi.get("visitante"),
        "goles_local": pi.get("goles_local"),
        "goles_visitante": pi.get("goles_visitante"),
        "penales_local": pi.get("penales_local"),
        "penales_visitante": pi.get("penales_visitante"),
        "es_resultado_oficial": pi.get("es_resultado_oficial"),
        "es_cancelado": pi.get("es_cancelado"),
        "es_programado": pi.get("es_programado"),
        "goles": list(rec.get("goles") or []),
        "tarjetas": list(rec.get("tarjetas") or []),
        "alineacion_local": list(rec.get("alineacion_local") or []),
        "alineacion_visitante": list(rec.get("alineacion_visitante") or []),
        "cambios_local": list(rec.get("cambios_local") or []),
        "cambios_visitante": list(rec.get("cambios_visitante") or []),
        "staff_local": list(rec.get("staff_local") or []),
        "staff_visitante": list(rec.get("staff_visitante") or []),
        "oficiales_delegacion": list(rec.get("oficiales_delegacion") or []),
        "referees": {
            k: rec.get(k) or pi.get(k)
            for k in (
                "arbitro_principal_nombre",
                "arbitro_asist_1_nombre",
                "arbitro_asist_2_nombre",
                "arbitro_asist_4_nombre",
                "delegado_nombre",
                "kontrolor",
                "var_1_nombre",
                "var_2_nombre",
                "var_3_nombre",
            )
            if (rec.get(k) or pi.get(k))
        },
    }


def _json_write(path: Path, data: Any) -> None:
    path.parent.mkdir(parents=True, exist_ok=True)
    path.write_text(
        json.dumps(data, ensure_ascii=False, separators=(",", ":"), sort_keys=True) + "\n",
        encoding="utf-8",
    )


def _read_current_txt_state(root_dir: Path) -> dict[str, Any]:
    official_p = root_dir / "official_results.txt"
    penalty_p = root_dir / "penalty_results.txt"
    notes_p = root_dir / "referee_notes.txt"
    cancelled_m_p = root_dir / "cancelled_matches.txt"
    cancelled_c_p = root_dir / "cancelled_competitions.txt"
    sanctions_p = root_dir / "sanctions.txt"

    officials = (
        [
            {
                "id_partido": e.id_partido,
                "goles_local": int(e.goles_local) if float(e.goles_local).is_integer() else e.goles_local,
                "goles_visitante": (
                    int(e.goles_visitante) if float(e.goles_visitante).is_integer() else e.goles_visitante
                ),
            }
            for e in OfficialResultsFile.read(official_p).entries
        ]
        if official_p.exists()
        else []
    )
    penalties = (
        [
            {
                "id_partido": e.id_partido,
                "goles_local": (
                    None
                    if e.goles_local is None
                    else (int(e.goles_local) if float(e.goles_local).is_integer() else e.goles_local)
                ),
                "goles_visitante": (
                    None
                    if e.goles_visitante is None
                    else (int(e.goles_visitante) if float(e.goles_visitante).is_integer() else e.goles_visitante)
                ),
                "penales_local": e.penales_local,
                "penales_visitante": e.penales_visitante,
            }
            for e in PenaltyResultsFile.read(penalty_p).entries
        ]
        if penalty_p.exists()
        else []
    )
    notes = (
        [{"id_partido": mid, "note": txt} for mid, txt in RefereeNotesFile.read(notes_p).entries]
        if notes_p.exists()
        else []
    )
    cancelled_ids: list[str] = []
    withdrawal_rules: list[dict[str, Any]] = []
    if cancelled_m_p.exists():
        for item in CancelledMatchesFile.read(cancelled_m_p).items:
            if isinstance(item, CancelledMatchRule):
                withdrawal_rules.append(
                    {
                        "club": item.club,
                        "competicion": item.competicion,
                        "jornada_inicio": item.jornada_inicio,
                    }
                )
            else:
                s = item.strip()
                if s and not s.startswith("#"):
                    cancelled_ids.append(s)
    cancelled_comps = (
        CancelledCompetitionsFile.read(cancelled_c_p).competition_ids
        if cancelled_c_p.exists()
        else []
    )
    sanctions = (
        [
            {
                "competicion_nombre": e.competicion_nombre,
                "competicion_temporada": e.competicion_temporada,
                "equipo": e.equipo,
                "puntos_deducidos": (
                    int(e.puntos_deducidos) if float(e.puntos_deducidos).is_integer() else e.puntos_deducidos
                ),
                "motivo": e.motivo,
            }
            for e in SanctionsFile.read(sanctions_p).entries
        ]
        if sanctions_p.exists()
        else []
    )
    return {
        "official_results": officials,
        "penalty_results": penalties,
        "referee_notes": notes,
        "cancelled_matches_ids": cancelled_ids,
        "withdrawal_rules": withdrawal_rules,
        "cancelled_competitions": cancelled_comps,
        "sanctions": sanctions,
    }


def export_admin_data(
    pipe: PipelineResult,
    stats: StatsResult,
    out_admin_dir: Path,
    *,
    db_path: Path,
    root_dir: Path,
    current_season: str,
) -> dict[str, Any]:
    """Export deterministic admin data JSON files into ``out_admin_dir/data/``."""
    data_dir = out_admin_dir / "data"
    data_dir.mkdir(parents=True, exist_ok=True)

    dicts = pipe.dictionaries
    ov = pipe.overrides
    continuity = dicts.club_continuity
    mapa_lat = dicts.mapa_nombres_latinos

    # 1. Load raw SQLite matches + payload hashes for side-by-side raw vs effective view
    raw_by_id: dict[str, dict[str, Any]] = {}
    if db_path.exists():
        with Database(db_path, read_only=True) as db:
            hashes = {
                str(r[0]): str(r[1])
                for r in db.conn.execute("SELECT id_partido, payload_hash FROM matches")
            }
            for rec in db.iter_matches(order_by_cache_ord=True):
                mid = str(rec["id_partido"])
                rec_copy = dict(rec)
                rec_copy["payload_hash"] = hashes.get(mid)
                raw_by_id[mid] = _compact_raw_match(rec_copy)

    # 2. Index post-override records + effective events by match ID for detail drawer
    post_by_id: dict[str, dict[str, Any]] = {}
    for res in pipe.resultados_exitosos:
        pi_r = res.get("partido_info") or {}
        mid_r = str(res.get("id_partido") or pi_r.get("id_partido") or "")
        if mid_r:
            post_by_id[mid_r] = res

    eff_goals: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for g in pipe.goles_df_unificado:
        mid = str(g.get("id_partido") or "")
        if mid:
            eff_goals[mid].append(
                {
                    "jugadora": g.get("jugadora"),
                    "id": g.get("id"),
                    "equipo_jugadora": g.get("equipo_jugadora"),
                    "equipo_acreditado": g.get("equipo_acreditado"),
                    "minuto": g.get("minuto"),
                    "dorsal": g.get("dorsal"),
                    "tipo": g.get("tipo"),
                }
            )
    eff_cards: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for c in pipe.tarjetas_df_unificado:
        mid = str(c.get("id_partido") or "")
        if mid:
            eff_cards[mid].append(
                {
                    "jugadora": c.get("jugadora"),
                    "id": c.get("id"),
                    "equipo": c.get("equipo"),
                    "minuto": c.get("minuto"),
                    "dorsal": c.get("dorsal"),
                    "tipo": c.get("tipo"),
                }
            )
    eff_lineups: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for a in pipe.apariciones_df:
        mid = str(a.get("id_partido") or "")
        if mid:
            eff_lineups[mid].append(
                {
                    "id": a.get("id"),
                    "nombre": a.get("nombre"),
                    "equipo": a.get("equipo"),
                    "dorsal": a.get("dorsal"),
                    "tipo": a.get("tipo"),
                    "es_portera": bool(a.get("es_portera")),
                    "es_capitana": bool(a.get("es_capitana")),
                }
            )
    eff_refs: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for r in pipe.arbitros_df:
        mid = str(r.get("id_partido") or "")
        if mid:
            eff_refs[mid].append({"rol": r.get("rol"), "ime": r.get("ime")})
    eff_staff: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for s in pipe.staff_df:
        mid = str(s.get("id_partido") or "")
        if mid:
            eff_staff[mid].append(
                {"equipo": s.get("equipo"), "rol": s.get("rol"), "nombre": s.get("nombre")}
            )

    # 3. Map overrides to plain dicts
    ov_matches_dict = {
        mid: obj.model_dump(by_alias=True, exclude_none=True)
        for mid, obj in ov.match_overrides.items()
    }
    ov_manual_dict = {
        mid: obj.model_dump(by_alias=True, exclude_none=True)
        for mid, obj in ov.manual_matches.items()
    }
    official_ids = {e.id_partido for e in dicts.official_results}
    penalty_ids = {e.id_partido for e in dicts.penalty_results}
    note_ids = set(dicts.referee_notes.keys())

    # Map competition full name -> competicion_id
    comp_id_by_key: dict[tuple[str, str], str] = {}
    competitions_meta: list[dict[str, Any]] = []
    cancelled_comp_set = set(dicts.cancelled_competition_ids)
    for c in pipe.competiciones_unicas_df:
        cid = str(c.get("competicion_id") or "")
        cn = str(c.get("competicion_nombre") or "")
        ct = str(c.get("competicion_temporada") or "")
        comp_id_by_key[(cn, ct)] = cid
        competitions_meta.append(
            {
                "competicion_id": cid,
                "competicion_nombre": cn,
                "competicion_temporada": ct,
                "nombre_completo_mk": str(c.get("nombre_completo_mk") or f"{cn} {ct}").strip(),
                "is_cancelled": cid in cancelled_comp_set,
            }
        )
    competitions_meta.sort(
        key=lambda x: (_season_sort_key(x["competicion_temporada"]), x["competicion_id"]),
        reverse=True,
    )

    # 4. Group matches by season
    index_by_season: dict[str, list[dict[str, Any]]] = defaultdict(list)
    detail_by_season: dict[str, dict[str, Any]] = defaultdict(dict)
    seen_ids: set[str] = set()

    for p in pipe.partidos_df:
        mid = str(p.get("id_partido") or "")
        if not mid or mid in seen_ids:
            continue
        seen_ids.add(mid)
        season = str(p.get("competicion_temporada") or "unknown")
        cn = str(p.get("competicion_nombre") or "")
        cid = str(p.get("competicion_id") or comp_id_by_key.get((cn, season), ""))
        raw_rec = raw_by_id.get(mid)
        ov_rec = ov_matches_dict.get(mid) or ov_manual_dict.get(mid)

        fecha_val = p.get("fecha")
        fecha_str = (
            fecha_val.strftime("%d.%m.%Y")
            if hasattr(fecha_val, "strftime")
            else (str(fecha_val) if fecha_val else None)
        )

        gl = p.get("goles_local")
        gv = p.get("goles_visitante")
        pl = p.get("penales_local")
        pv = p.get("penales_visitante")

        idx_item = {
            "id_partido": mid,
            "competicion_id": cid,
            "competicion_nombre": cn,
            "competicion_temporada": season,
            "jornada": str(p.get("jornada") or ""),
            "fecha": fecha_str,
            "hora": p.get("hora"),
            "estadio": p.get("estadio"),
            "local": p.get("local"),
            "visitante": p.get("visitante"),
            "goles_local": int(gl) if gl is not None and float(gl).is_integer() else gl,
            "goles_visitante": int(gv) if gv is not None and float(gv).is_integer() else gv,
            "penales_local": int(pl) if pl is not None and float(pl).is_integer() else pl,
            "penales_visitante": int(pv) if pv is not None and float(pv).is_integer() else pv,
            "es_resultado_oficial": bool(p.get("es_resultado_oficial")),
            "es_cancelado": bool(p.get("es_cancelado")),
            "es_retirado": bool(p.get("es_retirado")),
            "es_programado": bool(p.get("es_programado")),
            "has_override": mid in ov_matches_dict,
            "is_manual": mid in ov_manual_dict,
            "has_official": mid in official_ids,
            "has_penalty": mid in penalty_ids,
            "has_referee_note": mid in note_ids,
            "payload_hash": raw_rec.get("payload_hash") if raw_rec else None,
        }
        index_by_season[season].append(idx_item)
        detail_by_season[season][mid] = {
            "raw": raw_rec,
            "effective": {
                **idx_item,
                "goles": eff_goals.get(mid, []),
                "tarjetas": eff_cards.get(mid, []),
                "alineaciones": eff_lineups.get(mid, []),
                "arbitros": eff_refs.get(mid, []),
                "staff": eff_staff.get(mid, []),
                "referee_note": dicts.referee_notes.get(mid),
                "editor": _build_editor_snapshot(idx_item, post_by_id.get(mid), eff_refs.get(mid, [])),
            },
            "override": ov_rec,
        }

    # Include any raw SQLite matches that didn't make it into partidos_df (e.g., future/unscheduled)
    for mid, raw_rec in raw_by_id.items():
        if mid in seen_ids:
            continue
        season = str(raw_rec.get("competicion_temporada") or "unknown")
        cn = str(raw_rec.get("competicion_nombre") or "")
        idx_item = {
            "id_partido": mid,
            "competicion_id": comp_id_by_key.get((cn, season), ""),
            "competicion_nombre": cn,
            "competicion_temporada": season,
            "jornada": str(raw_rec.get("jornada") or ""),
            "fecha": raw_rec.get("fecha"),
            "hora": raw_rec.get("hora"),
            "estadio": raw_rec.get("estadio"),
            "local": raw_rec.get("local"),
            "visitante": raw_rec.get("visitante"),
            "goles_local": raw_rec.get("goles_local"),
            "goles_visitante": raw_rec.get("goles_visitante"),
            "penales_local": raw_rec.get("penales_local"),
            "penales_visitante": raw_rec.get("penales_visitante"),
            "es_resultado_oficial": bool(raw_rec.get("es_resultado_oficial")),
            "es_cancelado": bool(raw_rec.get("es_cancelado")),
            "es_retirado": False,
            "es_programado": bool(raw_rec.get("es_programado")),
            "has_override": mid in ov_matches_dict,
            "is_manual": False,
            "has_official": mid in official_ids,
            "has_penalty": mid in penalty_ids,
            "has_referee_note": mid in note_ids,
            "payload_hash": raw_rec.get("payload_hash"),
        }
        index_by_season[season].append(idx_item)
        detail_by_season[season][mid] = {
            "raw": raw_rec,
            "effective": {
                **idx_item,
                "editor": _build_editor_snapshot(idx_item, post_by_id.get(mid), eff_refs.get(mid, [])),
            },
            "override": ov_matches_dict.get(mid),
        }

    seasons_sorted = sorted(index_by_season.keys(), key=_season_sort_key, reverse=True)
    for season in seasons_sorted:
        slug = _season_slug(season)
        rows = sorted(
            index_by_season[season],
            key=lambda x: (str(x["competicion_nombre"]), str(x["jornada"]), str(x["id_partido"])),
        )
        _json_write(data_dir / f"index-{slug}.json", rows)
        _json_write(data_dir / f"matches-{slug}.json", detail_by_season[season])

    # 5. Canonical clubs & players autocomplete catalog
    raw_clubs: set[str] = set()
    for p in pipe.partidos_df:
        if p.get("local"):
            raw_clubs.add(str(p["local"]))
        if p.get("visitante"):
            raw_clubs.add(str(p["visitante"]))
    canon_clubs = sorted({resolver_club_canonico(c, continuity) or c for c in raw_clubs})
    clubs_meta = [
        {
            "mk": c,
            "slug": generar_id_seguro(c, mapa_lat) or "",
            "aliases": [a for a in obtener_aliases_club(c, continuity) if a != c],
        }
        for c in canon_clubs
    ]

    players_meta: list[dict[str, str]] = []
    seen_p: set[str] = set()
    for pl in stats.jugadoras_stats_df:
        pid = str(pl.get("id") or "")
        if not pid or pid in seen_p:
            continue
        seen_p.add(pid)
        players_meta.append(
            {
                "id": pid,
                "name": str(pl.get("PlayerName_mk") or pid),
            }
        )
    players_meta.sort(key=lambda x: x["name"])

    # Suggested next synthetic ID for manual matches (>= 900000000)
    existing_manual_ids = [int(k) for k in ov_manual_dict if k.isdigit()]
    next_manual_id = max(existing_manual_ids, default=899_999_999) + 1

    meta_payload = {
        "schema_version": 1,
        "repo": "MarcosMarinM/zfudbalmk",
        "default_branch": "main",
        "current_season": current_season,
        "seasons": [
            {"season": s, "slug": _season_slug(s), "match_count": len(index_by_season[s])}
            for s in seasons_sorted
        ],
        "competitions": competitions_meta,
        "clubs": clubs_meta,
        "players": players_meta,
        "next_manual_id": next_manual_id,
        "txt_state": _read_current_txt_state(root_dir),
        "override_match_ids": sorted(ov_matches_dict.keys()),
        "manual_match_ids": sorted(ov_manual_dict.keys()),
    }
    _json_write(data_dir / "meta.json", meta_payload)

    return {
        "seasons": len(seasons_sorted),
        "total_matches": sum(len(v) for v in index_by_season.values()),
        "clubs": len(clubs_meta),
        "players": len(players_meta),
    }


def build_admin_bundle(
    root_dir: Path,
    out_admin_dir: Path,
    *,
    pipe: PipelineResult,
    stats: StatsResult,
    db_path: Path,
    current_season: str,
) -> dict[str, Any]:
    """Copy static SPA from ``admin/``, export JSON Schemas, and write ``data/*.json``."""
    out_admin_dir.mkdir(parents=True, exist_ok=True)

    # Copy SPA source files from repo_root/admin/
    admin_src = root_dir / "admin"
    copied_files: list[str] = []
    if admin_src.is_dir():
        for src in sorted(admin_src.iterdir()):
            if src.is_file() and src.suffix in (".html", ".css", ".js", ".svg", ".png", ".json"):
                shutil.copy2(src, out_admin_dir / src.name)
                copied_files.append(src.name)

    favicon = root_dir / "favicon.png"
    if favicon.exists() and not (out_admin_dir / "favicon.png").exists():
        shutil.copy2(favicon, out_admin_dir / "favicon.png")

    # Export authoritative JSON Schemas into out_admin_dir/schemas/
    export_json_schemas(out_admin_dir / "schemas")

    # Also ensure overrides/ matches current bundle (read-only sanity)
    _ = load_overrides(root_dir / "overrides")

    data_summary = export_admin_data(
        pipe,
        stats,
        out_admin_dir,
        db_path=db_path,
        root_dir=root_dir,
        current_season=current_season,
    )
    return {"out_dir": str(out_admin_dir), "static_files": copied_files, **data_summary}
