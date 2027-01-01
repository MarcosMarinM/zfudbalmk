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
    ClassificationStylesFile,
    ClubContinuityFile,
    ConversionsFile,
    EntityCorrectionsFile,
    GradoviFile,
    HealthIgnoredFile,
    NameCorrectionsFile,
    OfficialResultsFile,
    PenaltyResultsFile,
    PersonLinksExcludeFile,
    RangosIdsFile,
    RefereeNotesFile,
    SanctionsFile,
    StadiumCoordsFile,
    resolver_club_canonico,
)
from ..dictionaries.models import CancelledMatchRule
from ..overrides import export_json_schemas, load_overrides
from ..pipeline.models import PipelineResult
from ..stats.models import StatsResult
from ..text.minutes import (
    formatear_minuto_partido,
    is_after_match_minute,
    is_before_match_minute,
    is_half_time_minute,
    is_penalty_shootout_minute,
)
from ..text.names import normalize_for_join, reordenar_nombre_idempotente, str_squish
from ..text.slug import generar_id_seguro
from ..text.translit import is_latin, latin_to_cyrillic_pipeline

_RE_SUB_TEXT = re.compile(
    r"(?:Min\s+[^:]+:\s*)?Entra\s+(.*?)\s*(?:\((\d*)\))?\s+por\s+(.*?)\s*(?:\((\d*)\))?\s*$",
    re.IGNORECASE,
)

_RE_TRAILING_SEASON = re.compile(r"\s+\d{2}/\d{2}$")


def _clean_comp_display_name(nombre_completo_mk: Any, fallback: str = "") -> str:
    """Return final post-correction competition display name without trailing season."""
    full = str_squish(nombre_completo_mk) or ""
    if full:
        stripped = _RE_TRAILING_SEASON.sub("", full).strip()
        if stripped:
            return stripped
    return str_squish(fallback) or ""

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
    if is_before_match_minute(val):
        return "BM"
    if is_half_time_minute(val):
        return "DB"
    if is_penalty_shootout_minute(val):
        return "DPS"
    if is_after_match_minute(val):
        return "AM"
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


def _resolve_sub_player_name(
    raw_name: str,
    dorsal: int | None,
    side: str,
    lineup_by_side_dorsal: dict[tuple[str, int], str],
    lineup_names_by_norm: dict[tuple[str, str], str],
    name_corr: dict[str, str],
) -> str:
    if dorsal is not None and (side, dorsal) in lineup_by_side_dorsal:
        return lineup_by_side_dorsal[(side, dorsal)]
    cleaned = str_squish(raw_name) or ""
    if not cleaned:
        return ""
    if is_latin(cleaned):
        cleaned = latin_to_cyrillic_pipeline(cleaned) or cleaned
    reord = reordenar_nombre_idempotente(cleaned) or cleaned
    for cand in (reord, cleaned):
        nk = normalize_for_join(cand) or ""
        if (side, nk) in lineup_names_by_norm:
            return lineup_names_by_norm[(side, nk)]
        if nk in name_corr:
            return name_corr[nk]
    return reord


def _build_editor_snapshot(
    idx_item: dict[str, Any],
    post_rec: dict[str, Any] | None,
    *,
    eff_goals_list: list[dict[str, Any]],
    eff_cards_list: list[dict[str, Any]],
    eff_penales_list: list[dict[str, Any]],
    eff_lineups_list: list[dict[str, Any]],
    eff_refs_list: list[dict[str, Any]],
    eff_staff_list: list[dict[str, Any]],
    player_name_by_id: dict[str, str],
    name_corr: dict[str, str],
) -> dict[str, Any]:
    """Build a ready-to-edit structured payload using ONLY final post-correction names."""
    local_nm = idx_item.get("local") or ""
    visit_nm = idx_item.get("visitante") or ""
    rec = post_rec or {}
    pi = rec.get("partido_info") or {}
    rec_local = pi.get("local") or local_nm
    rec_visit = pi.get("visitante") or visit_nm

    def _canon_player(pid: Any, fallback_name: Any) -> str:
        if pid is not None and str(pid) in player_name_by_id:
            return player_name_by_id[str(pid)]
        raw = str_squish(fallback_name) or ""
        if not raw:
            return ""
        if is_latin(raw):
            raw = latin_to_cyrillic_pipeline(raw) or raw
        reord = reordenar_nombre_idempotente(raw) or raw
        nk = normalize_for_join(reord) or ""
        if nk in name_corr:
            return name_corr[nk]
        nk_raw = normalize_for_join(raw) or ""
        if nk_raw in name_corr:
            return name_corr[nk_raw]
        return reord

    # 1. Lineups (prefer final corrected apariciones_df; fall back only if match excluded from stats)
    lineups: list[dict[str, Any]] = []
    if eff_lineups_list:
        for row in eff_lineups_list:
            side = _side_from_team(row.get("equipo"), local_nm, visit_nm)
            rol = str(row.get("tipo") or "Titular")
            if rol not in ("Titular", "Suplente"):
                rol = "Titular"
            lineups.append(
                {
                    "side": side,
                    "nombre": _canon_player(row.get("id"), row.get("nombre")),
                    "dorsal": row.get("dorsal"),
                    "rol": rol,
                    "es_portera": bool(row.get("es_portera")),
                    "es_capitana": bool(row.get("es_capitana")),
                }
            )
    else:
        for side, key in (("L", "alineacion_local"), ("V", "alineacion_visitante")):
            for row in rec.get(key) or ():
                rol = str(row.get("tipo") or "Titular")
                if rol not in ("Titular", "Suplente"):
                    rol = "Titular"
                lineups.append(
                    {
                        "side": side,
                        "nombre": _canon_player(None, row.get("nombre")),
                        "dorsal": row.get("dorsal"),
                        "rol": rol,
                        "es_portera": bool(row.get("es_portera")),
                        "es_capitana": bool(row.get("es_capitana")),
                    }
                )

    lineup_by_side_dorsal: dict[tuple[str, int], str] = {}
    lineup_names_by_norm: dict[tuple[str, str], str] = {}
    for lp in lineups:
        nm = lp["nombre"]
        if not nm:
            continue
        if lp["dorsal"] is not None:
            try:
                lineup_by_side_dorsal[(lp["side"], int(lp["dorsal"]))] = nm
            except (TypeError, ValueError):
                pass
        nk = normalize_for_join(nm) or ""
        if nk:
            lineup_names_by_norm[(lp["side"], nk)] = nm

    # 2. Goals (prefer final corrected goles_df_unificado)
    goals: list[dict[str, Any]] = []
    if eff_goals_list:
        for g in eff_goals_list:
            g_tipo = str(g.get("tipo") or "Normal")
            if g_tipo not in ("Normal", "Penal", "Autogol"):
                g_tipo = "Normal"
            goals.append(
                {
                    "side": _side_from_team(g.get("equipo_jugadora"), local_nm, visit_nm),
                    "jugadora": _canon_player(g.get("id"), g.get("jugadora")),
                    "minuto": _fmt_editor_minute(g.get("minuto")),
                    "dorsal": g.get("dorsal"),
                    "tipo": g_tipo,
                }
            )
    else:
        for g in rec.get("goles") or ():
            g_tipo = str(g.get("tipo") or "Normal")
            if g_tipo not in ("Normal", "Penal", "Autogol"):
                g_tipo = "Normal"
            side = _side_from_team(g.get("equipo_jugadora"), rec_local, rec_visit)
            goals.append(
                {
                    "side": side,
                    "jugadora": _resolve_sub_player_name(
                        str(g.get("jugadora") or ""),
                        g.get("dorsal"),
                        side,
                        lineup_by_side_dorsal,
                        lineup_names_by_norm,
                        name_corr,
                    ),
                    "minuto": _fmt_editor_minute(g.get("minuto")),
                    "dorsal": g.get("dorsal"),
                    "tipo": g_tipo,
                }
            )

    # 3. Cards (prefer final corrected tarjetas_df_unificado)
    cards: list[dict[str, Any]] = []
    if eff_cards_list:
        for c in eff_cards_list:
            c_tipo = str(c.get("tipo") or "Amarilla")
            if c_tipo not in ("Amarilla", "Roja", "Doble Amarilla"):
                c_tipo = "Amarilla"
            cards.append(
                {
                    "side": _side_from_team(c.get("equipo"), local_nm, visit_nm),
                    "jugadora": _canon_player(c.get("id"), c.get("jugadora")),
                    "minuto": _fmt_editor_minute(c.get("minuto")),
                    "dorsal": c.get("dorsal"),
                    "tipo": c_tipo,
                }
            )
    else:
        for c in rec.get("tarjetas") or ():
            c_tipo = str(c.get("tipo") or "Amarilla")
            if c_tipo == "Roja" and str(c.get("motivo") or "").lower() == "doble amarilla":
                c_tipo = "Doble Amarilla"
            if c_tipo not in ("Amarilla", "Roja", "Doble Amarilla"):
                c_tipo = "Amarilla"
            side = _side_from_team(c.get("equipo"), rec_local, rec_visit)
            cards.append(
                {
                    "side": side,
                    "jugadora": _resolve_sub_player_name(
                        str(c.get("jugadora") or ""),
                        c.get("dorsal"),
                        side,
                        lineup_by_side_dorsal,
                        lineup_names_by_norm,
                        name_corr,
                    ),
                    "minuto": _fmt_editor_minute(c.get("minuto")),
                    "dorsal": c.get("dorsal"),
                    "tipo": c_tipo,
                }
            )

    # 4. Substitutions (resolve player names against corrected match lineup)
    substitutions: list[dict[str, Any]] = []
    for side, key in (("L", "cambios_local"), ("V", "cambios_visitante")):
        for row in rec.get(key) or ():
            parsed = _parse_sub_row(side, row)
            parsed["entra_nombre"] = _resolve_sub_player_name(
                parsed["entra_nombre"],
                parsed["entra_dorsal"],
                side,
                lineup_by_side_dorsal,
                lineup_names_by_norm,
                name_corr,
            )
            parsed["sale_nombre"] = _resolve_sub_player_name(
                parsed["sale_nombre"],
                parsed["sale_dorsal"],
                side,
                lineup_by_side_dorsal,
                lineup_names_by_norm,
                name_corr,
            )
            substitutions.append(parsed)

    # 5. Referees (ONLY final corrected arbitros_df — never un-corrected raw FFM strings)
    referees: dict[str, Any] = {fk: "" for fk, _lbl in _REFEREE_FIELD_TO_ROLE}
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
        if fk and r_item.get("ime") and not referees[fk]:
            referees[fk] = str(r_item["ime"])

    # 6. Staff (ONLY final corrected staff_df — post-transliteration & reversed-name cleanup)
    staff: list[dict[str, Any]] = []
    for st in eff_staff_list:
        nm = str(st.get("nombre") or "").strip()
        if not nm:
            continue
        staff.append(
            {
                "side": _side_from_team(st.get("equipo"), local_nm, visit_nm),
                "rol": str(st.get("rol") or "head_coach"),
                "nombre": nm,
            }
        )

    # 7. Penalty shootout kickers
    penalties: list[dict[str, Any]] = []
    if eff_penales_list:
        for p_ev in eff_penales_list:
            res_p = str(p_ev.get("resultado_penal") or p_ev.get("tipo") or "Gol")
            if res_p not in ("Gol", "Fallado"):
                res_p = "Gol"
            penalties.append(
                {
                    "side": _side_from_team(p_ev.get("equipo"), local_nm, visit_nm),
                    "jugadora": _canon_player(p_ev.get("id"), p_ev.get("jugadora")),
                    "dorsal": p_ev.get("dorsal"),
                    "resultado": res_p,
                }
            )
    else:
        for p_ev in rec.get("penales") or ():
            res_p = str(p_ev.get("resultado_penal") or p_ev.get("tipo") or "Gol")
            if res_p not in ("Gol", "Fallado"):
                res_p = "Gol"
            side = _side_from_team(p_ev.get("equipo"), rec_local, rec_visit)
            penalties.append(
                {
                    "side": side,
                    "jugadora": _resolve_sub_player_name(
                        str(p_ev.get("jugadora") or ""),
                        p_ev.get("dorsal"),
                        side,
                        lineup_by_side_dorsal,
                        lineup_names_by_norm,
                        name_corr,
                    ),
                    "dorsal": p_ev.get("dorsal"),
                    "resultado": res_p,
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
        "penalties": penalties,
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
    health_ign_p = root_dir / "health_ignored.txt"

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
        [
            {
                "id_partido": e.id_partido,
                "note": e.mk,
                "note_sq": e.sq,
                "note_es": e.es,
                "note_en": e.en,
            }
            for e in RefereeNotesFile.read(notes_p).entries
        ]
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
    health_ignored = (
        [
            {"id_partido": e.id_partido, "kind": e.kind, "reason": e.reason}
            for e in HealthIgnoredFile.read(health_ign_p).entries
        ]
        if health_ign_p.exists()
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
        "health_ignored": health_ignored,
    }


def _read_dictionaries_state(root_dir: Path) -> dict[str, Any]:
    conv_p = root_dir / "conversions.txt"
    name_p = root_dir / "name_corrections.txt"
    ent_p = root_dir / "entity_corrections.txt"
    rangos_p = root_dir / "rangos_ids.txt"
    ple_p = root_dir / "person_links_exclude.txt"

    conversions = (
        [{"original": o, "corregido": c} for o, c in ConversionsFile.read(conv_p).entries]
        if conv_p.exists()
        else []
    )
    name_corrections = (
        [
            {"original_mk": mk, "latin_sq": sq, "latin_es": es, "latin_en": en}
            for mk, sq, es, en in NameCorrectionsFile.read(name_p).entries
        ]
        if name_p.exists()
        else []
    )
    entity_corrections = (
        [
            {"original_mk": mk, "latin_sq": sq, "latin_es": es, "latin_en": en}
            for mk, sq, es, en in EntityCorrectionsFile.read(ent_p).entries
        ]
        if ent_p.exists()
        else []
    )
    rangos_ids = RangosIdsFile.read(rangos_p).ranges_with_comments() if rangos_p.exists() else []
    person_links_exclude = (
        [{"nombre_mk": nm, "pair_type": pt} for nm, pt in PersonLinksExcludeFile.read(ple_p).entries]
        if ple_p.exists()
        else []
    )
    gradovi_p = root_dir / "gradovi.txt"
    gradovi = (
        [{"mk": mk, "sq": sq, "es": es, "en": en} for mk, sq, es, en in GradoviFile.read(gradovi_p).entries]
        if gradovi_p.exists()
        else []
    )
    cc_p = root_dir / "club_continuity.txt"
    club_continuity = (
        [
            {"old_name": o, "new_name": n, "season_from": sf}
            for o, n, sf in ClubContinuityFile.read(cc_p).entries
        ]
        if cc_p.exists()
        else []
    )
    cs_p = root_dir / "classification_styles.txt"
    classification_styles = (
        ClassificationStylesFile.read(cs_p).flat_entries() if cs_p.exists() else []
    )
    sc_p = root_dir / "stadium_coords.txt"
    stadium_coords = (
        [
            {"estadio_mk": est, "lat": round(lat, 6), "lng": round(lng, 6)}
            for est, lat, lng in StadiumCoordsFile.read(sc_p).entries
        ]
        if sc_p.exists()
        else []
    )
    return {
        "conversions": conversions,
        "name_corrections": name_corrections,
        "entity_corrections": entity_corrections,
        "rangos_ids": rangos_ids,
        "person_links_exclude": person_links_exclude,
        "gradovi": gradovi,
        "club_continuity": club_continuity,
        "classification_styles": classification_styles,
        "stadium_coords": stadium_coords,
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

    # Canonical player name map by ADE/DOB id (final post-correction PlayerName_mk)
    player_name_by_id: dict[str, str] = {}
    for pl in stats.jugadoras_stats_df:
        pid = str(pl.get("id") or "")
        pnm = str(pl.get("PlayerName_mk") or "").strip()
        if pid and pnm and pid not in player_name_by_id:
            player_name_by_id[pid] = pnm

    name_corr: dict[str, str] = dict(dicts.mapa_conversiones)
    for row in dicts.mapa_nombres_jugadoras_long:
        if row.get("lang") == "mk" and row.get("original_mk") and row.get("translated_name"):
            nk = normalize_for_join(row["original_mk"])
            if nk:
                name_corr[nk] = str(row["translated_name"])
    skip_refs = set(stats.referee_ids_to_skip)
    skip_staff = set(stats.staff_names_to_skip)
    skip_stads = set(stats.stadium_ids_to_skip)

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
            pid = g.get("id")
            eff_goals[mid].append(
                {
                    "jugadora": player_name_by_id.get(str(pid), g.get("jugadora")) if pid else g.get("jugadora"),
                    "id": pid,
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
            pid = c.get("id")
            eff_cards[mid].append(
                {
                    "jugadora": player_name_by_id.get(str(pid), c.get("jugadora")) if pid else c.get("jugadora"),
                    "id": pid,
                    "equipo": c.get("equipo"),
                    "minuto": c.get("minuto"),
                    "dorsal": c.get("dorsal"),
                    "tipo": c.get("tipo"),
                }
            )
    eff_penales: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for p_ev in pipe.penales_df_unificado:
        mid = str(p_ev.get("id_partido") or "")
        if mid:
            pid = p_ev.get("id")
            eff_penales[mid].append(
                {
                    "jugadora": player_name_by_id.get(str(pid), p_ev.get("jugadora")) if pid else p_ev.get("jugadora"),
                    "id": pid,
                    "equipo": p_ev.get("equipo"),
                    "dorsal": p_ev.get("dorsal"),
                    "resultado_penal": p_ev.get("resultado_penal") or p_ev.get("tipo") or "Gol",
                }
            )
    eff_lineups: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for a in pipe.apariciones_df:
        mid = str(a.get("id_partido") or "")
        if mid:
            pid = a.get("id")
            eff_lineups[mid].append(
                {
                    "id": pid,
                    "nombre": player_name_by_id.get(str(pid), a.get("nombre")) if pid else a.get("nombre"),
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
        ime = r.get("ime")
        if mid and ime:
            rslug = generar_id_seguro(str(ime), mapa_lat) or ""
            if rslug not in skip_refs:
                eff_refs[mid].append({"rol": r.get("rol"), "ime": str(ime)})
    eff_staff: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for s in pipe.staff_df:
        mid = str(s.get("id_partido") or "")
        snm = s.get("nombre")
        if mid and snm and str(snm) not in skip_staff:
            eff_staff[mid].append(
                {"equipo": s.get("equipo"), "rol": s.get("rol"), "nombre": str(snm)}
            )
    eff_stadium_by_id: dict[str, str] = {}
    for e in pipe.estadios_df:
        mid = str(e.get("id_partido") or "")
        est = str(e.get("estadio") or "").strip()
        if mid and est:
            eslug = generar_id_seguro(est, mapa_lat) or ""
            if eslug and eslug not in skip_stads:
                eff_stadium_by_id[mid] = est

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

    # Map competition keys -> competicion_id & final post-correction display name
    comp_id_by_key: dict[tuple[str, str], str] = {}
    comp_display_by_id: dict[str, str] = {}
    comp_display_by_key: dict[tuple[str, str], str] = {}
    competitions_meta: list[dict[str, Any]] = []
    cancelled_comp_set = set(dicts.cancelled_competition_ids)
    for c in pipe.competiciones_unicas_df:
        cid = str(c.get("competicion_id") or "")
        raw_cn = str(c.get("competicion_nombre") or "")
        ct = str(c.get("competicion_temporada") or "")
        full_mk = str(c.get("nombre_completo_mk") or f"{raw_cn} {ct}").strip()
        display_cn = _clean_comp_display_name(full_mk, raw_cn)
        comp_id_by_key[(raw_cn, ct)] = cid
        if cid:
            comp_display_by_id[cid] = display_cn
        comp_display_by_key[(raw_cn, ct)] = display_cn
        competitions_meta.append(
            {
                "competicion_id": cid,
                "competicion_nombre": display_cn,
                "competicion_temporada": ct,
                "nombre_completo_mk": full_mk,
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
        raw_cn = str(p.get("competicion_nombre") or "")
        cid = str(p.get("competicion_id") or comp_id_by_key.get((raw_cn, season), ""))
        display_cn = (
            comp_display_by_id.get(cid)
            or comp_display_by_key.get((raw_cn, season))
            or _clean_comp_display_name(raw_cn, raw_cn)
        )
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

        local_nm = p.get("local")
        visit_nm = p.get("visitante")
        canon_club_tokens: list[str] = []
        for c_nm in (local_nm, visit_nm):
            if not c_nm:
                continue
            canon_nm = resolver_club_canonico(str(c_nm), continuity) or str(c_nm)
            if canon_nm != str(c_nm) and canon_nm not in canon_club_tokens:
                canon_club_tokens.append(canon_nm)

        idx_item = {
            "id_partido": mid,
            "competicion_id": cid,
            "competicion_nombre": display_cn,
            "competicion_temporada": season,
            "jornada": str(p.get("jornada") or ""),
            "fecha": fecha_str,
            "hora": p.get("hora"),
            "estadio": eff_stadium_by_id.get(mid),
            "local": local_nm,
            "visitante": visit_nm,
            "search_clubs": " | ".join(canon_club_tokens),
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
        editor_snap = _build_editor_snapshot(
            idx_item,
            post_by_id.get(mid),
            eff_goals_list=eff_goals.get(mid, []),
            eff_cards_list=eff_cards.get(mid, []),
            eff_penales_list=eff_penales.get(mid, []),
            eff_lineups_list=eff_lineups.get(mid, []),
            eff_refs_list=eff_refs.get(mid, []),
            eff_staff_list=eff_staff.get(mid, []),
            player_name_by_id=player_name_by_id,
            name_corr=name_corr,
        )

        # Compact search string containing ONLY final post-correction person names for this match
        people_tokens: list[str] = []
        seen_people: set[str] = set()
        for nm in (
            *(lp["nombre"] for lp in editor_snap["lineups"]),
            *(g["jugadora"] for g in editor_snap["goals"]),
            *(c["jugadora"] for c in editor_snap["cards"]),
            *(r_val for r_val in editor_snap["referees"].values()),
            *(st["nombre"] for st in editor_snap["staff"]),
        ):
            s_nm = str(nm or "").strip()
            if s_nm and s_nm not in seen_people:
                seen_people.add(s_nm)
                people_tokens.append(s_nm)
        idx_item["search_people"] = " | ".join(people_tokens)

        index_by_season[season].append(idx_item)
        detail_by_season[season][mid] = {
            "raw": raw_rec,
            "effective": {
                **idx_item,
                "goles": eff_goals.get(mid, []),
                "tarjetas": eff_cards.get(mid, []),
                "penales": eff_penales.get(mid, []),
                "alineaciones": eff_lineups.get(mid, []),
                "arbitros": eff_refs.get(mid, []),
                "staff": eff_staff.get(mid, []),
                "referee_note": dicts.referee_notes.get(mid),
                "referee_note_i18n": dicts.referee_notes_i18n.get(mid),
                "editor": editor_snap,
            },
            "override": ov_rec,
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

    # 5. Strictly post-correction autocomplete catalogs (clubs, players, referees, staff, stadiums)
    skip_teams = set(stats.team_names_to_skip_mk) | {
        resolver_club_canonico(t, continuity) or t for t in stats.team_names_to_skip_mk
    }
    raw_clubs: set[str] = set()
    for p in pipe.partidos_df:
        if p.get("local"):
            raw_clubs.add(str(p["local"]))
        if p.get("visitante"):
            raw_clubs.add(str(p["visitante"]))
    canon_clubs = sorted({resolver_club_canonico(c, continuity) or c for c in raw_clubs} - skip_teams)
    clubs_meta = [
        {
            "mk": c,
            "slug": generar_id_seguro(c, mapa_lat) or "",
        }
        for c in canon_clubs
    ]

    players_meta: list[dict[str, str]] = []
    seen_p_names: set[str] = set()
    for pl in stats.jugadoras_stats_df:
        pid = str(pl.get("id") or "")
        pnm = str(pl.get("PlayerName_mk") or "").strip()
        if not pid or not pnm or pnm in seen_p_names:
            continue
        seen_p_names.add(pnm)
        players_meta.append({"id": pid, "name": pnm})
    players_meta.sort(key=lambda x: x["name"])

    referees_catalog = sorted(
        {
            str(r["ime"])
            for r in pipe.arbitros_df
            if r.get("ime") and (generar_id_seguro(str(r["ime"]), mapa_lat) or "") not in skip_refs
        }
    )
    staff_catalog = sorted(
        {
            str(s["nombre"])
            for s in pipe.staff_df
            if s.get("nombre") and str(s["nombre"]) not in skip_staff
        }
    )
    stadiums_catalog = sorted(
        {
            str(e["estadio"])
            for e in pipe.estadios_df
            if e.get("estadio")
            and (generar_id_seguro(str(e["estadio"]), mapa_lat) or "") not in skip_stads
            and bool(generar_id_seguro(str(e["estadio"]), mapa_lat))
        }
    )

    cities_catalog = sorted(
        {
            str(r["mk"]).strip()
            for r in dicts.mapa_ciudades_long
            if r.get("mk") and str(r["mk"]).strip()
        }
    )

    # Active players (current & previous season) bio coverage queue — strictly boolean flags, NEVER under-16 DOBs!
    recent_seasons: set[str] = {current_season}
    if len(seasons_sorted) >= 2:
        recent_seasons.add(seasons_sorted[1])
    elif "/" in current_season:
        try:
            yy = int(current_season.split("/")[0]) - 1
            recent_seasons.add(f"{yy:02d}/{(yy + 1):02d}")
        except ValueError:
            pass

    active_apps: dict[str, int] = defaultdict(int)
    active_last_club: dict[str, tuple[str, str]] = {}
    for ap in pipe.apariciones_df:
        pid_a = str(ap.get("id") or "")
        if not pid_a:
            continue
        seas_a = str(ap.get("competicion_temporada") or "")
        if seas_a not in recent_seasons:
            continue
        if (ap.get("minutos_jugados") or 0) <= 0:
            continue
        active_apps[pid_a] += 1
        eq_a = str(ap.get("equipo") or "").strip()
        if eq_a and eq_a != "Македонија":
            prev_pair = active_last_club.get(pid_a)
            if prev_pair is None or seas_a >= prev_pair[0]:
                active_last_club[pid_a] = (seas_a, eq_a)

    pl_by_id = {str(pl.get("id") or ""): pl for pl in stats.jugadoras_stats_df if pl.get("id")}
    active_players_bio: list[dict[str, Any]] = []
    for pid_a, n_apps in sorted(active_apps.items(), key=lambda kv: (-kv[1], kv[0])):
        pl = pl_by_id.get(pid_a)
        if pl is None:
            continue
        pnm = str(pl.get("PlayerName_mk") or "").strip()
        if not pnm:
            continue
        active_players_bio.append(
            {
                "id": pid_a,
                "name": pnm,
                "apps": n_apps,
                "club": active_last_club.get(pid_a, ("", ""))[1],
                "has_dob": pl.get("fecha_nacimiento") is not None,
                "has_place": bool(str(pl.get("ciudad_nacimiento") or "").strip()),
                "has_pos": bool(str(pl.get("primary_position") or pl.get("posicion_final_unificada") or "").strip()),
            }
        )

    # Data health diagnostics (100% deterministic, boolean-only bio coverage — NEVER under-16 DOBs)
    prva_cur_apps: dict[str, int] = defaultdict(int)
    prva_cur_club: dict[str, str] = {}
    for ap in pipe.apariciones_df:
        pid_a = str(ap.get("id") or "")
        if not pid_a or (ap.get("minutos_jugados") or 0) <= 0:
            continue
        if str(ap.get("competicion_temporada") or "") != current_season:
            continue
        cn_a = str(ap.get("competicion_nombre") or "")
        if "\u041f\u0440\u0432\u0430" not in cn_a:
            continue
        prva_cur_apps[pid_a] += 1
        eq_a = str(ap.get("equipo") or "").strip()
        if eq_a:
            prva_cur_club[pid_a] = eq_a

    prva_incomplete_players: list[dict[str, Any]] = []
    prva_with_dob = 0
    prva_with_place = 0
    prva_with_pos = 0
    for pid_a, n_apps in sorted(prva_cur_apps.items(), key=lambda kv: (-kv[1], kv[0])):
        pl = pl_by_id.get(pid_a)
        if pl is None:
            continue
        has_dob = pl.get("fecha_nacimiento") is not None
        has_place = bool(str(pl.get("ciudad_nacimiento") or "").strip())
        has_pos = bool(str(pl.get("primary_position") or pl.get("posicion_final_unificada") or "").strip())
        if has_dob:
            prva_with_dob += 1
        if has_place:
            prva_with_place += 1
        if has_pos:
            prva_with_pos += 1
        if not (has_dob and has_place and has_pos):
            prva_incomplete_players.append(
                {
                    "id": pid_a,
                    "name": str(pl.get("PlayerName_mk") or pid_a),
                    "club": prva_cur_club.get(pid_a, ""),
                    "apps": n_apps,
                    "has_dob": has_dob,
                    "has_place": has_place,
                    "has_pos": has_pos,
                }
            )

    tot_players_bio = len(pl_by_id)
    tot_with_dob = sum(1 for pl in pl_by_id.values() if pl.get("fecha_nacimiento") is not None)
    tot_with_place = sum(1 for pl in pl_by_id.values() if str(pl.get("ciudad_nacimiento") or "").strip())
    tot_with_pos = sum(
        1
        for pl in pl_by_id.values()
        if str(pl.get("primary_position") or pl.get("posicion_final_unificada") or "").strip()
    )

    # Post-override event minute anomalies (played, non-official, non-cancelled matches)
    played_match_by_id: dict[str, dict[str, Any]] = {}
    for p in pipe.partidos_df:
        mid = p.get("id_partido")
        if mid is None:
            continue
        if bool(p.get("es_programado")) or bool(p.get("es_cancelado")) or bool(p.get("es_resultado_oficial")):
            continue
        played_match_by_id[str(mid)] = p

    goals_no_min_by_mid: dict[str, int] = defaultdict(int)
    for g in pipe.goles_df_unificado:
        mid = str(g.get("id_partido") or "")
        if mid in played_match_by_id and g.get("minuto") is None:
            goals_no_min_by_mid[mid] += 1

    cards_no_min_by_mid: dict[str, int] = defaultdict(int)
    for c_row in pipe.tarjetas_df_unificado:
        mid = str(c_row.get("id_partido") or "")
        if mid in played_match_by_id and c_row.get("minuto") is None:
            cards_no_min_by_mid[mid] += 1

    health_ign_path = root_dir / "health_ignored.txt"
    ignored_entries = HealthIgnoredFile.read(health_ign_path).entries if health_ign_path.is_file() else []
    ignored_by_mid_kind: dict[tuple[str, str], str] = {
        (e.id_partido, e.kind): e.reason for e in ignored_entries
    }
    ignored_entries_by_mid: dict[str, list[Any]] = defaultdict(list)
    for e in ignored_entries:
        ignored_entries_by_mid[e.id_partido].append(e)

    anomaly_mids = sorted(
        set(goals_no_min_by_mid.keys()) | set(cards_no_min_by_mid.keys()),
        key=lambda m_id: (
            str(played_match_by_id[m_id].get("competicion_temporada") or ""),
            int(m_id) if m_id.isdigit() else 0,
        ),
        reverse=True,
    )
    event_anomalies: list[dict[str, Any]] = []
    ignored_anomalies: list[dict[str, Any]] = []
    for mid in anomaly_mids:
        pm = played_match_by_id[mid]
        seas = str(pm.get("competicion_temporada") or "")
        raw_g = goals_no_min_by_mid.get(mid, 0)
        raw_c = cards_no_min_by_mid.get(mid, 0)
        goals_ign = (mid, "goals") in ignored_by_mid_kind or (mid, "all") in ignored_by_mid_kind
        cards_ign = (mid, "cards") in ignored_by_mid_kind or (mid, "all") in ignored_by_mid_kind
        active_g = 0 if goals_ign else raw_g
        active_c = 0 if cards_ign else raw_c
        base_row = {
            "id_partido": mid,
            "season": seas,
            "season_slug": _season_slug(seas),
            "comp": str(pm.get("competicion_nombre") or ""),
            "fecha": str(pm.get("fecha") or ""),
            "local": str(pm.get("local") or ""),
            "visitante": str(pm.get("visitante") or ""),
        }
        if active_g > 0 or active_c > 0:
            event_anomalies.append(
                {
                    **base_row,
                    "goals_no_min": active_g,
                    "cards_no_min": active_c,
                }
            )
        for ign_e in ignored_entries_by_mid.get(mid, ()):
            ign_g = raw_g if ign_e.kind in ("goals", "all") else 0
            ign_c = raw_c if ign_e.kind in ("cards", "all") else 0
            if ign_g > 0 or ign_c > 0:
                ignored_anomalies.append(
                    {
                        **base_row,
                        "goals_no_min": ign_g,
                        "cards_no_min": ign_c,
                        "kind": ign_e.kind,
                        "reason": ign_e.reason or "Pos-partido",
                    }
                )

    shootouts_without_detail: list[dict[str, Any]] = []
    for mid, pm in sorted(
        played_match_by_id.items(),
        key=lambda kv: (
            str(kv[1].get("competicion_temporada") or ""),
            int(kv[0]) if kv[0].isdigit() else 0,
        ),
        reverse=True,
    ):
        pl_s = pm.get("penales_local")
        pv_s = pm.get("penales_visitante")
        if (pl_s is not None or pv_s is not None) and len(eff_penales.get(mid, [])) == 0:
            seas = str(pm.get("competicion_temporada") or "")
            gl_s = pm.get("goles_local")
            gv_s = pm.get("goles_visitante")
            sh_row = {
                "id_partido": mid,
                "season": seas,
                "season_slug": _season_slug(seas),
                "comp": str(pm.get("competicion_nombre") or ""),
                "fecha": str(pm.get("fecha") or ""),
                "local": str(pm.get("local") or ""),
                "visitante": str(pm.get("visitante") or ""),
                "goles_local": int(gl_s) if gl_s is not None and float(gl_s).is_integer() else gl_s,
                "goles_visitante": int(gv_s) if gv_s is not None and float(gv_s).is_integer() else gv_s,
                "penales_local": int(pl_s) if pl_s is not None else None,
                "penales_visitante": int(pv_s) if pv_s is not None else None,
            }
            if (mid, "shootout") in ignored_by_mid_kind or (mid, "all") in ignored_by_mid_kind:
                ign_k = "shootout" if (mid, "shootout") in ignored_by_mid_kind else "all"
                ignored_anomalies.append(
                    {
                        **sh_row,
                        "goals_no_min": 0,
                        "cards_no_min": 0,
                        "kind": ign_k,
                        "reason": ignored_by_mid_kind.get((mid, ign_k)) or "Sin datos en COMET",
                        "shootout_label": f"{sh_row['penales_local']}-{sh_row['penales_visitante']} p.",
                    }
                )
            else:
                shootouts_without_detail.append(sh_row)

    # Clubs missing logo files in Logos/
    logos_dir = root_dir / "Logos"
    logo_slugs_existing: set[str] = set()
    if logos_dir.is_dir():
        for lf in logos_dir.glob("*.webp"):
            if lf.name.lower() == "nologo.webp":
                continue
            l_sl = generar_id_seguro(lf.stem, mapa_lat) or lf.stem
            logo_slugs_existing.add(l_sl)

    club_seasons_map: dict[str, set[str]] = defaultdict(set)
    for p in pipe.partidos_df:
        seas = str(p.get("competicion_temporada") or "")
        for side_k in ("local", "visitante"):
            tm_raw = str_squish(p.get(side_k)) or ""
            if not tm_raw or tm_raw == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430":
                continue
            if seas:
                club_seasons_map[tm_raw].add(seas)

    clubs_without_logo: list[dict[str, Any]] = []
    for tm_mk in sorted(club_seasons_map.keys()):
        sl = generar_id_seguro(tm_mk, mapa_lat) or ""
        canon_mk = resolver_club_canonico(tm_mk, dicts.club_continuity) or tm_mk
        canon_sl = generar_id_seguro(canon_mk, mapa_lat) or ""
        if sl in logo_slugs_existing or canon_sl in logo_slugs_existing:
            continue
        seas_list = sorted(club_seasons_map[tm_mk], reverse=True)
        clubs_without_logo.append(
            {
                "mk": tm_mk,
                "slug": sl,
                "seasons_count": len(seas_list),
                "latest_season": seas_list[0] if seas_list else "",
            }
        )

    # Stadiums without explicit entity_corrections entry
    entity_corr_originals: set[str] = set()
    ent_corr_path = root_dir / "entity_corrections.txt"
    if ent_corr_path.is_file():
        for mk_ec, _sq_ec, _es_ec, _en_ec in EntityCorrectionsFile.read(ent_corr_path).entries:
            entity_corr_originals.add(str_squish(mk_ec) or "")

    stadium_counts: dict[str, int] = defaultdict(int)
    for e_row in pipe.estadios_df:
        st_mk = str_squish(e_row.get("estadio")) or ""
        if st_mk:
            stadium_counts[st_mk] += 1

    untranslated_stadiums: list[dict[str, Any]] = [
        {"mk": st_mk, "matches_count": cnt}
        for st_mk, cnt in sorted(stadium_counts.items(), key=lambda kv: (-kv[1], kv[0]))
        if st_mk not in entity_corr_originals
    ]

    data_health = {
        "summary": {
            "total_matches": len(played_match_by_id),
            "total_players": tot_players_bio,
            "players_with_dob": tot_with_dob,
            "players_with_place": tot_with_place,
            "players_with_pos": tot_with_pos,
            "prva_active_total": len(prva_cur_apps),
            "prva_active_with_dob": prva_with_dob,
            "prva_active_with_place": prva_with_place,
            "prva_active_with_pos": prva_with_pos,
            "missing_minute_goals": sum(a["goals_no_min"] for a in event_anomalies),
            "missing_minute_cards": sum(a["cards_no_min"] for a in event_anomalies),
            "anomaly_matches_count": len(event_anomalies),
            "ignored_anomalies_count": len(ignored_anomalies),
            "shootouts_without_detail_count": len(shootouts_without_detail),
            "missing_logos_count": len(clubs_without_logo),
            "untranslated_stadiums_count": len(untranslated_stadiums),
        },
        "event_anomalies": event_anomalies,
        "ignored_anomalies": ignored_anomalies,
        "shootouts_without_detail": shootouts_without_detail,
        "prva_incomplete_players": prva_incomplete_players,
        "clubs_without_logo": clubs_without_logo,
        "untranslated_stadiums": untranslated_stadiums[:80],
    }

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
        "active_players_bio": active_players_bio,
        "data_health": data_health,
        "referees": referees_catalog,
        "staff": staff_catalog,
        "stadiums": stadiums_catalog,
        "cities": cities_catalog,
        "next_manual_id": next_manual_id,
        "txt_state": _read_current_txt_state(root_dir),
        "override_match_ids": sorted(ov_matches_dict.keys()),
        "manual_match_ids": sorted(ov_manual_dict.keys()),
    }
    _json_write(data_dir / "meta.json", meta_payload)
    _json_write(data_dir / "dictionaries.json", _read_dictionaries_state(root_dir))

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
