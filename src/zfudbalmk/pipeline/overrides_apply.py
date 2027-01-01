"""Apply declarative overrides (Layers 3 and 4) over normalized match records."""
from __future__ import annotations

from typing import Any

from ..overrides import (
    CardItem,
    GoalItem,
    LineupItem,
    ManualMatch,
    MatchOverride,
    OverridesBundle,
    PenaltyShootoutItem,
    StaffItem,
    SubstitutionItem,
    parse_override_minute,
)


def _side_team(pi: dict[str, Any], side: str) -> str | None:
    return pi.get("local") if side == "L" else pi.get("visitante")


def _other_team(pi: dict[str, Any], side: str) -> str | None:
    return pi.get("visitante") if side == "L" else pi.get("local")


def _goal_item_to_dict(mid: str, pi: dict[str, Any], item: GoalItem) -> dict[str, Any]:
    eq_jug = item.equipo_jugadora or _side_team(pi, item.side)
    if item.equipo_acreditado is not None:
        eq_acc = item.equipo_acreditado
    elif item.tipo == "Autogol":
        eq_acc = _other_team(pi, item.side)
    else:
        eq_acc = _side_team(pi, item.side)
    return {
        "id_partido": mid,
        "jugadora": item.jugadora,
        "equipo_jugadora": eq_jug,
        "equipo_acreditado": eq_acc,
        "minuto": parse_override_minute(item.minuto),
        "dorsal": item.dorsal,
        "tipo": item.tipo,
    }


def _card_item_to_dict(mid: str, pi: dict[str, Any], item: CardItem) -> dict[str, Any]:
    return {
        "id_partido": mid,
        "jugadora": item.jugadora,
        "equipo": item.equipo or _side_team(pi, item.side),
        "dorsal": item.dorsal,
        "minuto": parse_override_minute(item.minuto, allow_after_match=True),
        "tipo": item.tipo,
        "motivo": None,
    }


def _lineup_item_to_dict(item: LineupItem) -> dict[str, Any]:
    return {
        "dorsal": item.dorsal,
        "nombre": item.nombre,
        "nombre_latin": None,
        "es_portera": bool(item.es_portera),
        "es_capitana": bool(item.es_capitana),
        "tipo": item.rol,
    }


def _sub_item_to_dict(item: SubstitutionItem) -> dict[str, Any]:
    entra_nm = item.entra_nombre or ""
    sale_nm = item.sale_nombre or ""
    entra_d = "" if item.entra_dorsal is None else str(item.entra_dorsal)
    sale_d = "" if item.sale_dorsal is None else str(item.sale_dorsal)
    texto = f"Entra {entra_nm} ({entra_d}) por {sale_nm} ({sale_d})".strip()
    return {
        "minuto": parse_override_minute(item.minuto),
        "texto": texto,
    }


def _staff_item_to_dict(item: StaffItem) -> dict[str, Any]:
    return {
        "rol": item.rol,
        "nombre": item.nombre,
    }


def _penalty_item_to_dict(mid: str, pi: dict[str, Any], item: PenaltyShootoutItem) -> dict[str, Any]:
    return {
        "id_partido": mid,
        "jugadora": item.jugadora,
        "equipo": item.equipo or _side_team(pi, item.side),
        "dorsal": item.dorsal,
        "minuto": None,
        "tipo": item.resultado,
        "resultado_penal": item.resultado,
    }


def _matches_event_key(
    ev: dict[str, Any],
    *,
    team_name: str | None,
    team_col: str,
    dorsal: int | None,
    minuto: int | None,
    jugadora: str | None,
    tipo: str | None = None,
) -> bool:
    if team_name is not None and ev.get(team_col) != team_name:
        return False
    if dorsal is not None and ev.get("dorsal") != dorsal:
        return False
    if minuto is not None and ev.get("minuto") != minuto:
        return False
    if jugadora is not None and ev.get("jugadora") != jugadora:
        return False
    return not (tipo is not None and ev.get("tipo") != tipo)


def _apply_match_override(rec: dict[str, Any], ov: MatchOverride) -> dict[str, Any]:
    mid = str(ov.id_partido)
    pi = rec["partido_info"]

    # 1. Match metadata fields
    if ov.match is not None:
        patch = ov.match.model_dump(exclude_none=True)
        for k, v in patch.items():
            pi[k] = v
            if k == "estadio":
                rec["estadio"] = v

    # 2. Score fields
    if ov.score is not None:
        score = ov.score.model_dump(exclude_none=True)
        for k, v in score.items():
            pi[k] = v
        if "goles_local" in score and "goles_visitante" in score:
            pi["es_programado"] = False

    # 3. Goals
    if ov.goals is not None:
        if ov.goals.mode == "replace":
            rec["goles"] = [_goal_item_to_dict(mid, pi, g) for g in (ov.goals.items or [])]
        else:
            goals = list(rec.get("goles") or [])
            for rk in ov.goals.remove:
                tname = _side_team(pi, rk.side)
                m_int = parse_override_minute(rk.minuto)
                goals = [
                    g
                    for g in goals
                    if not _matches_event_key(
                        g,
                        team_name=tname,
                        team_col="equipo_jugadora",
                        dorsal=rk.dorsal,
                        minuto=m_int,
                        jugadora=rk.jugadora,
                    )
                ]
            for uk in ov.goals.update:
                tname = _side_team(pi, uk.side)
                m_int = parse_override_minute(uk.minuto)
                for g in goals:
                    if _matches_event_key(
                        g,
                        team_name=tname,
                        team_col="equipo_jugadora",
                        dorsal=uk.dorsal,
                        minuto=m_int,
                        jugadora=uk.jugadora,
                    ):
                        if uk.new_jugadora is not None:
                            g["jugadora"] = uk.new_jugadora
                        if uk.new_minuto is not None:
                            g["minuto"] = parse_override_minute(uk.new_minuto)
                        if uk.new_dorsal is not None:
                            g["dorsal"] = uk.new_dorsal
                        if uk.new_tipo is not None:
                            g["tipo"] = uk.new_tipo
                            g["equipo_acreditado"] = (
                                _other_team(pi, uk.side)
                                if uk.new_tipo == "Autogol"
                                else _side_team(pi, uk.side)
                            )
            for item in ov.goals.add:
                goals.append(_goal_item_to_dict(mid, pi, item))
            rec["goles"] = goals

    # 4. Cards
    if ov.cards is not None:
        if ov.cards.mode == "replace":
            rec["tarjetas"] = [_card_item_to_dict(mid, pi, c) for c in (ov.cards.items or [])]
        else:
            cards = list(rec.get("tarjetas") or [])
            for rk in ov.cards.remove:
                tname = _side_team(pi, rk.side)
                m_int = parse_override_minute(rk.minuto, allow_after_match=True)
                cards = [
                    c
                    for c in cards
                    if not _matches_event_key(
                        c,
                        team_name=tname,
                        team_col="equipo",
                        dorsal=rk.dorsal,
                        minuto=m_int,
                        jugadora=rk.jugadora,
                        tipo=rk.tipo,
                    )
                ]
            for uk in ov.cards.update:
                tname = _side_team(pi, uk.side)
                m_int = parse_override_minute(uk.minuto, allow_after_match=True)
                for c in cards:
                    if _matches_event_key(
                        c,
                        team_name=tname,
                        team_col="equipo",
                        dorsal=uk.dorsal,
                        minuto=m_int,
                        jugadora=uk.jugadora,
                    ):
                        if uk.new_jugadora is not None:
                            c["jugadora"] = uk.new_jugadora
                        if uk.new_minuto is not None:
                            c["minuto"] = parse_override_minute(uk.new_minuto, allow_after_match=True)
                        if uk.new_dorsal is not None:
                            c["dorsal"] = uk.new_dorsal
                        if uk.new_tipo is not None:
                            c["tipo"] = uk.new_tipo
            for item in ov.cards.add:
                cards.append(_card_item_to_dict(mid, pi, item))
            rec["tarjetas"] = cards

    # 5. Lineups
    if ov.lineups is not None:
        if ov.lineups.mode == "replace":
            rec["alineacion_local"] = [
                _lineup_item_to_dict(x) for x in (ov.lineups.items or []) if x.side == "L"
            ]
            rec["alineacion_visitante"] = [
                _lineup_item_to_dict(x) for x in (ov.lineups.items or []) if x.side == "V"
            ]
        else:
            for side, key in (("L", "alineacion_local"), ("V", "alineacion_visitante")):
                lst = list(rec.get(key) or [])
                for rk in ov.lineups.remove:
                    if rk.side != side:
                        continue
                    lst = [
                        row
                        for row in lst
                        if not (
                            (rk.dorsal is None or row.get("dorsal") == rk.dorsal)
                            and (rk.nombre is None or row.get("nombre") == rk.nombre)
                        )
                    ]
                for uk in ov.lineups.update:
                    if uk.side != side:
                        continue
                    for row in lst:
                        if (uk.dorsal is None or row.get("dorsal") == uk.dorsal) and (
                            uk.nombre is None or row.get("nombre") == uk.nombre
                        ):
                            if uk.new_nombre is not None:
                                row["nombre"] = uk.new_nombre
                            if uk.new_dorsal is not None:
                                row["dorsal"] = uk.new_dorsal
                            if uk.rol is not None:
                                row["tipo"] = uk.rol
                            if uk.es_portera is not None:
                                row["es_portera"] = uk.es_portera
                            if uk.es_capitana is not None:
                                row["es_capitana"] = uk.es_capitana
                for item in ov.lineups.add:
                    if item.side == side:
                        lst.append(_lineup_item_to_dict(item))
                rec[key] = lst

    # 6. Substitutions
    if ov.substitutions is not None:
        if ov.substitutions.mode == "replace":
            rec["cambios_local"] = [
                _sub_item_to_dict(s) for s in (ov.substitutions.items or []) if s.side == "L"
            ]
            rec["cambios_visitante"] = [
                _sub_item_to_dict(s) for s in (ov.substitutions.items or []) if s.side == "V"
            ]
        else:
            for side, key in (("L", "cambios_local"), ("V", "cambios_visitante")):
                lst = list(rec.get(key) or [])
                for rk in ov.substitutions.remove:
                    if rk.side != side:
                        continue
                    m_int = parse_override_minute(rk.minuto)
                    lst = [
                        row
                        for row in lst
                        if not (
                            (m_int is None or row.get("minuto") == m_int)
                            and (rk.sale_dorsal is None or f"({rk.sale_dorsal})" in (row.get("texto") or ""))
                            and (rk.entra_dorsal is None or f"({rk.entra_dorsal})" in (row.get("texto") or ""))
                        )
                    ]
                for item in ov.substitutions.add:
                    if item.side == side:
                        lst.append(_sub_item_to_dict(item))
                rec[key] = lst

    # 7. Referees
    if ov.referees is not None:
        ref_data = ov.referees.model_dump(exclude_none=True)
        deleg = ref_data.pop("oficiales_delegacion", None)
        for k, v in ref_data.items():
            rec[k] = v
            pi[k] = v
        if deleg is not None:
            # Mark delegation items as already in visible First Last order
            rec["oficiales_delegacion"] = [
                {"rol": d["rol"], "nombre": d["nombre"], "_override_no_reorder": True}
                for d in deleg
            ]

    # 8. Staff
    if ov.staff is not None:
        if ov.staff.mode == "replace":
            rec["staff_local"] = [
                {**_staff_item_to_dict(s), "_override_no_reorder": True}
                for s in (ov.staff.items or [])
                if s.side == "L"
            ]
            rec["staff_visitante"] = [
                {**_staff_item_to_dict(s), "_override_no_reorder": True}
                for s in (ov.staff.items or [])
                if s.side == "V"
            ]
        else:
            for side, key in (("L", "staff_local"), ("V", "staff_visitante")):
                lst = list(rec.get(key) or [])
                for rk in ov.staff.remove:
                    if rk.side != side:
                        continue
                    lst = [
                        row
                        for row in lst
                        if not (
                            (rk.rol is None or row.get("rol") == rk.rol)
                            and (rk.nombre is None or row.get("nombre") == rk.nombre)
                        )
                    ]
                for item in ov.staff.add:
                    if item.side == side:
                        lst.append({**_staff_item_to_dict(item), "_override_no_reorder": True})
                rec[key] = lst

    # 9. Penalty shootout kickers
    if ov.penalties is not None:
        rec["penales"] = [_penalty_item_to_dict(mid, pi, p_item) for p_item in (ov.penalties.items or [])]

    return rec


def _manual_match_to_record(mm: ManualMatch) -> dict[str, Any]:
    mid = str(mm.id_partido)
    pi: dict[str, Any] = {
        "id_partido": mid,
        "competicion_nombre": mm.competicion_nombre,
        "competicion_temporada": mm.competicion_temporada,
        "jornada": mm.jornada,
        "fecha": mm.fecha,
        "hora": mm.hora,
        "local": mm.local,
        "visitante": mm.visitante,
        "goles_local": float(mm.goles_local) if mm.goles_local is not None else None,
        "goles_visitante": float(mm.goles_visitante) if mm.goles_visitante is not None else None,
        "penales_local": mm.penales_local,
        "penales_visitante": mm.penales_visitante,
        "es_resultado_oficial": False,
        "es_cancelado": mm.es_cancelado,
        "es_programado": mm.es_programado,
        "estadio": mm.estadio,
        "arbitro_principal_nombre": None,
        "arbitro_asist_1_nombre": None,
        "arbitro_asist_2_nombre": None,
        "arbitro_asist_4_nombre": None,
        "delegado_nombre": None,
        "kontrolor": None,
        "var_1_nombre": None,
        "var_2_nombre": None,
        "var_3_nombre": None,
    }
    rec: dict[str, Any] = {
        "id_partido": mid,
        "record_shape": "standard",
        "partido_info": pi,
        "estadio": mm.estadio,
        "goles": [_goal_item_to_dict(mid, pi, g) for g in mm.goals],
        "tarjetas": [_card_item_to_dict(mid, pi, c) for c in mm.cards],
        "penales": [_penalty_item_to_dict(mid, pi, p_item) for p_item in mm.penalties],
        "alineacion_local": [_lineup_item_to_dict(x) for x in mm.lineups if x.side == "L"],
        "alineacion_visitante": [_lineup_item_to_dict(x) for x in mm.lineups if x.side == "V"],
        "cambios_local": [_sub_item_to_dict(s) for s in mm.substitutions if s.side == "L"],
        "cambios_visitante": [_sub_item_to_dict(s) for s in mm.substitutions if s.side == "V"],
        "oficiales_delegacion": None,
        "staff_local": [
            {**_staff_item_to_dict(s), "_override_no_reorder": True} for s in mm.staff if s.side == "L"
        ],
        "staff_visitante": [
            {**_staff_item_to_dict(s), "_override_no_reorder": True} for s in mm.staff if s.side == "V"
        ],
        "entrenador_local": None,
        "entrenador_visitante": None,
    }
    if mm.referees is not None:
        ref_data = mm.referees.model_dump(exclude_none=True)
        deleg = ref_data.pop("oficiales_delegacion", None)
        for k, v in ref_data.items():
            rec[k] = v
            pi[k] = v
        if deleg is not None:
            rec["oficiales_delegacion"] = [
                {"rol": d["rol"], "nombre": d["nombre"], "_override_no_reorder": True}
                for d in deleg
            ]
    return rec


def apply_overrides_to_matches(
    matches: list[dict[str, Any]],
    bundle: OverridesBundle,
) -> list[dict[str, Any]]:
    """Apply Layer 3 (match patches) and Layer 4 (manual matches) after normalization."""
    if not bundle.match_overrides and not bundle.manual_matches:
        return matches

    result: list[dict[str, Any]] = []
    for rec in matches:
        pi = rec.get("partido_info")
        mid = str(pi.get("id_partido")) if (pi and pi.get("id_partido") is not None) else None
        if mid is not None and mid in bundle.match_overrides:
            rec = _apply_match_override(rec, bundle.match_overrides[mid])
        result.append(rec)

    for mid in sorted(bundle.manual_matches.keys(), key=lambda x: int(x)):
        result.append(_manual_match_to_record(bundle.manual_matches[mid]))

    return result
