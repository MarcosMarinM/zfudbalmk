"""Step 10.0 raw match loading, Latin->Cyrillic conversion, conversions.txt, reordering, and continuity."""
from __future__ import annotations

from typing import Any

from ..dictionaries import (
    Dictionaries,
    ajustar_temporada_baraz,
    aplicar_club_continuity_valor,
)
from ..text.names import normalize_for_join, reordenar_nombre_idempotente
from ..text.translit import is_latin, latin_to_cyrillic_pipeline

_TOP_REF_FIELDS: tuple[str, ...] = (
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

_LATIN_TOP_FIELDS: tuple[str, ...] = (
    "estadio",
    "kontrolor",
    "delegado_nombre",
    "var_1_nombre",
    "var_2_nombre",
    "var_3_nombre",
    "arbitro_asist_4_nombre",
)


def _lat_to_cyr_if_latin(val: Any) -> Any:
    if isinstance(val, str) and is_latin(val):
        return latin_to_cyrillic_pipeline(val)
    return val


def _clean_estadio_val(val: Any) -> Any:
    if not isinstance(val, str):
        return val
    s = val.strip()
    if not s or not any(ch.isalnum() for ch in s):
        return None
    return val


def _apply_conv_val(val: Any, conv_map: dict[str, str]) -> Any:
    if not isinstance(val, str) or not conv_map:
        return val
    k = normalize_for_join(val)
    if k is None:
        return val
    return conv_map.get(k, val)


def _apply_id_unification(
    matches: list[dict[str, Any]],
    dicts: Dictionaries,
) -> None:
    """Port of Step 10.0.3 (active only when id_unification.txt or desambiguacion.txt exists)."""
    if not dicts.mapa_unificacion_id:
        return
    unif: dict[str, tuple[str | None, str | None]] = {}
    for row in dicts.mapa_unificacion_id:
        inc = row.get("nombre_incorrecto")
        can = reordenar_nombre_idempotente(row.get("nombre_canonico"))
        cid = row.get("id_canonico")
        if inc and inc not in unif:
            unif[inc] = (can, cid)
    for row in dicts.desambiguacion_homonimos:
        low = {k.lower(): v for k, v in row.items()}
        inc = (
            low.get("nombre_incorrecto")
            or low.get("incorrect_name")
            or low.get("name")
            or low.get("original_name")
            or ""
        ).strip()
        can_raw = (
            low.get("nombre_canonico")
            or low.get("correct_name")
            or low.get("canonical_name")
            or ""
        ).strip()
        cid = low.get("id_canonico") or low.get("id") or low.get("canonical_id")
        if inc and can_raw and inc not in unif:
            unif[inc] = (reordenar_nombre_idempotente(can_raw), cid)
    if not unif:
        return

    for res in matches:
        for key, nm_col in (
            ("alineacion_local", "nombre"),
            ("alineacion_visitante", "nombre"),
            ("goles", "jugadora"),
            ("tarjetas", "jugadora"),
            ("penales", "jugadora"),
        ):
            rows = res.get(key)
            if not rows:
                continue
            for r in rows:
                if "id_jugadora" in r and "id" not in r:
                    r["id"] = r.pop("id_jugadora")
                if nm_col in r and "id" in r and r[nm_col] in unif:
                    can, cid = unif[r[nm_col]]
                    if can is not None:
                        r[nm_col] = can
                    if cid is not None:
                        r["id"] = cid


def normalize_raw_matches(
    raw_matches: list[dict[str, Any]],
    dicts: Dictionaries,
) -> list[dict[str, Any]]:
    """Normalize raw match records, player names, clubs, and stadiums."""
    conv = dicts.mapa_conversiones
    continuity = dicts.club_continuity

    # Step 10.0.2: Standardize Latin -> Cyrillic on selected fields
    matches: list[dict[str, Any]] = []
    for raw in raw_matches:
        if raw is None:
            continue
        res = dict(raw)
        pi_raw = res.get("partido_info")
        if pi_raw is not None:
            pi = dict(pi_raw)
            pi["local"] = _lat_to_cyr_if_latin(pi.get("local"))
            pi["visitante"] = _lat_to_cyr_if_latin(pi.get("visitante"))
            if pi.get("estadio") is not None:
                pi["estadio"] = _clean_estadio_val(_lat_to_cyr_if_latin(pi.get("estadio")))
            res["partido_info"] = pi

            for f in _LATIN_TOP_FIELDS:
                if f in res and res[f] is not None:
                    res[f] = _lat_to_cyr_if_latin(res[f])
            if "estadio" in res:
                res["estadio"] = _clean_estadio_val(res["estadio"])

            for lkey in ("alineacion_local", "alineacion_visitante"):
                lst = res.get(lkey)
                if lst:
                    new_lst = []
                    for r in lst:
                        nr = dict(r)
                        if "nombre" in nr:
                            nr["nombre"] = _lat_to_cyr_if_latin(nr["nombre"])
                        new_lst.append(nr)
                    res[lkey] = new_lst
                else:
                    res[lkey] = []

            goles = res.get("goles")
            if goles:
                new_g = []
                for g in goles:
                    ng = dict(g)
                    for col in ("jugadora", "equipo_jugadora", "equipo_acreditado"):
                        if col in ng:
                            ng[col] = _lat_to_cyr_if_latin(ng[col])
                    new_g.append(ng)
                res["goles"] = new_g
            else:
                res["goles"] = []

            tarjetas = res.get("tarjetas")
            if tarjetas:
                new_t = []
                for t in tarjetas:
                    nt = dict(t)
                    for col in ("jugadora", "equipo"):
                        if col in nt:
                            nt[col] = _lat_to_cyr_if_latin(nt[col])
                    new_t.append(nt)
                res["tarjetas"] = new_t
            else:
                res["tarjetas"] = []

            penales = res.get("penales")
            if penales:
                new_p = []
                for p_row in penales:
                    np_row = dict(p_row)
                    for col in ("jugadora", "equipo"):
                        if col in np_row:
                            np_row[col] = _lat_to_cyr_if_latin(np_row[col])
                    new_p.append(np_row)
                res["penales"] = new_p
            else:
                res["penales"] = []

            # Copy mutable child lists so downstream overrides never mutate caller data
            for other_list in (
                "cambios_local",
                "cambios_visitante",
                "staff_local",
                "staff_visitante",
            ):
                if res.get(other_list) is not None:
                    res[other_list] = [dict(x) for x in res[other_list]]
            if res.get("oficiales_delegacion") is not None:
                res["oficiales_delegacion"] = [dict(x) for x in res["oficiales_delegacion"]]

        matches.append(res)

    # Step 10.0.3: Optional ID unification
    _apply_id_unification(matches, dicts)

    # Step 10.0.4: Apply conversions.txt + reordenar_nombre_simple
    for res in matches:
        pi = res.get("partido_info")
        if conv:
            if pi is not None:
                for col in ("local", "visitante", "competicion_nombre"):
                    if col in pi:
                        pi[col] = _apply_conv_val(pi[col], conv)
            for lkey in ("alineacion_local", "alineacion_visitante"):
                for r in res.get(lkey) or ():
                    if "nombre" in r:
                        r["nombre"] = _apply_conv_val(r["nombre"], conv)
            for g in res.get("goles") or ():
                for col in ("jugadora", "equipo_jugadora", "equipo_acreditado"):
                    if col in g:
                        g[col] = _apply_conv_val(g[col], conv)
            for t in res.get("tarjetas") or ():
                for col in ("jugadora", "equipo"):
                    if col in t:
                        t[col] = _apply_conv_val(t[col], conv)
            for p_row in res.get("penales") or ():
                for col in ("jugadora", "equipo"):
                    if col in p_row:
                        p_row[col] = _apply_conv_val(p_row[col], conv)
            if "estadio" in res:
                res["estadio"] = _apply_conv_val(res["estadio"], conv)
            for rf in _TOP_REF_FIELDS:
                if rf in res:
                    res[rf] = _apply_conv_val(res[rf], conv)

        # Reorder names (unconditionally moves last word to front, matching R's Step 2)
        for lkey in ("alineacion_local", "alineacion_visitante"):
            for r in res.get(lkey) or ():
                if "nombre" in r:
                    r["nombre"] = reordenar_nombre_idempotente(r["nombre"])
        for ev_key in ("goles", "tarjetas", "penales"):
            for ev in res.get(ev_key) or ():
                if "jugadora" in ev:
                    ev["jugadora"] = reordenar_nombre_idempotente(ev["jugadora"])
        for rf in _TOP_REF_FIELDS:
            if rf in res and isinstance(res[rf], str):
                res[rf] = reordenar_nombre_idempotente(res[rf])

        # Step 10.0.4.1: Club continuity rules (with Baraz-adjusted season)
        if continuity and pi is not None:
            temp_eff = ajustar_temporada_baraz(
                pi.get("competicion_nombre"),
                pi.get("competicion_temporada"),
            )
            pi["local"] = aplicar_club_continuity_valor(pi.get("local"), temp_eff, continuity)
            pi["visitante"] = aplicar_club_continuity_valor(pi.get("visitante"), temp_eff, continuity)
            for g in res.get("goles") or ():
                if "equipo_jugadora" in g:
                    g["equipo_jugadora"] = aplicar_club_continuity_valor(g["equipo_jugadora"], temp_eff, continuity)
                if "equipo_acreditado" in g:
                    g["equipo_acreditado"] = aplicar_club_continuity_valor(g["equipo_acreditado"], temp_eff, continuity)
            for t in res.get("tarjetas") or ():
                if "equipo" in t:
                    t["equipo"] = aplicar_club_continuity_valor(t["equipo"], temp_eff, continuity)
            for p_row in res.get("penales") or ():
                if "equipo" in p_row:
                    p_row["equipo"] = aplicar_club_continuity_valor(p_row["equipo"], temp_eff, continuity)

        # Step 10.0.5: Simplify referee names if stored as dict/list
        for rf in ("arbitro_principal_nombre", "arbitro_asist_1_nombre", "arbitro_asist_2_nombre"):
            if isinstance(res.get(rf), dict):
                res[rf] = res[rf].get("nombre")

    return matches
