"""Step 10.0 raw match loading, Latin->Cyrillic conversion, conversions.txt, reordering, and continuity."""
from __future__ import annotations

import re
from typing import Any

from ..dictionaries import (
    MAKEDONIJA_MK,
    Dictionaries,
    ajustar_temporada_baraz,
    aplicar_club_continuity_valor,
    build_country_resolver_maps,
    is_foreign_country_tagged,
    is_macedonia_team,
    resolve_country_iso_mk,
)
from ..scraper.translit import latin_to_cyrillic_scrape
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

_RE_WS_CLEAN = re.compile(r"\s+")
_RE_TRAILING_DOB = re.compile(r"\s+\d{2}\.\d{2}\.\d{4}\s*$")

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
    country_name_to_iso, country_iso_to_mk = build_country_resolver_maps(
        dicts.mapeo_completo, dicts.mapa_traducciones_paises
    )
    int_matches_by_id = dicts.int_matches

    def _is_nt_record(pi_dict: dict[str, Any] | None) -> bool:
        if not pi_dict:
            return False
        mid_s = str(pi_dict.get("id_partido") or "")
        if mid_s in int_matches_by_id:
            return True
        if pi_dict.get("es_partido_seleccion") is True:
            return True
        if str(pi_dict.get("competicion_nombre") or "").strip() == "\u0420\u0435\u043f\u0440\u0435\u0437\u0435\u043d\u0442\u0430\u0446\u0438\u0458\u0430":
            return True
        return is_macedonia_team(pi_dict.get("local"), country_name_to_iso, country_iso_to_mk) or is_macedonia_team(
            pi_dict.get("visitante"), country_name_to_iso, country_iso_to_mk
        )

    def _resolve_nt_team(val: Any) -> Any:
        if not isinstance(val, str) or not val.strip():
            return val
        _, mk_nm = resolve_country_iso_mk(val, country_name_to_iso, country_iso_to_mk)
        return mk_nm if mk_nm is not None else val

    nt_conv_via_cyr: dict[str, str] = {}
    for raw_k, raw_v in conv.items():
        if is_latin(raw_k):
            for fn in (latin_to_cyrillic_scrape, latin_to_cyrillic_pipeline):
                k_cyr = normalize_for_join(fn(raw_k))
                if k_cyr and k_cyr not in conv and k_cyr not in nt_conv_via_cyr:
                    nt_conv_via_cyr[k_cyr] = raw_v

    def _normalize_nt_mk_player(val: Any, lat_val: Any = None, match_fix: dict[str, str] | None = None) -> Any:
        if isinstance(lat_val, str) and lat_val.strip():
            clean_lat = _RE_WS_CLEAN.sub(" ", _RE_TRAILING_DOB.sub("", lat_val)).strip()
            conv_lat = _apply_conv_val(clean_lat, conv)
            if conv_lat != clean_lat:
                return conv_lat
        if not isinstance(val, str):
            return val
        cleaned = _RE_WS_CLEAN.sub(" ", _RE_TRAILING_DOB.sub("", val)).strip()
        if not cleaned:
            return val
        conv_direct = _apply_conv_val(cleaned, conv)
        if conv_direct != cleaned:
            return conv_direct
        if match_fix:
            k_m = normalize_for_join(cleaned)
            if k_m and k_m in match_fix:
                return match_fix[k_m]
        if nt_conv_via_cyr:
            k_c = normalize_for_join(cleaned)
            if k_c and k_c in nt_conv_via_cyr:
                return nt_conv_via_cyr[k_c]
        return _lat_to_cyr_if_latin(cleaned)

    def _normalize_nt_stadium(val: Any) -> Any:
        est_raw = _clean_estadio_val(val)
        if not isinstance(est_raw, str):
            return est_raw
        est_conv = _apply_conv_val(est_raw, conv)
        if est_conv != est_raw:
            return est_conv
        if is_latin(est_raw):
            cyr_try = latin_to_cyrillic_pipeline(est_raw)
            cyr_conv = _apply_conv_val(cyr_try, conv)
            if cyr_conv != cyr_try:
                return cyr_conv
        return est_raw

    # Step 10.0.2: Standardize Latin -> Cyrillic on selected fields
    matches: list[dict[str, Any]] = []
    for raw in raw_matches:
        if raw is None:
            continue
        res = dict(raw)
        pi_raw = res.get("partido_info")
        if pi_raw is not None:
            pi = dict(pi_raw)
            is_nt = _is_nt_record(pi)
            res["_is_nt"] = is_nt
            if is_nt:
                pi["local"] = _resolve_nt_team(pi.get("local"))
                pi["visitante"] = _resolve_nt_team(pi.get("visitante"))
                if pi.get("estadio") is not None:
                    pi["estadio"] = _normalize_nt_stadium(pi.get("estadio"))
                res["partido_info"] = pi

                for f in _LATIN_TOP_FIELDS:
                    if f in res and res[f] is not None:
                        v = res[f]
                        if f == "estadio":
                            res[f] = _normalize_nt_stadium(v)
                        elif not is_foreign_country_tagged(str(v)):
                            res[f] = _lat_to_cyr_if_latin(v)
                if "estadio" in res:
                    res["estadio"] = _clean_estadio_val(res["estadio"])

                match_mk_fix: dict[str, str] = {}
                for lkey, team_col in (("alineacion_local", "local"), ("alineacion_visitante", "visitante")):
                    lst = res.get(lkey)
                    is_mk_side = pi.get(team_col) == MAKEDONIJA_MK
                    if lst:
                        new_lst = []
                        for r in lst:
                            nr = dict(r)
                            if is_mk_side:
                                if "nombre" in nr and isinstance(nr["nombre"], str):
                                    orig_clean = _RE_WS_CLEAN.sub(" ", _RE_TRAILING_DOB.sub("", nr["nombre"])).strip()
                                    fixed_nm = _normalize_nt_mk_player(nr["nombre"], nr.get("nombre_latin"))
                                    if isinstance(fixed_nm, str) and fixed_nm != orig_clean:
                                        k_orig = normalize_for_join(orig_clean)
                                        if k_orig:
                                            match_mk_fix[k_orig] = fixed_nm
                                    nr["nombre"] = fixed_nm
                            else:
                                # Preserve foreign opponent player's original Latin/Unicode spelling (strip Comet DOBs)
                                orig_lat = nr.get("nombre_latin") or nr.get("nombre")
                                if orig_lat and str(orig_lat).strip():
                                    nr["nombre"] = _RE_WS_CLEAN.sub(" ", _RE_TRAILING_DOB.sub("", str(orig_lat))).strip()
                            new_lst.append(nr)
                        res[lkey] = new_lst
                    else:
                        res[lkey] = []

                goles = res.get("goles")
                if goles:
                    new_g = []
                    for g in goles:
                        ng = dict(g)
                        for col in ("equipo_jugadora", "equipo_acreditado"):
                            if col in ng:
                                ng[col] = _resolve_nt_team(ng[col])
                        if ng.get("equipo_jugadora") == MAKEDONIJA_MK and "jugadora" in ng:
                            ng["jugadora"] = _normalize_nt_mk_player(ng["jugadora"], match_fix=match_mk_fix)
                        new_g.append(ng)
                    res["goles"] = new_g
                else:
                    res["goles"] = []

                tarjetas = res.get("tarjetas")
                if tarjetas:
                    new_t = []
                    for t in tarjetas:
                        nt = dict(t)
                        if "equipo" in nt:
                            nt["equipo"] = _resolve_nt_team(nt["equipo"])
                        if nt.get("equipo") == MAKEDONIJA_MK and "jugadora" in nt:
                            nt["jugadora"] = _normalize_nt_mk_player(nt["jugadora"], match_fix=match_mk_fix)
                        new_t.append(nt)
                    res["tarjetas"] = new_t
                else:
                    res["tarjetas"] = []

                penales = res.get("penales")
                if penales:
                    new_p = []
                    for p_row in penales:
                        np_row = dict(p_row)
                        if "equipo" in np_row:
                            np_row["equipo"] = _resolve_nt_team(np_row["equipo"])
                        if np_row.get("equipo") == MAKEDONIJA_MK and "jugadora" in np_row:
                            np_row["jugadora"] = _normalize_nt_mk_player(np_row["jugadora"], match_fix=match_mk_fix)
                        new_p.append(np_row)
                    res["penales"] = new_p
                else:
                    res["penales"] = []
            else:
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
        is_nt = bool(res.get("_is_nt"))
        if conv:
            if pi is not None:
                cols_pi = ("estadio",) if is_nt else ("local", "visitante", "competicion_nombre")
                for col in cols_pi:
                    if col in pi:
                        pi[col] = _apply_conv_val(pi[col], conv)
            for lkey, team_col in (("alineacion_local", "local"), ("alineacion_visitante", "visitante")):
                if is_nt and pi is not None and pi.get(team_col) != MAKEDONIJA_MK:
                    continue
                for r in res.get(lkey) or ():
                    if "nombre" in r:
                        r["nombre"] = _apply_conv_val(r["nombre"], conv)
            for g in res.get("goles") or ():
                if is_nt:
                    if g.get("equipo_jugadora") == MAKEDONIJA_MK and "jugadora" in g:
                        g["jugadora"] = _apply_conv_val(g["jugadora"], conv)
                else:
                    for col in ("jugadora", "equipo_jugadora", "equipo_acreditado"):
                        if col in g:
                            g[col] = _apply_conv_val(g[col], conv)
            for t in res.get("tarjetas") or ():
                if is_nt:
                    if t.get("equipo") == MAKEDONIJA_MK and "jugadora" in t:
                        t["jugadora"] = _apply_conv_val(t["jugadora"], conv)
                else:
                    for col in ("jugadora", "equipo"):
                        if col in t:
                            t[col] = _apply_conv_val(t[col], conv)
            for p_row in res.get("penales") or ():
                if is_nt:
                    if p_row.get("equipo") == MAKEDONIJA_MK and "jugadora" in p_row:
                        p_row["jugadora"] = _apply_conv_val(p_row["jugadora"], conv)
                else:
                    for col in ("jugadora", "equipo"):
                        if col in p_row:
                            p_row[col] = _apply_conv_val(p_row[col], conv)
            if "estadio" in res:
                res["estadio"] = _apply_conv_val(res["estadio"], conv)
            for rf in _TOP_REF_FIELDS:
                if rf in res and not (is_nt and is_foreign_country_tagged(str(res[rf] or ""))):
                    res[rf] = _apply_conv_val(res[rf], conv)

        # Reorder names (skip foreign opponents & foreign refs on NT matches!)
        for lkey, team_col in (("alineacion_local", "local"), ("alineacion_visitante", "visitante")):
            if is_nt and pi is not None and pi.get(team_col) != MAKEDONIJA_MK:
                continue
            for r in res.get(lkey) or ():
                if "nombre" in r:
                    r["nombre"] = reordenar_nombre_idempotente(r["nombre"])
        for ev_key in ("goles", "tarjetas", "penales"):
            t_col = "equipo_jugadora" if ev_key == "goles" else "equipo"
            for ev in res.get(ev_key) or ():
                if is_nt and ev.get(t_col) != MAKEDONIJA_MK:
                    continue
                if "jugadora" in ev:
                    ev["jugadora"] = reordenar_nombre_idempotente(ev["jugadora"])
        for rf in _TOP_REF_FIELDS:
            if rf in res and isinstance(res[rf], str):
                if is_nt and is_foreign_country_tagged(res[rf]):
                    continue
                res[rf] = reordenar_nombre_idempotente(res[rf])

        # Step 10.0.4.1: Club continuity rules (domestic only)
        if continuity and pi is not None and not is_nt:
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
