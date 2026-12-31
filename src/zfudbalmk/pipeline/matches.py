"""Build master `partidos_df` with overrides, official/penalty results, cancellations, and DOB bounds."""
from __future__ import annotations

import re
from datetime import date
from typing import Any

from ..dictionaries import (
    REPREZENTACIJA_MK,
    Dictionaries,
    ajustar_temporada_baraz,
    aplicar_club_continuity_rows,
    format_nt_tournament_names,
    is_macedonia_team,
    normalizar_categoria_competicion,
    nt_category_dob_bounds,
    nt_match_duration,
    resolver_club_canonico,
)
from ..text.names import str_squish

_RE_CLUB_PREFIX = re.compile(
    r"^\s*(?:fk|\u0444\u043a|\u0436\u0444\u043a|zfk|shfk|\u0448\u0444\u043a)\s+",
    re.IGNORECASE,
)
_RE_TRAILING_SEASON_CAT = re.compile(r"(?:\d{4}-\d{4}|\d{2}/\d{2})\s*$")
_RE_STRIP_SEASON_1 = re.compile(r"\s+\d{4}-\d{4}\s*$")
_RE_STRIP_SEASON_2 = re.compile(r"\s+\d{4}/\d{4}\s*$")
_RE_STRIP_SEASON_3 = re.compile(r"\s+\d{4}/\d{2}\s*$")
_RE_STRIP_SEASON_4 = re.compile(r"\s+\d{2}/\d{2}\s*$")
_RE_SEASON_4 = re.compile(r"^\d{4}/\d{4}$")
_RE_SEASON_2 = re.compile(r"^\d{2}/\d{2}$")

_RE_DIV_PRVA = re.compile(r"\u043f\u0440\u0432\u0430\s+\u043c\u0444\u043b|prva\s+mfl")
_RE_DIV_VTORA = re.compile(r"\u0432\u0442\u043e\u0440\u0430\s+\u043c\u0444\u043b|vtora\s+mfl")
_RE_DIV_TRETA = re.compile(r"\u0442\u0440\u0435\u0442\u0430\s+\u043c\u0444\u043b|treta\s+mfl")

_DEFAULT_MAX_AGE_BY_CAT: dict[str, float] = {
    "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438": 16.0,
    "\u041a\u0430\u0434\u0435\u0442\u0438": 14.0,
    "\u041f\u0438\u043e\u043d\u0435\u0440\u0438": 17.0,
    "\u041c\u043b\u0430\u0434\u0438 \u041f\u0438\u043e\u043d\u0435\u0440\u0438": 16.0,
    "\u041f\u0435\u0442\u043b\u0438\u045a\u0430": 15.0,
    "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430": 14.0,
    "\u0414\u0435\u0442\u0441\u043a\u0430 \u043b\u0438\u0433\u0430": 13.0,
}

_PARTIDOS_BASE_COLS: tuple[str, ...] = (
    "id_partido",
    "competicion_nombre",
    "competicion_temporada",
    "jornada",
    "fecha",
    "hora",
    "local",
    "visitante",
    "penales_local",
    "penales_visitante",
    "es_resultado_oficial",
    "estadio",
    "arbitro_principal_nombre",
    "arbitro_asist_1_nombre",
    "arbitro_asist_2_nombre",
    "arbitro_asist_4_nombre",
    "delegado_nombre",
    "kontrolor",
    "var_1_nombre",
    "var_2_nombre",
    "var_3_nombre",
    "es_cancelado",
    "es_programado",
    "goles_local",
    "goles_visitante",
)


def _norm_club_cancel(name: str | None, dicts: Dictionaries) -> str:
    canon = resolver_club_canonico(name, dicts.club_continuity) or ""
    return _RE_CLUB_PREFIX.sub("", canon).strip().lower()


def _parse_int_or_none(val: Any) -> int | None:
    if val is None:
        return None
    try:
        return int(str(val).strip())
    except ValueError:
        return None


def _r_seq(a: int, b: int) -> list[int]:
    """Match R's seq(a, b) including descending sequence when a > b."""
    if a <= b:
        return list(range(a, b + 1))
    return list(range(a, b - 1, -1))


def _norm_comp_lookup(name: str | None) -> str | None:
    if name is None:
        return None
    s = (str_squish(str(name)) or "").lower()
    return s if s else None


def _strip_season_suffix_comp(name: str | None) -> str | None:
    if name is None:
        return None
    s = _RE_STRIP_SEASON_1.sub("", name)
    s = _RE_STRIP_SEASON_2.sub("", s)
    s = _RE_STRIP_SEASON_3.sub("", s)
    s = _RE_STRIP_SEASON_4.sub("", s)
    return str_squish(s)


def _build_comp_raw_for_category(comp_nombre: str | None, comp_temp: str | None) -> str | None:
    nom = str_squish(str(comp_nombre)) if comp_nombre is not None else ""
    if not nom:
        return None
    temp = str_squish(str(comp_temp)) if comp_temp is not None else ""
    if not temp:
        return nom
    m = _RE_TRAILING_SEASON_CAT.search(nom)
    if m and m.group(0) == temp:
        return nom
    return f"{nom} {temp}"


def _season_start_from_temporada(val: str | None) -> int | None:
    if val is None:
        return None
    s = str_squish(str(val)) or ""
    if _RE_SEASON_4.match(s):
        return int(s[:4])
    if _RE_SEASON_2.match(s):
        return 2000 + int(s[:2])
    return None


def _shift_date_years(d: date | None, n: int | None) -> date | None:
    if d is None or n is None or n == 0:
        return d
    y = d.year + n
    try:
        return date(y, d.month, d.day)
    except ValueError:
        # Feb 29 -> Feb 28 in non-leap year
        day = 28 if d.month == 2 else d.day
        return date(y, d.month, day)


def _calcular_division(comp_name: str | None) -> str | None:
    if comp_name is None:
        return None
    s = str(comp_name).strip().lower()
    if _RE_DIV_PRVA.search(s):
        return "\u041f\u0440\u0432\u0430 \u041c\u0424\u041b"
    if _RE_DIV_VTORA.search(s):
        return "\u0412\u0442\u043e\u0440\u0430 \u041c\u0424\u041b"
    if _RE_DIV_TRETA.search(s):
        return "\u0422\u0440\u0435\u0442\u0430 \u041c\u0424\u041b"
    return None


def build_partidos_df(
    matches: list[dict[str, Any]],
    dicts: Dictionaries,
) -> list[dict[str, Any]]:
    """Build master `partidos_df` from normalized raw matches and dictionaries."""
    official_by_id = {e.id_partido: e for e in dicts.official_results}
    penalty_by_id = {e.id_partido: e for e in dicts.penalty_results}
    cancelled_ids_set = set(dicts.cancelled_matches_ids)

    partidos: list[dict[str, Any]] = []
    for res in matches:
        pi = res.get("partido_info")
        if pi is None:
            continue
        row: dict[str, Any] = {col: pi.get(col) for col in _PARTIDOS_BASE_COLS}
        row["id_partido"] = str(row["id_partido"]) if row["id_partido"] is not None else None
        row["es_resultado_oficial"] = bool(row["es_resultado_oficial"]) if row["es_resultado_oficial"] is not None else False
        row["es_programado"] = bool(row["es_programado"]) if row["es_programado"] is not None else False
        # Preserve raw tri-state es_cancelado (True / False / None) for coalesce below!
        raw_canc = row.get("es_cancelado")
        row["es_cancelado"] = bool(raw_canc) if raw_canc is not None else None

        # Layer 5: official_results.txt
        mid = row["id_partido"]
        if mid is not None and mid in official_by_id:
            oe = official_by_id[mid]
            row["es_resultado_oficial"] = True
            row["goles_local"] = float(oe.goles_local)
            row["goles_visitante"] = float(oe.goles_visitante)
        else:
            row["goles_local"] = float(row["goles_local"]) if row["goles_local"] is not None else None
            row["goles_visitante"] = float(row["goles_visitante"]) if row["goles_visitante"] is not None else None

        if row["es_resultado_oficial"]:
            row["es_programado"] = False

        # Layer 6: penalty_results.txt (does NOT set es_resultado_oficial)
        pl = row.get("penales_local")
        pv = row.get("penales_visitante")
        row["penales_local"] = int(pl) if pl is not None else None
        row["penales_visitante"] = int(pv) if pv is not None else None
        if mid is not None and mid in penalty_by_id:
            pe = penalty_by_id[mid]
            if pe.goles_local is not None:
                row["goles_local"] = float(pe.goles_local)
            if pe.goles_visitante is not None:
                row["goles_visitante"] = float(pe.goles_visitante)
            row["penales_local"] = int(pe.penales_local)
            row["penales_visitante"] = int(pe.penales_visitante)
            row["es_programado"] = False

        # temporada_display + Baraz adjustment
        temp_orig = row.get("competicion_temporada")
        row["temporada_display"] = temp_orig
        row["competicion_temporada"] = ajustar_temporada_baraz(row.get("competicion_nombre"), temp_orig)
        partidos.append(row)

    # Layer 7: cancelled_matches.txt (tri-state coalesce + withdrawal rules)
    rules = dicts.cancelled_matches_rules
    rules_prepared = [
        (_norm_club_cancel(r.club, dicts), r.competicion.strip().lower(), r.jornada_inicio, r)
        for r in rules
    ]

    for row in partidos:
        pj = _parse_int_or_none(row.get("jornada"))
        es_ret = False
        if pj is not None and rules_prepared:
            comp_norm = f"{row.get('competicion_nombre') or ''} {row.get('temporada_display') or ''}".strip().lower()
            loc_norm = _norm_club_cancel(row.get("local"), dicts)
            vis_norm = _norm_club_cancel(row.get("visitante"), dicts)
            for r_club_norm, r_comp_norm, j_ini, _ in rules_prepared:
                if j_ini <= pj and r_comp_norm == comp_norm and (r_club_norm == loc_norm or r_club_norm == vis_norm):
                    es_ret = True
                    break

        # Tri-state coalesce: if_else(retirado, TRUE, NA) -> scraper es_cancelado -> id in cancelled_ids -> FALSE
        if es_ret:
            es_canc = True
        elif row["es_cancelado"] is not None:
            es_canc = bool(row["es_cancelado"])
        else:
            mid = row.get("id_partido")
            es_canc = (mid in cancelled_ids_set) if mid is not None else False

        row["es_cancelado"] = es_canc
        row["es_retirado"] = es_ret
        if es_canc or row["es_resultado_oficial"]:
            row["es_programado"] = False

    # Step 10.1.1.0.5: Generate 2nd-leg cancelled placeholders for withdrawn teams
    if rules_prepared:
        placeholders: list[dict[str, Any]] = []
        # Precompute per-comp match lists for fast rule evaluation
        for club_norm, comp_rule_norm, inicio, _ in rules_prepared:
            partidos_club: list[tuple[int, int, dict[str, Any]]] = []
            max_jornada_comp = 0
            for idx_p, p in enumerate(partidos):
                c_norm = f"{p.get('competicion_nombre') or ''} {p.get('temporada_display') or ''}".strip().lower()
                if c_norm != comp_rule_norm:
                    continue
                j_int = _parse_int_or_none(p.get("jornada"))
                if j_int is not None and j_int > max_jornada_comp:
                    max_jornada_comp = j_int
                if j_int is not None and (
                    _norm_club_cancel(p.get("local"), dicts) == club_norm
                    or _norm_club_cancel(p.get("visitante"), dicts) == club_norm
                ):
                    partidos_club.append((j_int, idx_p, p))

            if not partidos_club:
                continue
            partidos_club.sort(key=lambda t: (t[0], t[1]))
            first_half = [(j, p) for j, _, p in partidos_club if j < inicio]
            if not first_half:
                continue

            n_opponents = len(first_half)
            max_first_j = max(j for j, _ in first_half)
            total_rounds = max(max_jornada_comp, 2 * n_opponents, max_first_j)
            half_rounds = round(total_rounds / 2)
            if half_rounds < 1:
                half_rounds = n_opponents

            existing_rounds = {j for j, _, _ in partidos_club}
            rounds_to_gen = [r for r in _r_seq(inicio, total_rounds) if r not in existing_rounds]
            if not rounds_to_gen:
                continue

            first_half_by_round: dict[int, dict[str, Any]] = {}
            for j, p in first_half:
                if j not in first_half_by_round:
                    first_half_by_round[j] = p

            base_first = first_half[0][1]
            for r in rounds_to_gen:
                mirror_j = r - half_rounds
                if mirror_j < 1:
                    continue
                mirror = first_half_by_round.get(mirror_j)
                if mirror is None:
                    continue
                local_ph = mirror.get("visitante")
                visit_ph = mirror.get("local")
                if _norm_club_cancel(local_ph, dicts) != club_norm and _norm_club_cancel(visit_ph, dicts) != club_norm:
                    continue
                ph: dict[str, Any] = {col: None for col in _PARTIDOS_BASE_COLS}
                ph.update(
                    {
                        "id_partido": None,
                        "competicion_nombre": base_first.get("competicion_nombre"),
                        "competicion_temporada": base_first.get("competicion_temporada"),
                        "jornada": str(r),
                        "fecha": None,
                        "hora": None,
                        "local": local_ph,
                        "visitante": visit_ph,
                        "goles_local": None,
                        "goles_visitante": None,
                        "es_resultado_oficial": False,
                        "es_programado": False,
                        "es_cancelado": True,
                        "es_retirado": True,
                        "temporada_display": base_first.get("temporada_display"),
                    }
                )
                placeholders.append(ph)

        if placeholders:
            existing_5keys = {
                (
                    p.get("competicion_nombre"),
                    p.get("temporada_display"),
                    p.get("jornada"),
                    p.get("local"),
                    p.get("visitante"),
                )
                for p in partidos
            }
            seen_ph_keys: set[tuple[Any, ...]] = set()
            for ph in placeholders:
                k5 = (
                    ph.get("competicion_nombre"),
                    ph.get("temporada_display"),
                    ph.get("jornada"),
                    ph.get("local"),
                    ph.get("visitante"),
                )
                if k5 not in seen_ph_keys and k5 not in existing_5keys:
                    seen_ph_keys.add(k5)
                    partidos.append(ph)

    # Step 10.1.1.1: Attach comps_ffm category, vid_natprevaruvanje, min/max age, shifted dob_from/dob_to
    cat_entries = dicts.mapa_categorias_competiciones
    if cat_entries and partidos:
        exact_map: dict[str, Any] = {}
        for e in cat_entries:
            k = _norm_comp_lookup(e.competicion_nombre)
            if k is not None and k not in exact_map:
                exact_map[k] = e

        base_candidates = [
            (
                -(e.season_start if e.season_start is not None else -10**9),
                idx,
                _norm_comp_lookup(_strip_season_suffix_comp(e.competicion_nombre)),
                e,
            )
            for idx, e in enumerate(cat_entries)
        ]
        base_candidates.sort(key=lambda t: (t[0], t[1]))
        base_map: dict[str, Any] = {}
        for _, _, bk, e in base_candidates:
            if bk is not None and bk not in base_map:
                base_map[bk] = e

        for row in partidos:
            raw_for_cat = _build_comp_raw_for_category(
                row.get("competicion_nombre"), row.get("competicion_temporada")
            )
            k_raw = _norm_comp_lookup(raw_for_cat)
            k_base = _norm_comp_lookup(_strip_season_suffix_comp(raw_for_cat))
            em = exact_map.get(k_raw) if k_raw is not None else None
            bm = base_map.get(k_base) if k_base is not None else None

            cat = (em.categoria if em is not None else None) or (bm.categoria if bm is not None else None)
            vid_raw = (
                (em.vid_natprevaruvanje if (em is not None and em.vid_natprevaruvanje) else None)
                or (bm.vid_natprevaruvanje if (bm is not None and bm.vid_natprevaruvanje) else None)
            )
            vid = str_squish(vid_raw) if vid_raw else None
            min_age = (
                em.min_age
                if (em is not None and em.min_age is not None)
                else (bm.min_age if bm is not None else None)
            )
            max_age = (
                em.max_age
                if (em is not None and em.max_age is not None)
                else (bm.max_age if (bm is not None and bm.max_age is not None) else _DEFAULT_MAX_AGE_BY_CAT.get(cat or ""))
            )
            ss_target = _season_start_from_temporada(row.get("competicion_temporada"))
            cat_norm = normalizar_categoria_competicion(cat, row.get("competicion_nombre"))
            is_youth = cat_norm in (
                "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438",
                "\u041c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430",
                "\u041a\u0430\u0434\u0435\u0442\u0438",
                "\u041a\u0430\u0434\u0435\u0442\u0441\u043a\u0430",
                "\u041f\u0435\u0442\u043b\u0438\u045a\u0430",
                "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430",
            )

            dob_from_val: date | None = None
            dob_to_val: date | None = None
            if em is not None and em.dob_from is not None:
                shift_f = (
                    ss_target - em.season_start
                    if (ss_target is not None and em.season_start is not None)
                    else 0
                )
                dob_from_val = _shift_date_years(em.dob_from, shift_f)
            elif is_youth:
                if ss_target is not None and max_age is not None:
                    dob_from_val = date(ss_target - int(max_age), 1, 1)
                elif bm is not None and bm.dob_from is not None and ss_target is not None and bm.season_start is not None:
                    dob_from_val = _shift_date_years(bm.dob_from, ss_target - bm.season_start)

            if em is not None and em.dob_to is not None:
                shift_t = (
                    ss_target - em.season_start
                    if (ss_target is not None and em.season_start is not None)
                    else 0
                )
                dob_to_val = _shift_date_years(em.dob_to, shift_t)
            elif is_youth:
                if ss_target is not None and min_age is not None:
                    dob_to_val = date(ss_target - int(min_age), 12, 31)
                elif bm is not None and bm.dob_to is not None and ss_target is not None and bm.season_start is not None:
                    dob_to_val = _shift_date_years(bm.dob_to, ss_target - bm.season_start)

            row["categoria"] = cat
            row["vid_natprevaruvanje"] = vid
            row["min_age"] = min_age
            row["max_age"] = max_age
            row["dob_from"] = dob_from_val
            row["dob_to"] = dob_to_val
    else:
        for row in partidos:
            row["categoria"] = None
            row["vid_natprevaruvanje"] = None
            row["min_age"] = None
            row["max_age"] = None
            row["dob_from"] = None
            row["dob_to"] = None

    # Step 10.1.1.2: division
    for row in partidos:
        row["division"] = _calcular_division(row.get("competicion_nombre"))

    # Step 10.1.1.3: club continuity (idempotent on partidos_df)
    if dicts.club_continuity:
        partidos = aplicar_club_continuity_rows(
            partidos, ("local", "visitante"), dicts.club_continuity, "competicion_temporada"
        )

    # Step 10.2: duracion_partido and es_partido_seleccion
    int_matches_by_id = dicts.int_matches
    int_comps = dicts.int_comps
    for row in partidos:
        mid_s = str(row.get("id_partido") or "")
        int_entry = int_matches_by_id.get(mid_s)
        is_nt = (
            int_entry is not None
            or str(row.get("competicion_nombre") or "").strip() == REPREZENTACIJA_MK
            or is_macedonia_team(row.get("local"))
            or is_macedonia_team(row.get("visitante"))
        )
        if is_nt:
            row["es_partido_seleccion"] = True
            fecha_s = str(row.get("fecha") or "").strip()
            match_year: int | None = None
            if len(fecha_s) == 10 and fecha_s[2] == "." and fecha_s[5] == ".":
                try:
                    match_year = int(fecha_s[6:10])
                except ValueError:
                    match_year = None
            if int_entry is not None:
                nt_cat = int_entry.categoria
                nt_tipo = int_entry.tipo
                nt_raw = int_entry.comp_name or str(row.get("competicion_nombre") or "")
                c_ent = int_comps.get(int_entry.comp_comet_id) if int_entry.comp_comet_id else None
                season_yr = c_ent.season if (c_ent and c_ent.season) else (str(match_year) if match_year else None)
            else:
                # Manual NT match created via /admin/
                raw_cat = str(row.get("jornada") or row.get("categoria") or "A").strip()
                nt_cat = raw_cat if raw_cat in ("A", "U-19", "U-17", "U-16", "U-15") else "A"
                nt_raw = str(row.get("competicion_temporada") or row.get("competicion_nombre") or "")
                nt_tipo = "friendly" if ("пријат" in nt_raw.lower() or "friend" in nt_raw.lower()) else "official"
                season_yr = str(match_year) if match_year else None

            t_names = format_nt_tournament_names(
                nt_raw, categoria=nt_cat, tipo=nt_tipo, season_year=season_yr
            )
            dob_f, dob_t = nt_category_dob_bounds(nt_cat, match_year)
            row["categoria"] = nt_cat
            row["nt_tipo"] = nt_tipo
            row["nt_comp_raw"] = nt_raw
            row["nt_comp_mk"] = t_names["mk"]
            row["nt_comp_sq"] = t_names["sq"]
            row["nt_comp_es"] = t_names["es"]
            row["nt_comp_en"] = t_names["en"]
            row["nt_year"] = match_year
            row["competicion_nombre"] = REPREZENTACIJA_MK
            row["competicion_temporada"] = str(match_year) if match_year else "All"
            row["temporada_display"] = row["competicion_temporada"]
            row["duracion_partido"] = nt_match_duration(nt_cat, match_year)
            row["dob_from"] = dob_f
            row["dob_to"] = dob_t
        else:
            cat_norm = normalizar_categoria_competicion(row.get("categoria"), row.get("competicion_nombre"))
            if cat_norm in ("\u041a\u0430\u0434\u0435\u0442\u0438", "\u041a\u0430\u0434\u0435\u0442\u0441\u043a\u0430"):
                dur = 60.0
            elif cat_norm in (
                "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438",
                "\u041c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430",
                "\u041f\u0435\u0442\u043b\u0438\u045a\u0430",
                "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430",
            ):
                dur = 80.0
            else:
                dur = 90.0
            row["duracion_partido"] = dur
            row["es_partido_seleccion"] = False

    return partidos
