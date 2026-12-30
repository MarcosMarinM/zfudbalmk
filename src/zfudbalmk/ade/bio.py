"""Player bio processing, homonym-safe ADE reconciliation, and private Firestore bio overlay."""
from __future__ import annotations

import re
from collections import defaultdict
from datetime import date, datetime
from typing import Any

from ..bio_store import ApprovedPlayerBio
from ..dictionaries import Dictionaries
from ..text.slug import generar_id_seguro
from ..text.translit import is_latin, latin_to_cyrillic_pipeline

_RE_TRAILING_SUFFIX = re.compile(r"_\d+$")

POSITION_COLS: tuple[str, ...] = (
    "GK",
    "DL",
    "DC",
    "DR",
    "DM",
    "WBL",
    "WBR",
    "ML",
    "MC",
    "MR",
    "AML",
    "AMC",
    "AMR",
    "SC",
)

_POS_TO_GROUP: dict[str, str] = {
    "GK": "goalkeeper",
    "DL": "defender",
    "DC": "defender",
    "DR": "defender",
    "DM": "midfielder",
    "WBL": "defender",
    "WBR": "defender",
    "ML": "midfielder",
    "MC": "midfielder",
    "MR": "midfielder",
    "AML": "forward",
    "AMC": "forward",
    "AMR": "forward",
    "SC": "forward",
}


def _parse_dob(val: Any) -> date | None:
    if val is None or val == "":
        return None
    if isinstance(val, datetime):
        return val.date()
    if isinstance(val, date):
        return val
    s = str(val).strip()
    if not s:
        return None
    try:
        return datetime.strptime(s[:10], "%Y-%m-%d").date()
    except ValueError:
        return None


def _compute_positions(row: dict[str, Any]) -> tuple[str | None, str | None, list[str]]:
    """Return (group, primary_code, secondary_codes) from FM 1..20 position columns."""
    best_col: str | None = None
    best_val: float | None = None
    scored: list[tuple[float, int, str]] = []
    for idx, col in enumerate(POSITION_COLS):
        raw = row.get(col)
        if raw is None or raw == "":
            continue
        try:
            v = float(raw)
        except (TypeError, ValueError):
            continue
        if v > 0:
            scored.append((v, idx, col))
        if best_val is None or v > best_val:
            best_val = v
            best_col = col
    if best_col is None:
        return None, None, []
    secondaries = [
        col
        for v, _idx, col in sorted(scored, key=lambda t: (-t[0], t[1]))
        if col != best_col and v >= 10.0
    ]
    return _POS_TO_GROUP.get(best_col), best_col, secondaries


def _compute_position(row: dict[str, Any]) -> str | None:
    group, _primary, _secondaries = _compute_positions(row)
    return group


def _parse_dmy(val: Any) -> date | None:
    if not val:
        return None
    s = str(val).strip()
    if len(s) == 10 and s[2] == "." and s[5] == ".":
        try:
            return date(int(s[6:10]), int(s[3:5]), int(s[0:2]))
        except ValueError:
            return None
    return None


def _add_years(d: date, years: int) -> date:
    try:
        return date(d.year + years, d.month, d.day)
    except ValueError:
        return date(d.year + years, d.month, 28)


def _bio_is_compatible_with_homonym(
    rec: dict[str, Any],
    aps: list[dict[str, Any]],
    partidos_by_id: dict[str, dict[str, Any]],
) -> tuple[bool, int, int]:
    """Check whether an igracki.xlsx bio record is compatible with one homonym's appearances.

    Returns (is_dob_compatible, gk_match_score, total_apps).
    """
    dob: date | None = rec.get("fecha_nacimiento")
    is_gk_bio = rec.get("posicion_final_unificada") == "goalkeeper"
    gk_apps = sum(1 for a in aps if bool(a.get("es_portera")))

    if dob is not None and aps:
        for a in aps:
            p = partidos_by_id.get(str(a.get("id_partido") or ""))
            if p is None:
                continue
            df: date | None = p.get("dob_from")
            dt_lim: date | None = p.get("dob_to")
            if df is not None and dob < df:
                return False, 0, len(aps)
            if dt_lim is not None and dob > dt_lim:
                return False, 0, len(aps)
            # Senior 14-year minimum age check (or obviously too young: < 10 years old in any match)
            f_dt = _parse_dmy(p.get("fecha"))
            if f_dt is not None:
                cat = str(p.get("categoria") or "").lower()
                min_age = 14 if ("сениор" in cat or "senior" in cat) else 10
                if f_dt < _add_years(dob, min_age):
                    return False, 0, len(aps)

    gk_score = 0
    if is_gk_bio:
        gk_score = 1 if gk_apps > 0 else -1
    elif rec.get("posicion_final_unificada") is not None:
        # Outfield position in bio: heavily penalise a pure goalkeeper
        if aps and gk_apps / len(aps) >= 0.5:
            gk_score = -1
        else:
            gk_score = 1
    return True, gk_score, len(aps)


def _match_bio_to_homonyms(
    rec: dict[str, Any],
    ade_ids: list[str],
    aps_by_id: dict[str, list[dict[str, Any]]],
    partidos_by_id: dict[str, dict[str, Any]],
) -> list[str]:
    """Select the unique matching homonym ID for an igracki.xlsx bio record, or [] if ambiguous.

    Prevents blindly cloning one person's DOB, birthplace, and position onto multiple
    distinct homonyms (e.g. sara_petkovska_1 GK vs sara_petkovska_2 outfield).
    """
    if len(ade_ids) <= 1:
        return ade_ids

    evals: list[tuple[str, bool, int, int]] = []
    for aid in ade_ids:
        aps = aps_by_id.get(aid, [])
        compat, gk_sc, n_aps = _bio_is_compatible_with_homonym(rec, aps, partidos_by_id)
        evals.append((aid, compat, gk_sc, n_aps))

    # 1. Filter to DOB-compatible homonyms
    dob_ok = [e for e in evals if e[1]]
    if len(dob_ok) == 1:
        return [dob_ok[0][0]]
    if not dob_ok:
        return []

    # 2. Filter by goalkeeper vs outfield position signal
    pos_ok = [e for e in dob_ok if e[2] >= 0]
    if len(pos_ok) == 1:
        return [pos_ok[0][0]]
    strong_gk = [e for e in dob_ok if e[2] > 0]
    if len(strong_gk) == 1:
        return [strong_gk[0][0]]

    # Ambiguous (multiple homonyms remain equally compatible): do not clone bio onto wrong person
    return []


_RE_STATE_SUFFIX = re.compile(r"\s*\([A-Z]{2}\)\s*$")


def _city_lookup_key(s: str) -> str:
    # Handle Turkish dotted capital İ ("İzmir".lower() -> "i\u0307zmir") cleanly
    return s.strip().lower().replace("\u0307", "")


def _build_city_lookups(dicts: Dictionaries) -> tuple[set[str], dict[str, str]]:
    known_mk: set[str] = set()
    any_to_mk: dict[str, str] = {}
    for r in dicts.mapa_ciudades_long:
        mk = r.get("mk")
        if mk is None:
            continue
        mk_s = str(mk).strip()
        if not mk_s:
            continue
        known_mk.add(mk_s)
        any_to_mk.setdefault(_city_lookup_key(mk_s), mk_s)
        tr_val = r.get("translated_city")
        if tr_val is not None:
            tr_s = str(tr_val).strip()
            if tr_s:
                any_to_mk.setdefault(_city_lookup_key(tr_s), mk_s)
    return known_mk, any_to_mk


def _resolve_city_mk(
    raw_city: str | None,
    known_cities_mk: set[str],
    city_any_to_mk: dict[str, str],
) -> str | None:
    if raw_city is None:
        return None
    c = raw_city.strip()
    if not c:
        return None
    if c in known_cities_mk:
        return c
    k_exact = _city_lookup_key(c)
    if k_exact in city_any_to_mk:
        return city_any_to_mk[k_exact]
    c_no_state = _RE_STATE_SUFFIX.sub("", c).strip()
    if c_no_state and c_no_state != c:
        k_ns = _city_lookup_key(c_no_state)
        if k_ns in city_any_to_mk:
            return city_any_to_mk[k_ns]
    if is_latin(c):
        cc = latin_to_cyrillic_pipeline(c)
        if cc and cc in known_cities_mk:
            return cc
    return c


def process_player_bio(
    dicts: Dictionaries,
    id_mapping_heuristic: list[dict[str, Any]],
    *,
    apariciones: list[dict[str, Any]] | None = None,
    partidos_by_id: dict[str, dict[str, Any]] | None = None,
) -> list[dict[str, Any]]:
    """Process player bio rows from igracki.xlsx and reconcile safely with ADE IDs."""
    if not dicts.jugadoras_bio_raw:
        return []

    mapa_lat = dicts.mapa_nombres_latinos
    known_cities_mk, city_any_to_mk = _build_city_lookups(dicts)

    raw_processed: list[dict[str, Any]] = []
    for row in dicts.jugadoras_bio_raw:
        fn = row.get("First Name")
        sn = row.get("Second Name")
        pid = None if (fn is None or sn is None) else generar_id_seguro(f"{fn} {sn}", mapa_lat)
        pos, primary_pos, secondary_pos = _compute_positions(row)
        nat = row.get("Nationality Name")
        nat_str = str(nat) if nat is not None else None
        dob = _parse_dob(row.get("Date Of Birth"))

        rc_raw = row.get("City Of Birth Name")
        rc = str(rc_raw) if rc_raw is not None else None
        city_final = _resolve_city_mk(rc, known_cities_mk, city_any_to_mk)

        raw_processed.append(
            {
                "id": pid,
                "posicion_final_unificada": pos,
                "primary_position": primary_pos,
                "secondary_positions": secondary_pos,
                "nacionalidad": nat_str,
                "fecha_nacimiento": dob,
                "ciudad_nacimiento": city_final,
            }
        )

    if not id_mapping_heuristic:
        return raw_processed

    ade_lookup: dict[str, list[str]] = defaultdict(list)
    seen_pairs: set[tuple[str, str]] = set()
    for m in id_mapping_heuristic:
        bid = m.get("base_id")
        fid = m.get("final_id")
        if bid is not None and fid is not None and (bid, fid) not in seen_pairs:
            seen_pairs.add((bid, fid))
            ade_lookup[bid].append(fid)

    aps_by_id: dict[str, list[dict[str, Any]]] = defaultdict(list)
    if apariciones:
        for a in apariciones:
            aid = a.get("id")
            if aid is not None:
                aid_s = str(aid)
                aps_by_id[aid_s].append(a)
                bid_from_ap = _RE_TRAILING_SUFFIX.sub("", aid_s)
                if bid_from_ap and (bid_from_ap, aid_s) not in seen_pairs:
                    seen_pairs.add((bid_from_ap, aid_s))
                    ade_lookup[bid_from_ap].append(aid_s)
    p_map = partidos_by_id or {}

    reconciled: list[dict[str, Any]] = []
    seen_final_ids: set[str] = set()

    # Group bio records by base_id so multi-DOB homonyms use iterative 1:1 bipartite elimination
    # (most-constrained bio claims its unique homonym first, letting the remaining bio claim the other).
    recs_by_base: dict[str, list[dict[str, Any]]] = defaultdict(list)
    base_order: list[str] = []
    for rec in raw_processed:
        bid = rec["id"]
        if bid is None:
            continue
        if bid not in recs_by_base:
            base_order.append(bid)
        recs_by_base[bid].append(rec)

    for bid in base_order:
        ade_ids = ade_lookup.get(bid)
        if not ade_ids:
            continue
        recs = recs_by_base[bid]
        if len(ade_ids) == 1 or apariciones is None:
            rec = recs[0]
            for aid in ade_ids:
                if aid in seen_final_ids:
                    continue
                seen_final_ids.add(aid)
                new_rec = dict(rec)
                new_rec["id"] = aid
                reconciled.append(new_rec)
            continue

        remaining_recs = list(recs)
        progressed = True
        while progressed and remaining_recs:
            progressed = False
            available_ids = [aid for aid in ade_ids if aid not in seen_final_ids]
            if not available_ids:
                break
            next_remaining: list[dict[str, Any]] = []
            for rec in remaining_recs:
                cur_avail = [aid for aid in available_ids if aid not in seen_final_ids]
                if not cur_avail:
                    break
                if len(cur_avail) == 1:
                    compat, _gk, _n = _bio_is_compatible_with_homonym(rec, aps_by_id.get(cur_avail[0], []), p_map)
                    target_ids = [cur_avail[0]] if compat else []
                else:
                    target_ids = _match_bio_to_homonyms(rec, cur_avail, aps_by_id, p_map)
                if len(target_ids) == 1:
                    aid = target_ids[0]
                    seen_final_ids.add(aid)
                    new_rec = dict(rec)
                    new_rec["id"] = aid
                    reconciled.append(new_rec)
                    progressed = True
                else:
                    next_remaining.append(rec)
            remaining_recs = next_remaining

    return reconciled


def merge_private_player_bios(
    posiciones_procesadas_df: list[dict[str, Any]],
    private_bios: dict[str, ApprovedPlayerBio] | None,
    dicts: Dictionaries,
) -> list[dict[str, Any]]:
    """Apply approved private player bios from Firestore on top of igracki.xlsx."""
    if not private_bios:
        return posiciones_procesadas_df

    known_cities_mk, city_any_to_mk = _build_city_lookups(dicts)

    def _normalize_approved_city(raw_city: str | None) -> str | None:
        return _resolve_city_mk(raw_city, known_cities_mk, city_any_to_mk)

    merged: list[dict[str, Any]] = []
    seen_ids: set[str] = set()
    for row in posiciones_procesadas_df:
        pid = str(row.get("id") or "")
        ov = private_bios.get(pid)
        if ov is None:
            merged.append(row)
            continue
        seen_ids.add(pid)
        rec = dict(row)
        if ov.birth_date:
            rec["fecha_nacimiento"] = ov.dob_date()
        if ov.birth_place:
            rec["ciudad_nacimiento"] = _normalize_approved_city(ov.birth_place)
        if ov.primary_position:
            rec["primary_position"] = ov.primary_position
            rec["posicion_final_unificada"] = _POS_TO_GROUP.get(ov.primary_position)
            rec["secondary_positions"] = list(ov.secondary_positions)
        elif ov.secondary_positions:
            existing_prim = rec.get("primary_position")
            rec["secondary_positions"] = [
                p for p in ov.secondary_positions if p != existing_prim
            ]
        merged.append(rec)

    for pid in sorted(private_bios.keys()):
        if pid in seen_ids:
            continue
        ov = private_bios[pid]
        prim = ov.primary_position
        merged.append(
            {
                "id": pid,
                "posicion_final_unificada": _POS_TO_GROUP.get(prim) if prim else None,
                "primary_position": prim,
                "secondary_positions": list(ov.secondary_positions),
                "nacionalidad": None,
                "fecha_nacimiento": ov.dob_date(),
                "ciudad_nacimiento": _normalize_approved_city(ov.birth_place),
            }
        )
    return merged
