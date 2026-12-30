"""DOB eligibility split for distinguishing homonyms with incompatible DOB windows or ages."""
from __future__ import annotations

import re
from collections import defaultdict
from datetime import date, datetime
from typing import Any

from ..dictionaries import Dictionaries, resolver_club_canonico
from ..text.slug import generar_id_seguro

_RE_TRAILING_SUFFIX = re.compile(r"_\d+$")
_RE_EXTRACT_SUFFIX = re.compile(r"(?<=_)\d+$")
_STINT_GAP_DAYS = 180
_PROXIMITY_DAYS = 365
_FAR_GAP_DAYS = 730
_SENIOR_MIN_AGE = 14
_YOUTH_MIN_AGE = 10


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


def _is_dob_eligible_strict(dob: date, p: dict[str, Any] | None) -> bool:
    """Check youth DOB window AND biological minimum age (14 senior / 10 youth)."""
    if p is None:
        return True
    dob_from: date | None = p.get("dob_from")
    dob_to: date | None = p.get("dob_to")
    if dob_from is not None and dob < dob_from:
        return False
    if dob_to is not None and dob > dob_to:
        return False
    f_dt = _parse_dmy(p.get("fecha"))
    if f_dt is not None:
        cat = str(p.get("categoria") or "").lower()
        is_senior = ("сениор" in cat or "senior" in cat) or (dob_from is None and dob_to is None)
        min_age = _SENIOR_MIN_AGE if is_senior else _YOUTH_MIN_AGE
        if f_dt < _add_years(dob, min_age):
            return False
    return True


def _interval_gap_days(a_min: date | None, a_max: date | None, b_min: date | None, b_max: date | None) -> int:
    if a_min is None or a_max is None or b_min is None or b_max is None:
        return 10**9
    if a_max < b_min:
        return (b_min - a_max).days
    if b_max < a_min:
        return (a_min - b_max).days
    return 0


def _partition_multi_dob_appearances(
    row_indices: list[int],
    apariciones: list[dict[str, Any]],
    partidos_by_id: dict[str, dict[str, Any]],
    dobs_desc: list[date],
    continuity: list[Any],
) -> dict[int, int] | None:
    """Partition appearances of a single-ID player with >=2 known DOBs into DOB indices.

    `dobs_desc` is sorted newest-first so index 0 (youngest/active) keeps `base_id`
    and index 1+ (older) receives `base_id_2`, `base_id_3`, etc.
    Returns `{row_idx: dob_idx}` only if appearances genuinely require >= 2 distinct DOBs.
    """
    k_dobs = len(dobs_desc)
    # Require biological evidence that not all appearances fit a single DOB (e.g. youngest is ineligible for some)
    any_incompat = False
    for ri in row_indices:
        p = partidos_by_id.get(str(apariciones[ri].get("id_partido") or ""))
        elig_k = [k for k, d in enumerate(dobs_desc) if _is_dob_eligible_strict(d, p)]
        if 0 < len(elig_k) < k_dobs:
            any_incompat = True
            break
    if not any_incompat:
        return None

    # Build (canon_club, temporal_stint) groups
    rows_by_club: dict[str, list[tuple[date, int]]] = defaultdict(list)
    undated_rows: list[int] = []
    for ri in row_indices:
        ap = apariciones[ri]
        p = partidos_by_id.get(str(ap.get("id_partido") or ""))
        f_dt = _parse_dmy(p.get("fecha")) if p is not None else None
        club = resolver_club_canonico(ap.get("equipo"), continuity) or str(ap.get("equipo") or "")
        if f_dt is None:
            undated_rows.append(ri)
        else:
            rows_by_club[club].append((f_dt, ri))

    stints: list[dict[str, Any]] = []
    for club, pairs in rows_by_club.items():
        pairs.sort(key=lambda t: (t[0], t[1]))
        cur_rows: list[int] = []
        cur_dates: list[date] = []
        prev_dt: date | None = None
        for f_dt, ri in pairs:
            if prev_dt is not None and (f_dt - prev_dt).days > _STINT_GAP_DAYS:
                stints.append({"club": club, "rows": cur_rows, "min_d": min(cur_dates), "max_d": max(cur_dates)})
                cur_rows = []
                cur_dates = []
            cur_rows.append(ri)
            cur_dates.append(f_dt)
            prev_dt = f_dt
        if cur_rows:
            stints.append({"club": club, "rows": cur_rows, "min_d": min(cur_dates), "max_d": max(cur_dates)})

    for ri in undated_rows:
        ap = apariciones[ri]
        club = resolver_club_canonico(ap.get("equipo"), continuity) or str(ap.get("equipo") or "")
        stints.append({"club": club, "rows": [ri], "min_d": None, "max_d": None})

    # Compute eligible DOB indices per stint
    for st in stints:
        strict_elig: list[int] = []
        counts: list[int] = []
        for k, d in enumerate(dobs_desc):
            ok_n = sum(
                1
                for ri in st["rows"]
                if _is_dob_eligible_strict(d, partidos_by_id.get(str(apariciones[ri].get("id_partido") or "")))
            )
            counts.append(ok_n)
            if ok_n == len(st["rows"]):
                strict_elig.append(k)
        if not strict_elig:
            best_c = max(counts)
            strict_elig = [k for k, c in enumerate(counts) if c == best_c]
        st["elig"] = strict_elig
        st["assigned"] = strict_elig[0] if len(strict_elig) == 1 else None

    # Iteratively assign ambiguous stints by same-club continuity and temporal proximity to pinned stints
    changed = True
    while changed:
        changed = False
        pinned_by_k: dict[int, list[dict[str, Any]]] = defaultdict(list)
        for st in stints:
            if st["assigned"] is not None:
                pinned_by_k[st["assigned"]].append(st)
        for st in stints:
            if st["assigned"] is not None:
                continue
            cands: list[int] = st["elig"]
            # 1. Same club + temporal proximity (<= 365d)
            same_club_hits = [
                k
                for k in cands
                if any(
                    ps["club"] == st["club"]
                    and _interval_gap_days(st["min_d"], st["max_d"], ps["min_d"], ps["max_d"]) <= _PROXIMITY_DAYS
                    for ps in pinned_by_k.get(k, [])
                )
            ]
            if len(same_club_hits) == 1:
                st["assigned"] = same_club_hits[0]
                changed = True
                continue
            # 2. Close temporal continuity (<= 365d) with one DOB and far (> 730d) from all other pinned DOBs
            near_hits = [
                k
                for k in cands
                if any(
                    _interval_gap_days(st["min_d"], st["max_d"], ps["min_d"], ps["max_d"]) <= _PROXIMITY_DAYS
                    for ps in pinned_by_k.get(k, [])
                )
            ]
            if len(near_hits) == 1:
                chosen_k = near_hits[0]
                others_far = all(
                    all(
                        _interval_gap_days(st["min_d"], st["max_d"], ps["min_d"], ps["max_d"]) > _FAR_GAP_DAYS
                        for ps in pinned_by_k.get(ok, [])
                    )
                    for ok in cands
                    if ok != chosen_k
                )
                if others_far:
                    st["assigned"] = chosen_k
                    changed = True

    # Handle senior-only younger DOBs with zero youth stints: if a stint is eligible for an unpinned DOB
    # and separated by > 365 days & different club from all pinned older DOB stints, assign to the unpinned DOB.
    pinned_by_k = defaultdict(list)
    for st in stints:
        if st["assigned"] is not None:
            pinned_by_k[st["assigned"]].append(st)
    unpinned_dobs = [k for k in range(k_dobs) if not pinned_by_k.get(k)]
    if len(unpinned_dobs) == 1:
        uk = unpinned_dobs[0]
        for st in stints:
            if st["assigned"] is not None or uk not in st["elig"]:
                continue
            other_pinned = [ps for k, lst in pinned_by_k.items() if k != uk for ps in lst]
            if other_pinned and all(
                ps["club"] != st["club"]
                and _interval_gap_days(st["min_d"], st["max_d"], ps["min_d"], ps["max_d"]) > _PROXIMITY_DAYS
                for ps in other_pinned
            ):
                st["assigned"] = uk

    # Fallback: any remaining unassigned stint defaults to closest pinned DOB or youngest eligible DOB (index 0)
    for st in stints:
        if st["assigned"] is None:
            st["assigned"] = st["elig"][0]

    assigned_dobs = {st["assigned"] for st in stints}
    if len(assigned_dobs) < 2:
        return None

    row_to_dob: dict[int, int] = {}
    for st in stints:
        for ri in st["rows"]:
            row_to_dob[ri] = st["assigned"]
    return row_to_dob


def apply_dob_eligibility_split(
    apariciones: list[dict[str, Any]],
    partidos_by_id: dict[str, dict[str, Any]],
    dicts: Dictionaries,
) -> tuple[list[dict[str, Any]], set[str]]:
    """Split a single player ID into base + base_2 when appearances violate known DOBs.

    Handles both single-DOB youth-window incompatibilities and multi-DOB homonym pairs
    (e.g. two players with identical name and distinct DOBs in igracki.xlsx).
    Always preserves a strict 1:1 row mapping (never duplicates appearance rows).
    """
    bio_raw = dicts.jugadoras_bio_raw
    if not bio_raw:
        return apariciones, set()

    mapa_lat = dicts.mapa_nombres_latinos
    dob_pairs_seen: set[tuple[str, date]] = set()
    dob_by_base: dict[str, list[date]] = defaultdict(list)

    bio_valid: list[tuple[str, str, date]] = []
    for row in bio_raw:
        fn_raw = row.get("First Name")
        sn_raw = row.get("Second Name")
        dob = _parse_dob(row.get("Date Of Birth"))
        if dob is None or fn_raw is None or sn_raw is None:
            continue
        fn = str(fn_raw).strip()
        sn = str(sn_raw).strip()
        if not fn or not sn:
            continue
        bio_valid.append((fn, sn, dob))

    for fn, sn, dob in bio_valid:
        bid = generar_id_seguro(f"{fn} {sn}", mapa_lat)
        if bid and (bid, dob) not in dob_pairs_seen:
            dob_pairs_seen.add((bid, dob))
            dob_by_base[bid].append(dob)
    for fn, sn, dob in bio_valid:
        bid = generar_id_seguro(f"{sn} {fn}", mapa_lat)
        if bid and (bid, dob) not in dob_pairs_seen:
            dob_pairs_seen.add((bid, dob))
            dob_by_base[bid].append(dob)

    if not dob_by_base:
        return apariciones, set()

    # Evaluate eligibility 1:1 per appearance row (no row duplication!)
    row_meta: list[tuple[str, bool, bool]] = []
    has_known_dob: dict[str, bool] = defaultdict(bool)
    any_ok: dict[str, bool] = defaultdict(bool)
    any_bad: dict[str, bool] = defaultdict(bool)
    ids_per_base: dict[str, set[str]] = defaultdict(set)
    rows_per_base: dict[str, list[int]] = defaultdict(list)

    for idx, ap in enumerate(apariciones):
        cur_id = str(ap["id"])
        base_id_row = _RE_TRAILING_SUFFIX.sub("", cur_id)
        p = partidos_by_id.get(ap["id_partido"])
        dob_from: date | None = p.get("dob_from") if p is not None else None
        dob_to: date | None = p.get("dob_to") if p is not None else None

        dobs = dob_by_base.get(base_id_row)
        if not dobs:
            row_ok = True
            known = False
        else:
            known = True
            row_ok = any(
                (dob_from is None or d >= dob_from) and (dob_to is None or d <= dob_to)
                for d in dobs
            )

        if known:
            has_known_dob[base_id_row] = True
        if row_ok:
            any_ok[base_id_row] = True
        else:
            any_bad[base_id_row] = True
        ids_per_base[base_id_row].add(cur_id)
        rows_per_base[base_id_row].append(idx)
        row_meta.append((base_id_row, row_ok, known))

    split_map: dict[str, str] = {}
    multi_dob_row_id: dict[int, str] = {}
    dob_split_player_ids: set[str] = set()

    for base_id_row, id_set in ids_per_base.items():
        if len(id_set) != 1 or not has_known_dob[base_id_row]:
            continue
        dobs = dob_by_base.get(base_id_row, [])
        if len(dobs) >= 2:
            dobs_desc = sorted(dobs, reverse=True)
            part = _partition_multi_dob_appearances(
                rows_per_base[base_id_row],
                apariciones,
                partidos_by_id,
                dobs_desc,
                dicts.club_continuity,
            )
            if part is not None:
                for ri, k_idx in part.items():
                    assigned_id = base_id_row if k_idx == 0 else f"{base_id_row}_{k_idx + 1}"
                    multi_dob_row_id[ri] = assigned_id
                    dob_split_player_ids.add(assigned_id)
                continue

        if any_ok[base_id_row] and any_bad[base_id_row]:
            suffixes = [1]
            for cid in id_set:
                m = _RE_EXTRACT_SUFFIX.search(cid)
                if m:
                    suffixes.append(int(m.group(0)))
            next_suffix = max(suffixes) + 1
            new_id = f"{base_id_row}_{next_suffix}"
            split_map[base_id_row] = new_id
            dob_split_player_ids.add(base_id_row)
            dob_split_player_ids.add(new_id)

    result: list[dict[str, Any]] = []
    for idx, (ap, (base_id_row, row_ok, _known)) in enumerate(zip(apariciones, row_meta, strict=True)):
        rec = dict(ap)
        if idx in multi_dob_row_id:
            rec["id"] = multi_dob_row_id[idx]
        elif not row_ok and base_id_row in split_map:
            rec["id"] = split_map[base_id_row]
        result.append(rec)

    return result, dob_split_player_ids
