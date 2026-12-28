"""DOB eligibility split matching R/10_data_processing.R:1597-1700 (including PARITY-BUG-D8)."""
from __future__ import annotations

import re
from collections import defaultdict
from datetime import date, datetime
from typing import Any

from ..dictionaries import Dictionaries
from ..text.slug import generar_id_seguro

_RE_TRAILING_SUFFIX = re.compile(r"_\d+$")
_RE_EXTRACT_SUFFIX = re.compile(r"(?<=_)\d+$")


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


def apply_dob_eligibility_split(
    apariciones: list[dict[str, Any]],
    partidos_by_id: dict[str, dict[str, Any]],
    dicts: Dictionaries,
) -> tuple[list[dict[str, Any]], set[str]]:
    """Apply Step 10.3.5 DOB eligibility split.

    Preserves PARITY-BUG-D8: when a player base_id maps to multiple DOBs in
    igracki.xlsx, the many-to-many left join expands rows without deduplicating
    `.dob_row`, matching R's exact `apariciones_df` output.
    """
    bio_raw = dicts.jugadoras_bio_raw
    if not bio_raw:
        return apariciones, set()

    mapa_lat = dicts.mapa_nombres_latinos
    # Build dob_jugadoras_map: base_id -> list[date] (deduplicated preserving order)
    dob_pairs_seen: set[tuple[str, date]] = set()
    dob_by_base: dict[str, list[date]] = defaultdict(list)

    bio_valid: list[tuple[str, str, date]] = []
    for row in bio_raw:
        fn_raw = row.get("First Name")
        sn_raw = row.get("Second Name")
        dob = _parse_dob(row.get("Date Of Birth"))
        if dob is None or fn_raw is None or sn_raw is None:
            continue
        fn = str(fn_raw)
        sn = str(sn_raw)
        if not fn or not sn:
            continue
        bio_valid.append((fn, sn, dob))

    # Match R's bind_rows(First+Second, Second+First) ordering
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

    # Expand rows via many-to-many left join (PARITY-BUG-D8)
    expanded: list[tuple[dict[str, Any], int, str, date | None, bool]] = []
    dob_ok_any_by_row: dict[int, bool] = defaultdict(bool)

    for row_idx, ap in enumerate(apariciones, start=1):
        cur_id = str(ap["id"])
        base_id_row = _RE_TRAILING_SUFFIX.sub("", cur_id)
        p = partidos_by_id.get(ap["id_partido"])
        dob_from: date | None = p.get("dob_from") if p is not None else None
        dob_to: date | None = p.get("dob_to") if p is not None else None

        dobs = dob_by_base.get(base_id_row)
        if not dobs:
            # Unmatched in left_join -> dob is None -> dob_ok is True
            dob_ok_any_by_row[row_idx] = True
            expanded.append((ap, row_idx, base_id_row, None, True))
        else:
            for d in dobs:
                ok = dob_from is None or dob_to is None or (dob_from <= d <= dob_to)
                if ok:
                    dob_ok_any_by_row[row_idx] = True
                expanded.append((ap, row_idx, base_id_row, d, ok))

    # Group by base_id_row to compute .has_known_dob, .any_ok, .any_bad, .n_ids
    has_known_dob: dict[str, bool] = defaultdict(bool)
    any_ok: dict[str, bool] = defaultdict(bool)
    any_bad: dict[str, bool] = defaultdict(bool)
    ids_per_base: dict[str, set[str]] = defaultdict(set)

    for ap, row_idx, base_id_row, d, _ in expanded:
        if d is not None:
            has_known_dob[base_id_row] = True
        row_ok = dob_ok_any_by_row[row_idx]
        if row_ok:
            any_ok[base_id_row] = True
        else:
            any_bad[base_id_row] = True
        ids_per_base[base_id_row].add(str(ap["id"]))

    split_map: dict[str, str] = {}
    dob_split_player_ids: set[str] = set()
    for base_id_row, id_set in ids_per_base.items():
        if (
            has_known_dob[base_id_row]
            and any_ok[base_id_row]
            and any_bad[base_id_row]
            and len(id_set) == 1
        ):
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
    for ap, row_idx, base_id_row, _, _ in expanded:
        rec = dict(ap)
        if not dob_ok_any_by_row[row_idx] and base_id_row in split_map:
            rec["id"] = split_map[base_id_row]
        result.append(rec)

    return result, dob_split_player_ids
