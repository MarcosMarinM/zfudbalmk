"""DOB eligibility split for distinguishing homonyms with incompatible youth DOB windows."""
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
    """Split a single player ID into base + base_2 when appearances violate all known DOBs.

    Always preserves a strict 1:1 row mapping (never duplicates appearance rows even
    if igracki.xlsx contains multiple DOB entries for the same base_id).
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

    for ap in apariciones:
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
        row_meta.append((base_id_row, row_ok, known))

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
    for ap, (base_id_row, row_ok, _known) in zip(apariciones, row_meta, strict=True):
        rec = dict(ap)
        if not row_ok and base_id_row in split_map:
            rec["id"] = split_map[base_id_row]
        result.append(rec)

    return result, dob_split_player_ids
