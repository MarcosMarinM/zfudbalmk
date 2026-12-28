"""Player bio processing and ADE ID reconciliation matching R/10_data_processing.R:1935-2040."""
from __future__ import annotations

from collections import defaultdict
from datetime import date, datetime
from typing import Any

from ..dictionaries import Dictionaries
from ..text.slug import generar_id_seguro
from ..text.translit import is_latin, latin_to_cyrillic_pipeline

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


def _compute_position(row: dict[str, Any]) -> str | None:
    best_col: str | None = None
    best_val: float | None = None
    for col in POSITION_COLS:
        raw = row.get(col)
        if raw is None or raw == "":
            continue
        try:
            v = float(raw)
        except (TypeError, ValueError):
            continue
        # Strictly greater keeps the first maximum (matching R's which.max)
        if best_val is None or v > best_val:
            best_val = v
            best_col = col
    return _POS_TO_GROUP.get(best_col) if best_col is not None else None


def process_player_bio(
    dicts: Dictionaries,
    id_mapping_heuristic: list[dict[str, Any]],
) -> list[dict[str, Any]]:
    """Exact port of R/10_data_processing.R Step 10.4 + 10.4.1."""
    if not dicts.jugadoras_bio_raw:
        return []

    mapa_lat = dicts.mapa_nombres_latinos
    known_cities_mk: set[str] = {
        str(r["mk"]) for r in dicts.mapa_ciudades_long if r.get("mk") is not None
    }

    raw_processed: list[dict[str, Any]] = []
    for row in dicts.jugadoras_bio_raw:
        fn = row.get("First Name")
        sn = row.get("Second Name")
        pid = None if (fn is None or sn is None) else generar_id_seguro(f"{fn} {sn}", mapa_lat)
        pos = _compute_position(row)
        nat = row.get("Nationality Name")
        nat_str = str(nat) if nat is not None else None
        dob = _parse_dob(row.get("Date Of Birth"))

        rc_raw = row.get("City Of Birth Name")
        rc = str(rc_raw) if rc_raw is not None else None
        city_final = rc
        if rc is not None and rc.strip() != "" and is_latin(rc):
            cc = latin_to_cyrillic_pipeline(rc)
            if known_cities_mk and cc in known_cities_mk:
                city_final = cc

        raw_processed.append(
            {
                "id": pid,
                "posicion_final_unificada": pos,
                "nacionalidad": nat_str,
                "fecha_nacimiento": dob,
                "ciudad_nacimiento": city_final,
            }
        )

    if not id_mapping_heuristic:
        return raw_processed

    # 10.4.1 Reconcile bio IDs with ADE IDs.
    # PARITY-NOTE: In R, `is.na(bio_expanded$ade_ids)` is always FALSE on a list column,
    # so all rows flow into `tidyr::unnest(ade_id_list)`, which drops unmatched rows
    # (where `ade_ids` is NULL) and expands homonyms in `id_mapping_heuristic` order.
    ade_lookup: dict[str, list[str]] = defaultdict(list)
    seen_pairs: set[tuple[str, str]] = set()
    for m in id_mapping_heuristic:
        bid = m.get("base_id")
        fid = m.get("final_id")
        if bid is not None and fid is not None and (bid, fid) not in seen_pairs:
            seen_pairs.add((bid, fid))
            ade_lookup[bid].append(fid)

    reconciled: list[dict[str, Any]] = []
    for rec in raw_processed:
        bid = rec["id"]
        ade_ids = ade_lookup.get(bid) if bid is not None else None
        if not ade_ids:
            continue
        for aid in ade_ids:
            new_rec = dict(rec)
            new_rec["id"] = aid
            reconciled.append(new_rec)

    return reconciled
