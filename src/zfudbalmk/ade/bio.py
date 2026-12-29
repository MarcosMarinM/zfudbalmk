"""Player bio processing and ADE ID reconciliation matching R/10_data_processing.R:1935-2040."""
from __future__ import annotations

from collections import defaultdict
from datetime import date, datetime
from typing import Any

from ..bio_store import ApprovedPlayerBio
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
        # Strictly greater keeps the first maximum (matching R's which.max)
        if best_val is None or v > best_val:
            best_val = v
            best_col = col
    if best_col is None:
        return None, None, []
    # Secondary positions: competent/accomplished (>= 10) other than primary
    secondaries = [
        col
        for v, _idx, col in sorted(scored, key=lambda t: (-t[0], t[1]))
        if col != best_col and v >= 10.0
    ]
    return _POS_TO_GROUP.get(best_col), best_col, secondaries


def _compute_position(row: dict[str, Any]) -> str | None:
    group, _primary, _secondaries = _compute_positions(row)
    return group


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
        pos, primary_pos, secondary_pos = _compute_positions(row)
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
                "primary_position": primary_pos,
                "secondary_positions": secondary_pos,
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


def merge_private_player_bios(
    posiciones_procesadas_df: list[dict[str, Any]],
    private_bios: dict[str, ApprovedPlayerBio] | None,
    dicts: Dictionaries,
) -> list[dict[str, Any]]:
    """Apply approved private player bios from Firestore on top of igracki.xlsx."""
    if not private_bios:
        return posiciones_procesadas_df

    known_cities_mk: set[str] = {
        str(r["mk"]) for r in dicts.mapa_ciudades_long if r.get("mk") is not None
    }

    def _normalize_approved_city(raw_city: str | None) -> str | None:
        if raw_city is None:
            return None
        c = raw_city.strip()
        if not c:
            return None
        if c in known_cities_mk:
            return c
        if is_latin(c):
            cc = latin_to_cyrillic_pipeline(c)
            if cc and cc in known_cities_mk:
                return cc
        # Keep owner-accepted custom city verbatim (e.g. "Кисела Вода", "Hamburg")
        return c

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
