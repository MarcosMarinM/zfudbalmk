"""Post-ADE national team player linking (Phase 3 of 3-phase ADE).

Domestic club clustering runs 100 % untouched on club appearances first so that
existing domestic player IDs and URLs never regress. Macedonia national team
appearances are then matched onto domestic profiles with biological/era guards
(or given clean NT-only profiles for diaspora / pre-2013 players), while
foreign opponent appearances receive match-scoped ephemeral IDs and never
pollute ADE or global player tables.
"""
from __future__ import annotations

import re
from collections import defaultdict
from datetime import date, datetime
from typing import TYPE_CHECKING, Any

from ..dictionaries import MAKEDONIJA_MK, Dictionaries
from ..text.slug import generar_id_seguro
from .clustering import _build_en_name_corrections_map

if TYPE_CHECKING:
    from ..bio_store import ApprovedPlayerBio

_RE_DMY = re.compile(r"^(\d{2})\.(\d{2})\.(\d{4})$")
_NT_YOUTH_MAX_AGE: dict[str, int] = {
    "U-19": 20,  # generous +1 buffer for Jan-Dec tournament cycles
    "U-17": 18,
    "U-16": 17,
    "U-15": 16,
}


def _parse_dmy(val: Any) -> date | None:
    if not val:
        return None
    m = _RE_DMY.match(str(val).strip())
    if not m:
        return None
    try:
        return date(int(m.group(3)), int(m.group(2)), int(m.group(1)))
    except ValueError:
        return None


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


def _age_years(dob: date, on_date: date) -> float:
    return (on_date - dob).days / 365.25


def _dob_compatible_with_nt_match(dob: date | None, cat: str | None, match_date: date | None) -> bool:
    if dob is None or match_date is None:
        return True
    age = _age_years(dob, match_date)
    if age < 11.0 or age > 48.0:
        return False
    c = (cat or "A").strip().upper()
    if c == "A":
        return age >= 13.0
    max_a = _NT_YOUTH_MAX_AGE.get(c)
    if max_a is not None:
        return age <= float(max_a)
    return True


def _split_nt_generations(
    rows: list[dict[str, Any]],
    partidos_by_id: dict[str, dict[str, Any]],
) -> list[list[dict[str, Any]]]:
    """Split NT appearances of the same name if separated by an impossible youth-generation gap."""
    dated = []
    for r in rows:
        p = partidos_by_id.get(str(r.get("id_partido") or ""))
        d = _parse_dmy(p.get("fecha")) if p else None
        c = str(p.get("categoria") or "A") if p else "A"
        dated.append((d, c, r))
    dated.sort(key=lambda t: (t[0] is None, t[0] or date.max, str(t[2].get("id_partido") or "")))

    groups: list[list[tuple[date | None, str, dict[str, Any]]]] = []
    for item in dated:
        d, c, _ = item
        placed = False
        for grp in groups:
            # Check compatibility with existing group members
            conflict = False
            for gd, gc, _ in grp:
                if d is not None and gd is not None:
                    gap_y = abs((d - gd).days) / 365.25
                    # Two youth caps (e.g. U-19/U-17) > 6 years apart cannot be the same player!
                    if c in _NT_YOUTH_MAX_AGE and gc in _NT_YOUTH_MAX_AGE and gap_y > 6.0:
                        conflict = True
                        break
                    # A youth cap (e.g. U-17) occurring > 4 years AFTER a Senior A cap is impossible
                    if c in _NT_YOUTH_MAX_AGE and gc == "A" and (d - gd).days > 4 * 365:
                        conflict = True
                        break
                    if gc in _NT_YOUTH_MAX_AGE and c == "A" and (gd - d).days > 4 * 365:
                        conflict = True
                        break
                    # A Senior A cap > 25 years after a youth cap (age 40+) is implausible
                    if gap_y > 25.0:
                        conflict = True
                        break
            if not conflict:
                grp.append(item)
                placed = True
                break
        if not placed:
            groups.append([item])
    return [[r for _, _, r in g] for g in groups]


def _era_plausible_without_dob(
    nt_dates: list[date],
    nt_cats: set[str],
    dom_min: date | None,
    dom_max: date | None,
    dom_has_only_young_youth: bool,
) -> bool:
    """Guard against merging a pre-2013 historical NT player into a much younger domestic homonym."""
    if not nt_dates or dom_min is None or dom_max is None:
        return True
    nt_min, nt_max = min(nt_dates), max(nt_dates)
    # Gap between intervals (0 if overlapping)
    if nt_max < dom_min:
        gap_y = (dom_min - nt_max).days / 365.25
        # Historical U-19/U-17 player (e.g. 2005-2010) cannot match someone who only played
        # Kadetska/Mladinska 10+ years later!
        if dom_has_only_young_youth and gap_y > 4.0:
            return False
        if gap_y > 9.0:
            return False
    elif dom_max < nt_min:
        gap_y = (nt_min - dom_max).days / 365.25
        # If NT is youth (U-17/U-19) and domestic ended > 5 years earlier, impossible
        if any(c in _NT_YOUTH_MAX_AGE for c in nt_cats) and gap_y > 5.0:
            return False
        if gap_y > 10.0:
            return False
    return True


def link_national_team_appearances(
    ap_nt_mk: list[dict[str, Any]],
    ap_nt_opp: list[dict[str, Any]],
    ap_domestic: list[dict[str, Any]],
    partidos_by_id: dict[str, dict[str, Any]],
    dicts: Dictionaries,
    *,
    private_bios: dict[str, ApprovedPlayerBio] | None = None,
    domestic_bios: list[dict[str, Any]] | None = None,
) -> tuple[list[dict[str, Any]], list[dict[str, Any]], list[dict[str, Any]]]:
    """Resolve player IDs for Macedonia NT and foreign opponent appearances.

    Returns `(ap_nt_mk_resolved, ap_nt_opp_resolved, nt_heuristic_extra)`.
    """
    mapa_lat = dicts.mapa_nombres_latinos
    correcciones_id = _build_en_name_corrections_map(dicts)

    # 1. Assign match-scoped ephemeral IDs to foreign opponent players (NEVER enter ADE/stats)
    ap_opp_out: list[dict[str, Any]] = []
    for row in ap_nt_opp:
        nr = dict(row)
        nr.pop(".ade_row", None)
        mid = str(nr.get("id_partido") or "")
        nm = str(nr.get("nombre") or nr.get("nombre_latin") or "").strip()
        sl = generar_id_seguro(nm, mapa_lat) or "player"
        dorsal_s = str(nr.get("dorsal")) if nr.get("dorsal") is not None else ""
        nr["id"] = f"nt_opp_{mid}_{sl}" if not dorsal_s else f"nt_opp_{mid}_{dorsal_s}_{sl}"
        nr["intra_cluster"] = 1
        nr["is_foreign_opponent"] = True
        ap_opp_out.append(nr)

    if not ap_nt_mk:
        return [], ap_opp_out, []

    # 2. Index existing domestic profiles by canonical Cyrillic name + DOB + active date span
    dom_by_name: dict[str, dict[str, dict[str, Any]]] = defaultdict(dict)
    all_existing_ids: set[str] = set()
    for ap in ap_domestic:
        pid = str(ap.get("id") or "")
        nm = str(ap.get("nombre") or "").strip()
        if not pid or not nm:
            continue
        all_existing_ids.add(pid)
        info = dom_by_name[nm].get(pid)
        if info is None:
            info = {"id": pid, "dates": [], "cats": set(), "dob": None, "n_apps": 0}
            dom_by_name[nm][pid] = info
        info["n_apps"] += 1
        p = partidos_by_id.get(str(ap.get("id_partido") or ""))
        if p is not None:
            fd = _parse_dmy(p.get("fecha"))
            if fd is not None:
                info["dates"].append(fd)
            cat_p = str(p.get("categoria") or "").strip().lower()
            if cat_p:
                info["cats"].add(cat_p)

    # Attach verified DOBs from reconciled domestic_bios, private_bios, and unambiguous igracki.xlsx
    dom_bio_dob_by_id: dict[str, date] = {}
    for b in domestic_bios or ():
        bid = str(b.get("id") or "")
        dob_b = _parse_dob(b.get("fecha_nacimiento"))
        if bid and dob_b is not None:
            dom_bio_dob_by_id[bid] = dob_b

    bio_dobs_by_name: dict[str, set[date]] = defaultdict(set)
    for b in dicts.jugadoras_bio_raw:
        nm_b = str(b.get("nombre") or "").strip()
        dob_b = _parse_dob(b.get("fecha_nacimiento"))
        if nm_b and dob_b is not None:
            bio_dobs_by_name[nm_b].add(dob_b)

    for nm, pid_map in dom_by_name.items():
        for pid, info in pid_map.items():
            if pid in dom_bio_dob_by_id:
                info["dob"] = dom_bio_dob_by_id[pid]
            if info["dob"] is None and private_bios and pid in private_bios:
                d_priv = private_bios[pid].dob_date()
                if d_priv is not None:
                    info["dob"] = d_priv
            if info["dob"] is None and len(pid_map) == 1 and len(bio_dobs_by_name.get(nm, ())) == 1:
                info["dob"] = next(iter(bio_dobs_by_name[nm]))

    # Index manual pin rules from nt_player_links.txt
    pins_exact: dict[tuple[str, str], str] = {}
    pins_cat: dict[tuple[str, str], str] = {}
    pins_name: dict[str, str] = {}
    for rule in dicts.nt_player_links:
        if rule.match_id:
            pins_exact[(rule.match_id, rule.nombre)] = rule.target_id
        elif rule.categoria:
            pins_cat[(rule.nombre, rule.categoria.upper())] = rule.target_id
        else:
            pins_name[rule.nombre] = rule.target_id

    # 3. Group Macedonia NT appearances by name
    mk_by_name: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for row in ap_nt_mk:
        nm = str(row.get("nombre") or "").strip()
        if len(nm) <= 2:
            continue
        mk_by_name[nm].append(row)

    used_ids = set(all_existing_ids)
    nt_heuristic_extra: list[dict[str, Any]] = []
    resolved_by_ade_row: dict[int, str] = {}

    def _alloc_fresh_id(nm: str) -> str:
        en_src = correcciones_id.get(nm, nm)
        base = generar_id_seguro(en_src, mapa_lat) or "player"
        if base not in used_ids:
            used_ids.add(base)
            return base
        k = 2
        while f"{base}_{k}" in used_ids:
            k += 1
        cid = f"{base}_{k}"
        used_ids.add(cid)
        return cid

    for nm, rows in sorted(mk_by_name.items()):
        # Split manually pinned rows first
        unpinned: list[dict[str, Any]] = []
        for r in rows:
            mid = str(r.get("id_partido") or "")
            p = partidos_by_id.get(mid)
            cat_u = str(p.get("categoria") or "A").strip().upper() if p else "A"
            pinned_id = pins_exact.get((mid, nm)) or pins_cat.get((nm, cat_u)) or pins_name.get(nm)
            if pinned_id:
                resolved_by_ade_row[r[".ade_row"]] = pinned_id
                used_ids.add(pinned_id)
            else:
                unpinned.append(r)

        if not unpinned:
            continue

        # Split unpinned NT appearances into biologically coherent generation groups
        gen_groups = _split_nt_generations(unpinned, partidos_by_id)
        dom_cands = list(dom_by_name.get(nm, {}).values())

        for grp in gen_groups:
            nt_pairs: list[tuple[date | None, str]] = []
            for r in grp:
                p = partidos_by_id.get(str(r.get("id_partido") or ""))
                nt_pairs.append((_parse_dmy(p.get("fecha")) if p else None, str(p.get("categoria") or "A") if p else "A"))
            nt_dates = [d for d, _ in nt_pairs if d is not None]
            nt_cats = {c.upper() for _, c in nt_pairs}

            # Score compatible domestic candidates
            scored_cands: list[tuple[int, float, int, str]] = []
            for dc in dom_cands:
                dob_d: date | None = dc["dob"]
                if dob_d is not None and not all(_dob_compatible_with_nt_match(dob_d, c, d) for d, c in nt_pairs):
                    continue
                d_dates: list[date] = dc["dates"]
                d_min = min(d_dates) if d_dates else None
                d_max = max(d_dates) if d_dates else None
                dom_only_young = bool(dc["cats"]) and all(
                    any(k in c for k in ("кадет", "пионер", "петли", "детск"))
                    for c in dc["cats"]
                )
                if dob_d is None and not _era_plausible_without_dob(nt_dates, nt_cats, d_min, d_max, dom_only_young):
                    continue

                # Compute overlap / proximity score (higher = better)
                if nt_dates and d_min is not None and d_max is not None:
                    n_min, n_max = min(nt_dates), max(nt_dates)
                    if n_max < d_min:
                        gap_days = (d_min - n_max).days
                    elif d_max < n_min:
                        gap_days = (n_min - d_max).days
                    else:
                        gap_days = 0
                else:
                    gap_days = 3650
                dob_bonus = 1 if dob_d is not None else 0
                scored_cands.append((dob_bonus, -float(gap_days), int(dc["n_apps"]), str(dc["id"])))

            if scored_cands:
                scored_cands.sort(reverse=True)
                chosen_id = scored_cands[0][3]
            else:
                chosen_id = _alloc_fresh_id(nm)
                nt_heuristic_extra.append(
                    {
                        "nombre": nm,
                        "equipo_ade": MAKEDONIJA_MK,
                        "intra_cluster": 1001,
                        "min_fecha": min(nt_dates) if nt_dates else None,
                        "max_fecha": max(nt_dates) if nt_dates else None,
                        "has_mayor": "A" in nt_cats or "U-19" in nt_cats,
                        "has_menor": any(c in ("U-15", "U-16") for c in nt_cats),
                        "cluster": 1,
                        "is_homonym": False,
                        "base_id": chosen_id,
                        "final_id": chosen_id,
                    }
                )

            for r in grp:
                resolved_by_ade_row[r[".ade_row"]] = chosen_id

    # 4. Emit resolved Macedonia NT appearances in original order
    ap_mk_out: list[dict[str, Any]] = []
    for row in ap_nt_mk:
        ade_r = row.get(".ade_row")
        if ade_r not in resolved_by_ade_row:
            continue
        nr = dict(row)
        nr.pop(".ade_row", None)
        nr["id"] = resolved_by_ade_row[ade_r]
        nr["intra_cluster"] = 1
        nr["is_foreign_opponent"] = False
        ap_mk_out.append(nr)

    return ap_mk_out, ap_opp_out, nt_heuristic_extra
