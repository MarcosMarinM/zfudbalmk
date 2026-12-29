"""ADE temporal, biological, and intra-club profile clustering."""
from __future__ import annotations

import math
import re
from collections import Counter, defaultdict
from datetime import date
from functools import lru_cache
from itertools import permutations
from typing import TYPE_CHECKING, Any

from ..dictionaries import (
    Dictionaries,
    normalizar_categoria_competicion,
    resolver_club_canonico,
)
from ..text.collation import uca_root_sort_key
from ..text.slug import generar_id_seguro

if TYPE_CHECKING:
    from ..bio_store import ApprovedPlayerBio

_RE_MAYOR = re.compile(
    r"senior|\u0441\u0435\u043d\u0438\u043e\u0440\u0438|\u043c\u043b\u0430\u0434\u0438\u043d\u0446\u0438"
    r"|youth|\u043a\u0430\u0434\u0435\u0442\u0438|cadet"
)
_RE_MENOR = re.compile(
    r"\u043f\u0438\u043e\u043d\u0435\u0440\u0438|pioner|\u0434\u0435\u0442\u0441\u043a\u0430|kids|petlinja"
)

UMBRAL_ESTANCIA_DIAS = 180
SENIOR_MIN_AGE_YEARS = 14


@lru_cache(maxsize=4096)
def _parse_ddmmyyyy(val: str | None) -> date | None:
    if not val:
        return None
    s = val.strip()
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
        # Feb 29 -> Feb 28 on non-leap year (or Mar 1; Feb 28 is conservative for min-age eligibility)
        return date(d.year + years, d.month, 28)


def _norm_dorsal_int(val: Any) -> int | None:
    if val is None or val == "":
        return None
    try:
        return int(float(val))
    except (TypeError, ValueError):
        return None


def _squad_tier(cat: str | None, comp_name: str | None) -> str:
    cn = normalizar_categoria_competicion(cat, comp_name)
    s = f"{cat or ''} {comp_name or ''} {cn or ''}".lower()
    if "\u043a\u0430\u0434\u0435\u0442" in s or "kadet" in s or "cadet" in s:
        return "cadet"
    if (
        "\u043c\u043b\u0430\u0434\u0438\u043d" in s
        or "mladin" in s
        or "\u043f\u0438\u043e\u043d\u0435\u0440" in s
        or "\u043f\u0435\u0442\u043b\u0438" in s
        or "\u0434\u0435\u0442\u0441\u043a" in s
    ):
        return "youth"
    return "senior"


def _is_dob_eligible_for_row(dob: date | None, w: dict[str, Any]) -> bool:
    """Check whether a known player DOB satisfies competition DOB window and senior 14+ rule."""
    if dob is None:
        return True
    dob_from: date | None = w.get("dob_from")
    dob_to: date | None = w.get("dob_to")
    if dob_from is not None and dob < dob_from:
        return False
    if dob_to is not None and dob > dob_to:
        return False
    return not (
        w.get("tier") == "senior"
        and w.get("fecha_date") is not None
        and w["fecha_date"] < _add_years(dob, SENIOR_MIN_AGE_YEARS)
    )


def es_categoria_mayor(cat: str | None) -> bool:
    if cat is None or str(cat).strip() == "":
        return False
    return bool(_RE_MAYOR.search(str(cat).lower()))


def es_categoria_menor(cat: str | None) -> bool:
    if cat is None or str(cat).strip() == "":
        return False
    return bool(_RE_MENOR.search(str(cat).lower()))


def es_ventana_fichajes(fecha_a: date | None, fecha_b: date | None) -> bool:
    """Return True if the date falls inside a Macedonian football transfer window."""
    if fecha_a is None or fecha_b is None:
        return False
    ma, mb = fecha_a.month, fecha_b.month
    en_verano = ma in (6, 7, 8, 9) or mb in (6, 7, 8, 9)
    en_invierno = ma in (11, 12, 1, 2) and mb in (11, 12, 1, 2)
    cruza_invierno = (ma in (11, 12) and mb in (1, 2)) or (mb in (11, 12) and ma in (1, 2))
    return en_verano or en_invierno or cruza_invierno


def calcular_gap_intervalos(
    min_a: date | None,
    max_a: date | None,
    min_b: date | None,
    max_b: date | None,
) -> float:
    if min_a is None or max_a is None or min_b is None or max_b is None:
        return math.inf
    inicio_tardio = max(min_a, min_b)
    fin_temprano = min(max_a, max_b)
    return float((inicio_tardio - fin_temprano).days)


def get_umbral_conflicto(
    min_a: date | None,
    max_a: date | None,
    min_b: date | None,
    max_b: date | None,
) -> int:
    if min_a is None or max_a is None or min_b is None or max_b is None:
        return 15
    inicio_tardio = max(min_a, min_b)
    fin_temprano = min(max_a, max_b)
    if inicio_tardio.month in (6, 7) or fin_temprano.month in (6, 7):
        return 60
    return 15


def _build_en_name_corrections_map(dicts: Dictionaries) -> dict[str, str]:
    correcciones_id: dict[str, str] = {}
    if not dicts.mapa_nombres_jugadoras_long:
        return correcciones_id
    en_items: list[tuple[str, str]] = []
    for entry in dicts.mapa_nombres_jugadoras_long:
        if entry.get("lang") == "en":
            orig = entry.get("original_mk")
            trans = entry.get("translated_name")
            if orig is not None and trans is not None:
                en_items.append((orig, trans))
                if orig not in correcciones_id:
                    correcciones_id[orig] = trans
    for orig, trans in en_items:
        palabras = orig.strip().split()
        reord = " ".join(reversed(palabras)) if len(palabras) >= 2 else orig
        if reord not in correcciones_id:
            correcciones_id[reord] = trans
    return correcciones_id


# ---------------------------------------------------------------------------
# Conflict-Seeded Profile Clustering for same-club, same-match homonyms
# ---------------------------------------------------------------------------
def _make_empty_profile() -> dict[str, Any]:
    return {
        "comp_dorsal_gk": Counter(),
        "tier_sn_dorsal_gk": Counter(),
        "tier_dorsal_gk": Counter(),
        "sn_dorsal_gk": Counter(),
        "dorsal_gk": Counter(),
        "gk_true": 0,
        "gk_false": 0,
        "comp_starter": Counter(),
        "tier_starter": Counter(),
        "total": 0,
    }


def _clone_profile(prof: dict[str, Any]) -> dict[str, Any]:
    return {
        k: (Counter(v) if isinstance(v, Counter) else v)
        for k, v in prof.items()
    }


def _add_row_to_profile(prof: dict[str, Any], w: dict[str, Any], delta: int = 1) -> None:
    d = w["dorsal"]
    gk = w["gk"]
    ck = w["comp_key"]
    tr = w["tier"]
    sn = w["season"]
    st = w["starter"]
    prof["total"] += delta
    if d is not None:
        prof["comp_dorsal_gk"][(ck, d, gk)] += delta
        prof["tier_sn_dorsal_gk"][(tr, sn, d, gk)] += delta
        prof["tier_dorsal_gk"][(tr, d, gk)] += delta
        prof["sn_dorsal_gk"][(sn, d, gk)] += delta
        prof["dorsal_gk"][(d, gk)] += delta
    if gk:
        prof["gk_true"] += delta
    else:
        prof["gk_false"] += delta
    prof["comp_starter"][(ck, st)] += delta
    prof["tier_starter"][(tr, st)] += delta


def _positive_profile_evidence(w: dict[str, Any], prof: dict[str, Any]) -> float:
    """Positive shirt-number and goalkeeper-role evidence linking row `w` to `prof`."""
    sc = 0.0
    d = w["dorsal"]
    gk = w["gk"]
    ck = w["comp_key"]
    tr = w["tier"]
    sn = w["season"]
    if d is not None:
        c_comp = prof["comp_dorsal_gk"][(ck, d, gk)]
        if c_comp > 0:
            sc += 16.0 * (1.0 + 0.5 * math.log1p(c_comp))
        c_tier_sn = prof["tier_sn_dorsal_gk"][(tr, sn, d, gk)]
        if c_tier_sn > 0:
            sc += 11.0 * (1.0 + 0.5 * math.log1p(c_tier_sn))
        c_tier = prof["tier_dorsal_gk"][(tr, d, gk)]
        if c_tier > 0:
            sc += 8.0 * (1.0 + 0.5 * math.log1p(c_tier))
        c_sn = prof["sn_dorsal_gk"][(sn, d, gk)]
        if c_sn > 0:
            sc += 5.0 * (1.0 + 0.5 * math.log1p(c_sn))
        c_glob = prof["dorsal_gk"][(d, gk)]
        if c_glob > 0:
            sc += 4.5 * (1.0 + 0.5 * math.log1p(c_glob))
    if gk and prof["gk_true"] > 0:
        sc += 10.0 * (1.0 + 0.3 * math.log1p(prof["gk_true"]))
    return sc


def _full_profile_score(w: dict[str, Any], prof: dict[str, Any]) -> float:
    """Total affinity score combining shirt/GK evidence with GK mismatch penalty & starter role."""
    sc = _positive_profile_evidence(w, prof)
    gk = w["gk"]
    ck = w["comp_key"]
    tr = w["tier"]
    st = w["starter"]
    if gk and prof["gk_true"] == 0 and prof["gk_false"] > 0:
        sc -= 6.0
    elif (not gk) and prof["gk_true"] > 0 and prof["gk_false"] == 0:
        sc -= 5.0
    if prof["comp_starter"][(ck, st)] > prof["comp_starter"][(ck, not st)]:
        sc += 2.0
    if prof["tier_starter"][(tr, st)] > prof["tier_starter"][(tr, not st)]:
        sc += 1.0
    return sc


def _best_conflict_permutation(
    rows_sub: list[dict[str, Any]],
    idxs_sorted: list[int],
    profs: list[dict[str, Any]],
    k_clusters: int,
    cluster_dobs: dict[int, date] | None = None,
) -> tuple[int, ...]:
    """Find optimal distinct cluster assignment for homonym rows within one conflict match."""
    m_len = len(idxs_sorted)
    if k_clusters <= 6:
        best_perm: tuple[int, ...] | None = None
        best_key: tuple[int, float, tuple[int, ...]] | None = None
        for perm in permutations(range(k_clusters), m_len):
            dob_valid_count = 0
            sc = 0.0
            for p_i, c_i in enumerate(perm):
                row_w = rows_sub[idxs_sorted[p_i]]
                sc += _full_profile_score(row_w, profs[c_i])
                dob_c = cluster_dobs.get(c_i) if cluster_dobs else None
                if _is_dob_eligible_for_row(dob_c, row_w):
                    dob_valid_count += 1
            # Prefer permutations satisfying all known DOB rules, then highest profile score
            cand_key = (dob_valid_count, sc, tuple(-x for x in perm))
            if best_key is None or cand_key > best_key:
                best_key = cand_key
                best_perm = perm
        assert best_perm is not None
        return best_perm

    # Greedy fallback for theoretical K > 6
    used: set[int] = set()
    chosen: list[int] = []
    for ri in idxs_sorted:
        row_w = rows_sub[ri]
        best_c = max(
            (c for c in range(k_clusters) if c not in used),
            key=lambda c_i: (
                1 if _is_dob_eligible_for_row(cluster_dobs.get(c_i) if cluster_dobs else None, row_w) else 0,
                _full_profile_score(row_w, profs[c_i]),
                -c_i,
            ),
        )
        used.add(best_c)
        chosen.append(best_c)
    return tuple(chosen)


def _disambiguate_intraclub_pair(
    rows_sub: list[dict[str, Any]],
    *,
    base_id_en: str,
    private_bios: dict[str, ApprovedPlayerBio] | None = None,
) -> list[int]:
    """Assign 1..K intra-club homonym cluster IDs to all appearances of one (nombre, equipo_ade)."""
    by_match: dict[str, list[int]] = defaultdict(list)
    for local_i, w in enumerate(rows_sub):
        by_match[w["id_partido"]].append(local_i)

    k_clusters = max(len(v) for v in by_match.values())
    if k_clusters < 2:
        return [1] * len(rows_sub)

    match_groups = sorted(
        by_match.items(),
        key=lambda kv: (
            rows_sub[kv[1][0]]["fecha_date"] is None,
            rows_sub[kv[1][0]]["fecha_date"] or date.max,
            kv[0],
        ),
    )
    conflict_mids = [(mid, idxs) for mid, idxs in match_groups if len(idxs) > 1]
    single_mids = [(mid, idxs) for mid, idxs in match_groups if len(idxs) == 1]

    def _row_order_in_match(i: int) -> tuple[bool, bool, int, int]:
        r = rows_sub[i]
        return (
            not r["gk"],
            not r["starter"],
            r["dorsal"] if r["dorsal"] is not None else 999,
            r[".ade_row"],
        )

    profs = [_make_empty_profile() for _ in range(k_clusters)]
    assign: dict[int, int] = {}

    # Phase 1: Chronological seed pass over simultaneous conflict matches
    for _mid, idxs in conflict_mids:
        idxs_sorted = sorted(idxs, key=_row_order_in_match)
        perm = _best_conflict_permutation(rows_sub, idxs_sorted, profs, k_clusters)
        for p_i, c_i in enumerate(perm):
            ri = idxs_sorted[p_i]
            assign[ri] = c_i
            _add_row_to_profile(profs[c_i], rows_sub[ri], +1)

    # Phase 2: Leave-one-match-out coordinate-ascent refinement over conflict matches
    for _ in range(6):
        changed = False
        for _mid, idxs in conflict_mids:
            for ri in idxs:
                _add_row_to_profile(profs[assign[ri]], rows_sub[ri], -1)
            idxs_sorted = sorted(idxs, key=_row_order_in_match)
            perm = _best_conflict_permutation(rows_sub, idxs_sorted, profs, k_clusters)
            for p_i, c_i in enumerate(perm):
                ri = idxs_sorted[p_i]
                if assign[ri] != c_i:
                    changed = True
                assign[ri] = c_i
                _add_row_to_profile(profs[c_i], rows_sub[ri], +1)
        if not changed:
            break

    # Identify primary seed cluster (most starter apps in conflict matches, then total apps)
    primary_c = max(
        range(k_clusters),
        key=lambda c_i: (
            sum(v for (_ck, st), v in profs[c_i]["comp_starter"].items() if st),
            profs[c_i]["total"],
            -c_i,
        ),
    )
    seed_profs = [_clone_profile(p) for p in profs]

    def _assign_single_matches(cluster_dobs: dict[int, date] | None = None) -> None:
        for _mid, idxs in single_mids:
            ri = idxs[0]
            r = rows_sub[ri]
            eligible_cs = [
                c_i
                for c_i in range(k_clusters)
                if _is_dob_eligible_for_row(cluster_dobs.get(c_i) if cluster_dobs else None, r)
            ]
            if not eligible_cs:
                eligible_cs = list(range(k_clusters))
            if len(eligible_cs) == 1:
                assign[ri] = eligible_cs[0]
                continue

            pos_scores = {c_i: _positive_profile_evidence(r, seed_profs[c_i]) for c_i in eligible_cs}
            if max(pos_scores.values()) == 0.0:
                assign[ri] = primary_c if primary_c in eligible_cs else eligible_cs[0]
            else:
                assign[ri] = max(
                    eligible_cs,
                    key=lambda c_i: (
                        _full_profile_score(r, seed_profs[c_i]) if pos_scores[c_i] > 0.0 else -1e9,
                        1 if c_i == primary_c else 0,
                        -c_i,
                    ),
                )

    # Phase 3: Assign single-appearance matches against converged conflict-seed profiles
    _assign_single_matches(cluster_dobs=None)

    # Canonicalize cluster numbers 1..K by earliest debut date, then total appearances desc
    cluster_order = sorted(
        range(k_clusters),
        key=lambda c_i: (
            min(
                (
                    rows_sub[i]["fecha_date"]
                    for i, c in assign.items()
                    if c == c_i and rows_sub[i]["fecha_date"] is not None
                ),
                default=date.max,
            ),
            -sum(1 for c in assign.values() if c == c_i),
            c_i,
        ),
    )
    old_to_canon0 = {old_c: new_idx for new_idx, old_c in enumerate(cluster_order)}
    assign = {ri: old_to_canon0[c_i] for ri, c_i in assign.items()}
    seed_profs = [seed_profs[old_c] for old_c in cluster_order]
    primary_c = old_to_canon0[primary_c]

    # Phase 4: Optional DOB eligibility enforcement when approved private bios exist for base_id_1..K
    if private_bios and base_id_en:
        cluster_dobs: dict[int, date] = {}
        for c_idx0 in range(k_clusters):
            bio = private_bios.get(f"{base_id_en}_{c_idx0 + 1}")
            dob = bio.dob_date() if bio is not None else None
            if dob is not None:
                cluster_dobs[c_idx0] = dob

        if cluster_dobs:
            # Re-verify conflict matches with DOB constraints, then re-assign single matches
            profs_dob = [_clone_profile(p) for p in seed_profs]
            for _mid, idxs in conflict_mids:
                for ri in idxs:
                    _add_row_to_profile(profs_dob[assign[ri]], rows_sub[ri], -1)
                idxs_sorted = sorted(idxs, key=_row_order_in_match)
                perm = _best_conflict_permutation(
                    rows_sub, idxs_sorted, profs_dob, k_clusters, cluster_dobs=cluster_dobs
                )
                for p_i, c_i in enumerate(perm):
                    ri = idxs_sorted[p_i]
                    assign[ri] = c_i
                    _add_row_to_profile(profs_dob[c_i], rows_sub[ri], +1)
            seed_profs = profs_dob
            _assign_single_matches(cluster_dobs=cluster_dobs)

    return [assign[i] + 1 for i in range(len(rows_sub))]


def run_ade_clustering(
    apariciones_raw: list[dict[str, Any]],
    partidos_by_id: dict[str, dict[str, Any]],
    dicts: Dictionaries,
    *,
    private_bios: dict[str, ApprovedPlayerBio] | None = None,
) -> tuple[list[dict[str, Any]], list[dict[str, Any]]]:
    """Run ADE Steps 1–4 and return (id_mapping_heuristic, apariciones_with_id)."""
    continuity = dicts.club_continuity
    mapa_lat = dicts.mapa_nombres_latinos
    correcciones_id = _build_en_name_corrections_map(dicts)

    # Step 1: filter valid names (len(trim(nombre)) > 2) and attach match metadata + canonical team
    ap_filtered: list[dict[str, Any]] = []
    for row in apariciones_raw:
        nm = row.get("nombre")
        if nm is None or len(nm.strip()) <= 2:
            continue
        ap_filtered.append(dict(row))

    work: list[dict[str, Any]] = []
    for row in ap_filtered:
        p = partidos_by_id.get(row["id_partido"])
        fecha_str = p.get("fecha") if p is not None else None
        cat = p.get("categoria") if p is not None else None
        comp_nm = str(p.get("competicion_nombre") or "") if p is not None else ""
        comp_temp = str(p.get("competicion_temporada") or "") if p is not None else ""
        work.append(
            {
                ".ade_row": row[".ade_row"],
                "id_partido": row["id_partido"],
                "nombre": row["nombre"],
                "equipo": row.get("equipo"),
                "equipo_ade": resolver_club_canonico(row.get("equipo"), continuity),
                "fecha_date": _parse_ddmmyyyy(fecha_str),
                "categoria": cat,
                "comp_key": (comp_temp, comp_nm),
                "season": comp_temp,
                "tier": _squad_tier(cat, comp_nm),
                "dorsal": _norm_dorsal_int(row.get("dorsal")),
                "gk": bool(row.get("es_portera")),
                "starter": str(row.get("tipo") or "").strip().lower() == "titular",
                "dob_from": p.get("dob_from") if p is not None else None,
                "dob_to": p.get("dob_to") if p is not None else None,
                "intra_cluster": 1,
            }
        )

    # Step 1.5: Intra-club same-match homonym disambiguation (Conflict-Seeded Profile Clustering)
    match_counts: dict[tuple[str, str, str], int] = defaultdict(int)
    for w in work:
        eq = w["equipo_ade"]
        if eq is not None:
            match_counts[(w["nombre"], eq, w["id_partido"])] += 1

    conflict_pairs: list[tuple[str, str]] = []
    seen_conflict: set[tuple[str, str]] = set()
    for w in work:
        eq = w["equipo_ade"]
        if eq is None:
            continue
        pair = (w["nombre"], eq)
        if pair not in seen_conflict and match_counts[(w["nombre"], eq, w["id_partido"])] > 1:
            seen_conflict.add(pair)
            conflict_pairs.append(pair)

    if conflict_pairs:
        idx_by_pair: dict[tuple[str, str], list[int]] = defaultdict(list)
        for i, w in enumerate(work):
            eq = w["equipo_ade"]
            if eq is not None and (w["nombre"], eq) in seen_conflict:
                idx_by_pair[(w["nombre"], eq)].append(i)

        for nm, eq in conflict_pairs:
            idx_list = idx_by_pair[(nm, eq)]
            rows_sub = [work[i] for i in idx_list]
            en_source = correcciones_id.get(nm, nm)
            base_id_en = generar_id_seguro(en_source, mapa_lat) or ""
            cluster_nums = _disambiguate_intraclub_pair(
                rows_sub,
                base_id_en=base_id_en,
                private_bios=private_bios,
            )
            for orig_idx, c_num in zip(idx_list, cluster_nums, strict=True):
                work[orig_idx]["intra_cluster"] = c_num

    # Step 1.6: Split multi-stint (nombre, equipo_ade, intra_cluster) groups at gaps > 180 days
    work.sort(
        key=lambda w: (
            w["nombre"],
            w["equipo_ade"] is None,
            w["equipo_ade"] or "",
            w["intra_cluster"],
            w["fecha_date"] is None,
            w["fecha_date"] or date.max,
        )
    )

    prev_key: tuple[str, str | None, int] | None = None
    prev_date: date | None = None
    stint_n = 1
    for w in work:
        gkey = (w["nombre"], w["equipo_ade"], w["intra_cluster"])
        cur_date = w["fecha_date"]
        if gkey != prev_key:
            stint_n = 1
            prev_key = gkey
            prev_date = cur_date
        else:
            if cur_date is not None and prev_date is not None:
                gap = (cur_date - prev_date).days
                if gap > UMBRAL_ESTANCIA_DIAS:
                    stint_n += 1
            prev_date = cur_date
        w["intra_cluster"] = w["intra_cluster"] * 1000 + stint_n

    # Step 2: Summarize intervals & biological flags per (nombre, equipo_ade, intra_cluster)
    groups_summary: list[dict[str, Any]] = []
    grouped: dict[tuple[str, str, int], list[dict[str, Any]]] = defaultdict(list)
    for w in work:
        if w["fecha_date"] is not None and w["equipo_ade"] is not None:
            grouped[(w["nombre"], w["equipo_ade"], w["intra_cluster"])].append(w)

    for (nm, eq_ade, ic), rows_g in grouped.items():
        dates_g = [r["fecha_date"] for r in rows_g if r["fecha_date"] is not None]
        groups_summary.append(
            {
                "nombre": nm,
                "equipo_ade": eq_ade,
                "intra_cluster": ic,
                "min_fecha": min(dates_g),
                "max_fecha": max(dates_g),
                "has_mayor": any(es_categoria_mayor(r["categoria"]) for r in rows_g),
                "has_menor": any(es_categoria_menor(r["categoria"]) for r in rows_g),
            }
        )

    # Step 3: Greedy temporal + biological clustering per `nombre`
    by_nombre: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for g in groups_summary:
        by_nombre[g["nombre"]].append(g)

    id_mapping_heuristic: list[dict[str, Any]] = []
    for nm in sorted(by_nombre.keys(), key=uca_root_sort_key):
        teams_data = sorted(by_nombre[nm], key=lambda r: (r["min_fecha"], r["intra_cluster"]))
        if len(teams_data) == 1:
            row = dict(teams_data[0])
            row["cluster"] = 1
            row["is_homonym"] = False
            base_id = generar_id_seguro(nm, mapa_lat)
            row["base_id"] = base_id
            row["final_id"] = base_id
            id_mapping_heuristic.append(row)
            continue

        clusters_t: list[list[dict[str, Any]]] = []
        for t_row in teams_data:
            assigned = False
            t_base_ic = int(t_row["intra_cluster"]) // 1000
            for c_items in clusters_t:
                # Never re-merge two distinct intra-club homonym clusters from the same club
                same_club_homonym_conflict = any(
                    ct["equipo_ade"] == t_row["equipo_ade"]
                    and (int(ct["intra_cluster"]) // 1000) != t_base_ic
                    for ct in c_items
                )
                if same_club_homonym_conflict:
                    continue

                c_has_mayor = any(x["has_mayor"] for x in c_items) or t_row["has_mayor"]
                c_has_menor = any(x["has_menor"] for x in c_items) or t_row["has_menor"]
                bio_conflict = c_has_mayor and c_has_menor

                temporal_conflict = False
                for ct in c_items:
                    gap_dias = calcular_gap_intervalos(
                        t_row["min_fecha"], t_row["max_fecha"], ct["min_fecha"], ct["max_fecha"]
                    )
                    umbral = get_umbral_conflicto(
                        t_row["min_fecha"], t_row["max_fecha"], ct["min_fecha"], ct["max_fecha"]
                    )
                    conflicto_temporal_ct = math.isfinite(gap_dias) and gap_dias <= umbral
                    es_gap_positivo = math.isfinite(gap_dias) and gap_dias > 0

                    inicio_tardio = max(t_row["min_fecha"], ct["min_fecha"])
                    fin_temprano = min(t_row["max_fecha"], ct["max_fecha"])
                    excepcion_mercado_ct = es_gap_positivo and es_ventana_fichajes(fin_temprano, inicio_tardio)

                    if conflicto_temporal_ct and not (excepcion_mercado_ct and not bio_conflict):
                        temporal_conflict = True
                        break

                if not temporal_conflict and not bio_conflict:
                    c_items.append(t_row)
                    assigned = True
                    break
            if not assigned:
                clusters_t.append([t_row])

        is_hom = len(clusters_t) > 1
        base_id = generar_id_seguro(nm, mapa_lat)
        for c_idx, c_items in enumerate(clusters_t, start=1):
            for item in c_items:
                row = dict(item)
                row["cluster"] = c_idx
                row["is_homonym"] = is_hom
                row["base_id"] = base_id
                row["final_id"] = f"{base_id}_{c_idx}" if is_hom else base_id
                id_mapping_heuristic.append(row)

    # Step 3.5: Recalculate base_id / final_id using English Latin form from name_corrections.txt
    if correcciones_id:
        for row in id_mapping_heuristic:
            nm = row["nombre"]
            if nm in correcciones_id:
                new_base = generar_id_seguro(correcciones_id[nm], mapa_lat)
                row["base_id"] = new_base
                row["final_id"] = f"{new_base}_{row['cluster']}" if row["is_homonym"] else new_base

    # Step 4: Map intra_cluster and final_id back onto filtered appearances (in original order)
    intra_by_ade_row: dict[int, int] = {w[".ade_row"]: w["intra_cluster"] for w in work}
    final_id_lookup: dict[tuple[str, str, int], str] = {}
    for row in id_mapping_heuristic:
        key = (row["nombre"], row["equipo_ade"], row["intra_cluster"])
        if key not in final_id_lookup:
            final_id_lookup[key] = row["final_id"]

    out_ap: list[dict[str, Any]] = []
    for row in ap_filtered:
        ade_row = row.pop(".ade_row")
        ic = intra_by_ade_row.get(ade_row, 1)
        eq_ade = resolver_club_canonico(row.get("equipo"), continuity)
        fid = final_id_lookup.get((row["nombre"], eq_ade, ic)) if eq_ade is not None else None
        row["intra_cluster"] = ic
        row["id"] = str(fid) if fid is not None else generar_id_seguro(row["nombre"], mapa_lat)
        out_ap.append(row)

    return id_mapping_heuristic, out_ap
