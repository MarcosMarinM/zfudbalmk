"""ADE temporal + biological clustering matching R/10_data_processing.R:1273-1595."""
from __future__ import annotations

import math
import re
from collections import defaultdict
from datetime import date
from functools import lru_cache
from typing import Any

from ..dictionaries import Dictionaries, resolver_club_canonico
from ..text.collation import uca_root_sort_key
from ..text.slug import generar_id_seguro

_RE_MAYOR = re.compile(
    r"senior|\u0441\u0435\u043d\u0438\u043e\u0440\u0438|\u043c\u043b\u0430\u0434\u0438\u043d\u0446\u0438"
    r"|youth|\u043a\u0430\u0434\u0435\u0442\u0438|cadet"
)
_RE_MENOR = re.compile(
    r"\u043f\u0438\u043e\u043d\u0435\u0440\u0438|pioner|\u0434\u0435\u0442\u0441\u043a\u0430|kids|petlinja"
)

UMBRAL_ESTANCIA_DIAS = 180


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


def es_categoria_mayor(cat: str | None) -> bool:
    if cat is None or str(cat).strip() == "":
        return False
    return bool(_RE_MAYOR.search(str(cat).lower()))


def es_categoria_menor(cat: str | None) -> bool:
    if cat is None or str(cat).strip() == "":
        return False
    return bool(_RE_MENOR.search(str(cat).lower()))


def es_ventana_fichajes(fecha_a: date | None, fecha_b: date | None) -> bool:
    """Exact port of R/10_data_processing.R::es_ventana_fichajes (L1305-1319)."""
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


def run_ade_clustering(
    apariciones_raw: list[dict[str, Any]],
    partidos_by_id: dict[str, dict[str, Any]],
    dicts: Dictionaries,
) -> tuple[list[dict[str, Any]], list[dict[str, Any]]]:
    """Run ADE Steps 1–4 and return (id_mapping_heuristic, apariciones_with_id).

    Preserves exact R/10_data_processing.R semantics including PARITY-BUG-D7
    (intra-club assignment write-back order).
    """
    continuity = dicts.club_continuity
    mapa_lat = dicts.mapa_nombres_latinos

    # Step 1: filter valid names (len(trim(nombre)) > 2) and attach match date/category + canonical team
    ap_filtered: list[dict[str, Any]] = []
    for row in apariciones_raw:
        nm = row.get("nombre")
        if nm is None or len(nm.strip()) <= 2:
            continue
        r_copy = dict(row)
        ap_filtered.append(r_copy)

    # Build working records for ADE (carrying original .ade_row)
    work: list[dict[str, Any]] = []
    for row in ap_filtered:
        p = partidos_by_id.get(row["id_partido"])
        fecha_str = p.get("fecha") if p is not None else None
        cat = p.get("categoria") if p is not None else None
        work.append(
            {
                ".ade_row": row[".ade_row"],
                "id_partido": row["id_partido"],
                "nombre": row["nombre"],
                "equipo": row.get("equipo"),
                "equipo_ade": resolver_club_canonico(row.get("equipo"), continuity),
                "fecha_date": _parse_ddmmyyyy(fecha_str),
                "categoria": cat,
                "intra_cluster": 1,
            }
        )

    # Step 1.5: Intra-club same-match / same-day homonym splitting
    # Detect (nombre, equipo_ade) groups with >1 row sharing (id_partido, fecha_date)
    day_counts: dict[tuple[str, str, str, date | None], int] = defaultdict(int)
    for w in work:
        eq = w["equipo_ade"]
        if eq is not None:
            day_counts[(w["nombre"], eq, w["id_partido"], w["fecha_date"])] += 1

    conflict_pairs: list[tuple[str, str]] = []
    seen_conflict: set[tuple[str, str]] = set()
    for w in work:
        eq = w["equipo_ade"]
        if eq is None:
            continue
        pair = (w["nombre"], eq)
        if pair not in seen_conflict and day_counts[(w["nombre"], eq, w["id_partido"], w["fecha_date"])] > 1:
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
            # Sort sub-rows stably by fecha_date (None/NA last, matching dplyr::arrange)
            sub_order = sorted(
                range(len(idx_list)),
                key=lambda k: (work[idx_list[k]]["fecha_date"] is None, work[idx_list[k]]["fecha_date"] or date.max),
            )
            sub = [work[idx_list[k]] for k in sub_order]
            n = len(sub)

            clusters: list[list[int]] = []
            assignments = [0] * n
            for i in range(n):
                si = sub[i]
                assigned = False
                for c_idx, members in enumerate(clusters):
                    conflict = False
                    for j in members:
                        sj = sub[j]
                        same_match = si["id_partido"] == sj["id_partido"]
                        same_day = (
                            si["fecha_date"] is not None
                            and sj["fecha_date"] is not None
                            and si["fecha_date"] == sj["fecha_date"]
                        )
                        if same_match or same_day:
                            conflict = True
                            break
                    if not conflict:
                        members.append(i)
                        assignments[i] = c_idx + 1
                        assigned = True
                        break
                if not assigned:
                    clusters.append([i])
                    assignments[i] = len(clusters)

            # PARITY-BUG-D7: R writes `assignments` (computed in fecha_date-sorted order)
            # back into `idx` in original appearance order!
            for pos, orig_idx in enumerate(idx_list):
                work[orig_idx]["intra_cluster"] = assignments[pos]

    # Step 1.6: Split multi-stint (nombre, equipo_ade, intra_cluster) groups at gaps > 180 days
    # Match dplyr::arrange(nombre, equipo_ade, intra_cluster, fecha_date) (NAs last)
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
    # Note: work is already sorted in C-locale by (nombre, equipo_ade, intra_cluster, fecha_date)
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

    # Step 3: Greedy temporal + biological clustering per `nombre` (sorted C-locale by `split()`)
    by_nombre: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for g in groups_summary:
        by_nombre[g["nombre"]].append(g)

    id_mapping_heuristic: list[dict[str, Any]] = []
    for nm in sorted(by_nombre.keys(), key=uca_root_sort_key):
        teams_data = sorted(by_nombre[nm], key=lambda r: r["min_fecha"])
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
            for c_items in clusters_t:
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
    if dicts.mapa_nombres_jugadoras_long:
        correcciones_id: dict[str, str] = {}
        en_items: list[tuple[str, str]] = []
        for entry in dicts.mapa_nombres_jugadoras_long:
            if entry.get("lang") == "en":
                orig = entry.get("original_mk")
                trans = entry.get("translated_name")
                if orig is not None and trans is not None:
                    en_items.append((orig, trans))
                    # R's named vector indexing picks first matching key
                    if orig not in correcciones_id:
                        correcciones_id[orig] = trans
        for orig, trans in en_items:
            palabras = orig.strip().split()
            reord = " ".join(reversed(palabras)) if len(palabras) >= 2 else orig
            if reord not in correcciones_id:
                correcciones_id[reord] = trans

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
