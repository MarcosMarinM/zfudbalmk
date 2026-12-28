"""Default competition hub round selector matching R/08_functions.R::seleccionar_jornada_por_defecto_hub."""
from __future__ import annotations

import math
from collections.abc import Sequence
from datetime import date, datetime, timedelta
from typing import Any

from ..dictionaries import ordenar_jornadas


def _parse_date(val: Any) -> date | None:
    if val is None:
        return None
    if isinstance(val, date) and not isinstance(val, datetime):
        return val
    s = str(val).strip()
    if not s:
        return None
    try:
        return datetime.strptime(s, "%d.%m.%Y").date()
    except ValueError:
        return None


def seleccionar_jornada_por_defecto_hub(
    partidos_comp: list[dict[str, Any]],
    jornadas_comp: Sequence[str] | None = None,
    fecha_ref_skopje: date | None = None,
) -> str | None:
    """Exact port of R/08_functions.R::seleccionar_jornada_por_defecto_hub (L1476-1575)."""
    if not partidos_comp:
        if jornadas_comp:
            return str(jornadas_comp[0])
        return None

    if jornadas_comp:
        jornadas_ord = [str(j) for j in jornadas_comp]
    else:
        seen_j: list[str] = []
        seen_set: set[str] = set()
        for p in partidos_comp:
            j = p.get("jornada")
            if j is not None:
                js = str(j)
                if js not in seen_set:
                    seen_set.add(js)
                    seen_j.append(js)
        jornadas_ord = ordenar_jornadas(seen_j, descendente=False)

    if not jornadas_ord:
        return None

    hoy = fecha_ref_skopje if fecha_ref_skopje is not None else date.today()
    cutoff_recent = hoy - timedelta(days=3)

    # Pre-extract per-match flags
    n = len(partidos_comp)
    jorn_str = [str(p.get("jornada")) if p.get("jornada") is not None else None for p in partidos_comp]
    is_played = [False] * n
    is_scheduled = [False] * n
    is_valid = [False] * n
    fecha_dt: list[date | None] = [None] * n

    for i, p in enumerate(partidos_comp):
        es_prog = bool(p.get("es_programado"))
        es_canc = bool(p.get("es_cancelado"))
        es_ofic = bool(p.get("es_resultado_oficial"))
        id_raw = p.get("id_partido")
        goles_l = p.get("goles_local")
        fecha_dt[i] = _parse_date(p.get("fecha"))

        is_cancelled_only = es_canc and not es_ofic
        is_placeholder = id_raw is None or str(id_raw).strip() == ""
        is_played[i] = (not is_placeholder) and (not es_prog) and (not is_cancelled_only) and (goles_l is not None)
        is_scheduled[i] = es_prog and (not is_cancelled_only)
        is_valid[i] = not is_cancelled_only

    m = len(jornadas_ord)
    n_valid_v = [0] * m
    n_played_v = [0] * m
    n_sched_v = [0] * m
    min_fecha_prog_v: list[date | None] = [None] * m
    max_fecha_prog_v: list[date | None] = [None] * m
    min_fecha_inicio_v: list[date | None] = [None] * m

    by_jornada: dict[str, list[int]] = {}
    for i, j in enumerate(jorn_str):
        if j is not None:
            by_jornada.setdefault(j, []).append(i)

    for idx, j_name in enumerate(jornadas_ord):
        sel = by_jornada.get(j_name)
        if not sel:
            continue
        n_valid_v[idx] = sum(1 for i in sel if is_valid[i])
        n_played_v[idx] = sum(1 for i in sel if is_played[i])
        n_sched_v[idx] = sum(1 for i in sel if is_scheduled[i])

        fechas_p = [fecha_dt[i] for i in sel if is_scheduled[i] and fecha_dt[i] is not None]
        if fechas_p:
            min_p = min(fechas_p)
            max_p = max(fechas_p)
            min_fecha_prog_v[idx] = min_p
            max_fecha_prog_v[idx] = max_p
            min_fecha_inicio_v[idx] = min_p

        fechas_j = [fecha_dt[i] for i in sel if is_played[i] and fecha_dt[i] is not None]
        if fechas_j and min_fecha_inicio_v[idx] is not None and max(fechas_j) >= cutoff_recent:
            min_fecha_inicio_v[idx] = min(min_fecha_inicio_v[idx], min(fechas_j))

    # 1. Last played round (major >= ceil(n_valid / 2))
    played_major = [idx for idx in range(m) if n_played_v[idx] > 0 and n_played_v[idx] >= math.ceil(n_valid_v[idx] / 2)]
    if played_major:
        idx_prev: int | None = max(played_major)
    else:
        any_played = [idx for idx in range(m) if n_played_v[idx] > 0]
        idx_prev = max(any_played) if any_played else None

    # 2. First scheduled round after idx_prev
    inicio_busq = 0 if idx_prev is None else idx_prev + 1
    idx_next: int | None = None
    for idx in range(inicio_busq, m):
        min_p = min_fecha_prog_v[idx]
        max_p = max_fecha_prog_v[idx]
        if n_sched_v[idx] > 0 and min_p is not None and max_p is not None and max_p >= cutoff_recent:
            idx_next = idx
            break

    if idx_prev is None:
        return jornadas_ord[idx_next] if idx_next is not None else jornadas_ord[0]
    if idx_next is None:
        return jornadas_ord[idx_prev]

    ini_next = min_fecha_inicio_v[idx_next]
    if ini_next is not None and (ini_next - hoy).days <= 2:
        return jornadas_ord[idx_next]
    return jornadas_ord[idx_prev]
