"""Match-minute formatting, sorting, and half-time adjustment helpers."""
from __future__ import annotations

import math


def _is_missing_num(val: float | None) -> bool:
    if val is None or isinstance(val, bool):
        return True
    if isinstance(val, float) and math.isnan(val):
        return True
    return not isinstance(val, (int, float))


def _num_str(val: float) -> str:
    if isinstance(val, float) and val.is_integer():
        return str(int(val))
    return str(val)


def formatear_minuto_partido(
    minuto: float | None,
    after_match_label: str = "\u041f\u043e \u043d\u0430\u0442\u043f\u0440\u0435\u0432\u0430\u0440\u043e\u0442",
) -> str:
    """Exact port of R/08_functions.R::formatear_minuto_partido (L1137-1154)."""
    if _is_missing_num(minuto):
        return after_match_label
    assert minuto is not None
    m_str = _num_str(minuto)
    if minuto > 140 and len(m_str) >= 3:
        return f"{m_str[:2]}+{m_str[2:]}"
    return m_str


def calcular_minuto_sort(minuto: float | None) -> float:
    """Exact port of R/08_functions.R::calcular_minuto_sort (L1160-1171)."""
    if _is_missing_num(minuto):
        return 999.0
    assert minuto is not None
    m_str = _num_str(minuto)
    if minuto > 140 and len(m_str) >= 3:
        base = float(m_str[:2])
        added = float(m_str[2:])
        return base + added / 1000.0
    return float(minuto)


def minuto_jugado_descanso(
    minuto: float | None,
    duracion_partido: float,
) -> int | float | None:
    """Exact port of R/08_functions.R::minuto_jugado_descanso (L1183-1186)."""
    if _is_missing_num(minuto):
        return None
    medio = duracion_partido / 2
    if minuto == medio + 1:
        return int(medio) if isinstance(medio, float) and medio.is_integer() else medio
    return minuto
