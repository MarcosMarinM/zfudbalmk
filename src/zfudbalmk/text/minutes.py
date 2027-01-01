"""Match-minute formatting, sorting, and half-time adjustment helpers."""
from __future__ import annotations

import math
from typing import Any

BEFORE_MATCH_MINUTE: int = 996
PENALTY_SHOOTOUT_MINUTE: int = 997
HALF_TIME_MINUTE: int = 998
AFTER_MATCH_MINUTE: int = 999


def is_before_match_minute(val: Any) -> bool:
    """Return True if *val* represents an explicit pre-match ('BM' / 996) minute."""
    if isinstance(val, bool) or val is None:
        return False
    if isinstance(val, str):
        s = val.strip().upper()
        return s in ("BM", str(BEFORE_MATCH_MINUTE))
    if isinstance(val, (int, float)):
        return not math.isnan(val) and float(val) == float(BEFORE_MATCH_MINUTE)
    return False


def is_half_time_minute(val: Any) -> bool:
    """Return True if *val* represents an explicit half-time / during-break ('DB' / 'HT' / 998) minute."""
    if isinstance(val, bool) or val is None:
        return False
    if isinstance(val, str):
        s = val.strip().upper()
        return s in ("DB", "HT", str(HALF_TIME_MINUTE))
    if isinstance(val, (int, float)):
        return not math.isnan(val) and float(val) == float(HALF_TIME_MINUTE)
    return False


def is_penalty_shootout_minute(val: Any) -> bool:
    """Return True if *val* represents an explicit penalty-shootout ('DPS' / 'PSO' / 997) minute."""
    if isinstance(val, bool) or val is None:
        return False
    if isinstance(val, str):
        s = val.strip().upper()
        return s in ("DPS", "PSO", str(PENALTY_SHOOTOUT_MINUTE))
    if isinstance(val, (int, float)):
        return not math.isnan(val) and float(val) == float(PENALTY_SHOOTOUT_MINUTE)
    return False


def is_after_match_minute(val: Any) -> bool:
    """Return True if *val* represents an explicit post-match ('AM' / 999) minute."""
    if isinstance(val, bool) or val is None:
        return False
    if isinstance(val, str):
        s = val.strip().upper()
        return s == "AM" or s == str(AFTER_MATCH_MINUTE)
    if isinstance(val, (int, float)):
        return not math.isnan(val) and float(val) == float(AFTER_MATCH_MINUTE)
    return False


def is_special_card_minute(val: Any) -> bool:
    """Return True if *val* is any non-playing phase code (BM, DB/HT, DPS/PSO, AM)."""
    return (
        is_before_match_minute(val)
        or is_half_time_minute(val)
        or is_penalty_shootout_minute(val)
        or is_after_match_minute(val)
    )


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


def _split_stoppage_minute(m_str: str) -> tuple[str, str]:
    """Split a concatenated stoppage-time minute string into (base, added).

    Handles both 2-digit regulation bases (45+N, 60+N, 80+N, 90+N) and
    3-digit extra-time bases (105+N, 120+N).
    """
    if m_str.startswith(("105", "120")) and len(m_str) >= 4:
        return m_str[:3], m_str[3:]
    return m_str[:2], m_str[2:]


def formatear_minuto_partido(
    minuto: float | None,
    after_match_label: str = "\u041f\u043e \u043d\u0430\u0442\u043f\u0440\u0435\u0432\u0430\u0440\u043e\u0442",
    half_time_label: str = "\u041d\u0430 \u043f\u043e\u043b\u0443\u0432\u0440\u0435\u043c\u0435",
    before_match_label: str = "\u041f\u0440\u0435\u0434 \u043d\u0430\u0442\u043f\u0440\u0435\u0432\u0430\u0440\u043e\u0442",
    penalty_shootout_label: str = "\u0417\u0430 \u0432\u0440\u0435\u043c\u0435 \u043d\u0430 \u043f\u0435\u043d\u0430\u043b\u0438",
) -> str:
    """Format a match minute, decoding concatenated stoppage time (e.g. 904 -> 90+4, 1202 -> 120+2)."""
    if is_before_match_minute(minuto):
        return before_match_label
    if is_half_time_minute(minuto):
        return half_time_label
    if is_penalty_shootout_minute(minuto):
        return penalty_shootout_label
    if _is_missing_num(minuto) or is_after_match_minute(minuto):
        return after_match_label
    assert minuto is not None
    m_str = _num_str(minuto)
    if minuto > 140 and len(m_str) >= 3:
        base, added = _split_stoppage_minute(m_str)
        return f"{base}+{added}"
    return m_str


def calcular_minuto_sort(minuto: float | None, *, duracion_partido: float = 90.0) -> float:
    """Return a chronological sort key for a match minute (e.g. 904 -> 90.004, 1202 -> 120.002)."""
    if is_before_match_minute(minuto):
        return -1.0
    if is_half_time_minute(minuto):
        return (float(duracion_partido) / 2.0) + 0.99
    if is_penalty_shootout_minute(minuto):
        return float(PENALTY_SHOOTOUT_MINUTE)
    if _is_missing_num(minuto) or is_after_match_minute(minuto):
        return float(AFTER_MATCH_MINUTE)
    assert minuto is not None
    m_str = _num_str(minuto)
    if minuto > 140 and len(m_str) >= 3:
        base, added = _split_stoppage_minute(m_str)
        return float(base) + float(added) / 1000.0
    return float(minuto)


def minuto_jugado_descanso(
    minuto: float | None,
    duracion_partido: float,
) -> int | float | None:
    """Normalize half-time substitution minute (half + 1 -> half)."""
    if _is_missing_num(minuto):
        return None
    medio = duracion_partido / 2
    if minuto == medio + 1:
        return int(medio) if isinstance(medio, float) and medio.is_integer() else medio
    return minuto
