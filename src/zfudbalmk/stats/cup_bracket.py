"""Cup round key inference for knockout brackets."""
from __future__ import annotations

import math
import re
from collections import Counter
from typing import Any

from ..dictionaries import ordenar_jornadas
from ..text.names import str_squish

_RE_NUMERIC_ROUND = re.compile(r"^\d+$")


def crear_mapa_claves_ronda_copa(partidos_comp: list[dict[str, Any]]) -> dict[str, str | None]:
    """Map raw cup round names to canonical bracket stages (final, sf, qf, r16)."""
    if not partidos_comp:
        return {}

    counts: Counter[str] = Counter()
    for p in partidos_comp:
        j = p.get("jornada")
        if j is None:
            continue
        js = str_squish(str(j))
        if js:
            counts[js] += 1

    if not counts:
        return {}

    # Match dplyr count(jornada) (C-locale sorted) -> order_idx = match(jornada, ordenar_jornadas(jornada))
    jornadas_c = sorted(counts.keys())
    jornadas_ordered = ordenar_jornadas(jornadas_c, descendente=False)
    n_list = [counts[j] for j in jornadas_ordered]
    m = len(jornadas_ordered)

    result: dict[str, str | None] = {}
    for i, j_name in enumerate(jornadas_ordered):
        if j_name == "0":
            result[j_name] = "cup_round_prelim"
            continue
        if not _RE_NUMERIC_ROUND.match(j_name):
            result[j_name] = None
            continue

        n_matches = n_list[i]
        has_later_single = any(n_list[k] == 1 for k in range(i + 1, m))
        if n_matches == 1:
            result[j_name] = "cup_round_1_2" if has_later_single else "cup_round_final"
            continue

        equipos_est = n_matches * 2
        cuadro_obj = 2 ** math.ceil(math.log2(equipos_est))
        if cuadro_obj >= 32:
            key = "cup_round_1_16"
        elif cuadro_obj >= 16:
            key = "cup_round_1_8"
        elif cuadro_obj >= 8:
            key = "cup_round_1_4"
        elif cuadro_obj >= 4:
            key = "cup_round_1_2"
        else:
            key = "cup_round_final"
        result[j_name] = key

    return result
