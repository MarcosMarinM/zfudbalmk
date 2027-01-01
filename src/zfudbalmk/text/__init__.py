"""Text normalization, transliteration, slugs, collation and minute helpers."""
from __future__ import annotations

from .collation import mk_sort_key, sort_mk, uca_root_sort_key
from .minutes import (
    AFTER_MATCH_MINUTE,
    BEFORE_MATCH_MINUTE,
    HALF_TIME_MINUTE,
    PENALTY_SHOOTOUT_MINUTE,
    calcular_minuto_sort,
    formatear_minuto_partido,
    is_after_match_minute,
    is_before_match_minute,
    is_half_time_minute,
    is_penalty_shootout_minute,
    is_special_card_minute,
    minuto_jugado_descanso,
)
from .names import normalize_for_join, reordenar_nombre_idempotente, str_squish
from .search_terms import generar_terminos_busqueda
from .slug import MAP_ID_PLAIN, MAP_LATIN_DIACRITICS, generar_id_seguro
from .translit import (
    MAP_CYR_TO_LAT_DIACRITICS,
    cyr_to_lat_diacritics,
    icu_title_case,
    is_latin,
    latin_to_cyrillic_pipeline,
)

__all__ = [
    "AFTER_MATCH_MINUTE",
    "BEFORE_MATCH_MINUTE",
    "HALF_TIME_MINUTE",
    "MAP_CYR_TO_LAT_DIACRITICS",
    "MAP_ID_PLAIN",
    "MAP_LATIN_DIACRITICS",
    "PENALTY_SHOOTOUT_MINUTE",
    "calcular_minuto_sort",
    "cyr_to_lat_diacritics",
    "formatear_minuto_partido",
    "generar_id_seguro",
    "generar_terminos_busqueda",
    "icu_title_case",
    "is_after_match_minute",
    "is_before_match_minute",
    "is_half_time_minute",
    "is_latin",
    "is_penalty_shootout_minute",
    "is_special_card_minute",
    "latin_to_cyrillic_pipeline",
    "minuto_jugado_descanso",
    "mk_sort_key",
    "normalize_for_join",
    "reordenar_nombre_idempotente",
    "sort_mk",
    "str_squish",
    "uca_root_sort_key",
]
