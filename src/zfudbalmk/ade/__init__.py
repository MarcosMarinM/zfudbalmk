"""Automated Disambiguation Engine (ADE): clustering, DOB split, event ID resolution, and bio."""
from __future__ import annotations

from .bio import process_player_bio
from .clustering import (
    calcular_gap_intervalos,
    es_categoria_mayor,
    es_categoria_menor,
    es_ventana_fichajes,
    get_umbral_conflicto,
    run_ade_clustering,
)
from .dob_split import apply_dob_eligibility_split
from .id_resolution import resolve_event_ids

__all__ = [
    "apply_dob_eligibility_split",
    "calcular_gap_intervalos",
    "es_categoria_mayor",
    "es_categoria_menor",
    "es_ventana_fichajes",
    "get_umbral_conflicto",
    "process_player_bio",
    "resolve_event_ids",
    "run_ade_clustering",
]
