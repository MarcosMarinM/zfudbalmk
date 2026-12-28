"""Data structures produced by the main processing pipeline (Step 10)."""
from __future__ import annotations

from dataclasses import dataclass, field
from typing import Any

from ..dictionaries import Dictionaries
from ..overrides import OverridesBundle


@dataclass
class PipelineResult:
    """All master tables produced by R/10_data_processing.R (exact column parity)."""

    dictionaries: Dictionaries
    overrides: OverridesBundle
    # Normalized + override-patched raw match list (for Phase 4 match pages)
    resultados_exitosos: list[dict[str, Any]]
    partidos_df: list[dict[str, Any]]
    apariciones_df: list[dict[str, Any]]
    goles_df_unificado: list[dict[str, Any]]
    tarjetas_df_unificado: list[dict[str, Any]]
    penales_df_unificado: list[dict[str, Any]]
    arbitros_df: list[dict[str, Any]]
    estadios_df: list[dict[str, Any]]
    staff_df: list[dict[str, Any]]
    id_mapping_heuristic: list[dict[str, Any]]
    posiciones_procesadas_df: list[dict[str, Any]]
    entidades_maestro_df: list[dict[str, Any]]
    competiciones_unicas_df: list[dict[str, Any]]
    sanciones_clubes_df: list[dict[str, Any]]
    partidos_firmas_actuales: dict[str, str]
    staff_reversed_stale_slugs: list[str]
    dob_split_player_ids: set[str] = field(default_factory=set)
