"""Dataclasses for Step 11 aggregated stats, champions, archive, and records."""
from __future__ import annotations

from dataclasses import dataclass, field
from typing import Any


@dataclass
class StatsResult:
    """All aggregated datasets, archive tables, champions, and records."""

    jugadoras_stats_df: list[dict[str, Any]]
    stats_clasificacion_por_comp_df: list[dict[str, Any]]
    stats_forma_por_comp_df: list[dict[str, Any]]
    forma_reciente_por_equipo_cat_df: list[dict[str, Any]]
    stats_goleadoras_por_comp_df: list[dict[str, Any]]
    stats_sanciones_por_comp_df: list[dict[str, Any]]
    stats_porteras_por_comp_df: list[dict[str, Any]]
    national_team_career_summary_df: list[dict[str, Any]]
    national_team_career_by_category_df: list[dict[str, Any]]
    career_summary_jugadoras_df: list[dict[str, Any]]
    stats_equipos_por_temporada_df: list[dict[str, Any]]
    stats_jugadoras_por_equipo_temporada_df: list[dict[str, Any]]
    stats_arbitros_por_temporada_df: list[dict[str, Any]]
    stats_staff_por_temporada_df: list[dict[str, Any]]
    # Skip sets (national team exclusions, currently empty since es_partido_seleccion=False)
    team_names_to_skip_mk: list[str] = field(default_factory=list)
    player_ids_to_skip: list[str] = field(default_factory=list)
    referee_ids_to_skip: list[str] = field(default_factory=list)
    stadium_ids_to_skip: list[str] = field(default_factory=list)
    staff_names_to_skip: list[str] = field(default_factory=list)
    # Archive, champions & records
    competiciones_archivo: list[dict[str, Any]] = field(default_factory=list)
    champions: list[dict[str, Any]] = field(default_factory=list)
    rec_partidos_base: list[dict[str, Any]] = field(default_factory=list)
    rec_nt_partidos_base: list[dict[str, Any]] = field(default_factory=list)
    rec_honours_raw: list[dict[str, Any]] = field(default_factory=list)
    records_streaks: dict[str, dict[str, list[dict[str, Any]]]] = field(default_factory=dict)
