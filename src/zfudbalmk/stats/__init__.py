"""Aggregated statistics, champions, records, cup rounds, and hub default round."""
from __future__ import annotations

from .champions import compute_archive_and_champions, obtener_campeon_competicion
from .cup_bracket import crear_mapa_claves_ronda_copa
from .default_round import seleccionar_jornada_por_defecto_hub
from .models import StatsResult
from .records import (
    build_rec_honours_raw,
    build_rec_partidos_base,
    compute_all_records_streaks,
    rec_compute_streaks,
)
from .runner import run_stats

__all__ = [
    "StatsResult",
    "build_rec_honours_raw",
    "build_rec_partidos_base",
    "compute_all_records_streaks",
    "compute_archive_and_champions",
    "crear_mapa_claves_ronda_copa",
    "obtener_campeon_competicion",
    "rec_compute_streaks",
    "run_stats",
    "seleccionar_jornada_por_defecto_hub",
]
