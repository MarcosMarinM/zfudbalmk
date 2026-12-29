"""Data processing pipeline for matches, lineups, events, and ADE disambiguation."""
from __future__ import annotations

from .models import PipelineResult
from .runner import run_pipeline, run_pipeline_from_matches

__all__ = [
    "PipelineResult",
    "run_pipeline",
    "run_pipeline_from_matches",
]
