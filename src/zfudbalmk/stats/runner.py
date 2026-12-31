"""Orchestrator for all Step 11 stats, archive, champions, and records datasets."""
from __future__ import annotations

from ..clock import Clock
from ..pipeline.models import PipelineResult
from .aggregations import (
    compute_comp_player_tables,
    compute_jugadoras_stats_df,
    compute_profile_summaries,
    compute_skip_lists,
    compute_standings_and_form,
)
from .champions import compute_archive_and_champions
from .models import StatsResult
from .records import (
    build_rec_honours_raw,
    build_rec_nt_partidos_base,
    build_rec_partidos_base,
    compute_all_records_streaks,
)


def run_stats(pipe: PipelineResult, clock: Clock | None = None) -> StatsResult:
    """Compute all Step 11 aggregated tables plus archive, champions, and records."""
    clk = clock if clock is not None else Clock.system()

    jugadoras_stats = compute_jugadoras_stats_df(pipe, clk)
    standings, forma_comp, forma_cat = compute_standings_and_form(pipe)
    scorers, sanctions, goalkeepers, _ = compute_comp_player_tables(pipe)
    (
        nt_summary,
        nt_by_cat,
        career_summary,
        equipos_temp,
        roster_temp,
        refs_temp,
        staff_temp,
    ) = compute_profile_summaries(pipe)
    teams_skip, players_skip, refs_skip, stadiums_skip, staff_skip = compute_skip_lists(pipe)

    competiciones_archivo, champions = compute_archive_and_champions(pipe, standings, clk)
    rec_partidos_base = build_rec_partidos_base(pipe)
    rec_nt_partidos_base = build_rec_nt_partidos_base(pipe)
    rec_honours_raw = build_rec_honours_raw(competiciones_archivo, champions, pipe)
    records_streaks = compute_all_records_streaks(rec_partidos_base, rec_nt_partidos_base)

    return StatsResult(
        jugadoras_stats_df=jugadoras_stats,
        stats_clasificacion_por_comp_df=standings,
        stats_forma_por_comp_df=forma_comp,
        forma_reciente_por_equipo_cat_df=forma_cat,
        stats_goleadoras_por_comp_df=scorers,
        stats_sanciones_por_comp_df=sanctions,
        stats_porteras_por_comp_df=goalkeepers,
        national_team_career_summary_df=nt_summary,
        national_team_career_by_category_df=nt_by_cat,
        career_summary_jugadoras_df=career_summary,
        stats_equipos_por_temporada_df=equipos_temp,
        stats_jugadoras_por_equipo_temporada_df=roster_temp,
        stats_arbitros_por_temporada_df=refs_temp,
        stats_staff_por_temporada_df=staff_temp,
        team_names_to_skip_mk=teams_skip,
        player_ids_to_skip=players_skip,
        referee_ids_to_skip=refs_skip,
        stadium_ids_to_skip=stadiums_skip,
        staff_names_to_skip=staff_skip,
        competiciones_archivo=competiciones_archivo,
        champions=champions,
        rec_partidos_base=rec_partidos_base,
        rec_nt_partidos_base=rec_nt_partidos_base,
        rec_honours_raw=rec_honours_raw,
        records_streaks=records_streaks,
    )
