"""Main pipeline runner orchestrating SQLite load -> normalize -> overrides -> ADE -> master tables."""
from __future__ import annotations

from pathlib import Path
from typing import Any

from ..ade import (
    apply_dob_eligibility_split,
    merge_private_player_bios,
    process_player_bio,
    run_ade_clustering,
)
from ..ade.id_resolution import EventIdResolver
from ..bio_store import ApprovedPlayerBio, load_private_bio_file
from ..db import Database
from ..dictionaries import Dictionaries, load_dictionaries
from ..overrides import OverridesBundle, load_overrides
from ..text.names import str_squish
from .competitions import (
    apply_competition_disambiguation_and_build_unique,
    compute_partidos_firmas,
    resolve_sanciones_clubes,
)
from .events_and_people import (
    build_arbitros_df,
    build_entidades_maestro_df,
    build_estadios_df,
    build_raw_events,
    build_staff_df,
    compute_minutes_and_attach,
    normalize_reversed_staff_names,
)
from .matches import build_partidos_df, merge_cup_preliminaries_into_main_cups
from .models import PipelineResult
from .normalize import normalize_raw_matches
from .overrides_apply import apply_overrides_to_matches


def run_pipeline_from_matches(
    raw_matches: list[dict[str, Any]],
    dicts: Dictionaries,
    overrides: OverridesBundle | None = None,
    private_bios: dict[str, ApprovedPlayerBio] | None = None,
) -> PipelineResult:
    """Run the complete Step 10 pipeline in memory from raw match dicts."""
    ov = overrides if overrides is not None else OverridesBundle()

    # Step 10.0: Normalize raw matches (Layer 2)
    matches = normalize_raw_matches(raw_matches, dicts)

    # Layers 3 & 4: Apply declarative match patches & manual matches
    matches = apply_overrides_to_matches(matches, ov)

    # Step 10.0.5: Fold preliminary Cup elimination rounds into that season's main Cup when present
    matches = merge_cup_preliminaries_into_main_cups(matches)

    # Steps 10.1.1 & 10.2: Master partidos_df (Layers 5, 6, 7 + comps_ffm + duration)
    partidos_df = build_partidos_df(matches, dicts)
    partidos_by_id: dict[str, dict[str, Any]] = {}
    for p in partidos_df:
        mid = p.get("id_partido")
        if mid is not None and mid not in partidos_by_id:
            partidos_by_id[mid] = p

    # Step 10.1.2: Exclusions for individual stats (cancelled / retired / official result)
    ids_excluidos_stats: set[str] = {
        str(p["id_partido"])
        for p in partidos_df
        if p.get("id_partido") is not None
        and (p.get("es_cancelado") is True or p.get("es_retirado") is True or p.get("es_resultado_oficial") is True)
    }

    goles_raw, tarjetas_raw, penales_raw = build_raw_events(
        matches, partidos_by_id, ids_excluidos_stats, dicts
    )
    arbitros_df = build_arbitros_df(matches, dicts)
    estadios_df = build_estadios_df(matches, partidos_by_id, dicts)
    staff_df = build_staff_df(matches, partidos_by_id, dicts)

    # Step 10.3: Raw appearances + ADE clustering
    apariciones_raw: list[dict[str, Any]] = []
    ade_row = 0
    for res in matches:
        pi = res.get("partido_info")
        if pi is None:
            continue
        mid = str(pi.get("id_partido"))
        if mid in ids_excluidos_stats:
            continue
        for lkey, team in (("alineacion_local", pi.get("local")), ("alineacion_visitante", pi.get("visitante"))):
            for row in res.get(lkey) or ():
                ade_row += 1
                nr = dict(row)
                nr["id_partido"] = mid
                nr["equipo"] = team
                nr["nombre"] = str_squish(nr.get("nombre"))
                nr[".ade_row"] = ade_row
                apariciones_raw.append(nr)

    id_mapping_heuristic, apariciones_ade = run_ade_clustering(
        apariciones_raw, partidos_by_id, dicts, private_bios=private_bios
    )

    # Step 10.3.5: DOB eligibility split
    apariciones_dob, dob_split_ids = apply_dob_eligibility_split(apariciones_ade, partidos_by_id, dicts)

    # Step 10.3.6: 5-level event ID resolution
    resolver = EventIdResolver(apariciones_dob, dicts)
    goles_df = resolver.resolve_events(goles_raw, team_col="equipo_jugadora")
    tarjetas_df = resolver.resolve_events(tarjetas_raw, team_col="equipo")
    penales_df = resolver.resolve_events(penales_raw, team_col="equipo")

    # Step 10.3.7: Minutes math + attach to appearances
    apariciones_df = compute_minutes_and_attach(
        matches, apariciones_dob, partidos_by_id, tarjetas_df, dicts
    )

    # Step 10.4: Player bio data + homonym-safe ADE reconciliation + private approved bios overlay
    posiciones_procesadas_df = process_player_bio(
        dicts,
        id_mapping_heuristic,
        apariciones=apariciones_dob,
        partidos_by_id=partidos_by_id,
    )
    if private_bios:
        posiciones_procesadas_df = merge_private_player_bios(
            posiciones_procesadas_df, private_bios, dicts
        )

    # Step 10.4.5: Staff reversed-name cleanup
    staff_df, staff_reversed_stale_slugs = normalize_reversed_staff_names(
        staff_df, apariciones_df, arbitros_df, dicts
    )

    # Step 10.5: Master entity translations table
    entidades_maestro_df = build_entidades_maestro_df(
        partidos_df, arbitros_df, estadios_df, staff_df, dicts
    )

    # Step 10.6: Competition disambiguation, unique competitions, nesting
    competiciones_unicas_df = apply_competition_disambiguation_and_build_unique(
        partidos_df, apariciones_df, estadios_df, dicts
    )

    # Step 10.7: Deterministic match signatures
    partidos_firmas_actuales = compute_partidos_firmas(
        partidos_df, estadios_df, apariciones_df, goles_df, tarjetas_df, arbitros_df
    )

    # Step 10.X: Resolved club sanctions
    sanciones_clubes_df = resolve_sanciones_clubes(competiciones_unicas_df, dicts)

    return PipelineResult(
        dictionaries=dicts,
        overrides=ov,
        resultados_exitosos=matches,
        partidos_df=partidos_df,
        apariciones_df=apariciones_df,
        goles_df_unificado=goles_df,
        tarjetas_df_unificado=tarjetas_df,
        penales_df_unificado=penales_df,
        arbitros_df=arbitros_df,
        estadios_df=estadios_df,
        staff_df=staff_df,
        id_mapping_heuristic=id_mapping_heuristic,
        posiciones_procesadas_df=posiciones_procesadas_df,
        entidades_maestro_df=entidades_maestro_df,
        competiciones_unicas_df=competiciones_unicas_df,
        sanciones_clubes_df=sanciones_clubes_df,
        partidos_firmas_actuales=partidos_firmas_actuales,
        staff_reversed_stale_slugs=staff_reversed_stale_slugs,
        dob_split_player_ids=dob_split_ids,
    )


def run_pipeline(
    db_path: Path,
    root_dir: Path,
    *,
    dictionaries: Dictionaries | None = None,
    overrides: OverridesBundle | None = None,
    overrides_dir: Path | None = None,
    private_bio_path: Path | None = None,
    private_bios: dict[str, ApprovedPlayerBio] | None = None,
) -> PipelineResult:
    """Load matches from SQLite (ordered by cache_ord) and run the complete Step 10 pipeline."""
    dicts = dictionaries if dictionaries is not None else load_dictionaries(root_dir)
    if overrides is not None:
        ov = overrides
    else:
        ov_dir = overrides_dir if overrides_dir is not None else (root_dir / "overrides")
        ov = load_overrides(ov_dir)
    pbios = private_bios if private_bios is not None else load_private_bio_file(private_bio_path)
    with Database(db_path, read_only=True) as db:
        raw_matches = list(db.iter_matches(order_by_cache_ord=True))
    return run_pipeline_from_matches(raw_matches, dicts, ov, private_bios=pbios)
