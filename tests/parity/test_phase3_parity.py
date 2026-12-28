"""Full Phase 3 parity suite verifying 0 differences against ALL R golden datasets and oracles."""
from __future__ import annotations

import json
import math
import time
from datetime import date
from pathlib import Path
from typing import Any

import pytest

from zfudbalmk.clock import Clock
from zfudbalmk.dictionaries import ordenar_jornadas
from zfudbalmk.pipeline import PipelineResult, run_pipeline
from zfudbalmk.stats import (
    StatsResult,
    crear_mapa_claves_ronda_copa,
    run_stats,
    seleccionar_jornada_por_defecto_hub,
)

REPO_ROOT = Path(__file__).resolve().parents[2]
DB_PATH = REPO_ROOT / "data" / "zfudbalmk.sqlite"
GOLDEN_DATA = REPO_ROOT / "golden" / "data"
GOLDEN_ORACLES = REPO_ROOT / "golden" / "oracles"
FIXED_CLOCK = Clock.fixed("2026-12-28T12:00:00+01:00")


def _read_jsonl(path: Path) -> list[dict[str, Any]]:
    if not path.exists():
        return []
    return [json.loads(line) for line in path.read_text(encoding="utf-8").splitlines() if line.strip()]


def _norm_val(v: Any) -> Any:
    if isinstance(v, date):
        return v.isoformat()
    if isinstance(v, float) and v.is_integer():
        return int(v)
    return v


def _vals_equal(py_v: Any, gold_v: Any, *, allow_r_neg_inf_date: bool = False) -> bool:
    if allow_r_neg_inf_date and gold_v == "-Inf" and py_v is None:
        return True
    if (
        isinstance(py_v, (int, float))
        and isinstance(gold_v, (int, float))
        and not isinstance(py_v, bool)
        and not isinstance(gold_v, bool)
    ):
        return math.isclose(float(py_v), float(gold_v), rel_tol=1e-9, abs_tol=1e-9)
    return py_v == gold_v


def _assert_table_parity(
    name: str,
    py_rows: list[dict[str, Any]],
    *,
    allow_r_neg_inf_date: bool = False,
) -> None:
    gold_rows = _read_jsonl(GOLDEN_DATA / f"{name}.jsonl")
    assert len(py_rows) == len(gold_rows), f"{name}: len(py)={len(py_rows)} != len(gold)={len(gold_rows)}"
    for idx, (pr_raw, gr) in enumerate(zip(py_rows, gold_rows, strict=True)):
        pr = {k: _norm_val(v) for k, v in pr_raw.items()}
        assert set(pr.keys()) == set(gr.keys()), f"{name}[{idx}] columns differ: {set(pr)^set(gr)}"
        for k, gv in gr.items():
            pv = pr[k]
            if not _vals_equal(pv, gv, allow_r_neg_inf_date=(allow_r_neg_inf_date and k == "last_match_date")):
                pytest.fail(f"{name}[{idx}].{k}: py={pv!r} != gold={gv!r}")


@pytest.fixture(scope="module")
def full_run() -> tuple[PipelineResult, StatsResult, float]:
    t0 = time.perf_counter()
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    stats = run_stats(pipe, FIXED_CLOCK)
    elapsed = time.perf_counter() - t0
    return pipe, stats, elapsed


@pytest.mark.parity
def test_phase3_runtime_budget(full_run: tuple[PipelineResult, StatsResult, float]) -> None:
    _, _, elapsed = full_run
    # Puerta F3 performance gate: full SQLite load + dicts + Step 10 + ADE + Step 11 <= 8.0s (R baseline: 550.4s)
    assert elapsed <= 8.0, f"Phase 3 end-to-end took {elapsed:.3f}s (budget <= 8.0s)"


@pytest.mark.parity
@pytest.mark.parametrize(
    "table_name",
    [
        "partidos_df",
        "id_mapping_heuristic",
        "apariciones_df",
        "goles_df_unificado",
        "tarjetas_df_unificado",
        "arbitros_df",
        "estadios_df",
        "staff_df",
        "posiciones_procesadas_df",
        "entidades_maestro_df",
        "competiciones_unicas_df",
        "sanciones_clubes_df",
    ],
)
def test_step10_tables_parity(
    full_run: tuple[PipelineResult, StatsResult, float],
    table_name: str,
) -> None:
    pipe, _, _ = full_run
    _assert_table_parity(table_name, getattr(pipe, table_name))


@pytest.mark.parity
def test_step10_firmas_and_stale_slugs_parity(
    full_run: tuple[PipelineResult, StatsResult, float],
) -> None:
    pipe, _, _ = full_run
    g_firmas = json.loads((GOLDEN_DATA / "partidos_firmas_actuales.json").read_text(encoding="utf-8"))
    assert pipe.partidos_firmas_actuales == g_firmas

    g_stale = json.loads((GOLDEN_DATA / "staff_reversed_stale_slugs.json").read_text(encoding="utf-8"))
    assert pipe.staff_reversed_stale_slugs == g_stale


@pytest.mark.parity
@pytest.mark.parametrize(
    ("table_name", "allow_neg_inf"),
    [
        ("jugadoras_stats_df", False),
        ("stats_clasificacion_por_comp_df", False),
        ("stats_forma_por_comp_df", False),
        ("forma_reciente_por_equipo_cat_df", False),
        ("stats_goleadoras_por_comp_df", False),
        ("stats_sanciones_por_comp_df", False),
        ("stats_porteras_por_comp_df", False),
        ("national_team_career_summary_df", False),
        ("national_team_career_by_category_df", False),
        ("career_summary_jugadoras_df", False),
        ("stats_equipos_por_temporada_df", True),
        ("stats_jugadoras_por_equipo_temporada_df", False),
        ("stats_arbitros_por_temporada_df", False),
        ("stats_staff_por_temporada_df", False),
        ("competiciones_archivo", False),
        ("champions", False),
        ("rec_partidos_base", False),
        ("rec_honours_raw", False),
    ],
)
def test_step11_and_records_tables_parity(
    full_run: tuple[PipelineResult, StatsResult, float],
    table_name: str,
    allow_neg_inf: bool,
) -> None:
    _, stats, _ = full_run
    _assert_table_parity(table_name, getattr(stats, table_name), allow_r_neg_inf_date=allow_neg_inf)


@pytest.mark.parity
def test_player_id_set_and_skip_lists_parity(
    full_run: tuple[PipelineResult, StatsResult, float],
) -> None:
    _, stats, _ = full_run
    g_players = _read_jsonl(GOLDEN_DATA / "jugadoras_stats_df.jsonl")
    assert {r["id"] for r in stats.jugadoras_stats_df} == {r["id"] for r in g_players}

    for attr in (
        "team_names_to_skip_mk",
        "player_ids_to_skip",
        "referee_ids_to_skip",
        "stadium_ids_to_skip",
        "staff_names_to_skip",
    ):
        gold_val = json.loads((GOLDEN_DATA / f"{attr}.json").read_text(encoding="utf-8"))
        assert getattr(stats, attr) == gold_val


@pytest.mark.parity
def test_records_streaks_parity(full_run: tuple[PipelineResult, StatsResult, float]) -> None:
    _, stats, _ = full_run
    g_streaks = json.loads((GOLDEN_DATA / "records_streaks.json").read_text(encoding="utf-8"))
    py_streaks = {
        sc: {
            mode: [{k: _norm_val(v) for k, v in r.items()} for r in rows]
            for mode, rows in modes.items()
        }
        for sc, modes in stats.records_streaks.items()
    }
    assert py_streaks == g_streaks


@pytest.mark.parity
def test_cup_rounds_oracle_parity(full_run: tuple[PipelineResult, StatsResult, float]) -> None:
    pipe, _, _ = full_run
    g_cups = json.loads((GOLDEN_ORACLES / "cup_rounds.json").read_text(encoding="utf-8"))
    assert len(g_cups) == 13
    for item in g_cups:
        pc = [
            p
            for p in pipe.partidos_df
            if p["competicion_nombre"] == item["competicion_nombre"]
            and p["competicion_temporada"] == item["competicion_temporada"]
        ]
        assert crear_mapa_claves_ronda_copa(pc) == item["mapa"], item["competicion_id"]


@pytest.mark.parity
def test_default_round_hub_oracle_parity(full_run: tuple[PipelineResult, StatsResult, float]) -> None:
    pipe, _, _ = full_run
    g_hub = _read_jsonl(GOLDEN_ORACLES / "default_round_hub.jsonl")
    assert len(g_hub) == 3039

    comp_by_cid = {
        c["competicion_id"]: (c["competicion_nombre"], c["competicion_temporada"])
        for c in pipe.competiciones_unicas_df
    }
    cache_by_cid: dict[str, tuple[list[dict[str, Any]], list[str]]] = {}
    for cid, (cn, ct) in comp_by_cid.items():
        pc = [
            p
            for p in pipe.partidos_df
            if p["competicion_nombre"] == cn and p["competicion_temporada"] == ct
        ]
        j_ord = ordenar_jornadas(
            list(dict.fromkeys(p["jornada"] for p in pc if p.get("jornada") is not None)),
            descendente=False,
        )
        cache_by_cid[cid] = (pc, j_ord)

    for r in g_hub:
        pc, j_ord = cache_by_cid[r["competicion_id"]]
        got = seleccionar_jornada_por_defecto_hub(
            pc,
            jornadas_comp=j_ord,
            fecha_ref_skopje=date.fromisoformat(r["fecha_ref"]),
        )
        assert got == r["default_round"], r
