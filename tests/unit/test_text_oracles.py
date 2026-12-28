"""Oracle tests verifying 100% parity for clock and text utilities against R golden oracles."""
from __future__ import annotations

import json
from pathlib import Path

import pytest

from zfudbalmk.clock import Clock, obtener_temporada_actual
from zfudbalmk.text import (
    calcular_minuto_sort,
    cyr_to_lat_diacritics,
    formatear_minuto_partido,
    generar_id_seguro,
    generar_terminos_busqueda,
    is_latin,
    latin_to_cyrillic_pipeline,
    minuto_jugado_descanso,
    reordenar_nombre_idempotente,
    sort_mk,
)

REPO_ROOT = Path(__file__).resolve().parents[2]
ORACLES_DIR = REPO_ROOT / "golden" / "oracles"
GOLDEN_DATA_DIR = REPO_ROOT / "golden" / "data"


def _read_jsonl(path: Path) -> list[dict]:
    with path.open("r", encoding="utf-8") as fh:
        return [json.loads(line) for line in fh if line.strip()]


_SKIP_NO_ORACLES = pytest.mark.skipif(not ORACLES_DIR.exists(), reason="R golden oracles not present")


@pytest.mark.parity
@_SKIP_NO_ORACLES
def test_generar_id_seguro_oracle() -> None:
    mapa_lat = json.loads((GOLDEN_DATA_DIR / "mapa_nombres_latinos.json").read_text(encoding="utf-8"))
    rows = _read_jsonl(ORACLES_DIR / "generar_id_seguro.jsonl")
    assert len(rows) == 4855
    diffs = []
    for r in rows:
        got = generar_id_seguro(r["input"], mapa_lat)
        if got != r["output"]:
            diffs.append((r["input"], r["output"], got))
    assert diffs == [], f"{len(diffs)} diffs, first 10: {diffs[:10]}"


@pytest.mark.parity
@_SKIP_NO_ORACLES
def test_latin_to_cyrillic_pipeline_oracle() -> None:
    rows = _read_jsonl(ORACLES_DIR / "latin_to_cyrillic.jsonl")
    assert len(rows) == 4942
    diffs_is = []
    diffs_out = []
    for r in rows:
        inp = r["input"]
        if is_latin(inp) != r["is_latin"]:
            diffs_is.append((inp, r["is_latin"], is_latin(inp)))
        got = latin_to_cyrillic_pipeline(inp)
        if got != r["out_10"]:
            diffs_out.append((inp, r["out_10"], got))
    assert diffs_is == [], f"{len(diffs_is)} is_latin diffs, first 10: {diffs_is[:10]}"
    assert diffs_out == [], f"{len(diffs_out)} out_10 diffs, first 10: {diffs_out[:10]}"


@pytest.mark.parity
@_SKIP_NO_ORACLES
def test_generar_terminos_busqueda_oracle() -> None:
    rows = _read_jsonl(ORACLES_DIR / "generar_terminos_busqueda.jsonl")
    assert len(rows) == 9173
    diffs = []
    for r in rows:
        got = generar_terminos_busqueda(r["input"])
        if got != r["output"]:
            diffs.append((r["input"], r["output"], got))
    assert diffs == [], f"{len(diffs)} diffs, first 10: {diffs[:10]}"


@pytest.mark.parity
@_SKIP_NO_ORACLES
def test_cyr_to_lat_diacritics_oracle() -> None:
    rows = _read_jsonl(ORACLES_DIR / "cyr_to_lat_diacritics.jsonl")
    assert len(rows) == 4451
    diffs = []
    for r in rows:
        got = cyr_to_lat_diacritics(r["input"])
        if got != r["output"]:
            diffs.append((r["input"], r["output"], got))
    assert diffs == [], f"{len(diffs)} diffs, first 10: {diffs[:10]}"


@pytest.mark.parity
@_SKIP_NO_ORACLES
def test_minutes_oracle() -> None:
    rows = _read_jsonl(ORACLES_DIR / "minutes.jsonl")
    assert len(rows) == 117
    for r in rows:
        m = r["minuto"]
        assert formatear_minuto_partido(m) == r["formatted"], r
        assert calcular_minuto_sort(m) == pytest.approx(r["sort_val"]), r
        assert minuto_jugado_descanso(m, 60) == r["descanso_60"], r
        assert minuto_jugado_descanso(m, 80) == r["descanso_80"], r
        assert minuto_jugado_descanso(m, 90) == r["descanso_90"], r


@pytest.mark.parity
@_SKIP_NO_ORACLES
def test_mk_collation_oracle() -> None:
    data = json.loads((ORACLES_DIR / "mk_collation.json").read_text(encoding="utf-8"))
    for key in ("edges_sorted_mk", "clubs_sorted_mk", "players_sorted_mk"):
        expected = data[key]
        # Reverse before sorting to ensure sort actually works rather than preserving input order
        got = sort_mk(list(reversed(expected)))
        if got != expected:
            for i, (e, g) in enumerate(zip(expected, got, strict=True)):
                if e != g:
                    pytest.fail(f"{key} mismatch at index {i}: expected={e!r}, got={g!r}")


@pytest.mark.parity
@_SKIP_NO_ORACLES
def test_temporada_actual_oracle() -> None:
    rows = _read_jsonl(ORACLES_DIR / "temporada_actual.jsonl")
    assert len(rows) == 13
    for r in rows:
        clk = Clock.fixed(r["date"])
        assert clk.current_season() == r["season"], r
        assert obtener_temporada_actual(clk.today) == r["season"], r


def test_reordenar_nombre_idempotente_parity_bug_d9() -> None:
    assert reordenar_nombre_idempotente(None) is None
    assert reordenar_nombre_idempotente("Ангела") == "Ангела"
    assert reordenar_nombre_idempotente("Стојанова Ана") == "Ана Стојанова"
    # Multi-word: last token moves to front
    assert reordenar_nombre_idempotente("А Б В") == "В А Б"
