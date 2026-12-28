"""Unit and parity tests for dictionaries loaders, writers, club continuity, and competition helpers."""
from __future__ import annotations

import json
from pathlib import Path

import pytest

from zfudbalmk.dictionaries import (
    CancelledCompetitionsFile,
    CancelledMatchesFile,
    OfficialResultsFile,
    PenaltyResultsFile,
    RefereeNotesFile,
    SanctionsFile,
    aplicar_club_continuity_valor,
    generar_slug_club,
    load_dictionaries,
    normalizar_categoria_competicion,
    obtener_aliases_club,
    obtener_clave_categoria_partido,
    obtener_historial_nombres_club,
    ordenar_jornadas,
    resolver_club_canonico,
)

REPO_ROOT = Path(__file__).resolve().parents[2]
ORACLES_DIR = REPO_ROOT / "golden" / "oracles"
GOLDEN_DATA_DIR = REPO_ROOT / "golden" / "data"


def _read_jsonl(path: Path) -> list[dict]:
    with path.open("r", encoding="utf-8") as fh:
        return [json.loads(line) for line in fh if line.strip()]


@pytest.mark.parity
@pytest.mark.skipif(not GOLDEN_DATA_DIR.exists(), reason="R golden snapshot not present")
def test_dictionaries_parity_against_golden_data() -> None:
    dicts = load_dictionaries(REPO_ROOT)

    # 1. textos.json (translations.txt)
    golden_textos = json.loads((GOLDEN_DATA_DIR / "textos.json").read_text(encoding="utf-8"))
    assert set(dicts.textos.keys()) == set(golden_textos.keys())
    for lang, gmap in golden_textos.items():
        assert dicts.textos[lang] == gmap, f"textos mismatch for lang={lang}"

    # 2. mapa_nombres_latinos.json
    golden_lat = json.loads((GOLDEN_DATA_DIR / "mapa_nombres_latinos.json").read_text(encoding="utf-8"))
    assert dicts.mapa_nombres_latinos == golden_lat

    # 3. estilos_clasificacion_data.json
    golden_est = json.loads((GOLDEN_DATA_DIR / "estilos_clasificacion_data.json").read_text(encoding="utf-8"))
    py_est = {
        comp: {
            "reglas": [{"puesto": r.puesto, "color": r.color, "texto_key": r.texto_key} for r in st.reglas],
            "leyenda": [{"color": l.color, "texto_key": l.texto_key} for l in st.leyenda],
        }
        for comp, st in dicts.estilos_clasificacion.items()
    }
    assert py_est == golden_est

    # 4. mapeo_completo_df.jsonl
    golden_nat = _read_jsonl(GOLDEN_DATA_DIR / "mapeo_completo_df.jsonl")
    py_nat = [
        {
            "nombre_ingles": e.nombre_ingles,
            "codigo_iso": e.codigo_iso,
            "nombre_macedonio": e.nombre_macedonio,
            "clave_lower": e.clave_lower,
        }
        for e in dicts.mapeo_completo
    ]
    assert py_nat == golden_nat

    # 5. raw sanciones_clubes from sanctions.txt (display names resolved later in pipeline 10.X)
    assert len(dicts.sanciones_clubes) == 3
    assert dicts.sanciones_clubes[0].competicion_nombre == "Прва лига"
    assert dicts.sanciones_clubes[0].equipo == "Љуботен"
    assert dicts.sanciones_clubes[0].puntos_deducidos == 12.0


@pytest.mark.parity
@pytest.mark.skipif(not ORACLES_DIR.exists(), reason="R golden snapshot not present")
def test_club_continuity_oracles() -> None:
    dicts = load_dictionaries(REPO_ROOT)

    rows = _read_jsonl(ORACLES_DIR / "club_continuity.jsonl")
    assert len(rows) == 616
    for r in rows:
        got_after = aplicar_club_continuity_valor(r["club"], r["season"], dicts.club_continuity)
        got_canon = resolver_club_canonico(r["club"], dicts.club_continuity)
        got_slug = generar_slug_club(r["club"], dicts.club_continuity, dicts.mapa_nombres_latinos)
        assert got_after == r["after_continuity"], r
        assert got_canon == r["canonical"], r
        assert got_slug == r["slug"], r

    meta = json.loads((ORACLES_DIR / "club_continuity_meta.json").read_text(encoding="utf-8"))
    for entry in meta:
        canon = entry["canonical"]
        exp_aliases = entry["aliases"] if isinstance(entry["aliases"], list) else [entry["aliases"]]
        assert obtener_aliases_club(canon, dicts.club_continuity) == exp_aliases, canon
        assert obtener_historial_nombres_club(canon, dicts.club_continuity) == entry["history"], canon


@pytest.mark.parity
@pytest.mark.skipif(not ORACLES_DIR.exists(), reason="R golden snapshot not present")
def test_categories_and_ordenar_jornadas_oracles() -> None:
    rows = _read_jsonl(ORACLES_DIR / "categories.jsonl")
    assert len(rows) == 24
    for r in rows:
        assert normalizar_categoria_competicion(r["categoria"], r["competicion_nombre"]) == r["normalized"], r
        assert obtener_clave_categoria_partido(r["categoria"], r["competicion_nombre"]) == r["cat_key"], r

    oj = json.loads((ORACLES_DIR / "ordenar_jornadas.json").read_text(encoding="utf-8"))
    assert ordenar_jornadas(oj["input"], descendente=False) == oj["asc"]
    assert ordenar_jornadas(oj["input"], descendente=True) == oj["desc"]


@pytest.mark.parametrize(
    ("filename", "cls"),
    [
        ("official_results.txt", OfficialResultsFile),
        ("penalty_results.txt", PenaltyResultsFile),
        ("referee_notes.txt", RefereeNotesFile),
        ("cancelled_matches.txt", CancelledMatchesFile),
        ("cancelled_competitions.txt", CancelledCompetitionsFile),
        ("sanctions.txt", SanctionsFile),
    ],
)
def test_editable_dictionary_roundtrip_byte_for_byte(filename: str, cls: type, tmp_path: Path) -> None:
    src = REPO_ROOT / filename
    original_bytes = src.read_bytes()
    parsed = cls.read(src)
    dst = tmp_path / filename
    parsed.write(dst)
    assert dst.read_bytes() == original_bytes
