"""Unit tests for dictionary loaders, round-trip writers, club continuity, and competition helpers."""
from __future__ import annotations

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


def test_load_dictionaries_core_invariants() -> None:
    dicts = load_dictionaries(REPO_ROOT)

    assert set(dicts.textos.keys()) == {"mk", "sq", "es", "en"}
    assert dicts.idiomas_soportados == ["mk", "sq", "es", "en"]

    # Name corrections include fixed Aleyna Yıldız and Nigerian players
    assert dicts.mapa_nombres_latinos.get("алејна јилдиз") == "Aleyna Yıldız"
    assert dicts.mapa_nombres_latinos.get("мерси идеби") == "Mercy Idebi"
    assert dicts.mapa_nombres_latinos.get("мери окоегуале") == "Merry Okoeguale"
    assert dicts.mapa_nombres_latinos.get("глори нмерегини") == "Glory Nmeregini"
    assert dicts.mapa_nombres_latinos.get("мартина олајде") == "Martina Olajide"

    assert len(dicts.estilos_clasificacion) >= 1
    assert len(dicts.mapeo_completo) >= 50
    assert len(dicts.sanciones_clubes) >= 3
    assert dicts.sanciones_clubes[0].equipo == "Љуботен"
    assert dicts.sanciones_clubes[0].puntos_deducidos == 12.0

    # comps_ffm.xlsx sanitation: no double spaces in vid_natprevaruvanje and no bogus dob_to >= season_start
    for entry in dicts.mapa_categorias_competiciones:
        if entry.vid_natprevaruvanje is not None:
            assert "  " not in entry.vid_natprevaruvanje
            assert entry.vid_natprevaruvanje != "vid_natprevaruvanje"
        if entry.dob_to is not None and entry.season_start is not None:
            assert entry.dob_to.year < entry.season_start


def test_club_continuity_rules() -> None:
    dicts = load_dictionaries(REPO_ROOT)

    assert resolver_club_canonico("Драгон", dicts.club_continuity) == "Скопје 2014"
    assert resolver_club_canonico("Тиверија", dicts.club_continuity) == "Брера Тиверија"
    assert resolver_club_canonico("Деспина", dicts.club_continuity) == "Цевитана"
    assert resolver_club_canonico("Прилеп", dicts.club_continuity) == "Цевитана"
    assert resolver_club_canonico("Тетова 2017", dicts.club_continuity) == "Шкендија"
    assert resolver_club_canonico("Конзули", dicts.club_continuity) == "Пелистер"

    assert aplicar_club_continuity_valor("Скопје 2014", "18/19", dicts.club_continuity) == "Драгон"
    assert aplicar_club_continuity_valor("Скопје 2014", "24/25", dicts.club_continuity) == "Скопје 2014"
    assert aplicar_club_continuity_valor("Брера Тиверија", "23/24", dicts.club_continuity) == "Тиверија"
    assert aplicar_club_continuity_valor("Брера Тиверија", "24/25", dicts.club_continuity) == "Брера Тиверија"

    assert generar_slug_club("Драгон", dicts.club_continuity, dicts.mapa_nombres_latinos) == "skopje_2014"
    assert "Драгон" in obtener_aliases_club("Скопје 2014", dicts.club_continuity)
    assert len(obtener_historial_nombres_club("Цевитана", dicts.club_continuity)) == 2


def test_categories_and_ordenar_jornadas() -> None:
    assert normalizar_categoria_competicion("Сениори", "Прва ЖФЛ") == "Сениори"
    assert normalizar_categoria_competicion("Младинци", "Младинска лига") == "Младинци"
    assert normalizar_categoria_competicion("Кадети", "Кадетска лига") == "Кадети"
    assert obtener_clave_categoria_partido("Сениори", "Прва ЖФЛ") == "category_senior"
    assert obtener_clave_categoria_partido("Младинци", "Младинска лига") == "category_youth"
    assert obtener_clave_categoria_partido("Кадети", "Кадетска лига") == "category_cadet"

    assert ordenar_jornadas(["10", "2", "1"], descendente=False) == ["1", "2", "10"]
    assert ordenar_jornadas(["10", "2", "1"], descendente=True) == ["10", "2", "1"]
    cup_asc = ordenar_jornadas(["Финале", "1/2 финале", "1/4 финале"], descendente=False)
    assert cup_asc == ["1/4 финале", "1/2 финале", "Финале"]
    assert ordenar_jornadas(["Финале", "1/2 финале", "1/4 финале"], descendente=True) == list(reversed(cup_asc))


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
