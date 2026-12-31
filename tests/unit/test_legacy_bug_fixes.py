"""Regression tests for legacy R bug fixes across pipeline, ADE, bio, and stats."""
from __future__ import annotations

from collections import Counter
from dataclasses import replace
from datetime import date
from pathlib import Path
from types import SimpleNamespace
from typing import Any

from zfudbalmk.ade.bio import process_player_bio
from zfudbalmk.ade.dob_split import apply_dob_eligibility_split
from zfudbalmk.ade.id_resolution import EventIdResolver
from zfudbalmk.clock import Clock
from zfudbalmk.dictionaries import Dictionaries, load_dictionaries
from zfudbalmk.pipeline import run_pipeline
from zfudbalmk.stats import run_stats
from zfudbalmk.stats.aggregations import compute_standings_and_form

REPO_ROOT = Path(__file__).resolve().parents[2]
DB_PATH = REPO_ROOT / "data" / "zfudbalmk.sqlite"
_BASE_DICTS = load_dictionaries(REPO_ROOT)


def _mock_dicts(**overrides: Any) -> Dictionaries:
    return replace(_BASE_DICTS, **overrides)


def test_dob_split_never_duplicates_rows_with_multiple_dobs() -> None:
    dicts = _mock_dicts(
        jugadoras_bio_raw=[
            {"First Name": "Mila", "Second Name": "Pavlovska", "Date Of Birth": "2008-01-21"},
            {"First Name": "Mila", "Second Name": "Pavlovska", "Date Of Birth": "2007-05-01"},
        ]
    )
    apariciones = [
        {"id": "mila_pavlovska", "id_partido": "1", "nombre": "Мила Павловска", "equipo": "Речица"},
        {"id": "mila_pavlovska", "id_partido": "2", "nombre": "Мила Павловска", "equipo": "Речица"},
    ]
    partidos_by_id = {
        "1": {"dob_from": date(2007, 1, 1), "dob_to": date(2009, 12, 31)},
        "2": {"dob_from": None, "dob_to": None},
    }
    out, split_ids = apply_dob_eligibility_split(apariciones, partidos_by_id, dicts)
    assert len(out) == len(apariciones)
    assert split_ids == set()


def test_bio_homonym_isolation_assigns_only_unique_match() -> None:
    dicts = _mock_dicts(
        jugadoras_bio_raw=[
            {
                "First Name": "Sara",
                "Second Name": "Petkovska",
                "Date Of Birth": "2006-05-10",
                "Nationality Name": "North Macedonia",
                "City Of Birth Name": "Skopje",
                "GK": 20,
            },
            {
                "First Name": "Ana",
                "Second Name": "Bogatinova",
                "Date Of Birth": "2007-02-01",
                "Nationality Name": "North Macedonia",
                "City Of Birth Name": "Skopje",
                "SC": 20,
            },
        ]
    )
    id_map = [
        {"base_id": "sara_petkovska", "final_id": "sara_petkovska_1"},
        {"base_id": "sara_petkovska", "final_id": "sara_petkovska_2"},
        {"base_id": "ana_bogatinova", "final_id": "ana_bogatinova_1"},
        {"base_id": "ana_bogatinova", "final_id": "ana_bogatinova_2"},
    ]
    apariciones = [
        {"id": "sara_petkovska_1", "id_partido": "m1", "es_portera": True},
        {"id": "sara_petkovska_2", "id_partido": "m1", "es_portera": False},
        {"id": "ana_bogatinova_1", "id_partido": "m2", "es_portera": False},
        {"id": "ana_bogatinova_2", "id_partido": "m2", "es_portera": False},
    ]
    partidos_by_id = {
        "m1": {"fecha": "10.10.2024", "categoria": "Сениори", "dob_from": None, "dob_to": None},
        "m2": {"fecha": "10.10.2024", "categoria": "Сениори", "dob_from": None, "dob_to": None},
    }

    reconciled = process_player_bio(dicts, id_map, apariciones=apariciones, partidos_by_id=partidos_by_id)
    by_id = {r["id"]: r for r in reconciled}
    # GK signal uniquely assigns Sara's bio to sara_petkovska_1, not sara_petkovska_2
    assert "sara_petkovska_1" in by_id
    assert "sara_petkovska_2" not in by_id
    # Ambiguous outfield homonyms receive neither cloned bio
    assert "ana_bogatinova_1" not in by_id
    assert "ana_bogatinova_2" not in by_id


def test_event_id_resolver_never_duplicates_on_shared_dorsal() -> None:
    dicts = _mock_dicts()
    apariciones = [
        {"id": "lara_spasovska_1", "id_partido": "100", "nombre": "Лара Спасовска", "equipo": "Љуботен", "dorsal": 9},
        {"id": "iva_other", "id_partido": "100", "nombre": "Ива Друга", "equipo": "Љуботен", "dorsal": 9},
    ]
    events = [
        {"id_partido": "100", "jugadora": "Ива Друга", "equipo": "Љуботен", "dorsal": 9, "minuto": 15},
    ]
    resolved = EventIdResolver(apariciones, dicts).resolve_events(events, team_col="equipo")
    assert len(resolved) == 1
    assert resolved[0]["id"] == "iva_other"


def test_standings_official_draw_and_missing_score() -> None:
    pipe: Any = SimpleNamespace(
        dictionaries=_mock_dicts(sanciones_clubes=[]),
        sanciones_clubes_df=[],
        partidos_df=[
            {
                "id_partido": "1",
                "competicion_nombre": "Прва ЖФЛ",
                "competicion_temporada": "26/27",
                "local": "Клуб А",
                "visitante": "Клуб Б",
                "goles_local": 0.0,
                "goles_visitante": 0.0,
                "es_resultado_oficial": True,
                "es_cancelado": False,
                "es_retirado": False,
                "es_programado": False,
                "fecha": "01.10.2026",
                "hora": "14:00",
                "jornada": "1",
            },
            {
                "id_partido": "2",
                "competicion_nombre": "Прва ЖФЛ",
                "competicion_temporada": "26/27",
                "local": "Клуб А",
                "visitante": "Клуб Б",
                "goles_local": None,
                "goles_visitante": None,
                "es_resultado_oficial": False,
                "es_cancelado": False,
                "es_retirado": False,
                "es_programado": False,
                "fecha": "08.10.2026",
                "hora": "14:00",
                "jornada": "2",
            },
        ],
        competiciones_unicas_df=[
            {
                "competicion_id": "prva_26_27",
                "competicion_nombre": "Прва ЖФЛ",
                "competicion_temporada": "26/27",
            }
        ],
    )
    standings, form_comp, _ = compute_standings_and_form(pipe)
    by_team = {r["team"]: r for r in standings}
    # Official 0-0 draw gives 1 point and 1 draw each (NOT 3-0 home win), and missing-score match is ignored
    assert by_team["Клуб А"]["P"] == 1
    assert by_team["Клуб А"]["Pts"] == 1.0
    assert by_team["Клуб А"]["D"] == 1
    assert by_team["Клуб А"]["GF"] == 0.0
    assert by_team["Клуб Б"]["P"] == 1
    assert by_team["Клуб Б"]["Pts"] == 1.0
    assert by_team["Клуб Б"]["D"] == 1
    # Missing-score match also excluded from form chips
    assert len(form_comp) == 2


def test_live_pipeline_fixes_mila_aleyna_3word_names_and_dob_splits() -> None:
    dicts = load_dictionaries(REPO_ROOT)
    pipe = run_pipeline(DB_PATH, REPO_ROOT, dictionaries=dicts)
    stats = run_stats(pipe, Clock.fixed("2026-12-28T12:00:00+01:00"))

    # Zero duplicate player IDs in jugadoras_stats_df
    counts = Counter(r["id"] for r in stats.jugadoras_stats_df)
    assert all(v == 1 for v in counts.values())

    # Two distinct Milas: Mila Pavlovska (Rečica, 67 domestic apps) & Mila Pavloska (Ljuboten GK)
    p_by_id = {str(p["id_partido"]): p for p in pipe.partidos_df if p.get("id_partido") is not None}
    bio_by_id = {b["id"]: b for b in pipe.posiciones_procesadas_df}
    mila_v_apps = [
        a
        for a in pipe.apariciones_df
        if a["id"] == "mila_pavlovska"
        and not p_by_id.get(str(a.get("id_partido") or ""), {}).get("es_partido_seleccion")
    ]
    mila_s_apps = [
        a
        for a in pipe.apariciones_df
        if a["id"] == "mila_pavloska"
        and not p_by_id.get(str(a.get("id_partido") or ""), {}).get("es_partido_seleccion")
    ]
    assert len(mila_v_apps) == 67
    assert bio_by_id["mila_pavlovska"]["fecha_nacimiento"] == date(2008, 1, 21)
    assert bio_by_id["mila_pavlovska"]["ciudad_nacimiento"] == "Куманово"
    assert len(mila_s_apps) >= 100
    assert bio_by_id["mila_pavloska"]["fecha_nacimiento"] == date(2007, 5, 1)
    assert bio_by_id["mila_pavloska"]["ciudad_nacimiento"] == "Тетово"
    assert bio_by_id["mila_pavloska"]["primary_position"] == "GK"

    # Aleyna Yıldız slug + bio match
    assert "aleyna_yildiz" in bio_by_id
    assert bio_by_id["aleyna_yildiz"]["nacionalidad"] == "Türkiye"
    assert all(a["id"] != "aleyna_yldz" for a in pipe.apariciones_df)

    # Fixed 3-word names
    player_names = {a["nombre"] for a in pipe.apariciones_df}
    assert "Ана Марија Здравковска" in player_names
    assert "Ана Марија Стојановска" in player_names
    assert "Ана Марија Цветаноска" in player_names
    assert "Симона Јована Марковска" in player_names
    assert "Киара Викторија Горгиоски" in player_names
    assert "Јана Љуба Зврлевска" in player_names
    assert "Марија Здравковска Ана" not in player_names

    # No literal fallback or double spaces in vid_natprevaruvanje
    for p in pipe.partidos_df:
        vid = p.get("vid_natprevaruvanje")
        if vid is not None:
            assert vid != "vid_natprevaruvanje"
            assert "  " not in vid

    # 18/19 and Cup 14-year-old false DOB splits eliminated; 5 verified intergenerational pairs cleanly split
    assert len(pipe.dob_split_player_ids) <= 30
    assert "aleksandra_ristevska_2" not in pipe.dob_split_player_ids
    assert "nikica_trendova_2" not in pipe.dob_split_player_ids

    for base, dob_young, city_young, dob_old, city_old in (
        ("elena_naumoska", date(2010, 6, 2), "Битола", date(1994, 4, 6), "Прилеп"),
        ("eleonora_nikolovska", date(2006, 5, 14), "Делчево", date(1998, 2, 1), "Куманово"),
        ("teodora_dimitrovska", date(2007, 2, 19), "Велес", date(1997, 8, 30), "Битола"),
        ("gabriela_atanasovska", date(2008, 9, 30), "Скопје", date(1999, 7, 20), "Делчево"),
        ("simona_tasevska", date(2007, 9, 5), "Скопје", date(2000, 4, 24), "Битола"),
    ):
        assert bio_by_id[base]["fecha_nacimiento"] == dob_young
        assert bio_by_id[base]["ciudad_nacimiento"] == city_young
        assert bio_by_id[f"{base}_2"]["fecha_nacimiento"] == dob_old
        assert bio_by_id[f"{base}_2"]["ciudad_nacimiento"] == city_old

    # Teodora Dimitrovska (1997) links bidirectionally to staff, while 2007 homonym does not
    from zfudbalmk.site.context import SiteContext
    from zfudbalmk.site.helpers import render_person_role_links

    ctx = SiteContext(
        pipe=pipe,
        stats=stats,
        clock=Clock.fixed("2026-12-30T15:00:00+01:00"),
        logos_existentes_slugs=set(),
        logos_64_existentes=set(),
    )
    assert "../staff/teodora_dimitrovska.html" in render_person_role_links(
        ctx, "Теодора Димитровска", "player", "..", current_slug="teodora_dimitrovska_2"
    )
    assert (
        render_person_role_links(
            ctx, "Теодора Димитровска", "player", "..", current_slug="teodora_dimitrovska"
        )
        == ""
    )
    assert "../igracki/teodora_dimitrovska_2.html" in render_person_role_links(
        ctx, "Теодора Димитровска", "staff", ".."
    )

    # Жфк Чашка 2023 conversion ensures matches 7070333 & 7070339 attribute Čaška's goals cleanly
    for mid in ("7070333", "7070339"):
        m_goals = [g for g in pipe.goles_df_unificado if str(g.get("id_partido")) == mid]
        assert any(g.get("equipo_acreditado") == "Чашка" for g in m_goals), f"Missing Чашка goal in {mid}"
        assert all(g.get("equipo_acreditado") != "Жфк Чашка 2023" for g in m_goals)
