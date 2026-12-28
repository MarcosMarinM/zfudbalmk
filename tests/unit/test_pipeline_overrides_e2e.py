"""End-to-end tests verifying overrides precedence and manual correction business semantics."""
from __future__ import annotations

from typing import Any

from zfudbalmk.clock import Clock
from zfudbalmk.dictionaries import (
    CancelledMatchRule,
    Dictionaries,
    OfficialResultEntry,
    PenaltyResultEntry,
    SanctionEntry,
)
from zfudbalmk.overrides import (
    CardItem,
    CardKey,
    CardsOverride,
    GoalItem,
    GoalsOverride,
    LineupItem,
    LineupsOverride,
    LineupUpdate,
    ManualMatch,
    MatchFieldsPatch,
    MatchOverride,
    OverridesBundle,
    ScorePatch,
    SubstitutionItem,
    SubstitutionsOverride,
)
from zfudbalmk.pipeline import run_pipeline_from_matches
from zfudbalmk.stats import run_stats


def _empty_dicts(**overrides: Any) -> Dictionaries:
    base = {
        "idiomas_soportados": ["mk", "sq", "es", "en"],
        "textos": {"mk": {}, "sq": {}, "es": {}, "en": {}},
        "estilos_clasificacion": {},
        "mapa_categorias_competiciones": [],
        "mapeo_completo": [],
        "mapa_conversiones": {},
        "club_continuity": [],
        "person_links_exclude": [],
        "mapa_nombres_jugadoras_long": [],
        "name_corrections_wide": [],
        "mapa_nombres_entidades_long": [],
        "mapa_correcciones_entidades": {},
        "mapa_nombres_competiciones_long": [
            {"original_mk": "Прва ЖФЛ", "lang": "mk", "translated_name": "Прва лига"},
            {"original_mk": "Прва ЖФЛ", "lang": "en", "translated_name": "First League"},
            {"original_mk": "Прва ЖФЛ", "lang": "sq", "translated_name": "Liga e Parë"},
            {"original_mk": "Прва ЖФЛ", "lang": "es", "translated_name": "Primera Liga"},
        ],
        "mapa_competiciones_nombres": [("Прва ЖФЛ", "Прва лига")],
        "mapa_competiciones_nombres_lookup": {"прва жфл": "Прва лига"},
        "desambiguacion_competiciones": [],
        "mapa_traducciones_comp": {},
        "mapa_unificacion_id": [],
        "desambiguacion_homonimos": [],
        "mapa_traducciones_paises": [],
        "mapa_abreviaturas": [],
        "mapa_abreviaturas_long": [],
        "mapa_clubs_latin": [],
        "mapa_nombres_latinos": {},
        "mapa_roles_forzados": [],
        "mapa_ciudades_long": [],
        "jugadoras_bio_raw": [],
        "referee_notes": {},
        "cancelled_competition_ids": [],
        "official_results": [],
        "penalty_results": [],
        "cancelled_matches_ids": [],
        "cancelled_matches_rules": [],
        "sanciones_clubes": [],
        "rangos_ids": [],
    }
    base.update(overrides)
    return Dictionaries(**base)


def _sample_raw_match(
    mid: str,
    *,
    comp: str = "Прва ЖФЛ",
    season: str = "24/25",
    jornada: str = "1",
    fecha: str = "01.09.2024",
    local: str = "Љуботен",
    visitante: str = "Скопје 2014",
    gl: float | None = 1.0,
    gv: float | None = 1.0,
    es_programado: bool = False,
) -> dict[str, Any]:
    # Note: raw FFM names are stored in "Lastname Firstname" order before Step 10.0.4 reversal
    return {
        "id_partido": mid,
        "record_shape": "standard",
        "partido_info": {
            "id_partido": mid,
            "competicion_nombre": comp,
            "competicion_temporada": season,
            "jornada": jornada,
            "fecha": fecha,
            "hora": "14:00",
            "local": local,
            "visitante": visitante,
            "goles_local": gl,
            "goles_visitante": gv,
            "penales_local": None,
            "penales_visitante": None,
            "es_resultado_oficial": False,
            "es_cancelado": None,
            "es_programado": es_programado,
            "estadio": "Стадион А",
        },
        "estadio": "Стадион А",
        "alineacion_local": [
            {"dorsal": 1, "nombre": "Иванова Марија", "nombre_latin": None, "es_portera": True, "es_capitana": False, "tipo": "Titular"},
            {"dorsal": 9, "nombre": "Петровска Ана", "nombre_latin": None, "es_portera": False, "es_capitana": True, "tipo": "Titular"},
            {"dorsal": 18, "nombre": "Стојанова Сара", "nombre_latin": None, "es_portera": False, "es_capitana": False, "tipo": "Suplente"},
        ],
        "alineacion_visitante": [
            {"dorsal": 1, "nombre": "Николова Елена", "nombre_latin": None, "es_portera": True, "es_capitana": False, "tipo": "Titular"},
            {"dorsal": 10, "nombre": "Бошковска Јана", "nombre_latin": None, "es_portera": False, "es_capitana": False, "tipo": "Titular"},
        ],
        "goles": [
            {"id_partido": mid, "jugadora": "Петровска Ана", "equipo_jugadora": local, "equipo_acreditado": local, "minuto": 20, "dorsal": 9, "tipo": "Normal"},
            {"id_partido": mid, "jugadora": "Бошковска Јана", "equipo_jugadora": visitante, "equipo_acreditado": visitante, "minuto": 55, "dorsal": 10, "tipo": "Normal"},
        ],
        "tarjetas": [
            {"id_partido": mid, "jugadora": "Бошковска Јана", "equipo": visitante, "dorsal": 10, "minuto": 40, "tipo": "Amarilla", "motivo": None},
        ],
        "penales": [],
        "cambios_local": [],
        "cambios_visitante": [],
        "oficiales_delegacion": [{"rol": "Главен судија", "nombre": "Стојановски Филип"}],
        "staff_local": [{"rol": "head_coach", "nombre": "Митревски Горан"}],
        "staff_visitante": [],
    }


def test_match_override_patch_and_manual_match_applied_above_normalization() -> None:
    raw = [_sample_raw_match("5001")]
    dicts = _empty_dicts(
        mapa_conversiones={"ана петровска": "SHOULD NOT TOUCH OVERRIDE"},
    )
    ov = OverridesBundle(
        match_overrides={
            "5001": MatchOverride(
                schema=1,
                id_partido=5001,
                reason="Fix scorer, stoppage-time minute, card removal, sub, and stadium",
                match=MatchFieldsPatch(estadio="Нов Стадион"),
                score=ScorePatch(goles_local=2, goles_visitante=1),
                goals=GoalsOverride(
                    mode="replace",
                    items=[
                        GoalItem(side="L", jugadora="Ана Петровска", minuto="34", dorsal=9, tipo="Normal"),
                        GoalItem(side="L", jugadora="Сара Стојанова", minuto="90+2", dorsal=18, tipo="Normal"),
                        GoalItem(side="V", jugadora="Јана Бошковска", minuto="55", dorsal=10, tipo="Normal"),
                    ],
                ),
                cards=CardsOverride(
                    mode="patch",
                    remove=[CardKey(side="V", dorsal=10, minuto="40")],
                    add=[CardItem(side="L", jugadora="Ана Петровска", minuto="70", dorsal=9, tipo="Amarilla")],
                ),
                lineups=LineupsOverride(
                    mode="patch",
                    update=[LineupUpdate(side="L", dorsal=9, es_capitana=False)],
                ),
                substitutions=SubstitutionsOverride(
                    mode="replace",
                    items=[
                        SubstitutionItem(
                            side="L",
                            minuto="60",
                            sale_dorsal=9,
                            sale_nombre="Ана Петровска",
                            entra_dorsal=18,
                            entra_nombre="Сара Стојанова",
                        )
                    ],
                ),
            )
        },
        manual_matches={
            "900000001": ManualMatch(
                schema=1,
                id_partido=900000001,
                reason="Manual match missing from FFM Comet",
                competicion_nombre="Прва ЖФЛ",
                competicion_temporada="24/25",
                jornada="2",
                fecha="08.09.2024",
                hora="15:00",
                estadio="Градски Стадион",
                local="Скопје 2014",
                visitante="Љуботен",
                goles_local=0,
                goles_visitante=1,
                lineups=[
                    LineupItem(side="L", nombre="Елена Николова", dorsal=1, rol="Titular", es_portera=True),
                    LineupItem(side="V", nombre="Ана Петровска", dorsal=9, rol="Titular"),
                ],
                goals=[GoalItem(side="V", jugadora="Ана Петровска", minuto="88", dorsal=9, tipo="Normal")],
            )
        },
    )

    pipe = run_pipeline_from_matches(raw, dicts, ov)
    stats = run_stats(pipe, Clock.fixed("2026-12-28"))

    # Match 5001 patched cleanly (visible names NOT reversed again or mutated by conversions)
    p5001 = next(p for p in pipe.partidos_df if p["id_partido"] == "5001")
    assert p5001["goles_local"] == 2.0
    assert p5001["goles_visitante"] == 1.0
    assert p5001["estadio"] == "Нов Стадион"

    g5001 = [g for g in pipe.goles_df_unificado if g["id_partido"] == "5001"]
    assert [(g["jugadora"], g["minuto"]) for g in g5001] == [
        ("Ана Петровска", 34),
        ("Сара Стојанова", 902),
        ("Јана Бошковска", 55),
    ]

    # Card patch: visitor card removed, local card added
    t5001 = [t for t in pipe.tarjetas_df_unificado if t["id_partido"] == "5001"]
    assert len(t5001) == 1
    assert t5001[0]["jugadora"] == "Ана Петровска" and t5001[0]["minuto"] == 70

    # Substitution patch reflected in minutes math (60' out -> 60 mins; 60' in -> 30 mins)
    ap5001 = {a["nombre"]: a for a in pipe.apariciones_df if a["id_partido"] == "5001"}
    assert ap5001["Ана Петровска"]["minutos_jugados"] == 60.0
    assert ap5001["Ана Петровска"]["es_capitana"] is False
    assert ap5001["Сара Стојанова"]["minutos_jugados"] == 30.0

    # Manual match 900000001 included in matches, scorers, and standings (Љуботен 2 wins = 6 pts)
    assert any(p["id_partido"] == "900000001" for p in pipe.partidos_df)
    st_ljuboten = next(r for r in stats.stats_clasificacion_por_comp_df if r["team"] == "Љуботен")
    assert st_ljuboten["P"] == 2 and st_ljuboten["Pts"] == 6
    sc_ana = next(r for r in stats.stats_goleadoras_por_comp_df if r["id"] == "ana_petrovska")
    assert sc_ana["Goals"] == 2


def test_official_vs_penalty_results_semantics_and_cancelled_competition() -> None:
    m_official = _sample_raw_match("6001", jornada="1", fecha="01.09.2024", gl=1.0, gv=1.0, es_programado=True)
    m_penalty = _sample_raw_match(
        "6002",
        comp="КУП на РМ за Жени",
        jornada="1",
        fecha="08.09.2024",
        gl=1.0,
        gv=1.0,
    )
    dicts = _empty_dicts(
        official_results=[OfficialResultEntry(id_partido="6001", goles_local=3.0, goles_visitante=0.0)],
        penalty_results=[
            PenaltyResultEntry(
                id_partido="6002",
                goles_local=2.0,
                goles_visitante=2.0,
                penales_local=4,
                penales_visitante=5,
            )
        ],
        cancelled_competition_ids=["prva_liga_24_25"],
        sanciones_clubes=[
            SanctionEntry(
                competicion_nombre="Прва лига",
                competicion_temporada="24/25",
                equipo="Љуботен",
                puntos_deducidos=2.0,
                motivo="Test sanction",
            )
        ],
    )

    pipe = run_pipeline_from_matches([m_official, m_penalty], dicts)
    stats = run_stats(pipe, Clock.fixed("2026-12-28"))

    # Official result 6001: es_resultado_oficial=True, es_programado=False, individual stats EXCLUDED!
    p6001 = next(p for p in pipe.partidos_df if p["id_partido"] == "6001")
    assert p6001["es_resultado_oficial"] is True
    assert p6001["es_programado"] is False
    assert p6001["goles_local"] == 3.0 and p6001["goles_visitante"] == 0.0
    assert [a for a in pipe.apariciones_df if a["id_partido"] == "6001"] == []
    assert [g for g in pipe.goles_df_unificado if g["id_partido"] == "6001"] == []
    assert [t for t in pipe.tarjetas_df_unificado if t["id_partido"] == "6001"] == []

    # Penalty result 6002: es_resultado_oficial=False, penalties overridden, individual stats PRESERVED!
    p6002 = next(p for p in pipe.partidos_df if p["id_partido"] == "6002")
    assert p6002["es_resultado_oficial"] is False
    assert p6002["goles_local"] == 2.0 and p6002["goles_visitante"] == 2.0
    assert p6002["penales_local"] == 4 and p6002["penales_visitante"] == 5
    assert len([a for a in pipe.apariciones_df if a["id_partido"] == "6002"]) == 5
    assert len([g for g in pipe.goles_df_unificado if g["id_partido"] == "6002"]) == 2
    assert len([t for t in pipe.tarjetas_df_unificado if t["id_partido"] == "6002"]) == 1

    # Cup champion resolved by penalties (visitante Скопје 2014 wins 5-4)
    ch_cup = next(c for c in stats.champions if c["competicion_nombre"] == "КУП на РМ за Жени")
    assert ch_cup["team"] == "Скопје 2014"

    # Cancelled competition keeps standings (with sanction deducted: 3 - 2 = 1 pt) but clears champion!
    st_lj = next(r for r in stats.stats_clasificacion_por_comp_df if r["team"] == "Љуботен")
    assert st_lj["Pts"] == 1.0 and st_lj["puntos_deducidos"] == 2.0
    ch_league = next(c for c in stats.champions if c["competicion_id"] == "prva_liga_24_25")
    assert ch_league["team"] is None
    assert ch_league["status_key"] == "archive_abandoned_label"
    assert not any(h["trophy_type"] == "prva" for h in stats.rec_honours_raw)


def test_cancelled_matches_placeholders_odd_league_and_mutual_dedup() -> None:
    # 3-team odd league (3 rounds per half, total 6 rounds): Team A vs Team B in R1, Team A bye in R2, Team A vs Team C in R3
    # Both Team A and Team B withdraw from round 4 -> mutual R4 placeholder (B vs A) must NOT duplicate, and bye round R5 skipped!
    raw = [
        _sample_raw_match("7001", jornada="1", fecha="01.09.2024", local="Тим А", visitante="Тим Б"),
        _sample_raw_match("7002", jornada="2", fecha="08.09.2024", local="Тим Б", visitante="Тим Ц"),
        _sample_raw_match("7003", jornada="3", fecha="15.09.2024", local="Тим Ц", visitante="Тим А"),
        _sample_raw_match("7004", jornada="5", fecha="29.09.2024", local="Тим Ц", visitante="Тим Б"),
        _sample_raw_match("7005", jornada="6", fecha="06.10.2024", local="Тим А", visitante="Тим Ц"),
    ]
    dicts = _empty_dicts(
        cancelled_matches_rules=[
            CancelledMatchRule(club="Тим А", competicion="Прва ЖФЛ 24/25", jornada_inicio=4),
            CancelledMatchRule(club="Тим Б", competicion="Прва ЖФЛ 24/25", jornada_inicio=4),
        ]
    )
    pipe = run_pipeline_from_matches(raw, dicts)
    placeholders = [p for p in pipe.partidos_df if p["id_partido"] is None]
    # Only round 4 (Тим Б vs Тим А) should be generated once (R5 is bye for A & exists for B, R6 already exists for A & is bye for B)
    assert len(placeholders) == 1
    assert placeholders[0]["jornada"] == "4"
    assert placeholders[0]["local"] == "Тим Б"
    assert placeholders[0]["visitante"] == "Тим А"
    assert placeholders[0]["es_cancelado"] is True
    assert placeholders[0]["es_retirado"] is True


def test_staff_doctor_titles_reversed_conv_and_empty_stadium() -> None:
    m = _sample_raw_match("8001")
    m["estadio"] = ","
    m["partido_info"]["estadio"] = ","
    m["staff_local"] = [
        {"rol": "doctor", "nombre": "Др. Милан Гудев"},
        {"rol": "doctor", "nombre": "Др.лазе Митев"},
        {"rol": "doctor", "nombre": "Манасиев Д-Р. Оливер"},
        {"rol": "security_commissioner", "nombre": "Свр Битола"},
        {"rol": "club_representative", "nombre": "Злате Ѓоргиевски"},
    ]
    m["staff_visitante"] = [
        {"rol": "doctor", "nombre": "Др. Тодоровдки ?Горан"},
    ]
    dicts = _empty_dicts(
        mapa_conversiones={
            "ѓоргиевски злате": "Ѓорѓиевски Злате",
            "тодоровдки горан": "Тодоровски Горан",
        }
    )
    pipe = run_pipeline_from_matches([m], dicts)
    est = next(e for e in pipe.estadios_df if e["id_partido"] == "8001")
    assert est["estadio"] is None

    staff_names = {s["nombre"] for s in pipe.staff_df if s["id_partido"] == "8001"}
    assert staff_names == {
        "Милан Гудев",
        "Лазе Митев",
        "Оливер Манасиев",
        "Злате Ѓорѓиевски",
        "Горан Тодоровски",
    }
