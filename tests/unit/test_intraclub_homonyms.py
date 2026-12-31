"""Tests for intra-club homonym disambiguation (Conflict-Seeded Profile Clustering + DOB guard)."""

from __future__ import annotations

from collections import Counter
from datetime import date
from pathlib import Path

import pytest

from zfudbalmk.ade.clustering import run_ade_clustering
from zfudbalmk.bio_store import ApprovedPlayerBio
from zfudbalmk.dictionaries import load_dictionaries
from zfudbalmk.pipeline import run_pipeline

REPO_ROOT = Path(__file__).resolve().parents[2]
DB_PATH = REPO_ROOT / "data" / "zfudbalmk.sqlite"


@pytest.mark.skipif(not DB_PATH.exists(), reason="data/zfudbalmk.sqlite not available")
def test_lara_spasovska_and_all_intraclub_homonyms_cleanly_separated() -> None:
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    p_by_id = {str(p["id_partido"]): p for p in pipe.partidos_df if p.get("id_partido") is not None}

    lara_aps = [
        a
        for a in pipe.apariciones_df
        if a.get("nombre") == "Лара Спасовска"
        and not p_by_id.get(str(a.get("id_partido") or ""), {}).get("es_partido_seleccion")
    ]
    assert len(lara_aps) == 83

    by_id = Counter(str(a["id"]) for a in lara_aps)
    assert by_id == {"lara_spasovska_1": 53, "lara_spasovska_2": 30}

    # Zero same-match self-collisions on Lara Spasovska (or any intra-club homonym)
    seen_match_player: set[tuple[str, str]] = set()
    for a in lara_aps:
        pair = (str(a["id_partido"]), str(a["id"]))
        assert pair not in seen_match_player, f"Duplicate (match, player_id) collision: {pair}"
        seen_match_player.add(pair)

    # Verify lara_spasovska_1 (older, outfield starter #5 in youth & #23 in senior)
    l1 = [a for a in lara_aps if a["id"] == "lara_spasovska_1"]
    assert all(not bool(a.get("es_portera")) for a in l1)
    assert {int(a["dorsal"]) for a in l1} == {5, 23}
    # All Prva ŽFL appearances belong to lara_spasovska_1
    prva_ids = {
        str(a["id"])
        for a in lara_aps
        if "Прва" in str(p_by_id[str(a["id_partido"])].get("competicion_nombre") or "")
    }
    assert prva_ids == {"lara_spasovska_1"}
    # Kup 25/26 match 10265541 (dob <= 2011-10-08, #5) belongs to lara_spasovska_1
    kup25 = [a for a in lara_aps if str(a["id_partido"]) == "10265541"]
    assert len(kup25) == 1 and kup25[0]["id"] == "lara_spasovska_1"

    # Verify lara_spasovska_2 (younger, #13 sub -> #21 GK + single #23 bench in Kadetska 10059015)
    l2 = [a for a in lara_aps if a["id"] == "lara_spasovska_2"]
    assert sum(1 for a in l2 if bool(a.get("es_portera"))) == 6
    assert {int(a["dorsal"]) for a in l2} == {13, 21, 23}
    # Match 12237798 (Kup 26/27): #23 outfield starter -> _1, #21 reserve GK -> _2
    kup26 = {int(a["dorsal"]): a["id"] for a in lara_aps if str(a["id_partido"]) == "12237798"}
    assert kup26 == {23: "lara_spasovska_1", 21: "lara_spasovska_2"}

    # Verify goal & card attribution via EventIdResolver dorsal cascade
    lara_goals = [
        (str(g["id_partido"]), int(g["dorsal"]), str(g["id"]))
        for g in pipe.goles_df_unificado
        if g.get("id") in {"lara_spasovska_1", "lara_spasovska_2"}
    ]
    assert ("10058914", 5, "lara_spasovska_1") in lara_goals
    assert ("10058991", 5, "lara_spasovska_1") in lara_goals
    assert ("12175671", 5, "lara_spasovska_1") in lara_goals
    assert ("12175649", 21, "lara_spasovska_2") in lara_goals

    lara_cards = [
        (str(c["id_partido"]), int(c["dorsal"]), str(c["id"]))
        for c in pipe.tarjetas_df_unificado
        if c.get("id") in {"lara_spasovska_1", "lara_spasovska_2"}
    ]
    assert lara_cards == [("11930669", 23, "lara_spasovska_1")]

    # Check other intra-club homonym pairs also have zero same-match ID collisions
    for target_name in (
        "Ана Ѓоргиева",
        "Ева Митева",
        "Ангела Зафироска",
        "Анастасија Димоска",
        "Јасмина Митева",
        "Стефани Дрвошанова",
    ):
        t_aps = [a for a in pipe.apariciones_df if a.get("nombre") == target_name]
        seen_t: set[tuple[str, str]] = set()
        for a in t_aps:
            k = (str(a["id_partido"]), str(a["id"]))
            assert k not in seen_t, f"Same-match collision on {target_name}: {k}"
            seen_t.add(k)


def test_dob_eligibility_overrides_shirt_number_when_private_bios_provided() -> None:
    """If the younger Lara wears #5 in a Kadetska 26/27 match (DOB >= 2012-01-01),
    approved private DOBs ensure it routes to lara_spasovska_2 instead of _1."""
    dicts = load_dictionaries(REPO_ROOT)
    partidos_by_id = {
        "m1": {
            "id_partido": "m1",
            "fecha": "18.05.2025",
            "categoria": "Сениори",
            "competicion_nombre": "Прва ЖФЛ",
            "competicion_temporada": "24/25",
            "dob_from": None,
            "dob_to": None,
        },
        "m2": {
            "id_partido": "m2",
            "fecha": "20.09.2025",
            "categoria": "Кадети",
            "competicion_nombre": "Кадетска Женска Фудбалска Лига",
            "competicion_temporada": "25/26",
            "dob_from": date(2011, 1, 1),
            "dob_to": date(2013, 12, 31),
        },
        "m3_kad26": {
            "id_partido": "m3_kad26",
            "fecha": "20.03.2027",
            "categoria": "Кадети",
            "competicion_nombre": "Кадетска Женска Фудбалска Лига",
            "competicion_temporada": "26/27",
            "dob_from": date(2012, 1, 1),
            "dob_to": date(2014, 12, 31),
        },
    }
    apariciones_raw = [
        {".ade_row": 1, "id_partido": "m1", "nombre": "Лара Спасовска", "equipo": "Речица", "dorsal": 23, "tipo": "Titular", "es_portera": False},
        {".ade_row": 2, "id_partido": "m2", "nombre": "Лара Спасовска", "equipo": "Речица", "dorsal": 5, "tipo": "Titular", "es_portera": False},
        {".ade_row": 3, "id_partido": "m2", "nombre": "Лара Спасовска", "equipo": "Речица", "dorsal": 13, "tipo": "Suplente", "es_portera": False},
        # Future Kadetska 26/27 match where younger Lara wears #5 (older Lara 2011-04-28 is over-age!)
        {".ade_row": 4, "id_partido": "m3_kad26", "nombre": "Лара Спасовска", "equipo": "Речица", "dorsal": 5, "tipo": "Titular", "es_portera": False},
    ]
    private_bios = {
        "lara_spasovska_1": ApprovedPlayerBio(player_id="lara_spasovska_1", birth_date="2011-04-28"),
        "lara_spasovska_2": ApprovedPlayerBio(player_id="lara_spasovska_2", birth_date="2012-07-13"),
    }

    _mapping, out_ap = run_ade_clustering(
        apariciones_raw, partidos_by_id, dicts, private_bios=private_bios
    )
    by_match_dorsal = {(r["id_partido"], r["dorsal"]): r["id"] for r in out_ap}
    assert by_match_dorsal[("m1", 23)] == "lara_spasovska_1"
    assert by_match_dorsal[("m2", 5)] == "lara_spasovska_1"
    assert by_match_dorsal[("m2", 13)] == "lara_spasovska_2"
    # Even wearing #5, Kadetska 26/27 DOB window (2012-01-01..2014-12-31) routes to _2!
    assert by_match_dorsal[("m3_kad26", 5)] == "lara_spasovska_2"
