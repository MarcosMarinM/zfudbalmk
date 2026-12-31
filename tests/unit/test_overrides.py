"""Unit tests for overrides Pydantic models, JSON schemas, and conflict validator."""
from __future__ import annotations

import json
from pathlib import Path

import pytest
from pydantic import ValidationError

from zfudbalmk.db import Database
from zfudbalmk.overrides import (
    ManualMatch,
    MatchOverride,
    export_json_schemas,
    load_overrides,
    parse_override_minute,
    validate_project,
)

REPO_ROOT = Path(__file__).resolve().parents[2]


def test_parse_override_minute() -> None:
    assert parse_override_minute(None) is None
    assert parse_override_minute(34) == 34
    assert parse_override_minute("34") == 34
    assert parse_override_minute("45+1") == 451
    assert parse_override_minute("90+2'") == 902
    assert parse_override_minute("90+10") == 9010
    with pytest.raises(ValueError):
        parse_override_minute("abc")


def test_match_override_and_manual_match_schema_validation() -> None:
    ov = MatchOverride.model_validate(
        {
            "schema": 1,
            "id_partido": 12237793,
            "reason": "Goleadora mal asignada",
            "score": {"goles_local": 2, "goles_visitante": 1},
            "goals": {
                "mode": "replace",
                "items": [{"side": "L", "jugadora": "Ана Петровска", "minuto": "90+2", "dorsal": 7}],
            },
        }
    )
    assert ov.id_partido == 12237793
    assert ov.goals is not None and ov.goals.mode == "replace"

    with pytest.raises(ValidationError):
        # Extra unknown field forbidden
        MatchOverride.model_validate({"schema": 1, "id_partido": 1, "reason": "x", "unknown_field": 123})

    with pytest.raises(ValidationError):
        # Manual match must have ID >= 900_000_000
        ManualMatch.model_validate(
            {
                "schema": 1,
                "id_partido": 12345,
                "reason": "Manual",
                "competicion_nombre": "Прва ЖФЛ",
                "competicion_temporada": "26/27",
                "jornada": "1",
                "local": "Љуботен",
                "visitante": "Скопје 2014",
            }
        )


def test_validator_rejects_conflicts_and_emits_warnings(tmp_path: Path) -> None:
    # Build minimal SQLite DB with 2 matches
    db_path = tmp_path / "test.sqlite"
    with Database(db_path) as db:
        db.init_schema()
        with db.conn:
            db.upsert_match_in_tx(
                {
                    "id_partido": "1001",
                    "record_shape": "standard",
                    "pi_ncols": 25,
                    "delegation_state": "null",
                    "partido_info": {
                        "id_partido": "1001",
                        "competicion_nombre": "Прва ЖФЛ",
                        "competicion_temporada": "26/27",
                        "jornada": "1",
                        "fecha": "01.03.2026",
                        "hora": "11:00",
                        "local": "Љуботен",
                        "visitante": "Скопје 2014",
                        "goles_local": 2.0,
                        "goles_visitante": 0.0,
                    },
                },
                cache_ord=1,
            )
            db.upsert_match_in_tx(
                {
                    "id_partido": "1002",
                    "record_shape": "standard",
                    "pi_ncols": 25,
                    "delegation_state": "null",
                    "partido_info": {
                        "id_partido": "1002",
                        "competicion_nombre": "Прва ЖФЛ",
                        "competicion_temporada": "26/27",
                        "jornada": "1",
                        "fecha": "01.03.2026",
                        "hora": "13:00",
                        "local": "Каменица Саса",
                        "visitante": "Тиверија",
                        "goles_local": 1.0,
                        "goles_visitante": 1.0,
                    },
                },
                cache_ord=2,
            )

    (tmp_path / "official_results.txt").write_text(
        "id_partido,goles_local,goles_visitante\n1001,3,0\n", encoding="utf-8"
    )
    (tmp_path / "cancelled_competitions.txt").write_text("nonexistent_comp_99_00\n", encoding="utf-8")

    ov_matches = tmp_path / "overrides" / "matches"
    ov_matches.mkdir(parents=True)
    # Conflict: defines score while in official_results.txt
    (ov_matches / "1001.json").write_text(
        json.dumps(
            {
                "schema": 1,
                "id_partido": 1001,
                "reason": "Conflicting score",
                "score": {"goles_local": 2, "goles_visitante": 1},
            }
        ),
        encoding="utf-8",
    )
    # Drift + redundancy on 1002
    (ov_matches / "1002.json").write_text(
        json.dumps(
            {
                "schema": 1,
                "id_partido": 1002,
                "reason": "Redundant score with stale hash",
                "base_payload_hash": "sha256:000000000000",
                "score": {"goles_local": 1, "goles_visitante": 1},
            }
        ),
        encoding="utf-8",
    )
    # Unknown match ID
    (ov_matches / "999999.json").write_text(
        json.dumps({"schema": 1, "id_partido": 999999, "reason": "Missing target"}),
        encoding="utf-8",
    )

    rep = validate_project(
        tmp_path,
        db_path=db_path,
        known_competition_ids={"prva_liga_26_27"},
    )
    assert not rep.ok
    err_codes = {e.code for e in rep.errors}
    warn_codes = {w.code for w in rep.warnings}
    assert "CONFLICT_SCORE_OFFICIAL" in err_codes
    assert "UNKNOWN_MATCH_ID" in err_codes
    assert "UNKNOWN_COMPETITION_ID" in err_codes
    assert "BASE_HASH_DRIFT" in warn_codes
    assert "OVERRIDE_REDUNDANT" in warn_codes


def test_exported_schemas_up_to_date(tmp_path: Path) -> None:
    p1, p2 = export_json_schemas(tmp_path)
    repo_s1 = REPO_ROOT / "overrides" / "schemas" / "match_override.schema.json"
    repo_s2 = REPO_ROOT / "overrides" / "schemas" / "manual_match.schema.json"
    assert repo_s1.exists() and repo_s2.exists()
    assert json.loads(repo_s1.read_text(encoding="utf-8")) == json.loads(p1.read_text(encoding="utf-8"))
    assert json.loads(repo_s2.read_text(encoding="utf-8")) == json.loads(p2.read_text(encoding="utf-8"))


def test_load_overrides_repo() -> None:
    bundle = load_overrides(REPO_ROOT / "overrides")
    assert bundle.load_errors == []
    assert "4426319" in bundle.match_overrides
    assert "12755" in bundle.match_overrides
    assert bundle.match_overrides["4426319"].match is not None
    assert bundle.match_overrides["4426319"].match.estadio == "Игралиште „Филип Лазаревски“ (Струмица)"
    assert bundle.match_overrides["12755"].match is not None
    assert bundle.match_overrides["12755"].match.estadio == "Стадион „АС Јунајтед“ (Струга)"
    assert "9838062" in bundle.match_overrides
    assert "9838086" in bundle.match_overrides
    for mid in ("900000001", "900000002", "900000003", "900000004"):
        assert mid in bundle.manual_matches
