"""Unit tests for private player bio store, leap-year dates, under-16 privacy guard, and pitch rendering."""

from __future__ import annotations

import datetime as dt
import json
from pathlib import Path

import pytest
from pydantic import ValidationError

from zfudbalmk.ade.bio import merge_private_player_bios
from zfudbalmk.bio_store import (
    ApprovedPlayerBio,
    is_under_16,
    load_private_bio_file,
    parse_firestore_approved_doc,
    parse_iso_date_strict,
    save_private_bio_file,
)
from zfudbalmk.clock import Clock
from zfudbalmk.dictionaries import load_dictionaries
from zfudbalmk.pipeline import run_pipeline
from zfudbalmk.site.assets import export_static_assets
from zfudbalmk.site.context import SiteContext
from zfudbalmk.site.pages_players import _render_player_mini_pitch, render_player_page
from zfudbalmk.stats import run_stats

REPO_ROOT = Path(__file__).resolve().parents[2]
DB_PATH = REPO_ROOT / "data" / "zfudbalmk.sqlite"


def test_leap_year_date_validation() -> None:
    assert parse_iso_date_strict("2004-02-29") == dt.date(2004, 2, 29)
    assert parse_iso_date_strict("2000-02-29") == dt.date(2000, 2, 29)
    with pytest.raises(ValueError):
        parse_iso_date_strict("2003-02-29")
    with pytest.raises(ValueError):
        parse_iso_date_strict("1900-02-29")
    with pytest.raises(ValueError):
        parse_iso_date_strict("2005-04-31")

    ok = ApprovedPlayerBio(
        player_id="test_player",
        birth_date="2004-02-29",
        birth_place="Скопје",
        primary_position="MC",
        secondary_positions=["AMC", "MC", "DM"],
    )
    assert ok.birth_date == "2004-02-29"
    assert ok.secondary_positions == ["AMC", "DM"]

    with pytest.raises(ValidationError):
        ApprovedPlayerBio(player_id="test_player", birth_date="2005-02-29")


def test_is_under_16_exact_calendar_boundaries() -> None:
    today = dt.date(2026, 12, 29)
    # 15 years 364 days -> under 16
    assert is_under_16(dt.date(2010, 12, 30), today) is True
    # Exact 16th birthday -> NOT under 16
    assert is_under_16(dt.date(2010, 12, 29), today) is False
    # Leap-year baby (born 2012-02-29): on 2028-02-28 still 15; on 2028-02-29 turns 16
    assert is_under_16(dt.date(2012, 2, 29), dt.date(2028, 2, 28)) is True
    assert is_under_16(dt.date(2012, 2, 29), dt.date(2028, 2, 29)) is False
    assert is_under_16(None, today) is False


def test_firestore_doc_decode_and_roundtrip(tmp_path: Path) -> None:
    doc = {
        "name": "projects/zfudbalmk-mmm/databases/(default)/documents/player_bio_approved/ana_test",
        "fields": {
            "player_id": {"stringValue": "ana_test"},
            "birth_date": {"stringValue": "2012-05-10"},
            "birth_place": {"stringValue": "Кисела Вода"},
            "primary_position": {"stringValue": "AML"},
            "secondary_positions": {
                "arrayValue": {"values": [{"stringValue": "SC"}, {"stringValue": "AMR"}]}
            },
        },
    }
    parsed = parse_firestore_approved_doc(doc)
    assert parsed is not None
    assert parsed.player_id == "ana_test"
    assert parsed.birth_date == "2012-05-10"
    assert parsed.birth_place == "Кисела Вода"
    assert parsed.primary_position == "AML"
    assert parsed.secondary_positions == ["SC", "AMR"]

    out_f = tmp_path / "private_bio.json"
    save_private_bio_file({"ana_test": parsed}, out_f)
    reloaded = load_private_bio_file(out_f)
    assert reloaded["ana_test"].birth_place == "Кисела Вода"
    assert reloaded["ana_test"].secondary_positions == ["SC", "AMR"]


def test_mini_pitch_svg_renders_primary_and_secondary() -> None:
    svg = _render_player_mini_pitch("AMC", ["MC", "AML"])
    assert "pmp-primary" in svg
    assert "pmp-secondary" in svg
    assert ">AMC<" in svg
    assert ">MC<" in svg
    assert ">AML<" in svg
    assert _render_player_mini_pitch(None, []) == ""


@pytest.mark.skipif(not DB_PATH.exists(), reason="data/zfudbalmk.sqlite not available")
def test_under_16_privacy_guard_and_custom_city_in_player_html(tmp_path: Path) -> None:
    dicts = load_dictionaries(REPO_ROOT)
    clk = Clock.fixed("2026-12-29T12:00:00+01:00")

    # Export cities.json and player-contribute.js
    logos_slugs, logos_64 = export_static_assets(
        REPO_ROOT, tmp_path, clk, mapa_nombres_latinos=dicts.mapa_nombres_latinos
    )
    cities = json.loads((tmp_path / "assets" / "cities.json").read_text(encoding="utf-8"))
    assert len(cities) >= 200
    assert any(c["mk"] == "Скопје" and c["es"] == "Skopie" for c in cities)
    assert (tmp_path / "assets" / "player-contribute.js").is_file()

    # Load real pipeline & pick two real players: one minor (<16), one adult (>=16)
    base_pipe = run_pipeline(DB_PATH, REPO_ROOT)
    base_stats = run_stats(base_pipe, clk)
    sample_players = [p for p in base_stats.jugadoras_stats_df if p.get("id")][:2]
    minor_id = str(sample_players[0]["id"])
    adult_id = str(sample_players[1]["id"])

    private_bios = {
        minor_id: ApprovedPlayerBio(
            player_id=minor_id,
            birth_date="2012-06-15",  # 14 years old on 2026-12-29 -> MUST BE HIDDEN!
            birth_place="Битола",
            primary_position="SC",
            secondary_positions=["AML", "AMR"],
        ),
        adult_id: ApprovedPlayerBio(
            player_id=adult_id,
            birth_date="2004-02-29",  # 22 years old, leap-year birthday -> MUST BE VISIBLE!
            birth_place="Кисела Вода",  # custom city accepted verbatim!
            primary_position="DM",
            secondary_positions=["MC", "DC"],
        ),
    }

    merged_bio = merge_private_player_bios(base_pipe.posiciones_procesadas_df, private_bios, dicts)
    base_pipe.posiciones_procesadas_df = merged_bio
    stats = run_stats(base_pipe, clk)
    ctx = SiteContext(
        pipe=base_pipe,
        stats=stats,
        clock=clk,
        logos_existentes_slugs=logos_slugs,
        logos_64_existentes=logos_64,
    )

    by_id = {str(p["id"]): p for p in stats.jugadoras_stats_df}

    # 1. Minor player (<16): DOB & birthplace MUST NOT appear anywhere in HTML; positions MUST appear!
    minor_html = render_player_page(ctx, by_id[minor_id])
    assert "15.06.2012" not in minor_html
    assert "2012-06-15" not in minor_html
    assert "player_birth_date" not in minor_html
    assert "Дата на раѓање" not in minor_html
    assert "Место на раѓање" not in minor_html
    assert "pmp-primary" in minor_html
    assert ">SC<" in minor_html
    assert ">AML<" in minor_html
    assert 'id="player-contribute-btn"' in minor_html

    # 2. Adult player (>=16): leap-year DOB, custom birthplace, and mini-pitch MUST appear!
    adult_html = render_player_page(ctx, by_id[adult_id])
    assert "29.02.2004" in adult_html
    assert "Кисела Вода" in adult_html
    assert "pmp-primary" in adult_html
    assert ">DM<" in adult_html
    assert ">MC<" in adult_html
    assert ">DC<" in adult_html
