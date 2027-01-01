"""Unit tests for SVG charts, 9:16 story snapshots, On This Day, asset hashing, player filters, and Admin Data Health."""

from __future__ import annotations

import json
import re
from pathlib import Path

from zfudbalmk.admin.exporter import build_admin_bundle
from zfudbalmk.bio_store import is_under_16, parse_iso_date_strict
from zfudbalmk.clock import Clock
from zfudbalmk.pipeline import run_pipeline
from zfudbalmk.site.assets import (
    compute_asset_versions,
    export_static_assets,
    write_today_data,
)
from zfudbalmk.site.charts import (
    render_club_trajectory_chart,
    render_competition_goal_timing,
    render_player_career_chart,
    render_standings_bump_chart,
)
from zfudbalmk.site.context import SiteContext
from zfudbalmk.site.pages_players import list_players_to_generate, render_player_page
from zfudbalmk.site.pages_records import render_records_page
from zfudbalmk.site.pages_root import render_index_page, render_players_page
from zfudbalmk.site.pages_teams import build_team_shared_data, render_team_page
from zfudbalmk.site.seo import render_service_worker_js
from zfudbalmk.stats import run_stats

REPO_ROOT = Path(__file__).resolve().parents[2]
DB_PATH = REPO_ROOT / "data" / "zfudbalmk.sqlite"


def test_asset_version_hashing_and_sw_immutability(tmp_path: Path) -> None:
    clk = Clock.fixed("2026-12-31T12:00:00+01:00")
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    stats = run_stats(pipe, clk)

    slugs, logos64 = export_static_assets(
        REPO_ROOT,
        tmp_path,
        clk,
        mapa_nombres_latinos=pipe.dictionaries.mapa_nombres_latinos,
    )
    vers = compute_asset_versions(tmp_path / "assets")
    assert len(vers["style.css"]) == 8
    assert len(vers["script.js"]) == 8
    assert len(vers["snapshots.js"]) == 8

    # Ensure lazy script hashes were injected into built script.js
    built_js = (tmp_path / "assets" / "script.js").read_text(encoding="utf-8")
    assert "__ASSET_VER_SNAPSHOTS__" not in built_js
    assert vers["snapshots.js"] in built_js

    ctx = SiteContext(
        pipe=pipe,
        stats=stats,
        clock=clk,
        logos_existentes_slugs=slugs,
        logos_64_existentes=logos64,
        asset_versions=vers,
    )
    home_html = render_index_page(ctx)
    assert f'./assets/style.css?v={vers["style.css"]}' in home_html
    assert f'./assets/script.js?v={vers["script.js"]}' in home_html
    assert 'id="today-on-this-day"' in home_html

    sw = render_service_worker_js()
    assert "IMMUTABLE_VERSIONED_PATHS" in sw
    assert "pruneOldAssetVersions" in sw
    assert "/assets/today.json" in sw


def test_svg_charts_and_competition_goal_timing() -> None:
    clk = Clock.fixed("2026-12-31T12:00:00+01:00")
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    stats = run_stats(pipe, clk)
    ctx = SiteContext(
        pipe=pipe,
        stats=stats,
        clock=clk,
        logos_existentes_slugs=set(),
        logos_64_existentes=set(),
    )

    # Pick Prva ZFL current or latest completed season
    prva_comps = [
        c for c in pipe.competiciones_unicas_df
        if "Прва" in str(c.get("competicion_nombre") or "")
        and len(ctx.standings_by_comp_id.get(str(c["competicion_id"]), [])) >= 6
    ]
    assert prva_comps
    comp = prva_comps[0]
    cid = str(comp["competicion_id"])

    bump_html = render_standings_bump_chart(ctx, comp, cid)
    assert 'class="bump-chart-svg"' in bump_html
    assert "bump-legend-chip" in bump_html
    assert "bump-series" in bump_html

    timing_html = render_competition_goal_timing(ctx, comp)
    assert "comp-goal-timing-card" in timing_html
    assert "goal-timing-grid" in timing_html

    # Club trajectory SVG
    shared = build_team_shared_data(ctx)
    team_html = render_team_page(ctx, "Љуботен", shared)
    assert "club-traj-card" in team_html
    assert 'class="traj-chart-svg"' in team_html

    # Player career SVG + Story 9:16 JSON + Copy link
    multi_season_player = next(
        pl for pl in list_players_to_generate(ctx)
        if len({r.get("competicion_temporada") for r in ctx.career_by_player_id.get(str(pl["id"]), [])}) >= 3
    )
    pl_html = render_player_page(ctx, multi_season_player)
    assert "player-career-chart-card" in pl_html
    assert 'class="player-career-svg"' in pl_html
    assert 'id="player-story-btn"' in pl_html
    assert 'id="player-snapshot-data"' in pl_html
    assert "zf-copy-link-btn" in pl_html

    m_snap = re.search(r'<script type="application/json" id="player-snapshot-data">(.*?)</script>', pl_html, re.DOTALL)
    assert m_snap is not None
    snap_data = json.loads(m_snap.group(1))
    assert snap_data["id"] == str(multi_season_player["id"])
    assert snap_data["apps"] > 0

    # Records page copy link button
    rec_html = render_records_page(ctx)
    assert "zf-copy-link-btn" in rec_html

    # Standalone chart helper sanity with synthetic rows
    assert render_club_trajectory_chart(ctx, [], is_senior=True) == ""
    assert render_player_career_chart(ctx, [], {}, use_gk_metrics=False) == ""


def test_today_json_privacy_and_players_directory_filters(tmp_path: Path) -> None:
    clk = Clock.fixed("2026-12-31T12:00:00+01:00")
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    stats = run_stats(pipe, clk)
    ctx = SiteContext(
        pipe=pipe,
        stats=stats,
        clock=clk,
        logos_existentes_slugs=set(),
        logos_64_existentes=set(),
    )

    summary = write_today_data(ctx, tmp_path)
    assert summary["birthdays"] > 100
    assert summary["matches"] > 100

    today_json = json.loads((tmp_path / "assets" / "today.json").read_text(encoding="utf-8"))
    # Strict under-16 privacy guard: no minor may appear in birthdays
    emitted_pids = {row[0] for day_rows in today_json["b"].values() for row in day_rows}
    for pl in stats.jugadoras_stats_df:
        dob = pl.get("fecha_nacimiento")
        if dob is None:
            continue
        d = parse_iso_date_strict(dob)
        if d is not None and is_under_16(d, clk.today):
            assert str(pl["id"]) not in emitted_pids, f"Under-16 player {pl['id']} leaked into today.json!"

    # Players directory quick filters markup & data payload
    pl_dir_html = render_players_page(ctx)
    assert 'id="players-scope-toggle"' in pl_dir_html
    assert 'id="players-pos-filter"' in pl_dir_html
    assert 'id="players-club-filter"' in pl_dir_html
    m_data = re.search(r'<script id="players-directory-data" type="application/json">(.*?)</script>', pl_dir_html, re.DOTALL)
    assert m_data is not None
    rows = json.loads(m_data.group(1))
    assert len(rows) > 1000
    assert len(rows[0]) == 7  # [pid, mk, lat, is_active, pos_code, career_clubs, active_clubs]


def test_admin_data_health_export_and_privacy(tmp_path: Path) -> None:
    clk = Clock.fixed("2026-12-31T12:00:00+01:00")
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    stats = run_stats(pipe, clk)

    build_admin_bundle(
        REPO_ROOT,
        tmp_path / "admin",
        pipe=pipe,
        stats=stats,
        db_path=DB_PATH,
        current_season=clk.current_season(),
    )
    meta = json.loads((tmp_path / "admin" / "data" / "meta.json").read_text(encoding="utf-8"))
    dh = meta["data_health"]
    s = dh["summary"]
    assert s["total_matches"] > 3000
    assert s["total_players"] > 2000
    assert s["prva_active_total"] > 0
    assert isinstance(dh["event_anomalies"], list)
    assert isinstance(dh["prva_incomplete_players"], list)
    assert isinstance(dh["clubs_without_logo"], list)
    assert isinstance(dh["untranslated_stadiums"], list)

    # Privacy: incomplete players entries must contain only boolean flags, never raw DOB dates
    for row in dh["prva_incomplete_players"]:
        assert "fecha_nacimiento" not in row
        assert "dob" not in row
        assert isinstance(row["has_dob"], bool)
        assert isinstance(row["has_place"], bool)
        assert isinstance(row["has_pos"], bool)


def test_cup_preliminaries_merge_automatically_when_main_cup_exists() -> None:
    from zfudbalmk.pipeline.matches import merge_cup_preliminaries_into_main_cups
    from zfudbalmk.site.pages_competitions import render_competition_pages
    from zfudbalmk.stats.cup_bracket import crear_mapa_claves_ronda_copa

    # 1. Synthetic future-season test: standalone elim before main Cup exists -> untouched;
    #    once main Cup is added in same season -> merged with jornada "0"
    elim_future = {
        "partido_info": {
            "id_partido": "9990001",
            "competicion_nombre": "Елиминација за 1/16 КУП на РМ за Жени",
            "competicion_temporada": "27/28",
            "jornada": "1",
        }
    }
    standalone = merge_cup_preliminaries_into_main_cups([elim_future])
    assert standalone[0]["partido_info"]["competicion_nombre"] == "Елиминација за 1/16 КУП на РМ за Жени"
    assert standalone[0]["partido_info"]["jornada"] == "1"

    main_future = {
        "partido_info": {
            "id_partido": "9990002",
            "competicion_nombre": "КУП на РМ за Жени",
            "competicion_temporada": "27/28",
            "jornada": "1",
        }
    }
    merged = merge_cup_preliminaries_into_main_cups([elim_future, main_future])
    assert merged[0]["partido_info"]["competicion_nombre"] == "КУП на РМ за Жени"
    assert merged[0]["partido_info"]["jornada"] == "0"
    assert merged[1]["partido_info"]["jornada"] == "1"

    # 2. Real database verification (21/22, 22/23, 23/24)
    clk = Clock.fixed("2026-12-31T12:00:00+01:00")
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    stats = run_stats(pipe, clk)

    comp_ids = {str(c["competicion_id"]) for c in pipe.competiciones_unicas_df}
    assert "kup_na_rm_elim_21_22" not in comp_ids
    assert "kup_na_rm_elim_22_23" not in comp_ids
    assert "kup_na_rm_elim_23_24" not in comp_ids

    by_id = {str(p["id_partido"]): p for p in pipe.partidos_df if p.get("id_partido") is not None}
    for pid in ("4914679", "4914680", "4914681", "4914682", "6019930", "6019931", "7385645", "7385646"):
        assert by_id[pid]["competicion_nombre"] == "КУП на РМ за Жени"
        assert str(by_id[pid]["jornada"]) == "0"

    ctx = SiteContext(
        pipe=pipe,
        stats=stats,
        clock=clk,
        logos_existentes_slugs=set(),
        logos_64_existentes=set(),
    )
    for season, cid, exp_prelim in (("21/22", "kup_na_rm_21_22", 4), ("22/23", "kup_na_rm_22_23", 2), ("23/24", "kup_na_rm_23_24", 2)):
        comp = ctx.comp_by_id[cid]
        m_list = ctx.matches_by_comp_key[("КУП на РМ за Жени", season)]
        mapa = crear_mapa_claves_ronda_copa(m_list)
        assert mapa["0"] == "cup_round_prelim"
        assert mapa["1"] == "cup_round_1_8"
        assert mapa["4"] == "cup_round_final"
        assert sum(1 for m in m_list if str(m.get("jornada")) == "0") == exp_prelim
        pages = render_competition_pages(ctx, comp)
        assert "bracket-prelim-strip" in pages[f"{cid}.html"]
        assert "Fase previa" in pages[f"{cid}.html"]
        assert "Прелиминарна фаза" in pages[f"{cid}_raspored.html"]


def test_stadium_coords_minimap_and_pavel_satev_rename(tmp_path: Path) -> None:
    from zfudbalmk.admin.exporter import build_admin_bundle
    from zfudbalmk.admin.intents import apply_intent, is_allowed_admin_path
    from zfudbalmk.dictionaries import StadiumCoordsFile
    from zfudbalmk.site.pages_profiles import render_stadium_page
    from zfudbalmk.text.slug import generar_id_seguro

    # 1. Byte-identical round-trip of stadium_coords.txt + admin whitelist & intent mutation
    sc_path = REPO_ROOT / "stadium_coords.txt"
    raw = sc_path.read_text(encoding="utf-8")
    doc = StadiumCoordsFile.read(sc_path)
    assert len(doc.entries) >= 34
    assert doc.render() == raw
    assert is_allowed_admin_path("stadium_coords.txt")

    tmp_root = tmp_path / "repo"
    tmp_root.mkdir()
    (tmp_root / "stadium_coords.txt").write_text(raw, encoding="utf-8")
    apply_intent(
        tmp_root,
        {"kind": "stadium_coord", "op": "upsert", "estadio_mk": "Тест стадион", "lat": 41.5, "lng": 21.5},
    )
    after_add = StadiumCoordsFile.read(tmp_root / "stadium_coords.txt")
    assert any(e[0] == "Тест стадион" and abs(e[1] - 41.5) < 1e-6 for e in after_add.entries)
    apply_intent(
        tmp_root,
        {"kind": "stadium_coord", "op": "delete", "estadio_mk": "Тест стадион"},
    )
    assert (tmp_root / "stadium_coords.txt").read_text(encoding="utf-8") == raw

    # 2. Pipeline rename + minimap rendering on mapped vs unmapped stadium + admin dictionaries export
    clk = Clock.fixed("2026-12-31T12:00:00+01:00")
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    stats = run_stats(pipe, clk)
    ctx = SiteContext(
        pipe=pipe,
        stats=stats,
        clock=clk,
        logos_existentes_slugs=set(),
        logos_64_existentes=set(),
    )

    pavel_mk = "Игралиште „Павел Шатев“ во Ќумурно (Битола)"
    assert pavel_mk in ctx.estadios_by_name
    assert "Игралиште „Павел Шатев“ (Битола)" not in ctx.estadios_by_name
    pavel_slug = generar_id_seguro(pavel_mk, pipe.dictionaries.mapa_nombres_latinos)
    assert pavel_slug == "igraliste_pavel_satev_vo_kjumurno_bitola"

    html_mapped = render_stadium_page(ctx, pavel_mk, pavel_slug)
    assert "sp-map-iframe" in html_mapped
    assert "maps.google.com/maps?q=41.020283,21.337786" in html_mapped
    assert "Abrir en Google Maps" in html_mapped
    assert "Kjumurno" in html_mapped

    unmapped_mk = next(st for st in ctx.estadios_by_name if st not in pipe.dictionaries.stadium_coords)
    unmapped_slug = generar_id_seguro(unmapped_mk, pipe.dictionaries.mapa_nombres_latinos) or "unmapped"
    html_unmapped = render_stadium_page(ctx, unmapped_mk, unmapped_slug)
    assert "sp-map-iframe" not in html_unmapped

    build_admin_bundle(
        REPO_ROOT,
        tmp_path / "admin",
        pipe=pipe,
        stats=stats,
        db_path=DB_PATH,
        current_season=clk.current_season(),
    )
    dicts_json = json.loads((tmp_path / "admin" / "data" / "dictionaries.json").read_text(encoding="utf-8"))
    assert len(dicts_json["stadium_coords"]) == len(doc.entries)
    assert any(r["estadio_mk"] == pavel_mk for r in dicts_json["stadium_coords"])


def test_player_season_summary_card_button_and_payload() -> None:
    import re as _re

    from zfudbalmk.site.pages_players import render_player_page

    clk = Clock.fixed("2026-12-31T12:00:00+01:00")
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    stats = run_stats(pipe, clk)
    ctx = SiteContext(
        pipe=pipe,
        stats=stats,
        clock=clk,
        logos_existentes_slugs=set(),
        logos_64_existentes=set(),
    )

    # Pick a player with multiple club seasons
    target = next(
        pl for pl in stats.jugadoras_stats_df
        if len({str(r.get("competicion_temporada") or "") for r in ctx.career_by_player_id.get(str(pl["id"]), []) if r.get("competicion_temporada")}) >= 2
    )
    html = render_player_page(ctx, target)
    assert 'class="player-contribute-btn zf-action-btn season-story-btn"' in html
    assert "Imagen resumen" in html
    assert "Story (9:16)" not in html

    m = _re.search(r'<script type="application/json" id="player-snapshot-data">(.*?)</script>', html, _re.DOTALL)
    assert m is not None
    payload = json.loads(m.group(1))
    assert "seasons" in payload and len(payload["seasons"]) >= 2
    assert "season" in payload["translations"]
    sample_season = next(iter(payload["seasons"].values()))
    assert sample_season["apps"] >= 0
    assert isinstance(sample_season["clubs"], list)
    assert isinstance(sample_season["comps"], list) and len(sample_season["comps"]) >= 1
    assert "mk" in sample_season["comps"][0]["names"]
    assert "es" in sample_season["comps"][0]["names"]


def test_multilingual_referee_notes_roundtrip_fallback_and_admin(tmp_path: Path) -> None:
    import re as _re

    from zfudbalmk.admin.exporter import build_admin_bundle
    from zfudbalmk.admin.intents import apply_intent
    from zfudbalmk.dictionaries import RefereeNoteEntry, RefereeNotesFile
    from zfudbalmk.site.pages_matches import render_match_page

    # 1. All 96 real referee notes have MK + SQ + ES + EN and round-trip cleanly
    real_notes = RefereeNotesFile.read(REPO_ROOT / "referee_notes.txt")
    assert len(real_notes.entries) >= 96
    for e in real_notes.entries:
        assert e.mk and e.sq and e.es and e.en
        assert e.text_for_lang("es") == e.es

    # 2. Entry fallback & 2-col vs 5-col rendering + intent mutations
    sample_file = tmp_path / "referee_notes.txt"
    sample_doc = RefereeNotesFile(
        entries=[
            RefereeNoteEntry(id_partido="1001", mk="Оригинал МК"),
            RefereeNoteEntry(id_partido="1002", mk="Мк текст", es="Texto ES"),
        ]
    )
    sample_doc.write(sample_file)
    raw = sample_file.read_text(encoding="utf-8")
    assert raw == '1001,"Оригинал МК"\n1002,"Мк текст","","Texto ES",""\n'

    reloaded = RefereeNotesFile.read(sample_file)
    assert reloaded.entries[0].text_for_lang("en") == "Оригинал МК"
    assert reloaded.entries[1].text_for_lang("es") == "Texto ES"
    assert reloaded.entries[1].text_for_lang("sq") == "Мк текст"
    assert reloaded.entries[1].text_for_lang("en") == "Мк текст"

    apply_intent(
        tmp_path,
        {
            "kind": "referee_note",
            "op": "upsert",
            "id_partido": "1003",
            "note": "Нова белешка",
            "note_sq": "Shënim i ri",
            "note_es": "Nota nueva",
            "note_en": "New note",
        },
    )
    assert '1003,"Нова белешка","Shënim i ri","Nota nueva","New note"' in sample_file.read_text(encoding="utf-8")

    # 3. Rendered match HTML & snapshot payload: full 4-lang + partial fallback to MK
    clk = Clock.fixed("2026-12-31T12:00:00+01:00")
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    stats = run_stats(pipe, clk)
    ctx = SiteContext(
        pipe=pipe,
        stats=stats,
        clock=clk,
        logos_existentes_slugs=set(),
        logos_64_existentes=set(),
    )

    # Full 4-language match (6019930)
    match_full = next(p for p in pipe.partidos_df if str(p.get("id_partido")) == "6019930")
    html_full = render_match_page(ctx, match_full)
    assert '<span class="lang-mk">По чекање од 30 минути' in html_full
    assert '<span class="lang-sq">Pas një pritjeje prej 30 minutash' in html_full
    assert '<span class="lang-es">Tras esperar 30 minutos' in html_full
    assert '<span class="lang-en">After waiting 30 minutes' in html_full

    m_snap = _re.search(r'<script type="application/json" id="match-snapshot-data">(.*?)</script>', html_full, _re.DOTALL)
    assert m_snap is not None
    snap_full = json.loads(m_snap.group(1))
    assert isinstance(snap_full["referee_note"], dict)
    assert snap_full["referee_note"]["es"].startswith("Tras esperar 30 minutos")
    assert snap_full["referee_note"]["en"].startswith("After waiting 30 minutes")

    # Partial translation fallback to MK (mutate in-memory dict for a single match)
    orig_i18n = dict(pipe.dictionaries.referee_notes_i18n["6019930"])
    try:
        pipe.dictionaries.referee_notes_i18n["6019930"] = {
            "mk": orig_i18n["mk"],
            "sq": "",
            "es": "Solo español",
            "en": "",
        }
        html_partial = render_match_page(ctx, match_full)
        assert '<span class="lang-es">Solo español</span>' in html_partial
        assert f'<span class="lang-sq">{orig_i18n["mk"]}</span>' in html_partial
        assert f'<span class="lang-en">{orig_i18n["mk"]}</span>' in html_partial
        m_snap2 = _re.search(
            r'<script type="application/json" id="match-snapshot-data">(.*?)</script>', html_partial, _re.DOTALL
        )
        assert m_snap2 is not None
        snap_partial = json.loads(m_snap2.group(1))
        assert snap_partial["referee_note"]["es"] == "Solo español"
        assert snap_partial["referee_note"]["sq"] == orig_i18n["mk"]
        assert snap_partial["referee_note"]["en"] == orig_i18n["mk"]
    finally:
        pipe.dictionaries.referee_notes_i18n["6019930"] = orig_i18n

    # 4. Admin bundle exports all 4 language fields
    build_admin_bundle(
        REPO_ROOT,
        tmp_path / "admin",
        pipe=pipe,
        stats=stats,
        db_path=DB_PATH,
        current_season=clk.current_season(),
    )
    meta_json = json.loads((tmp_path / "admin" / "data" / "meta.json").read_text(encoding="utf-8"))
    rn_export = {n["id_partido"]: n for n in meta_json["txt_state"]["referee_notes"]}
    assert "6019930" in rn_export
    assert rn_export["6019930"]["note_sq"].startswith("Pas një pritjeje")
    assert rn_export["6019930"]["note_es"].startswith("Tras esperar")
    assert rn_export["6019930"]["note_en"].startswith("After waiting")


def test_health_ignored_dismiss_and_restore(tmp_path: Path) -> None:
    import shutil

    from zfudbalmk.admin.exporter import build_admin_bundle
    from zfudbalmk.admin.intents import apply_intent, is_allowed_admin_path
    from zfudbalmk.dictionaries import HealthIgnoredFile

    assert is_allowed_admin_path("health_ignored.txt")

    # 1. File round-trip & intent mutations
    hi_p = tmp_path / "health_ignored.txt"
    apply_intent(
        tmp_path,
        {
            "kind": "health_ignored",
            "op": "upsert",
            "id_partido": "9950256",
            "ignore_kind": "cards",
            "reason": "Pos-partido",
        },
    )
    doc = HealthIgnoredFile.read(hi_p)
    assert len(doc.entries) == 1
    assert doc.entries[0].id_partido == "9950256"
    assert doc.entries[0].kind == "cards"
    assert doc.entries[0].reason == "Pos-partido"
    assert doc.render() == hi_p.read_text(encoding="utf-8")

    # 2. Exporter filters dismissed matches (cards + shootout) into ignored_anomalies
    clk = Clock.fixed("2026-12-31T12:00:00+01:00")
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    stats = run_stats(pipe, clk)

    # Create a lightweight mirror root with NO health_ignored.txt for a clean baseline
    fake_root = tmp_path / "root_with_ignored"
    fake_root.mkdir()
    for fname in (
        "official_results.txt",
        "penalty_results.txt",
        "referee_notes.txt",
        "cancelled_matches.txt",
        "cancelled_competitions.txt",
        "sanctions.txt",
        "conversions.txt",
        "name_corrections.txt",
        "entity_corrections.txt",
        "rangos_ids.txt",
        "gradovi.txt",
        "club_continuity.txt",
        "classification_styles.txt",
        "stadium_coords.txt",
    ):
        src_f = REPO_ROOT / fname
        if src_f.is_file():
            shutil.copy2(src_f, fake_root / fname)
    shutil.copytree(REPO_ROOT / "admin", fake_root / "admin")

    # Inject a synthetic missing-minute card on a real played match so the test does not
    # depend on unfixed anomalies existing in the live repo.
    played_mids = {
        str(p.get("id_partido"))
        for p in pipe.partidos_df
        if p.get("id_partido") is not None
        and not p.get("es_programado")
        and not p.get("es_cancelado")
        and not p.get("es_resultado_oficial")
    }
    card_row = next(
        c for c in pipe.tarjetas_df_unificado if str(c.get("id_partido") or "") in played_mids and c.get("minuto") is not None
    )
    target_mid = str(card_row["id_partido"])
    orig_minuto = card_row["minuto"]
    card_row["minuto"] = None
    try:
        build_admin_bundle(
            fake_root,
            tmp_path / "admin_before",
            pipe=pipe,
            stats=stats,
            db_path=DB_PATH,
            current_season=clk.current_season(),
        )
        meta_before = json.loads((tmp_path / "admin_before" / "data" / "meta.json").read_text(encoding="utf-8"))
        anomalies_before = meta_before["data_health"]["event_anomalies"]
        assert any(a["id_partido"] == target_mid and a["cards_no_min"] >= 1 for a in anomalies_before)
        shootouts_before = meta_before["data_health"]["shootouts_without_detail"]
        assert len(shootouts_before) >= 1
        target_so_mid = shootouts_before[0]["id_partido"]

        apply_intent(
            fake_root,
            {
                "kind": "health_ignored",
                "op": "upsert",
                "id_partido": target_mid,
                "ignore_kind": "cards",
                "reason": "Pos-partido",
            },
        )
        apply_intent(
            fake_root,
            {
                "kind": "health_ignored",
                "op": "upsert",
                "id_partido": target_so_mid,
                "ignore_kind": "shootout",
                "reason": "Sin datos en COMET",
            },
        )

        build_admin_bundle(
            fake_root,
            tmp_path / "admin_after",
            pipe=pipe,
            stats=stats,
            db_path=DB_PATH,
            current_season=clk.current_season(),
        )
        meta_after = json.loads((tmp_path / "admin_after" / "data" / "meta.json").read_text(encoding="utf-8"))
        dh_after = meta_after["data_health"]
        assert dh_after["summary"]["anomaly_matches_count"] == len(anomalies_before) - 1
        assert dh_after["summary"]["shootouts_without_detail_count"] == len(shootouts_before) - 1
        assert dh_after["summary"]["ignored_anomalies_count"] == 2
        assert all(a["id_partido"] != target_mid for a in dh_after["event_anomalies"])
        assert all(s["id_partido"] != target_so_mid for s in dh_after["shootouts_without_detail"])
        ign_by_key = {(ig["id_partido"], ig["kind"]): ig for ig in dh_after["ignored_anomalies"]}
        assert ign_by_key[(target_mid, "cards")]["reason"] == "Pos-partido"
        assert ign_by_key[(target_so_mid, "shootout")]["reason"] == "Sin datos en COMET"
        assert ign_by_key[(target_so_mid, "shootout")]["shootout_label"].endswith(" p.")
    finally:
        card_row["minuto"] = orig_minuto

    # 3. Deleting entries restores cleanly
    apply_intent(
        fake_root,
        {"kind": "health_ignored", "op": "delete", "id_partido": target_mid, "ignore_kind": "cards"},
    )
    apply_intent(
        fake_root,
        {"kind": "health_ignored", "op": "delete", "id_partido": target_so_mid, "ignore_kind": "shootout"},
    )
    assert HealthIgnoredFile.read(fake_root / "health_ignored.txt").entries == []


def test_after_match_am_card_override_rendering_and_editor() -> None:
    import pytest

    from zfudbalmk.admin.exporter import _fmt_editor_minute
    from zfudbalmk.overrides import CardItem, GoalItem, MatchOverride, parse_override_minute
    from zfudbalmk.site.pages_matches import render_match_page
    from zfudbalmk.text.minutes import (
        AFTER_MATCH_MINUTE,
        BEFORE_MATCH_MINUTE,
        HALF_TIME_MINUTE,
        PENALTY_SHOOTOUT_MINUTE,
        calcular_minuto_sort,
        formatear_minuto_partido,
        is_after_match_minute,
        is_before_match_minute,
        is_half_time_minute,
        is_penalty_shootout_minute,
    )

    # 1. Minute helpers & Pydantic validation: BM, DB/HT, DPS/PSO, AM valid on cards, rejected on goals
    assert parse_override_minute("BM", allow_after_match=True) == BEFORE_MATCH_MINUTE
    assert parse_override_minute("DB", allow_after_match=True) == HALF_TIME_MINUTE
    assert parse_override_minute("ht", allow_after_match=True) == HALF_TIME_MINUTE
    assert parse_override_minute("DPS", allow_after_match=True) == PENALTY_SHOOTOUT_MINUTE
    assert parse_override_minute("pso", allow_after_match=True) == PENALTY_SHOOTOUT_MINUTE
    assert parse_override_minute("AM", allow_after_match=True) == AFTER_MATCH_MINUTE
    assert parse_override_minute("am", allow_after_match=True) == AFTER_MATCH_MINUTE
    assert is_before_match_minute(BEFORE_MATCH_MINUTE) and is_before_match_minute("BM")
    assert is_half_time_minute(HALF_TIME_MINUTE) and is_half_time_minute("DB")
    assert is_penalty_shootout_minute(PENALTY_SHOOTOUT_MINUTE) and is_penalty_shootout_minute("DPS")
    assert is_after_match_minute(AFTER_MATCH_MINUTE) and is_after_match_minute("AM")
    assert formatear_minuto_partido(BEFORE_MATCH_MINUTE, before_match_label="Before the match") == "Before the match"
    assert formatear_minuto_partido(HALF_TIME_MINUTE, half_time_label="At half-time") == "At half-time"
    assert formatear_minuto_partido(PENALTY_SHOOTOUT_MINUTE, penalty_shootout_label="During penalty shootout") == "During penalty shootout"
    assert formatear_minuto_partido(AFTER_MATCH_MINUTE, after_match_label="After the match") == "After the match"
    assert calcular_minuto_sort(BEFORE_MATCH_MINUTE) == -1.0
    assert calcular_minuto_sort(HALF_TIME_MINUTE, duracion_partido=90.0) == 45.99
    assert calcular_minuto_sort(HALF_TIME_MINUTE, duracion_partido=60.0) == 30.99
    assert calcular_minuto_sort(PENALTY_SHOOTOUT_MINUTE) == 997.0
    assert calcular_minuto_sort(AFTER_MATCH_MINUTE) == 999.0
    assert _fmt_editor_minute(BEFORE_MATCH_MINUTE) == "BM"
    assert _fmt_editor_minute(HALF_TIME_MINUTE) == "DB"
    assert _fmt_editor_minute(PENALTY_SHOOTOUT_MINUTE) == "DPS"
    assert _fmt_editor_minute(AFTER_MATCH_MINUTE) == "AM"

    card_bm = CardItem(side="L", jugadora="Тест 0", minuto="BM", tipo="Amarilla")
    card_db = CardItem(side="V", jugadora="Тест 1", minuto="DB", tipo="Amarilla")
    card_dps = CardItem(side="L", jugadora="Тест 2", minuto="DPS", tipo="Roja")
    card_ok = CardItem(side="L", jugadora="Тест 3", minuto="AM", tipo="Roja")
    assert (card_bm.minuto, card_db.minuto, card_dps.minuto, card_ok.minuto) == ("BM", "DB", "DPS", "AM")
    ov = MatchOverride.model_validate(
        {
            "schema": 1,
            "id_partido": 9950256,
            "reason": "Special phase cards",
            "cards": {
                "mode": "replace",
                "items": [
                    {"side": "L", "jugadora": "Тест 0", "minuto": "BM", "tipo": "Amarilla"},
                    {"side": "V", "jugadora": "Тест 1", "minuto": "DB", "tipo": "Amarilla"},
                    {"side": "L", "jugadora": "Тест 2", "minuto": "DPS", "tipo": "Roja"},
                    {"side": "L", "jugadora": "Тест 3", "minuto": "AM", "tipo": "Roja"},
                ],
            },
        }
    )
    assert ov.cards is not None and ov.cards.items and ov.cards.items[2].minuto == "DPS"

    for bad_code in ("BM", "DB", "DPS", "AM"):
        with pytest.raises(ValueError, match="Invalid minute format"):
            GoalItem(side="L", jugadora="Тест", minuto=bad_code, tipo="Normal")

    # 2. Rendered match page displays BM, DB, DPS, and AM cards in timeline order with dividers + badges
    clk = Clock.fixed("2026-12-31T12:00:00+01:00")
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    stats = run_stats(pipe, clk)
    ctx = SiteContext(
        pipe=pipe,
        stats=stats,
        clock=clk,
        logos_existentes_slugs=set(),
        logos_64_existentes=set(),
    )

    target_mid = next(mid for mid, cs in ctx.tarjetas_by_match_id.items() if len(cs) >= 4)
    match_row = next(p for p in pipe.partidos_df if str(p.get("id_partido")) == target_mid)
    cards_for_match = ctx.tarjetas_by_match_id[target_mid]
    orig_mins = [c.get("minuto") for c in cards_for_match]
    try:
        cards_for_match[0]["minuto"] = AFTER_MATCH_MINUTE
        cards_for_match[1]["minuto"] = HALF_TIME_MINUTE
        cards_for_match[2]["minuto"] = PENALTY_SHOOTOUT_MINUTE
        cards_for_match[3]["minuto"] = BEFORE_MATCH_MINUTE
        html = render_match_page(ctx, match_row)
        assert 'class="mp-timeline-divider"' in html
        assert 'class="mp-minute is-after-match"' in html
        assert '<span class="lang-es" title="Antes del partido">AP</span>' in html
        assert '<span class="lang-en" title="Before the match">BM</span>' in html
        assert '<span class="lang-es" title="En el descanso">DE</span>' in html
        assert '<span class="lang-en" title="At half-time">HT</span>' in html
        assert '<span class="lang-es" title="En la tanda de penaltis">PEN</span>' in html
        assert '<span class="lang-en" title="During penalty shootout">PSO</span>' in html
        assert '<span class="lang-es" title="Después del partido">DP</span>' in html
        assert '<span class="lang-en" title="After the match">AM</span>' in html
        # Strict chronological order in timeline: BM < DB < DPS < AM
        assert (
            html.index("Antes del partido")
            < html.index("En el descanso")
            < html.index("En la tanda de penaltis")
            < html.index("Después del partido")
        )
    finally:
        for c, om in zip(cards_for_match, orig_mins):
            c["minuto"] = om


def test_own_goals_credited_to_scoring_team_in_match_summary_timeline_and_snapshot() -> None:
    import re as _re

    from zfudbalmk.site.pages_matches import render_match_page

    clk = Clock.fixed("2026-12-31T12:00:00+01:00")
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    stats = run_stats(pipe, clk)
    ctx = SiteContext(
        pipe=pipe,
        stats=stats,
        clock=clk,
        logos_existentes_slugs=set(),
        logos_64_existentes=set(),
    )

    # 1. Away players scoring own goals for Home (1472088: Istatov 30-0 Plačkovica, 2 away OGs)
    m_home_og = next(p for p in pipe.partidos_df if str(p.get("id_partido")) == "1472088")
    html_home = render_match_page(ctx, m_home_og)
    snap_m = _re.search(
        r'<script type="application/json" id="match-snapshot-data">(.*?)</script>', html_home, _re.DOTALL
    )
    assert snap_m is not None
    snap = json.loads(snap_m.group(1))
    assert len(snap["homeGoals"]) == 30
    assert len(snap["awayGoals"]) == 0
    assert sum(1 for g in snap["homeGoals"] if g["is_autogol"]) == 2

    goals_home_m = _re.search(r'<div class="mp-goals-home">(.*?)</div><div class="mp-goals-away">(.*?)</div>', html_home, _re.DOTALL)
    assert goals_home_m is not None
    assert "Авалаџиска" in goals_home_m.group(1)
    assert "Илијева" in goals_home_m.group(1)
    assert goals_home_m.group(2) == ""

    # Timeline must place own goals on the HOME side with own-goal label
    assert _re.search(
        r'<div class="mp-timeline-event home">.*?Авалаџиска.*?class="mp-og-label".*?<div class="mp-minute">36</div>',
        html_home,
        _re.DOTALL,
    )
    assert not _re.search(
        r'<div class="mp-timeline-event visitor">.*?Авалаџиска',
        html_home,
        _re.DOTALL,
    )

    # 2. Home player scoring own goal for Away (542504: Skopje 2014 3-2 Kočani, 1 home OG at 34')
    m_away_og = next(p for p in pipe.partidos_df if str(p.get("id_partido")) == "542504")
    html_away = render_match_page(ctx, m_away_og)
    snap_m2 = _re.search(
        r'<script type="application/json" id="match-snapshot-data">(.*?)</script>', html_away, _re.DOTALL
    )
    assert snap_m2 is not None
    snap2 = json.loads(snap_m2.group(1))
    assert len(snap2["homeGoals"]) == 3
    assert len(snap2["awayGoals"]) == 2
    assert sum(1 for g in snap2["awayGoals"] if g["is_autogol"]) == 1
    assert _re.search(
        r'<div class="mp-timeline-event visitor">.*?<div class="mp-minute">34</div>.*?Шаќири.*?class="mp-og-label"',
        html_away,
        _re.DOTALL,
    )


def test_rjsmin_preserves_html_classes_and_spacing_in_js_assets() -> None:
    import rjsmin

    for js_path in sorted((REPO_ROOT / "assets" / "js").glob("*.js")):
        mini = str(rjsmin.jsmin(js_path.read_text(encoding="utf-8")))
        assert 'type="button"class=' not in mini, f"Nested template literal corrupted in {js_path.name}"
        assert 'pcmp-h2h-tab${effH2HMode === "teammates" ? "active"' not in mini, (
            f"rjsmin stripped leading space before active class in {js_path.name}"
        )
        assert "${esc(t.tabTeammates)}(" not in mini, (
            f"rjsmin stripped space before count in {js_path.name}"
        )


def test_penalty_shootout_override_and_admin_health_list(tmp_path: Path) -> None:
    from zfudbalmk.admin.exporter import build_admin_bundle
    from zfudbalmk.overrides import MatchOverride, OverridesBundle
    from zfudbalmk.pipeline.events_and_people import build_raw_events
    from zfudbalmk.pipeline.overrides_apply import apply_overrides_to_matches
    from zfudbalmk.site.pages_matches import render_match_page

    # 1. Pydantic validation + override application + raw events extraction
    ov = MatchOverride.model_validate(
        {
            "schema": 1,
            "id_partido": 6056169,
            "reason": "Add shootout kickers from COMET",
            "penalties": {
                "mode": "replace",
                "items": [
                    {"side": "L", "jugadora": "Катерина Милеска", "dorsal": 10, "resultado": "Gol"},
                    {"side": "V", "jugadora": "Сара Ѓорѓиева", "dorsal": 9, "resultado": "Fallado"},
                ],
            },
        }
    )
    clk = Clock.fixed("2026-12-31T12:00:00+01:00")
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    stats = run_stats(pipe, clk)

    base_rec = next(r for r in pipe.resultados_exitosos if str(r.get("id_partido")) == "6056169")
    patched = apply_overrides_to_matches([base_rec], OverridesBundle(match_overrides={"6056169": ov}))
    assert len(patched[0]["penales"]) == 2
    assert patched[0]["penales"][0]["resultado_penal"] == "Gol"
    assert patched[0]["penales"][1]["resultado_penal"] == "Fallado"

    partidos_by_id = {str(p["id_partido"]): p for p in pipe.partidos_df if p.get("id_partido") is not None}
    _, _, pen_rows = build_raw_events(patched, partidos_by_id, set(), pipe.dictionaries)
    assert len(pen_rows) == 2
    assert pen_rows[0]["resultado_penal"] == "Gol"
    assert pen_rows[1]["resultado_penal"] == "Fallado"

    # 2. Match page renders mp-penales-section with scored and missed badges
    ctx = SiteContext(
        pipe=pipe,
        stats=stats,
        clock=clk,
        logos_existentes_slugs=set(),
        logos_64_existentes=set(),
    )
    m_row = next(p for p in pipe.partidos_df if str(p.get("id_partido")) == "6056169")
    orig_pen = ctx.penales_by_match_id.get("6056169")
    try:
        ctx.penales_by_match_id["6056169"] = [
            {
                "id": "katerina_mileska",
                "jugadora": "Катерина Милеска",
                "equipo": m_row["local"],
                "dorsal": 10,
                "resultado_penal": "Gol",
            },
            {
                "id": "sara_gjorgjieva",
                "jugadora": "Сара Ѓорѓиева",
                "equipo": m_row["visitante"],
                "dorsal": 9,
                "resultado_penal": "Fallado",
            },
        ]
        html = render_match_page(ctx, m_row)
        assert 'class="mp-penales-section"' in html
        assert 'class="mp-pen-badge is-scored"' in html
        assert 'class="mp-pen-badge is-missed"' in html
    finally:
        if orig_pen is None:
            ctx.penales_by_match_id.pop("6056169", None)
        else:
            ctx.penales_by_match_id["6056169"] = orig_pen

    # 3. Admin bundle exports shootouts_without_detail in data_health (check with cleared penales_df_unificado)
    orig_pen_df = pipe.penales_df_unificado
    pipe.penales_df_unificado = [r for r in orig_pen_df if str(r.get("id_partido")) != "6056169"]
    try:
        build_admin_bundle(
            REPO_ROOT,
            tmp_path / "admin",
            pipe=pipe,
            stats=stats,
            db_path=DB_PATH,
            current_season=clk.current_season(),
        )
    finally:
        pipe.penales_df_unificado = orig_pen_df
    meta = json.loads((tmp_path / "admin" / "data" / "meta.json").read_text(encoding="utf-8"))
    shootouts = meta["data_health"]["shootouts_without_detail"]
    assert any(s["id_partido"] == "6056169" for s in shootouts)


def test_preview_png_senior_milestones_and_records_streaks() -> None:
    from zfudbalmk.site.pages_matches import render_match_page
    from zfudbalmk.site.pages_players import render_player_page
    from zfudbalmk.site.pages_records import render_records_page
    from zfudbalmk.stats.records import rec_compute_streaks

    clk = Clock.fixed("2027-01-01T12:00:00+01:00")
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    stats = run_stats(pipe, clk)
    ctx = SiteContext(
        pipe=pipe,
        stats=stats,
        clock=clk,
        logos_existentes_slugs=set(),
        logos_64_existentes=set(),
    )

    # 1. Scheduled match preview page includes preview PNG button and JSON payload
    sched = next(p for p in pipe.partidos_df if bool(p.get("es_programado")))
    prev_html = render_match_page(ctx, sched)
    assert 'id="mp-preview-share-btn"' in prev_html
    assert 'id="match-preview-snapshot-data"' in prev_html
    assert "Imagen previa" in prev_html

    # 2. Played shootout match (#6056169) includes penHome/penAway + homePenalties in snapshot JSON
    m_so = next(p for p in pipe.partidos_df if str(p.get("id_partido")) == "6056169")
    so_html = render_match_page(ctx, m_so)
    assert '"penHome":"4"' in so_html
    assert '"penAway":"3"' in so_html or '"penAway":"2"' in so_html
    assert '"homePenalties":[' in so_html

    # 3. Senior player profile renders career milestones with Senior debut
    senior_pl = ctx.player_by_id["eli_jakovska"]
    pl_html = render_player_page(ctx, senior_pl)
    assert 'class="player-milestones-section"' in pl_html
    assert "Debut sénior" in pl_html
    assert "Primer gol sénior" in pl_html
    assert "Hat-tricks (3+ goles)" in pl_html
    assert "Mayor racha goleadora" in pl_html

    # 4. Records page includes club scoring/clean-sheet streaks and player scoring streaks/hat-tricks
    prva_clean = [m for m in stats.rec_partidos_base if m.get("is_prva") and m.get("is_clean_played")]
    assert len(rec_compute_streaks(prva_clean, "scoring", 8)) >= 1
    assert len(rec_compute_streaks(prva_clean, "clean_sheet", 8)) >= 1
    rec_html = render_records_page(ctx)
    assert "Mayores rachas marcando" in rec_html
    assert "Mayores rachas sin encajar" in rec_html
    assert "Mayores rachas goleadoras" in rec_html
    assert "Más hat-tricks (3+ goles)" in rec_html










