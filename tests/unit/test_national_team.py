"""Unit and integration tests for Macedonia women's national teams (Reprezentacija)."""
from __future__ import annotations

from pathlib import Path

from zfudbalmk.admin.intents import apply_intent, is_allowed_admin_path
from zfudbalmk.clock import Clock
from zfudbalmk.dictionaries import (
    MAKEDONIJA_MK,
    IntMatchEntry,
    IntMatchesFile,
    build_country_resolver_maps,
    format_nt_tournament_names,
    is_macedonia_team,
    load_dictionaries,
    resolve_country_iso_mk,
)
from zfudbalmk.pipeline.runner import run_pipeline_from_matches
from zfudbalmk.scraper.parsers.izvestaj import parse_izvestaj_html
from zfudbalmk.scraper.parsers.najava import enriquecer_con_najava, parse_najava_html
from zfudbalmk.site.calendars import write_ics_calendars
from zfudbalmk.site.context import SiteContext
from zfudbalmk.site.pages_competitions import render_competition_pages
from zfudbalmk.site.pages_matches import render_match_page
from zfudbalmk.site.pages_players import render_player_page
from zfudbalmk.site.pages_profiles import render_staff_page
from zfudbalmk.site.pages_records import render_records_page
from zfudbalmk.stats.runner import run_stats

REPO_ROOT = Path(__file__).resolve().parents[2]


def test_country_translations_spelling_and_no_north_macedonia() -> None:
    dicts = load_dictionaries(REPO_ROOT)
    by_key = {str(r.get("key") or "").lower(): r for r in dicts.mapa_traducciones_paises}

    assert by_key["xk"]["es"] == "Kósovo"
    assert by_key["ba"]["es"] == "Bosnia y Hercegovina"
    for lg in ("mk", "sq", "es", "en"):
        val = str(by_key["mk"].get(lg) or "")
        low = val.lower()
        assert "north" not in low
        assert "norte" not in low
        assert "северна" not in low
        assert "veriut" not in low

    name_to_iso, iso_to_mk = build_country_resolver_maps(dicts.mapeo_completo, dicts.mapa_traducciones_paises)
    for raw_mk in ("Macedonia", "North Macedonia", "FYR Macedonia", "Мацедониа", "Македонија"):
        assert is_macedonia_team(raw_mk, name_to_iso, iso_to_mk)
        assert resolve_country_iso_mk(raw_mk, name_to_iso, iso_to_mk) == ("mk", MAKEDONIJA_MK)

    # Comet quirks & typos
    assert resolve_country_iso_mk("Lichtenstein", name_to_iso, iso_to_mk)[0] == "li"
    assert resolve_country_iso_mk("Rusia", name_to_iso, iso_to_mk)[0] == "ru"
    assert resolve_country_iso_mk("Italia", name_to_iso, iso_to_mk)[0] == "it"
    assert resolve_country_iso_mk("Hungria", name_to_iso, iso_to_mk)[0] == "hu"
    assert resolve_country_iso_mk("Moldavija", name_to_iso, iso_to_mk)[0] == "md"
    assert resolve_country_iso_mk("Romanija", name_to_iso, iso_to_mk)[0] == "ro"
    assert resolve_country_iso_mk("Bosnia-Herzegovina", name_to_iso, iso_to_mk)[0] == "ba"
    assert resolve_country_iso_mk("England", name_to_iso, iso_to_mk)[0] == "gb-eng"
    assert resolve_country_iso_mk("Kosovo", name_to_iso, iso_to_mk)[0] == "xk"


def test_nt_tournament_formatter_four_languages() -> None:
    names = format_nt_tournament_names(
        "2025 WEURO - WEQ League Stage - Grp C2", categoria="A", tipo="official", season_year="2025"
    )
    assert names["mk"] == "Квалификации за ЕП 2025 (Ц2)"
    assert names["es"] == "Clasificación Eurocopa 2025 (C2)"
    assert names["en"] == "UEFA Women's EURO 2025 Qualifiers (C2)"

    uwnl = format_nt_tournament_names(
        "2027 FIFA Women's World Cup - UWNL League Stage - Grp C6", categoria="A", tipo="official", season_year="2027"
    )
    assert uwnl["mk"] == "Лига на нации 2025 (Ц6)"
    assert uwnl["es"] == "Liga de Naciones 2025 (C6)"

    euro22 = format_nt_tournament_names(
        "2021 European Women's Championship - Group Stage - GrpG", categoria="A", tipo="official", season_year="2021"
    )
    assert euro22["mk"] == "Квалификации за ЕП 2022 (Г)"
    assert euro22["es"] == "Clasificación Eurocopa 2022 (G)"

    wwc23 = format_nt_tournament_names(
        "2023 FIFA Women's World Cup - Qualifying round group stage - Grp D", categoria="A", tipo="official", season_year="2023"
    )
    assert wwc23["mk"] == "Квалификации за СП 2023 (Д)"
    assert wwc23["es"] == "Clasificación Mundial 2023 (D)"

    fr = format_nt_tournament_names("Friendly", categoria="A", tipo="friendly", season_year="2024")
    assert "Пријателски" in fr["mk"]
    assert "amistoso" in fr["es"].lower()
    assert "friendly" in fr["en"].lower()


def test_izvestaj_preserves_nt_header_score_and_rejects_php_warning() -> None:
    # 1. International match where header is 1:9 and only 1 MK goal appears in events
    html_nt = """
    <html><body>
      <div class="ffm-match-header__name">Macedonia</div>
      <div class="ffm-match-header__name">Slovenia</div>
      <div class="ffm-match-header__goal">1</div>
      <div class="ffm-match-header__goal">9</div>
      <div class="ffm-match-meta__details"><span>09.04.2024</span><span>15:00</span></div>
      <div class="ffm-rez__oneteam">
        <div class="ffm-rez__start">
          <div class="ffm-rez__name"><span>Andonova Natasa</span><span>10</span></div>
          <div class="ffm-rez__evts"><div class="ev goal"><span>12'</span></div></div>
        </div>
      </div>
      <div class="ffm-rez__oneteam"></div>
    </body></html>
    """
    parsed = parse_izvestaj_html(html_nt, "9846539", is_international=True)
    assert parsed is not None
    assert parsed["partido_info"]["goles_local"] == 1
    assert parsed["partido_info"]["goles_visitante"] == 9
    assert len(parsed["goles"]) == 1

    # 2. Broken stub with PHP Warning in score -> None (NOT 0-0!)
    html_warn = """
    <html><body>
      <div class="ffm-match-header__name">Macedonia</div>
      <div class="ffm-match-header__name">Moldavija</div>
      <div class="ffm-match-header__goal">Warning: Undefined array key 0</div>
      <div class="ffm-match-header__goal">Warning: Undefined array key 1</div>
      <div class="ffm-rez__oneteam"></div>
      <div class="ffm-rez__oneteam"></div>
    </body></html>
    """
    parsed_w = parse_izvestaj_html(html_warn, "9835182", is_international=True)
    assert parsed_w is not None
    assert parsed_w["partido_info"]["goles_local"] is None
    assert parsed_w["partido_info"]["goles_visitante"] is None

    # 3. Najava enrichment in international mode keeps clean English country names
    najava_html = """
    <html><body>
      <div class="ffm-match-header__name">Мацедониа</div>
      <div class="ffm-match-header__name">Словениа</div>
      <div class="ffm-match-meta__details"><span>09.04.2024</span><span>15:00</span></div>
    </body></html>
    """
    najava_info = parse_najava_html(najava_html, "9846539")
    assert najava_info is not None
    enriched = enriquecer_con_najava(parsed, najava_info, is_international=True)
    assert enriched["partido_info"]["local"] == "Macedonia"
    assert enriched["partido_info"]["visitante"] == "Slovenia"


def test_end_to_end_3phase_ade_skip_lists_and_site_rendering(tmp_path: Path) -> None:
    dicts = load_dictionaries(REPO_ROOT)
    # Register synthetic international match ID 8800001
    dicts.int_matches["8800001"] = IntMatchEntry(
        id_partido="8800001",
        categoria="A",
        tipo="official",
        comp_comet_id=9846464,
        comp_name="2025 WEURO - WEQ League Stage - Grp C2",
    )

    dom_match = {
        "id_partido": "7700001",
        "partido_info": {
            "id_partido": "7700001",
            "competicion_nombre": "Прва ЖФЛ",
            "competicion_temporada": "24/25",
            "jornada": "1",
            "fecha": "01.03.2025",
            "hora": "14:00",
            "estadio": "Тренинг центар „Петар Милошевски“",
            "local": "Љуботен",
            "visitante": "Тиверија",
            "goles_local": 2,
            "goles_visitante": 0,
            "es_programado": False,
            "es_cancelado": False,
            "es_resultado_oficial": False,
        },
        "estadio": "Тренинг центар „Петар Милошевски“",
        "alineacion_local": [
            {"nombre": "Петрова Ана", "dorsal": 10, "tipo": "Titular", "es_portera": False, "es_capitana": True},
        ],
        "alineacion_visitante": [
            {"nombre": "Стојанова Марија", "dorsal": 9, "tipo": "Titular", "es_portera": False, "es_capitana": False},
        ],
        "goles": [
            {"jugadora": "Петрова Ана", "equipo_jugadora": "Љуботен", "equipo_acreditado": "Љуботен", "minuto": 20, "dorsal": 10, "tipo": "Normal"},
            {"jugadora": "Петрова Ана", "equipo_jugadora": "Љуботен", "equipo_acreditado": "Љуботен", "minuto": 55, "dorsal": 10, "tipo": "Normal"},
        ],
        "tarjetas": [],
        "penales": [],
        "cambios_local": [],
        "cambios_visitante": [],
        "oficiales_delegacion": [
            {"rol": "Главен судија", "nombre": "Пројковска Ивана"},
        ],
        "staff_local": [{"rol": "head_coach", "nombre": "Изов Кирил"}],
        "staff_visitante": [],
    }

    nt_match = {
        "id_partido": "8800001",
        "partido_info": {
            "id_partido": "8800001",
            "competicion_nombre": "2025 WEURO - WEQ League Stage - Grp C2",
            "competicion_temporada": "2025",
            "jornada": "1",
            "fecha": "05.04.2025",
            "hora": "15:00",
            "estadio": "Тренинг центар „Петар Милошевски“",
            "local": "Macedonia",
            "visitante": "Bosnia-Herzegovina",
            "goles_local": 2,
            "goles_visitante": 1,
            "es_programado": False,
            "es_cancelado": False,
            "es_resultado_oficial": False,
        },
        "estadio": "Тренинг центар „Петар Милошевски“",
        "alineacion_local": [
            {"nombre": "Petrova Ana", "dorsal": 10, "tipo": "Titular", "es_portera": False, "es_capitana": True},
            {"nombre": "Diaspora Elena", "dorsal": 7, "tipo": "Titular", "es_portera": False, "es_capitana": False},
        ],
        "alineacion_visitante": [
            {"nombre": "Milena Nikolic", "dorsal": 9, "tipo": "Titular", "es_portera": False, "es_capitana": True},
        ],
        "goles": [
            {"jugadora": "Petrova Ana", "equipo_jugadora": "Macedonia", "equipo_acreditado": "Macedonia", "minuto": 15, "dorsal": 10, "tipo": "Normal"},
            {"jugadora": "Diaspora Elena", "equipo_jugadora": "Macedonia", "equipo_acreditado": "Macedonia", "minuto": 60, "dorsal": 7, "tipo": "Normal"},
            {"jugadora": "Milena Nikolic", "equipo_jugadora": "Bosnia-Herzegovina", "equipo_acreditado": "Bosnia-Herzegovina", "minuto": 77, "dorsal": 9, "tipo": "Normal"},
        ],
        "tarjetas": [],
        "penales": [],
        "cambios_local": [],
        "cambios_visitante": [],
        "oficiales_delegacion": [
            {"rol": "Main referee", "nombre": "Ewa Augustyn (Poland)"},
            {"rol": "4th official", "nombre": "Ivana Projkovska (Macedonia)"},
        ],
        "staff_local": [{"rol": "head_coach", "nombre": "Kiril Izov"}],
        "staff_visitante": [{"rol": "head_coach", "nombre": "Samira Hurem"}],
    }

    clk = Clock.fixed("2025-05-01T12:00:00+02:00")
    pipe_dom_only = run_pipeline_from_matches([dom_match], dicts)
    pipe_both = run_pipeline_from_matches([dom_match, nt_match], dicts)
    stats = run_stats(pipe_both, clock=clk)

    # 1. Domestic player ID untouched & linked to Macedonia NT
    dom_ids_before = {a["nombre"]: a["id"] for a in pipe_dom_only.apariciones_df}
    ap_nt_ana = [a for a in pipe_both.apariciones_df if a["id_partido"] == "8800001" and a["nombre"] == "Ана Петрова"]
    assert len(ap_nt_ana) == 1
    assert ap_nt_ana[0]["id"] == dom_ids_before["Ана Петрова"]

    # 2. Foreign opponent excluded from jugadoras_stats_df; diaspora NT-only player included
    by_id = {p["id"]: p for p in stats.jugadoras_stats_df}
    assert not any(pid.startswith("nt_opp_") for pid in by_id)
    assert any(p["is_nt_only"] and p["NT_Played"] == 1 and p["Played"] == 0 for p in stats.jugadoras_stats_df)
    ana_row = by_id[dom_ids_before["Ана Петрова"]]
    assert ana_row["Played"] == 1 and ana_row["Goals"] == 2  # Club-only totals!
    assert ana_row["NT_Played"] == 1 and ana_row["NT_Goals"] == 1  # Separate NT totals!

    # 3. Set-difference skip lists: shared domestic stadium & MK ref NOT skipped; foreign ref & foreign coach skipped!
    assert "trening_centar_petar_milosevski" not in stats.stadium_ids_to_skip
    assert "ivana_projkovska" not in stats.referee_ids_to_skip
    assert "ewa_augustyn" in stats.referee_ids_to_skip
    assert "Samira Hurem" in stats.staff_names_to_skip
    assert "Кирил Изов" not in stats.staff_names_to_skip

    # 4. Records separation
    assert all(not p.get("es_partido_seleccion") for p in stats.rec_partidos_base)
    assert len(stats.rec_nt_partidos_base) == 1

    # 5. Render site pages & verify zero broken foreign links, flags, and Spanish spelling
    ctx = SiteContext(
        pipe=pipe_both,
        stats=stats,
        clock=clk,
        logos_existentes_slugs=set(),
        logos_64_existentes=set(),
    )
    assert ctx.iso_by_mk.get("Босна и Херцеговина") == "ba"
    assert ctx.iso_by_mk.get("Косово") == "xk"

    reprez_comp = next(c for c in pipe_both.competiciones_unicas_df if c["competicion_id"] == "reprezentacija")
    hub_pages = render_competition_pages(ctx, reprez_comp)
    hub_html = hub_pages["reprezentacija.html"]
    assert "Bosnia y Hercegovina" in hub_html
    assert "circle-flags/flags/ba.svg" in hub_html
    assert "circle-flags/flags/mk.svg" in hub_html
    assert "North Macedonia" not in hub_html
    assert "Macedonia del Norte" not in hub_html

    nt_p_row = next(p for p in pipe_both.partidos_df if p["id_partido"] == "8800001")
    match_html = render_match_page(ctx, nt_p_row)
    assert "Milena Nikolic" in match_html
    assert "nt_opp_" not in match_html  # Never leak ephemeral ID or link foreign opponent!
    assert "Samira Hurem" in match_html
    assert "staff/samira_hurem.html" not in match_html
    assert "staff/kiril_izov.html" in match_html
    assert "sudii/ewa_augustyn.html" not in match_html
    assert "sudii/ivana_projkovska.html" in match_html
    assert "stadioni/trening_centar_petar_milosevski.html" in match_html

    # Player pages (club+NT and NT-only)
    ana_html = render_player_page(ctx, ana_row)
    assert "player-nt-chip" in ana_html
    assert "⚽" not in ana_html
    diaspora_row = next(p for p in stats.jugadoras_stats_df if p["is_nt_only"])
    diaspora_html = render_player_page(ctx, diaspora_row)
    assert "stats-summary-card--nt" in diaspora_html
    assert "player-compare-box" not in diaspora_html

    # Staff page has dedicated NT block
    staff_html = render_staff_page(ctx, "Кирил Изов", "kiril-izov")
    assert "sp-nt-section" in staff_html
    assert "nt_staff_section_title" not in staff_html

    # Records page has 5th national team tab
    rec_html = render_records_page(ctx)
    assert 'data-standings-split="national"' in rec_html

    # ICS calendars stay domestic-only (no reprezentacija.ics)
    cal_counts = write_ics_calendars(ctx, tmp_path)
    assert "national_team" not in cal_counts
    assert not (tmp_path / "assets" / "cal" / "reprezentacija.ics").exists()


def test_int_matches_file_writer_and_admin_intent(tmp_path: Path) -> None:
    assert is_allowed_admin_path("int_matches.txt")
    res = apply_intent(
        tmp_path,
        {
            "kind": "int_match",
            "op": "upsert",
            "id_partido": "9846539",
            "categoria": "A",
            "tipo": "official",
            "comp_comet_id": "9846464",
            "comp_name": "2025 WEURO - WEQ",
        },
    )
    assert res["path"] == "int_matches.txt"
    doc = IntMatchesFile.read(tmp_path / "int_matches.txt")
    assert len(doc.entries) == 1
    assert doc.entries[0][0] == "9846539"

    apply_intent(tmp_path, {"kind": "int_match", "op": "delete", "id_partido": "9846539"})
    doc2 = IntMatchesFile.read(tmp_path / "int_matches.txt")
    assert doc2.entries == []


def test_scrape_international_matches_state_machine(tmp_path: Path) -> None:
    from datetime import datetime
    from zoneinfo import ZoneInfo

    from zfudbalmk.db import Database
    from zfudbalmk.scraper.international import scrape_international_matches

    (tmp_path / "int_matches.txt").write_text(
        "# id_partido,categoria,tipo,comp_comet_id,comp_name\n"
        "9846539,A,official,9846464,2025 WEURO - WEQ\n"
        "9838199,A,official,9838110,2027 WWC - UWNL\n",
        encoding="utf-8",
    )

    class _FakeClient:
        def __init__(self) -> None:
            self.calls: list[tuple[str, str]] = []

        def fetch_izvestaj(self, mid: int | str) -> str | None:
            self.calls.append(("izvestaj", str(mid)))
            if str(mid) == "9846539":
                return (
                    '<html><body>'
                    '<div class="ffm-match-header__name">Macedonia</div>'
                    '<div class="ffm-match-header__name">Slovenia</div>'
                    '<div class="ffm-match-header__goal">0</div>'
                    '<div class="ffm-match-header__goal">5</div>'
                    '<div class="ffm-match-meta__details"><span>09.04.2024</span><span>15:00</span></div>'
                    '<div class="ffm-rez__oneteam"><div class="ffm-rez__start">'
                    '<div class="ffm-rez__name"><span>Andonova Natasa</span><span>10</span></div>'
                    '</div></div><div class="ffm-rez__oneteam"></div>'
                    '</body></html>'
                )
            return None

    client = _FakeClient()
    ahora = datetime(2026, 4, 1, 12, 0, tzinfo=ZoneInfo("Europe/Skopje"))
    ahora_iso = ahora.isoformat()

    db_path = tmp_path / "test.sqlite"
    with Database(db_path) as db:
        db.init_schema()
        cache: dict[str, dict] = {}
        cache_ids: set[str] = set()
        tracking: dict[str, dict] = {
            # Already archived -> must skip with 0 HTTP requests
            "9838199": {"id_partido": "9838199", "estado": "Archived"},
        }
        counts = {"considered": 0, "skipped": 0, "processed": 0}

        def _save_tr(mid: str, estado: str, *_a, **_kw) -> dict:
            row = {"id_partido": mid, "estado": estado}
            tracking[mid] = row
            return row

        def _save_mt(mid: str, rec: dict, *, change_kind: str, tracking_kwargs: dict) -> None:
            cache[mid] = rec
            cache_ids.add(mid)
            counts["processed"] += 1
            _save_tr(mid, tracking_kwargs["estado"])

        stopped = scrape_international_matches(
            client=client,  # type: ignore[arg-type]
            db=db,
            cache=cache,
            cache_ids=cache_ids,
            tracking_by_id=tracking,
            ids_excl_all=set(),
            official_lookup={},
            int_matches_path=tmp_path / "int_matches.txt",
            int_comps_root=tmp_path,
            ahora=ahora,
            ahora_iso=ahora_iso,
            force_check=False,
            dry_run=False,
            run_id=None,
            time_limit_hit=lambda: False,
            save_tracking=_save_tr,
            save_match_and_tracking=_save_mt,
            record_modified=lambda _mid: None,
            fetch_najava_parsed=lambda _mid, consultar_delegiranje=False: None,
            on_considered=lambda: counts.__setitem__("considered", counts["considered"] + 1),
            on_skipped=lambda: counts.__setitem__("skipped", counts["skipped"] + 1),
            on_processed=lambda: counts.__setitem__("processed", counts["processed"] + 1),
        )

    assert not stopped
    assert counts["considered"] == 2
    assert counts["skipped"] == 1
    assert counts["processed"] == 1
    assert client.calls == [("izvestaj", "9846539")]
    assert tracking["9846539"]["estado"] == "Archived"
    assert cache["9846539"]["partido_info"]["goles_visitante"] == 5
