"""Tests for recent Spark optimization, dictionaries, ICS calendars, and CDN comparator features."""

from __future__ import annotations

from pathlib import Path

from zfudbalmk.admin.intents import is_allowed_admin_path
from zfudbalmk.clock import Clock
from zfudbalmk.dictionaries import (
    ClassificationStylesFile,
    ClubContinuityFile,
    GradoviFile,
)
from zfudbalmk.pipeline import run_pipeline
from zfudbalmk.site import compute_site_fingerprint, inject_cdn_cmp_base_url
from zfudbalmk.site.calendars import write_ics_calendars
from zfudbalmk.site.context import SiteContext
from zfudbalmk.site.seo import render_service_worker_js
from zfudbalmk.stats import run_stats

REPO_ROOT = Path(__file__).resolve().parents[2]


def test_new_dictionary_writers_roundtrip_byte_identical() -> None:
    for fname, cls in (
        ("gradovi.txt", GradoviFile),
        ("club_continuity.txt", ClubContinuityFile),
        ("classification_styles.txt", ClassificationStylesFile),
    ):
        p = REPO_ROOT / fname
        raw = p.read_text(encoding="utf-8-sig")
        rendered = cls.read(p).render()
        assert rendered == raw, f"Roundtrip mismatch on {fname}"
        assert is_allowed_admin_path(fname) is True


def test_foreign_birth_cities_all_resolved_and_translated() -> None:
    pipe = run_pipeline(REPO_ROOT / "data" / "zfudbalmk.sqlite", REPO_ROOT)
    known_mk = {str(r["mk"]) for r in pipe.dictionaries.mapa_ciudades_long if r.get("mk")}
    unresolved = [
        b["ciudad_nacimiento"]
        for b in pipe.posiciones_procesadas_df
        if b.get("ciudad_nacimiento") and b["ciudad_nacimiento"] not in known_mk
    ]
    assert unresolved == []
    # Check Belgrade, Rio de Janeiro, and İzmir are all present in all 4 languages
    by_mk: dict[str, dict[str, str]] = {}
    for r in pipe.dictionaries.mapa_ciudades_long:
        if r.get("mk") and r.get("lang") and r.get("translated_city"):
            by_mk.setdefault(str(r["mk"]), {})[str(r["lang"])] = str(r["translated_city"])
    assert by_mk["Белград"]["es"] == "Belgrado"
    assert by_mk["Белград"]["en"] == "Belgrade"
    assert by_mk["Рио де Жанеиро"]["es"] == "Río de Janeiro"
    assert by_mk["Измир"]["es"] == "Esmirna"


def test_ics_calendars_deterministic_and_rfc5545_valid(tmp_path: Path) -> None:
    pipe = run_pipeline(REPO_ROOT / "data" / "zfudbalmk.sqlite", REPO_ROOT)
    clk1 = Clock.fixed("2026-12-28T10:00:00+01:00")
    clk2 = Clock.fixed("2026-12-28T18:30:00+01:00")
    stats1 = run_stats(pipe, clk1)
    stats2 = run_stats(pipe, clk2)
    ctx1 = SiteContext(pipe=pipe, stats=stats1, clock=clk1, logos_existentes_slugs=set(), logos_64_existentes=set())
    ctx2 = SiteContext(pipe=pipe, stats=stats2, clock=clk2, logos_existentes_slugs=set(), logos_64_existentes=set())

    out1 = tmp_path / "run1"
    out2 = tmp_path / "run2"
    c1 = write_ics_calendars(ctx1, out1)
    c2 = write_ics_calendars(ctx2, out2)
    assert c1 == c2
    assert c1["competitions"] >= 1
    assert c1["clubs"] >= 1

    ics1 = (out1 / "assets" / "cal" / "all.ics").read_text(encoding="utf-8")
    ics2 = (out2 / "assets" / "cal" / "all.ics").read_text(encoding="utf-8")
    assert ics1 == ics2
    assert "BEGIN:VCALENDAR" in ics1
    assert "X-WR-TIMEZONE:Europe/Skopje" in ics1
    assert "REFRESH-INTERVAL;VALUE=DURATION:PT6H" in ics1
    assert "BEGIN:VEVENT" in ics1
    assert "UID:match-" in ics1
    assert "DTSTART:202" in ics1

    from zfudbalmk.site.calendars import render_cal_subscribe_widget
    widget_html = render_cal_subscribe_widget("assets/cal/all.ics")
    assert "calendar.google.com/calendar/r?cid=webcal%3A%2F%2F" in widget_html


def test_cmp_cdn_placeholder_injection_and_sw_v2(tmp_path: Path) -> None:
    docs = tmp_path / "docs"
    (docs / "assets" / "cmp").mkdir(parents=True)
    (docs / "assets" / "search_data.json").write_text('{"v":2,"items":[]}\n', encoding="utf-8")
    (docs / "assets" / "cmp" / "index.json").write_text('{"v":1,"p":[]}\n', encoding="utf-8")
    cmp_js = docs / "assets" / "player-compare.js"
    cmp_js.write_text('const CDN_CMP_BASE="__CDN_CMP_BASE_URL__";\n', encoding="utf-8")

    fp = compute_site_fingerprint(docs)
    assert fp.cmp_data_sha256 is not None
    assert inject_cdn_cmp_base_url(cmp_js, "https://cdn.jsdelivr.net/gh/MarcosMarinM/zfudbalmk@abc123/cmp") is True
    assert "https://cdn.jsdelivr.net/gh/MarcosMarinM/zfudbalmk@abc123/cmp" in cmp_js.read_text(encoding="utf-8")
    assert inject_cdn_cmp_base_url(cmp_js, "https://example.com/cmp") is False

    sw = render_service_worker_js()
    assert "zfudbalmk-static-v2" in sw
    assert "MAX_PAGE_ENTRIES = 80" in sw
    assert "/assets/snapshots.js" in sw
