"""Tests for SEO metadata, Open Graph, JSON-LD, sitemap.xml, robots.txt, and PWA files."""

from __future__ import annotations

import json
import re
import xml.etree.ElementTree as ET
from pathlib import Path

from zfudbalmk.clock import Clock
from zfudbalmk.pipeline import run_pipeline
from zfudbalmk.site.assets import export_static_assets
from zfudbalmk.site.context import SiteContext
from zfudbalmk.site.pages_matches import list_matches_to_generate, render_match_page
from zfudbalmk.site.pages_players import list_players_to_generate, render_player_page
from zfudbalmk.site.pages_profiles import (
    list_referees_to_generate,
    list_stadiums_to_generate,
    list_staff_to_generate,
    render_referee_page,
    render_stadium_page,
    render_staff_page,
)
from zfudbalmk.site.pages_records import render_records_page
from zfudbalmk.site.pages_root import (
    render_404_page,
    render_about_page,
    render_archive_page,
    render_index_page,
    render_players_page,
    render_teams_page,
)
from zfudbalmk.site.pages_teams import (
    build_team_shared_data,
    list_teams_to_generate,
    render_club_redirect_stubs,
    render_team_page,
)
from zfudbalmk.site.seo import (
    DEFAULT_OG_IMAGE_URL,
    SITE_BASE_URL,
    canonical_url,
    compute_sitemap_lastmod,
    meta_player,
    render_manifest_webmanifest,
    render_robots_txt,
    render_service_worker_js,
    serialize_json_ld,
    write_seo_and_pwa_files,
)
from zfudbalmk.stats import run_stats

REPO_ROOT = Path(__file__).resolve().parents[2]
DB_PATH = REPO_ROOT / "data" / "zfudbalmk.sqlite"
FIREBASE_JSON = REPO_ROOT / "firebase.json"

_RE_JSON_LD = re.compile(r'<script type="application/ld\+json">(.*?)</script>', re.DOTALL)


def test_static_seo_and_pwa_assets_exist_in_repo() -> None:
    for rel in (
        "assets/img/og-default.png",
        "assets/icons/apple-touch-icon.png",
        "assets/icons/icon-192.png",
        "assets/icons/icon-512.png",
        "assets/icons/icon-maskable-512.png",
    ):
        p = REPO_ROOT / rel
        assert p.is_file(), f"Missing static brand asset: {rel}"
        assert p.stat().st_size > 1000


def test_canonical_url_and_json_ld_safety() -> None:
    assert canonical_url("") == f"{SITE_BASE_URL}/"
    assert canonical_url("index.html") == f"{SITE_BASE_URL}/"
    assert canonical_url("timovi/ljuboten.html") == f"{SITE_BASE_URL}/timovi/ljuboten.html"

    # Prevent </script> injection in inline JSON-LD
    out = serialize_json_ld({"name": "</script><img src=x>"})
    assert "</script>" not in out
    assert "<\\/script>" in out


def test_robots_manifest_sw_and_sitemap_generation(tmp_path: Path) -> None:
    (tmp_path / "index.html").write_text("<html></html>", encoding="utf-8")
    (tmp_path / "arhiva.html").write_text("<html></html>", encoding="utf-8")
    (tmp_path / "timovi").mkdir()
    (tmp_path / "timovi" / "ljuboten.html").write_text("<html></html>", encoding="utf-8")
    (tmp_path / "timovi" / "dragon.html").write_text("<html>redirect</html>", encoding="utf-8")
    (tmp_path / "admin").mkdir()
    (tmp_path / "admin" / "index.html").write_text("<html>admin</html>", encoding="utf-8")

    res = write_seo_and_pwa_files(
        tmp_path,
        excluded_html_relpaths={"timovi/dragon.html"},
    )
    assert res["sitemap_urls"] == 3

    robots = (tmp_path / "robots.txt").read_text(encoding="utf-8")
    assert robots == render_robots_txt()
    assert "Disallow: /admin/" in robots
    assert f"Sitemap: {SITE_BASE_URL}/sitemap.xml" in robots

    manifest_raw = (tmp_path / "manifest.webmanifest").read_text(encoding="utf-8")
    assert manifest_raw == render_manifest_webmanifest()
    manifest = json.loads(manifest_raw)
    assert manifest["display"] == "standalone"
    assert manifest["short_name"] == "@zfudbalmk"
    assert len(manifest["icons"]) == 3
    for ic in manifest["icons"]:
        rel_icon = ic["src"].lstrip("/")
        assert (REPO_ROOT / rel_icon).is_file(), f"Manifest icon missing: {rel_icon}"

    sw = (tmp_path / "sw.js").read_text(encoding="utf-8")
    assert sw == render_service_worker_js()
    assert "/admin/" in sw
    assert "/assets/build-meta.js" in sw

    xml_text = (tmp_path / "sitemap.xml").read_text(encoding="utf-8")
    root = ET.fromstring(xml_text)
    ns = {"s": "http://www.sitemaps.org/schemas/sitemap/0.9"}
    locs = [el.text for el in root.findall("s:url/s:loc", ns)]
    assert locs == [
        f"{SITE_BASE_URL}/",
        f"{SITE_BASE_URL}/arhiva.html",
        f"{SITE_BASE_URL}/timovi/ljuboten.html",
    ]
    assert all("dragon.html" not in (u or "") for u in locs)
    assert all("/admin/" not in (u or "") for u in locs)
    assert "<lastmod>" not in xml_text  # Keeps site_fingerprint deterministic across clocks


def test_firebase_json_seo_and_pwa_headers() -> None:
    cfg = json.loads(FIREBASE_JSON.read_text(encoding="utf-8"))
    headers_by_src = {
        h["source"]: {x["key"]: x["value"] for x in h["headers"]}
        for h in cfg["hosting"]["headers"]
    }
    assert "application/manifest+json" in headers_by_src["/manifest.webmanifest"]["Content-Type"]
    assert headers_by_src["/sw.js"]["Cache-Control"] == "no-cache"
    assert "/robots.txt" in headers_by_src
    assert "/sitemap.xml" in headers_by_src
    assert "/assets/og-default.png" in headers_by_src
    assert "/assets/icons/**" in headers_by_src


def test_rendered_pages_have_seo_og_pwa_and_json_ld(tmp_path: Path) -> None:
    clk = Clock.fixed("2026-12-28T12:00:00+01:00")
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    stats = run_stats(pipe, clk)
    slugs, logos64 = export_static_assets(
        REPO_ROOT,
        tmp_path,
        clk,
        mapa_nombres_latinos=pipe.dictionaries.mapa_nombres_latinos,
    )
    assert (tmp_path / "assets" / "og-default.png").is_file()
    assert (tmp_path / "assets" / "icons" / "apple-touch-icon.png").is_file()
    assert (tmp_path / "assets" / "icons" / "icon-192.png").is_file()
    assert (tmp_path / "assets" / "icons" / "icon-512.png").is_file()
    assert (tmp_path / "assets" / "icons" / "icon-maskable-512.png").is_file()

    ctx = SiteContext(
        pipe=pipe,
        stats=stats,
        clock=clk,
        logos_existentes_slugs=slugs,
        logos_64_existentes=logos64,
    )
    shared = build_team_shared_data(ctx)

    # 1. Homepage
    home_html = render_index_page(ctx)
    assert f'<link rel="canonical" href="{SITE_BASE_URL}/"/>' in home_html
    assert '<meta name="description" content="' in home_html
    assert "Women&#39;s Football in Macedonia" in home_html or "Women's Football in Macedonia" in home_html
    assert '<meta name="google-site-verification" content="WTLOR-eR9_ovPdsvUFcfC_Nzz_0Cj_x_VYQeUw4HeN0"/>' in home_html
    assert f'<meta property="og:image" content="{DEFAULT_OG_IMAGE_URL}"/>' in home_html
    assert '<link rel="manifest" href="./manifest.webmanifest"/>' in home_html
    assert '<link rel="apple-touch-icon" sizes="180x180" href="./assets/icons/apple-touch-icon.png"/>' in home_html
    assert "navigator.serviceWorker.register('/sw.js')" in home_html
    m_ld = _RE_JSON_LD.search(home_html)
    assert m_ld is not None
    home_ld = json.loads(m_ld.group(1))
    assert home_ld["@type"] == "WebSite"
    assert "zfudbalmk" in home_ld["alternateName"]
    assert "Women's Football Macedonia" in home_ld["alternateName"]

    # 2. Other root pages
    for html_str, expected_canon in (
        (render_archive_page(ctx), f"{SITE_BASE_URL}/arhiva.html"),
        (render_teams_page(ctx), f"{SITE_BASE_URL}/klubovi.html"),
        (render_players_page(ctx), f"{SITE_BASE_URL}/fudbalerki.html"),
        (render_records_page(ctx), f"{SITE_BASE_URL}/rekordi.html"),
        (render_about_page(ctx), f"{SITE_BASE_URL}/za-proektot.html"),
    ):
        assert f'<link rel="canonical" href="{expected_canon}"/>' in html_str
        assert '<meta name="twitter:card" content="summary_large_image"/>' in html_str

    # 3. Team page + redirect stub canonical + external CDN logos + BreadcrumbList + hreflang
    assert 'hreflang="en"' in home_html
    assert 'hreflang="x-default"' in home_html
    assert "https://cdn.jsdelivr.net/gh/MarcosMarinM/zfudbalmk@main/Logos/" in home_html

    tm = list_teams_to_generate(ctx)[0]
    tm_html = render_team_page(ctx, tm, shared)
    m_tm_ld = _RE_JSON_LD.search(tm_html)
    assert m_tm_ld is not None
    tm_ld = json.loads(m_tm_ld.group(1))
    assert isinstance(tm_ld, list)
    assert tm_ld[0]["@type"] == "SportsTeam"
    assert tm_ld[1]["@type"] == "BreadcrumbList"
    assert '<link rel="manifest" href="../manifest.webmanifest"/>' in tm_html

    stubs = render_club_redirect_stubs(ctx)
    assert stubs
    sample_stub = next(iter(stubs.values()))
    assert f'<link rel="canonical" href="{SITE_BASE_URL}/timovi/' in sample_stub

    # 3b. 404 page (root-relative assets, noindex, no hreflang)
    html_404 = render_404_page(ctx)
    assert 'data-root-relative="1"' in html_404
    assert '<meta name="robots" content="noindex, nofollow"/>' in html_404
    assert 'href="/assets/style.css"' in html_404
    assert "hreflang=" not in html_404

    # 4. Player page (profile OG type + Person + BreadcrumbList JSON-LD + no DOB leak)
    pl = list_players_to_generate(ctx)[0]
    pl_html = render_player_page(ctx, pl)
    assert '<meta property="og:type" content="profile"/>' in pl_html
    m_pl_ld = _RE_JSON_LD.search(pl_html)
    assert m_pl_ld is not None
    pl_ld = json.loads(m_pl_ld.group(1))
    assert isinstance(pl_ld, list)
    assert pl_ld[0]["@type"] == "Person"
    assert pl_ld[1]["@type"] == "BreadcrumbList"
    assert "birthDate" not in pl_ld[0]

    # Under-16 privacy double-check on meta_player directly
    minor_meta = meta_player(
        ctx,
        {
            "id": "minor_test",
            "PlayerName_mk": "Тест Јуниорка",
            "PlayerName_en": "Test Juniorka",
            "fecha_nacimiento": "2012-05-01",
        },
        apps=5,
        goals=2,
    )
    assert "2012" not in minor_meta.description
    assert isinstance(minor_meta.json_ld, list)
    assert "birthDate" not in minor_meta.json_ld[0]

    # 5. Match, referee, stadium, staff pages
    m_row = list_matches_to_generate(ctx)[0]
    m_html = render_match_page(ctx, m_row)
    m_m_ld = _RE_JSON_LD.search(m_html)
    assert m_m_ld is not None
    m_ld = json.loads(m_m_ld.group(1))
    assert m_ld[0]["@type"] == "SportsEvent"
    assert m_ld[1]["@type"] == "BreadcrumbList"

    ref_nm, ref_sl = list_referees_to_generate(ctx)[0]
    ref_html = render_referee_page(ctx, ref_nm, ref_sl)
    assert '<meta property="og:type" content="profile"/>' in ref_html

    est_nm, est_sl = list_stadiums_to_generate(ctx)[0]
    est_html = render_stadium_page(ctx, est_nm, est_sl)
    m_e_ld = _RE_JSON_LD.search(est_html)
    assert m_e_ld is not None
    est_ld = json.loads(m_e_ld.group(1))
    assert est_ld[0]["@type"] == "StadiumOrArena"
    assert est_ld[1]["@type"] == "BreadcrumbList"

    st_nm, st_sl = list_staff_to_generate(ctx)[0]
    st_html = render_staff_page(ctx, st_nm, st_sl)
    assert '<meta property="og:type" content="profile"/>' in st_html

    # 6. Deterministic sitemap lastmod from played match dates
    lastmod = compute_sitemap_lastmod(ctx)
    assert "index.html" in lastmod
    assert re.match(r"^\d{4}-\d{2}-\d{2}$", lastmod["index.html"])
    assert lastmod == compute_sitemap_lastmod(ctx)

    # 7. Player comparator box + sharded static JSON export
    assert 'id="player-compare-box"' in pl_html
    assert (tmp_path / "assets" / "player-compare.js").is_file()
    from zfudbalmk.site.assets import write_player_compare_data

    cmp_summary = write_player_compare_data(ctx, tmp_path)
    assert cmp_summary["players"] > 2000
    assert cmp_summary["matches"] > 3000
    assert (tmp_path / "assets" / "cmp" / "index.json").is_file()
    assert (tmp_path / "assets" / "cmp" / "matches.json").is_file()
    assert (tmp_path / "assets" / "cmp" / "b00.json").is_file()
    assert (tmp_path / "assets" / "cmp" / "b31.json").is_file()

    # 8. Standings per-leg splits (only activated once that leg has started)
    from zfudbalmk.site.pages_competitions import _render_bloque_clasificacion_con_splits

    st_p26 = _render_bloque_clasificacion_con_splits(ctx, ctx.comp_by_id["prva_liga_26_27"], "prva_liga_26_27")
    assert 'data-split-dim="venue"' in st_p26
    assert 'data-split-dim="leg"' in st_p26
    assert 'data-split-panel="home|leg1"' in st_p26
    assert 'data-split-panel="away|leg2"' in st_p26
    assert 'data-standings-split="leg3"' not in st_p26

    st_p25 = _render_bloque_clasificacion_con_splits(ctx, ctx.comp_by_id["prva_liga_25_26"], "prva_liga_25_26")
    assert 'data-split-panel="home|leg3"' in st_p25
    assert 'data-split-panel="away|leg3"' in st_p25

    st_v26 = _render_bloque_clasificacion_con_splits(ctx, ctx.comp_by_id["vtora_liga_26_27"], "vtora_liga_26_27")
    assert 'data-split-dim="leg"' not in st_v26
    assert 'data-standings-split="leg1"' not in st_v26
