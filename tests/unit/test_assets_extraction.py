"""Tests verifying static CSS/JS minification, snapshot markers, build-meta.js, and search_data.json."""
from __future__ import annotations

import subprocess
from pathlib import Path

from zfudbalmk.clock import Clock
from zfudbalmk.pipeline import run_pipeline
from zfudbalmk.site.assets import (
    SNAPSHOT_MARKERS,
    build_search_data_payload,
    export_static_assets,
)
from zfudbalmk.site.context import SiteContext
from zfudbalmk.stats import run_stats

REPO_ROOT = Path(__file__).resolve().parents[2]


def test_snapshot_markers_present_in_snapshots_js() -> None:
    js_src = (REPO_ROOT / "assets" / "js" / "snapshots.js").read_text(encoding="utf-8")
    for marker in SNAPSHOT_MARKERS:
        assert marker in js_src, f"Missing snapshot marker in assets/js/snapshots.js: {marker!r}"


def test_export_static_assets_minifies_css_and_js_and_builds_search_data(tmp_path: Path) -> None:
    clk = Clock.fixed("2026-12-28T12:00:00+01:00")
    pipe = run_pipeline(REPO_ROOT / "data" / "zfudbalmk.sqlite", REPO_ROOT)
    stats = run_stats(pipe, clk)

    slugs, logos64 = export_static_assets(
        REPO_ROOT,
        tmp_path,
        clk,
        mapa_nombres_latinos=pipe.dictionaries.mapa_nombres_latinos,
        minify=True,
    )
    css_src_len = (REPO_ROOT / "assets" / "css" / "style.css").stat().st_size
    js_src_len = (REPO_ROOT / "assets" / "js" / "script.js").stat().st_size
    css_out = tmp_path / "assets" / "style.css"
    js_out = tmp_path / "assets" / "script.js"

    assert css_out.stat().st_size < css_src_len
    assert js_out.stat().st_size < js_src_len
    assert "__CDN_SEARCH_DATA_URL__" in js_out.read_text(encoding="utf-8")
    snap_out = tmp_path / "assets" / "snapshots.js"
    assert snap_out.is_file()
    assert snap_out.stat().st_size < (REPO_ROOT / "assets" / "js" / "snapshots.js").stat().st_size
    cmp_out = tmp_path / "assets" / "player-compare.js"
    assert cmp_out.is_file()
    assert "__CDN_CMP_BASE_URL__" in cmp_out.read_text(encoding="utf-8")
    assert (tmp_path / "assets" / "build-meta.js").is_file()
    assert (tmp_path / "assets" / "cities.json").is_file()
    assert len(slugs) > 0
    assert len(logos64) > 0

    ctx = SiteContext(
        pipe=pipe,
        stats=stats,
        clock=clk,
        logos_existentes_slugs=slugs,
        logos_64_existentes=logos64,
    )
    search_payload = build_search_data_payload(ctx)
    assert search_payload["v"] == 2
    assert all(it[1] != "" for it in search_payload["items"])
    player_ids = {it[1] for it in search_payload["items"] if it[0] == "p"}
    assert "aleyna_yildiz" in player_ids
    assert "aleyna_yldz" not in player_ids
    assert "mila_pavlovska" in player_ids
    assert "mila_pavloska" in player_ids


def test_render_snapshot_mjs_loads_from_assets_js() -> None:
    res = subprocess.run(
        [
            "node",
            "-e",
            (
                "import fs from 'node:fs';"
                "const s = fs.readFileSync('assets/js/snapshots.js', 'utf8');"
                "const a = s.indexOf('function roundRect(ctx, x, y, w, h, r) {');"
                "const b = s.indexOf('// >>> MATCH_SNAPSHOT_RENDER_END');"
                "const c = s.indexOf('// >>> SCORERS_SNAPSHOT_RENDER_START');"
                "const d = s.indexOf('// >>> SCORERS_SNAPSHOT_RENDER_END');"
                "if (a < 0 || b <= a || c < 0 || d <= c) process.exit(1);"
                "console.log('OK', b - a, d - c);"
            ),
        ],
        cwd=REPO_ROOT,
        capture_output=True,
        text=True,
        check=True,
    )
    assert res.stdout.startswith("OK")
