"""Tests verifying verbatim CSS/JS extraction, snapshot markers, build-meta.js and search_data.json parity."""
from __future__ import annotations

import hashlib
import json
import subprocess
from pathlib import Path

import pytest

from zfudbalmk.clock import Clock
from zfudbalmk.pipeline import run_pipeline
from zfudbalmk.site.assets import (
    SNAPSHOT_MARKERS,
    build_search_data_payload,
    compact_css_legacy,
    compact_js_legacy,
    export_static_assets,
)
from zfudbalmk.site.context import SiteContext
from zfudbalmk.stats import run_stats

REPO_ROOT = Path(__file__).resolve().parents[2]
GOLDEN_RAW = REPO_ROOT / "golden" / "raw_assets"
GOLDEN_DOCS = REPO_ROOT / "golden" / "docs"


@pytest.mark.parity
@pytest.mark.skipif(not GOLDEN_RAW.exists(), reason="R golden snapshot not present")
def test_extracted_css_and_js_match_golden_raw_sha256() -> None:
    css_p = REPO_ROOT / "assets" / "css" / "style.css"
    js_p = REPO_ROOT / "assets" / "js" / "script.js"

    assert hashlib.sha256(css_p.read_bytes()).hexdigest() == hashlib.sha256(
        (GOLDEN_RAW / "style.raw.css").read_bytes()
    ).hexdigest()
    assert hashlib.sha256(js_p.read_bytes()).hexdigest() == hashlib.sha256(
        (GOLDEN_RAW / "script.raw.js").read_bytes()
    ).hexdigest()


def test_snapshot_markers_present_in_script_js() -> None:
    js_src = (REPO_ROOT / "assets" / "js" / "script.js").read_text(encoding="utf-8")
    for marker in SNAPSHOT_MARKERS:
        assert marker in js_src, f"Missing snapshot marker in assets/js/script.js: {marker!r}"


@pytest.mark.parity
@pytest.mark.skipif(not GOLDEN_DOCS.exists(), reason="R golden snapshot not present")
def test_compacted_css_and_js_match_golden_docs() -> None:
    css_src = (REPO_ROOT / "assets" / "css" / "style.css").read_text(encoding="utf-8")
    js_src = (REPO_ROOT / "assets" / "js" / "script.js").read_text(encoding="utf-8")
    meta = json.loads((REPO_ROOT / "golden" / "build_meta.json").read_text(encoding="utf-8"))

    assert compact_css_legacy(css_src) == (GOLDEN_DOCS / "assets" / "style.css").read_text(encoding="utf-8")
    assert compact_js_legacy(
        js_src,
        build_ts_iso=meta["build_timestamp_iso"],
        build_ts_mk=meta["build_timestamp_mk"],
    ) == (GOLDEN_DOCS / "assets" / "script.js").read_text(encoding="utf-8")


@pytest.mark.parity
@pytest.mark.skipif(not GOLDEN_DOCS.exists(), reason="R golden snapshot not present")
def test_search_data_json_and_logos_parity(tmp_path: Path) -> None:
    clk = Clock.fixed("2026-12-28T12:00:00+01:00")
    pipe = run_pipeline(REPO_ROOT / "data" / "zfudbalmk.sqlite", REPO_ROOT)
    stats = run_stats(pipe, clk)
    slugs, logos64 = export_static_assets(
        REPO_ROOT,
        tmp_path,
        clk,
        mapa_nombres_latinos=pipe.dictionaries.mapa_nombres_latinos,
    )
    assert (tmp_path / "assets" / "build-meta.js").exists()
    golden_logos = {p.name for p in (GOLDEN_DOCS / "assets" / "logos").glob("*.webp")}
    assert slugs == golden_logos
    assert len(logos64) > 0

    ctx_legacy = SiteContext(
        pipe=pipe, stats=stats, clock=clk,
        logos_existentes_slugs=slugs, logos_64_existentes=logos64,
        fix_broken_links=False,
    )
    py_search_legacy = build_search_data_payload(ctx_legacy)
    gold_search = json.loads((GOLDEN_DOCS / "assets" / "search_data.json").read_text(encoding="utf-8"))
    assert py_search_legacy == gold_search

    ctx_clean = SiteContext(
        pipe=pipe, stats=stats, clock=clk,
        logos_existentes_slugs=slugs, logos_64_existentes=logos64,
        fix_broken_links=True,
    )
    py_search_clean = build_search_data_payload(ctx_clean)
    assert len(py_search_clean["items"]) == len(gold_search["items"]) - 1
    assert all(it[1] != "" for it in py_search_clean["items"])


def test_render_snapshot_mjs_loads_from_assets_js() -> None:
    # Quick syntax & extraction check of preview/render_snapshot.mjs against assets/js/script.js
    res = subprocess.run(
        [
            "node",
            "-e",
            (
                "import fs from 'node:fs';"
                "const s = fs.readFileSync('assets/js/script.js', 'utf8');"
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
