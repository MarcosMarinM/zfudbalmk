"""Phase 4 end-to-end parity tests: full site build, DOM parity, 0 404s, determinism, and 108 PNGs."""

from __future__ import annotations

import hashlib
import subprocess
from pathlib import Path

import pytest

from zfudbalmk.clock import Clock
from zfudbalmk.parity import compare_docs_trees
from zfudbalmk.site import BuildOptions, build_site

REPO_ROOT = Path(__file__).resolve().parents[2]
DB_PATH = REPO_ROOT / "data" / "zfudbalmk.sqlite"
GOLDEN_DOCS = REPO_ROOT / "golden" / "docs"
GOLDEN_PNG_MANIFEST = REPO_ROOT / "golden" / "png_manifest.json"


@pytest.fixture(scope="module")
def built_site(tmp_path_factory: pytest.TempPathFactory):
    if not DB_PATH.exists() or not GOLDEN_DOCS.exists():
        pytest.skip("Golden snapshot or SQLite DB not present")
    out_dir = tmp_path_factory.mktemp("py_docs")
    clk = Clock.fixed("2026-12-28T12:00:00+01:00")
    report = build_site(
        BuildOptions(
            repo_root=REPO_ROOT,
            db_path=DB_PATH,
            out_dir=out_dir,
            clock=clk,
            workers=4,
            minify=True,
            clean=True,
            run_linkcheck=True,
        )
    )
    return out_dir, report


@pytest.mark.parity
def test_full_rebuild_speed_and_zero_broken_links(built_site) -> None:
    out_dir, report = built_site
    assert report.total_html == 8674
    assert report.counts == {
        "root_html": 6,
        "natprevaruvanja": 339,
        "natprevari": 3650,
        "igracki": 2617,
        "timovi": 44,
        "sudii": 797,
        "stadioni": 96,
        "staff": 1125,
    }
    assert report.timings_s["total"] <= 45.0, f"Full rebuild exceeded 45s budget: {report.timings_s}"
    assert report.linkcheck is not None
    assert report.linkcheck.ok, report.linkcheck.to_dict()
    assert len(report.linkcheck.broken_html_links) == 0
    assert len(report.linkcheck.broken_json_links) == 0
    assert len(report.linkcheck.broken_search_targets) == 0
    assert len(report.linkcheck.broken_firebase_redirects) == 0
    assert (out_dir / "assets" / "build-meta.js").exists()


@pytest.mark.parity
def test_full_dom_and_four_language_parity(built_site) -> None:
    out_dir, _ = built_site
    parity = compare_docs_trees(GOLDEN_DOCS, out_dir, workers=4)
    assert parity.ok, parity.summary_text()
    assert parity.html_checked == 8674
    assert len(parity.html_unexpected_diffs) == 0
    assert len(parity.non_html_diffs) == 0
    assert len(parity.lang_mismatch_pages) == 0
    assert parity.d1_pages_count == 8668  # all pages except 6 bare redirect stubs


@pytest.mark.parity
def test_build_meta_js_makes_html_and_script_deterministic(
    built_site,
    tmp_path: Path,
) -> None:
    """Decision D1: rebuilding at a different wall-clock timestamp only changes build-meta.js."""
    out_dir_1, _ = built_site
    out_dir_2 = tmp_path / "py_docs_t2"
    # Same day (different hour/minute) so season/default-round stay identical while build timestamp changes
    clk2 = Clock.fixed("2026-12-28T18:45:00+01:00")
    build_site(
        BuildOptions(
            repo_root=REPO_ROOT,
            db_path=DB_PATH,
            out_dir=out_dir_2,
            clock=clk2,
            workers=4,
            minify=True,
            clean=True,
            run_linkcheck=False,
        )
    )
    # Sample across all sections + script.js must be byte-for-byte identical
    for rel in (
        "index.html",
        "arhiva.html",
        "rekordi.html",
        "assets/script.js",
        "assets/style.css",
        "assets/search_data.json",
        "natprevaruvanja/prva_liga_25_26.html",
        "natprevari/1002364.html",
        "timovi/ljuboten.html",
    ):
        h1 = hashlib.sha256((out_dir_1 / rel).read_bytes()).hexdigest()
        h2 = hashlib.sha256((out_dir_2 / rel).read_bytes()).hexdigest()
        assert h1 == h2, f"Non-deterministic output on {rel}"

    # Meanwhile build-meta.js MUST differ (carrying the new timestamp)
    bm1 = (out_dir_1 / "assets" / "build-meta.js").read_text(encoding="utf-8")
    bm2 = (out_dir_2 / "assets" / "build-meta.js").read_text(encoding="utf-8")
    assert bm1 != bm2
    assert "2026-12-28T11:00:00Z" in bm1
    assert "12:00 CET" in bm1
    assert "2026-12-28T17:45:00Z" in bm2
    assert "18:45 CET" in bm2


@pytest.mark.parity
def test_all_108_pngs_bit_for_bit_identical(built_site) -> None:
    if not GOLDEN_PNG_MANIFEST.exists():
        pytest.skip("golden/png_manifest.json not present")
    out_dir, _ = built_site
    res = subprocess.run(
        ["node", str(REPO_ROOT / "scripts" / "verify_png_parity.mjs"), str(out_dir)],
        cwd=REPO_ROOT,
        capture_output=True,
        text=True,
        check=False,
    )
    assert res.returncode == 0, f"PNG parity failed:\n{res.stdout}\n{res.stderr}"
    assert "matched=108/108 mismatches=0" in res.stdout
