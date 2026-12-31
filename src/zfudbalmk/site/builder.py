"""Full parallel static site builder for zfudbalmk (target < 45 s full rebuild)."""

from __future__ import annotations

import multiprocessing
import shutil
import time
from concurrent.futures import ProcessPoolExecutor
from dataclasses import dataclass, field
from pathlib import Path
from typing import Any

from ..admin.exporter import build_admin_bundle
from ..clock import Clock
from ..pipeline import run_pipeline
from ..stats import run_stats
from .assets import (
    compute_asset_versions,
    export_static_assets,
    write_player_compare_data,
    write_search_data,
    write_today_data,
)
from .calendars import write_ics_calendars
from .context import ARCHIVOS, CARPETAS, SiteContext
from .escape import compact_html_whitespace
from .fingerprint import compute_site_fingerprint
from .linkcheck import LinkCheckReport, check_site_links
from .pages_competitions import render_all_competition_pages
from .pages_matches import list_matches_to_generate, render_match_page
from .pages_players import list_players_to_generate, render_player_page
from .pages_profiles import (
    list_referees_to_generate,
    list_stadiums_to_generate,
    list_staff_to_generate,
    render_referee_page,
    render_stadium_page,
    render_staff_page,
)
from .pages_records import render_records_page
from .pages_root import (
    render_404_page,
    render_about_page,
    render_archive_page,
    render_index_page,
    render_players_page,
    render_schedule_page,
    render_teams_page,
)
from .pages_teams import (
    TeamSharedData,
    build_team_shared_data,
    list_teams_to_generate,
    render_club_redirect_stubs,
    render_team_page,
)
from .seo import compute_sitemap_lastmod, write_seo_and_pwa_files

# Module-level state inherited via fork COW by worker processes (zero pickling!)
_FORK_CTX: SiteContext | None = None
_FORK_OUT_DIR: Path | None = None
_FORK_MINIFY: bool = True
_FORK_TEAM_SHARED: TeamSharedData | None = None


def _write_html(path: Path, html_str: str, *, minify: bool) -> None:
    content = compact_html_whitespace(html_str) if minify else html_str
    path.write_text(content, encoding="utf-8")


def _worker_run_shard(tasks: list[tuple[str, Any]]) -> dict[str, int]:
    """Execute a mixed shard of page-rendering tasks inside a forked worker."""
    ctx = _FORK_CTX
    out_dir = _FORK_OUT_DIR
    minify = _FORK_MINIFY
    shared = _FORK_TEAM_SHARED
    assert ctx is not None and out_dir is not None

    counts: dict[str, int] = {}
    for kind, payload in tasks:
        if kind == "match":
            mid = str(payload["id_partido"])
            html = render_match_page(ctx, payload)
            _write_html(out_dir / CARPETAS["partidos"] / f"{mid}.html", html, minify=minify)
        elif kind == "player":
            pid = str(payload["id"])
            html = render_player_page(ctx, payload)
            _write_html(out_dir / CARPETAS["jugadoras"] / f"{pid}.html", html, minify=minify)
        elif kind == "referee":
            nm, sl = payload
            html = render_referee_page(ctx, nm, sl)
            _write_html(out_dir / CARPETAS["arbitros"] / f"{sl}.html", html, minify=minify)
        elif kind == "stadium":
            nm, sl = payload
            html = render_stadium_page(ctx, nm, sl)
            _write_html(out_dir / CARPETAS["estadios"] / f"{sl}.html", html, minify=minify)
        elif kind == "staff":
            nm, sl = payload
            html = render_staff_page(ctx, nm, sl)
            _write_html(out_dir / CARPETAS["staff"] / f"{sl}.html", html, minify=minify)
        elif kind == "team":
            assert shared is not None
            sl = ctx.club_slug(payload)
            html = render_team_page(ctx, payload, shared)
            _write_html(out_dir / CARPETAS["timovi"] / f"{sl}.html", html, minify=minify)
        counts[kind] = counts.get(kind, 0) + 1
    return counts


@dataclass
class BuildOptions:
    repo_root: Path
    db_path: Path
    out_dir: Path
    clock: Clock
    cdn_search_data_url: str | None = None
    minify: bool = True
    minify_assets: bool = True
    workers: int = 4
    clean: bool = True
    run_linkcheck: bool = True
    include_admin: bool = True
    private_bio_path: Path | None = None


@dataclass
class BuildReport:
    out_dir: Path
    timings_s: dict[str, float] = field(default_factory=dict)
    counts: dict[str, int] = field(default_factory=dict)
    total_html: int = 0
    site_fingerprint: str = ""
    search_data_sha256: str | None = None
    cmp_data_sha256: str | None = None
    fingerprinted_files: int = 0
    linkcheck: LinkCheckReport | None = None

    def to_dict(self) -> dict[str, Any]:
        return {
            "out_dir": str(self.out_dir),
            "timings_s": {k: round(v, 3) for k, v in self.timings_s.items()},
            "counts": dict(sorted(self.counts.items())),
            "total_html": self.total_html,
            "site_fingerprint": self.site_fingerprint,
            "search_data_sha256": self.search_data_sha256,
            "cmp_data_sha256": self.cmp_data_sha256,
            "fingerprinted_files": self.fingerprinted_files,
            "linkcheck": self.linkcheck.to_dict() if self.linkcheck is not None else None,
        }


def build_site(opts: BuildOptions) -> BuildReport:
    """Build the entire static site into ``opts.out_dir`` and validate internal links."""
    global _FORK_CTX, _FORK_OUT_DIR, _FORK_MINIFY, _FORK_TEAM_SHARED

    t_start = time.perf_counter()
    report = BuildReport(out_dir=opts.out_dir)

    # 1. Pipeline
    t0 = time.perf_counter()
    pipe = run_pipeline(
        opts.db_path,
        opts.repo_root,
        private_bio_path=opts.private_bio_path,
    )
    report.timings_s["pipeline"] = time.perf_counter() - t0

    # 2. Stats
    t0 = time.perf_counter()
    stats = run_stats(pipe, opts.clock)
    report.timings_s["stats"] = time.perf_counter() - t0

    # 3. Prepare clean output directories & export static assets
    t0 = time.perf_counter()
    out_dir = opts.out_dir.resolve()
    if opts.clean and out_dir.exists():
        shutil.rmtree(out_dir)
    out_dir.mkdir(parents=True, exist_ok=True)
    for folder in (
        CARPETAS["assets"],
        CARPETAS["competiciones"],
        CARPETAS["partidos"],
        CARPETAS["jugadoras"],
        CARPETAS["timovi"],
        CARPETAS["arbitros"],
        CARPETAS["estadios"],
        CARPETAS["staff"],
    ):
        (out_dir / folder).mkdir(parents=True, exist_ok=True)

    logos_slugs, logos_64 = export_static_assets(
        opts.repo_root,
        out_dir,
        opts.clock,
        mapa_nombres_latinos=pipe.dictionaries.mapa_nombres_latinos,
        cdn_search_url=opts.cdn_search_data_url,
        minify=opts.minify_assets,
    )
    report.timings_s["assets"] = time.perf_counter() - t0

    # 4. Build SiteContext & TeamSharedData + write search_data.json
    t0 = time.perf_counter()
    ctx = SiteContext(
        pipe=pipe,
        stats=stats,
        clock=opts.clock,
        logos_existentes_slugs=logos_slugs,
        logos_64_existentes=logos_64,
        asset_versions=compute_asset_versions(out_dir / CARPETAS["assets"]),
    )
    team_shared = build_team_shared_data(ctx)
    write_search_data(ctx, out_dir)
    write_player_compare_data(ctx, out_dir)
    write_today_data(ctx, out_dir)
    write_ics_calendars(ctx, out_dir)
    report.timings_s["context_and_search"] = time.perf_counter() - t0

    # 5. Render root pages, competition pages, and redirect stubs in main process (~2s)
    t0 = time.perf_counter()
    root_pages: list[tuple[str, str]] = [
        ("index.html", render_index_page(ctx)),
        (f"{ARCHIVOS['partidos']}.html", render_schedule_page(ctx)),
        (f"{ARCHIVOS['archive']}.html", render_archive_page(ctx)),
        (f"{ARCHIVOS['teams']}.html", render_teams_page(ctx)),
        (f"{ARCHIVOS['players']}.html", render_players_page(ctx)),
        (f"{ARCHIVOS['about']}.html", render_about_page(ctx)),
        (f"{ARCHIVOS['records']}.html", render_records_page(ctx)),
        ("404.html", render_404_page(ctx)),
    ]
    for fn, html in root_pages:
        _write_html(out_dir / fn, html, minify=opts.minify)
    report.counts["root_html"] = len(root_pages)

    comp_pages = render_all_competition_pages(ctx)
    comp_dir = out_dir / CARPETAS["competiciones"]
    for fn, html in comp_pages.items():
        _write_html(comp_dir / fn, html, minify=opts.minify)
    report.counts["natprevaruvanja"] = len(comp_pages)

    redirect_stubs = render_club_redirect_stubs(ctx)
    timovi_dir = out_dir / CARPETAS["timovi"]
    for fn, html in redirect_stubs.items():
        (timovi_dir / fn).write_text(html, encoding="utf-8")
    report.counts["timovi_redirects"] = len(redirect_stubs)

    # Build parallel work queue for matches, players, teams, referees, stadiums, staff
    tasks: list[tuple[str, Any]] = []
    for tm in list_teams_to_generate(ctx):
        tasks.append(("team", tm))
    for m in list_matches_to_generate(ctx):
        tasks.append(("match", m))
    for pl in list_players_to_generate(ctx):
        tasks.append(("player", pl))
    for item in list_referees_to_generate(ctx):
        tasks.append(("referee", item))
    for item in list_stadiums_to_generate(ctx):
        tasks.append(("stadium", item))
    for item in list_staff_to_generate(ctx):
        tasks.append(("staff", item))

    _FORK_CTX = ctx
    _FORK_OUT_DIR = out_dir
    _FORK_MINIFY = opts.minify
    _FORK_TEAM_SHARED = team_shared

    try:
        n_workers = max(1, int(opts.workers))
        if n_workers == 1:
            shard_counts = [_worker_run_shard(tasks)]
        else:
            shards = [tasks[i::n_workers] for i in range(n_workers)]
            mp_ctx = multiprocessing.get_context("fork")
            with ProcessPoolExecutor(max_workers=n_workers, mp_context=mp_ctx) as ex:
                shard_counts = list(ex.map(_worker_run_shard, shards))
    finally:
        _FORK_CTX = None
        _FORK_OUT_DIR = None
        _FORK_TEAM_SHARED = None

    kind_to_section = {
        "match": "natprevari",
        "player": "igracki",
        "referee": "sudii",
        "stadium": "stadioni",
        "staff": "staff",
        "team": "timovi",
    }
    for sc in shard_counts:
        for k, v in sc.items():
            sec = kind_to_section.get(k, k)
            report.counts[sec] = report.counts.get(sec, 0) + v
    report.counts["timovi"] = report.counts.get("timovi", 0) + report.counts.pop("timovi_redirects", 0)
    report.total_html = sum(report.counts.values())
    report.timings_s["render"] = time.perf_counter() - t0

    # 5b. Export /admin/ SPA + deterministic JSON catalogs (excluded from search_data.json)
    if opts.include_admin and (opts.repo_root / "admin").is_dir():
        t0 = time.perf_counter()
        build_admin_bundle(
            opts.repo_root,
            out_dir / "admin",
            pipe=pipe,
            stats=stats,
            db_path=opts.db_path,
            current_season=opts.clock.current_season(),
        )
        report.timings_s["admin"] = time.perf_counter() - t0

    # 5c. SEO & PWA root files (robots.txt, sitemap.xml, manifest.webmanifest, sw.js)
    t0 = time.perf_counter()
    excluded_relpaths = {f"{CARPETAS['timovi']}/{fn}" for fn in redirect_stubs} | {"404.html"}
    lastmod_map = compute_sitemap_lastmod(ctx)
    seo_counts = write_seo_and_pwa_files(
        out_dir,
        excluded_html_relpaths=excluded_relpaths,
        lastmod_by_rel=lastmod_map,
    )
    report.counts["sitemap_urls"] = seo_counts["sitemap_urls"]
    report.timings_s["seo_pwa"] = time.perf_counter() - t0

    # 6. Deterministic site fingerprint (excludes assets/build-meta.js per Decision D1)
    t0 = time.perf_counter()
    fp = compute_site_fingerprint(out_dir)
    report.site_fingerprint = fp.site_fingerprint
    report.search_data_sha256 = fp.search_data_sha256
    report.cmp_data_sha256 = fp.cmp_data_sha256
    report.fingerprinted_files = fp.file_count
    report.timings_s["fingerprint"] = time.perf_counter() - t0

    # 7. Zero-404 link check + firebase.json redirects audit
    if opts.run_linkcheck:
        t0 = time.perf_counter()
        fb_path = opts.repo_root / "firebase.json"
        report.linkcheck = check_site_links(
            out_dir,
            firebase_json_path=fb_path if fb_path.exists() else None,
        )
        report.timings_s["linkcheck"] = time.perf_counter() - t0

    report.timings_s["total"] = time.perf_counter() - t_start
    return report
