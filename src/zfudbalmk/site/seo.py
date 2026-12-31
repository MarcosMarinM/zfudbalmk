"""SEO metadata, Open Graph, JSON-LD structured data, sitemap.xml, robots.txt, and PWA files."""

from __future__ import annotations

import datetime as dt
import json
import os
import re
from collections.abc import Mapping
from dataclasses import dataclass
from pathlib import Path
from typing import TYPE_CHECKING, Any
from xml.sax.saxutils import escape as xml_escape

from ..dictionaries import resolver_club_canonico
from ..text.slug import generar_id_seguro
from .context import ARCHIVOS, CARPETAS

if TYPE_CHECKING:
    from .context import SiteContext

SITE_BASE_URL = "https://zfudbalmk.web.app"
SITE_NAME = "@zfudbalmk"
GOOGLE_SITE_VERIFICATION = "WTLOR-eR9_ovPdsvUFcfC_Nzz_0Cj_x_VYQeUw4HeN0"
DEFAULT_OG_IMAGE_REL = "assets/og-default.png"
DEFAULT_OG_IMAGE_URL = f"{SITE_BASE_URL}/{DEFAULT_OG_IMAGE_REL}"
DEFAULT_OG_IMAGE_WIDTH = 1200
DEFAULT_OG_IMAGE_HEIGHT = 630
DEFAULT_OG_IMAGE_ALT = "@zfudbalmk — Женски фудбал во Македонија · Women's Football in Macedonia"
DEFAULT_DESCRIPTION = (
    "Женски фудбал во Македонија · Резултати, табели, статистика и архива. "
    "Women's football in Macedonia: results, standings, players, clubs & stats (@zfudbalmk)."
)

_RE_DMY = re.compile(r"^\s*(\d{1,2})\.(\d{1,2})\.(\d{4})\s*$")
_RE_YMD = re.compile(r"^\s*(\d{4})-(\d{1,2})-(\d{1,2})")


@dataclass(frozen=True)
class PageMeta:
    """Per-page SEO, Open Graph, and JSON-LD metadata."""

    canonical_path: str | None
    description: str
    og_type: str = "website"
    og_title: str | None = None
    og_description: str | None = None
    og_image_url: str | None = None
    og_image_alt: str | None = None
    robots: str | None = None
    json_ld: dict[str, Any] | list[dict[str, Any]] | None = None
    google_site_verification: str | None = None


def _breadcrumb_ld(items: list[tuple[str, str | None]]) -> dict[str, Any]:
    """Build Schema.org BreadcrumbList JSON-LD from `(name, canonical_path)` pairs."""
    elems: list[dict[str, Any]] = []
    for pos, (name, cpath) in enumerate(items, start=1):
        el: dict[str, Any] = {
            "@type": "ListItem",
            "position": pos,
            "name": name,
        }
        if cpath is not None:
            el["item"] = canonical_url(cpath)
        elems.append(el)
    return {
        "@context": "https://schema.org",
        "@type": "BreadcrumbList",
        "itemListElement": elems,
    }


def _merge_json_ld(
    primary: dict[str, Any] | None,
    breadcrumb: dict[str, Any] | None,
) -> dict[str, Any] | list[dict[str, Any]] | None:
    if primary is not None and breadcrumb is not None:
        return [primary, breadcrumb]
    return primary or breadcrumb


def meta_404() -> PageMeta:
    """Metadata for multilingual 404 page (noindex, no canonical/hreflang)."""
    return PageMeta(
        canonical_path=None,
        description="404 — Страницата не е пронајдена / Page not found (@zfudbalmk).",
        robots="noindex, nofollow",
    )


def canonical_url(canonical_path: str, *, base_url: str = SITE_BASE_URL) -> str:
    """Build absolute canonical URL for a relative output path."""
    base = base_url.rstrip("/")
    rel = canonical_path.lstrip("/")
    if not rel or rel == "index.html":
        return f"{base}/"
    return f"{base}/{rel}"


def truncate_description(text: str, max_len: int = 165) -> str:
    """Normalise whitespace and cleanly truncate meta descriptions."""
    clean = " ".join(str(text or "").split())
    if len(clean) <= max_len:
        return clean
    cut = clean[: max_len - 1].rsplit(" ", 1)[0].rstrip(" ,;:-·")
    return f"{cut}…" if cut else f"{clean[: max_len - 1]}…"


def bilingual_label(mk: str, lat: str | None) -> str:
    """Combine Macedonian Cyrillic name with Latin variant when distinct."""
    mk_c = " ".join(str(mk or "").split())
    lat_c = " ".join(str(lat or "").split())
    if lat_c and lat_c.lower() != mk_c.lower():
        return f"{mk_c} ({lat_c})"
    return mk_c


def serialize_json_ld(data: dict[str, Any] | list[dict[str, Any]]) -> str:
    """Compact JSON-LD safe for inline HTML <script type='application/ld+json'>."""
    raw = json.dumps(data, ensure_ascii=False, separators=(",", ":"))
    return raw.replace("</", "<\\/")


def _parse_iso_date(val: Any) -> str | None:
    if val is None:
        return None
    s = str(val).strip()
    if not s or s.upper() == "NA":
        return None
    m_dmy = _RE_DMY.match(s)
    if m_dmy:
        try:
            d = dt.date(int(m_dmy.group(3)), int(m_dmy.group(2)), int(m_dmy.group(1)))
            return d.isoformat()
        except ValueError:
            return None
    m_ymd = _RE_YMD.match(s)
    if m_ymd:
        try:
            d = dt.date(int(m_ymd.group(1)), int(m_ymd.group(2)), int(m_ymd.group(3)))
            return d.isoformat()
        except ValueError:
            return None
    return None


def _entity_name(ctx: SiteContext, name_mk: str | None, lang: str) -> str:
    if not name_mk:
        return ""
    ent = ctx.entity_by_mk.get(name_mk)
    if ent is not None:
        val = ent.get(f"translated_name_{lang}")
        if val and str(val).strip():
            return str(val).strip()
    return str(name_mk).strip()


# ---------------------------------------------------------------------------
# Page-specific metadata builders
# ---------------------------------------------------------------------------
def meta_home(ctx: SiteContext) -> PageMeta:
    season = ctx.temporada_actual
    desc = truncate_description(
        f"Женски фудбал во Македонија ({season} и архива од 2013) · "
        "Women's football in Macedonia: results, league tables, top scorers, clubs & player stats (@zfudbalmk)."
    )
    json_ld = {
        "@context": "https://schema.org",
        "@type": "WebSite",
        "name": SITE_NAME,
        "alternateName": [
            "zfudbalmk",
            "Женски фудбал во Македонија",
            "Женски фудбал Македонија",
            "Ženski fudbal Makedonija",
            "Women's Football Macedonia",
            "Macedonian Women's Football",
        ],
        "description": (
            "Independent archive and statistics database for women's football in Macedonia: "
            "First League, Second League, Cup, youth leagues, clubs, players and records."
        ),
        "url": canonical_url(""),
        "inLanguage": ["mk", "sq", "es", "en"],
        "sameAs": [
            "https://www.instagram.com/zfudbalmk/",
            "https://github.com/MarcosMarinM/zfudbalmk",
        ],
    }
    return PageMeta(
        canonical_path="",
        description=desc,
        og_type="website",
        json_ld=json_ld,
        google_site_verification=GOOGLE_SITE_VERIFICATION,
    )


def meta_archive(ctx: SiteContext) -> PageMeta:
    n_comps = len(ctx.pipe.competiciones_unicas_df)
    desc = truncate_description(
        f"Архива на {n_comps} натпреварувања (2013–) · "
        "Macedonian women's football archive: First League, Second League, Cup, play-offs & youth leagues (@zfudbalmk)."
    )
    return PageMeta(canonical_path=f"{ARCHIVOS['archive']}.html", description=desc)


def meta_schedule(ctx: SiteContext) -> PageMeta:
    season = ctx.temporada_actual
    desc = truncate_description(
        f"Распоред и следни натпревари ({season}) · "
        "Upcoming fixtures across Macedonian women's football: First League, Second League, Cup & youth leagues (@zfudbalmk)."
    )
    return PageMeta(canonical_path=f"{ARCHIVOS['partidos']}.html", description=desc)


def meta_teams_directory(ctx: SiteContext, count: int) -> PageMeta:
    desc = truncate_description(
        f"{count} женски фудбалски клубови во Македонија · "
        "Women's football clubs in Macedonia: squads, history, H2H records & season stats (@zfudbalmk)."
    )
    return PageMeta(canonical_path=f"{ARCHIVOS['teams']}.html", description=desc)


def meta_players_directory(ctx: SiteContext, count: int) -> PageMeta:
    desc = truncate_description(
        f"{count} фудбалерки во македонскиот женски фудбал · "
        "Macedonian women's football players directory: appearances, goals, minutes & career stats (@zfudbalmk)."
    )
    return PageMeta(canonical_path=f"{ARCHIVOS['players']}.html", description=desc)


def meta_records(ctx: SiteContext) -> PageMeta:
    desc = truncate_description(
        "Историски рекорди и серии во македонскиот женски фудбал · "
        "All-time records, honours, top scorers & streaks in Macedonian women's football (@zfudbalmk)."
    )
    return PageMeta(canonical_path=f"{ARCHIVOS['records']}.html", description=desc)


def meta_about(ctx: SiteContext) -> PageMeta:
    desc = truncate_description(
        "За проектот @zfudbalmk — independent archive and statistics database for women's football in Macedonia "
        "in Macedonian, Albanian, Spanish and English."
    )
    return PageMeta(canonical_path=f"{ARCHIVOS['about']}.html", description=desc)


def meta_competition(
    ctx: SiteContext,
    comp_info: dict[str, Any],
    *,
    filename: str,
    section: str = "hub",
) -> PageMeta:
    mk_nm = str(comp_info.get("nombre_completo_mk") or comp_info.get("competicion_nombre") or "")
    en_nm = str(comp_info.get("nombre_completo_en") or "")
    label = bilingual_label(mk_nm, en_nm)
    section_desc = {
        "hub": f"{label} — резултати, табела и статистика · Macedonian women's football results, standings & stats (@zfudbalmk).",
        "raspored": f"Распоред и резултати / Fixtures & results for {label} — Macedonian women's football (@zfudbalmk).",
        "tabela": f"Табела / Standings for {label} — points, goal difference, form & home/away splits (@zfudbalmk).",
        "strelci": f"Стрелци / Top scorers for {label} — goals, minutes & goals per match (@zfudbalmk).",
        "golmanki": f"Голманки / Goalkeepers stats for {label} — goals conceded, clean sheets & minutes (@zfudbalmk).",
        "disciplinska": f"Дисциплина / Disciplinary stats for {label} — yellow & red cards (@zfudbalmk).",
    }.get(section, f"{label} — Macedonian women's football stats & results (@zfudbalmk).")
    cpath = f"{CARPETAS['competiciones']}/{filename}"
    comp_id = str(comp_info.get("competicion_id") or "")
    hub_cpath = f"{CARPETAS['competiciones']}/{comp_id}.html" if comp_id else cpath
    section_names_mk = {
        "raspored": "Распоред и резултати",
        "tabela": "Табела",
        "strelci": "Стрелци",
        "golmanki": "Голманки",
        "disciplinska": "Дисциплина",
    }
    crumbs: list[tuple[str, str | None]] = [
        ("Натпреварувања", f"{ARCHIVOS['archive']}.html"),
        (mk_nm or label, hub_cpath),
    ]
    if section != "hub" and section in section_names_mk:
        crumbs.append((section_names_mk[section], cpath))
    return PageMeta(
        canonical_path=cpath,
        description=truncate_description(section_desc),
        json_ld=_breadcrumb_ld(crumbs),
    )


def meta_team(
    ctx: SiteContext,
    team_mk: str,
    slug: str,
    *,
    total_matches: int = 0,
    aliases_mk: list[str] | None = None,
    logo_url: str | None = None,
) -> PageMeta:
    team_en = _entity_name(ctx, team_mk, "en")
    label = bilingual_label(team_mk, team_en)
    parts = [f"{label} — women's football club in Macedonia"]
    if aliases_mk:
        parts.append(f"порано / formerly: {', '.join(aliases_mk)}")
    if total_matches > 0:
        parts.append(f"{total_matches} matches")
    desc = truncate_description(
        f"{' · '.join(parts)}. Резултати, состав, H2H & stats on @zfudbalmk."
    )
    alt_names: list[str] = []
    if team_en and team_en != team_mk:
        alt_names.append(team_en)
    for al in aliases_mk or []:
        if al and al != team_mk and al not in alt_names:
            alt_names.append(al)
        al_en = _entity_name(ctx, al, "en")
        if al_en and al_en != team_mk and al_en not in alt_names:
            alt_names.append(al_en)
    cpath = f"{CARPETAS['timovi']}/{slug}.html"
    json_ld: dict[str, Any] = {
        "@context": "https://schema.org",
        "@type": "SportsTeam",
        "name": team_mk,
        "sport": "Women's Football",
        "url": canonical_url(cpath),
    }
    if logo_url and not logo_url.endswith("NOLOGO.webp"):
        json_ld["logo"] = (
            logo_url if logo_url.startswith(("http://", "https://")) else canonical_url(logo_url)
        )
    if alt_names:
        json_ld["alternateName"] = alt_names if len(alt_names) > 1 else alt_names[0]
    crumbs = _breadcrumb_ld([("Клубови", f"{ARCHIVOS['teams']}.html"), (team_mk, cpath)])
    return PageMeta(
        canonical_path=cpath,
        description=desc,
        og_type="website",
        json_ld=_merge_json_ld(json_ld, crumbs),
    )


def meta_player(
    ctx: SiteContext,
    p_row: dict[str, Any],
    *,
    apps: int = 0,
    goals: int = 0,
    clubs_mk: list[str] | None = None,
) -> PageMeta:
    """Build player SEO metadata without exposing sensitive DOB for privacy."""
    pid = str(p_row.get("id") or "")
    name_mk = str(p_row.get("PlayerName_mk") or pid)
    name_en = str(p_row.get("PlayerName_en") or "")
    label = bilingual_label(name_mk, name_en)

    stat_bits: list[str] = []
    if apps > 0:
        stat_bits.append(f"{apps} apps")
    if goals > 0:
        stat_bits.append(f"{goals} goals")
    if clubs_mk:
        shown = ", ".join(clubs_mk[:3])
        stat_bits.append(shown)

    detail = f" ({', '.join(stat_bits)})" if stat_bits else ""
    desc = truncate_description(
        f"{label}{detail} — профил на фудбалерка / Macedonian women's football player profile & career stats · @zfudbalmk."
    )
    cpath = f"{CARPETAS['jugadoras']}/{pid}.html"
    json_ld: dict[str, Any] = {
        "@context": "https://schema.org",
        "@type": "Person",
        "name": name_mk,
        "jobTitle": "Women's football player",
        "url": canonical_url(cpath),
    }
    if name_en and name_en.lower() != name_mk.lower():
        json_ld["alternateName"] = name_en
    crumbs = _breadcrumb_ld([("Фудбалерки", f"{ARCHIVOS['players']}.html"), (name_mk, cpath)])
    return PageMeta(
        canonical_path=cpath,
        description=desc,
        og_type="profile",
        json_ld=_merge_json_ld(json_ld, crumbs),
    )


def meta_match(
    ctx: SiteContext,
    partido: dict[str, Any],
    *,
    estadio_mk: str | None = None,
) -> PageMeta:
    mid = str(partido.get("id_partido") or "")
    loc_mk = str(partido.get("local") or "")
    vis_mk = str(partido.get("visitante") or "")
    loc_en = _entity_name(ctx, loc_mk, "en")
    vis_en = _entity_name(ctx, vis_mk, "en")
    gl = partido.get("goles_local")
    gv = partido.get("goles_visitante")
    has_score = gl is not None and gv is not None
    score_str = f"{int(gl)}-{int(gv)}" if has_score else "vs"
    if partido.get("es_resultado_oficial") is True and has_score:
        score_str += "*"

    fecha_s = str(partido.get("fecha") or "").strip()
    comp_nm = str(partido.get("competicion_nombre") or "").strip()
    comp_temp = str(partido.get("competicion_temporada") or "").strip()
    comp_str = f"{comp_nm} {comp_temp}".strip()

    head_mk = f"{loc_mk} {score_str} {vis_mk}"
    head_en = f"{loc_en} {score_str} {vis_en}"
    head = head_mk if head_en.lower() == head_mk.lower() else f"{head_mk} / {head_en}"
    bits = [b for b in (fecha_s, comp_str, estadio_mk) if b]
    mid_text = f" ({', '.join(bits)})" if bits else ""
    desc = truncate_description(
        f"{head}{mid_text} — lineups, goals, cards & timeline · Macedonian women's football (@zfudbalmk)."
    )
    cpath = f"{CARPETAS['partidos']}/{mid}.html"
    json_ld: dict[str, Any] = {
        "@context": "https://schema.org",
        "@type": "SportsEvent",
        "name": f"{loc_mk} - {vis_mk}",
        "sport": "Women's Football",
        "url": canonical_url(cpath),
        "homeTeam": {"@type": "SportsTeam", "name": loc_mk},
        "awayTeam": {"@type": "SportsTeam", "name": vis_mk},
    }
    iso_d = _parse_iso_date(fecha_s)
    if iso_d:
        json_ld["startDate"] = iso_d
    if estadio_mk:
        json_ld["location"] = {"@type": "Place", "name": estadio_mk}
    comp_row = ctx.comp_by_name_season.get((comp_nm, comp_temp))
    crumbs_list: list[tuple[str, str | None]] = [("Натпреварувања", f"{ARCHIVOS['archive']}.html")]
    if comp_row is not None and comp_row.get("competicion_id"):
        comp_full_mk = str(comp_row.get("nombre_completo_mk") or comp_str)
        crumbs_list.append((comp_full_mk, f"{CARPETAS['competiciones']}/{comp_row['competicion_id']}.html"))
    crumbs_list.append((f"{loc_mk} - {vis_mk}", cpath))
    return PageMeta(
        canonical_path=cpath,
        description=desc,
        og_type="website",
        json_ld=_merge_json_ld(json_ld, _breadcrumb_ld(crumbs_list)),
    )


def meta_referee(ctx: SiteContext, name_mk: str, slug: str, *, total_matches: int = 0) -> PageMeta:
    name_en = _entity_name(ctx, name_mk, "en")
    label = bilingual_label(name_mk, name_en)
    m_txt = f" ({total_matches} натпревари)" if total_matches > 0 else ""
    desc = truncate_description(
        f"{label}{m_txt} — судиски профил, натпревари, картони и статистика во македонскиот женски фудбал · @zfudbalmk."
    )
    cpath = f"{CARPETAS['arbitros']}/{slug}.html"
    json_ld: dict[str, Any] = {
        "@context": "https://schema.org",
        "@type": "Person",
        "name": name_mk,
        "jobTitle": "Football referee",
        "url": canonical_url(cpath),
    }
    if name_en and name_en.lower() != name_mk.lower():
        json_ld["alternateName"] = name_en
    crumbs = _breadcrumb_ld([("Судии", None), (name_mk, cpath)])
    return PageMeta(
        canonical_path=cpath,
        description=desc,
        og_type="profile",
        json_ld=_merge_json_ld(json_ld, crumbs),
    )


def meta_staff(ctx: SiteContext, name_mk: str, slug: str, *, total_matches: int = 0) -> PageMeta:
    name_en = _entity_name(ctx, name_mk, "en")
    label = bilingual_label(name_mk, name_en)
    m_txt = f" ({total_matches} натпревари)" if total_matches > 0 else ""
    desc = truncate_description(
        f"{label}{m_txt} — профил на стручен штаб, клубови, улоги и статистика во македонскиот женски фудбал · @zfudbalmk."
    )
    cpath = f"{CARPETAS['staff']}/{slug}.html"
    json_ld: dict[str, Any] = {
        "@context": "https://schema.org",
        "@type": "Person",
        "name": name_mk,
        "jobTitle": "Football coach",
        "url": canonical_url(cpath),
    }
    if name_en and name_en.lower() != name_mk.lower():
        json_ld["alternateName"] = name_en
    crumbs = _breadcrumb_ld([("Стручен штаб", None), (name_mk, cpath)])
    return PageMeta(
        canonical_path=cpath,
        description=desc,
        og_type="profile",
        json_ld=_merge_json_ld(json_ld, crumbs),
    )


def meta_stadium(ctx: SiteContext, name_mk: str, slug: str, *, total_matches: int = 0) -> PageMeta:
    name_en = _entity_name(ctx, name_mk, "en")
    label = bilingual_label(name_mk, name_en)
    m_txt = f" ({total_matches} одиграни натпревари)" if total_matches > 0 else ""
    desc = truncate_description(
        f"{label}{m_txt} — стадион во македонскиот женски фудбал, клубови и историја на натпревари · @zfudbalmk."
    )
    cpath = f"{CARPETAS['estadios']}/{slug}.html"
    json_ld: dict[str, Any] = {
        "@context": "https://schema.org",
        "@type": "StadiumOrArena",
        "name": name_mk,
        "url": canonical_url(cpath),
    }
    if name_en and name_en.lower() != name_mk.lower():
        json_ld["alternateName"] = name_en
    crumbs = _breadcrumb_ld([("Стадиони", None), (name_mk, cpath)])
    return PageMeta(
        canonical_path=cpath,
        description=desc,
        og_type="website",
        json_ld=_merge_json_ld(json_ld, crumbs),
    )


# ---------------------------------------------------------------------------
# Root SEO & PWA artefact generators (robots.txt, sitemap.xml, manifest, sw.js)
# ---------------------------------------------------------------------------
def render_robots_txt(*, base_url: str = SITE_BASE_URL) -> str:
    base = base_url.rstrip("/")
    return (
        "User-agent: *\n"
        "Allow: /\n"
        "Disallow: /admin/\n"
        "\n"
        f"Sitemap: {base}/sitemap.xml\n"
    )


def render_manifest_webmanifest() -> str:
    manifest = {
        "name": "@zfudbalmk — Женски фудбал во Македонија",
        "short_name": "@zfudbalmk",
        "description": "Резултати, табели, статистика и архива на македонскиот женски фудбал.",
        "start_url": "/",
        "scope": "/",
        "display": "standalone",
        "orientation": "any",
        "background_color": "#0f1216",
        "theme_color": "#8B0000",
        "lang": "mk",
        "categories": ["sports"],
        "icons": [
            {
                "src": "/assets/icons/icon-192.png",
                "sizes": "192x192",
                "type": "image/png",
                "purpose": "any",
            },
            {
                "src": "/assets/icons/icon-512.png",
                "sizes": "512x512",
                "type": "image/png",
                "purpose": "any",
            },
            {
                "src": "/assets/icons/icon-maskable-512.png",
                "sizes": "512x512",
                "type": "image/png",
                "purpose": "maskable",
            },
        ],
    }
    return json.dumps(manifest, ensure_ascii=False, indent=2) + "\n"


def render_service_worker_js() -> str:
    """Smart Spark-friendly service worker:
    - cache-first for static icons/favicon/manifest
    - stale-while-revalidate for CSS/JS/cities.json (instant UI, background refresh)
    - network-first with 80-entry FIFO cap + offline fallback for HTML pages
    """
    return (
        "const STATIC_CACHE = 'zfudbalmk-static-v2';\n"
        "const PAGES_CACHE = 'zfudbalmk-pages-v2';\n"
        "const MAX_PAGE_ENTRIES = 80;\n"
        "const SKIP_PATHS = ['/admin/', '/assets/build-meta.js', '/sw.js', '/assets/cal/'];\n"
        "const CACHE_FIRST_PREFIXES = ['/favicon.png', '/assets/icons/', '/assets/og-default.png', '/manifest.webmanifest'];\n"
        "const SWR_PATHS = [\n"
        "  '/assets/style.css',\n"
        "  '/assets/script.js',\n"
        "  '/assets/snapshots.js',\n"
        "  '/assets/player-compare.js',\n"
        "  '/assets/player-contribute.js',\n"
        "  '/assets/cities.json',\n"
        "  '/assets/today.json',\n"
        "];\n"
        "const IMMUTABLE_VERSIONED_PATHS = [\n"
        "  '/assets/style.css',\n"
        "  '/assets/snapshots.js',\n"
        "  '/assets/player-contribute.js',\n"
        "];\n"
        "\n"
        "self.addEventListener('install', () => {\n"
        "  self.skipWaiting();\n"
        "});\n"
        "\n"
        "self.addEventListener('activate', (event) => {\n"
        "  const keep = new Set([STATIC_CACHE, PAGES_CACHE]);\n"
        "  event.waitUntil(\n"
        "    caches.keys()\n"
        "      .then((keys) => Promise.all(keys.filter((k) => !keep.has(k)).map((k) => caches.delete(k))))\n"
        "      .then(() => self.clients.claim())\n"
        "  );\n"
        "});\n"
        "\n"
        "async function pruneOldAssetVersions(cache, pathname, keepUrl) {\n"
        "  try {\n"
        "    const keys = await cache.keys();\n"
        "    await Promise.all(\n"
        "      keys\n"
        "        .filter((k) => {\n"
        "          try { return new URL(k.url).pathname === pathname && k.url !== keepUrl; } catch (_e) { return false; }\n"
        "        })\n"
        "        .map((k) => cache.delete(k))\n"
        "    );\n"
        "  } catch (_e) {}\n"
        "}\n"
        "\n"
        "async function trimCache(cacheName, maxEntries) {\n"
        "  try {\n"
        "    const cache = await caches.open(cacheName);\n"
        "    const keys = await cache.keys();\n"
        "    if (keys.length > maxEntries) {\n"
        "      const excess = keys.slice(0, keys.length - maxEntries);\n"
        "      await Promise.all(excess.map((k) => cache.delete(k)));\n"
        "    }\n"
        "  } catch (_e) {}\n"
        "}\n"
        "\n"
        "function offlineFallbackResponse() {\n"
        "  const html = '<!DOCTYPE html><html lang=\"mk\"><head><meta charset=\"UTF-8\"><meta name=\"viewport\" content=\"width=device-width,initial-scale=1\"><title>@zfudbalmk — Offline</title><style>body{font-family:system-ui,sans-serif;background:#0f1216;color:#f1f5f9;display:flex;align-items:center;justify-content:center;min-height:100vh;margin:0;padding:1.5rem;text-align:center}.box{max-width:420px;background:#181d24;border:1px solid #2b3240;border-radius:12px;padding:1.6rem}h1{margin:0 0 .6rem;font-size:1.3rem;color:#f87171}p{margin:.4rem 0;color:#cbd5e1;font-size:.95rem}a{display:inline-block;margin-top:1rem;padding:.5rem 1rem;background:#8b0000;color:#fff;text-decoration:none;border-radius:8px}</style></head><body><div class=\"box\"><h1>@zfudbalmk</h1><p>Нема интернет-врска. Обидете се повторно кога ќе бидете онлајн.</p><p>No internet connection. Please try again when online.</p><a href=\"/\">Почетна / Home</a></div></body></html>';\n"
        "  return new Response(html, { status: 503, headers: { 'Content-Type': 'text/html; charset=utf-8' } });\n"
        "}\n"
        "\n"
        "self.addEventListener('fetch', (event) => {\n"
        "  const req = event.request;\n"
        "  if (req.method !== 'GET') return;\n"
        "  const url = new URL(req.url);\n"
        "  if (url.origin !== self.location.origin) return;\n"
        "  if (SKIP_PATHS.some((p) => url.pathname.startsWith(p))) return;\n"
        "\n"
        "  if (CACHE_FIRST_PREFIXES.some((p) => url.pathname === p || url.pathname.startsWith(p))) {\n"
        "    event.respondWith(\n"
        "      caches.open(STATIC_CACHE).then((cache) =>\n"
        "        cache.match(req).then((hit) =>\n"
        "          hit || fetch(req).then((res) => {\n"
        "            if (res && res.ok && res.type === 'basic') cache.put(req, res.clone()).catch(() => {});\n"
        "            return res;\n"
        "          })\n"
        "        )\n"
        "      )\n"
        "    );\n"
        "    return;\n"
        "  }\n"
        "\n"
        "  if (IMMUTABLE_VERSIONED_PATHS.includes(url.pathname) && url.searchParams.has('v')) {\n"
        "    event.respondWith(\n"
        "      caches.open(STATIC_CACHE).then((cache) =>\n"
        "        cache.match(req).then((hit) =>\n"
        "          hit || fetch(req).then((res) => {\n"
        "            if (res && res.ok && res.type === 'basic') {\n"
        "              cache.put(req, res.clone()).then(() => pruneOldAssetVersions(cache, url.pathname, req.url)).catch(() => {});\n"
        "            }\n"
        "            return res;\n"
        "          })\n"
        "        )\n"
        "      )\n"
        "    );\n"
        "    return;\n"
        "  }\n"
        "\n"
        "  if (SWR_PATHS.includes(url.pathname)) {\n"
        "    event.respondWith(\n"
        "      caches.open(STATIC_CACHE).then((cache) =>\n"
        "        cache.match(req).then((hit) => {\n"
        "          const net = fetch(req).then((res) => {\n"
        "            if (res && res.ok && res.type === 'basic') {\n"
        "              cache.put(req, res.clone()).then(() => pruneOldAssetVersions(cache, url.pathname, req.url)).catch(() => {});\n"
        "            }\n"
        "            return res;\n"
        "          }).catch(() => hit);\n"
        "          return hit || net;\n"
        "        })\n"
        "      )\n"
        "    );\n"
        "    return;\n"
        "  }\n"
        "\n"
        "  event.respondWith(\n"
        "    fetch(req)\n"
        "      .then((res) => {\n"
        "        if (res && res.ok && res.type === 'basic') {\n"
        "          const copy = res.clone();\n"
        "          caches.open(PAGES_CACHE)\n"
        "            .then((cache) => cache.put(req, copy).then(() => trimCache(PAGES_CACHE, MAX_PAGE_ENTRIES)))\n"
        "            .catch(() => {});\n"
        "        }\n"
        "        return res;\n"
        "      })\n"
        "      .catch(async () => {\n"
        "        const cached = await caches.match(req);\n"
        "        if (cached) return cached;\n"
        "        if (req.mode === 'navigate' || (req.headers.get('accept') || '').includes('text/html')) {\n"
        "          const home = await caches.match('/');\n"
        "          return home || offlineFallbackResponse();\n"
        "        }\n"
        "        return new Response('', { status: 504 });\n"
        "      })\n"
        "  );\n"
        "});\n"
    )


def _sitemap_priority(rel: str) -> str:
    if rel == "index.html":
        return "1.0"
    if "/" not in rel:
        return "0.8"
    if rel.startswith(f"{CARPETAS['timovi']}/"):
        return "0.8"
    if rel.startswith(f"{CARPETAS['competiciones']}/"):
        return "0.7"
    if rel.startswith(f"{CARPETAS['jugadoras']}/"):
        return "0.6"
    return "0.5"


def compute_sitemap_lastmod(ctx: SiteContext) -> dict[str, str]:
    """Compute deterministic ISO YYYY-MM-DD `<lastmod>` dates from played match dates."""
    lastmod: dict[str, str] = {}

    def _bump(rel: str, iso_d: str | None) -> None:
        if not iso_d:
            return
        prev = lastmod.get(rel)
        if prev is None or iso_d > prev:
            lastmod[rel] = iso_d

    dicts = ctx.pipe.dictionaries
    continuity = dicts.club_continuity
    mapa_lat = dicts.mapa_nombres_latinos

    match_date_by_id: dict[str, str] = {}
    comp_latest: dict[str, str] = {}
    global_latest: str | None = None

    for p in ctx.pipe.partidos_df:
        iso_d = _parse_iso_date(p.get("fecha"))
        if not iso_d:
            continue
        mid = str(p.get("id_partido") or "")
        if mid:
            match_date_by_id[mid] = iso_d
            _bump(f"{CARPETAS['partidos']}/{mid}.html", iso_d)

        is_played = p.get("es_programado") is not True and p.get("es_cancelado") is not True
        if is_played and (global_latest is None or iso_d > global_latest):
            global_latest = iso_d

        cn = str(p.get("competicion_nombre") or "")
        ct = str(p.get("competicion_temporada") or "")
        crow = ctx.comp_by_name_season.get((cn, ct))
        if crow is not None and crow.get("competicion_id"):
            cid = str(crow["competicion_id"])
            prev_c = comp_latest.get(cid)
            if prev_c is None or iso_d > prev_c:
                comp_latest[cid] = iso_d

        for side_k in ("local", "visitante"):
            tm = p.get(side_k)
            if tm:
                canon = resolver_club_canonico(str(tm), continuity) or str(tm)
                _bump(f"{CARPETAS['timovi']}/{ctx.club_slug(canon)}.html", iso_d)

    for cid, iso_d in comp_latest.items():
        base = f"{CARPETAS['competiciones']}/{cid}"
        _bump(f"{base}.html", iso_d)
        for suffix in (
            ARCHIVOS["partidos"],
            ARCHIVOS["clasificacion"],
            ARCHIVOS["goleadoras"],
            ARCHIVOS["sanciones"],
            "golmanki",
        ):
            _bump(f"{base}_{suffix}.html", iso_d)

    for ap in ctx.pipe.apariciones_df:
        pid = str(ap.get("id") or "")
        mid = str(ap.get("id_partido") or "")
        if pid and mid:
            _bump(f"{CARPETAS['jugadoras']}/{pid}.html", match_date_by_id.get(mid))

    for r in ctx.pipe.arbitros_df:
        nm = r.get("ime")
        mid = str(r.get("id_partido") or "")
        if nm and mid:
            sl = generar_id_seguro(str(nm), mapa_lat)
            if sl:
                _bump(f"{CARPETAS['arbitros']}/{sl}.html", match_date_by_id.get(mid))

    for s in ctx.pipe.estadios_df:
        nm = s.get("estadio")
        mid = str(s.get("id_partido") or "")
        if nm and mid:
            sl = generar_id_seguro(str(nm), mapa_lat)
            if sl:
                _bump(f"{CARPETAS['estadios']}/{sl}.html", match_date_by_id.get(mid))

    for st in ctx.pipe.staff_df:
        nm = st.get("nombre")
        mid = str(st.get("id_partido") or "")
        if nm and mid:
            sl = generar_id_seguro(str(nm), mapa_lat)
            if sl:
                _bump(f"{CARPETAS['staff']}/{sl}.html", match_date_by_id.get(mid))

    if global_latest:
        for root_rel in (
            "index.html",
            f"{ARCHIVOS['partidos']}.html",
            f"{ARCHIVOS['archive']}.html",
            f"{ARCHIVOS['teams']}.html",
            f"{ARCHIVOS['players']}.html",
            f"{ARCHIVOS['records']}.html",
            f"{ARCHIVOS['about']}.html",
        ):
            _bump(root_rel, global_latest)

    return lastmod


def render_sitemap_xml(
    out_dir: Path,
    *,
    excluded_html_relpaths: set[str] | None = None,
    lastmod_by_rel: Mapping[str, str] | None = None,
    base_url: str = SITE_BASE_URL,
) -> tuple[str, int]:
    """Generate deterministic sitemap.xml over all public canonical HTML files in out_dir."""
    excluded = set(excluded_html_relpaths or ())
    lm_map = lastmod_by_rel or {}
    html_rels: list[str] = []
    for root, dirs, files in os.walk(out_dir):
        dirs[:] = sorted(d for d in dirs if d != "admin")
        for fn in sorted(files):
            if not fn.endswith(".html"):
                continue
            rel = Path(root, fn).relative_to(out_dir).as_posix()
            if rel.startswith("admin/") or rel in excluded:
                continue
            html_rels.append(rel)

    # Homepage first, then deterministic sorted paths
    html_rels.sort(key=lambda r: (0 if r == "index.html" else 1, r))

    lines: list[str] = [
        '<?xml version="1.0" encoding="UTF-8"?>',
        '<urlset xmlns="http://www.sitemaps.org/schemas/sitemap/0.9">',
    ]
    for rel in html_rels:
        loc = xml_escape(canonical_url(rel, base_url=base_url))
        prio = _sitemap_priority(rel)
        lm = lm_map.get(rel)
        lm_tag = f"<lastmod>{xml_escape(lm)}</lastmod>" if lm else ""
        lines.append(f"<url><loc>{loc}</loc>{lm_tag}<priority>{prio}</priority></url>")
    lines.append("</urlset>\n")
    return "\n".join(lines), len(html_rels)


def write_seo_and_pwa_files(
    out_dir: Path,
    *,
    excluded_html_relpaths: set[str] | None = None,
    lastmod_by_rel: Mapping[str, str] | None = None,
    base_url: str = SITE_BASE_URL,
) -> dict[str, int]:
    """Write robots.txt, sitemap.xml, manifest.webmanifest, and sw.js into out_dir."""
    (out_dir / "robots.txt").write_text(render_robots_txt(base_url=base_url), encoding="utf-8")
    (out_dir / "manifest.webmanifest").write_text(render_manifest_webmanifest(), encoding="utf-8")
    (out_dir / "sw.js").write_text(render_service_worker_js(), encoding="utf-8")
    sitemap_xml, url_count = render_sitemap_xml(
        out_dir,
        excluded_html_relpaths=excluded_html_relpaths,
        lastmod_by_rel=lastmod_by_rel,
        base_url=base_url,
    )
    (out_dir / "sitemap.xml").write_text(sitemap_xml, encoding="utf-8")
    return {"sitemap_urls": url_count}
