"""Static asset export (CSS, JS, build-meta.js, favicon, logos, search_data.json)."""
from __future__ import annotations

import json
import re
import shutil
from collections.abc import Mapping
from pathlib import Path
from typing import TYPE_CHECKING, Any

import rcssmin
import rjsmin

from ..clock import Clock
from ..dictionaries import obtener_aliases_club, resolver_club_canonico
from ..text.names import str_squish
from ..text.search_terms import generar_terminos_busqueda
from ..text.slug import generar_id_seguro
from .escape import json_dumps_r

if TYPE_CHECKING:
    from .context import SiteContext

_RE_CSS_BLOCK_COMMENT = re.compile(r"/\*[^*]*\*+(?:[^/*][^*]*\*+)*/")
_RE_LINE_EDGES = re.compile(r"(?m)^[ \t]+|[ \t]+$")
_RE_JS_LINE_COMMENT = re.compile(r"(?m)^[ \t]*//[^\n]*$")
_RE_LINE_LEAD = re.compile(r"(?m)^[ \t]+")
_RE_MULTI_NL = re.compile(r"\n{2,}")

SNAPSHOT_MARKERS: tuple[str, ...] = (
    "function roundRect(ctx, x, y, w, h, r) {",
    "// >>> MATCH_SNAPSHOT_RENDER_END",
    "// >>> SCORERS_SNAPSHOT_RENDER_START",
    "// >>> SCORERS_SNAPSHOT_RENDER_END",
)


def compact_css_legacy(css_text: str) -> str:
    """Exact port of R/12_assets.R:3059-3061 CSS compaction."""
    # R's raw string had a single trailing newline before writeLines adds `\n`
    raw = css_text.removesuffix("\n")
    out = _RE_CSS_BLOCK_COMMENT.sub("", raw)
    out = _RE_LINE_EDGES.sub("", out)
    out = _RE_MULTI_NL.sub("\n", out)
    return out + "\n"


def compact_js_legacy(
    js_text: str,
    *,
    build_ts_iso: str | None = None,
    build_ts_mk: str | None = None,
    cdn_search_url: str | None = None,
) -> str:
    """Exact port of R/12_assets.R:7636-7644 JS compaction."""
    raw = js_text.removesuffix("\n")
    if build_ts_iso is not None:
        raw = raw.replace("__SITE_LAST_UPDATED_ISO__", build_ts_iso, 1)
    if build_ts_mk is not None:
        raw = raw.replace("__SITE_LAST_UPDATED_SKOPJE__", build_ts_mk, 1)
    if cdn_search_url is not None:
        raw = raw.replace("__CDN_SEARCH_DATA_URL__", cdn_search_url)
    out = _RE_JS_LINE_COMMENT.sub("", raw)
    out = _RE_LINE_LEAD.sub("", out)
    out = _RE_MULTI_NL.sub("\n", out)
    return out + "\n"


def render_build_meta_js(clock: Clock) -> str:
    """Render tiny (~240B) assets/build-meta.js that populates #site-last-updated (Decision D1)."""
    iso_s = json.dumps(clock.build_timestamp_iso(), ensure_ascii=False)
    mk_s = json.dumps(clock.build_timestamp_mk(), ensure_ascii=False)
    return (
        f"(function(){{var i={iso_s},s={mk_s};"
        "function u(){var e=document.getElementById('site-last-updated');if(!e)return;"
        "e.setAttribute('datetime',i);e.textContent=s;}"
        "if(document.readyState==='loading'){document.addEventListener('DOMContentLoaded',u);}"
        "else{u();}})();\n"
    )


def copiar_logos_compartidos(
    root_dir: Path,
    out_dir: Path,
    mapa_nombres_latinos: Mapping[str, str] | None = None,
) -> tuple[set[str], set[str]]:
    """Exact port of R/08_functions.R::copiar_logos_compartidos (L2769-2818)."""
    logos_src = root_dir / "Logos"
    logos_dst = out_dir / "assets" / "logos"
    logos_dst.mkdir(parents=True, exist_ok=True)

    # Remove stale webp files in destination
    for stale in logos_dst.glob("*.webp"):
        stale.unlink()

    slugs_copied: set[str] = set()
    if logos_src.is_dir():
        for src_file in sorted(logos_src.glob("*.webp")):
            orig_name = src_file.name
            if orig_name.lower() == "nologo.webp":
                dst_name = "NOLOGO.webp"
            else:
                slug = generar_id_seguro(src_file.stem, mapa_nombres_latinos) or src_file.stem
                dst_name = f"{slug}.webp"
            shutil.copy2(src_file, logos_dst / dst_name)
            slugs_copied.add(dst_name)

    logos_64_dir = logos_src / "64"
    logos_64_existing: set[str] = (
        {p.name for p in logos_64_dir.glob("*.webp")} if logos_64_dir.is_dir() else set()
    )
    return slugs_copied, logos_64_existing


def export_static_assets(
    root_dir: Path,
    out_dir: Path,
    clock: Clock,
    *,
    mapa_nombres_latinos: Mapping[str, str] | None = None,
    cdn_search_url: str | None = None,
    minify: bool = False,
    embed_timestamp_in_script: bool = False,
) -> tuple[set[str], set[str]]:
    """Write style.css, script.js, build-meta.js, favicon.png, and shared logos to out_dir."""
    assets_out = out_dir / "assets"
    assets_out.mkdir(parents=True, exist_ok=True)

    css_src = (root_dir / "assets" / "css" / "style.css").read_text(encoding="utf-8")
    js_src = (root_dir / "assets" / "js" / "script.js").read_text(encoding="utf-8")

    if minify:
        css_out = str(rcssmin.cssmin(css_src)) + "\n"
        js_pre = js_src
        if embed_timestamp_in_script:
            js_pre = js_pre.replace("__SITE_LAST_UPDATED_ISO__", clock.build_timestamp_iso(), 1)
            js_pre = js_pre.replace("__SITE_LAST_UPDATED_SKOPJE__", clock.build_timestamp_mk(), 1)
        if cdn_search_url is not None:
            js_pre = js_pre.replace("__CDN_SEARCH_DATA_URL__", cdn_search_url)
        js_out = str(rjsmin.jsmin(js_pre)) + "\n"
    else:
        css_out = compact_css_legacy(css_src)
        js_out = compact_js_legacy(
            js_src,
            build_ts_iso=clock.build_timestamp_iso() if embed_timestamp_in_script else None,
            build_ts_mk=clock.build_timestamp_mk() if embed_timestamp_in_script else None,
            cdn_search_url=cdn_search_url,
        )

    (assets_out / "style.css").write_bytes(css_out.encode("utf-8"))
    (assets_out / "script.js").write_bytes(js_out.encode("utf-8"))
    (assets_out / "build-meta.js").write_bytes(render_build_meta_js(clock).encode("utf-8"))

    # Lazy-loaded player bio contribution widget + Macedonian cities catalog (from gradovi.txt)
    contrib_js_src = root_dir / "assets" / "js" / "player-contribute.js"
    if contrib_js_src.is_file():
        c_raw = contrib_js_src.read_text(encoding="utf-8")
        c_out = (str(rjsmin.jsmin(c_raw)) + "\n") if minify else (c_raw.rstrip("\n") + "\n")
        (assets_out / "player-contribute.js").write_bytes(c_out.encode("utf-8"))

    gradovi_src = root_dir / "gradovi.txt"
    if gradovi_src.is_file():
        import csv as _csv

        cities_rows: list[dict[str, str]] = []
        with gradovi_src.open("r", encoding="utf-8-sig", newline="") as gf:
            for row in _csv.DictReader(gf):
                mk_c = (row.get("mk") or "").strip()
                if not mk_c:
                    continue
                cities_rows.append(
                    {
                        "mk": mk_c,
                        "sq": (row.get("sq") or mk_c).strip(),
                        "es": (row.get("es") or mk_c).strip(),
                        "en": (row.get("en") or mk_c).strip(),
                    }
                )
        cities_rows.sort(key=lambda r: r["mk"])
        (assets_out / "cities.json").write_bytes(
            (json.dumps(cities_rows, ensure_ascii=False, separators=(",", ":")) + "\n").encode("utf-8")
        )

    favicon_src = root_dir / "favicon.png"
    if favicon_src.exists():
        shutil.copy2(favicon_src, out_dir / "favicon.png")

    icons_src = root_dir / "assets" / "icons"
    if icons_src.is_dir():
        icons_dst = assets_out / "icons"
        icons_dst.mkdir(parents=True, exist_ok=True)
        for icon_file in sorted(icons_src.glob("*.png")):
            shutil.copy2(icon_file, icons_dst / icon_file.name)

    og_img_src = root_dir / "assets" / "img" / "og-default.png"
    if og_img_src.is_file():
        shutil.copy2(og_img_src, assets_out / "og-default.png")

    return copiar_logos_compartidos(root_dir, out_dir, mapa_nombres_latinos)


def _coalesce_nz(val: Any, fallback: str) -> str:
    if val is None:
        return fallback
    s = str(val).strip()
    if not s or s.lower() == "na":
        return fallback
    return str_squish(s) or fallback


def _dedup_norm_terms(vals: list[str]) -> str:
    raw_uniq = list(dict.fromkeys(v for v in vals if v))
    parts = [generar_terminos_busqueda(v) for v in raw_uniq]
    toks = list(dict.fromkeys(t for t in " ".join(parts).split() if t))
    return " ".join(toks)


def _build_compact_item(type_code: str, item_id: str, mk: Any, sq: Any, es: Any, en: Any) -> list[Any]:
    mk_c = _coalesce_nz(mk, item_id)
    sq_c = _coalesce_nz(sq, mk_c)
    es_c = _coalesce_nz(es, mk_c)
    en_c = _coalesce_nz(en, mk_c)
    q_c = _dedup_norm_terms([mk_c, sq_c, es_c, en_c])
    lat_val: str | list[str] = sq_c if (sq_c == es_c and es_c == en_c) else [sq_c, es_c, en_c]
    return [type_code, str(item_id), mk_c, lat_val, q_c]


def build_search_data_payload(ctx: SiteContext) -> dict[str, Any]:
    """Exact port of R/13_html_generation.R:296-438 (compact search_data.json v2)."""
    pipe = ctx.pipe
    stats = ctx.stats
    dicts = pipe.dictionaries
    mapa_lat = dicts.mapa_nombres_latinos
    continuity = dicts.club_continuity

    # 1. Players (distinct id in jugadoras_stats_df order)
    items_players: list[list[Any]] = []
    seen_pid: set[str] = set()
    for p in stats.jugadoras_stats_df:
        pid = str(p["id"])
        if pid in seen_pid:
            continue
        seen_pid.add(pid)
        items_players.append(
            _build_compact_item(
                "p",
                pid,
                p.get("PlayerName_mk"),
                p.get("PlayerName_sq"),
                p.get("PlayerName_es"),
                p.get("PlayerName_en"),
            )
        )

    # Helper matching R's build_entity_search_items (preserves entidades_maestro_df order!)
    def _entity_items(allowed_names: set[str], type_code: str) -> list[list[Any]]:
        if not allowed_names:
            return []
        out: list[list[Any]] = []
        seen_orig: set[str] = set()
        for ent in pipe.entidades_maestro_df:
            orig = ent.get("original_name")
            if orig is None or orig not in allowed_names or orig in seen_orig:
                continue
            seen_orig.add(orig)
            eid = generar_id_seguro(orig, mapa_lat) or ""
            out.append(
                _build_compact_item(
                    type_code,
                    eid,
                    orig,
                    ent.get("translated_name_sq"),
                    ent.get("translated_name_es"),
                    ent.get("translated_name_en"),
                )
            )
        return out

    # 2. Teams (canonical clubs, with historical alias terms appended)
    raw_teams: list[str] = []
    for m in pipe.partidos_df:
        if m.get("local") is not None:
            raw_teams.append(str(m["local"]))
    for m in pipe.partidos_df:
        if m.get("visitante") is not None:
            raw_teams.append(str(m["visitante"]))
    for rule in continuity:
        raw_teams.append(rule.old_name)
        raw_teams.append(rule.new_name)
    skip_teams = set(stats.team_names_to_skip_mk) | {
        resolver_club_canonico(t, continuity) or t for t in stats.team_names_to_skip_mk
    }
    canon_teams = {resolver_club_canonico(t, continuity) or t for t in raw_teams} - skip_teams
    items_teams = _entity_items(canon_teams, "t")
    if continuity:
        for it in items_teams:
            canon_mk = it[2]
            aliases = [a for a in obtener_aliases_club(canon_mk, continuity) if a != canon_mk]
            if aliases:
                alias_names: list[str] = []
                for al in aliases:
                    ent_al = ctx.entity_by_mk.get(al)
                    for lg in dicts.idiomas_soportados:
                        val = (ent_al.get(f"translated_name_{lg}") if ent_al else None) or al
                        if val and val not in alias_names:
                            alias_names.append(val)
                extra_parts = [generar_terminos_busqueda(a) for a in alias_names]
                toks = list(dict.fromkeys(t for t in " ".join([it[4], *extra_parts]).split() if t))
                it[4] = " ".join(toks)

    # Referees
    skip_refs = set(stats.referee_ids_to_skip)
    ref_names = {
        str(a["ime"])
        for a in pipe.arbitros_df
        if a.get("ime") is not None and (generar_id_seguro(str(a["ime"]), mapa_lat) or "") not in skip_refs
    }
    items_refs = _entity_items(ref_names, "r")

    # Stadiums (only non-scheduled matches; drop empty slug "," when fix_broken_links=True)
    skip_stads = set(stats.stadium_ids_to_skip)
    stad_names = {
        str(e["estadio"])
        for e in pipe.estadios_df
        if e.get("estadio") is not None
        and e.get("es_programado") is not True
        and (generar_id_seguro(str(e["estadio"]), mapa_lat) or "") not in skip_stads
        and (not ctx.fix_broken_links or bool(generar_id_seguro(str(e["estadio"]), mapa_lat)))
    }
    items_stads = _entity_items(stad_names, "s")

    # Staff
    skip_staff = set(stats.staff_names_to_skip)
    staff_names = {
        str(s["nombre"])
        for s in pipe.staff_df
        if s.get("nombre") is not None and str(s["nombre"]) not in skip_staff
    }
    items_staff = _entity_items(staff_names, "f")

    # 3. Competitions
    items_comps = [
        _build_compact_item(
            "c",
            str(c["competicion_id"]),
            c.get("nombre_completo_mk"),
            c.get("nombre_completo_sq"),
            c.get("nombre_completo_es"),
            c.get("nombre_completo_en"),
        )
        for c in pipe.competiciones_unicas_df
    ]

    # Exact R order: players, teams, referees, competitions, stadiums, staff
    all_items = items_players + items_teams + items_refs + items_comps + items_stads + items_staff

    type_keys = {
        "p": ("player_type", "Player"),
        "t": ("team_type", "Club"),
        "r": ("referee_type", "Referee"),
        "c": ("competition_type", "Competition"),
        "s": ("stadium_type", "Stadium"),
        "f": ("staff_type", "Staff"),
    }
    types_map = {
        code: {
            lg: dicts.textos.get(lg, {}).get(tkey) or fallback
            for lg in dicts.idiomas_soportados
        }
        for code, (tkey, fallback) in type_keys.items()
    }

    return {"v": 2, "types": types_map, "items": all_items}


def write_search_data(
    ctx: SiteContext,
    out_dir: Path,
    *,
    write_root_copy: Path | None = None,
) -> Path:
    payload = build_search_data_payload(ctx)
    raw_json = json_dumps_r(payload) + "\n"
    dst = out_dir / "assets" / "search_data.json"
    dst.parent.mkdir(parents=True, exist_ok=True)
    dst.write_bytes(raw_json.encode("utf-8"))
    if write_root_copy is not None:
        write_root_copy.write_bytes(raw_json.encode("utf-8"))
    return dst
