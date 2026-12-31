"""Static asset export (CSS, JS, build-meta.js, favicon, logos, search_data.json)."""
from __future__ import annotations

import hashlib
import json
import shutil
from collections import Counter, defaultdict
from collections.abc import Mapping
from pathlib import Path
from typing import TYPE_CHECKING, Any

import rcssmin
import rjsmin

from ..bio_store import is_under_16, parse_iso_date_strict
from ..clock import Clock
from ..dictionaries import (
    obtener_aliases_club,
    obtener_clave_categoria_partido,
    resolver_club_canonico,
)
from ..text.names import str_squish
from ..text.search_terms import generar_terminos_busqueda
from ..text.slug import generar_id_seguro
from ..text.translit import cyr_to_lat_diacritics
from .escape import json_dumps_safe

if TYPE_CHECKING:
    from .context import SiteContext

SNAPSHOT_MARKERS: tuple[str, ...] = (
    "function roundRect(ctx, x, y, w, h, r) {",
    "// >>> MATCH_SNAPSHOT_RENDER_END",
    "// >>> SCORERS_SNAPSHOT_RENDER_START",
    "// >>> SCORERS_SNAPSHOT_RENDER_END",
)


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
    """Index available club logos in `Logos/` and `Logos/64/` without duplicating them into Firebase Hosting.

    All club logos are served directly from jsDelivr CDN (with CORS `*` for Canvas PNG snapshots),
    so we remove any stale `out_dir/assets/logos/` directory to save Spark storage and deploy bandwidth.
    """
    logos_src = root_dir / "Logos"
    logos_dst = out_dir / "assets" / "logos"
    if logos_dst.is_dir():
        shutil.rmtree(logos_dst)

    slugs_indexed: set[str] = set()
    if logos_src.is_dir():
        for src_file in sorted(logos_src.glob("*.webp")):
            orig_name = src_file.name
            if orig_name.lower() == "nologo.webp":
                dst_name = "NOLOGO.webp"
            else:
                slug = generar_id_seguro(src_file.stem, mapa_nombres_latinos) or src_file.stem
                dst_name = f"{slug}.webp"
            slugs_indexed.add(dst_name)

    logos_64_dir = logos_src / "64"
    logos_64_existing: set[str] = (
        {p.name for p in logos_64_dir.glob("*.webp")} if logos_64_dir.is_dir() else set()
    )
    return slugs_indexed, logos_64_existing


def compute_asset_versions(assets_dir: Path) -> dict[str, str]:
    """Return deterministic 8-char SHA-256 content hashes for static assets."""
    versions: dict[str, str] = {}
    for fname in (
        "style.css",
        "script.js",
        "snapshots.js",
        "player-compare.js",
        "player-contribute.js",
        "today.json",
    ):
        p = assets_dir / fname
        if p.is_file():
            versions[fname] = hashlib.sha256(p.read_bytes()).hexdigest()[:8]
    return versions


def export_static_assets(
    root_dir: Path,
    out_dir: Path,
    clock: Clock,
    *,
    mapa_nombres_latinos: Mapping[str, str] | None = None,
    cdn_search_url: str | None = None,
    cdn_cmp_base_url: str | None = None,
    minify: bool = True,
) -> tuple[set[str], set[str]]:
    """Write style.css, script.js, build-meta.js, favicon.png, and shared logos to out_dir."""
    assets_out = out_dir / "assets"
    assets_out.mkdir(parents=True, exist_ok=True)

    css_src = (root_dir / "assets" / "css" / "style.css").read_text(encoding="utf-8")
    css_out = (str(rcssmin.cssmin(css_src)) + "\n") if minify else (css_src.rstrip("\n") + "\n")
    (assets_out / "style.css").write_bytes(css_out.encode("utf-8"))
    (assets_out / "build-meta.js").write_bytes(render_build_meta_js(clock).encode("utf-8"))

    # Lazy-loaded Canvas PNG snapshot generator (written before script.js so we can embed its content hash)
    snap_ver = ""
    snap_js_src = root_dir / "assets" / "js" / "snapshots.js"
    if snap_js_src.is_file():
        s_raw = snap_js_src.read_text(encoding="utf-8")
        s_out = (str(rjsmin.jsmin(s_raw)) + "\n") if minify else (s_raw.rstrip("\n") + "\n")
        s_bytes = s_out.encode("utf-8")
        (assets_out / "snapshots.js").write_bytes(s_bytes)
        snap_ver = hashlib.sha256(s_bytes).hexdigest()[:8]

    # Lazy-loaded player bio contribution widget + Macedonian cities catalog (from gradovi.txt)
    contrib_ver = ""
    contrib_js_src = root_dir / "assets" / "js" / "player-contribute.js"
    if contrib_js_src.is_file():
        c_raw = contrib_js_src.read_text(encoding="utf-8")
        c_out = (str(rjsmin.jsmin(c_raw)) + "\n") if minify else (c_raw.rstrip("\n") + "\n")
        c_bytes = c_out.encode("utf-8")
        (assets_out / "player-contribute.js").write_bytes(c_bytes)
        contrib_ver = hashlib.sha256(c_bytes).hexdigest()[:8]

    # Lazy-loaded player comparator widget
    compare_ver = ""
    compare_js_src = root_dir / "assets" / "js" / "player-compare.js"
    if compare_js_src.is_file():
        cmp_raw = compare_js_src.read_text(encoding="utf-8")
        if cdn_cmp_base_url is not None:
            cmp_raw = cmp_raw.replace("__CDN_CMP_BASE_URL__", cdn_cmp_base_url)
        cmp_out = (str(rjsmin.jsmin(cmp_raw)) + "\n") if minify else (cmp_raw.rstrip("\n") + "\n")
        cmp_bytes = cmp_out.encode("utf-8")
        (assets_out / "player-compare.js").write_bytes(cmp_bytes)
        compare_ver = hashlib.sha256(cmp_bytes).hexdigest()[:8]

    js_src = (root_dir / "assets" / "js" / "script.js").read_text(encoding="utf-8")
    if cdn_search_url is not None:
        js_src = js_src.replace("__CDN_SEARCH_DATA_URL__", cdn_search_url)
    js_src = (
        js_src.replace("__ASSET_VER_SNAPSHOTS__", snap_ver)
        .replace("__ASSET_VER_CONTRIBUTE__", contrib_ver)
        .replace("__ASSET_VER_COMPARE__", compare_ver)
    )
    js_out = (str(rjsmin.jsmin(js_src)) + "\n") if minify else (js_src.rstrip("\n") + "\n")
    (assets_out / "script.js").write_bytes(js_out.encode("utf-8"))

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
    """Build compact v2 client-side search index payload (`search_data.json`)."""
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

    # Stadiums (only non-scheduled matches with non-empty slugs)
    skip_stads = set(stats.stadium_ids_to_skip)
    stad_names = {
        str(e["estadio"])
        for e in pipe.estadios_df
        if e.get("estadio") is not None
        and e.get("es_programado") is not True
        and bool(generar_id_seguro(str(e["estadio"]), mapa_lat))
        and (generar_id_seguro(str(e["estadio"]), mapa_lat) or "") not in skip_stads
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
    raw_json = json_dumps_safe(payload) + "\n"
    dst = out_dir / "assets" / "search_data.json"
    dst.parent.mkdir(parents=True, exist_ok=True)
    dst.write_bytes(raw_json.encode("utf-8"))
    if write_root_copy is not None:
        write_root_copy.write_bytes(raw_json.encode("utf-8"))
    return dst


_COMPARE_BUCKETS = 32
_CAT_CODE_MAP = {
    "category_senior": 0,
    "category_youth": 1,
    "category_cadet": 2,
}


def _player_compare_bucket(pid: str) -> int:
    return hashlib.md5(pid.encode("utf-8")).digest()[0] % _COMPARE_BUCKETS


def write_player_compare_data(ctx: SiteContext, out_dir: Path) -> dict[str, int]:
    """Write deterministic sharded JSON bundle under `out_dir/assets/cmp/` for player comparator.

    Produces:
    - `index.json`: clubs, competitions, and compact player lookup rows.
    - `matches.json`: played club matches referenced by integer index.
    - `b00.json`..`b31.json`: per-player match appearance rows sharded into 32 tiny files.
    """
    from .helpers import get_club_logo_path, ordenar_nombres_club_cronologico

    cmp_dir = out_dir / "assets" / "cmp"
    cmp_dir.mkdir(parents=True, exist_ok=True)

    dicts = ctx.pipe.dictionaries
    continuity = dicts.club_continuity
    skip_players = set(ctx.stats.player_ids_to_skip)
    ent_by_mk = ctx.entity_by_mk

    # 1. Clubs lookup (preserves historical era names & crests while linking to canonical slug)
    club_idx_by_mk: dict[str, int] = {}
    clubs_table: list[list[str]] = []

    def _get_club_idx(club_mk: str) -> int:
        nm = str(club_mk).strip()
        if nm in club_idx_by_mk:
            return club_idx_by_mk[nm]
        idx = len(clubs_table)
        club_idx_by_mk[nm] = idx
        er = ent_by_mk.get(nm)
        fb = cyr_to_lat_diacritics(nm)
        sq = _coalesce_nz(er.get("translated_name_sq") if er else None, fb)
        es = _coalesce_nz(er.get("translated_name_es") if er else None, fb)
        en = _coalesce_nz(er.get("translated_name_en") if er else None, fb)
        canon = resolver_club_canonico(nm, continuity) or nm
        slug = ctx.club_slug(canon)
        logo = get_club_logo_path(ctx, nm, "sm")
        clubs_table.append([nm, sq, es, en, slug, logo])
        return idx

    # 2. Competitions lookup (excluding national team)
    comp_idx_by_id: dict[str, int] = {}
    comps_table: list[list[Any]] = []

    def _get_comp_idx(comp_ref: dict[str, Any]) -> int:
        cid = str(comp_ref.get("competicion_id") or "")
        if cid in comp_idx_by_id:
            return comp_idx_by_id[cid]
        idx = len(comps_table)
        comp_idx_by_id[cid] = idx
        cn = str(comp_ref.get("competicion_nombre") or "")
        mk = str(comp_ref.get("nombre_completo_mk") or cn)
        sq = _coalesce_nz(comp_ref.get("nombre_completo_sq"), mk)
        es = _coalesce_nz(comp_ref.get("nombre_completo_es"), mk)
        en = _coalesce_nz(comp_ref.get("nombre_completo_en"), mk)
        season = str(comp_ref.get("competicion_temporada") or "")
        cat_key = obtener_clave_categoria_partido(comp_ref.get("categoria"), cn)
        cat_code = _CAT_CODE_MAP.get(cat_key, 3)
        is_prva = 1 if cn == "\u041f\u0440\u0432\u0430 \u0416\u0424\u041b" else 0
        comps_table.append([cid, mk, sq, es, en, season, cat_code, is_prva])
        return idx

    # 3. Played club matches table (sorted deterministically by id_partido)
    valid_partidos: list[tuple[str, dict[str, Any], dict[str, Any]]] = []
    for p in ctx.pipe.partidos_df:
        mid = p.get("id_partido")
        if mid is None or not str(mid).strip():
            continue
        if p.get("es_programado") is True or p.get("es_cancelado") is True:
            continue
        if p.get("goles_local") is None or p.get("goles_visitante") is None:
            continue
        cn = str(p.get("competicion_nombre") or "")
        ct = str(p.get("competicion_temporada") or "")
        c_ref = ctx.comp_by_name_season.get((cn, ct))
        if c_ref is None or str(c_ref.get("competicion_id") or "") == "reprezentacija":
            continue
        valid_partidos.append((str(mid), p, c_ref))
    valid_partidos.sort(key=lambda t: t[0])

    match_idx_by_id: dict[str, int] = {}
    matches_table: list[list[Any]] = []
    match_meta_by_id: dict[str, tuple[str, str, int, int]] = {}
    for mid_s, p, c_ref in valid_partidos:
        c_idx = _get_comp_idx(c_ref)
        loc_mk = str_squish(p.get("local")) or ""
        vis_mk = str_squish(p.get("visitante")) or ""
        l_idx = _get_club_idx(loc_mk)
        v_idx = _get_club_idx(vis_mk)
        gl = round(float(p["goles_local"]))
        gv = round(float(p["goles_visitante"]))
        ofic = 1 if p.get("es_resultado_oficial") is True else 0
        m_idx = len(matches_table)
        match_idx_by_id[mid_s] = m_idx
        matches_table.append([mid_s, str(p.get("fecha") or ""), c_idx, l_idx, v_idx, gl, gv, ofic])
        match_meta_by_id[mid_s] = (loc_mk, vis_mk, gl, gv)

    # 4. Aggregate goals & cards per (pid, mid) + conceded goal minutes per (mid, team) for GK stats
    goals_by_pm: Counter[tuple[str, str]] = Counter()
    conceded_mins_by_mt: dict[tuple[str, str], list[float | None]] = defaultdict(list)
    for g in ctx.pipe.goles_df_unificado:
        mid_s = str(g.get("id_partido") or "")
        if mid_s not in match_idx_by_id:
            continue
        pid = g.get("id")
        tipo = g.get("tipo")
        if pid is not None and tipo == "Normal":
            goals_by_pm[(str(pid), mid_s)] += 1
        loc_mk, vis_mk, _, _ = match_meta_by_id[mid_s]
        eq_acred = str_squish(g.get("equipo_acreditado") or "") or ""
        if eq_acred:
            conceded_team = vis_mk if eq_acred == loc_mk else loc_mk
            raw_m = g.get("minuto")
            try:
                m_f = float(raw_m) if raw_m is not None and str(raw_m).strip() != "" else None
            except (TypeError, ValueError):
                m_f = None
            conceded_mins_by_mt[(mid_s, conceded_team)].append(m_f)

    yellows_by_pm: Counter[tuple[str, str]] = Counter()
    reds_by_pm: Counter[tuple[str, str]] = Counter()
    for t in ctx.pipe.tarjetas_df_unificado:
        mid_s = str(t.get("id_partido") or "")
        pid = t.get("id")
        if pid is None or mid_s not in match_idx_by_id:
            continue
        tt = t.get("tipo")
        if tt == "Amarilla":
            yellows_by_pm[(str(pid), mid_s)] += 1
        elif tt in ("Roja", "Doble Amarilla"):
            reds_by_pm[(str(pid), mid_s)] += 1

    # 5. Build sharded per-player appearances (only actual played appearances, minutos_jugados > 0)
    buckets: list[dict[str, list[list[Any]]]] = [{} for _ in range(_COMPARE_BUCKETS)]
    clubs_used_by_p: dict[str, Counter[str]] = defaultdict(Counter)
    era_names_by_p_canon: dict[tuple[str, str], set[str]] = defaultdict(set)
    curr_club_cand_by_p: dict[str, tuple[int, float, str]] = {}
    temp_actual = ctx.temporada_actual
    skip_teams = set(ctx.stats.team_names_to_skip_mk)

    def _dmy_ord(val: Any) -> int:
        s = str(val or "").strip()
        if len(s) == 10 and s[2] == "." and s[5] == ".":
            try:
                return int(s[6:10]) * 10000 + int(s[3:5]) * 100 + int(s[0:2])
            except ValueError:
                return 0
        return 0

    seen_pm: set[tuple[str, str]] = set()
    for ap in ctx.pipe.apariciones_df:
        pid = ap.get("id")
        mid = ap.get("id_partido")
        if pid is None or mid is None:
            continue
        pid_s = str(pid)
        mid_s = str(mid)
        if pid_s in skip_players:
            continue

        # Track current-season club identically to player profile header (including bench appearances)
        eq_curr = str_squish(ap.get("equipo")) or ""
        if eq_curr and eq_curr != "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430" and eq_curr not in skip_teams:
            p_ref = ctx.partidos_by_id.get(mid_s)
            temp_eff = str(
                (p_ref.get("competicion_temporada") if p_ref and p_ref.get("competicion_temporada") is not None else ap.get("competicion_temporada"))
                or ""
            )
            if temp_eff == temp_actual and not (p_ref is not None and bool(p_ref.get("es_partido_seleccion"))):
                d_ord = _dmy_ord(p_ref.get("fecha") if p_ref else None)
                try:
                    id_num = float(mid_s)
                except ValueError:
                    id_num = float("-inf")
                prev_c = curr_club_cand_by_p.get(pid_s)
                if prev_c is None or (d_ord, id_num) > (prev_c[0], prev_c[1]):
                    curr_club_cand_by_p[pid_s] = (d_ord, id_num, eq_curr)

        if mid_s not in match_idx_by_id:
            continue
        mins_raw = ap.get("minutos_jugados")
        if mins_raw is None:
            continue
        mins_f = float(mins_raw)
        if mins_f <= 0:
            continue
        if (pid_s, mid_s) in seen_pm:
            continue
        seen_pm.add((pid_s, mid_s))

        loc_mk, vis_mk, gl, gv = match_meta_by_id[mid_s]
        eq_mk = str_squish(ap.get("equipo")) or ""
        side = 1 if (eq_mk == vis_mk and eq_mk != loc_mk) else 0
        club_mk = eq_mk or (vis_mk if side == 1 else loc_mk)
        c_idx = _get_club_idx(club_mk)
        canon_c = resolver_club_canonico(club_mk, continuity) or club_mk
        clubs_used_by_p[pid_s][canon_c] += 1
        era_names_by_p_canon[(pid_s, canon_c)].add(club_mk)

        mins_i = round(mins_f)
        starter = 1 if ap.get("tipo") == "Titular" else 0
        is_gk = 1 if bool(ap.get("es_portera")) else 0
        g_cnt = goals_by_pm.get((pid_s, mid_s), 0)
        y_cnt = yellows_by_pm.get((pid_s, mid_s), 0)
        r_cnt = reds_by_pm.get((pid_s, mid_s), 0)

        ga_val: int | None = None
        cs_val = 0
        if is_gk:
            opp_goals = gv if side == 0 else gl
            c_list = conceded_mins_by_mt.get((mid_s, club_mk), [])
            m_in = float(ap.get("minuto_entrada") or 0)
            m_out = float(ap.get("minuto_salida") or 90)
            if c_list and len(c_list) == opp_goals and all(x is not None for x in c_list):
                ga_val = sum(1 for x in c_list if x is not None and m_in <= x <= m_out)
            else:
                ga_val = opp_goals
            cs_val = 1 if (ga_val == 0 and mins_i >= 45) else 0

        b_id = _player_compare_bucket(pid_s)
        buckets[b_id].setdefault(pid_s, []).append(
            [match_idx_by_id[mid_s], side, c_idx, mins_i, starter, is_gk, g_cnt, y_cnt, r_cnt, ga_val, cs_val]
        )

    for b_dict in buckets:
        for pid_s in b_dict:
            b_dict[pid_s].sort(key=lambda r: r[0])

    # 5b. Compute top frequent rivals & teammates per player (for smart comparator suggestions)
    # Group appearances by match_idx -> list of (pid, side)
    apps_by_midx: dict[int, list[tuple[str, int]]] = defaultdict(list)
    for b_dict in buckets:
        for pid_s, p_rows in b_dict.items():
            for r in p_rows:
                apps_by_midx[r[0]].append((pid_s, r[1]))

    peer_counts: dict[str, dict[str, list[int]]] = defaultdict(dict)
    for participants in apps_by_midx.values():
        n_part = len(participants)
        if n_part < 2:
            continue
        for i in range(n_part):
            pi, si = participants[i]
            pi_map = peer_counts[pi]
            for j in range(i + 1, n_part):
                pj, sj = participants[j]
                idx_slot = 0 if si != sj else 1  # 0 = rivals, 1 = teammates
                c_ij = pi_map.get(pj)
                if c_ij is None:
                    pi_map[pj] = [1, 0] if idx_slot == 0 else [0, 1]
                else:
                    c_ij[idx_slot] += 1
                pj_map = peer_counts[pj]
                c_ji = pj_map.get(pi)
                if c_ji is None:
                    pj_map[pi] = [1, 0] if idx_slot == 0 else [0, 1]
                else:
                    c_ji[idx_slot] += 1

    # 6. Build players index array
    players_index: list[list[Any]] = []
    for pl in sorted(ctx.stats.jugadoras_stats_df, key=lambda r: str(r["id"])):
        pid_s = str(pl["id"])
        if pid_s in skip_players:
            continue
        b_id = _player_compare_bucket(pid_s)
        if pid_s not in buckets[b_id]:
            continue
        mk = str(pl.get("PlayerName_mk") or "")
        if not mk.strip():
            continue
        fb = cyr_to_lat_diacritics(mk)
        sq = _coalesce_nz(pl.get("PlayerName_sq"), fb)
        es = _coalesce_nz(pl.get("PlayerName_es"), fb)
        en = _coalesce_nz(pl.get("PlayerName_en"), fb)
        lat_val: Any = sq if (sq == es == en) else [sq, es, en]
        norm = _dedup_norm_terms([mk, sq, es, en])
        pos_code = str(pl.get("primary_position") or "")
        p_rows = buckets[b_id][pid_s]
        apps_tot = len(p_rows)
        goals_tot = sum(int(r[6]) for r in p_rows)

        era_club_idxs: list[int] = []
        for canon_c, _cnt in sorted(clubs_used_by_p[pid_s].items(), key=lambda kv: (-kv[1], kv[0])):
            used_nms = list(era_names_by_p_canon[(pid_s, canon_c)])
            disp_nm = ordenar_nombres_club_cronologico(ctx, used_nms, canon_c)[-1] if used_nms else canon_c
            era_club_idxs.append(_get_club_idx(disp_nm))

        # Top 8 frequent opponents/teammates: prioritize rivals first, then total shared matches
        raw_peers = peer_counts.get(pid_s, {})
        top_peers_list = [
            [other_id, cnts[0], cnts[1]]
            for other_id, cnts in sorted(
                raw_peers.items(),
                key=lambda kv: (-kv[1][0], -(kv[1][0] + kv[1][1]), kv[0]),
            )[:8]
        ]

        curr_cand = curr_club_cand_by_p.get(pid_s)
        curr_club_idx: int | None = _get_club_idx(curr_cand[2]) if curr_cand is not None else None

        players_index.append(
            [
                pid_s,
                b_id,
                mk,
                lat_val,
                norm,
                pos_code,
                apps_tot,
                goals_tot,
                era_club_idxs[:6],
                top_peers_list,
                curr_club_idx,
            ]
        )

    # 7. Write index.json, matches.json, and b00..b31.json deterministically
    index_payload = {
        "v": 1,
        "b": _COMPARE_BUCKETS,
        "clubs": clubs_table,
        "comps": comps_table,
        "p": players_index,
    }
    (cmp_dir / "index.json").write_bytes(
        (json_dumps_safe(index_payload) + "\n").encode("utf-8")
    )
    (cmp_dir / "matches.json").write_bytes(
        (json_dumps_safe({"m": matches_table}) + "\n").encode("utf-8")
    )
    for b_id, b_dict in enumerate(buckets):
        ordered_b = {k: b_dict[k] for k in sorted(b_dict.keys())}
        (cmp_dir / f"b{b_id:02d}.json").write_bytes(
            (json_dumps_safe(ordered_b) + "\n").encode("utf-8")
        )

    return {
        "players": len(players_index),
        "matches": len(matches_table),
        "clubs": len(clubs_table),
        "buckets": _COMPARE_BUCKETS,
    }


def write_today_data(ctx: SiteContext, out_dir: Path) -> dict[str, int]:
    """Generate compact ``assets/today.json`` for client-side Birthdays & On This Day in Europe/Skopje.

    Strictly enforces minor privacy: players under 16 are NEVER included in birthdays.
    """
    from .helpers import get_club_logo_path

    assets_dir = out_dir / "assets"
    assets_dir.mkdir(parents=True, exist_ok=True)
    dicts = ctx.pipe.dictionaries
    continuity = dicts.club_continuity
    temp_actual = ctx.temporada_actual
    skip_players = set(ctx.stats.player_ids_to_skip)

    clubs_table: list[list[Any]] = []
    club_idx_by_mk: dict[str, int] = {}

    def _get_club_idx(club_mk: str) -> int:
        c_s = str_squish(club_mk) or ""
        if c_s in club_idx_by_mk:
            return club_idx_by_mk[c_s]
        ent = ctx.entity_by_mk.get(c_s)
        fb = cyr_to_lat_diacritics(c_s)
        sq = _coalesce_nz(ent.get("translated_name_sq") if ent else None, fb)
        es = _coalesce_nz(ent.get("translated_name_es") if ent else None, fb)
        en = _coalesce_nz(ent.get("translated_name_en") if ent else None, fb)
        logo = get_club_logo_path(ctx, c_s, size="sm")
        idx = len(clubs_table)
        clubs_table.append([c_s, sq, es, en, logo])
        club_idx_by_mk[c_s] = idx
        return idx

    comps_table: list[list[Any]] = []
    comp_idx_by_key: dict[tuple[str, str], int] = {}

    def _get_comp_idx(cn: str, ct: str) -> int:
        k = (cn, ct)
        if k in comp_idx_by_key:
            return comp_idx_by_key[k]
        cr = ctx.comp_by_name_season.get(k)
        mk_c = _coalesce_nz(cr.get("nombre_completo_mk") if cr else None, cn)
        sq_c = _coalesce_nz(cr.get("nombre_completo_sq") if cr else None, mk_c)
        es_c = _coalesce_nz(cr.get("nombre_completo_es") if cr else None, mk_c)
        en_c = _coalesce_nz(cr.get("nombre_completo_en") if cr else None, mk_c)
        idx = len(comps_table)
        comps_table.append([mk_c, sq_c, es_c, en_c])
        comp_idx_by_key[k] = idx
        return idx

    # Latest club per player (prefer current season, else latest played season)
    latest_club_by_pid: dict[str, tuple[int, str, str]] = {}
    for cr in ctx.stats.career_summary_jugadoras_df:
        pid_s = str(cr.get("id") or "")
        eq_s = str_squish(cr.get("equipo")) or ""
        ct_s = str(cr.get("competicion_temporada") or "")
        if not pid_s or not eq_s or eq_s == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430":
            continue
        try:
            sy = int(ct_s[:2])
        except ValueError:
            sy = 0
        is_cur = 1 if ct_s == temp_actual else 0
        cand = (is_cur, sy, int(cr.get("Played") or 0))
        prev = latest_club_by_pid.get(pid_s)
        if prev is None or (cand[0], cand[1], cand[2]) > (prev[0], int(prev[1][:2]) if prev[1][:2].isdigit() else 0, 0):
            latest_club_by_pid[pid_s] = (is_cur, ct_s, eq_s)

    # 1. Birthdays keyed by MM-DD (strictly >= 16 years old)
    birthdays_by_md: dict[str, list[list[Any]]] = defaultdict(list)
    seen_bday: set[str] = set()
    bday_count = 0
    for pl in sorted(ctx.stats.jugadoras_stats_df, key=lambda r: (-(int(r.get("Played") or 0)), str(r.get("id") or ""))):
        pid_s = str(pl.get("id") or "").strip()
        if not pid_s or pid_s in seen_bday or pid_s in skip_players:
            continue
        dob_raw = pl.get("fecha_nacimiento")
        if dob_raw is None:
            continue
        try:
            dob_d = parse_iso_date_strict(dob_raw)
        except ValueError:
            continue
        if dob_d is None or is_under_16(dob_d, ctx.clock.today):
            continue
        seen_bday.add(pid_s)
        mk_n = str(pl.get("PlayerName_mk") or "").strip()
        if not mk_n:
            continue
        fb = cyr_to_lat_diacritics(mk_n)
        sq_n = _coalesce_nz(pl.get("PlayerName_sq"), fb)
        es_n = _coalesce_nz(pl.get("PlayerName_es"), fb)
        en_n = _coalesce_nz(pl.get("PlayerName_en"), fb)
        lat_v: Any = sq_n if (sq_n == es_n == en_n) else [sq_n, es_n, en_n]
        lc = latest_club_by_pid.get(pid_s)
        c_idx = _get_club_idx(lc[2]) if lc is not None else None
        is_active = 1 if (lc is not None and lc[0] == 1) else 0
        md_key = f"{dob_d.month:02d}-{dob_d.day:02d}"
        birthdays_by_md[md_key].append([pid_s, mk_n, lat_v, dob_d.year, c_idx, is_active])
        bday_count += 1

    # 2. Historical matches keyed by MM-DD (top 6 notable played matches per day)
    def _match_notability(m: dict[str, Any]) -> tuple[int, int, int, str]:
        cn_l = str(m.get("competicion_nombre") or "").lower()
        jr_l = str(m.get("jornada") or "").lower()
        score = 0
        if "\u043a\u0443\u043f" in cn_l and ("\u0444\u0438\u043d\u0430\u043b" in jr_l or "final" in jr_l):
            score += 100
        elif "\u043f\u0440\u0432\u0430" in cn_l:
            score += 60
        elif "\u043a\u0443\u043f" in cn_l or "\u0431\u0430\u0440\u0430\u0436" in cn_l:
            score += 50
        elif "\u0432\u0442\u043e\u0440\u0430" in cn_l:
            score += 30
        else:
            score += 15
        if m.get("penales_local") is not None:
            score += 25
        gl = int(float(m.get("goles_local") or 0))
        gv = int(float(m.get("goles_visitante") or 0))
        tot_g = gl + gv
        # Prefer close high-scoring games or big finals over routine walkovers
        if bool(m.get("es_resultado_oficial")):
            score -= 40
        return (-score, -tot_g, -abs(gl - gv), str(m.get("id_partido") or ""))

    matches_cand_by_md: dict[str, list[tuple[tuple[int, int, int, str], int, dict[str, Any]]]] = defaultdict(list)
    for m in ctx.pipe.partidos_df:
        pid = m.get("id_partido")
        if pid is None or str(pid) not in ctx.generated_match_ids:
            continue
        if bool(m.get("es_programado")) or (bool(m.get("es_cancelado")) and not bool(m.get("es_resultado_oficial"))):
            continue
        if m.get("goles_local") is None or m.get("goles_visitante") is None:
            continue
        f_s = str(m.get("fecha") or "").strip()
        if len(f_s) != 10 or f_s[2] != "." or f_s[5] != ".":
            continue
        try:
            dd = int(f_s[0:2])
            mm = int(f_s[3:5])
            yy = int(f_s[6:10])
        except ValueError:
            continue
        if not (1 <= mm <= 12 and 1 <= dd <= 31 and yy >= 2000):
            continue
        md_key = f"{mm:02d}-{dd:02d}"
        matches_cand_by_md[md_key].append((_match_notability(m), yy, m))

    matches_by_md: dict[str, list[list[Any]]] = {}
    match_count = 0
    for md_key in sorted(matches_cand_by_md.keys()):
        cands = sorted(matches_cand_by_md[md_key], key=lambda item: (item[0], -item[1]))[:6]
        rows_out: list[list[Any]] = []
        for _rank, yy, m in cands:
            cn = str(m.get("competicion_nombre") or "")
            ct = str(m.get("competicion_temporada") or "")
            loc_mk = str(m.get("local") or "")
            vis_mk = str(m.get("visitante") or "")
            # Ensure club continuity lookup stays valid if needed
            _ = resolver_club_canonico(loc_mk, continuity)
            pl = int(float(m["penales_local"])) if m.get("penales_local") is not None else None
            pv = int(float(m["penales_visitante"])) if m.get("penales_visitante") is not None else None
            rows_out.append(
                [
                    str(m["id_partido"]),
                    yy,
                    _get_comp_idx(cn, ct),
                    _get_club_idx(loc_mk),
                    _get_club_idx(vis_mk),
                    int(float(m["goles_local"])),
                    int(float(m["goles_visitante"])),
                    1 if bool(m.get("es_resultado_oficial")) else 0,
                    pl,
                    pv,
                ]
            )
        if rows_out:
            matches_by_md[md_key] = rows_out
            match_count += len(rows_out)

    today_payload = {
        "v": 1,
        "clubs": clubs_table,
        "comps": comps_table,
        "b": {k: birthdays_by_md[k] for k in sorted(birthdays_by_md.keys())},
        "m": matches_by_md,
    }
    (assets_dir / "today.json").write_bytes(
        (json_dumps_safe(today_payload) + "\n").encode("utf-8")
    )
    return {"birthdays": bday_count, "matches": match_count, "days": len(set(birthdays_by_md) | set(matches_by_md))}
