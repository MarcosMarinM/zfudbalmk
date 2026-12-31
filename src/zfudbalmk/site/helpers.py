"""Shared HTML rendering helpers, multilingual spans, navigation, and snapshot palettes."""
from __future__ import annotations

import math
import posixpath
import re
from typing import Any

from ..dictionaries import (
    normalizar_categoria_competicion,
    obtener_historial_nombres_club,
    resolver_club_canonico,
)
from ..text.names import normalize_for_join, str_squish
from ..text.slug import generar_id_seguro
from .context import ARCHIVOS, CARPETAS, CDN_LOGOS_URL, SiteContext
from .escape import escape_html_attr, escape_html_text, json_dumps_safe
from .seo import (
    DEFAULT_DESCRIPTION,
    DEFAULT_OG_IMAGE_ALT,
    DEFAULT_OG_IMAGE_HEIGHT,
    DEFAULT_OG_IMAGE_URL,
    DEFAULT_OG_IMAGE_WIDTH,
    SITE_NAME,
    PageMeta,
    canonical_url,
    serialize_json_ld,
)
from .templates_env import get_jinja_env

_RE_TEAM_SPLIT = re.compile(r"\s*(?:/|;)\s*")
_RE_MINI_LOGO = re.compile(r"mini-logo")
_RE_SMALL_LOGO = re.compile(r"team-logo-small|sp-table-logo|\blogo\b")
_RE_MED_LOGO = re.compile(r"team-logo|comp-hub-team-logo")
_RE_YOUTH_NAV_EXTRA = re.compile(
    r"\u0444\u0444\u043c|ffm|\u043f\u043e\u043c\u0430\u043b\u0438[\s/-]*\u043f\u0435\u0442\u043b\u0438\u045a\u0430"
    r"|\u043f\u043e\u043c\u0430\u043b\u0438[\s/-]*\u043f\u0435\u0442\u043b\u0438\u043d\u0458\u0430"
    r"|\u043f\u0435\u0442\u043b\u0438\u045a\u0430|petlinja|petlinj\u00eb"
    r"|\u0434\u0435\u0442\u0441\u043a\u0430|detska|kids|child|children"
    r"|\u043c\u043b\u0430\u0434\u0438\u043d|mladin|junior|youth|juven"
    r"|\u043f\u0438\u043e\u043d\u0435\u0440|pioner|\u043a\u0430\u0434\u0435\u0442|kadet|cadet",
    re.IGNORECASE,
)
_JUVENTUD_CATS = frozenset(
    {
        "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438",
        "\u041a\u0430\u0434\u0435\u0442\u0438",
        "\u041f\u0438\u043e\u043d\u0435\u0440\u0438",
        "\u041c\u043b\u0430\u0434\u0438 \u041f\u0438\u043e\u043d\u0435\u0440\u0438",
        "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430",
        "\u041f\u0435\u0442\u043b\u0438\u045a\u0430",
        "\u0414\u0435\u0442\u0441\u043a\u0430 \u043b\u0438\u0433\u0430",
    }
)
_CAT_TO_NAV_KEY = {
    "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438": "nav.mladinci_cat_base",
    "\u041a\u0430\u0434\u0435\u0442\u0438": "nav.kadeti_cat_base",
    "\u041f\u0438\u043e\u043d\u0435\u0440\u0438": "nav.pioneri_cat_base",
    "\u041c\u043b\u0430\u0434\u0438 \u041f\u0438\u043e\u043d\u0435\u0440\u0438": "nav.ppioneri_cat_base",
    "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430": "nav.pomali_petlinja_cat_base",
    "\u041f\u0435\u0442\u043b\u0438\u045a\u0430": "nav.petlinja_cat_base",
    "\u0414\u0435\u0442\u0441\u043a\u0430 \u043b\u0438\u0433\u0430": "nav.detski_cat_base",
}
_CAT_DEFAULT_MAX_AGE = {
    "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438": 16,
    "\u041a\u0430\u0434\u0435\u0442\u0438": 14,
    "\u041f\u0438\u043e\u043d\u0435\u0440\u0438": 17,
    "\u041c\u043b\u0430\u0434\u0438 \u041f\u0438\u043e\u043d\u0435\u0440\u0438": 16,
    "\u041f\u0435\u0442\u043b\u0438\u045a\u0430": 15,
    "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430": 14,
    "\u0414\u0435\u0442\u0441\u043a\u0430 \u043b\u0438\u0433\u0430": 13,
}

_ANTI_FOUC_SCRIPT = (
    "(function(){try{var d=document.documentElement;var t=localStorage.getItem('zfudbalmk-theme');"
    "if(t!=='dark'&&t!=='light'){t=window.matchMedia&&window.matchMedia('(prefers-color-scheme: dark)').matches?'dark':'light';}"
    "d.setAttribute('data-theme',t);var p=new URLSearchParams(location.search).get('lang');"
    "var l=p||localStorage.getItem('zfudbalmk-lang')||'mk';"
    "if(['mk','sq','es','en'].indexOf(l)!==-1){d.lang=l;}}catch(e){}})();"
)


def pjoin(*parts: str) -> str:
    """Join URL path segments with forward slashes (supporting `.`, `..`, and root `/`)."""
    cleaned = [str(p) for p in parts if p is not None and str(p) != ""]
    if not cleaned:
        return ""
    if cleaned[0] == "/":
        rest = "/".join(p.lstrip("/") for p in cleaned[1:] if p.lstrip("/"))
        return f"/{rest}"
    return "/".join(cleaned)


def rel_href(path_to_root: str, *parts: str) -> str:
    return posixpath.join(path_to_root, *parts)


def t_text(ctx: SiteContext, key: str, lang: str = "mk") -> str:
    textos = ctx.pipe.dictionaries.textos
    val = textos.get(lang, {}).get(key)
    if val is not None:
        return val
    fb = textos.get("mk", {}).get(key)
    return fb if fb is not None else key


def has_translation_key(ctx: SiteContext, key: str | None) -> bool:
    if not key or not key.strip():
        return False
    textos = ctx.pipe.dictionaries.textos
    return any(key in textos.get(lg, {}) for lg in ctx.pipe.dictionaries.idiomas_soportados)


def render_multilang_spans(
    vals_by_lang: dict[str, str],
    langs: list[str],
    *,
    is_html: bool = False,
) -> str:
    """Render multilingual `<span>` markup, collapsing identical Latin variants to `.lang-lat`."""
    lat_langs = [lg for lg in langs if lg != "mk"]
    if "mk" in vals_by_lang and len(lat_langs) >= 2 and all(lg in vals_by_lang for lg in lat_langs):
        lat_vals = [str(vals_by_lang[lg] or "") for lg in lat_langs]
        if len(set(lat_vals)) == 1:
            mk_txt = str(vals_by_lang["mk"] or "")
            lat_txt = lat_vals[0]
            if not is_html:
                mk_txt = escape_html_text(mk_txt)
                lat_txt = escape_html_text(lat_txt)
            return f'<span class="lang-mk">{mk_txt}</span>\n<span class="lang-lat">{lat_txt}</span>'
    parts: list[str] = []
    for lg in langs:
        txt = str(vals_by_lang.get(lg) or "")
        if not is_html:
            txt = escape_html_text(txt)
        parts.append(f'<span class="lang-{lg}">{txt}</span>')
    return "\n".join(parts)


def t_html(ctx: SiteContext, key: str) -> str:
    langs = ctx.pipe.dictionaries.idiomas_soportados
    textos = ctx.pipe.dictionaries.textos
    vals = {lg: (textos.get(lg, {}).get(key) if key in textos.get(lg, {}) else key) for lg in langs}
    return render_multilang_spans(vals, langs, is_html=True)


def render_role_label(ctx: SiteContext, role_key: str | None, role_raw: str | None = None) -> str:
    if has_translation_key(ctx, role_key):
        assert role_key is not None
        return t_html(ctx, role_key)
    if role_raw and str(role_raw).strip():
        return escape_html_text(role_raw)
    if role_key and str(role_key).strip():
        return escape_html_text(role_key)
    return ""


def get_entity_name(ctx: SiteContext, original_name_mk: str | None, lang: str) -> str:
    if original_name_mk is None:
        return ""
    ent = ctx.entity_by_mk.get(original_name_mk)
    if ent is None:
        nk = normalize_for_join(original_name_mk)
        if nk:
            ent = ctx.entity_by_norm.get(nk)
    if ent is not None:
        val = ent.get(f"translated_name_{lang}")
        if val:
            return str(val)
    return str(original_name_mk)


def entity_name_spans(ctx: SiteContext, original_name_mk: str | None) -> str:
    langs = ctx.pipe.dictionaries.idiomas_soportados
    if original_name_mk is None:
        return render_multilang_spans({lg: "" for lg in langs}, langs, is_html=False)
    ent = ctx.entity_by_mk.get(original_name_mk)
    if ent is None:
        nk = normalize_for_join(original_name_mk)
        if nk:
            ent = ctx.entity_by_norm.get(nk)
    vals: dict[str, str] = {}
    for lg in langs:
        cand = ent.get(f"translated_name_{lg}") if ent is not None else None
        vals[lg] = str(cand) if cand else str(original_name_mk)
    return render_multilang_spans(vals, langs, is_html=False)


def player_name_spans(ctx: SiteContext, player_id: str | None) -> str:
    langs = ctx.pipe.dictionaries.idiomas_soportados
    tid = str(player_id or "")
    row = ctx.player_by_id.get(tid)
    vals: dict[str, str] = {}
    for lg in langs:
        nm = row.get(f"PlayerName_{lg}") if row is not None else None
        vals[lg] = str(nm) if nm is not None else tid
    return render_multilang_spans(vals, langs, is_html=False)


def player_name_spans_from_row(ctx: SiteContext, row: dict[str, Any] | None) -> str:
    langs = ctx.pipe.dictionaries.idiomas_soportados
    id_fb = str_squish(str(row["id"])) if (row and row.get("id") is not None) else ""
    vals: dict[str, str] = {}
    for lg in langs:
        raw = row.get(f"PlayerName_{lg}") if row else None
        nm = str_squish(str(raw)) if raw is not None else ""
        if not nm or nm.lower() == "na":
            vals[lg] = id_fb if id_fb else "???"
        else:
            vals[lg] = nm
    return render_multilang_spans(vals, langs, is_html=False)


def comp_name_spans(
    ctx: SiteContext,
    comp_row: dict[str, Any],
    season_override: str | None = None,
) -> str:
    langs = ctx.pipe.dictionaries.idiomas_soportados
    base = str(comp_row.get("competicion_nombre") or "???")
    curr_s = str(comp_row.get("competicion_temporada") or "")
    vals: dict[str, str] = {}
    for lg in langs:
        nm = comp_row.get(f"nombre_completo_{lg}")
        s = str(nm) if nm is not None else base
        if season_override is not None and curr_s:
            s = s.replace(curr_s, season_override, 1)
        vals[lg] = s
    return render_multilang_spans(vals, langs, is_html=False)


def category_label_spans(ctx: SiteContext, current_cat: str, current_max_age: float) -> str:
    langs = ctx.pipe.dictionaries.idiomas_soportados
    textos = ctx.pipe.dictionaries.textos
    cat_key = _CAT_TO_NAV_KEY.get(current_cat)
    age_s = str(int(current_max_age)) if isinstance(current_max_age, float) and current_max_age.is_integer() else str(current_max_age)
    parts: list[str] = []
    for lg in langs:
        cat_nm = textos.get(lg, {}).get(cat_key, current_cat) if cat_key else current_cat
        prefix = textos.get(lg, {}).get("nav.sub_prefix", "U")
        parts.append(f'<span class="lang-{lg}">{escape_html_text(f"{cat_nm} ({prefix}{age_s})")}</span>')
    return "\n".join(parts)


def get_national_team_iso(ctx: SiteContext, team_name_mk: str | None) -> str | None:
    if not team_name_mk:
        return None
    return ctx.iso_by_mk.get(team_name_mk)


def get_team_media_url(ctx: SiteContext, nombre_equipo_mk: str | None, size: str = "lg") -> str:
    """Return flag SVG URL for national teams or club crest WebP URL for clubs."""
    iso = get_national_team_iso(ctx, nombre_equipo_mk)
    if iso is not None:
        return f"https://hatscripts.github.io/circle-flags/flags/{iso}.svg"
    return get_club_logo_path(ctx, nombre_equipo_mk, size=size)


def nt_tournament_spans(ctx: SiteContext, partido: dict[str, Any]) -> str:
    """Render 4-language spans for a national team match tournament name."""
    langs = ctx.pipe.dictionaries.idiomas_soportados
    fallback = t_text(ctx, "competition_reprezentacija", "mk")
    vals: dict[str, str] = {}
    for lg in langs:
        v = partido.get(f"nt_comp_{lg}")
        vals[lg] = str(v) if (v is not None and str(v).strip()) else t_text(ctx, "competition_reprezentacija", lg) or fallback
    return render_multilang_spans(vals, langs, is_html=False)


def nt_category_spans(ctx: SiteContext, cat: str | None) -> str:
    """Render 4-language spans for a national team category (`A`, `U-19`, `U-17`, `U-16`, `U-15`)."""
    c = (cat or "A").strip().upper()
    key_map = {
        "A": "nt_cat_A",
        "U-19": "nt_cat_U19",
        "U-17": "nt_cat_U17",
        "U-16": "nt_cat_U16",
        "U-15": "nt_cat_U15",
    }
    k = key_map.get(c)
    if k and has_translation_key(ctx, k):
        return t_html(ctx, k)
    return escape_html_text(c)


def get_club_logo_path(ctx: SiteContext, nombre_equipo_mk: str | None, size: str = "lg") -> str:
    dicts = ctx.pipe.dictionaries
    mapa_lat = dicts.mapa_nombres_latinos
    nombre_eff = str(nombre_equipo_mk or "")
    slug_file = f"{generar_id_seguro(nombre_eff, mapa_lat) or ''}.webp"
    existe_logo = slug_file in ctx.logos_existentes_slugs
    if not existe_logo and nombre_eff.strip():
        canon_mk = resolver_club_canonico(nombre_eff, dicts.club_continuity)
        if canon_mk and canon_mk != nombre_eff:
            canon_file = f"{generar_id_seguro(canon_mk, mapa_lat) or ''}.webp"
            if canon_file in ctx.logos_existentes_slugs:
                nombre_eff = canon_mk
                existe_logo = True
    archivo_mk = f"{nombre_eff}.webp" if existe_logo else "NOLOGO.webp"
    if size == "sm" and ctx.use_logo_thumbnails and archivo_mk in ctx.logos_64_existentes:
        return f"{CDN_LOGOS_URL}64/{archivo_mk}"
    return f"{CDN_LOGOS_URL}{archivo_mk}"


def get_logo_tag(
    ctx: SiteContext,
    nombre_equipo_mk: str | None,
    *,
    css_class: str = "team-logo",
    size: str | None = None,
    width: int | None = None,
    height: int | None = None,
) -> str:
    cls_str = css_class.strip()
    if size is None:
        size = "lg" if not cls_str else "sm"
    if width is None or height is None:
        inferred: int | None = None
        if _RE_MINI_LOGO.search(cls_str):
            inferred = 16
        elif _RE_SMALL_LOGO.search(cls_str):
            inferred = 20
        elif _RE_MED_LOGO.search(cls_str):
            inferred = 24
        if width is None:
            width = inferred
        if height is None:
            height = inferred

    iso = get_national_team_iso(ctx, nombre_equipo_mk)
    alt_esc = escape_html_attr(nombre_equipo_mk or "")
    if iso is not None:
        src = f"https://hatscripts.github.io/circle-flags/flags/{iso}.svg"
        cls_final = f"{css_class} national-team-flag"
    else:
        src = get_club_logo_path(ctx, nombre_equipo_mk, size=size)
        cls_final = css_class

    attrs = [
        f'class="{escape_html_attr(cls_final)}"',
        f'src="{escape_html_attr(src)}"',
        f'alt="{alt_esc}"',
    ]
    if width is not None:
        attrs.append(f'width="{width}"')
    if height is not None:
        attrs.append(f'height="{height}"')
    attrs.append('loading="lazy"')
    attrs.append('decoding="async"')
    return f"<img {' '.join(attrs)}/>"


def render_team_names(ctx: SiteContext, team_names_mk: str | None, path_to_root: str = "..") -> str:
    if not team_names_mk:
        return ""
    teams = [t for t in _RE_TEAM_SPLIT.split(str(team_names_mk)) if t]
    if not teams:
        return ""
    parts: list[str] = []
    for i, tm in enumerate(teams):
        slug = ctx.club_slug(tm)
        href = pjoin(path_to_root, CARPETAS["timovi"], f"{slug}.html")
        el = (
            f'<span class="team-cell">{get_logo_tag(ctx, tm)}'
            f'<a href="{escape_html_attr(href)}">{entity_name_spans(ctx, tm)}</a></span>'
        )
        parts.append(el + "<br/>" if i < len(teams) - 1 else el)
    return "\n".join(parts)


def render_team_names_text(ctx: SiteContext, teams_mk: str | None) -> str:
    if not teams_mk:
        return ""
    teams = [t.strip() for t in re.split(r";|/", str(teams_mk)) if t.strip()]
    if not teams:
        return ""
    parts = [entity_name_spans(ctx, t) for t in teams]
    return "<br/>\n".join(parts)


def build_page_titles_map(
    ctx: SiteContext,
    mk: str,
    sq: str | None = None,
    es: str | None = None,
    en: str | None = None,
) -> dict[str, str]:
    site_tag = t_text(ctx, "site_title", "mk") or "@zfudbalmk"

    def _fmt(x: str | None) -> str:
        s = str_squish(str(x or "")) or ""
        return site_tag if (not s or s == site_tag) else f"{s} \u00b7 {site_tag}"

    return {
        "mk": _fmt(mk),
        "sq": _fmt(mk if sq is None else sq),
        "es": _fmt(mk if es is None else es),
        "en": _fmt(mk if en is None else en),
    }


def title_map_for_key(ctx: SiteContext, key: str) -> dict[str, str]:
    textos = ctx.pipe.dictionaries.textos
    return build_page_titles_map(
        ctx,
        textos.get("mk", {}).get(key, key),
        textos.get("sq", {}).get(key, key),
        textos.get("es", {}).get(key, key),
        textos.get("en", {}).get(key, key),
    )


def title_map_for_comp(
    ctx: SiteContext,
    comp_row: dict[str, Any],
    prefix_key: str | None = None,
) -> dict[str, str]:
    textos = ctx.pipe.dictionaries.textos

    def _get_c(lg: str) -> str:
        val = comp_row.get(f"nombre_completo_{lg}")
        nm = str(val) if (val is not None and str(val)) else str(comp_row.get("competicion_nombre") or "")
        if prefix_key is not None:
            pref = textos.get(lg, {}).get(prefix_key, prefix_key)
            return f"{pref} - {nm}"
        return nm

    return build_page_titles_map(ctx, _get_c("mk"), _get_c("sq"), _get_c("es"), _get_c("en"))


def title_map_for_entity(ctx: SiteContext, orig_mk: str) -> dict[str, str]:
    return build_page_titles_map(
        ctx,
        get_entity_name(ctx, orig_mk, "mk"),
        get_entity_name(ctx, orig_mk, "sq"),
        get_entity_name(ctx, orig_mk, "es"),
        get_entity_name(ctx, orig_mk, "en"),
    )


def title_map_for_player(ctx: SiteContext, p_row: dict[str, Any]) -> dict[str, str]:
    def _gp(lg: str) -> str:
        v = p_row.get(f"PlayerName_{lg}")
        if v is None or not str(v).strip():
            fb = p_row.get("PlayerName_mk") or p_row.get("id") or ""
            return str(fb)
        return str(v)

    return build_page_titles_map(ctx, _gp("mk"), _gp("sq"), _gp("es"), _gp("en"))


def etiqueta_jornada_por_clave(
    ctx: SiteContext,
    clave_jornada: str | None,
    fallback_jornada: Any,
) -> str:
    if clave_jornada and str(clave_jornada).strip():
        return t_html(ctx, str(clave_jornada))
    fb = str_squish(str(fallback_jornada)) if fallback_jornada is not None else ""
    return escape_html_text(fb) if fb else ""


def obtener_clase_zona_clasificacion(
    texto_key: str | None = None,
    color: str | None = None,
) -> str | None:
    k = str(texto_key).strip() if texto_key is not None else ""
    c_hex = str(color).strip().upper() if color is not None else ""
    if k in {"legend_champions_league", "legend_direct_promotion", "legend_promotion"} or c_hex == "#008000":
        return "zone-ucl"
    if k in {"legend_relegation_playoff", "legend_promotion_playoff"} or c_hex == "#D4AF37":
        return "zone-playoff"
    if k == "legend_direct_relegation" or c_hex == "#FF0000":
        return "zone-relegation"
    return None


def fmt_int(val: Any) -> str:
    """Format integer/float numeric value the same way R's as.character() does for whole numbers."""
    if val is None:
        return ""
    if isinstance(val, bool):
        return "TRUE" if val else "FALSE"
    if isinstance(val, int):
        return str(val)
    if isinstance(val, float):
        if math.isnan(val):
            return ""
        if val.is_integer():
            return str(int(val))
        return f"{val:g}"
    return str(val)


def render_person_role_links(
    ctx: SiteContext,
    person_mk: str | None,
    current_role: str,
    path_to_root: str = "..",
    *,
    current_slug: str | None = None,
) -> str:
    """Render cross-role profile links (player <-> staff <-> referee)."""
    if not person_mk or not str(person_mk).strip():
        return ""
    nm = str(person_mk).strip()
    if current_role == "player" and current_slug is not None and ctx.player_unique_id_by_name.get(nm) != current_slug:
        return ""
    role_specs = {
        "player": (CARPETAS["jugadoras"], "player_type", ctx.player_unique_id_by_name),
        "staff": (CARPETAS["staff"], "staff_type", ctx.staff_slug_by_name),
        "referee": (CARPETAS["arbitros"], "referee_type", ctx.referee_slug_by_name),
    }
    link_parts: list[str] = []
    for target_role in ("player", "staff", "referee"):
        if target_role == current_role:
            continue
        folder, label_key, lookup = role_specs[target_role]
        slug = lookup.get(nm)
        if not slug:
            continue
        pair_k = "_".join(sorted((current_role, target_role)))
        if ctx.is_cross_role_excluded(nm, pair_k):
            continue
        href = pjoin(path_to_root, folder, f"{slug}.html")
        lbl_html = t_html(ctx, label_key).replace("\r", "").replace("\n", "")
        link_parts.append(f'<a class="person-cross-link" href="{escape_html_attr(href)}">{lbl_html} \u2192</a>')
    if not link_parts:
        return ""
    also_html = t_html(ctx, "person_also_as").replace("\r", "").replace("\n", "")
    sep = ' <span class="person-cross-sep" aria-hidden="true">\u00b7</span> '
    return (
        '<div class="person-cross-links">'
        f'<span class="person-cross-label">{also_html}:</span> '
        f"{sep.join(link_parts)}"
        "</div>"
    )


def ordenar_nombres_club_cronologico(
    ctx: SiteContext,
    names_used: list[str],
    canon_mk: str,
) -> list[str]:
    """Order historical and canonical club names chronologically."""
    u: list[str] = []
    seen: set[str] = set()
    for nm in names_used:
        if nm and str(nm).strip() and str(nm) not in seen:
            seen.add(str(nm))
            u.append(str(nm))
    if len(u) <= 1:
        return u if len(u) == 1 else [str(canon_mk)]
    hist = obtener_historial_nombres_club(canon_mk, ctx.pipe.dictionaries.club_continuity)
    chrono_order = [str(r["old_name"]) for r in reversed(hist) if r.get("old_name")] + [str(canon_mk)]
    u_set = set(u)
    in_chrono = [x for x in chrono_order if x in u_set]
    in_chrono_set = set(in_chrono)
    rest = [x for x in u if x not in in_chrono_set]
    return in_chrono + rest


def render_club_spans_unificados(ctx: SiteContext, names_ordered: list[str]) -> str:
    """Render ordered club names joined with ` / ` as multilingual spans."""
    if len(names_ordered) <= 1:
        return entity_name_spans(ctx, names_ordered[0] if names_ordered else "")
    parts = [
        entity_name_spans(ctx, nm).replace("\r", "").replace("\n", "")
        for nm in names_ordered
    ]
    return " / ".join(parts)


def crear_migas_pan(items: list[tuple[str, str | None]], right_el: str | None = None) -> str:
    if not items:
        return ""
    trail: list[str] = []
    n = len(items)
    for idx, (label_html, href) in enumerate(items):
        if idx > 0:
            trail.append('<span class="breadcrumb-sep" aria-hidden="true">/</span>')
        if href and idx < n - 1:
            trail.append(f'<a class="breadcrumb-link" href="{escape_html_attr(href)}">{label_html}</a>')
        else:
            cls = "breadcrumb-parent" if idx < n - 1 else "breadcrumb-current"
            trail.append(f'<span class="{cls}">{label_html}</span>')
    right_html = f'<div class="breadcrumb-right">{right_el}</div>' if right_el else ""
    return (
        '<nav class="breadcrumb-bar" aria-label="Breadcrumb">'
        f'<div class="breadcrumb-trail">{"".join(trail)}</div>'
        f"{right_html}"
        "</nav>"
    )


def crear_barra_utilidades(ctx: SiteContext) -> str:
    langs = ctx.pipe.dictionaries.idiomas_soportados
    textos = ctx.pipe.dictionaries.textos
    btns = []
    for lg in langs:
        lnm = textos.get(lg, {}).get("lang_name", lg)
        btns.append(
            f'<button type="button" class="lang-btn" data-lang="{lg}" '
            f'onclick="switchLanguage(\'{lg}\');">{escape_html_text(lnm)}</button>'
        )
    moon_svg = '<svg class="theme-icon icon-moon" xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M21 12.79A9 9 0 1 1 11.21 3 7 7 0 0 0 21 12.79z"></path></svg>'
    sun_svg = '<svg class="theme-icon icon-sun" xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><circle cx="12" cy="12" r="5"></circle><line x1="12" y1="1" x2="12" y2="3"></line><line x1="12" y1="21" x2="12" y2="23"></line><line x1="4.22" y1="4.22" x2="5.64" y2="5.64"></line><line x1="18.36" y1="18.36" x2="19.78" y2="19.78"></line><line x1="1" y1="12" x2="3" y2="12"></line><line x1="21" y1="12" x2="23" y2="12"></line><line x1="4.22" y1="19.78" x2="5.64" y2="18.36"></line><line x1="18.36" y1="5.64" x2="19.78" y2="4.22"></line></svg>'
    return (
        '<div class="top-utility-bar">'
        f'<div class="language-selector" role="group" aria-label="Language">{"".join(btns)}</div>'
        '<button type="button" id="theme-toggle-btn" class="theme-toggle-btn" onclick="toggleTheme();" aria-pressed="false">'
        f"{moon_svg}{sun_svg}"
        f'<span class="theme-label theme-label-dark">{t_html(ctx, "theme_toggle_dark")}</span>'
        f'<span class="theme-label theme-label-light">{t_html(ctx, "theme_toggle_light")}</span>'
        "</button></div>"
    )


def _es_categoria_mladinska_nav(cat_raw: str, comp_name: str, full_mk: str) -> bool:
    cat_nav = normalizar_categoria_competicion(cat_raw, comp_name)
    if cat_nav in _JUVENTUD_CATS:
        return True
    combo = " ".join(f"{cat_raw} {comp_name} {full_mk}".split()).lower()
    return bool(_RE_YOUTH_NAV_EXTRA.search(combo))


def crear_barra_navegacion(ctx: SiteContext, path_to_root: str = ".", current_page_id: str = "home") -> str:
    """Render and cache the top navigation bar (rendered once per `(root, page_id)`)."""
    cache_key = (path_to_root, current_page_id)
    cached = ctx.nav_cache.get(cache_key)
    if cached is not None:
        return cached

    temp_actual = ctx.clock.current_season()
    if re.match(r"^\d{2}/\d{2}$", temp_actual):
        temp_prev = f"{int(temp_actual[:2]) - 1:02d}/{int(temp_actual[3:5]) - 1:02d}"
        temporadas_nav = {temp_actual, temp_prev}
    else:
        temporadas_nav = {temp_actual}

    # Filter active competitions
    filtered: list[dict[str, Any]] = []
    for c in ctx.pipe.competiciones_unicas_df:
        ct = str(c.get("competicion_temporada") or "")
        cn = str(c.get("competicion_nombre") or "")
        if ct not in temporadas_nav:
            continue
        cn_low = cn.lower()
        if "\u043f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438" in cn_low:
            continue
        if re.search(r"\b\u0431\u0430\u0440\u0430\u0436\b", cn_low):
            continue
        if re.search(r"\u043a\u0443\u043f|kup", cn_low) and re.search(r"\u0435\u043b\u0438\u043c\u0438\u043d\u0430\u0446\u0438\u0458\u0430|eliminacija", cn_low):
            continue
        filtered.append(c)

    # Sort: is_current_season desc, season_num desc -> slice(1) per competicion_nombre (in C-locale group order)
    def _season_num(c: dict[str, Any]) -> int:
        ct = str(c.get("competicion_temporada") or "")
        try:
            return int(ct[:2])
        except ValueError:
            return -1

    filtered.sort(key=lambda c: (0 if c.get("competicion_temporada") == temp_actual else 1, -_season_num(c)))
    by_name: dict[str, dict[str, Any]] = {}
    for c in filtered:
        cn = str(c["competicion_nombre"])
        if cn not in by_name:
            by_name[cn] = c

    activas: list[dict[str, Any]] = []
    for cn in sorted(by_name.keys()):
        c = dict(by_name[cn])
        cat_raw = str_squish(str(c.get("categoria") or "")) or ""
        c["_cat"] = cat_raw
        c["_cat_norm"] = cat_raw.lower()
        c["_cat_nav"] = normalizar_categoria_competicion(cat_raw, cn)
        c["_is_youth"] = _es_categoria_mladinska_nav(cat_raw, cn, str(c.get("nombre_completo_mk") or ""))
        activas.append(c)

    def _comp_link(c_item: dict[str, Any]) -> str:
        href = pjoin(path_to_root, CARPETAS["competiciones"], f"{c_item['competicion_id']}.html")
        return f'<a href="{escape_html_attr(href)}">{comp_name_spans(ctx, c_item)}</a>'

    def _youth_spans(c_item: dict[str, Any], max_age_val: float) -> str:
        langs = ctx.pipe.dictionaries.idiomas_soportados
        textos = ctx.pipe.dictionaries.textos
        age_s = str(int(max_age_val)) if isinstance(max_age_val, float) and max_age_val.is_integer() else str(max_age_val)
        parts = []
        for lg in langs:
            nm = c_item.get(f"nombre_completo_{lg}") or c_item.get("competicion_nombre") or "???"
            if math.isfinite(float(max_age_val)):
                pref = textos.get(lg, {}).get("nav.sub_prefix", "U")
                nm = f"{nm} ({pref}{age_s})"
            parts.append(f'<span class="lang-{lg}">{escape_html_text(nm)}</span>')
        return "\n".join(parts)

    comps_senior = [
        c for c in activas
        if (re.search(r"\u0441\u0435\u043d\u0438\u043e\u0440|senior", c["_cat_norm"]) or (c["_cat_norm"] == "" and not c["_is_youth"]))
        and not c["_is_youth"]
    ]
    df_prva = [c for c in comps_senior if re.match(r"^(?:\u041f\u0440\u0432\u0430|Prva)", c["competicion_nombre"], re.IGNORECASE)]
    df_vtora = [c for c in comps_senior if re.match(r"^(?:\u0412\u0442\u043e\u0440\u0430|Vtora)", c["competicion_nombre"], re.IGNORECASE)]
    df_kup_nac = [c for c in comps_senior if re.match(r"^(?:\u041a\u0443\u043f|Kup) (?:\u043d\u0430|na) \u0420\u041c", c["competicion_nombre"], re.IGNORECASE)]
    df_treta = [c for c in comps_senior if re.match(r"^(?:\u0422\u0440\u0435\u0442\u0430|Treta)", c["competicion_nombre"], re.IGNORECASE)]
    df_copas_reg = [
        c for c in comps_senior
        if re.match(r"^(?:\u041a\u0443\u043f|Kup)", c["competicion_nombre"], re.IGNORECASE)
        and not re.match(r"^(?:\u041a\u0443\u043f|Kup) (?:\u043d\u0430|na) \u0420\u041c", c["competicion_nombre"], re.IGNORECASE)
    ]

    dropdown_items: list[str] = []
    for bucket in (df_prva, df_kup_nac, df_vtora):
        for c_item in bucket:
            dropdown_items.append(_comp_link(c_item))

    # Youth categories (descending max_age)
    mladinski: list[dict[str, Any]] = []
    for c in activas:
        if c["_is_youth"] or (
            not re.search(r"\u0441\u0435\u043d\u0438\u043e\u0440|senior", c["_cat_norm"])
            and c["_cat"] != ""
            and not re.match(r"^(?:\u0434\u0440\u0443\u0433\u0438|other)$", c["_cat_norm"])
        ):
            cm = dict(c)
            cat_eff = cm["_cat_nav"] if cm["_is_youth"] else cm["_cat"]
            cm["_cat_eff"] = cat_eff
            cm["_max_age_eff"] = _CAT_DEFAULT_MAX_AGE.get(cat_eff, cm.get("max_age"))
            mladinski.append(cm)

    if mladinski:
        cats_max: dict[str, float] = {}
        for cm in mladinski:
            ma = cm["_max_age_eff"]
            if ma is not None and math.isfinite(float(ma)):
                k = cm["_cat_eff"]
                if k not in cats_max or float(ma) > cats_max[k]:
                    cats_max[k] = float(ma)

        def _prio(cn: str) -> int:
            cl = cn.lower()
            if "\u0441\u0443\u043f\u0435\u0440" in cl:
                return 1
            if "\u043a\u0443\u043f" in cl or "kup" in cl:
                return 2
            if "\u043f\u0440\u0432\u0430" in cl:
                return 3
            if "\u0432\u0442\u043e\u0440\u0430" in cl:
                return 4
            if "\u0442\u0440\u0435\u0442\u0430" in cl:
                return 5
            return 6

        for cat_name, max_age_cat in sorted(cats_max.items(), key=lambda kv: (-kv[1], kv[0])):
            cat_comps = sorted(
                [cm for cm in mladinski if cm["_cat_eff"] == cat_name],
                key=lambda x: (_prio(x["competicion_nombre"]), x["competicion_nombre"]),
            )
            if len(cat_comps) == 1:
                c_item = cat_comps[0]
                href = pjoin(path_to_root, CARPETAS["competiciones"], f"{c_item['competicion_id']}.html")
                dropdown_items.append(f'<a href="{escape_html_attr(href)}">{_youth_spans(c_item, max_age_cat)}</a>')
            else:
                grp_lbl = category_label_spans(ctx, cat_name, max_age_cat)
                sub_links = "".join(_comp_link(ci) for ci in cat_comps)
                dropdown_items.append(
                    '<div class="dropdown-submenu">'
                    f'<a href="javascript:void(0)" class="sub-dropbtn">{grp_lbl} \u25B8</a>'
                    f'<div class="dropdown-submenu-content">{sub_links}</div></div>'
                )

    if df_treta:
        sub_links = "".join(_comp_link(ci) for ci in df_treta)
        dropdown_items.append(
            '<div class="dropdown-submenu">'
            f'<a href="javascript:void(0)" class="sub-dropbtn">{t_html(ctx, "nav.treta_liga")} \u25B8</a>'
            f'<div class="dropdown-submenu-content">{sub_links}</div></div>'
        )

    # Opstinski leagues (any remaining senior)
    used_ids = {c["competicion_id"] for b in (df_prva, df_vtora, df_kup_nac, df_treta, df_copas_reg) for c in b}
    opstinski = [
        c for c in comps_senior
        if c["competicion_id"] not in used_ids
        and normalizar_categoria_competicion(c["_cat"], c["competicion_nombre"]) not in _JUVENTUD_CATS
    ]
    if opstinski:
        sub_links = "".join(_comp_link(ci) for ci in opstinski)
        dropdown_items.append(
            '<div class="dropdown-submenu">'
            f'<a href="javascript:void(0)" class="sub-dropbtn">{t_html(ctx, "nav.opstinski")} \u25B8</a>'
            f'<div class="dropdown-submenu-content">{sub_links}</div></div>'
        )

    # National team (separated by dividers from domestic competitions and archive)
    has_nt = any(c.get("competicion_id") == "reprezentacija" for c in ctx.pipe.competiciones_unicas_df)
    if has_nt:
        nt_href = pjoin(path_to_root, CARPETAS["competiciones"], "reprezentacija.html")
        dropdown_items.append("<hr/>")
        dropdown_items.append(f'<a href="{escape_html_attr(nt_href)}">{t_html(ctx, "menu_national_team")}</a>')

    # Archive divider + link
    arch_href = pjoin(path_to_root, f"{ARCHIVOS['archive']}.html")
    dropdown_items.append("<hr/>")
    dropdown_items.append(f'<a href="{escape_html_attr(arch_href)}">{t_html(ctx, "menu_archive")}</a>')

    def _menu_li(item_id: str, label_html: str, href: str) -> str:
        cls = ' class="active"' if item_id == current_page_id else ' class=""'
        return f'<li><a{cls} href="{escape_html_attr(href)}">{label_html}</a></li>'

    comp_cls = "dropbtn active" if current_page_id in ("competitions", "national_team", "archive") else "dropbtn"
    dir_cls = "dropbtn active" if current_page_id in ("players", "teams") else "dropbtn"
    players_href = pjoin(path_to_root, f"{ARCHIVOS['players']}.html")
    teams_href = pjoin(path_to_root, f"{ARCHIVOS['teams']}.html")
    dir_items = (
        f'<a href="{escape_html_attr(players_href)}">{t_html(ctx, "menu_players")}</a>'
        f'<a href="{escape_html_attr(teams_href)}">{t_html(ctx, "menu_teams")}</a>'
    )

    nav_html = (
        '<nav class="navbar">'
        '<a href="javascript:void(0);" class="hamburger-icon" id="hamburger-icon">'
        '<span class="bar"></span><span class="bar"></span><span class="bar"></span></a>'
        '<ul class="nav-links">'
        '<li class="close-btn-li"><a href="javascript:void(0);" id="close-nav-btn">\u00d7</a></li>'
        f'{_menu_li("home", t_html(ctx, "menu_home"), pjoin(path_to_root, "index.html"))}'
        f'{_menu_li("schedule", t_html(ctx, "schedule_title"), pjoin(path_to_root, f"{ARCHIVOS["partidos"]}.html"))}'
        '<li class="dropdown">'
        f'<a href="javascript:void(0)" class="{comp_cls}">{t_html(ctx, "menu_competitions")} &#9662;</a>'
        f'<div class="dropdown-content">{"".join(dropdown_items)}</div></li>'
        '<li class="dropdown">'
        f'<a href="javascript:void(0)" class="{dir_cls}">{t_html(ctx, "menu_directory")} &#9662;</a>'
        f'<div class="dropdown-content">{dir_items}</div></li>'
        f'{_menu_li("records", t_html(ctx, "menu_records"), pjoin(path_to_root, f"{ARCHIVOS["records"]}.html"))}'
        f'{_menu_li("about", t_html(ctx, "menu_about"), pjoin(path_to_root, f"{ARCHIVOS["about"]}.html"))}'
        "</ul></nav>"
    )
    ctx.nav_cache[cache_key] = nav_html
    return nav_html


def crear_footer_html(ctx: SiteContext, path_to_assets: str = ".") -> str:
    cached = ctx.footer_cache.get(path_to_assets)
    if cached is not None:
        return cached
    clock_svg = '<svg class="site-footer-clock" xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><circle cx="12" cy="12" r="10"></circle><polyline points="12 6 12 12 16 14"></polyline></svg>'
    about_href = pjoin(path_to_assets, f"{ARCHIVOS['about']}.html")
    html = (
        '<footer class="site-footer">'
        '<div class="site-footer-meta">'
        '<div class="site-footer-updated">'
        f"{clock_svg}"
        f'<span class="site-footer-updated-label">{t_html(ctx, "footer_last_updated")}</span> '
        '<time id="site-last-updated" datetime=""></time>'
        "</div>"
        f'<div class="site-footer-source">{t_html(ctx, "footer_data_source")}</div>'
        "</div>"
        '<div class="site-footer-links">'
        f'<a href="{escape_html_attr(about_href)}">{t_html(ctx, "menu_about")}</a>'
        '<a href="https://www.instagram.com/zfudbalmk/" target="_blank" rel="noopener noreferrer">@zfudbalmk</a>'
        '<a href="https://github.com/MarcosMarinM/zfudbalmk" target="_blank" rel="noopener noreferrer">GitHub</a>'
        "</div></footer>"
    )
    ctx.footer_cache[path_to_assets] = html
    return html


def crear_pagina_html(
    ctx: SiteContext,
    contenido_principal: str,
    titulo_pagina: str,
    *,
    path_to_assets: str = ".",
    current_page_id: str = "",
    title_by_lang: dict[str, str] | None = None,
    body_extra_html: str = "",
    page_meta: PageMeta | None = None,
) -> str:
    """Render full HTML document using templates/base.html."""
    langs = ctx.pipe.dictionaries.idiomas_soportados
    textos = ctx.pipe.dictionaries.textos

    def _lang_json(key: str, fb: str) -> str:
        return json_dumps_safe({lg: textos.get(lg, {}).get(key) or fb for lg in langs})

    resolved_title = (
        title_by_lang["mk"] if (title_by_lang and title_by_lang.get("mk")) else titulo_pagina
    )
    meta_desc = page_meta.description if (page_meta and page_meta.description) else DEFAULT_DESCRIPTION
    canon_href = (
        canonical_url(page_meta.canonical_path)
        if (page_meta is not None and page_meta.canonical_path is not None)
        else None
    )
    meta_robots_val = page_meta.robots if page_meta else None
    is_noindex = bool(meta_robots_val and "noindex" in meta_robots_val.lower())
    hreflang_links: list[tuple[str, str]] = []
    if canon_href and not is_noindex:
        hreflang_links = [
            ("mk", escape_html_attr(canon_href)),
            ("sq", escape_html_attr(f"{canon_href}?lang=sq")),
            ("es", escape_html_attr(f"{canon_href}?lang=es")),
            ("en", escape_html_attr(f"{canon_href}?lang=en")),
            ("x-default", escape_html_attr(canon_href)),
        ]
    og_title_val = (page_meta.og_title if (page_meta and page_meta.og_title) else resolved_title)
    og_desc_val = (page_meta.og_description if (page_meta and page_meta.og_description) else meta_desc)
    og_type_val = page_meta.og_type if page_meta else "website"
    og_img_val = (page_meta.og_image_url if (page_meta and page_meta.og_image_url) else DEFAULT_OG_IMAGE_URL)
    og_img_alt_val = (page_meta.og_image_alt if (page_meta and page_meta.og_image_alt) else DEFAULT_OG_IMAGE_ALT)
    gsv_val = page_meta.google_site_verification if page_meta else None
    json_ld_str = (
        serialize_json_ld(page_meta.json_ld)
        if (page_meta and page_meta.json_ld)
        else None
    )

    env = get_jinja_env()
    tmpl = env.get_template("base.html")
    return tmpl.render(
        html_lang=langs[0],
        is_root_relative=(path_to_assets == "/"),
        resolved_title=escape_html_text(resolved_title),
        meta_description=escape_html_attr(meta_desc),
        google_site_verification=escape_html_attr(gsv_val) if gsv_val else None,
        meta_robots=escape_html_attr(meta_robots_val) if meta_robots_val else None,
        canonical_href=escape_html_attr(canon_href) if canon_href else None,
        hreflang_links=hreflang_links,
        favicon_href=escape_html_attr(pjoin(path_to_assets, "favicon.png")),
        apple_touch_icon_href=escape_html_attr(
            pjoin(path_to_assets, CARPETAS["assets"], "icons", "apple-touch-icon.png")
        ),
        manifest_href=escape_html_attr(pjoin(path_to_assets, "manifest.webmanifest")),
        og_site_name=escape_html_attr(SITE_NAME),
        og_type=escape_html_attr(og_type_val),
        og_title=escape_html_attr(og_title_val),
        og_description=escape_html_attr(og_desc_val),
        og_image_url=escape_html_attr(og_img_val),
        og_image_width=DEFAULT_OG_IMAGE_WIDTH,
        og_image_height=DEFAULT_OG_IMAGE_HEIGHT,
        og_image_alt=escape_html_attr(og_img_alt_val),
        json_ld_script=json_ld_str,
        anti_fouc_script=_ANTI_FOUC_SCRIPT,
        style_href=escape_html_attr(pjoin(path_to_assets, CARPETAS["assets"], "style.css")),
        page_title_attr=escape_html_attr(json_dumps_safe(title_by_lang)) if title_by_lang else None,
        search_results_attr=escape_html_attr(_lang_json("search_results_for", "Search results for")),
        no_search_results_attr=escape_html_attr(_lang_json("no_search_results", "No results")),
        search_prompt_attr=escape_html_attr(_lang_json("search_prompt", "Enter at least 2 characters")),
        search_close_attr=escape_html_attr(_lang_json("search_close_btn", "Close search")),
        utility_bar_html=crear_barra_utilidades(ctx),
        index_href=escape_html_attr(pjoin(path_to_assets, "index.html")),
        site_title=escape_html_text(t_text(ctx, "site_title", "mk")),
        navbar_html=crear_barra_navegacion(ctx, path_to_root=path_to_assets, current_page_id=current_page_id),
        search_placeholder=escape_html_attr(t_text(ctx, "search_placeholder", "mk")),
        search_button_html=t_html(ctx, "search_button"),
        main_content_html=contenido_principal,
        footer_html=crear_footer_html(ctx, path_to_assets=path_to_assets),
        script_href=escape_html_attr(pjoin(path_to_assets, CARPETAS["assets"], "script.js")),
        build_meta_href=escape_html_attr(pjoin(path_to_assets, CARPETAS["assets"], "build-meta.js")),
        body_extra_html=body_extra_html,
        sw_href="/sw.js",
    )


# ---------------------------------------------------------------------------
# Snapshot card color palettes
# ---------------------------------------------------------------------------
def tema_tarjeta_partido(competicion_nombre: str | None) -> dict[str, str]:
    nm = str(competicion_nombre or "").lower()
    if "\u043a\u0443\u043f" in nm:
        return {"outer": "#B9A500", "inner": "#E0CC25", "accent": "#C70000", "text": "#000000"}
    if "\u0432\u0442\u043e\u0440\u0430" in nm:
        return {"outer": "#BF3F34", "inner": "#BC554D", "accent": "#fbe84d", "text": "#ffffff"}
    if "\u043a\u0430\u0434\u0435\u0442\u0441\u043a\u0430" in nm or "\u043c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430" in nm:
        return {"outer": "#B8554C", "inner": "#CC7B74", "accent": "#fbe84d", "text": "#ffffff"}
    return {"outer": "#c2281b", "inner": "#be372c", "accent": "#fbe84d", "text": "#ffffff"}


def tema_tarjeta_goleadoras(competicion_nombre: str | None) -> dict[str, str]:
    nm = str(competicion_nombre or "").lower()
    if "\u0432\u0442\u043e\u0440\u0430" in nm:
        return {"outer": "#8231c1", "inner": "#8c3ebd", "tile": "#c27af1", "accent": "#fbe84d", "text": "#ffffff"}
    if re.search(r"\u043a\u0430\u0434\u0435\u0442\u0441\u043a\u0430|\u043c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430|\u043f\u0438\u043e\u043d\u0435\u0440|\u043f\u0435\u0442\u043b\u0438", nm):
        return {"outer": "#9155bf", "inner": "#9c64c7", "tile": "#9f7cb6", "accent": "#fbe84d", "text": "#ffffff"}
    return {"outer": "#791bc2", "inner": "#852cbe", "tile": "#b14af3", "accent": "#fbe84d", "text": "#ffffff"}


def tema_tarjeta_porteras(competicion_nombre: str | None) -> dict[str, str]:
    nm = str(competicion_nombre or "").lower()
    if "\u0432\u0442\u043e\u0440\u0430" in nm:
        return {"outer": "#ea772a", "inner": "#e17d47", "tile": "#df9268", "accent": "#fbe84d", "text": "#ffffff"}
    if re.search(r"\u043a\u0430\u0434\u0435\u0442\u0441\u043a\u0430|\u043c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430|\u043f\u0438\u043e\u043d\u0435\u0440|\u043f\u0435\u0442\u043b\u0438", nm):
        return {"outer": "#cb7d48", "inner": "#cd8c60", "tile": "#ca9b7d", "accent": "#fbe84d", "text": "#ffffff"}
    return {"outer": "#d95700", "inner": "#e06c2d", "tile": "#e17d47", "accent": "#fbe84d", "text": "#ffffff"}


def tema_tarjeta_clasificacion(competicion_nombre: str | None) -> dict[str, str]:
    nm = str(competicion_nombre or "").lower()
    if "\u0432\u0442\u043e\u0440\u0430" in nm:
        return {"outer": "#3138c1", "inner": "#444abc", "row": "#7d83fb", "green": "#58b742", "yellow": "#d2bc00", "red": "#fe647e", "accent": "#fbe84d", "text": "#ffffff"}
    if re.search(r"\u043a\u0430\u0434\u0435\u0442\u0441\u043a\u0430|\u043c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430|\u043f\u0438\u043e\u043d\u0435\u0440|\u043f\u0435\u0442\u043b\u0438", nm):
        return {"outer": "#4b50be", "inner": "#6569bb", "row": "#7b7eb9", "green": "#569856", "yellow": "#d2bc00", "red": "#d96c7e", "accent": "#fbe84d", "text": "#ffffff"}
    return {"outer": "#1b23c2", "inner": "#2c33be", "row": "#646bfe", "green": "#58b742", "yellow": "#ffcb10", "red": "#fe647e", "accent": "#fbe84d", "text": "#ffffff"}


def tema_tarjeta_proxima(competicion_nombre: str | None) -> dict[str, str]:
    nm = str(competicion_nombre or "").lower()
    if "\u0432\u0442\u043e\u0440\u0430" in nm:
        return {"outer": "#6cc681", "inner": "#529d48", "card": "#e3fed2", "accent": "#fbe84d", "text": "#000000"}
    if re.search(r"\u043a\u0430\u0434\u0435\u0442\u0441\u043a\u0430|\u043c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430|\u043f\u0438\u043e\u043d\u0435\u0440|\u043f\u0435\u0442\u043b\u0438", nm):
        return {"outer": "#8cb895", "inner": "#689265", "card": "#ebf5e6", "accent": "#fbe84d", "text": "#000000"}
    return {"outer": "#1bc242", "inner": "#339a25", "card": "#c2ff9d", "accent": "#fbe84d", "text": "#000000"}
