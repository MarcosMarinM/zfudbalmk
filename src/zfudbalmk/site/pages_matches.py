"""Generator for individual match profile pages (natprevari/<id>.html)."""

from __future__ import annotations

import math
import re
from collections import defaultdict
from typing import Any
from urllib.parse import quote

from ..dictionaries import (
    es_competicion_copa,
    obtener_clave_categoria_partido,
    resolver_club_canonico,
)
from ..stats.cup_bracket import crear_mapa_claves_ronda_copa
from ..text.minutes import (
    calcular_minuto_sort,
    formatear_minuto_partido,
    is_after_match_minute,
    is_before_match_minute,
    is_half_time_minute,
    is_penalty_shootout_minute,
)
from ..text.names import str_squish
from ..text.slug import generar_id_seguro
from .calendars import render_cal_subscribe_widget
from .context import ARCHIVOS, CARPETAS, SiteContext
from .escape import escape_html_attr, escape_html_text, json_dumps_safe
from .helpers import (
    build_page_titles_map,
    comp_name_spans,
    crear_migas_pan,
    crear_pagina_html,
    entity_name_spans,
    etiqueta_jornada_por_clave,
    fmt_int,
    get_club_logo_path,
    get_entity_name,
    get_logo_tag,
    get_national_team_iso,
    pjoin,
    player_name_spans_from_row,
    render_role_label,
    t_html,
    t_text,
    tema_tarjeta_partido,
)
from .seo import meta_match

_ROLE_ORDER = (
    "referee_main",
    "referee_asst1",
    "referee_asst2",
    "referee_asst4",
    "var_referee",
    "var_assistant",
    "var_operator",
    "match_delegate",
    "match_kontrolor",
)
_ROLE_IDX = {r: i for i, r in enumerate(_ROLE_ORDER)}

_RE_WS = re.compile(r"\s+")
_RE_LEADING_COLON_WS = re.compile(r"^[\s:]*")
_RE_DOT_NL = re.compile(r"\.\s*[\r\n]+\s*")
_RE_ANY_NL = re.compile(r"\s*[\r\n]+\s*")
_RE_DIGITS = re.compile(r"^[0-9]+$")
_RE_SUB_TEXT = re.compile(r"Entra (.*?) \((\d+)\) por (.*?) \((\d+)\)")

_SHARE_SVG_MATCH = (
    '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" '
    'stroke-width="2" stroke-linecap="round" stroke-linejoin="round">'
    '<circle cx="18" cy="5" r="3"></circle><circle cx="6" cy="12" r="3"></circle>'
    '<circle cx="18" cy="19" r="3"></circle>'
    '<line x1="8.59" y1="13.51" x2="15.42" y2="17.49"></line>'
    '<line x1="15.41" y1="6.51" x2="8.59" y2="10.49"></line></svg>'
)
_BALL_SVG_HTML = (
    '<svg class="zf-ico zf-ico-ball" viewBox="0 0 24 24" width="14" height="14" aria-hidden="true">'
    '<circle cx="12" cy="12" r="10" fill="none" stroke="currentColor" stroke-width="1.9"></circle>'
    '<polygon points="12,7.6 15.8,10.4 14.3,14.8 9.7,14.8 8.2,10.4" fill="currentColor"></polygon>'
    '<path d="M12 7.6V2.2M15.8 10.4l5.2-1.7M14.3 14.8l3.2 4.4M9.7 14.8l-3.2 4.4M8.2 10.4L3 8.7" '
    'stroke="currentColor" stroke-width="1.6" stroke-linecap="round"></path></svg>'
)
_BALL_SVG_OG_HTML = (
    '<svg class="zf-ico zf-ico-ball zf-ico-og" viewBox="0 0 24 24" width="14" height="14" aria-hidden="true">'
    '<circle cx="12" cy="12" r="10" fill="none" stroke="currentColor" stroke-width="1.9"></circle>'
    '<polygon points="12,7.6 15.8,10.4 14.3,14.8 9.7,14.8 8.2,10.4" fill="currentColor"></polygon>'
    '<path d="M12 7.6V2.2M15.8 10.4l5.2-1.7M14.3 14.8l3.2 4.4M9.7 14.8l-3.2 4.4M8.2 10.4L3 8.7" '
    'stroke="currentColor" stroke-width="1.6" stroke-linecap="round"></path></svg>'
)
_SUB_SVG_HTML = (
    '<svg class="zf-ico zf-ico-sub" viewBox="0 0 24 24" width="16" height="16" fill="none" '
    'stroke-width="2.3" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">'
    '<path class="zf-sub-in" d="M8 19V5M4 9l4-4 4 4"></path>'
    '<path class="zf-sub-out" d="M16 5v14M12 15l4 4 4-4"></path></svg>'
)
_H2H_SVG = (
    '<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" '
    'stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">'
    '<path d="M7 16l-4-4 4-4"/><path d="M17 8l4 4-4 4"/><line x1="3" y1="12" x2="21" y2="12"/></svg>'
)
_CAL_SVG = (
    '<svg class="mp-detail-ico" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" '
    'stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">'
    '<rect x="3" y="4" width="18" height="18" rx="2"/><line x1="16" y1="2" x2="16" y2="6"/>'
    '<line x1="8" y1="2" x2="8" y2="6"/><line x1="3" y1="10" x2="21" y2="10"/></svg>'
)
_PIN_SVG = (
    '<svg class="mp-detail-ico" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" '
    'stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">'
    '<path d="M21 10c0 7-9 13-9 13s-9-6-9-13a9 9 0 0 1 18 0z"/><circle cx="12" cy="10" r="3"/></svg>'
)


def _norm_team_name(x: Any) -> str | None:
    if x is None:
        return None
    s = _RE_WS.sub(" ", str(x).lower()).strip()
    return s if s else None


def _safe_val(value: Any, fallback: Any = None) -> str | None:
    if value is not None:
        s = str_squish(str(value))
        if s and s.lower() != "na":
            return s
    if fallback is not None:
        fb = str_squish(str(fallback))
        if fb and fb.lower() != "na":
            return fb
    return None


_BEFORE_MATCH_SPANS_HTML = (
    '<span class="lang-mk">\u041f\u0440\u0435\u0434 \u043d\u0430\u0442\u043f\u0440\u0435\u0432\u0430\u0440\u043e\u0442</span>'
    '<span class="lang-sq">Para ndeshjes</span>'
    '<span class="lang-es">Antes del partido</span>'
    '<span class="lang-en">Before the match</span>'
)

_HALF_TIME_SPANS_HTML = (
    '<span class="lang-mk">\u041d\u0430 \u043f\u043e\u043b\u0443\u0432\u0440\u0435\u043c\u0435</span>'
    '<span class="lang-sq">N\u00eb pushim</span>'
    '<span class="lang-es">En el descanso</span>'
    '<span class="lang-en">At half-time</span>'
)

_PENALTY_SHOOTOUT_SPANS_HTML = (
    '<span class="lang-mk">\u0417\u0430 \u0432\u0440\u0435\u043c\u0435 \u043d\u0430 \u043f\u0435\u043d\u0430\u043b\u0438</span>'
    '<span class="lang-sq">Gjat\u00eb penalltive</span>'
    '<span class="lang-es">En la tanda de penaltis</span>'
    '<span class="lang-en">During penalty shootout</span>'
)


def _fmt_minute_html(ctx: SiteContext, minuto: Any) -> str:
    if is_before_match_minute(minuto):
        return _BEFORE_MATCH_SPANS_HTML
    if is_half_time_minute(minuto):
        return _HALF_TIME_SPANS_HTML
    if is_penalty_shootout_minute(minuto):
        return _PENALTY_SHOOTOUT_SPANS_HTML
    if minuto is None or isinstance(minuto, bool) or is_after_match_minute(minuto):
        return t_html(ctx, "match_timeline_after_match")
    try:
        mf = float(minuto)
        if math.isnan(mf):
            return t_html(ctx, "match_timeline_after_match")
    except (TypeError, ValueError):
        return t_html(ctx, "match_timeline_after_match")
    return formatear_minuto_partido(mf)


def _fmt_timeline_minute_html(ctx: SiteContext, minuto: Any) -> str:
    if is_before_match_minute(minuto):
        return (
            '<span class="lang-mk" title="\u041f\u0440\u0435\u0434 \u043d\u0430\u0442\u043f\u0440\u0435\u0432\u0430\u0440\u043e\u0442">\u041f\u0420</span>'
            '<span class="lang-sq" title="Para ndeshjes">PR</span>'
            '<span class="lang-es" title="Antes del partido">AP</span>'
            '<span class="lang-en" title="Before the match">BM</span>'
        )
    if is_half_time_minute(minuto):
        return (
            '<span class="lang-mk" title="\u041d\u0430 \u043f\u043e\u043b\u0443\u0432\u0440\u0435\u043c\u0435">\u041f\u0412</span>'
            '<span class="lang-sq" title="N\u00eb pushim">PU</span>'
            '<span class="lang-es" title="En el descanso">DE</span>'
            '<span class="lang-en" title="At half-time">HT</span>'
        )
    if is_penalty_shootout_minute(minuto):
        return (
            '<span class="lang-mk" title="\u0417\u0430 \u0432\u0440\u0435\u043c\u0435 \u043d\u0430 \u043f\u0435\u043d\u0430\u043b\u0438">\u041f\u0415\u041d</span>'
            '<span class="lang-sq" title="Gjat\u00eb penalltive">PEN</span>'
            '<span class="lang-es" title="En la tanda de penaltis">PEN</span>'
            '<span class="lang-en" title="During penalty shootout">PSO</span>'
        )
    if is_after_match_minute(minuto):
        return (
            '<span class="lang-mk" title="\u041f\u043e \u043d\u0430\u0442\u043f\u0440\u0435\u0432\u0430\u0440\u043e\u0442">\u041f\u041d</span>'
            '<span class="lang-sq" title="Pas ndeshjes">PN</span>'
            '<span class="lang-es" title="Despu\u00e9s del partido">DP</span>'
            '<span class="lang-en" title="After the match">AM</span>'
        )
    return _fmt_minute_html(ctx, minuto)


def _crear_enlace_equipo_condicional(ctx: SiteContext, team_mk: str, team_spans_html: str) -> str:
    if get_national_team_iso(ctx, team_mk) is not None:
        return f"<span>{team_spans_html}</span>"
    href = pjoin("..", CARPETAS["timovi"], f"{ctx.club_slug(team_mk)}.html")
    return f'<a href="{escape_html_attr(href)}">{team_spans_html}</a>'


def _get_player_row_with_fallback(ctx: SiteContext, player_id: Any, fallback_name: Any = None) -> dict[str, Any]:
    pid = _safe_val(player_id)
    if pid and pid in ctx.player_by_id:
        return ctx.player_by_id[pid]
    fb = _safe_val(fallback_name, pid) or "???"
    row: dict[str, Any] = {"id": pid or fb}
    for lg in ctx.pipe.dictionaries.idiomas_soportados:
        row[f"PlayerName_{lg}"] = fb
    return row


def _canonical_team_name(ctx: SiteContext, team_name: Any) -> str | None:
    if team_name is None:
        return None
    tn = _norm_team_name(team_name)
    if tn is None:
        return None
    return ctx.entidad_by_tname_lower.get(tn, str(team_name))


def _match_team_side(
    ctx: SiteContext,
    team_val: Any,
    *,
    local_mk: str,
    visit_mk: str,
    loc_norm: str,
    vis_norm: str,
    loc_nosp: str,
    vis_nosp: str,
    raw_loc_norm: str | None,
    raw_vis_norm: str | None,
) -> bool | None:
    """Resolve whether *team_val* refers to the home (True), away (False), or unknown (None) team."""
    if team_val is None:
        return None
    tv = str(team_val).strip()
    if not tv:
        return None
    if tv == local_mk:
        return True
    if tv == visit_mk:
        return False
    tv_norm = _norm_team_name(tv)
    orig = ctx.entidad_by_tname_lower.get(tv_norm) if tv_norm else None
    canon = orig if orig is not None else tv
    canon_norm = _norm_team_name(canon)
    if canon == local_mk:
        return True
    if canon == visit_mk:
        return False
    if canon_norm and canon_norm == loc_norm:
        return True
    if canon_norm and canon_norm == vis_norm:
        return False
    if tv_norm and tv_norm == loc_norm:
        return True
    if tv_norm and tv_norm == vis_norm:
        return False
    if canon_norm and raw_loc_norm and canon_norm == raw_loc_norm:
        return True
    if canon_norm and raw_vis_norm and canon_norm == raw_vis_norm:
        return False
    if tv_norm and raw_loc_norm and tv_norm == raw_loc_norm:
        return True
    if tv_norm and raw_vis_norm and tv_norm == raw_vis_norm:
        return False
    if canon_norm and loc_norm and re.search(re.escape(loc_norm), canon_norm, re.IGNORECASE):
        return True
    if canon_norm and vis_norm and re.search(re.escape(vis_norm), canon_norm, re.IGNORECASE):
        return False
    if tv_norm and loc_norm and re.search(re.escape(loc_norm), tv_norm, re.IGNORECASE):
        return True
    if tv_norm and vis_norm and re.search(re.escape(vis_norm), tv_norm, re.IGNORECASE):
        return False
    if canon_norm and loc_nosp and loc_nosp in _RE_WS.sub("", canon_norm):
        return True
    if canon_norm and vis_nosp and vis_nosp in _RE_WS.sub("", canon_norm):
        return False
    if tv_norm and loc_nosp and loc_nosp in _RE_WS.sub("", tv_norm):
        return True
    if tv_norm and vis_nosp and vis_nosp in _RE_WS.sub("", tv_norm):
        return False
    return None


def _resolve_goal_is_local(
    ctx: SiteContext,
    g: dict[str, Any],
    *,
    local_mk: str,
    visit_mk: str,
    raw_loc_norm: str | None,
    raw_vis_norm: str | None,
    ap_team_by_pid: dict[str, str],
) -> bool | None:
    """Return True if *g* is credited to the home team, False for away, or None if unresolved.

    ``equipo_acreditado`` already denotes the beneficiary team (opposite of the scorer's team
    for own goals) and must NEVER be flipped. Only when falling back to the player's own team
    (lineup / ``equipo_jugadora`` / ``equipo``) do we invert for ``tipo == 'Autogol'``.
    """
    loc_norm = _norm_team_name(local_mk) or ""
    vis_norm = _norm_team_name(visit_mk) or ""
    loc_nosp = _RE_WS.sub("", loc_norm)
    vis_nosp = _RE_WS.sub("", vis_norm)
    kw = {
        "local_mk": local_mk,
        "visit_mk": visit_mk,
        "loc_norm": loc_norm,
        "vis_norm": vis_norm,
        "loc_nosp": loc_nosp,
        "vis_nosp": vis_nosp,
        "raw_loc_norm": raw_loc_norm,
        "raw_vis_norm": raw_vis_norm,
    }

    # 1. Credited team directly (never flip!)
    ac_local = _match_team_side(ctx, g.get("equipo_acreditado"), **kw)
    if ac_local is not None:
        return ac_local

    # 2. Fallback: player's own team (lineup -> equipo_jugadora -> equipo), flipped for Autogol
    pl_local: bool | None = None
    gid = str(g["id"]) if g.get("id") is not None else None
    if gid and gid in ap_team_by_pid:
        pl_local = _match_team_side(ctx, ap_team_by_pid[gid], **kw)
    if pl_local is None:
        pl_local = _match_team_side(ctx, g.get("equipo_jugadora"), **kw)
    if pl_local is None:
        pl_local = _match_team_side(ctx, g.get("equipo"), **kw)
    if pl_local is None:
        return None
    return (not pl_local) if g.get("tipo") == "Autogol" else pl_local


def _generar_cronologia(
    ctx: SiteContext,
    partido_info: dict[str, Any],
    resumen_partido: dict[str, Any] | None,
    alineacion_partido: list[dict[str, Any]],
    goles_raw: list[dict[str, Any]],
    tarjetas_raw: list[dict[str, Any]],
) -> list[dict[str, Any]]:
    """Build chronological event list for match timeline rendering."""
    local_mk = str(partido_info.get("local") or "")
    visit_mk = str(partido_info.get("visitante") or "")
    local_norm = _norm_team_name(local_mk)
    visit_norm = _norm_team_name(visit_mk)

    raw_pi = resumen_partido.get("partido_info") if resumen_partido else None
    raw_local = raw_pi.get("local") if raw_pi else None
    raw_visit = raw_pi.get("visitante") if raw_pi else None
    raw_local_norm = _norm_team_name(raw_local)
    raw_visit_norm = _norm_team_name(raw_visit)

    # Distinct (id, equipo) pairs from alineacion_partido (preserving many-to-many semantics)
    mapa_jug_eq: dict[str, list[str]] = defaultdict(list)
    ap_team_by_pid: dict[str, str] = {}
    for ap in alineacion_partido:
        apid = ap.get("id")
        eq = ap.get("equipo")
        if apid is not None and eq is not None:
            apid_s = str(apid)
            eq_s = str(eq)
            if eq_s not in mapa_jug_eq[apid_s]:
                mapa_jug_eq[apid_s].append(eq_s)
            if apid_s not in ap_team_by_pid:
                ap_team_by_pid[apid_s] = eq_s

    eventos: list[dict[str, Any]] = []

    # Step 1: Goals (credited to beneficiary team, so own goals appear on the scoring team's side)
    for gol in goles_raw:
        gid = str(gol["id"]) if gol.get("id") is not None else None
        is_loc_goal = _resolve_goal_is_local(
            ctx,
            gol,
            local_mk=local_mk,
            visit_mk=visit_mk,
            raw_loc_norm=raw_local_norm,
            raw_vis_norm=raw_visit_norm,
            ap_team_by_pid=ap_team_by_pid,
        )
        if is_loc_goal is True:
            ea_final: str | None = local_mk
        elif is_loc_goal is False:
            ea_final = visit_mk
        else:
            ea_final = _canonical_team_name(
                ctx, gol.get("equipo_acreditado") or gol.get("equipo_jugadora") or gol.get("equipo")
            )

        fb_name = _safe_val(gol.get("jugadora"), gid)
        pr = _get_player_row_with_fallback(ctx, gid, fb_name)
        eventos.append(
            {
                "minuto": gol.get("minuto"),
                "icono": _BALL_SVG_OG_HTML if gol.get("tipo") == "Autogol" else _BALL_SVG_HTML,
                "equipo_canonico_mk": ea_final,
                "tipo_evento": "autogol" if gol.get("tipo") == "Autogol" else "gol",
                "jugadora_id": gid,
                "jugadora_nombre": player_name_spans_from_row(ctx, pr),
                "jugadora_sub_id": None,
                "jugadora_sub_nombre": None,
            }
        )

    # Step 2: Cards (dedup yellow at same minute as double-yellow red)
    da_keys: set[tuple[str, str]] = set()
    for tj in tarjetas_raw:
        if tj.get("tipo") == "Roja" and str(tj.get("motivo") or "") == "Doble amarilla":
            da_keys.add((str(tj.get("id") or ""), fmt_int(tj.get("minuto"))))

    for card in tarjetas_raw:
        if (
            da_keys
            and card.get("tipo") == "Amarilla"
            and (str(card.get("id") or ""), fmt_int(card.get("minuto"))) in da_keys
        ):
            continue
        cid = str(card["id"]) if card.get("id") is not None else None
        eq_list = mapa_jug_eq.get(cid, [None]) if cid else [None]
        for eq_canon in eq_list:
            fb_name = _safe_val(card.get("jugadora"), cid)
            pr = _get_player_row_with_fallback(ctx, cid, fb_name)
            is_da = card.get("tipo") == "Roja" and str(card.get("motivo") or "") == "Doble amarilla"
            if is_da:
                c_cls = "card-yellow-red"
            elif card.get("tipo") == "Amarilla":
                c_cls = "card-yellow"
            else:
                c_cls = "card-red"
            eventos.append(
                {
                    "minuto": card.get("minuto"),
                    "icono": f'<span class="{c_cls}"></span>',
                    "equipo_canonico_mk": eq_canon,
                    "tipo_evento": "tarjeta_amarilla" if card.get("tipo") == "Amarilla" else "tarjeta_roja",
                    "jugadora_id": cid,
                    "jugadora_nombre": player_name_spans_from_row(ctx, pr),
                    "jugadora_sub_id": None,
                    "jugadora_sub_nombre": None,
                }
            )

    # Step 3: Substitutions
    def _proc_cambios(cambios_rows: list[dict[str, Any]] | None, team_mk: str) -> None:
        if not cambios_rows:
            return
        team_ap = [ap for ap in alineacion_partido if ap.get("equipo") == team_mk]
        if not team_ap:
            return
        by_dorsal: dict[int, str] = {}
        for ap in team_ap:
            d = ap.get("dorsal")
            if d is not None:
                try:
                    di = int(float(d))
                    if di not in by_dorsal and ap.get("id") is not None:
                        by_dorsal[di] = str(ap["id"])
                except (TypeError, ValueError):
                    pass
        for cb in cambios_rows:
            txt = str(cb.get("texto") or "")
            m = _RE_SUB_TEXT.search(txt)
            if not m:
                continue
            nom_entra, d_entra_s, nom_sale, d_sale_s = m.group(1), m.group(2), m.group(3), m.group(4)
            id_entra = by_dorsal.get(int(d_entra_s))
            id_sale = by_dorsal.get(int(d_sale_s))
            entra_spans = player_name_spans_from_row(ctx, _get_player_row_with_fallback(ctx, id_entra, nom_entra))
            sale_spans = player_name_spans_from_row(ctx, _get_player_row_with_fallback(ctx, id_sale, nom_sale))
            eventos.append(
                {
                    "minuto": cb.get("minuto"),
                    "icono": _SUB_SVG_HTML,
                    "equipo_canonico_mk": team_mk,
                    "tipo_evento": "cambio",
                    "jugadora_id": id_entra,
                    "jugadora_nombre": entra_spans,
                    "jugadora_sub_id": id_sale,
                    "jugadora_sub_nombre": sale_spans,
                }
            )

    if resumen_partido:
        _proc_cambios(resumen_partido.get("cambios_local"), local_mk)
        _proc_cambios(resumen_partido.get("cambios_visitante"), visit_mk)

    # Filter minuto not None, compute es_local, sort stably by calcular_minuto_sort
    dur_val = partido_info.get("duracion_partido")
    dur_partido = float(dur_val) if dur_val is not None else 90.0
    filtered: list[dict[str, Any]] = []
    for ev in eventos:
        m = ev["minuto"]
        if m is None or (isinstance(m, float) and math.isnan(m)):
            continue
        ecn = _norm_team_name(ev["equipo_canonico_mk"])
        if ecn is not None and local_norm is not None and ecn == local_norm:
            es_loc: bool | None = True
        elif ecn is not None and visit_norm is not None and ecn == visit_norm:
            es_loc = False
        else:
            es_loc = None
        ev["es_local"] = es_loc
        try:
            mf = float(m)
        except (TypeError, ValueError):
            mf = None
        ev["_sort"] = calcular_minuto_sort(mf, duracion_partido=dur_partido)
        filtered.append(ev)

    filtered.sort(key=lambda ev: ev["_sort"])
    return filtered


def list_matches_to_generate(ctx: SiteContext) -> list[dict[str, Any]]:
    """Return list of match rows eligible for individual detail or preview pages."""
    played: list[dict[str, Any]] = []
    scheduled_current: list[dict[str, Any]] = []
    for p in ctx.pipe.partidos_df:
        if p.get("id_partido") is None:
            continue
        if bool(p.get("es_programado")):
            if (
                str(p.get("competicion_temporada") or "") == ctx.temporada_actual
                and not bool(p.get("es_cancelado"))
                and not bool(p.get("es_partido_seleccion"))
            ):
                scheduled_current.append(p)
            continue
        if bool(p.get("es_cancelado")) and not bool(p.get("es_resultado_oficial")):
            continue
        played.append(p)
    return played + scheduled_current


def _parse_dmy_ord(val: Any) -> int:
    s = str(val or "").strip()
    if len(s) == 10 and s[2] == "." and s[5] == ".":
        try:
            return int(s[6:10]) * 10000 + int(s[3:5]) * 100 + int(s[0:2])
        except ValueError:
            return 0
    return 0


def _render_scheduled_match_preview(ctx: SiteContext, partido_info: dict[str, Any]) -> str:
    """Render a lightweight pre-match preview page for a scheduled current-season fixture."""
    id_p = str(partido_info["id_partido"])
    dicts = ctx.pipe.dictionaries
    continuity = dicts.club_continuity

    local_mk = str(partido_info.get("local") or "")
    visit_mk = str(partido_info.get("visitante") or "")
    local_canon = resolver_club_canonico(local_mk, continuity) or local_mk
    visit_canon = resolver_club_canonico(visit_mk, continuity) or visit_mk
    cname = str(partido_info.get("competicion_nombre") or "")
    ctemp = str(partido_info.get("competicion_temporada") or "")

    comp_info = ctx.comp_by_name_season.get((cname, ctemp))
    comp_id = str(comp_info["competicion_id"]) if comp_info is not None else ""
    comp_name_spans_val = comp_name_spans(ctx, comp_info) if comp_info is not None else escape_html_text(cname)
    comp_href = pjoin("..", CARPETAS["competiciones"], f"{comp_id}.html")

    is_cup_match = es_competicion_copa(cname)
    mapa_copa = crear_mapa_claves_ronda_copa(ctx.matches_by_comp_key.get((cname, ctemp), [])) if is_cup_match else {}
    jornada_val = partido_info.get("jornada")
    if is_cup_match:
        clave_jc = mapa_copa.get(str_squish(str(jornada_val or "")))
        jornada_texto = etiqueta_jornada_por_clave(ctx, clave_jc, jornada_val)
    else:
        jornada_texto = f'{t_html(ctx, "round_prefix")} {escape_html_text(str(jornada_val or ""))}'

    fecha_raw = str(partido_info.get("fecha") or "").strip()
    if fecha_raw.upper() == "NA":
        fecha_raw = ""
    hora_raw = str(partido_info.get("hora") or "").strip()
    if not hora_raw or hora_raw == "00:00" or hora_raw.upper() == "NA":
        hora_raw = ""

    est_mk = ctx.estadio_by_match_id.get(id_p)
    if est_mk is not None:
        est_slug = generar_id_seguro(est_mk, dicts.mapa_nombres_latinos) or ""
        if est_slug and est_slug in ctx.generated_stadium_slugs:
            est_el = f'<a href="{escape_html_attr(pjoin("..", CARPETAS["estadios"], f"{est_slug}.html"))}">{entity_name_spans(ctx, est_mk)}</a>'
        else:
            est_el = entity_name_spans(ctx, est_mk)
    else:
        est_el = ""

    def _sb_team(team_mk: str, base_cls: str, inner_html: str) -> str:
        href = pjoin("..", CARPETAS["timovi"], f"{ctx.club_slug(team_mk)}.html")
        return f'<a href="{escape_html_attr(href)}" class="{base_cls} mp-team-link">{inner_html}</a>'

    tbc_html = (
        '<span class="lang-mk">Терминот дополнително</span>'
        '<span class="lang-sq">Orari do të konfirmohet</span>'
        '<span class="lang-es">Fecha/hora por confirmar</span>'
        '<span class="lang-en">Date/time TBC</span>'
    )
    kickoff_line = (
        f"{escape_html_text(fecha_raw)}{(' · ' + escape_html_text(hora_raw)) if hora_raw else ''}"
        if fecha_raw
        else tbc_html
    )
    scoreboard_html = (
        '<header class="mp-scoreboard mp-scoreboard--preview">'
        + _sb_team(
            local_mk,
            "mp-team mp-team-home",
            f'<div class="mp-team-name">{entity_name_spans(ctx, local_mk)}</div>'
            f'<div class="mp-team-logo">{get_logo_tag(ctx, local_mk, css_class="")}</div>',
        )
        + '<div class="mp-score-container">'
        f'<div class="mp-score mp-score--vs">{escape_html_text(hora_raw) if hora_raw else "vs"}</div>'
        '<div class="mp-status">'
        '<span class="lang-mk">Најава</span>'
        '<span class="lang-sq">Parashikim</span>'
        '<span class="lang-es">Previa</span>'
        '<span class="lang-en">Preview</span>'
        "</div>"
        f'<div class="mp-preview-kickoff">{kickoff_line}</div>'
        "</div>"
        + _sb_team(
            visit_mk,
            "mp-team mp-team-away",
            f'<div class="mp-team-logo">{get_logo_tag(ctx, visit_mk, css_class="")}</div>'
            f'<div class="mp-team-name">{entity_name_spans(ctx, visit_mk)}</div>',
        )
        + "</header>"
    )

    # Action bar: H2H link + competition .ics subscribe button
    mp_cat_key = obtener_clave_categoria_partido(partido_info.get("categoria"), cname)
    h2h_href = (
        f"{pjoin('..', CARPETAS['timovi'], f'{ctx.club_slug(local_mk)}.html')}"
        f"?tab=h2h&cat={quote(mp_cat_key, safe='')}&rival={quote(ctx.club_slug(visit_mk), safe='')}"
    )
    h2h_btn = f'<a href="{escape_html_attr(h2h_href)}" class="mp-h2h-btn">{_H2H_SVG}<span>{t_html(ctx, "h2h_match_button")}</span></a>'
    cal_btn = (
        render_cal_subscribe_widget(f"assets/cal/{comp_id}.ics", path_to_root="..", compact=True)
        if comp_id
        else ""
    )

    # 1. Standings & Last-5 Form in this competition
    standings_rows = ctx.standings_by_comp_id.get(comp_id, [])
    st_by_team = {str(r.get("team") or ""): r for r in standings_rows}
    forma_rows = ctx.forma_by_comp_id.get(comp_id, [])
    forma_by_team: dict[str, list[dict[str, Any]]] = defaultdict(list)
    for fr in forma_rows:
        forma_by_team[str(fr.get("team") or "")].append(fr)

    def _render_team_form_card(team_mk: str) -> str:
        st = st_by_team.get(team_mk)
        rank_html = ""
        if st:
            gd_val = int(float(st.get("GD") or 0))
            gd_s = f"+{gd_val}" if gd_val > 0 else str(gd_val)
            rank_html = (
                f'<div class="mp-prev-rank">#{fmt_int(st.get("Pos"))} · '
                f'<strong>{fmt_int(st.get("Pts"))}</strong> {t_html(ctx, "mini_standings_pts")} · '
                f'{fmt_int(st.get("P"))} {t_html(ctx, "mini_standings_p")} ({gd_s})</div>'
            )
        f_list = sorted(forma_by_team.get(team_mk, []), key=lambda r: int(r.get("pos_in_form") or 0))[:5]
        if f_list:
            t_key_map = {"W": "form_w", "D": "form_d", "L": "form_l"}
            round_pref_mk = t_text(ctx, "round_prefix_short", "mk")
            dots: list[str] = []
            for fr in f_list:
                res_code = str(fr.get("result") or "").upper()
                res_low = res_code.lower() if res_code in ("W", "D", "L") else "d"
                lbl_key = t_key_map.get(res_code, "form_d")
                chip_cls = f"form-chip form-chip--{res_low}"
                f_mid = str(fr.get("id_partido") or "")
                loc_d = get_entity_name(ctx, fr.get("local_team"), "mk")
                vis_d = get_entity_name(ctx, fr.get("away_team"), "mk")
                sc_s = f"{fmt_int(fr.get('gl_calc'))}-{fmt_int(fr.get('gv_calc'))}{'*' if bool(fr.get('es_resultado_oficial')) else ''}"
                tip_parts = []
                if fr.get("fecha"):
                    tip_parts.append(str(fr["fecha"]))
                if fr.get("jornada"):
                    tip_parts.append(f"{round_pref_mk} {fr['jornada']}")
                if loc_d and vis_d:
                    tip_parts.append(f"{loc_d} {sc_s} {vis_d}")
                tip_esc = escape_html_attr(" \u00b7 ".join(tip_parts))
                if f_mid and f_mid in ctx.generated_match_ids:
                    dots.append(
                        f'<a class="{chip_cls}" href="{escape_html_attr(f_mid + ".html")}" title="{tip_esc}" aria-label="{tip_esc}">{t_html(ctx, lbl_key)}</a>'
                    )
                else:
                    dots.append(f'<span class="{chip_cls}" title="{tip_esc}">{t_html(ctx, lbl_key)}</span>')
            form_html = f'<div class="form-chips mp-prev-form-dots">{"".join(dots)}</div>'
        else:
            form_html = '<div class="mp-prev-form-dots muted">—</div>'

        return (
            '<div class="mp-prev-team-card">'
            f'<div class="mp-prev-team-head">{get_logo_tag(ctx, team_mk, css_class="mini-logo", size="sm", width=20, height=20)}'
            f'<strong>{entity_name_spans(ctx, team_mk)}</strong></div>'
            f"{rank_html}{form_html}</div>"
        )

    # 2. H2H in same category (canonical continuity aware)
    h2h_matches: list[dict[str, Any]] = []
    for m in ctx.pipe.partidos_df:
        if bool(m.get("es_programado")):
            continue
        if bool(m.get("es_cancelado")) and not bool(m.get("es_resultado_oficial")):
            continue
        if m.get("goles_local") is None or m.get("goles_visitante") is None:
            continue
        m_cat = obtener_clave_categoria_partido(m.get("categoria"), m.get("competicion_nombre"))
        if m_cat != mp_cat_key:
            continue
        ml = resolver_club_canonico(str(m.get("local") or ""), continuity) or str(m.get("local") or "")
        mv = resolver_club_canonico(str(m.get("visitante") or ""), continuity) or str(m.get("visitante") or "")
        if {ml, mv} == {local_canon, visit_canon} and ml != mv:
            h2h_matches.append(m)

    h2h_matches.sort(key=lambda m: (_parse_dmy_ord(m.get("fecha")), str(m.get("id_partido") or "")), reverse=True)
    w_loc = d_h2h = w_vis = 0
    for m in h2h_matches:
        ml = resolver_club_canonico(str(m.get("local") or ""), continuity) or str(m.get("local") or "")
        gl_f = float(m["goles_local"])
        gv_f = float(m["goles_visitante"])
        if gl_f == gv_f:
            d_h2h += 1
        elif (gl_f > gv_f and ml == local_canon) or (gv_f > gl_f and ml != local_canon):
            w_loc += 1
        else:
            w_vis += 1

    if h2h_matches:
        tot_h2h = len(h2h_matches)
        p_w = 100.0 * w_loc / tot_h2h
        p_d = 100.0 * d_h2h / tot_h2h
        p_l = 100.0 * w_vis / tot_h2h
        recent_rows: list[str] = []
        for m in h2h_matches[:5]:
            mid_h = str(m.get("id_partido") or "")
            sc_h = f"{fmt_int(m.get('goles_local'))}-{fmt_int(m.get('goles_visitante'))}"
            if m.get("penales_local") is not None:
                sc_h += f" ({fmt_int(m.get('penales_local'))}-{fmt_int(m.get('penales_visitante'))})"
            if bool(m.get("es_resultado_oficial")):
                sc_h += "*"
            row_inner = (
                f'<span class="mp-prev-h2h-date">{escape_html_text(str(m.get("fecha") or "-"))}</span>'
                f'<span class="mp-prev-h2h-teams">{entity_name_spans(ctx, m.get("local"))} <strong>{escape_html_text(sc_h)}</strong> {entity_name_spans(ctx, m.get("visitante"))}</span>'
            )
            if mid_h and mid_h in ctx.generated_match_ids:
                recent_rows.append(f'<a class="mp-prev-h2h-row" href="{escape_html_attr(mid_h + ".html")}">{row_inner}</a>')
            else:
                recent_rows.append(f'<div class="mp-prev-h2h-row">{row_inner}</div>')
        h2h_block_html = (
            '<div class="mp-info-box mp-prev-box">'
            f'<h3 class="mp-prev-box-title">{t_html(ctx, "team_tab_h2h")} ({tot_h2h})</h3>'
            '<div class="mp-prev-h2h-trio">'
            f'<div><span class="pcmp-trio-num pcmp-trio-num--w">{w_loc}</span><span class="pcmp-trio-lbl">{entity_name_spans(ctx, local_mk)}</span></div>'
            f'<div><span class="pcmp-trio-num pcmp-trio-num--d">{d_h2h}</span><span class="pcmp-trio-lbl">{t_html(ctx, "h2h_draws")}</span></div>'
            f'<div><span class="pcmp-trio-num pcmp-trio-num--l">{w_vis}</span><span class="pcmp-trio-lbl">{entity_name_spans(ctx, visit_mk)}</span></div>'
            "</div>"
            '<div class="h2h-tug-bar">'
            + (f'<div class="h2h-tug-seg--w" style="width:{p_w:.1f}%"></div>' if p_w > 0 else "")
            + (f'<div class="h2h-tug-seg--d" style="width:{p_d:.1f}%"></div>' if p_d > 0 else "")
            + (f'<div class="h2h-tug-seg--l" style="width:{p_l:.1f}%"></div>' if p_l > 0 else "")
            + "</div>"
            f'<div class="mp-prev-h2h-list">{"".join(recent_rows)}</div>'
            "</div>"
        )
    else:
        h2h_block_html = (
            '<div class="mp-info-box mp-prev-box">'
            f'<h3 class="mp-prev-box-title">{t_html(ctx, "team_tab_h2h")}</h3>'
            '<p class="muted">'
            '<span class="lang-mk">Прв меѓусебен натпревар во оваа категорија.</span>'
            '<span class="lang-sq">Përballja e parë direkte në këtë kategori.</span>'
            '<span class="lang-es">Primer enfrentamiento registrado en esta categoría.</span>'
            '<span class="lang-en">First recorded meeting in this category.</span>'
            "</p></div>"
        )

    # 3. Top 3 scorers per side in current competition
    scorers_comp = ctx.scorers_by_comp_id.get(comp_id, [])

    def _top_scorers_list_for(team_mk: str) -> list[dict[str, Any]]:
        team_canon = resolver_club_canonico(team_mk, continuity) or team_mk
        cands: list[dict[str, Any]] = []
        for s in scorers_comp:
            last_t = str(s.get("LastTeam_mk") or s.get("LastTeam") or "").strip()
            t_names_raw = str(s.get("TeamNames_mk") or s.get("TeamNames") or "")
            t_parts = [p.strip() for p in re.split(r"\s*[/;]\s*", t_names_raw) if p.strip()]
            all_t = {last_t, *t_parts} - {""}
            all_canon = {resolver_club_canonico(t, continuity) or t for t in all_t}
            if team_mk in all_t or team_canon in all_canon:
                cands.append(s)
        cands.sort(key=lambda s: (int(s.get("Pos") or 999999), -float(s.get("Goals") or 0)))
        return cands[:3]

    def _render_top_scorers(top3: list[dict[str, Any]]) -> str:
        if not top3:
            return '<p class="muted">—</p>'
        lis: list[str] = []
        for s in top3:
            spid = str(s.get("id") or "")
            pl_row = ctx.player_by_id.get(spid) or {"id": spid, "PlayerName_mk": s.get("PlayerName_mk") or spid}
            p_href = pjoin("..", CARPETAS["jugadoras"], f"{spid}.html")
            lis.append(
                f'<li class="mp-prev-scorer-row">'
                f'<a href="{escape_html_attr(p_href)}">{player_name_spans_from_row(ctx, pl_row)}</a>'
                f'<span class="mp-prev-scorer-goals">{_BALL_SVG_HTML} {fmt_int(s.get("Goals"))}</span></li>'
            )
        return f'<ul class="mp-prev-scorers-list">{"".join(lis)}</ul>'

    loc_top3 = _top_scorers_list_for(local_mk)
    vis_top3 = _top_scorers_list_for(visit_mk)
    scorers_box_html = ""
    if loc_top3 or vis_top3:
        scorers_box_html = (
            '<div class="mp-info-box mp-prev-box">'
            f'<h3 class="mp-prev-box-title">{t_html(ctx, "scorers_title")} ({escape_html_text(ctemp)})</h3>'
            '<div class="mp-prev-two-col">'
            f'<div><h4 class="mp-prev-subhead">{entity_name_spans(ctx, local_mk)}</h4>{_render_top_scorers(loc_top3)}</div>'
            f'<div><h4 class="mp-prev-subhead">{entity_name_spans(ctx, visit_mk)}</h4>{_render_top_scorers(vis_top3)}</div>'
            "</div></div>"
        )

    stad_row_html = (
        f'<div class="mp-prev-meta-strip"><span class="mp-detail-with-icon">{_PIN_SVG}{est_el}</span></div>'
        if est_el
        else ""
    )

    # Preview PNG snapshot payload (9:16 editorial card)
    j_str_p = str(jornada_val) if jornada_val is not None else ""
    langs_p = dicts.idiomas_soportados
    textos_p = dicts.textos
    if not is_cup_match and _RE_DIGITS.match(j_str_p):
        round_lbl_prev = "\n".join(
            f'<span class="lang-{lg}">{escape_html_text(f"{j_str_p}. {(textos_p.get(lg, {}).get("round_prefix") or "").lower()}" if lg == "mk" else f"{(textos_p.get(lg, {}).get("round_prefix") or "").lower()} {j_str_p}")}</span>'
            for lg in langs_p
        )
    else:
        round_lbl_prev = jornada_texto

    def _team_preview_snap(team_mk: str, top_scorers: list[dict[str, Any]]) -> dict[str, Any]:
        st = st_by_team.get(team_mk)
        f_list = sorted(forma_by_team.get(team_mk, []), key=lambda r: int(r.get("pos_in_form") or 0))[:5]
        form_codes = [str(fr.get("result") or "").upper() for fr in f_list if str(fr.get("result") or "").upper() in ("W", "D", "L")]
        top_sc = None
        if top_scorers:
            s0 = top_scorers[0]
            spid0 = str(s0.get("id") or "")
            pl0 = ctx.player_by_id.get(spid0) or {"id": spid0, "PlayerName_mk": s0.get("PlayerName_mk") or spid0}
            top_sc = {
                "name": player_name_spans_from_row(ctx, pl0),
                "goals": round(float(s0.get("Goals") or 0)),
            }
        return {
            "name": entity_name_spans(ctx, team_mk),
            "slug": ctx.club_slug(team_mk),
            "logo": get_club_logo_path(ctx, team_mk, size="lg"),
            "pos": round(float(st["Pos"])) if (st and st.get("Pos") is not None) else None,
            "pts": round(float(st["Pts"])) if (st and st.get("Pts") is not None) else None,
            "played": round(float(st["P"])) if (st and st.get("P") is not None) else None,
            "gd": round(float(st["GD"])) if (st and st.get("GD") is not None) else None,
            "form": form_codes,
            "top_scorer": top_sc,
        }

    preview_snap_payload = {
        "comp_name": comp_name_spans_val,
        "comp_name_base": comp_name_spans(ctx, comp_info, season_override="") if comp_info is not None else comp_name_spans_val,
        "round_label": round_lbl_prev,
        "date": partido_info.get("fecha"),
        "time": partido_info.get("hora"),
        "stadium": entity_name_spans(ctx, est_mk) if est_mk else "",
        "home": _team_preview_snap(local_mk, loc_top3),
        "away": _team_preview_snap(visit_mk, vis_top3),
        "h2h": {
            "total": len(h2h_matches),
            "home_wins": w_loc,
            "draws": d_h2h,
            "away_wins": w_vis,
        },
        "translations": {
            "title": {lg: textos_p.get(lg, {}).get("story_preview_title") or "MATCH PREVIEW" for lg in langs_p},
            "share_label": t_html(ctx, "share_preview_btn"),
            "form": {lg: textos_p.get(lg, {}).get("preview_form_label") or "Last 5" for lg in langs_p},
            "form_w": {lg: textos_p.get(lg, {}).get("form_w") or "W" for lg in langs_p},
            "form_d": {lg: textos_p.get(lg, {}).get("form_d") or "D" for lg in langs_p},
            "form_l": {lg: textos_p.get(lg, {}).get("form_l") or "L" for lg in langs_p},
            "pts": {lg: textos_p.get(lg, {}).get("mini_standings_pts") or "pts" for lg in langs_p},
            "h2h_title": {lg: textos_p.get(lg, {}).get("team_tab_h2h") or "Head to Head" for lg in langs_p},
            "h2h_draws": {lg: textos_p.get(lg, {}).get("h2h_draws") or "Draws" for lg in langs_p},
            "h2h_first": {lg: textos_p.get(lg, {}).get("preview_h2h_first") or "First recorded meeting" for lg in langs_p},
            "scorers": {lg: textos_p.get(lg, {}).get("scorers_title") or "Top scorers" for lg in langs_p},
            "goals_short": {"mk": "г.", "sq": "g.", "es": "g.", "en": "g."},
        },
    }
    preview_share_btn = (
        f'<button id="mp-preview-share-btn" type="button" class="mp-share-btn">'
        f'{_SHARE_SVG_MATCH}<span>{t_html(ctx, "share_preview_btn")}</span></button>'
    )

    migas = crear_migas_pan(
        [
            (t_html(ctx, "menu_competitions"), f"../{ARCHIVOS['archive']}.html"),
            (comp_name_spans_val, comp_href),
            (f"{entity_name_spans(ctx, local_mk)} - {entity_name_spans(ctx, visit_mk)}", None),
        ]
    )
    contenido = (
        f'<script type="application/json" id="match-preview-snapshot-data">{json_dumps_safe(preview_snap_payload)}</script>'
        f"{migas}"
        '<div class="mp-container">'
        '<section class="mp-competition-header">'
        f'<h2><a href="{escape_html_attr(comp_href)}">{comp_name_spans_val}</a></h2>'
        f"<p>{jornada_texto}</p>"
        "</section>"
        f"{scoreboard_html}"
        f"{stad_row_html}"
        f'<section class="mp-share-section mp-share-section--preview">{preview_share_btn}{h2h_btn}{cal_btn}</section>'
        '<section class="mp-prev-grid">'
        '<div class="mp-info-box mp-prev-box">'
        f'<h3 class="mp-prev-box-title">{t_html(ctx, "standings_title")} &amp; {t_html(ctx, "standings_form")}</h3>'
        f'<div class="mp-prev-two-col">{_render_team_form_card(local_mk)}{_render_team_form_card(visit_mk)}</div>'
        "</div>"
        f"{h2h_block_html}"
        f"{scorers_box_html}"
        "</section></div>"
    )

    title_map = build_page_titles_map(
        ctx,
        f"{get_entity_name(ctx, local_mk, 'mk')} vs {get_entity_name(ctx, visit_mk, 'mk')}",
        f"{get_entity_name(ctx, local_mk, 'sq')} vs {get_entity_name(ctx, visit_mk, 'sq')}",
        f"{get_entity_name(ctx, local_mk, 'es')} vs {get_entity_name(ctx, visit_mk, 'es')}",
        f"{get_entity_name(ctx, local_mk, 'en')} vs {get_entity_name(ctx, visit_mk, 'en')}",
    )
    return crear_pagina_html(
        ctx,
        contenido,
        t_text(ctx, "site_title", "mk"),
        path_to_assets="..",
        title_by_lang=title_map,
        page_meta=meta_match(ctx, partido_info, estadio_mk=est_mk),
    )


def render_match_page(ctx: SiteContext, partido_info: dict[str, Any]) -> str:
    """Render docs/natprevari/<id_partido>.html."""
    if bool(partido_info.get("es_programado")):
        return _render_scheduled_match_preview(ctx, partido_info)
    id_p = str(partido_info["id_partido"])
    resumen_partido = ctx.raw_match_by_id.get(id_p)
    dicts = ctx.pipe.dictionaries
    langs = dicts.idiomas_soportados
    textos = dicts.textos
    mapa_lat = dicts.mapa_nombres_latinos

    local_mk = str(partido_info.get("local") or "")
    visit_mk = str(partido_info.get("visitante") or "")
    cname = str(partido_info.get("competicion_nombre") or "")
    ctemp = str(partido_info.get("competicion_temporada") or "")
    is_nt_match = bool(partido_info.get("es_partido_seleccion"))

    alineacion_raw = ctx.apariciones_by_match_id.get(id_p, [])
    goles_raw = ctx.goles_by_match_id.get(id_p, [])
    tarjetas_raw = ctx.tarjetas_by_match_id.get(id_p, [])
    penales_raw = ctx.penales_by_match_id.get(id_p, [])
    arbitros_raw = ctx.arbitros_by_match_id.get(id_p, [])
    staff_raw = ctx.staff_by_match_id.get(id_p, [])

    cronologia = _generar_cronologia(
        ctx, partido_info, resumen_partido, alineacion_raw, goles_raw, tarjetas_raw
    )

    # Stadium info
    est_mk = ctx.estadio_by_match_id.get(id_p)
    estadio_name_spans = entity_name_spans(ctx, est_mk) if est_mk is not None else t_html(ctx, "match_unknown")

    # Competition & round label
    comp_info = ctx.comp_by_name_season.get((cname, ctemp))
    comp_id = str(comp_info["competicion_id"]) if comp_info is not None else ""
    comp_name_spans_val = comp_name_spans(ctx, comp_info) if comp_info is not None else escape_html_text(cname)
    comp_name_base_val = comp_name_spans(ctx, comp_info, season_override="") if comp_info is not None else escape_html_text(cname)

    is_cup_match = es_competicion_copa(cname)
    mapa_copa = crear_mapa_claves_ronda_copa(ctx.matches_by_comp_key.get((cname, ctemp), [])) if is_cup_match else {}
    jornada_val = partido_info.get("jornada")
    if is_nt_match:
        jornada_texto = escape_html_text(str(partido_info.get("categoria") or ""))
    elif is_cup_match:
        clave_jc = mapa_copa.get(str_squish(str(jornada_val or "")))
        jornada_texto = etiqueta_jornada_por_clave(ctx, clave_jc, jornada_val)
    else:
        jornada_texto = f'{t_html(ctx, "round_prefix")}\n \n{escape_html_text(str(jornada_val or ""))}'

    # Referee note (multilingual with automatic fallback to original MK)
    nota_raw = resumen_partido.get("nota_arbitro") if resumen_partido else None
    nota_arbitro: str | None = None
    if nota_raw is not None:
        ns = _RE_LEADING_COLON_WS.sub("", str(nota_raw))
        ns = _RE_DOT_NL.sub(". ", ns)
        ns = _RE_ANY_NL.sub(". ", ns)
        nota_arbitro = ns.strip() or None
    nota_arbitro_langs: dict[str, str] = {}
    if id_p in dicts.referee_notes:
        ov = dicts.referee_notes[id_p]
        if ov is not None and str(ov).strip():
            nota_arbitro = str_squish(_RE_ANY_NL.sub(" ", str(ov)))
            i18n_row = dicts.referee_notes_i18n.get(id_p) or {}
            for lg in langs:
                tr_val = i18n_row.get(lg)
                tr_clean = str_squish(_RE_ANY_NL.sub(" ", str(tr_val))) if tr_val else ""
                nota_arbitro_langs[lg] = tr_clean or nota_arbitro
    if nota_arbitro and not nota_arbitro_langs:
        nota_arbitro_langs = {lg: nota_arbitro for lg in langs}

    # Attach player rows to alineacion, goles, tarjetas, penales
    def _with_player(row: dict[str, Any]) -> dict[str, Any]:
        pid = row.get("id")
        pl = ctx.player_by_id.get(str(pid)) if pid is not None else None
        out = dict(row)
        out["_player_row"] = pl
        return out

    alineacion_partido = [_with_player(r) for r in alineacion_raw]
    tarjetas_partido = [_with_player(r) for r in tarjetas_raw]
    penales_partido = [_with_player(r) for r in penales_raw]

    # Classify goals into home vs away (credited to beneficiary team; never double-flip equipo_acreditado)
    raw_pi = resumen_partido.get("partido_info") if resumen_partido else None
    raw_loc_norm = _norm_team_name(raw_pi.get("local") if raw_pi else None)
    raw_vis_norm = _norm_team_name(raw_pi.get("visitante") if raw_pi else None)

    ap_team_by_pid: dict[str, str] = {}
    for ap in alineacion_partido:
        if ap.get("id") is not None and ap.get("equipo") is not None:
            apid = str(ap["id"])
            if apid not in ap_team_by_pid:
                ap_team_by_pid[apid] = str(ap["equipo"])

    goles_partido = [_with_player(r) for r in goles_raw]
    goles_local_list: list[dict[str, Any]] = []
    goles_visit_list: list[dict[str, Any]] = []
    goles_na_list: list[dict[str, Any]] = []

    for g in goles_partido:
        is_loc_goal = _resolve_goal_is_local(
            ctx,
            g,
            local_mk=local_mk,
            visit_mk=visit_mk,
            raw_loc_norm=raw_loc_norm,
            raw_vis_norm=raw_vis_norm,
            ap_team_by_pid=ap_team_by_pid,
        )
        if is_loc_goal is None:
            goles_na_list.append(g)
        elif is_loc_goal:
            goles_local_list.append(g)
        else:
            goles_visit_list.append(g)

    def _min_sort_raw(g: dict[str, Any]) -> tuple[int, float]:
        m = g.get("minuto")
        if m is None:
            return (1, 0.0)
        try:
            mf = float(m)
            return (1, 0.0) if math.isnan(mf) else (0, mf)
        except (TypeError, ValueError):
            return (1, 0.0)

    goles_local_list.sort(key=_min_sort_raw)
    goles_visit_list.sort(key=_min_sort_raw)
    if goles_na_list:
        goles_local_list.extend(goles_na_list)

    # Helper: render lineup for one team
    def _render_lineup_team(team_mk: str) -> str:
        df_eq = [ap for ap in alineacion_partido if ap.get("equipo") == team_mk]
        if not df_eq:
            return f'<p>{t_html(ctx, "match_no_data")}</p>'
        starters = [r for r in df_eq if r.get("tipo") == "Titular"]
        subs = [r for r in df_eq if r.get("tipo") == "Suplente"]
        subs.sort(
            key=lambda r: (
                (1, 0.0) if r.get("dorsal") is None else (0, float(r["dorsal"]))
            )
        )
        should_click = not is_nt_match or team_mk == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430"

        def _render_list(rows: list[dict[str, Any]]) -> str:
            if not rows:
                return f'<p class="mp-empty-note">{t_html(ctx, "match_no_players")}</p>'
            lis: list[str] = []
            for row_j in rows:
                pid = str(row_j.get("id") or "")
                dorsal = row_j.get("dorsal")
                tipo = row_j.get("tipo")
                min_entra = row_j.get("min_entra")
                min_sale = row_j.get("min_sale")

                ev_parts: list[str] = []
                for gol in goles_partido:
                    if str(gol.get("id") or "") == pid and gol.get("tipo") in {"Normal", "Autogol"}:
                        m_html = _fmt_minute_html(ctx, gol.get("minuto"))
                        if gol.get("tipo") == "Autogol":
                            ev_parts.append(
                                f'<span class="player-event own-goal">{_BALL_SVG_HTML} {m_html} {t_html(ctx, "own_goal_label")}</span>'
                            )
                        else:
                            ev_parts.append(f'<span class="player-event goal">{_BALL_SVG_HTML} {m_html}</span>')

                tj_pl = [tj for tj in tarjetas_partido if str(tj.get("id") or "") == pid]
                if tj_pl:
                    da_mins = {
                        fmt_int(tj.get("minuto"))
                        for tj in tj_pl
                        if tj.get("tipo") == "Roja" and str(tj.get("motivo") or "") == "Doble amarilla"
                    }
                    for tj in tj_pl:
                        if da_mins and tj.get("tipo") == "Amarilla" and fmt_int(tj.get("minuto")) in da_mins:
                            continue
                        is_da = tj.get("tipo") == "Roja" and str(tj.get("motivo") or "") == "Doble amarilla"
                        c_cls = "card-yellow-red" if is_da else ("card-yellow" if tj.get("tipo") == "Amarilla" else "card-red")
                        m_html = _fmt_minute_html(ctx, tj.get("minuto"))
                        ev_parts.append(
                            f'<span class="player-event"><span class="{c_cls}"></span>\ufe0e {m_html}</span>'
                        )

                if min_entra is not None and tipo == "Suplente":
                    ev_parts.append(f'<span class="player-event sub-in">\u2191{_fmt_minute_html(ctx, min_entra)}</span>')
                if min_sale is not None and float(min_sale) > 0 and bool(row_j.get("fue_sustituido")):
                    ev_parts.append(f'<span class="player-event sub-out">\u2193{_fmt_minute_html(ctx, min_sale)}</span>')

                badge_gk = f'<span class="mp-role-badge mp-role-gk">{t_html(ctx, "badge_gk")}</span>' if bool(row_j.get("es_portera")) else ""
                badge_cap = f'<span class="mp-role-badge mp-role-cap">{t_html(ctx, "badge_cap")}</span>' if bool(row_j.get("es_capitana")) else ""
                p_spans = player_name_spans_from_row(ctx, row_j["_player_row"] or {"id": pid})
                if should_click:
                    href_p = pjoin("..", CARPETAS["jugadoras"], f"{pid}.html")
                    p_el = f'<a href="{escape_html_attr(href_p)}" class="mp-lu-name">{p_spans}</a>'
                else:
                    p_el = f'<span class="mp-lu-name">{p_spans}</span>'
                d_txt = fmt_int(dorsal) if (dorsal is not None and str(dorsal).strip()) else "-"
                lis.append(
                    '<li class="mp-lineup-row">'
                    f'<span class="mp-lu-num">{escape_html_text(d_txt)}</span>'
                    f'<span class="mp-lu-player">{p_el}{badge_gk}{badge_cap}</span>'
                    f'<span class="mp-lu-events">{"".join(ev_parts)}</span>'
                    "</li>"
                )
            return f'<ul class="mp-lineup-list">{"".join(lis)}</ul>'

        return (
            f'<div class="mp-lineup-sub-header">{t_html(ctx, "match_starting_lineup")}</div>'
            f"{_render_list(starters)}"
            f'<div class="mp-lineup-sub-header">{t_html(ctx, "match_substitutes")}</div>'
            f"{_render_list(subs)}"
        )

    # Helper: render goals summary box
    def _render_goals_summary(goles_side: list[dict[str, Any]], align: str) -> str:
        if not goles_side:
            return ""
        # Group by (id, tipo) preserving first-goal order
        groups: dict[tuple[str | None, str], list[dict[str, Any]]] = defaultdict(list)
        for g in goles_side:
            gid = str(g["id"]) if g.get("id") is not None else None
            groups[(gid, str(g.get("tipo") or ""))].append(g)

        grouped_rows: list[tuple[float, str | None, str, dict[str, Any] | None, str]] = []
        for (gid, tipo), rows in groups.items():
            sorts = []
            mins_fmt = []
            for r in rows:
                m = r.get("minuto")
                try:
                    mf = float(m) if m is not None else None
                except (TypeError, ValueError):
                    mf = None
                sorts.append(calcular_minuto_sort(mf))
                mins_fmt.append(_fmt_minute_html(ctx, m))
            primer_gol = min(sorts) if sorts else 999.0
            mins_str = "(" + ", ".join(mins_fmt) + ")"
            grouped_rows.append((primer_gol, gid, tipo, rows[0]["_player_row"] or {"id": gid}, mins_str))

        grouped_rows.sort(key=lambda t: (t[0], t[1] or "", t[2]))
        should_link = not is_nt_match or local_mk == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430" or visit_mk == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430"

        out_parts: list[str] = []
        for _, gid, tipo, p_row, mins_str in grouped_rows:
            og_el = f'<span class="mp-og-label">{t_html(ctx, "own_goal_label")}</span>' if tipo == "Autogol" else ""
            p_spans = player_name_spans_from_row(ctx, p_row)
            if should_link and gid is not None:
                href_p = pjoin("..", CARPETAS["jugadoras"], f"{gid}.html")
                p_el = f'<a href="{escape_html_attr(href_p)}"><span class="mp-goal-player">{p_spans}</span></a>'
            else:
                p_el = f'<span class="mp-goal-player">{p_spans}</span>'
            min_el = f'<span class="mp-goal-minute">{mins_str}</span>'
            if align == "home":
                out_parts.append(f'<div class="mp-goal-row">{p_el}{og_el}{min_el}</div>')
            else:
                out_parts.append(f'<div class="mp-goal-row">{min_el}{p_el}{og_el}</div>')
        return "".join(out_parts)

    # Helper: render visual timeline
    def _render_timeline() -> str:
        if not cronologia:
            return f'<p class="mp-timeline-no-events">{t_html(ctx, "match_timeline_no_events")}</p>'
        should_link = not is_nt_match or local_mk == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430" or visit_mk == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430"
        ev_htmls: list[str] = []
        shown_before_match_divider = False
        shown_half_time_divider = False
        shown_pen_shootout_divider = False
        shown_after_match_divider = False
        for e in cronologia:
            is_bm = is_before_match_minute(e["minuto"])
            is_ht = is_half_time_minute(e["minuto"])
            is_dps = is_penalty_shootout_minute(e["minuto"])
            is_am = is_after_match_minute(e["minuto"])
            if is_bm and not shown_before_match_divider:
                shown_before_match_divider = True
                ev_htmls.append(
                    '<div class="mp-timeline-divider">'
                    f"<span>{_BEFORE_MATCH_SPANS_HTML}</span>"
                    "</div>"
                )
            if is_ht and not shown_half_time_divider:
                shown_half_time_divider = True
                ev_htmls.append(
                    '<div class="mp-timeline-divider">'
                    f"<span>{_HALF_TIME_SPANS_HTML}</span>"
                    "</div>"
                )
            if is_dps and not shown_pen_shootout_divider:
                shown_pen_shootout_divider = True
                ev_htmls.append(
                    '<div class="mp-timeline-divider">'
                    f"<span>{_PENALTY_SHOOTOUT_SPANS_HTML}</span>"
                    "</div>"
                )
            if is_am and not shown_after_match_divider:
                shown_after_match_divider = True
                ev_htmls.append(
                    '<div class="mp-timeline-divider">'
                    f'<span>{t_html(ctx, "match_timeline_after_match")}</span>'
                    "</div>"
                )
            min_fmt = _fmt_timeline_minute_html(ctx, e["minuto"])
            min_cls = "mp-minute is-after-match" if (is_bm or is_ht or is_dps or is_am) else "mp-minute"
            p_name = e["jugadora_nombre"] or ""
            jid = e["jugadora_id"]
            if should_link and jid:
                p_el = f'<a href="{escape_html_attr(pjoin("..", CARPETAS["jugadoras"], f"{jid}.html"))}" class="player-name">{p_name}</a>'
            else:
                p_el = f'<span class="player-name">{p_name}</span>'

            sub_name = e["jugadora_sub_nombre"]
            sub_el = ""
            if sub_name is not None:
                sid = e["jugadora_sub_id"]
                if should_link and sid:
                    sub_el = f'<a href="{escape_html_attr(pjoin("..", CARPETAS["jugadoras"], f"{sid}.html"))}" class="sub-name">{sub_name}</a>'
                else:
                    sub_el = f'<span class="sub-name">{sub_name}</span>'

            icon_el = f'<div class="event-icon">{e["icono"]}</div>'
            if e["tipo_evento"] == "cambio":
                block = f'{icon_el}<div class="player-stack">{p_el}{sub_el}</div>'
            elif e["tipo_evento"] == "autogol":
                og_el = f'<span class="mp-og-label">{t_html(ctx, "own_goal_label")}</span>'
                block = f'{icon_el}<span class="mp-tl-player-wrap">{p_el}{og_el}</span>'
            else:
                block = f"{icon_el}{p_el}"

            if e["es_local"] is True:
                ev_htmls.append(
                    '<div class="mp-timeline-event home">'
                    f'<div class="mp-event-content">{block}</div>'
                    f'<div class="{min_cls}">{min_fmt}</div>'
                    '<div class="mp-event-spacer"></div></div>'
                )
            else:
                ev_htmls.append(
                    '<div class="mp-timeline-event visitor">'
                    '<div class="mp-event-spacer"></div>'
                    f'<div class="{min_cls}">{min_fmt}</div>'
                    f'<div class="mp-event-content">{block}</div></div>'
                )

        return (
            '<section class="mp-timeline-container">'
            '<div class="mp-timeline-teams-hdr">'
            f'<div class="mp-tl-hdr-home"><span>{entity_name_spans(ctx, local_mk)}</span>'
            f'{get_logo_tag(ctx, local_mk, css_class="mp-tl-hdr-logo", size="sm", width=18, height=18)}</div>'
            '<div class="mp-tl-hdr-mid"></div>'
            f'<div class="mp-tl-hdr-away">{get_logo_tag(ctx, visit_mk, css_class="mp-tl-hdr-logo", size="sm", width=18, height=18)}'
            f'<span>{entity_name_spans(ctx, visit_mk)}</span></div>'
            "</div>"
            '<div class="mp-timeline-inner">'
            '<div class="mp-timeline-line"></div>'
            f'{"".join(ev_htmls)}'
            "</div></section>"
        )

    # Stadium element (Decision D2 fix D2: only link if stadium page exists)
    if est_mk is not None:
        est_slug = generar_id_seguro(est_mk, mapa_lat) or ""
        is_stad_excl = (
            (is_nt_match and est_slug in ctx.stats.stadium_ids_to_skip)
            or not est_slug
            or est_slug.lower() == "na"
            or est_slug not in ctx.generated_stadium_slugs
        )
        if not is_stad_excl:
            estadio_el = f'<a href="{escape_html_attr(pjoin("..", CARPETAS["estadios"], f"{est_slug}.html"))}">{estadio_name_spans}</a>'
        else:
            estadio_el = estadio_name_spans
    else:
        estadio_el = t_html(ctx, "match_unknown")

    # Referees list
    referees_html = ""
    if arbitros_raw:
        arbs_sorted = sorted(
            enumerate(arbitros_raw),
            key=lambda pair: (_ROLE_IDX.get(str(pair[1].get("uloga") or ""), 99), pair[0]),
        )
        ref_skip = set(ctx.stats.referee_ids_to_skip)
        ref_lis: list[str] = []
        for _, arb in arbs_sorted:
            rol_span = render_role_label(ctx, arb.get("uloga"), arb.get("uloga_raw"))
            ime = str(arb.get("ime") or "")
            nm_spans = entity_name_spans(ctx, ime)
            slug_a = generar_id_seguro(ime, mapa_lat) or ""
            if is_nt_match and slug_a in ref_skip:
                ref_el = nm_spans
            else:
                ref_el = f'<a href="{escape_html_attr(pjoin("..", CARPETAS["arbitros"], f"{slug_a}.html"))}">{nm_spans}</a>'
            ref_lis.append(f"<li>{rol_span}: {ref_el}</li>")
        referees_html = f'<ul class="mp-referees-list">{"".join(ref_lis)}</ul>'

    # Staff grid
    staff_html = ""
    if staff_raw:
        def _render_staff_side(team_mk: str) -> str:
            rows_s = [s for s in staff_raw if s.get("equipo") == team_mk]
            if not rows_s:
                return '<ul class="mp-staff-list"></ul>'
            lis_s: list[str] = []
            for stf in rows_s:
                snm = str(stf.get("nombre") or "")
                sslug = generar_id_seguro(snm, mapa_lat) or ""
                slink = f'<a href="{escape_html_attr(pjoin("..", CARPETAS["staff"], f"{sslug}.html"))}">{entity_name_spans(ctx, snm)}</a>'
                lis_s.append(
                    f'<li class="staff-item"><span class="staff-role-label">{t_html(ctx, str(stf.get("rol") or ""))}:</span> {slink}</li>'
                )
            return f'<ul class="mp-staff-list">{"".join(lis_s)}</ul>'

        staff_html = (
            '<section class="mp-staff-section">'
            f'<h3 class="mp-section-title">{t_html(ctx, "staff_title")}</h3>'
            '<div class="mp-staff-grid">'
            '<div class="mp-staff-col">'
            f'<div class="mp-lineup-header">{get_logo_tag(ctx, local_mk, css_class="")}'
            f'<h4>{_crear_enlace_equipo_condicional(ctx, local_mk, entity_name_spans(ctx, local_mk))}</h4></div>'
            f"{_render_staff_side(local_mk)}</div>"
            '<div class="mp-staff-col">'
            f'<div class="mp-lineup-header">{get_logo_tag(ctx, visit_mk, css_class="")}'
            f'<h4>{_crear_enlace_equipo_condicional(ctx, visit_mk, entity_name_spans(ctx, visit_mk))}</h4></div>'
            f"{_render_staff_side(visit_mk)}</div>"
            "</div></section>"
        )

    # Snapshot JSON payload
    j_str = str(jornada_val) if jornada_val is not None else ""
    if not is_cup_match and not is_nt_match and _RE_DIGITS.match(j_str):
        round_lbl_snap = "\n".join(
            f'<span class="lang-{lg}">{escape_html_text(f"{j_str}. {(textos.get(lg, {}).get("round_prefix") or "").lower()}" if lg == "mk" else f"{(textos.get(lg, {}).get("round_prefix") or "").lower()} {j_str}")}</span>'
            for lg in langs
        )
    else:
        round_lbl_snap = jornada_texto

    def _snap_goals(rows: list[dict[str, Any]]) -> list[dict[str, Any]]:
        out_g: list[dict[str, Any]] = []
        for g in rows:
            m = g.get("minuto")
            out_g.append(
                {
                    "player": player_name_spans_from_row(ctx, g["_player_row"] or {"id": g.get("id")}),
                    "minute": f"{fmt_int(m)}'" if m is not None else "",
                    "is_autogol": g.get("tipo") == "Autogol",
                }
            )
        return out_g

    gl = partido_info.get("goles_local")
    gv = partido_info.get("goles_visitante")
    pl = partido_info.get("penales_local")
    pv = partido_info.get("penales_visitante")

    def _snap_penalties(team_mk: str) -> list[dict[str, Any]]:
        out_p: list[dict[str, Any]] = []
        for r in penales_partido:
            if r.get("equipo") != team_mk:
                continue
            out_p.append(
                {
                    "player": player_name_spans_from_row(ctx, r["_player_row"] or {"id": r.get("id")}),
                    "scored": r.get("resultado_penal") == "Gol",
                }
            )
        return out_p

    snapshot_payload = {
        "homeTeam": entity_name_spans(ctx, local_mk),
        "awayTeam": entity_name_spans(ctx, visit_mk),
        "homeScore": fmt_int(gl) if gl is not None else "0",
        "awayScore": fmt_int(gv) if gv is not None else "0",
        "penHome": fmt_int(pl) if pl is not None else "",
        "penAway": fmt_int(pv) if pv is not None else "",
        "homePenalties": _snap_penalties(local_mk) if (pl is not None and penales_partido) else [],
        "awayPenalties": _snap_penalties(visit_mk) if (pl is not None and penales_partido) else [],
        "homeGoals": _snap_goals(goles_local_list),
        "awayGoals": _snap_goals(goles_visit_list),
        "stadium": estadio_name_spans if est_mk is not None else "",
        "referee_note": nota_arbitro_langs if (nota_arbitro and nota_arbitro.strip()) else "",
        "date": partido_info.get("fecha"),
        "time": partido_info.get("hora"),
        "lang": "mk",
        "comp_name": comp_name_spans_val,
        "comp_name_base": comp_name_base_val,
        "jornada_texto": jornada_texto,
        "jornada": j_str,
        "round_label": round_lbl_snap,
        "local_slug": ctx.club_slug(local_mk),
        "visitante_slug": ctx.club_slug(visit_mk),
        "theme": tema_tarjeta_partido(cname),
        "local_logo_path": get_club_logo_path(ctx, local_mk, size="lg"),
        "visitante_logo_path": get_club_logo_path(ctx, visit_mk, size="lg"),
        "translations": {
            "share_match": t_html(ctx, "share_match"),
            "result_title": {lg: textos.get(lg, {}).get("match_header_result") or "Result" for lg in langs},
            "own_goal": {lg: textos.get(lg, {}).get("own_goal_label") or "(OG)" for lg in langs},
            "penalties_short": {lg: textos.get(lg, {}).get("penalties_short") or "pen." for lg in langs},
            "penalties_title": {lg: textos.get(lg, {}).get("penalties_title") or "Penalties" for lg in langs},
            "referee_note_title": {
                lg: textos.get(lg, {}).get("officials_notes") or "\u0417\u0430\u0431\u0435\u043b\u0435\u0448\u043a\u0430 \u043d\u0430 \u0441\u0443\u0434\u0438\u0458\u0430\u0442\u0430"
                for lg in langs
            },
        },
    }

    # Scoreboard
    home_res_cls = ""
    away_res_cls = ""
    if gl is not None and gv is not None:
        gl_f, gv_f = float(gl), float(gv)
        if gl_f > gv_f or (gl_f == gv_f and pl is not None and pv is not None and int(pl) > int(pv)):
            home_res_cls, away_res_cls = " is-winner", " is-loser"
        elif gv_f > gl_f or (gl_f == gv_f and pl is not None and pv is not None and int(pv) > int(pl)):
            home_res_cls, away_res_cls = " is-loser", " is-winner"

    def _sb_team(team_mk: str, base_cls: str, inner_html: str) -> str:
        if get_national_team_iso(ctx, team_mk) is None:
            href = pjoin("..", CARPETAS["timovi"], f"{ctx.club_slug(team_mk)}.html")
            return f'<a href="{escape_html_attr(href)}" class="{base_cls} mp-team-link">{inner_html}</a>'
        return f'<div class="{base_cls}">{inner_html}</div>'

    pen_note_html = (
        f'<div class="mp-penalties-note">({t_html(ctx, "penalties_short")} {fmt_int(pl)}-{fmt_int(pv)})</div>'
        if pl is not None
        else ""
    )
    off_note_html = (
        f'<div class="mp-official-result">{t_html(ctx, "match_official_result")}</div>'
        if bool(partido_info.get("es_resultado_oficial"))
        else ""
    )
    scoreboard_html = (
        '<header class="mp-scoreboard">'
        + _sb_team(
            local_mk,
            f"mp-team mp-team-home{home_res_cls}",
            f'<div class="mp-team-name">{entity_name_spans(ctx, local_mk)}</div>'
            f'<div class="mp-team-logo">{get_logo_tag(ctx, local_mk, css_class="")}</div>',
        )
        + '<div class="mp-score-container">'
        f'<div class="mp-score">{fmt_int(gl)}-{fmt_int(gv)}</div>'
        f'<div class="mp-status">{t_html(ctx, "final_score")}</div>'
        f"{pen_note_html}{off_note_html}</div>"
        + _sb_team(
            visit_mk,
            f"mp-team mp-team-away{away_res_cls}",
            f'<div class="mp-team-logo">{get_logo_tag(ctx, visit_mk, css_class="")}</div>'
            f'<div class="mp-team-name">{entity_name_spans(ctx, visit_mk)}</div>',
        )
        + "</header>"
    )

    # H2H button
    skip_teams = set(ctx.stats.team_names_to_skip_mk)
    h2h_btn_html = ""
    if (
        not is_nt_match
        and get_national_team_iso(ctx, local_mk) is None
        and get_national_team_iso(ctx, visit_mk) is None
        and local_mk not in skip_teams
        and visit_mk not in skip_teams
    ):
        mp_h2h_cat = obtener_clave_categoria_partido(partido_info.get("categoria"), cname)
        h2h_href = (
            f"{pjoin('..', CARPETAS['timovi'], f'{ctx.club_slug(local_mk)}.html')}"
            f"?tab=h2h&cat={quote(mp_h2h_cat, safe='')}&rival={quote(ctx.club_slug(visit_mk), safe='')}"
        )
        h2h_btn_html = f'<a href="{escape_html_attr(h2h_href)}" class="mp-h2h-btn">{_H2H_SVG}<span>{t_html(ctx, "h2h_match_button")}</span></a>'

    # Overview (details + goals + timeline)
    has_tl = len(cronologia) > 0
    has_goals = len(goles_local_list) > 0 or len(goles_visit_list) > 0
    goals_box = ""
    if has_goals:
        goals_box = (
            '<div class="mp-info-box mp-goals-summary">'
            f'<div class="mp-goals-title">{t_html(ctx, "stats_goals")}</div>'
            '<div class="mp-goals-grid">'
            f'<div class="mp-goals-home">{_render_goals_summary(goles_local_list, "home")}</div>'
            f'<div class="mp-goals-away">{_render_goals_summary(goles_visit_list, "away")}</div>'
            "</div></div>"
        )

    notes_html = ""
    if nota_arbitro:
        note_spans = "".join(
            f'<span class="lang-{lg}">{escape_html_text(nota_arbitro_langs.get(lg) or nota_arbitro)}</span>'
            for lg in langs
        )
        notes_html = (
            '<div class="mp-notes">'
            f'<strong class="mp-notes-label">{t_html(ctx, "officials_notes")}</strong>'
            f'<p class="mp-notes-text">{note_spans}</p>'
            "</div>"
        )
    details_box = (
        '<div class="mp-info-box mp-details-box">'
        f'<div class="mp-detail-row"><span class="mp-detail-with-icon">{_CAL_SVG}{escape_html_text(str(partido_info.get("fecha") or ""))}</span>'
        f'<span>{escape_html_text(str(partido_info.get("hora") or ""))}</span></div>'
        f'<div class="mp-detail-row"><span class="mp-detail-with-icon">{_PIN_SVG}{estadio_el}</span></div>'
        f'<div class="mp-detail-row"><span>{referees_html}</span></div>'
        f"{notes_html}</div>"
    )

    timeline_html = _render_timeline()
    if has_tl:
        overview_html = (
            '<section class="mp-overview-grid">'
            f'<aside class="mp-side-col">{details_box}{goals_box}</aside>'
            f'<div class="mp-timeline-col">{timeline_html}</div>'
            "</section>"
        )
    else:
        mi_cls = "mp-match-info" if has_goals else "mp-match-info mp-match-info-single"
        overview_html = f'<section class="{mi_cls}">{details_box}{goals_box}</section>{timeline_html}'

    # Penalties section
    penales_html = ""
    if pl is not None and penales_partido:
        def _render_pen_side(team_mk: str) -> str:
            rows_p = [r for r in penales_partido if r.get("equipo") == team_mk]
            if not rows_p:
                return ""
            lis_p: list[str] = []
            for r in rows_p:
                badge = (
                    '<span class="mp-pen-badge is-scored">\u2713</span>'
                    if r.get("resultado_penal") == "Gol"
                    else '<span class="mp-pen-badge is-missed">\u00d7</span>'
                )
                rpid = r.get("id")
                if rpid is None:
                    pel = "NA"
                else:
                    href_p = pjoin("..", CARPETAS["jugadoras"], f"{rpid}.html")
                    pel = f'<a href="{escape_html_attr(href_p)}">{player_name_spans_from_row(ctx, r["_player_row"] or {"id": rpid})}</a>'
                lis_p.append(
                    f'<li class="mp-pen-row">{badge}{pel}<span class="mp-pen-num">#{fmt_int(r.get("dorsal"))}</span></li>'
                )
            return f'<ul>{"".join(lis_p)}</ul>'

        penales_html = (
            '<section class="mp-penales-section">'
            f'<h3 class="mp-section-title">{t_html(ctx, "penalties_title")}</h3>'
            '<div class="mp-penales-grid">'
            f'<div><h4>{entity_name_spans(ctx, local_mk)}</h4>{_render_pen_side(local_mk)}</div>'
            f'<div><h4>{entity_name_spans(ctx, visit_mk)}</h4>{_render_pen_side(visit_mk)}</div>'
            "</div></section>"
        )

    comp_href = pjoin("..", CARPETAS["competiciones"], f"{comp_id}.html")
    migas = crear_migas_pan(
        [
            (t_html(ctx, "menu_competitions"), f"../{ARCHIVOS['archive']}.html"),
            (comp_name_spans_val, comp_href),
            (f"{entity_name_spans(ctx, local_mk)} - {entity_name_spans(ctx, visit_mk)}", None),
        ]
    )

    fecha_hdr = partido_info.get("fecha")
    hdr_sub = (
        f"{jornada_texto} \u00b7 {escape_html_text(str(fecha_hdr))}"
        if (fecha_hdr is not None and str(fecha_hdr).strip())
        else jornada_texto
    )
    contenido = (
        f'<script type="application/json" id="match-snapshot-data">{json_dumps_safe(snapshot_payload)}</script>'
        f"{migas}"
        '<div class="mp-container">'
        '<section class="mp-competition-header">'
        f'<h2><a href="{escape_html_attr(comp_href)}">{comp_name_spans_val}</a></h2>'
        f"<p>{hdr_sub}</p>"
        "</section>"
        f"{scoreboard_html}"
        '<section class="mp-share-section">'
        f'<button id="mp-share-btn" class="mp-share-btn">{_SHARE_SVG_MATCH}<span>{t_html(ctx, "share_match")}</span></button>'
        f"{h2h_btn_html}</section>"
        f"{overview_html}"
        '<section class="mp-lineups-section">'
        f'<h3 class="mp-section-title">{t_html(ctx, "lineups_title")}</h3>'
        '<div class="mp-lineups-grid">'
        '<div class="mp-lineup">'
        f'<div class="mp-lineup-header">{get_logo_tag(ctx, local_mk, css_class="")}'
        f'<h4>{_crear_enlace_equipo_condicional(ctx, local_mk, entity_name_spans(ctx, local_mk))}</h4></div>'
        f"{_render_lineup_team(local_mk)}</div>"
        '<div class="mp-lineup">'
        f'<div class="mp-lineup-header">{get_logo_tag(ctx, visit_mk, css_class="")}'
        f'<h4>{_crear_enlace_equipo_condicional(ctx, visit_mk, entity_name_spans(ctx, visit_mk))}</h4></div>'
        f"{_render_lineup_team(visit_mk)}</div>"
        "</div></section>"
        f"{staff_html}"
        f"{penales_html}"
        "</div>"
    )

    score_str = f"{fmt_int(gl)}-{fmt_int(gv)}"
    if pl is not None and pv is not None:
        score_str = f"{score_str} ({fmt_int(pl)}-{fmt_int(pv)})"
    title_map = build_page_titles_map(
        ctx,
        f"{get_entity_name(ctx, local_mk, 'mk')} {score_str} {get_entity_name(ctx, visit_mk, 'mk')}",
        f"{get_entity_name(ctx, local_mk, 'sq')} {score_str} {get_entity_name(ctx, visit_mk, 'sq')}",
        f"{get_entity_name(ctx, local_mk, 'es')} {score_str} {get_entity_name(ctx, visit_mk, 'es')}",
        f"{get_entity_name(ctx, local_mk, 'en')} {score_str} {get_entity_name(ctx, visit_mk, 'en')}",
    )

    return crear_pagina_html(
        ctx,
        contenido,
        t_text(ctx, "site_title", "mk"),
        path_to_assets="..",
        title_by_lang=title_map,
        page_meta=meta_match(ctx, partido_info, estadio_mk=est_mk),
    )
