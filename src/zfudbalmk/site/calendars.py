"""RFC 5545 subscribable iCalendar (.ics) generator for @zfudbalmk (100% static, deterministic)."""

from __future__ import annotations

import datetime as dt
import re
from collections import defaultdict
from pathlib import Path
from typing import Any
from urllib.parse import quote
from zoneinfo import ZoneInfo

from ..dictionaries import resolver_club_canonico
from ..text.names import str_squish
from .context import CARPETAS, SiteContext
from .escape import escape_html_attr
from .helpers import get_entity_name, pjoin
from .seo import SITE_BASE_URL

_SKOPJE_TZ = ZoneInfo("Europe/Skopje")
_UTC_TZ = ZoneInfo("UTC")

_RE_DMY = re.compile(r"^(\d{2})\.(\d{2})\.(\d{4})$")
_RE_HM = re.compile(r"^(\d{1,2}):(\d{2})")

_CAL_ICON_SVG = (
    '<svg class="cal-sub-ico" viewBox="0 0 24 24" width="15" height="15" fill="none" '
    'stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true">'
    '<rect x="3" y="4" width="18" height="18" rx="2"/><line x1="16" y1="2" x2="16" y2="6"/>'
    '<line x1="8" y1="2" x2="8" y2="6"/><line x1="3" y1="10" x2="21" y2="10"/></svg>'
)

_VTIMEZONE_SKOPJE = (
    "BEGIN:VTIMEZONE\r\n"
    "TZID:Europe/Skopje\r\n"
    "X-LIC-LOCATION:Europe/Skopje\r\n"
    "BEGIN:DAYLIGHT\r\n"
    "TZOFFSETFROM:+0100\r\n"
    "TZOFFSETTO:+0200\r\n"
    "TZNAME:CEST\r\n"
    "DTSTART:19700329T020000\r\n"
    "RRULE:FREQ=YEARLY;BYMONTH=3;BYDAY=-1SU\r\n"
    "END:DAYLIGHT\r\n"
    "BEGIN:STANDARD\r\n"
    "TZOFFSETFROM:+0200\r\n"
    "TZOFFSETTO:+0100\r\n"
    "TZNAME:CET\r\n"
    "DTSTART:19701025T030000\r\n"
    "RRULE:FREQ=YEARLY;BYMONTH=10;BYDAY=-1SU\r\n"
    "END:STANDARD\r\n"
    "END:VTIMEZONE\r\n"
)


def _ics_escape(text: str) -> str:
    return (
        text.replace("\\", "\\\\")
        .replace("\r\n", "\\n")
        .replace("\n", "\\n")
        .replace(",", "\\,")
        .replace(";", "\\;")
    )


def _ics_fold(line: str) -> str:
    """Fold RFC 5545 lines to <= 75 octets."""
    raw = line.encode("utf-8")
    if len(raw) <= 75:
        return line
    out: list[str] = []
    cur = ""
    cur_bytes = 0
    limit = 75
    for ch in line:
        b = len(ch.encode("utf-8"))
        if cur_bytes + b > limit:
            out.append(cur)
            cur = " " + ch
            cur_bytes = 1 + b
            limit = 75
        else:
            cur += ch
            cur_bytes += b
    if cur:
        out.append(cur)
    return "\r\n".join(out)


def _parse_dmy(val: Any) -> dt.date | None:
    if val is None:
        return None
    m = _RE_DMY.match(str(val).strip())
    if not m:
        return None
    try:
        return dt.date(int(m.group(3)), int(m.group(2)), int(m.group(1)))
    except ValueError:
        return None


def _parse_hm(val: Any) -> tuple[int, int] | None:
    if val is None:
        return None
    s = str(val).strip()
    if not s or s == "00:00" or s.upper() == "NA":
        return None
    m = _RE_HM.match(s)
    if not m:
        return None
    hh, mm = int(m.group(1)), int(m.group(2))
    if 0 <= hh <= 23 and 0 <= mm <= 59:
        return (hh, mm)
    return None


def _render_ics_calendar(
    ctx: SiteContext,
    *,
    cal_name: str,
    matches: list[dict[str, Any]],
) -> str:
    lines: list[str] = [
        "BEGIN:VCALENDAR",
        "VERSION:2.0",
        "PRODID:-//zfudbalmk//Women's Football in Macedonia//MK",
        "CALSCALE:GREGORIAN",
        "METHOD:PUBLISH",
        f"X-WR-CALNAME:{_ics_escape(cal_name)}",
        "X-WR-TIMEZONE:Europe/Skopje",
        "REFRESH-INTERVAL;VALUE=DURATION:PT6H",
        "X-PUBLISHED-TTL:PT6H",
    ]
    out_parts = ["\r\n".join(_ics_fold(ln) for ln in lines) + "\r\n", _VTIMEZONE_SKOPJE]

    # Sort deterministically by date, time, id_partido
    dated_items: list[tuple[dt.date, tuple[int, int] | None, str, dict[str, Any]]] = []
    seen_uids: set[str] = set()
    for p in matches:
        is_canc = bool(p.get("es_cancelado")) and not bool(p.get("es_resultado_oficial"))
        if is_canc:
            continue
        f_dt = _parse_dmy(p.get("fecha"))
        if f_dt is None:
            continue
        pid = str(p.get("id_partido") or "").strip()
        if not pid:
            continue
        uid = f"match-{pid}@zfudbalmk.web.app"
        if uid in seen_uids:
            continue
        seen_uids.add(uid)
        hm = _parse_hm(p.get("hora"))
        dated_items.append((f_dt, hm, pid, p))

    dated_items.sort(key=lambda t: (t[0], t[1] or (99, 99), t[2]))

    for f_dt, hm, pid, p in dated_items:
        loc_mk = str_squish(p.get("local")) or ""
        vis_mk = str_squish(p.get("visitante")) or ""
        cn = str(p.get("competicion_nombre") or "")
        ct = str(p.get("competicion_temporada") or "")
        is_nt = bool(p.get("es_partido_seleccion"))
        if is_nt:
            c_ref = ctx.comp_by_id.get("reprezentacija")
            nt_cat = str(p.get("categoria") or "A")
            nt_comp = str(p.get("nt_comp_mk") or cn)
            comp_lbl = f"{nt_comp} ({nt_cat})"
        else:
            c_ref = ctx.comp_by_name_season.get((cn, ct))
            comp_lbl = str(c_ref.get("nombre_completo_mk") or f"{cn} {ct}") if c_ref else f"{cn} {ct}"
        jornada = str(p.get("jornada") or "").strip()

        is_sched = bool(p.get("es_programado"))
        gl = p.get("goles_local")
        gv = p.get("goles_visitante")
        has_score = (not is_sched) and gl is not None and gv is not None

        if has_score:
            score_s = f"{round(float(gl))}-{round(float(gv))}"
            if p.get("penales_local") is not None and p.get("penales_visitante") is not None:
                score_s += f" ({round(float(p['penales_local']))}-{round(float(p['penales_visitante']))})"
            if bool(p.get("es_resultado_oficial")):
                score_s += "*"
            summary = f"{loc_mk} {score_s} {vis_mk}"
            seq = 2
        else:
            summary = f"{loc_mk} - {vis_mk}"
            seq = 1 if hm is not None else 0

        est_mk = ctx.estadio_by_match_id.get(pid)
        desc_parts = [comp_lbl]
        if jornada:
            desc_parts.append(f"Коло / Round: {jornada}")
        if pid in ctx.generated_match_ids:
            match_url = f"{SITE_BASE_URL}/{CARPETAS['partidos']}/{pid}.html"
            desc_parts.append(match_url)
        else:
            cid = str(c_ref.get("competicion_id") or "") if c_ref else ""
            match_url = (
                f"{SITE_BASE_URL}/{CARPETAS['competiciones']}/{cid}.html" if cid else SITE_BASE_URL
            )
            desc_parts.append(match_url)

        # Deterministic DTSTAMP derived from match date + sequence (no wall-clock drift)
        dtstamp = f"{f_dt.strftime('%Y%m%d')}T0{seq}0000Z"

        ev_lines = [
            "BEGIN:VEVENT",
            f"UID:match-{pid}@zfudbalmk.web.app",
            f"DTSTAMP:{dtstamp}",
            f"SEQUENCE:{seq}",
        ]
        if hm is not None:
            start_local = dt.datetime(f_dt.year, f_dt.month, f_dt.day, hm[0], hm[1], 0, tzinfo=_SKOPJE_TZ)
            end_local = start_local + dt.timedelta(hours=2)
            start_utc = start_local.astimezone(_UTC_TZ)
            end_utc = end_local.astimezone(_UTC_TZ)
            ev_lines.append(f"DTSTART:{start_utc.strftime('%Y%m%dT%H%M%SZ')}")
            ev_lines.append(f"DTEND:{end_utc.strftime('%Y%m%dT%H%M%SZ')}")
        else:
            next_day = f_dt + dt.timedelta(days=1)
            ev_lines.append(f"DTSTART;VALUE=DATE:{f_dt.strftime('%Y%m%d')}")
            ev_lines.append(f"DTEND;VALUE=DATE:{next_day.strftime('%Y%m%d')}")

        ev_lines.append(f"SUMMARY:{_ics_escape(summary)}")
        ev_lines.append(f"DESCRIPTION:{_ics_escape(' | '.join(desc_parts))}")
        if est_mk:
            ev_lines.append(f"LOCATION:{_ics_escape(est_mk)}")
        ev_lines.append(f"URL:{match_url}")
        ev_lines.append("STATUS:CONFIRMED")
        ev_lines.append("END:VEVENT")

        out_parts.append("\r\n".join(_ics_fold(ln) for ln in ev_lines) + "\r\n")

    out_parts.append("END:VCALENDAR\r\n")
    return "".join(out_parts)


def write_ics_calendars(ctx: SiteContext, out_dir: Path) -> dict[str, int]:
    """Write deterministic .ics calendars for current season (all, per competition, per active club)."""
    cal_dir = out_dir / "assets" / "cal"
    clubs_dir = cal_dir / "timovi"
    clubs_dir.mkdir(parents=True, exist_ok=True)

    season = ctx.temporada_actual
    continuity = ctx.pipe.dictionaries.club_continuity

    season_matches: list[dict[str, Any]] = []
    by_comp_id: dict[str, list[dict[str, Any]]] = defaultdict(list)
    by_club_mk: dict[str, list[dict[str, Any]]] = defaultdict(list)

    for p in ctx.pipe.partidos_df:
        if str(p.get("competicion_temporada") or "") != season:
            continue
        if bool(p.get("es_partido_seleccion")):
            continue
        cn = str(p.get("competicion_nombre") or "")
        c_ref = ctx.comp_by_name_season.get((cn, season))
        if c_ref is None:
            continue
        cid = str(c_ref.get("competicion_id") or "")
        if not cid or cid == "reprezentacija":
            continue

        season_matches.append(p)
        by_comp_id[cid].append(p)

        for side_key in ("local", "visitante"):
            tm = str_squish(p.get(side_key))
            if tm:
                canon = resolver_club_canonico(tm, continuity) or tm
                by_club_mk[canon].append(p)

    # 1. All current-season matches
    (cal_dir / "all.ics").write_bytes(
        _render_ics_calendar(
            ctx,
            cal_name=f"@zfudbalmk {season}",
            matches=season_matches,
        ).encode("utf-8")
    )

    # 2. Per current-season competition
    comp_count = 0
    for cid in sorted(by_comp_id.keys()):
        c_ref = ctx.comp_by_id.get(cid)
        cname_mk = str(c_ref.get("nombre_completo_mk") or cid) if c_ref else cid
        (cal_dir / f"{cid}.ics").write_bytes(
            _render_ics_calendar(
                ctx,
                cal_name=f"{cname_mk} · @zfudbalmk",
                matches=by_comp_id[cid],
            ).encode("utf-8")
        )
        comp_count += 1

    # 3. Per active club in current season
    club_count = 0
    for canon_mk in sorted(by_club_mk.keys()):
        slug = ctx.club_slug(canon_mk)
        if not slug:
            continue
        disp = get_entity_name(ctx, canon_mk, "mk")
        (clubs_dir / f"{slug}.ics").write_bytes(
            _render_ics_calendar(
                ctx,
                cal_name=f"{disp} ({season}) · @zfudbalmk",
                matches=by_club_mk[canon_mk],
            ).encode("utf-8")
        )
        club_count += 1

    # 4. National teams calendar (all dated Macedonia NT matches, including upcoming)
    nt_matches = [p for p in ctx.pipe.partidos_df if bool(p.get("es_partido_seleccion"))]
    nt_count = 0
    if nt_matches:
        (cal_dir / "reprezentacija.ics").write_bytes(
            _render_ics_calendar(
                ctx,
                cal_name="Репрезентација · @zfudbalmk",
                matches=nt_matches,
            ).encode("utf-8")
        )
        nt_count = 1

    return {"all": 1, "competitions": comp_count, "clubs": club_count, "national_team": nt_count}


def render_cal_subscribe_widget(
    cal_rel_path: str,
    *,
    path_to_root: str = ".",
    compact: bool = False,
) -> str:
    """Render a discreet 4-language calendar subscribe popover (webcal + Google Calendar + copy URL)."""
    clean_rel = cal_rel_path.lstrip("/")
    https_url = f"{SITE_BASE_URL}/{clean_rel}"
    webcal_url = https_url.replace("https://", "webcal://", 1)
    # Google Calendar's ?cid= endpoint requires webcal:// (https:// fails in Google Calendar web)
    gcal_url = f"https://calendar.google.com/calendar/r?cid={quote(webcal_url, safe='')}"
    local_href = pjoin(path_to_root, clean_rel)

    cls = "cal-sub-menu cal-sub-menu--compact" if compact else "cal-sub-menu"
    return (
        f'<details class="{cls}">'
        '<summary class="cal-sub-btn">'
        f"{_CAL_ICON_SVG}"
        '<span class="lang-mk">Календар (.ics)</span>'
        '<span class="lang-sq">Kalendari (.ics)</span>'
        '<span class="lang-es">Calendario (.ics)</span>'
        '<span class="lang-en">Calendar (.ics)</span>'
        "</summary>"
        '<div class="cal-sub-pop">'
        f'<a class="cal-sub-opt" href="{escape_html_attr(webcal_url)}">'
        '<span class="lang-mk">Apple / Outlook (авто-ажурирање)</span>'
        '<span class="lang-sq">Apple / Outlook (përditësim automatik)</span>'
        '<span class="lang-es">Apple / Outlook (autoactualizable)</span>'
        '<span class="lang-en">Apple / Outlook (auto-updating)</span>'
        "</a>"
        f'<a class="cal-sub-opt" href="{escape_html_attr(gcal_url)}" target="_blank" rel="noopener noreferrer">'
        '<span class="lang-mk">Google Calendar (веб)</span>'
        '<span class="lang-sq">Google Calendar (ueb)</span>'
        '<span class="lang-es">Google Calendar (web)</span>'
        '<span class="lang-en">Google Calendar (web)</span>'
        "</a>"
        f'<button type="button" class="cal-sub-opt cal-sub-copy" data-cal-url="{escape_html_attr(https_url)}">'
        '<span class="lang-mk">Копирај URL за претплата</span>'
        '<span class="lang-sq">Kopjo URL-në e abonimit</span>'
        '<span class="lang-es">Copiar enlace de suscripción</span>'
        '<span class="lang-en">Copy subscription URL</span>'
        "</button>"
        f'<a class="cal-sub-opt cal-sub-opt--muted" href="{escape_html_attr(local_href)}" download>'
        '<span class="lang-mk">Преземи .ics датотека</span>'
        '<span class="lang-sq">Shkarko skedarin .ics</span>'
        '<span class="lang-es">Descargar archivo .ics</span>'
        '<span class="lang-en">Download .ics file</span>'
        "</a>"
        '<p class="cal-sub-hint">'
        '<span class="lang-mk">Со претплата преку URL термините се ажурираат автоматски. За Google Calendar на Android, додај го од веб-прелистувач (компјутер или „Десктоп верзија“) и ќе се синхронизира на телефонот.</span>'
        '<span class="lang-sq">Duke u abonuar me URL, oraret përditësohen automatikisht. Për Google Calendar në Android, shtoje nga shfletuesi në kompjuter (ose Desktop site) dhe sinkronizohet në telefon.</span>'
        '<span class="lang-es">Suscribiéndote por URL las horas y resultados se actualizan solos. En Android, Google Calendar solo permite suscribirse desde la web (PC o «Sitio para ordenadores») y luego se sincroniza en el móvil.</span>'
        '<span class="lang-en">Subscribing via URL keeps times and scores updated automatically. On Android, Google Calendar requires adding the URL from web (desktop or Desktop site), then syncs to your phone.</span>'
        "</p>"
        "</div></details>"
    )
