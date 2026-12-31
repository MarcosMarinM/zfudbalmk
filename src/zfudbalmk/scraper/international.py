"""International (national team) match discovery and incremental scraping."""
from __future__ import annotations

import logging
import re
from collections.abc import Callable
from datetime import datetime
from pathlib import Path
from typing import Any

import lxml.html

from ..db import Database, compute_schedule_signature
from ..dictionaries.countries import is_macedonia_team
from ..dictionaries.international import IntCompEntry, load_int_comps, load_int_matches
from .http import FFMHttpClient
from .parsers.izvestaj import parse_izvestaj_html
from .parsers.najava import construir_registro_programado, enriquecer_con_najava
from .state_machine import (
    decidir_accion,
    entrada_cache_es_definitiva,
    normalizar_hora_cmp,
    normalizar_texto_cmp,
    parse_dmy_date,
    tiene_programacion_activa,
)

logger = logging.getLogger(__name__)

_RE_MATCH_LINK = re.compile(r"(?:izvestaj|najava)/(\d+)")
_RE_SLUG_CLEAN = re.compile(r"[^a-z0-9]+")


def _slugify_ffm_reprez(name: str) -> str:
    s = name.lower().replace("\u2019", "'")
    s = _RE_SLUG_CLEAN.sub("-", s).strip("-")
    return s


def _quick_check_match_teams(html_text: str, *, is_najava: bool) -> tuple[str | None, str | None, str | None, str | None]:
    """Extract `(home, away, date_str, comp_raw)` quickly from najava or izvestaj HTML."""
    try:
        doc = lxml.html.fromstring(html_text)
    except Exception:  # noqa: BLE001
        return None, None, None, None
    if is_najava:
        h_els = doc.cssselect(".ffm-najava__team-home")
        a_els = doc.cssselect(".ffm-najava__team-away")
        c_els = doc.cssselect(".ffm-najava__competition")
        home = h_els[0].text_content().strip() if h_els else ""
        away = a_els[0].text_content().strip() if a_els else ""
        comp = c_els[0].text_content().strip() if c_els else ""
    else:
        t_els = doc.cssselect(".ffm-match-header__name")
        home = t_els[0].text_content().strip() if len(t_els) >= 1 else ""
        away = t_els[1].text_content().strip() if len(t_els) >= 2 else ""
        comp = ""
    dm = re.search(r"\d{2}\.\d{2}\.\d{4}", html_text)
    dt_str = dm.group(0) if dm else None
    return (home or None), (away or None), dt_str, (comp or None)


def discover_matches_for_comp(
    client: FFMHttpClient,
    comp: IntCompEntry,
    *,
    parent_match_ids_cache: dict[int, list[int]] | None = None,
    int_comps: dict[int, IntCompEntry] | None = None,
) -> list[tuple[int, str | None, str | None, str | None]]:
    """Discover all Macedonia match IDs belonging to one structured child competition.

    Returns list of `(match_id, home_raw, away_raw, date_str)`.
    """
    n_teams = comp.num_teams or 4
    low_nm = comp.name.lower()
    is_double_rr = any(k in low_nm for k in ("world cup", "uwnl", "weq", "group stage")) and "under-19" not in low_nm and "under-17" not in low_nm and "preliminary" not in low_nm
    if "internationals" in low_nm:
        expected_total = max(n_teams, 8)
    elif is_double_rr:
        expected_total = n_teams * (n_teams - 1)
    else:
        expected_total = (n_teams * (n_teams - 1)) // 2

    # 1. Try parent /reprezentacija/<slug>/ page first (1 single request for all sibling rounds!)
    candidate_ids: list[int] = []
    if comp.parent_id is not None and int_comps and comp.parent_id in int_comps:
        par = int_comps[comp.parent_id]
        if parent_match_ids_cache is not None and comp.parent_id in parent_match_ids_cache:
            all_par_ids = parent_match_ids_cache[comp.parent_id]
        else:
            slug = _slugify_ffm_reprez(par.name)
            resp = client._request(
                "GET",
                f"https://www.ffm.mk/reprezentacija/{slug}/",
                timeout=15.0,
                kind="reprez_index",
            )
            if resp is not None and resp.status_code == 200:
                all_par_ids = sorted({int(m) for m in _RE_MATCH_LINK.findall(resp.text)})
            else:
                all_par_ids = []
            if parent_match_ids_cache is not None:
                parent_match_ids_cache[comp.parent_id] = all_par_ids
        if all_par_ids:
            # Slice IDs belonging to this child (between this child's ID and next sibling/bounded window)
            siblings_after = sorted(
                c.comet_id
                for c in int_comps.values()
                if c.parent_id == comp.parent_id and c.comet_id > comp.comet_id
            )
            upper = siblings_after[0] if siblings_after else (comp.comet_id + expected_total * 12 + 60)
            candidate_ids = [mid for mid in all_par_ids if comp.comet_id < mid < upper]

    # 2. Fallback: Comet ID probe right after child comet_id (offset +8..+22, then step +8/+9)
    found_mk: list[tuple[int, str | None, str | None, str | None]] = []
    if candidate_ids:
        for mid in candidate_ids:
            html_iz = client.fetch_izvestaj(mid)
            if not html_iz:
                continue
            h, a, dt, _ = _quick_check_match_teams(html_iz, is_najava=False)
            if not (h or a):
                html_nj = client.fetch_najava(mid)
                if html_nj:
                    h, a, dt, _ = _quick_check_match_teams(html_nj, is_najava=True)
            if is_macedonia_team(h) or is_macedonia_team(a):
                found_mk.append((mid, h, a, dt))
        return found_mk

    # Probe first match ID right after comp.comet_id
    first_mid: int | None = None
    first_info: tuple[str | None, str | None, str | None] = (None, None, None)
    # Try most common offsets first (n_teams*2 + 5 is almost always exact!)
    guess = comp.comet_id + n_teams * 2 + 5
    probe_order = list(
        dict.fromkeys(
            [
                guess,
                guess + 1,
                guess - 1,
                guess + 2,
                guess - 2,
                guess + 3,
                guess - 3,
                *range(comp.comet_id + 1, comp.comet_id + 26),
            ]
        )
    )
    for mid in probe_order:
        if mid <= comp.comet_id:
            continue
        html_nj = client.fetch_najava(mid)
        if not html_nj:
            continue
        h, a, dt, _c_raw = _quick_check_match_teams(html_nj, is_najava=True)
        if h or a:
            first_mid = mid
            first_info = (h, a, dt)
            break

    if first_mid is None:
        return []

    # Walk subsequent matches with typical step +8 (trying +9, +7, +10, +6 if +8 misses)
    visited: list[tuple[int, str | None, str | None, str | None]] = [(first_mid, *first_info)]
    cur = first_mid
    max_steps = expected_total + 4
    while len(visited) < max_steps:
        nxt_found: tuple[int, str | None, str | None, str | None] | None = None
        for step in (8, 9, 7, 10, 6, 11, 12, 16):
            cand = cur + step
            html_nj = client.fetch_najava(cand)
            if not html_nj:
                continue
            h, a, dt, _ = _quick_check_match_teams(html_nj, is_najava=True)
            if h or a:
                nxt_found = (cand, h, a, dt)
                break
        if nxt_found is None:
            break
        visited.append(nxt_found)
        cur = nxt_found[0]

    for mid, h, a, dt in visited:
        if is_macedonia_team(h) or is_macedonia_team(a):
            found_mk.append((mid, h, a, dt))
    return found_mk


def scrape_international_matches(
    *,
    client: FFMHttpClient,
    db: Database,
    cache: dict[str, dict[str, Any]],
    cache_ids: set[str],
    tracking_by_id: dict[str, dict[str, Any]],
    ids_excl_all: set[str],
    official_lookup: dict[str, tuple[int | None, int | None]],
    int_matches_path: Path,
    int_comps_root: Path,
    ahora: datetime,
    ahora_iso: str,
    force_check: bool,
    dry_run: bool,
    run_id: int | None,
    time_limit_hit: Callable[[], bool],
    save_tracking: Callable[..., dict[str, Any]],
    save_match_and_tracking: Callable[..., None],
    record_modified: Callable[[str], None],
    fetch_najava_parsed: Callable[..., dict[str, Any] | None],
    on_considered: Callable[[], None],
    on_skipped: Callable[[], None],
    on_processed: Callable[[], None],
) -> bool:
    """Incrementally scrape international matches listed in `int_matches.txt`.

    Returns True if soft time limit was reached.
    """
    int_comps = load_int_comps(int_comps_root)
    entries = load_int_matches(int_matches_path.parent, int_comps)
    if not entries:
        return False

    for id_chr, entry in entries.items():
        if time_limit_hit():
            return True

        on_considered()
        # Synthetic manual matches (>= 900_000_000) live in overrides/manual_matches/, never on ffm.mk
        if id_chr.isdigit() and int(id_chr) >= 900_000_000:
            on_skipped()
            continue
        tr_prev = tracking_by_id.get(id_chr)

        # Already archived & complete -> 0 HTTP requests!
        if tr_prev is not None and tr_prev.get("estado") == "Archived":
            on_skipped()
            continue

        # Decide action using the same state machine as domestic matches
        accion = decidir_accion(
            id_chr,
            tracking_by_id,
            ids_excl_all,
            cache_ids,
            ahora,
            force_schedule_check=force_check,
        )
        if accion in ("skip", "skip_scheduled_fresh", "skip_unscheduled_fresh"):
            on_skipped()
            continue

        if dry_run:
            continue

        comp_name_clean = entry.comp_name or "Репрезентација"
        comp_season_clean: str | None = None
        if entry.comp_comet_id is not None and entry.comp_comet_id in int_comps:
            comp_season_clean = int_comps[entry.comp_comet_id].season

        # Fetch najava (no delegiranje AJAX needed for international refs unless recent)
        najava = fetch_najava_parsed(id_chr, consultar_delegiranje=False)

        # Check excluded/cancelled/official override
        if id_chr in ids_excl_all:
            is_off = id_chr in official_lookup
            if najava is not None:
                from .runner import _build_najava_only_record

                rec_excl = _build_najava_only_record(
                    id_chr,
                    najava,
                    is_official=is_off,
                    official_scores=official_lookup.get(id_chr),
                )
                rec_excl["partido_info"]["competicion_nombre"] = comp_name_clean
                if comp_season_clean:
                    rec_excl["partido_info"]["competicion_temporada"] = comp_season_clean
                save_match_and_tracking(
                    id_chr,
                    rec_excl,
                    change_kind="created" if id_chr not in cache_ids else "payload_changed",
                    tracking_kwargs={
                        "estado": "Archived",
                        "fecha_partido": najava.get("fecha_hora_partido"),
                        "intentos": 0,
                        "tiene_datos": True,
                        "comp_nombre": comp_name_clean,
                        "comp_temp": comp_season_clean,
                        "fecha_str": rec_excl["partido_info"].get("fecha"),
                        "hora_str": rec_excl["partido_info"].get("hora"),
                        "estadio": rec_excl["partido_info"].get("estadio"),
                        "jornada": rec_excl["partido_info"].get("jornada"),
                    },
                )
            continue

        # Fetch izvestaj only when match could already be played
        html_iz = None
        if accion != "scrape_programacion":
            html_iz = client.fetch_izvestaj(id_chr)
        resultado: dict[str, Any] | None = None
        if html_iz is not None:
            try:
                resultado = parse_izvestaj_html(
                    html_iz,
                    id_chr,
                    {"competition_name": comp_name_clean, "season": comp_season_clean},
                    delegacion_precargada=(najava.get("oficiales_delegacion") if najava else None),
                    delegiranje_ya_consultado=True,
                    is_international=True,
                )
            except Exception as exc:  # noqa: BLE001
                logger.debug("NT izvestaj %s parse skipped: %s", id_chr, exc)
                resultado = None

        if resultado is not None:
            has_lineups = bool(resultado.get("alineacion_local")) or bool(resultado.get("alineacion_visitante"))
            has_score = (
                resultado["partido_info"].get("goles_local") is not None
                and resultado["partido_info"].get("goles_visitante") is not None
            )
            if has_lineups or has_score:
                if najava is not None:
                    resultado = enriquecer_con_najava(resultado, najava, is_international=True)
                # Ensure clean competition name & year season
                pi = resultado["partido_info"]
                pi["competicion_nombre"] = comp_name_clean
                if not pi.get("competicion_temporada"):
                    f_d = parse_dmy_date(pi.get("fecha"))
                    pi["competicion_temporada"] = comp_season_clean or (str(f_d.year) if f_d else None)
                save_match_and_tracking(
                    id_chr,
                    resultado,
                    change_kind="result_published" if id_chr not in cache_ids else "payload_changed",
                    tracking_kwargs={
                        "estado": "Archived",
                        "fecha_partido": (najava.get("fecha_hora_partido") if najava else None),
                        "intentos": int(tr_prev.get("intentos_izvestaj") or 0) + 1 if tr_prev else 1,
                        "tiene_datos": True,
                        "comp_nombre": comp_name_clean,
                        "comp_temp": pi.get("competicion_temporada"),
                        "fecha_str": pi.get("fecha"),
                        "hora_str": pi.get("hora"),
                        "estadio": pi.get("estadio"),
                        "jornada": pi.get("jornada"),
                    },
                )
                continue

        # Not played yet (or future scheduled fixture)
        if najava is not None and (najava.get("equipo_local_cyr") or najava.get("equipo_visitante_cyr")):
            f_d = parse_dmy_date(najava.get("fecha_str"))
            is_future = f_d is not None and f_d >= ahora.date()
            if is_future or tiene_programacion_activa(najava, ahora):
                reg_prog = construir_registro_programado(id_chr, najava, is_international=True)
                reg_prog["partido_info"]["competicion_nombre"] = comp_name_clean
                reg_prog["partido_info"]["competicion_temporada"] = comp_season_clean or (str(f_d.year) if f_d else None)
                entrada_ex = cache.get(id_chr)
                if not entrada_cache_es_definitiva(entrada_ex):
                    sig_prev = compute_schedule_signature(entrada_ex) if entrada_ex else None
                    sig_new = compute_schedule_signature(reg_prog)
                    if sig_prev != sig_new:
                        cache[id_chr] = reg_prog
                        cache_ids.add(id_chr)
                        on_processed()
                        record_modified(id_chr)
                        with db.conn:
                            db.upsert_match_in_tx(reg_prog, run_id=run_id, updated_at=ahora_iso)
                save_tracking(
                    id_chr,
                    "Scheduled",
                    najava.get("fecha_hora_partido"),
                    int(tr_prev.get("intentos_izvestaj") or 0) if tr_prev else 0,
                    False,
                    comp_name_clean,
                    reg_prog["partido_info"].get("competicion_temporada"),
                    fecha_str=normalizar_texto_cmp(najava.get("fecha_str")),
                    hora_str=normalizar_hora_cmp(najava.get("hora_str")),
                    estadio=najava.get("estadio"),
                    jornada=najava.get("jornada"),
                )
                continue

        # Historical missing/empty match -> Archive if clearly past, else Live_Post/Unscheduled
        f_ref = najava.get("fecha_hora_partido") if najava else None
        is_old_past = (
            f_ref is not None and f_ref.date() < ahora.date().replace(year=ahora.year - 1)
        ) or (comp_season_clean is not None and comp_season_clean.isdigit() and int(comp_season_clean) < ahora.year)
        save_tracking(
            id_chr,
            "Archived" if is_old_past else ("Live_Post" if f_ref is not None else "Unscheduled"),
            f_ref,
            int(tr_prev.get("intentos_izvestaj") or 0) + 1 if tr_prev else 1,
            False,
            comp_name_clean,
            comp_season_clean,
            fecha_str=(najava.get("fecha_str") if najava else None),
            hora_str=(najava.get("hora_str") if najava else None),
            estadio=(najava.get("estadio") if najava else None),
            jornada=(najava.get("jornada") if najava else None),
        )

    return False
