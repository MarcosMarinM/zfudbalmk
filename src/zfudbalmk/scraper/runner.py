"""Main scraper orchestrator matching scrape.R::main() with atomic SQLite persistence."""
from __future__ import annotations

import logging
import os
import time
from dataclasses import dataclass, field
from datetime import datetime, timedelta
from pathlib import Path
from typing import Any

from ..db import REFEREE_FIELDS, Database, compute_schedule_signature
from ..db.raw_pages import RawPagesStore
from .http import FFMHttpClient
from .international import scrape_international_matches
from .parsers.delegiranje import get_delegiranje_data, obtener_ss_token
from .parsers.izvestaj import parse_izvestaj_html
from .parsers.najava import (
    construir_registro_programado,
    enriquecer_con_najava,
    parse_najava_html,
)
from .state_machine import (
    MAX_CONSECUTIVOS_NO_PROGRAMADOS,
    SKOPJE_TZ,
    IdRange,
    build_archived_round_keys,
    buscar_regla_retirado,
    construir_clave_jornada_comp,
    decidir_accion,
    entrada_cache_es_definitiva,
    es_temporada_vigente_o_futura,
    jornada_tiene_archivados,
    leer_exclusiones,
    leer_flag_partido,
    leer_official_results_lookup,
    leer_rangos_ids,
    normalizar_hora_cmp,
    normalizar_texto_cmp,
    parse_dmy_date,
    parse_skopje_iso,
    tiene_programacion_activa,
)

logger = logging.getLogger(__name__)


@dataclass
class ScrapeOptions:
    db_path: Path = Path("data/zfudbalmk.sqlite")
    raw_pages_db: Path | None = None
    rangos_path: Path = Path("rangos_ids.txt")
    int_matches_path: Path = Path("int_matches.txt")
    cancelled_path: Path = Path("cancelled_matches.txt")
    official_path: Path = Path("official_results.txt")
    id_ranges_override: list[IdRange] | None = None
    max_minutes: float | None = None
    force_schedule_check: bool = False
    dry_run: bool = False
    now: datetime | None = None
    trigger: str = "local"
    git_sha: str | None = None


@dataclass
class ScrapeSummary:
    run_id: int | None
    ids_considered: int = 0
    matches_processed: int = 0
    matches_skipped: int = 0
    modified_ids: list[str] = field(default_factory=list)
    retroactive_ids: list[str] = field(default_factory=list)
    http_requests: int = 0
    min_request_interval_s: float | None = None
    stopped_by_limit: bool = False
    db_generation: int = 0
    hubo_cambios: bool = False
    elapsed_s: float = 0.0
    tracking_counts: dict[str, int] = field(default_factory=dict)


def _fmt_iso(dt: datetime | None) -> str | None:
    if dt is None:
        return None
    return dt.astimezone(SKOPJE_TZ).isoformat(timespec="microseconds")


def _build_najava_only_record(
    id_chr: str,
    najava: dict[str, Any],
    *,
    is_official: bool,
    official_scores: tuple[int | None, int | None] | None,
) -> dict[str, Any]:
    fecha_excl = normalizar_texto_cmp(najava.get("fecha_str"))
    hora_excl = normalizar_hora_cmp(najava.get("hora_str"))
    estadio_excl = normalizar_texto_cmp(najava.get("estadio"))
    fh = najava.get("fecha_hora_partido")
    if fecha_excl is None and isinstance(fh, datetime):
        fecha_excl = fh.astimezone(SKOPJE_TZ).strftime("%d.%m.%Y")

    goles_l, goles_v = official_scores if (is_official and official_scores) else (None, None)
    refs = {rf: najava.get(rf) for rf in REFEREE_FIELDS}
    deleg = list(najava.get("oficiales_delegacion") or [])
    st_l = list(najava.get("staff_local") or [])
    st_v = list(najava.get("staff_visitante") or [])

    shape_flags: dict[str, str] = {}
    if not st_l:
        shape_flags["staff_local"] = "0x0"
    if not st_v:
        shape_flags["staff_visitante"] = "0x0"

    pi: dict[str, Any] = {
        "id_partido": id_chr,
        "competicion_nombre": najava.get("competicion_najava"),
        "competicion_temporada": najava.get("competicion_season"),
        "jornada": najava.get("jornada"),
        "fecha": fecha_excl,
        "hora": hora_excl,
        "local": najava.get("equipo_local_cyr"),
        "visitante": najava.get("equipo_visitante_cyr"),
        "goles_local": goles_l,
        "goles_visitante": goles_v,
        "penales_local": None,
        "penales_visitante": None,
        "es_resultado_oficial": is_official,
        "es_cancelado": not is_official,
        "es_programado": False,
        "estadio": estadio_excl,
        **refs,
    }
    return {
        "id_partido": id_chr,
        "record_shape": "standard",
        "pi_ncols": 25,
        "delegation_state": "rows" if deleg else "empty",
        "shape_flags": shape_flags,
        "partido_info": pi,
        "goles": [],
        "tarjetas": [],
        "alineacion_local": [],
        "alineacion_visitante": [],
        "cambios_local": [],
        "cambios_visitante": [],
        "estadio": estadio_excl,
        "oficiales_delegacion": deleg,
        "staff_local": st_l,
        "staff_visitante": st_v,
        "entrenador_local": najava.get("entrenador_local"),
        "entrenador_visitante": najava.get("entrenador_visitante"),
        **refs,
    }


def _build_withdrawn_record(id_chr: str, najava: dict[str, Any]) -> dict[str, Any]:
    fecha_s = normalizar_texto_cmp(najava.get("fecha_str"))
    hora_s = normalizar_hora_cmp(najava.get("hora_str"))
    estadio_s = normalizar_texto_cmp(najava.get("estadio"))
    refs = {rf: najava.get(rf) for rf in REFEREE_FIELDS}
    deleg = list(najava.get("oficiales_delegacion") or [])
    st_l = list(najava.get("staff_local") or [])
    st_v = list(najava.get("staff_visitante") or [])

    shape_flags: dict[str, str] = {
        "alineacion_local": "0x0",
        "alineacion_visitante": "0x0",
    }
    if not st_l:
        shape_flags["staff_local"] = "0x0"
    if not st_v:
        shape_flags["staff_visitante"] = "0x0"

    pi: dict[str, Any] = {
        "id_partido": id_chr,
        "competicion_nombre": najava.get("competicion_najava"),
        "competicion_temporada": najava.get("competicion_season"),
        "jornada": najava.get("jornada"),
        "fecha": fecha_s,
        "hora": hora_s,
        "local": najava.get("equipo_local_cyr"),
        "visitante": najava.get("equipo_visitante_cyr"),
        "goles_local": None,
        "goles_visitante": None,
        "penales_local": None,
        "penales_visitante": None,
        "es_resultado_oficial": False,
        "es_cancelado": True,
        "es_programado": False,
        "estadio": estadio_s,
        **refs,
    }
    return {
        "id_partido": id_chr,
        "record_shape": "withdrawn",
        "pi_ncols": 25,
        "delegation_state": "rows" if deleg else "empty",
        "shape_flags": shape_flags,
        "partido_info": pi,
        "goles": [],
        "tarjetas": [],
        "alineacion_local": [],
        "alineacion_visitante": [],
        "oficiales_delegacion": deleg,
        "staff_local": st_l,
        "staff_visitante": st_v,
        "estadio": estadio_s,
    }


def _sigs_equal(s1: str | None, s2: str | None) -> bool:
    return isinstance(s1, str) and isinstance(s2, str) and s1 == s2


def run_scrape(
    opts: ScrapeOptions,
    *,
    http_client: FFMHttpClient | None = None,
) -> ScrapeSummary:
    """Run incremental or bounded FFM scrape against SQLite with atomic per-match commits."""
    t0 = time.monotonic()
    ahora = (opts.now or datetime.now(SKOPJE_TZ)).astimezone(SKOPJE_TZ)
    ahora_iso = _fmt_iso(ahora)
    assert ahora_iso is not None

    max_min = opts.max_minutes
    if max_min is None:
        env_raw = os.environ.get("SCRAPE_MAX_MINUTES", "").strip()
        if env_raw:
            try:
                v = float(env_raw)
                if v > 0:
                    max_min = v
            except ValueError:
                pass
    force_check = opts.force_schedule_check or (
        os.environ.get("FORCE_SCHEDULE_CHECK", "false").strip().lower() in ("true", "1", "yes")
    )

    comp_ranges = opts.id_ranges_override if opts.id_ranges_override is not None else leer_rangos_ids(opts.rangos_path)
    if not comp_ranges:
        raise ValueError("No hay rangos válidos para scrapear")

    exclusiones = leer_exclusiones(opts.cancelled_path, opts.official_path)
    official_lookup = leer_official_results_lookup(opts.official_path)

    raw_store = RawPagesStore(opts.raw_pages_db) if (opts.raw_pages_db and not opts.dry_run) else None
    owns_client = http_client is None
    client = http_client or FFMHttpClient(raw_pages=raw_store)

    summary = ScrapeSummary(run_id=None)

    try:
        with Database(opts.db_path, read_only=opts.dry_run) as db:
            if not opts.dry_run:
                db.init_schema()

            # Load current cache & tracking into memory (fast: ~0.4s for 3,947 matches)
            cache: dict[str, dict[str, Any]] = {
                m["id_partido"]: m for m in db.iter_matches(order_by_cache_ord=True)
            }
            tracking_by_id: dict[str, dict[str, Any]] = {t["id_partido"]: t for t in db.iter_tracking()}
            cache_ids: set[str] = set(cache.keys())

            # 1. Dynamic exclusions from withdrawn-team rules
            ids_excl_dyn: set[str] = set()
            if exclusiones.reglas:
                for mid, entry in cache.items():
                    pi = entry.get("partido_info")
                    if not pi:
                        continue
                    perm_sin_temp = leer_flag_partido(pi, "es_cancelado") or leer_flag_partido(
                        pi, "es_resultado_oficial"
                    )
                    if buscar_regla_retirado(
                        pi.get("local"),
                        pi.get("visitante"),
                        pi.get("competicion_nombre"),
                        pi.get("competicion_temporada"),
                        None,
                        pi.get("jornada"),
                        exclusiones.reglas,
                        permitir_sin_temporada=perm_sin_temp,
                    ):
                        ids_excl_dyn.add(mid)

            ids_excl_all = exclusiones.ids | ids_excl_dyn

            # 2. Retroactive detection (normal -> excluded, or excluded -> normal)
            ids_retro_fwd = {
                mid
                for mid in (cache_ids & ids_excl_all)
                if not leer_flag_partido(cache[mid].get("partido_info"), "es_resultado_oficial")
                and not leer_flag_partido(cache[mid].get("partido_info"), "es_cancelado")
            }
            ids_retro_rev = {
                mid
                for mid in (cache_ids - ids_excl_all)
                if leer_flag_partido(cache[mid].get("partido_info"), "es_resultado_oficial")
                or leer_flag_partido(cache[mid].get("partido_info"), "es_cancelado")
            }
            ids_retro_all = sorted(ids_retro_fwd | ids_retro_rev)
            if opts.id_ranges_override is not None:
                scoped_ids = {str(i) for r in comp_ranges for i in r.ids}
                ids_retro_all = [mid for mid in ids_retro_all if mid in scoped_ids]
            summary.retroactive_ids = ids_retro_all

            if ids_retro_all:
                cache_ids -= set(ids_retro_all)
                for mid in ids_retro_all:
                    tracking_by_id.pop(mid, None)
                    if not opts.dry_run:
                        with db.conn:
                            db.conn.execute("DELETE FROM tracking WHERE id_partido = ?", (int(mid),))

            exclusiones.ids |= ids_excl_dyn

            # 3. Sanitize definitive cached entries whose tracking is not Archived
            for mid, tr in list(tracking_by_id.items()):
                if tr.get("estado") != "Archived" and mid in cache_ids and entrada_cache_es_definitiva(cache[mid]):
                    tr["estado"] = "Archived"
                    if not opts.dry_run:
                        db.upsert_tracking(tr)

            # 4. Legacy migration: cache IDs missing from tracking
            for mid in sorted(cache_ids - set(tracking_by_id.keys())):
                entry = cache[mid]
                if entrada_cache_es_definitiva(entry):
                    tr_row = {
                        "id_partido": mid,
                        "estado": "Archived",
                        "fecha_partido": None,
                        "ultima_consulta": ahora_iso,
                        "intentos_izvestaj": 0,
                        "tiene_datos_completos": True,
                        "competicion_nombre": None,
                        "competicion_temporada": None,
                        "fecha_str": None,
                        "hora_str": None,
                        "estadio": None,
                        "jornada": None,
                    }
                else:
                    pi = entry.get("partido_info") or {}
                    f_s = normalizar_texto_cmp(pi.get("fecha"))
                    h_s = normalizar_hora_cmp(pi.get("hora"))
                    fp_dt: datetime | None = None
                    if f_s and h_s:
                        try:
                            fp_dt = datetime.strptime(f"{f_s} {h_s}", "%d.%m.%Y %H:%M").replace(tzinfo=SKOPJE_TZ)
                        except ValueError:
                            fp_dt = None
                    elif f_s:
                        try:
                            fp_dt = datetime.strptime(f"{f_s} 15:00", "%d.%m.%Y %H:%M").replace(tzinfo=SKOPJE_TZ)
                        except ValueError:
                            fp_dt = None
                    tr_row = {
                        "id_partido": mid,
                        "estado": "Scheduled" if (f_s or h_s) else "Unscheduled",
                        "fecha_partido": _fmt_iso(fp_dt),
                        "ultima_consulta": None,
                        "intentos_izvestaj": 0,
                        "tiene_datos_completos": False,
                        "competicion_nombre": normalizar_texto_cmp(pi.get("competicion_nombre")),
                        "competicion_temporada": normalizar_texto_cmp(pi.get("competicion_temporada")),
                        "fecha_str": f_s,
                        "hora_str": h_s,
                        "estadio": normalizar_texto_cmp(pi.get("estadio")),
                        "jornada": normalizar_texto_cmp(pi.get("jornada")),
                    }
                tracking_by_id[mid] = tr_row
                if not opts.dry_run:
                    db.upsert_tracking(tr_row)

            # Create scrape_runs audit row
            run_id: int | None = None
            if not opts.dry_run:
                with db.conn:
                    cur = db.conn.execute(
                        "INSERT INTO scrape_runs(started_at, trigger, git_sha, max_minutes) VALUES (?, ?, ?, ?)",
                        (ahora_iso, opts.trigger, opts.git_sha, max_min),
                    )
                    run_id = int(cur.lastrowid) if cur.lastrowid is not None else None
            summary.run_id = run_id

            # Precompute archived round keys (O(1) lookup, updated on new Archived)
            arch_round_keys = build_archived_round_keys(tracking_by_id)

            # Helper for atomic match+tracking persistence + change log
            ids_modificados_sesion: list[str] = []
            ids_mod_set: set[str] = set()

            def _record_modified(mid: str) -> None:
                if mid not in ids_mod_set:
                    ids_mod_set.add(mid)
                    ids_modificados_sesion.append(mid)

            def _save_tracking(
                mid: str,
                estado: str,
                fecha_partido: datetime | None,
                intentos: int,
                tiene_datos: bool,
                comp_nombre: str | None,
                comp_temp: str | None,
                *,
                fecha_str: str | None = None,
                hora_str: str | None = None,
                estadio: str | None = None,
                jornada: str | None = None,
            ) -> dict[str, Any]:
                old_state = tracking_by_id.get(mid, {}).get("estado")
                row = {
                    "id_partido": mid,
                    "estado": estado,
                    "fecha_partido": _fmt_iso(fecha_partido),
                    "ultima_consulta": ahora_iso,
                    "intentos_izvestaj": int(intentos),
                    "tiene_datos_completos": bool(tiene_datos),
                    "competicion_nombre": comp_nombre,
                    "competicion_temporada": comp_temp,
                    "fecha_str": normalizar_texto_cmp(fecha_str),
                    "hora_str": normalizar_hora_cmp(hora_str),
                    "estadio": normalizar_texto_cmp(estadio),
                    "jornada": normalizar_texto_cmp(jornada),
                }
                tracking_by_id[mid] = row
                if estado == "Archived" and tiene_datos:
                    k = construir_clave_jornada_comp(comp_nombre, comp_temp, jornada)
                    if k is not None:
                        arch_round_keys.add(k)
                if not opts.dry_run:
                    with db.conn:
                        db.upsert_tracking_in_tx(row)
                        if run_id is not None and old_state != estado:
                            db.conn.execute(
                                "INSERT INTO match_change_log(id_partido, run_id, kind, field, old_value, new_value, at) "
                                "VALUES (?, ?, 'state_changed', 'estado', ?, ?, ?)",
                                (int(mid), run_id, old_state, estado, ahora_iso),
                            )
                return row

            def _save_match_and_tracking(
                mid: str,
                record: dict[str, Any],
                *,
                change_kind: str,
                tracking_kwargs: dict[str, Any],
            ) -> None:
                cache[mid] = record
                cache_ids.add(mid)
                summary.matches_processed += 1
                _record_modified(mid)
                if not opts.dry_run:
                    with db.conn:
                        changed, _ = db.upsert_match_in_tx(record, run_id=run_id, updated_at=ahora_iso)
                        if run_id is not None and changed:
                            db.conn.execute(
                                "INSERT INTO match_change_log(id_partido, run_id, kind, at) VALUES (?, ?, ?, ?)",
                                (int(mid), run_id, change_kind, ahora_iso),
                            )
                _save_tracking(mid, **tracking_kwargs)

            def _time_limit_hit() -> bool:
                if max_min is None:
                    return False
                return (time.monotonic() - t0) / 60.0 >= max_min

            # Lazy session ss_token (acquired only when first non-skip request happens, matching R fallback)
            ss_token_sesion: str | None = None
            token_attempted = False

            def _ensure_session_token() -> str | None:
                nonlocal ss_token_sesion, token_attempted
                if token_attempted:
                    return ss_token_sesion
                token_attempted = True
                if opts.dry_run:
                    return None
                first_ids = list(comp_ranges[0].ids)
                if not first_ids:
                    return None
                probes = list(dict.fromkeys([first_ids[0], first_ids[len(first_ids) // 2], first_ids[-1]]))
                for pid in probes:
                    tok = obtener_ss_token(client, pid)
                    if tok:
                        ss_token_sesion = tok
                        break
                return ss_token_sesion

            def _fetch_najava_parsed(id_chr: str, *, consultar_delegiranje: bool = True) -> dict[str, Any] | None:
                html_text = client.fetch_najava(id_chr)
                if html_text is None:
                    return None
                tok = _ensure_session_token() if consultar_delegiranje else None

                def _del_fetcher(priorizar: bool, solo_sched: bool) -> list[dict[str, Any]] | None:
                    return get_delegiranje_data(
                        client,
                        id_chr,
                        tok,
                        priorizar_scheduled=priorizar,
                        solo_scheduled=solo_sched,
                    )

                try:
                    return parse_najava_html(
                        html_text,
                        id_chr,
                        consultar_delegiranje=consultar_delegiranje,
                        ahora=ahora,
                        delegiranje_fetcher=_del_fetcher,
                    )
                except Exception as exc:  # noqa: BLE001
                    logger.warning("Najava %s parse failed: %s", id_chr, exc)
                    return None

            hoy_skopje = ahora.date()
            limite_alcanzado = False

            # --- Main competition loop ---
            for comp in comp_ranges:
                if limite_alcanzado:
                    break
                consecutivos_vacios = 0
                consecutivos_sin_acta = 0
                consecutivos_no_programados = 0
                pendientes_ronda: dict[str, dict[str, Any]] = {}

                # Preload nearby scheduled rounds for sibling promotion
                rondas_programadas_comp: set[str] = set()
                for id_num in comp.ids:
                    id_c = str(id_num)
                    ent = cache.get(id_c)
                    if ent and leer_flag_partido(ent.get("partido_info"), "es_programado"):
                        pi_c = ent["partido_info"]
                        f_str = normalizar_texto_cmp(pi_c.get("fecha"))
                        h_str = normalizar_hora_cmp(pi_c.get("hora"))
                        f_d = parse_dmy_date(f_str)
                        cercana = (f_d is not None and f_d <= hoy_skopje + timedelta(days=21)) or (
                            f_d is None and h_str is not None
                        )
                        if cercana:
                            kr = construir_clave_jornada_comp(
                                pi_c.get("competicion_nombre"),
                                pi_c.get("competicion_temporada"),
                                pi_c.get("jornada"),
                            )
                            if kr is not None:
                                rondas_programadas_comp.add(kr)

                for id_num in comp.ids:
                    id_chr = str(id_num)
                    summary.ids_considered += 1

                    accion = decidir_accion(
                        id_chr,
                        tracking_by_id,
                        exclusiones.ids,
                        cache_ids,
                        ahora,
                        force_schedule_check=force_check,
                        archived_round_keys=arch_round_keys,
                    )

                    if accion != "skip" and _time_limit_hit():
                        limite_alcanzado = True
                        break

                    if accion == "skip":
                        # Backfill delegiranje if cached, non-scheduled, and delegation is NULL
                        ent = cache.get(id_chr)
                        if (
                            ent is not None
                            and ent.get("oficiales_delegacion") is None
                            and not leer_flag_partido(ent.get("partido_info"), "es_programado")
                        ):
                            if _time_limit_hit():
                                limite_alcanzado = True
                                break
                            if not opts.dry_run:
                                tok = _ensure_session_token()
                                del_data = get_delegiranje_data(client, id_chr, tok)
                                if del_data is not None and len(del_data) == 0:
                                    consecutivos_vacios += 1
                                    if consecutivos_vacios >= 15:
                                        break
                                elif del_data:
                                    consecutivos_vacios = 0
                                    consecutivos_sin_acta = 0
                                    consecutivos_no_programados = 0
                                    ent["oficiales_delegacion"] = del_data
                                    ent["delegation_state"] = "rows"
                                    with db.conn:
                                        db.upsert_match_in_tx(ent, run_id=run_id, updated_at=ahora_iso)
                                    summary.matches_processed += 1
                                    _record_modified(id_chr)
                            continue
                        consecutivos_vacios = 0
                        consecutivos_sin_acta = 0
                        consecutivos_no_programados = 0
                        summary.matches_skipped += 1
                        continue

                    if accion == "skip_scheduled_fresh":
                        consecutivos_vacios = 0
                        consecutivos_sin_acta = 0
                        consecutivos_no_programados = 0
                        summary.matches_skipped += 1
                        continue

                    if accion == "skip_unscheduled_fresh":
                        consecutivos_vacios = 0
                        consecutivos_no_programados += 1
                        summary.matches_skipped += 1
                        if consecutivos_no_programados >= MAX_CONSECUTIVOS_NO_PROGRAMADOS:
                            break
                        continue

                    if opts.dry_run:
                        logger.info("[dry-run] %s -> %s", id_chr, accion)
                        continue

                    # --- scrape_najava_only (excluded: official result or cancelled ID) ---
                    if accion == "scrape_najava_only":
                        naj_excl = _fetch_najava_parsed(id_chr, consultar_delegiranje=True)
                        naj_vacia = naj_excl is None or (
                            naj_excl.get("equipo_local_cyr") is None and naj_excl.get("equipo_visitante_cyr") is None
                        )
                        if naj_vacia:
                            consecutivos_vacios += 1
                            prev_int = int(tracking_by_id.get(id_chr, {}).get("intentos_izvestaj") or 0)
                            nxt_int = prev_int + 1
                            _save_tracking(
                                id_chr,
                                "Archived" if nxt_int >= 3 else "Live_Post",
                                None,
                                nxt_int,
                                False,
                                None,
                                None,
                            )
                            if consecutivos_vacios >= 7:
                                break
                            continue

                        consecutivos_vacios = 0
                        consecutivos_no_programados = 0
                        assert naj_excl is not None
                        is_off = id_chr in official_lookup
                        rec_excl = _build_najava_only_record(
                            id_chr,
                            naj_excl,
                            is_official=is_off,
                            official_scores=official_lookup.get(id_chr),
                        )
                        _save_match_and_tracking(
                            id_chr,
                            rec_excl,
                            change_kind="created",
                            tracking_kwargs={
                                "estado": "Archived",
                                "fecha_partido": naj_excl.get("fecha_hora_partido"),
                                "intentos": 0,
                                "tiene_datos": False,
                                "comp_nombre": naj_excl.get("competicion_najava"),
                                "comp_temp": naj_excl.get("competicion_season"),
                                "fecha_str": rec_excl["partido_info"].get("fecha"),
                                "hora_str": rec_excl["partido_info"].get("hora"),
                                "estadio": rec_excl["partido_info"].get("estadio"),
                                "jornada": rec_excl["partido_info"].get("jornada"),
                            },
                        )
                        continue

                    # --- PASO 1: najava ---
                    tr_prev = tracking_by_id.get(id_chr)
                    intentos_prev = int(tr_prev.get("intentos_izvestaj") or 0) if tr_prev else 0
                    fecha_p_prev = parse_skopje_iso(tr_prev.get("fecha_partido")) if tr_prev else None
                    najava: dict[str, Any] | None = None
                    comp_nombre_tr: str | None = None
                    comp_temp_tr: str | None = None

                    if accion in ("scrape_ambos", "scrape_programacion"):
                        consultar_del = (accion == "scrape_ambos") or (consecutivos_no_programados < 6)
                        najava = _fetch_najava_parsed(id_chr, consultar_delegiranje=consultar_del)
                        naj_vacia = najava is None or (
                            najava.get("equipo_local_cyr") is None and najava.get("equipo_visitante_cyr") is None
                        )
                        if naj_vacia:
                            consecutivos_vacios += 1
                            nxt_int = intentos_prev + 1
                            _save_tracking(
                                id_chr,
                                "Archived" if nxt_int >= 3 else "Live_Post",
                                None,
                                nxt_int,
                                False,
                                None,
                                None,
                            )
                            if consecutivos_vacios >= 7:
                                break
                            continue

                        consecutivos_vacios = 0
                        assert najava is not None
                        comp_nombre_tr = najava.get("competicion_najava")
                        comp_temp_tr = najava.get("competicion_season")
                        jornada_naj = najava.get("jornada")
                        fecha_hora_partido: datetime | None = najava.get("fecha_hora_partido")
                        fecha_str_naj = normalizar_texto_cmp(najava.get("fecha_str"))
                        hora_str_naj = normalizar_hora_cmp(najava.get("hora_str"))
                        estadio_naj = normalizar_texto_cmp(najava.get("estadio"))

                        # Mid-season withdrawn team check
                        if exclusiones.reglas and jornada_naj is not None:
                            regla = buscar_regla_retirado(
                                najava.get("equipo_local_cyr"),
                                najava.get("equipo_visitante_cyr"),
                                comp_nombre_tr,
                                comp_temp_tr,
                                najava.get("competicion_completa"),
                                jornada_naj,
                                exclusiones.reglas,
                            )
                            if regla is not None:
                                rec_w = _build_withdrawn_record(id_chr, najava)
                                consecutivos_no_programados = 0
                                _save_match_and_tracking(
                                    id_chr,
                                    rec_w,
                                    change_kind="created",
                                    tracking_kwargs={
                                        "estado": "Archived",
                                        "fecha_partido": fecha_hora_partido,
                                        "intentos": 0,
                                        "tiene_datos": False,
                                        "comp_nombre": comp_nombre_tr,
                                        "comp_temp": comp_temp_tr,
                                        "fecha_str": fecha_str_naj,
                                        "hora_str": hora_str_naj,
                                        "estadio": estadio_naj,
                                        "jornada": jornada_naj,
                                    },
                                )
                                continue

                        es_prog_activo = tiene_programacion_activa(najava, ahora)
                        es_temp_pasada = bool(comp_temp_tr) and not es_temporada_vigente_o_futura(comp_temp_tr, ahora)
                        fecha_ref_izv = fecha_hora_partido if fecha_hora_partido is not None else fecha_p_prev
                        ronda_iniciada = tr_prev is not None and jornada_tiene_archivados(tr_prev, arch_round_keys)
                        listo_para_izvestaj = (
                            es_temp_pasada
                            or (fecha_ref_izv is not None and ahora >= fecha_ref_izv + timedelta(minutes=120))
                            or (accion == "scrape_ambos" and fecha_ref_izv is None and ronda_iniciada)
                        )
                        if listo_para_izvestaj and accion == "scrape_programacion":
                            accion = "scrape_ambos"

                        if not listo_para_izvestaj:
                            entrada_ex = cache.get(id_chr)
                            era_nuevo = entrada_ex is None
                            estaba_prog = (not era_nuevo) and leer_flag_partido(
                                entrada_ex.get("partido_info"), "es_programado"
                            )
                            ya_def = entrada_cache_es_definitiva(entrada_ex)
                            en_temp_actual = es_temporada_vigente_o_futura(comp_temp_tr, ahora)

                            if not ya_def and es_prog_activo:
                                nuevo_reg = construir_registro_programado(id_chr, najava)
                                f_prev = compute_schedule_signature(entrada_ex) if entrada_ex else None
                                f_new = compute_schedule_signature(nuevo_reg)
                                if not _sigs_equal(f_prev, f_new):
                                    cache[id_chr] = nuevo_reg
                                    cache_ids.add(id_chr)
                                    summary.matches_processed += 1
                                    _record_modified(id_chr)
                                    with db.conn:
                                        db.upsert_match_in_tx(nuevo_reg, run_id=run_id, updated_at=ahora_iso)
                                        if run_id is not None:
                                            kind = "created" if f_prev is None else "schedule_changed"
                                            db.conn.execute(
                                                "INSERT INTO match_change_log(id_partido, run_id, kind, old_value, new_value, at) "
                                                "VALUES (?, ?, ?, ?, ?, ?)",
                                                (int(id_chr), run_id, kind, f_prev, f_new, ahora_iso),
                                            )
                                _save_tracking(
                                    id_chr,
                                    "Scheduled",
                                    fecha_hora_partido,
                                    0,
                                    False,
                                    comp_nombre_tr,
                                    comp_temp_tr,
                                    fecha_str=fecha_str_naj,
                                    hora_str=hora_str_naj,
                                    estadio=estadio_naj,
                                    jornada=jornada_naj,
                                )
                                f_d_ronda = parse_dmy_date(fecha_str_naj)
                                cercana = (f_d_ronda is not None and f_d_ronda <= hoy_skopje + timedelta(days=21)) or (
                                    f_d_ronda is None and hora_str_naj is not None
                                )
                                if cercana:
                                    kr = construir_clave_jornada_comp(comp_nombre_tr, comp_temp_tr, jornada_naj)
                                    if kr is not None:
                                        rondas_programadas_comp.add(kr)
                                consecutivos_no_programados = 0
                                continue

                            # Caso 2: Unscheduled
                            if not ya_def and (en_temp_actual or estaba_prog):
                                nuevo_reg = construir_registro_programado(id_chr, najava)
                                f_prev = compute_schedule_signature(entrada_ex) if entrada_ex else None
                                f_new = compute_schedule_signature(nuevo_reg)
                                if not _sigs_equal(f_prev, f_new):
                                    cache[id_chr] = nuevo_reg
                                    cache_ids.add(id_chr)
                                    summary.matches_processed += 1
                                    _record_modified(id_chr)
                                    with db.conn:
                                        db.upsert_match_in_tx(nuevo_reg, run_id=run_id, updated_at=ahora_iso)

                            pendientes_ronda[id_chr] = najava
                            _save_tracking(
                                id_chr,
                                "Unscheduled",
                                None,
                                0,
                                False,
                                comp_nombre_tr,
                                comp_temp_tr,
                                fecha_str=None,
                                hora_str=None,
                                estadio=estadio_naj,
                                jornada=jornada_naj,
                            )
                            if era_nuevo and en_temp_actual:
                                continue
                            consecutivos_no_programados += 1
                            if consecutivos_no_programados >= MAX_CONSECUTIVOS_NO_PROGRAMADOS:
                                break
                            continue

                    # --- PASO 2: izvestaj ---
                    if accion in ("scrape_ambos", "scrape_izvestaj"):
                        if najava is None:
                            comp_nombre_tr = tr_prev.get("competicion_nombre") if tr_prev else None
                            comp_temp_tr = tr_prev.get("competicion_temporada") if tr_prev else None
                            najava = _fetch_najava_parsed(id_chr, consultar_delegiranje=True)
                            if najava is not None:
                                comp_nombre_tr = najava.get("competicion_najava") or comp_nombre_tr
                                comp_temp_tr = najava.get("competicion_season") or comp_temp_tr

                        comp_info = {"competition_name": comp_nombre_tr, "season": comp_temp_tr}
                        fecha_ref_tr = (
                            najava["fecha_hora_partido"]
                            if (najava and najava.get("fecha_hora_partido") is not None)
                            else fecha_p_prev
                        )

                        izv_html = client.fetch_izvestaj(id_chr)
                        resultado: dict[str, Any] | None = None
                        if izv_html is not None:
                            tok = _ensure_session_token()
                            try:
                                resultado = parse_izvestaj_html(
                                    izv_html,
                                    id_chr,
                                    comp_info,
                                    delegacion_precargada=(najava.get("oficiales_delegacion") if najava else None),
                                    delegiranje_ya_consultado=bool(najava and najava.get("delegiranje_consultado")),
                                    delegiranje_fetcher=(
                                        lambda mid=id_chr, t=tok: get_delegiranje_data(client, mid, t)
                                    ),
                                )
                            except Exception as exc:  # noqa: BLE001
                                logger.warning("Izvestaj %s parse failed: %s", id_chr, exc)
                                resultado = None

                        if resultado is not None:
                            if najava is not None:
                                resultado = enriquecer_con_najava(resultado, najava)
                            tiene_datos = bool(resultado.get("alineacion_local")) or bool(
                                resultado.get("alineacion_visitante")
                            )
                            if tiene_datos:
                                resultado["partido_info"]["es_programado"] = False
                                resultado["partido_info"]["es_cancelado"] = False
                                consecutivos_sin_acta = 0
                                consecutivos_no_programados = 0
                                _save_match_and_tracking(
                                    id_chr,
                                    resultado,
                                    change_kind="result_published",
                                    tracking_kwargs={
                                        "estado": "Archived",
                                        "fecha_partido": fecha_ref_tr,
                                        "intentos": intentos_prev + 1,
                                        "tiene_datos": True,
                                        "comp_nombre": comp_info["competition_name"],
                                        "comp_temp": comp_info["season"],
                                        "fecha_str": resultado["partido_info"].get("fecha"),
                                        "hora_str": resultado["partido_info"].get("hora"),
                                        "estadio": resultado["partido_info"].get("estadio"),
                                        "jornada": resultado["partido_info"].get("jornada"),
                                    },
                                )
                                continue

                            # Izvestaj without lineups
                            es_past = bool(comp_info["season"]) and not es_temporada_vigente_o_futura(
                                comp_info["season"], ahora
                            )
                            if es_past:
                                _save_tracking(
                                    id_chr,
                                    "Archived",
                                    fecha_ref_tr,
                                    intentos_prev + 1,
                                    False,
                                    comp_info["competition_name"],
                                    comp_info["season"],
                                    fecha_str=najava.get("fecha_str") if najava else None,
                                    hora_str=najava.get("hora_str") if najava else None,
                                    estadio=najava.get("estadio") if najava else None,
                                    jornada=najava.get("jornada") if najava else None,
                                )
                                continue

                            entrada_ex = cache.get(id_chr)
                            if (
                                najava is not None
                                and not entrada_cache_es_definitiva(entrada_ex)
                                and (
                                    tiene_programacion_activa(najava, ahora)
                                    or (
                                        entrada_ex is not None
                                        and leer_flag_partido(entrada_ex.get("partido_info"), "es_programado")
                                    )
                                )
                            ):
                                nuevo_reg = construir_registro_programado(id_chr, najava)
                                f_prev = compute_schedule_signature(entrada_ex) if entrada_ex else None
                                f_new = compute_schedule_signature(nuevo_reg)
                                if not _sigs_equal(f_prev, f_new):
                                    cache[id_chr] = nuevo_reg
                                    cache_ids.add(id_chr)
                                    summary.matches_processed += 1
                                    _record_modified(id_chr)
                                    with db.conn:
                                        db.upsert_match_in_tx(nuevo_reg, run_id=run_id, updated_at=ahora_iso)

                            _save_tracking(
                                id_chr,
                                "Live_Post",
                                fecha_ref_tr,
                                intentos_prev + 1,
                                False,
                                comp_info["competition_name"],
                                comp_info["season"],
                                fecha_str=najava.get("fecha_str") if najava else None,
                                hora_str=najava.get("hora_str") if najava else None,
                                estadio=najava.get("estadio") if najava else None,
                                jornada=najava.get("jornada") if najava else None,
                            )
                            consecutivos_sin_acta += 1
                            if consecutivos_sin_acta >= 8:
                                break
                            continue

                        # resultado is None (not played / 404 / parse error)
                        es_past_null = bool(comp_temp_tr) and not es_temporada_vigente_o_futura(comp_temp_tr, ahora)
                        if es_past_null:
                            _save_tracking(
                                id_chr,
                                "Archived",
                                fecha_ref_tr,
                                intentos_prev + 1,
                                False,
                                comp_nombre_tr,
                                comp_temp_tr,
                                fecha_str=najava.get("fecha_str") if najava else None,
                                hora_str=najava.get("hora_str") if najava else None,
                                estadio=najava.get("estadio") if najava else None,
                                jornada=najava.get("jornada") if najava else None,
                            )
                            continue

                        entrada_ex = cache.get(id_chr)
                        if (
                            najava is not None
                            and not entrada_cache_es_definitiva(entrada_ex)
                            and (
                                tiene_programacion_activa(najava, ahora)
                                or (
                                    entrada_ex is not None
                                    and leer_flag_partido(entrada_ex.get("partido_info"), "es_programado")
                                )
                            )
                        ):
                            nuevo_reg = construir_registro_programado(id_chr, najava)
                            f_prev = compute_schedule_signature(entrada_ex) if entrada_ex else None
                            f_new = compute_schedule_signature(nuevo_reg)
                            if not _sigs_equal(f_prev, f_new):
                                cache[id_chr] = nuevo_reg
                                cache_ids.add(id_chr)
                                summary.matches_processed += 1
                                _record_modified(id_chr)
                                with db.conn:
                                    db.upsert_match_in_tx(nuevo_reg, run_id=run_id, updated_at=ahora_iso)

                        if fecha_ref_tr is None and najava is not None and not tiene_programacion_activa(najava, ahora):
                            _save_tracking(
                                id_chr,
                                "Unscheduled",
                                None,
                                0,
                                False,
                                comp_nombre_tr,
                                comp_temp_tr,
                                fecha_str=None,
                                hora_str=None,
                                estadio=najava.get("estadio"),
                                jornada=najava.get("jornada"),
                            )
                            consecutivos_no_programados += 1
                            if consecutivos_no_programados >= MAX_CONSECUTIVOS_NO_PROGRAMADOS:
                                break
                            continue

                        _save_tracking(
                            id_chr,
                            "Live_Post",
                            fecha_ref_tr,
                            intentos_prev + 1,
                            False,
                            comp_nombre_tr,
                            comp_temp_tr,
                            fecha_str=najava.get("fecha_str") if najava else None,
                            hora_str=najava.get("hora_str") if najava else None,
                            estadio=najava.get("estadio") if najava else None,
                            jornada=najava.get("jornada") if najava else None,
                        )
                        consecutivos_sin_acta += 1
                        if consecutivos_sin_acta >= 8:
                            break
                        continue

                # Sibling promotion after each competition
                if pendientes_ronda and rondas_programadas_comp and not opts.dry_run:
                    for id_p, naj_p in pendientes_ronda.items():
                        jor_p = naj_p.get("jornada")
                        clave_p = construir_clave_jornada_comp(
                            naj_p.get("competicion_najava"), naj_p.get("competicion_season"), jor_p
                        )
                        if clave_p is not None and clave_p in rondas_programadas_comp:
                            ent_p = cache.get(id_p)
                            if not entrada_cache_es_definitiva(ent_p):
                                nuevo_reg = construir_registro_programado(id_p, naj_p)
                                f_prev = compute_schedule_signature(ent_p) if ent_p else None
                                f_new = compute_schedule_signature(nuevo_reg)
                                if not _sigs_equal(f_prev, f_new):
                                    cache[id_p] = nuevo_reg
                                    cache_ids.add(id_p)
                                    summary.matches_processed += 1
                                    _record_modified(id_p)
                                    with db.conn:
                                        db.upsert_match_in_tx(nuevo_reg, run_id=run_id, updated_at=ahora_iso)
                                _save_tracking(
                                    id_p,
                                    "Scheduled",
                                    None,
                                    0,
                                    False,
                                    naj_p.get("competicion_najava"),
                                    naj_p.get("competicion_season"),
                                    fecha_str=None,
                                    hora_str=None,
                                    estadio=naj_p.get("estadio"),
                                    jornada=jor_p,
                                )

            # --- International (national team) matches ---
            if (
                not limite_alcanzado
                and opts.id_ranges_override is None
                and opts.int_matches_path.exists()
            ):

                def _inc_considered() -> None:
                    summary.ids_considered += 1

                def _inc_skipped() -> None:
                    summary.matches_skipped += 1

                def _inc_processed() -> None:
                    summary.matches_processed += 1

                limite_alcanzado = scrape_international_matches(
                    client=client,
                    db=db,
                    cache=cache,
                    cache_ids=cache_ids,
                    tracking_by_id=tracking_by_id,
                    ids_excl_all=ids_excl_all,
                    official_lookup=official_lookup,
                    int_matches_path=opts.int_matches_path,
                    int_comps_root=opts.int_matches_path.parent,
                    ahora=ahora,
                    ahora_iso=ahora_iso,
                    force_check=force_check,
                    dry_run=opts.dry_run,
                    run_id=run_id,
                    time_limit_hit=_time_limit_hit,
                    save_tracking=_save_tracking,
                    save_match_and_tracking=_save_match_and_tracking,
                    record_modified=_record_modified,
                    fetch_najava_parsed=_fetch_najava_parsed,
                    on_considered=_inc_considered,
                    on_skipped=_inc_skipped,
                    on_processed=_inc_processed,
                )

            todos_mod = list(dict.fromkeys([*ids_retro_all, *ids_modificados_sesion]))
            summary.modified_ids = todos_mod
            summary.hubo_cambios = summary.matches_processed > 0 or len(todos_mod) > 0
            summary.stopped_by_limit = limite_alcanzado
            summary.http_requests = len(client.request_log)
            summary.min_request_interval_s = client.min_inter_request_interval()
            summary.elapsed_s = round(time.monotonic() - t0, 3)

            if not opts.dry_run:
                if summary.hubo_cambios:
                    summary.db_generation = db.bump_generation()
                    with db.conn:
                        db.set_meta("last_data_change_at", ahora_iso)
                else:
                    summary.db_generation = int(db.get_meta("db_generation") or "0")
                if run_id is not None:
                    with db.conn:
                        db.conn.execute(
                            """
                            UPDATE scrape_runs
                            SET finished_at = ?, ids_considered = ?, http_requests = ?,
                                matches_changed = ?, stopped_by_limit = ?
                            WHERE run_id = ?
                            """,
                            (
                                _fmt_iso(datetime.now(SKOPJE_TZ)),
                                summary.ids_considered,
                                summary.http_requests,
                                len(todos_mod),
                                1 if limite_alcanzado else 0,
                                run_id,
                            ),
                        )
                        db.set_meta("last_run_id", str(run_id))
            else:
                summary.db_generation = int(db.get_meta("db_generation") or "0")

            # Tracking breakdown
            t_counts: dict[str, int] = {}
            for tr in tracking_by_id.values():
                st = str(tr.get("estado"))
                t_counts[st] = t_counts.get(st, 0) + 1
            summary.tracking_counts = dict(sorted(t_counts.items()))
    finally:
        if owns_client:
            client.close()
        if raw_store is not None:
            raw_store.close()

    return summary
