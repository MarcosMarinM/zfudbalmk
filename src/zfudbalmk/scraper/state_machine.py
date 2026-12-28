"""Pure scraper state machine and domain helpers matching scrape.R."""
from __future__ import annotations

import csv
import re
from dataclasses import dataclass, field
from datetime import date, datetime, timedelta
from pathlib import Path
from typing import Any
from zoneinfo import ZoneInfo

SKOPJE_TZ = ZoneInfo("Europe/Skopje")

RECHECK_SCHEDULED_NEAR_MINUTES = 150
RECHECK_SCHEDULED_MID_MINUTES = 720
RECHECK_SCHEDULED_FAR_BASE_HOURS = 48
RECHECK_SCHEDULED_FAR_JITTER_HOURS = 24
RECHECK_UNSCHEDULED_MINUTES = 360
VENTANA_AJAX_DELEGIRANJE_DIAS = 14
VENTANA_PASADO_PROGRAMACION_DIAS = 3
MAX_CONSECUTIVOS_NO_PROGRAMADOS = 12

_RE_WS = re.compile(r"\s+")
_RE_SEASON = re.compile(r"^(?:\d{2}|\d{4})/(?:\d{2})?(\d{2})$")
_RE_RULE_HAS_SEASON = re.compile(r"\d{2}/\d{2}|\d{4}/\d{2}")


@dataclass(frozen=True)
class IdRange:
    label: str
    start: int
    end: int

    @property
    def ids(self) -> range:
        return range(self.start, self.end + 1)


@dataclass(frozen=True)
class WithdrawnRule:
    club: str
    competicion: str
    jornada_inicio: int | None


@dataclass
class Exclusions:
    ids: set[str] = field(default_factory=set)
    reglas: list[WithdrawnRule] = field(default_factory=list)


def normalizar_texto_cmp(x: Any) -> str | None:
    if x is None:
        return None
    val = _RE_WS.sub(" ", str(x)).strip()
    if not val or val.upper() == "NA":
        return None
    return val


def normalizar_hora_cmp(x: Any) -> str | None:
    val = normalizar_texto_cmp(x)
    if val is None or val in ("00:00", "00:00:00"):
        return None
    return val


def normalizar_clave_regla(x: Any) -> str:
    if x is None:
        return ""
    v = _RE_WS.sub(" ", str(x)).strip().lower()
    v = v.replace("c", "\u0446").replace("\u0459", "\u043b\u0458").replace("\u045a", "\u043d\u0458")
    return v


def leer_flag_partido(pi: dict[str, Any] | None, col: str) -> bool:
    if not pi:
        return False
    return pi.get(col) is True


def entrada_cache_es_definitiva(entry: dict[str, Any] | None) -> bool:
    if not entry:
        return False
    pi = entry.get("partido_info")
    if not pi:
        return False
    if leer_flag_partido(pi, "es_cancelado") or leer_flag_partido(pi, "es_resultado_oficial"):
        return True
    if not leer_flag_partido(pi, "es_programado"):
        tiene_al = bool(entry.get("alineacion_local")) or bool(entry.get("alineacion_visitante"))
        tiene_gol = pi.get("goles_local") is not None or pi.get("goles_visitante") is not None
        if tiene_al or tiene_gol:
            return True
    return False


def buscar_regla_retirado(
    local_nm: str | None,
    visit_nm: str | None,
    comp_nombre: str | None,
    comp_temp: str | None,
    comp_completa: str | None,
    jornada_val: Any,
    reglas: list[WithdrawnRule],
    *,
    permitir_sin_temporada: bool = False,
) -> WithdrawnRule | None:
    if not reglas:
        return None
    try:
        j_match = int(str(jornada_val).strip()) if jornada_val is not None else None
    except ValueError:
        return None
    if j_match is None:
        return None

    loc_norm = normalizar_clave_regla(local_nm)
    vis_norm = normalizar_clave_regla(visit_nm)
    if not loc_norm and not vis_norm:
        return None

    cn_norm = normalizar_clave_regla(comp_nombre)
    ct_norm = normalizar_clave_regla(comp_temp)
    cc_norm = normalizar_clave_regla(comp_completa)
    comp_unida = _RE_WS.sub(" ", f"{cn_norm} {ct_norm}").strip()

    for regla in reglas:
        if regla.jornada_inicio is None or j_match < regla.jornada_inicio:
            continue
        r_comp = normalizar_clave_regla(regla.competicion)
        if not r_comp:
            continue
        regla_tiene_temp = bool(_RE_RULE_HAS_SEASON.search(r_comp))
        if regla_tiene_temp:
            comp_ok = (bool(comp_unida) and comp_unida == r_comp) or (bool(cc_norm) and cc_norm == r_comp)
        elif permitir_sin_temporada:
            comp_ok = (bool(cn_norm) and cn_norm == r_comp) or (bool(cc_norm) and r_comp in cc_norm)
        else:
            comp_ok = False
        if not comp_ok:
            continue

        r_club = normalizar_clave_regla(regla.club)
        if not r_club:
            continue
        club_ok = (bool(loc_norm) and (r_club in loc_norm or loc_norm in r_club)) or (
            bool(vis_norm) and (r_club in vis_norm or vis_norm in r_club)
        )
        if club_ok:
            return regla
    return None


def leer_rangos_ids(ruta: str | Path = "rangos_ids.txt") -> list[IdRange]:
    path = Path(ruta)
    if not path.exists():
        raise FileNotFoundError(f"No existe {path}")
    competiciones: list[IdRange] = []
    for raw in path.read_text(encoding="utf-8").splitlines():
        ln = raw.strip()
        if not ln or ln.startswith("#"):
            continue
        parts = ln.split(",")
        if len(parts) < 2:
            continue
        try:
            desde = int(parts[0].strip())
            hasta = int(parts[1].strip())
        except ValueError:
            continue
        if desde <= hasta:
            competiciones.append(IdRange(label=f"Rango_{desde}-{hasta}", start=desde, end=hasta))
    return competiciones


def leer_exclusiones(
    cancelled_path: str | Path = "cancelled_matches.txt",
    official_path: str | Path = "official_results.txt",
) -> Exclusions:
    ids_excl: set[str] = set()
    reglas: list[WithdrawnRule] = []

    cp = Path(cancelled_path)
    if cp.exists():
        for raw in cp.read_text(encoding="utf-8").splitlines():
            ln = raw.strip()
            if not ln or ln.startswith("#"):
                continue
            parts = ln.split(",")
            if len(parts) >= 3:
                try:
                    j_ini: int | None = int(parts[2].strip())
                except ValueError:
                    j_ini = None
                reglas.append(
                    WithdrawnRule(
                        club=parts[0].strip(),
                        competicion=parts[1].strip(),
                        jornada_inicio=j_ini,
                    )
                )
            elif len(parts) == 1 and parts[0]:
                ids_excl.add(parts[0])

    op = Path(official_path)
    if op.exists():
        with op.open("r", encoding="utf-8", newline="") as f:
            reader = csv.DictReader(f)
            for row in reader:
                mid = (row.get("id_partido") or "").strip()
                if mid:
                    ids_excl.add(mid)

    return Exclusions(ids=ids_excl, reglas=reglas)


def leer_official_results_lookup(
    official_path: str | Path = "official_results.txt",
) -> dict[str, tuple[int | None, int | None]]:
    out: dict[str, tuple[int | None, int | None]] = {}
    op = Path(official_path)
    if not op.exists():
        return out
    with op.open("r", encoding="utf-8", newline="") as f:
        reader = csv.DictReader(f)
        for row in reader:
            mid = (row.get("id_partido") or "").strip()
            if not mid or mid in out:
                continue
            gl_s = (row.get("goles_local") or "").strip()
            gv_s = (row.get("goles_visitante") or "").strip()
            try:
                gl: int | None = int(gl_s) if gl_s else None
            except ValueError:
                gl = None
            try:
                gv: int | None = int(gv_s) if gv_s else None
            except ValueError:
                gv = None
            out[mid] = (gl, gv)
    return out


def es_temporada_vigente_o_futura(season_str: str | None, ahora: datetime) -> bool:
    s = normalizar_texto_cmp(season_str)
    if s is None:
        return False
    m = _RE_SEASON.match(s)
    if not m:
        return False
    fin_anio_2d = int(m.group(1))
    ahora_sk = ahora.astimezone(SKOPJE_TZ)
    fin_temporada_actual = ((ahora_sk.year + 1) % 100) if ahora_sk.month >= 7 else (ahora_sk.year % 100)
    return fin_anio_2d >= fin_temporada_actual


def parse_dmy_date(fecha_s: str | None) -> date | None:
    if not fecha_s:
        return None
    try:
        return datetime.strptime(fecha_s.strip(), "%d.%m.%Y").date()
    except ValueError:
        return None


def parse_skopje_iso(ts: str | datetime | None) -> datetime | None:
    if ts is None:
        return None
    if isinstance(ts, datetime):
        return ts.astimezone(SKOPJE_TZ) if ts.tzinfo else ts.replace(tzinfo=SKOPJE_TZ)
    s = str(ts).strip()
    if not s:
        return None
    return datetime.fromisoformat(s).astimezone(SKOPJE_TZ)


def tiene_programacion_activa(najava: dict[str, Any] | None, ahora: datetime) -> bool:
    if not najava:
        return False
    if najava.get("equipo_local_cyr") is None and najava.get("equipo_visitante_cyr") is None:
        return False

    fecha_s = normalizar_texto_cmp(najava.get("fecha_str"))
    hora_s = normalizar_hora_cmp(najava.get("hora_str"))
    deleg = najava.get("oficiales_delegacion") or []
    tiene_oficiales = len(deleg) > 0 or normalizar_texto_cmp(najava.get("arbitro_principal_nombre")) is not None

    if fecha_s is not None:
        fecha_d = parse_dmy_date(fecha_s)
        hoy_skopje = ahora.astimezone(SKOPJE_TZ).date()
        return not (fecha_d is not None and fecha_d < hoy_skopje - timedelta(days=VENTANA_PASADO_PROGRAMACION_DIAS))

    return hora_s is not None or tiene_oficiales


def calcular_ttl_minutos(
    id_chr: str,
    estado: str | None,
    fecha_p: datetime | str | None,
    ahora: datetime,
) -> int:
    if estado == "Unscheduled":
        return RECHECK_UNSCHEDULED_MINUTES
    if estado == "Live_Post":
        return RECHECK_SCHEDULED_NEAR_MINUTES
    if estado == "Scheduled":
        fp_dt = parse_skopje_iso(fecha_p)
        if fp_dt is None:
            return RECHECK_SCHEDULED_NEAR_MINUTES
        fecha_d = fp_dt.astimezone(SKOPJE_TZ).date()
        hoy_skopje = ahora.astimezone(SKOPJE_TZ).date()
        dias_hasta = (fecha_d - hoy_skopje).days
        if dias_hasta <= 7:
            return RECHECK_SCHEDULED_NEAR_MINUTES
        if dias_hasta <= 21:
            return RECHECK_SCHEDULED_MID_MINUTES
        try:
            id_num = int(str(id_chr).strip())
            jitter_h = abs(id_num) % RECHECK_SCHEDULED_FAR_JITTER_HOURS
        except ValueError:
            jitter_h = 0
        return (RECHECK_SCHEDULED_FAR_BASE_HOURS + jitter_h) * 60
    return RECHECK_SCHEDULED_NEAR_MINUTES


def construir_clave_jornada_comp(
    comp_nombre: str | None,
    comp_temporada: str | None,
    jornada: str | None,
) -> str | None:
    cn = normalizar_texto_cmp(comp_nombre)
    ct = normalizar_texto_cmp(comp_temporada)
    j = normalizar_texto_cmp(jornada)
    if cn is None or j is None:
        return None
    return f"{cn.lower()}||{(ct.lower() if ct is not None else '')}||{j.lower()}"


def build_archived_round_keys(tracking_by_id: dict[str, dict[str, Any]]) -> set[str]:
    keys: set[str] = set()
    for row in tracking_by_id.values():
        if row.get("estado") == "Archived" and bool(row.get("tiene_datos_completos")):
            k = construir_clave_jornada_comp(
                row.get("competicion_nombre"),
                row.get("competicion_temporada"),
                row.get("jornada"),
            )
            if k is not None:
                keys.add(k)
    return keys


def jornada_tiene_archivados(
    row: dict[str, Any],
    archived_round_keys: set[str],
) -> bool:
    clave_obj = construir_clave_jornada_comp(
        row.get("competicion_nombre"),
        row.get("competicion_temporada"),
        row.get("jornada"),
    )
    return clave_obj is not None and clave_obj in archived_round_keys


def decidir_accion(
    id_chr: str,
    tracking_by_id: dict[str, dict[str, Any]],
    exclusiones_ids: set[str],
    cache_ids: set[str],
    ahora: datetime,
    *,
    force_schedule_check: bool = False,
    archived_round_keys: set[str] | None = None,
) -> str:
    """Exact port of scrape.R::decidir_accion (L1033-1100)."""
    # 1. Excluidos por ID directo
    if id_chr in exclusiones_ids:
        if id_chr in cache_ids:
            return "skip"
        return "scrape_najava_only"

    # 2. Ya en caché pero sin tracking
    if id_chr in cache_ids and id_chr not in tracking_by_id:
        return "skip"

    # 3. Consultar estado en tracking
    row = tracking_by_id.get(id_chr)
    if row is None:
        return "scrape_ambos"

    estado = row.get("estado")
    fecha_p = parse_skopje_iso(row.get("fecha_partido"))
    ultima_c = parse_skopje_iso(row.get("ultima_consulta"))
    ahora_sk = ahora.astimezone(SKOPJE_TZ)

    ttl_min = calcular_ttl_minutos(id_chr, estado, fecha_p, ahora_sk)
    ttl_vencido = (
        bool(force_schedule_check)
        or ultima_c is None
        or ahora_sk >= ultima_c + timedelta(minutes=ttl_min)
    )

    if estado == "Archived":
        return "skip"

    arch_keys = archived_round_keys if archived_round_keys is not None else build_archived_round_keys(tracking_by_id)

    if estado == "Scheduled":
        if fecha_p is not None and ahora_sk >= fecha_p + timedelta(minutes=120):
            return "scrape_ambos"
        if ttl_vencido:
            if fecha_p is None and jornada_tiene_archivados(row, arch_keys):
                return "scrape_ambos"
            return "scrape_programacion"
        return "skip_scheduled_fresh"

    if estado == "Unscheduled":
        en_cache = id_chr in cache_ids
        comp_temp_tr = row.get("competicion_temporada")
        if not en_cache and es_temporada_vigente_o_futura(comp_temp_tr, ahora_sk):
            return "scrape_programacion"
        if ttl_vencido:
            if jornada_tiene_archivados(row, arch_keys):
                return "scrape_ambos"
            return "scrape_programacion"
        return "skip_unscheduled_fresh"

    if estado == "Live_Post":
        if fecha_p is not None and ahora_sk > fecha_p + timedelta(hours=48) and not ttl_vencido:
            return "skip_scheduled_fresh"
        return "scrape_ambos"

    return "scrape_ambos"
