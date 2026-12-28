"""Pure-Python migration from R's actas_cache.rds + tracking.rds into SQLite via `rdata`.

Enables shadow CI runs and final cutover conversion on Linux runners without installing R.
"""

from __future__ import annotations

import math
import time
from datetime import UTC, datetime
from pathlib import Path
from typing import Any

from .repo import REFEREE_FIELDS, SKOPJE_TZ, Database


def _clean_scalar(v: Any) -> Any:
    import numpy as np
    import pandas as pd

    if v is None:
        return None
    if isinstance(v, (np.bool_, bool)):
        return bool(v)
    if isinstance(v, (np.integer, int)):
        iv = int(v)
        return None if iv == -2147483648 else iv
    if isinstance(v, (np.floating, float)):
        if math.isnan(v):
            return None
        return int(v) if float(v).is_integer() else float(v)
    if isinstance(v, np.ndarray):
        if v.size == 0:
            return None
        return _clean_scalar(v.flat[0])
    if pd.isna(v):
        return None
    return str(v)


def _clean_str(v: Any) -> str | None:
    s = _clean_scalar(v)
    return None if s is None else str(s)


def _clean_int(v: Any) -> int | None:
    val = _clean_scalar(v)
    return None if val is None else int(val)


def _clean_bool(v: Any) -> bool | None:
    import numpy as np

    if v is None:
        return None
    if isinstance(v, np.ndarray):
        if v.size == 0:
            return None
        v = v.flat[0]
    if isinstance(v, (np.integer, int)):
        iv = int(v)
        return None if iv == -2147483648 else bool(iv)
    if isinstance(v, (np.bool_, bool)):
        return bool(v)
    if isinstance(v, float) and math.isnan(v):
        return None
    return bool(v)


def _df_shape_tag(obj: Any) -> str:
    import pandas as pd

    if obj is None:
        return "null"
    if isinstance(obj, pd.DataFrame):
        if len(obj.columns) == 0:
            return "0x0"
        if len(obj) == 0:
            return f"0x{len(obj.columns)}"
        return "rows"
    return "null"


def _df_rows(obj: Any, cols: list[str]) -> list[dict[str, Any]]:
    import pandas as pd

    if obj is None or not isinstance(obj, pd.DataFrame) or len(obj) == 0:
        return []
    present = [c for c in cols if c in obj.columns]
    out: list[dict[str, Any]] = []
    for i in range(len(obj)):
        row: dict[str, Any] = {}
        for c in present:
            v = obj[c].iloc[i]
            if c in ("es_portera", "es_capitana"):
                row[c] = _clean_bool(v)
            elif c in ("dorsal", "minuto"):
                row[c] = _clean_int(v)
            else:
                row[c] = _clean_str(v)
        out.append(row)
    return out


def _fmt_posix_skopje(val: Any) -> str | None:
    import pandas as pd

    if val is None or (isinstance(val, float) and math.isnan(val)) or pd.isna(val):
        return None
    epoch = float(val)
    dt = datetime.fromtimestamp(epoch, tz=UTC).astimezone(SKOPJE_TZ)
    return dt.strftime("%Y-%m-%dT%H:%M:%S.%f%z")


def _rds_match_to_record(id_chr: str, x: dict[str, Any], cache_ord: int) -> dict[str, Any]:
    import pandas as pd

    pi = x["partido_info"]
    pi_cols = set(pi.columns) if isinstance(pi, pd.DataFrame) else set()
    rec_shape = "withdrawn" if "sustituciones" in x else "standard"
    pi_ncols = len(pi.columns) if isinstance(pi, pd.DataFrame) else 0

    def _pi_str(col: str) -> str | None:
        return _clean_str(pi[col].iloc[0]) if col in pi_cols and len(pi) > 0 else None

    def _pi_int(col: str) -> int | None:
        return _clean_int(pi[col].iloc[0]) if col in pi_cols and len(pi) > 0 else None

    def _pi_bool(col: str) -> bool | None:
        return _clean_bool(pi[col].iloc[0]) if col in pi_cols and len(pi) > 0 else None

    pi_dict: dict[str, Any] = {
        "id_partido": _pi_str("id_partido"),
        "competicion_nombre": _pi_str("competicion_nombre"),
        "competicion_temporada": _pi_str("competicion_temporada"),
        "jornada": _pi_str("jornada"),
        "fecha": _pi_str("fecha"),
        "hora": _pi_str("hora"),
        "local": _pi_str("local"),
        "visitante": _pi_str("visitante"),
        "goles_local": _pi_int("goles_local"),
        "goles_visitante": _pi_int("goles_visitante"),
        "penales_local": _pi_int("penales_local"),
        "penales_visitante": _pi_int("penales_visitante"),
        "es_resultado_oficial": _pi_bool("es_resultado_oficial"),
        "es_cancelado": _pi_bool("es_cancelado"),
        "es_programado": _pi_bool("es_programado"),
        "estadio": _pi_str("estadio"),
    }
    for rf in REFEREE_FIELDS:
        pi_dict[rf] = _pi_str(rf)

    deleg_obj = x.get("oficiales_delegacion")
    if deleg_obj is None:
        deleg_state = "null"
    elif isinstance(deleg_obj, pd.DataFrame) and len(deleg_obj) == 0:
        deleg_state = "empty"
    else:
        deleg_state = "rows"

    shape_flags: dict[str, str] = {}
    for tk in ("goles", "tarjetas", "alineacion_local", "alineacion_visitante", "staff_local", "staff_visitante"):
        if _df_shape_tag(x.get(tk)) == "0x0":
            shape_flags[tk] = "0x0"

    rec: dict[str, Any] = {
        "id_partido": str(id_chr),
        "cache_ord": cache_ord,
        "record_shape": rec_shape,
        "pi_ncols": pi_ncols,
        "delegation_state": deleg_state,
        "shape_flags": shape_flags,
        "partido_info": pi_dict,
        "goles": _df_rows(
            x.get("goles"),
            ["id_partido", "jugadora", "equipo_jugadora", "equipo_acreditado", "minuto", "dorsal", "tipo"],
        ),
        "tarjetas": _df_rows(
            x.get("tarjetas"),
            ["id_partido", "jugadora", "equipo", "dorsal", "minuto", "tipo", "motivo"],
        ),
        "alineacion_local": _df_rows(
            x.get("alineacion_local"),
            ["dorsal", "nombre", "nombre_latin", "es_portera", "es_capitana", "tipo"],
        ),
        "alineacion_visitante": _df_rows(
            x.get("alineacion_visitante"),
            ["dorsal", "nombre", "nombre_latin", "es_portera", "es_capitana", "tipo"],
        ),
        "oficiales_delegacion": (
            None if deleg_state == "null" else _df_rows(deleg_obj, ["rol", "nombre"])
        ),
        "staff_local": _df_rows(x.get("staff_local"), ["rol", "nombre"]),
        "staff_visitante": _df_rows(x.get("staff_visitante"), ["rol", "nombre"]),
    }

    if rec_shape == "standard":
        rec["cambios_local"] = _df_rows(x.get("cambios_local"), ["minuto", "texto"])
        rec["cambios_visitante"] = _df_rows(x.get("cambios_visitante"), ["minuto", "texto"])
        rec["estadio"] = _clean_str(x.get("estadio"))
        rec["entrenador_local"] = _clean_str(x.get("entrenador_local"))
        rec["entrenador_visitante"] = _clean_str(x.get("entrenador_visitante"))
        for rf in REFEREE_FIELDS:
            rec[rf] = _clean_str(x.get(rf))

    return rec


def migrate_from_rds_python(
    actas_rds: str | Path,
    tracking_rds: str | Path,
    out_db: str | Path,
    *,
    source_label: str | None = None,
) -> dict[str, Any]:
    """Import ``actas_cache.rds`` + ``tracking.rds`` directly into SQLite using ``rdata``."""
    try:
        import rdata
    except ImportError as exc:  # pragma: no cover
        raise RuntimeError(
            "Pure-Python RDS import requires optional dependency 'rdata'. "
            "Install with: pip install -e '.[rds]'"
        ) from exc

    t0 = time.perf_counter()
    actas_p = Path(actas_rds)
    tracking_p = Path(tracking_rds)
    out_p = Path(out_db)
    out_p.parent.mkdir(parents=True, exist_ok=True)
    if out_p.exists():
        out_p.unlink()
    for suffix in ("-wal", "-shm"):
        side = Path(str(out_p) + suffix)
        if side.exists():
            side.unlink()

    rds_cache = rdata.read_rds(actas_p)
    rds_tracking = rdata.read_rds(tracking_p)
    if not isinstance(rds_cache, dict):
        raise TypeError(f"Expected dict from {actas_p}, got {type(rds_cache).__name__}")

    now_iso = datetime.now(SKOPJE_TZ).isoformat(timespec="seconds")
    label = source_label or f"{actas_p.name}+{tracking_p.name} (rdata)"

    n_matches = 0
    n_tracking = 0
    with Database(out_p) as db:
        db.init_schema()
        with db.conn:
            for idx, (id_chr, x) in enumerate(rds_cache.items(), start=1):
                rec = _rds_match_to_record(str(id_chr), x, cache_ord=idx)
                db.upsert_match_in_tx(rec, cache_ord=idx, updated_at=now_iso)
                n_matches += 1

            for i in range(len(rds_tracking)):
                row = {
                    "id_partido": _clean_str(rds_tracking["id_partido"].iloc[i]),
                    "track_ord": i + 1,
                    "estado": _clean_str(rds_tracking["estado"].iloc[i]),
                    "fecha_partido": _fmt_posix_skopje(rds_tracking["fecha_partido"].iloc[i]),
                    "ultima_consulta": _fmt_posix_skopje(rds_tracking["ultima_consulta"].iloc[i]),
                    "intentos_izvestaj": _clean_int(rds_tracking["intentos_izvestaj"].iloc[i]),
                    "tiene_datos_completos": _clean_bool(rds_tracking["tiene_datos_completos"].iloc[i]),
                    "competicion_nombre": _clean_str(rds_tracking["competicion_nombre"].iloc[i]),
                    "competicion_temporada": _clean_str(rds_tracking["competicion_temporada"].iloc[i]),
                    "fecha_str": _clean_str(rds_tracking["fecha_str"].iloc[i]),
                    "hora_str": _clean_str(rds_tracking["hora_str"].iloc[i]),
                    "estadio": _clean_str(rds_tracking["estadio"].iloc[i]),
                    "jornada": _clean_str(rds_tracking["jornada"].iloc[i]),
                }
                db.upsert_tracking_in_tx(row, track_ord=i + 1)
                n_tracking += 1

            db.set_meta("migrated_from", label)
            db.set_meta("migrated_at", now_iso)
            db.set_meta("db_generation", "1")

        ok, errs = db.integrity_check()
        if not ok:
            raise RuntimeError(f"Migrated DB failed integrity_check: {errs}")
        counts = db.counts()

    elapsed = round(time.perf_counter() - t0, 3)
    return {
        "db_path": str(out_p),
        "db_bytes": out_p.stat().st_size,
        "elapsed_s": elapsed,
        "imported_matches": n_matches,
        "imported_tracking": n_tracking,
        "counts": counts,
    }
