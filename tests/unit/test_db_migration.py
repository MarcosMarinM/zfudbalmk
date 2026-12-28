"""Phase 1 tests: SQLite schema, RDS migration parity via rdata, round-trip, and snapshots."""
from __future__ import annotations

import math
from datetime import UTC, datetime
from pathlib import Path
from typing import Any

import numpy as np
import pandas as pd
import pytest
import rdata

from zfudbalmk.cli import export_db_to_jsonl, migrate_from_jsonl
from zfudbalmk.db import (
    REFEREE_FIELDS,
    Database,
    canonical_payload_hash,
    compute_schedule_signature,
    create_db_snapshot,
    restore_db_snapshot,
)

REPO_ROOT = Path(__file__).resolve().parents[2]
DB_PATH = REPO_ROOT / "data" / "zfudbalmk.sqlite"
ACTAS_RDS = REPO_ROOT / "actas_cache.rds"
TRACKING_RDS = REPO_ROOT / "tracking.rds"


def _clean_scalar(v: Any) -> Any:
    if v is None:
        return None
    if isinstance(v, (np.bool_, bool)):
        return bool(v)
    if isinstance(v, (np.integer, int)):
        # R NA_integer_ is -2147483648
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


def _df_rows(obj: Any, cols: list[str]) -> list[dict[str, Any]]:
    if obj is None or not isinstance(obj, pd.DataFrame) or len(obj) == 0:
        return []
    out: list[dict[str, Any]] = []
    present = [c for c in cols if c in obj.columns]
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


@pytest.mark.skipif(not DB_PATH.exists(), reason="data/zfudbalmk.sqlite not migrated yet")
def test_sqlite_integrity_and_exact_counts() -> None:
    with Database(DB_PATH, read_only=True) as db:
        ok, errs = db.integrity_check()
        assert ok, f"Integrity errors: {errs}"
        c = db.counts()

    assert c["matches"] == 3947
    assert c["matches_by_shape"] == {"standard": 3879, "withdrawn": 68}
    assert c["matches_by_pi_ncols"] == {"23": 2008, "24": 118, "25": 1821}
    assert c["match_lineups"] == 109533
    assert c["lineups_by_side"] == {"L": 56100, "V": 53433}
    assert c["match_goals"] == 18383
    assert c["match_cards"] == 4052
    assert c["match_substitutions"] == 14148
    assert c["substitutions_by_side"] == {"L": 7599, "V": 6549}
    assert c["match_delegation"] == 14505
    assert c["match_staff"] == 23316
    assert c["staff_by_side"] == {"L": 15116, "V": 8200}
    assert c["tracking"] == 4198
    assert c["tracking_by_estado"] == {
        "Archived": 3949,
        "Live_Post": 22,
        "Scheduled": 3,
        "Unscheduled": 224,
    }


@pytest.mark.skipif(
    not (DB_PATH.exists() and ACTAS_RDS.exists() and TRACKING_RDS.exists()),
    reason="RDS or SQLite missing",
)
def test_independent_rdata_crosscheck_all_matches_and_tracking() -> None:
    """Independent second reader: read RDS directly in Python via `rdata` and compare 100% against SQLite."""
    rds_cache = rdata.read_rds(ACTAS_RDS)
    rds_tracking = rdata.read_rds(TRACKING_RDS)

    assert isinstance(rds_cache, dict)
    assert len(rds_cache) == 3947

    with Database(DB_PATH, read_only=True) as db:
        db_matches = list(db.iter_matches(order_by_cache_ord=True))
        db_tracking = list(db.iter_tracking())

    # 1. Exact key order and length
    assert [m["id_partido"] for m in db_matches] == list(rds_cache.keys())

    # 2. Field-by-field comparison of EVERY match (all 3,947)
    pi_str_fields = (
        "id_partido", "competicion_nombre", "competicion_temporada",
        "jornada", "fecha", "hora", "local", "visitante", "estadio", *REFEREE_FIELDS,
    )
    pi_int_fields = ("goles_local", "goles_visitante", "penales_local", "penales_visitante")
    pi_bool_fields = ("es_resultado_oficial", "es_cancelado", "es_programado")

    for db_m in db_matches:
        mid = db_m["id_partido"]
        rx = rds_cache[mid]
        rpi = rx["partido_info"]
        dpi = db_m["partido_info"]

        assert db_m["pi_ncols"] == len(rpi.columns), f"{mid}: pi_ncols mismatch"
        assert db_m["record_shape"] == ("withdrawn" if "sustituciones" in rx else "standard")

        for f in pi_str_fields:
            expected = _clean_str(rpi[f].iloc[0]) if f in rpi.columns else None
            assert dpi[f] == expected, f"{mid} pi.{f}: {dpi[f]!r} != {expected!r}"
        for f in pi_int_fields:
            expected = _clean_int(rpi[f].iloc[0]) if f in rpi.columns else None
            assert dpi[f] == expected, f"{mid} pi.{f}: {dpi[f]!r} != {expected!r}"
        for f in pi_bool_fields:
            expected = _clean_bool(rpi[f].iloc[0]) if f in rpi.columns else None
            assert dpi[f] == expected, f"{mid} pi.{f}: {dpi[f]!r} != {expected!r}"

        assert db_m["alineacion_local"] == _df_rows(
            rx["alineacion_local"], ["dorsal", "nombre", "nombre_latin", "es_portera", "es_capitana", "tipo"]
        ), f"{mid}: alineacion_local mismatch"
        assert db_m["alineacion_visitante"] == _df_rows(
            rx["alineacion_visitante"], ["dorsal", "nombre", "nombre_latin", "es_portera", "es_capitana", "tipo"]
        ), f"{mid}: alineacion_visitante mismatch"
        assert db_m["goles"] == _df_rows(
            rx["goles"], ["id_partido", "jugadora", "equipo_jugadora", "equipo_acreditado", "minuto", "dorsal", "tipo"]
        ), f"{mid}: goles mismatch"
        assert db_m["tarjetas"] == _df_rows(
            rx["tarjetas"], ["id_partido", "jugadora", "equipo", "dorsal", "minuto", "tipo", "motivo"]
        ), f"{mid}: tarjetas mismatch"
        assert db_m["oficiales_delegacion"] == _df_rows(
            rx["oficiales_delegacion"], ["rol", "nombre"]
        ), f"{mid}: oficiales_delegacion mismatch"
        assert db_m["staff_local"] == _df_rows(rx["staff_local"], ["rol", "nombre"]), f"{mid}: staff_local mismatch"
        assert db_m["staff_visitante"] == _df_rows(rx["staff_visitante"], ["rol", "nombre"]), f"{mid}: staff_visitante mismatch"

        if db_m["record_shape"] == "standard":
            assert db_m["cambios_local"] == _df_rows(rx["cambios_local"], ["minuto", "texto"]), f"{mid}: cambios_local"
            assert db_m["cambios_visitante"] == _df_rows(rx["cambios_visitante"], ["minuto", "texto"]), f"{mid}: cambios_visitante"
            assert db_m["estadio"] == _clean_str(rx.get("estadio")), f"{mid}: top estadio"
            assert db_m["entrenador_local"] == _clean_str(rx.get("entrenador_local")), f"{mid}: entrenador_local"
            assert db_m["entrenador_visitante"] == _clean_str(rx.get("entrenador_visitante")), f"{mid}: entrenador_visitante"
            for rf in REFEREE_FIELDS:
                assert db_m[rf] == _clean_str(rx.get(rf)), f"{mid}: top {rf}"

    # 3. Field-by-field comparison of EVERY tracking row (all 4,198)
    assert len(db_tracking) == len(rds_tracking)
    for i, db_t in enumerate(db_tracking):
        assert db_t["id_partido"] == _clean_str(rds_tracking["id_partido"].iloc[i])
        assert db_t["estado"] == _clean_str(rds_tracking["estado"].iloc[i])
        assert db_t["intentos_izvestaj"] == _clean_int(rds_tracking["intentos_izvestaj"].iloc[i])
        assert db_t["tiene_datos_completos"] == _clean_bool(rds_tracking["tiene_datos_completos"].iloc[i])
        for col in ("competicion_nombre", "competicion_temporada", "fecha_str", "hora_str", "estadio", "jornada"):
            assert db_t[col] == _clean_str(rds_tracking[col].iloc[i]), f"tracking[{i}].{col}"
        for ts_col in ("fecha_partido", "ultima_consulta"):
            rv = rds_tracking[ts_col].iloc[i]
            dv = db_t[ts_col]
            if rv is None or (isinstance(rv, float) and math.isnan(rv)) or pd.isna(rv):
                assert dv is None, f"tracking[{i}].{ts_col} expected None, got {dv!r}"
            else:
                # rdata decodes POSIXct as float epoch seconds (UTC)
                r_epoch = float(rv)
                d_epoch = datetime.fromisoformat(dv).astimezone(UTC).timestamp()
                assert abs(d_epoch - r_epoch) < 1e-4, f"tracking[{i}].{ts_col}: {d_epoch} != {r_epoch}"


@pytest.mark.skipif(not DB_PATH.exists(), reason="data/zfudbalmk.sqlite not migrated yet")
def test_jsonl_roundtrip_and_snapshot_restore(tmp_path: Path) -> None:
    # 1. Export SQLite -> JSONL -> re-import into a fresh SQLite DB
    exp_dir = tmp_path / "exp"
    export_db_to_jsonl(DB_PATH, exp_dir)
    db2_path = tmp_path / "reimported.sqlite"
    migrate_from_jsonl(exp_dir / "matches.jsonl", exp_dir / "tracking.jsonl", db2_path)

    with Database(DB_PATH, read_only=True) as db1, Database(db2_path, read_only=True) as db2:
        assert db1.counts() == db2.counts()
        m1 = list(db1.iter_matches(order_by_cache_ord=True))
        m2 = list(db2.iter_matches(order_by_cache_ord=True))
        assert len(m1) == len(m2) == 3947
        for a, b in zip(m1, m2, strict=True):
            assert a == b
            assert canonical_payload_hash(a) == canonical_payload_hash(b)
            assert compute_schedule_signature(a) == compute_schedule_signature(b)
        assert list(db1.iter_tracking()) == list(db2.iter_tracking())

    # 2. Idempotent upsert check
    with Database(db2_path) as db2:
        sample = db2.get_match(1002364)
        assert sample is not None
        changed, h1 = db2.upsert_match(sample)
        assert changed is False
        sample["partido_info"]["hora"] = "19:30"
        changed2, h2 = db2.upsert_match(sample)
        assert changed2 is True
        assert h2 != h1
        assert db2.bump_generation() == 2

    # 3. Snapshot + restore + SHA/generation guards
    snap_tar = tmp_path / "db-cache.tar.gz"
    snap_meta = tmp_path / "db-cache.meta.json"
    meta = create_db_snapshot(db2_path, snap_tar, meta_out=snap_meta, run_id="test-run")
    assert meta["generation"] == 2

    restored = tmp_path / "restored.sqlite"
    res = restore_db_snapshot(snap_tar, restored, expected_sha256=meta["sha256"], min_generation=2)
    assert res["generation"] == 2

    with pytest.raises(ValueError, match="SHA-256 mismatch"):
        restore_db_snapshot(snap_tar, tmp_path / "bad.sqlite", expected_sha256="0" * 64)

    with pytest.raises(RuntimeError, match="older than required"):
        restore_db_snapshot(snap_tar, tmp_path / "stale.sqlite", min_generation=3)
