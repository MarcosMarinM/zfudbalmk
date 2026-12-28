"""SQLite repository for raw FFM match records and scraper tracking."""
from __future__ import annotations

import collections
import hashlib
import json
import re
import sqlite3
from collections.abc import Iterator
from datetime import datetime
from importlib import resources
from pathlib import Path
from typing import Any, Self
from zoneinfo import ZoneInfo

SKOPJE_TZ = ZoneInfo("Europe/Skopje")
SCHEMA_VERSION = 1

REFEREE_FIELDS: tuple[str, ...] = (
    "arbitro_principal_nombre",
    "arbitro_asist_1_nombre",
    "arbitro_asist_2_nombre",
    "arbitro_asist_4_nombre",
    "delegado_nombre",
    "kontrolor",
    "var_1_nombre",
    "var_2_nombre",
    "var_3_nombre",
)

_RE_WS = re.compile(r"\s+")


def _squish(x: Any) -> str | None:
    if x is None:
        return None
    s = _RE_WS.sub(" ", str(x)).strip()
    if not s or s.upper() == "NA":
        return None
    return s


def _norm_hora_cmp(x: Any) -> str | None:
    s = _squish(x)
    if s is None or s in ("00:00", "00:00:00"):
        return None
    return s


def _bool_to_int(v: bool | int | None) -> int | None:
    if v is None:
        return None
    return 1 if bool(v) else 0


def _int_to_bool(v: int | None) -> bool | None:
    if v is None:
        return None
    return bool(v)


def _r_bool_str(v: bool | None) -> str:
    return "TRUE" if v is True else "FALSE"


def compute_schedule_signature(record: dict[str, Any]) -> str:
    """Exact port of scrape.R::firma_programacion_partido (L766-788)."""
    pi = record["partido_info"]
    estadio_raw = record.get("estadio") if record.get("estadio") is not None else pi.get("estadio")
    estadio_val = _squish(estadio_raw) or ""

    deleg = record.get("oficiales_delegacion") or []
    pairs: set[tuple[str, str]] = set()
    for row in deleg:
        rol_raw = row.get("rol") if "rol" in row else row.get("role", "")
        nom_raw = row.get("nombre") if "nombre" in row else row.get("name", "")
        rol = _RE_WS.sub(" ", re.sub(r":$", "", str(rol_raw or ""))).strip()
        nom = _RE_WS.sub(" ", str(nom_raw or "")).strip()
        if nom:
            pairs.add((rol, nom))
    deleg_sig = "|".join(f"{r}={n}" for r, n in sorted(pairs))

    campos = [
        _r_bool_str(pi.get("es_programado")),
        _r_bool_str(pi.get("es_cancelado")),
        _r_bool_str(pi.get("es_resultado_oficial")),
        _squish(pi.get("competicion_nombre")) or "",
        _squish(pi.get("competicion_temporada")) or "",
        _squish(pi.get("jornada")) or "",
        _squish(pi.get("fecha")) or "",
        _norm_hora_cmp(pi.get("hora")) or "",
        _squish(pi.get("local")) or "",
        _squish(pi.get("visitante")) or "",
        estadio_val,
        deleg_sig,
    ]
    return "||".join(campos)


def canonical_record_for_hash(record: dict[str, Any]) -> dict[str, Any]:
    """Build deterministic canonical structure for SHA-256 payload hashing."""
    pi = record["partido_info"]
    pi_canon = {
        "id_partido": int(record["id_partido"]),
        "competicion_nombre": pi.get("competicion_nombre"),
        "competicion_temporada": pi.get("competicion_temporada"),
        "jornada": pi.get("jornada"),
        "fecha": pi.get("fecha"),
        "hora": pi.get("hora"),
        "local": pi.get("local"),
        "visitante": pi.get("visitante"),
        "goles_local": pi.get("goles_local"),
        "goles_visitante": pi.get("goles_visitante"),
        "penales_local": pi.get("penales_local"),
        "penales_visitante": pi.get("penales_visitante"),
        "es_resultado_oficial": pi.get("es_resultado_oficial"),
        "es_cancelado": pi.get("es_cancelado"),
        "es_programado": pi.get("es_programado"),
        "estadio": pi.get("estadio"),
    }
    for rf in REFEREE_FIELDS:
        pi_canon[rf] = pi.get(rf)

    top_refs = {rf: record.get(rf) for rf in REFEREE_FIELDS} if record["record_shape"] == "standard" else {}

    return {
        "id_partido": int(record["id_partido"]),
        "record_shape": record["record_shape"],
        "pi_ncols": int(record["pi_ncols"]),
        "delegation_state": record["delegation_state"],
        "shape_flags": record.get("shape_flags") or {},
        "partido_info": pi_canon,
        "estadio": record.get("estadio"),
        "entrenador_local": record.get("entrenador_local"),
        "entrenador_visitante": record.get("entrenador_visitante"),
        "top_referees": top_refs,
        "alineacion_local": record.get("alineacion_local") or [],
        "alineacion_visitante": record.get("alineacion_visitante") or [],
        "goles": record.get("goles") or [],
        "tarjetas": record.get("tarjetas") or [],
        "cambios_local": record.get("cambios_local") or [],
        "cambios_visitante": record.get("cambios_visitante") or [],
        "oficiales_delegacion": record.get("oficiales_delegacion") or [],
        "staff_local": record.get("staff_local") or [],
        "staff_visitante": record.get("staff_visitante") or [],
    }


def canonical_payload_hash(record: dict[str, Any]) -> str:
    canon = canonical_record_for_hash(record)
    raw = json.dumps(canon, ensure_ascii=False, sort_keys=True, separators=(",", ":")).encode("utf-8")
    return hashlib.sha256(raw).hexdigest()


class Database:
    """Thin, deterministic SQLite wrapper around data/zfudbalmk.sqlite."""

    def __init__(self, path: str | Path, *, read_only: bool = False) -> None:
        self.path = Path(path)
        self.read_only = read_only
        if not read_only:
            self.path.parent.mkdir(parents=True, exist_ok=True)
            self.conn = sqlite3.connect(str(self.path))
        else:
            uri = f"file:{self.path.resolve()}?mode=ro"
            self.conn = sqlite3.connect(uri, uri=True)
        self.conn.row_factory = sqlite3.Row
        self.conn.execute("PRAGMA foreign_keys = ON")
        if not read_only:
            self.conn.execute("PRAGMA journal_mode = WAL")
            self.conn.execute("PRAGMA synchronous = NORMAL")

    def close(self) -> None:
        self.conn.close()

    def __enter__(self) -> Self:
        return self

    def __exit__(self, *exc: object) -> None:
        self.close()

    def init_schema(self) -> None:
        sql = resources.files("zfudbalmk.db").joinpath("schema.sql").read_text(encoding="utf-8")
        self.conn.executescript(sql)
        self.conn.execute("PRAGMA foreign_keys = ON")
        if self.get_meta("schema_version") is None:
            self.set_meta("schema_version", str(SCHEMA_VERSION))
        if self.get_meta("db_generation") is None:
            self.set_meta("db_generation", "0")
        self.conn.commit()

    def get_meta(self, key: str) -> str | None:
        row = self.conn.execute("SELECT value FROM meta WHERE key = ?", (key,)).fetchone()
        return row["value"] if row else None

    def set_meta(self, key: str, value: str) -> None:
        self.conn.execute(
            "INSERT INTO meta(key, value) VALUES (?, ?) "
            "ON CONFLICT(key) DO UPDATE SET value = excluded.value",
            (key, value),
        )

    def bump_generation(self) -> int:
        with self.conn:
            cur = int(self.get_meta("db_generation") or "0")
            nxt = cur + 1
            self.set_meta("db_generation", str(nxt))
            return nxt

    def integrity_check(self) -> tuple[bool, list[str]]:
        errors: list[str] = []
        rows = self.conn.execute("PRAGMA integrity_check").fetchall()
        for r in rows:
            val = r[0]
            if val != "ok":
                errors.append(f"integrity_check: {val}")
        fk_rows = self.conn.execute("PRAGMA foreign_key_check").fetchall()
        for r in fk_rows:
            errors.append(f"foreign_key_check: {tuple(r)}")
        return (len(errors) == 0, errors)

    def _next_cache_ord(self) -> int:
        row = self.conn.execute("SELECT COALESCE(MAX(cache_ord), 0) FROM matches").fetchone()
        return int(row[0]) + 1

    def _next_track_ord(self) -> int:
        row = self.conn.execute("SELECT COALESCE(MAX(track_ord), 0) FROM tracking").fetchone()
        return int(row[0]) + 1

    def upsert_match_in_tx(
        self,
        record: dict[str, Any],
        *,
        cache_ord: int | None = None,
        run_id: int | None = None,
        updated_at: str | None = None,
    ) -> tuple[bool, str]:
        """Insert or update a match and its child rows inside the caller's transaction."""
        mid = int(record["id_partido"])
        pi = record["partido_info"]
        payload_hash = canonical_payload_hash(record)
        sched_sig = compute_schedule_signature(record)
        now_iso = updated_at or datetime.now(SKOPJE_TZ).isoformat(timespec="seconds")

        existing = self.conn.execute(
            "SELECT cache_ord, payload_hash, first_seen_run FROM matches WHERE id_partido = ?",
            (mid,),
        ).fetchone()

        if existing is not None and existing["payload_hash"] == payload_hash:
            return (False, payload_hash)

        eff_ord = cache_ord if cache_ord is not None else (
            int(existing["cache_ord"]) if existing is not None else self._next_cache_ord()
        )
        first_run = int(existing["first_seen_run"]) if (existing is not None and existing["first_seen_run"] is not None) else run_id
        shape_flags_json = json.dumps(record.get("shape_flags") or {}, ensure_ascii=False, sort_keys=True, separators=(",", ":"))

        self.conn.execute(
            """
            INSERT INTO matches (
              id_partido, cache_ord, record_shape, pi_ncols,
              competicion_nombre, competicion_temporada, jornada, fecha, hora,
              local, visitante, goles_local, goles_visitante, penales_local, penales_visitante,
              es_resultado_oficial, es_cancelado, es_programado,
              estadio_pi, estadio, entrenador_local, entrenador_visitante,
              delegation_state, shape_flags, schedule_signature, payload_hash,
              first_seen_run, last_changed_run, updated_at
            ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
            ON CONFLICT(id_partido) DO UPDATE SET
              cache_ord = excluded.cache_ord,
              record_shape = excluded.record_shape,
              pi_ncols = excluded.pi_ncols,
              competicion_nombre = excluded.competicion_nombre,
              competicion_temporada = excluded.competicion_temporada,
              jornada = excluded.jornada,
              fecha = excluded.fecha,
              hora = excluded.hora,
              local = excluded.local,
              visitante = excluded.visitante,
              goles_local = excluded.goles_local,
              goles_visitante = excluded.goles_visitante,
              penales_local = excluded.penales_local,
              penales_visitante = excluded.penales_visitante,
              es_resultado_oficial = excluded.es_resultado_oficial,
              es_cancelado = excluded.es_cancelado,
              es_programado = excluded.es_programado,
              estadio_pi = excluded.estadio_pi,
              estadio = excluded.estadio,
              entrenador_local = excluded.entrenador_local,
              entrenador_visitante = excluded.entrenador_visitante,
              delegation_state = excluded.delegation_state,
              shape_flags = excluded.shape_flags,
              schedule_signature = excluded.schedule_signature,
              payload_hash = excluded.payload_hash,
              last_changed_run = excluded.last_changed_run,
              updated_at = excluded.updated_at
            """,
            (
                mid,
                eff_ord,
                record["record_shape"],
                int(record["pi_ncols"]),
                pi.get("competicion_nombre"),
                pi.get("competicion_temporada"),
                pi.get("jornada"),
                pi.get("fecha"),
                pi.get("hora"),
                pi.get("local"),
                pi.get("visitante"),
                pi.get("goles_local"),
                pi.get("goles_visitante"),
                pi.get("penales_local"),
                pi.get("penales_visitante"),
                _bool_to_int(pi.get("es_resultado_oficial")),
                _bool_to_int(pi.get("es_cancelado")),
                _bool_to_int(pi.get("es_programado")),
                pi.get("estadio"),
                record.get("estadio"),
                record.get("entrenador_local"),
                record.get("entrenador_visitante"),
                record["delegation_state"],
                shape_flags_json,
                sched_sig,
                payload_hash,
                first_run,
                run_id,
                now_iso,
            ),
        )

        # Replace child tables cleanly
        for tbl in (
            "match_referees",
            "match_lineups",
            "match_goals",
            "match_cards",
            "match_substitutions",
            "match_delegation",
            "match_staff",
        ):
            self.conn.execute(f"DELETE FROM {tbl} WHERE id_partido = ?", (mid,))

        ref_rows: list[tuple[int, str, str, str]] = []
        for rf in REFEREE_FIELDS:
            v_pi = pi.get(rf)
            if v_pi is not None:
                ref_rows.append((mid, "pi", rf, v_pi))
            if record["record_shape"] == "standard":
                v_top = record.get(rf)
                if v_top is not None:
                    ref_rows.append((mid, "top", rf, v_top))
        if ref_rows:
            self.conn.executemany(
                "INSERT INTO match_referees(id_partido, layer, field, value) VALUES (?, ?, ?, ?)",
                ref_rows,
            )

        lineup_rows: list[tuple[Any, ...]] = []
        for side, key in (("L", "alineacion_local"), ("V", "alineacion_visitante")):
            for ord_idx, r in enumerate(record.get(key) or [], start=1):
                lineup_rows.append(
                    (
                        mid,
                        side,
                        ord_idx,
                        r.get("dorsal"),
                        r.get("nombre"),
                        r.get("nombre_latin"),
                        _bool_to_int(r.get("es_portera")),
                        _bool_to_int(r.get("es_capitana")),
                        r.get("tipo"),
                    )
                )
        if lineup_rows:
            self.conn.executemany(
                """
                INSERT INTO match_lineups(
                  id_partido, side, ord, dorsal, nombre, nombre_latin, es_portera, es_capitana, tipo
                ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)
                """,
                lineup_rows,
            )

        goal_rows = [
            (
                mid,
                ord_idx,
                r.get("jugadora"),
                r.get("equipo_jugadora"),
                r.get("equipo_acreditado"),
                r.get("minuto"),
                r.get("minuto_raw"),
                r.get("dorsal"),
                r.get("tipo"),
                r.get("evento_raw"),
            )
            for ord_idx, r in enumerate(record.get("goles") or [], start=1)
        ]
        if goal_rows:
            self.conn.executemany(
                """
                INSERT INTO match_goals(
                  id_partido, ord, jugadora, equipo_jugadora, equipo_acreditado,
                  minuto, minuto_raw, dorsal, tipo, evento_raw
                ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
                """,
                goal_rows,
            )

        card_rows = [
            (
                mid,
                ord_idx,
                r.get("jugadora"),
                r.get("equipo"),
                r.get("dorsal"),
                r.get("minuto"),
                r.get("minuto_raw"),
                r.get("tipo"),
                r.get("motivo"),
            )
            for ord_idx, r in enumerate(record.get("tarjetas") or [], start=1)
        ]
        if card_rows:
            self.conn.executemany(
                """
                INSERT INTO match_cards(
                  id_partido, ord, jugadora, equipo, dorsal, minuto, minuto_raw, tipo, motivo
                ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?)
                """,
                card_rows,
            )

        sub_rows: list[tuple[Any, ...]] = []
        for side, key in (("L", "cambios_local"), ("V", "cambios_visitante")):
            for ord_idx, r in enumerate(record.get(key) or [], start=1):
                sub_rows.append((mid, side, ord_idx, r.get("minuto"), r["texto"]))
        if sub_rows:
            self.conn.executemany(
                "INSERT INTO match_substitutions(id_partido, side, ord, minuto, texto) VALUES (?, ?, ?, ?, ?)",
                sub_rows,
            )

        deleg_rows = [
            (mid, ord_idx, r["rol"], r.get("nombre"))
            for ord_idx, r in enumerate(record.get("oficiales_delegacion") or [], start=1)
        ]
        if deleg_rows:
            self.conn.executemany(
                "INSERT INTO match_delegation(id_partido, ord, rol, nombre) VALUES (?, ?, ?, ?)",
                deleg_rows,
            )

        staff_rows: list[tuple[Any, ...]] = []
        for side, key in (("L", "staff_local"), ("V", "staff_visitante")):
            for ord_idx, r in enumerate(record.get(key) or [], start=1):
                staff_rows.append((mid, side, ord_idx, r.get("rol"), r.get("nombre")))
        if staff_rows:
            self.conn.executemany(
                "INSERT INTO match_staff(id_partido, side, ord, rol, nombre) VALUES (?, ?, ?, ?, ?)",
                staff_rows,
            )

        return (True, payload_hash)

    def upsert_match(
        self,
        record: dict[str, Any],
        *,
        cache_ord: int | None = None,
        run_id: int | None = None,
        updated_at: str | None = None,
    ) -> tuple[bool, str]:
        with self.conn:
            return self.upsert_match_in_tx(record, cache_ord=cache_ord, run_id=run_id, updated_at=updated_at)

    def upsert_tracking_in_tx(self, row: dict[str, Any], *, track_ord: int | None = None) -> None:
        mid = int(row["id_partido"])
        if track_ord is None:
            existing = self.conn.execute("SELECT track_ord FROM tracking WHERE id_partido = ?", (mid,)).fetchone()
            eff_ord = int(existing["track_ord"]) if existing is not None else self._next_track_ord()
        else:
            eff_ord = track_ord
        self.conn.execute(
            """
            INSERT INTO tracking (
              id_partido, track_ord, estado, fecha_partido, ultima_consulta,
              intentos_izvestaj, tiene_datos_completos,
              competicion_nombre, competicion_temporada, fecha_str, hora_str, estadio, jornada
            ) VALUES (?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?, ?)
            ON CONFLICT(id_partido) DO UPDATE SET
              track_ord = excluded.track_ord,
              estado = excluded.estado,
              fecha_partido = excluded.fecha_partido,
              ultima_consulta = excluded.ultima_consulta,
              intentos_izvestaj = excluded.intentos_izvestaj,
              tiene_datos_completos = excluded.tiene_datos_completos,
              competicion_nombre = excluded.competicion_nombre,
              competicion_temporada = excluded.competicion_temporada,
              fecha_str = excluded.fecha_str,
              hora_str = excluded.hora_str,
              estadio = excluded.estadio,
              jornada = excluded.jornada
            """,
            (
                mid,
                eff_ord,
                row["estado"],
                row.get("fecha_partido"),
                row.get("ultima_consulta"),
                int(row.get("intentos_izvestaj") or 0),
                1 if row.get("tiene_datos_completos") else 0,
                row.get("competicion_nombre"),
                row.get("competicion_temporada"),
                row.get("fecha_str"),
                row.get("hora_str"),
                row.get("estadio"),
                row.get("jornada"),
            ),
        )

    def upsert_tracking(self, row: dict[str, Any], *, track_ord: int | None = None) -> None:
        with self.conn:
            self.upsert_tracking_in_tx(row, track_ord=track_ord)

    def _assemble_match(
        self,
        m: sqlite3.Row,
        refs_pi: dict[str, str | None],
        refs_top: dict[str, str | None],
        lineups_l: list[dict[str, Any]],
        lineups_v: list[dict[str, Any]],
        goals: list[dict[str, Any]],
        cards: list[dict[str, Any]],
        subs_l: list[dict[str, Any]],
        subs_v: list[dict[str, Any]],
        deleg: list[dict[str, Any]],
        staff_l: list[dict[str, Any]],
        staff_v: list[dict[str, Any]],
    ) -> dict[str, Any]:
        mid = int(m["id_partido"])
        pi: dict[str, Any] = {
            "id_partido": str(mid),
            "competicion_nombre": m["competicion_nombre"],
            "competicion_temporada": m["competicion_temporada"],
            "jornada": m["jornada"],
            "fecha": m["fecha"],
            "hora": m["hora"],
            "local": m["local"],
            "visitante": m["visitante"],
            "goles_local": m["goles_local"],
            "goles_visitante": m["goles_visitante"],
            "penales_local": m["penales_local"],
            "penales_visitante": m["penales_visitante"],
            "es_resultado_oficial": _int_to_bool(m["es_resultado_oficial"]),
            "es_cancelado": _int_to_bool(m["es_cancelado"]),
            "es_programado": _int_to_bool(m["es_programado"]),
            "estadio": m["estadio_pi"],
        }
        for rf in REFEREE_FIELDS:
            pi[rf] = refs_pi.get(rf)

        rec: dict[str, Any] = {
            "id_partido": str(mid),
            "cache_ord": int(m["cache_ord"]),
            "record_shape": m["record_shape"],
            "pi_ncols": int(m["pi_ncols"]),
            "delegation_state": m["delegation_state"],
            "shape_flags": json.loads(m["shape_flags"] or "{}"),
            "partido_info": pi,
            "goles": goals,
            "tarjetas": cards,
            "alineacion_local": lineups_l,
            "alineacion_visitante": lineups_v,
            "oficiales_delegacion": deleg if m["delegation_state"] != "null" else None,
            "staff_local": staff_l,
            "staff_visitante": staff_v,
        }
        if m["record_shape"] == "standard":
            rec["cambios_local"] = subs_l
            rec["cambios_visitante"] = subs_v
            rec["estadio"] = m["estadio"]
            rec["entrenador_local"] = m["entrenador_local"]
            rec["entrenador_visitante"] = m["entrenador_visitante"]
            for rf in REFEREE_FIELDS:
                rec[rf] = refs_top.get(rf)
        return rec

    def iter_matches(self, *, order_by_cache_ord: bool = True) -> Iterator[dict[str, Any]]:
        """Stream all matches in exact cache_ord (or id_partido) order using bulk child loads."""
        order_col = "cache_ord" if order_by_cache_ord else "id_partido"
        matches_rows = self.conn.execute(f"SELECT * FROM matches ORDER BY {order_col}").fetchall()

        refs_pi: dict[int, dict[str, str | None]] = collections.defaultdict(dict)
        refs_top: dict[int, dict[str, str | None]] = collections.defaultdict(dict)
        for r in self.conn.execute("SELECT id_partido, layer, field, value FROM match_referees"):
            if r["layer"] == "pi":
                refs_pi[r["id_partido"]][r["field"]] = r["value"]
            else:
                refs_top[r["id_partido"]][r["field"]] = r["value"]

        lineups_l: dict[int, list[dict[str, Any]]] = collections.defaultdict(list)
        lineups_v: dict[int, list[dict[str, Any]]] = collections.defaultdict(list)
        for r in self.conn.execute(
            "SELECT id_partido, side, dorsal, nombre, nombre_latin, es_portera, es_capitana, tipo "
            "FROM match_lineups ORDER BY id_partido, side, ord"
        ):
            item = {
                "dorsal": r["dorsal"],
                "nombre": r["nombre"],
                "nombre_latin": r["nombre_latin"],
                "es_portera": _int_to_bool(r["es_portera"]),
                "es_capitana": _int_to_bool(r["es_capitana"]),
                "tipo": r["tipo"],
            }
            if r["side"] == "L":
                lineups_l[r["id_partido"]].append(item)
            else:
                lineups_v[r["id_partido"]].append(item)

        goals: dict[int, list[dict[str, Any]]] = collections.defaultdict(list)
        for r in self.conn.execute(
            "SELECT id_partido, jugadora, equipo_jugadora, equipo_acreditado, minuto, minuto_raw, dorsal, tipo, evento_raw "
            "FROM match_goals ORDER BY id_partido, ord"
        ):
            item = {
                "id_partido": str(r["id_partido"]),
                "jugadora": r["jugadora"],
                "equipo_jugadora": r["equipo_jugadora"],
                "equipo_acreditado": r["equipo_acreditado"],
                "minuto": r["minuto"],
                "dorsal": r["dorsal"],
                "tipo": r["tipo"],
            }
            if r["minuto_raw"] is not None:
                item["minuto_raw"] = r["minuto_raw"]
            if r["evento_raw"] is not None:
                item["evento_raw"] = r["evento_raw"]
            goals[r["id_partido"]].append(item)

        cards: dict[int, list[dict[str, Any]]] = collections.defaultdict(list)
        for r in self.conn.execute(
            "SELECT id_partido, jugadora, equipo, dorsal, minuto, minuto_raw, tipo, motivo "
            "FROM match_cards ORDER BY id_partido, ord"
        ):
            item = {
                "id_partido": str(r["id_partido"]),
                "jugadora": r["jugadora"],
                "equipo": r["equipo"],
                "dorsal": r["dorsal"],
                "minuto": r["minuto"],
                "tipo": r["tipo"],
                "motivo": r["motivo"],
            }
            if r["minuto_raw"] is not None:
                item["minuto_raw"] = r["minuto_raw"]
            cards[r["id_partido"]].append(item)

        subs_l: dict[int, list[dict[str, Any]]] = collections.defaultdict(list)
        subs_v: dict[int, list[dict[str, Any]]] = collections.defaultdict(list)
        for r in self.conn.execute(
            "SELECT id_partido, side, minuto, texto FROM match_substitutions ORDER BY id_partido, side, ord"
        ):
            item = {"minuto": r["minuto"], "texto": r["texto"]}
            if r["side"] == "L":
                subs_l[r["id_partido"]].append(item)
            else:
                subs_v[r["id_partido"]].append(item)

        deleg: dict[int, list[dict[str, Any]]] = collections.defaultdict(list)
        for r in self.conn.execute(
            "SELECT id_partido, rol, nombre FROM match_delegation ORDER BY id_partido, ord"
        ):
            deleg[r["id_partido"]].append({"rol": r["rol"], "nombre": r["nombre"]})

        staff_l: dict[int, list[dict[str, Any]]] = collections.defaultdict(list)
        staff_v: dict[int, list[dict[str, Any]]] = collections.defaultdict(list)
        for r in self.conn.execute(
            "SELECT id_partido, side, rol, nombre FROM match_staff ORDER BY id_partido, side, ord"
        ):
            item = {"rol": r["rol"], "nombre": r["nombre"]}
            if r["side"] == "L":
                staff_l[r["id_partido"]].append(item)
            else:
                staff_v[r["id_partido"]].append(item)

        for m in matches_rows:
            mid = int(m["id_partido"])
            yield self._assemble_match(
                m,
                refs_pi.get(mid, {}),
                refs_top.get(mid, {}),
                lineups_l.get(mid, []),
                lineups_v.get(mid, []),
                goals.get(mid, []),
                cards.get(mid, []),
                subs_l.get(mid, []),
                subs_v.get(mid, []),
                deleg.get(mid, []),
                staff_l.get(mid, []),
                staff_v.get(mid, []),
            )

    def get_match(self, id_partido: int) -> dict[str, Any] | None:
        m = self.conn.execute("SELECT * FROM matches WHERE id_partido = ?", (int(id_partido),)).fetchone()
        if m is None:
            return None
        mid = int(m["id_partido"])
        refs_pi: dict[str, str | None] = {}
        refs_top: dict[str, str | None] = {}
        for r in self.conn.execute(
            "SELECT layer, field, value FROM match_referees WHERE id_partido = ?", (mid,)
        ):
            (refs_pi if r["layer"] == "pi" else refs_top)[r["field"]] = r["value"]

        lineups_l, lineups_v = [], []
        for r in self.conn.execute(
            "SELECT side, dorsal, nombre, nombre_latin, es_portera, es_capitana, tipo "
            "FROM match_lineups WHERE id_partido = ? ORDER BY side, ord",
            (mid,),
        ):
            item = {
                "dorsal": r["dorsal"],
                "nombre": r["nombre"],
                "nombre_latin": r["nombre_latin"],
                "es_portera": _int_to_bool(r["es_portera"]),
                "es_capitana": _int_to_bool(r["es_capitana"]),
                "tipo": r["tipo"],
            }
            (lineups_l if r["side"] == "L" else lineups_v).append(item)

        goals = []
        for r in self.conn.execute(
            "SELECT jugadora, equipo_jugadora, equipo_acreditado, minuto, minuto_raw, dorsal, tipo, evento_raw "
            "FROM match_goals WHERE id_partido = ? ORDER BY ord",
            (mid,),
        ):
            item = {
                "id_partido": str(mid),
                "jugadora": r["jugadora"],
                "equipo_jugadora": r["equipo_jugadora"],
                "equipo_acreditado": r["equipo_acreditado"],
                "minuto": r["minuto"],
                "dorsal": r["dorsal"],
                "tipo": r["tipo"],
            }
            if r["minuto_raw"] is not None:
                item["minuto_raw"] = r["minuto_raw"]
            if r["evento_raw"] is not None:
                item["evento_raw"] = r["evento_raw"]
            goals.append(item)

        cards = []
        for r in self.conn.execute(
            "SELECT jugadora, equipo, dorsal, minuto, minuto_raw, tipo, motivo "
            "FROM match_cards WHERE id_partido = ? ORDER BY ord",
            (mid,),
        ):
            item = {
                "id_partido": str(mid),
                "jugadora": r["jugadora"],
                "equipo": r["equipo"],
                "dorsal": r["dorsal"],
                "minuto": r["minuto"],
                "tipo": r["tipo"],
                "motivo": r["motivo"],
            }
            if r["minuto_raw"] is not None:
                item["minuto_raw"] = r["minuto_raw"]
            cards.append(item)

        subs_l, subs_v = [], []
        for r in self.conn.execute(
            "SELECT side, minuto, texto FROM match_substitutions WHERE id_partido = ? ORDER BY side, ord",
            (mid,),
        ):
            (subs_l if r["side"] == "L" else subs_v).append({"minuto": r["minuto"], "texto": r["texto"]})

        deleg = [
            {"rol": r["rol"], "nombre": r["nombre"]}
            for r in self.conn.execute(
                "SELECT rol, nombre FROM match_delegation WHERE id_partido = ? ORDER BY ord", (mid,)
            )
        ]

        staff_l, staff_v = [], []
        for r in self.conn.execute(
            "SELECT side, rol, nombre FROM match_staff WHERE id_partido = ? ORDER BY side, ord", (mid,)
        ):
            (staff_l if r["side"] == "L" else staff_v).append({"rol": r["rol"], "nombre": r["nombre"]})

        return self._assemble_match(
            m, refs_pi, refs_top, lineups_l, lineups_v, goals, cards, subs_l, subs_v, deleg, staff_l, staff_v
        )

    def iter_tracking(self) -> Iterator[dict[str, Any]]:
        for r in self.conn.execute("SELECT * FROM tracking ORDER BY track_ord"):
            yield {
                "id_partido": str(r["id_partido"]),
                "track_ord": int(r["track_ord"]),
                "estado": r["estado"],
                "fecha_partido": r["fecha_partido"],
                "ultima_consulta": r["ultima_consulta"],
                "intentos_izvestaj": int(r["intentos_izvestaj"]),
                "tiene_datos_completos": bool(r["tiene_datos_completos"]),
                "competicion_nombre": r["competicion_nombre"],
                "competicion_temporada": r["competicion_temporada"],
                "fecha_str": r["fecha_str"],
                "hora_str": r["hora_str"],
                "estadio": r["estadio"],
                "jornada": r["jornada"],
            }

    def counts(self) -> dict[str, Any]:
        tables = (
            "matches",
            "match_referees",
            "match_lineups",
            "match_goals",
            "match_cards",
            "match_substitutions",
            "match_delegation",
            "match_staff",
            "tracking",
            "scrape_runs",
            "match_change_log",
        )
        out: dict[str, Any] = {
            t: int(self.conn.execute(f"SELECT COUNT(*) FROM {t}").fetchone()[0]) for t in tables
        }
        out["lineups_by_side"] = {
            r["side"]: int(r["n"])
            for r in self.conn.execute("SELECT side, COUNT(*) AS n FROM match_lineups GROUP BY side")
        }
        out["substitutions_by_side"] = {
            r["side"]: int(r["n"])
            for r in self.conn.execute("SELECT side, COUNT(*) AS n FROM match_substitutions GROUP BY side")
        }
        out["staff_by_side"] = {
            r["side"]: int(r["n"])
            for r in self.conn.execute("SELECT side, COUNT(*) AS n FROM match_staff GROUP BY side")
        }
        out["matches_by_shape"] = {
            r["record_shape"]: int(r["n"])
            for r in self.conn.execute("SELECT record_shape, COUNT(*) AS n FROM matches GROUP BY record_shape")
        }
        out["matches_by_pi_ncols"] = {
            str(r["pi_ncols"]): int(r["n"])
            for r in self.conn.execute("SELECT pi_ncols, COUNT(*) AS n FROM matches GROUP BY pi_ncols")
        }
        out["tracking_by_estado"] = {
            r["estado"]: int(r["n"])
            for r in self.conn.execute("SELECT estado, COUNT(*) AS n FROM tracking GROUP BY estado")
        }
        out["db_generation"] = int(self.get_meta("db_generation") or "0")
        return out
