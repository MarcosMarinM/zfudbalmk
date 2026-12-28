"""Phase 2 parser parity tests (Python vs scrape.R on real FFM fixtures) and runner tests."""
from __future__ import annotations

import json
import random
from datetime import datetime
from pathlib import Path
from typing import Any

import httpx
import pytest

from zfudbalmk.db import REFEREE_FIELDS, Database
from zfudbalmk.scraper.http import FFMHttpClient
from zfudbalmk.scraper.parsers.izvestaj import parse_izvestaj_html
from zfudbalmk.scraper.parsers.najava import (
    construir_registro_programado,
    enriquecer_con_najava,
    parse_najava_html,
)
from zfudbalmk.scraper.runner import ScrapeOptions, run_scrape
from zfudbalmk.scraper.state_machine import SKOPJE_TZ, IdRange

REPO_ROOT = Path(__file__).resolve().parents[2]
FIXTURES_DIR = REPO_ROOT / "golden" / "ffm_fixtures"
ORACLE_PATH = FIXTURES_DIR / "r_parser_oracle.json"
AHORA_FIXED = datetime.fromisoformat("2026-12-28T12:00:00+01:00").astimezone(SKOPJE_TZ)


def _strip_extra_r_cols(rows: list[dict[str, Any]], keep: tuple[str, ...]) -> list[dict[str, Any]]:
    return [{k: r.get(k) for k in keep} for r in rows]


def _normalize_match_for_r_compare(m: dict[str, Any] | None) -> dict[str, Any] | None:
    if m is None:
        return None
    pi = m["partido_info"]
    out: dict[str, Any] = {
        "partido_info": {
            "id_partido": str(pi["id_partido"]),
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
            **{rf: pi.get(rf) for rf in REFEREE_FIELDS},
        },
        "goles": _strip_extra_r_cols(
            m.get("goles") or [],
            ("id_partido", "jugadora", "equipo_jugadora", "equipo_acreditado", "minuto", "dorsal", "tipo"),
        ),
        "tarjetas": _strip_extra_r_cols(
            m.get("tarjetas") or [],
            ("id_partido", "jugadora", "equipo", "dorsal", "minuto", "tipo", "motivo"),
        ),
        "alineacion_local": _strip_extra_r_cols(
            m.get("alineacion_local") or [],
            ("dorsal", "nombre", "nombre_latin", "es_portera", "es_capitana", "tipo"),
        ),
        "alineacion_visitante": _strip_extra_r_cols(
            m.get("alineacion_visitante") or [],
            ("dorsal", "nombre", "nombre_latin", "es_portera", "es_capitana", "tipo"),
        ),
        "cambios_local": _strip_extra_r_cols(m.get("cambios_local") or [], ("minuto", "texto")),
        "cambios_visitante": _strip_extra_r_cols(m.get("cambios_visitante") or [], ("minuto", "texto")),
        "estadio": m.get("estadio"),
        "oficiales_delegacion": _strip_extra_r_cols(m.get("oficiales_delegacion") or [], ("rol", "nombre")),
        "staff_local": _strip_extra_r_cols(m.get("staff_local") or [], ("rol", "nombre")),
        "staff_visitante": _strip_extra_r_cols(m.get("staff_visitante") or [], ("rol", "nombre")),
        "entrenador_local": m.get("entrenador_local"),
        "entrenador_visitante": m.get("entrenador_visitante"),
        **{rf: m.get(rf) for rf in REFEREE_FIELDS},
    }
    return out


@pytest.mark.skipif(not ORACLE_PATH.exists(), reason="R parser oracle not generated yet")
def test_parser_parity_against_r_on_real_ffm_fixtures() -> None:
    oracle = json.loads(ORACLE_PATH.read_text(encoding="utf-8"))
    assert len(oracle) >= 15

    saw_minuto_raw = False
    saw_evento_raw = False

    for mid, exp in oracle.items():
        d = FIXTURES_DIR / mid
        deleg_json = json.loads((d / "delegiranje.json").read_text(encoding="utf-8"))
        deleg_rows: list[dict[str, Any]] = deleg_json["rows"]

        naj_p = d / "najava.html"
        izv_p = d / "izvestaj.html"

        # 1. Najava parity
        naj: dict[str, Any] | None = None
        if naj_p.exists():
            naj = parse_najava_html(
                naj_p.read_text(encoding="utf-8"),
                mid,
                consultar_delegiranje=True,
                ahora=AHORA_FIXED,
                delegiranje_fetcher=lambda _p, _s, rows=deleg_rows: rows,
            )

        exp_naj = exp["najava"]
        if exp_naj is None:
            assert naj is None, f"{mid}: expected None najava"
        elif exp_naj.get("empty"):
            assert naj is not None and naj.get("equipo_local_cyr") is None and naj.get("equipo_visitante_cyr") is None
        else:
            assert naj is not None
            # R's parsear_najava has a silent bug: when Стручен штаб has a team-col with 0 staff,
            # `staff %>% filter(rol == "head_coach")` throws on a 0x0 tibble inside try(silent=TRUE),
            # aborting before officials/delegiranje are parsed. Python handles empty staff cleanly.
            r_aborted_on_empty_staff = (
                not exp_naj["delegiranje_consultado"]
                and naj["delegiranje_consultado"]
                and (len(naj["staff_local"]) == 0 or len(naj["staff_visitante"]) == 0)
            )
            keys_to_check = [
                "equipo_local_cyr", "equipo_visitante_cyr", "competicion_najava", "competicion_season",
                "jugadoras_local", "jugadoras_visitante", "staff_local", "staff_visitante",
                "entrenador_local", "entrenador_visitante", "fecha_str", "hora_str",
                "tiene_hora_exacta", "estadio", "jornada", "competicion_completa",
            ]
            if not r_aborted_on_empty_staff:
                keys_to_check.extend(["oficiales_delegacion", "delegiranje_consultado", *REFEREE_FIELDS])
            for k in keys_to_check:
                assert naj.get(k) == exp_naj.get(k), f"{mid} najava.{k}: {naj.get(k)!r} != {exp_naj.get(k)!r}"
            got_fh = naj["fecha_hora_partido"].astimezone(SKOPJE_TZ).strftime("%Y-%m-%dT%H:%M:%S%z") if naj["fecha_hora_partido"] else None
            assert got_fh == exp_naj.get("fecha_hora_partido"), f"{mid} najava.fecha_hora_partido"

        # 2. Izvestaj parity (100% exact across ALL fixtures)
        cinfo = {
            "competition_name": naj.get("competicion_najava") if naj else None,
            "season": naj.get("competicion_season") if naj else None,
        }
        izv: dict[str, Any] | None = None
        izv_err: str | None = None
        if izv_p.exists():
            try:
                izv = parse_izvestaj_html(
                    izv_p.read_text(encoding="utf-8"),
                    mid,
                    cinfo,
                    delegacion_precargada=naj.get("oficiales_delegacion") if naj else None,
                    delegiranje_ya_consultado=bool(naj and naj.get("delegiranje_consultado")),
                    delegiranje_fetcher=lambda rows=deleg_rows: rows,
                )
            except ValueError as exc:
                izv_err = str(exc)

        exp_izv = exp["izvestaj"]
        if isinstance(exp_izv, dict) and "error" in exp_izv:
            assert izv_err is not None, f"{mid}: expected parse error like R ({exp_izv['error']})"
        elif exp_izv is None:
            assert izv is None, f"{mid}: expected None izvestaj"
        else:
            assert izv is not None and izv_err is None, f"{mid}: unexpected error {izv_err}"
            for g in izv.get("goles") or []:
                if g.get("minuto_raw"):
                    saw_minuto_raw = True
                if g.get("evento_raw") in ("goal", "penalty", "own_goal"):
                    saw_evento_raw = True
            assert _normalize_match_for_r_compare(izv) == _normalize_match_for_r_compare(exp_izv), (
                f"{mid}: izvestaj mismatch"
            )

        # 3. Enriched parity
        exp_enr = exp["enriched"]
        if exp_enr is None:
            assert izv is None or naj is None
        else:
            assert izv is not None and naj is not None
            enr = enriquecer_con_najava(izv, naj)
            a_enr = _normalize_match_for_r_compare(enr)
            b_enr = _normalize_match_for_r_compare(exp_enr)
            assert a_enr is not None and b_enr is not None
            if r_aborted_on_empty_staff:
                # Top-level referees are Latin in Python (from najava) vs Cyrillic in R (aborted najava)
                for rf in REFEREE_FIELDS:
                    a_enr.pop(rf, None)
                    b_enr.pop(rf, None)
            assert a_enr == b_enr, f"{mid}: enriched mismatch"

        # 4. Programado parity
        exp_prog = exp["programado"]
        if exp_prog is not None:
            assert naj is not None
            prog = construir_registro_programado(mid, naj)
            a_pr = _normalize_match_for_r_compare(prog)
            b_pr = _normalize_match_for_r_compare(exp_prog)
            assert a_pr is not None and b_pr is not None
            if r_aborted_on_empty_staff:
                for rf in REFEREE_FIELDS:
                    a_pr.pop(rf, None)
                    b_pr.pop(rf, None)
                    a_pr["partido_info"].pop(rf, None)
                    b_pr["partido_info"].pop(rf, None)
                a_pr.pop("oficiales_delegacion", None)
                b_pr.pop("oficiales_delegacion", None)
            assert a_pr == b_pr, f"{mid}: programado mismatch"

    assert saw_minuto_raw and saw_evento_raw, "Expected minuto_raw and evento_raw captured on goal events"


def test_runner_archived_skip_live_publish_and_sibling_promotion(tmp_path: Path) -> None:
    db_path = tmp_path / "test.sqlite"
    with Database(db_path) as db:
        db.init_schema()
        # Seed ID 1001 as already Archived -> must produce 0 HTTP requests
        db.upsert_tracking(
            {
                "id_partido": "1001",
                "estado": "Archived",
                "fecha_partido": "2026-10-01T14:00:00+02:00",
                "ultima_consulta": "2026-10-02T10:00:00+02:00",
                "intentos_izvestaj": 1,
                "tiene_datos_completos": True,
                "competicion_nombre": "Прва ЖФЛ",
                "competicion_temporada": "26/27",
                "fecha_str": "01.10.2026",
                "hora_str": "14:00",
                "estadio": "Стадион А",
                "jornada": "1",
            }
        )

    naj_scheduled = """
    <html><body>
      <div class="ffm-najava__team-home">ЖФК ЉУБОТЕН</div>
      <div class="ffm-najava__team-away">ЖФК КАМЕНИЦА САСА</div>
      <div class="ffm-najava__competition">Прва ЖФЛ 26/27</div>
      <div class="ffm-najava__meta"><span>5. коло</span><span>20.10.2026</span><span>14:00</span><span>📍 Градски</span></div>
    </body></html>
    """
    naj_sibling_unscheduled = """
    <html><body>
      <div class="ffm-najava__team-home">ЖФК ТИВЕРИЈА</div>
      <div class="ffm-najava__team-away">ЖФК ВАРДАР</div>
      <div class="ffm-najava__competition">Прва ЖФЛ 26/27</div>
      <div class="ffm-najava__meta"><span>5. коло</span><span>📍 Струмица</span></div>
    </body></html>
    """

    def handler(req: httpx.Request) -> httpx.Response:
        u = str(req.url)
        if "/delegiranje/" in u:
            return httpx.Response(200, text="ss: 'tok999'")
        if "admin-ajax.php" in u:
            return httpx.Response(200, json={"success": True, "data": ""})
        if "/najava/1002/" in u:
            return httpx.Response(200, text=naj_scheduled)
        if "/najava/1003/" in u:
            return httpx.Response(200, text=naj_sibling_unscheduled)
        return httpx.Response(404, text="not found")

    clock = [10.0]

    def fake_sleep(s: float) -> None:
        clock[0] += s

    transport = httpx.MockTransport(handler)
    with FFMHttpClient(
        min_delay=0.35,
        max_delay=0.5,
        sleep_fn=fake_sleep,
        monotonic_fn=lambda: clock[0],
        rng=random.Random(1),
        transport=transport,
    ) as client:
        summary = run_scrape(
            ScrapeOptions(
                db_path=db_path,
                cancelled_path=tmp_path / "none_c.txt",
                official_path=tmp_path / "none_o.txt",
                id_ranges_override=[IdRange("Rango_1001-1003", 1001, 1003)],
                now=datetime.fromisoformat("2026-10-15T12:00:00+02:00").astimezone(SKOPJE_TZ),
            ),
            http_client=client,
        )

    assert summary.matches_skipped == 1  # ID 1001 skipped
    assert summary.matches_processed == 2  # ID 1002 & 1003 stored as scheduled/preloaded
    assert summary.hubo_cambios is True
    assert summary.db_generation == 1
    assert summary.min_request_interval_s is not None and summary.min_request_interval_s >= 0.35
    # Verify ID 1001 najava/izvestaj were never fetched (only optional /delegiranje/ session token probe)
    assert all("/najava/1001/" not in e.url and "/izvestaj/1001/" not in e.url for e in client.request_log)
    # Verify sibling promotion promoted 1003 to Scheduled because 1002 is scheduled in round 5!
    with Database(db_path, read_only=True) as db:
        tr = {t["id_partido"]: t for t in db.iter_tracking()}
        assert tr["1002"]["estado"] == "Scheduled"
        assert tr["1003"]["estado"] == "Scheduled"
        m2 = db.get_match(1002)
        assert m2 is not None and m2["partido_info"]["es_programado"] is True


def test_runner_najava_only_official_and_early_exit_7_empty(tmp_path: Path) -> None:
    db_path = tmp_path / "test2.sqlite"
    with Database(db_path) as db:
        db.init_schema()

    official_csv = tmp_path / "official.txt"
    official_csv.write_text("id_partido,goles_local,goles_visitante\n2001,3,0\n", encoding="utf-8")

    naj_off = """
    <html><body>
      <div class="ffm-najava__team-home">ЖФК БОРЕЦ</div>
      <div class="ffm-najava__team-away">ЖФК РЕЧИЦА</div>
      <div class="ffm-najava__competition">Втора ЖФЛ 26/27</div>
      <div class="ffm-najava__meta"><span>2. коло</span><span>12.09.2026</span><span>15:00</span><span>📍 Велес</span></div>
    </body></html>
    """

    def handler(req: httpx.Request) -> httpx.Response:
        u = str(req.url)
        if "/delegiranje/" in u:
            return httpx.Response(200, text="ss: 'tok222'")
        if "admin-ajax.php" in u:
            return httpx.Response(200, json={"success": True, "data": ""})
        if "/najava/2001/" in u:
            return httpx.Response(200, text=naj_off)
        return httpx.Response(200, text="<html><body>empty</body></html>")

    clock = [50.0]
    transport = httpx.MockTransport(handler)
    with FFMHttpClient(
        min_delay=0.35,
        max_delay=0.40,
        sleep_fn=lambda s: clock.__setitem__(0, clock[0] + s),
        monotonic_fn=lambda: clock[0],
        rng=random.Random(7),
        transport=transport,
    ) as client:
        # Range of 11 IDs: 2001 is official (najava_only -> Archived), 2002..2011 are empty -> must break after 7 empty (2008)!
        summary = run_scrape(
            ScrapeOptions(
                db_path=db_path,
                cancelled_path=tmp_path / "none_c.txt",
                official_path=official_csv,
                id_ranges_override=[IdRange("Rango_2001-2011", 2001, 2011)],
                now=datetime.fromisoformat("2026-10-15T12:00:00+02:00").astimezone(SKOPJE_TZ),
            ),
            http_client=client,
        )

    assert summary.ids_considered == 8  # 2001 + 7 empty (2002..2008), broke before 2009..2011
    assert summary.matches_processed == 1
    with Database(db_path, read_only=True) as db:
        m = db.get_match(2001)
        assert m is not None
        assert m["partido_info"]["es_resultado_oficial"] is True
        assert m["partido_info"]["goles_local"] == 3
        assert m["partido_info"]["goles_visitante"] == 0
        tr = {t["id_partido"]: t for t in db.iter_tracking()}
        assert tr["2001"]["estado"] == "Archived"
        assert tr["2008"]["estado"] == "Live_Post"
        assert "2009" not in tr
