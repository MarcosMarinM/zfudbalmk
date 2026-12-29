"""Unit tests for scraper runner: archived skips, live publishing, sibling promotion, and early exit."""
from __future__ import annotations

import random
from datetime import datetime
from pathlib import Path

import httpx

from zfudbalmk.db import Database
from zfudbalmk.scraper.http import FFMHttpClient
from zfudbalmk.scraper.runner import ScrapeOptions, run_scrape
from zfudbalmk.scraper.state_machine import SKOPJE_TZ, IdRange

AHORA_FIXED = datetime.fromisoformat("2026-12-28T12:00:00+01:00").astimezone(SKOPJE_TZ)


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
