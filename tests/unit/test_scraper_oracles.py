"""Unit tests for scraper transliteration, state machine, HTTP rate limiter, and raw pages."""
from __future__ import annotations

import random
import zlib
from datetime import datetime
from pathlib import Path

import httpx

from zfudbalmk.db.raw_pages import RawPagesStore
from zfudbalmk.scraper.http import FFMHttpClient
from zfudbalmk.scraper.parsers.delegiranje import extract_ss_token, parse_delegiranje_ajax_json
from zfudbalmk.scraper.state_machine import (
    SKOPJE_TZ,
    build_archived_round_keys,
    calcular_ttl_minutos,
    decidir_accion,
    es_temporada_vigente_o_futura,
    leer_exclusiones,
    leer_official_results_lookup,
    leer_rangos_ids,
)
from zfudbalmk.scraper.translit import latin_to_cyrillic_scrape, parsear_minuto_web

REPO_ROOT = Path(__file__).resolve().parents[2]


def test_scraper_translit_and_minute_parser() -> None:
    assert latin_to_cyrillic_scrape("Skopje 2014") == "Скопје 2014"
    assert latin_to_cyrillic_scrape("Ljuboten") == "Љуботен"
    assert latin_to_cyrillic_scrape("Shkendija") == "Шкендија"
    assert parsear_minuto_web("45'") == 45
    assert parsear_minuto_web("90+4'") == 904
    assert parsear_minuto_web("120+2'") == 1202
    assert parsear_minuto_web("") is None
    assert parsear_minuto_web(None) is None


def test_scraper_state_machine_decisions() -> None:
    ahora = datetime(2026, 12, 28, 12, 0, tzinfo=SKOPJE_TZ)
    assert es_temporada_vigente_o_futura("26/27", ahora) is True
    assert es_temporada_vigente_o_futura("27/28", ahora) is True
    assert es_temporada_vigente_o_futura("25/26", ahora) is False

    tracking_by_id = {
        "100": {
            "id_partido": "100",
            "estado": "Archived",
            "competicion_nombre": "Прва ЖФЛ",
            "competicion_temporada": "26/27",
            "jornada": "1",
            "fecha_partido": "2026-09-01T14:00:00+02:00",
            "ultima_consulta": "2026-09-02T14:00:00+02:00",
            "intentos_izvestaj": 1,
            "tiene_datos_completos": True,
        },
        "101": {
            "id_partido": "101",
            "estado": "Scheduled",
            "competicion_nombre": "Прва ЖФЛ",
            "competicion_temporada": "26/27",
            "jornada": "15",
            "fecha_partido": "2027-03-10T15:00:00+01:00",
            "ultima_consulta": "2026-12-28T11:30:00+01:00",
            "intentos_izvestaj": 0,
            "tiene_datos_completos": False,
        },
    }
    arch_keys = build_archived_round_keys(tracking_by_id)
    assert "прва жфл||26/27||1" in arch_keys

    # Excluded match not yet cached scrapes najava only once; once cached it is skipped
    assert decidir_accion("999", tracking_by_id, {"999"}, set(), ahora) == "scrape_najava_only"
    assert decidir_accion("999", tracking_by_id, {"999"}, {"999"}, ahora) == "skip"
    # Archived match is skipped
    assert decidir_accion("100", tracking_by_id, set(), {"100"}, ahora) == "skip"
    # Unknown match scrapes both
    assert decidir_accion("200", tracking_by_id, set(), set(), ahora) == "scrape_ambos"
    # Scheduled future match within TTL is skipped unless force_schedule_check=True
    assert decidir_accion("101", tracking_by_id, set(), {"101"}, ahora, force_schedule_check=False) == "skip_scheduled_fresh"
    assert decidir_accion("101", tracking_by_id, set(), {"101"}, ahora, force_schedule_check=True) == "scrape_programacion"
    assert calcular_ttl_minutos("101", "Scheduled", "2027-03-10T15:00:00+01:00", ahora) > 0


def test_config_readers_match_root_files() -> None:
    rangos = leer_rangos_ids(REPO_ROOT / "rangos_ids.txt")
    assert len(rangos) > 50
    excl = leer_exclusiones(REPO_ROOT / "cancelled_matches.txt", REPO_ROOT / "official_results.txt")
    assert len(excl.reglas) == 37
    assert "9950208" in excl.ids
    official = leer_official_results_lookup(REPO_ROOT / "official_results.txt")
    assert len(official) >= 115
    assert official["6961904"] == (0, 3)


def test_http_client_rate_limit_retries_and_raw_pages(tmp_path: Path) -> None:
    clock = [100.0]
    sleeps: list[float] = []

    def fake_monotonic() -> float:
        return clock[0]

    def fake_sleep(sec: float) -> None:
        sleeps.append(sec)
        clock[0] += sec

    calls = {"n": 0}

    def handler(request: httpx.Request) -> httpx.Response:
        calls["n"] += 1
        if calls["n"] == 1:
            return httpx.Response(503, text="busy")
        if "delegiranje" in str(request.url):
            return httpx.Response(200, text="<script>var cfg = { ss: 'abc123XYZ' };</script>")
        if "admin-ajax.php" in str(request.url):
            snippet = (
                '<div class="ffm-deleg__official">'
                '<span class="ffm-deleg__official-role">Главен судија:</span>'
                '<span class="ffm-deleg__official-name">Stojanovski Filip</span>'
                "</div>"
            )
            return httpx.Response(200, json={"success": True, "data": snippet})
        return httpx.Response(200, text="<html><body>ok</body></html>")

    store = RawPagesStore(tmp_path / "raw_pages.sqlite")
    transport = httpx.MockTransport(handler)
    with FFMHttpClient(
        min_delay=0.35,
        max_delay=0.75,
        raw_pages=store,
        sleep_fn=fake_sleep,
        monotonic_fn=fake_monotonic,
        rng=random.Random(42),
        transport=transport,
    ) as client:
        html = client.fetch_najava(1002364)
        assert html == "<html><body>ok</body></html>"
        tok_html = client.fetch_delegiranje_page(1002364)
        assert extract_ss_token(tok_html) == "abc123XYZ"
        ajax_raw = client.post_delegiranje_ajax(1002364, "FINISHED", "abc123XYZ")
        officials = parse_delegiranje_ajax_json(ajax_raw)
        assert officials == [{"rol": "Главен судија", "nombre": "Stojanovski Filip"}]

        min_gap = client.min_inter_request_interval()
        assert min_gap is not None and min_gap >= 0.35

    assert store.count() == 2
    row = store.conn.execute("SELECT body_zlib FROM raw_pages WHERE kind='najava'").fetchone()
    assert zlib.decompress(row[0]) == b"<html><body>ok</body></html>"
    store.close()
