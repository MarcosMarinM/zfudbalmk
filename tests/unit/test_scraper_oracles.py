"""Phase 2 oracle and unit tests: scraper transliteration, state machine, HTTP rate limiter, and raw pages."""
from __future__ import annotations

import json
import random
import zlib
from datetime import datetime
from pathlib import Path

import httpx
import pytest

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
ORACLES_DIR = REPO_ROOT / "golden" / "oracles"


@pytest.mark.skipif(
    not (ORACLES_DIR / "latin_to_cyrillic.jsonl").exists(),
    reason="Phase 0 oracle latin_to_cyrillic.jsonl missing",
)
def test_latin_to_cyrillic_scrape_oracle_100_percent() -> None:
    rows = [
        json.loads(line)
        for line in (ORACLES_DIR / "latin_to_cyrillic.jsonl").read_text(encoding="utf-8").splitlines()
        if line.strip()
    ]
    assert len(rows) >= 4900
    diffs = []
    for r in rows:
        got = latin_to_cyrillic_scrape(r["input"])
        exp = r["out_scrape"]
        if got != exp:
            diffs.append((r["input"], got, exp))
    assert not diffs, f"{len(diffs)} mismatches, first 5: {diffs[:5]}"


@pytest.mark.skipif(
    not (ORACLES_DIR / "scraper_state_machine.jsonl").exists(),
    reason="Phase 0 scraper_state_machine oracle missing",
)
def test_scraper_state_machine_oracle_100_percent() -> None:
    fixture = json.loads((ORACLES_DIR / "scraper_state_machine_fixture.json").read_text(encoding="utf-8"))
    expected_rows = [
        json.loads(line)
        for line in (ORACLES_DIR / "scraper_state_machine.jsonl").read_text(encoding="utf-8").splitlines()
        if line.strip()
    ]
    ahora = datetime.fromisoformat(fixture["ahora"]).astimezone(SKOPJE_TZ)
    tracking_by_id = {str(r["id_partido"]): r for r in fixture["tracking"]}
    excl_ids = {str(x) for x in fixture["exclusiones_ids"]}
    cache_ids = {str(x) for x in fixture["cache_ids"]}
    arch_keys = build_archived_round_keys(tracking_by_id)

    for exp in expected_rows:
        tid = str(exp["id_partido"])
        fc = bool(exp["force_schedule_check"])
        got_act = decidir_accion(
            tid,
            tracking_by_id,
            excl_ids,
            cache_ids,
            ahora,
            force_schedule_check=fc,
            archived_round_keys=arch_keys,
        )
        assert got_act == exp["action"], f"id={tid} force={fc}: {got_act} != {exp['action']}"
        if tid in tracking_by_id:
            row = tracking_by_id[tid]
            got_ttl = calcular_ttl_minutos(tid, row["estado"], row.get("fecha_partido"), ahora)
            assert got_ttl == exp["ttl_min"], f"id={tid} ttl: {got_ttl} != {exp['ttl_min']}"

    # parsear_minuto_web oracle
    for item in fixture["parsear_minuto_web"]:
        got = parsear_minuto_web(item["input"])
        assert got == item["output"], f"parsear_minuto_web({item['input']!r}): {got} != {item['output']}"

    # es_temporada_vigente_o_futura oracle
    for item in fixture["es_temporada_vigente_o_futura"]:
        got = es_temporada_vigente_o_futura(item["input"], ahora)
        assert got == item["output"], f"es_temporada({item['input']!r}): {got} != {item['output']}"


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
    # Simulated clock and transport: first call returns 503, second returns 200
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

    assert store.count() == 2  # najava (200) + delegiranje ajax (200)
    row = store.conn.execute("SELECT body_zlib FROM raw_pages WHERE kind='najava'").fetchone()
    assert zlib.decompress(row[0]) == b"<html><body>ok</body></html>"
    store.close()
