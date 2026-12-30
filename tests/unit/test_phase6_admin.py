"""Phase 6 tests: /admin/ security checklist, local server, intents, schema drift, exporter, and JS suite."""

from __future__ import annotations

import json
import re
import shutil
import subprocess
from pathlib import Path

import pytest

from zfudbalmk.admin import (
    apply_intent,
    build_admin_bundle,
    create_admin_server,
    is_allowed_admin_path,
    preview_withdrawal_placeholders,
)
from zfudbalmk.admin.server import dispatch_in_memory_http
from zfudbalmk.clock import Clock
from zfudbalmk.overrides import validate_project
from zfudbalmk.pipeline import run_pipeline
from zfudbalmk.stats import run_stats

REPO_ROOT = Path(__file__).resolve().parents[2]
DB_PATH = REPO_ROOT / "data" / "zfudbalmk.sqlite"
ADMIN_DIR = REPO_ROOT / "admin"
FIREBASE_JSON = REPO_ROOT / "firebase.json"
FIREBASE_ADMIN_JSON = REPO_ROOT / "firebase.admin.json"
JS_TEST_SCRIPT = Path(__file__).resolve().parent / "test_phase6_admin_js.mjs"


def test_phase6_js_roundtrip_crypto_validators_and_github_422_retry() -> None:
    proc = subprocess.run(
        ["node", str(JS_TEST_SCRIPT)],
        cwd=str(REPO_ROOT),
        capture_output=True,
        text=True,
        check=False,
    )
    assert proc.returncode == 0, f"JS tests failed:\nSTDOUT:\n{proc.stdout}\nSTDERR:\n{proc.stderr}"
    assert "ALL PHASE 6 JS TESTS PASSED" in proc.stdout


def test_admin_security_checklist_csp_and_firebase_configs() -> None:
    # 1. admin/index.html must comply with strict CSP (no inline script/style/handlers) and noindex
    html = (ADMIN_DIR / "index.html").read_text(encoding="utf-8")
    assert '<meta name="robots" content="noindex, nofollow">' in html
    # Every <script> tag must have a src="..." attribute and empty body
    for m in re.finditer(r"<script([^>]*)>(.*?)</script>", html, re.DOTALL | re.IGNORECASE):
        attrs, body = m.group(1), m.group(2)
        assert 'src="' in attrs, "Inline <script> violates strict script-src 'self' CSP"
        assert body.strip() == "", "Inline <script> body violates strict script-src 'self' CSP"
    assert "<style" not in html.lower(), "Inline <style> violates strict style-src 'self' CSP"
    assert not re.search(r"\bon(?:click|change|submit|input|load|error)\s*=", html, re.IGNORECASE)
    assert not re.search(r'\bstyle\s*=\s*"', html, re.IGNORECASE)

    # 2. Both firebase.json (/admin/**) and firebase.admin.json (**) enforce identical strict headers
    def _assert_strict_headers(headers_list: list[dict[str, str]]) -> None:
        hmap = {h["key"]: h["value"] for h in headers_list}
        csp = hmap["Content-Security-Policy"]
        for required in (
            "default-src 'self'",
            "connect-src 'self' https://api.github.com",
            "script-src 'self'",
            "style-src 'self'",
            "frame-ancestors 'none'",
            "base-uri 'none'",
            "form-action 'none'",
        ):
            assert required in csp
        assert hmap["X-Robots-Tag"] == "noindex, nofollow"
        assert hmap["Cache-Control"] == "no-store"
        assert hmap["Referrer-Policy"] == "no-referrer"

    fb_main = json.loads(FIREBASE_JSON.read_text(encoding="utf-8"))
    hdrs_main = {h["source"]: h["headers"] for h in fb_main["hosting"]["headers"]}
    assert "/admin/**" in hdrs_main
    _assert_strict_headers(hdrs_main["/admin/**"])

    fb_admin = json.loads(FIREBASE_ADMIN_JSON.read_text(encoding="utf-8"))
    assert fb_admin["hosting"]["site"] == "zfudbalmk-admin"
    assert fb_admin["hosting"]["public"] == "docs_admin"
    hdrs_admin = {h["source"]: h["headers"] for h in fb_admin["hosting"]["headers"]}
    assert "**" in hdrs_admin
    _assert_strict_headers(hdrs_admin["**"])


def test_allowed_admin_path_whitelist() -> None:
    assert is_allowed_admin_path("official_results.txt") is True
    assert is_allowed_admin_path("penalty_results.txt") is True
    assert is_allowed_admin_path("referee_notes.txt") is True
    assert is_allowed_admin_path("cancelled_matches.txt") is True
    assert is_allowed_admin_path("cancelled_competitions.txt") is True
    assert is_allowed_admin_path("sanctions.txt") is True
    assert is_allowed_admin_path("conversions.txt") is True
    assert is_allowed_admin_path("name_corrections.txt") is True
    assert is_allowed_admin_path("entity_corrections.txt") is True
    assert is_allowed_admin_path("rangos_ids.txt") is True
    assert is_allowed_admin_path("person_links_exclude.txt") is True
    assert is_allowed_admin_path("overrides/matches/6961904.json") is True
    assert is_allowed_admin_path("overrides/manual_matches/900000001.json") is True

    # Reject anything outside whitelist
    for bad in (
        "../secret.txt",
        "overrides/matches/../evil.json",
        "overrides/matches/abc.json",
        "overrides/manual_matches/12345.json",
        "src/zfudbalmk/cli.py",
        ".github/workflows/scrape_and_deploy.yml",
        "firebase.json",
        "official_results.txt\x00.json",
    ):
        assert is_allowed_admin_path(bad) is False, f"Expected path rejected: {bad!r}"


def test_schema_drift_check_in_validator(tmp_path: Path) -> None:
    # Copy minimal project files + schemas
    for fname in (
        "official_results.txt",
        "penalty_results.txt",
        "referee_notes.txt",
        "cancelled_matches.txt",
        "cancelled_competitions.txt",
        "sanctions.txt",
    ):
        shutil.copy2(REPO_ROOT / fname, tmp_path / fname)
    shutil.copytree(REPO_ROOT / "overrides", tmp_path / "overrides")

    # Clean schemas pass
    rep_ok = validate_project(tmp_path)
    assert rep_ok.ok, rep_ok.errors

    # Tampering with match_override.schema.json triggers SCHEMA_DRIFT error
    sp = tmp_path / "overrides" / "schemas" / "match_override.schema.json"
    sp.write_text('{"drifted": true}\n', encoding="utf-8")
    rep_bad = validate_project(tmp_path)
    assert not rep_bad.ok
    assert any(e.code == "SCHEMA_DRIFT" for e in rep_bad.errors)


def test_python_apply_intent_mutations(tmp_path: Path) -> None:
    for fname in (
        "official_results.txt",
        "penalty_results.txt",
        "referee_notes.txt",
        "cancelled_matches.txt",
        "cancelled_competitions.txt",
        "sanctions.txt",
    ):
        shutil.copy2(REPO_ROOT / fname, tmp_path / fname)

    apply_intent(
        tmp_path,
        {"kind": "official_result", "op": "upsert", "id_partido": "9990001", "goles_local": 3, "goles_visitante": 0},
    )
    assert "9990001,3,0" in (tmp_path / "official_results.txt").read_text(encoding="utf-8")

    apply_intent(
        tmp_path,
        {"kind": "referee_note", "op": "upsert", "id_partido": "9990001", "note": "Nota prueba"},
    )
    assert '9990001,"Nota prueba"' in (tmp_path / "referee_notes.txt").read_text(encoding="utf-8")

    apply_intent(
        tmp_path,
        {
            "kind": "match_override",
            "op": "upsert",
            "id_partido": "1002364",
            "payload": {"schema": 1, "id_partido": 1002364, "reason": "Fix time", "match": {"hora": "15:00"}},
        },
    )
    ov_p = tmp_path / "overrides" / "matches" / "1002364.json"
    assert ov_p.is_file()
    assert json.loads(ov_p.read_text(encoding="utf-8"))["match"]["hora"] == "15:00"

    apply_intent(tmp_path, {"kind": "match_override", "op": "delete", "id_partido": "1002364"})
    assert not ov_p.exists()

    # Dictionary & range intents
    for fname in ("conversions.txt", "name_corrections.txt", "entity_corrections.txt", "rangos_ids.txt"):
        shutil.copy2(REPO_ROOT / fname, tmp_path / fname)

    apply_intent(
        tmp_path,
        {"kind": "conversion", "op": "upsert", "original": "Тест Оригинал", "corregido": "Тест Корегирано"},
    )
    assert '"Тест Оригинал","Тест Корегирано"' in (tmp_path / "conversions.txt").read_text(encoding="utf-8")

    apply_intent(
        tmp_path,
        {
            "kind": "name_correction",
            "op": "upsert",
            "original_mk": "Тест Име",
            "latin_sq": "Test Ime",
            "latin_es": "Test Ime",
            "latin_en": "Test Ime",
        },
    )
    assert "Тест Име,Test Ime,Test Ime,Test Ime" in (tmp_path / "name_corrections.txt").read_text(encoding="utf-8")

    apply_intent(
        tmp_path,
        {
            "kind": "entity_correction",
            "op": "upsert",
            "original_mk": "Тест Стадион",
            "latin_sq": "Stadiumi Test",
            "latin_es": "Estadio Test",
            "latin_en": "Test Stadium",
        },
    )
    assert '"Тест Стадион","Stadiumi Test","Estadio Test","Test Stadium"' in (
        tmp_path / "entity_corrections.txt"
    ).read_text(encoding="utf-8")

    apply_intent(
        tmp_path,
        {"kind": "id_range", "op": "add_range", "start": 99000100, "end": 99000120, "comment": "Test League 26/27"},
    )
    rangos_txt = (tmp_path / "rangos_ids.txt").read_text(encoding="utf-8")
    assert "# Test League 26/27\n99000100,99000120" in rangos_txt

    apply_intent(
        tmp_path,
        {"kind": "person_link_exclude", "op": "upsert", "nombre_mk": "Тест Лице", "pair_type": "player_referee"},
    )
    assert "Тест Лице,player_referee" in (tmp_path / "person_links_exclude.txt").read_text(encoding="utf-8")


def _req_json(
    srv,
    method: str,
    path: str,
    *,
    headers: dict[str, str] | None = None,
    json_body: dict | None = None,
) -> tuple[int, dict[str, str], dict]:
    body = json.dumps(json_body).encode("utf-8") if json_body is not None else b""
    hdrs = dict(headers or {})
    if body:
        hdrs["Content-Type"] = "application/json"
    status, resp_hdrs, raw = dispatch_in_memory_http(srv, method, path, headers=hdrs, body=body)
    text = raw.decode("utf-8", errors="replace")
    try:
        payload = json.loads(text)
    except json.JSONDecodeError:
        payload = {"raw": text}
    return status, resp_hdrs, payload


def test_local_admin_server_security_and_validation_rollback(tmp_path: Path) -> None:
    # Prepare isolated copy of editable workspace files + admin/
    for fname in (
        "official_results.txt",
        "penalty_results.txt",
        "referee_notes.txt",
        "cancelled_matches.txt",
        "cancelled_competitions.txt",
        "sanctions.txt",
    ):
        shutil.copy2(REPO_ROOT / fname, tmp_path / fname)
    shutil.copytree(REPO_ROOT / "overrides", tmp_path / "overrides")
    shutil.copytree(REPO_ROOT / "admin", tmp_path / "admin")

    tok = "unit-test-secret-token-123456"
    srv = create_admin_server(
        repo_root=tmp_path,
        db_path=DB_PATH if DB_PATH.exists() else (tmp_path / "missing.sqlite"),
        docs_dir=tmp_path / "docs",
        port=8765,
        session_token=tok,
        bind_and_activate=False,
    )

    # 1. Serves /admin/index.html with strict CSP + noindex headers
    st, hdrs, body = _req_json(srv, "GET", "/admin/index.html")
    assert st == 200
    assert "default-src 'self'" in hdrs["content-security-policy"]
    assert hdrs["x-robots-tag"] == "noindex, nofollow"
    assert hdrs["cache-control"] == "no-store"
    assert hdrs["referrer-policy"] == "no-referrer"
    assert "Panel de administración" in body["raw"]

    # 2. Missing token -> 401
    st, _, _ = _req_json(srv, "GET", "/api/mode")
    assert st == 401

    # 3. Forged Host -> 403 (DNS rebinding protection)
    st, _, _ = _req_json(
        srv,
        "GET",
        "/api/mode",
        headers={"Host": "evil.example:8765", "X-Admin-Token": tok},
    )
    assert st == 403

    # 4. Forged Origin -> 403 (CSRF protection)
    st, _, _ = _req_json(
        srv,
        "GET",
        "/api/mode",
        headers={"X-Admin-Token": tok, "Origin": "https://evil.example"},
    )
    assert st == 403

    # 5. Valid token -> 200 local mode
    st, _, mode_data = _req_json(srv, "GET", "/api/mode", headers={"X-Admin-Token": tok})
    assert st == 200
    assert mode_data["mode"] == "local"

    # 6. Path outside whitelist -> 403
    st, _, _ = _req_json(srv, "GET", "/api/files/firebase.json", headers={"X-Admin-Token": tok})
    assert st == 403

    # 7. Invalid match override PUT -> 422 AND file rolled back!
    st, _, err_data = _req_json(
        srv,
        "PUT",
        "/api/files/overrides/matches/1002364.json",
        headers={"X-Admin-Token": tok},
        json_body={"content": '{"schema": 1, "id_partido": 1002364, "bad_field": true}\n'},
    )
    assert st == 422
    assert err_data["validation"]["ok"] is False
    assert not (tmp_path / "overrides" / "matches" / "1002364.json").exists()

    # 8. Valid match override PUT -> 200, then DELETE -> 200
    valid_ov = json.dumps(
        {"schema": 1, "id_partido": 1002364, "reason": "Test", "match": {"hora": "16:00"}},
        indent=2,
    )
    st, _, ok_data = _req_json(
        srv,
        "PUT",
        "/api/files/overrides/matches/1002364.json",
        headers={"X-Admin-Token": tok},
        json_body={"content": valid_ov + "\n"},
    )
    assert st == 200
    assert ok_data["ok"] is True
    assert (tmp_path / "overrides" / "matches" / "1002364.json").is_file()

    st, _, del_data = _req_json(
        srv,
        "DELETE",
        "/api/files/overrides/matches/1002364.json",
        headers={"X-Admin-Token": tok},
    )
    assert st == 200
    assert del_data["deleted"] is True
    assert not (tmp_path / "overrides" / "matches" / "1002364.json").exists()


@pytest.mark.skipif(not DB_PATH.exists(), reason="data/zfudbalmk.sqlite not available")
def test_admin_bundle_determinism_and_withdrawal_preview(tmp_path: Path) -> None:
    pipe = run_pipeline(DB_PATH, REPO_ROOT)
    stats = run_stats(pipe, Clock.fixed("2026-12-28T12:00:00+01:00"))

    out1 = tmp_path / "admin_1"
    out2 = tmp_path / "admin_2"
    s1 = build_admin_bundle(
        REPO_ROOT, out1, pipe=pipe, stats=stats, db_path=DB_PATH, current_season="26/27"
    )
    s2 = build_admin_bundle(
        REPO_ROOT, out2, pipe=pipe, stats=stats, db_path=DB_PATH, current_season="26/27"
    )
    assert s1["total_matches"] == s2["total_matches"] > 3500
    assert (out1 / "index.html").is_file()
    assert (out1 / "schemas" / "match_override.schema.json").is_file()
    assert (out1 / "data" / "meta.json").read_bytes() == (out2 / "data" / "meta.json").read_bytes()
    assert (out1 / "data" / "dictionaries.json").read_bytes() == (
        out2 / "data" / "dictionaries.json"
    ).read_bytes()
    dicts_json = json.loads((out1 / "data" / "dictionaries.json").read_text(encoding="utf-8"))
    assert len(dicts_json["conversions"]) > 500
    assert len(dicts_json["name_corrections"]) > 100
    assert len(dicts_json["entity_corrections"]) > 50
    assert len(dicts_json["rangos_ids"]) > 30
    assert isinstance(dicts_json["person_links_exclude"], list)
    assert (out1 / "data" / "index-26_27.json").read_bytes() == (
        out2 / "data" / "index-26_27.json"
    ).read_bytes()

    # Verify strictly post-correction catalogs in meta.json (no raw FFM ЖФК/ФК/Прва ЖФЛ strings)
    meta = json.loads((out1 / "data" / "meta.json").read_text(encoding="utf-8"))
    assert len(meta["referees"]) > 100
    assert len(meta["staff"]) > 100
    assert len(meta["stadiums"]) > 20
    allowed_people = {p["name"] for p in meta["players"]} | set(meta["referees"]) | set(meta["staff"])
    allowed_stadiums = set(meta["stadiums"])
    for club in meta["clubs"]:
        assert not club["mk"].startswith(("ЖФК ", "ФК ")), f"Uncorrected club leaked: {club['mk']!r}"
    for comp in meta["competitions"]:
        assert "ЖФЛ" not in comp["competicion_nombre"], f"Uncorrected league leaked: {comp['competicion_nombre']!r}"
        assert "КУП на РМ за Жени" not in comp["competicion_nombre"]
        assert "Женска Фудбалска Лига" not in comp["competicion_nombre"]

    # Verify visual editor snapshot & post-correction names in index/matches
    idx_26_27 = json.loads((out1 / "data" / "index-26_27.json").read_text(encoding="utf-8"))
    assert all("search_people" in row for row in idx_26_27)
    for row in idx_26_27:
        assert "ЖФЛ" not in (row["competicion_nombre"] or ""), f"Raw league in index: {row['competicion_nombre']!r}"
        assert not (row["local"] or "").startswith(("ЖФК ", "ФК ")), f"Raw club in index: {row['local']!r}"
        if row.get("estadio"):
            assert row["estadio"] in allowed_stadiums, f"Uncorrected stadium in index: {row['estadio']!r}"
        for p_tok in [t.strip() for t in (row["search_people"] or "").split("|") if t.strip()]:
            assert p_tok in allowed_people, f"Uncorrected person in search_people: {p_tok!r}"

    matches_26_27 = json.loads((out1 / "data" / "matches-26_27.json").read_text(encoding="utf-8"))
    sample_detail = next(iter(matches_26_27.values()))
    editor = sample_detail["effective"]["editor"]
    for key in ("match", "score", "goals", "cards", "lineups", "substitutions", "referees", "staff"):
        assert key in editor, f"Missing visual editor key {key!r}"

    # Withdrawal placeholder preview runs cleanly without mutating disk
    prev = preview_withdrawal_placeholders(
        REPO_ROOT,
        DB_PATH,
        club="ЖФК КОЧАНИ",
        competicion="Прва ЖФЛ 25/26",
        jornada_inicio=10,
    )
    assert "newly_cancelled_count" in prev
    assert "generated_placeholders_count" in prev
