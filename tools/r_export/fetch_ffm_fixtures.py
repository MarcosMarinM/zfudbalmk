#!/usr/bin/env python3
"""Download a representative, bounded corpus of live FFM pages for offline parser parity tests.

Saves najava.html, izvestaj.html, and delegiranje.json per ID into golden/ffm_fixtures/.
Respects a strict >= 0.40s delay between requests.
"""
from __future__ import annotations

import json
from pathlib import Path

from zfudbalmk.scraper.http import FFMHttpClient
from zfudbalmk.scraper.parsers.delegiranje import (
    extract_ss_token,
    parse_delegiranje_ajax_json,
)

FIXTURE_IDS: list[tuple[int, str]] = [
    (1002364, "archived_prva_17_18"),
    (7071562, "archived_cadet_23_24"),
    (11930666, "archived_prva_26_27"),
    (12177308, "own_goal_vtora_26_27"),
    (12176709, "own_goal_cadet_26_27"),
    (11930733, "second_yellow_prva_26_27"),
    (11930709, "second_yellow_and_stoppage_prva_26_27"),
    (12177301, "stoppage_45_plus_1_vtora_26_27"),
    (11930720, "stoppage_90_plus_3_prva_26_27"),
    (12237793, "cup_penalties_26_27"),
    (12237795, "official_no_lineup_cup_26_27"),
    (6019930, "official_old_with_note"),
    (10057598, "withdrawn_vtora_25_26"),
    (11930738, "scheduled_prva_26_27"),
    (12237801, "scheduled_cup_26_27"),
    (12177344, "unscheduled_vtora_26_27"),
    (11497481, "live_post_baraz_26_27"),
    (99999999, "nonexistent_empty_najava"),
]


def main() -> int:
    out_dir = Path("golden/ffm_fixtures")
    out_dir.mkdir(parents=True, exist_ok=True)
    manifest: list[dict] = []

    with FFMHttpClient(min_delay=0.40, max_delay=0.70) as client:
        ss_token: str | None = None
        for mid, _ in FIXTURE_IDS[:3]:
            tok_html = client.fetch_delegiranje_page(mid)
            ss_token = extract_ss_token(tok_html)
            if ss_token:
                break
        print(f"[fixtures] session ss_token={'OK' if ss_token else 'NONE'}")

        for mid, label in FIXTURE_IDS:
            d = out_dir / str(mid)
            d.mkdir(parents=True, exist_ok=True)

            naj_html = client.fetch_najava(mid)
            if naj_html is not None:
                (d / "najava.html").write_text(naj_html, encoding="utf-8")

            izv_html = client.fetch_izvestaj(mid)
            if izv_html is not None:
                (d / "izvestaj.html").write_text(izv_html, encoding="utf-8")

            deleg_rows: list[dict[str, str]] = []
            deleg_status_used: str | None = None
            if ss_token and mid != 99999999:
                for st in ("FINISHED", "PLAYED", "SCHEDULED"):
                    raw = client.post_delegiranje_ajax(mid, st, ss_token)
                    parsed = parse_delegiranje_ajax_json(raw)
                    if parsed:
                        deleg_rows = parsed
                        deleg_status_used = st
                        (d / f"delegiranje_{st}.json").write_text(raw or "", encoding="utf-8")
                        break
            (d / "delegiranje.json").write_text(
                json.dumps({"status": deleg_status_used, "rows": deleg_rows}, ensure_ascii=False, indent=2),
                encoding="utf-8",
            )
            entry = {
                "id_partido": mid,
                "label": label,
                "has_najava": naj_html is not None,
                "has_izvestaj": izv_html is not None,
                "deleg_rows": len(deleg_rows),
                "deleg_status": deleg_status_used,
            }
            manifest.append(entry)
            print(f"  [{mid}] {label}: najava={entry['has_najava']} izvestaj={entry['has_izvestaj']} deleg={entry['deleg_rows']}")

        min_gap = client.min_inter_request_interval()
        print(f"[fixtures] total HTTP requests={len(client.request_log)}, min_interval={min_gap:.3f}s")
        assert min_gap is None or min_gap >= 0.35

    (out_dir / "manifest.json").write_text(json.dumps(manifest, ensure_ascii=False, indent=2), encoding="utf-8")
    return 0


if __name__ == "__main__":
    raise SystemExit(main())
