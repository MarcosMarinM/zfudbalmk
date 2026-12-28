# zfudbalmk

Code and data behind [zfudbalmk.web.app](https://zfudbalmk.web.app), an independent archive and statistics site for Macedonian women's football (First League, Second League, Cup, play-offs, youth and cadet leagues) in Macedonian (`mk`), Albanian (`sq`), Spanish (`es`) and English (`en`).

Built with **Python 3.12 + SQLite + Jinja2 + Vanilla CSS/JS** and deployed statically to Firebase Hosting Spark (0 €), with an isolated admin panel at [zfudbalmk-admin.web.app](https://zfudbalmk-admin.web.app).

## Local usage

```bash
python3.12 -m venv .venv
.venv/bin/pip install -e ".[dev]"

.venv/bin/zfudbalmk scrape --max-minutes 2      # incremental FFM scrape into data/zfudbalmk.sqlite
.venv/bin/zfudbalmk validate                    # validate overrides/, schemas and dictionaries
.venv/bin/zfudbalmk build --out docs --no-admin # full static rebuild (~20–25 s)
.venv/bin/zfudbalmk serve --dir docs            # preview locally at http://127.0.0.1:8000/
.venv/bin/zfudbalmk admin --port 8765           # local authenticated admin panel + live preview
```

## Layout

- `src/zfudbalmk/`: scraper (`scraper/`), SQLite storage (`db/`), dictionary loaders/writers (`dictionaries/`), declarative overrides (`overrides/`), player disambiguation (`ade/`), pipeline & stats (`pipeline/`, `stats/`), static site generator (`site/`) and local admin backend (`admin/`).
- `templates/` & `assets/`: Jinja2 layout template, extracted `style.css` and `script.js` (including Canvas PNG generators).
- `admin/`: standalone Vanilla JS SPA deployed to `zfudbalmk-admin.web.app` via `firebase.admin.json` (writes atomic commits via GitHub Git Data API with a client-side fine-grained PAT).
- `overrides/`: versioned JSON patches (`matches/<id>.json`), manual matches (`manual_matches/<id>.json`, ID ≥ `900000000`) and Pydantic JSON Schemas (`schemas/`). Applied on top of SQLite so scrapes never overwrite manual fixes.
- Root `.txt` / `.xlsx` files & `Logos/`: dictionaries, translations, club continuity, official results, penalty shootouts, referee notes, sanctions, withdrawals and club badges.

## CI/CD & caching

`.github/workflows/scrape_and_deploy.yml` runs on schedule (every 10 min on matchday weekends, 3×/day weekdays, 2×/day off-season), on `push` to `main` (skipping scrape for instant deploys) and via `workflow_dispatch`:

1. Restores `data/zfudbalmk.sqlite` from `actions/cache` or the `actas-cache` GitHub Release (`db-cache.tar.gz` + `db-cache.meta.json`, with monotonic generation check and `.prev` backup rotation).
2. Scrapes open FFM fixtures, validates overrides/dictionaries and rebuilds `docs/` deterministically.
3. Skips deploy if `site_fingerprint` (excluding `assets/build-meta.js`) is unchanged; otherwise updates `data-cdn` (jsDelivr `search_data.json`) only when its hash changes and deploys both `zfudbalmk.web.app` and `zfudbalmk-admin.web.app`.

## Data

Match data are sourced from public pages on [ffm.mk](https://ffm.mk). Unofficial, independent project not affiliated with the Football Federation of Macedonia.
