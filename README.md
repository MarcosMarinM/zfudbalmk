# zfudbalmk

Code and data behind [zfudbalmk.web.app](https://zfudbalmk.web.app), an independent site tracking Macedonian women's football. It started alongside the [@zfudbalmk](https://www.instagram.com/zfudbalmk/) Instagram page to make results, league tables, player statistics and match records from the Football Federation of Macedonia (FFM) easier to browse.

The project is written in R. One script scrapes match previews and match reports from `ffm.mk`, and a second builds a static HTML site in `docs/` that is deployed to Firebase Hosting.

The site works in Macedonian (`mk`), Albanian (`sq`), Spanish (`es`) and English (`en`), with language switching and light/dark mode handled on the client. It covers the First League, Second League, Macedonian Cup, play-offs and the youth and cadet leagues, producing competition hubs, match reports, club profiles, player and goalkeeper stats, referee records, ground histories and coaching staff pages.

## Running locally

There are two main entry points in the project root:

```bash
Rscript scrape.R
Rscript buildhtml.R
```

`scrape.R` reads FFM match ID ranges from `rangos_ids.txt`, fetches the preview and match report pages for IDs not yet marked as archived in `tracking.rds` and writes the raw records to `actas_cache.rds` (plus `cache_info.rds` so the build knows whether anything changed). Running it from scratch with no cache takes around half an hour because of request pacing. Routine runs only check new or open IDs.

`buildhtml.R` sources the scripts in `R/` in order to clean the scraped data, calculate tables and statistics, write the CSS and JavaScript assets and generate the HTML pages under `docs/`.

To preview locally, serve `docs/` over HTTP rather than opening HTML files directly, as client-side search and JSON assets need a local server:

```bash
python3 -m http.server 8000 --directory docs
```

### Requirements

R 4.0 or newer. Both `scrape.R` and `buildhtml.R` install any missing R packages on first run. On Ubuntu or Debian, install the required system libraries first:

```bash
sudo apt-get install libcurl4-openssl-dev libssl-dev libxml2-dev \
  libfontconfig1-dev libharfbuzz-dev libfribidi-dev
```

## Project layout

### Root scripts

- `scrape.R`: scrapes `ffm.mk` using the ranges in `rangos_ids.txt` and maintains `actas_cache.rds`, `tracking.rds` and `cache_info.rds`.
- `buildhtml.R`: runs `R/07_setup.R` to `R/14_finalization.R` in sequence.
- `consultar.R`: small CLI helper (`Rscript consultar.R <match_id>`) that prints the cached record and officials for a single match.
- `traspass.R`: one-off script that compares squads between the end of one season and the start of the next, writing the result to `traspass.txt`.

### Build modules (`R/`)

The numbering starts at `07` for historical reasons (the earlier scraping steps were moved into `scrape.R`).

- `07_setup.R`: loads the R packages used during the build via `pacman`.
- `08_functions.R`: shared helpers for transliteration, name formatting, HTML layout, navigation, footer timestamps and translations.
- `09_data_loading.R`: reads the `.txt` and `.xlsx` reference files.
- `10_data_processing.R`: loads `actas_cache.rds` (and `web_cache.rds` if present), standardises club, player, referee and ground names to Cyrillic and builds the match, appearance, goal, card and officials tables.
- `11_aggregated_datasets.R`: computes league tables, player and goalkeeper totals, club records, referee logs, stadium histories and staff data.
- `12_assets.R`: writes `docs/assets/style.css`, `docs/assets/script.js` (language and theme toggles, search, filters and PNG match and matchday exports) and `docs/assets/translations.json`, copies club badges from `Logos/` and defines the `GENERAR_*` flags that control which sections get built.
- `13_html_generation.R`: writes the static HTML pages into `docs/` and generates `search_data.json`. On incremental builds it checks `build_log.rds` and `competition_log.rds` to skip unchanged match and competition pages.
- `14_finalization.R`: saves updated `build_log.rds` and `competition_log.rds` when changes were detected.

### Reference data and overrides

Manual fixes, overrides and translations live in plain text and Excel files at the root:

- `rangos_ids.txt`: FFM match ID ranges to check, one `start,end` pair per line.
- `translations.txt`, `competitions.txt`, `gradovi.txt`, `country_codes.txt`, `country_translations.txt`, `clubs_latin.txt`, `abbreviations.txt`: UI translations, competition labels, place names and Latin/Cyrillic mappings.
- `conversions.txt`, `name_corrections.txt`, `entity_corrections.txt`, `competitions_disambiguation.txt`, `club_continuity.txt`: name normalisation, disambiguation and club name changes across seasons.
- `official_results.txt`, `cancelled_matches.txt`, `sanctions.txt`, `referee_notes.txt`, `classification_styles.txt`: manual overrides for awarded 3-0 results, cancelled fixtures, points deductions, referee notes and league table zone colours.
- `igracki.xlsx` and `comps_ffm.xlsx`: player biographical registry and competition metadata.
- `Logos/`: club badges copied into `docs/assets/logos/` during the build.

## Deployment and caching

The site is deployed to Firebase Hosting via two GitHub Actions workflows in `.github/workflows/`.

`update_and_deploy.yml` runs on every push to `main`, on manual dispatch, twice a day at 03:09 and 06:09 UTC during the season (February to May and August to November) and once a week on Wednesdays at 03:09 UTC during the off-season (December, January, June and July). It scrapes for updates, removes `build_log.rds`, `competition_log.rds` and `docs/` to force a full rebuild, uploads `rds-cache.tar.gz` and `docs-cache.tar.gz` to the `actas-cache` GitHub Release and deploys `docs/`.

`incremental_build_and_deploy.yml` handles matchday updates on a schedule: Monday to Thursday at 15:09 and 21:09 UTC, every 15 minutes from 10:00 to 18:50 UTC on Fridays, Saturdays and Sundays during the season and twice a day at 09:09 and 21:09 UTC in the off-season. It restores both the `.rds` files and the previous `docs/` directory, runs `scrape.R` and stops early if `cache_info.rds` reports no new changes. Otherwise it runs an incremental build and redeploys.

All `.rds` cache files (`actas_cache.rds`, `tracking.rds`, `cache_info.rds`, `build_log.rds`, `competition_log.rds`, `official_results_cache.rds` and `cancelled_matches_cache.rds`) are gitignored so workflow runs do not commit binary files back to `main`. `actas_cache.rds` and `tracking.rds` remain tracked in the repository only as a seed. Between runs, the workflows carry the latest `.rds` files via `actions/cache`, falling back to the `actas-cache` GitHub Release and then git history if needed.

Because `search_data.json` is fairly large, both workflows force-push it to an orphan `data-cdn` branch and patch `docs/assets/script.js` with the pinned jsDelivr URL before deploying to Firebase. When previewing locally (before the workflow injects the CDN URL), `script.js` loads `docs/assets/search_data.json` instead.

## Data

Match data are sourced from public pages on [ffm.mk](https://ffm.mk). This is a personal, unofficial project and is not affiliated with the Football Federation of Macedonia.
