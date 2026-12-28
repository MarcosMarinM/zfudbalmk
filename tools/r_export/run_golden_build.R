#!/usr/bin/env Rscript
# tools/r_export/run_golden_build.R
# Runs a reproducible full R build in an isolated working directory with a fixed
# clock (Europe/Skopje), records per-stage timings, and optionally exports:
#   - golden datasets (JSONL/JSON) for Phase 3 parity
#   - function oracles (JSONL) for Phase 2 & 3 parity

parse_args <- function(args) {
  opts <- list(
    workdir = NULL,
    outdir = NULL,
    fixed_now = "2026-12-28 12:00:00",
    export_data = FALSE,
    export_oracles = FALSE
  )
  i <- 1L
  while (i <= length(args)) {
    a <- args[i]
    if (a == "--workdir" && i < length(args)) {
      opts$workdir <- args[i + 1L]; i <- i + 2L
    } else if (a == "--outdir" && i < length(args)) {
      opts$outdir <- args[i + 1L]; i <- i + 2L
    } else if (a == "--fixed-now" && i < length(args)) {
      opts$fixed_now <- args[i + 1L]; i <- i + 2L
    } else if (a == "--export-data") {
      opts$export_data <- TRUE; i <- i + 1L
    } else if (a == "--export-oracles") {
      opts$export_oracles <- TRUE; i <- i + 1L
    } else {
      stop("Unknown argument: ", a)
    }
  }
  if (is.null(opts$workdir) || is.null(opts$outdir)) {
    stop("Usage: Rscript tools/r_export/run_golden_build.R --workdir <dir> --outdir <dir> [--fixed-now 'YYYY-MM-DD HH:MM:SS'] [--export-data] [--export-oracles]")
  }
  opts
}

opts <- parse_args(commandArgs(trailingOnly = TRUE))
repo_root <- normalizePath(getwd(), mustWork = TRUE)

dir.create(opts$workdir, recursive = TRUE, showWarnings = FALSE)
dir.create(opts$outdir, recursive = TRUE, showWarnings = FALSE)
workdir <- normalizePath(opts$workdir, mustWork = TRUE)
outdir <- normalizePath(opts$outdir, mustWork = TRUE)

# --- 1. Populate isolated workdir with symlinks to read-only repo inputs ---
# Deliberately omit build_log.rds, competition_log.rds, cache_info.rds,
# official_results_cache.rds, cancelled_matches_cache.rds, docs/, search_data.json,
# entorno_procesado.RData to guarantee a 100% clean full rebuild.
unlink(list.files(workdir, full.names = TRUE, all.files = FALSE), recursive = TRUE, force = FALSE)

fixed_links <- c("R", "Logos", "scrape.R", "favicon.png", "actas_cache.rds", "tracking.rds")
glob_links <- c(
  list.files(repo_root, pattern = "\\.txt$", full.names = FALSE),
  list.files(repo_root, pattern = "\\.xlsx$", full.names = FALSE)
)
all_links <- unique(c(fixed_links, glob_links))
for (name in all_links) {
  src <- file.path(repo_root, name)
  if (file.exists(src)) {
    dst <- file.path(workdir, name)
    ok <- file.symlink(src, dst)
    if (!ok) stop("Failed to symlink ", src, " -> ", dst)
  }
}

# --- 2. Fix timezone and clock in .GlobalEnv ---
Sys.setenv(TZ = "Europe/Skopje")
FIXED_TIME_POSIX <- as.POSIXct(opts$fixed_now, tz = "Europe/Skopje")
FIXED_DATE <- as.Date(format(FIXED_TIME_POSIX, tz = "Europe/Skopje", format = "%Y-%m-%d"))

Sys.time <- function() FIXED_TIME_POSIX
Sys.Date <- function() FIXED_DATE

elapsed_now <- function() base::proc.time()[["elapsed"]]

# --- 3. Run full R build in isolated workdir ---
setwd(workdir)
message(sprintf("[golden] workdir=%s outdir=%s fixed_now=%s", workdir, outdir, format(FIXED_TIME_POSIX, tz = "Europe/Skopje", usetz = TRUE)))

timings <- list()
t_total_start <- elapsed_now()

run_stage <- function(label, file_path) {
  t0 <- elapsed_now()
  source(file_path, encoding = "UTF-8")
  dt <- elapsed_now() - t0
  timings[[label]] <<- round(dt, 4)
  message(sprintf("[golden] stage %-26s %.2fs", label, dt))
}

run_stage("07_setup", "R/07_setup.R")

# Use multicore (fork) instead of multisession (PSOCK sockets) so workers
# inherit the shadowed Sys.time()/Sys.Date() and work cleanly without localhost sockets.
plan <- function(strategy, ..., workers = NULL) {
  if (identical(strategy, future::multisession) && future::supportsMulticore()) {
    strategy <- future::multicore
  }
  if (is.null(workers)) {
    future::plan(strategy, ...)
  } else {
    future::plan(strategy, ..., workers = workers)
  }
}

run_stage("08_functions", "R/08_functions.R")
run_stage("09_data_loading", "R/09_data_loading.R")
run_stage("10_data_processing", "R/10_data_processing.R")
run_stage("11_aggregated_datasets", "R/11_aggregated_datasets.R")
run_stage("12_assets", "R/12_assets.R")
run_stage("13_html_generation", "R/13_html_generation.R")
run_stage("14_finalization", "R/14_finalization.R")

timings[["total_build_s"]] <- round(elapsed_now() - t_total_start, 4)
message(sprintf("[golden] TOTAL R full build: %.2fs", timings[["total_build_s"]]))

# --- 4. Copy generated site & build metadata to outdir ---
out_docs <- file.path(outdir, "docs")
if (dir.exists(out_docs)) unlink(out_docs, recursive = TRUE, force = TRUE)
ok_mv <- file.rename(file.path(workdir, "docs"), out_docs)
if (!ok_mv) {
  dir.create(out_docs, recursive = TRUE, showWarnings = FALSE)
  file.copy(list.files(file.path(workdir, "docs"), full.names = TRUE), out_docs, recursive = TRUE)
}
if (file.exists(file.path(workdir, "search_data.json"))) {
  file.copy(file.path(workdir, "search_data.json"), file.path(outdir, "search_data.json"), overwrite = TRUE)
}
if (file.exists(file.path(workdir, "entorno_procesado.RData"))) {
  file.copy(file.path(workdir, "entorno_procesado.RData"), file.path(outdir, "entorno_procesado.RData"), overwrite = TRUE)
}

# Capture raw (pre-minified) CSS and JS strings from R/12_assets.R
r12_lines <- readLines(file.path(repo_root, "R", "12_assets.R"), encoding = "UTF-8", warn = FALSE)
raw_env <- new.env(parent = baseenv())
eval(parse(text = paste(r12_lines[5:3057], collapse = "\n")), envir = raw_env)
eval(parse(text = paste(r12_lines[3067:7633], collapse = "\n")), envir = raw_env)
raw_dir <- file.path(outdir, "raw_assets")
dir.create(raw_dir, recursive = TRUE, showWarnings = FALSE)
writeBin(charToRaw(paste0(raw_env$estilo_css, "\n")), file.path(raw_dir, "style.raw.css"))
writeBin(charToRaw(paste0(raw_env$script_js, "\n")), file.path(raw_dir, "script.raw.js"))

build_meta <- list(
  fixed_now_skopje = format(FIXED_TIME_POSIX, tz = "Europe/Skopje", format = "%Y-%m-%dT%H:%M:%S%z"),
  fixed_now_utc = format(FIXED_TIME_POSIX, tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ"),
  fixed_date = as.character(FIXED_DATE),
  build_timestamp_iso = BUILD_TIMESTAMP_ISO,
  build_timestamp_mk = BUILD_TIMESTAMP_MK,
  r_version = R.version.string,
  dplyr_version = as.character(packageVersion("dplyr")),
  stringr_version = as.character(packageVersion("stringr")),
  locale = Sys.getlocale(),
  git_head = tryCatch(trimws(system2("git", c("-C", repo_root, "rev-parse", "HEAD"), stdout = TRUE)), error = function(e) NA_character_),
  timings = timings
)
jsonlite::write_json(build_meta, file.path(outdir, "build_meta.json"), auto_unbox = TRUE, pretty = TRUE, na = "null")

# Helper to export data frame as JSONL with full precision and explicit nulls
write_jsonl_df <- function(df, path) {
  con <- file(path, open = "wb", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  if (!is.null(df) && nrow(df) > 0) {
    # Convert Date columns to ISO string explicitly
    df2 <- as.data.frame(df, stringsAsFactors = FALSE)
    for (col in names(df2)) {
      if (inherits(df2[[col]], "Date")) {
        df2[[col]] <- ifelse(is.na(df2[[col]]), NA_character_, format(df2[[col]], "%Y-%m-%d"))
      } else if (inherits(df2[[col]], "POSIXt")) {
        df2[[col]] <- ifelse(is.na(df2[[col]]), NA_character_, format(df2[[col]], tz = "Europe/Skopje", format = "%Y-%m-%dT%H:%M:%S%z"))
      }
    }
    jsonlite::stream_out(df2, con, verbose = FALSE, na = "null", digits = NA)
  }
}

# --- 5. Export golden datasets ---
if (opts$export_data) {
  t_exp <- elapsed_now()
  data_dir <- file.path(outdir, "data")
  dir.create(data_dir, recursive = TRUE, showWarnings = FALSE)

  df_objects <- c(
    "partidos_df", "apariciones_df", "goles_df_unificado", "tarjetas_df_unificado",
    "arbitros_df", "estadios_df", "staff_df",
    "jugadoras_stats_df", "stats_clasificacion_por_comp_df",
    "stats_forma_por_comp_df", "forma_reciente_por_equipo_cat_df",
    "stats_goleadoras_por_comp_df", "stats_sanciones_por_comp_df",
    "stats_porteras_por_comp_df",
    "career_summary_jugadoras_df", "stats_equipos_por_temporada_df",
    "stats_jugadoras_por_equipo_temporada_df", "stats_arbitros_por_temporada_df",
    "stats_staff_por_temporada_df",
    "national_team_career_summary_df", "national_team_career_by_category_df",
    "entidades_maestro_df", "competiciones_unicas_df", "mapeo_completo_df",
    "posiciones_procesadas_df", "id_mapping_heuristic", "sanciones_clubes_df",
    "official_results_df", "penalty_results_df", "cancelled_matches_rules",
    "club_continuity_df", "rec_honours_raw", "rec_partidos_base",
    "competiciones_archivo"
  )

  data_summary <- list()
  for (nm in df_objects) {
    if (exists(nm, envir = .GlobalEnv, inherits = FALSE)) {
      obj <- get(nm, envir = .GlobalEnv, inherits = FALSE)
      if (is.data.frame(obj)) {
        out_p <- file.path(data_dir, paste0(nm, ".jsonl"))
        write_jsonl_df(obj, out_p)
        data_summary[[nm]] <- list(rows = nrow(obj), cols = names(obj))
      }
    }
  }

  # Non-dataframe objects from entorno_procesado + auxiliary vectors/lists
  json_objects <- c(
    "textos", "IDIOMAS_SOPORTADOS", "nombres_carpetas_relativos",
    "estilos_clasificacion_data", "nombres_archivos_traducidos",
    "player_ids_to_skip", "team_names_to_skip_mk", "referee_ids_to_skip",
    "stadium_ids_to_skip", "staff_names_to_skip", "partidos_firmas_actuales",
    "cancelled_matches_ids", "cancelled_competition_ids", "mapa_nombres_latinos",
    "staff_reversed_stale_slugs"
  )
  for (nm in json_objects) {
    if (exists(nm, envir = .GlobalEnv, inherits = FALSE)) {
      obj <- get(nm, envir = .GlobalEnv, inherits = FALSE)
      out_p <- file.path(data_dir, paste0(nm, ".json"))
      # Preserve names for named character vectors
      if (is.atomic(obj) && !is.null(names(obj))) {
        jsonlite::write_json(as.list(obj), out_p, auto_unbox = TRUE, pretty = FALSE, na = "null", digits = NA)
      } else {
        jsonlite::write_json(obj, out_p, auto_unbox = TRUE, pretty = FALSE, na = "null", digits = NA)
      }
      data_summary[[nm]] <- list(type = class(obj)[1], length = length(obj))
    }
  }

  # Champions per competition (using obtener_campeon_competicion from 13_html_generation.R)
  if (exists("competiciones_archivo") && exists("obtener_campeon_competicion")) {
    champs <- purrr::map_dfr(seq_len(nrow(competiciones_archivo)), function(i) {
      row <- competiciones_archivo[i, ]
      res <- obtener_campeon_competicion(row)
      tibble::tibble(
        competicion_id = as.character(row$competicion_id[1]),
        competicion_nombre = as.character(row$competicion_nombre[1]),
        competicion_temporada = as.character(row$competicion_temporada[1]),
        team = if (!is.null(res) && !is.null(res$team)) as.character(res$team) else NA_character_,
        label_key = if (!is.null(res) && !is.null(res$label_key)) as.character(res$label_key) else NA_character_,
        status_key = if (!is.null(res) && !is.null(res$status_key)) as.character(res$status_key) else NA_character_
      )
    })
    write_jsonl_df(champs, file.path(data_dir, "champions.jsonl"))
    data_summary[["champions"]] <- list(rows = nrow(champs), cols = names(champs))
  }

  # Records streaks for all 4 scopes (win & unbeaten)
  if (exists("rec_partidos_base") && exists("rec_compute_streaks")) {
    scopes <- list(
      prva = rec_partidos_base %>% dplyr::filter(is_prva),
      senior = rec_partidos_base %>% dplyr::filter(cat_key == "category_senior"),
      youth = rec_partidos_base %>% dplyr::filter(cat_key == "category_youth"),
      cadet = rec_partidos_base %>% dplyr::filter(cat_key == "category_cadet")
    )
    streaks_out <- list()
    for (sc in names(scopes)) {
      w <- rec_compute_streaks(scopes[[sc]], mode = "win", top_n = 8L)
      u <- rec_compute_streaks(scopes[[sc]], mode = "unbeaten", top_n = 8L)
      if (nrow(w) > 0 && "d_end" %in% names(w)) w$d_end <- format(w$d_end, "%Y-%m-%d")
      if (nrow(u) > 0 && "d_end" %in% names(u)) u$d_end <- format(u$d_end, "%Y-%m-%d")
      streaks_out[[sc]] <- list(win = w, unbeaten = u)
    }
    jsonlite::write_json(streaks_out, file.path(data_dir, "records_streaks.json"), auto_unbox = TRUE, pretty = TRUE, na = "null")
  }

  jsonlite::write_json(data_summary, file.path(data_dir, "_summary.json"), auto_unbox = TRUE, pretty = TRUE)
  message(sprintf("[golden] exported golden datasets in %.2fs", elapsed_now() - t_exp))
}

# --- 6. Export function oracles ---
if (opts$export_oracles) {
  t_orc <- elapsed_now()
  orc_dir <- file.path(outdir, "oracles")
  dir.create(orc_dir, recursive = TRUE, showWarnings = FALSE)

  # Load scrape.R into an isolated environment (guard sys.nframe()==0L prevents main())
  sc_env <- new.env(parent = .GlobalEnv)
  suppressPackageStartupMessages({
    library(lubridate)
    library(readr)
  })
  source(file.path(repo_root, "scrape.R"), local = sc_env, encoding = "UTF-8")

  # Raw strings from actas_cache.rds for broad corpus coverage
  raw_cache <- readRDS(file.path(repo_root, "actas_cache.rds"))

  # 6.1 generar_id_seguro
  slug_inputs <- unique(na.omit(c(
    jugadoras_stats_df$PlayerName_mk,
    partidos_df$local, partidos_df$visitante,
    resolver_club_canonico(unique(na.omit(c(partidos_df$local, partidos_df$visitante)))),
    if (!is.null(club_continuity_df)) c(club_continuity_df$old_name, club_continuity_df$new_name) else character(0),
    arbitros_df$ime,
    estadios_df$estadio,
    staff_df$nombre,
    competiciones_unicas_df$competicion_nombre,
    paste(competiciones_unicas_df$competicion_nombre, competiciones_unicas_df$competicion_temporada),
    names(mapa_nombres_latinos),
    # Synthetic edge cases
    c(
      "", "   ", "Aleyna Yıldız", "Џи-Џи", "Шкендија", "Скопје 2014", "Брера Тиверија",
      "АС Јунајтед", "Żółć ŵ ŷ ß ø æ þ", "Foo / Bar   Baz", "__Leading__Trailing__",
      "Ѓорѓиоска-Блажеска Јована", "Азим Реџепи", "КУП на РМ 19/20", "ЖФК Cхашка 2023"
    )
  )))
  write_jsonl_df(
    tibble::tibble(input = slug_inputs, output = generar_id_seguro(slug_inputs)),
    file.path(orc_dir, "generar_id_seguro.jsonl")
  )

  # 6.2 latin_to_cyrillic (both R/10_data_processing.R and scrape.R copies)
  raw_latin_pool <- unique(na.omit(c(
    unlist(lapply(raw_cache, function(x) {
      c(
        x$partido_info$local, x$partido_info$visitante, x$partido_info$estadio, x$estadio,
        if (is.data.frame(x$goles) && nrow(x$goles) > 0) c(x$goles$equipo_jugadora, x$goles$equipo_acreditado) else NULL,
        if (is.data.frame(x$alineacion_local) && "nombre_latin" %in% names(x$alineacion_local)) x$alineacion_local$nombre_latin else NULL,
        if (is.data.frame(x$alineacion_visitante) && "nombre_latin" %in% names(x$alineacion_visitante)) x$alineacion_visitante$nombre_latin else NULL,
        if (is.data.frame(x$oficiales_delegacion) && "nombre" %in% names(x$oficiales_delegacion)) x$oficiales_delegacion$nombre else NULL,
        if (is.data.frame(x$staff_local) && "nombre" %in% names(x$staff_local)) x$staff_local$nombre else NULL,
        if (is.data.frame(x$staff_visitante) && "nombre" %in% names(x$staff_visitante)) x$staff_visitante$nombre else NULL
      )
    }), use.names = FALSE),
    # Synthetic digraph & edge cases
    c(
      "zh sh ch nj lj kj gj dz dj",
      "ZH SH CH NJ LJ KJ GJ DZ DJ",
      "dž Dž Xhaka Qerim Wael Xavi Yllza",
      "č š ž đ ć ç ë ü ö ä",
      "ЖФК ПЛАЧКОВИCА",
      "FK ATLETIKO/ZHFK",
      "Igralishte Pavel Shatev, Битола",
      "a-b aa-bb ab-cd-ef",
      "Stojanovski-Petrovski Filip",
      ""
    )
  )))
  write_jsonl_df(
    tibble::tibble(
      input = raw_latin_pool,
      is_latin = vapply(raw_latin_pool, is_latin, logical(1), USE.NAMES = FALSE),
      out_10 = latin_to_cyrillic(raw_latin_pool),
      out_scrape = sc_env$latin_to_cyrillic(raw_latin_pool)
    ),
    file.path(orc_dir, "latin_to_cyrillic.jsonl")
  )

  # 6.3 generar_terminos_busqueda
  search_pool <- unique(na.omit(c(
    jugadoras_stats_df$PlayerName_mk,
    jugadoras_stats_df$PlayerName_sq,
    jugadoras_stats_df$PlayerName_es,
    jugadoras_stats_df$PlayerName_en,
    entidades_maestro_df$original_name,
    entidades_maestro_df$translated_name_sq,
    entidades_maestro_df$translated_name_es,
    entidades_maestro_df$translated_name_en,
    competiciones_unicas_df$nombre_completo_mk,
    competiciones_unicas_df$nombre_completo_en,
    c("Dzhungla", "Schmidt", "Tchaikovsky", "Dghan", "Xhaka", "Shkendija", "Ahmet", "Philip", "llssrrttffnnmmppbbddggcczz", "Straße ß éèêë ñ ń ĺ")
  )))
  write_jsonl_df(
    tibble::tibble(input = search_pool, output = vapply(search_pool, generar_terminos_busqueda, character(1), USE.NAMES = FALSE)),
    file.path(orc_dir, "generar_terminos_busqueda.jsonl")
  )

  # 6.4 MAP_CYR_TO_LAT_DIACRITICS + str_to_title
  cyr_pool <- unique(na.omit(c(
    jugadoras_stats_df$PlayerName_mk,
    entidades_maestro_df$original_name,
    arbitros_df$ime,
    staff_df$nombre,
    c("Љуботен", "Џи-Џи", "Ѓорѓиоска-Блажеска Јована", "Шкендија", "Ѕвезда", "Ќиро", "Његош")
  )))
  cyr_trans <- stringr::str_to_title(stringr::str_replace_all(tolower(cyr_pool), MAP_CYR_TO_LAT_DIACRITICS))
  write_jsonl_df(
    tibble::tibble(input = cyr_pool, output = cyr_trans),
    file.path(orc_dir, "cyr_to_lat_diacritics.jsonl")
  )

  # 6.5 Minutes helpers
  min_pool <- sort(unique(c(
    goles_df_unificado$minuto,
    tarjetas_df_unificado$minuto,
    c(0L, 1L, 30L, 31L, 40L, 41L, 45L, 46L, 60L, 80L, 90L, 91L, 120L, 140L, 141L, 451L, 452L, 802L, 905L, 9010L, 1201L)
  )), na.last = TRUE)
  min_pool <- c(min_pool, NA_integer_)
  write_jsonl_df(
    tibble::tibble(
      minuto = min_pool,
      formatted = vapply(min_pool, formatear_minuto_partido, character(1)),
      sort_val = vapply(min_pool, calcular_minuto_sort, numeric(1)),
      descanso_60 = vapply(min_pool, function(m) minuto_jugado_descanso(m, 60), numeric(1)),
      descanso_80 = vapply(min_pool, function(m) minuto_jugado_descanso(m, 80), numeric(1)),
      descanso_90 = vapply(min_pool, function(m) minuto_jugado_descanso(m, 90), numeric(1))
    ),
    file.path(orc_dir, "minutes.jsonl")
  )

  # 6.6 ordenar_jornadas & crear_mapa_claves_ronda_copa
  jorn_pool <- unique(na.omit(c(
    as.character(partidos_df$jornada),
    c("1", "2", "10", "26", "1/64", "1/32", "1/16", "1/8", "1/4", "1/2", "3/4", "Финале", "Final", "Ф", "Бараж", "Коло 3")
  )))
  jsonlite::write_json(
    list(
      input = jorn_pool,
      asc = ordenar_jornadas(jorn_pool, descendente = FALSE),
      desc = ordenar_jornadas(jorn_pool, descendente = TRUE)
    ),
    file.path(orc_dir, "ordenar_jornadas.json"),
    auto_unbox = TRUE, pretty = TRUE
  )

  cup_comps <- competiciones_unicas_df %>%
    dplyr::filter(vapply(competicion_nombre, es_competicion_copa, logical(1)))
  cup_oracles <- lapply(seq_len(nrow(cup_comps)), function(i) {
    cn <- cup_comps$competicion_nombre[i]
    ct <- cup_comps$competicion_temporada[i]
    pc <- partidos_df %>% dplyr::filter(competicion_nombre == cn, competicion_temporada == ct)
    mk <- crear_mapa_claves_ronda_copa(pc)
    list(
      competicion_id = cup_comps$competicion_id[i],
      competicion_nombre = cn,
      competicion_temporada = ct,
      mapa = as.list(mk)
    )
  })
  jsonlite::write_json(cup_oracles, file.path(orc_dir, "cup_rounds.json"), auto_unbox = TRUE, pretty = TRUE)

  # 6.7 seleccionar_jornada_por_defecto_hub (every competition x 60 simulated dates)
  hub_rows <- list()
  for (i in seq_len(nrow(competiciones_unicas_df))) {
    cid <- competiciones_unicas_df$competicion_id[i]
    cn <- competiciones_unicas_df$competicion_nombre[i]
    ct <- competiciones_unicas_df$competicion_temporada[i]
    pc <- partidos_df %>% dplyr::filter(competicion_nombre == cn, competicion_temporada == ct)
    if (nrow(pc) == 0) next
    fechas <- sort(unique(na.omit(suppressWarnings(as.Date(trimws(as.character(pc$fecha)), format = "%d.%m.%Y")))))
    if (length(fechas) > 0) {
      # Pick up to 12 anchor dates across the competition and test -4..+4 days around them, capped at 60 dates
      anchors <- unique(fechas[unique(round(seq(1, length(fechas), length.out = min(12, length(fechas)))))])
      test_dates <- sort(unique(c(
        as.Date("2026-12-28"),
        min(fechas) - 10, max(fechas) + 10,
        unlist(lapply(anchors, function(d) as.character(d + c(-4, -3, -2, -1, 0, 1, 2, 3))))
      )))
      test_dates <- as.Date(test_dates)
      if (length(test_dates) > 60) {
        idx60 <- unique(round(seq(1, length(test_dates), length.out = 60)))
        test_dates <- test_dates[idx60]
      }
    } else {
      test_dates <- as.Date("2026-12-28")
    }
    j_ord <- ordenar_jornadas(unique(pc$jornada), descendente = FALSE)
    res_vec <- vapply(test_dates, function(dt) {
      val <- seleccionar_jornada_por_defecto_hub(pc, jornadas_comp = j_ord, fecha_ref_skopje = dt)
      if (is.null(val) || length(val) == 0) NA_character_ else as.character(val[1])
    }, character(1))
    hub_rows[[length(hub_rows) + 1L]] <- tibble::tibble(
      competicion_id = cid,
      fecha_ref = format(test_dates, "%Y-%m-%d"),
      default_round = res_vec
    )
  }
  write_jsonl_df(dplyr::bind_rows(hub_rows), file.path(orc_dir, "default_round_hub.jsonl"))

  # 6.8 Club continuity
  clubs_all <- unique(na.omit(c(
    partidos_df$local, partidos_df$visitante,
    if (!is.null(club_continuity_df)) c(club_continuity_df$old_name, club_continuity_df$new_name) else character(0)
  )))
  seasons_all <- sort(unique(na.omit(partidos_df$competicion_temporada)))
  cc_grid <- tidyr::expand_grid(club = clubs_all, season = seasons_all)
  cc_applied <- aplicar_club_continuity(cc_grid, columnas = "club", continuity_df = club_continuity_df, temporada_col = "season")
  write_jsonl_df(
    tibble::tibble(
      club = cc_grid$club,
      season = cc_grid$season,
      after_continuity = cc_applied$club,
      canonical = resolver_club_canonico(cc_grid$club),
      slug = generar_slug_club(cc_grid$club)
    ),
    file.path(orc_dir, "club_continuity.jsonl")
  )
  club_meta <- lapply(unique(resolver_club_canonico(clubs_all)), function(cl) {
    list(
      canonical = cl,
      aliases = obtener_aliases_club(cl),
      history = obtener_historial_nombres_club(cl)
    )
  })
  jsonlite::write_json(club_meta, file.path(orc_dir, "club_continuity_meta.json"), auto_unbox = TRUE, pretty = TRUE)

  # 6.9 Categories & obtener_temporada_actual
  cat_pairs <- partidos_df %>%
    dplyr::distinct(categoria, competicion_nombre) %>%
    dplyr::bind_rows(tibble::tibble(
      categoria = c(NA, "Сениори", "Младинци", "Кадети", "Пионери", "Млади Пионери", "Петлиња", "Помали петлиња", "Детска лига"),
      competicion_nombre = c("Прва ЖФЛ", "КУП на РМ за Жени", "Младинска лига", "Кадетска лига", "Пионерска лига", "Млади пионери", "Петлиња", "Помали петлиња", "Детска лига")
    )) %>%
    dplyr::distinct()
  write_jsonl_df(
    tibble::tibble(
      categoria = cat_pairs$categoria,
      competicion_nombre = cat_pairs$competicion_nombre,
      normalized = mapply(normalizar_categoria_competicion, cat_pairs$categoria, cat_pairs$competicion_nombre, USE.NAMES = FALSE),
      cat_key = mapply(obtener_clave_categoria_partido, cat_pairs$categoria, cat_pairs$competicion_nombre, USE.NAMES = FALSE)
    ),
    file.path(orc_dir, "categories.jsonl")
  )

  # obtener_temporada_actual across boundary dates
  boundary_dates <- as.Date(c(
    "2020-01-01", "2020-07-31", "2020-08-01", "2020-12-31",
    "2024-06-30", "2024-07-31", "2024-08-01",
    "2025-07-31", "2025-08-01", "2026-07-31", "2026-08-01", "2026-12-28", "2027-01-01"
  ))
  saved_fixed_date <- FIXED_DATE
  temp_vals <- vapply(boundary_dates, function(d) {
    assign("FIXED_DATE", d, envir = .GlobalEnv)
    obtener_temporada_actual()
  }, character(1))
  assign("FIXED_DATE", saved_fixed_date, envir = .GlobalEnv)
  write_jsonl_df(
    tibble::tibble(date = format(boundary_dates, "%Y-%m-%d"), season = temp_vals),
    file.path(orc_dir, "temporada_actual.jsonl")
  )

  # 6.10 Scraper state machine oracle (decidir_accion, calcular_ttl_minutos, parsear_minuto_web, es_temporada_vigente_o_futura)
  ahora_ref <- as.POSIXct("2026-10-15 14:00:00", tz = "Europe/Skopje")
  syn_tracking <- tibble::tibble(
    id_partido = c("101", "102", "103", "104", "105", "106", "107", "108", "109", "110", "111", "112", "113", "114", "115"),
    estado = c(
      "Archived",
      "Scheduled", "Scheduled", "Scheduled", "Scheduled", "Scheduled",
      "Unscheduled", "Unscheduled", "Unscheduled", "Unscheduled",
      "Live_Post", "Live_Post", "Live_Post",
      "Archived",
      "UnknownState"
    ),
    fecha_partido = as.POSIXct(c(
      "2026-10-10 14:00:00",
      "2026-10-15 11:30:00",  # >120 min past
      "2026-10-16 14:00:00",  # near (<=7d), fresh
      "2026-10-16 14:00:00",  # near (<=7d), stale
      "2026-10-28 14:00:00",  # mid (<=21d)
      "2026-11-25 14:00:00",  # far (>21d)
      NA, NA, NA, NA,
      "2026-10-14 14:00:00",  # Live_Post <48h
      "2026-10-12 10:00:00",  # Live_Post >48h, fresh
      "2026-10-12 10:00:00",  # Live_Post >48h, stale
      "2026-10-05 14:00:00",  # Archived sibling in round 5
      "2026-10-20 14:00:00"
    ), tz = "Europe/Skopje"),
    ultima_consulta = as.POSIXct(c(
      "2026-10-11 10:00:00",
      "2026-10-15 13:50:00",
      "2026-10-15 13:00:00",  # 60m ago (<150)
      "2026-10-15 10:00:00",  # 240m ago (>=150)
      "2026-10-15 05:00:00",  # 540m ago (<720)
      "2026-10-14 14:00:00",  # 24h ago (<48h)
      "2026-10-15 13:00:00",  # Unscheduled, fresh, not in cache, current season -> preload
      "2026-10-15 13:00:00",  # Unscheduled, fresh, in cache -> skip_unscheduled_fresh
      "2026-10-15 07:00:00",  # Unscheduled, stale, sibling archived -> scrape_ambos
      "2026-10-15 07:00:00",  # Unscheduled, stale, no sibling archived -> scrape_programacion
      "2026-10-15 13:55:00",
      "2026-10-15 13:00:00",
      "2026-10-15 10:00:00",
      "2026-10-06 10:00:00",
      "2026-10-15 13:00:00"
    ), tz = "Europe/Skopje"),
    intentos_izvestaj = c(1L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 1L, 2L, 2L, 1L, 0L),
    tiene_datos_completos = c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE),
    competicion_nombre = c("Прва ЖФЛ", rep("Прва ЖФЛ", 14)),
    competicion_temporada = c("26/27", rep("26/27", 8), "25/26", rep("26/27", 5)),
    fecha_str = rep(NA_character_, 15),
    hora_str = rep(NA_character_, 15),
    estadio = rep(NA_character_, 15),
    jornada = c("1", "2", "3", "3", "4", "6", "7", "7", "5", "8", "2", "2", "2", "5", "9")
  )
  excl_syn <- list(ids = c("201", "202"), reglas = tibble::tibble())
  cache_ids_syn <- c("101", "108", "109", "110", "114", "201", "301")
  test_ids_sm <- c(syn_tracking$id_partido, "201", "202", "301", "999")
  sm_rows <- list()
  for (fc in c(FALSE, TRUE)) {
    for (tid in test_ids_sm) {
      act <- sc_env$decidir_accion(tid, syn_tracking, excl_syn, cache_ids_syn, ahora_ref, force_schedule_check = fc)
      idx <- which(syn_tracking$id_partido == tid)
      ttl <- if (length(idx) > 0) sc_env$calcular_ttl_minutos(tid, syn_tracking$estado[idx[1]], syn_tracking$fecha_partido[idx[1]], ahora_ref) else NA_real_
      sm_rows[[length(sm_rows) + 1L]] <- tibble::tibble(
        id_partido = tid,
        force_schedule_check = fc,
        action = act,
        ttl_min = ttl
      )
    }
  }
  write_jsonl_df(dplyr::bind_rows(sm_rows), file.path(orc_dir, "scraper_state_machine.jsonl"))
  jsonlite::write_json(
    list(
      ahora = format(ahora_ref, tz = "Europe/Skopje", format = "%Y-%m-%dT%H:%M:%S%z"),
      tracking = syn_tracking %>% dplyr::mutate(
        fecha_partido = ifelse(is.na(fecha_partido), NA_character_, format(fecha_partido, tz = "Europe/Skopje", format = "%Y-%m-%dT%H:%M:%S%z")),
        ultima_consulta = ifelse(is.na(ultima_consulta), NA_character_, format(ultima_consulta, tz = "Europe/Skopje", format = "%Y-%m-%dT%H:%M:%S%z"))
      ),
      exclusiones_ids = excl_syn$ids,
      cache_ids = cache_ids_syn,
      parsear_minuto_web = lapply(c("45'", "45+2'", "90+5", "1'", "0", "120+3", "", NA), function(s) {
        list(input = s, output = sc_env$parsear_minuto_web(s))
      }),
      es_temporada_vigente_o_futura = lapply(c("24/25", "25/26", "26/27", "27/28", "2025/26", "2026/2027", "", NA), function(s) {
        list(input = s, output = sc_env$es_temporada_vigente_o_futura(s, ahora_ref))
      })
    ),
    file.path(orc_dir, "scraper_state_machine_fixture.json"),
    auto_unbox = TRUE, pretty = TRUE, na = "null"
  )

  # 6.11 Macedonian collation oracle (stringr::str_sort locale="mk")
  clubs_canon_u <- unique(na.omit(resolver_club_canonico(c(partidos_df$local, partidos_df$visitante))))
  players_mk_u <- unique(na.omit(jugadoras_stats_df$PlayerName_mk))
  mk_edges <- c("Љуботен", "Левски", "Његош", "Напредок", "Џи-Џи", "Драгон", "Ѓорче", "Габер", "Ќиро", "Кочани", "Ѕвезда", "Здравје", "ЖФК", "Шкендија", "Четврт", "АС Јунајтед", "11 Октомври")
  jsonlite::write_json(
    list(
      clubs_sorted_mk = stringr::str_sort(clubs_canon_u, locale = "mk"),
      players_sorted_mk = stringr::str_sort(players_mk_u, locale = "mk"),
      edges_sorted_mk = stringr::str_sort(mk_edges, locale = "mk")
    ),
    file.path(orc_dir, "mk_collation.json"),
    auto_unbox = TRUE, pretty = TRUE
  )

  message(sprintf("[golden] exported function oracles in %.2fs", elapsed_now() - t_orc))
}

message("[golden] DONE.")
