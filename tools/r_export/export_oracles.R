#!/usr/bin/env Rscript
# tools/r_export/export_oracles.R
# Fast standalone oracle exporter (~5-10s) using the already-built
# golden/entorno_procesado.RData + R/08_functions.R + R/09_data_loading.R +
# R/10_data_processing.R (latin_to_cyrillic/is_latin) + scrape.R.

repo_root <- normalizePath(getwd(), mustWork = TRUE)
outdir <- file.path(repo_root, "golden")
orc_dir <- file.path(outdir, "oracles")
dir.create(orc_dir, recursive = TRUE, showWarnings = FALSE)

# Isolated temp workdir so sourcing 08_functions.R/09_data_loading.R does not touch workspace docs/
tmp_work <- file.path(outdir, "_work_oracles")
if (dir.exists(tmp_work)) unlink(tmp_work, recursive = TRUE, force = FALSE)
dir.create(tmp_work, recursive = TRUE, showWarnings = FALSE)
on.exit(unlink(tmp_work, recursive = TRUE, force = FALSE), add = TRUE)

for (name in unique(c(
  "R", "Logos", "scrape.R", "favicon.png", "actas_cache.rds", "tracking.rds",
  list.files(repo_root, pattern = "\\.txt$", full.names = FALSE),
  list.files(repo_root, pattern = "\\.xlsx$", full.names = FALSE)
))) {
  src <- file.path(repo_root, name)
  if (file.exists(src)) file.symlink(src, file.path(tmp_work, name))
}

Sys.setenv(TZ = "Europe/Skopje")
FIXED_TIME_POSIX <- as.POSIXct("2026-12-28 12:00:00", tz = "Europe/Skopje")
FIXED_DATE <- as.Date("2026-12-28")
Sys.time <- function() FIXED_TIME_POSIX
Sys.Date <- function() FIXED_DATE

setwd(tmp_work)
t0 <- base::proc.time()[["elapsed"]]

source("R/07_setup.R", encoding = "UTF-8")
source("R/08_functions.R", encoding = "UTF-8")
source("R/09_data_loading.R", encoding = "UTF-8")

# Load processed datasets from golden/entorno_procesado.RData
load(file.path(outdir, "entorno_procesado.RData"), envir = .GlobalEnv)

# Load is_latin and latin_to_cyrillic from R/10_data_processing.R (lines 31-65)
r10_lines <- readLines(file.path(repo_root, "R", "10_data_processing.R"), encoding = "UTF-8", warn = FALSE)
# Find exact bounds of is_latin and latin_to_cyrillic definitions
start_idx <- which(grepl("^is_latin\\s*<-\\s*function", r10_lines))[1]
end_idx <- which(grepl("^# Apply Cyrillic conversion|^# 10\\.0\\.2\\.|^resultados_exitosos\\s*<-\\s*map", r10_lines))
end_idx <- end_idx[end_idx > start_idx][1] - 1L
eval(parse(text = paste(r10_lines[start_idx:end_idx], collapse = "\n")), envir = .GlobalEnv)

# Load scrape.R into an isolated environment (guard sys.nframe()==0L prevents main())
sc_env <- new.env(parent = .GlobalEnv)
suppressPackageStartupMessages({
  library(lubridate)
  library(readr)
})
source(file.path(repo_root, "scrape.R"), local = sc_env, encoding = "UTF-8")

write_jsonl_df <- function(df, path) {
  con <- file(path, open = "wb", encoding = "UTF-8")
  on.exit(close(con), add = TRUE)
  if (!is.null(df) && nrow(df) > 0) {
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

resume_mode <- "--resume" %in% commandArgs(trailingOnly = TRUE)
should_write <- function(fname) {
  p <- file.path(orc_dir, fname)
  !resume_mode || !file.exists(p) || file.info(p)$size == 0
}

raw_cache <- if (should_write("latin_to_cyrillic.jsonl")) readRDS(file.path(repo_root, "actas_cache.rds")) else NULL

# 1. generar_id_seguro
if (should_write("generar_id_seguro.jsonl")) {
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
}

# 2. latin_to_cyrillic (both R/10_data_processing.R and scrape.R copies)
if (should_write("latin_to_cyrillic.jsonl")) {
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
}

# 3. generar_terminos_busqueda
if (should_write("generar_terminos_busqueda.jsonl")) {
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
}

# 4. MAP_CYR_TO_LAT_DIACRITICS + str_to_title
if (should_write("cyr_to_lat_diacritics.jsonl")) {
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
}

# 5. Minutes helpers
if (should_write("minutes.jsonl")) {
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
}

# 6. ordenar_jornadas & crear_mapa_claves_ronda_copa
if (should_write("cup_rounds.json")) {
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
}

# 7. seleccionar_jornada_por_defecto_hub (every competition x up to 60 simulated dates)
if (should_write("default_round_hub.jsonl")) {
hub_rows <- list()
for (i in seq_len(nrow(competiciones_unicas_df))) {
  cid <- competiciones_unicas_df$competicion_id[i]
  cn <- competiciones_unicas_df$competicion_nombre[i]
  ct <- competiciones_unicas_df$competicion_temporada[i]
  pc <- partidos_df %>% dplyr::filter(competicion_nombre == cn, competicion_temporada == ct)
  if (nrow(pc) == 0) next
  fechas <- sort(unique(na.omit(suppressWarnings(as.Date(trimws(as.character(pc$fecha)), format = "%d.%m.%Y")))))
  if (length(fechas) > 0) {
    anchors <- unique(fechas[unique(round(seq(1, length(fechas), length.out = min(12, length(fechas)))))])
    test_dates <- sort(unique(as.Date(c(
      "2026-12-28",
      as.character(min(fechas) - 10), as.character(max(fechas) + 10),
      unlist(lapply(anchors, function(d) as.character(d + c(-4, -3, -2, -1, 0, 1, 2, 3))))
    ))))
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
}

# 8. Club continuity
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

# 9. Categories & obtener_temporada_actual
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

# 10. Scraper state machine oracle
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
    "2026-10-15 11:30:00",
    "2026-10-16 14:00:00",
    "2026-10-16 14:00:00",
    "2026-10-28 14:00:00",
    "2026-11-25 14:00:00",
    NA, NA, NA, NA,
    "2026-10-14 14:00:00",
    "2026-10-12 10:00:00",
    "2026-10-12 10:00:00",
    "2026-10-05 14:00:00",
    "2026-10-20 14:00:00"
  ), tz = "Europe/Skopje"),
  ultima_consulta = as.POSIXct(c(
    "2026-10-11 10:00:00",
    "2026-10-15 13:50:00",
    "2026-10-15 13:00:00",
    "2026-10-15 10:00:00",
    "2026-10-15 05:00:00",
    "2026-10-14 14:00:00",
    "2026-10-15 13:00:00",
    "2026-10-15 13:00:00",
    "2026-10-15 07:00:00",
    "2026-10-15 07:00:00",
    "2026-10-15 13:55:00",
    "2026-10-15 13:00:00",
    "2026-10-15 10:00:00",
    "2026-10-06 10:00:00",
    "2026-10-15 13:00:00"
  ), tz = "Europe/Skopje"),
  intentos_izvestaj = c(1L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 0L, 1L, 2L, 2L, 1L, 0L),
  tiene_datos_completos = c(TRUE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, FALSE, TRUE, FALSE),
  competicion_nombre = rep("Прва ЖФЛ", 15),
  competicion_temporada = c(rep("26/27", 9), "25/26", rep("26/27", 5)),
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

# 11. Macedonian collation oracle (stringr::str_sort locale="mk")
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

message(sprintf("[oracles] DONE in %.2fs", base::proc.time()[["elapsed"]] - t0))
