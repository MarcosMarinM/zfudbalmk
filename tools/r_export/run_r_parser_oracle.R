#!/usr/bin/env Rscript
# tools/r_export/run_r_parser_oracle.R
# Evaluates scrape.R's parsear_najava, parsear_informe_web, enriquecer_con_najava,
# and construir_registro_programado directly on local fixture HTML files in
# golden/ffm_fixtures/ with mocked get_delegiranje_data (zero network calls).

suppressPackageStartupMessages({
  library(jsonlite)
  library(tibble)
  library(dplyr)
})

fixtures_dir <- "golden/ffm_fixtures"
manifest <- jsonlite::fromJSON(file.path(fixtures_dir, "manifest.json"), simplifyVector = FALSE)

sc_env <- new.env(parent = .GlobalEnv)
source("scrape.R", local = sc_env, encoding = "UTF-8")

# Load pre-saved delegiranje rows from fixture directory (no network!)
deleg_map <- list()
for (item in manifest) {
  mid <- as.character(item$id_partido)
  dp <- file.path(fixtures_dir, mid, "delegiranje.json")
  if (file.exists(dp)) {
    dj <- jsonlite::fromJSON(dp, simplifyVector = FALSE)
    if (length(dj$rows) > 0) {
      deleg_map[[mid]] <- tibble(
        rol = vapply(dj$rows, function(r) as.character(r$rol), character(1)),
        nombre = vapply(dj$rows, function(r) as.character(r$nombre), character(1))
      )
    } else {
      deleg_map[[mid]] <- tibble(rol = character(), nombre = character())
    }
  }
}

sc_env$get_delegiranje_data <- function(match_id, ss_token = NULL, priorizar_scheduled = FALSE, solo_scheduled = FALSE) {
  id_chr <- as.character(match_id)
  if (id_chr %in% names(deleg_map)) return(deleg_map[[id_chr]])
  tibble(rol = character(), nombre = character())
}

ahora_fixed <- as.POSIXct("2026-12-28 12:00:00", tz = "Europe/Skopje")

df_to_list <- function(d) {
  if (is.null(d) || !is.data.frame(d) || nrow(d) == 0L) return(list())
  out <- vector("list", nrow(d))
  for (i in seq_len(nrow(d))) {
    row <- list()
    for (col in names(d)) {
      v <- d[[col]][i]
      if (is.na(v)) row[[col]] <- NULL
      else if (is.logical(v)) row[[col]] <- v
      else if (is.integer(v)) row[[col]] <- v
      else row[[col]] <- as.character(v)
    }
    out[[i]] <- row
  }
  out
}

s_val <- function(v) {
  if (is.null(v) || length(v) == 0 || is.na(v[1])) return(NULL)
  v[1]
}

serialize_najava <- function(n) {
  if (is.null(n)) return(NULL)
  if (is.na(n$equipo_local_cyr) && is.na(n$equipo_visitante_cyr)) {
    return(list(empty = TRUE))
  }
  list(
    empty = FALSE,
    equipo_local_cyr = s_val(n$equipo_local_cyr),
    equipo_visitante_cyr = s_val(n$equipo_visitante_cyr),
    competicion_najava = s_val(n$competicion_najava),
    competicion_season = s_val(n$competicion_season),
    jugadoras_local = df_to_list(n$jugadoras_local),
    jugadoras_visitante = df_to_list(n$jugadoras_visitante),
    staff_local = df_to_list(n$staff_local),
    staff_visitante = df_to_list(n$staff_visitante),
    entrenador_local = s_val(n$entrenador_local),
    entrenador_visitante = s_val(n$entrenador_visitante),
    arbitro_principal_nombre = s_val(n$arbitro_principal_nombre),
    arbitro_asist_1_nombre = s_val(n$arbitro_asist_1_nombre),
    arbitro_asist_2_nombre = s_val(n$arbitro_asist_2_nombre),
    arbitro_asist_4_nombre = s_val(n$arbitro_asist_4_nombre),
    delegado_nombre = s_val(n$delegado_nombre),
    kontrolor = s_val(n$kontrolor),
    var_1_nombre = s_val(n$var_1_nombre),
    var_2_nombre = s_val(n$var_2_nombre),
    var_3_nombre = s_val(n$var_3_nombre),
    fecha_hora_partido = if (is.null(n$fecha_hora_partido) || is.na(n$fecha_hora_partido)) NULL else format(n$fecha_hora_partido, tz = "Europe/Skopje", format = "%Y-%m-%dT%H:%M:%S%z"),
    fecha_str = s_val(n$fecha_str),
    hora_str = s_val(n$hora_str),
    tiene_hora_exacta = isTRUE(n$tiene_hora_exacta),
    estadio = s_val(n$estadio),
    jornada = s_val(n$jornada),
    competicion_completa = s_val(n$competicion_completa),
    oficiales_delegacion = df_to_list(n$oficiales_delegacion),
    delegiranje_consultado = isTRUE(n$delegiranje_consultado)
  )
}

serialize_match <- function(m) {
  if (is.null(m)) return(NULL)
  pi <- df_to_list(m$partido_info)[[1]]
  list(
    partido_info = pi,
    goles = df_to_list(m$goles),
    tarjetas = df_to_list(m$tarjetas),
    alineacion_local = df_to_list(m$alineacion_local),
    alineacion_visitante = df_to_list(m$alineacion_visitante),
    cambios_local = df_to_list(m$cambios_local),
    cambios_visitante = df_to_list(m$cambios_visitante),
    arbitro_principal_nombre = s_val(m$arbitro_principal_nombre),
    arbitro_asist_1_nombre = s_val(m$arbitro_asist_1_nombre),
    arbitro_asist_2_nombre = s_val(m$arbitro_asist_2_nombre),
    arbitro_asist_4_nombre = s_val(m$arbitro_asist_4_nombre),
    delegado_nombre = s_val(m$delegado_nombre),
    kontrolor = s_val(m$kontrolor),
    var_1_nombre = s_val(m$var_1_nombre),
    var_2_nombre = s_val(m$var_2_nombre),
    var_3_nombre = s_val(m$var_3_nombre),
    estadio = s_val(m$estadio),
    oficiales_delegacion = df_to_list(m$oficiales_delegacion),
    staff_local = df_to_list(m$staff_local),
    staff_visitante = df_to_list(m$staff_visitante),
    entrenador_local = s_val(m$entrenador_local),
    entrenador_visitante = s_val(m$entrenador_visitante)
  )
}

oracle <- list()
for (item in manifest) {
  mid <- as.character(item$id_partido)
  naj_p <- file.path(fixtures_dir, mid, "najava.html")
  izv_p <- file.path(fixtures_dir, mid, "izvestaj.html")

  naj <- if (file.exists(naj_p)) {
    tryCatch(sc_env$parsear_najava(naj_p, mid, ss_token = "MOCK", consultar_delegiranje = TRUE, ahora = ahora_fixed), error = function(e) NULL)
  } else NULL

  cinfo <- list(
    competition_name = if (!is.null(naj) && !is.null(naj$competicion_najava)) naj$competicion_najava else NA_character_,
    season = if (!is.null(naj) && !is.null(naj$competicion_season)) naj$competicion_season else NA_character_
  )
  izv <- if (file.exists(izv_p)) {
    tryCatch(
      sc_env$parsear_informe_web(
        izv_p, mid, cinfo, ss_token = "MOCK",
        delegacion_precargada = if (!is.null(naj)) naj$oficiales_delegacion else NULL,
        delegiranje_ya_consultado = !is.null(naj) && isTRUE(naj$delegiranje_consultado)
      ),
      error = function(e) list(.error = e$message)
    )
  } else NULL

  enriched <- if (!is.null(izv) && is.null(izv$.error) && !is.null(naj)) {
    sc_env$enriquecer_con_najava(izv, naj)
  } else NULL

  prog <- if (!is.null(naj) && !(is.na(naj$equipo_local_cyr) && is.na(naj$equipo_visitante_cyr))) {
    sc_env$construir_registro_programado(mid, naj)
  } else NULL

  oracle[[mid]] <- list(
    id_partido = mid,
    label = item$label,
    najava = serialize_najava(naj),
    izvestaj = if (!is.null(izv) && !is.null(izv$.error)) list(error = izv$.error) else serialize_match(izv),
    enriched = serialize_match(enriched),
    programado = serialize_match(prog)
  )
}

out_p <- file.path(fixtures_dir, "r_parser_oracle.json")
jsonlite::write_json(oracle, out_p, auto_unbox = TRUE, pretty = TRUE, null = "null", na = "null")
message(sprintf("[r_parser_oracle] Wrote %d fixture oracles to %s", length(oracle), out_p))
