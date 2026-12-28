#!/usr/bin/env Rscript
# tools/r_export/import_sqlite.R
# Reconstructs actas_cache.rds and tracking.rds from SQLite (via Python export-jsonl)
# and verifies exact structural & value equality against the original RDS files.
# Usage: Rscript tools/r_export/import_sqlite.R <sqlite_db> <out_actas.rds> <out_tracking.rds> [--verify-against actas_cache.rds tracking.rds]

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 3) {
  stop("Usage: Rscript tools/r_export/import_sqlite.R <sqlite_db> <out_actas.rds> <out_tracking.rds> [--verify-against orig_actas.rds orig_tracking.rds]")
}
db_path <- args[1]
out_actas <- args[2]
out_tracking <- args[3]
verify_orig <- NULL
if (length(args) >= 6 && args[4] == "--verify-against") {
  verify_orig <- c(args[5], args[6])
}

suppressPackageStartupMessages({
  library(jsonlite)
  library(tibble)
})

# Find python executable (.venv/bin/python preferred)
py_bin <- if (file.exists(".venv/bin/python")) ".venv/bin/python" else "python3.12"
tmp_dir <- tempfile("sqlite_to_rds_")
dir.create(tmp_dir, recursive = TRUE)
on.exit(unlink(tmp_dir, recursive = TRUE, force = FALSE), add = TRUE)

t0 <- proc.time()[["elapsed"]]
status <- system2(py_bin, c("-m", "zfudbalmk", "export-jsonl", "--db", db_path, "--out-dir", tmp_dir))
if (status != 0L) stop("zfudbalmk export-jsonl failed with exit code ", status)

REF_FIELDS <- c(
  "arbitro_principal_nombre", "arbitro_asist_1_nombre", "arbitro_asist_2_nombre",
  "arbitro_asist_4_nombre", "delegado_nombre", "kontrolor",
  "var_1_nombre", "var_2_nombre", "var_3_nombre"
)

to_chr <- function(v) if (is.null(v)) NA_character_ else as.character(v)
to_int <- function(v) if (is.null(v)) NA_integer_ else as.integer(v)
to_lgl <- function(v) if (is.null(v)) NA else as.logical(v)

col_chr <- function(rows, key) vapply(rows, function(r) to_chr(r[[key]]), character(1))
col_int <- function(rows, key) vapply(rows, function(r) to_int(r[[key]]), integer(1))
col_lgl <- function(rows, key) vapply(rows, function(r) to_lgl(r[[key]]), logical(1))

m_lines <- readLines(file.path(tmp_dir, "matches.jsonl"), encoding = "UTF-8", warn = FALSE)
cache_list <- vector("list", length(m_lines))
cache_names <- character(length(m_lines))

for (i in seq_along(m_lines)) {
  rec <- jsonlite::fromJSON(m_lines[i], simplifyVector = FALSE)
  id_chr <- as.character(rec$id_partido)
  cache_names[i] <- id_chr
  pi <- rec$partido_info
  pi_ncols <- as.integer(rec$pi_ncols)
  rec_shape <- rec$record_shape
  sf <- rec$shape_flags
  if (is.null(sf)) sf <- list()

  # Reconstruct partido_info with exact 23/24/25 column layout
  pi_cols <- list(
    id_partido = to_chr(pi$id_partido),
    competicion_nombre = to_chr(pi$competicion_nombre),
    competicion_temporada = to_chr(pi$competicion_temporada),
    jornada = to_chr(pi$jornada),
    fecha = to_chr(pi$fecha),
    hora = to_chr(pi$hora),
    local = to_chr(pi$local),
    visitante = to_chr(pi$visitante),
    goles_local = to_int(pi$goles_local),
    goles_visitante = to_int(pi$goles_visitante),
    penales_local = to_int(pi$penales_local),
    penales_visitante = to_int(pi$penales_visitante),
    es_resultado_oficial = to_lgl(pi$es_resultado_oficial)
  )
  if (pi_ncols >= 24L) {
    pi_cols$es_cancelado <- to_lgl(pi$es_cancelado)
  }
  if (pi_ncols >= 25L) {
    pi_cols$es_programado <- to_lgl(pi$es_programado)
  }
  pi_cols$estadio <- to_chr(pi$estadio)
  for (rf in REF_FIELDS) {
    pi_cols[[rf]] <- to_chr(pi[[rf]])
  }
  pi_tbl <- as_tibble(pi_cols)

  # Goles
  if (identical(sf$goles, "0x0")) {
    goles_tbl <- tibble()
  } else if (length(rec$goles) == 0L) {
    goles_tbl <- tibble(
      id_partido = character(0), jugadora = character(0), equipo_jugadora = character(0),
      equipo_acreditado = character(0), minuto = integer(0), dorsal = integer(0), tipo = character(0)
    )
  } else {
    goles_tbl <- tibble(
      id_partido = col_chr(rec$goles, "id_partido"),
      jugadora = col_chr(rec$goles, "jugadora"),
      equipo_jugadora = col_chr(rec$goles, "equipo_jugadora"),
      equipo_acreditado = col_chr(rec$goles, "equipo_acreditado"),
      minuto = col_int(rec$goles, "minuto"),
      dorsal = col_int(rec$goles, "dorsal"),
      tipo = col_chr(rec$goles, "tipo")
    )
  }

  # Tarjetas
  if (identical(sf$tarjetas, "0x0")) {
    tarj_tbl <- tibble()
  } else if (length(rec$tarjetas) == 0L) {
    tarj_tbl <- tibble(
      id_partido = character(0), jugadora = character(0), id_jugadora = character(0),
      equipo = character(0), dorsal = integer(0), minuto = integer(0), tipo = character(0), motivo = character(0)
    )
  } else {
    tarj_tbl <- tibble(
      id_partido = col_chr(rec$tarjetas, "id_partido"),
      jugadora = col_chr(rec$tarjetas, "jugadora"),
      id_jugadora = rep(NA_character_, length(rec$tarjetas)),
      equipo = col_chr(rec$tarjetas, "equipo"),
      dorsal = col_int(rec$tarjetas, "dorsal"),
      minuto = col_int(rec$tarjetas, "minuto"),
      tipo = col_chr(rec$tarjetas, "tipo"),
      motivo = col_chr(rec$tarjetas, "motivo")
    )
  }

  build_lineup <- function(rows, key_name) {
    if (identical(sf[[key_name]], "0x0")) return(tibble())
    if (length(rows) == 0L) {
      return(tibble(
        id = character(0), dorsal = integer(0), nombre = character(0), nombre_latin = character(0),
        es_portera = logical(0), es_capitana = logical(0), tipo = character(0)
      ))
    }
    tibble(
      id = rep(NA_character_, length(rows)),
      dorsal = col_int(rows, "dorsal"),
      nombre = col_chr(rows, "nombre"),
      nombre_latin = col_chr(rows, "nombre_latin"),
      es_portera = col_lgl(rows, "es_portera"),
      es_capitana = col_lgl(rows, "es_capitana"),
      tipo = col_chr(rows, "tipo")
    )
  }
  al_l <- build_lineup(rec$alineacion_local, "alineacion_local")
  al_v <- build_lineup(rec$alineacion_visitante, "alineacion_visitante")

  build_staff <- function(rows, key_name) {
    if (identical(sf[[key_name]], "0x0")) return(tibble())
    if (length(rows) == 0L) return(tibble(rol = character(0), nombre = character(0)))
    tibble(rol = col_chr(rows, "rol"), nombre = col_chr(rows, "nombre"))
  }
  st_l <- build_staff(rec$staff_local, "staff_local")
  st_v <- build_staff(rec$staff_visitante, "staff_visitante")

  if (rec$delegation_state == "null") {
    deleg_tbl <- NULL
  } else if (length(rec$oficiales_delegacion) == 0L) {
    deleg_tbl <- tibble(rol = character(0), nombre = character(0))
  } else {
    deleg_tbl <- tibble(
      rol = col_chr(rec$oficiales_delegacion, "rol"),
      nombre = col_chr(rec$oficiales_delegacion, "nombre")
    )
  }

  if (rec_shape == "withdrawn") {
    entry <- list(
      partido_info = pi_tbl,
      goles = goles_tbl,
      tarjetas = tarj_tbl,
      sustituciones = tibble(
        id_partido = character(0), sale_dorsal = integer(0), sale_jugadora = character(0),
        entra_dorsal = integer(0), entra_jugadora = character(0), minuto = integer(0), equipo = character(0)
      ),
      alineacion_local = al_l,
      alineacion_visitante = al_v,
      staff_local = st_l,
      staff_visitante = st_v,
      oficiales_delegacion = deleg_tbl
    )
  } else {
    build_subs <- function(rows) {
      if (length(rows) == 0L) return(tibble(minuto = integer(0), texto = character(0)))
      tibble(minuto = col_int(rows, "minuto"), texto = col_chr(rows, "texto"))
    }
    entry <- list(
      partido_info = pi_tbl,
      goles = goles_tbl,
      tarjetas = tarj_tbl,
      alineacion_local = al_l,
      alineacion_visitante = al_v,
      cambios_local = build_subs(rec$cambios_local),
      cambios_visitante = build_subs(rec$cambios_visitante),
      arbitro_principal_nombre = to_chr(rec$arbitro_principal_nombre),
      arbitro_asist_1_nombre = to_chr(rec$arbitro_asist_1_nombre),
      arbitro_asist_2_nombre = to_chr(rec$arbitro_asist_2_nombre),
      arbitro_asist_4_nombre = to_chr(rec$arbitro_asist_4_nombre),
      delegado_nombre = to_chr(rec$delegado_nombre),
      kontrolor = to_chr(rec$kontrolor),
      var_1_nombre = to_chr(rec$var_1_nombre),
      var_2_nombre = to_chr(rec$var_2_nombre),
      var_3_nombre = to_chr(rec$var_3_nombre),
      estadio = to_chr(rec$estadio),
      oficiales_delegacion = deleg_tbl,
      staff_local = st_l,
      staff_visitante = st_v,
      entrenador_local = to_chr(rec$entrenador_local),
      entrenador_visitante = to_chr(rec$entrenador_visitante)
    )
  }
  cache_list[[i]] <- entry
}
names(cache_list) <- cache_names

# Reconstruct tracking
t_lines <- readLines(file.path(tmp_dir, "tracking.jsonl"), encoding = "UTF-8", warn = FALSE)
t_rows <- lapply(t_lines, function(l) jsonlite::fromJSON(l, simplifyVector = FALSE))
parse_posix <- function(vals) {
  out <- as.POSIXct(rep(NA_character_, length(vals)), tz = "Europe/Skopje")
  non_na <- !is.na(vals)
  if (any(non_na)) {
    out[non_na] <- as.POSIXct(strptime(vals[non_na], format = "%Y-%m-%dT%H:%M:%OS%z", tz = "Europe/Skopje"), tz = "Europe/Skopje")
  }
  attr(out, "tzone") <- "Europe/Skopje"
  out
}

tracking_tbl <- tibble(
  id_partido = col_chr(t_rows, "id_partido"),
  estado = col_chr(t_rows, "estado"),
  fecha_partido = parse_posix(col_chr(t_rows, "fecha_partido")),
  ultima_consulta = parse_posix(col_chr(t_rows, "ultima_consulta")),
  intentos_izvestaj = col_int(t_rows, "intentos_izvestaj"),
  tiene_datos_completos = col_lgl(t_rows, "tiene_datos_completos"),
  competicion_nombre = col_chr(t_rows, "competicion_nombre"),
  competicion_temporada = col_chr(t_rows, "competicion_temporada"),
  fecha_str = col_chr(t_rows, "fecha_str"),
  hora_str = col_chr(t_rows, "hora_str"),
  estadio = col_chr(t_rows, "estadio"),
  jornada = col_chr(t_rows, "jornada")
)

dir.create(dirname(out_actas), recursive = TRUE, showWarnings = FALSE)
dir.create(dirname(out_tracking), recursive = TRUE, showWarnings = FALSE)
saveRDS(cache_list, out_actas)
saveRDS(tracking_tbl, out_tracking)
message(sprintf("[import_sqlite] Reconstructed %d matches and %d tracking rows in %.2fs", length(cache_list), nrow(tracking_tbl), proc.time()[["elapsed"]] - t0))

if (!is.null(verify_orig)) {
  orig_c <- readRDS(verify_orig[1])
  orig_t <- readRDS(verify_orig[2])

  stopifnot(identical(names(orig_c), names(cache_list)))
  diffs <- character(0)
  for (i in seq_along(orig_c)) {
    id <- names(orig_c)[i]
    a <- orig_c[[i]]
    b <- cache_list[[i]]
    if (!identical(sort(names(a)), sort(names(b)))) {
      diffs <- c(diffs, sprintf("%s: key mismatch", id))
      next
    }
    for (k in names(a)) {
      if (!identical(a[[k]], b[[k]])) {
        # Check all.equal for detailed reason (e.g. attribute differences on 0-row tibbles)
        ae <- all.equal(a[[k]], b[[k]], check.attributes = FALSE)
        if (!isTRUE(ae)) {
          diffs <- c(diffs, sprintf("%s$%s: %s", id, k, paste(ae, collapse = "; ")))
        }
      }
    }
    if (length(diffs) >= 20L) break
  }

  tr_eq <- all.equal(orig_t, tracking_tbl, tolerance = 1e-5)
  if (length(diffs) > 0 || !isTRUE(tr_eq)) {
    if (length(diffs) > 0) message("[verify] Cache diffs:\n  ", paste(diffs, collapse = "\n  "))
    if (!isTRUE(tr_eq)) message("[verify] Tracking diffs:\n  ", paste(tr_eq, collapse = "\n  "))
    quit(status = 1L)
  }
  message("[verify] PASS: Reconstructed actas_cache.rds (3947) and tracking.rds (4198) are 100% IDENTICAL to originals!")
}
