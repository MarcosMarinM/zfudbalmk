#!/usr/bin/env Rscript
# tools/r_export/export_cache.R
# Lossless export of actas_cache.rds and tracking.rds into JSONL for SQLite migration.
# Usage: Rscript tools/r_export/export_cache.R <actas_cache.rds> <tracking.rds> <out_dir>

args <- commandArgs(trailingOnly = TRUE)
if (length(args) < 3) {
  stop("Usage: Rscript tools/r_export/export_cache.R <actas_cache.rds> <tracking.rds> <out_dir>")
}
actas_path <- args[1]
tracking_path <- args[2]
out_dir <- args[3]
dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

suppressPackageStartupMessages(library(jsonlite))

REF_FIELDS <- c(
  "arbitro_principal_nombre", "arbitro_asist_1_nombre", "arbitro_asist_2_nombre",
  "arbitro_asist_4_nombre", "delegado_nombre", "kontrolor",
  "var_1_nombre", "var_2_nombre", "var_3_nombre"
)

scalar_chr <- function(v) {
  if (is.null(v) || length(v) == 0 || is.na(v[1])) return(NULL)
  as.character(v[1])
}
scalar_int <- function(v) {
  if (is.null(v) || length(v) == 0 || is.na(v[1])) return(NULL)
  as.integer(v[1])
}
scalar_lgl <- function(v) {
  if (is.null(v) || length(v) == 0 || is.na(v[1])) return(NULL)
  as.logical(v[1])
}

df_shape_tag <- function(d) {
  if (is.null(d)) return("null")
  if (ncol(d) == 0L) return("0x0")
  if (nrow(d) == 0L) return(paste0("0x", ncol(d)))
  "rows"
}

df_to_rows <- function(d, cols) {
  if (is.null(d) || !is.data.frame(d) || nrow(d) == 0L) return(list())
  out <- vector("list", nrow(d))
  present <- intersect(cols, names(d))
  for (i in seq_len(nrow(d))) {
    row <- list()
    for (col in present) {
      val <- d[[col]][i]
      if (is.na(val)) {
        row[[col]] <- NULL
      } else if (is.integer(val)) {
        row[[col]] <- val
      } else if (is.logical(val)) {
        row[[col]] <- val
      } else {
        row[[col]] <- as.character(val)
      }
    }
    out[[i]] <- row
  }
  out
}

t0 <- proc.time()[["elapsed"]]
cache <- readRDS(actas_path)
ids <- names(cache)

m_path <- file.path(out_dir, "matches.jsonl")
con_m <- file(m_path, open = "wb", encoding = "UTF-8")

for (i in seq_along(cache)) {
  id_chr <- ids[i]
  x <- cache[[i]]
  pi <- x$partido_info
  rec_shape <- if ("sustituciones" %in% names(x)) "withdrawn" else "standard"
  pi_ncols <- as.integer(ncol(pi))

  pi_list <- list(
    id_partido = scalar_chr(pi$id_partido),
    competicion_nombre = scalar_chr(pi$competicion_nombre),
    competicion_temporada = scalar_chr(pi$competicion_temporada),
    jornada = scalar_chr(pi$jornada),
    fecha = scalar_chr(pi$fecha),
    hora = scalar_chr(pi$hora),
    local = scalar_chr(pi$local),
    visitante = scalar_chr(pi$visitante),
    goles_local = scalar_int(pi$goles_local),
    goles_visitante = scalar_int(pi$goles_visitante),
    penales_local = scalar_int(pi$penales_local),
    penales_visitante = scalar_int(pi$penales_visitante),
    es_resultado_oficial = if ("es_resultado_oficial" %in% names(pi)) scalar_lgl(pi$es_resultado_oficial) else NULL,
    es_cancelado = if ("es_cancelado" %in% names(pi)) scalar_lgl(pi$es_cancelado) else NULL,
    es_programado = if ("es_programado" %in% names(pi)) scalar_lgl(pi$es_programado) else NULL,
    estadio = scalar_chr(pi$estadio)
  )
  for (rf in REF_FIELDS) {
    pi_list[[rf]] <- if (rf %in% names(pi)) scalar_chr(pi[[rf]]) else NULL
  }

  deleg_obj <- x$oficiales_delegacion
  deleg_state <- if (is.null(deleg_obj)) "null" else if (nrow(deleg_obj) == 0L) "empty" else "rows"

  shape_flags <- list()
  for (tk in c("goles", "tarjetas", "alineacion_local", "alineacion_visitante", "staff_local", "staff_visitante")) {
    tag <- df_shape_tag(x[[tk]])
    if (tag == "0x0") shape_flags[[tk]] <- "0x0"
  }

  rec <- list(
    id_partido = id_chr,
    cache_ord = i,
    record_shape = rec_shape,
    pi_ncols = pi_ncols,
    delegation_state = deleg_state,
    shape_flags = if (length(shape_flags) == 0L) structure(list(), names = character(0)) else shape_flags,
    partido_info = pi_list,
    goles = df_to_rows(x$goles, c("id_partido", "jugadora", "equipo_jugadora", "equipo_acreditado", "minuto", "dorsal", "tipo")),
    tarjetas = df_to_rows(x$tarjetas, c("id_partido", "jugadora", "equipo", "dorsal", "minuto", "tipo", "motivo")),
    alineacion_local = df_to_rows(x$alineacion_local, c("dorsal", "nombre", "nombre_latin", "es_portera", "es_capitana", "tipo")),
    alineacion_visitante = df_to_rows(x$alineacion_visitante, c("dorsal", "nombre", "nombre_latin", "es_portera", "es_capitana", "tipo")),
    oficiales_delegacion = if (deleg_state == "null") NULL else df_to_rows(deleg_obj, c("rol", "nombre")),
    staff_local = df_to_rows(x$staff_local, c("rol", "nombre")),
    staff_visitante = df_to_rows(x$staff_visitante, c("rol", "nombre"))
  )
  if (rec_shape == "standard") {
    rec$cambios_local <- df_to_rows(x$cambios_local, c("minuto", "texto"))
    rec$cambios_visitante <- df_to_rows(x$cambios_visitante, c("minuto", "texto"))
    rec$estadio <- scalar_chr(x$estadio)
    rec$entrenador_local <- scalar_chr(x$entrenador_local)
    rec$entrenador_visitante <- scalar_chr(x$entrenador_visitante)
    for (rf in REF_FIELDS) {
      rec[[rf]] <- scalar_chr(x[[rf]])
    }
  }

  line <- jsonlite::toJSON(rec, auto_unbox = TRUE, null = "null", na = "null")
  writeBin(charToRaw(paste0(line, "\n")), con_m)
}
close(con_m)

# Export tracking.rds
tr <- readRDS(tracking_path)
t_path <- file.path(out_dir, "tracking.jsonl")
con_t <- file(t_path, open = "wb", encoding = "UTF-8")
fmt_posix <- function(p) {
  if (is.na(p)) return(NULL)
  format(p, tz = "Europe/Skopje", format = "%Y-%m-%dT%H:%M:%OS6%z")
}
for (i in seq_len(nrow(tr))) {
  row <- list(
    id_partido = as.character(tr$id_partido[i]),
    track_ord = i,
    estado = scalar_chr(tr$estado[i]),
    fecha_partido = fmt_posix(tr$fecha_partido[i]),
    ultima_consulta = fmt_posix(tr$ultima_consulta[i]),
    intentos_izvestaj = scalar_int(tr$intentos_izvestaj[i]),
    tiene_datos_completos = scalar_lgl(tr$tiene_datos_completos[i]),
    competicion_nombre = scalar_chr(tr$competicion_nombre[i]),
    competicion_temporada = scalar_chr(tr$competicion_temporada[i]),
    fecha_str = scalar_chr(tr$fecha_str[i]),
    hora_str = scalar_chr(tr$hora_str[i]),
    estadio = scalar_chr(tr$estadio[i]),
    jornada = scalar_chr(tr$jornada[i])
  )
  line <- jsonlite::toJSON(row, auto_unbox = TRUE, null = "null", na = "null")
  writeBin(charToRaw(paste0(line, "\n")), con_t)
}
close(con_t)

message(sprintf("[export_cache] Exported %d matches and %d tracking rows in %.2fs", length(cache), nrow(tr), proc.time()[["elapsed"]] - t0))
