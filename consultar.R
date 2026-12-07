# consultar.R
args <- commandArgs(trailingOnly = TRUE)
if (length(args) == 0) stop("Usa: Rscript consultar.R <ID_PARTIDO>")

id_chr <- args[1]
if (!file.exists("actas_cache.rds")) stop("No se encuentra actas_cache.rds")

cache <- readRDS("actas_cache.rds")

if (!id_chr %in% names(cache)) {
  cat(sprintf("\n[!] El ID %s no existe en la caché.\n", id_chr))
} else {
  item <- cache[[id_chr]]
  pi <- item$partido_info
  local_txt <- if (!is.null(pi) && !is.null(pi$local)) pi$local else item$equipo_local_cyr
  visitante_txt <- if (!is.null(pi) && !is.null(pi$visitante)) pi$visitante else item$equipo_visitante_cyr
  fecha_txt <- if (!is.null(pi) && !is.null(pi$fecha)) pi$fecha else as.character(item$fecha_hora_partido)
  hora_txt <- if (!is.null(pi) && !is.null(pi$hora)) pi$hora else NA_character_
  estadio_txt <- if (!is.null(pi) && !is.null(pi$estadio)) pi$estadio else item$estadio
  programado_flag <- if (!is.null(pi) && !is.null(pi$es_programado)) isTRUE(pi$es_programado) else FALSE

  cat(sprintf("\n=== DATOS DEL PARTIDO %s ===\n", id_chr))
  cat(sprintf("Equipos: %s vs %s\n", local_txt, visitante_txt))
  cat(sprintf("Fecha y hora: %s %s\n", ifelse(is.na(fecha_txt), "-", fecha_txt), ifelse(is.na(hora_txt), "-", hora_txt)))
  cat(sprintf("Estadio: %s\n", ifelse(is.null(estadio_txt) || is.na(estadio_txt), "-", estadio_txt)))
  cat(sprintf("Estado: %s\n", ifelse(programado_flag, "Programado (pendiente de acta)", "Acta / registro")))

  cat("\n--- Árbitros ---\n")
  cat(sprintf("Principal: %s\n", item$arbitro_principal_nombre))
  cat(sprintf("Asistentes: %s, %s\n", item$arbitro_asist_1_nombre, item$arbitro_asist_2_nombre))
  cat(sprintf("Delegado: %s\n", if (!is.null(item$delegado_nombre)) item$delegado_nombre else item$delegado))

  cat("\n--- Oficiales (delegiranje enriquecido) ---\n")
  if (is.null(item$oficiales_delegacion)) {
    cat("Campo inexistente (NULL)\n")
  } else if (nrow(item$oficiales_delegacion) == 0) {
    cat("Consulta realizada: sin datos (tabla vacía)\n")
  } else {
    print(item$oficiales_delegacion)
  }
  cat("===========================================\n")
}
