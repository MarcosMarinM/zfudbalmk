#!/usr/bin/env Rscript
# Scraper inteligente con tracking de estados, early-exit, y optimización de peticiones

# --- Instalación y carga robusta de paquetes ---
pkgs <- c("rvest", "xml2", "dplyr", "tidyr", "stringr", "purrr", 
          "tibble", "readr", "lubridate", "httr", "jsonlite")

# Instalar los que falten, incluyendo dependencias
installed_pkgs <- pkgs %in% installed.packages()
if (any(!installed_pkgs)) {
  install.packages(pkgs[!installed_pkgs], dependencies = TRUE)
}

# Cargar todos explícitamente
invisible(lapply(pkgs, library, character.only = TRUE))

# ============================================================================
# RANGOS DE IDS
# Cada línea de rangos_ids.txt es una competición distinta (inicio,fin).
# Se devuelve una lista donde cada elemento tiene $label y $ids.
# ============================================================================
leer_rangos_ids <- function(ruta = "rangos_ids.txt") {
  if (!file.exists(ruta)) stop("No existe rangos_ids.txt en la raíz")
  lineas <- readLines(ruta, warn = FALSE, encoding = "UTF-8")
  lineas <- str_trim(lineas)

  competiciones <- list()
  for (ln in lineas) {
    if (ln == "" || str_starts(ln, "#")) next
    parts <- str_split(ln, ",", simplify = TRUE)
    if (length(parts) < 2) next
    desde <- suppressWarnings(as.integer(str_trim(parts[1])))
    hasta <- suppressWarnings(as.integer(str_trim(parts[2])))
    if (is.na(desde) || is.na(hasta)) next
    if (desde <= hasta) {
      competiciones[[length(competiciones) + 1]] <- list(
        label = paste0("Rango_", desde, "-", hasta),
        ids = seq(desde, hasta)
      )
    }
  }
  competiciones
}

# ============================================================================
# TRANSLITERACIÓN LATIN → CIRÍLICO
# ============================================================================
latin_to_cyrillic <- function(nombres) {
  if (length(nombres) == 0) {
    return(character(0))
  }
  digraph_map <- c("zh" = "ж", "sh" = "ш", "ch" = "ч", "nj" = "њ", "lj" = "љ", "kj" = "ќ", "gj" = "ѓ", "dz" = "ѕ", "dj" = "џ")
  simple_map <- c(
    "a" = "а", "b" = "б", "c" = "ц", "d" = "д", "e" = "е", "f" = "ф", "g" = "г", "h" = "х", "i" = "и",
    "j" = "ј", "k" = "к", "l" = "л", "m" = "м", "n" = "н", "o" = "о", "p" = "п", "r" = "р", "s" = "с",
    "t" = "т", "u" = "у", "v" = "в", "z" = "з", "w" = "в", "q" = "к", "x" = "кс", "y" = "ј",
    "\u010d" = "\u0447", # č -> ч
    "\u0161" = "\u0448", # š -> ш
    "\u017e" = "\u0436", # ž -> ж
    "\u0111" = "\u0453", # đ -> ѓ
    "\u0107" = "\u045c", # ć -> ќ
    "\u00e7" = "\u0447"  # ç -> ч
  )
  sapply(nombres, function(nombre) {
    if (is.na(nombre) || nombre == "") {
      return(nombre)
    }
    txt <- tolower(nombre)
    txt <- str_replace_all(txt, digraph_map)
    txt <- str_replace_all(txt, simple_map)
    partes <- str_split(txt, " ")[[1]]
    partes <- partes[partes != ""]
    if (length(partes) == 0) {
      return("")
    }
    res <- paste0(map_chr(partes, ~ paste0(toupper(substr(.x, 1, 1)), substr(.x, 2, nchar(.x)))), collapse = " ")
    str_replace_all(res, "(?<=[[:alpha:]]{2}-)[[:lower:]]", toupper)
  }, USE.NAMES = FALSE)
}

# ============================================================================
# PARSEO DE MINUTO
# ============================================================================
parsear_minuto_web <- function(minuto_str) {
  sapply(minuto_str, function(x) {
    if (is.na(x) || x == "") {
      return(NA_integer_)
    }
    m <- str_remove(x, "'") %>% str_trim()
    if (str_detect(m, "\\+")) {
      parts <- str_split(m, "\\+", simplify = TRUE)
      if (length(parts) == 2) {
        return(as.integer(paste0(parts[1], parts[2])))
      }
    }
    suppressWarnings(as.integer(m))
  }, USE.NAMES = FALSE)
}

# ============================================================================
# EXTRACCIÓN DE INFO BÁSICA DE JUGADORES (IZVESTAJ)
# ============================================================================
extraer_info_basica_jugadoras <- function(columna_nodo, tipo_jugadoras) {
  nodos <- columna_nodo %>% html_elements(".ffm-rez__start")
  if (length(nodos) == 0) {
    return(tibble())
  }
  map_dfr(nodos, function(n) {
    tibble(
      nombre_latin = n %>% html_element(".ffm-rez__name span:first-child") %>% html_text(trim = TRUE),
      dorsal = n %>% html_element(".ffm-rez__name span:last-child") %>% html_text(trim = TRUE) %>% as.integer(),
      tipo_jugadoras = tipo_jugadoras
    )
  })
}
# ============================================================================
# EXTRACCIÓN DEL TOKEN SS PARA AJAX
# ============================================================================
obtener_ss_token <- function(match_id) {
  if (is.null(match_id) || is.na(match_id)) return(NULL)
  url <- sprintf("https://www.ffm.mk/delegiranje/%s/", match_id)
  message(sprintf("   -> Obteniendo nuevo token AJAX desde %s", url))
  
  res <- tryCatch(
    {
      GET(url, add_headers("User-Agent" = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/91.0.4472.124 Safari/537.36"), timeout(10))
    },
    error = function(e) {
      message(sprintf("      ! Error de conexión al obtener token: %s", e$message))
      NULL
    }
  )
  
  if (is.null(res)) return(NULL)
  if (status_code(res) != 200) {
    message(sprintf("      ! HTTP %d al obtener token", status_code(res)))
    return(NULL)
  }
  
  cont <- content(res, as = "text", encoding = "UTF-8")
  token <- str_match(cont, "ss:\\s*['\"]([^'\"\\s]+)['\"]")[, 2]
  
  if (!is.na(token)) {
    message(sprintf("   -> Token detectado: %s", token))
    return(token)
  }
  message("      ! No se encontró el token 'ss' en el HTML")
  return(NULL)
}

# ============================================================================
# EXTRACCIÓN DE ÁRBITROS Y OFICIALES VÍA AJAX (DELEGIRANJE)
# ============================================================================
get_delegiranje_data <- function(match_id, ss_token = NULL, priorizar_scheduled = FALSE, solo_scheduled = FALSE) {
  # Si no hay token, intentar obtener uno para este match_id específico
  if (is.null(ss_token) || ss_token == "") {
    ss_token <- obtener_ss_token(match_id)
  }
  
  if (is.null(ss_token) || ss_token == "") return(NULL)
  url <- "https://www.ffm.mk/wp-admin/admin-ajax.php"
  
  # Función interna para realizar la petición con un estado específico
  solicitar <- function(status_val) {
    body <- list(
      action = "igalcom_get_officials",
      match_id = as.character(match_id),
      status = status_val,
      ss = ss_token
    )
    
    res <- tryCatch(
      {
        POST(url, body = body, encode = "form", 
             add_headers("X-Requested-With" = "XMLHttpRequest",
                         "User-Agent" = "Mozilla/5.0 (Windows NT 10.0; Win64; x64) AppleWebKit/537.36 (KHTML, like Gecko) Chrome/91.0.4472.124 Safari/537.36"), 
             timeout(15))
      },
      error = function(e) NULL
    )
    
    if (is.null(res) || status_code(res) != 200) return(NULL)
    
    cont <- content(res, as = "text", encoding = "UTF-8")
    json_data <- tryCatch(fromJSON(cont), error = function(e) NULL)
    
    if (is.null(json_data) || !isTRUE(json_data$success) || is.null(json_data$data) || json_data$data == "") {
      return(NULL)
    }
    
    html_snippet <- read_html(json_data$data)
    nodos <- html_snippet %>% html_elements(".ffm-deleg__official")
    
    if (length(nodos) == 0) return(NULL)
    
    map_dfr(nodos, function(n) {
      rol_raw <- n %>% html_element(".ffm-deleg__official-role") %>% html_text(trim = TRUE)
      nombre <- n %>% html_element(".ffm-deleg__official-name") %>% html_text(trim = TRUE)
      # Limpiar el rol (quitar los dos puntos si los tiene)
      rol <- str_remove(rol_raw, ":$") %>% str_trim()
      tibble(rol = rol, nombre = nombre)
    })
  }
  
  estados_consulta <- if (isTRUE(solo_scheduled)) {
    c("SCHEDULED")
  } else if (isTRUE(priorizar_scheduled)) {
    c("SCHEDULED", "PLAYED", "FINISHED")
  } else {
    c("FINISHED", "PLAYED", "SCHEDULED")
  }
  
  res_final <- NULL
  for (st in estados_consulta) {
    res_final <- solicitar(st)
    if (!is.null(res_final) && nrow(res_final) > 0) break
  }
  
  # Si después de todos los intentos sigue siendo NULL, devolvemos tibble vacío para persistencia satisfactoria
  if (is.null(res_final)) {
    return(tibble(rol = character(), nombre = character()))
  }
  
  return(res_final)
}

# ============================================================================
# EXTRACCIÓN DE INFO BÁSICA DE JUGADORES (IZVESTAJ)
# ============================================================================
extraer_info_basica_jugadoras <- function(columna_nodo, tipo_jugadoras) {
  nodos <- columna_nodo %>% html_elements(".ffm-rez__start")
  if (length(nodos) == 0) {
    return(tibble())
  }
  map_dfr(nodos, function(n) {
    tibble(
      nombre_latin = n %>% html_element(".ffm-rez__name span:first-child") %>% html_text(trim = TRUE),
      dorsal = n %>% html_element(".ffm-rez__name span:last-child") %>% html_text(trim = TRUE) %>% as.integer(),
      tipo_jugadoras = tipo_jugadoras
    )
  })
}
# ============================================================================
# EXTRACCIÓN DE EVENTOS (IZVESTAJ)
# ============================================================================
extraer_eventos <- function(columna_nodo) {
  nodos <- columna_nodo %>% html_elements(".ffm-rez__start")
  if (length(nodos) == 0) {
    return(tibble(nombre_latin = character(), dorsal = integer(), tipo_evento = character(), minuto_raw = character()))
  }

  res <- map_dfr(nodos, function(n) {
    nombre_latin <- n %>%
      html_element(".ffm-rez__name span:first-child") %>%
      html_text(trim = TRUE)
    dorsal <- n %>%
      html_element(".ffm-rez__name span:last-child") %>%
      html_text(trim = TRUE) %>%
      as.integer()
    eventos_nodos <- n %>% html_elements(".ffm-rez__evts > div")

    if (length(eventos_nodos) == 0) {
      return(tibble())
    }

    map_dfr(eventos_nodos, function(ev) {
      clase <- ev %>% html_attr("class")
      tipo_evento_raw <- word(clase, -1)
      tipo_evento <- case_when(
        tipo_evento_raw == "goal" ~ "goal",
        tipo_evento_raw == "penalty" ~ "penalty",
        tipo_evento_raw == "own_goal" ~ "own_goal",
        tipo_evento_raw == "yellow" ~ "yellow",
        tipo_evento_raw == "red" ~ "red",
        tipo_evento_raw == "second_yellow" ~ "second_yellow",
        tipo_evento_raw == "substitution" ~ "substitution_in",
        tipo_evento_raw == "substitution_out" ~ "substitution_out",
        TRUE ~ NA_character_
      )
      minuto_raw <- ev %>%
        html_element("span:last-child") %>%
        html_text(trim = TRUE)
      tibble(nombre_latin, dorsal, tipo_evento, minuto_raw)
    })
  })

  if (nrow(res) > 0 && "tipo_evento" %in% names(res)) {
    res %>% filter(!is.na(tipo_evento))
  } else {
    tibble(nombre_latin = character(), dorsal = integer(), tipo_evento = character(), minuto_raw = character())
  }
}

# ============================================================================
# PARSEO DEL INFORME (IZVESTAJ)
# ============================================================================
parsear_informe_web <- function(url, id_partido, competicion_info, ss_token = NULL, delegacion_precargada = NULL, delegiranje_ya_consultado = FALSE) {
  message(paste0("   -> Scrapeando izvestaj: ", url))
  doc <- read_html(url)

  if (!is.na(xml_find_first(doc, "//*[contains(text(), 'Натпреварот не е одигран')]"))) {
    message(paste0("      -> Partido ", id_partido, " no jugado o sin datos"))
    return(NULL)
  }

  equipos_nodos <- doc %>% html_elements(".ffm-match-header__name")
  if (length(equipos_nodos) < 2) stop("No se encontraron dos nombres de equipo en la cabecera")
  equipo_local <- equipos_nodos[[1]] %>% html_text(trim = TRUE)
  equipo_visitante <- equipos_nodos[[2]] %>% html_text(trim = TRUE)

  goles_nodos <- doc %>% html_elements(".ffm-match-header__goal")
  goles_local <- goles_nodos[[1]] %>%
    html_text(trim = TRUE) %>%
    as.integer()
  goles_visitante <- goles_nodos[[2]] %>%
    html_text(trim = TRUE) %>%
    as.integer()

  info_text <- doc %>%
    html_elements(".ffm-match-meta__details span") %>%
    html_text(trim = TRUE)
  jornada <- str_extract(str_subset(info_text, "(?i)коло"), "\\d+")
  fecha <- str_extract(str_subset(info_text, "\\d{2}\\.\\d{2}\\.\\d{4}"), "\\d{2}\\.\\d{2}\\.\\d{4}")
  hora <- str_extract(str_subset(info_text, "\\d{2}:\\d{2}"), "\\d{2}:\\d{2}")
  estadio_raw <- str_remove(str_subset(info_text, "(?i)Стадион:"), "(?i)Стадион:\\s*")

  # Árbitros: reutilizar la respuesta de delegiranje obtenida en najava si ya se consultó
  delegacion_oficiales <- if (isTRUE(delegiranje_ya_consultado)) {
    if (!is.null(delegacion_precargada) && is.data.frame(delegacion_precargada)) {
      delegacion_precargada
    } else {
      tibble(rol = character(), nombre = character())
    }
  } else {
    get_delegiranje_data(id_partido, ss_token)
  }

  arbitros_raw <- doc %>%
    html_element(".ffm-match-meta__refs") %>%
    html_text(trim = TRUE)
  arbitro_principal <- str_match(arbitros_raw, "(?:Главен\\s+)?[Сс]удија:\\s*([^,]+)")[, 2] %>% trimws()
  asistente_1 <- str_match(arbitros_raw, "1\\.\\s*помошен судија:\\s*([^,]+)")[, 2] %>% trimws()
  asistente_2 <- str_match(arbitros_raw, "2\\.\\s*помошен судија:\\s*([^,]+)")[, 2] %>% trimws()

  # Si tenemos datos de delegiranje, priorizar nombres mapeados
  if (!is.null(delegacion_oficiales)) {
    m_princ <- delegacion_oficiales %>%
      filter(str_detect(rol, "(?i)Главен судија")) %>%
      pull(nombre)
    m_as1 <- delegacion_oficiales %>%
      filter(str_detect(rol, "(?i)1\\. помошен")) %>%
      pull(nombre)
    m_as2 <- delegacion_oficiales %>%
      filter(str_detect(rol, "(?i)2\\. помошен")) %>%
      pull(nombre)
    m_deleg <- delegacion_oficiales %>%
      filter(str_detect(rol, "(?i)Делегат")) %>%
      pull(nombre)
    m_as4 <- delegacion_oficiales %>%
      filter(str_detect(rol, "(?i)Четврти судија")) %>%
      pull(nombre)
    m_kont <- delegacion_oficiales %>%
      filter(str_detect(rol, "(?i)Контролор")) %>%
      pull(nombre)
    m_var <- delegacion_oficiales %>%
      filter(str_detect(rol, "(?i)ВАР судија")) %>%
      pull(nombre)
    m_avar <- delegacion_oficiales %>%
      filter(str_detect(rol, "(?i)АВАР судија")) %>%
      pull(nombre)
    m_var_op <- delegacion_oficiales %>%
      filter(str_detect(rol, "(?i)ВАР оператор")) %>%
      pull(nombre)

    if (length(m_princ) > 0) arbitro_principal <- m_princ[1]
    if (length(m_as1) > 0) asistente_1 <- m_as1[1]
    if (length(m_as2) > 0) asistente_2 <- m_as2[1]

    # Estos campos se añadirán al partido_df
    delegado <- if (length(m_deleg) > 0) m_deleg[1] else NA_character_
    arbitro_asist_4 <- if (length(m_as4) > 0) m_as4[1] else NA_character_
    kontrolor <- if (length(m_kont) > 0) m_kont[1] else NA_character_
    var_1 <- if (length(m_var) > 0) m_var[1] else NA_character_
    var_2 <- if (length(m_avar) > 0) m_avar[1] else NA_character_
    var_3 <- if (length(m_var_op) > 0) m_var_op[1] else NA_character_
  } else {
    delegado <- NA_character_
    arbitro_asist_4 <- NA_character_
    kontrolor <- NA_character_
    var_1 <- NA_character_
    var_2 <- NA_character_
    var_3 <- NA_character_
  }

  competicion_nombre_val <- if (!is.null(competicion_info$competition_name)) competicion_info$competition_name else NA_character_
  competicion_temporada_val <- if (!is.null(competicion_info$season)) competicion_info$season else NA_character_
  if (!is.na(competicion_nombre_val) && competicion_nombre_val != "") {
    season_match <- str_match(competicion_nombre_val, "(\\d{4}/\\d{2}|\\d{2}/\\d{2})")
    if (length(season_match) > 1 && !is.na(season_match[2])) {
      extracted_season <- season_match[2]
      if (is.na(competicion_temporada_val) || competicion_temporada_val == "") {
        competicion_temporada_val <- extracted_season
      }
      competicion_nombre_val <- str_replace_all(competicion_nombre_val, fixed(extracted_season), "")
      competicion_nombre_val <- str_replace_all(competicion_nombre_val, "\\(\\s*\\)", "") %>%
        str_replace_all("\\s{2,}", " ") %>%
        str_trim()
    }
  }

  partido_df <- tibble(
    id_partido = as.character(id_partido),
    competicion_nombre = competicion_nombre_val,
    competicion_temporada = competicion_temporada_val,
    jornada = ifelse(length(jornada) == 0, NA_character_, jornada),
    fecha = ifelse(length(fecha) == 0, NA_character_, fecha),
    hora = ifelse(length(hora) == 0, NA_character_, hora),
    local = equipo_local,
    visitante = equipo_visitante,
    goles_local = goles_local,
    goles_visitante = goles_visitante,
    penales_local = NA_integer_,
    penales_visitante = NA_integer_,
    es_resultado_oficial = FALSE,
    es_cancelado = FALSE,
    es_programado = FALSE,
    estadio = ifelse(length(estadio_raw) == 0, NA_character_, estadio_raw),
    arbitro_principal_nombre = ifelse(is.na(arbitro_principal) || arbitro_principal == "", "Desconocido", latin_to_cyrillic(arbitro_principal)),
    arbitro_asist_1_nombre = ifelse(is.na(asistente_1) || asistente_1 == "", "Desconocido", latin_to_cyrillic(asistente_1)),
    arbitro_asist_2_nombre = ifelse(is.na(asistente_2) || asistente_2 == "", "Desconocido", latin_to_cyrillic(asistente_2)),
    arbitro_asist_4_nombre = ifelse(is.na(arbitro_asist_4), NA_character_, latin_to_cyrillic(arbitro_asist_4)),
    delegado_nombre = ifelse(is.na(delegado), NA_character_, latin_to_cyrillic(delegado)),
    kontrolor = ifelse(is.na(kontrolor), NA_character_, latin_to_cyrillic(kontrolor)),
    var_1_nombre = ifelse(is.na(var_1), NA_character_, latin_to_cyrillic(var_1)),
    var_2_nombre = ifelse(is.na(var_2), NA_character_, latin_to_cyrillic(var_2)),
    var_3_nombre = ifelse(is.na(var_3), NA_character_, latin_to_cyrillic(var_3))
  )

  columnas_equipos <- doc %>% html_elements(".ffm-rez__oneteam")
  n_columnas <- length(columnas_equipos)
  if (n_columnas < 2) stop("No se hallaron suficientes columnas de alineación")

  jugadoras_vacio <- tibble(nombre_latin = character(), dorsal = integer(), tipo_jugadoras = character())

  if (n_columnas >= 4) {
    titulares_local <- extraer_info_basica_jugadoras(columnas_equipos[[1]], "Titular")
    titulares_visitante <- extraer_info_basica_jugadoras(columnas_equipos[[2]], "Titular")
    suplentes_local <- extraer_info_basica_jugadoras(columnas_equipos[[3]], "Suplente")
    suplentes_visitante <- extraer_info_basica_jugadoras(columnas_equipos[[4]], "Suplente")
  } else {
    # Acta con una sola alineación publicada: ambas columnas pertenecen al local
    titulares_local <- extraer_info_basica_jugadoras(columnas_equipos[[1]], "Titular")
    suplentes_local <- extraer_info_basica_jugadoras(columnas_equipos[[2]], "Suplente")
    titulares_visitante <- jugadoras_vacio
    suplentes_visitante <- jugadoras_vacio
  }

  creador_alineacion <- function(df_tit, df_sup) {
    bind_rows(df_tit, df_sup) %>%
      mutate(
        nombre = latin_to_cyrillic(nombre_latin),
        es_portera = (row_number() == 1 & tipo_jugadoras == "Titular"),
        es_capitana = FALSE,
        id = NA_character_
      ) %>%
      select(id, dorsal, nombre, nombre_latin, es_portera, es_capitana, tipo = tipo_jugadoras)
  }

  alineacion_local <- creador_alineacion(titulares_local, suplentes_local)
  alineacion_visitante <- creador_alineacion(titulares_visitante, suplentes_visitante)

  columnas_eventos <- if (n_columnas >= 4) {
    list(
      list(col = columnas_equipos[[1]], equipo = equipo_local),
      list(col = columnas_equipos[[2]], equipo = equipo_visitante),
      list(col = columnas_equipos[[3]], equipo = equipo_local),
      list(col = columnas_equipos[[4]], equipo = equipo_visitante)
    )
  } else {
    list(
      list(col = columnas_equipos[[1]], equipo = equipo_local),
      list(col = columnas_equipos[[2]], equipo = equipo_local)
    )
  }

  eventos_todos <- bind_rows(lapply(columnas_eventos, function(x) {
    extraer_eventos(x$col) %>% mutate(equipo = x$equipo)
  })) %>% mutate(minuto = parsear_minuto_web(minuto_raw), nombre = latin_to_cyrillic(nombre_latin))

  procesar_cambios <- function(subs_in, subs_out, equipo) {
    if (nrow(subs_in) == 0 || nrow(subs_out) == 0 || nrow(subs_in) != nrow(subs_out)) {
      return(tibble(minuto = integer(), texto = character()))
    }
    in_ord <- arrange(subs_in, minuto)
    out_ord <- arrange(subs_out, minuto)
    bind_cols(
      in_ord %>% select(nombre_in = nombre, dorsal_in = dorsal, minuto_in = minuto, equipo),
      out_ord %>% select(nombre_out = nombre, dorsal_out = dorsal)
    ) %>%
      transmute(minuto = minuto_in, texto = paste0("  - Min ", parsear_minuto_web(minuto_in), ": Entra ", nombre_in, " (", dorsal_in, ") por ", nombre_out, " (", dorsal_out, ")"))
  }

  subs_in <- eventos_todos %>% filter(tipo_evento == "substitution_in")
  subs_out <- eventos_todos %>% filter(tipo_evento == "substitution_out")

  cambios_local <- procesar_cambios(filter(subs_in, equipo == equipo_local), filter(subs_out, equipo == equipo_local), equipo_local)
  cambios_visitante <- procesar_cambios(filter(subs_in, equipo == equipo_visitante), filter(subs_out, equipo == equipo_visitante), equipo_visitante)

  goles_df <- if (nrow(eventos_todos) > 0) {
    eventos_todos %>%
      filter(tipo_evento %in% c("goal", "penalty", "own_goal")) %>%
      transmute(
        id_partido = as.character(id_partido), jugadora = nombre, equipo_jugadora = equipo,
        equipo_acreditado = if_else(tipo_evento == "own_goal", if_else(equipo == equipo_local, equipo_visitante, equipo_local), equipo),
        minuto, dorsal, tipo = if_else(tipo_evento == "own_goal", "Autogol", "Normal")
      )
  } else {
    tibble()
  }

  if (nrow(goles_df) > 0) {
    goles_local_reales <- sum(goles_df$equipo_acreditado == equipo_local, na.rm = TRUE)
    goles_visitante_reales <- sum(goles_df$equipo_acreditado == equipo_visitante, na.rm = TRUE)
    partido_df$goles_local <- goles_local_reales
    partido_df$goles_visitante <- goles_visitante_reales
  }

  tarjetas_df <- if (nrow(eventos_todos) > 0) {
    tarjetas_norm <- eventos_todos %>%
      filter(tipo_evento %in% c("yellow", "red")) %>%
      transmute(
        id_partido = as.character(id_partido), jugadora = nombre, id_jugadora = NA_character_, equipo,
        dorsal, minuto, tipo = if_else(tipo_evento == "yellow", "Amarilla", "Roja"), motivo = "Falta (Web)"
      )
    tarjetas_2a <- eventos_todos %>% filter(tipo_evento == "second_yellow")
    tarjetas_doble <- if (nrow(tarjetas_2a) > 0) {
      bind_rows(
        tarjetas_2a %>% transmute(
          id_partido = as.character(id_partido), jugadora = nombre, id_jugadora = NA_character_, equipo,
          dorsal, minuto, tipo = "Amarilla", motivo = "Falta (Web)"
        ),
        tarjetas_2a %>% transmute(
          id_partido = as.character(id_partido), jugadora = nombre, id_jugadora = NA_character_, equipo,
          dorsal, minuto, tipo = "Roja", motivo = "Doble amarilla"
        )
      )
    } else {
      tibble()
    }
    bind_rows(tarjetas_norm, tarjetas_doble)
  } else {
    tibble()
  }

  list(
    partido_info = partido_df,
    goles = goles_df,
    tarjetas = tarjetas_df,
    alineacion_local = alineacion_local,
    alineacion_visitante = alineacion_visitante,
    cambios_local = cambios_local,
    cambios_visitante = cambios_visitante,
    arbitro_principal_nombre = partido_df$arbitro_principal_nombre,
    arbitro_asist_1_nombre = partido_df$arbitro_asist_1_nombre,
    arbitro_asist_2_nombre = partido_df$arbitro_asist_2_nombre,
    arbitro_asist_4_nombre = partido_df$arbitro_asist_4_nombre,
    delegado_nombre = partido_df$delegado_nombre,
    kontrolor = partido_df$kontrolor,
    var_1_nombre = partido_df$var_1_nombre,
    var_2_nombre = partido_df$var_2_nombre,
    var_3_nombre = partido_df$var_3_nombre,
    estadio = partido_df$estadio,
    oficiales_delegacion = delegacion_oficiales # Guardar el bloque completo enriquecido
  )
}

# ============================================================================
# IDS EXCLUIDOS (CANCELADOS + RESULTADOS OFICIALES)
# ============================================================================
# ============================================================================
# EXCLUSIONES (CANCELADOS, OFICIALES Y EQUIPOS RETIRADOS)
# ============================================================================
leer_exclusiones <- function() {
  ids_excl <- character(0)
  reglas_retirados <- tibble(club = character(), competicion = character(), jornada_inicio = integer())

  if (file.exists("cancelled_matches.txt")) {
    lineas <- readLines("cancelled_matches.txt", warn = FALSE, encoding = "UTF-8") %>% str_trim()
    lineas <- lineas[lineas != "" & !str_starts(lineas, "#")]

    for (l in lineas) {
      parts <- str_split(l, ",", simplify = TRUE)
      if (ncol(parts) >= 3) {
        # Regla de equipo retirado: Club,Competición,JornadaInicio
        reglas_retirados <- bind_rows(reglas_retirados, tibble(
          club = str_trim(parts[1]),
          competicion = str_trim(parts[2]),
          jornada_inicio = as.integer(str_trim(parts[3]))
        ))
      } else if (ncol(parts) == 1) {
        # ID simple
        ids_excl <- c(ids_excl, parts[1])
      }
    }
  }

  if (file.exists("official_results.txt")) {
    res_ofic <- tryCatch(
      {
        read_csv("official_results.txt", show_col_types = FALSE) %>%
          pull(id_partido) %>%
          as.character()
      },
      error = function(e) character(0)
    )
    ids_excl <- c(ids_excl, res_ofic)
  }

  list(ids = unique(ids_excl[ids_excl != ""]), reglas = reglas_retirados)
}

# ============================================================================
# TRACKING: sistema de seguimiento de estados de partido
#
# Estados:
#   "Unscheduled" → Najava encontrada con equipos y estadio pero sin fecha ni
#                   hora todavía. En la temporada vigente/futura se precarga
#                   una sola vez en actas_cache.rds (es_programado = TRUE) para
#                   mostrar el calendario completo, y en ejecuciones rutinarias
#                   se reconsulta cada RECHECK_UNSCHEDULED_MINUTES aplicando el
#                   corte de MAX_CONSECUTIVOS_NO_PROGRAMADOS (12).
#   "Scheduled"   → Partido preprogramado con fecha y/u hora (o delegaciones),
#                   sin límite de días a futuro. Se reconsulta con TTL
#                   escalonado por cercanía (150 min <=7d, 12 h 8-21d, 48-72 h
#                   repartido por ID >21d) para detectar cambios de día, hora,
#                   estadio o árbitros, y pasa a scrape_ambos 120 min después
#                   del inicio previsto.
#   "Live_Post"   → Ya pasaron 120 min pero el izvestaj aún no tiene datos
#                   completos (o najava 404 sin equipos < 3 intentos).
#   "Archived"    → Izvestaj con alineaciones, partido excluido o najava 404
#                   tras 3 intentos; no vuelve a consultarse.
# ============================================================================
RECHECK_SCHEDULED_NEAR_MINUTES <- 150L
RECHECK_SCHEDULED_MID_MINUTES <- 720L
RECHECK_SCHEDULED_FAR_BASE_HOURS <- 48L
RECHECK_SCHEDULED_FAR_JITTER_HOURS <- 24L
RECHECK_UNSCHEDULED_MINUTES <- 360L
VENTANA_AJAX_DELEGIRANJE_DIAS <- 14L
VENTANA_PASADO_PROGRAMACION_DIAS <- 3L
MAX_CONSECUTIVOS_NO_PROGRAMADOS <- 12L

normalizar_texto_cmp <- function(x) {
  if (is.null(x) || length(x) == 0) return(NA_character_)
  val <- str_squish(as.character(x[1]))
  if (is.na(val) || !nzchar(val) || toupper(val) == "NA") return(NA_character_)
  val
}

normalizar_hora_cmp <- function(x) {
  val <- normalizar_texto_cmp(x)
  if (is.na(val) || val == "00:00" || val == "00:00:00") return(NA_character_)
  val
}

leer_flag_partido <- function(pi, col) {
  if (is.null(pi) || !is.data.frame(pi) || nrow(pi) == 0 || !col %in% names(pi)) {
    return(FALSE)
  }
  isTRUE(pi[[col]][1])
}

entrada_cache_es_definitiva <- function(entry) {
  if (is.null(entry) || is.null(entry$partido_info) || !is.data.frame(entry$partido_info) || nrow(entry$partido_info) == 0) {
    return(FALSE)
  }
  pi <- entry$partido_info[1, ]
  if (leer_flag_partido(pi, "es_cancelado") || leer_flag_partido(pi, "es_resultado_oficial")) {
    return(TRUE)
  }
  if (!leer_flag_partido(pi, "es_programado")) {
    tiene_al <- (!is.null(entry$alineacion_local) && is.data.frame(entry$alineacion_local) && nrow(entry$alineacion_local) > 0) ||
      (!is.null(entry$alineacion_visitante) && is.data.frame(entry$alineacion_visitante) && nrow(entry$alineacion_visitante) > 0)
    tiene_gol <- ("goles_local" %in% names(pi) && !is.na(pi[["goles_local"]][1])) ||
      ("goles_visitante" %in% names(pi) && !is.na(pi[["goles_visitante"]][1]))
    if (tiene_al || tiene_gol) return(TRUE)
  }
  FALSE
}

normalizar_clave_regla <- function(x) {
  if (is.null(x) || length(x) == 0) return(character(0))
  v <- tolower(str_squish(coalesce(as.character(x), "")))
  # Normalizar homóglifos latinos frecuentes en nombres cirílicos y dígrafos macedonios
  v <- str_replace_all(v, c("c" = "\u0446", "\u0459" = "\u043b\u0458", "\u045a" = "\u043d\u0458"))
  v
}

buscar_regla_retirado <- function(local_nm, visit_nm, comp_nombre, comp_temp, comp_completa, jornada_val, reglas_df, permitir_sin_temporada = FALSE) {
  if (is.null(reglas_df) || !is.data.frame(reglas_df) || nrow(reglas_df) == 0) {
    return(NULL)
  }
  j_match <- suppressWarnings(as.integer(jornada_val))
  if (length(j_match) == 0 || is.na(j_match[1])) return(NULL)
  j_match <- j_match[1]

  loc_norm <- normalizar_clave_regla(local_nm)
  vis_norm <- normalizar_clave_regla(visit_nm)
  loc_norm <- if (length(loc_norm) > 0) loc_norm[1] else ""
  vis_norm <- if (length(vis_norm) > 0) vis_norm[1] else ""
  if (!nzchar(loc_norm) && !nzchar(vis_norm)) return(NULL)

  cn_norm <- normalizar_clave_regla(comp_nombre)
  ct_norm <- normalizar_clave_regla(comp_temp)
  cc_norm <- normalizar_clave_regla(comp_completa)
  cn_norm <- if (length(cn_norm) > 0) cn_norm[1] else ""
  ct_norm <- if (length(ct_norm) > 0) ct_norm[1] else ""
  cc_norm <- if (length(cc_norm) > 0) cc_norm[1] else ""
  comp_unida <- str_squish(paste(cn_norm, ct_norm))

  for (i in seq_len(nrow(reglas_df))) {
    j_ini <- suppressWarnings(as.integer(reglas_df$jornada_inicio[i]))
    if (is.na(j_ini) || j_match < j_ini) next

    r_comp <- normalizar_clave_regla(reglas_df$competicion[i])[1]
    if (!nzchar(r_comp)) next
    regla_tiene_temp <- str_detect(r_comp, "\\d{2}/\\d{2}|\\d{4}/\\d{2}")

    comp_ok <- if (regla_tiene_temp) {
      (nzchar(comp_unida) && comp_unida == r_comp) ||
        (nzchar(cc_norm) && cc_norm == r_comp)
    } else if (isTRUE(permitir_sin_temporada)) {
      (nzchar(cn_norm) && cn_norm == r_comp) ||
        (nzchar(cc_norm) && grepl(r_comp, cc_norm, fixed = TRUE))
    } else {
      FALSE
    }
    if (!comp_ok) next

    r_club <- normalizar_clave_regla(reglas_df$club[i])[1]
    if (!nzchar(r_club)) next

    club_ok <- (nzchar(loc_norm) && (grepl(r_club, loc_norm, fixed = TRUE) || grepl(loc_norm, r_club, fixed = TRUE))) ||
      (nzchar(vis_norm) && (grepl(r_club, vis_norm, fixed = TRUE) || grepl(vis_norm, r_club, fixed = TRUE)))
    if (club_ok) {
      return(reglas_df[i, , drop = FALSE])
    }
  }
  NULL
}

normalizar_oficiales_cmp <- function(df) {
  if (is.null(df) || !is.data.frame(df) || nrow(df) == 0) return("")
  rol_col <- if ("rol" %in% names(df)) as.character(df$rol) else if ("role" %in% names(df)) as.character(df$role) else rep("", nrow(df))
  nom_col <- if ("nombre" %in% names(df)) as.character(df$nombre) else if ("name" %in% names(df)) as.character(df$name) else rep("", nrow(df))
  limpio <- tibble(
    rol = str_squish(str_remove(coalesce(rol_col, ""), ":$")),
    nombre = str_squish(coalesce(nom_col, ""))
  ) %>%
    filter(nzchar(nombre)) %>%
    distinct() %>%
    arrange(rol, nombre)
  if (nrow(limpio) == 0) return("")
  paste(paste0(limpio$rol, "=", limpio$nombre), collapse = "|")
}

firma_programacion_partido <- function(entry) {
  if (is.null(entry) || is.null(entry$partido_info) || !is.data.frame(entry$partido_info) || nrow(entry$partido_info) == 0) {
    return(NA_character_)
  }
  pi <- entry$partido_info[1, ]
  estadio_raw <- if (!is.null(entry$estadio)) entry$estadio else if ("estadio" %in% names(pi)) pi[["estadio"]][1] else NA_character_
  estadio_val <- normalizar_texto_cmp(estadio_raw)
  campos <- c(
    as.character(leer_flag_partido(pi, "es_programado")),
    as.character(leer_flag_partido(pi, "es_cancelado")),
    as.character(leer_flag_partido(pi, "es_resultado_oficial")),
    coalesce(normalizar_texto_cmp(if ("competicion_nombre" %in% names(pi)) pi[["competicion_nombre"]][1] else NA_character_), ""),
    coalesce(normalizar_texto_cmp(if ("competicion_temporada" %in% names(pi)) pi[["competicion_temporada"]][1] else NA_character_), ""),
    coalesce(normalizar_texto_cmp(if ("jornada" %in% names(pi)) pi[["jornada"]][1] else NA_character_), ""),
    coalesce(normalizar_texto_cmp(if ("fecha" %in% names(pi)) pi[["fecha"]][1] else NA_character_), ""),
    coalesce(normalizar_hora_cmp(if ("hora" %in% names(pi)) pi[["hora"]][1] else NA_character_), ""),
    coalesce(normalizar_texto_cmp(if ("local" %in% names(pi)) pi[["local"]][1] else NA_character_), ""),
    coalesce(normalizar_texto_cmp(if ("visitante" %in% names(pi)) pi[["visitante"]][1] else NA_character_), ""),
    coalesce(estadio_val, ""),
    coalesce(normalizar_oficiales_cmp(entry$oficiales_delegacion), "")
  )
  paste(campos, collapse = "||")
}

firmas_programacion_iguales <- function(f1, f2) {
  is.character(f1) && is.character(f2) &&
    length(f1) == 1L && length(f2) == 1L &&
    !is.na(f1) && !is.na(f2) &&
    identical(f1, f2)
}

es_temporada_vigente_o_futura <- function(comp_season, ahora) {
  s <- normalizar_texto_cmp(comp_season)
  if (is.na(s)) return(FALSE)
  m <- str_match(s, "^(?:\\d{2}|\\d{4})/(?:\\d{2})?(\\d{2})$")
  if (is.na(m[1, 2])) return(FALSE)
  fin_anio_2d <- suppressWarnings(as.integer(m[1, 2]))
  if (is.na(fin_anio_2d)) return(FALSE)
  anio_actual <- as.integer(format(ahora, tz = "Europe/Skopje", format = "%Y"))
  mes_actual <- as.integer(format(ahora, tz = "Europe/Skopje", format = "%m"))
  fin_temporada_actual <- if (mes_actual >= 7L) (anio_actual + 1L) %% 100L else anio_actual %% 100L
  fin_anio_2d >= fin_temporada_actual
}

tiene_programacion_activa <- function(najava, ahora) {
  if (is.null(najava)) return(FALSE)
  if (is.na(najava$equipo_local_cyr) && is.na(najava$equipo_visitante_cyr)) return(FALSE)

  fecha_s <- normalizar_texto_cmp(najava$fecha_str)
  hora_s <- normalizar_hora_cmp(najava$hora_str)
  tiene_oficiales <- (!is.null(najava$oficiales_delegacion) &&
    is.data.frame(najava$oficiales_delegacion) &&
    nrow(najava$oficiales_delegacion) > 0) ||
    !is.na(normalizar_texto_cmp(najava$arbitro_principal_nombre))

  if (!is.na(fecha_s)) {
    fecha_d <- suppressWarnings(as.Date(fecha_s, format = "%d.%m.%Y"))
    hoy_skopje <- as.Date(format(ahora, tz = "Europe/Skopje", format = "%Y-%m-%d"))
    # Evitar clasificar partidos antiguos sin acta como programación futura activa
    if (!is.na(fecha_d) && fecha_d < (hoy_skopje - VENTANA_PASADO_PROGRAMACION_DIAS)) {
      return(FALSE)
    }
    return(TRUE)
  }

  # Estadio siempre viene por defecto en Comet: no cuenta como programación activa
  !is.na(hora_s) || tiene_oficiales
}

calcular_ttl_minutos <- function(id_chr, estado, fecha_p, ahora) {
  if (identical(estado, "Unscheduled")) {
    return(RECHECK_UNSCHEDULED_MINUTES)
  }
  if (identical(estado, "Live_Post")) {
    return(RECHECK_SCHEDULED_NEAR_MINUTES)
  }
  if (identical(estado, "Scheduled")) {
    if (is.null(fecha_p) || is.na(fecha_p)) {
      return(RECHECK_SCHEDULED_NEAR_MINUTES)
    }
    fecha_d <- as.Date(format(fecha_p, tz = "Europe/Skopje", format = "%Y-%m-%d"))
    hoy_skopje <- as.Date(format(ahora, tz = "Europe/Skopje", format = "%Y-%m-%d"))
    dias_hasta <- as.integer(fecha_d - hoy_skopje)
    if (is.na(dias_hasta) || dias_hasta <= 7L) {
      return(RECHECK_SCHEDULED_NEAR_MINUTES)
    }
    if (dias_hasta <= 21L) {
      return(RECHECK_SCHEDULED_MID_MINUTES)
    }
    id_num <- suppressWarnings(as.integer(id_chr))
    jitter_h <- if (!is.na(id_num)) abs(id_num) %% RECHECK_SCHEDULED_FAR_JITTER_HOURS else 0L
    return((RECHECK_SCHEDULED_FAR_BASE_HOURS + jitter_h) * 60L)
  }
  RECHECK_SCHEDULED_NEAR_MINUTES
}

jornada_tiene_archivados <- function(tracking_df, idx_row) {
  if (is.null(tracking_df) || nrow(tracking_df) == 0 || is.na(idx_row) || idx_row < 1L || idx_row > nrow(tracking_df)) {
    return(FALSE)
  }
  cn <- normalizar_texto_cmp(tracking_df$competicion_nombre[idx_row])
  ct <- normalizar_texto_cmp(tracking_df$competicion_temporada[idx_row])
  jn <- normalizar_texto_cmp(tracking_df$jornada[idx_row])
  if (is.na(cn) || is.na(jn)) return(FALSE)
  clave_obj <- construir_clave_jornada_comp(cn, ct, jn)
  if (is.na(clave_obj)) return(FALSE)

  tiene_datos_lgl <- if ("tiene_datos_completos" %in% names(tracking_df)) {
    !is.na(tracking_df$tiene_datos_completos) & as.logical(tracking_df$tiene_datos_completos)
  } else {
    rep(FALSE, nrow(tracking_df))
  }
  arch <- tracking_df[tracking_df$estado == "Archived" & tiene_datos_lgl, , drop = FALSE]
  if (nrow(arch) == 0) return(FALSE)
  claves_arch <- mapply(construir_clave_jornada_comp, arch$competicion_nombre, arch$competicion_temporada, arch$jornada, USE.NAMES = FALSE)
  clave_obj %in% claves_arch
}

construir_clave_jornada_comp <- function(comp_nombre, comp_temporada, jornada) {
  cn <- normalizar_texto_cmp(comp_nombre)
  ct <- normalizar_texto_cmp(comp_temporada)
  j <- normalizar_texto_cmp(jornada)
  if (is.na(cn) || is.na(j)) return(NA_character_)
  paste(tolower(cn), coalesce(tolower(ct), ""), tolower(j), sep = "||")
}

construir_registro_programado <- function(id_chr, najava) {
  conv_oficial <- function(val) {
    v <- normalizar_texto_cmp(val)
    if (is.na(v)) return(NA_character_)
    if (grepl("[A-Za-z\u00C0-\u017F]", v)) latin_to_cyrillic(v) else v
  }

  comp_nombre_p <- normalizar_texto_cmp(najava$competicion_najava)
  comp_temp_p <- normalizar_texto_cmp(najava$competicion_season)
  jornada_p <- normalizar_texto_cmp(najava$jornada)
  fecha_p <- normalizar_texto_cmp(najava$fecha_str)
  hora_p <- normalizar_hora_cmp(najava$hora_str)
  estadio_p <- normalizar_texto_cmp(najava$estadio)

  arb_princ <- conv_oficial(najava$arbitro_principal_nombre)
  arb_as1 <- conv_oficial(najava$arbitro_asist_1_nombre)
  arb_as2 <- conv_oficial(najava$arbitro_asist_2_nombre)
  arb_as4 <- conv_oficial(najava$arbitro_asist_4_nombre)
  deleg_p <- conv_oficial(najava$delegado_nombre)
  kont_p <- conv_oficial(najava$kontrolor)
  var1_p <- conv_oficial(najava$var_1_nombre)
  var2_p <- conv_oficial(najava$var_2_nombre)
  var3_p <- conv_oficial(najava$var_3_nombre)

  partido_info_prog <- tibble(
    id_partido = as.character(id_chr),
    competicion_nombre = comp_nombre_p,
    competicion_temporada = comp_temp_p,
    jornada = jornada_p,
    fecha = fecha_p,
    hora = hora_p,
    local = normalizar_texto_cmp(najava$equipo_local_cyr),
    visitante = normalizar_texto_cmp(najava$equipo_visitante_cyr),
    goles_local = NA_integer_,
    goles_visitante = NA_integer_,
    penales_local = NA_integer_,
    penales_visitante = NA_integer_,
    es_resultado_oficial = FALSE,
    es_cancelado = FALSE,
    es_programado = TRUE,
    estadio = estadio_p,
    arbitro_principal_nombre = arb_princ,
    arbitro_asist_1_nombre = arb_as1,
    arbitro_asist_2_nombre = arb_as2,
    arbitro_asist_4_nombre = arb_as4,
    delegado_nombre = deleg_p,
    kontrolor = kont_p,
    var_1_nombre = var1_p,
    var_2_nombre = var2_p,
    var_3_nombre = var3_p
  )

  list(
    partido_info = partido_info_prog,
    goles = tibble(
      id_partido = character(), jugadora = character(), equipo_jugadora = character(),
      equipo_acreditado = character(), minuto = integer(), dorsal = integer(), tipo = character()
    ),
    tarjetas = tibble(
      id_partido = character(), jugadora = character(), id_jugadora = character(),
      equipo = character(), dorsal = integer(), minuto = integer(), tipo = character(), motivo = character()
    ),
    alineacion_local = tibble(
      id = character(), dorsal = integer(), nombre = character(),
      nombre_latin = character(), es_portera = logical(), es_capitana = logical(), tipo = character()
    ),
    alineacion_visitante = tibble(
      id = character(), dorsal = integer(), nombre = character(),
      nombre_latin = character(), es_portera = logical(), es_capitana = logical(), tipo = character()
    ),
    cambios_local = tibble(minuto = integer(), texto = character()),
    cambios_visitante = tibble(minuto = integer(), texto = character()),
    arbitro_principal_nombre = arb_princ,
    arbitro_asist_1_nombre = arb_as1,
    arbitro_asist_2_nombre = arb_as2,
    arbitro_asist_4_nombre = arb_as4,
    delegado_nombre = deleg_p,
    kontrolor = kont_p,
    var_1_nombre = var1_p,
    var_2_nombre = var2_p,
    var_3_nombre = var3_p,
    estadio = estadio_p,
    oficiales_delegacion = if (!is.null(najava$oficiales_delegacion) && is.data.frame(najava$oficiales_delegacion)) {
      najava$oficiales_delegacion
    } else {
      tibble(rol = character(), nombre = character())
    },
    staff_local = tibble(rol = character(), nombre = character()),
    staff_visitante = tibble(rol = character(), nombre = character()),
    entrenador_local = NA_character_,
    entrenador_visitante = NA_character_
  )
}

cargar_tracking <- function(ruta = "tracking.rds") {
  if (file.exists(ruta)) {
    tracking <- readRDS(ruta)
    # Asegurar zona horaria correcta en columnas POSIXct
    if ("fecha_partido" %in% names(tracking) && !is.null(tracking$fecha_partido)) {
      tracking$fecha_partido <- force_tz(tracking$fecha_partido, tzone = "Europe/Skopje")
    }
    if ("ultima_consulta" %in% names(tracking) && !is.null(tracking$ultima_consulta)) {
      tracking$ultima_consulta <- force_tz(tracking$ultima_consulta, tzone = "Europe/Skopje")
    }
    # Migración retrocompatible de columnas de programación anticipada
    for (col_extra in c("fecha_str", "hora_str", "estadio", "jornada")) {
      if (!col_extra %in% names(tracking)) {
        tracking[[col_extra]] <- NA_character_
      }
    }
    return(tracking)
  }
  # Crear tibble vacío con el esquema completo
  tibble(
    id_partido = character(),
    estado = character(),
    fecha_partido = as.POSIXct(character(), tz = "Europe/Skopje"),
    ultima_consulta = as.POSIXct(character(), tz = "Europe/Skopje"),
    intentos_izvestaj = integer(),
    tiene_datos_completos = logical(),
    competicion_nombre = character(),
    competicion_temporada = character(),
    fecha_str = character(),
    hora_str = character(),
    estadio = character(),
    jornada = character()
  )
}

guardar_tracking <- function(tracking_df, ruta = "tracking.rds") {
  saveRDS(tracking_df, ruta)
  message(sprintf("Tracking guardado en %s (%d entradas)", ruta, nrow(tracking_df)))
}

# ============================================================================
# DECISIÓN: máquina de estados para cada ID
#
# Retorna: "skip", "skip_scheduled_fresh", "skip_unscheduled_fresh",
#          "scrape_programacion", "scrape_ambos", "scrape_izvestaj",
#          "scrape_najava_only"
# ============================================================================
decidir_accion <- function(id_chr, tracking_df, exclusiones, cache_ids, ahora, force_schedule_check = FALSE) {
  # 1. Excluidos por ID directo → scrape najava only if not yet in cache
  if (id_chr %in% exclusiones$ids) {
    if (id_chr %in% cache_ids) {
      return("skip")  # Already cached (metadata or full data)
    }
    return("scrape_najava_only")  # Need to fetch metadata from najava
  }

  # 2. Ya en caché pero sin tracking → solo saltar si es una entrada definitiva (legacy jugado/excluido)
  if (id_chr %in% cache_ids && !(id_chr %in% tracking_df$id_partido)) {
    return("skip")
  }

  # 3. Consultar estado en tracking
  idx <- which(tracking_df$id_partido == id_chr)
  if (length(idx) == 0) {
    return("scrape_ambos")
  } # Nuevo descubrimiento

  estado <- tracking_df$estado[idx[1]]
  fecha_p <- if ("fecha_partido" %in% names(tracking_df)) tracking_df$fecha_partido[idx[1]] else as.POSIXct(NA, tz = "Europe/Skopje")
  ultima_c <- if ("ultima_consulta" %in% names(tracking_df)) tracking_df$ultima_consulta[idx[1]] else as.POSIXct(NA, tz = "Europe/Skopje")
  ttl_min <- calcular_ttl_minutos(id_chr, estado, fecha_p, ahora)
  ttl_vencido <- isTRUE(force_schedule_check) || is.na(ultima_c) || ahora >= ultima_c + minutes(ttl_min)

  if (estado == "Archived") {
    return("skip")
  }

  if (estado == "Scheduled") {
    if (!is.na(fecha_p) && ahora >= fecha_p + minutes(120)) {
      return("scrape_ambos") # Ya debería existir acta definitiva
    }
    if (ttl_vencido) {
      if (is.na(fecha_p) && jornada_tiene_archivados(tracking_df, idx[1])) {
        return("scrape_ambos")
      }
      return("scrape_programacion") # Reconsultar najava (+ delegiranje si <= 14d) para detectar cambios
    }
    return("skip_scheduled_fresh")
  }

  if (estado == "Unscheduled") {
    en_cache <- id_chr %in% cache_ids
    comp_temp_tr <- if ("competicion_temporada" %in% names(tracking_df)) tracking_df$competicion_temporada[idx[1]] else NA_character_
    # Precarga retrocompatible: si es temporada vigente/futura y aún no estaba en actas_cache.rds, cargarlo
    if (!en_cache && es_temporada_vigente_o_futura(comp_temp_tr, ahora)) {
      return("scrape_programacion")
    }
    if (ttl_vencido) {
      if (jornada_tiene_archivados(tracking_df, idx[1])) {
        return("scrape_ambos")
      }
      return("scrape_programacion")
    }
    return("skip_unscheduled_fresh")
  }

  if (estado == "Live_Post") {
    if (!is.na(fecha_p) && ahora > fecha_p + hours(48) && !ttl_vencido) {
      return("skip_scheduled_fresh") # Partido posiblemente aplazado: limitar reintentos a cada 150 min
    }
    return("scrape_ambos") # Reintento
  }

  return("scrape_ambos") # Estado desconocido, intentar todo
}

# Función auxiliar para actualizar una fila en el tracking
actualizar_tracking <- function(tracking_df, id_chr, estado, fecha_partido, ahora,
                                intentos, tiene_datos, comp_nombre, comp_temporada,
                                fecha_str = NA_character_, hora_str = NA_character_,
                                estadio = NA_character_, jornada = NA_character_) {
  # Eliminar entrada anterior si existe
  tracking_df <- tracking_df %>% filter(id_partido != id_chr)
  # Añadir nueva entrada
  bind_rows(tracking_df, tibble(
    id_partido = id_chr,
    estado = estado,
    fecha_partido = fecha_partido,
    ultima_consulta = ahora,
    intentos_izvestaj = as.integer(intentos),
    tiene_datos_completos = tiene_datos,
    competicion_nombre = comp_nombre,
    competicion_temporada = comp_temporada,
    fecha_str = normalizar_texto_cmp(fecha_str),
    hora_str = normalizar_hora_cmp(hora_str),
    estadio = normalizar_texto_cmp(estadio),
    jornada = normalizar_texto_cmp(jornada)
  ))
}

# ============================================================================
# PARSEO DE NAJAVA (con extracción de fecha, hora, estadio y oficiales)
# ============================================================================
parsear_najava <- function(url, id_partido, ss_token = NULL, consultar_delegiranje = TRUE, ahora = now(tzone = "Europe/Skopje")) {
  message(sprintf("   -> Najava %s", url))
  doc <- read_html(url)

  equipo_local_cyr <- doc %>%
    html_element(".ffm-najava__team-home") %>%
    html_text(trim = TRUE)
  equipo_visitante_cyr <- doc %>%
    html_element(".ffm-najava__team-away") %>%
    html_text(trim = TRUE)
  competicion_najava_raw <- doc %>%
    html_element(".ffm-najava__competition") %>%
    html_text(trim = TRUE)

  if (is.na(equipo_local_cyr) && is.na(equipo_visitante_cyr)) {
    return(list(
      equipo_local_cyr = NA_character_,
      equipo_visitante_cyr = NA_character_
    ))
  }

  # Extraer jornada y estadio de la najava
  jornada_najava <- NA_character_
  estadio_najava <- NA_character_
  try(
    {
      info_text_najava <- doc %>%
        html_elements(".ffm-najava__meta span, .ffm-match-meta__details span, .ffm-najava__info span") %>%
        html_text(trim = TRUE)
      meta_full_najava <- doc %>%
        html_elements(".ffm-najava__meta, .ffm-match-meta__details") %>%
        html_text(trim = TRUE)
      textos_meta <- c(info_text_najava, meta_full_najava)
      textos_meta <- textos_meta[!is.na(textos_meta) & nzchar(trimws(textos_meta))]

      # Jornada estándar de liga: "N. коло"
      kolo_texts <- str_subset(textos_meta, "(?i)коло")
      if (length(kolo_texts) > 0) {
        jornada_najava <- str_extract(kolo_texts[1], "\\d+")
      } else {
        # Fallback: rondas de copa ("1/16", "1/8", "1/4", "1/2", "Ф", etc.)
        cup_texts <- str_subset(textos_meta, "(?i)1/\\d+|полуфинале|финале|четвртфинале|3/4")
        if (length(cup_texts) > 0) {
          jornada_najava <- str_trim(cup_texts[1])
        }
      }

      # Estadio en najava: prefijo 📍 (\U0001F4CD) o "Стадион:"
      estadio_spans <- str_subset(info_text_najava, "\U0001F4CD|(?i)Стадион:")
      if (length(estadio_spans) > 0) {
        estadio_najava <- str_remove(estadio_spans[1], "^.*?(\U0001F4CD|(?i)Стадион:)\\s*") %>% str_squish()
      } else if (length(meta_full_najava) > 0) {
        estadio_match <- str_match(meta_full_najava[1], "(?:\U0001F4CD|(?i)Стадион:)\\s*(.+)$")[, 2]
        if (!is.na(estadio_match)) {
          estadio_najava <- str_squish(estadio_match)
        }
      }
      estadio_najava <- normalizar_texto_cmp(estadio_najava)
    },
    silent = TRUE
  )

  # ---- EXTRACCIÓN DE FECHA Y HORA DEL PARTIDO (acotada al bloque del partido) ----
  fecha_partido_str <- NA_character_
  hora_partido_str <- NA_character_
  hora_limpia <- NA_character_
  tiene_hora_exacta <- FALSE
  fecha_hora_partido <- as.POSIXct(NA, tz = "Europe/Skopje")

  try(
    {
      # Estrategia 1: selectores específicos de la najava
      info_spans <- doc %>%
        html_elements(".ffm-najava__info span, .ffm-najava__date, .ffm-najava__time, .ffm-najava__meta span, .ffm-najava__details span, .ffm-match-meta__details span") %>%
        html_text(trim = TRUE)

      # Estrategia 2: contenedores del bloque najava (sin recurrir a body *)
      info_bloques <- doc %>%
        html_elements(".ffm-najava__meta, .ffm-najava__header span, .ffm-najava__header, .ffm-najava span") %>%
        html_text(trim = TRUE)

      candidatos_dt <- c(info_spans, info_bloques)
      candidatos_dt <- candidatos_dt[!is.na(candidatos_dt) & nzchar(trimws(candidatos_dt))]

      fecha_candidates <- str_subset(candidatos_dt, "\\d{2}\\.\\d{2}\\.\\d{4}")
      hora_candidates <- str_subset(candidatos_dt, "\\d{2}:\\d{2}")

      if (length(fecha_candidates) > 0) {
        fecha_partido_str <- str_extract(fecha_candidates[1], "\\d{2}\\.\\d{2}\\.\\d{4}")
      }
      if (length(hora_candidates) > 0) {
        hora_partido_str <- str_extract(hora_candidates[1], "\\d{2}:\\d{2}")
      }

      hora_limpia <- normalizar_hora_cmp(hora_partido_str)
      tiene_hora_exacta <- !is.na(hora_limpia)

      if (!is.na(fecha_partido_str) && !is.na(hora_limpia)) {
        fecha_hora_partido <- dmy_hm(paste(fecha_partido_str, hora_limpia), tz = "Europe/Skopje")
      } else if (!is.na(fecha_partido_str)) {
        # Hora diurna de guarda (15:00) para evitar consultas prematuras a izvestaj a las 02:00
        fecha_hora_partido <- dmy_hm(paste(fecha_partido_str, "15:00"), tz = "Europe/Skopje")
      }
    },
    silent = TRUE
  )

  # Extraer temporada del texto de competición
  competicion_season <- NA_character_
  competicion_nombre_limpia <- NA_character_
  if (!is.na(competicion_najava_raw) && competicion_najava_raw != "") {
    season_match <- str_match(competicion_najava_raw, "(\\d{4}/\\d{2}|\\d{2}/\\d{2})")
    competicion_season <- ifelse(length(season_match) > 1 && !is.na(season_match[2]), season_match[2], NA_character_)
    if (!is.na(competicion_season)) {
      competicion_nombre_limpia <- str_replace_all(competicion_najava_raw, fixed(competicion_season), "")
      competicion_nombre_limpia <- str_replace_all(competicion_nombre_limpia, "\\(\\s*\\)", "") %>%
        str_replace_all("\\s{2,}", " ") %>%
        str_trim()
    } else {
      competicion_nombre_limpia <- competicion_najava_raw
    }
  }
  competicion_najava <- competicion_nombre_limpia

  # Secciones opcionales
  jugadoras_local <- tibble()
  jugadoras_visitante <- tibble()
  staff_local <- tibble()
  staff_visitante <- tibble()
  entrenador_local <- NA_character_
  entrenador_visitante <- NA_character_
  arbitro_principal_nombre <- NA_character_
  arbitro_asist_1_nombre <- NA_character_
  arbitro_asist_2_nombre <- NA_character_
  arbitro_asist_4_nombre <- NA_character_
  delegado_nombre <- NA_character_
  kontrolor <- NA_character_
  var_1_nombre <- NA_character_
  var_2_nombre <- NA_character_
  var_3_nombre <- NA_character_

  buscar_seccion <- function(patron) {
    secciones <- doc %>% html_elements(".ffm-najava__section")
    for (sec in secciones) {
      titulo <- sec %>%
        html_element(".ffm-najava__section-title") %>%
        html_text(trim = TRUE)
      if (!is.na(titulo) && str_detect(titulo, patron)) {
        return(sec)
      }
    }
    return(NULL)
  }

  extraer_jugadoras_najava <- function(team_col_node) {
    jugadoras <- team_col_node %>% html_elements(".ffm-najava__player")
    if (length(jugadoras) == 0) {
      return(tibble())
    }
    map_dfr(jugadoras, function(nodo) {
      tibble(
        dorsal = nodo %>% html_element(".ffm-najava__shirt") %>% html_text(trim = TRUE) %>% as.integer(),
        es_portera = length(html_elements(nodo, ".ffm-najava__pos-g")) > 0,
        es_capitana = length(html_elements(nodo, ".ffm-najava__captain")) > 0
      )
    })
  }

  mapa_roles_staff <- c(
    "Главен тренер" = "head_coach",
    "Помошен тренер" = "assistant_coach",
    "Физиотерапевт" = "physiotherapist",
    "Доктор" = "doctor",
    "Клупски претставник" = "club_representative",
    "Администратор" = "administrator",
    "Кондициски тренер" = "fitness_coach",
    "Безбедносно лице" = "security_commissioner",
    "Тренер на голмани" = "goalkeeping_coach"
  )

  extraer_staff_equipo <- function(team_col_node) {
    items <- team_col_node %>% html_elements(".ffm-najava__staff")
    if (length(items) == 0) {
      return(tibble())
    }
    map_dfr(items, function(item) {
      rol_raw <- item %>%
        html_element(".ffm-najava__staff-role") %>%
        html_text(trim = TRUE)
      nombre <- item %>%
        html_element(".ffm-najava__staff-name") %>%
        html_text(trim = TRUE)
      if (is.na(rol_raw) || is.na(nombre)) {
        return(tibble())
      }
      rol_limpio <- str_remove_all(rol_raw, ":") %>% str_trim()
      rol_key <- mapa_roles_staff[rol_limpio]
      if (is.na(rol_key)) rol_key <- tolower(str_replace_all(rol_limpio, " ", "_"))
      tibble(rol = unname(rol_key), nombre = nombre)
    })
  }

  extraer_oficiales_najava <- function(sec_oficiales) {
    oficiales <- sec_oficiales %>% html_elements(".ffm-najava__official")
    if (length(oficiales) == 0) {
      return(tibble(role = character(), nombre = character()))
    }
    map_dfr(oficiales, function(of) {
      role_raw <- of %>%
        html_element(".ffm-najava__official-role") %>%
        html_text(trim = TRUE)
      nombre <- of %>%
        html_element(".ffm-najava__official-name") %>%
        html_text(trim = TRUE)
      if (is.na(role_raw)) role_raw <- ""
      tibble(role = str_trim(role_raw), nombre = nombre)
    })
  }

  try(
    {
      sec_sostav <- buscar_seccion("Состав")
      if (!is.null(sec_sostav)) {
        cols <- sec_sostav %>% html_elements(".ffm-najava__team-col")
        if (length(cols) >= 2) {
          jugadoras_local <- extraer_jugadoras_najava(cols[[1]])
          jugadoras_visitante <- extraer_jugadoras_najava(cols[[2]])
        }
      }

      sec_staff <- buscar_seccion("Стручен штаб")
      if (!is.null(sec_staff)) {
        cols <- sec_staff %>% html_elements(".ffm-najava__team-col")
        for (col in cols) {
          if (str_detect(html_attr(col, "class"), "away")) {
            staff_visitante <- extraer_staff_equipo(col)
            coach_row <- staff_visitante %>% filter(rol == "head_coach")
            if (nrow(coach_row) > 0) entrenador_visitante <- coach_row$nombre[1]
          } else {
            staff_local <- extraer_staff_equipo(col)
            coach_row <- staff_local %>% filter(rol == "head_coach")
            if (nrow(coach_row) > 0) entrenador_local <- coach_row$nombre[1]
          }
        }
      }

      oficiales_najava <- tibble(role = character(), nombre = character())
      sec_oficiales <- buscar_seccion("Судии и делегати")
      if (!is.null(sec_oficiales)) {
        oficiales_najava <- extraer_oficiales_najava(sec_oficiales)
        for (i in seq_len(nrow(oficiales_najava))) {
          rol <- oficiales_najava$role[i]
          nombre <- oficiales_najava$nombre[i]
          if (is.na(nombre) || nombre == "") next
          if (str_detect(rol, "^Главен\\s+судија$")) {
            arbitro_principal_nombre <- nombre
          } else if (str_detect(rol, "^1\\.\\s*помошен\\s+судија$")) {
            arbitro_asist_1_nombre <- nombre
          } else if (str_detect(rol, "^2\\.\\s*помошен\\s+судија$")) {
            arbitro_asist_2_nombre <- nombre
          } else if (str_detect(rol, "^Четврти\\s+судија$")) {
            arbitro_asist_4_nombre <- nombre
          } else if (str_detect(rol, "^Контролор$")) {
            kontrolor <- nombre
          } else if (str_detect(rol, "^Делегат$")) {
            delegado_nombre <- nombre
          } else if (str_detect(rol, "^ВАР судија$")) {
            var_1_nombre <- nombre
          } else if (str_detect(rol, "^АВАР судија$")) {
            var_2_nombre <- nombre
          } else if (str_detect(rol, "^ВАР оператор$")) {
            var_3_nombre <- nombre
          }
        }
      }

      # Consultar delegiranje AJAX solo si procede: partido ya iniciado, dentro de la ventana de delegación (<= 14d),
      # o si la propia najava ya muestra la sección de oficiales
      fecha_d_najava <- if (!is.na(fecha_partido_str)) suppressWarnings(as.Date(fecha_partido_str, format = "%d.%m.%Y")) else as.Date(NA)
      hoy_skopje_ajax <- as.Date(format(ahora, tz = "Europe/Skopje", format = "%Y-%m-%d"))
      dentro_ventana_ajax <- !is.na(fecha_d_najava) && fecha_d_najava <= (hoy_skopje_ajax + VENTANA_AJAX_DELEGIRANJE_DIAS)
      ya_inicio_ajax <- !is.na(fecha_hora_partido) && ahora >= fecha_hora_partido
      tiene_bloque_oficiales_html <- !is.null(sec_oficiales) || nrow(oficiales_najava) > 0

      debe_consultar_ajax <- isTRUE(consultar_delegiranje) &&
        (ya_inicio_ajax || dentro_ventana_ajax || tiene_bloque_oficiales_html)

      delegacion_oficiales <- tibble(rol = character(), nombre = character())
      delegiranje_consultado_flag <- FALSE
      if (debe_consultar_ajax) {
        es_futuro_ajax <- is.na(fecha_hora_partido) || ahora < fecha_hora_partido
        es_pasado_ajax <- !is.na(fecha_hora_partido) && ahora >= (fecha_hora_partido + minutes(120))
        del_res <- get_delegiranje_data(
          id_partido,
          ss_token,
          priorizar_scheduled = !es_pasado_ajax,
          solo_scheduled = es_futuro_ajax
        )
        delegiranje_consultado_flag <- !is.null(del_res)
        if (!is.null(del_res) && is.data.frame(del_res)) {
          delegacion_oficiales <- del_res
        }
      }

      # Respaldo con oficiales de la sección de najava si AJAX vino vacío
      if ((is.null(delegacion_oficiales) || nrow(delegacion_oficiales) == 0) && nrow(oficiales_najava) > 0) {
        delegacion_oficiales <- oficiales_najava %>%
          transmute(
            rol = str_remove(role, ":$") %>% str_trim(),
            nombre = str_trim(nombre)
          ) %>%
          filter(!is.na(nombre), nzchar(nombre))
      }

      # Si tenemos datos de delegiranje, priorizar nombres mapeados (todos los roles)
      if (!is.null(delegacion_oficiales) && nrow(delegacion_oficiales) > 0) {
        m_princ <- delegacion_oficiales %>%
          filter(str_detect(rol, "(?i)Главен судија")) %>%
          pull(nombre)
        m_as1 <- delegacion_oficiales %>%
          filter(str_detect(rol, "(?i)1\\. помошен")) %>%
          pull(nombre)
        m_as2 <- delegacion_oficiales %>%
          filter(str_detect(rol, "(?i)2\\. помошен")) %>%
          pull(nombre)
        m_as4 <- delegacion_oficiales %>%
          filter(str_detect(rol, "(?i)Четврти судија")) %>%
          pull(nombre)
        m_deleg <- delegacion_oficiales %>%
          filter(str_detect(rol, "(?i)Делегат")) %>%
          pull(nombre)
        m_kont <- delegacion_oficiales %>%
          filter(str_detect(rol, "(?i)Контролор")) %>%
          pull(nombre)
        m_var <- delegacion_oficiales %>%
          filter(str_detect(rol, "(?i)ВАР судија")) %>%
          pull(nombre)
        m_avar <- delegacion_oficiales %>%
          filter(str_detect(rol, "(?i)АВАР судија")) %>%
          pull(nombre)
        m_var_op <- delegacion_oficiales %>%
          filter(str_detect(rol, "(?i)ВАР оператор")) %>%
          pull(nombre)

        if (length(m_princ) > 0) arbitro_principal_nombre <- m_princ[1]
        if (length(m_as1) > 0) arbitro_asist_1_nombre <- m_as1[1]
        if (length(m_as2) > 0) arbitro_asist_2_nombre <- m_as2[1]
        if (length(m_as4) > 0) arbitro_asist_4_nombre <- m_as4[1]
        if (length(m_deleg) > 0) delegado_nombre <- m_deleg[1]
        if (length(m_kont) > 0) kontrolor <- m_kont[1]
        if (length(m_var) > 0) var_1_nombre <- m_var[1]
        if (length(m_avar) > 0) var_2_nombre <- m_avar[1]
        if (length(m_var_op) > 0) var_3_nombre <- m_var_op[1]
      }
    },
    silent = TRUE
  )

  if (!exists("delegacion_oficiales", inherits = FALSE) || is.null(delegacion_oficiales)) {
    delegacion_oficiales <- tibble(rol = character(), nombre = character())
  }

  list(
    equipo_local_cyr = if (!is.na(equipo_local_cyr) && equipo_local_cyr != "") equipo_local_cyr else NA_character_,
    equipo_visitante_cyr = if (!is.na(equipo_visitante_cyr) && equipo_visitante_cyr != "") equipo_visitante_cyr else NA_character_,
    competicion_najava = if (!is.na(competicion_najava) && competicion_najava != "") competicion_najava else NA_character_,
    competicion_season = if (!is.na(competicion_season) && competicion_season != "") competicion_season else NA_character_,
    jugadoras_local = jugadoras_local,
    jugadoras_visitante = jugadoras_visitante,
    staff_local = staff_local,
    staff_visitante = staff_visitante,
    entrenador_local = entrenador_local,
    entrenador_visitante = entrenador_visitante,
    arbitro_principal_nombre = arbitro_principal_nombre,
    arbitro_asist_1_nombre = arbitro_asist_1_nombre,
    arbitro_asist_2_nombre = arbitro_asist_2_nombre,
    arbitro_asist_4_nombre = arbitro_asist_4_nombre,
    delegado_nombre = delegado_nombre,
    kontrolor = kontrolor,
    var_1_nombre = var_1_nombre,
    var_2_nombre = var_2_nombre,
    var_3_nombre = var_3_nombre,
    fecha_hora_partido = fecha_hora_partido,
    fecha_str = fecha_partido_str,
    hora_str = hora_limpia,
    tiene_hora_exacta = tiene_hora_exacta,
    estadio = estadio_najava,
    jornada = jornada_najava,
    competicion_completa = competicion_najava_raw,
    oficiales_delegacion = delegacion_oficiales,
    delegiranje_consultado = exists("delegiranje_consultado_flag", inherits = FALSE) && isTRUE(delegiranje_consultado_flag)
  )
}

# ============================================================================
# ENRIQUECER RESULTADO DE IZVESTAJ CON DATOS DE NAJAVA
# ============================================================================
enriquecer_con_najava <- function(resultado, najava) {
  if (is.null(resultado) || is.null(najava)) {
    return(resultado)
  }

  if (!is.null(najava$equipo_local_cyr) && !is.na(najava$equipo_local_cyr)) {
    resultado$partido_info$local <- najava$equipo_local_cyr
  }
  if (!is.null(najava$equipo_visitante_cyr) && !is.na(najava$equipo_visitante_cyr)) {
    resultado$partido_info$visitante <- najava$equipo_visitante_cyr
  }
  if (!is.null(najava$competicion_najava) && !is.na(najava$competicion_najava) && najava$competicion_najava != "") {
    resultado$partido_info$competicion_nombre <- najava$competicion_najava
  }

  if ((is.null(resultado$partido_info$competicion_temporada) || is.na(resultado$partido_info$competicion_temporada) || resultado$partido_info$competicion_temporada == "") &&
    !is.null(najava$competicion_season) && !is.na(najava$competicion_season) && najava$competicion_season != "") {
    resultado$partido_info$competicion_temporada <- najava$competicion_season
  }

  actualizar_alineacion <- function(alineacion_df, najava_jug) {
    if (nrow(alineacion_df) == 0 || nrow(najava_jug) == 0) {
      return(alineacion_df)
    }
    alineacion_df %>%
      left_join(najava_jug %>% select(dorsal, es_portera_n = es_portera, es_capitana_n = es_capitana), by = "dorsal") %>%
      mutate(
        es_portera = if_else(!is.na(es_portera_n), es_portera_n, es_portera),
        es_capitana = if_else(!is.na(es_capitana_n), es_capitana_n, es_capitana)
      ) %>%
      select(-es_portera_n, -es_capitana_n)
  }

  resultado$alineacion_local <- actualizar_alineacion(resultado$alineacion_local, najava$jugadoras_local)
  resultado$alineacion_visitante <- actualizar_alineacion(resultado$alineacion_visitante, najava$jugadoras_visitante)

  resultado$staff_local <- najava$staff_local
  resultado$staff_visitante <- najava$staff_visitante
  resultado$entrenador_local <- najava$entrenador_local
  resultado$entrenador_visitante <- najava$entrenador_visitante

  if (!is.null(najava$arbitro_principal_nombre) && !is.na(najava$arbitro_principal_nombre) && najava$arbitro_principal_nombre != "") {
    resultado$arbitro_principal_nombre <- najava$arbitro_principal_nombre
  }
  if (!is.null(najava$arbitro_asist_1_nombre) && !is.na(najava$arbitro_asist_1_nombre) && najava$arbitro_asist_1_nombre != "") {
    resultado$arbitro_asist_1_nombre <- najava$arbitro_asist_1_nombre
  }
  if (!is.null(najava$arbitro_asist_2_nombre) && !is.na(najava$arbitro_asist_2_nombre) && najava$arbitro_asist_2_nombre != "") {
    resultado$arbitro_asist_2_nombre <- najava$arbitro_asist_2_nombre
  }
  if (!is.null(najava$arbitro_asist_4_nombre) && !is.na(najava$arbitro_asist_4_nombre) && najava$arbitro_asist_4_nombre != "") {
    resultado$arbitro_asist_4_nombre <- najava$arbitro_asist_4_nombre
  }
  if (!is.null(najava$kontrolor) && !is.na(najava$kontrolor) && najava$kontrolor != "") {
    resultado$kontrolor <- najava$kontrolor
  }
  if (!is.null(najava$delegado_nombre) && !is.na(najava$delegado_nombre) && najava$delegado_nombre != "") {
    resultado$delegado_nombre <- najava$delegado_nombre
  }
  if (!is.null(najava$var_1_nombre) && !is.na(najava$var_1_nombre) && najava$var_1_nombre != "") {
    resultado$var_1_nombre <- najava$var_1_nombre
  }
  if (!is.null(najava$var_2_nombre) && !is.na(najava$var_2_nombre) && najava$var_2_nombre != "") {
    resultado$var_2_nombre <- najava$var_2_nombre
  }
  if (!is.null(najava$var_3_nombre) && !is.na(najava$var_3_nombre) && najava$var_3_nombre != "") {
    resultado$var_3_nombre <- najava$var_3_nombre
  }

  if (!is.null(najava$oficiales_delegacion) && nrow(najava$oficiales_delegacion) > 0) {
    resultado$oficiales_delegacion <- najava$oficiales_delegacion
  }

  # Respaldo de estadio desde najava si faltara en el izvestaj
  if (is.na(normalizar_texto_cmp(resultado$estadio)) && !is.na(normalizar_texto_cmp(najava$estadio))) {
    resultado$estadio <- normalizar_texto_cmp(najava$estadio)
    resultado$partido_info$estadio <- resultado$estadio
  }

  resultado$partido_info$es_programado <- FALSE

  resultado
}

# ============================================================================
# MAIN: Flujo principal con tracking de estados y early-exit
# ============================================================================
main <- function() {
  competiciones_rangos <- leer_rangos_ids("rangos_ids.txt")
  if (length(competiciones_rangos) == 0) stop("No hay rangos válidos en rangos_ids")

  ruta_cache <- "actas_cache.rds"
  cache <- if (file.exists(ruta_cache)) readRDS(ruta_cache) else list()

  tracking <- cargar_tracking("tracking.rds")
  exclusiones <- leer_exclusiones()
  ids_excluidos <- exclusiones$ids
  reglas_retirados <- exclusiones$reglas
  cache_ids <- names(cache)
  ahora <- now(tzone = "Europe/Skopje")
  force_schedule_check <- tolower(trimws(Sys.getenv("FORCE_SCHEDULE_CHECK", "false"))) %in% c("true", "1", "yes")

  # Load official results for score lookup during najava-only scraping
  official_results_lookup <- tibble(id_partido = character(), goles_local = numeric(), goles_visitante = numeric())
  if (file.exists("official_results.txt")) {
    tryCatch({
      official_results_lookup <- read_csv("official_results.txt", show_col_types = FALSE) %>%
        mutate(id_partido = as.character(id_partido)) %>%
        distinct(id_partido, .keep_all = TRUE)
    }, error = function(e) message("   ! Error loading official_results.txt: ", e$message))
  }

  # Evaluar reglas de equipos retirados contra la caché para detectar IDs excluidos dinámicamente
  ids_excluidos_dinamicos <- character(0)
  if (nrow(exclusiones$reglas) > 0) {
    ids_excluidos_dinamicos <- unlist(lapply(cache_ids, function(id) {
      entry <- cache[[id]]
      p_info <- entry$partido_info
      if (is.null(p_info) || !is.data.frame(p_info) || nrow(p_info) == 0) return(NULL)
      match_regla <- buscar_regla_retirado(
        local_nm = if ("local" %in% names(p_info)) p_info[["local"]][1] else NA_character_,
        visit_nm = if ("visitante" %in% names(p_info)) p_info[["visitante"]][1] else NA_character_,
        comp_nombre = if ("competicion_nombre" %in% names(p_info)) p_info[["competicion_nombre"]][1] else NA_character_,
        comp_temp = if ("competicion_temporada" %in% names(p_info)) p_info[["competicion_temporada"]][1] else NA_character_,
        comp_completa = NA_character_,
        jornada_val = if ("jornada" %in% names(p_info)) p_info[["jornada"]][1] else NA_character_,
        reglas_df = exclusiones$reglas,
        permitir_sin_temporada = leer_flag_partido(p_info, "es_cancelado") || leer_flag_partido(p_info, "es_resultado_oficial")
      )
      if (!is.null(match_regla)) return(id)
      NULL
    }))
  }

  ids_excluidos_all <- unique(c(ids_excluidos, ids_excluidos_dinamicos))

  # --- Detección retroactiva: partidos normales que ahora entran en la lista de exclusión ---
  ids_retroactivos <- intersect(cache_ids, ids_excluidos_all)
  if (length(ids_retroactivos) > 0) {
    ids_retroactivos <- ids_retroactivos[vapply(ids_retroactivos, function(id) {
      p_info <- cache[[id]]$partido_info
      if (is.null(p_info)) return(TRUE)
      !leer_flag_partido(p_info, "es_resultado_oficial") && !leer_flag_partido(p_info, "es_cancelado")
    }, FUN.VALUE = logical(1))]
  }

  # --- Detección retroactiva inversa: partidos excluidos que ya no figuran como excluidos ---
  ids_retroactivos_reverse <- setdiff(cache_ids, ids_excluidos_all)
  if (length(ids_retroactivos_reverse) > 0) {
    ids_retroactivos_reverse <- ids_retroactivos_reverse[vapply(ids_retroactivos_reverse, function(id) {
      p_info <- cache[[id]]$partido_info
      if (is.null(p_info)) return(FALSE)
      leer_flag_partido(p_info, "es_resultado_oficial") || leer_flag_partido(p_info, "es_cancelado")
    }, FUN.VALUE = logical(1))]
  }

  ids_retroactivos_all <- unique(c(ids_retroactivos, ids_retroactivos_reverse))

  if (length(ids_retroactivos_all) > 0) {
    message(sprintf("   > Retroactivo: %d partido(s) cambiaron su estado de exclusión y se volverán a consultar.", length(ids_retroactivos_all)))
    cache_ids <- setdiff(cache_ids, ids_retroactivos_all)
    tracking <- tracking %>% filter(!id_partido %in% ids_retroactivos_all)
  }

  # Incluir exclusiones dinámicas confirmadas en el conjunto de exclusiones para decidir_accion()
  exclusiones$ids <- unique(c(exclusiones$ids, ids_excluidos_dinamicos))

  # Sanear entradas definitivas en caché (jugadas, canceladas u oficiales) cuyo tracking quedó desactualizado
  if (nrow(tracking) > 0 && length(cache_ids) > 0) {
    ids_no_archivados <- tracking$id_partido[tracking$estado != "Archived"]
    ids_a_sanear <- intersect(ids_no_archivados, cache_ids)
    if (length(ids_a_sanear) > 0) {
      ids_a_sanear <- ids_a_sanear[vapply(ids_a_sanear, function(id) {
        entrada_cache_es_definitiva(cache[[id]])
      }, FUN.VALUE = logical(1))]
      if (length(ids_a_sanear) > 0) {
        tracking$estado[tracking$id_partido %in% ids_a_sanear] <- "Archived"
        message(sprintf("   > Tracking saneado: %d partido(s) definitivos en caché marcados como Archived.", length(ids_a_sanear)))
      }
    }
  }

  # Migrar entradas del caché sin fila en tracking (definitivas -> Archived; programadas -> Scheduled/Unscheduled)
  ids_legacy <- setdiff(cache_ids, tracking$id_partido)
  if (length(ids_legacy) > 0) {
    es_def_vec <- vapply(ids_legacy, function(id) entrada_cache_es_definitiva(cache[[id]]), FUN.VALUE = logical(1))
    ids_legacy_def <- ids_legacy[es_def_vec]
    ids_legacy_prog <- ids_legacy[!es_def_vec]

    if (length(ids_legacy_def) > 0) {
      message(sprintf("Migrando %d IDs definitivos del caché legacy al tracking como Archived", length(ids_legacy_def)))
      tracking <- bind_rows(tracking, tibble(
        id_partido = ids_legacy_def,
        estado = "Archived",
        fecha_partido = as.POSIXct(NA, tz = "Europe/Skopje"),
        ultima_consulta = ahora,
        intentos_izvestaj = 0L,
        tiene_datos_completos = TRUE,
        competicion_nombre = NA_character_,
        competicion_temporada = NA_character_,
        fecha_str = NA_character_,
        hora_str = NA_character_,
        estadio = NA_character_,
        jornada = NA_character_
      ))
    }

    if (length(ids_legacy_prog) > 0) {
      message(sprintf("Reconstruyendo tracking para %d IDs programados en caché", length(ids_legacy_prog)))
      filas_prog <- lapply(ids_legacy_prog, function(id) {
        pi <- cache[[id]]$partido_info
        f_s <- if (!is.null(pi) && "fecha" %in% names(pi)) normalizar_texto_cmp(pi$fecha[1]) else NA_character_
        h_s <- if (!is.null(pi) && "hora" %in% names(pi)) normalizar_hora_cmp(pi$hora[1]) else NA_character_
        est_s <- if (!is.null(pi) && "estadio" %in% names(pi)) normalizar_texto_cmp(pi$estadio[1]) else NA_character_
        jor_s <- if (!is.null(pi) && "jornada" %in% names(pi)) normalizar_texto_cmp(pi$jornada[1]) else NA_character_
        cn_s <- if (!is.null(pi) && "competicion_nombre" %in% names(pi)) normalizar_texto_cmp(pi$competicion_nombre[1]) else NA_character_
        ct_s <- if (!is.null(pi) && "competicion_temporada" %in% names(pi)) normalizar_texto_cmp(pi$competicion_temporada[1]) else NA_character_
        fp <- if (!is.na(f_s) && !is.na(h_s)) {
          dmy_hm(paste(f_s, h_s), tz = "Europe/Skopje")
        } else if (!is.na(f_s)) {
          dmy_hm(paste(f_s, "15:00"), tz = "Europe/Skopje")
        } else {
          as.POSIXct(NA, tz = "Europe/Skopje")
        }
        tiene_fh <- !is.na(f_s) || !is.na(h_s)
        tibble(
          id_partido = id,
          estado = if (tiene_fh) "Scheduled" else "Unscheduled",
          fecha_partido = fp,
          ultima_consulta = as.POSIXct(NA, tz = "Europe/Skopje"),
          intentos_izvestaj = 0L,
          tiene_datos_completos = FALSE,
          competicion_nombre = cn_s,
          competicion_temporada = ct_s,
          fecha_str = f_s,
          hora_str = h_s,
          estadio = est_s,
          jornada = jor_s
        )
      })
      tracking <- bind_rows(tracking, bind_rows(filas_prog))
    }
  }

  total_ids <- sum(sapply(competiciones_rangos, function(c) length(c$ids)))

  # Obtener el token SS dinámicamente (intentar con varios IDs si es necesario)
  ss_token_sesion <- NULL
  if (total_ids > 0) {
    # Intentar con el primero, el del medio y el último de la primera competición
    ids_prueba <- c(
      as.character(competiciones_rangos[[1]]$ids[1]),
      as.character(competiciones_rangos[[1]]$ids[floor(length(competiciones_rangos[[1]]$ids) / 2) + 1]),
      as.character(competiciones_rangos[[1]]$ids[length(competiciones_rangos[[1]]$ids)])
    )
    for (id_t in unique(ids_prueba)) {
      ss_token_sesion <- obtener_ss_token(id_t)
      if (!is.null(ss_token_sesion)) break
    }
  }

  message(sprintf(
    "Competiciones: %d | IDs totales: %d | Caché: %d | Tracking: %d | Excluidos: %d | Token: %s",
    length(competiciones_rangos), total_ids, length(cache), nrow(tracking), length(ids_excluidos),
    ifelse(is.null(ss_token_sesion), "FALLO (se intentará bajo demanda)", ss_token_sesion)
  ))

  partidos_procesados <- 0
  partidos_skipped <- 0
  ids_modificados_sesion <- character(0)

  # Límite blando de tiempo (en minutos) para salir limpiamente y guardar caché en CI
  scrape_max_minutes_raw <- suppressWarnings(as.numeric(Sys.getenv("SCRAPE_MAX_MINUTES", unset = "")))
  scrape_max_minutes <- if (!is.na(scrape_max_minutes_raw) && scrape_max_minutes_raw > 0) scrape_max_minutes_raw else Inf
  t_inicio_scrape <- Sys.time()
  limite_tiempo_alcanzado <- FALSE

  # Guardado en bloques (cada 25 cambios o al cerrar cada competición) para evitar
  # recomprimir actas_cache.rds en cada único partido
  CHECKPOINT_EVERY <- 25L
  cambios_desde_checkpoint <- 0L
  cache_dirty <- FALSE
  tracking_dirty <- FALSE

  guardar_checkpoint <- function(forzar = FALSE) {
    if (!forzar && cambios_desde_checkpoint < CHECKPOINT_EVERY) return(invisible(NULL))
    if (cache_dirty) {
      saveRDS(cache, ruta_cache)
      cache_dirty <<- FALSE
    }
    if (tracking_dirty) {
      guardar_tracking(tracking, "tracking.rds")
      tracking_dirty <<- FALSE
    }
    cambios_desde_checkpoint <<- 0L
  }

  marcar_checkpoint <- function(cache_mod = FALSE, tracking_mod = FALSE) {
    if (cache_mod) cache_dirty <<- TRUE
    if (tracking_mod) tracking_dirty <<- TRUE
    if (cache_mod || tracking_mod) {
      cambios_desde_checkpoint <<- cambios_desde_checkpoint + 1L
      guardar_checkpoint(forzar = FALSE)
    }
  }

  if (is.finite(scrape_max_minutes)) {
    message(sprintf("Límite blando de scraping activo: %.0f minutos (checkpoint cada %d IDs).", scrape_max_minutes, CHECKPOINT_EVERY))
  }

  for (comp_idx in seq_along(competiciones_rangos)) {
    if (limite_tiempo_alcanzado) break
    comp <- competiciones_rangos[[comp_idx]]
    message(sprintf(
      "\n=== Competición %d/%d: %s (%d IDs) ===",
      comp_idx, length(competiciones_rangos), comp$label, length(comp$ids)
    ))
    consecutivos_vacios <- 0
    consecutivos_sin_acta <- 0
    consecutivos_no_programados <- 0
    pendientes_ronda <- list()

    # Pre-cargar las jornadas con partidos próximos (<= 21 días) con fecha u hora real en caché
    rondas_programadas_comp <- character(0)
    hoy_skopje_comp <- as.Date(format(ahora, tz = "Europe/Skopje", format = "%Y-%m-%d"))
    for (id_c in intersect(as.character(comp$ids), names(cache))) {
      pi_c <- cache[[id_c]]$partido_info
      if (!is.null(pi_c) && leer_flag_partido(pi_c, "es_programado")) {
        fecha_c_str <- normalizar_texto_cmp(if ("fecha" %in% names(pi_c)) pi_c[["fecha"]][1] else NA_character_)
        hora_c_str <- normalizar_hora_cmp(if ("hora" %in% names(pi_c)) pi_c[["hora"]][1] else NA_character_)
        fecha_c_d <- if (!is.na(fecha_c_str)) suppressWarnings(as.Date(fecha_c_str, format = "%d.%m.%Y")) else as.Date(NA)
        es_ronda_cercana <- (!is.na(fecha_c_d) && fecha_c_d <= (hoy_skopje_comp + 21L)) || (is.na(fecha_c_d) && !is.na(hora_c_str))
        if (es_ronda_cercana) {
          clave_r <- construir_clave_jornada_comp(pi_c$competicion_nombre, pi_c$competicion_temporada, pi_c$jornada)
          if (!is.na(clave_r)) rondas_programadas_comp <- union(rondas_programadas_comp, clave_r)
        }
      }
    }

    for (id_num in comp$ids) {
      id_chr <- as.character(id_num)

      accion <- decidir_accion(
        id_chr, tracking, exclusiones, cache_ids, ahora,
        force_schedule_check = force_schedule_check
      )

      if (accion != "skip" && is.finite(scrape_max_minutes)) {
        mins_transcurridos <- as.numeric(difftime(Sys.time(), t_inicio_scrape, units = "mins"))
        if (mins_transcurridos >= scrape_max_minutes) {
          message(sprintf(
            "\n>>> Límite blando de tiempo alcanzado (%.1f/%.0f min). Guardando caché y tracking limpiamente para continuar en la siguiente ejecución.",
            mins_transcurridos, scrape_max_minutes
          ))
          limite_tiempo_alcanzado <- TRUE
          break
        }
      }

      if (accion == "skip") {
        # Modo backfill: si está en caché (ya jugado) pero sin los datos de oficiales
        if (id_chr %in% names(cache) &&
            is.null(cache[[id_chr]]$oficiales_delegacion) &&
            !leer_flag_partido(cache[[id_chr]]$partido_info, "es_programado")) {
          if (is.finite(scrape_max_minutes)) {
            mins_transcurridos <- as.numeric(difftime(Sys.time(), t_inicio_scrape, units = "mins"))
            if (mins_transcurridos >= scrape_max_minutes) {
              message(sprintf(
                "\n>>> Límite blando de tiempo alcanzado en backfill (%.1f/%.0f min). Guardando progreso limpiamente.",
                mins_transcurridos, scrape_max_minutes
              ))
              limite_tiempo_alcanzado <- TRUE
              break
            }
          }
          message(sprintf("  [%s] ID %s -> backfill delegiranje (AJAX quirúrgico)", comp$label, id_chr))
          del_data <- get_delegiranje_data(id_chr, ss_token_sesion)

          if (is.null(del_data)) {
            message(sprintf("   ID %s: error en delegiranje (posible token o red)", id_chr))
          } else if (nrow(del_data) == 0) {
            consecutivos_vacios <- consecutivos_vacios + 1
            message(sprintf("   ID %s: delegiranje vacío (%d/15 consecutivos)", id_chr, consecutivos_vacios))
            if (consecutivos_vacios >= 15) {
              message(sprintf("   >>> Salida anticipada (backfill): 15 vacíos en %s.", comp$label))
              break
            }
          } else {
            consecutivos_vacios <- 0
            consecutivos_sin_acta <- 0
            consecutivos_no_programados <- 0
            cache[[id_chr]]$oficiales_delegacion <- del_data
            partidos_procesados <- partidos_procesados + 1
            ids_modificados_sesion <- unique(c(ids_modificados_sesion, id_chr))
            marcar_checkpoint(cache_mod = TRUE)
          }
          Sys.sleep(runif(1, 0.35, 0.75))
          next
        }
        consecutivos_vacios <- 0
        consecutivos_sin_acta <- 0
        consecutivos_no_programados <- 0
        partidos_skipped <- partidos_skipped + 1
        next
      }

      if (accion == "skip_scheduled_fresh") {
        consecutivos_vacios <- 0
        consecutivos_sin_acta <- 0
        consecutivos_no_programados <- 0
        partidos_skipped <- partidos_skipped + 1
        next
      }

      if (accion == "skip_unscheduled_fresh") {
        consecutivos_vacios <- 0
        consecutivos_no_programados <- consecutivos_no_programados + 1
        partidos_skipped <- partidos_skipped + 1
        if (consecutivos_no_programados >= MAX_CONSECUTIVOS_NO_PROGRAMADOS) {
          message(sprintf(
            "   >>> Salida anticipada (sin programar): %d partidos consecutivos sin fecha en %s.",
            consecutivos_no_programados, comp$label
          ))
          break
        }
        next
      }

      # --- SCRAPE NAJAVA ONLY (partidos excluidos: cancelados o resultado oficial) ---
      if (accion == "scrape_najava_only") {
        message(sprintf("  [%s] ID %s -> scrape_najava_only (partido excluido)", comp$label, id_chr))
        url_najava <- sprintf("https://ffm.mk/najava/%s/", id_chr)
        Sys.sleep(runif(1, 0.35, 0.75))

        najava_excl <- tryCatch(
          parsear_najava(url_najava, id_chr, ss_token_sesion, ahora = ahora),
          error = function(e) {
            message(sprintf("   Najava %s fallo: %s", id_chr, e$message))
            NULL
          }
        )

        najava_vacia_excl <- is.null(najava_excl) ||
          (is.na(najava_excl$equipo_local_cyr) && is.na(najava_excl$equipo_visitante_cyr))

        if (najava_vacia_excl) {
          consecutivos_vacios <- consecutivos_vacios + 1
          message(sprintf("   ID %s: najava vacía (excluido, %d/7 consecutivos)", id_chr, consecutivos_vacios))

          intentos_prev_excl <- 0L
          idx_excl <- which(tracking$id_partido == id_chr)
          if (length(idx_excl) > 0) {
            intentos_prev_excl <- tracking$intentos_izvestaj[idx_excl[1]]
          }
          nuevos_intentos_excl <- intentos_prev_excl + 1L

          if (nuevos_intentos_excl >= 3) {
            tracking <- actualizar_tracking(
              tracking, id_chr, "Archived",
              fecha_partido = as.POSIXct(NA, tz = "Europe/Skopje"),
              ahora = ahora, intentos = nuevos_intentos_excl, tiene_datos = FALSE,
              comp_nombre = NA_character_, comp_temporada = NA_character_
            )
            message(sprintf("   ID %s: najava vacía x3 → Archived permanentemente.", id_chr))
          } else {
            tracking <- actualizar_tracking(
              tracking, id_chr, "Live_Post",
              fecha_partido = as.POSIXct(NA, tz = "Europe/Skopje"),
              ahora = ahora, intentos = nuevos_intentos_excl, tiene_datos = FALSE,
              comp_nombre = NA_character_, comp_temporada = NA_character_
            )
            message(sprintf("   ID %s: najava vacía (intento %d/3) → Live_Post para reintentar.", id_chr, nuevos_intentos_excl))
          }
          marcar_checkpoint(tracking_mod = TRUE)

          if (consecutivos_vacios >= 7) {
            message(sprintf("   >>> Salida anticipada: 7 IDs vacíos consecutivos en %s.", comp$label))
            break
          }
          next
        }
        consecutivos_vacios <- 0
        consecutivos_no_programados <- 0

        is_official <- id_chr %in% official_results_lookup$id_partido
        is_cancelled_match <- !is_official

        comp_nombre_excl <- najava_excl$competicion_najava %||% NA_character_
        comp_temporada_excl <- najava_excl$competicion_season %||% NA_character_
        jornada_excl <- if (length(najava_excl$jornada) > 0 && !is.na(najava_excl$jornada[1])) najava_excl$jornada[1] else NA_character_
        fecha_excl <- normalizar_texto_cmp(najava_excl$fecha_str)
        hora_excl <- normalizar_hora_cmp(najava_excl$hora_str)
        estadio_excl <- normalizar_texto_cmp(najava_excl$estadio)
        if (is.na(fecha_excl) && !is.null(najava_excl$fecha_hora_partido) && !is.na(najava_excl$fecha_hora_partido)) {
          fecha_excl <- format(najava_excl$fecha_hora_partido, "%d.%m.%Y")
        }

        goles_l <- NA_integer_
        goles_v <- NA_integer_
        if (is_official) {
          or_row <- official_results_lookup %>% filter(id_partido == id_chr)
          if (nrow(or_row) > 0) {
            goles_l <- as.integer(or_row$goles_local[1])
            goles_v <- as.integer(or_row$goles_visitante[1])
          }
        }

        partido_info_excl <- tibble(
          id_partido = id_chr,
          competicion_nombre = comp_nombre_excl,
          competicion_temporada = comp_temporada_excl,
          jornada = jornada_excl,
          fecha = fecha_excl,
          hora = hora_excl,
          local = najava_excl$equipo_local_cyr %||% NA_character_,
          visitante = najava_excl$equipo_visitante_cyr %||% NA_character_,
          goles_local = goles_l,
          goles_visitante = goles_v,
          penales_local = NA_integer_,
          penales_visitante = NA_integer_,
          es_resultado_oficial = is_official,
          es_cancelado = is_cancelled_match,
          es_programado = FALSE,
          estadio = estadio_excl,
          arbitro_principal_nombre = najava_excl$arbitro_principal_nombre %||% NA_character_,
          arbitro_asist_1_nombre = najava_excl$arbitro_asist_1_nombre %||% NA_character_,
          arbitro_asist_2_nombre = najava_excl$arbitro_asist_2_nombre %||% NA_character_,
          arbitro_asist_4_nombre = najava_excl$arbitro_asist_4_nombre %||% NA_character_,
          delegado_nombre = najava_excl$delegado_nombre %||% NA_character_,
          kontrolor = najava_excl$kontrolor %||% NA_character_,
          var_1_nombre = najava_excl$var_1_nombre %||% NA_character_,
          var_2_nombre = najava_excl$var_2_nombre %||% NA_character_,
          var_3_nombre = najava_excl$var_3_nombre %||% NA_character_
        )

        resultado_excl <- list(
          partido_info = partido_info_excl,
          goles = tibble(id_partido = character(), jugadora = character(), equipo_jugadora = character(),
                         equipo_acreditado = character(), minuto = integer(), dorsal = integer(), tipo = character()),
          tarjetas = tibble(id_partido = character(), jugadora = character(), id_jugadora = character(),
                            equipo = character(), dorsal = integer(), minuto = integer(), tipo = character(), motivo = character()),
          alineacion_local = tibble(id = character(), dorsal = integer(), nombre = character(),
                                    nombre_latin = character(), es_portera = logical(), es_capitana = logical(), tipo = character()),
          alineacion_visitante = tibble(id = character(), dorsal = integer(), nombre = character(),
                                        nombre_latin = character(), es_portera = logical(), es_capitana = logical(), tipo = character()),
          cambios_local = tibble(minuto = integer(), texto = character()),
          cambios_visitante = tibble(minuto = integer(), texto = character()),
          arbitro_principal_nombre = najava_excl$arbitro_principal_nombre %||% NA_character_,
          arbitro_asist_1_nombre = najava_excl$arbitro_asist_1_nombre %||% NA_character_,
          arbitro_asist_2_nombre = najava_excl$arbitro_asist_2_nombre %||% NA_character_,
          arbitro_asist_4_nombre = najava_excl$arbitro_asist_4_nombre %||% NA_character_,
          delegado_nombre = najava_excl$delegado_nombre %||% NA_character_,
          kontrolor = najava_excl$kontrolor %||% NA_character_,
          var_1_nombre = najava_excl$var_1_nombre %||% NA_character_,
          var_2_nombre = najava_excl$var_2_nombre %||% NA_character_,
          var_3_nombre = najava_excl$var_3_nombre %||% NA_character_,
          estadio = estadio_excl,
          oficiales_delegacion = najava_excl$oficiales_delegacion,
          staff_local = najava_excl$staff_local,
          staff_visitante = najava_excl$staff_visitante,
          entrenador_local = najava_excl$entrenador_local,
          entrenador_visitante = najava_excl$entrenador_visitante
        )

        cache[[id_chr]] <- resultado_excl
        cache_ids <- unique(c(cache_ids, id_chr))
        partidos_procesados <- partidos_procesados + 1
        ids_modificados_sesion <- unique(c(ids_modificados_sesion, id_chr))

        fecha_hora_excl <- najava_excl$fecha_hora_partido
        tracking <- actualizar_tracking(
          tracking, id_chr, "Archived",
          fecha_partido = if (!is.null(fecha_hora_excl) && !is.na(fecha_hora_excl)) fecha_hora_excl else as.POSIXct(NA, tz = "Europe/Skopje"),
          ahora = ahora, intentos = 0L, tiene_datos = FALSE,
          comp_nombre = comp_nombre_excl, comp_temporada = comp_temporada_excl,
          fecha_str = fecha_excl, hora_str = hora_excl,
          estadio = estadio_excl, jornada = jornada_excl
        )

        message(sprintf("   OK ID %s: Archived (excluido - %s)", id_chr, if (is_official) "resultado oficial" else "cancelado"))

        marcar_checkpoint(cache_mod = TRUE, tracking_mod = TRUE)
        next
      }

      message(sprintf("  [%s] ID %s -> acción: %s", comp$label, id_chr, accion))

      url_najava <- sprintf("https://ffm.mk/najava/%s/", id_chr)
      url_izvestaj <- sprintf("https://ffm.mk/izvestaj/%s/", id_chr)
      najava <- NULL
      comp_nombre_tracking <- NA_character_
      comp_temporada_tracking <- NA_character_

      fila_actual_idx <- which(tracking$id_partido == id_chr)
      intentos_prev <- if (length(fila_actual_idx) > 0) tracking$intentos_izvestaj[fila_actual_idx[1]] else 0L
      fecha_p_prev <- if (length(fila_actual_idx) > 0) tracking$fecha_partido[fila_actual_idx[1]] else as.POSIXct(NA, tz = "Europe/Skopje")

      # --- PASO 1: Consulta de najava (programación, estadio y delegiranje) ---
      if (accion %in% c("scrape_ambos", "scrape_programacion")) {
        Sys.sleep(runif(1, 0.35, 0.75))
        consultar_del_flag <- (accion == "scrape_ambos") || (consecutivos_no_programados < 6)
        najava <- tryCatch(
          parsear_najava(
            url_najava, id_chr, ss_token_sesion,
            consultar_delegiranje = consultar_del_flag,
            ahora = ahora
          ),
          error = function(e) {
            message(sprintf("   Najava %s fallo: %s", id_chr, e$message))
            NULL
          }
        )

        # Comprobar si la najava está vacía (404 o sin datos)
        najava_vacia <- is.null(najava) ||
          (is.na(najava$equipo_local_cyr) && is.na(najava$equipo_visitante_cyr))

        if (najava_vacia) {
          consecutivos_vacios <- consecutivos_vacios + 1
          message(sprintf("   ID %s: najava vacía (%d/7 consecutivos)", id_chr, consecutivos_vacios))

          nuevos_intentos_naj <- intentos_prev + 1L
          if (nuevos_intentos_naj >= 3) {
            tracking <- actualizar_tracking(
              tracking, id_chr, "Archived",
              fecha_partido = as.POSIXct(NA, tz = "Europe/Skopje"),
              ahora = ahora, intentos = nuevos_intentos_naj, tiene_datos = FALSE,
              comp_nombre = NA_character_, comp_temporada = NA_character_
            )
            message(sprintf("   ID %s: najava vacía x3 → Archived permanentemente.", id_chr))
          } else {
            tracking <- actualizar_tracking(
              tracking, id_chr, "Live_Post",
              fecha_partido = as.POSIXct(NA, tz = "Europe/Skopje"),
              ahora = ahora, intentos = nuevos_intentos_naj, tiene_datos = FALSE,
              comp_nombre = NA_character_, comp_temporada = NA_character_
            )
            message(sprintf("   ID %s: najava vacía (intento %d/3) → Live_Post para reintentar.", id_chr, nuevos_intentos_naj))
          }
          marcar_checkpoint(tracking_mod = TRUE)

          if (consecutivos_vacios >= 7) {
            message(sprintf("   >>> Salida anticipada: 7 IDs vacíos consecutivos en %s. Saltando competición.", comp$label))
            break
          }
          next
        }

        consecutivos_vacios <- 0

        comp_nombre_tracking <- najava$competicion_najava %||% NA_character_
        comp_temporada_tracking <- najava$competicion_season %||% NA_character_
        jornada_naj <- if (length(najava$jornada) > 0 && !is.na(najava$jornada[1])) najava$jornada[1] else NA_character_
        fecha_hora_partido <- najava$fecha_hora_partido
        fecha_str_naj <- normalizar_texto_cmp(najava$fecha_str)
        hora_str_naj <- normalizar_hora_cmp(najava$hora_str)
        estadio_naj <- normalizar_texto_cmp(najava$estadio)

        # --- Equipo retirado a mitad de temporada ---
        if (nrow(reglas_retirados) > 0 && !is.na(jornada_naj)) {
          match_regla <- buscar_regla_retirado(
            local_nm = najava$equipo_local_cyr,
            visit_nm = najava$equipo_visitante_cyr,
            comp_nombre = comp_nombre_tracking,
            comp_temp = comp_temporada_tracking,
            comp_completa = najava$competicion_completa,
            jornada_val = jornada_naj,
            reglas_df = reglas_retirados
          )

          if (!is.null(match_regla) && nrow(match_regla) > 0) {
            message(sprintf(
              "   -> Partido %s omitido: equipo retirado (%s en %s)",
              id_chr, match_regla$club[1], match_regla$competicion[1]
            ))

            partido_info_excl <- tibble(
              id_partido = id_chr,
              competicion_nombre = comp_nombre_tracking,
              competicion_temporada = comp_temporada_tracking,
              jornada = jornada_naj,
              fecha = fecha_str_naj,
              hora = hora_str_naj,
              local = najava$equipo_local_cyr %||% NA_character_,
              visitante = najava$equipo_visitante_cyr %||% NA_character_,
              goles_local = NA_integer_,
              goles_visitante = NA_integer_,
              penales_local = NA_integer_,
              penales_visitante = NA_integer_,
              es_resultado_oficial = FALSE,
              es_cancelado = TRUE,
              es_programado = FALSE,
              estadio = estadio_naj,
              arbitro_principal_nombre = najava$arbitro_principal_nombre %||% NA_character_,
              arbitro_asist_1_nombre = najava$arbitro_asist_1_nombre %||% NA_character_,
              arbitro_asist_2_nombre = najava$arbitro_asist_2_nombre %||% NA_character_,
              arbitro_asist_4_nombre = najava$arbitro_asist_4_nombre %||% NA_character_,
              delegado_nombre = najava$delegado_nombre %||% NA_character_,
              kontrolor = najava$kontrolor %||% NA_character_,
              var_1_nombre = najava$var_1_nombre %||% NA_character_,
              var_2_nombre = najava$var_2_nombre %||% NA_character_,
              var_3_nombre = najava$var_3_nombre %||% NA_character_
            )

            cache[[id_chr]] <- list(
              partido_info = partido_info_excl,
              goles = tibble(id_partido = character(), jugadora = character(), equipo_jugadora = character(), equipo_acreditado = character(), minuto = integer(), dorsal = integer(), tipo = character()),
              tarjetas = tibble(id_partido = character(), jugadora = character(), id_jugadora = character(), equipo = character(), dorsal = integer(), minuto = integer(), tipo = character(), motivo = character()),
              sustituciones = tibble(id_partido = character(), sale_dorsal = integer(), sale_jugadora = character(), entra_dorsal = integer(), entra_jugadora = character(), minuto = integer(), equipo = character()),
              alineacion_local = if (is.null(najava$jugadoras_local)) tibble() else najava$jugadoras_local,
              alineacion_visitante = if (is.null(najava$jugadoras_visitante)) tibble() else najava$jugadoras_visitante,
              staff_local = if (is.null(najava$staff_local)) tibble() else najava$staff_local,
              staff_visitante = if (is.null(najava$staff_visitante)) tibble() else najava$staff_visitante,
              estadio = estadio_naj,
              oficiales_delegacion = if (is.null(najava$oficiales_delegacion)) tibble() else najava$oficiales_delegacion
            )
            cache_ids <- unique(c(cache_ids, id_chr))
            partidos_procesados <- partidos_procesados + 1
            ids_modificados_sesion <- unique(c(ids_modificados_sesion, id_chr))
            consecutivos_no_programados <- 0

            tracking <- actualizar_tracking(
              tracking, id_chr, "Archived",
              fecha_partido = if (!is.null(fecha_hora_partido) && !is.na(fecha_hora_partido)) fecha_hora_partido else as.POSIXct(NA, tz = "Europe/Skopje"),
              ahora = ahora, intentos = 0L, tiene_datos = FALSE,
              comp_nombre = comp_nombre_tracking, comp_temporada = comp_temporada_tracking,
              fecha_str = fecha_str_naj, hora_str = hora_str_naj,
              estadio = estadio_naj, jornada = jornada_naj
            )

            marcar_checkpoint(cache_mod = TRUE, tracking_mod = TRUE)
            next
          }
        }

        es_programado_activo <- tiene_programacion_activa(najava, ahora)
        es_temporada_pasada <- !is.na(comp_temporada_tracking) && nzchar(comp_temporada_tracking) &&
          !es_temporada_vigente_o_futura(comp_temporada_tracking, ahora)
        fecha_ref_izvestaj <- if (!is.null(fecha_hora_partido) && !is.na(fecha_hora_partido)) fecha_hora_partido else fecha_p_prev
        ronda_ya_iniciada <- (length(fila_actual_idx) > 0) && jornada_tiene_archivados(tracking, fila_actual_idx[1])
        listo_para_izvestaj <- es_temporada_pasada ||
          (!is.null(fecha_ref_izvestaj) && !is.na(fecha_ref_izvestaj) && (ahora >= fecha_ref_izvestaj + minutes(120))) ||
          ((accion == "scrape_ambos") && is.na(fecha_ref_izvestaj) && ronda_ya_iniciada)

        if (listo_para_izvestaj && accion == "scrape_programacion") {
          accion <- "scrape_ambos"
        }

        # Si el partido aún no está listo para consultar izvestaj, gestionar precarga y programación anticipada
        if (!listo_para_izvestaj) {
          entrada_existente <- if (id_chr %in% names(cache)) cache[[id_chr]] else NULL
          era_nuevo_en_cache <- is.null(entrada_existente)
          estaba_programado_en_cache <- !era_nuevo_en_cache && leer_flag_partido(entrada_existente$partido_info, "es_programado")
          ya_definitivo_en_cache <- entrada_cache_es_definitiva(entrada_existente)
          en_temporada_actual <- es_temporada_vigente_o_futura(comp_temporada_tracking, ahora)

          # Caso 1: Partido con fecha/hora u oficiales activos (sin tope de 21 días)
          if (!ya_definitivo_en_cache && es_programado_activo) {
            nuevo_reg <- construir_registro_programado(id_chr, najava)
            firma_previa <- firma_programacion_partido(entrada_existente)
            firma_nueva <- firma_programacion_partido(nuevo_reg)

            if (!firmas_programacion_iguales(firma_previa, firma_nueva)) {
              cache[[id_chr]] <- nuevo_reg
              cache_ids <- unique(c(cache_ids, id_chr))
              partidos_procesados <- partidos_procesados + 1
              ids_modificados_sesion <- unique(c(ids_modificados_sesion, id_chr))
              cache_dirty <- TRUE
              message(sprintf(
                "   OK ID %s: programación %s (%s %s | %s)",
                id_chr,
                if (is.na(firma_previa)) "guardada" else "actualizada",
                ifelse(is.na(fecha_str_naj), "-", fecha_str_naj),
                ifelse(is.na(hora_str_naj), "-", hora_str_naj),
                ifelse(is.na(estadio_naj), "-", estadio_naj)
              ))
            } else {
              message(sprintf(
                "   = ID %s: programación sin cambios (%s %s)",
                id_chr,
                ifelse(is.na(fecha_str_naj), "-", fecha_str_naj),
                ifelse(is.na(hora_str_naj), "-", hora_str_naj)
              ))
            }

            tracking <- actualizar_tracking(
              tracking, id_chr, "Scheduled",
              fecha_partido = if (!is.null(fecha_hora_partido) && !is.na(fecha_hora_partido)) fecha_hora_partido else as.POSIXct(NA, tz = "Europe/Skopje"),
              ahora = ahora, intentos = 0L, tiene_datos = FALSE,
              comp_nombre = comp_nombre_tracking, comp_temporada = comp_temporada_tracking,
              fecha_str = fecha_str_naj, hora_str = hora_str_naj,
              estadio = estadio_naj, jornada = jornada_naj
            )

            fecha_d_ronda <- if (!is.na(fecha_str_naj)) suppressWarnings(as.Date(fecha_str_naj, format = "%d.%m.%Y")) else as.Date(NA)
            es_ronda_cercana_naj <- (!is.na(fecha_d_ronda) && fecha_d_ronda <= (hoy_skopje_comp + 21L)) || (is.na(fecha_d_ronda) && !is.na(hora_str_naj))
            if (es_ronda_cercana_naj) {
              clave_ronda <- construir_clave_jornada_comp(comp_nombre_tracking, comp_temporada_tracking, jornada_naj)
              if (!is.na(clave_ronda)) {
                rondas_programadas_comp <- union(rondas_programadas_comp, clave_ronda)
              }
            }

            marcar_checkpoint(tracking_mod = TRUE)
            consecutivos_no_programados <- 0
            next
          }

          # Caso 2: Najava sin fecha ni hora (estadio sí tiene por defecto en Comet)
          if (!ya_definitivo_en_cache && (en_temporada_actual || estaba_programado_en_cache)) {
            nuevo_reg <- construir_registro_programado(id_chr, najava)
            firma_previa <- firma_programacion_partido(entrada_existente)
            firma_nueva <- firma_programacion_partido(nuevo_reg)

            if (!firmas_programacion_iguales(firma_previa, firma_nueva)) {
              cache[[id_chr]] <- nuevo_reg
              cache_ids <- unique(c(cache_ids, id_chr))
              partidos_procesados <- partidos_procesados + 1
              ids_modificados_sesion <- unique(c(ids_modificados_sesion, id_chr))
              cache_dirty <- TRUE
            }
          }

          pendientes_ronda[[id_chr]] <- najava
          tracking <- actualizar_tracking(
            tracking, id_chr, "Unscheduled",
            fecha_partido = as.POSIXct(NA, tz = "Europe/Skopje"),
            ahora = ahora, intentos = 0L, tiene_datos = FALSE,
            comp_nombre = comp_nombre_tracking, comp_temporada = comp_temporada_tracking,
            fecha_str = NA_character_, hora_str = NA_character_,
            estadio = estadio_naj, jornada = jornada_naj
          )
          marcar_checkpoint(tracking_mod = TRUE)

          # En precarga inicial de temporada actual no cortamos en 12 para cargar todo el calendario
          if (era_nuevo_en_cache && en_temporada_actual) {
            message(sprintf(
              "   + ID %s: precargado en calendario sin fecha ni hora (J%s | %s)",
              id_chr,
              ifelse(is.na(jornada_naj), "?", jornada_naj),
              ifelse(is.na(estadio_naj), "-", estadio_naj)
            ))
            next
          }

          consecutivos_no_programados <- consecutivos_no_programados + 1
          message(sprintf(
            "   ~ ID %s: sin fecha ni hora todavía (%d/%d consecutivos)",
            id_chr, consecutivos_no_programados, MAX_CONSECUTIVOS_NO_PROGRAMADOS
          ))
          if (consecutivos_no_programados >= MAX_CONSECUTIVOS_NO_PROGRAMADOS) {
            message(sprintf(
              "   >>> Salida anticipada (sin programar): %d partidos consecutivos sin fecha en %s.",
              consecutivos_no_programados, comp$label
            ))
            break
          }
          next
        }
        # Si ya pasaron >= 120 min desde la hora prevista, continuar al paso 2 (izvestaj)
      }

      # --- PASO 2: Consulta de izvestaj (acta oficial) ---
      if (accion %in% c("scrape_ambos", "scrape_izvestaj")) {
        if (is.null(najava)) {
          comp_nombre_tracking <- if (length(fila_actual_idx) > 0) tracking$competicion_nombre[fila_actual_idx[1]] else NA_character_
          comp_temporada_tracking <- if (length(fila_actual_idx) > 0) tracking$competicion_temporada[fila_actual_idx[1]] else NA_character_
        }
        competicion_info <- list(
          competition_name = comp_nombre_tracking,
          season = comp_temporada_tracking
        )

        if (is.null(najava)) {
          najava <- tryCatch(
            parsear_najava(url_najava, id_chr, ss_token_sesion, ahora = ahora),
            error = function(e) {
              message(sprintf("   Najava fallback %s fallo: %s", id_chr, e$message))
              NULL
            }
          )
          if (!is.null(najava)) {
            comp_nombre_tracking <- najava$competicion_najava %||% comp_nombre_tracking
            comp_temporada_tracking <- najava$competicion_season %||% comp_temporada_tracking
            competicion_info$competition_name <- comp_nombre_tracking
            competicion_info$season <- comp_temporada_tracking
          }
        }

        fecha_ref_tracking <- if (!is.null(najava) && !is.null(najava$fecha_hora_partido) && !is.na(najava$fecha_hora_partido)) {
          najava$fecha_hora_partido
        } else {
          fecha_p_prev
        }

        Sys.sleep(runif(1, 0.35, 0.75))
        resultado <- tryCatch(
          parsear_informe_web(
            url_izvestaj, id_chr, competicion_info, ss_token_sesion,
            delegacion_precargada = if (!is.null(najava)) najava$oficiales_delegacion else NULL,
            delegiranje_ya_consultado = !is.null(najava) && isTRUE(najava$delegiranje_consultado)
          ),
          error = function(e) {
            message(sprintf("   Izvestaj %s fallo: %s", id_chr, e$message))
            NULL
          }
        )

        if (!is.null(resultado)) {
          if (!is.null(najava)) resultado <- enriquecer_con_najava(resultado, najava)

          tiene_datos <- (nrow(resultado$alineacion_local) > 0 || nrow(resultado$alineacion_visitante) > 0)

          if (tiene_datos) {
            resultado$partido_info$es_programado <- FALSE
            resultado$partido_info$es_cancelado <- FALSE
            cache[[id_chr]] <- resultado
            cache_ids <- unique(c(cache_ids, id_chr))
            partidos_procesados <- partidos_procesados + 1
            ids_modificados_sesion <- unique(c(ids_modificados_sesion, id_chr))
            consecutivos_sin_acta <- 0
            consecutivos_no_programados <- 0
            message(sprintf("   OK ID %s: Archived (datos completos)", id_chr))

            tracking <- actualizar_tracking(
              tracking, id_chr, "Archived",
              fecha_partido = fecha_ref_tracking, ahora = ahora,
              intentos = intentos_prev + 1L, tiene_datos = TRUE,
              comp_nombre = competicion_info$competition_name,
              comp_temporada = competicion_info$season,
              fecha_str = resultado$partido_info$fecha[1],
              hora_str = resultado$partido_info$hora[1],
              estadio = resultado$partido_info$estadio[1],
              jornada = resultado$partido_info$jornada[1]
            )
          } else {
            # Izvestaj existe pero sin alineaciones todavía
            es_temp_pasada_izv <- !is.na(competicion_info$season) && nzchar(competicion_info$season) &&
              !es_temporada_vigente_o_futura(competicion_info$season, ahora)
            if (es_temp_pasada_izv) {
              message(sprintf("   ~ ID %s: temporada histórica sin alineaciones → Archived", id_chr))
              tracking <- actualizar_tracking(
                tracking, id_chr, "Archived",
                fecha_partido = fecha_ref_tracking, ahora = ahora,
                intentos = intentos_prev + 1L, tiene_datos = FALSE,
                comp_nombre = competicion_info$competition_name,
                comp_temporada = competicion_info$season,
                fecha_str = if (!is.null(najava)) najava$fecha_str else NA_character_,
                hora_str = if (!is.null(najava)) najava$hora_str else NA_character_,
                estadio = if (!is.null(najava)) najava$estadio else NA_character_,
                jornada = if (!is.null(najava) && length(najava$jornada) > 0) najava$jornada[1] else NA_character_
              )
              marcar_checkpoint(tracking_mod = TRUE)
              next
            }
            # Conservar programación sin sobrescribir entradas definitivas
            entrada_existente <- if (id_chr %in% names(cache)) cache[[id_chr]] else NULL
            if (!is.null(najava) && !entrada_cache_es_definitiva(entrada_existente) &&
                (tiene_programacion_activa(najava, ahora) ||
                 (!is.null(entrada_existente) && leer_flag_partido(entrada_existente$partido_info, "es_programado")))) {
              nuevo_reg <- construir_registro_programado(id_chr, najava)
              firma_previa <- firma_programacion_partido(entrada_existente)
              firma_nueva <- firma_programacion_partido(nuevo_reg)
              if (!firmas_programacion_iguales(firma_previa, firma_nueva)) {
                cache[[id_chr]] <- nuevo_reg
                cache_ids <- unique(c(cache_ids, id_chr))
                partidos_procesados <- partidos_procesados + 1
                ids_modificados_sesion <- unique(c(ids_modificados_sesion, id_chr))
                cache_dirty <- TRUE
              }
            }

            message(sprintf(
              "   ~ ID %s: Live_Post (izvestaj sin alineaciones, intento %d)",
              id_chr, intentos_prev + 1L
            ))
            tracking <- actualizar_tracking(
              tracking, id_chr, "Live_Post",
              fecha_partido = fecha_ref_tracking, ahora = ahora,
              intentos = intentos_prev + 1L, tiene_datos = FALSE,
              comp_nombre = competicion_info$competition_name,
              comp_temporada = competicion_info$season,
              fecha_str = if (!is.null(najava)) najava$fecha_str else NA_character_,
              hora_str = if (!is.null(najava)) najava$hora_str else NA_character_,
              estadio = if (!is.null(najava)) najava$estadio else NA_character_,
              jornada = if (!is.null(najava) && length(najava$jornada) > 0) najava$jornada[1] else NA_character_
            )
            marcar_checkpoint(tracking_mod = TRUE)

            consecutivos_sin_acta <- consecutivos_sin_acta + 1
            if (consecutivos_sin_acta >= 8) {
              message(sprintf("   >>> Salida anticipada (resultados): 8 partidos seguidos sin acta en %s.", comp$label))
              break
            }
            next
          }
        } else {
          # Izvestaj no disponible (partido aplazado o acta pendiente)
          es_temp_pasada_null <- !is.na(comp_temporada_tracking) && nzchar(comp_temporada_tracking) &&
            !es_temporada_vigente_o_futura(comp_temporada_tracking, ahora)
          if (es_temp_pasada_null) {
            message(sprintf("   ~ ID %s: temporada histórica sin acta (%s) → Archived", id_chr, comp_temporada_tracking))
            tracking <- actualizar_tracking(
              tracking, id_chr, "Archived",
              fecha_partido = fecha_ref_tracking, ahora = ahora,
              intentos = intentos_prev + 1L, tiene_datos = FALSE,
              comp_nombre = if (!is.na(comp_nombre_tracking)) comp_nombre_tracking else NA_character_,
              comp_temporada = comp_temporada_tracking,
              fecha_str = if (!is.null(najava)) najava$fecha_str else NA_character_,
              hora_str = if (!is.null(najava)) najava$hora_str else NA_character_,
              estadio = if (!is.null(najava)) najava$estadio else NA_character_,
              jornada = if (!is.null(najava) && length(najava$jornada) > 0) najava$jornada[1] else NA_character_
            )
            marcar_checkpoint(tracking_mod = TRUE)
            next
          }
          # Actualizar programación sin sobrescribir entradas definitivas
          entrada_existente <- if (id_chr %in% names(cache)) cache[[id_chr]] else NULL
          if (!is.null(najava) && !entrada_cache_es_definitiva(entrada_existente) &&
              (tiene_programacion_activa(najava, ahora) ||
               (!is.null(entrada_existente) && leer_flag_partido(entrada_existente$partido_info, "es_programado")))) {
            nuevo_reg <- construir_registro_programado(id_chr, najava)
            firma_previa <- firma_programacion_partido(entrada_existente)
            firma_nueva <- firma_programacion_partido(nuevo_reg)
            if (!firmas_programacion_iguales(firma_previa, firma_nueva)) {
              cache[[id_chr]] <- nuevo_reg
              cache_ids <- unique(c(cache_ids, id_chr))
              partidos_procesados <- partidos_procesados + 1
              ids_modificados_sesion <- unique(c(ids_modificados_sesion, id_chr))
              cache_dirty <- TRUE
            }
          }

          # Si el partido no tenía fecha ni programación activa (se consultó izvestaj solo porque su jornada ya empezó)
          # y el izvestaj aún no existe, mantenerlo como Unscheduled (TTL 6h) en vez de Live_Post cada 15 min
          if (is.na(fecha_ref_tracking) && !is.null(najava) && !tiene_programacion_activa(najava, ahora)) {
            message(sprintf("   ~ ID %s: Unscheduled (jornada iniciada pero partido aún sin fecha ni acta)", id_chr))
            tracking <- actualizar_tracking(
              tracking, id_chr, "Unscheduled",
              fecha_partido = as.POSIXct(NA, tz = "Europe/Skopje"), ahora = ahora,
              intentos = 0L, tiene_datos = FALSE,
              comp_nombre = if (!is.na(comp_nombre_tracking)) comp_nombre_tracking else NA_character_,
              comp_temporada = if (!is.na(comp_temporada_tracking)) comp_temporada_tracking else NA_character_,
              fecha_str = NA_character_,
              hora_str = NA_character_,
              estadio = if (!is.null(najava)) najava$estadio else NA_character_,
              jornada = if (!is.null(najava) && length(najava$jornada) > 0) najava$jornada[1] else NA_character_
            )
            marcar_checkpoint(tracking_mod = TRUE)
            consecutivos_no_programados <- consecutivos_no_programados + 1
            if (consecutivos_no_programados >= MAX_CONSECUTIVOS_NO_PROGRAMADOS) {
              message(sprintf(
                "   >>> Salida anticipada (sin programar): %d partidos consecutivos sin fecha en %s.",
                consecutivos_no_programados, comp$label
              ))
              break
            }
            next
          }

          message(sprintf(
            "   ~ ID %s: Live_Post (izvestaj no disponible, intento %d)",
            id_chr, intentos_prev + 1L
          ))
          tracking <- actualizar_tracking(
            tracking, id_chr, "Live_Post",
            fecha_partido = fecha_ref_tracking, ahora = ahora,
            intentos = intentos_prev + 1L, tiene_datos = FALSE,
            comp_nombre = if (!is.na(comp_nombre_tracking)) comp_nombre_tracking else NA_character_,
            comp_temporada = if (!is.na(comp_temporada_tracking)) comp_temporada_tracking else NA_character_,
            fecha_str = if (!is.null(najava)) najava$fecha_str else NA_character_,
            hora_str = if (!is.null(najava)) najava$hora_str else NA_character_,
            estadio = if (!is.null(najava)) najava$estadio else NA_character_,
            jornada = if (!is.null(najava) && length(najava$jornada) > 0) najava$jornada[1] else NA_character_
          )
          marcar_checkpoint(tracking_mod = TRUE)

          consecutivos_sin_acta <- consecutivos_sin_acta + 1
          if (consecutivos_sin_acta >= 8) {
            message(sprintf("   >>> Salida anticipada (resultados): 8 partidos seguidos sin acta en %s.", comp$label))
            break
          }
          next
        }
      }
      # Checkpoint agrupado (cada 25 cambios) para evitar compresión en cada iteración
      marcar_checkpoint(cache_mod = TRUE, tracking_mod = TRUE)
    } # fin del bucle de IDs

    # Guardar progreso al cerrar cada competición
    guardar_checkpoint(forzar = TRUE)

    # Promover partidos hermanos de jornadas que ya tienen al menos un partido programado
    if (length(pendientes_ronda) > 0 && length(rondas_programadas_comp) > 0) {
      hubo_promocion <- FALSE
      for (id_p in names(pendientes_ronda)) {
        naj_p <- pendientes_ronda[[id_p]]
        jornada_p <- if (length(naj_p$jornada) > 0 && !is.na(naj_p$jornada[1])) naj_p$jornada[1] else NA_character_
        clave_p <- construir_clave_jornada_comp(naj_p$competicion_najava, naj_p$competicion_season, jornada_p)
        if (!is.na(clave_p) && clave_p %in% rondas_programadas_comp) {
          entrada_existente_p <- if (id_p %in% names(cache)) cache[[id_p]] else NULL
          if (!entrada_cache_es_definitiva(entrada_existente_p)) {
            nuevo_reg <- construir_registro_programado(id_p, naj_p)
            firma_previa <- firma_programacion_partido(entrada_existente_p)
            firma_nueva <- firma_programacion_partido(nuevo_reg)
            if (!firmas_programacion_iguales(firma_previa, firma_nueva)) {
              cache[[id_p]] <- nuevo_reg
              cache_ids <- unique(c(cache_ids, id_p))
              partidos_procesados <- partidos_procesados + 1
              ids_modificados_sesion <- unique(c(ids_modificados_sesion, id_p))
              hubo_promocion <- TRUE
            }
            tracking <- actualizar_tracking(
              tracking, id_p, "Scheduled",
              fecha_partido = as.POSIXct(NA, tz = "Europe/Skopje"),
              ahora = ahora, intentos = 0L, tiene_datos = FALSE,
              comp_nombre = naj_p$competicion_najava %||% NA_character_,
              comp_temporada = naj_p$competicion_season %||% NA_character_,
              fecha_str = NA_character_, hora_str = NA_character_,
              estadio = normalizar_texto_cmp(naj_p$estadio),
              jornada = jornada_p
            )
            message(sprintf("   + ID %s: promovido como partido hermano de jornada programada (%s)", id_p, jornada_p))
          }
        }
      }
      if (hubo_promocion) {
        saveRDS(cache, ruta_cache)
      }
      guardar_tracking(tracking, "tracking.rds")
    }
  } # fin del bucle de competiciones

  # ---- GUARDAR TODO ----
  guardar_tracking(tracking, "tracking.rds")

  saveRDS(cache, ruta_cache)
  message(sprintf("\nCaché guardada en %s (total %d partidos)", ruta_cache, length(cache)))

  todos_modificados <- unique(c(ids_retroactivos_all, ids_modificados_sesion))
  info_cambios <- list(
    hubo_cambios = (partidos_procesados > 0 || length(todos_modificados) > 0),
    partidos_procesados = unique(c(names(cache), todos_modificados)),
    partidos_modificados_ids = todos_modificados
  )
  saveRDS(info_cambios, "cache_info.rds")

  # ---- RESUMEN FINAL ----
  message("\n=== Resumen ===")
  message(sprintf("Partidos procesados (nuevos o actualizados): %d", partidos_procesados))
  message(sprintf("Partidos omitidos (archivados, vigentes o excluidos): %d", partidos_skipped))
  message(sprintf(
    "Total en tracking: %d (Scheduled: %d, Unscheduled: %d, Live_Post: %d, Archived: %d)",
    nrow(tracking),
    sum(tracking$estado == "Scheduled"),
    sum(tracking$estado == "Unscheduled"),
    sum(tracking$estado == "Live_Post"),
    sum(tracking$estado == "Archived")
  ))
}

if (sys.nframe() == 0L) {
  main()
}
