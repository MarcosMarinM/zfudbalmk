#### 8. HELPER FUNCTIONS AND TEMPLATE DEFINITIONS ####

# Authoritative map for Macedonian Cyrillic to Latin transliteration with diacritics.
# This should be used for all display-level transliterations.
MAP_CYR_TO_LAT_DIACRITICS <- c(
  "\u0430" = "a", "\u0431" = "b", "\u0432" = "v", "\u0433" = "g", "\u0434" = "d", "\u0453" = "gj", "\u0435" = "e",
  "\u0436" = "\u017e", "\u0437" = "z", "\u0455" = "dz", "\u0438" = "i", "\u0458" = "j", "\u043a" = "k", "\u043b" = "l",
  "\u0459" = "lj", "\u043c" = "m", "\u043d" = "n", "\u045a" = "nj", "\u043e" = "o", "\u043f" = "p", "\u0440" = "r",
  "\u0441" = "s", "\u0442" = "t", "\u045c" = "kj", "\u0443" = "u", "\u0444" = "f", "\u0445" = "h", "\u0446" = "c",
  "\u0447" = "\u010d", "\u045f" = "d\u017e", "\u0448" = "\u0161"
)

### 8.1. Text Formatting and Sanitization Functions

#' @title Normalize a name for search matching.
#' @description Applies a 4-step normalization pipeline: lowercase, Cyrillic-to-Latin
#' transliteration, diacritics removal, and digraph/double collapsing. The same
#' pipeline is replicated in JavaScript (normalizeForSearch) so that user input and
#' stored search terms converge to the same normalized form regardless of script.
#' @param nombre A string (Cyrillic, Latin, or mixed).
#' @return A single normalized lowercase ASCII string.
generar_terminos_busqueda <- function(nombre) {
  if (is.na(nombre) || nchar(trimws(nombre)) == 0) {
    return("")
  }

  # Step 1: Lowercase
  texto <- tolower(nombre)


  # Step 2: Cyrillic -> Latin (1:1 map)
  map_cyr_to_lat <- c(
    "\u0430" = "a", "\u0431" = "b", "\u0432" = "v", "\u0433" = "g", "\u0434" = "d",
    "\u0453" = "gj", "\u0435" = "e", "\u0436" = "z", "\u0437" = "z", "\u0455" = "dz",
    "\u0438" = "i", "\u0458" = "j", "\u043a" = "k", "\u043b" = "l", "\u0459" = "lj",
    "\u043c" = "m", "\u043d" = "n", "\u045a" = "nj", "\u043e" = "o", "\u043f" = "p",
    "\u0440" = "r", "\u0441" = "s", "\u0442" = "t", "\u045c" = "kj", "\u0443" = "u",
    "\u0444" = "f", "\u0445" = "h", "\u0446" = "c", "\u0447" = "c", "\u0448" = "s",
    "\u045f" = "dz"
  )
  texto <- str_replace_all(texto, map_cyr_to_lat)

  # Step 3: Remove diacritics
  map_diacritics <- c(
    "\u010d" = "c", "\u0161" = "s", "\u017e" = "z", "\u0111" = "d", "\u0107" = "c",
    "\u01f5" = "g", "\u1e31" = "k", "\u0144" = "n", "\u013a" = "l", "\u00f1" = "n",
    "\u00eb" = "e", "\u00e7" = "c", "\u00df" = "s",
    "\u00fc" = "u", "\u00f6" = "o", "\u00e4" = "a",
    "\u00e1" = "a", "\u00e9" = "e", "\u00ed" = "i", "\u00f3" = "o", "\u00fa" = "u",
    "\u00e0" = "a", "\u00e8" = "e", "\u00ec" = "i", "\u00f2" = "o", "\u00f9" = "u",
    "\u00e2" = "a", "\u00ea" = "e", "\u00ee" = "i", "\u00f4" = "o", "\u00fb" = "u"
  )
  texto <- str_replace_all(texto, map_diacritics)

  # Step 4: Collapse digraphs and doubles (longest first)
  # Trigraphs
  texto <- str_replace_all(texto, fixed("dzh"), "z")
  texto <- str_replace_all(texto, fixed("sch"), "s")
  texto <- str_replace_all(texto, fixed("tch"), "c")
  texto <- str_replace_all(texto, fixed("dgh"), "g")
  # Digraphs (Macedonian, Albanian, international)
  digraphs <- c(
    "xh" = "z", "sh" = "s", "ch" = "c", "zh" = "z", "gj" = "g", "kj" = "k",
    "nj" = "n", "lj" = "l", "dj" = "d", "dz" = "z", "dh" = "d", "th" = "t",
    "ah" = "a", "ph" = "f"
  )
  for (dg in names(digraphs)) {
    texto <- str_replace_all(texto, fixed(dg), digraphs[[dg]])
  }
  # Double consonants
  doubles <- c("ll", "ss", "rr", "tt", "ff", "nn", "mm", "pp", "bb", "dd", "gg", "cc", "zz")
  for (dbl in doubles) {
    texto <- str_replace_all(texto, fixed(dbl), substr(dbl, 1, 1))
  }

  return(texto)
}


#' @title Create a safe identifier for use in URLs and filenames.
#' @description Transliterates, converts to lowercase, replaces spaces, and removes invalid characters.
#' @param nombre The original string.
#' @return A sanitized string.
mapa_nombres_latinos <- character()

generar_id_seguro <- function(nombre) {
  # 8.1.10. "Flat" transliteration map for simple and readable URL IDs.
  map_id_plain <- c(
    "\u0430" = "a", "\u0431" = "b", "\u0432" = "v", "\u0433" = "g", "\u0434" = "d", "\u0453" = "gj", "\u0435" = "e",
    "\u0436" = "z", "\u0437" = "z", "\u0455" = "dz", "\u0438" = "i", "\u0458" = "j", "\u043a" = "k", "\u043b" = "l",
    "\u0459" = "lj", "\u043c" = "m", "\u043d" = "n", "\u045a" = "nj", "\u043e" = "o", "\u043f" = "p", "\u0440" = "r",
    "\u0441" = "s", "\u0442" = "t", "\u045c" = "kj", "\u0443" = "u", "\u0444" = "f", "\u0445" = "h", "\u0446" = "c",
    "\u0447" = "c", "\u045f" = "dz", "\u0448" = "s"
  )
  nombre_latin <- nombre
  if (exists("mapa_nombres_latinos") && !is.null(mapa_nombres_latinos) && length(mapa_nombres_latinos) > 0) {
    nombre_clave <- tolower(str_squish(nombre))
    matched <- mapa_nombres_latinos[nombre_clave]
    if (!is.null(names(matched))) {
      names(matched) <- NULL
    }
    nombre_latin <- ifelse(
      !is.na(matched) & nzchar(trimws(matched)),
      tolower(matched),
      str_replace_all(tolower(nombre), map_id_plain)
    )
  } else {
    nombre_latin <- str_replace_all(tolower(nombre), map_id_plain)
  }

  map_latin_diacritics <- c(
    "\u00e0" = "a", "\u00e1" = "a", "\u00e2" = "a", "\u00e3" = "a", "\u00e4" = "a", "\u00e5" = "a", "\u0101" = "a", "\u0103" = "a", "\u0105" = "a",
    "\u00e7" = "c", "\u0107" = "c", "\u010d" = "c", "\u010f" = "d", "\u0111" = "d",
    "\u00e8" = "e", "\u00e9" = "e", "\u00ea" = "e", "\u00eb" = "e", "\u0113" = "e", "\u0117" = "e", "\u0119" = "e",
    "\u0123" = "g", "\u011f" = "g", "\u01f5" = "g",
    "\u0127" = "h",
    "\u00ec" = "i", "\u00ed" = "i", "\u00ee" = "i", "\u00ef" = "i", "\u012b" = "i", "\u012f" = "i",
    "\u0137" = "k",
    "\u013a" = "l", "\u013c" = "l", "\u013e" = "l", "\u0142" = "l",
    "\u00f1" = "n", "\u0144" = "n", "\u0148" = "n", "\u0146" = "n",
    "\u00f2" = "o", "\u00f3" = "o", "\u00f4" = "o", "\u00f5" = "o", "\u00f6" = "o", "\u00f8" = "o", "\u014d" = "o", "\u0151" = "o", "\u0153" = "oe",
    "\u0155" = "r", "\u0159" = "r",
    "\u015b" = "s", "\u0161" = "s", "\u015f" = "s", "\u0219" = "s",
    "\u0165" = "t", "\u0163" = "t", "\u021b" = "t",
    "\u00f9" = "u", "\u00fa" = "u", "\u00fb" = "u", "\u00fc" = "u", "\u016b" = "u", "\u016f" = "u", "\u0171" = "u",
    "\u0177" = "w",
    "\u00fd" = "y", "\u00ff" = "y",
    "\u017e" = "z", "\u017a" = "z", "\u017bc" = "z"
  )
  nombre_latin <- str_replace_all(nombre_latin, map_latin_diacritics)
  id_sanitizada <- str_replace_all(nombre_latin, "[\\s/]+", "_")
  id_sanitizada <- str_replace_all(id_sanitizada, "[^a-z0-9_\\-]+", "")
  id_sanitizada <- str_replace_all(id_sanitizada, "_{2,}", "_")
  id_sanitizada <- str_replace_all(id_sanitizada, "^_+|_+$", "")
  return(id_sanitizada)
}

#' @title Theme colours for the match share card, by competition.
#' @param competicion_nombre Competition name in Macedonian.
#' @return A list with outer, inner, accent and text colours.
tema_tarjeta_partido <- function(competicion_nombre) {
  nombre <- tolower(as.character(competicion_nombre %||% ""))
  if (grepl("куп", nombre)) {
    list(outer = "#B9A500", inner = "#E0CC25", accent = "#C70000", text = "#000000")
  } else if (grepl("втора", nombre)) {
    list(outer = "#BF3F34", inner = "#BC554D", accent = "#fbe84d", text = "#ffffff")
  } else if (grepl("кадетска|младинска", nombre)) {
    list(outer = "#B8554C", inner = "#CC7B74", accent = "#fbe84d", text = "#ffffff")
  } else {
    list(outer = "#c2281b", inner = "#be372c", accent = "#fbe84d", text = "#ffffff")
  }
}

#' @title Color palette for exported top-scorers snapshot cards (from PSD templates).
#' @param competicion_nombre Competition name in Macedonian.
#' @return A named list with `outer`, `inner`, `tile`, `accent`, and `text` hex colors.
tema_tarjeta_goleadoras <- function(competicion_nombre) {
  nombre <- tolower(as.character(competicion_nombre %||% ""))
  if (grepl("\u0432\u0442\u043e\u0440\u0430", nombre)) {
    list(outer = "#8231c1", inner = "#8c3ebd", tile = "#c27af1", accent = "#fbe84d", text = "#ffffff")
  } else if (grepl("\u043a\u0430\u0434\u0435\u0442\u0441\u043a\u0430|\u043c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430|\u043f\u0438\u043e\u043d\u0435\u0440|\u043f\u0435\u0442\u043b\u0438", nombre)) {
    list(outer = "#9155bf", inner = "#9c64c7", tile = "#9f7cb6", accent = "#fbe84d", text = "#ffffff")
  } else {
    list(outer = "#791bc2", inner = "#852cbe", tile = "#b14af3", accent = "#fbe84d", text = "#ffffff")
  }
}

#' @title Color palette for exported goalkeepers snapshot cards (from PSD templates).
#' @param competicion_nombre Competition name in Macedonian.
#' @return A named list with `outer`, `inner`, `tile`, `accent`, and `text` hex colors.
tema_tarjeta_porteras <- function(competicion_nombre) {
  nombre <- tolower(as.character(competicion_nombre %||% ""))
  if (grepl("\u0432\u0442\u043e\u0440\u0430", nombre)) {
    list(outer = "#ea772a", inner = "#e17d47", tile = "#df9268", accent = "#fbe84d", text = "#ffffff")
  } else if (grepl("\u043a\u0430\u0434\u0435\u0442\u0441\u043a\u0430|\u043c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430|\u043f\u0438\u043e\u043d\u0435\u0440|\u043f\u0435\u0442\u043b\u0438", nombre)) {
    list(outer = "#cb7d48", inner = "#cd8c60", tile = "#ca9b7d", accent = "#fbe84d", text = "#ffffff")
  } else {
    list(outer = "#d95700", inner = "#e06c2d", tile = "#e17d47", accent = "#fbe84d", text = "#ffffff")
  }
}

#' @title Color palette for exported standings snapshot cards (from PSD templates).
#' @param competicion_nombre Competition name in Macedonian.
#' @return A named list with `outer`, `inner`, `row`, `green`, `yellow`, `red`, `accent`, and `text` hex colors.
tema_tarjeta_clasificacion <- function(competicion_nombre) {
  nombre <- tolower(as.character(competicion_nombre %||% ""))
  if (grepl("\u0432\u0442\u043e\u0440\u0430", nombre)) {
    list(outer = "#3138c1", inner = "#444abc", row = "#7d83fb", green = "#58b742", yellow = "#d2bc00", red = "#fe647e", accent = "#fbe84d", text = "#ffffff")
  } else if (grepl("\u043a\u0430\u0434\u0435\u0442\u0441\u043a\u0430|\u043c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430|\u043f\u0438\u043e\u043d\u0435\u0440|\u043f\u0435\u0442\u043b\u0438", nombre)) {
    list(outer = "#4b50be", inner = "#6569bb", row = "#7b7eb9", green = "#569856", yellow = "#d2bc00", red = "#d96c7e", accent = "#fbe84d", text = "#ffffff")
  } else {
    list(outer = "#1b23c2", inner = "#2c33be", row = "#646bfe", green = "#58b742", yellow = "#ffcb10", red = "#fe647e", accent = "#fbe84d", text = "#ffffff")
  }
}

#' @title Color palette for exported next-round snapshot cards (from proxima.psd).
#' @param competicion_nombre Competition name in Macedonian.
#' @return A named list with `outer`, `inner`, `card`, `accent`, and `text` hex colors.
tema_tarjeta_proxima <- function(competicion_nombre) {
  nombre <- tolower(as.character(competicion_nombre %||% ""))
  if (grepl("\u0432\u0442\u043e\u0440\u0430", nombre)) {
    list(outer = "#6cc681", inner = "#529d48", card = "#e3fed2", accent = "#fbe84d", text = "#000000")
  } else if (grepl("\u043a\u0430\u0434\u0435\u0442\u0441\u043a\u0430|\u043c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430|\u043f\u0438\u043e\u043d\u0435\u0440|\u043f\u0435\u0442\u043b\u0438", nombre)) {
    list(outer = "#8cb895", inner = "#689265", card = "#ebf5e6", accent = "#fbe84d", text = "#000000")
  } else {
    list(outer = "#1bc242", inner = "#339a25", card = "#c2ff9d", accent = "#fbe84d", text = "#000000")
  }
}

#' @title Get the ISO 3166-1 alpha-2 code for a national team.
#' @param team_name_mk Team name in Macedonian.
#' @return The ISO code (e.g., "mk", "gb") or NA if it's not a known national team.
get_national_team_iso <- function(team_name_mk) {
  # Defensive guard: team_name_mk must be scalar non-NA character
  if (is.null(team_name_mk) || length(team_name_mk) != 1 || is.na(team_name_mk)) {
    return(NA_character_)
  }

  # 8.1.11. Special case for "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430".
  if (team_name_mk == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430") {
    return("mk")
  }

  # 8.1.12. Search in the nationality mapping.
  if (!is.null(mapeo_completo_df) && nrow(mapeo_completo_df) > 0) {
    match_row <- mapeo_completo_df %>%
      filter(nombre_macedonio == team_name_mk) %>%
      head(1) # 8.1.13. Take the first match.

    if (nrow(match_row) > 0 && !is.na(match_row$codigo_iso)) {
      return(tolower(match_row$codigo_iso)) # 8.1.14. Return in lowercase for the flag URL.
    }
  }
  return(NA_character_) # 8.1.15. Not a national team or ISO code not found.
}


#' @title Standard normalization for string matching in lookups.
#' @description Replaces NBSP with normal spaces, collapses internal whitespace, and lowercases the string.
#' @param x The string to normalize.
#' @return A normalized string.
normalize_for_join <- function(x) {
  if (is.null(x) || length(x) == 0) return(character(0))
  x_chr <- as.character(x)
  # Replace NBSP with a standard space
  x_clean <- stringr::str_replace_all(x_chr, "\u00A0", " ")
  # Collapse internal whitespace and lowercase
  tolower(stringr::str_squish(x_clean))
}

### 8.2. Data Manipulation Functions

#' @title Apply a conversion map (dictionary) to dataframe columns or vectors flexibly.
#' @description This version is case-insensitive, supports many-to-one mappings,
#' and handles both dataframes and character vectors as input.
#' @param data_input The dataframe or vector to modify.
#' @param columnas Vector of column names (only used if input is a dataframe).
#' @param mapa_df A dataframe with two columns: `original_lower` and `corregido`.
#' @return The modified dataframe or vector.
aplicar_conversiones <- function(data_input, columnas = NULL, mapa_df) {
  # --- GUARD CLAUSES ---
  # 1. Si no hay mapa de conversi\u00f3n, devolver los datos originales sin cambios.
  if (is.null(mapa_df) || nrow(mapa_df) == 0) {
    return(data_input)
  }
  # 2. Si la entrada de datos est\u00e1 vac\u00eda (NULL, 0 filas, 0 longitud), devolverla.
  if (is.null(data_input) || (is.data.frame(data_input) && nrow(data_input) == 0) || (!is.data.frame(data_input) && length(data_input) == 0)) {
    return(data_input)
  }
  # 3. Blindaje many-to-one: el mapa debe tener UNA fila por clave. Si tuviera
  #    varias (por ejemplo dos canonicos distintos para el mismo original), el
  #    left_join duplicaria filas en los dataframes (jugadoras repetidas en
  #    plantillas/goles/tarjetas) y alargaria los vectores de texto (un
  #    `estadio` o `kontrolor` de 1 elemento pasaria a 2). Conservamos la
  #    primera aparicion, que es la que ya ganaba en el resto del pipeline.
  if ("original_lower" %in% names(mapa_df)) {
    mapa_df <- mapa_df %>% distinct(original_lower, .keep_all = TRUE)
  }

  # (normalize_for_join is now a global utility function in this file)

  # --- LOGIC BRANCHING ---
  if (is.data.frame(data_input)) {
    # --- CASO 1: La entrada es un DATAFRAME ---
    df <- data_input
    for (col_name in intersect(columnas, names(df))) {
      # Crear una columna temporal con el nombre normalizado para el cruce.
      df <- df %>%
        mutate(.join_col_lower = normalize_for_join(.data[[col_name]])) %>%
        left_join(mapa_df, by = c(".join_col_lower" = "original_lower")) %>%
        mutate(!!col_name := coalesce(corregido, .data[[col_name]])) %>%
        select(-.join_col_lower, -corregido)
    }
    return(df)
  } else if (is.character(data_input)) {
    # --- CASO 2: La entrada es un VECTOR de texto ---
    vector_input <- data_input
    # Crear un dataframe temporal para hacer el cruce
    temp_df <- tibble(
      original_value = vector_input,
      .join_col_lower = normalize_for_join(original_value)
    )
    # Unir, reemplazar y devolver el vector resultante
    result_df <- temp_df %>%
      left_join(mapa_df, by = c(".join_col_lower" = "original_lower")) %>%
      mutate(final_value = coalesce(corregido, original_value))

    return(result_df$final_value)
  } else {
    # --- CASO 3: Otro tipo de entrada (lista, etc.) ---
    # Devolver sin cambios para evitar errores.
    return(data_input)
  }
}

# ============================================================================
# CLUB CONTINUITY: Apply season-aware club name replacements & canonical identity
# ============================================================================
#' @title Parse season start year numerically for reliable chronological comparison.
#' @description Handles "19/20", "2019/20", "2019/2020", "2019-2020", etc.
#' @param season_vec Character vector of season strings.
#' @return Integer vector of 4-digit start years (NA if unparseable).
season_to_numeric_year <- function(season_vec) {
  s <- trimws(as.character(season_vec))
  out <- rep(NA_integer_, length(s))
  m4 <- stringr::str_match(s, "^(\\d{4})[/-]")
  m2 <- stringr::str_match(s, "^(\\d{2})[/-]")
  has4 <- !is.na(m4[, 2])
  has2 <- !has4 & !is.na(m2[, 2])
  out[has4] <- suppressWarnings(as.integer(m4[has4, 2]))
  out[has2] <- 2000L + suppressWarnings(as.integer(m2[has2, 2]))
  out
}

#' @title Resolve a club's canonical (current) Macedonian name via club_continuity_df.
#' @description Maps historical club names (old_name) to their current identity (new_name),
#' following multi-step rename chains if present.
#' @param nombre_vec Character vector of club names.
#' @param continuity_df Optional continuity dataframe (defaults to global club_continuity_df).
#' @return Character vector of canonical Macedonian club names.
resolver_club_canonico <- function(nombre_vec, continuity_df = NULL) {
  res <- as.character(nombre_vec)
  if (length(res) == 0L) return(res)
  cdf <- if (!is.null(continuity_df)) {
    continuity_df
  } else if (exists("club_continuity_df", inherits = TRUE) && !is.null(club_continuity_df)) {
    club_continuity_df
  } else {
    NULL
  }
  if (is.null(cdf) || !is.data.frame(cdf) || nrow(cdf) == 0L) return(res)
  # Follow chains up to nrow(cdf) hops (safe against cycles via hop limit)
  for (hop in seq_len(nrow(cdf))) {
    changed <- FALSE
    for (i in seq_len(nrow(cdf))) {
      old_n <- cdf$old_name[i]
      new_n <- cdf$new_name[i]
      hit <- !is.na(res) & res == old_n
      if (any(hit)) {
        res[hit] <- new_n
        changed <- TRUE
      }
    }
    if (!changed) break
  }
  res
}

#' @title Get all known Macedonian names (current + historical) for a canonical club.
#' @param canon_name_mk Canonical (current) club name in Macedonian.
#' @param continuity_df Optional continuity dataframe.
#' @return Character vector containing canon_name_mk and all its historical aliases.
obtener_aliases_club <- function(canon_name_mk, continuity_df = NULL) {
  canon <- resolver_club_canonico(canon_name_mk, continuity_df)[1]
  if (is.na(canon) || !nzchar(trimws(canon))) return(character(0))
  cdf <- if (!is.null(continuity_df)) {
    continuity_df
  } else if (exists("club_continuity_df", inherits = TRUE) && !is.null(club_continuity_df)) {
    club_continuity_df
  } else {
    NULL
  }
  if (is.null(cdf) || !is.data.frame(cdf) || nrow(cdf) == 0L) return(canon)
  aliases <- canon
  repeat {
    prev_len <- length(aliases)
    older <- cdf$old_name[cdf$new_name %in% aliases]
    aliases <- unique(c(aliases, older[!is.na(older) & nzchar(older)]))
    if (length(aliases) == prev_len) break
  }
  aliases
}

#' @title Get historical rename metadata for a canonical club (for header subtitle).
#' @param canon_name_mk Canonical (current) club name in Macedonian.
#' @param continuity_df Optional continuity dataframe.
#' @return Tibble with columns `old_name`, `season_from`, `until_season` ordered newest-first.
obtener_historial_nombres_club <- function(canon_name_mk, continuity_df = NULL) {
  empty_tb <- tibble(old_name = character(), season_from = character(), until_season = character())
  canon <- resolver_club_canonico(canon_name_mk, continuity_df)[1]
  if (is.na(canon) || !nzchar(trimws(canon))) return(empty_tb)
  cdf <- if (!is.null(continuity_df)) {
    continuity_df
  } else if (exists("club_continuity_df", inherits = TRUE) && !is.null(club_continuity_df)) {
    club_continuity_df
  } else {
    NULL
  }
  if (is.null(cdf) || !is.data.frame(cdf) || nrow(cdf) == 0L) return(empty_tb)
  aliases <- obtener_aliases_club(canon, cdf)
  rows <- cdf %>%
    filter(new_name %in% aliases, old_name != canon) %>%
    mutate(
      .y = season_to_numeric_year(season_from),
      until_season = ifelse(
        !is.na(.y),
        sprintf("%02d/%02d", (.y - 1L) %% 100L, .y %% 100L),
        NA_character_
      )
    ) %>%
    arrange(desc(.y)) %>%
    distinct(old_name, .keep_all = TRUE) %>%
    select(old_name, season_from, until_season)
  rows
}

#' @title Generate canonical club profile slug (resolving historical aliases to current club).
#' @param nombre_equipo_mk Character vector of club names in Macedonian.
#' @return Character vector of canonical URL slugs.
generar_slug_club <- function(nombre_equipo_mk) {
  generar_id_seguro(resolver_club_canonico(nombre_equipo_mk))
}

#' @title Apply club continuity rules to replace renamed club names.
#' @description For matches in seasons BEFORE the transition, replace the new
#' club name with the old name. Uses numeric season-year comparison so 2-digit
#' and 4-digit season formats compare accurately.
#' @param data_input A dataframe or character vector.
#' @param columnas Column names to apply continuity to (for dataframes).
#' @param continuity_df Dataframe with old_name, new_name, season_from columns.
#' @param temporada_col Name of the season column in the dataframe (default: competicion_temporada).
#' @return The modified dataframe or vector.
aplicar_club_continuity <- function(data_input, columnas = NULL, continuity_df, temporada_col = "competicion_temporada") {
  # Guard clauses
  if (is.null(continuity_df) || nrow(continuity_df) == 0) {
    return(data_input)
  }
  if (is.null(data_input) || (is.data.frame(data_input) && nrow(data_input) == 0) ||
      (!is.data.frame(data_input) && length(data_input) == 0)) {
    return(data_input)
  }

  # Sort rules newest-first so multi-step chains (A -> B -> C) cascade properly
  rule_years <- season_to_numeric_year(continuity_df$season_from)
  ord_rules <- order(ifelse(is.na(rule_years), -Inf, rule_years), decreasing = TRUE)
  cdf_ord <- continuity_df[ord_rules, , drop = FALSE]
  rule_years <- rule_years[ord_rules]

  if (is.data.frame(data_input)) {
    df <- data_input
    has_season <- temporada_col %in% names(df)
    df_years <- if (has_season) season_to_numeric_year(df[[temporada_col]]) else NULL

    for (i in seq_len(nrow(cdf_ord))) {
      old_name <- cdf_ord$old_name[i]
      new_name <- cdf_ord$new_name[i]
      from_year <- rule_years[i]
      from_season <- cdf_ord$season_from[i]

      for (col_name in intersect(columnas, names(df))) {
        if (has_season) {
          before_cut <- if (!is.na(from_year)) {
            !is.na(df_years) & (df_years < from_year)
          } else {
            !is.na(df[[temporada_col]]) & (as.character(df[[temporada_col]]) < from_season)
          }
          df[[col_name]] <- ifelse(
            !is.na(df[[col_name]]) & df[[col_name]] == new_name & before_cut,
            old_name,
            df[[col_name]]
          )
        } else {
          df[[col_name]] <- ifelse(!is.na(df[[col_name]]) & df[[col_name]] == new_name, old_name, df[[col_name]])
        }
      }
    }
    return(df)
  } else if (is.character(data_input)) {
    result <- data_input
    for (i in seq_len(nrow(cdf_ord))) {
      result <- ifelse(!is.na(result) & result == cdf_ord$new_name[i], cdf_ord$old_name[i], result)
    }
    return(result)
  }
  return(data_input)
}

#' @title Reorder names from "Lastname Firstname" to "Firstname Lastname" idempotently.
#' @description This function uses heuristics to detect if a two-word name is in
#' the "Lastname Firstname" format by checking for common Macedonian feminine
#' surname endings. It only swaps the words if this pattern is detected, otherwise
#' it returns the name unchanged, ensuring idempotency.
#' @param nombres A vector of strings with names.
#' @return A vector with the correctly and permanently ordered names.
reordenar_nombre_idempotente <- function(nombres) {
  sapply(nombres, function(nombre) {
    if (is.na(nombre) || !stringr::str_detect(nombre, "\\s+")) {
      # Return immediately if NA, empty, or a single word.
      return(nombre)
    }
    palabras <- stringr::str_split(nombre, "\\s+")[[1]]

    # The simple inversion logic
    primer_nombre <- palabras[length(palabras)]
    apellido <- paste(palabras[-length(palabras)], collapse = " ")
    return(paste(primer_nombre, apellido))
  }, USE.NAMES = FALSE)
}


### 8.2.bis. Calculate Current Season

#' @title Get the current season string based on system date.
#' @description Determines the current football season (e.g., "24/25"). The season
#' is considered to start in August.
#' @return A character string representing the current season.
obtener_temporada_actual <- function() {
  fecha_actual <- Sys.Date()
  ano_actual <- as.numeric(format(fecha_actual, "%Y"))
  mes_actual <- as.numeric(format(fecha_actual, "%m"))

  ano_inicio_temporada <- if (mes_actual >= 8) {
    ano_actual
  } else {
    ano_actual - 1
  }

  ano_inicio_corto <- substr(as.character(ano_inicio_temporada), 3, 4)
  ano_fin_corto <- substr(as.character(ano_inicio_temporada + 1), 3, 4)

  return(paste0(ano_inicio_corto, "/", ano_fin_corto))
}


### 8.3. HTML Component Generation Functions

#' @title Create the language selector.
#' @description Generates segmented buttons to switch between supported languages.
#' @return An htmltools `div` object with the language buttons.
crear_selector_idioma <- function() {
  tags$div(
    class = "language-selector",
    role = "group",
    `aria-label` = "Language",
    tagList(
      lapply(seq_along(IDIOMAS_SOPORTADOS), function(i) {
        lang_code <- IDIOMAS_SOPORTADOS[i]
        lang_name <- textos[[lang_code]][["lang_name"]] %||% lang_code

        tags$button(
          type = "button",
          class = "lang-btn",
          `data-lang` = lang_code,
          onclick = sprintf("switchLanguage('%s');", lang_code),
          lang_name
        )
      })
    )
  )
}

#' @title Create the top utility bar (language selector + theme toggle).
#' @return An htmltools `div` object.
crear_barra_utilidades <- function() {
  tags$div(
    class = "top-utility-bar",
    crear_selector_idioma(),
    tags$button(
      type = "button",
      id = "theme-toggle-btn",
      class = "theme-toggle-btn",
      onclick = "toggleTheme();",
      `aria-pressed` = "false",
      HTML('<svg class="theme-icon icon-moon" xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M21 12.79A9 9 0 1 1 11.21 3 7 7 0 0 0 21 12.79z"></path></svg>'),
      HTML('<svg class="theme-icon icon-sun" xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><circle cx="12" cy="12" r="5"></circle><line x1="12" y1="1" x2="12" y2="3"></line><line x1="12" y1="21" x2="12" y2="23"></line><line x1="4.22" y1="4.22" x2="5.64" y2="5.64"></line><line x1="18.36" y1="18.36" x2="19.78" y2="19.78"></line><line x1="1" y1="12" x2="3" y2="12"></line><line x1="21" y1="12" x2="23" y2="12"></line><line x1="4.22" y1="19.78" x2="5.64" y2="18.36"></line><line x1="18.36" y1="5.64" x2="19.78" y2="4.22"></line></svg>'),
      tags$span(class = "theme-label theme-label-dark", t_html("theme_toggle_dark")),
      tags$span(class = "theme-label theme-label-light", t_html("theme_toggle_light"))
    )
  )
}

#' @title Create the global site footer with last-updated timestamp.
#' @param path_to_assets Relative path to the root docs/ directory.
#' @return An htmltools `footer` object.
crear_footer_html <- function(path_to_assets = ".") {
  iso_ts <- if (exists("BUILD_TIMESTAMP_ISO", inherits = TRUE) && !is.null(BUILD_TIMESTAMP_ISO)) BUILD_TIMESTAMP_ISO else format(Sys.time(), tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ")
  display_ts <- if (exists("BUILD_TIMESTAMP_MK", inherits = TRUE) && !is.null(BUILD_TIMESTAMP_MK)) BUILD_TIMESTAMP_MK else format(Sys.time(), tz = "Europe/Skopje", format = "%Y-%m-%d · %H:%M %Z")

  tags$footer(
    class = "site-footer",
    tags$div(
      class = "site-footer-meta",
      tags$div(
        class = "site-footer-updated",
        HTML('<svg class="site-footer-clock" xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><circle cx="12" cy="12" r="10"></circle><polyline points="12 6 12 12 16 14"></polyline></svg>'),
        tags$span(class = "site-footer-updated-label", t_html("footer_last_updated")),
        " ",
        tags$time(id = "site-last-updated", datetime = iso_ts, display_ts)
      ),
      tags$div(
        class = "site-footer-source",
        t_html("footer_data_source")
      )
    ),
    tags$div(
      class = "site-footer-links",
      tags$a(href = file.path(path_to_assets, paste0(nombres_archivos_traducidos$about, ".html")), t_html("menu_about")),
      tags$a(href = "https://www.instagram.com/zfudbalmk/", target = "_blank", rel = "noopener noreferrer", "@zfudbalmk"),
      tags$a(href = "https://github.com/MarcosMarinM/zfudbalmk", target = "_blank", rel = "noopener noreferrer", "GitHub")
    )
  )
}


#' @title Create the standard navigation buttons (Back, Home).
#' @description THIS FUNCTION IS INTENTIONALLY DISABLED. It now returns NULL to
#' prevent the Back/Home buttons from being rendered on any page.
#' @param path_to_lang_root Relative path to the current language root (e.g., '..').
#' @return NULL
crear_botones_navegacion <- function(path_to_lang_root = ".") {
  # Returns NULL to effectively remove the buttons from the entire site.
  return(NULL)
}

#' @title Build localized browser tab titles map (<Page> · @zfudbalmk).
#' @param mk Title in Macedonian.
#' @param sq Title in Albanian.
#' @param es Title in Spanish.
#' @param en Title in English.
#' @return Named list of localized `<title>` strings.
build_page_titles_map <- function(mk, sq = mk, es = mk, en = mk) {
  site_tag <- t("site_title")
  if (is.null(site_tag) || !nzchar(site_tag)) site_tag <- "@zfudbalmk"
  fmt <- function(x) {
    s <- str_squish(as.character(x %||% ""))
    if (!nzchar(s) || identical(s, site_tag)) site_tag else paste0(s, " \u00b7 ", site_tag)
  }
  list(mk = fmt(mk), sq = fmt(sq), es = fmt(es), en = fmt(en))
}

#' @title Create a compact editorial breadcrumb bar.
#' @param items List of breadcrumb entries: each is `list(label = tag, href = url_or_NULL)`.
#' @param right_el Optional right-aligned element (e.g. season switcher `<select>`).
#' @return An htmltools `nav` element.
crear_migas_pan <- function(items, right_el = NULL) {
  if (is.null(items) || length(items) == 0L) return(NULL)
  trail_nodes <- list()
  n_it <- length(items)
  for (idx in seq_len(n_it)) {
    it <- items[[idx]]
    if (idx > 1L) {
      trail_nodes[[length(trail_nodes) + 1L]] <- tags$span(class = "breadcrumb-sep", `aria-hidden` = "true", "/")
    }
    if (!is.null(it$href) && nzchar(as.character(it$href)) && idx < n_it) {
      trail_nodes[[length(trail_nodes) + 1L]] <- tags$a(class = "breadcrumb-link", href = it$href, it$label)
    } else {
      cls <- if (idx < n_it) "breadcrumb-parent" else "breadcrumb-current"
      trail_nodes[[length(trail_nodes) + 1L]] <- tags$span(class = cls, it$label)
    }
  }
  tags$nav(
    class = "breadcrumb-bar",
    `aria-label` = "Breadcrumb",
    tags$div(class = "breadcrumb-trail", trail_nodes),
    if (!is.null(right_el)) tags$div(class = "breadcrumb-right", right_el) else NULL
  )
}

#' @title Create the base structure of an HTML page (template).
#' @param contenido_principal The main content of the page (an htmltools object).
#' @param titulo_pagina The title that will appear in the browser tab (already translated).
#' @param path_to_assets Relative path to the root 'docs/' directory.
#' @param script_password The script tag for password protection.
#' @param current_page_id A string identifying the current page for the navbar (e.g., "home", "players").
#' @param title_by_lang Optional named list (`mk`, `sq`, `es`, `en`) for dynamic client-side `<title>`.
#' @return A complete htmltools `html` object.
crear_pagina_html <- function(contenido_principal, titulo_pagina, path_to_assets = ".", script_password = NULL, current_page_id = "", title_by_lang = NULL) {
  # Build multi-language search data-attributes as JSON
  search_results_json <- toJSON(setNames(
    lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["search_results_for"]] %||% "Search results for"),
    IDIOMAS_SOPORTADOS
  ), auto_unbox = TRUE)
  no_search_results_json <- toJSON(setNames(
    lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["no_search_results"]] %||% "No results"),
    IDIOMAS_SOPORTADOS
  ), auto_unbox = TRUE)
  search_prompt_json <- toJSON(setNames(
    lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["search_prompt"]] %||% "Enter at least 2 characters"),
    IDIOMAS_SOPORTADOS
  ), auto_unbox = TRUE)
  search_close_json <- toJSON(setNames(
    lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["search_close_btn"]] %||% "Close search"),
    IDIOMAS_SOPORTADOS
  ), auto_unbox = TRUE)
  page_title_json <- if (!is.null(title_by_lang)) toJSON(title_by_lang, auto_unbox = TRUE) else NULL
  resolved_title <- if (!is.null(title_by_lang) && !is.null(title_by_lang$mk)) title_by_lang$mk else titulo_pagina

  anti_fouc_script <- "(function(){try{var d=document.documentElement;var t=localStorage.getItem('zfudbalmk-theme');if(t!=='dark'&&t!=='light'){t=window.matchMedia&&window.matchMedia('(prefers-color-scheme: dark)').matches?'dark':'light';}d.setAttribute('data-theme',t);var p=new URLSearchParams(location.search).get('lang');var l=p||localStorage.getItem('zfudbalmk-lang')||'mk';if(['mk','sq','es','en'].indexOf(l)!==-1){d.lang=l;}}catch(e){}})();"

  tags$html(
    lang = IDIOMAS_SOPORTADOS[1],
    tags$head(
      tags$meta(charset = "UTF-8"),
      tags$meta(name = "viewport", content = "width=device-width, initial-scale=1.0"),
      tags$title(resolved_title),
      tags$link(rel = "icon", type = "image/png", href = file.path(path_to_assets, "favicon.png")),
      tags$script(HTML(anti_fouc_script)),
      tags$link(rel = "stylesheet", href = file.path(path_to_assets, nombres_carpetas_relativos$assets, "style.css")),
      script_password
    ),
    tags$body(
      `data-page-title` = page_title_json,
      `data-search-results-title` = search_results_json,
      `data-no-search-results-msg` = no_search_results_json,
      `data-search-prompt-msg` = search_prompt_json,
      `data-search-close-label` = search_close_json,
      tags$div(
        class = "container",
        crear_barra_utilidades(),

        # --- Header with title and nav ---
        tags$div(
          class = "header-main",
          tags$h1(tags$a(href = file.path(path_to_assets, "index.html"), class = "site-brand-link", t("site_title"))),
          crear_barra_navegacion(path_to_root = path_to_assets, current_page_id = current_page_id)
        ),
        tags$div(
          class = "search-container",
          tags$form(
            action = "#", onsubmit = "showSearchResults(); return false;",
            tags$input(type = "text", id = "search-input", class = "search-input", autocomplete = "off", placeholder = t("search_placeholder")),
            tags$button(type = "submit", class = "search-button", t_html("search_button"))
          ),
          tags$div(id = "search-suggestions", role = "listbox")
        ),
        tags$div(id = "search-results-panel", style = "display: none;"),
        tags$div(
          id = "main-content",
          contenido_principal
        ),
        crear_footer_html(path_to_assets = path_to_assets)
      ),
      tags$script(defer = NA, src = file.path(path_to_assets, nombres_carpetas_relativos$assets, "script.js"))
    )
  )
}


#' @title Create the main navigation bar.
#' @description Generates the full <nav> element with dropdowns and hamburger icon.
#' @param path_to_lang_root Relative path to the current language root (e.g., '.').
#' @param current_page_id An identifier for the current page to set the 'active' class.
#' @return An htmltools `nav` object.
crear_barra_navegacion <- function(path_to_root = ".", current_page_id = "home") {
  crear_item_menu <- function(id, texto_tag, href) {
    tags$li(tags$a(class = if (id == current_page_id) "active" else "", href = href, texto_tag))
  }

  normalizar_texto_nav <- function(x) {
    x <- as.character(x)
    x[is.na(x)] <- ""
    stringr::str_to_lower(stringr::str_squish(x))
  }

  inferir_categoria_nav <- function(categoria_raw, nombre_comp) {
    normalizar_categoria_competicion(categoria_raw, nombre_comp)
  }

  es_categoria_mladinska <- function(categoria_raw, nombre_comp, nombre_completo_mk = "") {
    categoria <- inferir_categoria_nav(categoria_raw, nombre_comp)
    juventud_categoria <- c(
      "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438", "\u041a\u0430\u0434\u0435\u0442\u0438", "\u041f\u0438\u043e\u043d\u0435\u0440\u0438",
      "\u041c\u043b\u0430\u0434\u0438 \u041f\u0438\u043e\u043d\u0435\u0440\u0438", "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430",
      "\u041f\u0435\u0442\u043b\u0438\u045a\u0430", "\u0414\u0435\u0442\u0441\u043a\u0430 \u043b\u0438\u0433\u0430"
    )
    base <- categoria %in% juventud_categoria

    texto_combo <- normalizar_texto_nav(paste(categoria_raw, nombre_comp, nombre_completo_mk))
    extra <- str_detect(texto_combo, regex(
      "\u0444\u0444\u043c|ffm|\u043f\u043e\u043c\u0430\u043b\u0438[[:space:]/-]*\u043f\u0435\u0442\u043b\u0438\u045a\u0430|\u043f\u043e\u043c\u0430\u043b\u0438[[:space:]/-]*\u043f\u0435\u0442\u043b\u0438\u043d\u0458\u0430|\u043f\u0435\u0442\u043b\u0438\u045a\u0430|petlinja|petlinj\u00eb|\u0434\u0435\u0442\u0441\u043a\u0430|detska|kids|child|children|\u043c\u043b\u0430\u0434\u0438\u043d|mladin|junior|youth|juven|\u043f\u0438\u043e\u043d\u0435\u0440|pioner|\u043a\u0430\u0434\u0435\u0442|kadet|cadet",
      ignore_case = TRUE
    ))

    base | extra
  }

  temporada_actual <- obtener_temporada_actual()
  temporada_anterior <- if (grepl("^\\d{2}/\\d{2}$", temporada_actual)) {
    sprintf(
      "%02d/%02d",
      as.integer(substr(temporada_actual, 1, 2)) - 1L,
      as.integer(substr(temporada_actual, 4, 5)) - 1L
    )
  } else {
    NA_character_
  }
  temporadas_nav <- unique(na.omit(c(temporada_actual, temporada_anterior)))

  # Preparar competiciones actuales para navegaci\u00f3n:
  # - tomar la edici\u00f3n m\u00e1s reciente disponible por competici\u00f3n dentro de la
  #   temporada actual o la inmediatamente anterior (evita que desaparezcan Copa,
  #   Segunda o juveniles al iniciarse solo Prva liga en la nueva temporada)
  # - excluir siempre \u0411\u0430\u0440\u0430\u0436
  # - excluir variantes de \u041a\u0443\u043f + \u0415\u043b\u0438\u043c\u0438\u043d\u0430\u0446\u0438\u0458\u0430
  # - excluir amistosos
  competiciones_activas <- competiciones_unicas_df %>%
    filter(
      competicion_temporada %in% temporadas_nav,
      !str_detect(competicion_nombre, regex("\u043f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438", ignore_case = TRUE)),
      !str_detect(competicion_nombre, regex("\\b\u0431\u0430\u0440\u0430\u0436\\b", ignore_case = TRUE)),
      !(str_detect(competicion_nombre, regex("(\u043a\u0443\u043f|kup)", ignore_case = TRUE)) &
          str_detect(competicion_nombre, regex("(\u0435\u043b\u0438\u043c\u0438\u043d\u0430\u0446\u0438\u0458\u0430|eliminacija)", ignore_case = TRUE)))
    ) %>%
    mutate(
      .is_current_season = competicion_temporada == temporada_actual,
      .nav_season_num = suppressWarnings(as.integer(substr(as.character(competicion_temporada), 1, 2)))
    ) %>%
    arrange(desc(.is_current_season), desc(.nav_season_num)) %>%
    group_by(competicion_nombre) %>%
    slice(1) %>%
    ungroup() %>%
    select(-.is_current_season, -.nav_season_num) %>%
    mutate(
      categoria = str_squish(coalesce(as.character(categoria), "")),
      categoria_norm = normalizar_texto_nav(categoria),
      categoria_nav = inferir_categoria_nav(categoria, competicion_nombre),
      is_youth_nav = es_categoria_mladinska(categoria, competicion_nombre, nombre_completo_mk)
    )

  # Helpers para obtener los enlaces de las competiciones (multi-lang)
  crear_link_comp <- function(df) {
    if (nrow(df) == 0) {
      return(NULL)
    }
    map(1:nrow(df), function(i) {
      c_item <- df[i, ]
      tags$a(
        href = file.path(path_to_root, nombres_carpetas_relativos$competiciones, paste0(c_item$competicion_id, ".html")),
        comp_name_spans(c_item)
      )
    })
  }

  youth_comp_nav_spans <- function(c_item, max_age_val) {
    tagList(
      lapply(IDIOMAS_SOPORTADOS, function(lang) {
        col <- paste0("nombre_completo_", lang)
        nombre <- if (col %in% names(c_item)) c_item[[col]][1] else NA
        if (is.null(nombre) || (length(nombre) == 1 && is.na(nombre))) {
          nombre <- if ("competicion_nombre" %in% names(c_item)) c_item[["competicion_nombre"]][1] else "???"
        }
        if (!is.na(max_age_val) && is.finite(max_age_val)) {
          prefix_lang <- textos[[lang]][["nav.sub_prefix"]] %||% "U"
          nombre <- paste0(nombre, " (", prefix_lang, max_age_val, ")")
        }
        tags$span(class = paste0("lang-", lang), nombre)
      })
    )
  }

  # 0. Cubos Estrictos (Buckets)
  # A competition is senior when: it is explicitly categorized as senior, OR its
  # category is missing/unknown (e.g. a new season not yet present in comps_ffm.xlsx)
  # and its name does not identify it as a youth/cadet/petlinja competition. This
  # keeps newly-added seniors leagues (e.g. 26/27) visible in the menu even before
  # their category is mapped, while youth categories are still excluded by name.
  comps_senior <- competiciones_activas %>%
    filter(
      (str_detect(categoria_norm, "\u0441\u0435\u043d\u0438\u043e\u0440|senior") |
         (categoria_norm == "" & !is_youth_nav)),
      !is_youth_nav
    )

  # Buckets are now more robust to Latin/Cyrillic and casing
  df_prva <- comps_senior %>% filter(str_detect(competicion_nombre, "^(?i)(\u041f\u0440\u0432\u0430|Prva)"))
  df_vtora <- comps_senior %>% filter(str_detect(competicion_nombre, "^(?i)(\u0412\u0442\u043e\u0440\u0430|Vtora)"))
  df_kup_nacional <- comps_senior %>% filter(str_detect(competicion_nombre, "^(?i)(\u041a\u0443\u043f|Kup) (\u043d\u0430|na) \u0420\u041c"))
  df_treta <- comps_senior %>% filter(str_detect(competicion_nombre, "^(?i)(\u0422\u0440\u0435\u0442\u0430|Treta)"))

  # Copas regionales empiezan por "\u041a\u0443\u043f" pero no son la nacional
  df_copas_regionales <- comps_senior %>% filter(str_detect(competicion_nombre, "^(?i)(\u041a\u0443\u043f|Kup)") & !str_detect(competicion_nombre, "^(?i)(\u041a\u0443\u043f|Kup) (\u043d\u0430|na) \u0420\u041c"))

  # Ligas municipales: todo lo \u0421\u0435\u043d\u0438\u043e\u0440 (Senior) que no sea Primera, Segunda, Tercera ni Copa (nacional o regional)
  opstinski_comps_df <- comps_senior %>%
    anti_join(bind_rows(df_prva, df_vtora, df_kup_nacional, df_treta, df_copas_regionales), by = "competicion_id") %>%
    mutate(
      # Use mk name as the base sorting name (always stable)
      raw_nombre = .data[[paste0("nombre_completo_mk")]],
      # Grouping label: remove season and extra qualifiers
      base_name_group = str_replace(raw_nombre, "\\s*\\(.*\\)", "") %>%
        str_replace("\\s*\\d{2}/\\d{2}$", "") %>%
        str_replace("(?i)\u0441\u0443\u043f\u0435\u0440\\s*", "") %>%
        trimws()
    ) %>%
    filter(!is.na(raw_nombre), nchar(base_name_group) > 0) %>%
    filter(!inferir_categoria_nav(categoria, competicion_nombre) %in% c(
      "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438", "\u041a\u0430\u0434\u0435\u0442\u0438", "\u041f\u0438\u043e\u043d\u0435\u0440\u0438",
      "\u041c\u043b\u0430\u0434\u0438 \u041f\u0438\u043e\u043d\u0435\u0440\u0438", "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430",
      "\u041f\u0435\u0442\u043b\u0438\u045a\u0430", "\u0414\u0435\u0442\u0441\u043a\u0430 \u043b\u0438\u0433\u0430"
    ))

  comp_dropdown_items <- list()

  # 1. \u041f\u0440\u0432\u0430 \u043b\u0438\u0433\u0430
  comp_dropdown_items <- append(comp_dropdown_items, crear_link_comp(df_prva))

  # 2. \u041a\u0443\u043f \u043d\u0430 \u0420\u041c
  comp_dropdown_items <- append(comp_dropdown_items, crear_link_comp(df_kup_nacional))

  # 3. \u0412\u0442\u043e\u0440\u0430 \u043b\u0438\u0433\u0430
  comp_dropdown_items <- append(comp_dropdown_items, crear_link_comp(df_vtora))

  # 4. \u041c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0438 \u043a\u0430\u0442\u0435\u0433\u043e\u0440\u0438\u0438 (directas en el men\u00fa, de mayor a menor edad oficial FFM)
  mladinski_comps_df <- competiciones_activas %>%
    filter(
      is_youth_nav |
        (
          !str_detect(categoria_norm, "\u0441\u0435\u043d\u0438\u043e\u0440|senior") &
            categoria != "" &
            !str_detect(categoria_norm, "^\u0434\u0440\u0443\u0433\u0438$|^other$")
        )
    ) %>%
    mutate(
      categoria = if_else(is_youth_nav, categoria_nav, categoria),
      max_age = case_when(
        categoria == "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438" ~ 16,
        categoria == "\u041a\u0430\u0434\u0435\u0442\u0438" ~ 14,
        categoria == "\u041f\u0438\u043e\u043d\u0435\u0440\u0438" ~ 17,
        categoria == "\u041c\u043b\u0430\u0434\u0438 \u041f\u0438\u043e\u043d\u0435\u0440\u0438" ~ 16,
        categoria == "\u041f\u0435\u0442\u043b\u0438\u045a\u0430" ~ 15,
        categoria == "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430" ~ 14,
        categoria == "\u0414\u0435\u0442\u0441\u043a\u0430 \u043b\u0438\u0433\u0430" ~ 13,
        TRUE ~ max_age
      )
    )

  if (nrow(mladinski_comps_df) > 0) {
    cat_summary <- mladinski_comps_df %>%
      group_by(categoria) %>%
      summarise(max_age_cat = max(max_age, na.rm = TRUE), .groups = "drop") %>%
      filter(is.finite(max_age_cat)) %>%
      arrange(desc(max_age_cat))

    for (i in seq_len(nrow(cat_summary))) {
      current_cat <- cat_summary$categoria[i]
      current_max_age <- cat_summary$max_age_cat[i]

      cat_comps <- mladinski_comps_df %>%
        filter(categoria == current_cat) %>%
        mutate(
          prio = case_when(
            str_detect(competicion_nombre, "(?i)\u0441\u0443\u043f\u0435\u0440") ~ 1,
            str_detect(competicion_nombre, "(?i)(\u043a\u0443\u043f|kup)") ~ 2,
            str_detect(competicion_nombre, "(?i)\u043f\u0440\u0432\u0430") ~ 3,
            str_detect(competicion_nombre, "(?i)\u0432\u0442\u043e\u0440\u0430") ~ 4,
            str_detect(competicion_nombre, "(?i)\u0442\u0440\u0435\u0442\u0430") ~ 5,
            TRUE ~ 6
          )
        ) %>%
        arrange(prio, competicion_nombre)

      if (nrow(cat_comps) == 1) {
        c_item <- cat_comps[1, ]
        comp_dropdown_items[[length(comp_dropdown_items) + 1]] <- tags$a(
          href = file.path(path_to_root, nombres_carpetas_relativos$competiciones, paste0(c_item$competicion_id, ".html")),
          youth_comp_nav_spans(c_item, current_max_age)
        )
      } else {
        full_group_label <- category_label_spans(current_cat, current_max_age)
        comp_links <- map(seq_len(nrow(cat_comps)), function(j) {
          c_item <- cat_comps[j, ]
          tags$a(
            href = file.path(path_to_root, nombres_carpetas_relativos$competiciones, paste0(c_item$competicion_id, ".html")),
            comp_name_spans(c_item)
          )
        })
        comp_dropdown_items[[length(comp_dropdown_items) + 1]] <- tags$div(
          class = "dropdown-submenu",
          tags$a(href = "javascript:void(0)", class = "sub-dropbtn", tagList(full_group_label, " \u25B8")),
          tags$div(class = "dropdown-submenu-content", comp_links)
        )
      }
    }
  }

  # 5. \u0422\u0440\u0435\u0442\u0430 \u043b\u0438\u0433\u0430 (Submen\u00fa)
  items_treta <- crear_link_comp(df_treta)
  if (length(items_treta) > 0) {
    comp_dropdown_items[[length(comp_dropdown_items) + 1]] <- tags$div(
      class = "dropdown-submenu",
      tags$a(href = "javascript:void(0)", class = "sub-dropbtn", tagList(t_html("nav.treta_liga"), " \u25B8")),
      tags$div(class = "dropdown-submenu-content", items_treta)
    )
  }

  # 6. \u041e\u043f\u0448\u0442\u0438\u043d\u0441\u043a\u0438 \u043b\u0438\u0433\u0438 (Dynamic sorting and grouping)
  items_opstinski <- list()

  if (nrow(opstinski_comps_df) > 0) {
    # Get groups, sorted alphabetically by base name (e.g. OFL Bitola, OFL Skopje)
    cat_summary_opstinski <- opstinski_comps_df %>%
      group_by(base_name_group) %>%
      summarise(n = n(), .groups = "drop") %>%
      arrange(base_name_group)

    for (i in seq_len(nrow(cat_summary_opstinski))) {
      current_group <- cat_summary_opstinski$base_name_group[i]
      group_size <- cat_summary_opstinski$n[i]

      group_data <- opstinski_comps_df %>%
        filter(base_name_group == current_group) %>%
        # Calculate priority within group
        mutate(
          prio = case_when(
            str_detect(competicion_nombre, "(?i)\u0441\u0443\u043f\u0435\u0440") ~ 1,
            str_detect(competicion_nombre, "(?i)(\u043a\u0443\u043f|kup)") ~ 2,
            str_detect(competicion_nombre, "(?i)\u043f\u0440\u0432\u0430") ~ 3,
            str_detect(competicion_nombre, "(?i)\u0432\u0442\u043e\u0440\u0430") ~ 4,
            str_detect(competicion_nombre, "(?i)\u0442\u0440\u0435\u0442\u0430") ~ 5,
            TRUE ~ 6
          )
        ) %>%
        arrange(prio, raw_nombre)

      if (group_size > 1) {
        # Multiple levels (e.g., Bitola -> A1, A2, B)

        # Determine translation key for the group header
        group_key <- case_when(
          str_detect(current_group, "\u0421\u043a\u043e\u043f\u0458\u0435|Skopje") ~ "nav.ofl_skopje",
          str_detect(current_group, "\u0411\u0438\u0442\u043e\u043b\u0430|Bitola|Manastir|\u04101|\u04102") ~ "nav.ofl_bitola",
          str_detect(current_group, "\u041f\u0440\u0438\u043b\u0435\u043f|Prilep") ~ "nav.ofl_prilep",
          str_detect(current_group, "\u041a\u0443\u043c\u0430\u043d\u043e\u0432\u043e|Kumanovo") ~ "nav.ofl_kumanovo",
          str_detect(current_group, "\u0412\u0435\u043b\u0435\u0441|Veles") ~ "nav.ofl_veles",
          str_detect(current_group, "\u0422\u0435\u0442\u043e\u0432\u043e|Tetovo") ~ "nav.ofl_tetovo",
          str_detect(current_group, "\u0413\u043e\u0441\u0442\u0438\u0432\u0430\u0440|Gostivar") ~ "nav.ofl_gostivar",
          str_detect(current_group, "\u0421\u0442\u0440\u0443\u0433\u0430|Struga") ~ "nav.ofl_struga",
          TRUE ~ NA_character_
        )

        header_spans <- if (!is.na(group_key)) {
          t_html(group_key)
        } else {
          tagList(lapply(IDIOMAS_SOPORTADOS, function(l) tags$span(class = paste0("lang-", l), current_group)))
        }

        sub_links <- map(seq_len(nrow(group_data)), function(j) {
          c_item <- group_data[j, ]
          tags$a(
            href = file.path(path_to_root, nombres_carpetas_relativos$competiciones, paste0(c_item$competicion_id, ".html")),
            comp_name_spans(c_item)
          )
        })

        items_opstinski[[length(items_opstinski) + 1]] <- tags$div(
          class = "dropdown-submenu",
          tags$a(href = "javascript:void(0)", class = "sub-dropbtn", tagList(header_spans, " \u25B8")),
          tags$div(class = "dropdown-submenu-content", sub_links)
        )
      } else {
        # Single league link
        c_item <- group_data[1, ]
        items_opstinski[[length(items_opstinski) + 1]] <- tags$a(
          href = file.path(path_to_root, nombres_carpetas_relativos$competiciones, paste0(c_item$competicion_id, ".html")),
          comp_name_spans(c_item)
        )
      }
    }
  }

  if (length(items_opstinski) > 0) {
    comp_dropdown_items[[length(comp_dropdown_items) + 1]] <- tags$div(
      class = "dropdown-submenu",
      tags$a(href = "javascript:void(0)", class = "sub-dropbtn", tagList(t_html("nav.opstinski"), " \u25B8")),
      tags$div(class = "dropdown-submenu-content", items_opstinski)
    )
  }

  # 7. \u0410\u0440\u0445\u0438\u0432\u0430
  comp_dropdown_items <- append(comp_dropdown_items, list(tags$hr(), tags$a(href = file.path(path_to_root, paste0(nombres_archivos_traducidos$archive, ".html")), t_html("menu_archive"))))

  tags$nav(
    class = "navbar",
    tags$a(
      href = "javascript:void(0);", class = "hamburger-icon", id = "hamburger-icon",
      tags$span(class = "bar"), tags$span(class = "bar"), tags$span(class = "bar")
    ),
    tags$ul(
      class = "nav-links",
      tags$li(class = "close-btn-li", tags$a(href = "javascript:void(0);", id = "close-nav-btn", "\u00d7")),
      crear_item_menu("home", t_html("menu_home"), file.path(path_to_root, "index.html")),
      tags$li(
        class = "dropdown",
        tags$a(
          href = "javascript:void(0)", class = if (current_page_id == "competitions") "dropbtn active" else "dropbtn",
          t_html("menu_competitions"), HTML(" &#9662;")
        ),
        tags$div(class = "dropdown-content", comp_dropdown_items)
      ),
      # National team page disabled for this deployment.
      crear_item_menu("players", t_html("menu_players"), file.path(path_to_root, paste0(nombres_archivos_traducidos$players, ".html"))),
      crear_item_menu("teams", t_html("menu_teams"), file.path(path_to_root, paste0(nombres_archivos_traducidos$teams, ".html"))),
      crear_item_menu("records", t_html("menu_records"), file.path(path_to_root, paste0(nombres_archivos_traducidos$records, ".html"))),
      crear_item_menu("about", t_html("menu_about"), file.path(path_to_root, paste0(nombres_archivos_traducidos$about, ".html")))
    )
  )
}


#' @title Extracts the surname for sorting purposes.
#' @description Assumes the name is in "Firstname Lastname" format and returns the last word.
#' @param nombre A single string with a full name.
#' @return The extracted surname, or the full name if it's a single word.
extraer_apellido <- function(nombre) {
  if (is.na(nombre) || !str_detect(nombre, "\\s")) {
    return(nombre)
  }
  palabras <- str_split(nombre, "\\s+")[[1]]
  return(palabras[length(palabras)])
}

### 8.4. Shared Utility Functions (Consolidated from multiple files)

#' @title Format match minutes to handle added time (e.g., 451 \u2192 "45+1").
#' @param minutos A numeric vector of minutes.
#' @return A character vector with the formatted minutes.
formatear_minuto_partido <- function(minutos, html = FALSE) {
  sapply(minutos, function(minuto) {
    if (is.na(minuto) || !is.numeric(minuto)) {
      if (html) {
        return(as.character(t_html("match_timeline_after_match")))
      }
      return(t("match_timeline_after_match"))
    }
    if (minuto > 140 && nchar(as.character(minuto)) >= 3) {
      minuto_str <- as.character(minuto)
      base <- substr(minuto_str, 1, 2)
      added <- substr(minuto_str, 3, nchar(minuto_str))
      return(paste0(base, "+", added))
    } else {
      return(as.character(minuto))
    }
  })
}

#' @title Calculate a float value for sorting minutes including injury time.
#' @description Converts encoded minutes like 451 (45+1) to 45.001 for correct sorting.
#' @param minuto A single numeric or integer minute value.
#' @return A numeric value for sorting.
calcular_minuto_sort <- function(minuto) {
  if (is.na(minuto) || !is.numeric(minuto)) return(999) # Send NAs/invalid to end
  
  # Decode logic consistent with formatear_minuto_partido
  if (minuto > 140 && nchar(as.character(minuto)) >= 3) {
    minuto_str <- as.character(minuto)
    base <- as.numeric(substr(minuto_str, 1, 2))
    added <- as.numeric(substr(minuto_str, 3, nchar(minuto_str)))
    return(base + added / 1000)
  }
  return(as.numeric(minuto))
}

#' @title Convert a substitution clock minute to played time for minutes math.
#' @description The first minute of the second half is recorded as
#'   `duracion_partido / 2 + 1` (e.g. 46' for a 90-minute match). The half-time
#'   interval is not playing time, so that boundary is mapped back to
#'   `duracion_partido / 2` (45'); every other minute is returned unchanged.
#'   This makes a half-time substitution count as 45 + 45 minutes instead of
#'   46 + 44, without altering the displayed minute.
#' @param minuto Clock minute (numeric), possibly NA.
#' @param duracion_partido Match duration in minutes (e.g. 90, 80, 60).
#' @return The minute adjusted to played time.
minuto_jugado_descanso <- function(minuto, duracion_partido) {
  medio <- duracion_partido / 2
  ifelse(!is.na(minuto) & minuto == medio + 1, medio, minuto)
}

#' @title Get the CDN URL for a club team's logo.
#' @description Supports full-size (300x300) and small thumbnail (64x64) variants,
#'   falling back automatically to full-size or "NOLOGO.webp" if missing.
#' @param nombre_equipo_mk Team name in Macedonian (original_name).
#' @param path_to_root Relative path from the calling page to the docs/ root.
#' @param size Either "lg" (300x300, default) or "sm" (64x64 thumbnail when available).
#' @return A string with the CDN URL for the logo file.
get_club_logo_path <- function(nombre_equipo_mk, path_to_root = "..", size = "lg") {
  tiene_logo_slug <- function(slug_file) {
    if (exists("LOGOS_EXISTENTES_SLUGS", inherits = TRUE) && length(LOGOS_EXISTENTES_SLUGS) > 0) {
      slug_file %in% LOGOS_EXISTENTES_SLUGS
    } else {
      file.exists(file.path(RUTA_LOGOS_DESTINO, slug_file))
    }
  }
  nombre_eff <- as.character(nombre_equipo_mk)[1]
  nombre_archivo_latin <- paste0(generar_id_seguro(nombre_eff), ".webp")
  existe_logo <- tiene_logo_slug(nombre_archivo_latin)
  if (!existe_logo && !is.na(nombre_eff) && nzchar(trimws(nombre_eff))) {
    canon_mk <- resolver_club_canonico(nombre_eff)[1]
    if (!is.na(canon_mk) && canon_mk != nombre_eff) {
      canon_latin <- paste0(generar_id_seguro(canon_mk), ".webp")
      if (tiene_logo_slug(canon_latin)) {
        nombre_eff <- canon_mk
        existe_logo <- TRUE
      }
    }
  }
  archivo_mk <- if (existe_logo) paste0(nombre_eff, ".webp") else "NOLOGO.webp"

  use_thumbs <- !exists("USE_LOGO_THUMBNAILS", inherits = TRUE) || isTRUE(USE_LOGO_THUMBNAILS)
  if (identical(size, "sm") && use_thumbs) {
    existe_64 <- if (exists("LOGOS_64_EXISTENTES", inherits = TRUE) && length(LOGOS_64_EXISTENTES) > 0) {
      archivo_mk %in% LOGOS_64_EXISTENTES
    } else {
      file.exists(file.path("Logos", "64", archivo_mk))
    }
    if (existe_64) {
      return(paste0(CDN_LOGOS_URL, "64/", archivo_mk))
    }
  }
  paste0(CDN_LOGOS_URL, archivo_mk)
}

#' @title Get an HTML img tag for a team logo.
#' @description For national teams, uses flag SVG from hatscripts.github.io.
#'   For clubs, uses CDN logo file (64x64 thumbnail by default for compact tables/lists)
#'   with explicit dimensions and async decoding to avoid layout shifts.
#' @param nombre_equipo_mk Team name in Macedonian (original_name).
#' @param path_to_root Relative path from the calling page to the docs/ root.
#' @param css_class CSS class(es) for the img tag. "national-team-flag" is
#'   appended automatically for national teams.
#' @param size Either "sm" (default for small badges) or "lg" (headers/large crests).
#' @param width Optional explicit width attribute in px.
#' @param height Optional explicit height attribute in px.
#' @return An htmltools img tag.
get_logo_tag <- function(nombre_equipo_mk, path_to_root = "..", css_class = "team-logo", size = NULL, width = NULL, height = NULL) {
  cls_str <- paste(as.character(css_class), collapse = " ")
  if (is.null(size)) {
    size <- if (!nzchar(trimws(cls_str))) "lg" else "sm"
  }
  if (is.null(width) || is.null(height)) {
    inferred_px <- if (grepl("mini-logo", cls_str, fixed = TRUE)) {
      16L
    } else if (grepl("team-logo-small|sp-table-logo|\\blogo\\b", cls_str)) {
      20L
    } else if (grepl("team-logo|comp-hub-team-logo", cls_str)) {
      24L
    } else {
      NULL
    }
    if (is.null(width)) width <- inferred_px
    if (is.null(height)) height <- inferred_px
  }
  iso_code <- get_national_team_iso(nombre_equipo_mk)
  if (!is.na(iso_code)) {
    flag_url <- paste0("https://hatscripts.github.io/circle-flags/flags/", iso_code, ".svg")
    tags$img(class = paste(css_class, "national-team-flag"), src = flag_url, alt = nombre_equipo_mk, width = width, height = height, loading = "lazy", decoding = "async")
  } else {
    tags$img(class = css_class, src = get_club_logo_path(nombre_equipo_mk, path_to_root, size = size), alt = nombre_equipo_mk, width = width, height = height, loading = "lazy", decoding = "async")
  }
}

#' @title Normalize competition category labels from source data.
#' @description Uses only the category field (not competition name heuristics).
#' @param categoria_raw Raw category label.
#' @return Normalized Macedonian category label.
normalizar_categoria_competicion <- function(categoria_raw, nombre_comp = "") {
  categoria_raw_chr <- str_squish(coalesce(as.character(categoria_raw), ""))
  nombre_comp_chr <- str_squish(coalesce(as.character(nombre_comp), ""))
  texto_combo <- str_to_lower(paste(categoria_raw_chr, nombre_comp_chr))

  case_when(
    str_detect(texto_combo, "(\u043f\u043e\u043c\u0430\u043b\u0438|pomali).{0,10}(\u043f\u0435\u0442\u043b\u0438|petli)|(\u043f\u0435\u0442\u043b\u0438|petli).{0,10}(\u043f\u043e\u043c\u0430\u043b\u0438|pomali)") ~ "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430", # U15
    str_detect(texto_combo, "\u043f\u0435\u0442\u043b\u0438\u045a\u0430|petlinja|petlinj\u00eb") ~ "\u041f\u0435\u0442\u043b\u0438\u045a\u0430",
    
    # U16 (Млади Пионери = 16, not 14)
    str_detect(texto_combo, "(\u043c\u043b\u0430\u0434\u0438|\u043f\u043e\u043c\u043b\u0430\u0434\u0438|mladi|young).{0,10}(\u043f\u0438\u043e\u043d\u0435\u0440|pioner)") ~ "\u041c\u043b\u0430\u0434\u0438 \u041f\u0438\u043e\u043d\u0435\u0440\u0438",
    
    # U17
    str_detect(texto_combo, "\u043f\u0438\u043e\u043d\u0435\u0440|pioner|pioneer") ~ "\u041f\u0438\u043e\u043d\u0435\u0440\u0438",
    
    # U14
    str_detect(texto_combo, "\u043a\u0430\u0434\u0435\u0442|kadet|cadet") ~ "\u041a\u0430\u0434\u0435\u0442\u0438",
    
    # U16
    str_detect(texto_combo, "\u043c\u043b\u0430\u0434\u0438\u043d|mladin|youth|juven") ~ "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438",
    
    # U13
    str_detect(texto_combo, "\u0434\u0435\u0442\u0441\u043a\u0430|kids?|child") ~ "\u0414\u0435\u0442\u0441\u043a\u0430 \u043b\u0438\u0433\u0430",
    
    # Senior
    str_detect(texto_combo, "\u0441\u0435\u043d\u0438\u043e\u0440|senior") ~ "\u0421\u0435\u043d\u0438\u043e\u0440\u0438",
    
    TRUE ~ categoria_raw_chr
  )
}

#' @title Check if competition uses cup round naming.
#' @param nombre_competicion Competition name.
#' @return TRUE when it is a cup competition and not an elimination stage marker.
es_competicion_copa <- function(nombre_competicion) {
  nombre_norm <- str_to_lower(str_squish(coalesce(as.character(nombre_competicion), "")))
  str_detect(nombre_norm, "\u043a\u0443\u043f|kup") & !str_detect(nombre_norm, "\u0435\u043b\u0438\u043c\u0438\u043d\u0430\u0446|eliminac")
}

#' @title Build cup round translation keys from round match counts.
#' @description For numeric rounds (1,2,3...), infer knockout labels by number
#'   of matches in each round.
#' @param partidos_comp_df Competition matches dataframe with `jornada`.
#' @return Named character vector: names are raw rounds, values are translation keys.
crear_mapa_claves_ronda_copa <- function(partidos_comp_df) {
  if (is.null(partidos_comp_df) || nrow(partidos_comp_df) == 0 || !"jornada" %in% names(partidos_comp_df)) {
    return(setNames(character(0), character(0)))
  }

  resumen_rondas <- partidos_comp_df %>%
    transmute(jornada = str_squish(as.character(jornada))) %>%
    filter(!is.na(jornada), jornada != "") %>%
    count(jornada, name = "n_partidos") %>%
    mutate(order_idx = match(jornada, ordenar_jornadas(jornada))) %>%
    arrange(order_idx)

  if (nrow(resumen_rondas) == 0) {
    return(setNames(character(0), character(0)))
  }

  round_keys <- rep(NA_character_, nrow(resumen_rondas))
  is_numeric_round <- str_detect(resumen_rondas$jornada, "^\\d+$")

  for (i in seq_len(nrow(resumen_rondas))) {
    if (!is_numeric_round[i]) {
      next
    }

    n_matches <- resumen_rondas$n_partidos[i]
    has_later_single_match <- FALSE
    if (i < nrow(resumen_rondas)) {
      has_later_single_match <- any(resumen_rondas$n_partidos[(i + 1):nrow(resumen_rondas)] == 1, na.rm = TRUE)
    }

    if (n_matches == 1) {
      round_keys[i] <- if (has_later_single_match) "cup_round_1_2" else "cup_round_final"
      next
    }

    equipos_estimados <- n_matches * 2
    cuadro_objetivo <- 2^ceiling(log2(equipos_estimados))

    round_keys[i] <- case_when(
      cuadro_objetivo >= 32 ~ "cup_round_1_16",
      cuadro_objetivo >= 16 ~ "cup_round_1_8",
      cuadro_objetivo >= 8 ~ "cup_round_1_4",
      cuadro_objetivo >= 4 ~ "cup_round_1_2",
      TRUE ~ "cup_round_final"
    )
  }

  setNames(round_keys, resumen_rondas$jornada)
}

#' @title Convert cup round key into translated label.
#' @param clave_jornada Translation key for a cup round.
#' @param fallback_jornada Raw round text when no key is available.
#' @return A translated html label or raw text.
etiqueta_jornada_por_clave <- function(clave_jornada, fallback_jornada) {
  if (!is.null(clave_jornada) && length(clave_jornada) > 0 && !is.na(clave_jornada) && nzchar(clave_jornada)) {
    return(t_html(clave_jornada))
  }

  fallback_chr <- str_squish(coalesce(as.character(fallback_jornada), ""))
  if (!nzchar(fallback_chr)) {
    return("")
  }
  fallback_chr
}

#' @title Order round/matchday names for cup and league competitions.
#' @param jornadas_vector Character vector of round names.
#' @param descendente If TRUE, order from most recent to earliest.
#' @return A character vector of ordered round names (NAs removed).
ordenar_jornadas <- function(jornadas_vector, descendente = FALSE) {
  df <- data.frame(jornada = jornadas_vector, stringsAsFactors = FALSE) |>
    filter(!is.na(jornada)) |>
    mutate(order_key = case_when(
      str_detect(jornada, "1/64") ~ 1,
      str_detect(jornada, "1/32") ~ 2,
      str_detect(jornada, "1/16") ~ 3,
      str_detect(jornada, "1/8") ~ 4,
      str_detect(jornada, "1/4") ~ 5,
      str_detect(jornada, "1/2") ~ 6,
      str_detect(jornada, "3/4") ~ 6.5,
      str_detect(jornada, "\u0424$|\u0444$|final") ~ 7,
      str_detect(jornada, "^\\d+$") ~ as.numeric(jornada),
      TRUE ~ 99
    ))

  if (descendente) {
    df <- df |> arrange(desc(order_key))
  } else {
    df <- df |> arrange(order_key)
  }

  df |> pull(jornada)
}

#' @title Order matches within a competition round.
#' @description Sorts round matches chronologically by ascending date and kick-off time,
#' breaking ties by ascending numeric match ID. Administrative/official-result matches
#' without a real kick-off time (NA, empty, or "00:00") are always placed at the end
#' of their round; official-result matches with a real kick-off time stay in their
#' chronological slot.
#' @param df Dataframe of matches belonging to a single round.
#' @return The input dataframe ordered deterministically.
ordenar_partidos_jornada <- function(df) {
  if (is.null(df) || nrow(df) <= 1) {
    return(df)
  }

  n <- nrow(df)
  fecha_raw <- if ("fecha" %in% names(df)) trimws(as.character(df$fecha)) else rep(NA_character_, n)
  hora_raw  <- if ("hora" %in% names(df)) trimws(as.character(df$hora)) else rep(NA_character_, n)
  id_raw    <- if ("id_partido" %in% names(df)) trimws(as.character(df$id_partido)) else rep(NA_character_, n)
  local_raw <- if ("local" %in% names(df)) as.character(df$local) else rep("", n)
  visit_raw <- if ("visitante" %in% names(df)) as.character(df$visitante) else rep("", n)
  oficial_lgl <- if ("es_resultado_oficial" %in% names(df)) {
    !is.na(df$es_resultado_oficial) & as.logical(df$es_resultado_oficial)
  } else {
    rep(FALSE, n)
  }

  fecha_num <- suppressWarnings(as.numeric(as.Date(fecha_raw, format = "%d.%m.%Y")))
  fecha_sort <- ifelse(is.na(fecha_num), Inf, fecha_num)

  # Parse HH:MM or HH:MM:SS into seconds since midnight; treat NA, "", and 00:00(:00) as missing kick-off time
  m_hora <- stringr::str_match(hora_raw, "^(\\d{1,2}):(\\d{2})(?::(\\d{2}))?$")
  h_int <- suppressWarnings(as.integer(m_hora[, 2]))
  min_int <- suppressWarnings(as.integer(m_hora[, 3]))
  sec_int <- suppressWarnings(as.integer(ifelse(is.na(m_hora[, 4]) | m_hora[, 4] == "", "0", m_hora[, 4])))
  hora_valid <- !is.na(h_int) & !is.na(min_int) & !is.na(sec_int) &
    h_int >= 0L & h_int <= 23L & min_int >= 0L & min_int <= 59L & sec_int >= 0L & sec_int <= 59L
  hora_sec <- ifelse(hora_valid, h_int * 3600 + min_int * 60 + sec_int, NA_real_)
  hora_sec[!is.na(hora_sec) & hora_sec == 0] <- NA_real_

  has_real_hora <- !is.na(hora_sec)
  is_admin_sin_hora <- oficial_lgl & !has_real_hora

  bucket_sort <- ifelse(is_admin_sin_hora, 1L, 0L)
  hora_sort <- ifelse(has_real_hora, hora_sec, Inf)

  id_num <- suppressWarnings(as.numeric(id_raw))
  id_sort <- ifelse(is.na(id_num), Inf, id_num)

  local_sort <- ifelse(is.na(local_raw), "", local_raw)
  visit_sort <- ifelse(is.na(visit_raw), "", visit_raw)

  ord <- order(bucket_sort, fecha_sort, hora_sort, id_sort, local_sort, visit_sort)
  df[ord, , drop = FALSE]
}

#' @title Select default round for a competition hub.
#' @description Aplica la regla temporal en zona Europe/Skopje: hasta 3 días antes
#' del primer partido de la jornada entrante muestra la última jornada disputada;
#' desde 2 días antes (o cuando ya ha arrancado) muestra la jornada entrante.
#' @param partidos_comp Dataframe de partidos de la competición.
#' @param jornadas_comp Vector opcional de jornadas ya ordenadas ascendentemente.
#' @param fecha_ref_skopje Fecha de referencia opcional (clase Date) para pruebas.
#' @return Nombre bruto de la jornada por defecto (character(1)) o NA_character_.
seleccionar_jornada_por_defecto_hub <- function(partidos_comp, jornadas_comp = NULL, fecha_ref_skopje = NULL) {
  if (is.null(partidos_comp) || nrow(partidos_comp) == 0) {
    if (!is.null(jornadas_comp) && length(jornadas_comp) > 0) return(as.character(jornadas_comp[1]))
    return(NA_character_)
  }

  jornadas_ord <- if (!is.null(jornadas_comp) && length(jornadas_comp) > 0) {
    as.character(jornadas_comp)
  } else {
    ordenar_jornadas(unique(partidos_comp$jornada), descendente = FALSE)
  }
  if (length(jornadas_ord) == 0) return(NA_character_)

  hoy <- if (!is.null(fecha_ref_skopje)) {
    as.Date(fecha_ref_skopje)
  } else {
    as.Date(format(Sys.time(), tz = "Europe/Skopje", format = "%Y-%m-%d"))
  }

  df <- partidos_comp
  n <- nrow(df)
  es_prog <- if ("es_programado" %in% names(df)) coalesce(as.logical(df$es_programado), FALSE) else rep(FALSE, n)
  es_canc <- if ("es_cancelado" %in% names(df)) coalesce(as.logical(df$es_cancelado), FALSE) else rep(FALSE, n)
  es_ofic <- if ("es_resultado_oficial" %in% names(df)) coalesce(as.logical(df$es_resultado_oficial), FALSE) else rep(FALSE, n)
  id_chr <- if ("id_partido" %in% names(df)) as.character(df$id_partido) else rep(NA_character_, n)
  goles_l <- if ("goles_local" %in% names(df)) df$goles_local else rep(NA_real_, n)
  fecha_dt <- if ("fecha" %in% names(df)) suppressWarnings(as.Date(trimws(as.character(df$fecha)), format = "%d.%m.%Y")) else rep(as.Date(NA), n)

  is_cancelled_only <- es_canc & !es_ofic
  is_placeholder <- is.na(id_chr) | trimws(id_chr) == ""
  is_played <- !is_placeholder & !es_prog & !is_cancelled_only & !is.na(goles_l)
  is_scheduled <- es_prog & !is_cancelled_only
  is_valid <- !is_cancelled_only

  m <- length(jornadas_ord)
  n_valid_v <- integer(m)
  n_played_v <- integer(m)
  n_sched_v <- integer(m)
  min_fecha_prog_v <- rep(as.Date(NA), m)
  max_fecha_prog_v <- rep(as.Date(NA), m)
  min_fecha_inicio_v <- rep(as.Date(NA), m)

  for (idx in seq_len(m)) {
    sel <- which(as.character(df$jornada) == jornadas_ord[idx])
    if (length(sel) == 0) next
    n_valid_v[idx] <- sum(is_valid[sel])
    n_played_v[idx] <- sum(is_played[sel])
    n_sched_v[idx] <- sum(is_scheduled[sel])

    fechas_p <- fecha_dt[sel[is_scheduled[sel] & !is.na(fecha_dt[sel])]]
    if (length(fechas_p) > 0) {
      min_fecha_prog_v[idx] <- min(fechas_p)
      max_fecha_prog_v[idx] <- max(fechas_p)
      min_fecha_inicio_v[idx] <- min(fechas_p)
    }

    # Si la jornada entrante ya tiene algún partido jugado recientemente, su primer partido ya ocurrió
    fechas_j <- fecha_dt[sel[is_played[sel] & !is.na(fecha_dt[sel])]]
    if (length(fechas_j) > 0 && !is.na(min_fecha_inicio_v[idx]) && max(fechas_j) >= (hoy - 3L)) {
      min_fecha_inicio_v[idx] <- min(min_fecha_inicio_v[idx], min(fechas_j))
    }
  }

  # 1. Última jornada disputada (evitando que un partido aislado adelantado desplace la vigente)
  played_major <- which(n_played_v > 0L & n_played_v >= ceiling(n_valid_v / 2))
  idx_prev <- if (length(played_major) > 0) {
    max(played_major)
  } else if (any(n_played_v > 0L)) {
    max(which(n_played_v > 0L))
  } else {
    NA_integer_
  }

  # 2. Primera jornada entrante programada posterior a idx_prev
  inicio_busqueda <- if (is.na(idx_prev)) 1L else idx_prev + 1L
  idx_next <- NA_integer_
  if (inicio_busqueda <= m) {
    for (idx in seq.int(inicio_busqueda, m)) {
      if (n_sched_v[idx] > 0L && !is.na(min_fecha_prog_v[idx]) && max_fecha_prog_v[idx] >= (hoy - 3L)) {
        idx_next <- idx
        break
      }
    }
  }

  if (is.na(idx_prev)) {
    return(if (!is.na(idx_next)) jornadas_ord[idx_next] else jornadas_ord[1])
  }
  if (is.na(idx_next)) {
    return(jornadas_ord[idx_prev])
  }

  delta_dias <- as.integer(min_fecha_inicio_v[idx_next] - hoy)
  if (!is.na(delta_dias) && delta_dias <= 2L) {
    return(jornadas_ord[idx_next])
  }
  jornadas_ord[idx_prev]
}

#' @title Resolve canonical category key for matches and competitions.
#' @description Clasifica cada partido o competición en una clave de categoría estable
#' (`category_senior`, `category_youth`, `category_cadet`, etc.) usando primero `categoria`
#' y como respaldo `competicion_nombre`.
#' @param categoria Vector de nombres de categoría.
#' @param competicion_nombre Vector de nombres de competición.
#' @return Vector de caracteres con las claves de categoría.
obtener_clave_categoria_partido <- function(categoria, competicion_nombre) {
  cat_chr <- as.character(categoria)
  comp_chr <- as.character(competicion_nombre)
  case_when(
    !is.na(cat_chr) & str_detect(cat_chr, regex("\u043f\u043e\u043c\u0430\u043b\u0438\\s*\u043f\u0435\u0442\u043b\u0438\u045a\u0430|\u043f\u043e\u043c\u0430\u043b\u0438\\s*\u043f\u0435\u0442\u043b\u0438\u043d\u0458\u0430|pomali\\s*petlinj", ignore_case = TRUE)) ~ "category_pomali_petlinja",
    !is.na(cat_chr) & str_detect(cat_chr, regex("\u043f\u0435\u0442\u043b\u0438\u045a\u0430|petlinja|petlinj\u00eb|kids|child|children|(^|\\s)\u0434\u0435\u0442\u0441\u043a\u0430(\\s|$)|(^|\\s)detska(\\s|$)", ignore_case = TRUE)) ~ "category_petlinja",
    !is.na(cat_chr) & str_detect(cat_chr, regex("\u043c\u043b\u0430\u0434\u0438.*\u043f\u0438\u043e\u043d\u0435\u0440|mladi.*pioner", ignore_case = TRUE)) ~ "category_mladi_pioneri",
    !is.na(cat_chr) & str_detect(cat_chr, regex("\u043f\u0438\u043e\u043d\u0435\u0440|pioner|pioneer", ignore_case = TRUE)) ~ "category_pioneri",
    !is.na(cat_chr) & str_detect(cat_chr, regex("\u043c\u043b\u0430\u0434\u0438\u043d|mladin|youth", ignore_case = TRUE)) ~ "category_youth",
    !is.na(cat_chr) & str_detect(cat_chr, regex("\u043a\u0430\u0434\u0435\u0442|kadet|cadet", ignore_case = TRUE)) ~ "category_cadet",
    !is.na(cat_chr) & trimws(cat_chr) != "" ~ "category_senior",
    !is.na(comp_chr) & str_detect(comp_chr, regex("\u043f\u043e\u043c\u0430\u043b\u0438\\s*\u043f\u0435\u0442\u043b\u0438\u045a\u0430|\u043f\u043e\u043c\u0430\u043b\u0438\\s*\u043f\u0435\u0442\u043b\u0438\u043d\u0458\u0430|pomali\\s*petlinj", ignore_case = TRUE)) ~ "category_pomali_petlinja",
    !is.na(comp_chr) & str_detect(comp_chr, regex("\u043f\u0435\u0442\u043b\u0438\u045a\u0430|petlinja|petlinj\u00eb|kids|child|children|(^|\\s)\u0434\u0435\u0442\u0441\u043a\u0430(\\s|$)|(^|\\s)detska(\\s|$)", ignore_case = TRUE)) ~ "category_petlinja",
    !is.na(comp_chr) & str_detect(comp_chr, "(?i)\u041f\u043e\u043c\u043b\u0430\u0434.*\u041f\u0438\u043e\u043d\u0435\u0440|\u041c\u043b\u0430\u0434\u0438 \u041f\u0438\u043e\u043d\u0435\u0440\u0438|Mladi Pioneri|Mladi Pioner") ~ "category_mladi_pioneri",
    !is.na(comp_chr) & str_detect(comp_chr, "(?i)\u041f\u0438\u043e\u043d\u0435\u0440|Pioner|Pioneer") ~ "category_pioneri",
    !is.na(comp_chr) & str_detect(comp_chr, "(?i)\u041c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430|Mladinska|Mladin") ~ "category_youth",
    !is.na(comp_chr) & str_detect(comp_chr, "(?i)\u041a\u0430\u0434\u0435\u0442\u0441\u043a\u0430|Kadetksa|Kadet") ~ "category_cadet",
    TRUE ~ "category_senior"
  )
}

#' @title Render last-5 form chips for a standings table row.
#' @description Genera 5 pastillas clicables hacia el acta de cada partido (con huecos
#' neutros si el equipo ha disputado menos de 5 partidos) ordenadas de más antiguo a más reciente.
#' @param forma_df Dataframe con los últimos partidos del equipo en la competición (orden cronológico ascendente).
#' @param path_to_root Ruta relativa a la raíz del sitio.
#' @return Objeto htmltools `div.form-chips`.
renderizar_chips_forma_clasificacion <- function(forma_df, path_to_root = "..") {
  n_rows <- if (!is.null(forma_df) && is.data.frame(forma_df)) nrow(forma_df) else 0L
  n_show <- min(n_rows, 5L)

  chips <- list()
  if (n_show > 0L) {
    for (idx in seq_len(n_show)) {
      row_m <- forma_df[idx, ]
      res_code <- as.character(row_m$result[1])
      res_lower <- tolower(res_code)
      t_key <- switch(res_code, "W" = "form_w", "D" = "form_d", "L" = "form_l", "form_d")
      chip_cls <- paste0("form-chip form-chip--", res_lower)

      local_disp <- get_entity_name(row_m$local_team[1], idioma_actual)
      visit_disp <- get_entity_name(row_m$away_team[1], idioma_actual)
      score_suf <- if (isTRUE(row_m$es_resultado_oficial[1])) "*" else ""
      score_str <- paste0(row_m$gl_calc[1], "-", row_m$gv_calc[1], score_suf)
      fecha_str <- if (!is.na(row_m$fecha[1]) && nzchar(trimws(as.character(row_m$fecha[1])))) as.character(row_m$fecha[1]) else ""
      j_str <- if (!is.na(row_m$jornada[1]) && nzchar(trimws(as.character(row_m$jornada[1])))) paste0(t("round_prefix_short"), " ", row_m$jornada[1]) else ""
      meta_part <- paste(c(j_str, fecha_str)[nzchar(c(j_str, fecha_str))], collapse = " · ")
      tip_text <- paste0(if (nzchar(meta_part)) paste0(meta_part, " · ") else "", local_disp, " ", score_str, " ", visit_disp)

      id_p <- as.character(row_m$id_partido[1])
      if (!is.na(id_p) && nzchar(trimws(id_p))) {
        href_p <- file.path(path_to_root, nombres_carpetas_relativos$partidos, paste0(id_p, ".html"))
        chips[[length(chips) + 1L]] <- tags$a(
          class = chip_cls,
          href = href_p,
          title = tip_text,
          `aria-label` = tip_text,
          t_html(t_key)
        )
      } else {
        chips[[length(chips) + 1L]] <- tags$span(
          class = chip_cls,
          title = tip_text,
          t_html(t_key)
        )
      }
    }
  }

  if (n_show < 5L) {
    for (k in seq_len(5L - n_show)) {
      chips[[length(chips) + 1L]] <- tags$span(class = "form-chip form-chip--empty", `aria-hidden` = "true", "\u00b7")
    }
  }

  tags$div(class = "form-chips", chips)
}

#' @title Generate search index entries for a given entity type.
#' @param df Dataframe with columns: original_name, current_lang_name, latin_name.
#' @param nombres_filtro Character vector of names to include.
#' @param tipo_entidad Translation key for the entity type (e.g., "team_type").
#' @param id_prefix Prefix for the target_id (e.g., "equipo-").
#' @return A tibble with columns: Ime, Tip, target_id, search_terms.
generar_search_entidad <- function(df, nombres_filtro, tipo_entidad, id_prefix) {
  if (length(nombres_filtro) == 0) {
    return(tibble("Ime" = character(0), "Tip" = character(0), target_id = character(0), search_terms = character(0)))
  }
  df %>%
    filter(original_name %in% nombres_filtro) %>%
    rowwise() %>%
    mutate(
      "Ime" = as.character(entity_name_spans(original_name)),
      "Tip" = as.character(t_html(tipo_entidad)),
      target_id = paste0(id_prefix, generar_id_seguro(original_name)),
      search_terms = {
        name_mk <- original_name
        # Use pick() as recommended to replace cur_data()
        current_row <- pick(everything())
        trans_cols <- intersect(paste0("translated_name_", IDIOMAS_SOPORTADOS), names(current_row))

        terms <- generar_terminos_busqueda(name_mk)
        for (col in trans_cols) {
          val <- current_row[[col]][1]
          if (!is.na(val) && val != "" && val != name_mk) {
            terms <- paste(terms, generar_terminos_busqueda(val))
          }
        }
        terms
      }
    ) %>%
    ungroup() %>%
    mutate(across(everything(), as.character)) %>%
    select("Ime", "Tip", target_id, search_terms)
}


### 8.5. Function to Generate Match Timeline

#' @title Generate a dataframe with the timeline of match events (goals, cards, changes).
#' @description Generates a dataframe sorted by minute with the match events. This version is robust
#' against inconsistent team names from different data sources.
#' @param id_p The match ID.
#' @param resumen_partido The results list for a match.
#' @param entidades_lang_df The entities dataframe already filtered for the current language.
#' @param jugadoras_lang_df The players dataframe already filtered for the current language.
#' @return A dataframe sorted by minute with the match events.
generar_cronologia_df <- function(id_p, resumen_partido, entidades_lang_df, jugadoras_lang_df) {
  lista_eventos <- list()
  path_jugadoras <- file.path("..", nombres_carpetas_relativos$jugadoras)
  path_timovi <- file.path("..", nombres_carpetas_relativos$timovi)

  info_partido_canonico <- partidos_df %>%
    filter(id_partido == id_p) %>%
    head(1)
  es_partido_seleccion <- info_partido_canonico$es_partido_seleccion[1]
  if (is.na(es_partido_seleccion)) es_partido_seleccion <- FALSE

  mapa_jugadora_a_equipo <- apariciones_df %>%
    filter(id_partido == id_p) %>%
    distinct(id, equipo_canonico = equipo)

  crear_link_condicional <- function(spans, ruta_base, id_seguro, nombre_equipo_original_mk) {
    debe_ser_enlazable <- !es_partido_seleccion || (es_partido_seleccion && nombre_equipo_original_mk == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430")
    if (debe_ser_enlazable && !is.na(id_seguro) && nchar(id_seguro) > 0) {
      # Return a tagList that can be converted to char
      return(tags$a(href = paste0(ruta_base, "/", id_seguro, ".html"), spans))
    } else {
      return(spans)
    }
  }

  # Columnas extra para el timeline visual
  cols_extra_vacias <- tibble(
    equipo_canonico_mk = character(), tipo_evento = character(),
    jugadora_id = character(), jugadora_nombre = character(),
    jugadora_sub_id = character(), jugadora_sub_nombre = character()
  )

  safe_value <- function(value, fallback = NA_character_) {
    value_chr <- as.character(value)
    value_chr <- value_chr[!is.na(value_chr)]
    value_chr <- if (length(value_chr) > 0) str_squish(value_chr[1]) else NA_character_

    if (!is.na(value_chr) && nzchar(value_chr) && tolower(value_chr) != "na") {
      return(value_chr)
    }

    fallback_chr <- as.character(fallback)
    fallback_chr <- fallback_chr[!is.na(fallback_chr)]
    fallback_chr <- if (length(fallback_chr) > 0) str_squish(fallback_chr[1]) else NA_character_

    if (is.na(fallback_chr) || !nzchar(fallback_chr) || tolower(fallback_chr) == "na") {
      return(NA_character_)
    }

    fallback_chr
  }

  normalize_team_name <- function(x) {
    x <- as.character(x)
    x <- tolower(x)
    x <- str_replace_all(x, "[[:space:]]+", " ")
    x <- str_trim(x)
    ifelse(is.na(x) | x == "", NA_character_, x)
  }

  local_norm <- normalize_team_name(info_partido_canonico$local[1])
  visitante_norm <- normalize_team_name(info_partido_canonico$visitante[1])

  equipo_acreditado_lookup <- entidades_lang_df %>%
    select(original_name, starts_with("translated_name_")) %>%
    tidyr::pivot_longer(cols = starts_with("translated_name_"), names_to = "lang", values_to = "team_name") %>%
    filter(!is.na(team_name) & team_name != "") %>%
    mutate(team_name_norm = normalize_team_name(team_name)) %>%
    distinct(team_name_norm, original_name)

  canonical_team_name <- function(team_name) {
    team_name <- as.character(team_name)
    if (length(team_name) == 0) return(character(0))

    team_norm <- normalize_team_name(team_name)
    canonical <- rep(NA_character_, length(team_name))

    for (i in seq_along(team_norm)) {
      if (is.na(team_norm[i])) {
        canonical[i] <- NA_character_
      } else {
        match_row <- equipo_acreditado_lookup$original_name[equipo_acreditado_lookup$team_name_norm == team_norm[i]]
        canonical[i] <- if (length(match_row) > 0) match_row[1] else team_name[i]
      }
    }

    canonical
  }

  get_player_row_with_fallback <- function(player_id, fallback_name = NA_character_) {
    player_id_safe <- safe_value(player_id, fallback = NA_character_)
    player_row <- tibble()

    if (!is.na(player_id_safe) && "id" %in% names(jugadoras_lang_df) && nrow(jugadoras_lang_df) > 0) {
      player_row <- jugadoras_lang_df %>%
        filter(id == player_id_safe) %>%
        head(1)
    }

    if (nrow(player_row) == 0) {
      fallback_label <- safe_value(fallback_name, fallback = player_id_safe)
      if (is.na(fallback_label)) fallback_label <- "???"

      player_row <- tibble(id = safe_value(player_id_safe, fallback = fallback_label))
      for (lang in IDIOMAS_SOPORTADOS) {
        player_row[[paste0("PlayerName_", lang)]] <- fallback_label
      }
    }

    player_row
  }

  get_player_name_lang <- function(player_id, lang, fallback = NA_character_) {
    player_id_safe <- safe_value(player_id, fallback = NA_character_)
    col_name <- paste0("PlayerName_", lang)

    if (!is.na(player_id_safe) && "id" %in% names(jugadoras_lang_df) && col_name %in% names(jugadoras_lang_df) && nrow(jugadoras_lang_df) > 0) {
      player_rows <- jugadoras_lang_df[jugadoras_lang_df$id == player_id_safe, , drop = FALSE]
      if (nrow(player_rows) > 0) {
        player_name <- safe_value(player_rows[[col_name]][1], fallback = NA_character_)
        if (!is.na(player_name)) {
          return(player_name)
        }
      }
    }

    safe_value(fallback, fallback = player_id_safe)
  }

  # Step 1: Goals
  goles_data_raw <- goles_df_unificado %>% filter(id_partido == id_p)

  if (!is.null(goles_data_raw) && nrow(goles_data_raw) > 0) {
    goles_data <- goles_data_raw %>%
      left_join(mapa_jugadora_a_equipo, by = "id", relationship = "many-to-many") %>%
      mutate(
        equipo_acreditado_canonico = {
          equipo_acreditado_coalesce <- coalesce(
            equipo_canonico,
            if ("equipo" %in% names(.)) equipo else NA_character_,
            equipo_acreditado
          )
          equipo_acreditado_coalesce <- canonical_team_name(equipo_acreditado_coalesce)
          ea_norm <- normalize_team_name(equipo_acreditado_coalesce)
          local_raw_norm <- normalize_team_name(resumen_partido$partido_info$local)
          visitante_raw_norm <- normalize_team_name(resumen_partido$partido_info$visitante)
          case_when(
            equipo_acreditado_coalesce == resumen_partido$partido_info$local ~ info_partido_canonico$local,
            equipo_acreditado_coalesce == resumen_partido$partido_info$visitante ~ info_partido_canonico$visitante,
            ea_norm == local_raw_norm ~ info_partido_canonico$local,
            ea_norm == visitante_raw_norm ~ info_partido_canonico$visitante,
            ea_norm == local_norm ~ info_partido_canonico$local,
            ea_norm == visitante_norm ~ info_partido_canonico$visitante,
            TRUE ~ equipo_acreditado_coalesce
          )
        }
      )

    goles_eventos <- map_df(1:nrow(goles_data), function(idx) {
      gol <- goles_data[idx, ]

      # Prepare spans
      fallback_goal_name <- safe_value(gol$jugadora, fallback = gol$id)
      player_row <- get_player_row_with_fallback(gol$id, fallback_goal_name)
      j_spans <- player_name_spans_from_row(player_row)

      texto_evento_spans <- tagList(
        lapply(IDIOMAS_SOPORTADOS, function(lang) {
          key <- if (gol$tipo == "Autogol") "match_timeline_own_goal" else "match_timeline_goal"
          patt <- textos[[lang]][[key]] %||% key

          # Lookup localized values
          j_val <- get_player_name_lang(gol$id, lang, fallback = fallback_goal_name)
          ej_val <- safe_value(
            (entidades_lang_df %>% filter(original_name == gol$equipo_canonico) %>% pull(paste0("translated_name_", lang)))[1],
            fallback = gol$equipo_canonico
          )
          ea_val <- safe_value(
            (entidades_lang_df %>% filter(original_name == gol$equipo_acreditado_canonico) %>% pull(paste0("translated_name_", lang)))[1],
            fallback = gol$equipo_acreditado_canonico
          )

          link_j_loc <- as.character(crear_link_condicional(j_val, path_jugadoras, gol$id, gol$equipo_canonico))
          link_ej_loc <- as.character(crear_link_condicional(ej_val, path_timovi, generar_slug_club(gol$equipo_canonico), gol$equipo_canonico))
          link_ea_loc <- as.character(crear_link_condicional(ea_val, path_timovi, generar_slug_club(gol$equipo_acreditado_canonico), gol$equipo_acreditado_canonico))

          content <- if (gol$tipo == "Autogol") sprintf(patt, link_j_loc, link_ej_loc, link_ea_loc) else sprintf(patt, link_j_loc, link_ea_loc)
          tags$span(class = paste0("lang-", lang), HTML(content))
        })
      )

      tibble(
        minuto = gol$minuto,
        icono = if (gol$tipo == "Autogol") "\u26bd" else "\u26bd",
        texto_evento = as.character(texto_evento_spans),
        equipo_canonico_mk = gol$equipo_acreditado_canonico,
        tipo_evento = if (gol$tipo == "Autogol") "autogol" else "gol",
        jugadora_id = gol$id,
        jugadora_nombre = as.character(j_spans),
        jugadora_sub_id = NA_character_,
        jugadora_sub_nombre = NA_character_
      )
    })
    lista_eventos[[length(lista_eventos) + 1]] <- goles_eventos
  }

  # Step 2: Cards
  tarjetas_data_raw <- tarjetas_df_unificado %>% filter(id_partido == id_p)

  if (!is.null(tarjetas_data_raw) && nrow(tarjetas_data_raw) > 0) {
    # Evitar duplicar la amarilla del mismo minuto cuando existe una roja por doble amarilla
    if ("motivo" %in% names(tarjetas_data_raw)) {
      da_keys <- tarjetas_data_raw %>%
        filter(tipo == "Roja", coalesce(motivo, "") == "Doble amarilla") %>%
        mutate(.da_key = paste0(coalesce(as.character(id), ""), "__", coalesce(as.character(minuto), ""))) %>%
        pull(.da_key) %>%
        unique()
      if (length(da_keys) > 0L) {
        tarjetas_data_raw <- tarjetas_data_raw %>%
          mutate(.da_key = paste0(coalesce(as.character(id), ""), "__", coalesce(as.character(minuto), ""))) %>%
          filter(!(tipo == "Amarilla" & .da_key %in% da_keys)) %>%
          select(-.da_key)
      }
    }

    tarjetas_data <- tarjetas_data_raw %>%
      left_join(mapa_jugadora_a_equipo, by = "id", relationship = "many-to-many") %>%
      left_join(jugadoras_lang_df, by = "id") %>%
      left_join(entidades_lang_df, by = c("equipo_canonico" = "original_name"))

    tarjetas_eventos <- map_df(1:nrow(tarjetas_data), function(idx) {
      card <- tarjetas_data[idx, ]

      # Prepare spans
      fallback_card_name <- safe_value(card$jugadora, fallback = card$id)
      player_row <- get_player_row_with_fallback(card$id, fallback_card_name)
      j_spans <- player_name_spans_from_row(player_row)
      e_spans <- entity_name_spans(card$equipo_canonico)

      texto_evento_spans <- tagList(
        lapply(IDIOMAS_SOPORTADOS, function(lang) {
          key <- "match_timeline_card"
          patt <- textos[[lang]][[key]] %||% key

          # Lookup localized values
          j_val <- get_player_name_lang(card$id, lang, fallback = fallback_card_name)
          e_val <- safe_value(
            (entidades_lang_df %>% filter(original_name == card$equipo_canonico) %>% pull(paste0("translated_name_", lang)))[1],
            fallback = card$equipo_canonico
          )

          link_j_loc <- as.character(crear_link_condicional(j_val, path_jugadoras, card$id, card$equipo_canonico))
          link_e_loc <- as.character(crear_link_condicional(e_val, path_timovi, generar_slug_club(card$equipo_canonico), card$equipo_canonico))

          content <- sprintf(patt, link_j_loc, link_e_loc)
          tags$span(class = paste0("lang-", lang), HTML(content))
        })
      )

      is_double_yellow <- identical(card$tipo, "Roja") && ("motivo" %in% names(card)) && identical(coalesce(card$motivo, ""), "Doble amarilla")
      card_css_cls <- if (is_double_yellow) "card-yellow-red" else if (identical(card$tipo, "Amarilla")) "card-yellow" else "card-red"

      tibble(
        minuto = card$minuto,
        icono = as.character(tags$span(class = card_css_cls)),
        texto_evento = as.character(texto_evento_spans),
        equipo_canonico_mk = card$equipo_canonico,
        tipo_evento = if (card$tipo == "Amarilla") "tarjeta_amarilla" else "tarjeta_roja",
        jugadora_id = card$id,
        jugadora_nombre = as.character(j_spans),
        jugadora_sub_id = NA_character_,
        jugadora_sub_nombre = NA_character_
      )
    })
    lista_eventos[[length(lista_eventos) + 1]] <- tarjetas_eventos
  }

  # Step 3: Substitutions
  procesar_cambios <- function(cambios_df, nombre_equipo_mk, alineacion_equipo) {
    if (is.null(cambios_df) || nrow(cambios_df) == 0 || is.null(alineacion_equipo) || nrow(alineacion_equipo) == 0) {
      return(NULL)
    }
    map_df(1:nrow(cambios_df), function(i) {
      cambio <- cambios_df[i, ]
      match_info <- str_match(cambio$texto, "Entra (.*?) \\((\\d+)\\) por (.*?) \\((\\d+)\\)")
      if (is.na(match_info[1, 1])) {
        return(NULL)
      }
      nombre_entra_raw <- match_info[1, 2]
      dorsal_entra <- as.numeric(match_info[1, 3])
      nombre_sale_raw <- match_info[1, 4]
      dorsal_sale <- as.numeric(match_info[1, 5])

      id_entra <- (alineacion_equipo %>% filter(dorsal == dorsal_entra))$id[1]
      id_sale <- (alineacion_equipo %>% filter(dorsal == dorsal_sale))$id[1]

      # Prepare spans for names
      entra_spans <- player_name_spans_from_row(get_player_row_with_fallback(id_entra, nombre_entra_raw))
      sale_spans <- player_name_spans_from_row(get_player_row_with_fallback(id_sale, nombre_sale_raw))
      eq_spans <- entity_name_spans(nombre_equipo_mk)

      texto_evento_spans <- tagList(
        lapply(IDIOMAS_SOPORTADOS, function(lang) {
          key <- "match_timeline_substitution"
          patt <- textos[[lang]][[key]] %||% key

          # Lookup localized values
          entra_val <- get_player_name_lang(id_entra, lang, fallback = nombre_entra_raw)
          sale_val <- get_player_name_lang(id_sale, lang, fallback = nombre_sale_raw)
          eq_val <- safe_value(
            (entidades_lang_df %>% filter(original_name == nombre_equipo_mk) %>% pull(paste0("translated_name_", lang)))[1],
            fallback = nombre_equipo_mk
          )

          link_entra <- as.character(crear_link_condicional(entra_val, path_jugadoras, id_entra, nombre_equipo_mk))
          link_sale <- as.character(crear_link_condicional(sale_val, path_jugadoras, id_sale, nombre_equipo_mk))
          link_equipo <- as.character(crear_link_condicional(eq_val, path_timovi, generar_slug_club(nombre_equipo_mk), nombre_equipo_mk))

          content <- sprintf(patt, link_equipo, link_entra, dorsal_entra, link_sale, dorsal_sale)
          tags$span(class = paste0("lang-", lang), HTML(content))
        })
      )

      tibble(
        minuto = cambio$minuto,
        icono = "\U0001F504",
        texto_evento = as.character(texto_evento_spans),
        equipo_canonico_mk = nombre_equipo_mk,
        tipo_evento = "cambio",
        jugadora_id = id_entra %||% NA_character_,
        jugadora_nombre = as.character(entra_spans),
        jugadora_sub_id = id_sale %||% NA_character_,
        jugadora_sub_nombre = as.character(sale_spans)
      )
    })
  }
  alineacion_partido <- apariciones_df %>% filter(id_partido == id_p)
  cambios_local_eventos <- procesar_cambios(resumen_partido$cambios_local, info_partido_canonico$local, filter(alineacion_partido, equipo == info_partido_canonico$local))
  cambios_visitante_eventos <- procesar_cambios(resumen_partido$cambios_visitante, info_partido_canonico$visitante, filter(alineacion_partido, equipo == info_partido_canonico$visitante))

  lista_eventos <- c(lista_eventos, list(cambios_local_eventos), list(cambios_visitante_eventos))
  lista_eventos_compacta <- purrr::compact(lista_eventos)
  if (length(lista_eventos_compacta) == 0) {
    return(tibble(
      minuto = integer(), icono = character(), texto_evento = character(),
      equipo_canonico_mk = character(), tipo_evento = character(),
      jugadora_id = character(), jugadora_nombre = character(),
      jugadora_sub_id = character(), jugadora_sub_nombre = character()
    ))
  }
  bind_rows(lista_eventos_compacta) %>%
    filter(!is.na(minuto)) %>%
    mutate(
      equipo_canonico_norm = normalize_team_name(equipo_canonico_mk),
      es_local = case_when(
        !is.na(equipo_canonico_norm) & equipo_canonico_norm == local_norm ~ TRUE,
        !is.na(equipo_canonico_norm) & equipo_canonico_norm == visitante_norm ~ FALSE,
        TRUE ~ NA
      )
    ) %>%
    select(-equipo_canonico_norm) %>%
    mutate(minuto_sort = map_dbl(minuto, calcular_minuto_sort)) %>%
    arrange(minuto_sort) %>%
    select(-minuto_sort)
}


#' @title Create a link for a team only if it is not a national team.
#' @param nombre_equipo_mk The original team name in Macedonian.
#' @param nombre_equipo_lang The team name in the current language.
#' @param path_to_root Relative path to the teams folder (e.g., "..").
#' @return An htmltools `<a>` tag if it's a club, or a `<span>` if it's a national team.
crear_enlace_equipo_condicional <- function(nombre_equipo_mk, nombre_equipo_lang, path_to_root = "..") {

  # 8.4.17. Use the existing function to determine if it's a national team.
  es_seleccion_nacional <- !is.na(get_national_team_iso(nombre_equipo_mk))

  if (es_seleccion_nacional) {
    # 8.4.18. If it's a national team, return the name as plain text (inside a span for consistency).
    return(tags$span(nombre_equipo_lang))
  } else {
    # 8.4.19. If it's a club, create the hyperlink to its canonical profile page.
    ruta_perfil_equipo <- file.path(path_to_root, nombres_carpetas_relativos$timovi, paste0(generar_slug_club(nombre_equipo_mk), ".html"))
    return(tags$a(href = ruta_perfil_equipo, nombre_equipo_lang))
  }
}


#' @title Create a self-contained, horizontally scrollable HTML block for a competition's latest results.
#' @description Generates the competition title (clickable to menu), a link to all results (clickable to schedule),
#' and a horizontally scrollable row of match blocks.
#' @param comp_info A row from `competiciones_unicas_df` for the target competition.
#' @param partidos_jornada_df A dataframe with the matches for the latest matchday.
#' @param comp_nombre_lang The translated name of the competition.
#' @param entidades_df_lang The dataframe for translating entity names.
#' @param ancho_ficha_px The calculated width in pixels for each match block.
#' @param path_to_root Relative path to the assets (e.g., '.' for index, '..' for subfolders).
#' @return An htmltools `div` object with the complete component.
crear_bloque_resultados_competicion <- function(comp_info, partidos_jornada_df, comp_nombre_lang, entidades_df_lang, ancho_ficha_px, path_to_root = "..", partidos_proxima_df = NULL, proxima_inicio_ymd = NULL) {
  # Ruta a la p\u00e1gina de MEN\u00da de la competici\u00f3n (para el t\u00edtulo principal)
  ruta_competicion_completa <- file.path(nombres_carpetas_relativos$competiciones, paste0(comp_info$competicion_id, ".html"))

  is_cup_comp <- es_competicion_copa(comp_info$competicion_nombre)
  mapa_claves_ronda_copa <- if (is_cup_comp) {
    partidos_df %>%
      filter(
        competicion_nombre == comp_info$competicion_nombre,
        competicion_temporada == comp_info$competicion_temporada
      ) %>%
      crear_mapa_claves_ronda_copa()
  } else {
    setNames(character(0), character(0))
  }

  # Ruta a la p\u00e1gina de CALENDARIO (Raspored)
  ruta_raspored <- file.path(
    nombres_carpetas_relativos$competiciones,
    paste0(comp_info$competicion_id, "_", nombres_archivos_traducidos$partidos, ".html")
  )

  # Helper to create each individual match block (vertical layout)
  crear_item_partido_vertical <- function(partido) {
    logo_local_src <- get_club_logo_path(partido$local, path_to_root = path_to_root, size = "sm")
    logo_visitante_src <- get_club_logo_path(partido$visitante, path_to_root = path_to_root, size = "sm")

    is_cancelled <- isTRUE(partido$es_cancelado)
    is_official <- isTRUE(partido$es_resultado_oficial)
    is_scheduled <- isTRUE(partido$es_programado)
    has_link <- !is.na(partido$id_partido) && !is_scheduled && (!is_cancelled || is_official)
    ruta_partido_html <- if (has_link) file.path(nombres_carpetas_relativos$partidos, paste0(partido$id_partido, ".html")) else "javascript:void(0)"

    fecha_limpia <- if ("fecha" %in% names(partido) && !is.na(partido$fecha)) trimws(as.character(partido$fecha)) else NA_character_
    if (!is.na(fecha_limpia) && (!nzchar(fecha_limpia) || toupper(fecha_limpia) == "NA")) fecha_limpia <- NA_character_
    fecha_corta <- if (!is.na(fecha_limpia) && grepl("^\\d{2}\\.\\d{2}\\.\\d{4}$", fecha_limpia)) substr(fecha_limpia, 1, 5) else fecha_limpia

    hora_limpia <- if ("hora" %in% names(partido) && !is.na(partido$hora)) trimws(as.character(partido$hora)) else NA_character_
    if (!is.na(hora_limpia) && (hora_limpia == "" || hora_limpia == "00:00" || toupper(hora_limpia) == "NA")) hora_limpia <- NA_character_

    show_score <- has_link && !is.na(partido$goles_local) && !is.na(partido$goles_visitante)
    has_pen <- show_score &&
      ("penales_local" %in% names(partido)) && ("penales_visitante" %in% names(partido)) &&
      !is.na(partido$penales_local) && !is.na(partido$penales_visitante)
    score_suffix <- if (is_official) "*" else ""

    cls_local <- "match-row"
    cls_visit <- "match-row"
    if (show_score) {
      gl_n <- suppressWarnings(as.numeric(partido$goles_local))
      gv_n <- suppressWarnings(as.numeric(partido$goles_visitante))
      if (!is.na(gl_n) && !is.na(gv_n)) {
        if (gl_n > gv_n) {
          cls_local <- "match-row is-winner"
          cls_visit <- "match-row is-loser"
        } else if (gv_n > gl_n) {
          cls_local <- "match-row is-loser"
          cls_visit <- "match-row is-winner"
        } else if (has_pen) {
          pl_n <- suppressWarnings(as.numeric(partido$penales_local))
          pv_n <- suppressWarnings(as.numeric(partido$penales_visitante))
          if (!is.na(pl_n) && !is.na(pv_n) && pl_n != pv_n) {
            if (pl_n > pv_n) {
              cls_local <- "match-row is-winner"
              cls_visit <- "match-row is-loser"
            } else {
              cls_local <- "match-row is-loser"
              cls_visit <- "match-row is-winner"
            }
          }
        }
      }
    }

    score_local_txt <- if (has_pen) paste0(partido$goles_local, " (", partido$penales_local, ")") else as.character(partido$goles_local)
    score_visit_txt <- if (has_pen) paste0(partido$goles_visitante, " (", partido$penales_visitante, ")", score_suffix) else paste0(partido$goles_visitante, score_suffix)

    fila_local <- tags$div(
      class = cls_local,
      tags$div(class = "team-info", tags$img(src = logo_local_src, class = "logo", width = 20L, height = 20L, loading = "lazy", decoding = "async"), tags$span(class = "name", entity_name_spans(partido$local))),
      if (show_score) tags$span(class = "score", score_local_txt) else NULL
    )
    fila_visitante <- tags$div(
      class = cls_visit,
      tags$div(class = "team-info", tags$img(src = logo_visitante_src, class = "logo", width = 20L, height = 20L, loading = "lazy", decoding = "async"), tags$span(class = "name", entity_name_spans(partido$visitante))),
      if (show_score) tags$span(class = "score", score_visit_txt) else NULL
    )

    round_label <- if (is_cup_comp) {
      clave_jornada_copa <- unname(mapa_claves_ronda_copa[str_squish(as.character(partido$jornada))])
      etiqueta_jornada_por_clave(clave_jornada_copa, partido$jornada)
    } else {
      tagList(t_html("round_prefix_short"), " ", partido$jornada)
    }

    round_meta <- if (is_scheduled && !is.na(fecha_corta)) {
      if (!is.na(hora_limpia)) tagList(round_label, " \u00b7 ", fecha_corta, " \u00b7 ", hora_limpia) else tagList(round_label, " \u00b7 ", fecha_corta)
    } else if (!is.na(fecha_corta)) {
      tagList(round_label, " \u00b7 ", fecha_corta)
    } else {
      round_label
    }

    card_tag <- if (has_link) tags$a else tags$div
    card_tag(
      class = case_when(
        is_cancelled && !is_official ~ "match-block cancelled",
        is_scheduled ~ "match-block scheduled",
        is.na(partido$id_partido) ~ "match-block placeholder",
        TRUE ~ "match-block"
      ),
      href = if (has_link) ruta_partido_html else NULL,
      style = paste0("width: ", ancho_ficha_px, "px;"),
      tags$div(class = "match-round", round_meta),
      tags$div(
        class = "match-content",
        fila_local,
        if (is_cancelled && !is_official) {
          tags$span(class = "score-separator-cancelled", t_html("match_cancelled"))
        } else if (is_scheduled || is.na(partido$id_partido) || is.na(partido$goles_local) || is.na(partido$goles_visitante)) {
          tags$span(class = "score-separator-scheduled", "vs")
        } else {
          tags$span(class = "score-separator", "-")
        },
        fila_visitante
      )
    )
  }

  render_carousel <- function(df_matches, panel_name, is_active = TRUE) {
    df_ord <- ordenar_partidos_jornada(df_matches)
    tags$div(
      class = paste("home-results-panel", if (is_active) "active" else ""),
      `data-home-panel` = panel_name,
      tags$div(
        class = "results-carousel-wrap",
        tags$div(
          class = "results-scroll-container",
          tags$div(
            class = "results-row",
            map(seq_len(nrow(df_ord)), ~ crear_item_partido_vertical(df_ord[.x, ]))
          )
        )
      )
    )
  }

  has_latest <- !is.null(partidos_jornada_df) && is.data.frame(partidos_jornada_df) && nrow(partidos_jornada_df) > 0L
  has_next <- !is.null(partidos_proxima_df) && is.data.frame(partidos_proxima_df) && nrow(partidos_proxima_df) > 0L
  if (!has_latest && !has_next) return(NULL)

  toggle_el <- if (has_latest && has_next) {
    tags$div(
      class = "segmented-control home-round-toggle",
      role = "group",
      tags$button(type = "button", class = "seg-btn active", `data-home-target` = "latest", t_html("latest_results_title")),
      tags$button(type = "button", class = "seg-btn", `data-home-target` = "next", t_html("next_round_title"))
    )
  } else {
    NULL
  }

  carousel_nav_el <- tags$div(
    class = "results-carousel-nav",
    tags$button(type = "button", class = "results-scroll-btn results-scroll-prev", `aria-label` = "Anterior", HTML("&#8249;")),
    tags$button(type = "button", class = "results-scroll-btn results-scroll-next", `aria-label` = "Siguiente", HTML("&#8250;"))
  )

  # Main block structure
  tags$div(
    class = "competition-results-block",
    `data-next-start-ymd` = if (has_next && !is.null(proxima_inicio_ymd) && !is.na(proxima_inicio_ymd)) as.character(proxima_inicio_ymd) else NULL,
    tags$div(
      class = "results-header",
      tags$a(
        href = ruta_competicion_completa, class = "competition-title-link",
        tags$h2(class = "competition-title", comp_name_spans(comp_info))
      ),
      tags$div(
        class = "results-header-actions",
        toggle_el,
        carousel_nav_el,
        tags$a(href = ruta_raspored, class = "results-link", tagList(t_html("all_results_link"), " >"))
      )
    ),
    tags$hr(class = "separator"),
    if (has_latest) render_carousel(partidos_jornada_df, "latest", is_active = TRUE) else NULL,
    if (has_next) render_carousel(partidos_proxima_df, "next", is_active = !has_latest) else NULL
  )
}


#' @title Map a classification style rule (key or hex) to a semantic CSS class.
#' @param texto_key Translation key from classification_styles.txt.
#' @param color Hex color fallback from classification_styles.txt.
#' @return CSS class name ("zone-ucl", "zone-playoff", "zone-relegation") or NULL.
obtener_clase_zona_clasificacion <- function(texto_key = NULL, color = NULL) {
  k <- if (!is.null(texto_key) && length(texto_key) > 0 && !is.na(texto_key[1])) trimws(as.character(texto_key[1])) else ""
  c_hex <- if (!is.null(color) && length(color) > 0 && !is.na(color[1])) toupper(trimws(as.character(color[1]))) else ""
  if (k %in% c("legend_champions_league", "legend_direct_promotion", "legend_promotion") || c_hex == "#008000") {
    return("zone-ucl")
  }
  if (k %in% c("legend_relegation_playoff", "legend_promotion_playoff") || c_hex == "#D4AF37") {
    return("zone-playoff")
  }
  if (k == "legend_direct_relegation" || c_hex == "#FF0000") {
    return("zone-relegation")
  }
  NULL
}

#' @title Create a simplified mini-standings table with a clickable header.
#' @description Generates a container with a clickable competition title and a compact HTML table.
#' @param comp_info A row from `competiciones_unicas_df`.
#' @param stats_clasificacion_por_comp_df Master standings data.
#' @param entidades_df_lang Translated entity names.
#' @param abreviaturas_lang_df Abbreviation data for the current language.
#' @param estilos_data Standings color styles data.
#' @param comp_nombre_lang The translated name of the competition for the header.
#' @param path_to_root Relative path to the assets.
#' @return An htmltools `div` object for the entire column (header + table).
crear_tabla_clasificacion_portada <- function(comp_info, stats_clasificacion_por_comp_df, entidades_df_lang, abreviaturas_lang_df, estilos_data, comp_nombre_lang, path_to_root = "..") {
  clasificacion_comp <- stats_clasificacion_por_comp_df %>%
    filter(competicion_id == comp_info$competicion_id)

  if (nrow(clasificacion_comp) == 0) {
    return(NULL)
  }

  clasificacion_final_df <- clasificacion_comp %>%
    left_join(entidades_df_lang, by = c("team" = "original_name"))

  # Do not join the full abbreviations table here because it contains
  # multiple language rows per team, which would duplicate each standing row.
  # Abbreviations are rendered per-language later in the table body.
  abreviaturas_norm_df <- if (!is.null(abreviaturas_lang_df) && nrow(abreviaturas_lang_df) > 0) {
    abreviaturas_lang_df %>%
      mutate(lang = str_remove(as.character(lang), "^abbr_"))
  } else {
    NULL
  }

  clave_estilo_comp <- paste(comp_info$competicion_nombre, comp_info$competicion_temporada)
  estilos_comp <- estilos_data[[clave_estilo_comp]]

  # \u00a1NUEVO! Ruta a la p\u00e1gina de la TABLA COMPLETA de la competici\u00f3n.
  ruta_tabla_completa <- file.path(
    nombres_carpetas_relativos$competiciones,
    paste0(comp_info$competicion_id, "_", nombres_archivos_traducidos$clasificacion, ".html")
  )

  # El contenedor principal ahora incluye el t\u00edtulo y la tabla.
  tags$div(
    class = "mini-standings-container",
    # \u00a1NUEVO! T\u00edtulo clicable de la competici\u00f3n.
    tags$a(
      href = ruta_tabla_completa, class = "mini-standings-title-link",
      tags$h4(class = "mini-standings-title", comp_name_spans(comp_info))
    ),

    # La tabla existente, sin cambios.
    tags$table(
      class = "mini-standings-table",
      tags$thead(tags$tr(
        tags$th(t_html("mini_standings_pos")),
        tags$th(t_html("mini_standings_team"), colspan = "2"),
        tags$th(t_html("mini_standings_p")),
        tags$th(t_html("mini_standings_pts"))
      )),
      tags$tbody(
        map(1:nrow(clasificacion_final_df), function(i) {
          fila <- clasificacion_final_df[i, ]
          logo_src <- get_club_logo_path(fila$team, path_to_root = path_to_root, size = "sm")

          clase_zona <- NULL
          estilo_borde <- NULL
          if (!is.null(estilos_comp)) {
            regla_match <- estilos_comp$reglas %>% filter(puesto == fila$Pos)
            if (nrow(regla_match) > 0) {
              clase_zona <- obtener_clase_zona_clasificacion(regla_match[1, "texto_key"], regla_match[1, "color"])
              if (is.null(clase_zona)) {
                estilo_borde <- paste0("border-left: 3px solid ", regla_match[1, "color"], ";")
              }
            }
          }

          club_slug_mini <- generar_slug_club(fila$team)
          club_href_mini <- file.path(nombres_carpetas_relativos$timovi, paste0(club_slug_mini, ".html"))
          club_title_mini <- get_entity_name(fila$team, "mk")

          tags$tr(
            class = "clickable-row",
            `data-href` = club_href_mini,
            tags$td(style = estilo_borde, class = paste(c("pos-cell", clase_zona), collapse = " "), fila$Pos),
            tags$td(class = "logo-cell", tags$img(class = "mini-logo", src = logo_src, width = 16L, height = 16L, loading = "lazy", decoding = "async")),
            tags$td(
              class = "abbr-cell",
              tags$a(
                href = club_href_mini,
                class = "mini-standings-club-link",
                title = club_title_mini,
                tagList(lapply(IDIOMAS_SOPORTADOS, function(l) {
                  abbr <- if (!is.null(abreviaturas_norm_df) && nrow(abreviaturas_norm_df) > 0) {
                    abreviaturas_norm_df %>%
                      filter(original_mk == fila$team, lang == l) %>%
                      pull(abbreviation) %>%
                      first()
                  } else {
                    NULL
                  }
                  if (is.null(abbr) || is.na(abbr)) {
                    abbr <- toupper(substr(get_entity_name(fila$team, l), 1, 3))
                  }
                  tags$span(class = paste0("lang-", l), abbr)
                }))
              )
            ),
            tags$td(class = "pj-cell", fila$P),
            tags$td(class = "pts-cell", fila$Pts)
          )
        })
      )
    )
  )
}


# ============================================================================ #
# ==                      PASSWORD PROTECTION SWITCH                        == #
# ============================================================================ #
# Change to TRUE to generate the website with an access password.
# Change to FALSE to generate a public-access website with no password.
PROTEGER_CON_CONTRASENA <- FALSE
# ============================================================================ #

### 8.5. Language and Translation Management

# 8.5.1. Load translations from an external file.
ruta_traducciones <- "translations.txt"
textos <- list()
IDIOMAS_SOPORTADOS <- character(0)

if (!file.exists(ruta_traducciones)) {
  warning("The 'translations.txt' file was not found. Multilanguage functionality will be limited.")
} else {
  tryCatch(
    {
      # 8.5.2. Read the CSV file ensuring UTF-8 encoding.
      traducciones_df <- read.csv(ruta_traducciones, stringsAsFactors = FALSE, encoding = "UTF-8")

      # 8.5.3. Supported languages are the column names, except the first ('key').
      IDIOMAS_SOPORTADOS <- names(traducciones_df)[-1]

      # 8.5.4. Transform the dataframe from wide to long format.
      traducciones_long_df <- traducciones_df %>%
        pivot_longer(
          cols = -key,
          names_to = "lang",
          values_to = "translation"
        )

      # 8.5.5. Create the nested list `textos` from the long dataframe.
      textos <- traducciones_long_df %>%
        split(.$lang) %>%
        map(~ setNames(as.list(.$translation), .$key))

      message(paste("Translations loaded successfully for languages:", paste(IDIOMAS_SOPORTADOS, collapse = ", ")))
    },
    error = function(e) {
      warning(paste("Error reading or processing the translations file:", e$message))
    }
  )
}

# 8.5.6. If no languages were loaded, set a minimal fallback so the script doesn't fail.
if (length(IDIOMAS_SOPORTADOS) == 0) {
  IDIOMAS_SOPORTADOS <- c("mk") # 8.5.7. Default language.
}

# 8.5.8. Global variable for the current language and helper function for translations.
# 8.5.9. This will be set inside the main generation loop.
idioma_actual <- IDIOMAS_SOPORTADOS[1]

#' @title Helper function to get translated text.
#' @description Accesses the 'textos' dictionary and returns the string for the
#' current language. If a key doesn't exist for a language, it returns the key
#' itself as a fallback.
#' @param key The key of the text string to translate.
#' @return The translated string.
t <- function(key) {
  if (is.null(key) || is.na(key) || !is.character(key) || length(key) != 1) {
    warning("Invalid translation key: NA or non-scalar, returning empty string.")
    return("")
  }

  if (!exists("textos") || is.null(textos) || length(textos) == 0 || !is.list(textos)) {
    warning("Translation dictionary 'textos' is missing or invalid.")
    return(key)
  }

  if (!idioma_actual %in% names(textos) || is.null(textos[[idioma_actual]]) || !is.list(textos[[idioma_actual]])) {
    warning(paste("Current language not available in textos:", idioma_actual))
    if (IDIOMAS_SOPORTADOS[1] %in% names(textos) && !is.null(textos[[IDIOMAS_SOPORTADOS[1]]])) {
      traduccion_fallback <- textos[[IDIOMAS_SOPORTADOS[1]]][[key]]
      return(ifelse(is.null(traduccion_fallback), key, traduccion_fallback))
    }
    return(key)
  }

  traduccion <- textos[[idioma_actual]][[key]]
  if (is.null(traduccion)) {
    traduccion_fallback <- NULL
    if (IDIOMAS_SOPORTADOS[1] %in% names(textos) && !is.null(textos[[IDIOMAS_SOPORTADOS[1]]])) {
      traduccion_fallback <- textos[[IDIOMAS_SOPORTADOS[1]]][[key]]
    }
    if (is.null(traduccion_fallback)) {
      warning(paste("Translation key not found in any language:", key))
      return(key)
    }
    return(traduccion_fallback)
  }
  return(traduccion)
}

#' @title Render compact multi-language spans, collapsing identical Latin variants.
#' @description Emits a single `.lang-lat` span when sq, es and en share the exact same
#'   text, cutting redundant DOM nodes and HTML size roughly in half for proper names.
#' @param vals_by_lang Named list/character vector keyed by language codes.
#' @param is_html If TRUE, wraps values in `htmltools::HTML()`.
#' @return An htmltools tagList.
render_multilang_spans <- function(vals_by_lang, is_html = FALSE) {
  lat_langs <- setdiff(IDIOMAS_SOPORTADOS, "mk")
  if ("mk" %in% names(vals_by_lang) && length(lat_langs) >= 2L && all(lat_langs %in% names(vals_by_lang))) {
    lat_vals <- vapply(lat_langs, function(l) as.character(vals_by_lang[[l]] %||% ""), character(1))
    if (length(unique(lat_vals)) == 1L) {
      mk_txt <- as.character(vals_by_lang[["mk"]] %||% "")
      lat_txt <- lat_vals[[1]]
      return(tagList(
        tags$span(class = "lang-mk", if (is_html) HTML(mk_txt) else mk_txt),
        tags$span(class = "lang-lat", if (is_html) HTML(lat_txt) else lat_txt)
      ))
    }
  }
  tagList(
    lapply(IDIOMAS_SOPORTADOS, function(lang) {
      txt <- as.character(vals_by_lang[[lang]] %||% "")
      tags$span(class = paste0("lang-", lang), if (is_html) HTML(txt) else txt)
    })
  )
}

#' @title Generate multi-language HTML spans for a UI translation key.
#' @description For each supported language, outputs a <span class="lang-XX">text</span>
#'   (or a shared <span class="lang-lat"> when Latin translations match).
#' @param key The translation key.
#' @return An htmltools tagList.
t_html <- function(key) {
  vals <- setNames(lapply(IDIOMAS_SOPORTADOS, function(lang) {
    texto <- textos[[lang]][[key]]
    if (is.null(texto)) key else texto
  }), IDIOMAS_SOPORTADOS)
  render_multilang_spans(vals, is_html = TRUE)
}

#' @title Generate multi-language HTML spans for an entity name.
#' @description Looks up the translated name from entidades_maestro_df for each language.
#' @param original_name_mk The original Macedonian name of the entity.
#' @return An htmltools tagList.
entity_name_spans <- function(original_name_mk) {
  if (length(original_name_mk) > 1) original_name_mk <- original_name_mk[1]
  idx <- match(original_name_mk, entidades_maestro_df$original_name)
  if (is.na(idx) && !is.null(original_name_mk) && length(original_name_mk) > 0 && !isTRUE(is.na(original_name_mk))) {
    norm_input <- tolower(str_squish(str_replace_all(as.character(original_name_mk), "\u00A0", " ")))
    normalized_names <- tolower(str_squish(str_replace_all(as.character(entidades_maestro_df$original_name), "\u00A0", " ")))
    idx <- match(norm_input, normalized_names)
  }
  vals <- setNames(lapply(IDIOMAS_SOPORTADOS, function(lang) {
    col <- paste0("translated_name_", lang)
    candidate <- if (!is.na(idx) && col %in% names(entidades_maestro_df)) entidades_maestro_df[[col]][idx] else NA_character_
    if (!is.null(candidate) && !is.na(candidate) && nzchar(as.character(candidate))) as.character(candidate) else as.character(original_name_mk)
  }), IDIOMAS_SOPORTADOS)
  render_multilang_spans(vals, is_html = FALSE)
}

#' @title Generate multi-language HTML spans for a player name.
#' @description Looks up the player name from jugadoras_stats_df for each language.
#' @param player_id The player ID.
#' @return An htmltools tagList.
player_name_spans <- function(player_id) {
  target_id <- as.character(unlist(player_id)[1])
  idx <- match(target_id, jugadoras_stats_df$id)
  vals <- setNames(lapply(IDIOMAS_SOPORTADOS, function(lang) {
    col <- paste0("PlayerName_", lang)
    nombre <- if (!is.na(idx) && col %in% names(jugadoras_stats_df)) jugadoras_stats_df[[col]][idx] else NA
    if (is.null(nombre) || is.na(nombre)) target_id else as.character(nombre)
  }), IDIOMAS_SOPORTADOS)
  render_multilang_spans(vals, is_html = FALSE)
}

#' @title Generate multi-language HTML spans for a player name (vectorized lookup from df row).
#' @description Given a row from jugadoras_stats_df, generates compact multi-lang spans.
#' @param jugadora_row A single-row dataframe with PlayerName_XX columns.
#' @return An htmltools tagList.
player_name_spans_from_row <- function(jugadora_row) {
  if (is.null(jugadora_row) || nrow(jugadora_row) == 0) {
    jugadora_row <- tibble(id = NA_character_)
  }

  id_fallback <- if ("id" %in% names(jugadora_row) && nrow(jugadora_row) > 0) {
    as.character(jugadora_row[["id"]][1])
  } else {
    NA_character_
  }
  id_fallback <- if (!is.na(id_fallback)) str_squish(id_fallback) else NA_character_

  vals <- setNames(lapply(IDIOMAS_SOPORTADOS, function(lang) {
    col <- paste0("PlayerName_", lang)
    nombre <- if (col %in% names(jugadora_row) && nrow(jugadora_row) > 0) {
      as.character(jugadora_row[[col]][1])
    } else {
      NA_character_
    }
    if (length(nombre) == 0) nombre <- NA_character_
    nombre <- if (!is.na(nombre)) str_squish(nombre) else NA_character_
    if (is.na(nombre) || !nzchar(nombre) || tolower(nombre) == "na") {
      if (!is.na(id_fallback) && nzchar(id_fallback)) id_fallback else "???"
    } else {
      nombre
    }
  }), IDIOMAS_SOPORTADOS)
  render_multilang_spans(vals, is_html = FALSE)
}

#' @title Generate multi-language HTML spans for a competition name.
#' @description Uses competiciones_unicas_df columns nombre_completo_XX.
#' @param comp_row A single-row dataframe from competiciones_unicas_df.
#' @param season_override Optional replacement for the season string (e.g., '24/25' instead of '25/26').
#' @return An htmltools tagList.
comp_name_spans <- function(comp_row, season_override = NULL) {
  comp_name_base <- if ("competicion_nombre" %in% names(comp_row)) comp_row[["competicion_nombre"]][1] else "???"
  curr_season <- if ("competicion_temporada" %in% names(comp_row)) comp_row[["competicion_temporada"]][1] else ""
  vals <- setNames(lapply(IDIOMAS_SOPORTADOS, function(lang) {
    col <- paste0("nombre_completo_", lang)
    nombre <- if (col %in% names(comp_row)) comp_row[[col]][1] else NA
    if (is.null(nombre) || (length(nombre) == 1 && is.na(nombre))) nombre <- comp_name_base
    if (!is.null(season_override) && !is.na(curr_season) && curr_season != "") {
      nombre <- stringr::str_replace(nombre, curr_season, season_override)
    }
    as.character(nombre)
  }), IDIOMAS_SOPORTADOS)
  render_multilang_spans(vals, is_html = FALSE)
}


#' @title Generate multi-language spans for a competition category label (e.g. "Youth (U19)").
#' @description Combines a category base name with an age prefix and age value across all languages.
#' @param current_cat The category name in Macedonian (e.g. "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438").
#' @param current_max_age The age value (e.g. 19).
#' @return An htmltools tagList with one span per language.
category_label_spans <- function(current_cat, current_max_age) {
  cat_key <- case_when(
    current_cat == "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438" ~ "nav.mladinci_cat_base",
    current_cat == "\u041a\u0430\u0434\u0435\u0442\u0438" ~ "nav.kadeti_cat_base",
    current_cat == "\u041f\u0438\u043e\u043d\u0435\u0440\u0438" ~ "nav.pioneri_cat_base",
    current_cat == "\u041c\u043b\u0430\u0434\u0438 \u041f\u0438\u043e\u043d\u0435\u0440\u0438" ~ "nav.ppioneri_cat_base",
    current_cat == "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430" ~ "nav.pomali_petlinja_cat_base",
    current_cat == "\u041f\u0435\u0442\u043b\u0438\u045a\u0430" ~ "nav.petlinja_cat_base",
    current_cat == "\u0414\u0435\u0442\u0441\u043a\u0430 \u043b\u0438\u0433\u0430" ~ "nav.detski_cat_base",
    TRUE ~ NA_character_
  )

  tagList(
    lapply(IDIOMAS_SOPORTADOS, function(lang) {
      cat_name_lang <- if (!is.na(cat_key)) textos[[lang]][[cat_key]] %||% current_cat else current_cat
      prefix_lang <- textos[[lang]][["nav.sub_prefix"]] %||% "U"
      tags$span(class = paste0("lang-", lang), paste0(cat_name_lang, " (", prefix_lang, current_max_age, ")"))
    })
  )
}

#' @title Get the entity name for a specific language.
#' @description Simple lookup from entidades_maestro_df for a given language.
#' @param original_name_mk The Macedonian entity name.
#' @param lang Language code.
#' @return A single string with the translated name.
get_entity_name <- function(original_name_mk, lang) {
  col <- paste0("translated_name_", lang)
  nombre <- entidades_maestro_df[[col]][entidades_maestro_df$original_name == original_name_mk]
  if (length(nombre) == 0 || is.na(nombre[1])) {
    return(original_name_mk)
  }
  return(nombre[1])
}

### 8.6. Path Definitions, Build Timestamp and Multilingual Directory Creation

# 8.6.00. Canonical build timestamp (base R, Europe/Skopje CET/CEST)
BUILD_TIMESTAMP_POSIX <- Sys.time()
BUILD_TIMESTAMP_ISO   <- format(BUILD_TIMESTAMP_POSIX, tz = "UTC", format = "%Y-%m-%dT%H:%M:%SZ")
BUILD_TIMESTAMP_MK    <- format(BUILD_TIMESTAMP_POSIX, tz = "Europe/Skopje", format = "%Y-%m-%d \u00b7 %H:%M %Z")

# 8.6.0. CDN base URL for logos (served via jsDelivr from GitHub).
CDN_LOGOS_URL <- "https://cdn.jsdelivr.net/gh/MarcosMarinM/zfudbalmk@main/Logos/"
if (!exists("USE_LOGO_THUMBNAILS", inherits = FALSE)) {
  USE_LOGO_THUMBNAILS <- TRUE
}
LOGOS_EXISTENTES_SLUGS <- character(0)
LOGOS_64_EXISTENTES <- character(0)

# 8.6.1. Define base folder and file names.
# 8.6.2. Names are defined in Macedonian to maintain internal consistency.
# 8.6.3. These will be the folder names INSIDE each language directory.
nombres_carpetas_relativos <- list(
  assets = "assets",
  competiciones = "natprevaruvanja",
  partidos = "natprevari",
  jugadoras = "igracki",
  timovi = "timovi",
  arbitros = "sudii",
  estadios = "stadioni",
  staff = "staff",
  logos = "logos"
)

nombres_archivos_traducidos <- list(
  partidos = "raspored",
  clasificacion = "tabela",
  goleadoras = "strelci",
  sanciones = "disciplinska",
  archive = "arhiva",
  records = "rekordi",
  about = "za-proektot",
  players = "fudbalerki",
  teams = "klubovi"
)

# 8.6.4. Create the directory structure.
# 8.6.5. Root directory for the entire website output.
RUTA_SALIDA_RAIZ <- "docs"
dir.create(RUTA_SALIDA_RAIZ, showWarnings = FALSE, recursive = TRUE)

# 8.6.6. Directory for shared assets (CSS, JS, Logos).
RUTA_ASSETS_COMPARTIDOS <- file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$assets)
RUTA_LOGOS_DESTINO <- file.path(RUTA_ASSETS_COMPARTIDOS, nombres_carpetas_relativos$logos)
dir.create(RUTA_ASSETS_COMPARTIDOS, showWarnings = FALSE, recursive = TRUE)
dir.create(RUTA_LOGOS_DESTINO, showWarnings = FALSE, recursive = TRUE)

# 8.6.7. Create the FLAT folder structure (no per-language subfolders).
# In the client-side i18n architecture, all HTML lives directly in docs/.
walk(
  nombres_carpetas_relativos[c("competiciones", "partidos", "jugadoras", "timovi", "arbitros", "estadios", "staff")],
  ~ dir.create(file.path(RUTA_SALIDA_RAIZ, .x), showWarnings = FALSE, recursive = TRUE)
)
message("Flat directory structure created in: ", RUTA_SALIDA_RAIZ)

# 8.6.8. Clean up legacy unused translations.json if present (i18n runs via CSS spans and embedded dicts).
translations_json_path <- file.path(RUTA_ASSETS_COMPARTIDOS, "translations.json")
if (file.exists(translations_json_path)) {
  unlink(translations_json_path, force = TRUE)
}

# 8.6.9. Copy shared assets (Logos) and index existing thumbnails in memory.
copiar_logos_compartidos <- function() {
  ruta_logos_fuente <- "Logos"

  if (!dir.exists(ruta_logos_fuente)) {
    warning("The logos folder was not found. Logos will not be copied.")
    return(invisible(NULL))
  }

  archivos_logo_fuente <- list.files(ruta_logos_fuente, pattern = "\\.webp$", full.names = TRUE)
  if (length(archivos_logo_fuente) == 0) {
    warning("The logos folder exists but contains no .webp files.")
    return(invisible(NULL))
  }

  # Remove stale exports so slug changes are reflected immediately.
  archivos_logo_destino <- list.files(RUTA_LOGOS_DESTINO, pattern = "\\.webp$", full.names = TRUE)
  if (length(archivos_logo_destino) > 0) {
    unlink(archivos_logo_destino, force = TRUE)
  }

  slugs_copiados <- character(length(archivos_logo_fuente))
  for (i in seq_along(archivos_logo_fuente)) {
    ruta_completa_fuente <- archivos_logo_fuente[i]
    nombre_archivo_original <- basename(ruta_completa_fuente)

    nombre_archivo_destino <- if (tolower(nombre_archivo_original) == "nologo.webp") {
      "NOLOGO.webp"
    } else {
      nombre_base_sin_ext <- tools::file_path_sans_ext(nombre_archivo_original)
      paste0(generar_id_seguro(nombre_base_sin_ext), ".webp")
    }

    ruta_completa_destino <- file.path(RUTA_LOGOS_DESTINO, nombre_archivo_destino)
    file.copy(from = ruta_completa_fuente, to = ruta_completa_destino, overwrite = TRUE)
    slugs_copiados[i] <- nombre_archivo_destino
  }
  LOGOS_EXISTENTES_SLUGS <<- unique(slugs_copiados)
  ruta_logos_64 <- file.path(ruta_logos_fuente, "64")
  LOGOS_64_EXISTENTES <<- if (dir.exists(ruta_logos_64)) {
    basename(list.files(ruta_logos_64, pattern = "\\.webp$", full.names = TRUE))
  } else {
    character(0)
  }

  message(paste(length(archivos_logo_fuente), " logos copied to the shared assets folder: ", RUTA_LOGOS_DESTINO))
  if (!file.exists(file.path(ruta_logos_fuente, "NOLOGO.webp"))) {
    warning("WARNING: The placeholder logo 'NOLOGO.webp' was not found.")
  }

  invisible(NULL)
}

copiar_logos_compartidos()
