#### 13. HTML PAGE GENERATION (OPTIMIZED ARCHITECTURE) ####

if (hubo_cambios) {
  # Garantizar la existencia de club_continuity_df como símbolo global para workers multisession
  if (!exists("club_continuity_df", inherits = TRUE)) {
    club_continuity_df <- NULL
  }

  # --- Parallelization and progress bar setup ---
  n_workers <- min(4, max(1, parallel::detectCores() - 1))
  plan(multisession, workers = n_workers)
  handlers(handler_cli(
    format = "{cli::pb_spin} [{cli::pb_current}/{cli::pb_total}] {cli::pb_bar} {cli::pb_percent} | ETA: {cli::pb_eta}"
  ))
  pkgs_paralelos <- c("htmltools", "dplyr", "purrr", "stringr", "rlang", "jsonlite", "tidyr")
  message(sprintf("   > Parallelization enabled with %d workers.", n_workers))

  # ============================================================================ #
  # ==      MAIN GENERATION LOOP: Iterates over each language and builds the site      ==
  # ============================================================================ #
  nombres_archivos_mk <- nombres_archivos_traducidos

  render_team_names <- function(team_names_mk, path_to_root = "..") {
    team_names_mk <- as.character(team_names_mk)
    if (length(team_names_mk) == 0 || is.na(team_names_mk) || team_names_mk == "") {
      return(tagList(NULL))
    }
    teams_mk_list <- str_split(team_names_mk, "\\s*(?:/|;)\\s*")
    if (length(teams_mk_list) == 0) {
      return(tagList(NULL))
    }
    teams_mk <- teams_mk_list[[1]]
    if (is.null(teams_mk) || length(teams_mk) == 0) {
      return(tagList(NULL))
    }
    teams_mk <- teams_mk[teams_mk != ""]
    if (length(teams_mk) == 0) {
      return(tagList(NULL))
    }
    tagList(
      map(seq_along(teams_mk), function(i) {
        team_name_mk <- teams_mk[i]
        team_element <- tags$span(
          class = "team-cell",
          get_logo_tag(team_name_mk, path_to_root = path_to_root),
          tags$a(href = file.path(path_to_root, nombres_carpetas_relativos$timovi, paste0(generar_slug_club(team_name_mk), ".html")), entity_name_spans(team_name_mk))
        )
        if (i < length(teams_mk)) {
          tagList(team_element, tags$br())
        } else {
          team_element
        }
      })
    )
  }

  render_team_names_text <- function(teams_mk) {
    if (is.null(teams_mk) || length(teams_mk) == 0) return("")
    teams_mk <- unlist(strsplit(as.character(teams_mk), ";|/"))
    teams_mk <- trimws(teams_mk)
    teams_mk <- teams_mk[teams_mk != ""]
    if (length(teams_mk) == 0) {
      return(tagList(NULL))
    }
    tagList(
      map(seq_along(teams_mk), function(i) {
        team_name_mk <- teams_mk[i]
        team_element <- entity_name_spans(team_name_mk)
        if (i < length(teams_mk)) {
          tagList(team_element, tags$br())
        } else {
          team_element
        }
      })
    )
  }

  non_empty_or_na <- function(x) {
    value <- str_squish(as.character(x))
    value[is.na(value) | value == "" | tolower(value) == "na"] <- NA_character_
    value
  }

  build_goal_team_fallback_by_comp <- function() {
    empty_tbl <- tibble(
      competicion_id = character(),
      id = character(),
      TeamNames_fallback = character(),
      LastTeam_fallback = character()
    )

    if (!exists("goles_df_unificado") || is.null(goles_df_unificado) || nrow(goles_df_unificado) == 0) {
      return(empty_tbl)
    }

    team_cols <- c("equipo_jugadora", "equipo_acreditado", "equipo")
    present_team_cols <- team_cols[team_cols %in% names(goles_df_unificado)]
    if (length(present_team_cols) == 0) {
      return(empty_tbl)
    }

    goles_con_comp <- goles_df_unificado %>%
      left_join(
        partidos_df %>% select(id_partido, competicion_nombre, competicion_temporada),
        by = "id_partido"
      ) %>%
      left_join(
        competiciones_unicas_df %>% select(competicion_id, competicion_nombre, competicion_temporada),
        by = c("competicion_nombre", "competicion_temporada")
      ) %>%
      mutate(
        id = non_empty_or_na(id),
        team_candidate = non_empty_or_na(coalesce(!!!rlang::syms(present_team_cols)))
      ) %>%
      filter(!is.na(competicion_id), !is.na(id), !is.na(team_candidate))

    if (exists("mapa_conversiones_df") && !is.null(mapa_conversiones_df) && nrow(mapa_conversiones_df) > 0 && nrow(goles_con_comp) > 0) {
      goles_con_comp <- goles_con_comp %>%
        mutate(
          team_candidate = aplicar_conversiones(team_candidate, mapa_df = mapa_conversiones_df),
          team_candidate = non_empty_or_na(team_candidate)
        ) %>%
        filter(!is.na(team_candidate))
    }

    if (nrow(goles_con_comp) == 0) {
      return(empty_tbl)
    }

    goles_con_comp %>%
      group_by(competicion_id, id) %>%
      summarise(
        TeamNames_fallback = paste(unique(team_candidate), collapse = " / "),
        LastTeam_fallback = dplyr::last(team_candidate),
        .groups = "drop"
      )
  }

  has_translation_key <- function(key) {
    if (is.null(key) || is.na(key) || !nzchar(trimws(key))) {
      return(FALSE)
    }
    any(vapply(IDIOMAS_SOPORTADOS, function(lang_code) {
      if (!lang_code %in% names(textos) || is.null(textos[[lang_code]])) {
        return(FALSE)
      }
      !is.null(textos[[lang_code]][[key]])
    }, logical(1)))
  }

  render_role_label <- function(role_key, role_raw = NA_character_) {
    if (has_translation_key(role_key)) {
      return(t_html(role_key))
    }
    if (!is.null(role_raw) && !is.na(role_raw) && nzchar(trimws(role_raw))) {
      return(role_raw)
    }
    if (!is.null(role_key) && !is.na(role_key) && nzchar(trimws(role_key))) {
      return(role_key)
    }
    ""
  }

  compact_html_whitespace <- function(html_str) {
    if (is.null(html_str) || !nzchar(html_str)) return(html_str)
    m <- gregexpr("(?is)<(script|style|pre|textarea)\\b[^>]*>.*?</\\1>", html_str, perl = TRUE)[[1]]
    clean_chunk <- function(ch) {
      ch <- gsub("(?m)^[ \t]+", "", ch, perl = TRUE)
      gsub("\n{2,}", "\n", ch, perl = TRUE)
    }
    if (length(m) == 1L && m[1] == -1L) {
      return(clean_chunk(html_str))
    }
    lens <- attr(m, "match.length")
    parts <- character(length(m) * 2L + 1L)
    pos <- 1L
    k <- 1L
    n_total <- nchar(html_str)
    for (idx in seq_along(m)) {
      st <- m[idx]
      en <- st + lens[idx] - 1L
      if (st > pos) {
        parts[k] <- clean_chunk(substr(html_str, pos, st - 1L))
        k <- k + 1L
      }
      parts[k] <- substr(html_str, st, en)
      k <- k + 1L
      pos <- en + 1L
    }
    if (pos <= n_total) {
      parts[k] <- clean_chunk(substr(html_str, pos, n_total))
      k <- k + 1L
    }
    paste(parts[seq_len(k - 1L)], collapse = "")
  }

  save_page_html <- function(page, file) {
    # htmltools::renderTags drops <head> when the object is a complete <html>
    # document. Build the HTML manually in that case to preserve CSS/JS links.
    if (inherits(page, "shiny.tag") && identical(page$name, "html")) {
      html_attrs <- ""
      if (length(page$attribs)) {
        html_attrs <- paste0(" ", paste(
          sprintf('%s="%s"', names(page$attribs), vapply(page$attribs, htmltools::htmlEscape, character(1), attribute = TRUE)),
          collapse = " "
        ))
      }

      head_tag <- NULL
      body_tag <- NULL
      for (child in page$children) {
        if (!inherits(child, "shiny.tag")) next
        if (identical(child$name, "head")) head_tag <- child
        if (identical(child$name, "body")) body_tag <- child
      }

      head_html <- ""
      if (!is.null(head_tag) && length(head_tag$children)) {
        head_html <- paste0(
          "<head>\n",
          paste(vapply(head_tag$children, function(x) htmltools::renderTags(x)$html, character(1), USE.NAMES = FALSE), collapse = "\n"),
          "\n</head>\n"
        )
      }

      body_html <- ""
      if (!is.null(body_tag)) {
        body_attrs <- ""
        if (length(body_tag$attribs)) {
          body_attrs <- paste0(" ", paste(
            sprintf('%s="%s"', names(body_tag$attribs), vapply(body_tag$attribs, htmltools::htmlEscape, character(1), attribute = TRUE)),
            collapse = " "
          ))
        }
        body_html <- paste0(
          "<body", body_attrs, ">\n",
          paste(vapply(body_tag$children, function(x) htmltools::renderTags(x)$html, character(1), USE.NAMES = FALSE), collapse = "\n"),
          "\n</body>\n"
        )
      }

      rendered <- paste0("<!DOCTYPE html>\n<html", html_attrs, ">\n", head_html, body_html, "</html>")
    } else {
      rendered <- htmltools::renderTags(page)$html
      if (!grepl("^\\s*<!DOCTYPE\\s+html", rendered, ignore.case = TRUE)) {
        rendered <- paste0("<!DOCTYPE html>\n", rendered)
      }
    }

    rendered <- compact_html_whitespace(rendered)
    writeLines(rendered, con = file, useBytes = TRUE)
  }

  # ============================================================================ #
  # ==      SINGLE-PASS GENERATION: All languages in one set of HTML files      ==
  # ============================================================================ #
  # In the flat SPA architecture, we generate ONE set of pages.
  # Language switching is handled client-side via CSS (lang-XX spans).
  # We set idioma_actual to 'mk' as the base language for R-side t() calls
  # that still exist (e.g., page titles for <title> tag).
  idioma_actual <<- IDIOMAS_SOPORTADOS[1]  # 'mk'
  lang <- idioma_actual
  player_name_col <- paste0("PlayerName_", lang)
  player_name_col_sym <- rlang::sym(player_name_col)
  comp_name_col <- paste0("nombre_completo_", lang)
  comp_name_col_sym <- rlang::sym(comp_name_col)
  entity_name_col <- paste0("translated_name_", lang)
  entity_name_col_sym <- rlang::sym(entity_name_col)

  # Fallback dataframe for legacy code referencing entidades_df_lang
  entidades_df_lang <- entidades_maestro_df %>%
    rename(current_lang_name = !!entity_name_col_sym)

  goal_team_fallback_by_comp <- build_goal_team_fallback_by_comp()

  nombres_archivos_traducidos <- nombres_archivos_mk

  message("\n--- Generating single multi-language site ---")

  # 13.1.1. Prepare language-agnostic data.
  message("   > Preparing data and scripts...")

    # For the SPA architecture, we need all languages available for spans
    jugadoras_lang_df <- jugadoras_stats_df %>%
      select(id, starts_with("PlayerName_")) %>%
      distinct(id, .keep_all = TRUE) %>%
      mutate(PlayerName = !!player_name_col_sym)
    jugadoras_all_lang_df <- jugadoras_lang_df # ALIAS for different script sections

    entidades_all_lang_df <- entidades_maestro_df %>%
      select(original_name, starts_with("translated_name_")) %>%
      distinct(original_name, .keep_all = TRUE) %>%
      mutate(current_lang_name = !!entity_name_col_sym)
    entidades_df_lang_all <- entidades_all_lang_df # ALIAS for different script sections

    # --- Índice de búsqueda compacto v2 (sin spans HTML repetidos, ~85 % más ligero) ---
    coalesce_nz_vec <- function(x, fallback) {
      x_chr <- as.character(x)
      fb_chr <- as.character(fallback)
      bad <- is.na(x_chr) | !nzchar(trimws(x_chr)) | tolower(trimws(x_chr)) == "na"
      ifelse(bad, fb_chr, str_squish(x_chr))
    }

    dedup_norm_terms <- function(mk_v, sq_v, es_v, en_v) {
      n_it <- length(mk_v)
      out <- character(n_it)
      for (idx in seq_len(n_it)) {
        raw_vals <- unique(c(mk_v[idx], sq_v[idx], es_v[idx], en_v[idx]))
        raw_vals <- raw_vals[!is.na(raw_vals) & nzchar(raw_vals)]
        norm_parts <- vapply(raw_vals, generar_terminos_busqueda, character(1), USE.NAMES = FALSE)
        toks <- unlist(strsplit(paste(norm_parts, collapse = " "), "\\s+"), use.names = FALSE)
        toks <- unique(toks[nzchar(toks)])
        out[idx] <- paste(toks, collapse = " ")
      }
      out
    }

    build_compact_search_items <- function(type_code, ids, mk_v, sq_v, es_v, en_v) {
      n_it <- length(ids)
      if (n_it == 0L) return(list())
      mk_c <- coalesce_nz_vec(mk_v, ids)
      sq_c <- coalesce_nz_vec(sq_v, mk_c)
      es_c <- coalesce_nz_vec(es_v, mk_c)
      en_c <- coalesce_nz_vec(en_v, mk_c)
      q_c <- dedup_norm_terms(mk_c, sq_c, es_c, en_c)
      lapply(seq_len(n_it), function(idx) {
        lat_val <- if (sq_c[idx] == es_c[idx] && es_c[idx] == en_c[idx]) {
          sq_c[idx]
        } else {
          list(sq_c[idx], es_c[idx], en_c[idx])
        }
        list(type_code, as.character(ids[idx]), mk_c[idx], lat_val, q_c[idx])
      })
    }

    build_entity_search_items <- function(df_ent, nombres_filtro, type_code) {
      if (length(nombres_filtro) == 0L) return(list())
      sub <- df_ent %>% filter(original_name %in% nombres_filtro)
      if (nrow(sub) == 0L) return(list())
      ids <- vapply(sub$original_name, generar_id_seguro, character(1), USE.NAMES = FALSE)
      build_compact_search_items(
        type_code,
        ids,
        sub$original_name,
        if ("translated_name_sq" %in% names(sub)) sub$translated_name_sq else sub$original_name,
        if ("translated_name_es" %in% names(sub)) sub$translated_name_es else sub$original_name,
        if ("translated_name_en" %in% names(sub)) sub$translated_name_en else sub$original_name
      )
    }

    # --- 1. Jugadoras (Players) ---
    search_items_jugadoras <- if (nrow(jugadoras_lang_df) > 0L) {
      build_compact_search_items(
        "p",
        jugadoras_lang_df$id,
        jugadoras_lang_df$PlayerName_mk,
        if ("PlayerName_sq" %in% names(jugadoras_lang_df)) jugadoras_lang_df$PlayerName_sq else jugadoras_lang_df$PlayerName_mk,
        if ("PlayerName_es" %in% names(jugadoras_lang_df)) jugadoras_lang_df$PlayerName_es else jugadoras_lang_df$PlayerName_mk,
        if ("PlayerName_en" %in% names(jugadoras_lang_df)) jugadoras_lang_df$PlayerName_en else jugadoras_lang_df$PlayerName_mk
      )
    } else {
      list()
    }

    # --- 2. Entidades (Teams, Referees, Stadiums, Staff) ---
    nombres_equipos_canon_all <- unique(resolver_club_canonico(nombres_equipos))
    nombres_equipos_search <- if (exists("team_names_to_skip_mk")) {
      setdiff(nombres_equipos_canon_all, unique(c(team_names_to_skip_mk, resolver_club_canonico(team_names_to_skip_mk))))
    } else {
      nombres_equipos_canon_all
    }
    nombres_arbitros_search <- if (exists("referee_ids_to_skip")) nombres_arbitros[!(generar_id_seguro(nombres_arbitros) %in% referee_ids_to_skip)] else nombres_arbitros
    nombres_estadios_jugados <- if ("es_programado" %in% names(estadios_df)) {
      estadios_df %>% filter(!(es_programado %in% TRUE)) %>% pull(estadio) %>% na.omit() %>% unique()
    } else {
      nombres_estadios
    }
    nombres_estadios_search <- if (exists("stadium_ids_to_skip")) nombres_estadios_jugados[!(generar_id_seguro(nombres_estadios_jugados) %in% stadium_ids_to_skip)] else nombres_estadios_jugados

    search_items_equipos <- build_entity_search_items(entidades_df_lang_all, nombres_equipos_search, "t")
    if (length(search_items_equipos) > 0L && exists("club_continuity_df") && !is.null(club_continuity_df) && nrow(club_continuity_df) > 0L) {
      search_items_equipos <- lapply(search_items_equipos, function(it) {
        aliases_it <- setdiff(obtener_aliases_club(it[[3]]), it[[3]])
        if (length(aliases_it) > 0L) {
          alias_names <- unlist(lapply(aliases_it, function(al) {
            vapply(IDIOMAS_SOPORTADOS, function(l) get_entity_name(al, l), character(1), USE.NAMES = FALSE)
          }), use.names = FALSE)
          alias_names <- unique(alias_names[!is.na(alias_names) & nzchar(alias_names)])
          extra_parts <- vapply(alias_names, generar_terminos_busqueda, character(1), USE.NAMES = FALSE)
          toks <- unique(unlist(strsplit(paste(c(it[[5]], extra_parts), collapse = " "), "\\s+"), use.names = FALSE))
          it[[5]] <- paste(toks[nzchar(toks)], collapse = " ")
        }
        it
      })
    }
    search_items_arbitros <- build_entity_search_items(entidades_df_lang_all, nombres_arbitros_search, "r")
    search_items_estadios <- build_entity_search_items(entidades_df_lang_all, nombres_estadios_search, "s")

    nombres_staff_search <- if (exists("staff_df") && nrow(staff_df) > 0) unique(staff_df$nombre) else character(0)
    if (exists("staff_names_to_skip")) nombres_staff_search <- setdiff(nombres_staff_search, staff_names_to_skip)
    search_items_staff <- build_entity_search_items(entidades_df_lang_all, nombres_staff_search, "f")

    # --- 3. Competiciones ---
    search_items_competiciones <- if (nrow(competiciones_unicas_df) > 0L) {
      build_compact_search_items(
        "c",
        competiciones_unicas_df$competicion_id,
        competiciones_unicas_df$nombre_completo_mk,
        if ("nombre_completo_sq" %in% names(competiciones_unicas_df)) competiciones_unicas_df$nombre_completo_sq else competiciones_unicas_df$nombre_completo_mk,
        if ("nombre_completo_es" %in% names(competiciones_unicas_df)) competiciones_unicas_df$nombre_completo_es else competiciones_unicas_df$nombre_completo_mk,
        if ("nombre_completo_en" %in% names(competiciones_unicas_df)) competiciones_unicas_df$nombre_completo_en else competiciones_unicas_df$nombre_completo_mk
      )
    } else {
      list()
    }

    # --- 4. Unir todo y guardar UNA sola vez ---
    all_search_items <- c(
      search_items_jugadoras,
      search_items_equipos,
      search_items_arbitros,
      search_items_competiciones,
      search_items_estadios,
      search_items_staff
    )
    search_types_map <- list(
      p = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["player_type"]] %||% "Player"), IDIOMAS_SOPORTADOS),
      t = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["team_type"]] %||% "Club"), IDIOMAS_SOPORTADOS),
      r = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["referee_type"]] %||% "Referee"), IDIOMAS_SOPORTADOS),
      c = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["competition_type"]] %||% "Competition"), IDIOMAS_SOPORTADOS),
      s = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["stadium_type"]] %||% "Stadium"), IDIOMAS_SOPORTADOS),
      f = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["staff_type"]] %||% "Staff"), IDIOMAS_SOPORTADOS)
    )

    search_data_json <- toJSON(list(v = 2L, types = search_types_map, items = all_search_items), auto_unbox = TRUE)
    ruta_json_salida <- file.path(RUTA_ASSETS_COMPARTIDOS, "search_data.json")
    writeLines(search_data_json, ruta_json_salida, useBytes = TRUE)
    message("     > Unified compact search index saved to: ", basename(ruta_json_salida))

    # Also write to repo root so the CI workflow can push it to the CDN orphan branch
    writeLines(search_data_json, "search_data.json", useBytes = TRUE)
    message("     > CDN copy saved to repo root: search_data.json")

    if (PROTEGER_CON_CONTRASENA) {
      la_contrasena <- "secreto123"
      message("     > Password protection ENABLED.")
      script_password_lang <- tags$script(HTML(
        sprintf(
          "(function() { var p = '%s'; var s = sessionStorage; var d = document; if (s.getItem('zfudbalmk-password-ok') === p) return; var i; var m = '%s'; while (true) { i = prompt(m, ''); if (i === p) { s.setItem('zfudbalmk-password-ok', i); break; } if (i === null) { d.body.innerHTML = '<div style=\"text-align:center; padding: 50px; font-family: sans-serif;\"><h1>%s</h1><p>%s</p></div>'; throw new Error('Access denied'); } m = '%s'; } })();",
          la_contrasena, t("password_prompt"), t("access_denied_header"), t("access_denied_body"), t("password_wrong")
        )
      ))
    } else {
      message("     > Password protection DISABLED.")
      script_password_lang <- NULL
    }

    # Canonical match subset used across legacy generation blocks.
    # NOTE: Do NOT filter out cancelled/official-result matches here.
    # They need to appear in competition hubs and team schedules.
    valid_partidos_df <- partidos_df %>%
      mutate(
        es_cancelado = if ("es_cancelado" %in% names(.)) coalesce(es_cancelado, FALSE) else FALSE,
        es_programado = if ("es_programado" %in% names(.)) coalesce(as.logical(es_programado), FALSE) else FALSE
      ) %>%
      filter(!is.na(id_partido))

    # Helpers de títulos dinámicos por idioma (<Título> · @zfudbalmk)
    title_map_for_key <- function(key) {
      build_page_titles_map(
        textos[["mk"]][[key]] %||% key,
        textos[["sq"]][[key]] %||% key,
        textos[["es"]][[key]] %||% key,
        textos[["en"]][[key]] %||% key
      )
    }
    title_map_for_comp <- function(comp_row, prefix_key = NULL) {
      get_c <- function(l) {
        col <- paste0("nombre_completo_", l)
        nm <- if (col %in% names(comp_row) && !is.na(comp_row[[col]][1]) && nzchar(comp_row[[col]][1])) as.character(comp_row[[col]][1]) else as.character(comp_row$competicion_nombre[1])
        if (!is.null(prefix_key)) paste0(textos[[l]][[prefix_key]] %||% prefix_key, " - ", nm) else nm
      }
      build_page_titles_map(get_c("mk"), get_c("sq"), get_c("es"), get_c("en"))
    }
    title_map_for_entity <- function(orig_mk) {
      build_page_titles_map(
        get_entity_name(orig_mk, "mk"),
        get_entity_name(orig_mk, "sq"),
        get_entity_name(orig_mk, "es"),
        get_entity_name(orig_mk, "en")
      )
    }
    title_map_for_player <- function(p_row) {
      gp <- function(l) {
        col <- paste0("PlayerName_", l)
        v <- if (col %in% names(p_row) && nrow(p_row) > 0) as.character(p_row[[col]][1]) else NA_character_
        if (is.na(v) || !nzchar(trimws(v))) as.character(p_row$PlayerName_mk[1] %||% p_row$id[1]) else v
      }
      build_page_titles_map(gp("mk"), gp("sq"), gp("es"), gp("en"))
    }

    if (GENERAR_PAGINAS_ESTATICAS) {
    # 13.1.2. Generate Home Page (Portal) with Latest Results, Upcoming Round and Standings.
    message("   > Generating new dynamic index.html...")

    temporada_actual_str <- obtener_temporada_actual()
    hoy_skopje_portada <- as.Date(format(Sys.time(), tz = "Europe/Skopje", format = "%Y-%m-%d"))
    message(paste("     > Current season determined as:", temporada_actual_str))

    competiciones_en_portada_mk <- c(
      "\u041f\u0440\u0432\u0430 \u0416\u0424\u041b",
      "\u0412\u0442\u043e\u0440\u0430 \u0416\u0424\u041b",
      "\u041c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430 \u0416\u0435\u043d\u0441\u043a\u0430 \u0424\u0443\u0434\u0431\u0430\u043b\u0441\u043a\u0430 \u041b\u0438\u0433\u0430",
      "\u041a\u0430\u0434\u0435\u0442\u0441\u043a\u0430 \u0416\u0435\u043d\u0441\u043a\u0430 \u0424\u0443\u0434\u0431\u0430\u043b\u0441\u043a\u0430 \u041b\u0438\u0433\u0430"
    )

    equipos_en_portada_mk <- partidos_df %>%
      filter(competicion_temporada == temporada_actual_str, competicion_nombre %in% competiciones_en_portada_mk) %>%
      distinct(local, visitante) %>%
      pivot_longer(everything(), names_to = NULL, values_to = "equipo") %>%
      distinct(equipo) %>%
      pull(equipo)

    if (length(equipos_en_portada_mk) > 0) {
      nombres_traducidos_all <- entidades_maestro_df %>%
        filter(original_name %in% equipos_en_portada_mk) %>%
        select(starts_with("translated_name_")) %>%
        unlist(use.names = FALSE)
      nombres_traducidos_all <- nombres_traducidos_all[!is.na(nombres_traducidos_all) & nzchar(trimws(nombres_traducidos_all))]
      longitud_max_nombre <- if (length(nombres_traducidos_all) > 0) max(nchar(nombres_traducidos_all), na.rm = TRUE) else 18
      ancho_ficha_calculado_px <- max(210, min(280, round(longitud_max_nombre * 8.2) + 64))
    } else {
      ancho_ficha_calculado_px <- 230
    }
    message(paste("     > Calculated match block width:", ancho_ficha_calculado_px, "px"))

    abreviaturas_actual_lang_df <- if (exists("mapa_abreviaturas_long_df") && !is.null(mapa_abreviaturas_long_df)) {
      mapa_abreviaturas_long_df
    } else {
      tibble(original_mk = character(), lang = character(), abbreviation = character())
    }

    lista_componentes_html <- map(competiciones_en_portada_mk, function(nombre_comp_mk) {
      comp_info <- competiciones_unicas_df %>%
        filter(competicion_nombre == nombre_comp_mk, competicion_temporada == temporada_actual_str)
      if (nrow(comp_info) == 0) {
        return(NULL)
      }

      comp_nombre_actual_lang <- comp_info[[comp_name_col]][1]

      partidos_comp_portada <- partidos_df %>%
        filter(competicion_nombre == nombre_comp_mk, competicion_temporada == temporada_actual_str)
      if (!"es_programado" %in% names(partidos_comp_portada)) partidos_comp_portada$es_programado <- FALSE
      if (!"es_cancelado" %in% names(partidos_comp_portada)) partidos_comp_portada$es_cancelado <- FALSE
      if (!"es_resultado_oficial" %in% names(partidos_comp_portada)) partidos_comp_portada$es_resultado_oficial <- FALSE
      partidos_comp_portada <- partidos_comp_portada %>%
        mutate(
          es_programado = coalesce(as.logical(es_programado), FALSE),
          es_cancelado = coalesce(as.logical(es_cancelado), FALSE),
          es_resultado_oficial = coalesce(as.logical(es_resultado_oficial), FALSE)
        )

      ultima_jornada_jugada_df <- partidos_comp_portada %>%
        filter(
          !is.na(id_partido),
          !is.na(goles_local),
          !(es_cancelado & !es_resultado_oficial),
          !es_programado
        )

      ultima_jornada_num <- NA_real_
      partidos_para_mostrar <- NULL
      if (nrow(ultima_jornada_jugada_df) > 0) {
        ultima_jornada_num <- max(suppressWarnings(as.numeric(ultima_jornada_jugada_df$jornada)), na.rm = TRUE)
        if (!is.infinite(ultima_jornada_num) && !is.na(ultima_jornada_num)) {
          cand_ult <- partidos_comp_portada %>% filter(suppressWarnings(as.numeric(jornada)) == ultima_jornada_num)
          if (nrow(cand_ult) > 0) partidos_para_mostrar <- cand_ult
        }
      }

      # Detectar próxima jornada pendiente (con o sin fechas asignadas) para mostrar el botón en portada;
      # solo se fija proxima_inicio_ymd si ya hay fechas programadas válidas (para autoactivar 1 día antes)
      partidos_proxima <- NULL
      proxima_inicio_ymd <- NULL
      jornadas_ord_port <- ordenar_jornadas(unique(partidos_comp_portada$jornada), descendente = FALSE)
      for (j_cand in jornadas_ord_port) {
        j_num <- suppressWarnings(as.numeric(j_cand))
        if (!is.na(ultima_jornada_num) && !is.na(j_num) && j_num <= ultima_jornada_num) next
        df_j <- partidos_comp_portada %>% filter(as.character(jornada) == as.character(j_cand))
        df_j_pending <- df_j %>%
          filter(
            !(es_cancelado & !es_resultado_oficial),
            es_programado | is.na(id_partido) | is.na(goles_local)
          )
        if (nrow(df_j_pending) == 0L) next
        partidos_proxima <- df_j
        df_j_sched <- df_j_pending %>% filter(es_programado)
        fechas_j <- suppressWarnings(as.Date(trimws(as.character(df_j_sched$fecha)), format = "%d.%m.%Y"))
        fechas_j <- fechas_j[!is.na(fechas_j)]
        if (length(fechas_j) > 0L && max(fechas_j) >= (hoy_skopje_portada - 2L)) {
          proxima_inicio_ymd <- format(min(fechas_j), "%Y-%m-%d")
        }
        break
      }

      bloque_resultados_html <- if (!is.null(partidos_para_mostrar) || !is.null(partidos_proxima)) {
        crear_bloque_resultados_competicion(
          comp_info,
          partidos_para_mostrar,
          comp_nombre_actual_lang,
          entidades_df_lang,
          ancho_ficha_calculado_px,
          path_to_root = ".",
          partidos_proxima_df = partidos_proxima,
          proxima_inicio_ymd = proxima_inicio_ymd
        )
      } else {
        NULL
      }

      tabla_clasificacion_html <- crear_tabla_clasificacion_portada(
        comp_info, stats_clasificacion_por_comp_df, entidades_df_lang,
        abreviaturas_actual_lang_df, estilos_clasificacion_data,
        comp_nombre_lang = comp_nombre_actual_lang, path_to_root = "."
      )

      list(resultados = bloque_resultados_html, clasificacion = tabla_clasificacion_html)
    }) %>% purrr::compact()

    contenido_portal_dinamico <- tagList(
      tags$h3(class = "main-content-title", t_html("latest_results_title")),
      map(lista_componentes_html, "resultados"),
      tags$h3(class = "main-content-title standings-grid-title", t_html("standings_main_title")),
      tags$div(
        class = "standings-grid-container",
        map(lista_componentes_html, "clasificacion")
      )
    )

    pagina_portal_final <- crear_pagina_html(
      contenido_principal = contenido_portal_dinamico,
      titulo_pagina = t("site_title"),
      path_to_assets = ".",
      script_password = script_password_lang,
      current_page_id = "home"
    )
    save_page_html(pagina_portal_final, file = file.path(RUTA_SALIDA_RAIZ, "index.html"))

    # 13.1.2.bis. Generate new static and list pages
    message("   > Generating new list and static pages...")

    # --- GENERATE COMPETITION ARCHIVE PAGE ---
    path_to_archive_page <- file.path(RUTA_SALIDA_RAIZ, paste0(nombres_archivos_traducidos$archive, ".html"))
    message("     > Generating: ", basename(path_to_archive_page))

    competiciones_archivo <- competiciones_unicas_df %>%
      filter(competicion_id != "reprezentacija")

    archive_category_label <- function(cat_key) {
      t_key <- case_when(
        cat_key == "senior"          ~ "category_senior",
        cat_key == "mladinski"       ~ "nav.mladinci_cat_base",
        cat_key == "kadeti"          ~ "nav.kadeti_cat_base",
        cat_key == "pioneri"         ~ "nav.pioneri_cat_base",
        cat_key == "mladi_pioneri"    ~ "nav.ppioneri_cat_base",
        cat_key == "pomali_petlinja" ~ "nav.pomali_petlinja_cat_base",
        cat_key == "petlinja"        ~ "nav.petlinja_cat_base",
        TRUE                         ~ "category_other"
      )
      t_html(t_key)
    }

    competiciones_archivo_raw <- competiciones_archivo %>%
      mutate(
        nombre_sort_ref = coalesce(nombre_completo_mk, competicion_nombre),
        es_baraz = str_detect(competicion_nombre, regex("\\b\u0431\u0430\u0440\u0430\u0436\\b", ignore_case = TRUE)),
        competicion_temporada_show = competicion_temporada,
        temporada_num = as.numeric(str_extract(competicion_temporada_show, "^\\d{2}")),
        nombre_baraz_objetivo = if_else(
          es_baraz,
          str_remove(competicion_nombre, regex("^\\s*\u0431\u0430\u0440\u0430\u0436\\s+\u0437\u0430\\s+", ignore_case = TRUE)) %>%
            str_remove("\\s*\\d{2}/\\d{2}\\s*$") %>%
            str_squish(),
          NA_character_
        ),
        categoria_normalizada = normalizar_categoria_competicion(categoria, competicion_nombre),
        archive_category_key = case_when(
          categoria_normalizada == "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430" ~ "pomali_petlinja",
          categoria_normalizada == "\u041f\u0435\u0442\u043b\u0438\u045a\u0430" ~ "petlinja",
          categoria_normalizada == "\u041c\u043b\u0430\u0434\u0438 \u041f\u0438\u043e\u043d\u0435\u0440\u0438" ~ "mladi_pioneri",
          categoria_normalizada == "\u041f\u0438\u043e\u043d\u0435\u0440\u0438" ~ "pioneri",
          categoria_normalizada == "\u041a\u0430\u0434\u0435\u0442\u0438" ~ "kadeti",
          categoria_normalizada == "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438" ~ "mladinski",
          TRUE ~ "senior"
        ),
        archive_category_order = case_when(
          archive_category_key == "senior" ~ 1,
          archive_category_key == "mladinski" ~ 2,
          archive_category_key == "kadeti" ~ 3,
          archive_category_key == "pioneri" ~ 4,
          archive_category_key == "mladi_pioneri" ~ 5,
          archive_category_key == "petlinja" ~ 6,
          archive_category_key == "pomali_petlinja" ~ 7,
          TRUE ~ 7
        ),
        competicion_order_within_cat = case_when(
          str_detect(nombre_sort_ref, "(?i)\u0421\u0443\u043f\u0435\u0440\u043b\u0438\u0433\u0430") ~ 1,
          str_detect(nombre_sort_ref, "(?i)\u041f\u0440\u0432\u0430") ~ 2,
          str_detect(nombre_sort_ref, "(?i)\u041a\u0443\u043f") & !str_detect(nombre_sort_ref, "(?i)\u041e\u0424\u0421") &
            !str_detect(nombre_sort_ref, "(?i)(\u0435\u043b\u0438\u043c\u0438\u043d\u0430\u0446|\u0435\u043b\u0438\u043c\\.)") ~ 3,
          str_detect(nombre_sort_ref, "(?i)\u041a\u0443\u043f") & !str_detect(nombre_sort_ref, "(?i)\u041e\u0424\u0421") &
            str_detect(nombre_sort_ref, "(?i)(\u0435\u043b\u0438\u043c\u0438\u043d\u0430\u0446|\u0435\u043b\u0438\u043c\\.)") ~ 3.1,
          str_detect(nombre_sort_ref, "(?i)\u0412\u0442\u043e\u0440\u0430") ~ 4,
          str_detect(nombre_sort_ref, "(?i)\u0422\u0440\u0435\u0442\u0430") ~ 5,
          str_detect(nombre_sort_ref, "(?i)\u041e\u0424\u041b") ~ 6,
          str_detect(nombre_sort_ref, "(?i)\u041a\u0443\u043f") & str_detect(nombre_sort_ref, "(?i)\u041e\u0424\u0421") ~ 8,
          TRUE ~ 7
        ),
        competicion_order_effective = case_when(
          es_baraz & str_detect(nombre_baraz_objetivo, "(?i)\u041f\u0440\u0432\u0430") ~ 2.2,
          es_baraz & str_detect(nombre_baraz_objetivo, "(?i)\u041a\u0443\u043f") ~ 3.2,
          es_baraz & str_detect(nombre_baraz_objetivo, "(?i)\u0412\u0442\u043e\u0440\u0430") ~ 4.2,
          es_baraz & str_detect(nombre_baraz_objetivo, "(?i)\u0422\u0440\u0435\u0442\u0430") ~ 5.2,
          es_baraz & str_detect(nombre_baraz_objetivo, "(?i)\u041e\u0424\u041b") ~ 6.2,
          es_baraz ~ competicion_order_within_cat + 0.2,
          TRUE ~ competicion_order_within_cat
        )
      ) %>%
      arrange(desc(temporada_num), archive_category_order, competicion_order_effective, nombre_sort_ref, .locale = "mk")

    if (!exists("cancelled_competition_ids") || is.null(cancelled_competition_ids)) {
      cancelled_competition_ids <- character(0)
    }

    # Calcular campeones y ganadores de play-off (baraž) para el palmarés del archivo
    obtener_campeon_competicion <- function(comp_row) {
      cid <- as.character(comp_row$competicion_id[1])
      cname <- as.character(comp_row$competicion_nombre[1])
      ctemp <- as.character(comp_row$competicion_temporada[1])
      cname_low <- tolower(cname)
      if (is.na(ctemp)) return(NULL)
      if (cid %in% cancelled_competition_ids) return(list(team = NULL, status_key = "archive_abandoned_label"))
      if (str_detect(cname_low, "\u043f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438|\u0435\u043b\u0438\u043c\u0438\u043d\u0430\u0446")) return(NULL)
      p_comp <- partidos_df %>% filter(competicion_nombre == cname, competicion_temporada == ctemp)
      if (nrow(p_comp) == 0L) return(NULL)
      es_prog_v <- if ("es_programado" %in% names(p_comp)) coalesce(as.logical(p_comp$es_programado), FALSE) else rep(FALSE, nrow(p_comp))
      es_canc_v <- if ("es_cancelado" %in% names(p_comp)) coalesce(as.logical(p_comp$es_cancelado), FALSE) else rep(FALSE, nrow(p_comp))
      es_ofic_v <- if ("es_resultado_oficial" %in% names(p_comp)) coalesce(as.logical(p_comp$es_resultado_oficial), FALSE) else rep(FALSE, nrow(p_comp))

      resolver_ganador_partido <- function(r) {
        if (r$goles_local > r$goles_visitante) return(as.character(r$local))
        if (r$goles_visitante > r$goles_local) return(as.character(r$visitante))
        if (!is.na(r$penales_local) && !is.na(r$penales_visitante) && r$penales_local != r$penales_visitante) {
          return(if (r$penales_local > r$penales_visitante) as.character(r$local) else as.character(r$visitante))
        }
        NA_character_
      }

      # Play-offs / Baraž (1 partido o eliminatoria a doble partido entre 2 equipos)
      if (str_detect(cname_low, "\u0431\u0430\u0440\u0430\u0436")) {
        if (any(es_prog_v) || any(is.na(p_comp$id_partido) & !es_canc_v)) return(NULL)
        played <- p_comp[!is.na(p_comp$goles_local) & !is.na(p_comp$goles_visitante) & !es_prog_v & !(es_canc_v & !es_ofic_v), , drop = FALSE]
        if (nrow(played) == 1L) {
          w <- resolver_ganador_partido(played[1, ])
          if (!is.na(w) && nzchar(w)) return(list(team = w, label_key = "archive_winner_label"))
        } else if (nrow(played) == 2L) {
          eqs <- unique(c(as.character(played$local), as.character(played$visitante)))
          if (length(eqs) == 2L) {
            g1 <- sum(ifelse(played$local == eqs[1], played$goles_local, played$goles_visitante), na.rm = TRUE)
            g2 <- sum(ifelse(played$local == eqs[2], played$goles_local, played$goles_visitante), na.rm = TRUE)
            w <- if (g1 > g2) eqs[1] else if (g2 > g1) eqs[2] else resolver_ganador_partido(played[2, ])
            if (!is.na(w) && nzchar(w)) return(list(team = w, label_key = "archive_winner_label"))
          }
        }
        return(NULL)
      }

      if (es_competicion_copa(cname)) {
        mapa_k <- crear_mapa_claves_ronda_copa(p_comp)
        final_rounds <- names(mapa_k)[mapa_k == "cup_round_final"]
        keep_fin <- (str_squish(as.character(p_comp$jornada)) %in% final_rounds | str_detect(tolower(as.character(p_comp$jornada)), "\u0444\u0438\u043d\u0430\u043b|final")) &
          !is.na(p_comp$goles_local) & !is.na(p_comp$goles_visitante) & !es_prog_v & !(es_canc_v & !es_ofic_v)
        fin_m <- p_comp[keep_fin, , drop = FALSE]
        if (nrow(fin_m) == 1L) {
          w <- resolver_ganador_partido(fin_m[1, ])
          if (!is.na(w) && nzchar(w)) return(list(team = w, label_key = "archive_champion_label"))
        }
        return(NULL)
      }

      if (identical(ctemp, temporada_actual_str)) return(NULL)
      if (any(es_prog_v) || any(is.na(p_comp$id_partido) & !es_canc_v)) return(NULL)
      st <- stats_clasificacion_por_comp_df %>% filter(competicion_id == cid) %>% arrange(Pos)
      if (nrow(st) >= 2L) list(team = as.character(st$team[1]), label_key = "archive_champion_label") else NULL
    }

    temporadas_archivo <- competiciones_archivo_raw %>%
      group_by(competicion_temporada_show, temporada_num) %>%
      group_split()
    temporadas_archivo <- temporadas_archivo[order(vapply(temporadas_archivo, function(d) d$temporada_num[1], numeric(1)), decreasing = TRUE)]

    render_archive_comp_list <- function(df_cat) {
      tags$ul(
        class = "archive-comp-list",
        map(seq_len(nrow(df_cat)), function(k) {
          comp <- df_cat[k, ]
          champ_info <- obtener_campeon_competicion(comp)
          champ_el <- if (!is.null(champ_info) && !is.null(champ_info$status_key)) {
            tags$span(class = "archive-status-badge", t_html(champ_info$status_key))
          } else if (!is.null(champ_info) && !is.na(champ_info$team) && nzchar(champ_info$team)) {
            tags$a(
              class = "archive-champ-link",
              href = file.path(nombres_carpetas_relativos$timovi, paste0(generar_slug_club(champ_info$team), ".html")),
              tags$span(class = "archive-champ-label", t_html(champ_info$label_key)),
              get_logo_tag(champ_info$team, path_to_root = ".", css_class = "mini-logo", width = 16L, height = 16L),
              tags$span(class = "archive-champ-name", entity_name_spans(champ_info$team))
            )
          } else {
            NULL
          }

          tags$li(
            class = "archive-comp-item",
            tags$a(
              class = "archive-comp-link",
              href = file.path(nombres_carpetas_relativos$competiciones, paste0(comp$competicion_id, ".html")),
              comp_name_spans(comp)
            ),
            champ_el
          )
        })
      )
    }

    contenido_archivo <- tagList(
      tags$h2(t_html("archive_page_title")),
      imap(temporadas_archivo, function(df_temporada, s_idx) {
        temporada <- df_temporada$competicion_temporada_show[1]
        is_latest_season <- (s_idx == 1L)

        categorias_temporada <- df_temporada %>%
          arrange(archive_category_order, competicion_order_effective, nombre_sort_ref, .locale = "mk") %>%
          group_split(archive_category_order, archive_category_key, .keep = TRUE)

        has_multi_cats <- length(categorias_temporada) > 1L

        tags$div(
          class = if (is_latest_season) "season-accordion archive-season-accordion active" else "season-accordion archive-season-accordion",
          tags$div(
            class = "season-header",
            tags$h3(tagList(t_html("player_season"), " ", temporada)),
            tags$span(class = "season-arrow")
          ),
          tags$div(
            class = "season-content archive-season-body",
            style = if (is_latest_season) "display: block;" else "display: none;",
            tags$div(
              class = "archive-season-container",
              if (has_multi_cats) {
                map(categorias_temporada, function(df_cat) {
                  cat_key <- df_cat$archive_category_key[1]
                  tags$div(
                    class = "archive-cat-group",
                    tags$div(class = "archive-cat-heading", archive_category_label(cat_key)),
                    render_archive_comp_list(df_cat)
                  )
                })
              } else {
                render_archive_comp_list(categorias_temporada[[1]])
              }
            )
          )
        )
      })
    )
    save_page_html(
      crear_pagina_html(contenido_archivo, t("site_title"), ".", script_password_lang, "archive", title_by_lang = title_map_for_key("archive_page_title")),
      file = path_to_archive_page
    )


    # --- GENERATE TEAMS LIST PAGE (directorio completo en cuadrícula sobria) ---
    path_to_teams_page <- file.path(RUTA_SALIDA_RAIZ, "klubovi.html")
    message("     > Generating: ", basename(path_to_teams_page))

    equipos_dir_df <- entidades_df_lang %>%
      filter(original_name %in% nombres_equipos) %>%
      filter(original_name == resolver_club_canonico(original_name)) %>%
      filter(!(original_name %in% if (exists("team_names_to_skip_mk")) team_names_to_skip_mk else character(0))) %>%
      mutate(is_nt = !is.na(vapply(original_name, get_national_team_iso, character(1)))) %>%
      filter(!is_nt) %>%
      arrange(current_lang_name, .locale = "mk")

    recent_2_seasons <- head(sort(unique(partidos_df$competicion_temporada[nzchar(as.character(partidos_df$competicion_temporada))]), decreasing = TRUE), 2L)
    active_clubs_mk <- partidos_df %>%
      filter(competicion_temporada %in% recent_2_seasons) %>%
      summarise(clubs = list(unique(resolver_club_canonico(c(local, visitante))))) %>%
      pull(clubs) %>%
      unlist(use.names = FALSE)

    clubs_placeholder_json <- toJSON(setNames(
      lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["clubs_search_placeholder"]] %||% "Filter club..."),
      IDIOMAS_SOPORTADOS
    ), auto_unbox = TRUE)

    club_cards <- map(seq_len(nrow(equipos_dir_df)), function(i) {
      eq_mk <- equipos_dir_df$original_name[i]
      eq_slug <- generar_slug_club(eq_mk)
      is_act <- eq_mk %in% active_clubs_mk
      names_all <- vapply(IDIOMAS_SOPORTADOS, function(l) get_entity_name(eq_mk, l), character(1))
      aliases_all <- obtener_aliases_club(eq_mk)
      alias_names_all <- unique(unlist(lapply(aliases_all, function(al) {
        vapply(IDIOMAS_SOPORTADOS, function(l) get_entity_name(al, l), character(1), USE.NAMES = FALSE)
      }), use.names = FALSE))
      alias_names_all <- alias_names_all[!is.na(alias_names_all) & nzchar(alias_names_all)]
      q_terms <- unique(unlist(strsplit(paste(vapply(alias_names_all, generar_terminos_busqueda, character(1)), collapse = " "), "\\s+")))
      q_str <- paste(q_terms[nzchar(q_terms)], collapse = " ")
      tags$a(
        href = file.path(nombres_carpetas_relativos$timovi, paste0(eq_slug, ".html")),
        class = "club-dir-card",
        `data-active` = if (is_act) "1" else "0",
        `data-q` = q_str,
        `data-sort-mk` = names_all[["mk"]],
        `data-sort-lat` = names_all[["en"]],
        get_logo_tag(eq_mk, path_to_root = ".", css_class = "club-dir-logo", size = "sm", width = 32L, height = 32L),
        tags$span(class = "club-dir-name", entity_name_spans(eq_mk))
      )
    })

    contenido_equipos <- tagList(
      tags$h2(t_html("teams_list_title")),
      tags$div(
        class = "directory-toolbar",
        tags$div(
          class = "segmented-control",
          id = "clubs-scope-toggle",
          role = "group",
          tags$button(type = "button", class = "seg-btn active", `data-clubs-scope` = "all", t_html("clubs_filter_all")),
          tags$button(type = "button", class = "seg-btn", `data-clubs-scope` = "active", t_html("clubs_filter_active"))
        ),
        tags$input(
          type = "text",
          id = "clubs-filter-input",
          class = "directory-filter-input",
          autocomplete = "off",
          `data-placeholders` = clubs_placeholder_json,
          placeholder = textos[["mk"]][["clubs_search_placeholder"]] %||% "Филтрирај клуб..."
        ),
        tags$span(id = "clubs-count-meta", class = "directory-count-meta", nrow(equipos_dir_df))
      ),
      tags$div(id = "clubs-directory-grid", class = "clubs-grid", club_cards)
    )
    save_page_html(
      crear_pagina_html(contenido_equipos, t("site_title"), ".", script_password_lang, "teams", title_by_lang = title_map_for_key("teams_list_title")),
      file = path_to_teams_page
    )


    # --- GENERATE PLAYERS LIST PAGE (índice JSON ligero, solo nombres + filtro alfabético/texto) ---
    path_to_players_page <- file.path(RUTA_SALIDA_RAIZ, paste0(nombres_archivos_traducidos$players, ".html"))
    message("     > Generating: ", basename(path_to_players_page))

    players_dir_df <- jugadoras_stats_df %>%
      filter(!is.na(id), trimws(as.character(id)) != "") %>%
      distinct(id, .keep_all = TRUE)

    players_dir_items <- lapply(seq_len(nrow(players_dir_df)), function(idx) {
      pr <- players_dir_df[idx, ]
      pid <- as.character(pr$id[1])
      mk_n <- coalesce_nz_vec(pr$PlayerName_mk[1], pid)
      sq_n <- coalesce_nz_vec(if ("PlayerName_sq" %in% names(pr)) pr$PlayerName_sq[1] else mk_n, mk_n)
      es_n <- coalesce_nz_vec(if ("PlayerName_es" %in% names(pr)) pr$PlayerName_es[1] else mk_n, mk_n)
      en_n <- coalesce_nz_vec(if ("PlayerName_en" %in% names(pr)) pr$PlayerName_en[1] else mk_n, mk_n)
      lat_v <- if (sq_n == es_n && es_n == en_n) sq_n else list(sq_n, es_n, en_n)
      list(pid, mk_n, lat_v)
    })

    players_placeholder_json <- toJSON(setNames(
      lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["players_search_placeholder"]] %||% "Filter player..."),
      IDIOMAS_SOPORTADOS
    ), auto_unbox = TRUE)

    players_dir_script <- tags$script(
      id = "players-directory-data",
      type = "application/json",
      HTML(toJSON(players_dir_items, auto_unbox = TRUE))
    )

    contenido_jugadoras <- tagList(
      tags$h2(t_html("players_list_title")),
      tags$div(
        class = "directory-toolbar",
        tags$input(
          type = "text",
          id = "players-filter-input",
          class = "directory-filter-input",
          autocomplete = "off",
          `data-placeholders` = players_placeholder_json,
          placeholder = textos[["mk"]][["players_search_placeholder"]] %||% "Филтрирај фудбалерка..."
        ),
        tags$span(id = "players-count-meta", class = "directory-count-meta", nrow(players_dir_df))
      ),
      tags$div(id = "players-letter-nav", class = "letter-nav"),
      tags$div(id = "players-directory-list", class = "player-list"),
      players_dir_script
    )
    save_page_html(
      crear_pagina_html(contenido_jugadoras, t("site_title"), ".", script_password_lang, "players", title_by_lang = title_map_for_key("players_list_title")),
      file = path_to_players_page
    )


    # --- GENERATE ABOUT PAGE ---
    path_to_about_page <- file.path(RUTA_SALIDA_RAIZ, paste0(nombres_archivos_traducidos$about, ".html"))
    message("     > Generating: ", basename(path_to_about_page))
    contenido_about <- tagList(
      tags$h2(t_html("about_page_title")),
      tags$div(
        class = "about-content",
        t_html("about_page_content")
      )
    )
    save_page_html(
      crear_pagina_html(contenido_about, t("site_title"), ".", script_password_lang, "about", title_by_lang = title_map_for_key("about_page_title")),
      file = path_to_about_page
    )

    # --- GENERATE RECORDS & HONOURS PAGE (rekordi.html) ---
    path_to_records_page <- file.path(RUTA_SALIDA_RAIZ, paste0(nombres_archivos_traducidos$records, ".html"))
    message("     > Generating: ", basename(path_to_records_page))

    # Precompute base match metadata with categories & canonical clubs
    rec_skip_players <- if (exists("player_ids_to_skip")) as.character(player_ids_to_skip) else character(0)
    rec_skip_refs <- if (exists("referee_ids_to_skip")) as.character(referee_ids_to_skip) else character(0)
    rec_skip_stadiums <- if (exists("stadium_ids_to_skip")) as.character(stadium_ids_to_skip) else character(0)
    rec_skip_staff <- if (exists("staff_names_to_skip")) as.character(staff_names_to_skip) else character(0)

    rec_comp_lookup <- competiciones_unicas_df %>%
      filter(competicion_id != "reprezentacija") %>%
      select(competicion_id, competicion_nombre, competicion_temporada, categoria, starts_with("nombre_completo_")) %>%
      distinct(competicion_nombre, competicion_temporada, .keep_all = TRUE)

    rec_partidos_base <- partidos_df %>%
      filter(
        !is.na(id_partido),
        nzchar(trimws(as.character(id_partido))),
        !str_detect(tolower(as.character(competicion_nombre)), "\u043f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438"),
        !(es_programado %in% TRUE),
        !is.na(goles_local),
        !is.na(goles_visitante)
      ) %>%
      mutate(
        es_canc_eff = coalesce(as.logical(es_cancelado), FALSE),
        es_ofic_eff = coalesce(as.logical(es_resultado_oficial), FALSE),
        is_official_played = !(es_canc_eff & !es_ofic_eff),
        is_clean_played = !es_canc_eff & !es_ofic_eff,
        cat_key = obtener_clave_categoria_partido(categoria, competicion_nombre),
        is_prva = (competicion_nombre == "\u041f\u0440\u0432\u0430 \u0416\u0424\u041b"),
        fecha_date = suppressWarnings(as.Date(trimws(as.character(fecha)), format = "%d.%m.%Y")),
        season_num = coalesce(suppressWarnings(as.integer(substr(as.character(competicion_temporada), 1, 2))), 0L),
        jornada_int = coalesce(suppressWarnings(as.integer(jornada)), 0L),
        local_canon = resolver_club_canonico(local),
        visitante_canon = resolver_club_canonico(visitante)
      ) %>%
      filter(is_official_played) %>%
      left_join(
        rec_comp_lookup %>% select(competicion_nombre, competicion_temporada, competicion_id, starts_with("nombre_completo_")),
        by = c("competicion_nombre", "competicion_temporada")
      )

    # Precompute honours across all finished non-abandoned competitions (excluding friendlies, play-offs, cup elims)
    rec_honours_raw <- map_dfr(seq_len(nrow(competiciones_archivo)), function(idx) {
      comp_r <- competiciones_archivo[idx, ]
      cn_low <- tolower(as.character(comp_r$competicion_nombre[1]))
      if (str_detect(cn_low, "\u0431\u0430\u0440\u0430\u0436|\u043f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438|\u0435\u043b\u0438\u043c\u0438\u043d\u0430\u0446")) return(NULL)
      ch <- obtener_campeon_competicion(comp_r)
      if (is.null(ch) || !is.null(ch$status_key) || is.na(ch$team) || !nzchar(trimws(ch$team))) return(NULL)
      cat_k <- obtener_clave_categoria_partido(comp_r$categoria[1], comp_r$competicion_nombre[1])
      t_type <- if (es_competicion_copa(comp_r$competicion_nombre[1])) {
        "cup"
      } else if (comp_r$competicion_nombre[1] == "\u041f\u0440\u0432\u0430 \u0416\u0424\u041b") {
        "prva"
      } else if (comp_r$competicion_nombre[1] == "\u0412\u0442\u043e\u0440\u0430 \u0416\u0424\u041b") {
        "vtora"
      } else if (cat_k == "category_youth") {
        "youth"
      } else if (cat_k == "category_cadet") {
        "cadet"
      } else {
        "other"
      }
      grp_m <- str_match(as.character(comp_r$competicion_nombre[1]), "\\(([^)]*)\\)\\s*$")[, 2]
      season_lbl <- if (!is.na(grp_m) && nzchar(grp_m)) {
        paste0(comp_r$competicion_temporada[1], " (", grp_m, ")")
      } else {
        as.character(comp_r$competicion_temporada[1])
      }
      tibble(
        club_canon = resolver_club_canonico(ch$team),
        trophy_type = t_type,
        season = as.character(comp_r$competicion_temporada[1]),
        season_lbl = season_lbl,
        season_num = coalesce(suppressWarnings(as.integer(substr(as.character(comp_r$competicion_temporada[1]), 1, 2))), 0L)
      )
    })

    rec_club_link <- function(club_mk) {
      tags$a(
        href = file.path(nombres_carpetas_relativos$timovi, paste0(generar_slug_club(club_mk), ".html")),
        class = "records-club-cell",
        get_logo_tag(club_mk, path_to_root = ".", css_class = "mini-logo", width = 18L, height = 18L),
        entity_name_spans(club_mk)
      )
    }

    rec_box <- function(title_key, table_el) {
      tags$div(
        class = "records-box",
        tags$h4(class = "records-box-header", t_html(title_key)),
        table_el
      )
    }

    rec_compute_streaks <- function(p_df, mode = c("win", "unbeaten"), top_n = 8L) {
      mode <- match.arg(mode)
      if (nrow(p_df) == 0L) return(tibble())
      home_r <- p_df %>%
        transmute(
          club = local_canon,
          fecha_date = fecha_date,
          season = as.character(competicion_temporada),
          season_num = season_num,
          jornada_int = jornada_int,
          id_partido = id_partido,
          ok = if (mode == "win") goles_local > goles_visitante else goles_local >= goles_visitante
        )
      away_r <- p_df %>%
        transmute(
          club = visitante_canon,
          fecha_date = fecha_date,
          season = as.character(competicion_temporada),
          season_num = season_num,
          jornada_int = jornada_int,
          id_partido = id_partido,
          ok = if (mode == "win") goles_visitante > goles_local else goles_visitante >= goles_local
        )
      all_r <- bind_rows(home_r, away_r) %>%
        filter(!is.na(club), nzchar(club), !is.na(ok)) %>%
        arrange(club, fecha_date, season_num, jornada_int, id_partido)

      clubs_u <- unique(all_r$club)
      runs <- map_dfr(clubs_u, function(cl) {
        sub <- all_r %>% filter(club == cl)
        if (nrow(sub) < 3L) return(NULL)
        r <- rle(sub$ok)
        ends <- cumsum(r$lengths)
        starts <- ends - r$lengths + 1L
        keep_idx <- which(r$values & r$lengths >= 3L)
        if (length(keep_idx) == 0L) return(NULL)
        tibble(
          club = cl,
          streak = r$lengths[keep_idx],
          s_start = sub$season[starts[keep_idx]],
          s_end = sub$season[ends[keep_idx]],
          d_end = sub$fecha_date[ends[keep_idx]]
        )
      })
      if (nrow(runs) == 0L) return(tibble())
      runs %>%
        mutate(
          period = if_else(s_start == s_end, s_start, paste0(s_start, "\u2013", s_end))
        ) %>%
        arrange(desc(streak), desc(d_end), club) %>%
        head(top_n)
    }

    build_records_panel_html <- function(scope_key) {
      p_scope <- switch(
        scope_key,
        prva   = rec_partidos_base %>% filter(is_prva),
        senior = rec_partidos_base %>% filter(cat_key == "category_senior"),
        youth  = rec_partidos_base %>% filter(cat_key == "category_youth"),
        cadet  = rec_partidos_base %>% filter(cat_key == "category_cadet"),
        rec_partidos_base
      )
      p_clean <- p_scope %>% filter(is_clean_played)
      scope_ids_clean <- unique(p_clean$id_partido)
      scope_comp_ids <- unique(na.omit(p_scope$competicion_id))

      # --- 1. HONOURS TABLE ---
      honours_block <- NULL
      if (nrow(rec_honours_raw) > 0L) {
        if (scope_key == "senior") {
          h_sen <- rec_honours_raw %>% filter(trophy_type %in% c("prva", "cup", "vtora"))
          if (nrow(h_sen) > 0L) {
            h_sum <- h_sen %>%
              group_by(club_canon) %>%
              summarise(
                prva = sum(trophy_type == "prva"),
                cup = sum(trophy_type == "cup"),
                vtora = sum(trophy_type == "vtora"),
                total = n(),
                .groups = "drop"
              ) %>%
              arrange(desc(total), desc(prva), desc(cup), desc(vtora), club_canon) %>%
              mutate(rk = min_rank(desc(total)))
            honours_block <- rec_box(
              "records_honours_title",
              tags$div(
                class = "table-scroll-wrapper",
                tags$table(
                  class = "records-table",
                  tags$thead(tags$tr(
                    tags$th(class = "rec-rank", "#"),
                    tags$th(t_html("records_col_club")),
                    tags$th(class = "rec-num", t_html("records_col_first_league")),
                    tags$th(class = "rec-num", t_html("records_col_cup")),
                    tags$th(class = "rec-num", t_html("records_col_second_league")),
                    tags$th(class = "rec-val", t_html("records_col_total"))
                  )),
                  tags$tbody(map(seq_len(nrow(h_sum)), function(i) {
                    r <- h_sum[i, ]
                    tags$tr(
                      tags$td(class = "rec-rank", r$rk),
                      tags$td(class = "rec-main", rec_club_link(r$club_canon)),
                      tags$td(class = "rec-num", if (r$prva > 0L) r$prva else "\u2013"),
                      tags$td(class = "rec-num", if (r$cup > 0L) r$cup else "\u2013"),
                      tags$td(class = "rec-num", if (r$vtora > 0L) r$vtora else "\u2013"),
                      tags$td(class = "rec-val", r$total)
                    )
                  }))
                )
              )
            )
          }
        } else {
          h_sub <- rec_honours_raw %>% filter(trophy_type == scope_key)
          if (nrow(h_sub) > 0L) {
            h_sum <- h_sub %>%
              arrange(season_num, season_lbl) %>%
              group_by(club_canon) %>%
              summarise(
                titles = n(),
                seasons_txt = paste(season_lbl, collapse = ", "),
                .groups = "drop"
              ) %>%
              arrange(desc(titles), club_canon) %>%
              mutate(rk = min_rank(desc(titles)))
            honours_block <- rec_box(
              "records_honours_title",
              tags$div(
                class = "table-scroll-wrapper",
                tags$table(
                  class = "records-table",
                  tags$thead(tags$tr(
                    tags$th(class = "rec-rank", "#"),
                    tags$th(t_html("records_col_club")),
                    tags$th(t_html("records_col_seasons")),
                    tags$th(class = "rec-val", t_html("records_col_titles"))
                  )),
                  tags$tbody(map(seq_len(nrow(h_sum)), function(i) {
                    r <- h_sum[i, ]
                    tags$tr(
                      tags$td(class = "rec-rank", r$rk),
                      tags$td(class = "rec-main", rec_club_link(r$club_canon)),
                      tags$td(class = "rec-sub", style = "display:table-cell;", r$seasons_txt),
                      tags$td(class = "rec-val", r$titles)
                    )
                  }))
                )
              )
            )
          }
        }
      }

      # --- 2. INDIVIDUAL PLAYER RECORDS ---
      ap_scope <- apariciones_df %>%
        filter(id_partido %in% scope_ids_clean, !is.na(id), !(id %in% rec_skip_players)) %>%
        mutate(equipo_canon = resolver_club_canonico(equipo))

      player_main_club <- if (nrow(ap_scope) > 0L) {
        ap_scope %>%
          filter(!is.na(equipo_canon), nzchar(equipo_canon)) %>%
          count(id, equipo_canon, sort = TRUE) %>%
          group_by(id) %>%
          slice(1) %>%
          ungroup() %>%
          select(id, main_club = equipo_canon)
      } else {
        tibble(id = character(), main_club = character())
      }

      player_apps_sum <- if (nrow(ap_scope) > 0L) {
        ap_scope %>%
          group_by(id) %>%
          summarise(
            Played = n_distinct(id_partido),
            Minutes = sum(minutos_jugados, na.rm = TRUE),
            .groups = "drop"
          )
      } else {
        tibble(id = character(), Played = integer(), Minutes = numeric())
      }

      gol_scope <- goles_df_unificado %>%
        filter(id_partido %in% scope_ids_clean, !is.na(id), !(id %in% rec_skip_players), tipo == "Normal")

      # 2a. All-time top scorers
      top_scorers_df <- if (nrow(gol_scope) > 0L) {
        gol_scope %>%
          count(id, name = "Goals") %>%
          left_join(player_apps_sum, by = "id") %>%
          left_join(player_main_club, by = "id") %>%
          left_join(jugadoras_stats_df %>% select(id, starts_with("PlayerName_")), by = "id") %>%
          filter(!is.na(PlayerName_mk)) %>%
          arrange(desc(Goals), Played, PlayerName_mk) %>%
          head(10L) %>%
          mutate(rk = min_rank(desc(Goals)))
      } else {
        tibble()
      }

      box_top_scorers <- rec_box(
        "records_top_scorers",
        if (nrow(top_scorers_df) == 0L) tags$p(class = "records-empty", t_html("records_no_data")) else tags$table(
          class = "records-table",
          tags$thead(tags$tr(
            tags$th(class = "rec-rank", "#"),
            tags$th(t_html("menu_players")),
            tags$th(class = "rec-num", t_html("records_col_matches")),
            tags$th(class = "rec-val", t_html("records_col_goals"))
          )),
          tags$tbody(map(seq_len(nrow(top_scorers_df)), function(i) {
            r <- top_scorers_df[i, ]
            tags$tr(
              tags$td(class = "rec-rank", r$rk),
              tags$td(
                class = "rec-main",
                tags$a(href = file.path(nombres_carpetas_relativos$jugadoras, paste0(r$id, ".html")), player_name_spans_from_row(r)),
                if (!is.na(r$main_club)) tags$span(class = "rec-sub", entity_name_spans(r$main_club)) else NULL
              ),
              tags$td(class = "rec-num", coalesce(as.integer(r$Played), 0L)),
              tags$td(class = "rec-val", r$Goals)
            )
          }))
        )
      )

      # 2b. Most appearances
      most_apps_df <- if (nrow(player_apps_sum) > 0L) {
        player_apps_sum %>%
          left_join(player_main_club, by = "id") %>%
          left_join(jugadoras_stats_df %>% select(id, starts_with("PlayerName_")), by = "id") %>%
          filter(!is.na(PlayerName_mk)) %>%
          arrange(desc(Played), desc(Minutes), PlayerName_mk) %>%
          head(10L) %>%
          mutate(rk = min_rank(desc(Played)))
      } else {
        tibble()
      }

      box_most_apps <- rec_box(
        "records_most_apps",
        if (nrow(most_apps_df) == 0L) tags$p(class = "records-empty", t_html("records_no_data")) else tags$table(
          class = "records-table",
          tags$thead(tags$tr(
            tags$th(class = "rec-rank", "#"),
            tags$th(t_html("menu_players")),
            tags$th(class = "rec-num", t_html("player_mins")),
            tags$th(class = "rec-val", t_html("records_col_matches"))
          )),
          tags$tbody(map(seq_len(nrow(most_apps_df)), function(i) {
            r <- most_apps_df[i, ]
            tags$tr(
              tags$td(class = "rec-rank", r$rk),
              tags$td(
                class = "rec-main",
                tags$a(href = file.path(nombres_carpetas_relativos$jugadoras, paste0(r$id, ".html")), player_name_spans_from_row(r)),
                if (!is.na(r$main_club)) tags$span(class = "rec-sub", entity_name_spans(r$main_club)) else NULL
              ),
              tags$td(class = "rec-num", formatC(round(coalesce(r$Minutes, 0)), format = "d", big.mark = " ")),
              tags$td(class = "rec-val", r$Played)
            )
          }))
        )
      )

      # 2c. Most goals in a single season (per competition edition)
      best_season_df <- if (nrow(stats_goleadoras_por_comp_df) > 0L && length(scope_comp_ids) > 0L) {
        stats_goleadoras_por_comp_df %>%
          filter(competicion_id %in% scope_comp_ids, !(id %in% rec_skip_players), Goals > 0) %>%
          left_join(jugadoras_stats_df %>% select(id, starts_with("PlayerName_")), by = "id") %>%
          left_join(rec_comp_lookup %>% select(competicion_id, starts_with("nombre_completo_")), by = "competicion_id") %>%
          filter(!is.na(PlayerName_mk)) %>%
          arrange(desc(Goals), desc(competicion_temporada), PlayerName_mk) %>%
          head(10L) %>%
          mutate(rk = min_rank(desc(Goals)))
      } else {
        tibble()
      }

      box_best_season <- rec_box(
        "records_best_season_scorers",
        if (nrow(best_season_df) == 0L) tags$p(class = "records-empty", t_html("records_no_data")) else tags$table(
          class = "records-table",
          tags$thead(tags$tr(
            tags$th(class = "rec-rank", "#"),
            tags$th(t_html("menu_players")),
            tags$th(class = "rec-val", t_html("records_col_goals"))
          )),
          tags$tbody(map(seq_len(nrow(best_season_df)), function(i) {
            r <- best_season_df[i, ]
            tm_show <- if (!is.na(r$LastTeam_mk) && nzchar(trimws(r$LastTeam_mk))) r$LastTeam_mk else r$TeamNames_mk
            comp_link <- tags$a(
              href = file.path(nombres_carpetas_relativos$competiciones, paste0(r$competicion_id, ".html")),
              comp_name_spans(r)
            )
            tags$tr(
              tags$td(class = "rec-rank", r$rk),
              tags$td(
                class = "rec-main",
                tags$a(href = file.path(nombres_carpetas_relativos$jugadoras, paste0(r$id, ".html")), player_name_spans_from_row(r)),
                tags$span(
                  class = "rec-sub",
                  if (!is.na(tm_show) && nzchar(trimws(tm_show))) tagList(entity_name_spans(tm_show), " \u00b7 ", comp_link) else comp_link
                )
              ),
              tags$td(class = "rec-val", r$Goals)
            )
          }))
        )
      )

      # 2d. Most goals in a single match
      best_match_goals_df <- if (nrow(gol_scope) > 0L) {
        gol_scope %>%
          count(id, id_partido, name = "Goals") %>%
          filter(Goals >= 3L) %>%
          left_join(jugadoras_stats_df %>% select(id, starts_with("PlayerName_")), by = "id") %>%
          left_join(p_clean %>% select(id_partido, local, visitante, goles_local, goles_visitante, fecha, fecha_date), by = "id_partido") %>%
          filter(!is.na(PlayerName_mk), !is.na(local)) %>%
          arrange(desc(Goals), desc(fecha_date), PlayerName_mk) %>%
          head(10L) %>%
          mutate(rk = min_rank(desc(Goals)))
      } else {
        tibble()
      }

      box_match_goals <- rec_box(
        "records_most_goals_match",
        if (nrow(best_match_goals_df) == 0L) tags$p(class = "records-empty", t_html("records_no_data")) else tags$table(
          class = "records-table",
          tags$thead(tags$tr(
            tags$th(class = "rec-rank", "#"),
            tags$th(t_html("menu_players")),
            tags$th(class = "rec-val", t_html("records_col_goals"))
          )),
          tags$tbody(map(seq_len(nrow(best_match_goals_df)), function(i) {
            r <- best_match_goals_df[i, ]
            m_href <- file.path(nombres_carpetas_relativos$partidos, paste0(r$id_partido, ".html"))
            tags$tr(
              tags$td(class = "rec-rank", r$rk),
              tags$td(
                class = "rec-main",
                tags$a(href = file.path(nombres_carpetas_relativos$jugadoras, paste0(r$id, ".html")), player_name_spans_from_row(r)),
                tags$span(
                  class = "rec-sub",
                  tags$a(
                    href = m_href,
                    entity_name_spans(r$local), " ", paste0(r$goles_local, "-", r$goles_visitante), " ", entity_name_spans(r$visitante),
                    if (!is.na(r$fecha)) paste0(" \u00b7 ", r$fecha) else ""
                  )
                )
              ),
              tags$td(class = "rec-val", r$Goals)
            )
          }))
        )
      )

      # --- 3. CLUB & MATCH RECORDS ---
      # 3a. Biggest wins
      biggest_wins_df <- if (nrow(p_clean) > 0L) {
        p_clean %>%
          mutate(diff = abs(goles_local - goles_visitante), tot = goles_local + goles_visitante) %>%
          filter(diff > 0) %>%
          arrange(desc(diff), desc(tot), desc(fecha_date)) %>%
          head(8L) %>%
          mutate(rk = min_rank(desc(diff)))
      } else {
        tibble()
      }

      render_match_record_table <- function(df_m, val_col = c("diff", "tot")) {
        val_col <- match.arg(val_col)
        if (nrow(df_m) == 0L) return(tags$p(class = "records-empty", t_html("records_no_data")))
        tags$table(
          class = "records-table",
          tags$thead(tags$tr(
            tags$th(class = "rec-rank", "#"),
            tags$th(t_html("match_header_match")),
            tags$th(class = "rec-val", if (val_col == "diff") t_html("standings_gd") else t_html("records_col_goals"))
          )),
          tags$tbody(map(seq_len(nrow(df_m)), function(i) {
            r <- df_m[i, ]
            m_href <- file.path(nombres_carpetas_relativos$partidos, paste0(r$id_partido, ".html"))
            score_txt <- paste0(r$goles_local, "-", r$goles_visitante)
            val_txt <- if (val_col == "diff") paste0("+", r$diff) else as.character(r$tot)
            tags$tr(
              tags$td(class = "rec-rank", r$rk),
              tags$td(
                class = "rec-main",
                tags$a(
                  href = m_href,
                  class = "records-score-line",
                  entity_name_spans(r$local),
                  tags$span(class = "records-score-num", score_txt),
                  entity_name_spans(r$visitante)
                ),
                tags$span(
                  class = "rec-sub",
                  if (!is.na(r$competicion_id)) comp_name_spans(r) else r$competicion_nombre,
                  if (!is.na(r$fecha)) paste0(" \u00b7 ", r$fecha) else ""
                )
              ),
              tags$td(class = "rec-val", val_txt)
            )
          }))
        )
      }

      box_biggest_wins <- rec_box("records_biggest_wins", render_match_record_table(biggest_wins_df, "diff"))

      # 3b. Highest-scoring matches
      highest_scoring_df <- if (nrow(p_clean) > 0L) {
        p_clean %>%
          mutate(tot = goles_local + goles_visitante, diff = abs(goles_local - goles_visitante)) %>%
          filter(tot > 0) %>%
          arrange(desc(tot), desc(fecha_date)) %>%
          head(8L) %>%
          mutate(rk = min_rank(desc(tot)))
      } else {
        tibble()
      }
      box_highest_scoring <- rec_box("records_highest_scoring", render_match_record_table(highest_scoring_df, "tot"))

      # 3c & 3d. Winning & unbeaten streaks
      render_streak_table <- function(df_s) {
        if (nrow(df_s) == 0L) return(tags$p(class = "records-empty", t_html("records_no_data")))
        df_s <- df_s %>% mutate(rk = min_rank(desc(streak)))
        tags$table(
          class = "records-table",
          tags$thead(tags$tr(
            tags$th(class = "rec-rank", "#"),
            tags$th(t_html("records_col_club")),
            tags$th(t_html("records_col_period")),
            tags$th(class = "rec-val", t_html("records_col_streak"))
          )),
          tags$tbody(map(seq_len(nrow(df_s)), function(i) {
            r <- df_s[i, ]
            tags$tr(
              tags$td(class = "rec-rank", r$rk),
              tags$td(class = "rec-main", rec_club_link(r$club)),
              tags$td(class = "rec-sub", style = "display:table-cell;", r$period),
              tags$td(class = "rec-val", r$streak)
            )
          }))
        )
      }
      box_win_streaks <- rec_box("records_win_streaks", render_streak_table(rec_compute_streaks(p_scope, "win", 8L)))
      box_unbeaten_streaks <- rec_box("records_unbeaten_streaks", render_streak_table(rec_compute_streaks(p_scope, "unbeaten", 8L)))

      # --- 4. COACHES, REFEREES & STADIUMS ---
      coaches_df <- if (exists("staff_df") && nrow(staff_df) > 0L) {
        staff_df %>%
          filter(id_partido %in% scope_ids_clean, rol == "head_coach", !is.na(nombre), nzchar(trimws(nombre)), !(nombre %in% rec_skip_staff)) %>%
          group_by(nombre) %>%
          summarise(n = n_distinct(id_partido), .groups = "drop") %>%
          arrange(desc(n), nombre) %>%
          head(8L) %>%
          mutate(rk = min_rank(desc(n)))
      } else {
        tibble()
      }

      refs_df <- if (exists("arbitros_df") && nrow(arbitros_df) > 0L) {
        arbitros_df %>%
          filter(id_partido %in% scope_ids_clean, uloga == "referee_main", !is.na(ime), nzchar(trimws(ime)), !(generar_id_seguro(ime) %in% rec_skip_refs)) %>%
          group_by(ime) %>%
          summarise(n = n_distinct(id_partido), .groups = "drop") %>%
          arrange(desc(n), ime) %>%
          head(8L) %>%
          mutate(rk = min_rank(desc(n)))
      } else {
        tibble()
      }

      stads_df <- if (exists("estadios_df") && nrow(estadios_df) > 0L) {
        estadios_df %>%
          filter(id_partido %in% scope_ids_clean, !is.na(estadio), nzchar(trimws(estadio)), toupper(trimws(estadio)) != "NA", !(generar_id_seguro(estadio) %in% rec_skip_stadiums)) %>%
          group_by(estadio) %>%
          summarise(n = n_distinct(id_partido), .groups = "drop") %>%
          arrange(desc(n), estadio) %>%
          head(8L) %>%
          mutate(rk = min_rank(desc(n)))
      } else {
        tibble()
      }

      render_entity_count_table <- function(df_e, name_col, folder_name) {
        if (nrow(df_e) == 0L) return(tags$p(class = "records-empty", t_html("records_no_data")))
        tags$table(
          class = "records-table",
          tags$thead(tags$tr(
            tags$th(class = "rec-rank", "#"),
            tags$th(""),
            tags$th(class = "rec-val", t_html("records_col_matches"))
          )),
          tags$tbody(map(seq_len(nrow(df_e)), function(i) {
            r <- df_e[i, ]
            nm <- as.character(r[[name_col]][1])
            href <- file.path(folder_name, paste0(generar_id_seguro(nm), ".html"))
            tags$tr(
              tags$td(class = "rec-rank", r$rk),
              tags$td(class = "rec-main", tags$a(href = href, entity_name_spans(nm))),
              tags$td(class = "rec-val", r$n)
            )
          }))
        )
      }

      box_coaches <- rec_box("records_top_coaches", render_entity_count_table(coaches_df, "nombre", nombres_carpetas_relativos$staff))
      box_refs <- rec_box("records_top_referees", render_entity_count_table(refs_df, "ime", nombres_carpetas_relativos$arbitros))
      box_stads <- rec_box("records_top_stadiums", render_entity_count_table(stads_df, "estadio", nombres_carpetas_relativos$estadios))

      tagList(
        honours_block,
        tags$h3(class = "records-section-title", t_html("records_section_players")),
        tags$div(class = "records-grid", box_top_scorers, box_most_apps, box_best_season, box_match_goals),
        tags$h3(class = "records-section-title", t_html("records_section_matches_clubs")),
        tags$div(class = "records-grid", box_biggest_wins, box_highest_scoring, box_win_streaks, box_unbeaten_streaks),
        tags$h3(class = "records-section-title", t_html("records_section_officials")),
        tags$div(class = "records-grid records-grid--three", box_coaches, box_refs, box_stads)
      )
    }

    contenido_records <- tagList(
      tags$h2(t_html("records_page_title")),
      tags$div(
        class = "standings-split-widget records-widget",
        tags$div(
          class = "records-toolbar",
          tags$div(
            class = "segmented-control standings-split-toggle",
            role = "group",
            tags$button(type = "button", class = "seg-btn active", `data-standings-split` = "prva", t_html("records_scope_prva")),
            tags$button(type = "button", class = "seg-btn", `data-standings-split` = "senior", t_html("records_scope_senior")),
            tags$button(type = "button", class = "seg-btn", `data-standings-split` = "youth", t_html("records_scope_youth")),
            tags$button(type = "button", class = "seg-btn", `data-standings-split` = "cadet", t_html("records_scope_cadet"))
          )
        ),
        tags$div(class = "standings-split-panel active", `data-split-panel` = "prva", build_records_panel_html("prva")),
        tags$div(class = "standings-split-panel", `data-split-panel` = "senior", build_records_panel_html("senior")),
        tags$div(class = "standings-split-panel", `data-split-panel` = "youth", build_records_panel_html("youth")),
        tags$div(class = "standings-split-panel", `data-split-panel` = "cadet", build_records_panel_html("cadet"))
      )
    )
    save_page_html(
      crear_pagina_html(contenido_records, t("site_title"), ".", script_password_lang, "records", title_by_lang = title_map_for_key("records_page_title")),
      file = path_to_records_page
    )
    }


    # 13.1.3. Generate Competition Pages.
    if (GENERAR_PAGINAS_COMPETICION) {
      message("   > Generating competition pages...")
      comp_editions_by_name <- competiciones_unicas_df %>%
        filter(competicion_id != "reprezentacija") %>%
        mutate(
          .season_num = suppressWarnings(as.integer(substr(as.character(competicion_temporada), 1, 2))),
          .series_key = str_squish(str_remove(coalesce(nombre_completo_mk, competicion_nombre), "\\s+(?:\\d{4}/\\d{4}|\\d{4}/\\d{2}|\\d{2}/\\d{2})\\s*$"))
        ) %>%
        arrange(desc(.season_num), competicion_temporada) %>%
        select(competicion_nombre, competicion_temporada, competicion_id, .series_key)

      crear_cabecera_competicion <- function(comp_row, active_tab, has_standings, has_scorers, has_cards, has_goalkeepers) {
        cid <- comp_row$competicion_id[1]
        curr_series_key <- str_squish(str_remove(coalesce(comp_row$nombre_completo_mk[1], comp_row$competicion_nombre[1]), "\\s+(?:\\d{4}/\\d{4}|\\d{4}/\\d{2}|\\d{2}/\\d{2})\\s*$"))
        editions <- comp_editions_by_name %>% filter(.series_key == curr_series_key)
        season_switcher <- if (nrow(editions) > 1L) {
          tags$div(
            class = "comp-season-switch-wrap",
            tags$label(class = "comp-season-switch-lbl", `for` = "comp-season-select", t_html("player_season")),
            tags$select(
              id = "comp-season-select",
              class = "comp-season-select",
              onchange = "if(this.value)window.location.href=this.value;",
              map(seq_len(nrow(editions)), function(ei) {
                ed <- editions[ei, ]
                is_sel <- identical(ed$competicion_id, cid)
                tags$option(value = paste0(ed$competicion_id, ".html"), selected = if (is_sel) "selected" else NULL, ed$competicion_temporada)
              })
            )
          )
        } else {
          NULL
        }

        bc <- crear_migas_pan(
          list(
            list(label = t_html("menu_competitions"), href = paste0("../", nombres_archivos_traducidos$archive, ".html")),
            list(label = comp_name_spans(comp_row), href = NULL)
          ),
          right_el = season_switcher
        )

        mk_tab <- function(id_tab, href, lbl) {
          tags$a(
            href = href,
            class = if (identical(active_tab, id_tab)) "comp-subnav-link active" else "comp-subnav-link",
            lbl
          )
        }
        tabs_list <- list(
          mk_tab("hub", paste0(cid, ".html"), t_html("comp_tab_overview")),
          mk_tab("schedule", paste0(cid, "_", nombres_archivos_traducidos$partidos, ".html"), t_html("schedule_title"))
        )
        if (isTRUE(has_standings)) {
          tabs_list[[length(tabs_list) + 1L]] <- mk_tab("standings", paste0(cid, "_", nombres_archivos_traducidos$clasificacion, ".html"), t_html("standings_title"))
        }
        if (isTRUE(has_scorers)) {
          tabs_list[[length(tabs_list) + 1L]] <- mk_tab("scorers", paste0(cid, "_", nombres_archivos_traducidos$goleadoras, ".html"), t_html("scorers_title"))
        }
        if (isTRUE(has_cards)) {
          tabs_list[[length(tabs_list) + 1L]] <- mk_tab("cards", paste0(cid, "_", nombres_archivos_traducidos$sanciones, ".html"), t_html("disciplinary_title"))
        }
        if (isTRUE(has_goalkeepers)) {
          tabs_list[[length(tabs_list) + 1L]] <- mk_tab("goalkeepers", paste0(cid, "_golmanki.html"), t_html("gk_stats_short"))
        }

        abandoned_notice_el <- if (exists("cancelled_competition_ids") && !is.null(cancelled_competition_ids) && (cid %in% cancelled_competition_ids)) {
          tags$div(class = "comp-abandoned-notice", t_html("comp_abandoned_notice"))
        } else {
          NULL
        }

        tagList(
          bc,
          tags$nav(class = "comp-subnav", `aria-label` = "Competition sections", tabs_list),
          abandoned_notice_el
        )
      }
      apariciones_equipo_hub_map <- if (exists("apariciones_df") && nrow(apariciones_df) > 0) {
        apariciones_df %>%
          filter(!is.na(id), !is.na(equipo)) %>%
          distinct(id_partido, id, equipo_ap = equipo)
      } else {
        tibble(id_partido = character(), id = character(), equipo_ap = character())
      }
      entidades_club_hub_map <- if (exists("entidades_maestro_df") && nrow(entidades_maestro_df) > 0) {
        entidades_maestro_df %>%
          select(original_name, starts_with("translated_name_")) %>%
          tidyr::pivot_longer(cols = starts_with("translated_name_"), names_to = "lang_col", values_to = "tname") %>%
          filter(!is.na(tname), nzchar(trimws(tname))) %>%
          mutate(tname_norm = tolower(str_squish(as.character(tname)))) %>%
          distinct(tname_norm, original_name)
      } else {
        tibble(tname_norm = character(), original_name = character())
      }
      norm_club_hub <- function(x) {
        y <- tolower(str_squish(as.character(x)))
        y <- str_replace(y, "^(zhfk|zfk|shfk|fk|\u0436\u0444\u043a|\u0448\u0444\u043a|\u0444\u043a)\\s+", "")
        dig <- c("zh"="\u0436","sh"="\u0448","ch"="\u0447","nj"="\u045a","lj"="\u0459","kj"="\u045c","gj"="\u0453","dz"="\u0455","dj"="\u045f")
        sim <- c("a"="\u0430","b"="\u0431","c"="\u0446","d"="\u0434","e"="\u0435","f"="\u0444","g"="\u0433","h"="\u0445","i"="\u0438","j"="\u0458","k"="\u043a","l"="\u043b","m"="\u043c","n"="\u043d","o"="\u043e","p"="\u043f","r"="\u0440","s"="\u0441","t"="\u0442","u"="\u0443","v"="\u0432","z"="\u0437","\u010d"="\u0447","\u0161"="\u0448","\u017e"="\u0436","\u0111"="\u0453","\u0107"="\u045c","\u00e7"="\u0447")
        y <- str_replace_all(y, dig)
        y <- str_replace_all(y, sim)
        str_squish(str_replace(y, "^(\u0436\u0444\u043a|\u0448\u0444\u043a|\u0444\u043a)\\s+", ""))
      }
      render_bloque_clasificacion_con_splits <- function(comp_info, comp_id) {
        clasificacion_all <- stats_clasificacion_por_comp_df %>% filter(competicion_id == comp_id)
        if (nrow(clasificacion_all) == 0L) {
          return(tags$p(t_html("standings_no_data_message")))
        }
        forma_all <- if (exists("stats_forma_por_comp_df") && nrow(stats_forma_por_comp_df) > 0) {
          stats_forma_por_comp_df %>% filter(competicion_id == comp_id)
        } else {
          tibble()
        }
        clave_estilo_comp <- paste(comp_info$competicion_nombre, comp_info$competicion_temporada)
        estilos_comp <- if (comp_id %in% cancelled_competition_ids) NULL else estilos_clasificacion_data[[clave_estilo_comp]]
        claves_traduccion_standings <- c("standings_pos", "standings_team", "standings_p", "standings_w", "standings_d", "standings_l", "standings_gf", "standings_ga", "standings_gd", "standings_pts", "standings_form")

        partidos_comp_played <- partidos_df %>%
          filter(
            competicion_nombre == comp_info$competicion_nombre,
            competicion_temporada == comp_info$competicion_temporada,
            !is.na(id_partido),
            !(es_cancelado %in% TRUE),
            !(if ("es_retirado" %in% names(.)) es_retirado %in% TRUE else FALSE),
            !(es_programado %in% TRUE)
          ) %>%
          mutate(
            gl_calc = case_when(
              (es_resultado_oficial %in% TRUE) & goles_local > goles_visitante ~ 3,
              (es_resultado_oficial %in% TRUE) & goles_visitante > goles_local ~ 0,
              (es_resultado_oficial %in% TRUE) & goles_local == goles_visitante ~ 3,
              TRUE ~ as.numeric(goles_local)
            ),
            gv_calc = case_when(
              (es_resultado_oficial %in% TRUE) & goles_local > goles_visitante ~ 0,
              (es_resultado_oficial %in% TRUE) & goles_visitante > goles_local ~ 3,
              (es_resultado_oficial %in% TRUE) & goles_local == goles_visitante ~ 0,
              TRUE ~ as.numeric(goles_visitante)
            )
          )
        if (exists("calcular_orden_cronologico_forma") && nrow(partidos_comp_played) > 0L) {
          partidos_comp_played <- calcular_orden_cronologico_forma(partidos_comp_played)
        }
        partidos_comp_played <- partidos_comp_played %>% mutate(.match_ord = row_number())

        all_teams_vec <- clasificacion_all$team
        build_split_data <- function(side) {
          rows_side <- if (side == "home") {
            partidos_comp_played %>% transmute(
              .match_ord = .match_ord, team = local, id_partido = as.character(id_partido),
              fecha = as.character(fecha), jornada = as.character(jornada),
              local_team = as.character(local), away_team = as.character(visitante),
              opponent = as.character(visitante), is_home = TRUE,
              gl_calc = gl_calc, gv_calc = gv_calc, GF = gl_calc, GA = gv_calc,
              es_resultado_oficial = es_resultado_oficial %in% TRUE,
              result = case_when(gl_calc > gv_calc ~ "W", gl_calc < gv_calc ~ "L", TRUE ~ "D")
            )
          } else {
            partidos_comp_played %>% transmute(
              .match_ord = .match_ord, team = visitante, id_partido = as.character(id_partido),
              fecha = as.character(fecha), jornada = as.character(jornada),
              local_team = as.character(local), away_team = as.character(visitante),
              opponent = as.character(local), is_home = FALSE,
              gl_calc = gl_calc, gv_calc = gv_calc, GF = gv_calc, GA = gl_calc,
              es_resultado_oficial = es_resultado_oficial %in% TRUE,
              result = case_when(gv_calc > gl_calc ~ "W", gv_calc < gl_calc ~ "L", TRUE ~ "D")
            )
          }
          agg <- if (nrow(rows_side) > 0L) {
            rows_side %>%
              group_by(team) %>%
              summarise(
                P = n(),
                W = sum(result == "W"),
                D = sum(result == "D"),
                L = sum(result == "L"),
                GF = sum(GF, na.rm = TRUE),
                GA = sum(GA, na.rm = TRUE),
                Pts = sum(case_when(result == "W" ~ 3L, result == "D" ~ 1L, TRUE ~ 0L)),
                .groups = "drop"
              )
          } else {
            tibble(team = character(), P = integer(), W = integer(), D = integer(), L = integer(), GF = numeric(), GA = numeric(), Pts = integer())
          }
          tbl <- tibble(team = all_teams_vec) %>%
            left_join(agg, by = "team") %>%
            mutate(
              P = coalesce(as.integer(P), 0L),
              W = coalesce(as.integer(W), 0L),
              D = coalesce(as.integer(D), 0L),
              L = coalesce(as.integer(L), 0L),
              GF = coalesce(as.numeric(GF), 0),
              GA = coalesce(as.numeric(GA), 0),
              GD = GF - GA,
              Pts = coalesce(as.numeric(Pts), 0),
              puntos_deducidos = 0
            ) %>%
            arrange(desc(Pts), desc(GD), desc(GF), desc(W), team) %>%
            mutate(Pos = row_number())
          forma_split <- if (nrow(rows_side) > 0L) {
            rows_side %>%
              group_by(team) %>%
              slice_tail(n = 5) %>%
              mutate(pos_in_form = row_number()) %>%
              ungroup()
          } else {
            tibble()
          }
          list(table = tbl, form = forma_split)
        }

        render_one_table <- function(df_tbl, df_form, show_zones = FALSE) {
          tags$div(
            class = "table-scroll-wrapper",
            tags$table(
              class = "standings-table",
              tags$thead(tags$tr(map(map(claves_traduccion_standings, t_html), tags$th))),
              tags$tbody(map(seq_len(nrow(df_tbl)), function(j) {
                fila_raw <- df_tbl[j, ]
                nombre_equipo_original <- fila_raw$team
                ruta_relativa_logo_html <- get_club_logo_path(nombre_equipo_original, size = "sm")
                forma_equipo_df <- if (nrow(df_form) > 0L) {
                  df_form %>% filter(team == nombre_equipo_original) %>% arrange(pos_in_form)
                } else {
                  tibble()
                }
                clase_zona <- NULL
                estilo_zona_fallback <- NULL
                if (isTRUE(show_zones) && !is.null(estilos_comp)) {
                  regla_match <- estilos_comp$reglas %>% filter(puesto == fila_raw$Pos)
                  if (nrow(regla_match) > 0L) {
                    regla_actual <- regla_match[1, ]
                    clase_zona <- obtener_clase_zona_clasificacion(regla_actual$texto_key, regla_actual$color)
                    if (is.null(clase_zona)) {
                      estilo_zona_fallback <- paste0("border-left: 5px solid ", regla_actual$color, "; font-weight: bold;")
                    }
                  }
                }
                ded_val <- if (isTRUE(show_zones) && "puntos_deducidos" %in% names(fila_raw)) fila_raw$puntos_deducidos else 0
                tags$tr(
                  tags$td(class = paste(c("st-pos-col", clase_zona), collapse = " "), style = estilo_zona_fallback, fila_raw$Pos),
                  tags$td(
                    class = "team-cell st-team-col",
                    tags$img(class = "team-logo", src = ruta_relativa_logo_html, alt = "Logo", width = 24L, height = 24L, loading = "lazy", decoding = "async"),
                    tags$a(href = file.path("..", nombres_carpetas_relativos$timovi, paste0(generar_slug_club(nombre_equipo_original), ".html")), entity_name_spans(nombre_equipo_original)),
                    if (!is.na(ded_val) && ded_val > 0) tags$span(class = "points-deducted", paste0(" (\u2013", ded_val, ")")) else NULL
                  ),
                  tags$td(fila_raw$P), tags$td(fila_raw$W), tags$td(fila_raw$D), tags$td(fila_raw$L),
                  tags$td(fila_raw$GF), tags$td(fila_raw$GA), tags$td(fila_raw$GD), tags$td(class = "st-pts-col", fila_raw$Pts),
                  tags$td(class = "form-cell", renderizar_chips_forma_clasificacion(forma_equipo_df, path_to_root = ".."))
                )
              }))
            )
          )
        }

        home_split <- build_split_data("home")
        away_split <- build_split_data("away")
        legend_html <- if (!is.null(estilos_comp) && length(estilos_comp$leyenda) > 0L) {
          tags$div(class = "legend", map(estilos_comp$leyenda, function(item_leyenda) {
            clase_leyenda <- obtener_clase_zona_clasificacion(item_leyenda$texto_key, item_leyenda$color)
            estilo_leyenda <- if (is.null(clase_leyenda)) paste0("background-color: ", item_leyenda$color, ";") else NULL
            tags$div(class = "legend-item", tags$span(class = paste(c("legend-color-box", clase_leyenda), collapse = " "), style = estilo_leyenda), tags$span(t_html(item_leyenda$texto_key)))
          }))
        } else {
          NULL
        }

        tags$div(
          class = "standings-split-widget",
          tags$div(
            class = "standings-toolbar",
            tags$div(
              class = "segmented-control standings-split-toggle",
              role = "group",
              tags$button(type = "button", class = "seg-btn active", `data-standings-split` = "all", t_html("standings_split_all")),
              tags$button(type = "button", class = "seg-btn", `data-standings-split` = "home", t_html("standings_split_home")),
              tags$button(type = "button", class = "seg-btn", `data-standings-split` = "away", t_html("standings_split_away"))
            )
          ),
          tags$div(class = "standings-split-panel active", `data-split-panel` = "all", render_one_table(clasificacion_all, forma_all, show_zones = TRUE), legend_html),
          tags$div(class = "standings-split-panel", `data-split-panel` = "home", render_one_table(home_split$table, home_split$form, show_zones = FALSE)),
          tags$div(class = "standings-split-panel", `data-split-panel` = "away", render_one_table(away_split$table, away_split$form, show_zones = FALSE))
        )
      }

      construir_cuadro_copa_html <- function(partidos_comp, mapa_claves_copa) {
        if (is.null(partidos_comp) || nrow(partidos_comp) == 0L || length(mapa_claves_copa) == 0L) return(NULL)
        get_round_df <- function(key) {
          j_vals <- names(mapa_claves_copa)[mapa_claves_copa == key]
          if (length(j_vals) == 0L) return(partidos_comp[0, , drop = FALSE])
          partidos_comp %>% filter(str_squish(as.character(jornada)) %in% j_vals)
        }
        r16_df <- get_round_df("cup_round_1_8")
        qf_df <- get_round_df("cup_round_1_4")
        sf_df <- get_round_df("cup_round_1_2")
        fin_df <- get_round_df("cup_round_final")

        # Si octavos quedó etiquetado como 1/16 por haber un partido previo en la misma jornada (p. ej. 24/25),
        # extraemos exactamente los cruces que alimentan los cuartos de final.
        if (nrow(r16_df) == 0L && nrow(qf_df) > 0L) {
          r32_df <- get_round_df("cup_round_1_16")
          if (nrow(r32_df) > 0L) {
            qf_all_teams <- unique(c(as.character(qf_df$local), as.character(qf_df$visitante)))
            cand_r16 <- r32_df %>% filter(as.character(local) %in% qf_all_teams | as.character(visitante) %in% qf_all_teams)
            if (nrow(cand_r16) > 0L && nrow(cand_r16) <= 8L) {
              r16_df <- cand_r16
            }
          }
        }

        present_rounds <- sum(c(nrow(r16_df) > 0L, nrow(qf_df) > 0L, nrow(sf_df) > 0L, nrow(fin_df) > 0L))
        if (present_rounds < 2L) return(NULL)

        # Ordenar cada ronda para alinearla con los cruces reales de la siguiente ronda
        order_by_targets <- function(df_r, targets) {
          if (nrow(df_r) <= 1L || length(targets) == 0L) return(df_r)
          used <- rep(FALSE, nrow(df_r))
          ordered_idx <- integer(0)
          for (tgt in targets) {
            if (is.na(tgt) || !nzchar(tgt)) next
            hit <- which(!used & (as.character(df_r$local) == tgt | as.character(df_r$visitante) == tgt))
            if (length(hit) > 0L) {
              ordered_idx <- c(ordered_idx, hit[1])
              used[hit[1]] <- TRUE
            }
          }
          rem <- which(!used)
          df_r[c(ordered_idx, rem), , drop = FALSE]
        }

        if (nrow(fin_df) >= 1L && nrow(sf_df) > 0L) {
          sf_df <- order_by_targets(sf_df, c(as.character(fin_df$local[1]), as.character(fin_df$visitante[1])))
        }
        if (nrow(sf_df) >= 1L && nrow(qf_df) > 0L) {
          sf_targets <- as.character(unlist(lapply(seq_len(nrow(sf_df)), function(k) c(sf_df$local[k], sf_df$visitante[k]))))
          qf_df <- order_by_targets(qf_df, sf_targets)
        }
        if (nrow(qf_df) >= 1L && nrow(r16_df) > 0L) {
          qf_targets <- as.character(unlist(lapply(seq_len(nrow(qf_df)), function(k) c(qf_df$local[k], qf_df$visitante[k]))))
          r16_df <- order_by_targets(r16_df, qf_targets)
        }

        render_match_card <- function(row_m, next_round_teams = character(0)) {
          is_prog <- "es_programado" %in% names(row_m) && isTRUE(row_m$es_programado)
          is_canc <- "es_cancelado" %in% names(row_m) && isTRUE(row_m$es_cancelado)
          is_ofic <- "es_resultado_oficial" %in% names(row_m) && isTRUE(row_m$es_resultado_oficial)
          has_score <- !is_prog && !(is_canc && !is_ofic) && !is.na(row_m$goles_local) && !is.na(row_m$goles_visitante)
          has_pen <- has_score && !is.na(row_m$penales_local) && !is.na(row_m$penales_visitante)
          has_link <- !is.na(row_m$id_partido) && nzchar(as.character(row_m$id_partido)) && !is_prog && (!is_canc || is_ofic)

          winner_side <- NA_character_
          if (has_score) {
            if (row_m$goles_local > row_m$goles_visitante) winner_side <- "home"
            else if (row_m$goles_visitante > row_m$goles_local) winner_side <- "away"
            else if (has_pen && row_m$penales_local != row_m$penales_visitante) {
              winner_side <- if (row_m$penales_local > row_m$penales_visitante) "home" else "away"
            } else if (length(next_round_teams) > 0L) {
              l_adv <- as.character(row_m$local) %in% next_round_teams
              v_adv <- as.character(row_m$visitante) %in% next_round_teams
              if (l_adv && !v_adv) winner_side <- "home"
              else if (v_adv && !l_adv) winner_side <- "away"
            }
          }

          mk_team_row <- function(team_mk, goals_val, pen_val, side) {
            row_cls <- if (identical(winner_side, side)) "bracket-team is-winner" else if (!is.na(winner_side)) "bracket-team is-loser" else "bracket-team"
            score_el <- if (has_score) {
              tagList(
                tags$span(class = "bracket-score-val", goals_val),
                if (has_pen) tags$span(class = "bracket-pen-val", paste0("(", pen_val, ")")) else NULL
              )
            } else {
              tags$span(class = "bracket-score-val is-empty", "-")
            }
            tags$div(
              class = row_cls,
              tags$span(
                class = "bracket-team-left",
                get_logo_tag(team_mk, css_class = "bracket-crest", size = "sm", width = 16L, height = 16L),
                tags$span(class = "bracket-team-name", entity_name_spans(team_mk))
              ),
              tags$span(class = "bracket-team-score", score_el)
            )
          }

          meta_txt <- if (!is.na(row_m$fecha) && nzchar(trimws(as.character(row_m$fecha)))) as.character(row_m$fecha) else NULL
          inner <- tagList(
            if (!is.null(meta_txt)) tags$div(class = "bracket-match-meta", meta_txt) else NULL,
            mk_team_row(row_m$local, row_m$goles_local, row_m$penales_local, "home"),
            mk_team_row(row_m$visitante, row_m$goles_visitante, row_m$penales_visitante, "away")
          )
          if (has_link) {
            tags$a(class = "bracket-match is-clickable", href = file.path("..", nombres_carpetas_relativos$partidos, paste0(row_m$id_partido, ".html")), inner)
          } else {
            tags$div(class = "bracket-match", inner)
          }
        }

        cols_html <- list()
        qf_teams <- if (nrow(qf_df) > 0L) unique(c(as.character(qf_df$local), as.character(qf_df$visitante))) else character(0)
        sf_teams <- if (nrow(sf_df) > 0L) unique(c(as.character(sf_df$local), as.character(sf_df$visitante))) else character(0)
        fin_teams <- if (nrow(fin_df) > 0L) unique(c(as.character(fin_df$local), as.character(fin_df$visitante))) else character(0)

        if (nrow(r16_df) > 0L) {
          cols_html[[length(cols_html) + 1L]] <- tags$div(
            class = "bracket-round bracket-round-r16",
            tags$div(class = "bracket-round-title", t_html("cup_round_1_8")),
            tags$div(class = "bracket-round-matches", map(seq_len(nrow(r16_df)), function(k) render_match_card(r16_df[k, ], qf_teams)))
          )
        }
        if (nrow(qf_df) > 0L) {
          cols_html[[length(cols_html) + 1L]] <- tags$div(
            class = "bracket-round bracket-round-qf",
            tags$div(class = "bracket-round-title", t_html("cup_round_1_4")),
            tags$div(class = "bracket-round-matches", map(seq_len(nrow(qf_df)), function(k) render_match_card(qf_df[k, ], sf_teams)))
          )
        }
        if (nrow(sf_df) > 0L) {
          cols_html[[length(cols_html) + 1L]] <- tags$div(
            class = "bracket-round bracket-round-sf",
            tags$div(class = "bracket-round-title", t_html("cup_round_1_2")),
            tags$div(class = "bracket-round-matches", map(seq_len(nrow(sf_df)), function(k) render_match_card(sf_df[k, ], fin_teams)))
          )
        }
        if (nrow(fin_df) > 0L) {
          cols_html[[length(cols_html) + 1L]] <- tags$div(
            class = "bracket-round bracket-round-final",
            tags$div(class = "bracket-round-title", t_html("cup_round_final")),
            tags$div(class = "bracket-round-matches", map(seq_len(nrow(fin_df)), function(k) render_match_card(fin_df[k, ])))
          )
        }

        tags$div(
          class = "comp-hub-bottom-row cup-bracket-section",
          tags$div(
            class = "comp-hub-section-header",
            tags$h3(class = "comp-hub-section-title", t_html("cup_bracket_title"))
          ),
          tags$div(
            class = "cup-bracket-scroll",
            tags$div(class = paste0("cup-bracket-grid cols-", length(cols_html)), cols_html)
          )
        )
      }

      walk(1:nrow(competiciones_unicas_df), function(i) {
        comp_info <- competiciones_unicas_df[i, ]
        comp_id <- comp_info$competicion_id

        # 13.1.4. If the id is "reprezentacija", use the new logic.
        if (comp_id == "reprezentacija") {
          # 13.1.5. LOGIC FOR THE NATIONAL TEAM PAGE.
          if (!full_rebuild_needed && !(comp_id %in% affected_competition_ids)) {
            return()
          }

          comp_nombre_current_lang <- comp_info[[comp_name_col]]

          # 13.1.6. 1. Find all unique categories for the national team matches.
          categorias_seleccion <- partidos_df %>%
            filter(es_partido_seleccion == TRUE) %>%
            distinct(categoria) %>%
            filter(!is.na(categoria)) %>%
            arrange(categoria) %>%
            pull(categoria)

          # 13.1.7. 2. Create the menu buttons, one for each category.
          lista_botones_menu_seleccion <- map(categorias_seleccion, function(cat) {
            # 13.1.8. The HTML filename is based on the sanitized category.
            nombre_archivo_cat <- paste0(comp_id, "_", generar_id_seguro(cat), ".html")
            tags$a(href = nombre_archivo_cat, class = "menu-button", cat)
          })

          # 13.1.9. 3. Generate the main (menu) page for "\u0420\u0435\u043f\u0440\u0435\u0437\u0435\u043d\u0442\u0430\u0446\u0438\u0458\u0430".
          contenido_menu_seleccion <- tagList(
            crear_botones_navegacion(".."),
            tags$h2(comp_name_spans(comp_info)),
            tags$div(class = "menu-container", lista_botones_menu_seleccion)
          )
          save_page_html(
            crear_pagina_html(contenido_menu_seleccion, t("site_title"), "..", script_password_lang, current_page_id = "national_team"),
            file = file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$competiciones, paste0(comp_id, ".html"))
          )

          # 13.1.10. 4. Generate a page for EACH category.
          walk(categorias_seleccion, function(cat_actual) {
            # 13.1.11. Filter national team matches for this category and sort them.
            partidos_categoria <- partidos_df %>%
              filter(es_partido_seleccion == TRUE, categoria == cat_actual) %>%
              mutate(fecha_parsed = as.Date(fecha, format = "%d.%m.%Y")) %>%
              arrange(desc(fecha_parsed))

            # 13.1.12. Team logo tag \u2014 uses centralized get_logo_tag() from 08_functions.R

            # 13.1.15. Generate the list of matches (without grouping by matchday).
            contenido_lista_partidos <- tagList(
              crear_botones_navegacion(".."),
              tags$h2(tagList(comp_name_spans(comp_info), " - ", cat_actual)),
              map(1:nrow(partidos_categoria), function(k) {
                partido <- partidos_categoria[k, ]
                is_placeholder_match <- is.na(partido$id_partido)
                local_name <- entidades_df_lang$current_lang_name[match(partido$local, entidades_df_lang$original_name)]
                visitante_name <- entidades_df_lang$current_lang_name[match(partido$visitante, entidades_df_lang$original_name)]
                is_cancelled <- isTRUE(partido$es_cancelado) && !isTRUE(partido$es_resultado_oficial)
                resultado_texto <- if (is_cancelled) {
                  t_html("match_cancelled")
                } else if (is_placeholder_match) {
                  tags$span(" - ")
                } else {
                  res_base <- paste0(partido$goles_local, "-", partido$goles_visitante)
                  if (!is_na(partido$penales_local)) res_base <- sprintf("%s (%s-%s)", res_base, partido$penales_local, partido$penales_visitante)
                  if (isTRUE(partido$es_resultado_oficial)) res_base <- paste0(res_base, "*")
                  tags$span(res_base)
                }

                # 13.1.16. The visual content of the match (teams and result).
                contenido_comun <- tagList(
                  tags$span(class = "equipo equipo-local", get_logo_tag(partido$local), entity_name_spans(partido$local)),
                  tags$span(class = "resultado", resultado_texto),
                  tags$span(class = "equipo equipo-visitante", entity_name_spans(partido$visitante), get_logo_tag(partido$visitante))
                )

                # 13.1.17. Wrap everything in a tagList to add the date above the match link.
                tagList(
                  # 13.1.18. Add the match date here, using the 'fecha' column from the 'partido' object.
                  tags$p(
                    class = "nat-match-date",
                    partido$fecha
                  ),
                  # 13.1.19. The original if/else block to create the link or placeholder.
                  if (is_placeholder_match || is_cancelled) {
                    tags$div(class = if (is_cancelled) "partido-link-cancelled" else "partido-link-placeholder", contenido_comun)
                  } else {
                    tags$a(class = "partido-link", href = file.path("..", nombres_carpetas_relativos$partidos, paste0(partido$id_partido, ".html")), contenido_comun)
                  }
                )
              })
            )

            # 13.1.20. Save the HTML file for the category.
            nombre_archivo_cat_final <- paste0(comp_id, "_", generar_id_seguro(cat_actual), ".html")
            save_page_html(
              crear_pagina_html(contenido_lista_partidos, t("site_title"), "..", script_password_lang, current_page_id = "national_team"),
              file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$competiciones, nombre_archivo_cat_final)
            )
          })
        } else {
          # 13.1.21. ORIGINAL LOGIC FOR NORMAL COMPETITIONS.
          if (!full_rebuild_needed && !(comp_id %in% affected_competition_ids)) {
            return()
          }
          comp_nombre_current_lang <- comp_info[[comp_name_col]]
          is_cup <- es_competicion_copa(comp_info$competicion_nombre)
          is_friendly_comp <- str_detect(tolower(comp_info$competicion_nombre), "\u043f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438")
          player_name_col_sym <- rlang::sym(player_name_col)
          lista_botones_menu <- list()
          partidos_comp <- partidos_df %>% filter(competicion_nombre == comp_info$competicion_nombre, competicion_temporada == comp_info$competicion_temporada)
          mapa_claves_ronda_copa <- if (is_cup) crear_mapa_claves_ronda_copa(partidos_comp) else setNames(character(0), character(0))
          is_placeholder_only_comp <- all(is.na(partidos_comp$id_partido))
          has_standings_sub <- !is_cup && !is_friendly_comp && !is_placeholder_only_comp
          has_scorers_sub <- !is_placeholder_only_comp
          has_cards_sub <- !is_cup && !is_friendly_comp && !is_placeholder_only_comp
          has_goalkeepers_sub <- has_standings_sub && nrow(
            stats_porteras_por_comp_df %>%
              filter(competicion_id == comp_id, Minutes > 0) %>%
              semi_join(jugadoras_stats_df %>% filter(!is.na(PlayerName_mk)), by = "id")
          ) > 0L
          jornadas_comp <- if (nrow(partidos_comp) > 0) {
            ordenar_jornadas(unique(partidos_comp$jornada))
          } else {
            c()
          }
          contenido_partidos <- tagList(
            crear_cabecera_competicion(comp_info, "schedule", has_standings_sub, has_scorers_sub, has_cards_sub, has_goalkeepers_sub),
            tags$h2(tagList(t_html("schedule_title"), " - ", comp_name_spans(comp_info))),
            map(jornadas_comp, function(j) {
              partidos_jornada <- partidos_comp %>%
                filter(jornada == j) %>%
                ordenar_partidos_jornada()
              clave_jornada_copa <- unname(mapa_claves_ronda_copa[str_squish(as.character(j))])
              header_text <- if (is_friendly_comp) {
                as.character(j)
              } else if (is_cup) {
                etiqueta_jornada_por_clave(clave_jornada_copa, j)
              } else {
                tagList(t_html("round_prefix"), " ", j)
              }
              tagList(
                tags$div(
                  class = "comp-hub-section-header comp-schedule-round-header",
                  tags$h3(class = "comp-hub-section-title", header_text)
                ),
                map(1:nrow(partidos_jornada), function(k) {
                  partido <- partidos_jornada[k, ]
                  is_placeholder_match <- is.na(partido$id_partido)
                  is_scheduled_match <- isTRUE(partido$es_programado)
                  is_cancelled <- isTRUE(partido$es_cancelado) && !isTRUE(partido$es_resultado_oficial)

                  hora_sched_txt <- if (!is.na(partido$hora)) trimws(as.character(partido$hora)) else NA_character_
                  if (!is.na(hora_sched_txt) && (hora_sched_txt == "" || hora_sched_txt == "00:00")) hora_sched_txt <- NA_character_

                  resultado_texto <- if (is_cancelled) {
                    t_html("match_cancelled")
                  } else if (is_scheduled_match) {
                    if (!is.na(hora_sched_txt)) hora_sched_txt else " - "
                  } else if (is_placeholder_match) {
                    " - "
                  } else {
                    res_base <- paste0(partido$goles_local, "-", partido$goles_visitante)
                    if (!is.na(partido$penales_local)) res_base <- sprintf("%s (%s-%s)", res_base, partido$penales_local, partido$penales_visitante)
                    if (isTRUE(partido$es_resultado_oficial)) res_base <- paste0(res_base, "*")
                    res_base
                  }

                  lugar_partido_mk <- estadios_df %>%
                    filter(id_partido == partido$id_partido) %>%
                    pull(estadio)
                  lugar_partido_lang <- if (length(lugar_partido_mk) > 0 && !is.na(lugar_partido_mk[1])) {
                    (entidades_df_lang %>% filter(original_name == lugar_partido_mk[1]))$current_lang_name[1]
                  } else {
                    NA_character_
                  }

                  date_html <- if (!is.na(partido$fecha)) tags$div(class = "comp-hub-match-date", partido$fecha) else NULL
                  stadium_label_html <- HTML(paste0(
                    vapply(IDIOMAS_SOPORTADOS, function(lang) {
                      txt <- textos[[lang]][["match_stadium"]]
                      if (is.null(txt)) txt <- "match_stadium"
                      sprintf('<span class="lang-%s">%s:</span>', lang, txt)
                    }, character(1)),
                    collapse = ""
                  ))
                  stadium_html <- if (!is.na(lugar_partido_lang)) tags$div(class = "comp-hub-match-stadium", stadium_label_html, " ", entity_name_spans(lugar_partido_mk[1])) else NULL

                  is_clickable <- !is_placeholder_match && !is_scheduled_match && !is_cancelled
                  wrapper_class <- paste0("comp-hub-match-row", if (is_clickable) " clickable" else "")

                  match_content <- tagList(
                    if (!is.null(date_html) || !is.null(stadium_html)) {
                      tags$div(class = "comp-hub-match-time", date_html, stadium_html)
                    },
                    tags$div(class = "comp-hub-match-teams",
                      tags$span(class = "comp-hub-team-home",
                        entity_name_spans(partido$local),
                        get_logo_tag(partido$local, path_to_root = "..", css_class = "comp-hub-team-logo")
                      ),
                      tags$span(class = "comp-hub-match-score", resultado_texto),
                      tags$span(class = "comp-hub-team-away",
                        get_logo_tag(partido$visitante, path_to_root = "..", css_class = "comp-hub-team-logo"),
                        entity_name_spans(partido$visitante)
                      )
                    )
                  )

                  if (is_clickable) {
                    tags$a(class = wrapper_class, href = file.path("..", nombres_carpetas_relativos$partidos, paste0(partido$id_partido, ".html")), match_content)
                  } else {
                    tags$div(class = wrapper_class, match_content)
                  }
                })
              )
            })
          )
          nombre_archivo_partidos <- paste0(comp_id, "_", nombres_archivos_traducidos$partidos, ".html")
          save_page_html(crear_pagina_html(contenido_partidos, t("site_title"), "..", script_password_lang, current_page_id = "competitions", title_by_lang = title_map_for_comp(comp_info, "schedule_title")), file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$competiciones, nombre_archivo_partidos))
          lista_botones_menu[[length(lista_botones_menu) + 1]] <- tags$a(href = nombre_archivo_partidos, class = "menu-button", t_html("schedule_title"))
          if (!is_placeholder_only_comp) {
            apps_mins_comp_df <- career_summary_jugadoras_df %>%
              filter(competicion_nombre == comp_info$competicion_nombre, competicion_temporada == comp_info$competicion_temporada, !is.na(id)) %>%
              group_by(id) %>%
              summarise(Played = sum(Played, na.rm = TRUE), Minutes = sum(Minutes, na.rm = TRUE), .groups = "drop")

            tabla_goleadoras_comp <- stats_goleadoras_por_comp_df %>%
              filter(competicion_id == comp_id) %>%
              left_join(jugadoras_stats_df %>% select(id, starts_with("PlayerName_")), by = "id") %>%
              left_join(goal_team_fallback_by_comp, by = c("competicion_id", "id")) %>%
              left_join(apps_mins_comp_df, by = "id") %>%
              mutate(
                TeamNames_clean = non_empty_or_na(TeamNames_mk),
                LastTeam_clean = non_empty_or_na(LastTeam_mk),
                TeamNames_mk = coalesce(TeamNames_clean, LastTeam_clean, TeamNames_fallback),
                LastTeam_snap = coalesce(LastTeam_clean, LastTeam_fallback, trimws(sub("/.*$", "", coalesce(TeamNames_mk, "")))),
                MinPerGoal = if_else(!is.na(Goals) & Goals > 0 & !is.na(Minutes) & Minutes > 0, round(Minutes / Goals, 1), NA_real_)
              ) %>%
              filter(!is.na(PlayerName_mk)) %>%
              select(Pos, id, starts_with("PlayerName_"), TeamNames_mk, LastTeam_snap, Played, Minutes, Goals, MinPerGoal)

            is_baraz_comp <- str_detect(tolower(comp_info$competicion_nombre), "\u0431\u0430\u0440\u0430\u0436")
            can_share_scorers <- !is_cup && !is_friendly_comp && !is_baraz_comp && nrow(tabla_goleadoras_comp) > 0L
            scorers_snapshot_script <- NULL
            scorers_share_btn <- NULL
            if (can_share_scorers) {
              ep_sc <- if ("es_programado" %in% names(partidos_comp)) coalesce(as.logical(partidos_comp$es_programado), FALSE) else rep(FALSE, nrow(partidos_comp))
              ec_sc <- if ("es_cancelado" %in% names(partidos_comp)) coalesce(as.logical(partidos_comp$es_cancelado), FALSE) else rep(FALSE, nrow(partidos_comp))
              eo_sc <- if ("es_resultado_oficial" %in% names(partidos_comp)) coalesce(as.logical(partidos_comp$es_resultado_oficial), FALSE) else rep(FALSE, nrow(partidos_comp))
              temp_raw_sc <- as.character(comp_info$competicion_temporada %||% "")
              is_ongoing_sc <- identical(temp_raw_sc, obtener_temporada_actual()) || any(ep_sc) || any(is.na(partidos_comp$id_partido) & !ec_sc)
              round_label_sc <- ""
              if (is_ongoing_sc) {
                played_sc <- partidos_comp[!ep_sc & !(ec_sc & !eo_sc) & !is.na(partidos_comp$goles_local) & !is.na(partidos_comp$goles_visitante), , drop = FALSE]
                j_nums_sc <- suppressWarnings(as.integer(trimws(as.character(played_sc$jornada))))
                j_nums_sc <- j_nums_sc[!is.na(j_nums_sc)]
                if (length(j_nums_sc) > 0L) {
                  max_j_sc <- max(j_nums_sc)
                  round_label_sc <- as.character(tagList(lapply(IDIOMAS_SOPORTADOS, function(l) {
                    pw <- textos[[l]][["round_prefix"]] %||% ""
                    val <- if (identical(l, "mk")) paste0(max_j_sc, ". ", tolower(pw)) else paste0(tolower(pw), " ", max_j_sc)
                    tags$span(class = paste0("lang-", l), val)
                  })))
                }
              }
              season_disp_sc <- sub("^([0-9]{2})/([0-9]{2})$", "20\\1-\\2", temp_raw_sc)
              top10_sc <- head(tabla_goleadoras_comp, 10L)
              scorers_snap_list <- map(seq_len(nrow(top10_sc)), function(si) {
                sr <- top10_sc[si, ]
                list(
                  pos = as.integer(sr$Pos),
                  name = as.character(player_name_spans_from_row(sr)),
                  goals = as.integer(sr$Goals),
                  logo_path = if (!is.na(sr$LastTeam_snap) && nzchar(sr$LastTeam_snap)) get_club_logo_path(sr$LastTeam_snap) else ""
                )
              })
              scorers_snapshot_payload <- list(
                comp_id = comp_id,
                comp_name = as.character(comp_name_spans(comp_info)),
                comp_name_base = as.character(comp_name_spans(comp_info, season_override = "")),
                season_display = season_disp_sc,
                round_label = round_label_sc,
                theme = tema_tarjeta_goleadoras(comp_info$competicion_nombre),
                scorers = scorers_snap_list,
                translations = list(
                  title = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["scorers_title"]] %||% "Top scorers"), IDIOMAS_SOPORTADOS),
                  season = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["player_season"]] %||% "Season"), IDIOMAS_SOPORTADOS),
                  goal_singular = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["snapshot_goal_singular"]] %||% "goal"), IDIOMAS_SOPORTADOS),
                  goal_plural = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["snapshot_goal_plural"]] %||% "goals"), IDIOMAS_SOPORTADOS),
                  share_label = as.character(t_html("share_round"))
                )
              )
              scorers_snapshot_script <- tags$script(
                type = "application/json",
                id = "scorers-snapshot-data",
                HTML(jsonlite::toJSON(scorers_snapshot_payload, auto_unbox = TRUE, na = "null", null = "null"))
              )
              scorers_share_btn <- tags$button(
                id = "scorers-share-btn",
                class = "comp-hub-share-btn",
                type = "button",
                HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><circle cx="18" cy="5" r="3"/><circle cx="6" cy="12" r="3"/><circle cx="18" cy="19" r="3"/><line x1="8.59" y1="13.51" x2="15.42" y2="17.49"/><line x1="15.41" y1="6.51" x2="8.59" y2="10.49"/></svg>'),
                tags$span(t_html("share_round"))
              )
            }

            contenido_goleadoras <- tagList(
              scorers_snapshot_script,
              crear_cabecera_competicion(comp_info, "scorers", has_standings_sub, has_scorers_sub, has_cards_sub, has_goalkeepers_sub),
              tags$div(
                class = "subpage-header-row",
                tags$h2(tagList(t_html("scorers_title"), " - ", comp_name_spans(comp_info))),
                scorers_share_btn
              ),
              tags$div(
                class = "table-scroll-wrapper",
                tags$table(
                  id = "tabla-goleadoras",
                  `data-sort-col` = "0",
                  `data-sort-dir` = "asc",
                  tags$thead(tags$tr(
                    tags$th(class = "sortable-header asc", onclick = "sortTable('tabla-goleadoras', 0, 'asc')", t_html("standings_pos")),
                    tags$th(t_html("player_type")),
                    tags$th(t_html("team_type")),
                    tags$th(class = "sortable-header", onclick = "sortTable('tabla-goleadoras', 3, 'desc')", t_html("player_apps_short")),
                    tags$th(class = "sortable-header", onclick = "sortTable('tabla-goleadoras', 4, 'desc')", t_html("player_mins_short")),
                    tags$th(class = "sortable-header", onclick = "sortTable('tabla-goleadoras', 5, 'desc')", t_html("stats_goals")),
                    tags$th(class = "sortable-header", onclick = "sortTable('tabla-goleadoras', 6, 'asc')", t_html("scorers_min_per_goal"))
                  )),
                  tags$tbody(if (nrow(tabla_goleadoras_comp) > 0L) {
                    map(seq_len(nrow(tabla_goleadoras_comp)), function(j) {
                      g <- tabla_goleadoras_comp[j, ]
                      tags$tr(
                        tags$td(g$Pos),
                        tags$td(tags$a(href = file.path("..", nombres_carpetas_relativos$jugadoras, paste0(g$id, ".html")), player_name_spans_from_row(g))),
                        tags$td(render_team_names(g$TeamNames_mk)),
                        tags$td(if (is.na(g$Played)) "-" else g$Played),
                        tags$td(if (is.na(g$Minutes)) "-" else g$Minutes),
                        tags$td(g$Goals),
                        tags$td(if (is.na(g$MinPerGoal)) "-" else format(g$MinPerGoal, nsmall = 1))
                      )
                    })
                  } else {
                    tags$tr(tags$td(colspan = "7", t_html("no_data_in_category")))
                  })
                )
              )
            )
            nombre_archivo_goleadoras <- paste0(comp_id, "_", nombres_archivos_traducidos$goleadoras, ".html")
            save_page_html(crear_pagina_html(contenido_goleadoras, t("site_title"), "..", script_password_lang, current_page_id = "competitions", title_by_lang = title_map_for_comp(comp_info, "scorers_title")), file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$competiciones, nombre_archivo_goleadoras))
            lista_botones_menu[[length(lista_botones_menu) + 1]] <- tags$a(href = nombre_archivo_goleadoras, class = "menu-button", t_html("scorers_title"))
          }
          if (!is_cup && !is_friendly_comp && !is_placeholder_only_comp) {
            is_baraz_sub <- str_detect(tolower(comp_info$competicion_nombre), "\u0431\u0430\u0440\u0430\u0436")
            temp_raw_sub <- as.character(comp_info$competicion_temporada %||% "")
            season_disp_sub <- sub("^([0-9]{2})/([0-9]{2})$", "20\\1-\\2", temp_raw_sub)
            ep_sub_snap <- if ("es_programado" %in% names(partidos_comp)) coalesce(as.logical(partidos_comp$es_programado), FALSE) else rep(FALSE, nrow(partidos_comp))
            ec_sub_snap <- if ("es_cancelado" %in% names(partidos_comp)) coalesce(as.logical(partidos_comp$es_cancelado), FALSE) else rep(FALSE, nrow(partidos_comp))
            eo_sub_snap <- if ("es_resultado_oficial" %in% names(partidos_comp)) coalesce(as.logical(partidos_comp$es_resultado_oficial), FALSE) else rep(FALSE, nrow(partidos_comp))
            is_ongoing_sub_snap <- identical(temp_raw_sub, obtener_temporada_actual()) || any(ep_sub_snap) || any(is.na(partidos_comp$id_partido) & !ec_sub_snap)
            round_label_sub_snap <- ""
            if (is_ongoing_sub_snap) {
              played_sub_snap <- partidos_comp[!ep_sub_snap & !(ec_sub_snap & !eo_sub_snap) & !is.na(partidos_comp$goles_local) & !is.na(partidos_comp$goles_visitante), , drop = FALSE]
              j_nums_sub_snap <- suppressWarnings(as.integer(trimws(as.character(played_sub_snap$jornada))))
              j_nums_sub_snap <- j_nums_sub_snap[!is.na(j_nums_sub_snap)]
              if (length(j_nums_sub_snap) > 0L) {
                max_j_sub_snap <- max(j_nums_sub_snap)
                round_label_sub_snap <- as.character(tagList(lapply(IDIOMAS_SOPORTADOS, function(l) {
                  pw <- textos[[l]][["round_prefix"]] %||% ""
                  val <- if (identical(l, "mk")) paste0(max_j_sub_snap, ". ", tolower(pw)) else paste0(tolower(pw), " ", max_j_sub_snap)
                  tags$span(class = paste0("lang-", l), val)
                })))
              }
            }

            standings_snapshot_script <- NULL
            standings_share_btn <- NULL
            tabla_clasif_snap <- stats_clasificacion_por_comp_df %>%
              filter(competicion_id == comp_id) %>%
              arrange(Pos, desc(Pts), desc(GD), desc(GF), team)
            if (!is_baraz_sub && nrow(tabla_clasif_snap) > 0L) {
              clave_estilo_snap <- paste(comp_info$competicion_nombre, comp_info$competicion_temporada)
              estilos_snap <- if (exists("estilos_clasificacion_data")) estilos_clasificacion_data[[clave_estilo_snap]] else NULL
              reglas_snap <- if (!is.null(estilos_snap) && !is.null(estilos_snap$reglas)) estilos_snap$reglas else NULL
              get_zone_for_pos <- function(pos_i) {
                if (!is.null(reglas_snap) && nrow(reglas_snap) > 0L) {
                  m_idx <- which(reglas_snap$puesto == pos_i)
                  if (length(m_idx) > 0L) {
                    col_raw <- toupper(trimws(as.character(reglas_snap$color[m_idx[1]])))
                    if (col_raw == "#008000" || grepl("GREEN", col_raw)) return("green")
                    if (col_raw == "#D4AF37" || grepl("GOLD|YELLOW", col_raw)) return("yellow")
                    if (col_raw == "#FF0000" || grepl("RED", col_raw)) return("red")
                  }
                  return("")
                }
                if (pos_i == 1L) "green" else ""
              }
              standings_rows_snap <- map(seq_len(nrow(tabla_clasif_snap)), function(ri) {
                sr <- tabla_clasif_snap[ri, ]
                ded_val <- if ("puntos_deducidos" %in% names(sr) && !is.na(sr$puntos_deducidos)) as.integer(abs(sr$puntos_deducidos)) else 0L
                list(
                  pos = as.integer(sr$Pos),
                  team = as.character(entity_name_spans(sr$team)),
                  deduction = ded_val,
                  pts = as.integer(sr$Pts),
                  p = as.integer(sr$P),
                  w = as.integer(sr$W),
                  d = as.integer(sr$D),
                  l = as.integer(sr$L),
                  gd = as.integer(sr$GD),
                  zone = get_zone_for_pos(as.integer(sr$Pos)),
                  logo_path = get_club_logo_path(sr$team)
                )
              })
              standings_snapshot_payload <- list(
                comp_id = comp_id,
                comp_name = as.character(comp_name_spans(comp_info)),
                comp_name_base = as.character(comp_name_spans(comp_info, season_override = "")),
                season_display = season_disp_sub,
                round_label = round_label_sub_snap,
                theme = tema_tarjeta_clasificacion(comp_info$competicion_nombre),
                rows = standings_rows_snap,
                translations = list(
                  title = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["standings_title"]] %||% "Table"), IDIOMAS_SOPORTADOS),
                  season = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["player_season"]] %||% "Season"), IDIOMAS_SOPORTADOS),
                  col_pts = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["snapshot_col_pts"]] %||% "PTS"), IDIOMAS_SOPORTADOS),
                  col_p = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["snapshot_col_p"]] %||% "P"), IDIOMAS_SOPORTADOS),
                  col_w = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["snapshot_col_w"]] %||% "W"), IDIOMAS_SOPORTADOS),
                  col_d = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["snapshot_col_d"]] %||% "D"), IDIOMAS_SOPORTADOS),
                  col_l = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["snapshot_col_l"]] %||% "L"), IDIOMAS_SOPORTADOS),
                  col_gd = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["snapshot_col_gd"]] %||% "GD"), IDIOMAS_SOPORTADOS),
                  share_label = as.character(t_html("share_round"))
                )
              )
              standings_snapshot_script <- tags$script(
                type = "application/json",
                id = "standings-snapshot-data",
                HTML(jsonlite::toJSON(standings_snapshot_payload, auto_unbox = TRUE, na = "null", null = "null"))
              )
              standings_share_btn <- tags$button(
                id = "standings-share-btn",
                class = "comp-hub-share-btn",
                type = "button",
                HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><circle cx="18" cy="5" r="3"/><circle cx="6" cy="12" r="3"/><circle cx="18" cy="19" r="3"/><line x1="8.59" y1="13.51" x2="15.42" y2="17.49"/><line x1="15.41" y1="6.51" x2="8.59" y2="10.49"/></svg>'),
                tags$span(t_html("share_round"))
              )
            }

            contenido_tabla <- render_bloque_clasificacion_con_splits(comp_info, comp_id)
            contenido_clasificacion <- tagList(
              standings_snapshot_script,
              crear_cabecera_competicion(comp_info, "standings", has_standings_sub, has_scorers_sub, has_cards_sub, has_goalkeepers_sub),
              tags$div(
                class = "subpage-header-row",
                tags$h2(tagList(t_html("standings_title"), " - ", comp_name_spans(comp_info))),
                standings_share_btn
              ),
              contenido_tabla
            )
            nombre_archivo_clasif <- paste0(comp_id, "_", nombres_archivos_traducidos$clasificacion, ".html")
            save_page_html(crear_pagina_html(contenido_clasificacion, t("site_title"), "..", script_password_lang, current_page_id = "competitions", title_by_lang = title_map_for_comp(comp_info, "standings_title")), file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$competiciones, nombre_archivo_clasif))
            lista_botones_menu[[length(lista_botones_menu) + 1]] <- tags$a(href = nombre_archivo_clasif, class = "menu-button", t_html("standings_title"))
            # 1. Calcular minutos totales POSIBLES solo de partidos JUGADOS.
            minutos_totales_equipo_comp <- valid_partidos_df %>%
              filter(
                competicion_nombre == comp_info$competicion_nombre,
                competicion_temporada == comp_info$competicion_temporada,
                !is.na(id_partido), # Solo partidos con acta disputados
                !(es_programado %in% TRUE)
              ) %>%
              select(local, visitante, duracion_partido) %>%
              pivot_longer(cols = c(local, visitante), names_to = "tipo_equipo", values_to = "equipo") %>%
              group_by(equipo) %>%
              summarise(minutos_totales_posibles = sum(duracion_partido, na.rm = TRUE), .groups = "drop")

            # 2. Tabla unificada de porteras (sin split por % de minutos).
            # Una fila por jugadora+competici\u00f3n (como goleadoras), con TeamNames_mk "A / B".
            tabla_porteras_comp <- stats_porteras_por_comp_df %>%
              filter(competicion_id == comp_id) %>%
              left_join(jugadoras_stats_df %>% select(id, starts_with("PlayerName_")), by = "id") %>%
              left_join(goal_team_fallback_by_comp, by = c("competicion_id", "id")) %>%
              mutate(
                TeamNames_clean = non_empty_or_na(TeamNames_mk),
                LastTeam_clean = non_empty_or_na(LastTeam_mk),
                TeamNames_mk = coalesce(TeamNames_clean, LastTeam_clean, TeamNames_fallback),
                LastTeam_snap = coalesce(LastTeam_clean, LastTeam_fallback, trimws(sub("/.*$", "", coalesce(TeamNames_mk, ""))))
              ) %>%
              filter(Minutes > 0, !is.na(PlayerName_mk)) %>%
              select(id, Pos, starts_with("PlayerName_"), TeamNames_mk, LastTeam_snap, GA90, GA, Minutes, CS)
            if (nrow(tabla_porteras_comp) > 0) {
              # Determine GA base minutes for this competition's header label
              cat_norm_porteras <- normalizar_categoria_competicion(comp_info$categoria, comp_info$competicion_nombre)
              ga_base_minutos_header <- case_when(
                cat_norm_porteras %in% c("\u041a\u0430\u0434\u0435\u0442\u0438", "\u041a\u0430\u0434\u0435\u0442\u0441\u043a\u0430") ~ 60,
                cat_norm_porteras %in% c("\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438", "\u041c\u043b\u0430\u0434\u0438\u043d\u0441\u043a\u0430", "\u041f\u0435\u0442\u043b\u0438\u045a\u0430", "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430") ~ 80,
                TRUE ~ 90
              )
              ga_header_key <- paste0("gk_ga_", ga_base_minutos_header)
              generar_tabla_html_porteras <- function(df, table_id, ga_key) {
                if (is.null(df) || nrow(df) == 0) {
                  return(tags$p(t_html("no_data_in_category")))
                }
                tags$div(
                  class = "table-scroll-wrapper",
                  tags$table(
                    id = table_id,
                    `data-sort-col` = "0",
                    `data-sort-dir` = "asc",
                    tags$thead(tags$tr(
                      tags$th(class = "sortable-header asc", onclick = sprintf("sortTable('%s', 0, 'asc')", table_id), t_html("standings_pos")),
                      tags$th(t_html("player_type")),
                      tags$th(t_html("team_type")),
                      tags$th(class = "sortable-header", onclick = sprintf("sortTable('%s', 3, 'asc')", table_id), t_html(ga_key)),
                      tags$th(class = "sortable-header", onclick = sprintf("sortTable('%s', 4, 'asc')", table_id), t_html("gk_ga")),
                      tags$th(class = "sortable-header", onclick = sprintf("sortTable('%s', 5, 'desc')", table_id), t_html("stats_minutes")),
                      tags$th(class = "sortable-header", onclick = sprintf("sortTable('%s', 6, 'desc')", table_id), t_html("gk_cs"))
                    )),
                    tags$tbody(map(1:nrow(df), function(j) {
                      p <- df[j, ]
                      tags$tr(tags$td(p$Pos), tags$td(tags$a(href = file.path("..", nombres_carpetas_relativos$jugadoras, paste0(p$id, ".html")), player_name_spans_from_row(p))), tags$td(render_team_names(p$TeamNames_mk)), tags$td(format(round(p$GA90, 2), nsmall = 2)), tags$td(p$GA), tags$td(p$Minutes), tags$td(p$CS))
                    }))
                  )
                )
              }
              gk_snapshot_script <- NULL
              gk_share_btn <- NULL
              if (!is_baraz_sub && nrow(tabla_porteras_comp) > 0L) {
                top5_gk <- head(tabla_porteras_comp, 5L)
                gk_snap_list <- map(seq_len(nrow(top5_gk)), function(gi) {
                  gr <- top5_gk[gi, ]
                  list(
                    pos = as.integer(gr$Pos),
                    name = as.character(player_name_spans_from_row(gr)),
                    cs = as.integer(gr$CS),
                    ga90 = format(round(gr$GA90, 2), nsmall = 2),
                    mins = as.integer(gr$Minutes),
                    logo_path = if (!is.na(gr$LastTeam_snap) && nzchar(gr$LastTeam_snap)) get_club_logo_path(gr$LastTeam_snap) else ""
                  )
                })
                ga_snap_key <- paste0("snapshot_gk_ga_hdr_", ga_base_minutos_header)
                gk_snapshot_payload <- list(
                  comp_id = comp_id,
                  comp_name = as.character(comp_name_spans(comp_info)),
                  comp_name_base = as.character(comp_name_spans(comp_info, season_override = "")),
                  season_display = season_disp_sub,
                  round_label = round_label_sub_snap,
                  theme = tema_tarjeta_porteras(comp_info$competicion_nombre),
                  goalkeepers = gk_snap_list,
                  translations = list(
                    title = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["gk_stats_short"]] %||% "Goalkeepers"), IDIOMAS_SOPORTADOS),
                    season = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["player_season"]] %||% "Season"), IDIOMAS_SOPORTADOS),
                    col_cs = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["snapshot_gk_cs_hdr"]] %||% "clean|sheets"), IDIOMAS_SOPORTADOS),
                    col_ga = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][[ga_snap_key]] %||% "goals /|90 min"), IDIOMAS_SOPORTADOS),
                    col_mins = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["snapshot_gk_mins_hdr"]] %||% "minutes|played"), IDIOMAS_SOPORTADOS),
                    footnote = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["snapshot_gk_footnote"]] %||% ""), IDIOMAS_SOPORTADOS),
                    share_label = as.character(t_html("share_round"))
                  )
                )
                gk_snapshot_script <- tags$script(
                  type = "application/json",
                  id = "goalkeepers-snapshot-data",
                  HTML(jsonlite::toJSON(gk_snapshot_payload, auto_unbox = TRUE, na = "null", null = "null"))
                )
                gk_share_btn <- tags$button(
                  id = "goalkeepers-share-btn",
                  class = "comp-hub-share-btn",
                  type = "button",
                  HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><circle cx="18" cy="5" r="3"/><circle cx="6" cy="12" r="3"/><circle cx="18" cy="19" r="3"/><line x1="8.59" y1="13.51" x2="15.42" y2="17.49"/><line x1="15.41" y1="6.51" x2="8.59" y2="10.49"/></svg>'),
                  tags$span(t_html("share_round"))
                )
              }
              contenido_porteras <- tagList(
                gk_snapshot_script,
                crear_cabecera_competicion(comp_info, "goalkeepers", has_standings_sub, has_scorers_sub, has_cards_sub, has_goalkeepers_sub),
                tags$div(
                  class = "subpage-header-row",
                  tags$h2(tagList(t_html("goalkeepers_title"), " - ", comp_name_spans(comp_info))),
                  gk_share_btn
                ),
                generar_tabla_html_porteras(tabla_porteras_comp, "tabla-porteras", ga_header_key)
              )
              nombre_archivo_porteras <- paste0(comp_id, "_golmanki.html")
              save_page_html(crear_pagina_html(contenido_porteras, t("site_title"), "..", script_password_lang, current_page_id = "competitions", title_by_lang = title_map_for_comp(comp_info, "goalkeepers_title")), file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$competiciones, nombre_archivo_porteras))
              lista_botones_menu[[length(lista_botones_menu) + 1]] <- tags$a(href = nombre_archivo_porteras, class = "menu-button", t_html("goalkeepers_title"))
            }

            partidos_comp_ids <- unique(na.omit(partidos_comp$id_partido))
            red_split_comp_df <- if (length(partidos_comp_ids) > 0L && exists("tarjetas_df_unificado") && nrow(tarjetas_df_unificado) > 0L) {
              tarjetas_df_unificado %>%
                filter(id_partido %in% partidos_comp_ids, !is.na(id), !(es_cancelado %in% TRUE)) %>%
                group_by(id) %>%
                summarise(
                  SecondYellows = sum(tipo == "Roja" & coalesce(motivo, "") == "Doble amarilla", na.rm = TRUE),
                  DirectReds = sum(tipo == "Roja" & coalesce(motivo, "") != "Doble amarilla", na.rm = TRUE),
                  .groups = "drop"
                )
            } else {
              tibble(id = character(), SecondYellows = integer(), DirectReds = integer())
            }

            tabla_sanciones_comp <- stats_sanciones_por_comp_df %>%
              filter(competicion_id == comp_id) %>%
              left_join(jugadoras_stats_df %>% select(id, starts_with("PlayerName_")), by = "id") %>%
              left_join(goal_team_fallback_by_comp, by = c("competicion_id", "id")) %>%
              left_join(apps_mins_comp_df %>% select(id, Played), by = "id") %>%
              left_join(red_split_comp_df, by = "id") %>%
              mutate(
                TeamNames_clean = non_empty_or_na(TeamNames_mk),
                LastTeam_clean = non_empty_or_na(LastTeam_mk),
                TeamNames_mk = coalesce(TeamNames_clean, LastTeam_clean, TeamNames_fallback),
                SecondYellows = replace_na(SecondYellows, 0L),
                DirectReds = replace_na(DirectReds, 0L)
              ) %>%
              filter(!is.na(PlayerName_mk)) %>%
              select(Pos, id, starts_with("PlayerName_"), TeamNames_mk, Played, YellowCards, SecondYellows, DirectReds)

            contenido_sanciones <- tagList(
              crear_cabecera_competicion(comp_info, "cards", has_standings_sub, has_scorers_sub, has_cards_sub, has_goalkeepers_sub),
              tags$h2(tagList(t_html("disciplinary_title"), " - ", comp_name_spans(comp_info))),
              tags$div(
                class = "table-scroll-wrapper",
                tags$table(
                  id = "tabla-disciplina",
                  `data-sort-col` = "0",
                  `data-sort-dir` = "asc",
                  tags$thead(tags$tr(
                    tags$th(class = "sortable-header asc", onclick = "sortTable('tabla-disciplina', 0, 'asc')", t_html("standings_pos")),
                    tags$th(t_html("player_type")),
                    tags$th(t_html("team_type")),
                    tags$th(class = "sortable-header", onclick = "sortTable('tabla-disciplina', 3, 'desc')", t_html("player_apps_short")),
                    tags$th(class = "sortable-header", onclick = "sortTable('tabla-disciplina', 4, 'desc')", HTML("<span class='card-yellow'></span>")),
                    tags$th(class = "sortable-header", onclick = "sortTable('tabla-disciplina', 5, 'desc')", HTML("<span class='card-yellow-red'></span>")),
                    tags$th(class = "sortable-header", onclick = "sortTable('tabla-disciplina', 6, 'desc')", HTML("<span class='card-red'></span>"))
                  )),
                  tags$tbody(if (nrow(tabla_sanciones_comp) > 0L) {
                    map(seq_len(nrow(tabla_sanciones_comp)), function(j) {
                      s <- tabla_sanciones_comp[j, ]
                      tags$tr(
                        tags$td(s$Pos),
                        tags$td(tags$a(href = file.path("..", nombres_carpetas_relativos$jugadoras, paste0(s$id, ".html")), player_name_spans_from_row(s))),
                        tags$td(render_team_names(s$TeamNames_mk)),
                        tags$td(if (is.na(s$Played)) "-" else s$Played),
                        tags$td(s$YellowCards),
                        tags$td(s$SecondYellows),
                        tags$td(s$DirectReds)
                      )
                    })
                  } else {
                    tags$tr(tags$td(colspan = "7", t_html("disciplinary_no_cards_message")))
                  })
                )
              )
            )
            nombre_archivo_sanciones <- paste0(comp_id, "_", nombres_archivos_traducidos$sanciones, ".html")
            save_page_html(crear_pagina_html(contenido_sanciones, t("site_title"), "..", script_password_lang, current_page_id = "competitions", title_by_lang = title_map_for_comp(comp_info, "disciplinary_title")), file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$competiciones, nombre_archivo_sanciones))
            lista_botones_menu[[length(lista_botones_menu) + 1]] <- tags$a(href = nombre_archivo_sanciones, class = "menu-button", t_html("disciplinary_title"))
          }

          # ========================================================================
          # == INICIO: NUEVO C\u00d3DIGO PARA GENERAR EL "HUB" DE LA COMPETICI\u00d3N (v2 - Corregido)
          # ========================================================================
          message(paste0("\u00a0 \u00a0 \u00a0 \u00a0 > Generating new Competition Hub for: ", comp_id))

          # --- 0. Definir nombres de archivo por adelantado para evitar errores ---
          nombre_archivo_goleadoras <- paste0(comp_id, "_", nombres_archivos_traducidos$goleadoras, ".html")
          nombre_archivo_sanciones <- paste0(comp_id, "_", nombres_archivos_traducidos$sanciones, ".html")
          nombre_archivo_porteras <- paste0(comp_id, "_golmanki.html")
          nombre_archivo_clasif <- paste0(comp_id, "_", nombres_archivos_traducidos$clasificacion, ".html")

          # --- 1. Logo helper \u2014 uses centralized get_club_logo_path() from 08_functions.R
          get_logo_path_relativo <- function(nombre_equipo_mk) get_club_logo_path(nombre_equipo_mk, size = "sm")

          # --- 2. Preparar datos de jornadas (regla temporal 3 días vs. 2 días en Europe/Skopje) ---
          jornada_por_defecto_raw <- seleccionar_jornada_por_defecto_hub(partidos_comp, jornadas_comp)

          datos_jornadas_json <- map(jornadas_comp, function(j) {
            partidos_jornada <- partidos_comp %>%
              filter(jornada == j) %>%
              ordenar_partidos_jornada()

            partidos_data <- map(1:nrow(partidos_jornada), function(k) {
              partido <- partidos_jornada[k, ]
              is_placeholder_match <- is.na(partido$id_partido)
              is_scheduled_match <- isTRUE(partido$es_programado)

              local_name <- entidades_df_lang$current_lang_name[match(partido$local, entidades_df_lang$original_name)]
              visitante_name <- entidades_df_lang$current_lang_name[match(partido$visitante, entidades_df_lang$original_name)]

              is_cancelled <- isTRUE(partido$es_cancelado)
              is_official <- isTRUE(partido$es_resultado_oficial)
              hora_limpia_hub <- if (!is.na(partido$hora)) trimws(as.character(partido$hora)) else NA_character_
              if (!is.na(hora_limpia_hub) && (hora_limpia_hub == "" || hora_limpia_hub == "00:00")) hora_limpia_hub <- NA_character_

              resultado_texto <- if (is_cancelled && !is_official) {
                t("match_cancelled")
              } else if (is_scheduled_match) {
                if (!is.na(hora_limpia_hub)) hora_limpia_hub else " - "
              } else if (is_placeholder_match) {
                if (!is.na(hora_limpia_hub)) hora_limpia_hub else " - "
              } else {
                res_base <- paste0(partido$goles_local, "-", partido$goles_visitante)
                if (!is.na(partido$penales_local)) res_base <- sprintf("%s (%s-%s)", res_base, partido$penales_local, partido$penales_visitante)
                if (is_official) res_base <- paste0(res_base, "*")
                res_base
              }

              lugar_partido_mk <- estadio_info_mk <- estadios_df %>%
                filter(
                  id_partido == partido$id_partido,
                  !is.na(estadio),
                  nzchar(trimws(as.character(estadio))),
                  toupper(trimws(as.character(estadio))) != "NA"
                ) %>%
                pull(estadio)
              lugar_partido_lang <- if (length(lugar_partido_mk) > 0) {
                (entidades_df_lang %>% filter(original_name == lugar_partido_mk[1]))$current_lang_name[1]
              } else {
                NA_character_
              }

              # Goal scorers for share snapshot
              goles_local_list <- list()
              goles_visitante_list <- list()
              if (exists("goles_df_unificado") && "id_partido" %in% names(goles_df_unificado) && !is.na(partido$id_partido) && !is_placeholder_match && !is_scheduled_match && (!is_cancelled || is_official)) {
                goles_match <- goles_df_unificado %>%
                  filter(id_partido == partido$id_partido, tipo %in% c("Normal", "Autogol")) %>%
                  left_join(jugadoras_lang_df, by = "id") %>%
                  left_join(apariciones_equipo_hub_map, by = c("id_partido", "id"))
                if (nrow(goles_match) > 0) {
                  if (!"equipo_acreditado" %in% names(goles_match)) {
                    goles_match <- goles_match %>% mutate(equipo_acreditado = NA_character_)
                  }
                  if (!"equipo_jugadora" %in% names(goles_match)) {
                    goles_match <- goles_match %>% mutate(equipo_jugadora = NA_character_)
                  }
                  local_norm <- norm_club_hub(partido$local)
                  visitante_norm <- norm_club_hub(partido$visitante)
                  goles_match <- goles_match %>%
                    mutate(
                      eq_ac_lower = tolower(str_squish(as.character(equipo_acreditado)))
                    ) %>%
                    left_join(entidades_club_hub_map, by = c("eq_ac_lower" = "tname_norm")) %>%
                    mutate(
                      is_autogol = tipo == "Autogol",
                      eq_jug_norm = norm_club_hub(equipo_jugadora),
                      eq_ac_norm = norm_club_hub(coalesce(original_name, equipo_acreditado)),
                      # Determine the scorer's own team first (apariciones_df -> equipo_jugadora)
                      is_player_local = case_when(
                        !is.na(equipo_ap) & equipo_ap == partido$local ~ TRUE,
                        !is.na(equipo_ap) & equipo_ap == partido$visitante ~ FALSE,
                        !is.na(eq_jug_norm) & nzchar(eq_jug_norm) & eq_jug_norm == local_norm ~ TRUE,
                        !is.na(eq_jug_norm) & nzchar(eq_jug_norm) & eq_jug_norm == visitante_norm ~ FALSE,
                        !is.na(eq_jug_norm) & nzchar(local_norm) & str_detect(eq_jug_norm, fixed(local_norm)) ~ TRUE,
                        !is.na(eq_jug_norm) & nzchar(visitante_norm) & str_detect(eq_jug_norm, fixed(visitante_norm)) ~ FALSE,
                        TRUE ~ NA
                      ),
                      # Fallback beneficiary side from equipo_acreditado (already the credited team on Autogol)
                      ac_for_local = case_when(
                        !is.na(original_name) & original_name == partido$local ~ TRUE,
                        !is.na(original_name) & original_name == partido$visitante ~ FALSE,
                        !is.na(eq_ac_norm) & nzchar(eq_ac_norm) & eq_ac_norm == local_norm ~ TRUE,
                        !is.na(eq_ac_norm) & nzchar(eq_ac_norm) & eq_ac_norm == visitante_norm ~ FALSE,
                        !is.na(eq_ac_norm) & nzchar(local_norm) & str_detect(eq_ac_norm, fixed(local_norm)) ~ TRUE,
                        !is.na(eq_ac_norm) & nzchar(visitante_norm) & str_detect(eq_ac_norm, fixed(visitante_norm)) ~ FALSE,
                        TRUE ~ NA
                      ),
                      goal_for_local = if_else(
                        !is.na(is_player_local),
                        if_else(is_autogol, !is_player_local, is_player_local),
                        ac_for_local
                      ),
                      minuto_num = suppressWarnings(as.numeric(minuto)),
                      minuto_sort = vapply(minuto_num, calcular_minuto_sort, numeric(1))
                    ) %>%
                    arrange(minuto_sort)

                  format_hub_goal_item <- function(g) {
                    nombre_html <- if ("PlayerName_mk" %in% names(g) && !is.na(g$PlayerName_mk) && nzchar(trimws(g$PlayerName_mk))) {
                      as.character(player_name_spans_from_row(g))
                    } else if ("jugadora" %in% names(g) && !is.na(g$jugadora) && nzchar(trimws(g$jugadora))) {
                      as.character(entity_name_spans(g$jugadora))
                    } else {
                      as.character(player_name_spans_from_row(g))
                    }
                    min_txt <- if ("minuto" %in% names(g) && !is.na(g$minuto) && nzchar(trimws(as.character(g$minuto)))) {
                      m_num <- suppressWarnings(as.numeric(g$minuto))
                      m_fmt <- if (!is.na(m_num)) formatear_minuto_partido(m_num) else as.character(g$minuto)
                      paste0(m_fmt, "'")
                    } else {
                      ""
                    }
                    list(
                      nombre = nombre_html,
                      minuto = min_txt,
                      is_autogol = isTRUE(g$is_autogol)
                    )
                  }

                  goles_local_df <- goles_match %>% filter(goal_for_local %in% TRUE)
                  goles_visitante_df <- goles_match %>% filter(goal_for_local %in% FALSE)
                  if (nrow(goles_local_df) > 0) {
                    goles_local_list <- map(seq_len(nrow(goles_local_df)), function(gi) format_hub_goal_item(goles_local_df[gi, ]))
                  }
                  if (nrow(goles_visitante_df) > 0) {
                    goles_visitante_list <- map(seq_len(nrow(goles_visitante_df)), function(gi) format_hub_goal_item(goles_visitante_df[gi, ]))
                  }
                }
              }

              list(
                id_partido = partido$id_partido,
                local_lang = as.character(entity_name_spans(partido$local)),
                visitante_lang = as.character(entity_name_spans(partido$visitante)),
                local_slug = generar_slug_club(partido$local),
                visitante_slug = generar_slug_club(partido$visitante),
                local_logo_path = get_logo_path_relativo(partido$local),
                visitante_logo_path = get_logo_path_relativo(partido$visitante),
                resultado = resultado_texto,
                lugar_lang = if (length(lugar_partido_mk) > 0) as.character(entity_name_spans(lugar_partido_mk[1])) else NA_character_,
                fecha = partido$fecha %||% NA_character_,
                hora = if (!is.na(hora_limpia_hub)) hora_limpia_hub else NA_character_,
                es_programado = is_scheduled_match,
                es_cancelado = isTRUE(partido$es_cancelado),
                es_resultado_oficial = isTRUE(partido$es_resultado_oficial),
                goles_local = goles_local_list,
                goles_visitante = goles_visitante_list
              )
            })

            list(
              jornada_nombre = {
                clave_jornada_copa <- unname(mapa_claves_ronda_copa[str_squish(as.character(j))])
                if (is_friendly_comp) {
                  as.character(j)
                } else if (is_cup) {
                  as.character(etiqueta_jornada_por_clave(clave_jornada_copa, j))
                } else {
                  as.character(tagList(t_html("round_prefix"), " ", j))
                }
              },
              jornada_id_raw = j,
              jornada_label = if (is_friendly_comp) {
                as.character(j)
              } else if (is_cup) {
                as.character(etiqueta_jornada_por_clave(unname(mapa_claves_ronda_copa[str_squish(as.character(j))]), j))
              } else {
                as.character(tagList(lapply(IDIOMAS_SOPORTADOS, function(l) {
                  palabra_ronda <- textos[[l]][["round_prefix"]] %||% ""
                  valor_ronda <- if (identical(l, "mk")) {
                    paste0(j, ". ", tolower(palabra_ronda))
                  } else {
                    paste0(tolower(palabra_ronda), " ", j)
                  }
                  tags$span(class = paste0("lang-", l), valor_ronda)
                })))
              },
              partidos = partidos_data
            )
          })

          # --- 3. Preparar datos de ESTAD\u00cdSTICAS (Top 5) ---

          datos_top_goleadoras <- stats_goleadoras_por_comp_df %>%
            filter(competicion_id == comp_id) %>%
            left_join(jugadoras_stats_df %>% select(id, starts_with("PlayerName_")), by = "id") %>%
            left_join(goal_team_fallback_by_comp, by = c("competicion_id", "id")) %>%
            mutate(
              LastTeam_clean = non_empty_or_na(LastTeam_mk),
              LastTeam_mk = coalesce(LastTeam_clean, LastTeam_fallback, TeamNames_fallback)
            ) %>%
            filter(!is.na(PlayerName_mk)) %>%
            head(5) %>%
            rowwise() %>%
            mutate(
              PlayerName = as.character(player_name_spans_from_row(pick(everything()))),
              TeamName = as.character(render_team_names_text(LastTeam_mk)),
              id_jugadora = id, 
              id_equipo_mk = LastTeam_mk,
              link_jugadora = file.path("..", nombres_carpetas_relativos$jugadoras, paste0(id_jugadora, ".html")),
              link_equipo = file.path("..", nombres_carpetas_relativos$timovi, paste0(generar_slug_club(id_equipo_mk), ".html"))
            ) %>%
            select(Pos, PlayerName, TeamName, Goals, id_jugadora, id_equipo_mk, link_jugadora, link_equipo)

          datos_top_tarjetas <- stats_sanciones_por_comp_df %>%
            filter(competicion_id == comp_id) %>%
            left_join(jugadoras_stats_df %>% select(id, starts_with("PlayerName_")), by = "id") %>%
            left_join(goal_team_fallback_by_comp, by = c("competicion_id", "id")) %>%
            mutate(
              LastTeam_clean = non_empty_or_na(LastTeam_mk),
              LastTeam_mk = coalesce(LastTeam_clean, LastTeam_fallback, TeamNames_fallback)
            ) %>%
            filter(!is.na(PlayerName_mk)) %>%
            head(5) %>%
            rowwise() %>%
            mutate(
              PlayerName = as.character(player_name_spans_from_row(pick(everything()))),
              TeamName = as.character(render_team_names_text(LastTeam_mk)),
              id_jugadora = id,
              id_equipo_mk = LastTeam_mk,
              link_jugadora = file.path("..", nombres_carpetas_relativos$jugadoras, paste0(id_jugadora, ".html")),
              link_equipo = file.path("..", nombres_carpetas_relativos$timovi, paste0(generar_slug_club(id_equipo_mk), ".html"))
            ) %>%
            select(Pos, PlayerName, TeamName, YellowCards, RedCards, id_jugadora, id_equipo_mk, link_jugadora, link_equipo)

          minutos_totales_equipo_comp <- valid_partidos_df %>%
            filter(
              competicion_nombre == comp_info$competicion_nombre,
              competicion_temporada == comp_info$competicion_temporada,
              !is.na(id_partido),
              !(es_programado %in% TRUE)
            ) %>%
            select(local, visitante, duracion_partido) %>%
            pivot_longer(cols = c(local, visitante), names_to = "tipo_equipo", values_to = "equipo") %>%
            group_by(equipo) %>%
            summarise(minutos_totales_posibles = sum(duracion_partido, na.rm = TRUE), .groups = "drop")

          datos_top_porteras <- stats_porteras_por_comp_df %>%
            filter(competicion_id == comp_id, Minutes > 0) %>%
            left_join(jugadoras_stats_df %>% select(id, starts_with("PlayerName_")), by = "id") %>%
            left_join(goal_team_fallback_by_comp, by = c("competicion_id", "id")) %>%
            mutate(
              LastTeam_clean = non_empty_or_na(LastTeam_mk),
              LastTeam_mk = coalesce(LastTeam_clean, LastTeam_fallback, TeamNames_fallback)
            ) %>%
            filter(!is.na(PlayerName_mk)) %>%
            arrange(desc(CS), GA90, desc(Minutes)) %>%
            head(5) %>%
            rowwise() %>%
            mutate(
              PlayerName = as.character(player_name_spans_from_row(pick(everything()))),
              TeamName = as.character(render_team_names_text(LastTeam_mk)),
              id_jugadora = id,
              id_equipo_mk = LastTeam_mk,
              link_jugadora = file.path("..", nombres_carpetas_relativos$jugadoras, paste0(id_jugadora, ".html")),
              link_equipo = file.path("..", nombres_carpetas_relativos$timovi, paste0(generar_slug_club(id_equipo_mk), ".html"))
            ) %>%
            select(Pos, PlayerName, TeamName, GA90, CS, id_jugadora, id_equipo_mk, link_jugadora, link_equipo)

          # --- 4. Preparar datos de CLASIFICACI\u00d3N (HTML completo con Total | Casa | Fuera) ---
          bloque_html_clasificacion <- if (!is_cup && !is_friendly_comp && !is_placeholder_only_comp) {
            contenido_tabla <- render_bloque_clasificacion_con_splits(comp_info, comp_id)
            tagList(
              tags$div(
                class = "comp-hub-section-header",
                tags$a(
                  href = nombre_archivo_clasif, class = "comp-hub-title-link",
                  tags$h3(class = "comp-hub-section-title", t_html("standings_title"))
                )
              ),
              contenido_tabla
            )
          } else {
            NULL
          }

          # --- 5. Incrustar todo en un paquete JSON ---
          comp_category_key_hub <- obtener_clave_categoria_partido(
            comp_info$categoria[1],
            comp_info$competicion_nombre[1]
          )
          datos_completos_hub_json <- toJSON(list(
            jornadas_data = datos_jornadas_json,
            jornada_por_defecto_raw = jornada_por_defecto_raw,
            stats_goleadoras = datos_top_goleadoras,
            stats_tarjetas = datos_top_tarjetas,
            stats_porteras = datos_top_porteras,
            comp_name = as.character(comp_name_spans(comp_info)),
            comp_name_base = as.character(comp_name_spans(comp_info, season_override = "")),
            comp_temporada = as.character(comp_info$competicion_temporada %||% ""),
            comp_slug = generar_id_seguro(comp_info$competicion_nombre),
            category_key = comp_category_key_hub,
            theme = tema_tarjeta_partido(comp_info$competicion_nombre),
            next_theme = tema_tarjeta_proxima(comp_info$competicion_nombre),
            links = list(
              goleadoras = nombre_archivo_goleadoras,
              tarjetas = nombre_archivo_sanciones,
              porteras = nombre_archivo_porteras,
              clasificacion = if (!is.null(bloque_html_clasificacion)) nombre_archivo_clasif else NA_character_
            ),
            translations = list(
              scorers = as.character(t_html("scorers_title")),
              cards = as.character(t_html("disciplinary_title")),
              goalkeepers = as.character(t_html("goalkeepers_title")),
              see_all = as.character(t_html("see_full_list")),
              stadium = gsub(">\\s+<", "><", as.character(t_html("match_stadium"))),
              match_cancelled = as.character(t_html("match_cancelled")),
              no_matches_in_round = as.character(t_html("match_timeline_no_events")),
              share_round = as.character(t_html("share_round")),
              h2h_label = as.character(t_html("team_tab_h2h")),
              results_title = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["match_header_results"]] %||% "Results"), IDIOMAS_SOPORTADOS),
              next_round_title = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["next_round_title"]] %||% "Next round"), IDIOMAS_SOPORTADOS),
              own_goal = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["own_goal_label"]] %||% "(OG)"), IDIOMAS_SOPORTADOS),
              season = as.character(t_html("player_season"))
            )
          ), auto_unbox = TRUE, na = "null", null = "null")

          script_datos_hub_json <- tags$script(
            id = "competition-hub-data",
            type = "application/json",
            HTML(datos_completos_hub_json)
          )

          # --- 6. Construir el esqueleto HTML del Hub ---
          if (is_cup) {
            panel_goleadoras_copa <- tagList(
              tags$div(
                class = "comp-hub-section-header",
                tags$h3(class = "comp-hub-section-title", t_html("scorers_title")),
                tags$a(href = nombre_archivo_goleadoras, class = "comp-hub-see-all-link", tagList(t_html("all_results_link"), " >"))
              ),
              tags$div(id = "comp-hub-stats-content-goleadoras", class = "comp-hub-tab-panel active")
            )
            cuadro_copa_html <- construir_cuadro_copa_html(partidos_comp, mapa_claves_ronda_copa)

            contenido_hub_final <- tagList(
              crear_cabecera_competicion(comp_info, "hub", has_standings_sub, has_scorers_sub, has_cards_sub, has_goalkeepers_sub),
              tags$h2(comp_name_spans(comp_info)),

              tags$div(
                class = "comp-hub-container",
                tags$div(
                  class = "comp-hub-left-col",
                  tags$div(
                    class = "comp-hub-section-header",
                    tags$a(
                      href = nombre_archivo_partidos, class = "comp-hub-title-link",
                      tags$h3(class = "comp-hub-section-title", t_html("schedule_title"))
                    ),
                    tags$a(href = nombre_archivo_partidos, class = "comp-hub-see-all-link", tagList(t_html("all_results_link"), " >")),
                    tags$button(
                      id = "comp-hub-share-btn",
                      class = "comp-hub-share-btn",
                      HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><circle cx="18" cy="5" r="3"></circle><circle cx="6" cy="12" r="3"></circle><circle cx="18" cy="19" r="3"></circle><line x1="8.59" y1="13.51" x2="15.42" y2="17.49"></line><line x1="15.41" y1="6.51" x2="8.59" y2="10.49"></line></svg>'),
                      t_html("share_round")
                    )
                  ),
                  tags$div(
                    class = "comp-hub-schedule-nav",
                    tags$button(id = "comp-hub-prev-round", class = "comp-hub-nav-arrow", "\u2039"),
                    tags$select(id = "comp-hub-round-select", class = "comp-hub-round-select", `aria-label` = "Round", style = "display: none;"),
                    tags$h4(id = "comp-hub-round-title", ""),
                    tags$button(id = "comp-hub-next-round", class = "comp-hub-nav-arrow", "\u203a")
                  ),
                  tags$div(id = "comp-hub-schedule-matches")
                ),

                tags$div(
                  class = "comp-hub-right-col",
                  panel_goleadoras_copa
                )
              ),
              cuadro_copa_html
            )
          } else {
            contenido_hub_final <- tagList(
              crear_cabecera_competicion(comp_info, "hub", has_standings_sub, has_scorers_sub, has_cards_sub, has_goalkeepers_sub),
              tags$h2(comp_name_spans(comp_info)),

              tags$div(
                class = "comp-hub-container",
                tags$div(
                  class = "comp-hub-left-col",
                  tags$div(
                    class = "comp-hub-section-header",
                    tags$a(
                      href = nombre_archivo_partidos, class = "comp-hub-title-link",
                      tags$h3(class = "comp-hub-section-title", t_html("schedule_title"))
                    ),
                    tags$a(href = nombre_archivo_partidos, class = "comp-hub-see-all-link", tagList(t_html("all_results_link"), " >")),
                    tags$button(
                      id = "comp-hub-share-btn",
                      class = "comp-hub-share-btn",
                      HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round"><circle cx="18" cy="5" r="3"></circle><circle cx="6" cy="12" r="3"></circle><circle cx="18" cy="19" r="3"></circle><line x1="8.59" y1="13.51" x2="15.42" y2="17.49"></line><line x1="15.41" y1="6.51" x2="8.59" y2="10.49"></line></svg>'),
                      t_html("share_round")
                    )
                  ),
                  tags$div(
                    class = "comp-hub-schedule-nav",
                    tags$button(id = "comp-hub-prev-round", class = "comp-hub-nav-arrow", "\u2039"),
                    tags$select(id = "comp-hub-round-select", class = "comp-hub-round-select", `aria-label` = "Round", style = "display: none;"),
                    tags$h4(id = "comp-hub-round-title", ""),
                    tags$button(id = "comp-hub-next-round", class = "comp-hub-nav-arrow", "\u203a")
                  ),
                  tags$div(id = "comp-hub-schedule-matches")
                ),

                tags$div(
                  class = "comp-hub-right-col",
                  tags$nav(
                    class = "comp-hub-stats-tabs",
                    tags$button(class = "comp-hub-tab-btn active", "data-tab" = "goleadoras", t_html("scorers_title")),
                    tags$button(class = "comp-hub-tab-btn", "data-tab" = "tarjetas", t_html("disciplinary_title")),
                    tags$button(class = "comp-hub-tab-btn", "data-tab" = "porteras", t_html("gk_stats_short"))
                  ),
                  # Contenedores para cada pesta\u00f1a
                  tags$div(id = "comp-hub-stats-content-goleadoras", class = "comp-hub-tab-panel active"),
                  tags$div(id = "comp-hub-stats-content-tarjetas", class = "comp-hub-tab-panel"),
                  tags$div(id = "comp-hub-stats-content-porteras", class = "comp-hub-tab-panel")
                )
              ),

              # Fila Inferior (Clasificaci\u00f3n)
              tags$div(
                class = "comp-hub-bottom-row",
                bloque_html_clasificacion # El HTML de la clasificaci\u00f3n se inserta directamente
              )
            )
          } # Fin del if/else (is_cup)


          # --- 7. Guardar la p\u00e1gina ---
          pagina_hub_final <- crear_pagina_html(
            contenido_hub_final,
            t("site_title"),
            "..",
            script_password_lang,
            current_page_id = "competitions",
            title_by_lang = title_map_for_comp(comp_info)
          )

          # A\u00f1adir el JSON al body
          pagina_hub_final$children[[2]]$children <- tagAppendChildren(
            pagina_hub_final$children[[2]]$children,
            script_datos_hub_json
          )

          save_page_html(
            pagina_hub_final,
            file = file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$competiciones, paste0(comp_id, ".html"))
          )

          # ========================================================================
          # == FIN: NUEVO C\u00d3DIGO PARA GENERAR EL "HUB" DE LA COMPETICI\u00d3N (v2 - Corregido)
          # ========================================================================
        }
      })
    }

    # 13.1.23. Generate Individual Profile Pages.
    if (GENERAR_PERFILES_PARTIDO) {
      indices_partidos <- which(
        !is.na(partidos_df$id_partido) &
          !(partidos_df$es_programado %in% TRUE) &
          !(sapply(seq_len(nrow(partidos_df)), function(i) isTRUE(partidos_df$es_cancelado[i])) &
            !sapply(seq_len(nrow(partidos_df)), function(i) isTRUE(partidos_df$es_resultado_oficial[i]))) & # Skip cancelled-only, keep official results
          (full_rebuild_needed | partidos_df$id_partido %in% affected_match_ids)
      )
      n_partidos <- length(indices_partidos)
      message(sprintf("   > Generating %d match profiles in parallel...", n_partidos))
      # Pre-package per-match data to avoid exporting resultados_exitosos
      # (50+ MB) to every parallel worker
      resultados_por_id <- setNames(
        resultados_exitosos,
        vapply(resultados_exitosos, \(x) x$partido_info$id_partido, character(1))
      )
      datos_por_partido <- lapply(indices_partidos, function(i) {
        id_p <- partidos_df$id_partido[i]
        list(
          i = i,
          resumen = resultados_por_id[[id_p]]
        )
      })
      rm(resultados_por_id)
      if (n_partidos > 0) {
        with_progress({
          p_partidos <- progressor(steps = n_partidos)
          future_lapply(datos_por_partido, function(pkt) {
            i <- pkt$i
            resumen_partido <- pkt$resumen
            partido_info <- partidos_df[i, ]
            id_p <- partido_info$id_partido

            local_name_spans <- entity_name_spans(partido_info$local)
            visitante_name_spans <- entity_name_spans(partido_info$visitante)

            cronologia <- generar_cronologia_df(id_p, resumen_partido, entidades_all_lang_df, jugadoras_all_lang_df)
            arbitros_partido_mk <- if (exists("arbitros_df") && "id_partido" %in% names(arbitros_df)) {
              arbitros_df %>% filter(id_partido == id_p)
            } else {
              tibble()
            }
            arbitros_partido_lang <- if (nrow(arbitros_partido_mk) > 0 && exists("entidades_df_lang")) {
              arb_lang <- arbitros_partido_mk %>% left_join(entidades_df_lang, by = c("ime" = "original_name"))
              role_order <- c("referee_main", "referee_asst1", "referee_asst2", "referee_asst4", "var_referee", "var_assistant", "var_operator", "match_delegate", "match_kontrolor")
              arb_lang %>% mutate(role_order = match(uloga, role_order, nomatch = length(role_order) + 1)) %>%
                arrange(role_order, row_number()) %>%
                select(-role_order)
            } else {
              tibble()
            }

            staff_partido <- if (exists("staff_df") && "id_partido" %in% names(staff_df)) {
              staff_df %>% filter(id_partido == id_p)
            } else {
              tibble()
            }

            estadio_info_mk <- if (exists("estadios_df") && "id_partido" %in% names(estadios_df)) {
              estadios_df %>%
                filter(
                  id_partido == id_p,
                  !is.na(estadio),
                  nzchar(trimws(as.character(estadio))),
                  toupper(trimws(as.character(estadio))) != "NA"
                ) %>%
                head(1)
            } else {
              tibble()
            }
            estadio_name_spans <- if (nrow(estadio_info_mk) > 0) entity_name_spans(estadio_info_mk$estadio) else t_html("match_unknown")

            goles_partido <- if (exists("goles_df_unificado") && "id_partido" %in% names(goles_df_unificado)) {
              goles_df_unificado %>%
                filter(id_partido == id_p) %>%
                left_join(jugadoras_lang_df, by = "id")
            } else {
              tibble()
            }

normalize_team_name <- function(x) {
  x <- as.character(x)
  x <- tolower(x)
  x <- str_replace_all(x, "[[:space:]]+", " ")
  x <- str_trim(x)
  ifelse(is.na(x) | x == "", NA_character_, x)
}

            if (nrow(goles_partido) > 0 && exists("entidades_maestro_df")) {
              equipo_lookup <- entidades_maestro_df %>%
                select(original_name, translated_name_mk, translated_name_sq, translated_name_es, translated_name_en) %>%
                tidyr::pivot_longer(cols = starts_with("translated_name"), names_to = "lang", values_to = "team_name") %>%
                filter(is.na(team_name) == FALSE, team_name != "") %>%
                mutate(team_name_norm = normalize_team_name(team_name)) %>%
                distinct(team_name_norm, original_name)

              goles_partido <- goles_partido %>%
                mutate(equipo_acreditado_norm = normalize_team_name(equipo_acreditado)) %>%
                left_join(equipo_lookup, by = c("equipo_acreditado_norm" = "team_name_norm")) %>%
                mutate(
                  equipo_acreditado_canonico = coalesce(original_name, equipo_acreditado),
                  equipo_acreditado_canonico = if_else(equipo_acreditado_canonico == "", NA_character_, equipo_acreditado_canonico),
                  equipo_acreditado_canonico_norm = normalize_team_name(equipo_acreditado_canonico)
                ) %>%
                select(-original_name)
            } else if (nrow(goles_partido) > 0) {
              goles_partido <- goles_partido %>%
                mutate(
                  equipo_acreditado_canonico = equipo_acreditado,
                  equipo_acreditado_canonico_norm = normalize_team_name(equipo_acreditado_canonico)
                )
            }

            if (!"equipo_acreditado_canonico" %in% names(goles_partido)) {
              goles_partido <- goles_partido %>% mutate(equipo_acreditado_canonico = NA_character_)
            }
            if (!"equipo_acreditado_canonico_norm" %in% names(goles_partido)) {
              goles_partido <- goles_partido %>% mutate(equipo_acreditado_canonico_norm = NA_character_)
            }

            tarjetas_partido <- if (exists("tarjetas_df_unificado") && "id_partido" %in% names(tarjetas_df_unificado)) {
              tarjetas_partido <- tarjetas_df_unificado %>%
                filter(id_partido == id_p) %>%
                left_join(jugadoras_lang_df, by = "id")
            } else {
              tibble()
            }
            penales_partido <- if (exists("penales_df_unificado") && "id_partido" %in% names(penales_df_unificado)) {
              penales_df_unificado %>%
                filter(id_partido == id_p) %>%
                left_join(jugadoras_lang_df, by = "id")
            } else {
              tibble()
            }
            partido_comp_info <- competiciones_unicas_df %>% filter(competicion_nombre == partido_info$competicion_nombre, competicion_temporada == partido_info$competicion_temporada)
            comp_name_spans_val <- comp_name_spans(partido_comp_info)
            is_cup_match <- es_competicion_copa(partido_info$competicion_nombre)
            mapa_claves_ronda_copa_match <- if (is_cup_match) {
              partidos_df %>%
                filter(
                  competicion_nombre == partido_info$competicion_nombre,
                  competicion_temporada == partido_info$competicion_temporada
                ) %>%
                crear_mapa_claves_ronda_copa()
            } else {
              setNames(character(0), character(0))
            }
            jornada_texto <- if (partido_info$es_partido_seleccion) {
              partido_info$categoria
            } else if (is_cup_match) {
              clave_jornada_copa <- unname(mapa_claves_ronda_copa_match[str_squish(as.character(partido_info$jornada))])
              etiqueta_jornada_por_clave(clave_jornada_copa, partido_info$jornada)
            } else {
              tagList(t_html("round_prefix"), " ", partido_info$jornada)
            }
            nota_arbitro <- resumen_partido$nota_arbitro %||% NA_character_
            if (!is.na(nota_arbitro)) {
              nota_arbitro <- str_remove(nota_arbitro, "^[\\s:]*")
              # Period before newline \u2192 period + space
              nota_arbitro <- gsub("\\.\\s*[\\r\\n]+\\s*", ". ", nota_arbitro, perl = TRUE)
              # Newline without preceding period \u2192 add period + space
              nota_arbitro <- gsub("\\s*[\\r\\n]+\\s*", ". ", nota_arbitro, perl = TRUE)
              nota_arbitro <- str_trim(nota_arbitro)
            }
            # Override with referee_notes.txt if available (file is authoritative)
            if (exists("referee_notes_map") && !is.null(referee_notes_map) && id_p %in% names(referee_notes_map)) {
              val <- referee_notes_map[id_p]
              if (!is.na(val) && nchar(trimws(val)) > 0) {
                nota_arbitro <- str_squish(gsub("\\s*[\\r\\n]+\\s*", " ", as.character(val), perl = TRUE))
              }
            }
            path_rel_competiciones <- file.path("..", nombres_carpetas_relativos$competiciones)
            path_rel_timovi <- file.path("..", nombres_carpetas_relativos$timovi)
            path_rel_jugadoras <- file.path("..", nombres_carpetas_relativos$jugadoras)
            path_rel_arbitros <- file.path("..", nombres_carpetas_relativos$arbitros)
            path_rel_estadios <- file.path("..", nombres_carpetas_relativos$estadios)
            path_rel_staff <- file.path("..", nombres_carpetas_relativos$staff)
            alineacion_partido_lang <- apariciones_df %>%
              filter(id_partido == id_p) %>%
              left_join(jugadoras_lang_df, by = "id")

            # --- Helper: render lineup for one team (new design) ---
            render_equipo_html_new <- function(df_equipo, goles_del_partido, tarjetas_del_partido, is_national_team_match, team_original_mk_name, duracion_partido) {
              if (is.null(df_equipo) || nrow(df_equipo) == 0) {
                return(tags$p(t_html("match_no_data")))
              }
              starters <- df_equipo %>% filter(tipo == "Titular")
              subs <- df_equipo %>%
                filter(tipo == "Suplente") %>%
                arrange(dorsal)

              crear_lista_jugadoras <- function(df_j, duracion_partido) {
                if (nrow(df_j) == 0) {
                  return(tags$p(class = "mp-empty-note", t_html("match_no_players")))
                }
                tags$ul(class = "mp-lineup-list", map(1:nrow(df_j), function(idx) {
                  row_j <- df_j[idx, ]
                  id <- row_j$id
                  dorsal <- row_j$dorsal
                  tipo <- row_j$tipo
                  es_portera <- row_j$es_portera
                  es_capitana <- row_j$es_capitana
                  min_entra <- row_j$min_entra
                  min_sale <- row_j$min_sale

                  eventos_html <- tagList()
                  goles_jugadora <- goles_del_partido %>% filter(id == !!id, tipo %in% c("Normal", "Autogol"))
                  if (nrow(goles_jugadora) > 0) {
                    walk(1:nrow(goles_jugadora), function(g) {
                      gol <- goles_jugadora[g, ]
                      if (identical(gol$tipo, "Autogol")) {
                        eventos_html <<- tagAppendChild(eventos_html, tags$span(class = "player-event own-goal", HTML(paste0("\u26bd\ufe0e ", formatear_minuto_partido(gol$minuto, html = TRUE), " ")), t_html("own_goal_label")))
                      } else {
                        eventos_html <<- tagAppendChild(eventos_html, tags$span(class = "player-event goal", HTML(paste0("\u26bd\ufe0e ", formatear_minuto_partido(gol$minuto, html = TRUE)))))
                      }
                    })
                  }
                  tarjetas_jugadora <- tarjetas_del_partido %>% filter(id == !!id)
                  if (nrow(tarjetas_jugadora) > 0) {
                    if ("motivo" %in% names(tarjetas_jugadora)) {
                      da_mins <- tarjetas_jugadora$minuto[tarjetas_jugadora$tipo == "Roja" & coalesce(tarjetas_jugadora$motivo, "") == "Doble amarilla"]
                      if (length(da_mins) > 0L) {
                        tarjetas_jugadora <- tarjetas_jugadora %>% filter(!(tipo == "Amarilla" & minuto %in% da_mins))
                      }
                    }
                    walk(seq_len(nrow(tarjetas_jugadora)), function(c) {
                      tarjeta <- tarjetas_jugadora[c, ]
                      is_da <- identical(tarjeta$tipo, "Roja") && ("motivo" %in% names(tarjeta)) && identical(coalesce(tarjeta$motivo, ""), "Doble amarilla")
                      card_cls <- if (is_da) "card-yellow-red" else if (identical(tarjeta$tipo, "Amarilla")) "card-yellow" else "card-red"
                      card_span <- tags$span(class = card_cls)
                      eventos_html <<- tagAppendChild(eventos_html, tags$span(class = "player-event", card_span, HTML(paste0("\ufe0e ", formatear_minuto_partido(tarjeta$minuto, html = TRUE)))))
                    })
                  }
                  if (!is.na(min_entra) && tipo == "Suplente") {
                    eventos_html <- tagAppendChild(eventos_html, tags$span(class = "player-event sub-in", HTML(paste0("\u2191", formatear_minuto_partido(min_entra, html = TRUE)))))
                  }
                  if (!is.na(min_sale) && min_sale > 0 && isTRUE(row_j$fue_sustituido)) {
                    eventos_html <- tagAppendChild(eventos_html, tags$span(class = "player-event sub-out", HTML(paste0("\u2193", formatear_minuto_partido(min_sale, html = TRUE)))))
                  }
                  badge_gk <- if (isTRUE(es_portera)) tags$span(class = "mp-role-badge mp-role-gk", t_html("badge_gk")) else NULL
                  badge_cap <- if (isTRUE(es_capitana)) tags$span(class = "mp-role-badge mp-role-cap", t_html("badge_cap")) else NULL
                  should_be_clickable <- !is_national_team_match || (is_national_team_match && team_original_mk_name == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430")

                  player_spans <- player_name_spans_from_row(row_j)
                  player_element <- if (should_be_clickable) {
                    tags$a(href = file.path(path_rel_jugadoras, paste0(id, ".html")), class = "mp-lu-name", player_spans)
                  } else {
                    tags$span(class = "mp-lu-name", player_spans)
                  }
                  tags$li(
                    class = "mp-lineup-row",
                    tags$span(class = "mp-lu-num", if (!is.na(dorsal) && nzchar(trimws(as.character(dorsal)))) dorsal else "-"),
                    tags$span(class = "mp-lu-player", player_element, badge_gk, badge_cap),
                    tags$span(class = "mp-lu-events", eventos_html)
                  )
                }))
              }
              tagList(
                tags$div(class = "mp-lineup-sub-header", t_html("match_starting_lineup")),
                crear_lista_jugadoras(starters, duracion_partido),
                tags$div(class = "mp-lineup-sub-header", t_html("match_substitutes")),
                crear_lista_jugadoras(subs, duracion_partido)
              )
            }

            # --- Helper: render penalties for one team ---
            render_penales_html <- function(df_equipo) {
              if (is.null(df_equipo) || nrow(df_equipo) == 0) {
                return(NULL)
              }
              tags$ul(map(1:nrow(df_equipo), function(idx) {
                row_eq <- df_equipo[idx, ]
                id <- row_eq$id
                dorsal <- row_eq$dorsal
                resultado_penal <- row_eq$resultado_penal
                
                player_spans <- if (is.na(id)) "NA" else player_name_spans_from_row(row_eq)
                
                tags$li(
                  class = "mp-pen-row",
                  if (resultado_penal == "Gol") tags$span(class = "mp-pen-badge is-scored", "\u2713") else tags$span(class = "mp-pen-badge is-missed", "\u00d7"),
                  if (is.na(id)) "NA" else tags$a(href = file.path(path_rel_jugadoras, paste0(id, ".html")), player_spans),
                  tags$span(class = "mp-pen-num", paste0("#", dorsal))
                )
              }))
            }

            # --- Helper: render goals summary for one side ---
            render_goals_summary <- function(goles_df_side, align) {
              if (nrow(goles_df_side) == 0) {
                return(NULL)
              }
              goles_agrupados <- goles_df_side %>%
                group_by(id, tipo, across(starts_with("PlayerName_"))) %>%
                summarise(
                  primer_gol = min(map_dbl(minuto, calcular_minuto_sort), na.rm = TRUE),
                  minutos = paste0("(", paste0(sapply(minuto, formatear_minuto_partido, html = TRUE), collapse = ", "), ")"),
                  .groups = "drop"
                ) %>%
                arrange(primer_gol)
              tagList(map(1:nrow(goles_agrupados), function(g_idx) {
                gol <- goles_agrupados[g_idx, ]
                og_label <- if (gol$tipo == "Autogol") tags$span(class = "mp-og-label", t_html("own_goal_label")) else NULL
                should_link <- !partido_info$es_partido_seleccion || partido_info$local == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430" || partido_info$visitante == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430"
                
                player_spans <- player_name_spans_from_row(gol)
                player_el <- if (should_link && !is.na(gol$id)) {
                  tags$a(href = file.path(path_rel_jugadoras, paste0(gol$id, ".html")), tags$span(class = "mp-goal-player", player_spans))
                } else {
                  tags$span(class = "mp-goal-player", player_spans)
                }
                if (align == "home") {
                  tags$div(class = "mp-goal-row", player_el, og_label, tags$span(class = "mp-goal-minute", HTML(gol$minutos)))
                } else {
                  tags$div(class = "mp-goal-row", tags$span(class = "mp-goal-minute", HTML(gol$minutos)), player_el, og_label)
                }
              }))
            }

            # --- Helper: build visual timeline (REDESIGNED) ---
            render_timeline_visual <- function(cronologia, equipo_local_mk) {
              if (!exists("cronologia") || is.null(cronologia) || nrow(cronologia) == 0) {
                return(tags$p(class = "mp-timeline-no-events", t_html("match_timeline_no_events")))
              }
              tags$section(
                class = "mp-timeline-container",
                tags$div(
                  class = "mp-timeline-teams-hdr",
                  tags$div(class = "mp-tl-hdr-home", tags$span(entity_name_spans(partido_info$local)), get_logo_tag(partido_info$local, css_class = "mp-tl-hdr-logo", size = "sm", width = 18L, height = 18L)),
                  tags$div(class = "mp-tl-hdr-mid"),
                  tags$div(class = "mp-tl-hdr-away", get_logo_tag(partido_info$visitante, css_class = "mp-tl-hdr-logo", size = "sm", width = 18L, height = 18L), tags$span(entity_name_spans(partido_info$visitante)))
                ),
                tags$div(
                  class = "mp-timeline-inner",
                  tags$div(class = "mp-timeline-line"),
                  tagList(map(1:nrow(cronologia), function(c) {
                    e <- cronologia[c, ]
                    es_local <- !is.na(e$equipo_canonico_mk) && e$equipo_canonico_mk == equipo_local_mk
                    minuto_fmt <- formatear_minuto_partido(e$minuto, html = TRUE)

                    # Player names - transliterated spans
                    player_name_spans <- if (!is.na(e$jugadora_nombre)) HTML(e$jugadora_nombre) else ""
                    sub_name_spans <- if (!is.na(e$jugadora_sub_nombre)) HTML(e$jugadora_sub_nombre) else NULL

                    should_link <- !partido_info$es_partido_seleccion || partido_info$local == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430" || partido_info$visitante == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430"
                    
                    player_el <- if (should_link && !is.na(e$jugadora_id) && nchar(e$jugadora_id) > 0) {
                      tags$a(href = file.path(path_rel_jugadoras, paste0(e$jugadora_id, ".html")), class = "player-name", player_name_spans)
                    } else {
                      tags$span(class = "player-name", player_name_spans)
                    }
                    
                    sub_el <- if (!is.null(sub_name_spans)) {
                      if (should_link && !is.na(e$jugadora_sub_id) && nchar(e$jugadora_sub_id) > 0) {
                        tags$a(href = file.path(path_rel_jugadoras, paste0(e$jugadora_sub_id, ".html")), class = "sub-name", sub_name_spans)
                      } else {
                        tags$span(class = "sub-name", sub_name_spans)
                      }
                    } else {
                      NULL
                    }

                    # Event icon logic
                    event_icon <- tags$div(class = "event-icon", HTML(e$icono))

                    # Build the event block content
                    event_block_content <- if (!is.null(e$tipo_evento) && !is.na(e$tipo_evento) && e$tipo_evento == "cambio") {
                      # Stacked for substitution
                      tagList(event_icon, tags$div(class = "player-stack", player_el, sub_el))
                    } else {
                      # Just player and icon
                      tagList(event_icon, player_el)
                    }

                    es_local_event <- isTRUE(e$es_local)

                    if (es_local_event) {
                      tags$div(
                        class = "mp-timeline-event home",
                        tags$div(class = "mp-event-content", event_block_content),
                        tags$div(class = "mp-minute", HTML(minuto_fmt)),
                        tags$div(class = "mp-event-spacer")
                      )
                    } else {
                      tags$div(
                        class = "mp-timeline-event visitor",
                        tags$div(class = "mp-event-spacer"),
                        tags$div(class = "mp-minute", HTML(minuto_fmt)),
                        tags$div(class = "mp-event-content", event_block_content)
                      )
                    }
                  }))
                )
              )
            }

            # --- Build stadium element ---
            estadio_element <- if (nrow(estadio_info_mk) > 0) {
              estadio_slug <- generar_id_seguro(estadio_info_mk$estadio)
              is_stadium_excluded <- (partido_info$es_partido_seleccion && (estadio_slug %in% stadium_ids_to_skip)) ||
                is.na(estadio_slug) || !nzchar(estadio_slug) || tolower(estadio_slug) == "na"
              if (!is_stadium_excluded) {
                tags$a(href = file.path(path_rel_estadios, paste0(estadio_slug, ".html")), estadio_name_spans)
              } else {
                estadio_name_spans
              }
            } else {
              t_html("match_unknown")
            }

            # --- Build referees list (Flexible and order-aware) ---
            # Define standard role sequence for display
            role_order <- c("referee_main", "referee_asst1", "referee_asst2", "referee_asst4", "var_referee", "var_assistant", "var_operator", "match_delegate", "match_kontrolor")
            
            referees_html <- if (nrow(arbitros_partido_lang) > 0) {
              # Sort based on role_order
              arbitros_ordenados <- arbitros_partido_lang %>%
                mutate(sort_priority = match(uloga, role_order)) %>%
                arrange(coalesce(sort_priority, 99))
                
              tags$ul(class = "mp-referees-list", map(1:nrow(arbitros_ordenados), function(a) {
                arb <- arbitros_ordenados[a, ]
                
                # Use tagList to join translated role and ref element, avoiding escaping
                rol_span <- render_role_label(arb$uloga, arb$uloga_raw %||% NA_character_)
                nombre_mostrado <- entity_name_spans(arb$ime)
                
                is_arb_excluded <- partido_info$es_partido_seleccion && (generar_id_seguro(arb$ime) %in% referee_ids_to_skip)
                ref_element <- if (!is_arb_excluded) {
                  tags$a(href = file.path(path_rel_arbitros, paste0(generar_id_seguro(arb$ime), ".html")), nombre_mostrado)
                } else {
                  nombre_mostrado
                }
                
                tags$li(tagList(rol_span, ": "), ref_element)
              }))
            } else {
              NULL
            }

            # --- Build staff list (two-column grid, mirroring lineups) ---
            staff_html <- if (nrow(staff_partido) > 0) {
              staff_partido_lang <- staff_partido %>%
                left_join(entidades_df_lang %>% select(original_name, staff_lang_name = current_lang_name), by = c("nombre" = "original_name")) %>%
                mutate(nombre_mostrado = coalesce(staff_lang_name, nombre))
              staff_local <- staff_partido_lang %>% filter(equipo == partido_info$local)
              staff_visitante <- staff_partido_lang %>% filter(equipo == partido_info$visitante)

              render_staff_equipo <- function(df_staff) {
                if (nrow(df_staff) == 0) {
                  return(tags$ul(class = "mp-staff-list"))
                }
                tags$ul(class = "mp-staff-list", map(1:nrow(df_staff), function(s) {
                  stf <- df_staff[s, ]
                  rol_traducido <- t_html(stf$rol)
                  staff_link <- tags$a(
                    href = file.path(path_rel_staff, paste0(generar_id_seguro(stf$nombre), ".html")),
                    entity_name_spans(stf$nombre)
                  )
                  tags$li(class = "staff-item", tags$span(class = "staff-role-label", tagList(rol_traducido, ":")), " ", staff_link)
                }))
              }

              tags$section(
                class = "mp-staff-section",
                tags$h3(class = "mp-section-title", t_html("staff_title")),
                tags$div(
                  class = "mp-staff-grid",
                  tags$div(
                    class = "mp-staff-col",
                    tags$div(
                      class = "mp-lineup-header",
                      get_logo_tag(partido_info$local, css_class = ""),
                      tags$h4(crear_enlace_equipo_condicional(partido_info$local, entity_name_spans(partido_info$local)))
                    ),
                    render_staff_equipo(staff_local)
                  ),
                  tags$div(
                    class = "mp-staff-col",
                    tags$div(
                      class = "mp-lineup-header",
                      get_logo_tag(partido_info$visitante, css_class = ""),
                      tags$h4(crear_enlace_equipo_condicional(partido_info$visitante, entity_name_spans(partido_info$visitante)))
                    ),
                    render_staff_equipo(staff_visitante)
                  )
                )
              )
            } else {
              NULL
            }

            # --- Goals summary data ---
            goles_resumen_local_name <- resumen_partido$partido_info$local
            goles_resumen_visitante_name <- resumen_partido$partido_info$visitante
            goles_resumen_local_norm <- normalize_team_name(goles_resumen_local_name)
            goles_resumen_visitante_norm <- normalize_team_name(goles_resumen_visitante_name)

            local_norm <- normalize_team_name(partido_info$local)
            visitante_norm <- normalize_team_name(partido_info$visitante)

            if (nrow(goles_partido) > 0) {
              if (!"equipo" %in% names(goles_partido)) {
                goles_partido <- goles_partido %>% mutate(equipo = NA_character_)
              }
              if (!"equipo_acreditado" %in% names(goles_partido)) {
                goles_partido <- goles_partido %>% mutate(equipo_acreditado = NA_character_)
              }
              goles_partido <- goles_partido %>% mutate(
                equipo_acreditado_norm = normalize_team_name(equipo_acreditado),
                equipo_norm = normalize_team_name(equipo),

                # Determinamos si la jugadora pertenece al equipo local
                is_player_local = case_when(
                  # 1. Coincidencias exactas originales
                  equipo == partido_info$local ~ TRUE,
                  equipo == partido_info$visitante ~ FALSE,
                  equipo_acreditado == partido_info$local ~ TRUE,
                  equipo_acreditado == partido_info$visitante ~ FALSE,
                  equipo_acreditado_canonico == partido_info$local ~ TRUE,
                  equipo_acreditado_canonico == partido_info$visitante ~ FALSE,

                  # 2. Coincidencias exactas normalizadas
                  !is.na(equipo_acreditado_canonico_norm) & equipo_acreditado_canonico_norm == local_norm ~ TRUE,
                  !is.na(equipo_acreditado_canonico_norm) & equipo_acreditado_canonico_norm == visitante_norm ~ FALSE,
                  !is.na(equipo_acreditado_norm) & equipo_acreditado_norm == local_norm ~ TRUE,
                  !is.na(equipo_acreditado_norm) & equipo_acreditado_norm == visitante_norm ~ FALSE,
                  !is.na(equipo_norm) & equipo_norm == local_norm ~ TRUE,
                  !is.na(equipo_norm) & equipo_norm == visitante_norm ~ FALSE,

                  # 3. Coincidencias con los nombres del resumen (fallback)
                  !is.na(equipo_acreditado_canonico_norm) & equipo_acreditado_canonico_norm == goles_resumen_local_norm ~ TRUE,
                  !is.na(equipo_acreditado_canonico_norm) & equipo_acreditado_canonico_norm == goles_resumen_visitante_norm ~ FALSE,
                  !is.na(equipo_acreditado_norm) & equipo_acreditado_norm == goles_resumen_local_norm ~ TRUE,
                  !is.na(equipo_acreditado_norm) & equipo_acreditado_norm == goles_resumen_visitante_norm ~ FALSE,
                  !is.na(equipo_norm) & equipo_norm == goles_resumen_local_norm ~ TRUE,
                  !is.na(equipo_norm) & equipo_norm == goles_resumen_visitante_norm ~ FALSE,

                  # 4. Fallback difuso (grepl)
                  grepl(local_norm, equipo_acreditado_canonico_norm, ignore.case = TRUE) ~ TRUE,
                  grepl(visitante_norm, equipo_acreditado_canonico_norm, ignore.case = TRUE) ~ FALSE,
                  grepl(local_norm, equipo_norm, ignore.case = TRUE) ~ TRUE,
                  grepl(visitante_norm, equipo_norm, ignore.case = TRUE) ~ FALSE,

                  # 4b. Fallback sin espacios (robusto ante diferencias de transliteracion iconv entre macOS y Linux)
                  grepl(gsub("[[:space:]]+", "", local_norm), gsub("[[:space:]]+", "", equipo_acreditado_canonico_norm), fixed = TRUE) ~ TRUE,
                  grepl(gsub("[[:space:]]+", "", visitante_norm), gsub("[[:space:]]+", "", equipo_acreditado_canonico_norm), fixed = TRUE) ~ FALSE,
                  grepl(gsub("[[:space:]]+", "", local_norm), gsub("[[:space:]]+", "", equipo_norm), fixed = TRUE) ~ TRUE,
                  grepl(gsub("[[:space:]]+", "", visitante_norm), gsub("[[:space:]]+", "", equipo_norm), fixed = TRUE) ~ FALSE,
                  TRUE ~ NA
                )
              )

              # 5. Fallback a prueba de balas: buscar a la jugadora en la alineaci\u00f3n del propio partido
              if (any(is.na(goles_partido$is_player_local)) && exists("alineacion_partido_lang")) {
                alineacion_simple <- alineacion_partido_lang %>%
                  select(id, equipo_alineacion = equipo) %>%
                  filter(!is.na(id)) %>%
                  distinct(id, .keep_all = TRUE)

                goles_partido <- goles_partido %>%
                  left_join(alineacion_simple, by = "id") %>%
                  mutate(
                    is_player_local = if_else(
                      is.na(is_player_local) & !is.na(equipo_alineacion),
                      equipo_alineacion == partido_info$local,
                      is_player_local
                    )
                  ) %>%
                  select(-equipo_alineacion)
              }

              # 6. Invertir atribuci\u00f3n si es Autogol (beneficia al contrario)
              goles_partido <- goles_partido %>% mutate(
                is_local_goal = if_else(!is.na(tipo) & tipo == "Autogol", !is_player_local, is_player_local)
              )

              goles_local_df <- goles_partido %>% filter(is_local_goal == TRUE) %>% arrange(minuto)
              goles_visitante_df <- goles_partido %>% filter(is_local_goal == FALSE) %>% arrange(minuto)

              # Si a\u00fan quedaran NAs inasignables (muy improbable con la capa de la alineaci\u00f3n)
              goles_na_df <- goles_partido %>% filter(is.na(is_local_goal))
              if (nrow(goles_na_df) > 0) {
                # Los sumamos a local sin forzar roturas aleatorias por la mitad
                goles_local_df <- bind_rows(goles_local_df, goles_na_df)
              }
            } else {
              goles_local_df <- tibble()
              goles_visitante_df <- tibble()
            }


            # --- SNAPSHOT DATA FOR SHARE BUTTON ---
            match_snapshot_data <- list(
              homeTeam = as.character(entity_name_spans(partido_info$local)),
              awayTeam = as.character(entity_name_spans(partido_info$visitante)),
              homeScore = if (!is.na(partido_info$goles_local)) as.character(partido_info$goles_local) else "0",
              awayScore = if (!is.na(partido_info$goles_visitante)) as.character(partido_info$goles_visitante) else "0",
              homeGoals = if (nrow(goles_local_df) > 0) {
                map(1:nrow(goles_local_df), function(gi) {
                  g <- goles_local_df[gi, ]
                  list(player = as.character(player_name_spans_from_row(g)), minute = if (!is.na(g$minuto)) paste0(g$minuto, "'") else "", is_autogol = isTRUE(g$tipo == "Autogol"))
                })
              } else list(),
              awayGoals = if (nrow(goles_visitante_df) > 0) {
                map(1:nrow(goles_visitante_df), function(gi) {
                  g <- goles_visitante_df[gi, ]
                  list(player = as.character(player_name_spans_from_row(g)), minute = if (!is.na(g$minuto)) paste0(g$minuto, "'") else "", is_autogol = isTRUE(g$tipo == "Autogol"))
                })
              } else list(),
              stadium = if (nrow(estadio_info_mk) > 0) as.character(estadio_name_spans) else "",
              referee_note = if (!is.na(nota_arbitro) && nzchar(trimws(nota_arbitro))) trimws(nota_arbitro) else "",
              date = partido_info$fecha %||% "",
              time = partido_info$hora %||% "",
              lang = idioma_actual,
              comp_name = as.character(comp_name_spans_val),
              comp_name_base = as.character(comp_name_spans(partido_comp_info, season_override = "")),
              jornada_texto = as.character(jornada_texto),
              jornada = as.character(partido_info$jornada %||% ""),
              round_label = as.character(
                if (!is_cup_match && !isTRUE(partido_info$es_partido_seleccion) && !is.na(partido_info$jornada) && grepl("^[0-9]+$", as.character(partido_info$jornada))) {
                  tagList(lapply(IDIOMAS_SOPORTADOS, function(l) {
                    palabra_ronda <- textos[[l]][["round_prefix"]] %||% ""
                    valor_ronda <- if (identical(l, "mk")) {
                      paste0(as.character(partido_info$jornada), ". ", tolower(palabra_ronda))
                    } else {
                      paste0(tolower(palabra_ronda), " ", as.character(partido_info$jornada))
                    }
                    tags$span(class = paste0("lang-", l), valor_ronda)
                  }))
                } else {
                  jornada_texto
                }
              ),
              local_slug = generar_slug_club(partido_info$local),
              visitante_slug = generar_slug_club(partido_info$visitante),
              theme = tema_tarjeta_partido(partido_info$competicion_nombre),
              local_logo_path = get_club_logo_path(partido_info$local),
              visitante_logo_path = get_club_logo_path(partido_info$visitante),
              translations = list(
                share_match = as.character(t_html("share_match")),
                result_title = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["match_header_result"]] %||% "Result"), IDIOMAS_SOPORTADOS),
                own_goal = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["own_goal_label"]] %||% "(OG)"), IDIOMAS_SOPORTADOS),
                referee_note_title = setNames(lapply(IDIOMAS_SOPORTADOS, function(l) textos[[l]][["officials_notes"]] %||% "Забелешка на судијата"), IDIOMAS_SOPORTADOS)
              )
            )
            # --- MAIN CONTENT ---
            contenido_partido <- tagList(
              tags$script(
                type = "application/json",
                id = "match-snapshot-data",
                HTML(jsonlite::toJSON(match_snapshot_data, auto_unbox = TRUE, na = "null", null = "null"))
              ),
              crear_migas_pan(list(
                list(label = t_html("menu_competitions"), href = paste0("../", nombres_archivos_traducidos$archive, ".html")),
                list(label = comp_name_spans(partido_comp_info), href = file.path(path_rel_competiciones, paste0(partido_comp_info$competicion_id, ".html"))),
                list(label = tagList(entity_name_spans(partido_info$local), " - ", entity_name_spans(partido_info$visitante)), href = NULL)
              )),
              tags$div(
                class = "mp-container",

                # === COMPETITION HEADER ===
                tags$section(
                  class = "mp-competition-header",
                  tags$h2(tags$a(href = file.path(path_rel_competiciones, paste0(partido_comp_info$competicion_id, ".html")), comp_name_spans(partido_comp_info))),
                  tags$p(tagList(jornada_texto, " \u00b7 ", partido_info$fecha))
                ),

                # === SCOREBOARD ===
                {
                  render_scoreboard_team <- function(team_mk, base_cls, inner_nodes) {
                    is_nt <- !is.na(get_national_team_iso(team_mk))
                    if (!is_nt) {
                      href_team <- file.path(path_rel_timovi, paste0(generar_slug_club(team_mk), ".html"))
                      tags$a(href = href_team, class = paste(base_cls, "mp-team-link"), inner_nodes)
                    } else {
                      tags$div(class = base_cls, inner_nodes)
                    }
                  }
                  home_res_cls <- if (!is.na(partido_info$goles_local) && !is.na(partido_info$goles_visitante)) {
                    if (partido_info$goles_local > partido_info$goles_visitante || (partido_info$goles_local == partido_info$goles_visitante && !is.na(partido_info$penales_local) && partido_info$penales_local > partido_info$penales_visitante)) "is-winner"
                    else if (partido_info$goles_visitante > partido_info$goles_local || (partido_info$goles_local == partido_info$goles_visitante && !is.na(partido_info$penales_local) && partido_info$penales_visitante > partido_info$penales_local)) "is-loser"
                  }
                  away_res_cls <- if (!is.na(partido_info$goles_local) && !is.na(partido_info$goles_visitante)) {
                    if (partido_info$goles_visitante > partido_info$goles_local || (partido_info$goles_local == partido_info$goles_visitante && !is.na(partido_info$penales_local) && partido_info$penales_visitante > partido_info$penales_local)) "is-winner"
                    else if (partido_info$goles_local > partido_info$goles_visitante || (partido_info$goles_local == partido_info$goles_visitante && !is.na(partido_info$penales_local) && partido_info$penales_local > partido_info$penales_visitante)) "is-loser"
                  }
                  tags$header(
                    class = "mp-scoreboard",
                    render_scoreboard_team(
                      partido_info$local,
                      paste(c("mp-team mp-team-home", home_res_cls), collapse = " "),
                      tagList(
                        tags$div(class = "mp-team-name", entity_name_spans(partido_info$local)),
                        tags$div(class = "mp-team-logo", get_logo_tag(partido_info$local, css_class = ""))
                      )
                    ),
                    tags$div(
                      class = "mp-score-container",
                      tags$div(class = "mp-score", paste0(partido_info$goles_local, "-", partido_info$goles_visitante)),
                      tags$div(class = "mp-status", t_html("final_score")),
                      if (!is.na(partido_info$penales_local)) {
                        tags$div(class = "mp-penalties-note", tagList("(", t_html("penalties_short"), " ", paste0(partido_info$penales_local, "-", partido_info$penales_visitante, ")")))
                      },
                      if (isTRUE(partido_info$es_resultado_oficial)) {
                        tags$div(class = "mp-official-result", t_html("match_official_result"))
                      }
                    ),
                    render_scoreboard_team(
                      partido_info$visitante,
                      paste(c("mp-team mp-team-away", away_res_cls), collapse = " "),
                      tagList(
                        tags$div(class = "mp-team-logo", get_logo_tag(partido_info$visitante, css_class = "")),
                        tags$div(class = "mp-team-name", entity_name_spans(partido_info$visitante))
                      )
                    )
                  )
                },

                # === MATCH SHARE & H2H ACTIONS ===
                tags$section(
                  class = "mp-share-section",
                  tags$button(
                    id = "mp-share-btn",
                    class = "mp-share-btn",
                    tags$svg(
                      xmlns = "http://www.w3.org/2000/svg",
                      viewBox = "0 0 24 24",
                      fill = "none",
                      stroke = "currentColor",
                      `stroke-width` = "2",
                      `stroke-linecap` = "round",
                      `stroke-linejoin` = "round",
                      tags$circle(cx = "18", cy = "5", r = "3"),
                      tags$circle(cx = "6", cy = "12", r = "3"),
                      tags$circle(cx = "18", cy = "19", r = "3"),
                      tags$line(x1 = "8.59", y1 = "13.51", x2 = "15.42", y2 = "17.49"),
                      tags$line(x1 = "15.41", y1 = "6.51", x2 = "8.59", y2 = "10.49")
                    ),
                    tags$span(t_html("share_match"))
                  ),
                  if (!isTRUE(partido_info$es_partido_seleccion) &&
                      is.na(get_national_team_iso(partido_info$local)) &&
                      is.na(get_national_team_iso(partido_info$visitante)) &&
                      !(partido_info$local %in% team_names_to_skip_mk) &&
                      !(partido_info$visitante %in% team_names_to_skip_mk)) {
                    mp_h2h_cat <- obtener_clave_categoria_partido(partido_info$categoria, partido_info$competicion_nombre)
                    mp_h2h_href <- paste0(
                      file.path(path_rel_timovi, paste0(generar_slug_club(partido_info$local), ".html")),
                      "?tab=h2h&cat=", URLencode(mp_h2h_cat, reserved = TRUE),
                      "&rival=", URLencode(generar_slug_club(partido_info$visitante), reserved = TRUE)
                    )
                    tags$a(
                      href = mp_h2h_href,
                      class = "mp-h2h-btn",
                      HTML('<svg viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M7 16l-4-4 4-4"/><path d="M17 8l4 4-4 4"/><line x1="3" y1="12" x2="21" y2="12"/></svg>'),
                      tags$span(t_html("h2h_match_button"))
                    )
                  }
                ),

                # === MATCH OVERVIEW: TIMELINE (IZQ) + GOLES Y DETALLES (DER) ===
                {
                  has_timeline_events <- exists("cronologia") && !is.null(cronologia) && nrow(cronologia) > 0L
                  has_any_goals <- (nrow(goles_local_df) > 0L) || (nrow(goles_visitante_df) > 0L)
                  goals_box_el <- if (has_any_goals) {
                    tags$div(
                      class = "mp-info-box mp-goals-summary",
                      tags$div(class = "mp-goals-title", t_html("stats_goals")),
                      tags$div(
                        class = "mp-goals-grid",
                        tags$div(class = "mp-goals-home", render_goals_summary(goles_local_df, "home")),
                        tags$div(class = "mp-goals-away", render_goals_summary(goles_visitante_df, "away"))
                      )
                    )
                  } else {
                    NULL
                  }
                  details_box_el <- tags$div(
                    class = "mp-info-box mp-details-box",
                    tags$div(
                      class = "mp-detail-row",
                      tags$span(class = "mp-detail-with-icon", HTML('<svg class="mp-detail-ico" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><rect x="3" y="4" width="18" height="18" rx="2"/><line x1="16" y1="2" x2="16" y2="6"/><line x1="8" y1="2" x2="8" y2="6"/><line x1="3" y1="10" x2="21" y2="10"/></svg>'), partido_info$fecha),
                      tags$span(partido_info$hora)
                    ),
                    tags$div(
                      class = "mp-detail-row",
                      tags$span(class = "mp-detail-with-icon", HTML('<svg class="mp-detail-ico" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" aria-hidden="true"><path d="M21 10c0 7-9 13-9 13s-9-6-9-13a9 9 0 0 1 18 0z"/><circle cx="12" cy="10" r="3"/></svg>'), estadio_element)
                    ),
                    tags$div(
                      class = "mp-detail-row",
                      tags$span(referees_html)
                    ),
                    if (!is.na(nota_arbitro) && nchar(nota_arbitro) > 0) {
                      tags$div(
                        class = "mp-notes",
                        tags$strong(class = "mp-notes-label", t_html("officials_notes")),
                        tags$p(class = "mp-notes-text", nota_arbitro)
                      )
                    }
                  )
                  if (has_timeline_events) {
                    tags$section(
                      class = "mp-overview-grid",
                      tags$aside(class = "mp-side-col", details_box_el, goals_box_el),
                      tags$div(class = "mp-timeline-col", render_timeline_visual(cronologia, partido_info$local))
                    )
                  } else {
                    tagList(
                      tags$section(class = if (has_any_goals) "mp-match-info" else "mp-match-info mp-match-info-single", details_box_el, goals_box_el),
                      render_timeline_visual(cronologia, partido_info$local)
                    )
                  }
                },

                # === LINEUPS ===
                tags$section(
                  class = "mp-lineups-section",
                  tags$h3(class = "mp-section-title", t_html("lineups_title")),
                  tags$div(
                    class = "mp-lineups-grid",
                    tags$div(
                      class = "mp-lineup",
                      tags$div(
                        class = "mp-lineup-header",
                        get_logo_tag(partido_info$local, css_class = ""),
                        tags$h4(crear_enlace_equipo_condicional(partido_info$local, entity_name_spans(partido_info$local)))
                      ),
                      render_equipo_html_new(
                        filter(alineacion_partido_lang, equipo == partido_info$local),
                        goles_partido, tarjetas_partido,
                        partido_info$es_partido_seleccion, partido_info$local,
                        partido_info$duracion_partido
                      )
                    ),
                    tags$div(
                      class = "mp-lineup",
                      tags$div(
                        class = "mp-lineup-header",
                        get_logo_tag(partido_info$visitante, css_class = ""),
                        tags$h4(crear_enlace_equipo_condicional(partido_info$visitante, entity_name_spans(partido_info$visitante)))
                      ),
                      render_equipo_html_new(
                        filter(alineacion_partido_lang, equipo == partido_info$visitante),
                        goles_partido, tarjetas_partido,
                        partido_info$es_partido_seleccion, partido_info$visitante,
                        partido_info$duracion_partido
                      )
                    )
                  )
                ),

                # === COACHING STAFF (below lineups, low prominence) ===
                staff_html,

                # === PENALTIES (if applicable) ===
                if (!is.na(partido_info$penales_local) && nrow(penales_partido) > 0) {
                  tags$section(
                    class = "mp-penales-section",
                    tags$h3(class = "mp-section-title", t_html("penalties_title")),
                    tags$div(
                      class = "mp-penales-grid",
                      tags$div(
                        tags$h4(entity_name_spans(partido_info$local)),
                        render_penales_html(filter(penales_partido, equipo == partido_info$local))
                      ),
                      tags$div(
                        tags$h4(entity_name_spans(partido_info$visitante)),
                        render_penales_html(filter(penales_partido, equipo == partido_info$visitante))
                      )
                    )
                  )
                }
              ),
              crear_botones_navegacion("..")
            )
            title_score_str <- paste0(
              partido_info$goles_local, "-", partido_info$goles_visitante,
              if (!is.na(partido_info$penales_local) && !is.na(partido_info$penales_visitante)) {
                paste0(" (", partido_info$penales_local, "-", partido_info$penales_visitante, ")")
              } else ""
            )
            match_title_map <- build_page_titles_map(
              paste0(get_entity_name(partido_info$local, "mk"), " ", title_score_str, " ", get_entity_name(partido_info$visitante, "mk")),
              paste0(get_entity_name(partido_info$local, "sq"), " ", title_score_str, " ", get_entity_name(partido_info$visitante, "sq")),
              paste0(get_entity_name(partido_info$local, "es"), " ", title_score_str, " ", get_entity_name(partido_info$visitante, "es")),
              paste0(get_entity_name(partido_info$local, "en"), " ", title_score_str, " ", get_entity_name(partido_info$visitante, "en"))
            )
            pagina_partido_final <- crear_pagina_html(contenido_partido, t("site_title"), path_to_assets = "..", script_password_lang, title_by_lang = match_title_map)
            save_page_html(pagina_partido_final, file = file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$partidos, paste0(id_p, ".html")))
            p_partidos()
          }, future.seed = TRUE, future.packages = pkgs_paralelos)
        })
      }
    }

    # --- Índice de enlaces cruzados entre roles (jugadora <-> cuerpo técnico <-> árbitro) ---
    person_cross_links_ctx <- {
      excl_df <- if (exists("person_links_exclude_df") && !is.null(person_links_exclude_df) && nrow(person_links_exclude_df) > 0L) {
        person_links_exclude_df
      } else {
        tibble(nombre = character(), pair_type = character())
      }

      p_skip <- if (exists("player_ids_to_skip")) player_ids_to_skip else character(0)
      p_valid <- if (exists("jugadoras_stats_df") && nrow(jugadoras_stats_df) > 0L) {
        jugadoras_stats_df %>%
          filter(!(id %in% p_skip), !is.na(PlayerName_mk), nzchar(trimws(PlayerName_mk))) %>%
          group_by(PlayerName_mk) %>%
          filter(n_distinct(id) == 1L) %>%
          slice(1L) %>%
          ungroup() %>%
          transmute(nombre = PlayerName_mk, slug = as.character(id), matches = as.integer(coalesce(Played, 0L)))
      } else {
        tibble(nombre = character(), slug = character(), matches = integer())
      }

      s_skip <- if (exists("staff_names_to_skip") && length(staff_names_to_skip) > 0L) generar_id_seguro(staff_names_to_skip) else character(0)
      s_valid <- if (exists("staff_df") && nrow(staff_df) > 0L) {
        staff_df %>%
          filter(!is.na(nombre), nzchar(trimws(nombre))) %>%
          inner_join(valid_partidos_df %>% filter(!(es_programado %in% TRUE)) %>% select(id_partido), by = "id_partido") %>%
          group_by(nombre) %>%
          summarise(matches = n_distinct(id_partido), .groups = "drop") %>%
          mutate(slug = generar_id_seguro(nombre)) %>%
          filter(!(slug %in% s_skip), matches > 0L) %>%
          select(nombre, slug, matches)
      } else {
        tibble(nombre = character(), slug = character(), matches = integer())
      }

      r_skip <- if (exists("referee_ids_to_skip")) referee_ids_to_skip else character(0)
      r_valid <- if (exists("arbitros_df") && nrow(arbitros_df) > 0L) {
        arbitros_df %>%
          filter(!is.na(ime), nzchar(trimws(ime))) %>%
          inner_join(valid_partidos_df %>% filter(!(es_programado %in% TRUE)) %>% select(id_partido), by = "id_partido") %>%
          group_by(nombre = ime) %>%
          summarise(matches = n_distinct(id_partido), .groups = "drop") %>%
          mutate(slug = generar_id_seguro(nombre)) %>%
          filter(!(slug %in% r_skip), matches > 0L) %>%
          select(nombre, slug, matches)
      } else {
        tibble(nombre = character(), slug = character(), matches = integer())
      }

      list(
        player = stats::setNames(lapply(seq_len(nrow(p_valid)), function(k) list(slug = p_valid$slug[k], matches = p_valid$matches[k])), p_valid$nombre),
        staff  = stats::setNames(lapply(seq_len(nrow(s_valid)), function(k) list(slug = s_valid$slug[k], matches = s_valid$matches[k])), s_valid$nombre),
        referee = stats::setNames(lapply(seq_len(nrow(r_valid)), function(k) list(slug = r_valid$slug[k], matches = r_valid$matches[k])), r_valid$nombre),
        exclude = excl_df
      )
    }

    render_person_role_links <- function(person_mk, current_role, path_to_root = "..") {
      if (is.null(person_mk) || is.na(person_mk) || !nzchar(trimws(person_mk))) return(NULL)
      nm <- trimws(as.character(person_mk))
      excl_df <- person_cross_links_ctx$exclude
      is_pair_excluded <- function(r1, r2) {
        if (nrow(excl_df) == 0L) return(FALSE)
        sub_e <- excl_df[excl_df$nombre == nm, , drop = FALSE]
        if (nrow(sub_e) == 0L) return(FALSE)
        pair_k <- paste(sort(c(r1, r2)), collapse = "_")
        any(sub_e$pair_type %in% c("all", pair_k))
      }

      role_specs <- list(
        player  = list(dir = nombres_carpetas_relativos$jugadoras, label_key = "player_type"),
        staff   = list(dir = nombres_carpetas_relativos$staff,     label_key = "staff_type"),
        referee = list(dir = nombres_carpetas_relativos$arbitros,  label_key = "referee_type")
      )

      link_parts <- character(0)
      for (target_role in setdiff(c("player", "staff", "referee"), current_role)) {
        info <- person_cross_links_ctx[[target_role]][[nm]]
        if (is.null(info) || is_pair_excluded(current_role, target_role)) next
        spec <- role_specs[[target_role]]
        href <- file.path(path_to_root, spec$dir, paste0(info$slug, ".html"))
        lbl_html <- gsub("\r?\n", "", as.character(t_html(spec$label_key)))
        link_parts <- c(
          link_parts,
          paste0('<a class="person-cross-link" href="', href, '">', lbl_html, ' \u2192</a>')
        )
      }

      if (length(link_parts) == 0L) return(NULL)
      also_html <- gsub("\r?\n", "", as.character(t_html("person_also_as")))
      tags$div(
        class = "person-cross-links",
        HTML(paste0(
          '<span class="person-cross-label">', also_html, ':</span> ',
          paste(link_parts, collapse = ' <span class="person-cross-sep" aria-hidden="true">\u00b7</span> ')
        ))
      )
    }

    ordenar_nombres_club_cronologico <- function(names_used, canon_mk) {
      u <- unique(as.character(names_used))
      u <- u[!is.na(u) & nzchar(trimws(u))]
      if (length(u) <= 1L) return(if (length(u) == 1L) u else as.character(canon_mk)[1])
      hist_df <- obtener_historial_nombres_club(canon_mk)
      chrono_order <- c(rev(hist_df$old_name), as.character(canon_mk)[1])
      c(intersect(chrono_order, u), setdiff(u, chrono_order))
    }

    render_club_spans_unificados <- function(names_ordered) {
      if (length(names_ordered) <= 1L) return(entity_name_spans(names_ordered[1]))
      parts <- vapply(names_ordered, function(nm) gsub("\r?\n", "", as.character(entity_name_spans(nm))), character(1))
      HTML(paste(parts, collapse = " / "))
    }


    # ==============================================================================
    # == INICIO DEL BLOQUE FINAL v5 DE PERFIL DE JUGADORA (REEMPLAZAR)             ==
    # ==============================================================================
    if (GENERAR_PERFILES_JUGADORA) {
      temporada_actual_jugadora <- obtener_temporada_actual()
      indices_jugadoras <- which(
        !(jugadoras_stats_df$id %in% player_ids_to_skip) &
          (full_rebuild_needed | jugadoras_stats_df$id %in% affected_player_ids)
      )
      n_jugadoras <- length(indices_jugadoras)
      message(sprintf("   > Generating %d player profiles in parallel...", n_jugadoras))
      if (n_jugadoras > 0) {
        with_progress({
          p_jugadoras <- progressor(steps = n_jugadoras)
          future_lapply(indices_jugadoras, function(i) {
            jugadora <- jugadoras_stats_df[i, ]
            id_j <- jugadora$id

            current_player_name <- jugadora[[player_name_col]]

            # --- 1. CONSTRUIR LA CABECERA DEL PERFIL ---
            info_items <- list()
            # Club actual SOLO si la jugadora ha disputado partidos de club en la temporada en vigor
            ap_temp_actual <- apariciones_df %>%
              filter(id == id_j, !is.na(equipo), nzchar(trimws(equipo)), equipo != "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430") %>%
              left_join(
                partidos_df %>% select(id_partido, competicion_temporada_m = competicion_temporada, fecha, es_partido_seleccion),
                by = "id_partido"
              ) %>%
              mutate(temp_eff = coalesce(competicion_temporada_m, competicion_temporada)) %>%
              filter(
                temp_eff == temporada_actual_jugadora,
                !(es_partido_seleccion %in% TRUE),
                !(equipo %in% if (exists("team_names_to_skip_mk")) team_names_to_skip_mk else character(0))
              )
            if (nrow(ap_temp_actual) > 0L) {
              ap_temp_actual <- ap_temp_actual %>%
                mutate(
                  .f_dt = suppressWarnings(as.Date(trimws(as.character(fecha)), format = "%d.%m.%Y")),
                  .id_n = suppressWarnings(as.numeric(id_partido))
                ) %>%
                arrange(desc(.f_dt), desc(.id_n))
              current_club_mk <- as.character(ap_temp_actual$equipo[1])
              if (!is.na(current_club_mk) && nzchar(current_club_mk)) {
                info_items[[length(info_items) + 1]] <- tags$div(
                  class = "bio-item",
                  tags$div(class = "bio-icon", get_logo_tag(current_club_mk, css_class = "player-bio-club-logo", size = "sm", width = 24L, height = 24L)),
                  tags$div(
                    class = "bio-text",
                    tags$span(class = "bio-label", tagList(t_html("team_type"), paste0(" (", temporada_actual_jugadora, ")"))),
                    tags$span(class = "bio-value", tags$a(href = file.path("..", nombres_carpetas_relativos$timovi, paste0(generar_slug_club(current_club_mk), ".html")), class = "player-bio-club-link", entity_name_spans(current_club_mk)))
                  )
                )
              }
            }
            if (!is.na(jugadora$nacionalidad) && nzchar(jugadora$nacionalidad)) {
              tiene_codigo_iso <- !is.na(jugadora$codigo_iso) && nzchar(jugadora$codigo_iso)
              icono_nacionalidad <- if (tiene_codigo_iso) {
                tags$img(src = paste0("https://kapowaz.github.io/square-flags/flags/", jugadora$codigo_iso, ".svg"), width = "24", height = "24", style = "border-radius:2px;", loading = "lazy")
              } else {
                HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="currentColor" width="24" height="24"><path d="M12 2C6.48 2 2 6.48 2 12s4.48 10 10 10 10-4.48 10-10S17.52 2 12 2zm-1 17.93c-3.95-.49-7-3.85-7-7.93 0-.62.08-1.21.21-1.79L8.35 12H11v7.93zM13 19.93V12h2.65l4.14 2.21c-.43 3.32-3.26 5.95-6.79 6.72zM13 4.07V10h2.65l4.14-2.21C19.37 4.56 16.54 2 13 2.07zM11 4.07c3.53 0 6.37 2.49 6.79 5.72L13 10H11V4.07zM4.26 8.21C4.08 7.43 4 6.64 4 5.86c0-1.03.24-2 .66-2.87l4.14 2.22H4.26zm.43 7.58c.2.6.46 1.17.78 1.7L9.61 14H4.69z"/></svg>')
              }
              nacionalidad_traducida <- tagList(lapply(IDIOMAS_SOPORTADOS, function(l) {
                texto <- jugadora$nacionalidad
                if (!is.null(mapa_traducciones_paises_df) && nrow(mapa_traducciones_paises_df) > 0) {
                  lookup_key <- if (!is.na(jugadora$codigo_iso) && nzchar(jugadora$codigo_iso)) tolower(jugadora$codigo_iso) else jugadora$nacionalidad
                  row <- mapa_traducciones_paises_df %>% filter(key == lookup_key | mk == lookup_key)
                  if (nrow(row) > 0 && l %in% names(row)) {
                    val <- as.character(row[[l]][1])
                    if (!is.na(val) && nzchar(val)) texto <- val
                  }
                }
                tags$span(class = paste0("lang-", l), texto)
              }))
              info_items[[length(info_items) + 1]] <- tags$div(class = "bio-item", tags$div(class = "bio-icon", icono_nacionalidad), tags$div(class = "bio-text", tags$span(class = "bio-label", t_html("player_nationality")), tags$span(class = "bio-value", nacionalidad_traducida)))
            }
            mapa_pos_traducida <- c("goalkeeper" = t_html("position_goalkeeper"), "defender" = t_html("position_defender"), "midfielder" = t_html("position_midfielder"), "forward" = t_html("position_forward"))
            if (!is.na(jugadora$posicion_final_unificada) && jugadora$posicion_final_unificada != "") {
              posicion_traducida <- tagList(lapply(IDIOMAS_SOPORTADOS, function(l) {
                key <- jugadora$posicion_final_unificada
                # The recode above actually put a tagList into the vector, which is weird in R
                # Better: do it manually
                pos_key <- paste0("position_", jugadora$posicion_final_unificada)
                tags$span(class = paste0("lang-", l), textos[[l]][[pos_key]] %||% jugadora$posicion_final_unificada)
              }))
              info_items[[length(info_items) + 1]] <- tags$div(class = "bio-item", tags$div(class = "bio-icon", HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="currentColor" width="24" height="24"><path d="M12 2C6.48 2 2 6.48 2 12s4.48 10 10 10 10-4.48 10-10S17.52 2 12 2zm0 18c-4.41 0-8-3.59-8-8s3.59-8 8-8 8 3.59 8 8-3.59 8-8 8zm-1-13h2v6h-2zm0 8h2v2h-2z"/></svg>')), tags$div(class = "bio-text", tags$span(class = "bio-label", t_html("player_position")), tags$span(class = "bio-value", posicion_traducida)))
            }
            if (!is.na(jugadora$fecha_nacimiento)) {
              fecha_formateada <- format(as.Date(jugadora$fecha_nacimiento), format = "%d.%m.%Y")
              edad_texto <- if (!is.na(jugadora$edad)) {
                tagList(
                  " ",
                  lapply(IDIOMAS_SOPORTADOS, function(l) {
                    sufijo <- textos[[l]][["player_age_suffix"]] %||% "\u0433\u043e\u0434."
                    tags$span(class = paste0("lang-", l), paste0("(", jugadora$edad, " ", sufijo, ")"))
                  })
                )
              } else {
                NULL
              }
              info_items[[length(info_items) + 1]] <- tags$div(class = "bio-item", tags$div(class = "bio-icon", HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="currentColor" width="24" height="24"><path d="M19 3h-1V1h-2v2H8V1H6v2H5c-1.11 0-1.99.9-1.99 2L3 19c0 1.1.89 2 2 2h14c1.1 0 2-.9 2-2V5c0-1.1-.9-2-2-2zm0 16H5V8h14v11zM7 10h5v5H7z"/></svg>')), tags$div(class = "bio-text", tags$span(class = "bio-label", t_html("player_birth_date")), tags$span(class = "bio-value", tagList(fecha_formateada, edad_texto))))
            }
            ciudad_original_mk <- jugadora$ciudad_nacimiento
            if (!is.na(ciudad_original_mk) && ciudad_original_mk != "") {
              ciudad_traducida <- tagList(lapply(IDIOMAS_SOPORTADOS, function(l) {
                if (l == "mk") {
                  tags$span(class = "lang-mk", ciudad_original_mk)
                } else {
                  texto <- ciudad_original_mk
                  if (!is.null(mapa_ciudades_long_df) && nrow(mapa_ciudades_long_df) > 0) {
                    traduccion <- mapa_ciudades_long_df %>%
                      filter(.data$lang == l, mk == ciudad_original_mk) %>%
                      pull(translated_city)
                    if (length(traduccion) > 0 && !is.na(traduccion[1]) && nzchar(traduccion[1])) {
                      texto <- traduccion[1]
                    }
                  }
                  tags$span(class = paste0("lang-", l), texto)
                }
              }))
              info_items[[length(info_items) + 1]] <- tags$div(class = "bio-item", tags$div(class = "bio-icon", HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="currentColor" width="24" height="24"><path d="M12 2C8.13 2 5 5.13 5 9c0 5.25 7 13 7 13s7-7.75 7-13c0-3.87-3.13-7-7-7zm0 9.5c-1.38 0-2.5-1.12-2.5-2.5s1.12-2.5 2.5-2.5 2.5 1.12 2.5 2.5-1.12 2.5-2.5 2.5z"/></svg>')), tags$div(class = "bio-text", tags$span(class = "bio-label", t_html("player_birth_place")), tags$span(class = "bio-value", ciudad_traducida)))
            }

            # --- 2. TARJETA DE ESTAD\u00cdSTICAS DESTACADAS (SOLO TEMPORADA EN VIGOR) ---
            player_career_data <- career_summary_jugadoras_df %>% filter(id == id_j)
            if (!"equipo" %in% names(player_career_data)) player_career_data$equipo <- NA_character_
            player_career_data <- player_career_data %>%
              mutate(
                competicion_nombre = coalesce(as.character(competicion_nombre), ""),
                competicion_temporada = coalesce(as.character(competicion_temporada), ""),
                equipo = coalesce(as.character(equipo), "")
              )
            gk_player_comp_df <- if (exists("stats_porteras_por_comp_df") && nrow(stats_porteras_por_comp_df) > 0) {
              stats_porteras_por_comp_df %>%
                filter(id == id_j) %>%
                mutate(
                  competicion_nombre = coalesce(as.character(competicion_nombre), ""),
                  competicion_temporada = coalesce(as.character(competicion_temporada), ""),
                  TeamNames_mk = coalesce(as.character(TeamNames_mk), "")
                )
            } else {
              tibble(competicion_nombre = character(), competicion_temporada = character(), TeamNames_mk = character(), Minutes = numeric(), GA = numeric(), CS = numeric(), GA90 = numeric())
            }
            use_gk_metrics <- identical(as.character(jugadora$posicion_final_unificada), "goalkeeper") && nrow(gk_player_comp_df) > 0L

            stats_summary_card_html <- NULL
            if (nrow(player_career_data) > 0) {
              current_season_rows <- player_career_data %>%
                filter(
                  competicion_temporada == temporada_actual_jugadora,
                  equipo != "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430",
                  !str_detect(competicion_nombre, "\u041f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438|\u0411\u0430\u0440\u0430\u0436")
                )

              if (nrow(current_season_rows) > 0) {
                latest_season <- temporada_actual_jugadora

                latest_season_stats <- current_season_rows %>%
                  summarise(
                    Played = sum(Played, na.rm = T),
                    Starter = sum(Starter, na.rm = T),
                    Goals = sum(Goals, na.rm = T),
                    Yellows = sum(Yellows, na.rm = T),
                    Reds = sum(Reds, na.rm = T)
                  ) %>%
                  mutate(
                    Played = pmax(Played, Starter),
                    SubOn = pmax(0, Played - Starter)
                  )

                gk_cur_rows <- if (use_gk_metrics) {
                  gk_player_comp_df %>%
                    filter(
                      competicion_temporada == temporada_actual_jugadora,
                      !str_detect(competicion_nombre, "\u041f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438|\u0411\u0430\u0440\u0430\u0436")
                    )
                } else {
                  tibble()
                }
                show_gk_card <- use_gk_metrics && nrow(gk_cur_rows) > 0L

                if (latest_season_stats$Played > 0) {
                mid_two_items <- if (show_gk_card) {
                  tagList(
                    tags$div(
                      class = "stat-item", HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" class="stat-icon"><circle cx="12" cy="12" r="9"/><line x1="15" y1="9" x2="9" y2="15"/><line x1="9" y1="9" x2="15" y2="15"/></svg>'),
                      tags$span(class = "stat-value", sum(gk_cur_rows$GA, na.rm = TRUE)),
                      tags$span(class = "stat-label", t_html("gk_goals_conceded"))
                    ),
                    tags$div(
                      class = "stat-item", HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" class="stat-icon"><path d="M12 22s8-4 8-10V5l-8-3-8 3v7c0 6 8 10 8 10z"/><polyline points="9 12 11 14 15 10"/></svg>'),
                      tags$span(class = "stat-value", sum(gk_cur_rows$CS, na.rm = TRUE)),
                      tags$span(class = "stat-label", t_html("gk_clean_sheets_short"))
                    )
                  )
                } else {
                  tagList(
                    tags$div(
                      class = "stat-item", HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" class="stat-icon"><polyline points="15 3 21 3 21 9"></polyline><polyline points="9 21 3 21 3 15"></polyline><line x1="21" y1="3" x2="14" y2="10"></line><line x1="3" y1="21" x2="10" y2="14"></line></svg>'),
                      tags$span(class = "stat-value", latest_season_stats$SubOn),
                      tags$span(class = "stat-label", t_html("player_sub_on"))
                    ),
                    tags$div(
                      class = "stat-item", HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" class="stat-icon"><circle cx="12" cy="12" r="2"></circle><path d="M16.24 7.76l-2.12 2.12M12 2v2M7.76 7.76l2.12 2.12M2 12h2M7.76 16.24l2.12-2.12M12 22v-2M16.24 16.24l-2.12-2.12M22 12h-2"></path></svg>'),
                      tags$span(class = "stat-value", latest_season_stats$Goals),
                      tags$span(class = "stat-label", t_html("player_goals"))
                    )
                  )
                }
                stats_summary_card_html <- tags$div(
                  class = "stats-summary-card",
                  tags$div(class = "season-tag", latest_season),
                  tags$div(
                    class = "stats-grid",
                    tags$div(
                      class = "stat-item", HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" class="stat-icon"><path d="M17 21v-2a4 4 0 0 0-4-4H5a4 4 0 0 0-4 4v2"></path><circle cx="9" cy="7" r="4"></circle><path d="M23 21v-2a4 4 0 0 0-3-3.87"></path><path d="M16 3.13a4 4 0 0 1 0 7.75"></path></svg>'),
                      tags$span(class = "stat-value", latest_season_stats$Played),
                      tags$span(class = "stat-label", t_html("player_apps"))
                    ),
                    tags$div(
                      class = "stat-item", HTML('<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 24 24" fill="none" stroke="currentColor" stroke-width="2" stroke-linecap="round" stroke-linejoin="round" class="stat-icon"><circle cx="12" cy="12" r="10"></circle><polyline points="12 6 12 12 16 14"></polyline></svg>'),
                      tags$span(class = "stat-value", latest_season_stats$Starter),
                      tags$span(class = "stat-label", t_html("player_starter"))
                    ),
                    mid_two_items,
                    tags$div(
                      class = "stat-item", HTML('<div class="stat-icon card-icon yellow"></div>'),
                      tags$span(class = "stat-value", latest_season_stats$Yellows),
                      tags$span(class = "stat-label", t_html("player_yellow_cards_short"))
                    ),
                    tags$div(
                      class = "stat-item", HTML('<div class="stat-icon card-icon red"></div>'),
                      tags$span(class = "stat-value", latest_season_stats$Reds),
                      tags$span(class = "stat-label", t_html("player_red_cards_short"))
                    )
                  )
                )
                }
              }
            }

            # --- 2b. TABLA COMPACTA DE RESUMEN DE CARRERA POR TEMPORADA ---
            generar_logo_html <- function(nombre_equipo_mk) get_logo_tag(nombre_equipo_mk, css_class = "team-logo-small")
            career_summary_table_html <- NULL
            club_career_rows <- player_career_data %>%
              filter(equipo != "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430", competicion_temporada != "", nzchar(trimws(equipo))) %>%
              group_by(competicion_temporada, equipo) %>%
              summarise(
                Played = sum(Played, na.rm = TRUE),
                Starter = sum(Starter, na.rm = TRUE),
                Minutes = sum(Minutes, na.rm = TRUE),
                Goals = sum(Goals, na.rm = TRUE),
                Yellows = sum(Yellows, na.rm = TRUE),
                Reds = sum(Reds, na.rm = TRUE),
                .groups = "drop"
              ) %>%
              mutate(start_year = suppressWarnings(as.integer(substr(competicion_temporada, 1, 2)))) %>%
              arrange(desc(start_year), desc(Played), equipo)

            if (nrow(club_career_rows) > 0L) {
              if (use_gk_metrics) {
                gk_by_season_team <- gk_player_comp_df %>%
                  group_by(competicion_temporada, TeamNames_mk) %>%
                  summarise(GA_st = sum(GA, na.rm = TRUE), CS_st = sum(CS, na.rm = TRUE), .groups = "drop")
                gk_by_season <- gk_player_comp_df %>%
                  group_by(competicion_temporada) %>%
                  summarise(GA_s = sum(GA, na.rm = TRUE), CS_s = sum(CS, na.rm = TRUE), .groups = "drop")
                season_row_counts <- club_career_rows %>% count(competicion_temporada, name = "n_clubs_s")
                club_career_rows <- club_career_rows %>%
                  left_join(season_row_counts, by = "competicion_temporada") %>%
                  left_join(gk_by_season_team, by = c("competicion_temporada", "equipo" = "TeamNames_mk")) %>%
                  left_join(gk_by_season, by = "competicion_temporada") %>%
                  mutate(
                    GA = if_else(!is.na(GA_st), GA_st, if_else(n_clubs_s == 1L, GA_s, NA_real_)),
                    CS = if_else(!is.na(CS_st), CS_st, if_else(n_clubs_s == 1L, CS_s, NA_real_))
                  )
                gk_has_goals <- sum(club_career_rows$Goals, na.rm = TRUE) > 0
                hdr_cells <- tagList(
                  t_html("player_season"), t_html("team_type"), t_html("player_apps"),
                  t_html("player_starter"), t_html("player_mins"),
                  t_html("gk_ga"), t_html("gk_cs"),
                  if (gk_has_goals) t_html("player_goals") else NULL,
                  HTML('<span class="card-icon-header yellow"></span>'), HTML('<span class="card-icon-header red"></span>')
                )
                tot_ga_all <- sum(gk_player_comp_df$GA, na.rm = TRUE)
                tot_cs_all <- sum(gk_player_comp_df$CS, na.rm = TRUE)
                tot_row <- if (nrow(club_career_rows) >= 2L) {
                  tags$tfoot(tags$tr(
                    tags$td(colspan = "2", t_html("player_career_total")),
                    tags$td(sum(club_career_rows$Played, na.rm = TRUE)),
                    tags$td(sum(club_career_rows$Starter, na.rm = TRUE)),
                    tags$td(sum(club_career_rows$Minutes, na.rm = TRUE)),
                    tags$td(tot_ga_all),
                    tags$td(tot_cs_all),
                    if (gk_has_goals) tags$td(sum(club_career_rows$Goals, na.rm = TRUE)) else NULL,
                    tags$td(sum(club_career_rows$Yellows, na.rm = TRUE)),
                    tags$td(sum(club_career_rows$Reds, na.rm = TRUE))
                  ))
                } else {
                  NULL
                }
                body_rows <- map(seq_len(nrow(club_career_rows)), function(r_i) {
                  cr <- club_career_rows[r_i, ]
                  t_url <- file.path("..", nombres_carpetas_relativos$timovi, paste0(generar_slug_club(cr$equipo), ".html"))
                  tags$tr(
                    tags$td(class = "career-season-cell", cr$competicion_temporada),
                    tags$td(class = "team-cell-with-logo", generar_logo_html(cr$equipo), tags$a(href = t_url, entity_name_spans(cr$equipo))),
                    tags$td(cr$Played), tags$td(cr$Starter), tags$td(cr$Minutes),
                    tags$td(if (is.na(cr$GA)) "-" else cr$GA),
                    tags$td(if (is.na(cr$CS)) "-" else cr$CS),
                    if (gk_has_goals) tags$td(cr$Goals) else NULL,
                    tags$td(cr$Yellows), tags$td(cr$Reds)
                  )
                })
              } else {
                hdr_cells <- tagList(
                  t_html("player_season"), t_html("team_type"), t_html("player_apps"),
                  t_html("player_starter"), t_html("player_mins"), t_html("player_goals"),
                  HTML('<span class="card-icon-header yellow"></span>'), HTML('<span class="card-icon-header red"></span>')
                )
                tot_row <- if (nrow(club_career_rows) >= 2L) {
                  tags$tfoot(tags$tr(
                    tags$td(colspan = "2", t_html("player_career_total")),
                    tags$td(sum(club_career_rows$Played, na.rm = TRUE)),
                    tags$td(sum(club_career_rows$Starter, na.rm = TRUE)),
                    tags$td(sum(club_career_rows$Minutes, na.rm = TRUE)),
                    tags$td(sum(club_career_rows$Goals, na.rm = TRUE)),
                    tags$td(sum(club_career_rows$Yellows, na.rm = TRUE)),
                    tags$td(sum(club_career_rows$Reds, na.rm = TRUE))
                  ))
                } else {
                  NULL
                }
                body_rows <- map(seq_len(nrow(club_career_rows)), function(r_i) {
                  cr <- club_career_rows[r_i, ]
                  t_url <- file.path("..", nombres_carpetas_relativos$timovi, paste0(generar_slug_club(cr$equipo), ".html"))
                  tags$tr(
                    tags$td(class = "career-season-cell", cr$competicion_temporada),
                    tags$td(class = "team-cell-with-logo", generar_logo_html(cr$equipo), tags$a(href = t_url, entity_name_spans(cr$equipo))),
                    tags$td(cr$Played), tags$td(cr$Starter), tags$td(cr$Minutes),
                    tags$td(cr$Goals), tags$td(cr$Yellows), tags$td(cr$Reds)
                  )
                })
              }
              career_summary_table_html <- tags$section(
                class = "career-summary-section",
                tags$h3(class = "career-summary-title", t_html("player_career_summary")),
                tags$div(
                  class = "table-scroll-wrapper",
                  tags$table(
                    class = "stats-table-season career-summary-table",
                    tags$thead(tags$tr(map(purrr::compact(as.list(hdr_cells)), tags$th))),
                    tags$tbody(body_rows),
                    tot_row
                  )
                )
              )
            }

            # --- 2c. RIVALES MAS GOLEADOS (PLEGABLE DISCRETO PARA GOLEADORAS) ---
            top_opponents_html <- NULL
            if (!use_gk_metrics && exists("goles_df_unificado") && nrow(goles_df_unificado) > 0L) {
              g_player <- goles_df_unificado %>%
                filter(id == id_j, tipo == "Normal", !(es_cancelado %in% TRUE))
              if (nrow(g_player) >= 3L) {
                ap_team_map <- apariciones_df %>%
                  filter(id == id_j, !is.na(equipo)) %>%
                  distinct(id_partido, equipo_ap = equipo)
                g_opp <- g_player %>%
                  left_join(ap_team_map, by = "id_partido") %>%
                  left_join(
                    partidos_df %>% select(id_partido, local, visitante, es_partido_seleccion, es_canc_m = es_cancelado, es_ofic_m = es_resultado_oficial),
                    by = "id_partido"
                  ) %>%
                  filter(!(es_partido_seleccion %in% TRUE), !(coalesce(es_canc_m, FALSE) & !coalesce(es_ofic_m, FALSE))) %>%
                  mutate(
                    scorer_team = coalesce(equipo_ap, equipo_jugadora, equipo_acreditado),
                    opponent_raw = case_when(
                      scorer_team == local ~ visitante,
                      scorer_team == visitante ~ local,
                      TRUE ~ NA_character_
                    ),
                    opponent = resolver_club_canonico(opponent_raw)
                  ) %>%
                  filter(!is.na(opponent), nzchar(trimws(opponent))) %>%
                  group_by(opponent) %>%
                  summarise(
                    Goals = n(),
                    Matches = n_distinct(id_partido),
                    names_used = list(unique(opponent_raw)),
                    .groups = "drop"
                  ) %>%
                  arrange(desc(Goals), desc(Matches), opponent) %>%
                  head(8L)
                if (nrow(g_opp) >= 2L) {
                  top_opponents_html <- tags$details(
                    class = "player-rivals-details",
                    tags$summary(class = "player-rivals-summary", t_html("player_top_opponents")),
                    tags$div(
                      class = "player-rivals-grid",
                      map(seq_len(nrow(g_opp)), function(oi) {
                        orow <- g_opp[oi, ]
                        opp_mk <- orow$opponent
                        opp_names_ord <- ordenar_nombres_club_cronologico(orow$names_used[[1]], opp_mk)
                        opp_logo_mk <- tail(opp_names_ord, 1L)
                        is_nt_opp <- !is.na(get_national_team_iso(opp_mk))
                        opp_href <- if (!is_nt_opp) file.path("..", nombres_carpetas_relativos$timovi, paste0(generar_slug_club(opp_mk), ".html")) else NULL
                        opp_name_el <- if (!is.null(opp_href)) {
                          tags$a(href = opp_href, class = "player-rival-name", render_club_spans_unificados(opp_names_ord))
                        } else {
                          tags$span(class = "player-rival-name", render_club_spans_unificados(opp_names_ord))
                        }
                        tags$div(
                          class = "player-rival-row",
                          tags$span(class = "player-rival-left", get_logo_tag(opp_logo_mk, css_class = "mini-logo", size = "sm", width = 18L, height = 18L), opp_name_el),
                          tags$span(class = "player-rival-val", orow$Goals)
                        )
                      })
                    )
                  )
                }
              }
            }

            # --- 3. CONSTRUIR EL ACORDE\u00d3N DE ESTAD\u00cdSTICAS ---

            career_accordion_html <- NULL
            if (nrow(player_career_data) > 0) {
              partidos_jugadora_details <- apariciones_df %>%
                filter(id == id_j) %>%
                left_join(
                  partidos_df %>% select(
                    id_partido,
                    local,
                    visitante,
                    goles_local,
                    goles_visitante,
                    any_of(c("penales_local", "penales_visitante")),
                    fecha,
                    es_partido_seleccion,
                    categoria,
                    es_cancelado,
                    es_resultado_oficial,
                    competicion_nombre_match = competicion_nombre,
                    competicion_temporada_match = competicion_temporada
                  ),
                  by = "id_partido"
                ) %>%
                mutate(
                  competicion_nombre = coalesce(competicion_nombre_match, competicion_nombre),
                  competicion_temporada = coalesce(competicion_temporada_match, competicion_temporada)
                ) %>%
                select(-competicion_nombre_match, -competicion_temporada_match) %>%
                left_join(entidades_all_lang_df, by = c("local" = "original_name")) %>%
                left_join(entidades_all_lang_df, by = c("visitante" = "original_name"))
              national_team_data_player <- national_team_career_by_category_df %>% filter(id == id_j)
              seasons_club <- player_career_data %>%
                filter(equipo != "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430", competicion_temporada != "") %>%
                distinct(competicion_temporada) %>%
                mutate(type = "club")
              seasons_nat <- if (nrow(national_team_data_player) > 0) tibble(competicion_temporada = as.character(t_html("competition_reprezentacija")), type = "national") else tibble()
              all_seasons <- bind_rows(seasons_nat, seasons_club) %>%
                mutate(start_year = if_else(type == "club", as.integer(substr(competicion_temporada, 1, 2)), 999L)) %>%
                arrange(desc(start_year))
              club_idx_vec <- which(all_seasons$type == "club")
              default_open_season_idx <- if (length(club_idx_vec) > 0L) club_idx_vec[1] else 1L

              career_accordion_html <- tags$div(
                class = "season-accordion-container",
                tags$h3(t_html("player_stats_by_season")),
                map(seq_len(nrow(all_seasons)), function(s_idx) {
                  is_default_open <- (s_idx == default_open_season_idx)
                  season_info <- all_seasons[s_idx, ]
                  season_name <- season_info$competicion_temporada
                  if (length(season_name) != 1) return(NULL)
                  season_type <- season_info$type
                  season_id_safe <- paste0(str_replace_all(tolower(season_name), "[^a-z0-9]", "-"), "-", s_idx)
                  if (isTRUE(season_type == "national") || identical(season_type, "national")) {
                    stats_tab_content <- tags$div(
                      class = "table-scroll-wrapper",
                      tags$table(
                        class = "stats-table-season",
                        tags$thead(tags$tr(map(tagList(t_html("category_header"), t_html("player_apps"), t_html("player_starter"), t_html("player_goals"), HTML('<span class="card-icon-header yellow"></span>'), HTML('<span class="card-icon-header red"></span>'), t_html("player_mins")), tags$th))),
                        tags$tbody(map(1:nrow(national_team_data_player), function(k) {
                          stage <- national_team_data_player[k, ]
                          tags$tr(tags$td(stage$categoria), tags$td(stage$Played), tags$td(stage$Starter), tags$td(stage$Goals), tags$td(stage$Yellows), tags$td(stage$Reds), tags$td(stage$Minutes))
                        }))
                      )
                    )

                    matches_data_season <- partidos_jugadora_details %>%
                      filter(es_partido_seleccion == TRUE, equipo == "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430") %>%
                      mutate(fecha_date = as.Date(fecha, format = "%d.%m.%Y")) %>%
                      arrange(desc(fecha_date))
                    categories_in_season <- matches_data_season %>%
                      pull(categoria) %>%
                      unique() %>%
                      sort()
                    matches_tab_content <- tagList(
                      tags$div(class = "sub-tab-nav", map(seq_along(categories_in_season), function(c_idx) {
                        current_category <- categories_in_season[c_idx]
                        tags$button(class = if (c_idx == 1) "sub-tab-button active" else "sub-tab-button", `data-season-id` = season_id_safe, `data-subtab-target` = current_category, current_category)
                      })),
                      map(seq_along(categories_in_season), function(c_idx) {
                        current_category <- categories_in_season[c_idx]
                        matches_in_comp <- matches_data_season %>% filter(categoria == current_category)
                        tags$div(
                          id = paste0("matches-", season_id_safe, "-", current_category), class = if (c_idx == 1) "sub-tab-panel active" else "sub-tab-panel",
                          tags$div(
                            class = "match-list-container match-list--national",
                            tags$div(class = "match-list-header", tags$div(t_html("team_header_date")), tags$div(t_html("match_header_match")), tags$div(t_html("category_header")), tags$div(t_html("player_goals")), tags$div(t_html("match_header_card")), tags$div(t_html("player_mins"))),
                            map(seq_len(nrow(matches_in_comp)), function(p_idx) {
                              partido_row <- matches_in_comp[p_idx, ]
                              partido_id_val <- if ("id_partido" %in% names(partido_row)) partido_row$id_partido else NA
                              goles_partido_jugadora <- if (!is.na(partido_id_val) && length(partido_id_val) == 1) {
                                goles_df_unificado %>% filter(id_partido == partido_id_val, id == id_j)
                              } else {
                                tibble()
                              }
                              tarjetas_partido_jugadora <- if (!is.na(partido_id_val) && length(partido_id_val) == 1) {
                                tarjetas_df_unificado %>% filter(id_partido == partido_id_val, id == id_j)
                              } else {
                                tibble()
                              }
                              is_cancelled <- isTRUE(partido_row$es_cancelado) && !isTRUE(partido_row$es_resultado_oficial)
                              has_link <- !is.na(partido_id_val) && nzchar(as.character(partido_id_val)) && !is_cancelled
                              row_class <- if (is_cancelled) "match-list-row cancelled" else if (has_link) "match-list-row clickable-row" else "match-list-row"
                              match_href <- if (has_link) file.path("..", nombres_carpetas_relativos$partidos, paste0(partido_id_val, ".html")) else NULL
                              score_suf <- if (isTRUE(partido_row$es_resultado_oficial)) "*" else ""
                              pen_suf <- if ("penales_local" %in% names(partido_row) && "penales_visitante" %in% names(partido_row) && !is.na(partido_row$penales_local) && !is.na(partido_row$penales_visitante)) {
                                paste0(" (", partido_row$penales_local, "-", partido_row$penales_visitante, ")")
                              } else ""
                              score_text <- if (is_cancelled) t_html("match_cancelled") else tags$span(paste0(partido_row$goles_local, "-", partido_row$goles_visitante, pen_suf, score_suf))
                              row_children <- tagList(
                                tags$div(class = "cell-date", partido_row$fecha),
                                tags$div(class = "cell-match", tags$span(class = "team-home", entity_name_spans(partido_row$local), generar_logo_html(partido_row$local)), tags$span(class = "match-score", score_text), tags$span(class = "team-away", generar_logo_html(partido_row$visitante), entity_name_spans(partido_row$visitante))),
                                tags$div(class = "cell-competition", t_html(partido_row$categoria)),
                                tags$div(class = "cell-goals", if (nrow(goles_partido_jugadora) > 0) nrow(goles_partido_jugadora) else "0"),
                                tags$div(class = "cell-cards", if (nrow(tarjetas_partido_jugadora) > 0) {
                                  has_da_c <- ("motivo" %in% names(tarjetas_partido_jugadora)) && any(tarjetas_partido_jugadora$tipo == "Roja" & coalesce(tarjetas_partido_jugadora$motivo, "") == "Doble amarilla", na.rm = TRUE)
                                  has_dr_c <- any(tarjetas_partido_jugadora$tipo == "Roja" & (!("motivo" %in% names(tarjetas_partido_jugadora)) | coalesce(tarjetas_partido_jugadora$motivo, "") != "Doble amarilla"), na.rm = TRUE)
                                  has_y_only_c <- !has_da_c && any(tarjetas_partido_jugadora$tipo == "Amarilla", na.rm = TRUE)
                                  tagList(
                                    if (has_y_only_c) tags$span(class = "card-icon-table yellow"),
                                    if (has_da_c) tags$span(class = "card-icon-table yellow-red"),
                                    if (has_dr_c) tags$span(class = "card-icon-table red")
                                  )
                                }),
                                tags$div(class = "cell-minutes", if (is.na(partido_row$minutos_jugados)) "0" else partido_row$minutos_jugados)
                              )

                              if (has_link) {
                                tags$a(class = row_class, href = match_href, row_children)
                              } else {
                                tags$div(class = row_class, row_children)
                              }
                            })
                          )
                        )
                      })
                    )
                  } else {
                    stats_data_season <- player_career_data %>%
                      filter(competicion_temporada == season_name) %>%
                      left_join(competiciones_unicas_df %>% select(-any_of("categoria")), by = c("competicion_nombre", "competicion_temporada")) %>%
                      left_join(entidades_all_lang_df, by = c("equipo" = "original_name"))
                    if (!"equipo" %in% names(stats_data_season)) stats_data_season$equipo <- NA_character_
                    stats_data_season <- stats_data_season %>%
                      mutate(
                        competicion_nombre = coalesce(as.character(competicion_nombre), ""),
                        competicion_temporada = coalesce(as.character(competicion_temporada), ""),
                        equipo = coalesce(as.character(equipo), ""),
                        current_lang_name = coalesce(as.character(current_lang_name), equipo)
                      )
                    if (use_gk_metrics) {
                      stats_data_season <- stats_data_season %>%
                        left_join(
                          gk_player_comp_df %>% select(competicion_nombre, competicion_temporada, GA, CS),
                          by = c("competicion_nombre", "competicion_temporada")
                        )
                      stats_tab_content <- tags$div(
                        class = "table-scroll-wrapper",
                        tags$table(
                          class = "stats-table-season",
                          tags$thead(tags$tr(map(tagList(t_html("player_competition"), t_html("team_type"), t_html("player_apps"), t_html("player_starter"), t_html("gk_ga"), t_html("gk_cs"), HTML('<span class="card-icon-header yellow"></span>'), HTML('<span class="card-icon-header red"></span>'), t_html("player_mins")), tags$th))),
                          tags$tbody(map(1:nrow(stats_data_season), function(k) {
                            stage <- stats_data_season[k, ]
                            comp_url <- file.path("..", nombres_carpetas_relativos$competiciones, paste0(stage$competicion_id, ".html"))
                            team_url <- file.path("..", nombres_carpetas_relativos$timovi, paste0(generar_slug_club(stage$equipo), ".html"))
                            tags$tr(
                              tags$td(tags$a(href = comp_url, comp_name_spans(stage))),
                              tags$td(class = "team-cell-with-logo", generar_logo_html(stage$equipo), tags$a(href = team_url, entity_name_spans(stage$equipo))),
                              tags$td(stage$Played), tags$td(stage$Starter),
                              tags$td(if (is.na(stage$GA)) "-" else stage$GA),
                              tags$td(if (is.na(stage$CS)) "-" else stage$CS),
                              tags$td(stage$Yellows), tags$td(stage$Reds), tags$td(stage$Minutes)
                            )
                          }))
                        )
                      )
                    } else {
                      stats_tab_content <- tags$div(
                        class = "table-scroll-wrapper",
                        tags$table(
                          class = "stats-table-season",
                          tags$thead(tags$tr(map(tagList(t_html("player_competition"), t_html("team_type"), t_html("player_apps"), t_html("player_starter"), t_html("player_goals"), HTML('<span class="card-icon-header yellow"></span>'), HTML('<span class="card-icon-header red"></span>'), t_html("player_mins")), tags$th))),
                          tags$tbody(map(1:nrow(stats_data_season), function(k) {
                            stage <- stats_data_season[k, ]
                            comp_url <- file.path("..", nombres_carpetas_relativos$competiciones, paste0(stage$competicion_id, ".html"))
                            team_url <- file.path("..", nombres_carpetas_relativos$timovi, paste0(generar_slug_club(stage$equipo), ".html"))
                            tags$tr(tags$td(tags$a(href = comp_url, comp_name_spans(stage))), tags$td(class = "team-cell-with-logo", generar_logo_html(stage$equipo), tags$a(href = team_url, entity_name_spans(stage$equipo))), tags$td(stage$Played), tags$td(stage$Starter), tags$td(stage$Goals), tags$td(stage$Yellows), tags$td(stage$Reds), tags$td(stage$Minutes))
                          }))
                        )
                      )
                    }
                    # CORRECCI\u00d3N AQU\u00cd: Asegurarse de que `partidos_jugadora_details` tiene las columnas necesarias antes de filtrar.
                    matches_data_season <- partidos_jugadora_details %>%
                      left_join(competiciones_unicas_df %>% select(-any_of("categoria")), by = c("competicion_nombre", "competicion_temporada")) %>%
                      filter(competicion_temporada == season_name)

                    competitions_in_season <- matches_data_season %>%
                      distinct(competicion_id, .keep_all = TRUE) %>%
                      filter(!is.na(competicion_id), competicion_id != "") %>%
                      select(competicion_id, competicion_nombre_lang = !!sym(comp_name_col))
                    matches_tab_content <- if (nrow(competitions_in_season) > 0) {
                      tagList(
                        tags$div(class = "sub-tab-nav", map(seq_len(nrow(competitions_in_season)), function(c_idx) {
                          comp <- competitions_in_season[c_idx, ]
                          comp_row <- matches_data_season %>% filter(competicion_id == comp$competicion_id) %>% slice(1)
                          tags$button(class = if (c_idx == 1) "sub-tab-button active" else "sub-tab-button", `data-season-id` = season_id_safe, `data-subtab-target` = comp$competicion_id, comp_name_spans(comp_row))
                        })),
                        map(seq_len(nrow(competitions_in_season)), function(c_idx) {
                          comp <- competitions_in_season[c_idx, ]
                          matches_in_comp <- matches_data_season %>%
                            filter(competicion_id == comp$competicion_id) %>%
                            mutate(fecha_date = as.Date(fecha, format = "%d.%m.%Y")) %>%
                            arrange(desc(fecha_date))
                          tags$div(
                            id = paste0("matches-", season_id_safe, "-", comp$competicion_id), class = if (c_idx == 1) "sub-tab-panel active" else "sub-tab-panel",
                            tags$div(
                              class = "match-list-container match-list--club",
                              tags$div(class = "match-list-header", tags$div(t_html("team_header_date")), tags$div(t_html("match_header_match")), tags$div(t_html("player_goals")), tags$div(t_html("match_header_card")), tags$div(t_html("player_mins"))),
                              map(seq_len(nrow(matches_in_comp)), function(p_idx) {
                                partido_row <- matches_in_comp[p_idx, ]
                                partido_id_val <- if ("id_partido" %in% names(partido_row)) partido_row$id_partido else NA
                                if (length(partido_id_val) != 1) partido_id_val <- NA

                                goles_partido_jugadora <- if (!is.na(partido_id_val) && !is.null(partido_id_val)) {
                                  goles_df_unificado %>% filter(id_partido == partido_id_val, id == id_j)
                                } else {
                                  tibble()
                                }

                                tarjetas_partido_jugadora <- if (!is.na(partido_id_val) && !is.null(partido_id_val)) {
                                  tarjetas_df_unificado %>% filter(id_partido == partido_id_val, id == id_j)
                                } else {
                                  tibble()
                                }

                                is_cancelled <- isTRUE(partido_row$es_cancelado) && !isTRUE(partido_row$es_resultado_oficial)
                                has_link <- !is.na(partido_id_val) && nzchar(as.character(partido_id_val)) && !is_cancelled
                                row_class <- if (is_cancelled) "match-list-row cancelled" else if (has_link) "match-list-row clickable-row" else "match-list-row"
                                target_href <- if (has_link) {
                                  file.path("..", nombres_carpetas_relativos$partidos, paste0(partido_id_val, ".html"))
                                } else {
                                  NULL
                                }
                                score_suf <- if (isTRUE(partido_row$es_resultado_oficial)) "*" else ""
                                pen_suf <- if ("penales_local" %in% names(partido_row) && "penales_visitante" %in% names(partido_row) && !is.na(partido_row$penales_local) && !is.na(partido_row$penales_visitante)) {
                                  paste0(" (", partido_row$penales_local, "-", partido_row$penales_visitante, ")")
                                } else ""
                                score_text <- if (is_cancelled) t_html("match_cancelled") else tags$span(paste0(partido_row$goles_local, "-", partido_row$goles_visitante, pen_suf, score_suf))
                                row_children <- tagList(
                                  tags$div(class = "cell-date", partido_row$fecha),
                                  tags$div(class = "cell-match", tags$span(class = "team-home", entity_name_spans(partido_row$local), generar_logo_html(partido_row$local)), tags$span(class = "match-score", score_text), tags$span(class = "team-away", generar_logo_html(partido_row$visitante), entity_name_spans(partido_row$visitante))),
                                  tags$div(class = "cell-goals", if (nrow(goles_partido_jugadora) > 0) nrow(goles_partido_jugadora) else "0"),
                                  tags$div(class = "cell-cards", if (nrow(tarjetas_partido_jugadora) > 0) {
                                  has_da_c <- ("motivo" %in% names(tarjetas_partido_jugadora)) && any(tarjetas_partido_jugadora$tipo == "Roja" & coalesce(tarjetas_partido_jugadora$motivo, "") == "Doble amarilla", na.rm = TRUE)
                                  has_dr_c <- any(tarjetas_partido_jugadora$tipo == "Roja" & (!("motivo" %in% names(tarjetas_partido_jugadora)) | coalesce(tarjetas_partido_jugadora$motivo, "") != "Doble amarilla"), na.rm = TRUE)
                                  has_y_only_c <- !has_da_c && any(tarjetas_partido_jugadora$tipo == "Amarilla", na.rm = TRUE)
                                  tagList(
                                    if (has_y_only_c) tags$span(class = "card-icon-table yellow"),
                                    if (has_da_c) tags$span(class = "card-icon-table yellow-red"),
                                    if (has_dr_c) tags$span(class = "card-icon-table red")
                                  )
                                }),
                                  tags$div(class = "cell-minutes", if (is.na(partido_row$minutos_jugados)) "0" else partido_row$minutos_jugados)
                                )

                                if (has_link) {
                                  tags$a(class = row_class, href = target_href, row_children)
                                } else {
                                  tags$div(class = row_class, row_children)
                                }
                              })
                            )
                          )
                        })
                      )
                    } else {
                      tags$p(style = "text-align:center;", t_html("player_no_matches"))
                    }
                  }
                  tags$div(
                    class = if (is_default_open) "season-accordion active" else "season-accordion",
                    tags$div(class = "season-header", tags$span(class = "season-header-title", season_name), tags$span(class = "season-arrow")),
                    tags$div(
                      class = "season-content",
                      style = if (is_default_open) "display: block;" else "display: none;",
                      tags$div(
                        class = "tab-nav",
                        tags$button(class = "tab-button active", `data-season-id` = season_id_safe, `data-tab-target` = "stats", t_html("tab_stats")),
                        tags$button(class = "tab-button", `data-season-id` = season_id_safe, `data-tab-target` = "matches", t_html("tab_matches"))
                      ),
                      tags$div(id = paste0("stats-", season_id_safe), class = "tab-panel active", stats_tab_content),
                      tags$div(id = paste0("matches-", season_id_safe), class = "tab-panel", matches_tab_content)
                    )
                  )
                })
              )
            }

            # --- 4. ENSAMBLAR LA P\u00c1GINA FINAL ---

            contenido_jugadora <- tagList(
              crear_migas_pan(list(
                list(label = t_html("menu_players"), href = paste0("../", nombres_archivos_traducidos$players, ".html")),
                list(label = player_name_spans(id_j), href = NULL)
              )),
              tags$div(
                class = "player-profile-header-new",
                tags$div(
                  class = "player-name-container",
                  tags$h2(class = "player-name-new", player_name_spans(id_j)),
                  render_person_role_links(jugadora$PlayerName_mk, "player", path_to_root = "..")
                ),
                if (length(info_items) > 0) tags$div(class = "player-bio", info_items)
              ),
              stats_summary_card_html,
              career_summary_table_html,
              top_opponents_html,
              career_accordion_html
            )
            pagina_jugadora_final <- crear_pagina_html(
              contenido_jugadora, t("site_title"),
              path_to_assets = "..",
              script_password_lang,
              current_page_id = "players",
              title_by_lang = title_map_for_player(jugadora)
            )
            save_page_html(pagina_jugadora_final, file = file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$jugadoras, paste0(id_j, ".html")))
            p_jugadoras()
          }, future.seed = TRUE, future.packages = pkgs_paralelos)
        })
      }
    }
    # ============================================================================
    # == FIN DEL BLOQUE FINAL v5 DE PERFIL DE JUGADORA                           ==
    # ============================================================================


    # ================== REEMPLAZA TODO EL CONTENIDO DEL BLOQUE if (GENERAR_PERFILES_EQUIPO) CON ESTO ==================
    if (GENERAR_PERFILES_EQUIPO) {
      message("   > Generating team profiles (v8 - Literal Implementation)...")

      # --- Definimos las funciones auxiliares del script de pruebas UNA VEZ fuera del bucle ---
      find_main_stadium <- function(team_name_mk, seasons_df, estadios_df) {
        team_aliases_st <- obtener_aliases_club(team_name_mk)
        category_priority <- c(
          "\u0421\u0435\u043d\u0438\u043e\u0440\u0438", "\u041c\u043b\u0430\u0434\u0438\u043d\u0446\u0438", "\u041a\u0430\u0434\u0435\u0442\u0438", "\u041c\u043b\u0430\u0434\u0438 \u041f\u0438\u043e\u043d\u0435\u0440\u0438", "\u041f\u0438\u043e\u043d\u0435\u0440\u0438", "\u041f\u043e\u043c\u0430\u043b\u0438 \u043f\u0435\u0442\u043b\u0438\u045a\u0430", "\u041f\u0435\u0442\u043b\u0438\u045a\u0430"
        )

        stadium_from_category <- function(category_filter) {
          candidates <- estadios_df %>%
            filter(
              local %in% team_aliases_st,
              !str_detect(competicion_nombre, "\u041f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438|\u0411\u0430\u0440\u0430\u0436"),
              !is.na(estadio)
            )
          if ("categoria" %in% names(candidates)) {
            candidates <- candidates %>%
              filter(!is.na(categoria), categoria == category_filter)
          } else {
            candidates <- candidates %>% filter(FALSE)
          }
          candidates %>%
            count(estadio, sort = TRUE) %>%
            slice(1) %>%
            pull(estadio)
        }

        for (category in category_priority) {
          stadium <- stadium_from_category(category)
          if (length(stadium) > 0) {
            return(stadium)
          }
        }

        seasons_sorted <- seasons_df %>%
          mutate(start_year = as.integer(substr(competicion_temporada, 1, 2))) %>%
          arrange(desc(start_year)) %>%
          pull(competicion_temporada) %>%
          unique()
        for (season in seasons_sorted) {
          stadium <- estadios_df %>%
            filter(local %in% team_aliases_st, competicion_temporada == season, !str_detect(competicion_nombre, "\u041f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438|\u0411\u0430\u0440\u0430\u0436"), !is.na(estadio)) %>%
            count(estadio, sort = TRUE) %>%
            slice(1) %>%
            pull(estadio)
          if (length(stadium) > 0) {
            return(stadium)
          }
        }
        return(NA_character_)
      }

      # --- Precalcular tablas ligeras para forma, goles por minuto y cara a cara por categoría ---
      partidos_cat_validos_equipos <- valid_partidos_df %>%
        mutate(
          category_key = obtener_clave_categoria_partido(categoria, competicion_nombre),
          es_programado = if ("es_programado" %in% names(.)) coalesce(as.logical(es_programado), FALSE) else FALSE,
          es_cancelado = if ("es_cancelado" %in% names(.)) coalesce(as.logical(es_cancelado), FALSE) else FALSE,
          es_resultado_oficial = if ("es_resultado_oficial" %in% names(.)) coalesce(as.logical(es_resultado_oficial), FALSE) else FALSE
        )

      estadios_equipo_lookup <- estadios_df %>%
        filter(!is.na(id_partido), !is.na(estadio), nzchar(trimws(as.character(estadio))), toupper(trimws(as.character(estadio))) != "NA") %>%
        distinct(id_partido, .keep_all = TRUE) %>%
        select(id_partido, estadio_mk = estadio)

      # Atribución canónica de goles por partido (para tramos de minuto y máximas goleadoras en H2H)
      norm_club_team_h2h <- function(x) {
        x_chr <- as.character(x)
        x_chr[is.na(x_chr)] <- ""
        str_squish(tolower(str_replace_all(x_chr, "(?i)^\\s*(fk|\u0444\u043a|\u0436\u0444\u043a|zfk|shfk|\u0448\u0444\u043a)\\s+", "")))
      }
      entidades_club_h2h_map <- entidades_maestro_df %>%
        select(original_name, starts_with("translated_name_")) %>%
        pivot_longer(cols = starts_with("translated_name_"), names_to = "lang_col", values_to = "tname") %>%
        filter(!is.na(tname), nzchar(trimws(tname))) %>%
        mutate(tname_norm = tolower(str_squish(as.character(tname)))) %>%
        distinct(tname_norm, original_name)

      apariciones_equipo_canon_map <- apariciones_df %>%
        filter(!is.na(id_partido), !is.na(id), !is.na(equipo)) %>%
        distinct(id_partido, id, equipo_ap = equipo)

      goles_equipos_compact_df <- if (exists("goles_df_unificado") && nrow(goles_df_unificado) > 0) {
        goles_df_unificado %>%
          filter(tipo %in% c("Normal", "Autogol"), !(es_cancelado %in% TRUE)) %>%
          inner_join(
            partidos_cat_validos_equipos %>%
              filter(!(es_programado %in% TRUE), !(es_cancelado %in% TRUE & !(es_resultado_oficial %in% TRUE))) %>%
              select(id_partido, local, visitante, category_key),
            by = "id_partido"
          ) %>%
          left_join(apariciones_equipo_canon_map, by = c("id_partido", "id")) %>%
          mutate(
            eq_ac_lower = tolower(str_squish(as.character(if ("equipo_acreditado" %in% names(.)) equipo_acreditado else NA_character_))),
            eq_jug_chr = as.character(if ("equipo_jugadora" %in% names(.)) equipo_jugadora else NA_character_)
          ) %>%
          left_join(entidades_club_h2h_map, by = c("eq_ac_lower" = "tname_norm"), relationship = "many-to-many") %>%
          distinct(id_partido, id, minuto, tipo, eq_jug_chr, .keep_all = TRUE) %>%
          mutate(
            is_autogol = tipo == "Autogol",
            local_norm = norm_club_team_h2h(local),
            visit_norm = norm_club_team_h2h(visitante),
            eq_jug_norm = norm_club_team_h2h(eq_jug_chr),
            eq_ac_norm = norm_club_team_h2h(coalesce(original_name, if ("equipo_acreditado" %in% names(.)) equipo_acreditado else NA_character_)),
            is_player_local = case_when(
              !is.na(equipo_ap) & equipo_ap == local ~ TRUE,
              !is.na(equipo_ap) & equipo_ap == visitante ~ FALSE,
              nzchar(eq_jug_norm) & eq_jug_norm == local_norm ~ TRUE,
              nzchar(eq_jug_norm) & eq_jug_norm == visit_norm ~ FALSE,
              nzchar(eq_jug_norm) & nzchar(local_norm) & str_detect(eq_jug_norm, fixed(local_norm)) ~ TRUE,
              nzchar(eq_jug_norm) & nzchar(visit_norm) & str_detect(eq_jug_norm, fixed(visit_norm)) ~ FALSE,
              TRUE ~ NA
            ),
            ac_for_local = case_when(
              !is.na(original_name) & original_name == local ~ TRUE,
              !is.na(original_name) & original_name == visitante ~ FALSE,
              nzchar(eq_ac_norm) & eq_ac_norm == local_norm ~ TRUE,
              nzchar(eq_ac_norm) & eq_ac_norm == visit_norm ~ FALSE,
              nzchar(eq_ac_norm) & nzchar(local_norm) & str_detect(eq_ac_norm, fixed(local_norm)) ~ TRUE,
              nzchar(eq_ac_norm) & nzchar(visit_norm) & str_detect(eq_ac_norm, fixed(visit_norm)) ~ FALSE,
              TRUE ~ NA
            ),
            goal_for_local = if_else(!is.na(is_player_local), if_else(is_autogol, !is_player_local, is_player_local), ac_for_local),
            scoring_team = case_when(goal_for_local %in% TRUE ~ local, goal_for_local %in% FALSE ~ visitante, TRUE ~ NA_character_),
            minuto_int = suppressWarnings(as.integer(minuto))
          ) %>%
          filter(!is.na(scoring_team)) %>%
          select(id_partido, local, visitante, category_key, scoring_team, id, minuto_int, is_autogol)
      } else {
        tibble(id_partido = character(), local = character(), visitante = character(), category_key = character(), scoring_team = character(), id = character(), minuto_int = integer(), is_autogol = logical())
      }

      # Jugadoras con partidos/goles por (club canónico, categoría) para detectar "Jugaron en ambos clubes"
      apariciones_cat_stats_df <- apariciones_df %>%
        filter(!is.na(id), !is.na(equipo), !(es_cancelado %in% TRUE)) %>%
        inner_join(
          partidos_cat_validos_equipos %>%
            filter(!(es_programado %in% TRUE), !(es_cancelado %in% TRUE & !(es_resultado_oficial %in% TRUE))) %>%
            select(id_partido, category_key),
          by = "id_partido"
        ) %>%
        mutate(equipo = resolver_club_canonico(equipo)) %>%
        group_by(id, equipo, category_key) %>%
        summarise(
          apps = sum(minutos_jugados > 0, na.rm = TRUE),
          .groups = "drop"
        ) %>%
        left_join(
          goles_equipos_compact_df %>%
            filter(!is_autogol, !is.na(id)) %>%
            mutate(equipo = resolver_club_canonico(scoring_team)) %>%
            group_by(id, equipo, category_key) %>%
            summarise(goals = n(), .groups = "drop"),
          by = c("id", "equipo", "category_key")
        ) %>%
        mutate(goals = replace_na(goals, 0L)) %>%
        filter(apps > 0L | goals > 0L)

      forma_cat_lookup_df <- if (exists("forma_reciente_por_equipo_cat_df") && nrow(forma_reciente_por_equipo_cat_df) > 0) {
        forma_reciente_por_equipo_cat_df
      } else {
        tibble(team = character(), category_key = character(), id_partido = character(), fecha = character(), jornada = character(), opponent = character(), is_home = logical(), gf = numeric(), ga = numeric(), es_resultado_oficial = logical(), result = character(), pos_in_form = integer())
      }

      # --- Precalcular tabla de trayectoria por club (liga por categoría + copa en sénior) ---
      temporada_actual_clubes_str <- {
        ts_vals <- unique(na.omit(competiciones_unicas_df$competicion_temporada))
        ts_vals <- ts_vals[nzchar(trimws(ts_vals))]
        if (length(ts_vals) > 0L) {
          ts_nums <- suppressWarnings(as.integer(substr(ts_vals, 1, 2)))
          ts_vals[order(coalesce(ts_nums, -1L), ts_vals, decreasing = TRUE)][1]
        } else {
          ""
        }
      }

      ligas_finalizadas_club_ids <- {
        comp_l <- competiciones_unicas_df %>%
          filter(
            competicion_id != "reprezentacija",
            !str_detect(tolower(competicion_nombre), "\u043a\u0443\u043f|kup|\u0431\u0430\u0440\u0430\u0436|\u043f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438"),
            competicion_temporada != temporada_actual_clubes_str
          )
        keep_ids <- character(0)
        for (ci in seq_len(nrow(comp_l))) {
          cname <- comp_l$competicion_nombre[ci]
          ctemp <- comp_l$competicion_temporada[ci]
          p_c <- partidos_df %>% filter(competicion_nombre == cname, competicion_temporada == ctemp)
          if (nrow(p_c) == 0L) next
          ep <- if ("es_programado" %in% names(p_c)) coalesce(as.logical(p_c$es_programado), FALSE) else rep(FALSE, nrow(p_c))
          ec <- if ("es_cancelado" %in% names(p_c)) coalesce(as.logical(p_c$es_cancelado), FALSE) else rep(FALSE, nrow(p_c))
          eo <- if ("es_resultado_oficial" %in% names(p_c)) coalesce(as.logical(p_c$es_resultado_oficial), FALSE) else rep(FALSE, nrow(p_c))
          if (comp_l$competicion_id[ci] %in% cancelled_competition_ids) next
          if (any(ep) || any(is.na(p_c$id_partido) & !ec)) next
          keep_ids <- c(keep_ids, comp_l$competicion_id[ci])
        }
        keep_ids
      }

      club_league_history_df <- stats_clasificacion_por_comp_df %>%
        filter(!str_detect(tolower(competicion_nombre), "\u0431\u0430\u0440\u0430\u0436|\u043f\u0440\u0438\u0458\u0430\u0442\u0435\u043b\u0441\u043a\u0438|\u043a\u0443\u043f|kup")) %>%
        left_join(
          competiciones_unicas_df %>% select(competicion_id, categoria, starts_with("nombre_completo_")),
          by = "competicion_id"
        ) %>%
        mutate(
          category_key = obtener_clave_categoria_partido(categoria, competicion_nombre),
          start_year = coalesce(suppressWarnings(as.integer(substr(competicion_temporada, 1, 2))), -1L),
          is_champion = (competicion_id %in% ligas_finalizadas_club_ids) & (Pos == 1L)
        )

      club_cup_history_df <- {
        cup_comps_all <- competiciones_unicas_df %>%
          filter(vapply(competicion_nombre, es_competicion_copa, logical(1)))
        cup_rows_list <- list()
        round_rank_map <- c(
          cup_round_1_16 = 2L,
          cup_round_1_8 = 3L,
          cup_round_1_4 = 4L,
          cup_round_1_2 = 5L,
          cup_round_final = 6L,
          cup_runner_up = 7L,
          archive_champion_label = 8L
        )
        for (ci in seq_len(nrow(cup_comps_all))) {
          cid <- cup_comps_all$competicion_id[ci]
          cname <- cup_comps_all$competicion_nombre[ci]
          ctemp <- cup_comps_all$competicion_temporada[ci]
          p_cup <- partidos_df %>% filter(competicion_nombre == cname, competicion_temporada == ctemp)
          if (nrow(p_cup) == 0L) next
          ec <- if ("es_cancelado" %in% names(p_cup)) coalesce(as.logical(p_cup$es_cancelado), FALSE) else rep(FALSE, nrow(p_cup))
          eo <- if ("es_resultado_oficial" %in% names(p_cup)) coalesce(as.logical(p_cup$es_resultado_oficial), FALSE) else rep(FALSE, nrow(p_cup))
          ep <- if ("es_programado" %in% names(p_cup)) coalesce(as.logical(p_cup$es_programado), FALSE) else rep(FALSE, nrow(p_cup))
          p_cup <- p_cup[!(ec & !eo), , drop = FALSE]
          if (nrow(p_cup) == 0L) next
          is_elim_cup <- str_detect(tolower(cname), "\u0435\u043b\u0438\u043c\u0438\u043d\u0430\u0446|elim")
          if (is_elim_cup) {
            eqs_elim <- unique(na.omit(c(as.character(p_cup$local), as.character(p_cup$visitante))))
            eqs_elim <- eqs_elim[nzchar(trimws(eqs_elim))]
            if (length(eqs_elim) > 0L) {
              cup_rows_list[[length(cup_rows_list) + 1L]] <- tibble(
                team = eqs_elim,
                competicion_temporada = ctemp,
                cup_comp_id = cid,
                cup_round_key = "cup_round_1_16",
                cup_rank = 1L,
                cup_is_champion = FALSE
              )
            }
          } else {
            mapa_k <- crear_mapa_claves_ronda_copa(p_cup)
            ep_sub <- if ("es_programado" %in% names(p_cup)) coalesce(as.logical(p_cup$es_programado), FALSE) else rep(FALSE, nrow(p_cup))
            for (mi in seq_len(nrow(p_cup))) {
              mr <- p_cup[mi, ]
              j_clean <- str_squish(as.character(mr$jornada))
              rk <- unname(mapa_k[j_clean])
              if (length(rk) == 0L || is.na(rk)) {
                if (str_detect(tolower(j_clean), "\u0444\u0438\u043d\u0430\u043b|final")) rk <- "cup_round_final" else rk <- "cup_round_1_16"
              }
              loc_t <- as.character(mr$local)
              vis_t <- as.character(mr$visitante)
              is_played_m <- !ep_sub[mi] && !is.na(mr$goles_local) && !is.na(mr$goles_visitante)
              if (identical(rk, "cup_round_final") && is_played_m && !(cid %in% cancelled_competition_ids)) {
                win_t <- NA_character_
                if (mr$goles_local > mr$goles_visitante) {
                  win_t <- loc_t
                } else if (mr$goles_visitante > mr$goles_local) {
                  win_t <- vis_t
                } else if (!is.na(mr$penales_local) && !is.na(mr$penales_visitante) && mr$penales_local != mr$penales_visitante) {
                  win_t <- if (mr$penales_local > mr$penales_visitante) loc_t else vis_t
                }
                if (!is.na(win_t)) {
                  lose_t <- if (identical(win_t, loc_t)) vis_t else loc_t
                  cup_rows_list[[length(cup_rows_list) + 1L]] <- tibble(
                    team = c(win_t, lose_t),
                    competicion_temporada = c(ctemp, ctemp),
                    cup_comp_id = c(cid, cid),
                    cup_round_key = c("archive_champion_label", "cup_runner_up"),
                    cup_rank = c(8L, 7L),
                    cup_is_champion = c(TRUE, FALSE)
                  )
                  next
                }
              }
              teams_pair <- unique(na.omit(c(loc_t, vis_t)))
              teams_pair <- teams_pair[nzchar(trimws(teams_pair))]
              if (length(teams_pair) > 0L) {
                cup_rows_list[[length(cup_rows_list) + 1L]] <- tibble(
                  team = teams_pair,
                  competicion_temporada = ctemp,
                  cup_comp_id = cid,
                  cup_round_key = rk,
                  cup_rank = unname(round_rank_map[rk] %||% 2L),
                  cup_is_champion = FALSE
                )
              }
            }
          }
        }
        if (length(cup_rows_list) > 0L) {
          bind_rows(cup_rows_list) %>%
            group_by(team, competicion_temporada) %>%
            arrange(desc(cup_rank), .by_group = TRUE) %>%
            slice(1L) %>%
            ungroup()
        } else {
          tibble(team = character(), competicion_temporada = character(), cup_comp_id = character(), cup_round_key = character(), cup_rank = integer(), cup_is_champion = logical())
        }
      }

      # --- Inicia el bucle para cada equipo (solo nombres canónicos actuales) ---
      todos_equipos <- unique(resolver_club_canonico(c(partidos_df$local, partidos_df$visitante)))
      equipos_a_generar <- todos_equipos[
        !(todos_equipos %in% team_names_to_skip_mk) &
          (full_rebuild_needed | generar_slug_club(todos_equipos) %in% affected_team_ids)
      ]
      n_equipos <- length(equipos_a_generar)
      message(sprintf("   > Generating %d team profiles in parallel...", n_equipos))
      if (n_equipos > 0) {
        with_progress({
          p_equipos <- progressor(steps = n_equipos)
          future_lapply(equipos_a_generar, function(team_mk) {
            id_t <- generar_slug_club(team_mk)
            team_aliases <- obtener_aliases_club(team_mk)
            hist_names_df <- obtener_historial_nombres_club(team_mk)

            # ============================================================================
            # == INICIO DE LA L\u00d3GICA LITERAL DEL SCRIPT DE PRUEBAS                       ==
            # ============================================================================

            # --- 3.1. Preparar datos espec\u00edficos del idioma ---
            team_name_spans_val <- entity_name_spans(team_mk)

            # --- 3.2. Preparaci\u00f3n de datos avanzada ---
            stadium_principal_mk <- find_main_stadium(team_mk, valid_partidos_df, estadios_df)
            stadium_principal_spans <- if (!is.na(stadium_principal_mk)) entity_name_spans(stadium_principal_mk) else NULL
            stadium_principal_slug <- if (!is.na(stadium_principal_mk) && nzchar(trimws(stadium_principal_mk))) generar_id_seguro(stadium_principal_mk) else NA_character_
            stadium_principal_href <- if (!is.na(stadium_principal_slug) && nzchar(stadium_principal_slug) && !(exists("stadium_ids_to_skip") && stadium_principal_slug %in% stadium_ids_to_skip)) {
              file.path("..", nombres_carpetas_relativos$estadios, paste0(stadium_principal_slug, ".html"))
            } else {
              NULL
            }

            ruta_logo_principal <- get_club_logo_path(team_mk)

            # -- L\u00d3GICA DE DORSAL LITERAL DEL SCRIPT DE PRUEBAS --
            dorsal_principal_df <- apariciones_df %>%
              filter(equipo %in% team_aliases, !is.na(dorsal)) %>%
              group_by(id, competicion_temporada, competicion_nombre) %>%
              count(dorsal, name = "freq", sort = TRUE) %>%
              slice(1) %>%
              ungroup() %>%
              select(id, competicion_temporada, competicion_nombre, dorsal_principal = dorsal)

            comp_category_map <- valid_partidos_df %>%
              filter(!is.na(categoria), competicion_temporada != "") %>%
              distinct(competicion_nombre, competicion_temporada, categoria)

            # -- L\u00d3GICA DE ROSTER (compacta, solo campos necesarios) --
            stats_jugadoras_con_categoria <- stats_jugadoras_por_equipo_temporada_df %>%
              filter(equipo %in% team_aliases) %>%
              group_by(id, competicion_temporada, competicion_nombre) %>%
              summarise(
                Played = sum(Played, na.rm = TRUE),
                Minutes = sum(Minutes, na.rm = TRUE),
                Goals = sum(Goals, na.rm = TRUE),
                Yellows = sum(Yellows, na.rm = TRUE),
                Reds = sum(Reds, na.rm = TRUE),
                .groups = "drop"
              ) %>%
              left_join(comp_category_map, by = c("competicion_nombre", "competicion_temporada")) %>%
              mutate(category_key = obtener_clave_categoria_partido(categoria, competicion_nombre)) %>%
              left_join(dorsal_principal_df, by = c("id", "competicion_temporada", "competicion_nombre")) %>%
              left_join(jugadoras_stats_df %>% select(id, posicion_final_unificada), by = "id") %>%
              left_join(
                competiciones_unicas_df %>% select(competicion_nombre, competicion_temporada, competicion_id, starts_with("nombre_completo_")),
                by = c("competicion_nombre", "competicion_temporada")
              )

            # -- L\u00d3GICA DE CALENDARIO Y H2H DEL EQUIPO (compacta, sin 95 columnas sobrantes) --
            partidos_del_equipo_con_categoria <- valid_partidos_df %>%
              filter(local %in% team_aliases | visitante %in% team_aliases, !is.na(id_partido)) %>%
              mutate(
                category_key = obtener_clave_categoria_partido(categoria, competicion_nombre),
                es_copa = vapply(competicion_nombre, es_competicion_copa, logical(1)),
                local_slug = vapply(local, generar_id_seguro, character(1)),
                visitante_slug = vapply(visitante, generar_id_seguro, character(1))
              ) %>%
              left_join(estadios_equipo_lookup, by = "id_partido") %>%
              left_join(
                competiciones_unicas_df %>% select(competicion_nombre, competicion_temporada, competicion_id, starts_with("nombre_completo_")),
                by = c("competicion_nombre", "competicion_temporada")
              )

            # Goles compactos de los partidos de este club (tramos de minutos + goleadoras en H2H)
            ids_partidos_equipo <- unique(partidos_del_equipo_con_categoria$id_partido)
            goles_club_df <- goles_equipos_compact_df %>%
              filter(id_partido %in% ids_partidos_equipo) %>%
              transmute(
                m = as.character(id_partido),
                t = minuto_int,
                f = as.integer(resolver_club_canonico(scoring_team) == team_mk),
                p = as.character(id),
                og = as.integer(is_autogol)
              )

            # Jugadoras que han jugado tanto en este club como en un rival dentro de la misma categor\u00eda
            shared_players_df <- apariciones_cat_stats_df %>%
              filter(equipo == team_mk) %>%
              select(id, category_key, apps_team = apps, goals_team = goals) %>%
              inner_join(
                apariciones_cat_stats_df %>%
                  filter(equipo != team_mk) %>%
                  select(id, category_key, rival_mk = equipo, apps_rival = apps, goals_rival = goals),
                by = c("id", "category_key"),
                relationship = "many-to-many"
              ) %>%
              mutate(rival_slug = vapply(rival_mk, generar_slug_club, character(1))) %>%
              arrange(desc(apps_team + apps_rival), desc(goals_team + goals_rival)) %>%
              select(cat = category_key, rival_slug, id, apps_team, goals_team, apps_rival, goals_rival)

            # Forma reciente (\u00faltimos 5 partidos oficiales por categor\u00eda) de este club y sus rivales
            rivales_del_club <- setdiff(unique(resolver_club_canonico(c(
              partidos_del_equipo_con_categoria$local,
              partidos_del_equipo_con_categoria$visitante
            ))), team_mk)
            equipos_forma_relevantes <- unique(c(team_mk, rivales_del_club))
            rivals_recent_form_df <- if (nrow(forma_cat_lookup_df) > 0 && length(equipos_forma_relevantes) > 0) {
              forma_cat_lookup_df %>%
                filter(team %in% equipos_forma_relevantes) %>%
                mutate(
                  team_slug = vapply(team, generar_slug_club, character(1)),
                  opp_slug = vapply(opponent, generar_id_seguro, character(1))
                ) %>%
                arrange(category_key, team_slug, pos_in_form) %>%
                select(cat = category_key, team_slug, id_partido, fecha, jornada, result, gf, ga, is_home, es_resultado_oficial, opponent, opp_slug)
            } else {
              tibble(cat = character(), team_slug = character(), id_partido = character(), fecha = character(), jornada = character(), result = character(), gf = numeric(), ga = numeric(), is_home = logical(), es_resultado_oficial = logical(), opponent = character(), opp_slug = character())
            }

            # --- Diccionarios locales por p\u00e1gina (evitan repetir HTML y URLs de escudos cientos de veces) ---
            all_team_mks_page <- unique(na.omit(c(
              team_mk,
              partidos_del_equipo_con_categoria$local,
              partidos_del_equipo_con_categoria$visitante,
              rivals_recent_form_df$opponent
            )))
            all_team_mks_page <- unique(c(all_team_mks_page, resolver_club_canonico(all_team_mks_page)))
            teams_dict <- setNames(list(), character(0))
            if (length(all_team_mks_page) > 0L) {
              team_slugs_page <- vapply(all_team_mks_page, generar_id_seguro, character(1), USE.NAMES = FALSE)
              keep_t <- !duplicated(team_slugs_page)
              all_team_mks_page <- all_team_mks_page[keep_t]
              team_slugs_page <- team_slugs_page[keep_t]
              teams_dict <- setNames(
                lapply(seq_along(all_team_mks_page), function(ti) {
                  tmk <- all_team_mks_page[ti]
                  list(tmk, as.character(entity_name_spans(tmk)), get_club_logo_path(tmk, size = "sm"), generar_slug_club(tmk))
                }),
                team_slugs_page
              )
            }

            # Diccionario de competiciones presentes en plantilla o partidos
            comps_rows_page <- bind_rows(
              if (nrow(stats_jugadoras_con_categoria) > 0L) {
                stats_jugadoras_con_categoria %>%
                  mutate(.cid = coalesce(as.character(competicion_id), paste0(competicion_nombre, "__", competicion_temporada))) %>%
                  select(.cid, competicion_nombre, competicion_temporada, any_of(paste0("nombre_completo_", IDIOMAS_SOPORTADOS)))
              } else {
                tibble(.cid = character(), competicion_nombre = character(), competicion_temporada = character())
              },
              if (nrow(partidos_del_equipo_con_categoria) > 0L) {
                partidos_del_equipo_con_categoria %>%
                  mutate(.cid = coalesce(as.character(competicion_id), paste0(competicion_nombre, "__", competicion_temporada))) %>%
                  select(.cid, competicion_nombre, competicion_temporada, any_of(paste0("nombre_completo_", IDIOMAS_SOPORTADOS)))
              } else {
                tibble(.cid = character(), competicion_nombre = character(), competicion_temporada = character())
              }
            ) %>%
              filter(!is.na(.cid), nzchar(.cid)) %>%
              distinct(.cid, .keep_all = TRUE)

            comps_dict <- setNames(list(), character(0))
            if (nrow(comps_rows_page) > 0L) {
              comps_dict <- setNames(
                lapply(seq_len(nrow(comps_rows_page)), function(ci) {
                  cr <- comps_rows_page[ci, ]
                  list(as.character(comp_name_spans(cr)), as.integer(es_competicion_copa(cr$competicion_nombre[1])))
                }),
                comps_rows_page$.cid
              )
            }

            # Diccionario de estadios presentes en partidos
            estadios_page_mk <- unique(na.omit(partidos_del_equipo_con_categoria$estadio_mk))
            estadios_page_mk <- estadios_page_mk[nzchar(trimws(estadios_page_mk))]
            stadiums_dict <- setNames(list(), character(0))
            if (length(estadios_page_mk) > 0L) {
              st_slugs <- vapply(estadios_page_mk, generar_id_seguro, character(1), USE.NAMES = FALSE)
              keep_s <- !duplicated(st_slugs)
              estadios_page_mk <- estadios_page_mk[keep_s]
              st_slugs <- st_slugs[keep_s]
              stadiums_dict <- setNames(
                lapply(estadios_page_mk, function(smk) as.character(entity_name_spans(smk))),
                st_slugs
              )
            }

            # Diccionario compacto de nombres de jugadoras (plantilla + goles + doble camiseta)
            ids_jugadoras_page <- unique(na.omit(c(
              stats_jugadoras_con_categoria$id,
              goles_club_df$p,
              shared_players_df$id
            )))
            player_names_map <- setNames(list(), character(0))
            if (length(ids_jugadoras_page) > 0L) {
              p_sub <- jugadoras_lang_df %>% filter(id %in% ids_jugadoras_page)
              if (nrow(p_sub) > 0L) {
                player_names_map <- setNames(
                  lapply(seq_len(nrow(p_sub)), function(pi_idx) {
                    pr <- p_sub[pi_idx, ]
                    mk_n <- as.character(pr$PlayerName_mk[1] %||% pr$id[1])
                    sq_n <- as.character(pr$PlayerName_sq[1] %||% mk_n)
                    es_n <- as.character(pr$PlayerName_es[1] %||% mk_n)
                    en_n <- as.character(pr$PlayerName_en[1] %||% mk_n)
                    if (sq_n == es_n && es_n == en_n) list(mk_n, sq_n) else list(mk_n, sq_n, es_n, en_n)
                  }),
                  p_sub$id
                )
              }
            }

            translations_list <- list()
            for (lang in IDIOMAS_SOPORTADOS) {
              translations_list[[lang]] <- list(
                position_goalkeeper = textos[[lang]][["position_goalkeeper"]],
                position_defender = textos[[lang]][["position_defender"]],
                position_midfielder = textos[[lang]][["position_midfielder"]],
                position_forward = textos[[lang]][["position_forward"]],
                col_dorsal = "#",
                col_player = textos[[lang]][["team_roster_player"]],
                col_apps = textos[[lang]][["player_apps_short"]],
                col_mins = textos[[lang]][["player_mins_short"]],
                col_goals = textos[[lang]][["player_goals_short"]],
                col_cards = textos[[lang]][["team_roster_cards"]],
                no_players_found = textos[[lang]][["team_roster_no_players"]],
                no_matches_found = textos[[lang]][["team_schedule_no_matches"]],
                col_date = textos[[lang]][["match_date"]],
                col_match = textos[[lang]][["match_match"]],
                col_competition = textos[[lang]][["player_competition"]],
                category_senior = textos[[lang]][["category_senior"]],
                category_youth = textos[[lang]][["category_youth"]],
                category_cadet = textos[[lang]][["category_cadet"]],
                category_pioneri = textos[[lang]][["category_pioneri"]],
                category_mladi_pioneri = textos[[lang]][["category_mladi_pioneri"]],
                category_pomali_petlinja = textos[[lang]][["category_pomali_petlinja"]],
                category_petlinja = textos[[lang]][["category_petlinja"]],
                match_cancelled = textos[[lang]][["match_cancelled"]],
                future_undated_toggle = textos[[lang]][["team_future_undated_toggle"]],
                round_prefix_short = textos[[lang]][["round_prefix_short"]],
                standings_form = textos[[lang]][["standings_form"]],
                standings_p = textos[[lang]][["standings_p"]],
                standings_w = textos[[lang]][["standings_w"]],
                standings_d = textos[[lang]][["standings_d"]],
                standings_l = textos[[lang]][["standings_l"]],
                form_w = textos[[lang]][["form_w"]],
                form_d = textos[[lang]][["form_d"]],
                form_l = textos[[lang]][["form_l"]],
                form_last_5 = textos[[lang]][["form_last_5"]],
                form_last_10 = textos[[lang]][["form_last_10"]],
                form_home_short = textos[[lang]][["form_home_short"]],
                form_away_short = textos[[lang]][["form_away_short"]],
                form_current_streak = textos[[lang]][["form_current_streak"]],
                form_best_win_streak = textos[[lang]][["form_best_win_streak"]],
                form_best_unbeaten = textos[[lang]][["form_best_unbeaten"]],
                form_scoring_streak = textos[[lang]][["form_scoring_streak"]],
                form_clean_sheet_streak = textos[[lang]][["form_clean_sheet_streak"]],
                form_wins_in_row = textos[[lang]][["form_wins_in_row"]],
                form_unbeaten_in_row = textos[[lang]][["form_unbeaten_in_row"]],
                form_draws_in_row = textos[[lang]][["form_draws_in_row"]],
                form_losses_in_row = textos[[lang]][["form_losses_in_row"]],
                form_home_away_split = textos[[lang]][["form_home_away_split"]],
                form_goal_timing = textos[[lang]][["form_goal_timing"]],
                form_goals_scored_label = textos[[lang]][["form_goals_scored_label"]],
                form_goals_conceded_label = textos[[lang]][["form_goals_conceded_label"]],
                form_all_competitions_cat = textos[[lang]][["form_all_competitions_cat"]],
                team_tab_h2h = textos[[lang]][["team_tab_h2h"]],
                h2h_opponent = textos[[lang]][["h2h_opponent"]],
                h2h_all_opponents = textos[[lang]][["h2h_all_opponents"]],
                h2h_back_to_all = textos[[lang]][["h2h_back_to_all"]],
                h2h_venue = textos[[lang]][["h2h_venue"]],
                h2h_venue_all = textos[[lang]][["h2h_venue_all"]],
                h2h_venue_home = textos[[lang]][["h2h_venue_home"]],
                h2h_venue_away = textos[[lang]][["h2h_venue_away"]],
                h2h_comp_all = textos[[lang]][["h2h_comp_all"]],
                h2h_comp_league = textos[[lang]][["h2h_comp_league"]],
                h2h_comp_cup = textos[[lang]][["h2h_comp_cup"]],
                h2h_wins = textos[[lang]][["h2h_wins"]],
                h2h_draws = textos[[lang]][["h2h_draws"]],
                h2h_losses = textos[[lang]][["h2h_losses"]],
                h2h_goals_balance = textos[[lang]][["h2h_goals_balance"]],
                h2h_goals_per_match = textos[[lang]][["h2h_goals_per_match"]],
                h2h_clean_sheets = textos[[lang]][["h2h_clean_sheets"]],
                h2h_biggest_win = textos[[lang]][["h2h_biggest_win"]],
                h2h_biggest_loss = textos[[lang]][["h2h_biggest_loss"]],
                h2h_current_h2h_streak = textos[[lang]][["h2h_current_h2h_streak"]],
                h2h_top_scorers = textos[[lang]][["h2h_top_scorers"]],
                h2h_shared_players = textos[[lang]][["h2h_shared_players"]],
                h2h_show_all_players = textos[[lang]][["h2h_show_all_players"]],
                h2h_upcoming_match = textos[[lang]][["h2h_upcoming_match"]],
                h2h_match_history = textos[[lang]][["h2h_match_history"]],
                h2h_no_matches = textos[[lang]][["h2h_no_matches"]],
                h2h_win_pct = textos[[lang]][["h2h_win_pct"]],
                h2h_recent_form_cat = textos[[lang]][["h2h_recent_form_cat"]],
                match_stadium = textos[[lang]][["match_stadium"]]
              )
            }

            # Ensure there are no duplicated categoria columns (categoria.x / categoria.y)
            if (exists("stats_jugadoras_con_categoria") && !is.null(stats_jugadoras_con_categoria) && nrow(stats_jugadoras_con_categoria) > 0) {
              if ("categoria.x" %in% names(stats_jugadoras_con_categoria) || "categoria.y" %in% names(stats_jugadoras_con_categoria) || !"categoria" %in% names(stats_jugadoras_con_categoria)) {
                stats_jugadoras_con_categoria <- stats_jugadoras_con_categoria %>%
                  mutate(
                    categoria = coalesce(
                      if ("categoria" %in% names(.)) as.character(.data$categoria) else NA_character_,
                      if ("categoria.x" %in% names(.)) as.character(.data$`categoria.x`) else NA_character_,
                      if ("categoria.y" %in% names(.)) as.character(.data$`categoria.y`) else NA_character_
                    )
                  ) %>%
                  select(-any_of(c("categoria.x", "categoria.y")))
              }
            }
            if (exists("partidos_del_equipo_con_categoria") && !is.null(partidos_del_equipo_con_categoria) && nrow(partidos_del_equipo_con_categoria) > 0) {
              if ("categoria.x" %in% names(partidos_del_equipo_con_categoria) || "categoria.y" %in% names(partidos_del_equipo_con_categoria) || !"categoria" %in% names(partidos_del_equipo_con_categoria)) {
                partidos_del_equipo_con_categoria <- partidos_del_equipo_con_categoria %>%
                  mutate(
                    categoria = coalesce(
                      if ("categoria" %in% names(.)) as.character(.data$categoria) else NA_character_,
                      if ("categoria.x" %in% names(.)) as.character(.data$`categoria.x`) else NA_character_,
                      if ("categoria.y" %in% names(.)) as.character(.data$`categoria.y`) else NA_character_
                    )
                  ) %>%
                  select(-any_of(c("categoria.x", "categoria.y")))
              }
            }

            # --- Serializaci\u00f3n compacta v2 (tuplas + diccionarios locales, ~93 % m\u00e1s ligera) ---
            roster_compact <- if (nrow(stats_jugadoras_con_categoria) > 0L) {
              rc_df <- stats_jugadoras_con_categoria
              cid_vec <- coalesce(as.character(rc_df$competicion_id), paste0(rc_df$competicion_nombre, "__", rc_df$competicion_temporada))
              lapply(seq_len(nrow(rc_df)), function(ri) {
                list(
                  as.character(rc_df$id[ri]),
                  as.character(rc_df$competicion_temporada[ri]),
                  as.character(rc_df$category_key[ri]),
                  cid_vec[ri],
                  if (is.na(rc_df$dorsal_principal[ri])) NULL else as.integer(rc_df$dorsal_principal[ri]),
                  if (is.na(rc_df$posicion_final_unificada[ri])) "" else as.character(rc_df$posicion_final_unificada[ri]),
                  as.integer(coalesce(rc_df$Played[ri], 0)),
                  as.integer(coalesce(rc_df$Minutes[ri], 0)),
                  as.integer(coalesce(rc_df$Goals[ri], 0)),
                  as.integer(coalesce(rc_df$Yellows[ri], 0)),
                  as.integer(coalesce(rc_df$Reds[ri], 0))
                )
              })
            } else {
              list()
            }

            matches_compact <- if (nrow(partidos_del_equipo_con_categoria) > 0L) {
              mc_df <- partidos_del_equipo_con_categoria
              cid_vec <- coalesce(as.character(mc_df$competicion_id), paste0(mc_df$competicion_nombre, "__", mc_df$competicion_temporada))
              st_slug_vec <- ifelse(!is.na(mc_df$estadio_mk) & nzchar(trimws(mc_df$estadio_mk)), vapply(mc_df$estadio_mk, generar_id_seguro, character(1), USE.NAMES = FALSE), "")
              off_v <- if ("es_resultado_oficial" %in% names(mc_df)) as.integer(coalesce(as.logical(mc_df$es_resultado_oficial), FALSE)) else integer(nrow(mc_df))
              can_v <- if ("es_cancelado" %in% names(mc_df)) as.integer(coalesce(as.logical(mc_df$es_cancelado), FALSE)) else integer(nrow(mc_df))
              sch_v <- if ("es_programado" %in% names(mc_df)) as.integer(coalesce(as.logical(mc_df$es_programado), FALSE)) else integer(nrow(mc_df))
              flags_v <- off_v + 2L * can_v + 4L * sch_v
              lapply(seq_len(nrow(mc_df)), function(mi) {
                list(
                  as.character(mc_df$id_partido[mi]),
                  as.character(mc_df$competicion_temporada[mi]),
                  as.character(mc_df$category_key[mi]),
                  cid_vec[mi],
                  if (is.na(mc_df$jornada[mi])) "" else as.character(mc_df$jornada[mi]),
                  if (is.na(mc_df$fecha[mi])) "" else as.character(mc_df$fecha[mi]),
                  if (is.na(mc_df$hora[mi])) "" else as.character(mc_df$hora[mi]),
                  as.character(mc_df$local_slug[mi]),
                  as.character(mc_df$visitante_slug[mi]),
                  if (is.na(mc_df$goles_local[mi])) NULL else as.integer(mc_df$goles_local[mi]),
                  if (is.na(mc_df$goles_visitante[mi])) NULL else as.integer(mc_df$goles_visitante[mi]),
                  if (is.na(mc_df$penales_local[mi])) NULL else as.integer(mc_df$penales_local[mi]),
                  if (is.na(mc_df$penales_visitante[mi])) NULL else as.integer(mc_df$penales_visitante[mi]),
                  if (is.na(mc_df$duracion_partido[mi])) NULL else as.integer(mc_df$duracion_partido[mi]),
                  st_slug_vec[mi],
                  flags_v[mi]
                )
              })
            } else {
              list()
            }

            goals_compact <- if (nrow(goles_club_df) > 0L) {
              lapply(seq_len(nrow(goles_club_df)), function(gi) {
                list(
                  goles_club_df$m[gi],
                  if (is.na(goles_club_df$t[gi])) NULL else as.integer(goles_club_df$t[gi]),
                  as.integer(goles_club_df$f[gi]),
                  if (is.na(goles_club_df$p[gi])) NULL else as.character(goles_club_df$p[gi]),
                  as.integer(goles_club_df$og[gi])
                )
              })
            } else {
              list()
            }

            shared_compact <- if (nrow(shared_players_df) > 0L) {
              lapply(seq_len(nrow(shared_players_df)), function(si) {
                list(
                  shared_players_df$cat[si],
                  shared_players_df$rival_slug[si],
                  as.character(shared_players_df$id[si]),
                  as.integer(shared_players_df$apps_team[si]),
                  as.integer(shared_players_df$goals_team[si]),
                  as.integer(shared_players_df$apps_rival[si]),
                  as.integer(shared_players_df$goals_rival[si])
                )
              })
            } else {
              list()
            }

            rivals_form_compact <- if (nrow(rivals_recent_form_df) > 0L) {
              lapply(seq_len(nrow(rivals_recent_form_df)), function(fi) {
                list(
                  rivals_recent_form_df$cat[fi],
                  rivals_recent_form_df$team_slug[fi],
                  as.character(rivals_recent_form_df$id_partido[fi]),
                  if (is.na(rivals_recent_form_df$fecha[fi])) "" else as.character(rivals_recent_form_df$fecha[fi]),
                  if (is.na(rivals_recent_form_df$jornada[fi])) "" else as.character(rivals_recent_form_df$jornada[fi]),
                  as.character(rivals_recent_form_df$result[fi]),
                  as.integer(rivals_recent_form_df$gf[fi]),
                  as.integer(rivals_recent_form_df$ga[fi]),
                  as.integer(isTRUE(rivals_recent_form_df$is_home[fi])),
                  as.integer(isTRUE(rivals_recent_form_df$es_resultado_oficial[fi])),
                  as.character(rivals_recent_form_df$opp_slug[fi])
                )
              })
            } else {
              list()
            }

            datos_para_js <- toJSON(list(
              v = 2L,
              team_mk = team_mk,
              team_slug = id_t,
              team_lang = as.character(team_name_spans_val),
              team_logo_url = ruta_logo_principal,
              teams = teams_dict,
              comps = comps_dict,
              stadiums = stadiums_dict,
              roster_data = roster_compact,
              matches_data = matches_compact,
              goals_data = goals_compact,
              player_names = player_names_map,
              shared_players = shared_compact,
              rivals_recent_form = rivals_form_compact,
              translations = translations_list
            ), auto_unbox = TRUE, na = "null", null = "null")
            script_datos_json <- tags$script(id = "team-page-data", type = "application/json", HTML(datos_para_js))

            # --- 3.4. Construcci\u00f3n del HTML de la p\u00e1gina (Literal) ---
            formerly_note_el <- if (nrow(hist_names_df) > 0L) {
              hist_html_parts <- vapply(seq_len(nrow(hist_names_df)), function(hi) {
                row_h <- hist_names_df[hi, ]
                nm_html <- gsub("\r?\n", "", as.character(entity_name_spans(row_h$old_name)))
                if (!is.na(row_h$until_season) && nzchar(row_h$until_season)) {
                  until_html <- gsub("\r?\n", "", as.character(t_html("club_until_season")))
                  paste0(nm_html, " (", until_html, " ", row_h$until_season, ")")
                } else {
                  nm_html
                }
              }, character(1))
              lbl_html <- gsub("\r?\n", "", as.character(t_html("club_formerly_label")))
              tags$div(
                class = "team-formerly-note",
                HTML(paste0(
                  '<span class="team-formerly-label">', lbl_html, ':</span> ',
                  paste(hist_html_parts, collapse = " \u00b7 ")
                ))
              )
            } else {
              NULL
            }

            team_header_final <- tags$div(
              class = "team-header-container-v5",
              tags$div(class = "team-logo-main", tags$img(src = ruta_logo_principal, alt = "Logo", width = 88L, height = 88L, loading = "lazy", decoding = "async")),
              tags$div(
                class = "team-header-info",
                tags$h2(class = "team-name-v3", team_name_spans_val),
                formerly_note_el,
                if (!is.null(stadium_principal_spans)) {
                  tags$div(
                    class = "info-item",
                    tags$div(class = "info-icon", HTML('<svg xmlns="http://www.w3.org/2000/svg" height="24" viewBox="0 -960 960 960" width="24"><path d="M480-480q33 0 56.5-23.5T560-560q0-33-23.5-56.5T480-640q-33 0-56.5 23.5T400-560q0 33 23.5 56.5T480-480Zm0 400Q319-217 239.5-334.5T160-552q0-150 96.5-239T480-880q127 0 223.5 89T800-552q0 100-79.5 217.5T480-80Z"/></svg>')),
                    tags$div(
                      class = "info-text",
                      tags$span(class = "info-label", t_html("match_stadium")),
                      tags$span(
                        class = "info-value",
                        if (!is.null(stadium_principal_href)) {
                          tags$a(href = stadium_principal_href, class = "team-stadium-link", stadium_principal_spans)
                        } else {
                          stadium_principal_spans
                        }
                      )
                    )
                  )
                }
              )
            )
            # --- 3.3b. Trayectoria sobria del club por temporada y categor\u00eda ---
            team_league_hist <- club_league_history_df %>% filter(team %in% team_aliases)
            team_cup_hist <- club_cup_history_df %>%
              filter(team %in% team_aliases) %>%
              group_by(competicion_temporada) %>%
              arrange(desc(cup_rank), .by_group = TRUE) %>%
              slice(1L) %>%
              ungroup()
            hist_cat_order <- c("category_senior", "category_youth", "category_cadet", "category_pioneri", "category_mladi_pioneri", "category_petlinja", "category_pomali_petlinja")
            hist_cats_present <- unique(c(
              team_league_hist$category_key,
              if (nrow(team_cup_hist) > 0L) "category_senior" else character(0)
            ))
            hist_cats <- c(intersect(hist_cat_order, hist_cats_present), setdiff(hist_cats_present, hist_cat_order))
            has_history_tab <- length(hist_cats) > 0L

            history_panel <- if (has_history_tab) {
              cat_switcher_html <- if (length(hist_cats) > 1L) {
                tags$div(
                  class = "history-cat-bar",
                  tags$div(
                    class = "segmented-control",
                    role = "group",
                    map(seq_along(hist_cats), function(hci) {
                      ck <- hist_cats[hci]
                      tags$button(
                        type = "button",
                        class = if (hci == 1L) "seg-btn history-cat-btn active" else "seg-btn history-cat-btn",
                        `data-history-cat` = ck,
                        t_html(ck)
                      )
                    })
                  )
                )
              } else {
                NULL
              }

              cat_panels_html <- map(seq_along(hist_cats), function(hci) {
                ck <- hist_cats[hci]
                is_senior_hist <- identical(ck, "category_senior")
                rows_cat <- team_league_hist %>% filter(category_key == ck)
                if (is_senior_hist) {
                  rows_cat <- rows_cat %>%
                    full_join(
                      team_cup_hist %>% select(competicion_temporada, cup_team = team, cup_comp_id, cup_round_key, cup_is_champion),
                      by = "competicion_temporada"
                    ) %>%
                    mutate(start_year = coalesce(start_year, suppressWarnings(as.integer(substr(competicion_temporada, 1, 2))), -1L))
                }
                rows_cat <- rows_cat %>% arrange(desc(start_year), desc(competicion_temporada))

                th_cells <- tagList(
                  tags$th(t_html("player_season")),
                  tags$th(t_html("history_col_league")),
                  tags$th(t_html("standings_pos")),
                  tags$th(t_html("standings_p")),
                  tags$th(t_html("standings_w")),
                  tags$th(t_html("standings_d")),
                  tags$th(t_html("standings_l")),
                  tags$th(t_html("standings_gf")),
                  tags$th(t_html("standings_ga")),
                  tags$th(t_html("standings_pts")),
                  if (is_senior_hist) tags$th(class = "history-cup-cell", t_html("history_col_cup"))
                )

                tb_rows <- map(seq_len(nrow(rows_cat)), function(rhi) {
                  hr <- rows_cat[rhi, ]
                  has_league_row <- !is.na(hr$competicion_id) && nzchar(hr$competicion_id)
                  league_cell <- if (has_league_row) {
                    tags$a(
                      href = file.path("..", nombres_carpetas_relativos$competiciones, paste0(hr$competicion_id, ".html")),
                      class = "history-comp-link",
                      comp_name_spans(hr, season_override = "")
                    )
                  } else {
                    "-"
                  }
                  pos_cell <- if (has_league_row && !is.na(hr$Pos)) {
                    if (isTRUE(hr$is_champion)) {
                      tags$span(class = "history-pos-champ", hr$Pos)
                    } else {
                      hr$Pos
                    }
                  } else {
                    "-"
                  }
                  cup_td <- if (is_senior_hist) {
                    has_cup_row <- !is.na(hr$cup_round_key) && nzchar(hr$cup_round_key)
                    if (has_cup_row) {
                      cup_cls <- if (isTRUE(hr$cup_is_champion)) "history-cup-link history-cup-champ" else "history-cup-link"
                      tags$td(class = "history-cup-cell", tags$a(
                        href = file.path("..", nombres_carpetas_relativos$competiciones, paste0(hr$cup_comp_id, ".html")),
                        class = cup_cls,
                        t_html(hr$cup_round_key)
                      ))
                    } else {
                      tags$td(class = "history-cup-cell", "-")
                    }
                  } else {
                    NULL
                  }
                  row_team_mk <- if ("cup_team" %in% names(hr)) coalesce(as.character(hr$team), as.character(hr$cup_team)) else as.character(hr$team)
                  row_alias_el <- if (!is.na(row_team_mk) && nzchar(row_team_mk) && row_team_mk != team_mk) {
                    tags$span(class = "history-alias-note", entity_name_spans(row_team_mk))
                  } else {
                    NULL
                  }
                  tags$tr(
                    class = if (isTRUE(hr$is_champion)) "history-row-champ" else NULL,
                    tags$td(class = "history-season-cell", hr$competicion_temporada, row_alias_el),
                    tags$td(league_cell),
                    tags$td(pos_cell),
                    tags$td(if (has_league_row) hr$P else "-"),
                    tags$td(if (has_league_row) hr$W else "-"),
                    tags$td(if (has_league_row) hr$D else "-"),
                    tags$td(if (has_league_row) hr$L else "-"),
                    tags$td(if (has_league_row) hr$GF else "-"),
                    tags$td(if (has_league_row) hr$GA else "-"),
                    tags$td(if (has_league_row) tags$strong(hr$Pts) else "-"),
                    cup_td
                  )
                })

                tags$div(
                  class = if (hci == 1L) "history-cat-panel active" else "history-cat-panel",
                  `data-history-cat` = ck,
                  tags$div(
                    class = "table-scroll-wrapper",
                    tags$table(
                      class = "stats-table-season history-table",
                      tags$thead(tags$tr(th_cells)),
                      tags$tbody(tb_rows)
                    )
                  )
                )
              })

              tags$div(
                id = "history-panel",
                class = "tab-panel",
                cat_switcher_html,
                cat_panels_html
              )
            } else {
              NULL
            }

            tab_navigation <- tags$div(
              class = "tab-nav-v4",
              tags$button(class = "tab-button-v4 active", `data-tab-target` = "roster-panel", t_html("team_tab_roster")),
              tags$button(class = "tab-button-v4", `data-tab-target` = "schedule-panel", t_html("team_tab_schedule")),
              tags$button(class = "tab-button-v4", `data-tab-target` = "h2h-panel", t_html("team_tab_h2h")),
              if (has_history_tab) tags$button(class = "tab-button-v4", `data-tab-target` = "history-panel", t_html("team_tab_history"))
            )
            available_seasons_roster <- if (nrow(stats_jugadoras_con_categoria) > 0) sort(unique(stats_jugadoras_con_categoria$competicion_temporada), decreasing = TRUE) else c()
            available_seasons_schedule <- if (nrow(partidos_del_equipo_con_categoria) > 0) sort(unique(partidos_del_equipo_con_categoria$competicion_temporada), decreasing = TRUE) else c()
            roster_panel <- tags$div(
              id = "roster-panel", class = "tab-panel active",
              tags$div(
                class = "filters-and-pills-container",
                tags$div(
                  class = "filter-bar-v2",
                  tags$div(class = "filter-group", tags$label(`for` = "roster-season-filter", t_html("player_season")), tags$select(id = "roster-season-filter", map(available_seasons_roster, ~ tags$option(value = .x, .x)))),
                  tags$div(class = "filter-group", tags$label(`for` = "roster-category-filter", t_html("category_header")), tags$select(id = "roster-category-filter"))
                ),
                tags$div(id = "roster-competition-pills", class = "competition-pills-container")
              ),
              tags$div(id = "roster-table-container")
            )
            schedule_panel <- tags$div(
              id = "schedule-panel", class = "tab-panel",
              tags$div(
                class = "filters-and-pills-container",
                tags$div(
                  class = "filter-bar-v2",
                  tags$div(class = "filter-group", tags$label(`for` = "schedule-season-filter", t_html("player_season")), tags$select(id = "schedule-season-filter", map(available_seasons_schedule, ~ tags$option(value = .x, .x)))),
                  tags$div(class = "filter-group", tags$label(`for` = "schedule-category-filter", t_html("category_header")), tags$select(id = "schedule-category-filter"))
                ),
                tags$div(id = "schedule-competition-pills", class = "competition-pills-container")
              ),
              tags$div(id = "team-form-container"),
              tags$div(id = "schedule-table-container")
            )
            h2h_panel <- tags$div(
              id = "h2h-panel", class = "tab-panel",
              tags$div(
                class = "filters-and-pills-container h2h-controls",
                tags$div(
                  class = "filter-bar-v2 h2h-toolbar",
                  tags$div(class = "filter-group", tags$label(`for` = "h2h-category-filter", t_html("category_header")), tags$select(id = "h2h-category-filter")),
                  tags$div(
                    id = "h2h-comp-group",
                    class = "filter-group h2h-seg-group",
                    tags$span(class = "h2h-seg-label", t_html("player_competition")),
                    tags$div(id = "h2h-comp-pills", class = "segmented-control", role = "group")
                  ),
                  tags$div(
                    class = "filter-group h2h-seg-group",
                    tags$span(class = "h2h-seg-label", t_html("h2h_venue")),
                    tags$div(id = "h2h-venue-pills", class = "segmented-control", role = "group")
                  )
                )
              ),
              tags$div(id = "h2h-content-container")
            )
            contenido_equipo <- tagList(
              crear_migas_pan(list(
                list(label = t_html("menu_teams"), href = paste0("../", nombres_archivos_traducidos$teams, ".html")),
                list(label = team_name_spans_val, href = NULL)
              )),
              team_header_final, tab_navigation, roster_panel, schedule_panel, h2h_panel, history_panel
            )

            # --- 4. Ensamblado final ---
            pagina_equipo_final <- crear_pagina_html(contenido_equipo, t("site_title"), path_to_assets = "..", script_password_lang, current_page_id = "teams", title_by_lang = title_map_for_entity(team_mk))
            pagina_equipo_final$children[[2]]$children <- tagAppendChildren(pagina_equipo_final$children[[2]]$children, script_datos_json)
            save_page_html(pagina_equipo_final, file = file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$timovi, paste0(id_t, ".html")))
            p_equipos()

            # ============================================================================
            # == FIN DE LA L\u00d3GICA LITERAL                                                ==
            # ============================================================================
          }, future.seed = TRUE, future.packages = pkgs_paralelos)
        })
      }

      # Generar páginas ligeras de redirección para nombres antiguos de club (evita 404 en local y enlaces antiguos)
      if (exists("club_continuity_df") && !is.null(club_continuity_df) && nrow(club_continuity_df) > 0L) {
        old_alias_names <- unique(club_continuity_df$old_name)
        for (old_nm in old_alias_names) {
          canon_nm <- resolver_club_canonico(old_nm)
          if (!is.na(old_nm) && nzchar(old_nm) && old_nm != canon_nm) {
            old_slug <- generar_id_seguro(old_nm)
            canon_slug <- generar_slug_club(canon_nm)
            if (old_slug != canon_slug) {
              redirect_path <- file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$timovi, paste0(old_slug, ".html"))
              target_file <- paste0(canon_slug, ".html")
              redirect_html <- paste0(
                '<!DOCTYPE html>\n<html lang="mk">\n<head>\n',
                '  <meta charset="UTF-8">\n',
                '  <meta name="robots" content="noindex">\n',
                '  <link rel="canonical" href="', target_file, '">\n',
                '  <meta http-equiv="refresh" content="0; url=', target_file, '">\n',
                '  <title>Redirecting…</title>\n',
                '  <script>window.location.replace("', target_file, '" + window.location.search + window.location.hash);</script>\n',
                '</head>\n<body>\n',
                '  <p><a href="', target_file, '">', target_file, '</a></p>\n',
                '</body>\n</html>\n'
              )
              writeLines(redirect_html, redirect_path, useBytes = TRUE)
              message(paste("   > Generated alias redirect:", basename(redirect_path), "->", target_file))
            }
          }
        }
      }
    }


    if (GENERAR_PERFILES_ARBITRO) {
      todos_arbitros <- unique(arbitros_df$ime)
      arbitros_a_generar <- todos_arbitros[
        !(generar_id_seguro(todos_arbitros) %in% referee_ids_to_skip) &
          (full_rebuild_needed | generar_id_seguro(todos_arbitros) %in% affected_referee_ids)
      ]
      n_arbitros <- length(arbitros_a_generar)
      message(sprintf("   > Generating %d referee profiles in parallel...", n_arbitros))
      if (n_arbitros > 0) {
        with_progress({
          p_arbitros <- progressor(steps = n_arbitros)
          future_lapply(arbitros_a_generar, function(arb_mk) {
            id_a <- generar_id_seguro(arb_mk)

            arb_name_spans <- entity_name_spans(arb_mk)
            temporadas_summary <- stats_arbitros_por_temporada_df %>%
              filter(ime == arb_mk) %>%
              left_join(competiciones_unicas_df %>% select(-any_of("categoria")), by = c("competicion_nombre", "competicion_temporada")) %>%
              select(competicion_temporada, competicion_nombre, !!sym(comp_name_col), num_matches)

            path_rel_partidos <- file.path("..", nombres_carpetas_relativos$partidos)

            tbody_content <- if (nrow(temporadas_summary) > 0) {
              map(1:nrow(temporadas_summary), function(j) {
                stage <- temporadas_summary[j, ]
                details_id <- paste0("details-arbitro-", id_a, "-", j)
                comp_row_ref <- competiciones_unicas_df %>% filter(competicion_nombre == stage$competicion_nombre, competicion_temporada == stage$competicion_temporada) %>% slice(1)
                nombre_competicion_mostrado <- comp_name_spans(comp_row_ref)

                historial_stage_mk <- arbitros_df %>%
                  filter(ime == arb_mk) %>%
                  left_join(valid_partidos_df, by = "id_partido") %>%
                  filter(competicion_temporada == stage$competicion_temporada, competicion_nombre == stage$competicion_nombre) %>%
                  mutate(fecha_date = as.Date(fecha, format = "%d.%m.%Y")) %>%
                  arrange(desc(fecha_date))

                historial_stage <- historial_stage_mk %>%
                  left_join(entidades_all_lang_df, by = c("local" = "original_name")) %>%
                  left_join(entidades_all_lang_df, by = c("visitante" = "original_name"))

                tabla_detalles <- tags$div(
                  class = "table-scroll-wrapper",
                  tags$table(
                    class = "sp-table",
                    tags$thead(tags$tr(
                      tags$th(t_html("team_header_date")),
                      tags$th(t_html("round_prefix")),
                      tags$th(class = "sp-col-match", t_html("match_header_match")),
                      tags$th(t_html("referee_header_role"))
                    )),
                    tags$tbody(map(1:nrow(historial_stage), function(p_idx) {
                      partido <- historial_stage[p_idx, ]
                      is_cancelled <- isTRUE(partido$es_cancelado)
                      is_official <- isTRUE(partido$es_resultado_oficial)
                      resultado_txt <- if (is_cancelled && !is_official) {
                        t_html("match_cancelled")
                      } else {
                        res <- paste0(partido$goles_local, "-", partido$goles_visitante)
                        if ("penales_local" %in% names(partido) && "penales_visitante" %in% names(partido) && !is.na(partido$penales_local) && !is.na(partido$penales_visitante)) {
                          res <- sprintf("%s (%s-%s)", res, partido$penales_local, partido$penales_visitante)
                        }
                        if (is_official) res <- paste0(res, "*")
                        res
                      }
                      has_link <- !is_cancelled || is_official
                      match_href <- if (has_link) file.path(path_rel_partidos, paste0(partido$id_partido, ".html")) else NULL
                      match_inner <- tagList(
                        tags$span(class = "sp-team-side sp-team-home", tags$span(class = "sp-team-name", entity_name_spans(partido$local)), get_logo_tag(partido$local, css_class = "sp-table-logo")),
                        tags$span(class = "sp-result", resultado_txt),
                        tags$span(class = "sp-team-side sp-team-away", get_logo_tag(partido$visitante, css_class = "sp-table-logo"), tags$span(class = "sp-team-name", entity_name_spans(partido$visitante)))
                      )
                      match_cell <- if (has_link) {
                        tags$a(href = match_href, class = "sp-match-cell sp-match-link", match_inner)
                      } else {
                        tags$span(class = "sp-match-cell", match_inner)
                      }
                      tags$tr(
                        class = if (is_cancelled && !is_official) "sp-match-row-cancelled" else "sp-clickable-row",
                        `data-href` = match_href,
                        tags$td(partido$fecha),
                        tags$td(partido$jornada),
                        tags$td(match_cell),
                        tags$td(render_role_label(partido$uloga, partido$uloga_raw %||% NA_character_))
                      )
                    }))
                  )
                )

                summary_row <- tags$tr(
                  class = "summary-row", onclick = sprintf("toggleDetails('%s')", details_id),
                  tags$td(stage$competicion_temporada),
                  tags$td(nombre_competicion_mostrado),
                  tags$td(stage$num_matches)
                )

                details_row <- tags$tr(
                  id = details_id, class = "details-row",
                  tags$td(colspan = "3", tags$div(class = "details-content", tabla_detalles))
                )

                tagList(summary_row, details_row)
              })
            } else {
              tags$tr(tags$td(colspan = "3", t_html("player_no_matches")))
            }

            ciudad_arbitra <- (arbitros_df %>% filter(ime == arb_mk) %>% slice(1))$ciudad

            ciudad_arbitra_spans <- if (!is.na(ciudad_arbitra) && nzchar(trimws(ciudad_arbitra))) {
              tagList(lapply(IDIOMAS_SOPORTADOS, function(l) {
                texto <- ciudad_arbitra
                if (l != "mk" && exists("mapa_ciudades_long_df") && !is.null(mapa_ciudades_long_df) && nrow(mapa_ciudades_long_df) > 0) {
                  traduccion <- mapa_ciudades_long_df %>%
                    filter(.data$lang == l, mk == ciudad_arbitra) %>%
                    pull(translated_city)
                  if (length(traduccion) > 0 && !is.na(traduccion[1]) && nzchar(traduccion[1])) {
                    texto <- traduccion[1]
                  }
                }
                tags$span(class = paste0("lang-", l), paste0("(", texto, ")"))
              }))
            } else {
              NULL
            }

            titulo_perfil_arbitra <- tags$h2(
              arb_name_spans,
              if (!is.null(ciudad_arbitra_spans)) {
                tags$span(class = "sp-city-subtitle", ciudad_arbitra_spans)
              }
            )

            # --- Resumen de trayectoria arbitral (roles + tarjetas como árbitro principal) ---
            arb_hist_valid <- arbitros_df %>%
              filter(ime == arb_mk) %>%
              inner_join(
                valid_partidos_df %>%
                  filter(!(es_programado %in% TRUE)) %>%
                  select(id_partido, es_cancelado, es_resultado_oficial),
                by = "id_partido"
              )
            n_arb_total <- n_distinct(arb_hist_valid$id_partido)
            n_arb_main <- sum(arb_hist_valid$uloga == "referee_main", na.rm = TRUE)
            n_arb_asst <- sum(arb_hist_valid$uloga %in% c("referee_asst1", "referee_asst2", "referee_asst4"), na.rm = TRUE)
            n_arb_off <- sum(arb_hist_valid$uloga %in% c("match_delegate", "match_kontrolor"), na.rm = TRUE)
            n_arb_var <- sum(arb_hist_valid$uloga %in% c("var_referee", "var_assistant", "var_operator"), na.rm = TRUE)

            arb_cards_kpis <- NULL
            if (n_arb_main > 0L && exists("tarjetas_df_unificado") && nrow(tarjetas_df_unificado) > 0L) {
              main_ids_played <- unique(arb_hist_valid$id_partido[
                arb_hist_valid$uloga == "referee_main" &
                  !(coalesce(arb_hist_valid$es_cancelado, FALSE) & !coalesce(arb_hist_valid$es_resultado_oficial, FALSE))
              ])
              if (length(main_ids_played) > 0L) {
                tj_arb <- tarjetas_df_unificado %>% filter(id_partido %in% main_ids_played, !(es_cancelado %in% TRUE))
                n_y_arb <- sum(tj_arb$tipo == "Amarilla", na.rm = TRUE)
                n_da_arb <- if ("motivo" %in% names(tj_arb)) sum(tj_arb$tipo == "Roja" & coalesce(tj_arb$motivo, "") == "Doble amarilla", na.rm = TRUE) else 0L
                n_dr_arb <- if ("motivo" %in% names(tj_arb)) sum(tj_arb$tipo == "Roja" & coalesce(tj_arb$motivo, "") != "Doble amarilla", na.rm = TRUE) else sum(tj_arb$tipo == "Roja", na.rm = TRUE)
                cards_pm_val <- format(round((n_y_arb + n_dr_arb) / length(main_ids_played), 2), nsmall = 2)
                arb_cards_kpis <- tagList(
                  tags$div(
                    class = "sp-summary-kpi",
                    tags$span(
                      class = "sp-kpi-val sp-kpi-cards",
                      tags$span(class = "sp-card-stat", HTML("<span class='card-icon-table yellow'></span>"), n_y_arb),
                      if (n_da_arb > 0L) tags$span(class = "sp-card-stat", HTML("<span class='card-icon-table yellow-red'></span>"), n_da_arb),
                      tags$span(class = "sp-card-stat", HTML("<span class='card-icon-table red'></span>"), n_dr_arb)
                    ),
                    tags$span(class = "sp-kpi-lbl", t_html("referee_cards_shown"))
                  ),
                  tags$div(
                    class = "sp-summary-kpi",
                    tags$span(class = "sp-kpi-val", cards_pm_val),
                    tags$span(class = "sp-kpi-lbl", t_html("referee_cards_per_match"))
                  )
                )
              }
            }

            arb_summary_strip <- if (n_arb_total > 0L) {
              tags$div(
                class = "sp-summary-strip",
                tags$div(
                  class = "sp-summary-kpis",
                  tags$div(class = "sp-summary-kpi", tags$span(class = "sp-kpi-val", n_arb_total), tags$span(class = "sp-kpi-lbl", t_html("referee_header_matches"))),
                  if (n_arb_main > 0L) tags$div(class = "sp-summary-kpi", tags$span(class = "sp-kpi-val", n_arb_main), tags$span(class = "sp-kpi-lbl", t_html("referee_as_main"))),
                  if (n_arb_asst > 0L) tags$div(class = "sp-summary-kpi", tags$span(class = "sp-kpi-val", n_arb_asst), tags$span(class = "sp-kpi-lbl", t_html("referee_as_assistant"))),
                  if (n_arb_off > 0L) tags$div(class = "sp-summary-kpi", tags$span(class = "sp-kpi-val", n_arb_off), tags$span(class = "sp-kpi-lbl", t_html("referee_as_official"))),
                  if (n_arb_var > 0L) tags$div(class = "sp-summary-kpi", tags$span(class = "sp-kpi-val", n_arb_var), tags$span(class = "sp-kpi-lbl", "VAR")),
                  arb_cards_kpis
                )
              )
            } else {
              NULL
            }

            contenido_arbitro <- tagList(
              crear_migas_pan(list(
                list(label = t_html("referee_type"), href = NULL),
                list(label = arb_name_spans, href = NULL)
              )),
              tags$div(
                class = "sp-container",
                tags$div(class = "sp-header", titulo_perfil_arbitra, render_person_role_links(arb_mk, "referee", path_to_root = "..")),
                arb_summary_strip,
                tags$section(
                  class = "sp-history-section",
                  tags$h3(class = "sp-section-title", t_html("referee_history_by_competition")),
                  tags$div(
                    class = "table-scroll-wrapper",
                    tags$table(
                      class = "sp-table",
                      tags$thead(tags$tr(tags$th(t_html("player_season")), tags$th(t_html("player_competition")), tags$th(t_html("referee_header_matches")))),
                      tags$tbody(tbody_content)
                    )
                  )
                )
              )
            )

            pagina_arbitro_final <- crear_pagina_html(
              contenido_principal = contenido_arbitro,
              titulo_pagina = t("site_title"),
              path_to_assets = "..",
              script_password = script_password_lang,
              title_by_lang = title_map_for_entity(arb_mk)
            )
            save_page_html(pagina_arbitro_final, file = file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$arbitros, paste0(id_a, ".html")))
            p_arbitros()
          }, future.seed = TRUE, future.packages = pkgs_paralelos)
        })
      }
    }

    if (GENERAR_PERFILES_ESTADIO) {
      estadios_jugados_df <- if ("es_programado" %in% names(estadios_df)) {
        estadios_df %>% filter(!(es_programado %in% TRUE))
      } else {
        estadios_df
      }
      todos_estadios <- unique(na.omit(estadios_jugados_df$estadio))
      estadios_a_generar <- todos_estadios[
        !(generar_id_seguro(todos_estadios) %in% stadium_ids_to_skip) &
          (full_rebuild_needed | generar_id_seguro(todos_estadios) %in% affected_stadium_ids)
      ]
      n_estadios <- length(estadios_a_generar)
      message(sprintf("   > Generating %d stadium profiles in parallel...", n_estadios))
      if (n_estadios > 0) {
        with_progress({
          p_estadios <- progressor(steps = n_estadios)
          future_lapply(estadios_a_generar, function(est_mk) {
            id_e <- generar_id_seguro(est_mk)
            est_name_spans <- entity_name_spans(est_mk)
            historial_mk <- estadios_jugados_df %>%
              filter(estadio == est_mk) %>%
              left_join(
                valid_partidos_df %>%
                  filter(!(es_programado %in% TRUE)) %>%
                  select(id_partido, goles_local, goles_visitante, any_of(c("penales_local", "penales_visitante")), jornada, es_cancelado, es_resultado_oficial),
                by = "id_partido"
              ) %>%
              mutate(fecha_date = as.Date(fecha, format = "%d.%m.%Y")) %>%
              arrange(desc(fecha_date))
            historial <- historial_mk %>%
              left_join(entidades_all_lang_df, by = c("local" = "original_name")) %>%
              left_join(entidades_all_lang_df, by = c("visitante" = "original_name")) %>%
              left_join(competiciones_unicas_df %>% select(-any_of("categoria")), by = c("competicion_nombre", "competicion_temporada")) %>%
              filter(!is.na(id_partido)) %>%
              mutate(
                temporada_grupo = coalesce(
                  na_if(trimws(as.character(competicion_temporada)), ""),
                  format(fecha_date, "%Y")
                )
              )
            path_rel_partidos <- file.path("..", nombres_carpetas_relativos$partidos)

            temporadas_estadio <- historial %>%
              group_by(temporada_grupo) %>%
              summarise(
                num_matches = n(),
                max_fecha = suppressWarnings(max(fecha_date, na.rm = TRUE)),
                .groups = "drop"
              ) %>%
              arrange(desc(max_fecha), desc(temporada_grupo))

            tbody_estadio <- if (nrow(temporadas_estadio) > 0) {
              map(seq_len(nrow(temporadas_estadio)), function(j) {
                stage <- temporadas_estadio[j, ]
                details_id <- paste0("details-estadio-", id_e, "-", j)
                historial_stage <- historial %>%
                  filter(temporada_grupo == stage$temporada_grupo) %>%
                  arrange(desc(fecha_date))

                tabla_detalles_estadio <- tags$div(
                  class = "table-scroll-wrapper",
                  tags$table(
                    class = "sp-table",
                    tags$thead(tags$tr(
                      tags$th(t_html("team_header_date")),
                      tags$th(t_html("player_competition")),
                      tags$th(t_html("round_prefix")),
                      tags$th(class = "sp-col-match", t_html("match_header_match"))
                    )),
                    tags$tbody(map(seq_len(nrow(historial_stage)), function(p_idx) {
                      partido <- historial_stage[p_idx, ]
                      nombre_comp_el <- if ("competicion_id" %in% names(partido) && !is.na(partido$competicion_id)) {
                        comp_name_spans(partido)
                      } else {
                        partido$competicion_nombre %||% ""
                      }
                      is_cancelled <- isTRUE(partido$es_cancelado)
                      is_official <- isTRUE(partido$es_resultado_oficial)
                      resultado_txt <- if (is_cancelled && !is_official) {
                        t_html("match_cancelled")
                      } else {
                        res_txt <- paste0(partido$goles_local, "-", partido$goles_visitante)
                        if ("penales_local" %in% names(partido) && "penales_visitante" %in% names(partido) && !is.na(partido$penales_local) && !is.na(partido$penales_visitante)) {
                          res_txt <- sprintf("%s (%s-%s)", res_txt, partido$penales_local, partido$penales_visitante)
                        }
                        if (is_official) res_txt <- paste0(res_txt, "*")
                        tags$span(res_txt)
                      }
                      has_link <- !is_cancelled || is_official
                      match_href <- if (has_link) file.path(path_rel_partidos, paste0(partido$id_partido, ".html")) else NULL
                      match_inner <- tagList(
                        tags$span(class = "sp-team-side sp-team-home", tags$span(class = "sp-team-name", entity_name_spans(partido$local)), get_logo_tag(partido$local, css_class = "sp-table-logo")),
                        tags$span(class = "sp-result", resultado_txt),
                        tags$span(class = "sp-team-side sp-team-away", get_logo_tag(partido$visitante, css_class = "sp-table-logo"), tags$span(class = "sp-team-name", entity_name_spans(partido$visitante)))
                      )
                      match_cell <- if (has_link) {
                        tags$a(href = match_href, class = "sp-match-cell sp-match-link", match_inner)
                      } else {
                        tags$span(class = "sp-match-cell", match_inner)
                      }
                      tags$tr(
                        class = if (is_cancelled && !is_official) "sp-match-row-cancelled" else "sp-clickable-row",
                        `data-href` = match_href,
                        tags$td(partido$fecha),
                        tags$td(nombre_comp_el),
                        tags$td(partido$jornada),
                        tags$td(match_cell)
                      )
                    }))
                  )
                )

                summary_row <- tags$tr(
                  class = "summary-row", onclick = sprintf("toggleDetails('%s')", details_id),
                  tags$td(stage$temporada_grupo),
                  tags$td(stage$num_matches)
                )

                details_row <- tags$tr(
                  id = details_id, class = "details-row",
                  tags$td(colspan = "2", tags$div(class = "details-content", tabla_detalles_estadio))
                )

                tagList(summary_row, details_row)
              })
            } else {
              tags$tr(tags$td(colspan = "2", t_html("player_no_matches")))
            }

            # --- Resumen del estadio (partidos, temporadas, equipos habituales) ---
            est_total_matches <- nrow(historial)
            est_total_seasons <- nrow(temporadas_estadio)
            est_home_teams <- historial %>%
              filter(!is.na(local), nzchar(trimws(local))) %>%
              mutate(local_raw = local, local_canon = resolver_club_canonico(local)) %>%
              group_by(local = local_canon) %>%
              summarise(
                n = n_distinct(id_partido),
                names_used = list(unique(local_raw)),
                .groups = "drop"
              ) %>%
              arrange(desc(n), local) %>%
              filter(vapply(local, function(x) is.na(get_national_team_iso(x)) && !(x %in% team_names_to_skip_mk), logical(1))) %>%
              head(6L)

            est_summary_strip <- if (est_total_matches > 0L) {
              tags$div(
                class = "sp-summary-strip",
                tags$div(
                  class = "sp-summary-kpis",
                  tags$div(class = "sp-summary-kpi", tags$span(class = "sp-kpi-val", est_total_matches), tags$span(class = "sp-kpi-lbl", t_html("stadium_total_matches"))),
                  tags$div(class = "sp-summary-kpi", tags$span(class = "sp-kpi-val", est_total_seasons), tags$span(class = "sp-kpi-lbl", t_html("stadium_seasons")))
                ),
                if (nrow(est_home_teams) > 0L) {
                  tags$div(
                    class = "sp-summary-meta",
                    tags$span(class = "sp-summary-meta-lbl", t_html("stadium_teams")),
                    tags$div(
                      class = "sp-summary-chips",
                      map(seq_len(nrow(est_home_teams)), function(ti) {
                        trow <- est_home_teams[ti, ]
                        t_names_ord <- ordenar_nombres_club_cronologico(trow$names_used[[1]], trow$local)
                        t_logo_mk <- tail(t_names_ord, 1L)
                        tags$a(
                          href = file.path("..", nombres_carpetas_relativos$timovi, paste0(generar_slug_club(trow$local), ".html")),
                          class = "sp-entity-chip",
                          get_logo_tag(t_logo_mk, css_class = "mini-logo", size = "sm", width = 16L, height = 16L),
                          render_club_spans_unificados(t_names_ord),
                          tags$span(class = "sp-chip-count", paste0("(", trow$n, ")"))
                        )
                      })
                    )
                  )
                }
              )
            } else {
              NULL
            }

            contenido_estadio <- tagList(
              crear_migas_pan(list(
                list(label = t_html("stadium_type"), href = NULL),
                list(label = est_name_spans, href = NULL)
              )),
              tags$div(
                class = "sp-container",

                # Header
                tags$div(
                  class = "sp-header",
                  tags$h2(est_name_spans)
                ),
                est_summary_strip,

                # Match history grouped by season
                tags$section(
                  class = "sp-history-section",
                  tags$h3(class = "sp-section-title", t_html("stadium_match_history")),
                  tags$div(
                    class = "table-scroll-wrapper",
                    tags$table(
                      class = "sp-table",
                      tags$thead(tags$tr(
                        tags$th(t_html("player_season")),
                        tags$th(t_html("referee_header_matches"))
                      )),
                      tags$tbody(tbody_estadio)
                    )
                  )
                )
              )
            )
            pagina_estadio_final <- crear_pagina_html(contenido_estadio, t("site_title"), path_to_assets = "..", script_password_lang, title_by_lang = title_map_for_entity(est_mk))
            save_page_html(pagina_estadio_final, file = file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$estadios, paste0(id_e, ".html")))
            p_estadios()
          }, future.seed = TRUE, future.packages = pkgs_paralelos)
        })
      }
    }

    # ================== STAFF PROFILES ==================
    if (GENERAR_PERFILES_STAFF && exists("staff_df") && nrow(staff_df) > 0) {
      staff_con_perfil <- staff_df
      todos_staff <- unique(staff_con_perfil$nombre)

      # Determine which staff to (re)generate
      staff_ids_to_skip <- if (exists("staff_names_to_skip") && length(staff_names_to_skip) > 0) generar_id_seguro(staff_names_to_skip) else character(0)
      if (!exists("affected_staff_ids")) affected_staff_ids <- character(0)
      staff_a_generar <- todos_staff[
        !(generar_id_seguro(todos_staff) %in% staff_ids_to_skip) &
          (full_rebuild_needed | generar_id_seguro(todos_staff) %in% affected_staff_ids)
      ]
      n_staff <- length(staff_a_generar)
      message(sprintf("   > Generating %d staff profiles in parallel...", n_staff))

      if (n_staff > 0) {
        temporada_actual_staff <- obtener_temporada_actual()
        with_progress({
          p_staff <- progressor(steps = n_staff)
          future_lapply(staff_a_generar, function(staff_mk) {
            id_s <- generar_id_seguro(staff_mk)

            staff_name_spans <- entity_name_spans(staff_mk)

            temporadas_summary <- stats_staff_por_temporada_df %>%
              filter(nombre == staff_mk) %>%
              left_join(competiciones_unicas_df %>% select(-any_of("categoria")), by = c("competicion_nombre", "competicion_temporada")) %>%
              select(competicion_temporada, competicion_nombre, !!sym(comp_name_col), num_matches)

            path_rel_partidos <- file.path("..", nombres_carpetas_relativos$partidos)

            tbody_content <- if (nrow(temporadas_summary) > 0) {
              map(1:nrow(temporadas_summary), function(j) {
                stage <- temporadas_summary[j, ]
                details_id <- paste0("details-staff-", id_s, "-", j)
                comp_row_ref <- competiciones_unicas_df %>% filter(competicion_nombre == stage$competicion_nombre, competicion_temporada == stage$competicion_temporada) %>% slice(1)
                nombre_competicion_mostrado <- comp_name_spans(comp_row_ref)

                historial_stage_mk <- staff_con_perfil %>%
                  filter(nombre == staff_mk) %>%
                  left_join(valid_partidos_df, by = "id_partido") %>%
                  filter(
                    competicion_temporada == stage$competicion_temporada,
                    competicion_nombre == stage$competicion_nombre
                  ) %>%
                  mutate(fecha_date = as.Date(fecha, format = "%d.%m.%Y")) %>%
                  arrange(desc(fecha_date))

                historial_stage <- historial_stage_mk %>%
                  left_join(entidades_all_lang_df, by = c("local" = "original_name")) %>%
                  left_join(entidades_all_lang_df, by = c("visitante" = "original_name"))

                if ("equipo" %in% names(historial_stage)) {
                  historial_stage <- historial_stage %>%
                    left_join(entidades_df_lang %>% select(original_name, team_name = current_lang_name),
                      by = c("equipo" = "original_name")
                    )
                } else {
                  historial_stage <- historial_stage %>% mutate(team_name = NA_character_)
                }

                tabla_detalles <- tags$div(
                  class = "table-scroll-wrapper",
                  tags$table(
                    class = "sp-table",
                    tags$thead(tags$tr(
                      tags$th(t_html("team_header_date")),
                      tags$th(t_html("staff_header_team")),
                      tags$th(class = "sp-col-match", t_html("match_header_match")),
                      tags$th(t_html("staff_header_role"))
                    )),
                    tags$tbody(map(1:nrow(historial_stage), function(p_idx) {
                      partido <- historial_stage[p_idx, ]
                      is_cancelled <- isTRUE(partido$es_cancelado)
                      is_official <- isTRUE(partido$es_resultado_oficial)
                      resultado_txt <- if (is_cancelled && !is_official) {
                        t_html("match_cancelled")
                      } else {
                        res <- paste0(partido$goles_local, "-", partido$goles_visitante)
                        if ("penales_local" %in% names(partido) && "penales_visitante" %in% names(partido) && !is.na(partido$penales_local) && !is.na(partido$penales_visitante)) {
                          res <- sprintf("%s (%s-%s)", res, partido$penales_local, partido$penales_visitante)
                        }
                        if (is_official) res <- paste0(res, "*")
                        res
                      }
                      has_link <- !is_cancelled || is_official
                      match_href <- if (has_link) file.path(path_rel_partidos, paste0(partido$id_partido, ".html")) else NULL
                      match_inner <- tagList(
                        tags$span(class = "sp-team-side sp-team-home", tags$span(class = "sp-team-name", entity_name_spans(partido$local)), get_logo_tag(partido$local, css_class = "sp-table-logo")),
                        tags$span(class = "sp-result", resultado_txt),
                        tags$span(class = "sp-team-side sp-team-away", get_logo_tag(partido$visitante, css_class = "sp-table-logo"), tags$span(class = "sp-team-name", entity_name_spans(partido$visitante)))
                      )
                      match_cell <- if (has_link) {
                        tags$a(href = match_href, class = "sp-match-cell sp-match-link", match_inner)
                      } else {
                        tags$span(class = "sp-match-cell", match_inner)
                      }
                      tags$tr(
                        class = if (is_cancelled && !is_official) "sp-match-row-cancelled" else "sp-clickable-row",
                        `data-href` = match_href,
                        tags$td(partido$fecha),
                        tags$td(if (length(partido$equipo) > 0 && !is.na(partido$equipo)) entity_name_spans(partido$equipo) else ""),
                        tags$td(match_cell),
                        tags$td(t_html(partido$rol))
                      )
                    }))
                  )
                )

                summary_row <- tags$tr(
                  class = "summary-row", onclick = sprintf("toggleDetails('%s')", details_id),
                  tags$td(stage$competicion_temporada),
                  tags$td(nombre_competicion_mostrado),
                  tags$td(stage$num_matches)
                )

                details_row <- tags$tr(
                  id = details_id, class = "details-row",
                  tags$td(colspan = "3", tags$div(class = "details-content", tabla_detalles))
                )

                tagList(summary_row, details_row)
              })
            } else {
              tags$tr(tags$td(colspan = "3", t_html("player_no_matches")))
            }

            # --- Resumen del cuerpo técnico (roles, clubes y balance como entrenador principal) ---
            staff_hist_valid <- staff_con_perfil %>%
              filter(nombre == staff_mk) %>%
              inner_join(
                valid_partidos_df %>%
                  filter(!(es_programado %in% TRUE)) %>%
                  select(id_partido, local, visitante, goles_local, goles_visitante, es_canc_m = es_cancelado, es_resultado_oficial),
                by = "id_partido"
              )
            n_staff_total <- n_distinct(staff_hist_valid$id_partido)
            staff_roles_df <- staff_hist_valid %>%
              filter(!is.na(rol), nzchar(trimws(rol))) %>%
              count(rol, sort = TRUE)
            staff_clubs_df <- staff_hist_valid %>%
              filter(!is.na(equipo), nzchar(trimws(equipo))) %>%
              mutate(equipo_raw = equipo, equipo_canon = resolver_club_canonico(equipo)) %>%
              group_by(equipo = equipo_canon) %>%
              summarise(
                n = n_distinct(id_partido),
                names_used = list(unique(equipo_raw)),
                .groups = "drop"
              ) %>%
              arrange(desc(n), equipo) %>%
              head(8L)
            staff_hc_df <- staff_hist_valid %>%
              filter(
                rol == "head_coach",
                !is.na(equipo),
                !(coalesce(es_canc_m, FALSE) & !coalesce(es_resultado_oficial, FALSE)),
                !is.na(goles_local), !is.na(goles_visitante),
                equipo == local | equipo == visitante
              ) %>%
              distinct(id_partido, equipo, .keep_all = TRUE) %>%
              mutate(
                gf = if_else(equipo == local, goles_local, goles_visitante),
                ga = if_else(equipo == local, goles_visitante, goles_local)
              )
            hc_p <- nrow(staff_hc_df)
            hc_kpi <- if (hc_p > 0L) {
              hc_w <- sum(staff_hc_df$gf > staff_hc_df$ga, na.rm = TRUE)
              hc_d <- sum(staff_hc_df$gf == staff_hc_df$ga, na.rm = TRUE)
              hc_l <- sum(staff_hc_df$gf < staff_hc_df$ga, na.rm = TRUE)
              hc_pct <- format(round(100 * hc_w / hc_p, 1), nsmall = 1)
              tags$div(
                class = "sp-summary-kpi",
                tags$span(
                  class = "sp-kpi-val",
                  paste0(hc_w, "-", hc_d, "-", hc_l),
                  tags$span(class = "sp-kpi-sub", paste0(" (", hc_pct, "%)"))
                ),
                tags$span(class = "sp-kpi-lbl", tagList(t_html("staff_hc_record"), " \u00b7 ", hc_p, " ", t_html("player_apps_short")))
              )
            } else {
              NULL
            }

            staff_summary_strip <- if (n_staff_total > 0L) {
              tags$div(
                class = "sp-summary-strip",
                tags$div(
                  class = "sp-summary-kpis",
                  tags$div(class = "sp-summary-kpi", tags$span(class = "sp-kpi-val", n_staff_total), tags$span(class = "sp-kpi-lbl", t_html("staff_header_matches"))),
                  hc_kpi
                ),
                if (nrow(staff_roles_df) > 0L) {
                  tags$div(
                    class = "sp-summary-meta",
                    tags$span(class = "sp-summary-meta-lbl", t_html("staff_roles_label")),
                    tags$div(
                      class = "sp-summary-chips",
                      map(seq_len(nrow(staff_roles_df)), function(ri) {
                        rrow <- staff_roles_df[ri, ]
                        tags$span(class = "sp-role-tag", t_html(rrow$rol), tags$span(class = "sp-chip-count", paste0("(", rrow$n, ")")))
                      })
                    )
                  )
                },
                if (nrow(staff_clubs_df) > 0L) {
                  tags$div(
                    class = "sp-summary-meta",
                    tags$span(class = "sp-summary-meta-lbl", t_html("staff_clubs_label")),
                    tags$div(
                      class = "sp-summary-chips",
                      map(seq_len(nrow(staff_clubs_df)), function(ci) {
                        crow <- staff_clubs_df[ci, ]
                        c_names_ord <- ordenar_nombres_club_cronologico(crow$names_used[[1]], crow$equipo)
                        c_logo_mk <- tail(c_names_ord, 1L)
                        is_club_link <- is.na(get_national_team_iso(crow$equipo)) && !(crow$equipo %in% team_names_to_skip_mk)
                        chip_inner <- tagList(
                          get_logo_tag(c_logo_mk, css_class = "mini-logo", size = "sm", width = 16L, height = 16L),
                          render_club_spans_unificados(c_names_ord),
                          tags$span(class = "sp-chip-count", paste0("(", crow$n, ")"))
                        )
                        if (is_club_link) {
                          tags$a(href = file.path("..", nombres_carpetas_relativos$timovi, paste0(generar_slug_club(crow$equipo), ".html")), class = "sp-entity-chip", chip_inner)
                        } else {
                          tags$span(class = "sp-entity-chip", chip_inner)
                        }
                      })
                    )
                  )
                }
              )
            } else {
              NULL
            }

            # --- Club actual SOLO si participó en partidos de club en la temporada en vigor ---
            staff_current_club_el <- NULL
            st_temp_actual <- staff_con_perfil %>%
              filter(nombre == staff_mk, !is.na(equipo), nzchar(trimws(equipo)), equipo != "\u041c\u0430\u043a\u0435\u0434\u043e\u043d\u0438\u0458\u0430") %>%
              left_join(
                partidos_df %>% select(id_partido, competicion_temporada, fecha, es_partido_seleccion),
                by = "id_partido"
              ) %>%
              filter(
                competicion_temporada == temporada_actual_staff,
                !(es_partido_seleccion %in% TRUE),
                !(equipo %in% if (exists("team_names_to_skip_mk")) team_names_to_skip_mk else character(0))
              ) %>%
              filter(vapply(equipo, function(x) is.na(get_national_team_iso(x)), logical(1)))
            if (nrow(st_temp_actual) > 0L) {
              st_temp_actual <- st_temp_actual %>%
                mutate(
                  .f_dt = suppressWarnings(as.Date(trimws(as.character(fecha)), format = "%d.%m.%Y")),
                  .id_n = suppressWarnings(as.numeric(id_partido))
                ) %>%
                arrange(desc(.f_dt), desc(.id_n))
              st_club_mk <- as.character(st_temp_actual$equipo[1])
              if (!is.na(st_club_mk) && nzchar(st_club_mk)) {
                staff_current_club_el <- tags$div(
                  class = "sp-current-club",
                  tags$span(class = "sp-current-club-lbl", tagList(t_html("team_type"), paste0(" (", temporada_actual_staff, ")"))),
                  tags$a(
                    href = file.path("..", nombres_carpetas_relativos$timovi, paste0(generar_slug_club(st_club_mk), ".html")),
                    class = "sp-current-club-link",
                    get_logo_tag(st_club_mk, css_class = "mini-logo", size = "sm", width = 20L, height = 20L),
                    entity_name_spans(st_club_mk)
                  )
                )
              }
            }

            contenido_staff <- tagList(
              crear_migas_pan(list(
                list(label = t_html("staff_type"), href = NULL),
                list(label = staff_name_spans, href = NULL)
              )),
              tags$div(
                class = "sp-container",
                tags$div(class = "sp-header", tags$h2(staff_name_spans), staff_current_club_el, render_person_role_links(staff_mk, "staff", path_to_root = "..")),
                staff_summary_strip,
                tags$section(
                  class = "sp-history-section",
                  tags$h3(class = "sp-section-title", t_html("staff_history_by_competition")),
                  tags$div(
                    class = "table-scroll-wrapper",
                    tags$table(
                      class = "sp-table",
                      tags$thead(tags$tr(
                        tags$th(t_html("player_season")),
                        tags$th(t_html("player_competition")),
                        tags$th(t_html("staff_header_matches"))
                      )),
                      tags$tbody(tbody_content)
                    )
                  )
                )
              )
            )

            pagina_staff_final <- crear_pagina_html(
              contenido_principal = contenido_staff,
              titulo_pagina = t("site_title"),
              path_to_assets = "..",
              script_password = script_password_lang,
              title_by_lang = title_map_for_entity(staff_mk)
            )
            save_page_html(pagina_staff_final, file = file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$staff, paste0(id_s, ".html")))
            p_staff()
          }, future.seed = TRUE, future.packages = pkgs_paralelos)
        })
      }

      # Limpiar páginas obsoletas de staff cuyo nombre invertido fue unificado
      if (exists("staff_reversed_stale_slugs") && length(staff_reversed_stale_slugs) > 0L) {
        n_removed_staff <- 0L
        for (stale_st_slug in staff_reversed_stale_slugs) {
          stale_st_path <- file.path(RUTA_SALIDA_RAIZ, nombres_carpetas_relativos$staff, paste0(stale_st_slug, ".html"))
          if (file.exists(stale_st_path)) {
            unlink(stale_st_path)
            n_removed_staff <- n_removed_staff + 1L
          }
        }
        if (n_removed_staff > 0L) {
          message(paste("   > Removed", n_removed_staff, "stale reversed-name staff profile(s)."))
        }
      }
    }
  # --- (Redirect page no longer needed in flat architecture) ---

  # --- Restore sequential execution ---
  plan(sequential)
}
