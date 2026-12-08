# Herbarium Parser Module
#
# Module for parsing herbarium_nbe_char and herbarium_nbe_type columns
# to extract collector names and specimen numbers

#' Herbarium Parser Module - UI
#'
#' @param id Module namespace ID
#' @param i18n Translator object from shiny.i18n
#' @keywords internal
#' @export
mod_herbarium_parser_ui <- function(id, i18n) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::div(
      class = "section-card",
      shiny::h3(
        shiny::icon("search"),
        " ",
        i18n$t("Step 2: Parse Herbarium Information"),
        style = "color: #495057; margin-bottom: 20px;"
      ),

      shiny::p(
        i18n$t("Extract collector names and specimen numbers from herbarium columns."),
        style = "color: #6c757d; font-size: 16px; margin-bottom: 30px;"
      ),

      # Parse button
      shiny::actionButton(
        ns("parse_herbarium"),
        shiny::tagList(shiny::icon("cogs"), paste0(" ", i18n$t("Parse Herbarium Data"))),
        class = "btn-primary btn-lg",
        style = "margin-bottom: 30px;"
      ),

      # Parsing results
      shiny::uiOutput(ns("parsing_summary")),

      # Preview parsed data
      shiny::uiOutput(ns("parsed_data_preview"))
    )
  )
}


#' Herbarium Parser Module - Server
#'
#' @param id Module namespace ID
#' @param individuals_data Reactive containing individuals data from Step 1
#' @param i18n Reactive returning translator object
#' @return Reactive list containing parsed data
#' @keywords internal
#' @export
mod_herbarium_parser_server <- function(id, individuals_data, i18n) {
  shiny::moduleServer(id, function(input, output, session) {

    # Storage for parsed data
    parsed_data <- shiny::reactiveVal(NULL)
    parsing_complete <- shiny::reactiveVal(FALSE)

    # A new selection of individuals (or none) makes the parse stale
    shiny::observeEvent(individuals_data(), {
      parsed_data(NULL)
      parsing_complete(FALSE)
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    # Parse herbarium info when button clicked
    shiny::observeEvent(input$parse_herbarium, {
      shiny::req(individuals_data())

      individuals <- individuals_data()

      shiny::withProgress(message = i18n()$t("Parsing herbarium information..."), value = 0, {

        shiny::incProgress(0.3, detail = i18n()$t("Extracting collector names and numbers..."))

        tryCatch({
          # Parse herbarium columns
          parsed <- .parse_herbarium_columns(individuals)

          shiny::incProgress(0.8, detail = i18n()$t("Finalizing..."))

          if (nrow(parsed) == 0) {
            shiny::showNotification(
              i18n()$t("No valid herbarium information could be parsed."),
              type = "warning",
              duration = 5
            )
            parsing_complete(FALSE)
          } else {
            parsed_data(parsed)
            parsing_complete(TRUE)

            shiny::incProgress(1, detail = i18n()$t("Complete!"))

            shiny::showNotification(
              sprintf(
                i18n()$t("Successfully parsed %d potential links from %d individuals."),
                nrow(parsed),
                length(unique(parsed$id_n))
              ),
              type = "message",
              duration = 5
            )
          }
        }, error = function(e) {
          shiny::showNotification(
            paste(i18n()$t("Error parsing herbarium data:"), e$message),
            type = "error",
            duration = NULL
          )
          parsing_complete(FALSE)
        })
      })
    })

    # Render parsing summary
    output$parsing_summary <- shiny::renderUI({
      shiny::req(parsed_data())

      parsed <- parsed_data()
      n_individuals <- length(unique(parsed$id_n))
      n_type <- sum(parsed$link_type == "type_individual", na.rm = TRUE)
      n_ref <- sum(parsed$link_type == "referenced_individual", na.rm = TRUE)
      n_collectors <- length(unique(parsed$extracted_collector))

      shiny::tagList(
        shiny::h4(i18n()$t("Parsing Results"), style = "margin-top: 30px; margin-bottom: 15px;"),

        shiny::fluidRow(
          shiny::column(
            3,
            shiny::div(
              class = "card",
              style = "padding: 20px; background-color: #f8f9fa; border-left: 4px solid #007bff; text-align: center;",
              shiny::h3(n_individuals, style = "margin: 0; color: #007bff;"),
              shiny::p(i18n()$t("Individuals"), style = "margin: 5px 0 0 0; color: #6c757d;")
            )
          ),
          shiny::column(
            3,
            shiny::div(
              class = "card",
              style = "padding: 20px; background-color: #f8f9fa; border-left: 4px solid #28a745; text-align: center;",
              shiny::h3(n_type, style = "margin: 0; color: #28a745;"),
              shiny::p(i18n()$t("Type Specimens"), style = "margin: 5px 0 0 0; color: #6c757d;")
            )
          ),
          shiny::column(
            3,
            shiny::div(
              class = "card",
              style = "padding: 20px; background-color: #f8f9fa; border-left: 4px solid #ffc107; text-align: center;",
              shiny::h3(n_ref, style = "margin: 0; color: #ffc107;"),
              shiny::p(i18n()$t("Reference Specimens"), style = "margin: 5px 0 0 0; color: #6c757d;")
            )
          ),
          shiny::column(
            3,
            shiny::div(
              class = "card",
              style = "padding: 20px; background-color: #f8f9fa; border-left: 4px solid #6c757d; text-align: center;",
              shiny::h3(n_collectors, style = "margin: 0; color: #6c757d;"),
              shiny::p(i18n()$t("Unique Collectors"), style = "margin: 5px 0 0 0; color: #6c757d;")
            )
          )
        ),

        shiny::hr(),

        shiny::div(
          class = "alert alert-success",
          shiny::icon("check-circle"),
          " ",
          i18n()$t("Parsing complete! You can proceed to match collectors.")
        )
      )
    })

    # Preview parsed data
    output$parsed_data_preview <- shiny::renderUI({
      shiny::req(parsed_data())

      parsed <- parsed_data()

      shiny::tagList(
        shiny::h4(i18n()$t("Parsed Data Preview"), style = "margin-top: 30px; margin-bottom: 15px;"),
        DT::dataTableOutput(session$ns("parsed_table"))
      )
    })

    output$parsed_table <- DT::renderDataTable({
      shiny::req(parsed_data())

      parsed <- parsed_data()

      # Select columns to display
      display_data <- parsed %>%
        dplyr::select(
          id_n, tag, plot_name,
          extracted_collector, extracted_number,
          link_type, source_column
        )

      DT::datatable(
        display_data,
        options = list(
          pageLength = 20,
          scrollX = TRUE,
          dom = 'frtip'
        ),
        rownames = FALSE,
        class = 'cell-border stripe'
      ) %>%
        DT::formatStyle(
          "link_type",
          backgroundColor = DT::styleEqual(
            c("type_individual", "referenced_individual"),
            c("#d4edda", "#fff3cd")
          )
        )
    })

    # Return parsed data and status
    return(list(
      parsed_data = parsed_data,
      is_complete = parsing_complete
    ))
  })
}


#' Parse Herbarium Columns (Internal Helper)
#'
#' Extracts every collector and specimen number from the herbarium_nbe_char
#' and herbarium_nbe_type columns, one row per reference. A tree can carry
#' several references: several numbers in one cell, and both columns filled.
#'
#' - herbarium_nbe_type gives `type_individual` links: the specimen was
#'   collected from this tree.
#' - herbarium_nbe_char gives `referenced_individual` links: the tree was
#'   identified as the same species as the specimen.
#'
#' The same reference written in both columns of one tree is kept once, as
#' `type_individual`.
#'
#' @param individuals Data frame with columns: id_n, herbarium_nbe_char,
#'   herbarium_nbe_type, and optionally tag, code_individu, plot_name, idtax_n
#'
#' @return Data frame with one row per reference: id_n, tag, code_individu,
#'   plot_name, idtax_n, extracted_collector, extracted_number,
#'   extracted_suffix, link_type, source_column, original_value
#' @keywords internal
.parse_herbarium_columns <- function(individuals) {

  columns <- c(herbarium_nbe_type = "type_individual",
               herbarium_nbe_char = "referenced_individual")

  get_col <- function(name, i) {
    if (name %in% names(individuals)) individuals[[name]][i] else NA
  }

  parsed_list <- list()

  for (i in seq_len(nrow(individuals))) {
    for (column in names(columns)) {
      value <- get_col(column, i)
      refs <- .extract_herbarium_refs(value)
      if (nrow(refs) == 0) next

      parsed_list[[length(parsed_list) + 1]] <- data.frame(
        id_n = get_col("id_n", i),
        tag = get_col("tag", i),
        code_individu = get_col("code_individu", i),
        plot_name = get_col("plot_name", i),
        idtax_n = get_col("idtax_n", i),
        extracted_collector = refs$collector,
        extracted_number = refs$number,
        extracted_suffix = refs$suffix,
        link_type = columns[[column]],
        source_column = column,
        original_value = as.character(value),
        stringsAsFactors = FALSE
      )
    }
  }

  if (length(parsed_list) == 0) {
    return(data.frame())
  }

  parsed_df <- dplyr::bind_rows(parsed_list)

  # One row per reference and link type; a reference written in both columns
  # of a tree is the tree's type specimen
  parsed_df %>%
    dplyr::distinct(.data$id_n, .data$extracted_collector, .data$extracted_number,
                    .data$extracted_suffix, .data$link_type, .keep_all = TRUE) %>%
    dplyr::group_by(.data$id_n, .data$extracted_collector, .data$extracted_number,
                    .data$extracted_suffix) %>%
    dplyr::filter(dplyr::n() == 1 | .data$link_type == "type_individual") %>%
    dplyr::ungroup() %>%
    as.data.frame(stringsAsFactors = FALSE)
}


#' Extract Specimen References from a Herbarium String (Internal Helper)
#'
#' Reads every collector and number written in one herbarium cell. A number
#' takes the collector written before it, or the previous number's collector
#' when only separators come in between:
#'
#' - `"Dauby 1234"` gives Dauby 1234
#' - `"Dauby 1234; 1240"` and `"Dauby 1234 et 1240"` give Dauby 1234 and
#'   Dauby 1240
#' - `"Dauby 1234 / Senterre 55"` gives Dauby 1234 and Senterre 55
#' - `"Dauby 1234a"` gives Dauby 1234 with suffix `"a"`
#' - `"Dauby & Senterre 1234"` gives `"Dauby & Senterre"` 1234: the collector
#'   string is matched to a collector in the next step
#'
#' Text in parentheses is ignored (herbarium codes, years).
#'
#' @param herbarium_string Character string
#'
#' @return Data frame with collector, number (integer) and suffix (lower case,
#'   `NA` when none); zero rows when nothing could be read
#' @keywords internal
.extract_herbarium_refs <- function(herbarium_string) {
  empty <- data.frame(collector = character(), number = integer(),
                      suffix = character(), stringsAsFactors = FALSE)

  if (length(herbarium_string) != 1 || is.na(herbarium_string)) return(empty)
  s <- enc2utf8(as.character(herbarium_string))

  s <- gsub("\\([^)]*\\)", " ", s)                       # (BRLU), (2015)
  s <- gsub("(?i)\\bn(?:o|\u00b0|\u00ba)\\.?\\s*(?=\\d)", " ", s, perl = TRUE)  # no 1234
  s <- gsub("[.#_\u00b0\u00ba]", " ", s, perl = TRUE)
  s <- gsub("\\s+", " ", trimws(s))
  if (s == "") return(empty)

  # A number, with up to three letters stuck to it as suffix (1234a, 1234bis)
  pattern <- "(?<![[:alnum:]])(\\d+)([[:alpha:]]{0,3})(?![[:alnum:]])"
  hits <- gregexpr(pattern, s, perl = TRUE)[[1]]
  if (hits[1] == -1) return(empty)

  starts <- as.integer(hits)
  ends <- starts + attr(hits, "match.length") - 1L
  cap_start <- attr(hits, "capture.start")
  cap_len <- attr(hits, "capture.length")

  connector <- "(?i)^(?:[\\s;,/&+:-]|\\bet\\b|\\band\\b)+|(?:[\\s;,/&+:-]|\\bet\\b|\\band\\b)+$"
  clean <- function(x) trimws(gsub(connector, "", x, perl = TRUE))

  collectors <- character(length(starts))
  previous <- NA_character_
  for (k in seq_along(starts)) {
    from <- if (k == 1) 1L else ends[k - 1] + 1L
    before <- clean(substr(s, from, starts[k] - 1L))
    collectors[k] <- if (nzchar(before)) before else previous
    previous <- collectors[k]
  }

  # "1234 Dauby": the collector written after a lone number
  if (length(starts) == 1 && is.na(collectors[1])) {
    after <- clean(substr(s, ends[1] + 1L, nchar(s)))
    if (nzchar(after)) collectors[1] <- after
  }

  numbers <- suppressWarnings(as.integer(
    substring(s, cap_start[, 1], cap_start[, 1] + cap_len[, 1] - 1L)
  ))
  suffixes <- tolower(substring(s, cap_start[, 2], cap_start[, 2] + cap_len[, 2] - 1L))
  suffixes[suffixes == ""] <- NA_character_

  out <- data.frame(collector = collectors, number = numbers, suffix = suffixes,
                    stringsAsFactors = FALSE)
  out <- out[!is.na(out$collector) & nzchar(out$collector) & !is.na(out$number), ,
             drop = FALSE]
  out <- unique(out)
  rownames(out) <- NULL
  out
}
