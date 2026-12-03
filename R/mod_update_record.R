# Data Update App - record editing module
#
# One module serves both sections of launch_data_update_app(): plot metadata
# (`entity = "plot"`) and individual data (`entity = "individual"`). The two
# differ only in how a record is found and in the taxonomic picker, so the
# editing, aggregation-resolution and apply logic is written once.
#
# Workflow:
#   1. Find and load one record.
#   2. Review its current stored values.
#   3. Edit the flat columns of data_liste_plots / data_individuals.
#   4. Edit features. Features live in data_liste_sub_plots /
#      data_traits_measures, and a column of an extracted table may be the
#      aggregate of several such records - so the app never edits the
#      aggregate. It shows it read-only, with a badge saying how many records
#      it came from, and edits those records individually.
#   4b. Plots: stage additions and removals of the observation features
#      (data_subplot_feat) of a feature record, such as the people of a census.
#      Individuals: stage new measurements (data_traits_measures), such as a
#      diameter missed at one census.
#   5. Preview a diff and apply.

#' Record update module - UI
#'
#' @param id Character, module namespace id.
#' @param entity Either `"plot"` or `"individual"`.
#' @param i18n A `shiny.i18n` translator object.
#'
#' @return A Shiny UI element.
#' @export
mod_update_record_ui <- function(id, entity = c("plot", "individual"), i18n) {
  entity <- match.arg(entity)
  ns <- shiny::NS(id)

  search_panel <- if (entity == "plot") {
    shiny::wellPanel(
      shiny::h4(shiny::icon("search"), " ", i18n$t("1. Select the plot")),
      shiny::fluidRow(
        shiny::column(
          6,
          shiny::selectizeInput(
            ns("plot"), i18n$t("Plot"), choices = NULL,
            options = list(placeholder = i18n$t("Select a plot..."), maxOptions = 100)
          )
        ),
        shiny::column(
          3,
          shiny::numericInput(ns("record_id"), i18n$t("or id_liste_plots"),
                              value = NA, min = 1)
        ),
        shiny::column(
          3, style = "padding-top: 25px;",
          shiny::actionButton(
            ns("load"),
            shiny::tagList(shiny::icon("download"), " ", i18n$t("Load record")),
            class = "btn-primary"
          )
        )
      )
    )
  } else {
    shiny::wellPanel(
      shiny::h4(shiny::icon("search"), " ", i18n$t("1. Find the individual")),
      shiny::fluidRow(
        shiny::column(
          4,
          shiny::selectizeInput(
            ns("plot"), i18n$t("Plot"), choices = NULL,
            options = list(placeholder = i18n$t("Select a plot..."), maxOptions = 100)
          )
        ),
        shiny::column(3, shiny::textInput(ns("tag"), i18n$t("Tag"), placeholder = "e.g. 123")),
        shiny::column(3, shiny::numericInput(ns("record_id"), i18n$t("or id_n"),
                                             value = NA, min = 1)),
        shiny::column(
          2, style = "padding-top: 25px;",
          shiny::actionButton(
            ns("search"),
            shiny::tagList(shiny::icon("search"), " ", i18n$t("Search")),
            class = "btn-primary"
          )
        )
      ),
      shiny::uiOutput(ns("search_info")),
      DT::DTOutput(ns("search_tbl"))
    )
  }

  taxon_panel <- if (entity == "individual") {
    shiny::wellPanel(
      shiny::h4(shiny::icon("seedling"), " ",
                i18n$t("3b. Change the identification (optional)")),
      shiny::uiOutput(ns("taxon_current")),
      shiny::uiOutput(ns("taxon_cascade")),
      mod_taxa_search_ui(ns("taxa_pick"))
    )
  } else {
    NULL
  }

  # The parent link of a plot: two columns of data_liste_plots that the form in
  # section 3 deliberately does not carry, because they can only be written
  # together. Hidden entirely on a database where the hierarchy migration has
  # not run.
  link_panel <- if (entity == "plot") {
    shiny::conditionalPanel(
      condition = sprintf("output['%s']", ns("has_hierarchy")),
      shiny::wellPanel(
        shiny::h4(shiny::icon("sitemap"), " ",
                  i18n$t("3b. Parent plot (optional)")),
        shiny::tags$p(
          class = "text-muted",
          shiny::tags$small(
            i18n$t("Link this plot to another plot in the database when the two describe the same ground - a regeneration inventory inside its 1 ha plot, or a plot that tiles part of a larger block. The relation is not a label: it says whether measurements of the two may be added together, so it is required whenever a parent is set.")
          )
        ),
        shiny::uiOutput(ns("plot_link_current")),
        shiny::fluidRow(
          shiny::column(
            6,
            shiny::selectizeInput(
              ns("parent_plot"), i18n$t("Parent plot"), choices = NULL,
              options = list(placeholder = i18n$t("No parent"), maxOptions = 100)
            )
          ),
          shiny::column(
            6,
            shiny::selectInput(ns("parent_relation"),
                               i18n$t("Relation to the parent"), choices = NULL)
          )
        ),
        shiny::actionLink(
          ns("detach_parent"),
          label = shiny::tagList(shiny::icon("link-slash"), " ",
                                 i18n$t("Detach from the parent"))
        ),
        shiny::uiOutput(ns("plot_link_note")),
        shiny::uiOutput(ns("plot_children"))
      )
    )
  } else {
    NULL
  }

  # Features of a feature: rows of data_subplot_feat describing one subplot
  # record, such as the people of a census. A record here is never edited in
  # place, only added or removed; both are staged and written by section 5.
  obs_panel <- if (entity == "plot") {
    shiny::wellPanel(
      shiny::h4(shiny::icon("users"), " ",
                i18n$t("4b. Census team and other observations of a feature")),
      shiny::tags$p(
        class = "text-muted",
        shiny::tags$small(
          i18n$t("Some feature records are themselves described by features - most often the people of a census (team_leader, additional_people...). Add and remove them here: they are marked 'to add' or 'to remove' and, like every other change, written only when you apply them in section 5. To replace a person, remove them and add the other one.")
        )
      ),
      shiny::selectInput(ns("obs_subplot"), i18n$t("Feature record described"),
                         choices = NULL, width = "100%"),
      shiny::uiOutput(ns("obs_info")),
      DT::DTOutput(ns("obs_tbl")),
      shiny::actionButton(
        ns("obs_delete"),
        shiny::tagList(shiny::icon("trash"), " ",
                       i18n$t("Remove, or undo, the selected rows")),
        class = "btn-danger btn-sm", style = "margin-top: 8px;"
      ),
      shiny::hr(),
      shiny::h5(i18n$t("Add to this record")),
      shiny::fluidRow(
        shiny::column(4, shiny::selectInput(ns("obs_type"), i18n$t("Feature type"),
                                            choices = NULL)),
        shiny::column(5, shiny::uiOutput(ns("obs_value_ui"))),
        shiny::column(
          3, style = "padding-top: 25px;",
          shiny::actionButton(
            ns("obs_add"),
            shiny::tagList(shiny::icon("plus"), " ", i18n$t("Add")),
            class = "btn-success btn-sm"
          )
        )
      ),
      shiny::checkboxInput(ns("obs_all_types"), i18n$t("Show every feature type"),
                           value = FALSE)
    )
  } else {
    NULL
  }

  # A measurement the individual does not have yet - a diameter missed at one
  # census, say. Section 4 can only edit what is stored, so a missing value is
  # added here, one at a time, staged and written by section 5.
  measure_panel <- if (entity == "individual") {
    shiny::wellPanel(
      shiny::h4(shiny::icon("plus-circle"), " ",
                i18n$t("4b. Add a missing measurement")),
      shiny::tags$p(
        class = "text-muted",
        shiny::tags$small(
          i18n$t("For a value this individual does not have yet, such as a diameter missed at one census. Values are marked 'to add' and, like every other change, written only when you apply them in section 5. To correct a value that is already stored, edit it in section 4. To add values for many individuals, use the feature wizard (launch_feature_wizard()).")
        )
      ),
      shiny::fluidRow(
        shiny::column(4, shiny::selectInput(ns("msr_trait"), i18n$t("Feature"),
                                            choices = NULL)),
        shiny::column(4, shiny::selectInput(ns("msr_census"), i18n$t("Census"),
                                            choices = NULL)),
        shiny::column(4, shiny::uiOutput(ns("msr_value_ui")))
      ),
      shiny::fluidRow(
        shiny::column(2, shiny::numericInput(ns("msr_year"), i18n$t("Year"),
                                             value = NA)),
        shiny::column(2, shiny::numericInput(ns("msr_month"), i18n$t("Month"),
                                             value = NA, min = 1, max = 12)),
        shiny::column(2, shiny::numericInput(ns("msr_day"), i18n$t("Day"),
                                             value = NA, min = 1, max = 31)),
        shiny::column(3, shiny::textInput(ns("msr_issue"), i18n$t("Issue"))),
        shiny::column(
          3, style = "padding-top: 25px;",
          shiny::actionButton(
            ns("msr_add"),
            shiny::tagList(shiny::icon("plus"), " ", i18n$t("Add")),
            class = "btn-success btn-sm"
          )
        )
      ),
      shiny::tags$p(
        class = "text-muted",
        shiny::tags$small(
          i18n$t("Leave the date blank when the value was measured during the census: the census carries the date.")
        )
      ),
      shiny::uiOutput(ns("msr_info")),
      DT::DTOutput(ns("msr_tbl")),
      shiny::actionButton(
        ns("msr_undo"),
        shiny::tagList(shiny::icon("undo"), " ",
                       i18n$t("Take back the selected rows")),
        class = "btn-default btn-sm", style = "margin-top: 8px;"
      )
    )
  } else {
    NULL
  }

  shiny::tagList(
    search_panel,

    shiny::conditionalPanel(
      condition = sprintf("output['%s']", ns("loaded")),

      # --- 2. Current values ---
      shiny::wellPanel(
        shiny::h4(shiny::icon("info-circle"), " ", i18n$t("2. Current stored values")),
        shiny::tags$p(
          class = "text-muted",
          shiny::tags$small(
            i18n$t("The whole record as an extraction returns it (output_style = \"full\"), features included and columns that cannot be edited here as well. It runs a full extraction, so it is fetched only when you ask for it.")
          )
        ),
        shiny::fluidRow(
          shiny::column(
            5,
            shiny::actionButton(
              ns("load_full"),
              shiny::tagList(shiny::icon("list"), " ", i18n$t("Show the full record"))
            )
          ),
          shiny::column(
            7,
            shiny::checkboxInput(ns("current_hide_empty"),
                                 i18n$t("Hide fields with no value"), value = TRUE)
          )
        ),
        shiny::uiOutput(ns("current_note")),
        DT::DTOutput(ns("current_tbl"))
      ),

      # --- 3. Flat columns ---
      shiny::wellPanel(
        shiny::h4(shiny::icon("table"), " ", i18n$t("3. Columns stored directly on the record")),
        shiny::tags$p(
          class = "text-muted",
          shiny::tags$small(
            i18n$t("These inputs are pre-filled with the stored values and are absolute: clearing one will erase that value in the database.")
          )
        ),
        shiny::uiOutput(ns("direct_form")),
        shiny::actionLink(
          ns("reset_direct"),
          label = shiny::tagList(shiny::icon("undo"), " ", i18n$t("Reset to stored values"))
        )
      ),

      taxon_panel,
      link_panel,

      # --- 4. Features ---
      shiny::wellPanel(
        shiny::h4(shiny::icon("layer-group"), " ", i18n$t("4. Features")),
        shiny::div(
          class = "alert alert-info",
          shiny::icon("info-circle"), " ",
          i18n$t("Features are not columns of this record: each one is a separate row in another table. When several rows feed the same column, the value you see in an extracted table is an aggregate and cannot be edited as one value - edit the underlying records below.")
        ),
        shiny::uiOutput(ns("feature_overview_info")),
        DT::DTOutput(ns("feature_overview_tbl")),
        shiny::hr(),
        shiny::fluidRow(
          shiny::column(
            6,
            shiny::selectInput(ns("feature_pick"), i18n$t("Feature to edit"),
                               choices = NULL)
          ),
          shiny::column(
            6, style = "padding-top: 25px;",
            shiny::uiOutput(ns("feature_badge"))
          )
        ),
        shiny::uiOutput(ns("feature_form"))
      ),

      obs_panel,
      measure_panel,

      # --- 5. Preview & apply ---
      shiny::wellPanel(
        shiny::h4(shiny::icon("eye"), " ", i18n$t("5. Preview & apply")),
        shiny::actionButton(
          ns("preview"),
          shiny::tagList(shiny::icon("eye"), " ", i18n$t("Preview changes")),
          class = "btn-secondary"
        ),
        shiny::actionButton(
          ns("apply"),
          shiny::tagList(shiny::icon("save"), " ", i18n$t("Apply update")),
          class = "btn-success", style = "margin-left: 10px;"
        ),
        shiny::br(), shiny::br(),
        shiny::uiOutput(ns("diff_ui")),
        shiny::uiOutput(ns("apply_result"))
      )
    )
  )
}


#' Record update module - server
#'
#' @param id Character, module namespace id.
#' @param entity Either `"plot"` or `"individual"`.
#' @param pool_main Reactive returning the main database pool.
#' @param pool_taxa Reactive returning the taxa database pool.
#' @param i18n Reactive returning a `shiny.i18n` translator.
#'
#' @return Invisibly `NULL`.
#' @export
mod_update_record_server <- function(id, entity = c("plot", "individual"),
                                     pool_main, pool_taxa, i18n) {
  entity <- match.arg(entity)

  shiny::moduleServer(id, function(input, output, session) {
    ns <- session$ns
    spec <- .upd_entity_spec(entity)

    record        <- shiny::reactiveVal(NULL)   # 1-row tibble, current DB state
    fields        <- shiny::reactiveVal(NULL)   # editable flat column descriptors
    lookup_cache  <- shiny::reactiveVal(list()) # lookup table -> named choices
    feat_records  <- shiny::reactiveVal(NULL)   # one row per feature record
    pending_feat  <- shiny::reactiveVal(list()) # record_id -> list(column = value)
    rendered_feat <- shiny::reactiveVal(NULL)   # feature currently shown in the form
    search_hits   <- shiny::reactiveVal(NULL)
    diff_tbl      <- shiny::reactiveVal(NULL)
    apply_status  <- shiny::reactiveVal(NULL)
    taxa_reset    <- shiny::reactiveVal(0)
    identification <- shiny::reactiveVal(NULL)  # individuals only: idtax cascade
    plot_link     <- shiny::reactiveVal(NULL)   # plots only: parent, chain, children
    link_ready    <- shiny::reactiveVal(FALSE)  # plots only: see link_values()
    # Bumped by every load. A reload after apply usually sets feat_records() to
    # an identical value, which does not invalidate it.
    load_count    <- shiny::reactiveVal(0)

    with_main <- function(fun) {
      shiny::req(pool_main())
      .upd_with_con(pool_main(), fun)
    }

    # =========================================================================
    # 1. FIND THE RECORD
    # =========================================================================

    shiny::observe({
      shiny::req(pool_main())
      plots <- tryCatch(
        with_main(function(con) {
          DBI::dbGetQuery(
            con, "SELECT id_liste_plots, plot_name FROM data_liste_plots ORDER BY plot_name"
          )
        }),
        error = function(e) {
          cli::cli_alert_warning("Could not load plots: {e$message}")
          NULL
        }
      )
      shiny::req(plots)
      shiny::updateSelectizeInput(
        session, "plot",
        choices = c(stats::setNames("", ""),
                    stats::setNames(plots$id_liste_plots, plots$plot_name)),
        server = TRUE
      )
    })

    # Load one record by id and rebuild every derived piece of state.
    load_record <- function(id_value) {
      id_value <- suppressWarnings(as.integer(id_value))
      if (is.na(id_value)) {
        shiny::showNotification(i18n()$t("No record selected."), type = "warning")
        return(invisible(NULL))
      }

      res <- tryCatch(
        with_main(function(con) {
          list(
            row      = .upd_fetch_record(entity, id_value, con),
            fields   = .upd_direct_fields(entity, con),
            features = if (entity == "plot") {
              .upd_plot_feature_records(id_value, con)
            } else {
              .upd_individual_feature_records(id_value, con)
            }
          )
        }),
        error = function(e) {
          shiny::showNotification(paste(i18n()$t("Could not load record:"), e$message),
                                  type = "error", duration = NULL)
          NULL
        }
      )
      if (is.null(res)) return(invisible(NULL))

      if (is.null(res$row)) {
        shiny::showNotification(i18n()$t("No record with that id."), type = "warning")
        return(invisible(NULL))
      }

      record(res$row)
      fields(res$fields)
      feat_records(res$features)
      pending_feat(list())
      # `rendered_feat` is deliberately left alone. If the new record's first
      # feature has the same name as the one already selected, the select input
      # does not change and its observer never fires - clearing it here would
      # leave nothing tracking the form that is on screen, and the next harvest
      # would silently drop the user's edits. Records of the new feature have
      # different ids, so a stale name cannot harvest the wrong values.
      diff_tbl(NULL)
      apply_status(NULL)
      taxa_reset(taxa_reset() + 1)
      load_count(load_count() + 1)
      invisible(NULL)
    }

    if (entity == "plot") {
      shiny::observeEvent(input$load, {
        id_value <- if (!is.null(input$record_id) && !is.na(input$record_id)) {
          input$record_id
        } else if (!is.null(input$plot) && nzchar(input$plot)) {
          input$plot
        } else {
          NA
        }
        load_record(id_value)
      })
    } else {
      shiny::observeEvent(input$search, {
        if (!is.null(input$record_id) && !is.na(input$record_id)) {
          search_hits(NULL)
          load_record(input$record_id)
          return()
        }

        hits <- tryCatch(
          with_main(function(con) {
            conditions <- character()
            if (!is.null(input$plot) && nzchar(input$plot)) {
              conditions <- c(conditions, glue::glue_sql(
                "i.id_table_liste_plots_n = {as.integer(input$plot)}", .con = con))
            }
            if (!is.null(input$tag) && nzchar(trimws(input$tag))) {
              conditions <- c(conditions, glue::glue_sql(
                "i.tag::text = {trimws(input$tag)}", .con = con))
            }
            if (length(conditions) == 0) return(NULL)

            sql <- paste(
              "SELECT i.id_n, i.tag, i.idtax_n, i.original_tax_name,
                      i.herbarium_nbe_char, p.plot_name
                 FROM data_individuals i
                 LEFT JOIN data_liste_plots p ON i.id_table_liste_plots_n = p.id_liste_plots
                WHERE", paste(conditions, collapse = " AND "),
              "ORDER BY i.tag LIMIT 500"
            )
            dplyr::as_tibble(DBI::dbGetQuery(con, sql))
          }),
          error = function(e) {
            shiny::showNotification(paste(i18n()$t("Search failed:"), e$message),
                                    type = "error", duration = NULL)
            NULL
          }
        )

        if (is.null(hits)) {
          shiny::showNotification(
            i18n()$t("Give a plot, a tag, or an id to search on."), type = "warning")
          return()
        }
        search_hits(hits)
        if (nrow(hits) == 0) {
          shiny::showNotification(i18n()$t("No individual matches."), type = "warning")
        } else if (nrow(hits) == 1) {
          load_record(hits$id_n[1])
        }
      })

      output$search_info <- shiny::renderUI({
        h <- search_hits()
        if (is.null(h)) return(NULL)
        if (nrow(h) == 0) {
          return(shiny::div(class = "alert alert-warning", i18n()$t("No individual matches.")))
        }
        shiny::div(class = "alert alert-info",
                   sprintf(i18n()$t("Found %d individual(s). Click a row to load it."), nrow(h)))
      })

      output$search_tbl <- DT::renderDT({
        h <- search_hits()
        shiny::req(h, nrow(h) > 0)
        DT::datatable(h, selection = "single", rownames = FALSE,
                      options = list(pageLength = 5, scrollX = TRUE, dom = "tip"))
      })

      shiny::observeEvent(input$search_tbl_rows_selected, {
        i <- input$search_tbl_rows_selected
        h <- search_hits()
        if (length(i) == 1 && !is.null(h)) load_record(h$id_n[i])
      })
    }

    output$loaded <- shiny::reactive({ !is.null(record()) })
    shiny::outputOptions(output, "loaded", suspendWhenHidden = FALSE)

    # =========================================================================
    # 2. CURRENT VALUES
    # =========================================================================

    # The whole record, as query_plots(output_style = "full") returns it: the
    # form below shows only what it can write, which is not what the user needs
    # to review. Fetched apart from the record itself - it is a heavier query,
    # and a failure here must not stop the record from being edited.
    current_full <- shiny::reactiveVal(NULL)
    current_err  <- shiny::reactiveVal(NULL)

    # A new record clears the view; the extraction is only run on demand.
    shiny::observeEvent(record(), {
      current_full(NULL)
      current_err(NULL)
    }, ignoreNULL = FALSE)

    shiny::observeEvent(input$load_full, {
      r <- record()
      shiny::req(r, pool_main())
      current_err(NULL)

      taxa_con <- tryCatch(pool_taxa(), error = function(e) NULL)
      res <- tryCatch(
        shiny::withProgress(
          message = i18n()$t("Loading the full record..."), value = 0.4,
          .upd_full_record_view(entity, r[[spec$id_column]][1],
                                pool_main(), taxa_con)
        ),
        error = function(e) {
          current_err(e$message)
          NULL
        }
      )
      current_full(res)
    })

    # Most columns of a full extraction are empty for any one record, so they
    # are hidden by default rather than paged through.
    current_view <- shiny::reactive({
      tb <- current_full()
      if (is.null(tb)) return(NULL)
      if (isTRUE(input$current_hide_empty)) {
        value_cols <- setdiff(names(tb), "field")
        if (length(value_cols) == 0) return(tb)
        filled <- Reduce(`|`, lapply(value_cols, function(cl) nzchar(tb[[cl]])))
        tb <- tb[filled, , drop = FALSE]
      }
      tb
    })

    output$current_note <- shiny::renderUI({
      shiny::req(record())
      if (!is.null(current_err())) {
        return(shiny::div(
          class = "alert alert-warning",
          shiny::icon("exclamation-triangle"), " ",
          paste(i18n()$t("Could not load the full record:"), current_err())
        ))
      }
      tb <- current_full()
      if (is.null(tb)) {
        return(shiny::div(
          class = "text-muted",
          i18n()$t("Not loaded. Use the button above to see the whole record.")
        ))
      }
      shiny::tags$p(
        class = "text-muted",
        shiny::tags$small(sprintf(i18n()$t("%d of %d fields shown."),
                                  nrow(current_view()), nrow(tb)))
      )
    })

    output$current_tbl <- DT::renderDT({
      tb <- current_view()
      shiny::req(tb, nrow(tb) > 0)
      names(tb)[names(tb) == "field"] <- i18n()$t("Field")
      if (ncol(tb) == 2) names(tb)[2] <- i18n()$t("Value")
      DT::datatable(
        tb, rownames = FALSE, selection = "none",
        options = list(pageLength = 15, scrollX = TRUE, dom = "ftip",
                       columnDefs = list(list(width = "240px", targets = 0)))
      )
    })

    # =========================================================================
    # 3. FLAT COLUMNS
    # =========================================================================

    # Lookup choices, fetched once per lookup table per session.
    lookup_for <- function(f) {
      cache <- lookup_cache()
      key <- f$lookup_table
      if (!is.null(cache[[key]])) return(cache[[key]])
      choices <- with_main(function(con) {
        .upd_lookup_choices(f$lookup_table, f$lookup_key, f$lookup_value, con)
      })
      cache[[key]] <- choices
      lookup_cache(cache)
      choices
    }

    output$direct_form <- shiny::renderUI({
      fl <- fields()
      r  <- record()
      shiny::req(fl, r, nrow(fl) > 0)

      inputs <- lapply(seq_len(nrow(fl)), function(i) {
        f <- fl[i, ]
        current <- r[[f$field]]
        has <- !is.null(current) && length(current) == 1 && !is.na(current)

        if (f$kind == "taxon") {
          return(shiny::column(
            4,
            shiny::div(
              class = "form-group",
              shiny::tags$label(f$field),
              shiny::div(class = "form-control", style = "background:#eee;",
                         if (has) as.character(current) else "-"),
              shiny::tags$small(class = "text-muted",
                                i18n()$t("Edit in the identification section below."))
            )
          ))
        }

        ctl <- switch(
          f$kind,
          lookup = {
            choices <- lookup_for(f)
            shiny::selectizeInput(
              ns(paste0("dir_", f$field)), f$field,
              choices  = c(stats::setNames("", ""), choices),
              selected = if (has) as.character(current) else ""
            )
          },
          boolean = shiny::selectInput(
            ns(paste0("dir_", f$field)), f$field,
            choices  = c("", "TRUE", "FALSE"),
            selected = if (has) as.character(current) else ""
          ),
          numeric = ,
          integer = shiny::numericInput(
            ns(paste0("dir_", f$field)), f$field,
            value = if (has) as.numeric(current) else NA
          ),
          shiny::textInput(
            ns(paste0("dir_", f$field)), f$field,
            value = if (has) as.character(current) else ""
          )
        )
        shiny::column(4, ctl)
      })

      # Three inputs per row.
      rows <- split(inputs, ceiling(seq_along(inputs) / 3))
      shiny::tagList(lapply(rows, function(r) do.call(shiny::fluidRow, r)))
    })

    shiny::observeEvent(input$reset_direct, {
      fl <- fields(); r <- record()
      shiny::req(fl, r)
      for (i in seq_len(nrow(fl))) {
        f <- fl[i, ]
        if (f$kind == "taxon") next
        current <- r[[f$field]]
        has <- !is.null(current) && length(current) == 1 && !is.na(current)
        input_id <- paste0("dir_", f$field)
        if (f$kind %in% c("numeric", "integer")) {
          shiny::updateNumericInput(session, input_id,
                                    value = if (has) as.numeric(current) else NA)
        } else if (f$kind == "lookup") {
          shiny::updateSelectizeInput(session, input_id,
                                      selected = if (has) as.character(current) else "")
        } else if (f$kind == "boolean") {
          shiny::updateSelectInput(session, input_id,
                                   selected = if (has) as.character(current) else "")
        } else {
          shiny::updateTextInput(session, input_id,
                                 value = if (has) as.character(current) else "")
        }
      }
    })

    # Flat-column values as currently typed, coerced to the column's type.
    #
    # Returns an empty list while the form has not rendered yet: every input
    # would read as NULL, which would otherwise be indistinguishable from the
    # user clearing every field.
    direct_inputs <- function() {
      fl <- fields(); r <- record()
      if (is.null(fl) || is.null(r) || nrow(fl) == 0) return(list())

      editable <- fl[fl$kind != "taxon", , drop = FALSE]
      rendered <- nrow(editable) == 0 || any(vapply(
        editable$field,
        function(f) !is.null(input[[paste0("dir_", f)]]),
        logical(1)
      ))

      out <- list()
      for (i in seq_len(nrow(fl))) {
        f <- fl[i, ]
        if (f$kind == "taxon") {
          sel <- selected_taxon()
          if (!is.null(sel)) out[[f$field]] <- as.integer(sel$idtax_n[1])
          next
        }
        if (!rendered) next
        out[[f$field]] <- .upd_coerce(input[[paste0("dir_", f$field)]], f$pg_type)
      }
      out
    }

    # ----- Taxon picker (individuals only) -----
    selected_taxon <- if (entity == "individual") {
      picked <- mod_taxa_search_server("taxa_pick", pool = pool_taxa,
                                       i18n = i18n, reset = taxa_reset)
      shiny::reactive({
        sel <- picked()
        if (is.null(sel) || !is.data.frame(sel) || nrow(sel) == 0) return(NULL)
        sel[1, , drop = FALSE]
      })
    } else {
      shiny::reactive(NULL)
    }

    if (entity == "individual") {

      # The identification an extraction will use is not `idtax_n`: synonymy
      # and, above all, a linked specimen have the last word. Resolved on load -
      # three small queries, no extraction.
      shiny::observeEvent(record(), {
        identification(NULL)
        r <- record()
        shiny::req(r, pool_main())
        taxa_con <- tryCatch(pool_taxa(), error = function(e) NULL)
        res <- tryCatch(
          with_main(function(con) {
            .upd_identification(r[[spec$id_column]][1], con, taxa_con)
          }),
          error = function(e) {
            cli::cli_alert_warning("Could not resolve the identification: {e$message}")
            NULL
          }
        )
        identification(res)
      }, ignoreNULL = FALSE)

      # One taxon of the cascade, as "13127 (Afrostyrax kamerunensis)".
      taxon_text <- function(ident, id) {
        if (is.null(id) || length(id) == 0 || is.na(id)) return("-")
        nm <- ident$names[[as.character(id)]]
        if (is.null(nm) || is.na(nm)) as.character(id)
        else sprintf("%s (%s)", id, nm)
      }

      output$taxon_current <- shiny::renderUI({
        r <- record()
        shiny::req(r)
        shiny::div(
          class = "alert alert-secondary",
          sprintf(i18n()$t("Current idtax_n: %s (original name: %s)"),
                  .upd_fmt(r$idtax_n), .upd_fmt(r$original_tax_name)),
          shiny::br(),
          shiny::tags$small(
            i18n()$t("Leave the search below untouched to keep the current identification.")
          )
        )
      })

      output$taxon_cascade <- shiny::renderUI({
        ident <- identification()
        if (is.null(ident)) return(NULL)

        rows <- list(
          list(i18n()$t("Stored on the individual (idtax_n)"),
               taxon_text(ident, ident$idtax_n))
        )
        # Same tree recorded in other inventories (id_n_reference)
        others <- setdiff(ident$group_members, ident$id_n)
        if (length(others) > 0) {
          rows <- c(rows, list(
            list(i18n()$t("Same tree, other rows (id_n_reference)"),
                 paste(others, collapse = ", ")),
            list(i18n()$t("Row that stands for the tree"),
                 if (identical(ident$id_n_group, ident$id_n)) {
                   i18n()$t("this individual")
                 } else {
                   as.character(ident$id_n_group)
                 })
          ))
          if (!identical(ident$idtax_group_from, as.integer(ident$id_n))) {
            rows <- c(rows, list(
              list(sprintf(i18n()$t("Most precise identification of the tree, on individual %s (idtax_n)"),
                           ident$idtax_group_from),
                   taxon_text(ident, ident$idtax_group_n))
            ))
          }
        }
        rows <- c(rows, list(
          list(i18n()$t("After synonymy (idtax_f)"),
               taxon_text(ident, ident$idtax_f))
        ))
        if (!is.null(ident$specimen)) {
          spec_label <- .upd_fmt(.upd_specimen_label(ident$specimen))
          spec_on <- suppressWarnings(as.integer(ident$specimen$id_n[1]))
          if (!is.na(spec_on) && !identical(spec_on, as.integer(ident$id_n))) {
            spec_label <- sprintf(i18n()$t("%s (linked to individual %s)"),
                                  spec_label, spec_on)
          }
          rows <- c(rows, list(
            list(i18n()$t("Linked specimen"), spec_label),
            list(i18n()$t("Specimen identification, after synonymy (idtax_specimen_f)"),
                 taxon_text(ident, ident$idtax_specimen_f))
          ))
        }
        rows <- c(rows, list(
          list(shiny::tags$b(i18n()$t("Used by extractions (idtax_individual_f)")),
               shiny::tags$b(taxon_text(ident, ident$idtax_individual_f)))
        ))

        table <- shiny::tags$table(
          class = "table table-sm", style = "margin-bottom: 8px;",
          shiny::tags$tbody(lapply(rows, function(rw) {
            shiny::tags$tr(shiny::tags$th(rw[[1]], style = "width: 45%;"),
                           shiny::tags$td(rw[[2]]))
          }))
        )

        note <- if (identical(ident$governed_by, "specimen")) {
          shiny::div(
            class = "alert alert-warning", style = "margin-bottom: 0;",
            shiny::icon("exclamation-triangle"), " ",
            shiny::tags$b(i18n()$t("This individual is linked to a specimen, so the specimen's identification is the one extractions use.")),
            " ",
            i18n()$t("Changing idtax_n below will be stored, but it will not change the name in an extracted table while the link stands. To correct what extractions show, re-identify the specimen with launch_specimen_identification_app()."),
            shiny::br(),
            shiny::tags$small(
              i18n()$t("The link is chosen by link type priority first, then by the most recent determination date.")
            )
          )
        } else if (identical(ident$governed_by, "group")) {
          shiny::div(
            class = "alert alert-warning", style = "margin-bottom: 0;",
            shiny::icon("exclamation-triangle"), " ",
            shiny::tags$b(sprintf(
              i18n()$t("This individual records the same tree as other rows (id_n_reference): extractions use the most precise identification of the tree, stored on individual %s."),
              ident$idtax_group_from)),
            " ",
            i18n()$t("Changing idtax_n below will be stored, but it will change what extractions show only if it becomes the most precise identification of the tree.")
          )
        } else if (isTRUE(ident$is_synonym)) {
          shiny::div(
            class = "alert alert-info", style = "margin-bottom: 0;",
            shiny::icon("info-circle"), " ",
            i18n()$t("The stored idtax_n is a synonym: extractions show the accepted taxon it resolves to.")
          )
        } else {
          NULL
        }

        shiny::div(table, note)
      })
    }

    # ----- Parent plot (plots only) -----

    if (entity == "plot") {

      shiny::observeEvent(record(), {
        plot_link(NULL)
        link_ready(FALSE)
        r <- record()
        shiny::req(r, pool_main())
        res <- tryCatch(
          with_main(function(con) .upd_plot_link(r[[spec$id_column]][1], con)),
          error = function(e) {
            cli::cli_alert_warning("Could not read the plot hierarchy: {e$message}")
            NULL
          }
        )
        plot_link(res)

        if (!is.null(res) && isTRUE(res$available)) {
          shiny::updateSelectizeInput(
            session, "parent_plot",
            choices  = c(stats::setNames("", ""), res$candidates),
            selected = if (is.na(res$id_parent_plot)) "" else as.character(res$id_parent_plot),
            server   = TRUE
          )
        }
      }, ignoreNULL = FALSE)

      # A new record resets the relation to what that record stores.
      shiny::observeEvent(plot_link(), {
        pl <- plot_link()
        shiny::req(pl, isTRUE(pl$available))
        shiny::updateSelectInput(
          session, "parent_relation",
          choices  = .upd_relation_choices(i18n()),
          selected = if (is.na(pl$parent_relation)) "" else pl$parent_relation
        )
      })

      # The labels carry the whole meaning of the choice, so a language change
      # rebuilds them - keeping whatever is selected, which is an edit in
      # progress and not something a language change may discard.
      shiny::observeEvent(i18n(), {
        pl <- shiny::isolate(plot_link())
        shiny::req(pl, isTRUE(pl$available))
        shiny::updateSelectInput(
          session, "parent_relation",
          choices  = .upd_relation_choices(i18n()),
          selected = shiny::isolate(input$parent_relation)
        )
      }, ignoreInit = TRUE)

      # The section is only trusted once the client has echoed a value back for
      # the record on screen. Until then `input$parent_plot` may still hold the
      # previous plot's parent, and reading it would show - and offer to write -
      # a change nobody asked for.
      shiny::observeEvent(input$parent_plot, {
        link_ready(TRUE)
      }, ignoreInit = TRUE, ignoreNULL = FALSE)

      shiny::observeEvent(input$detach_parent, {
        shiny::updateSelectizeInput(session, "parent_plot", selected = "")
        shiny::updateSelectInput(session, "parent_relation", selected = "")
        link_ready(TRUE)
      })

      output$plot_link_current <- shiny::renderUI({
        pl <- plot_link()
        shiny::req(pl, isTRUE(pl$available))

        if (is.na(pl$id_parent_plot)) {
          return(shiny::div(class = "alert alert-secondary",
                            i18n()$t("This plot has no parent.")))
        }

        chain <- pl$chain
        path <- if (nrow(chain) > 1) {
          # Row n's relation is how row n sits inside row n + 1, so the arrows
          # read from this plot upwards.
          steps <- vapply(seq_len(nrow(chain) - 1), function(i) {
            sprintf("%s --%s--> ", chain$plot_name[i], chain$parent_relation[i])
          }, character(1))
          paste0(paste(steps, collapse = ""), chain$plot_name[nrow(chain)])
        } else {
          NA_character_
        }

        shiny::div(
          class = "alert alert-info",
          shiny::icon("sitemap"), " ",
          sprintf(i18n()$t("Currently a %s of %s."),
                  pl$parent_relation, .upd_fmt(pl$parent_name)),
          if (!is.na(path)) shiny::tagList(shiny::br(), shiny::tags$code(path)),
          if (nrow(chain) > 3) {
            shiny::tagList(
              shiny::br(),
              shiny::tags$small(i18n()$t("That is a deep chain. Plot hierarchies are normally one or two levels; run check_plot_hierarchy_consistency() if this looks wrong."))
            )
          }
        )
      })

      output$plot_children <- shiny::renderUI({
        pl <- plot_link()
        shiny::req(pl, isTRUE(pl$available))
        ch <- pl$children
        if (nrow(ch) == 0) return(NULL)

        shiny::div(
          style = "margin-top: 14px;",
          shiny::tags$b(sprintf(i18n()$t("%d plot(s) sit inside this one:"), nrow(ch))),
          shiny::tags$ul(lapply(seq_len(nrow(ch)), function(i) {
            shiny::tags$li(sprintf("%s (%s)", ch$plot_name[i], ch$parent_relation[i]))
          })),
          shiny::tags$small(
            class = "text-muted",
            i18n()$t("A link is stored on the child, so it is changed by loading that plot here. Deleting a parent while children point at it is handled by safe_delete_plot().")
          )
        )
      })

      output$plot_link_note <- shiny::renderUI({
        problems <- link_problems()
        if (length(problems) == 0) return(NULL)
        shiny::div(
          class = "alert alert-danger", style = "margin-top: 12px;",
          shiny::icon("exclamation-triangle"), " ",
          shiny::tags$ul(lapply(problems, function(p) {
            shiny::tags$li(.upd_link_problem_text(p, i18n()))
          }))
        )
      })
    }

    output$has_hierarchy <- shiny::reactive({
      pl <- plot_link()
      !is.null(pl) && isTRUE(pl$available)
    })
    shiny::outputOptions(output, "has_hierarchy", suspendWhenHidden = FALSE)

    # The parent link as the form currently holds it, or NULL when there is
    # nothing to write: no hierarchy in the database, or the section not yet
    # showing this record's own values.
    link_values <- function() {
      if (entity != "plot") return(NULL)
      pl <- plot_link()
      if (is.null(pl) || !isTRUE(pl$available) || !link_ready()) return(NULL)
      list(
        id_parent_plot  = .upd_na_int(input$parent_plot),
        parent_relation = .upd_na_chr(input$parent_relation)
      )
    }

    # Live feedback while the form is being filled: the pairing rule and the
    # vocabulary, both of which the database enforces. The candidate list
    # already makes a cycle unpickable, and the write re-checks against the
    # stored hierarchy anyway.
    link_problems <- shiny::reactive({
      r <- record()
      v <- link_values()
      if (is.null(r) || is.null(v)) return(character(0))
      .upd_validate_plot_link(r[[spec$id_column]][1],
                              v$id_parent_plot, v$parent_relation)
    })

    # =========================================================================
    # 4. FEATURES
    # =========================================================================

    feature_summary <- shiny::reactive({
      fr <- feat_records()
      shiny::req(fr)
      .upd_feature_summary(fr)
    })

    # How the extraction treats a feature, in words. Shared with the feature
    # wizard, which shows the same overview for the plots it is about to write
    # to; the translator has to be resolved here.
    rule_label <- function(rule, n) .feature_rule_label(rule, n, i18n())

    rule_labels <- function(rules, ns_records) {
      .feature_rule_labels(rules, ns_records, i18n())
    }

    output$feature_overview_info <- shiny::renderUI({
      fr <- feat_records()
      shiny::req(fr)
      if (nrow(fr) == 0) {
        return(shiny::div(class = "alert alert-secondary",
                          i18n()$t("This record has no features recorded.")))
      }
      s <- feature_summary()
      n_agg <- sum(s$is_aggregated)
      if (n_agg == 0) {
        shiny::div(class = "alert alert-success", shiny::icon("check"), " ",
                   sprintf(i18n()$t("%d feature(s), each backed by a single record."),
                           nrow(s)))
      } else {
        shiny::div(class = "alert alert-warning", shiny::icon("exclamation-triangle"), " ",
                   sprintf(i18n()$t("%d of %d feature(s) are backed by several records. An extracted table summarises them - how depends on the feature, and the summary is not editable as one value."),
                           n_agg, nrow(s)))
      }
    })

    output$feature_overview_tbl <- DT::renderDT({
      s <- feature_summary()
      shiny::req(nrow(s) > 0)
      .feature_overview_dt(s, i18n())
    })

    shiny::observeEvent(feature_summary(), {
      s <- feature_summary()
      choices <- if (nrow(s) == 0) character(0) else {
        stats::setNames(
          s$feature,
          sprintf("%s - %s", s$feature, rule_labels(s$agg_rule, s$n_records))
        )
      }
      shiny::updateSelectInput(session, "feature_pick", choices = choices)
    })

    # Harvest whatever is typed in the form before it is replaced, otherwise
    # switching feature would silently discard the edits.
    shiny::observeEvent(input$feature_pick, {
      harvest_feature(rendered_feat())
      rendered_feat(input$feature_pick)
    }, ignoreInit = FALSE, ignoreNULL = FALSE)

    output$feature_badge <- shiny::renderUI({
      s <- feature_summary()
      pick <- input$feature_pick
      shiny::req(pick, nrow(s) > 0)
      row <- s[s$feature == pick, ]
      shiny::req(nrow(row) == 1)
      shown <- if (is.na(row$aggregate_display)) "-" else row$aggregate_display

      if (identical(row$agg_rule, "census")) {
        shiny::div(
          class = "alert alert-info", style = "margin-bottom:0;",
          shiny::icon("info-circle"), " ",
          sprintf(i18n()$t("These %d records are the plot's censuses. An extracted table does not show their numbers: it shows n_census, first_census, last_census and one date_census_N column per census (%s)."),
                  row$n_records, shown)
        )
      } else if (identical(row$agg_rule, "not_extracted")) {
        shiny::div(
          class = "alert alert-secondary", style = "margin-bottom:0;",
          sprintf(i18n()$t("%d record(s). This feature is not carried into extracted tables; the records below are the whole of it."),
                  row$n_records)
        )
      } else if (!row$is_aggregated) {
        shiny::div(class = "alert alert-secondary", style = "margin-bottom:0;",
                   sprintf(i18n()$t("One record. Extracted value: %s"), shown))
      } else {
        shiny::div(
          class = "alert alert-warning", style = "margin-bottom:0;",
          shiny::icon("exclamation-triangle"), " ",
          sprintf(i18n()$t("%d records below. An extracted table shows %s (%s), which cannot be edited as one value - edit the records individually."),
                  row$n_records, shown, rule_label(row$agg_rule, row$n_records))
        )
      }
    })

    output$feature_form <- shiny::renderUI({
      fr <- feat_records()
      pick <- input$feature_pick
      shiny::req(fr, pick, nrow(fr) > 0)
      rows <- fr[fr$feature == pick, , drop = FALSE]
      shiny::req(nrow(rows) > 0)

      pend <- pending_feat()
      colnam_choices <- if (any(grepl("^table_colnam", rows$valuetype))) {
        with_main(function(con) {
          .upd_lookup_choices("table_colnam", "id_table_colnam", "colnam", con)
        })
      } else {
        character(0)
      }

      cards <- lapply(seq_len(nrow(rows)), function(i) {
        rec <- rows[i, ]
        rid <- as.character(rec$record_id)
        stored <- pend[[rid]]
        pick_stored <- function(column, fallback) {
          if (!is.null(stored) && column %in% names(stored)) stored[[column]] else fallback
        }

        value_col <- .upd_value_column(rec$valuetype, entity)
        is_colnam <- !is.na(rec$valuetype) && grepl("^table_colnam", rec$valuetype)

        value_input <- if (is_colnam) {
          shiny::selectizeInput(
            ns(paste0("f_", rid, "_value")), i18n()$t("Value"),
            choices  = c(stats::setNames("", ""), colnam_choices),
            selected = {
              v <- pick_stored(value_col, rec$lookup_id)
              # An unset reference must select the blank entry, not the literal
              # string "NA", which selectize would show as a phantom choice.
              if (is.null(v) || is.na(v)) "" else as.character(v)
            }
          )
        } else if (!is.na(rec$valuetype) && rec$valuetype %in% c("numeric", "integer")) {
          shiny::numericInput(
            ns(paste0("f_", rid, "_value")),
            paste0(i18n()$t("Value"),
                   if (!is.na(rec$unit) && nzchar(rec$unit)) paste0(" (", rec$unit, ")") else ""),
            value = suppressWarnings(as.numeric(pick_stored(value_col, rec$value_num))),
            min = if (is.na(rec$min_allowed)) NA else rec$min_allowed,
            max = if (is.na(rec$max_allowed)) NA else rec$max_allowed
          )
        } else {
          shiny::textInput(
            ns(paste0("f_", rid, "_value")), i18n()$t("Value"),
            value = {
              v <- pick_stored(value_col, rec$value_char)
              if (is.null(v) || is.na(v)) "" else as.character(v)
            }
          )
        }

        num_or_blank <- function(x) if (is.null(x) || is.na(x)) NA else as.numeric(x)

        shiny::div(
          class = "panel panel-default",
          style = "padding: 12px; margin-bottom: 12px; border: 1px solid #dee2e6; border-radius: 6px;",
          shiny::tags$strong(sprintf("%s = %s", spec$feature_id, rid)),
          if (!is.na(rec$context) && nzchar(rec$context)) {
            shiny::tags$span(class = "label label-info", style = "margin-left:8px;",
                             rec$context)
          },
          shiny::fluidRow(
            shiny::column(4, value_input),
            shiny::column(2, shiny::numericInput(
              ns(paste0("f_", rid, "_year")), i18n()$t("Year"),
              value = num_or_blank(pick_stored("year", rec$year)))),
            shiny::column(2, shiny::numericInput(
              ns(paste0("f_", rid, "_month")), i18n()$t("Month"),
              value = num_or_blank(pick_stored("month", rec$month)), min = 1, max = 12)),
            shiny::column(2, shiny::numericInput(
              ns(paste0("f_", rid, "_day")), i18n()$t("Day"),
              value = num_or_blank(pick_stored("day", rec$day)), min = 1, max = 31)),
            shiny::column(2, shiny::textInput(
              ns(paste0("f_", rid, "_issue")), i18n()$t("Issue"),
              value = {
                v <- pick_stored("issue", rec$issue)
                if (is.null(v) || is.na(v)) "" else as.character(v)
              }))
          )
        )
      })

      shiny::tagList(cards)
    })

    # Read the currently rendered feature form back into `pending_feat`.
    #
    # Only values that differ from what is stored are kept, so an untouched
    # form contributes nothing and a cleared input is recorded as NA (clear).
    harvest_feature <- function(pick = rendered_feat()) {
      fr <- feat_records()
      if (is.null(fr) || is.null(pick) || !nzchar(pick)) return(invisible(NULL))
      rows <- fr[fr$feature == pick, , drop = FALSE]
      if (nrow(rows) == 0) return(invisible(NULL))

      pend <- pending_feat()
      for (i in seq_len(nrow(rows))) {
        rec <- rows[i, ]
        rid <- as.character(rec$record_id)
        value_col <- .upd_value_column(rec$valuetype, entity)
        is_colnam <- !is.na(rec$valuetype) && grepl("^table_colnam", rec$valuetype)
        numeric_value <- is_colnam ||
          (!is.na(rec$valuetype) && rec$valuetype %in% c("numeric", "integer"))

        raw_value <- input[[paste0("f_", rid, "_value")]]
        # The form has not been rendered yet for this record: nothing to harvest.
        if (is.null(raw_value) && is.null(input[[paste0("f_", rid, "_year")]])) next

        new_value <- .upd_coerce(raw_value, if (numeric_value) "numeric" else "text")
        stored_value <- if (is_colnam) rec$lookup_id
                        else if (numeric_value) rec$value_num
                        else rec$value_char

        changes <- list()
        if (!.upd_same(new_value, stored_value)) {
          # A table_colnam feature is a numeric feature holding the
          # table_colnam id, so the id goes to `typevalue` and nowhere else.
          # `typevalue_char` is never used for these, and `id_colnam` is not
          # their store - the few rows carrying one were filled by mistake.
          changes[[value_col]] <- new_value
        }

        for (dcol in c("year", "month", "day")) {
          new_d <- .upd_coerce(input[[paste0("f_", rid, "_", dcol)]], "integer")
          if (!.upd_same(new_d, rec[[dcol]])) changes[[dcol]] <- new_d
        }
        new_issue <- .upd_coerce(input[[paste0("f_", rid, "_issue")]], "text")
        if (!.upd_same(new_issue, rec$issue)) changes[["issue"]] <- new_issue

        if (length(changes) > 0) pend[[rid]] <- changes else pend[[rid]] <- NULL
      }
      pending_feat(pend)
      invisible(NULL)
    }

    # =========================================================================
    # 4b. OBSERVATION FEATURES OF A FEATURE RECORD (plots only)
    # =========================================================================

    # Rows of data_subplot_feat are never edited in place: they are added or
    # removed. Both are staged here and written by section 5, in the same
    # transaction as everything else. Defined for both entities so build_diff()
    # and apply can read them unconditionally.
    obs_records     <- shiny::reactiveVal(NULL)  # stored data_subplot_feat rows
    obs_staged_add  <- shiny::reactiveVal(NULL)  # rows to insert (+ .type/.label/.key)
    obs_staged_drop <- shiny::reactiveVal(integer(0))  # id_subplot_feat to delete

    obs_changes <- function() {
      add <- obs_staged_add()
      drop <- obs_staged_drop()
      if ((is.null(add) || nrow(add) == 0) && length(drop) == 0) return(NULL)
      list(add = add, remove = drop)
    }

    if (entity == "plot") {
      obs_types       <- shiny::reactiveVal(NULL)  # feature types offered for adding
      obs_value_reset <- shiny::reactiveVal(0)

      reload_obs <- function() {
        fr <- feat_records()
        ids <- if (is.null(fr) || nrow(fr) == 0) integer(0) else unique(fr$record_id)
        res <- tryCatch(
          with_main(function(con) fetch_subplot_obs_features_long(ids, con)),
          error = function(e) {
            shiny::showNotification(
              paste(i18n()$t("Could not load the observation features:"), e$message),
              type = "error", duration = NULL
            )
            NULL
          }
        )
        obs_records(res)
      }

      # A newly loaded record - or the same one re-read after apply - starts
      # with nothing staged.
      shiny::observeEvent(load_count(), {
        shiny::req(feat_records())
        obs_staged_add(NULL)
        obs_staged_drop(integer(0))
        reload_obs()
        fr <- feat_records()
        choices <- if (nrow(fr) == 0) character(0) else {
          # Censuses first: they are what observation features nearly always
          # describe.
          fr <- fr[order(fr$feature != "census", fr$feature, fr$year, fr$record_id), ,
                   drop = FALSE]
          stats::setNames(
            as.character(fr$record_id),
            sprintf("%s = %s%s  (id_sub_plots %s)",
                    fr$feature,
                    ifelse(is.na(fr$value_display), "-", fr$value_display),
                    ifelse(is.na(fr$year), "", paste0(", ", fr$year)),
                    fr$record_id)
          )
        }
        shiny::updateSelectInput(session, "obs_subplot", choices = choices,
                                 selected = if (length(choices) > 0) {
                                   if (isTRUE(input$obs_subplot %in% choices)) {
                                     input$obs_subplot
                                   } else {
                                     choices[[1]]
                                   }
                                 })
      })

      shiny::observeEvent(list(record(), input$obs_all_types), {
        shiny::req(record())
        types <- tryCatch(
          with_main(function(con) {
            .upd_obs_feature_types(con, all_types = isTRUE(input$obs_all_types))
          }),
          error = function(e) NULL
        )
        obs_types(types)
        shiny::req(types, nrow(types) > 0)

        labels <- c(people = i18n()$t("People"),
                    used   = i18n()$t("Already used as observation features"),
                    other  = i18n()$t("Other feature types"))
        groups <- split(types, factor(types$group, levels = names(labels)))
        groups <- groups[vapply(groups, nrow, integer(1)) > 0]
        choices <- lapply(groups, function(g) {
          stats::setNames(as.character(g$id_subplotype), g$type)
        })
        names(choices) <- labels[names(choices)]
        keep <- if (!is.null(input$obs_type) &&
                    input$obs_type %in% as.character(types$id_subplotype)) {
          input$obs_type
        } else {
          NULL
        }
        shiny::updateSelectInput(session, "obs_type", choices = choices,
                                 selected = keep)
      })

      obs_type_row <- shiny::reactive({
        types <- obs_types()
        shiny::req(types, input$obs_type)
        types[as.character(types$id_subplotype) == input$obs_type, , drop = FALSE]
      })

      people_choices <- shiny::reactive({
        shiny::req(record())
        with_main(function(con) {
          .upd_lookup_choices("table_colnam", "id_table_colnam", "colnam", con)
        })
      })

      output$obs_value_ui <- shiny::renderUI({
        obs_value_reset()
        tp <- obs_type_row()
        shiny::req(nrow(tp) == 1)
        vt <- tp$valuetype

        if (!is.na(vt) && vt == "table_colnam") {
          shiny::selectizeInput(
            ns("obs_value"), i18n()$t("People"), choices = people_choices(),
            multiple = TRUE,
            options = list(placeholder = i18n()$t("Type a name..."))
          )
        } else if (!is.na(vt) && vt %in% c("numeric", "integer")) {
          shiny::numericInput(ns("obs_value"), i18n()$t("Value"), value = NA)
        } else {
          shiny::textInput(ns("obs_value"), i18n()$t("Value"))
        }
      })

      # Stored rows and staged additions of the selected feature record, with
      # what will happen to each.
      obs_shown <- shiny::reactive({
        shiny::req(input$obs_subplot)
        .upd_obs_view(obs_records(), obs_staged_add(), obs_staged_drop(),
                      as.integer(input$obs_subplot))
      })

      output$obs_info <- shiny::renderUI({
        v <- obs_shown()
        n_pending <- length(obs_staged_drop()) + NROW(obs_staged_add())
        shiny::tagList(
          if (nrow(v) == 0) {
            shiny::div(class = "alert alert-secondary",
                       i18n()$t("No observation feature is recorded for this record."))
          } else {
            shiny::tags$p(class = "text-muted", shiny::tags$small(
              i18n()$t("Select rows and use the button below to remove them, or to undo a pending change.")
            ))
          },
          if (n_pending > 0) {
            shiny::div(
              class = "alert alert-warning",
              shiny::icon("exclamation-triangle"), " ",
              sprintf(i18n()$t("%d observation feature change(s) pending for this plot. Nothing is written until you apply them in section 5."),
                      n_pending)
            )
          }
        )
      })

      output$obs_tbl <- DT::renderDT({
        v <- obs_shown()
        shiny::req(nrow(v) > 0)
        status_label <- c(stored = i18n()$t("stored"),
                          add    = i18n()$t("to add"),
                          remove = i18n()$t("to remove"))
        tb <- data.frame(
          ifelse(is.na(v$id_subplot_feat), "-", as.character(v$id_subplot_feat)),
          v$type, v$label, unname(status_label[v$status]),
          stringsAsFactors = FALSE
        )
        names(tb) <- c("id_subplot_feat", i18n()$t("Feature type"),
                       i18n()$t("Value"), i18n()$t("Status"))
        DT::formatStyle(
          DT::datatable(tb, selection = "multiple", rownames = FALSE,
                        options = list(dom = "t", paging = FALSE)),
          i18n()$t("Status"), target = "row",
          backgroundColor = DT::styleEqual(
            unname(status_label[c("add", "remove")]), c("#d4edda", "#f8d7da")
          )
        )
      })

      # One button toggles the selection: a stored row is staged for removal,
      # a pending row is taken back.
      shiny::observeEvent(input$obs_delete, {
        v <- obs_shown()
        rows <- input$obs_tbl_rows_selected
        if (length(rows) == 0 || nrow(v) == 0) {
          shiny::showNotification(i18n()$t("Select the records to remove first."),
                                  type = "warning")
          return()
        }
        sel <- v[rows, , drop = FALSE]
        drop <- obs_staged_drop()
        drop <- setdiff(drop, sel$id_subplot_feat[sel$status == "remove"])
        drop <- union(drop, sel$id_subplot_feat[sel$status == "stored"])
        obs_staged_drop(as.integer(drop))

        add <- obs_staged_add()
        if (!is.null(add) && any(sel$status == "add")) {
          obs_staged_add(add[!add$.key %in% sel$key[sel$status == "add"], , drop = FALSE])
        }
        diff_tbl(NULL)
      })

      shiny::observeEvent(input$obs_add, {
        tp <- obs_type_row()
        sp <- input$obs_subplot
        shiny::req(nrow(tp) == 1, sp, nzchar(sp))

        staged <- obs_staged_add()
        rows <- tryCatch(
          .upd_obs_feature_rows(as.integer(sp), tp$id_subplotype, tp$valuetype,
                                input$obs_value,
                                existing = .upd_obs_existing(obs_records(), staged)),
          error = function(e) {
            shiny::showNotification(conditionMessage(e), type = "error")
            NULL
          }
        )
        shiny::req(rows)
        if (nrow(rows) == 0) {
          shiny::showNotification(
            i18n()$t("Nothing to add: the value is empty or already recorded."),
            type = "warning"
          )
          return()
        }

        people <- if (!is.na(tp$valuetype) && tp$valuetype == "table_colnam") {
          people_choices()
        } else {
          NULL
        }
        rows <- .upd_obs_label_rows(rows, tp$type, people, staged)
        obs_staged_add(if (is.null(staged)) rows else rbind(staged, rows))
        obs_value_reset(obs_value_reset() + 1)
        diff_tbl(NULL)
      })
    }

    # =========================================================================
    # 4b. NEW MEASUREMENTS OF AN INDIVIDUAL (individuals only)
    # =========================================================================

    # Staged rows of data_traits_measures, written by section 5. Defined for
    # both entities so build_diff() and apply can read it unconditionally.
    msr_staged <- shiny::reactiveVal(NULL)

    if (entity == "individual") {
      msr_traits      <- shiny::reactiveVal(NULL)  # traitlist, grouped
      msr_censuses    <- shiny::reactiveVal(NULL)  # censuses of the plot
      msr_stored      <- shiny::reactiveVal(NULL)  # stored measurement ids
      msr_value_reset <- shiny::reactiveVal(0)

      # "census 2 (2019-3-12)": the number is what users know a census by.
      census_label <- function(cs) {
        date <- vapply(seq_len(nrow(cs)), function(i) {
          if (is.na(cs$year[i])) return("")
          sprintf(" (%s)", paste(stats::na.omit(c(cs$year[i], cs$month[i], cs$day[i])),
                                 collapse = "-"))
        }, character(1))
        paste0(i18n()$t("census"), " ", cs$census, date)
      }

      shiny::observeEvent(load_count(), {
        r <- record()
        shiny::req(r)
        msr_staged(NULL)
        loaded <- tryCatch(
          with_main(function(con) {
            list(
              traits   = get_traitlist(con),
              censuses = .upd_plot_censuses(as.integer(r$id_table_liste_plots_n), con),
              stored   = .upd_ind_stored_measures(as.integer(r$id_n), con)
            )
          }),
          error = function(e) {
            shiny::showNotification(
              paste(i18n()$t("Could not load the features and censuses:"), e$message),
              type = "error", duration = NULL
            )
            NULL
          }
        )
        shiny::req(loaded)

        fr <- feat_records()
        measured <- if (is.null(fr) || nrow(fr) == 0) character(0) else unique(fr$feature)
        traits <- .upd_ind_trait_choices(loaded$traits, measured)
        msr_traits(traits)
        msr_censuses(loaded$censuses)
        msr_stored(loaded$stored)

        labels <- c(measured = i18n()$t("Already measured on this individual"),
                    other    = i18n()$t("Other features"))
        groups <- split(traits, factor(traits$group, levels = names(labels)))
        groups <- groups[vapply(groups, nrow, integer(1)) > 0]
        choices <- lapply(groups, function(g) {
          stats::setNames(as.character(g$id_trait), g$trait)
        })
        names(choices) <- labels[names(choices)]
        keep <- if (isTRUE(input$msr_trait %in% as.character(traits$id_trait))) {
          input$msr_trait
        } else {
          NULL
        }
        shiny::updateSelectInput(session, "msr_trait", choices = choices,
                                 selected = keep)

        cs <- loaded$censuses
        census_choices <- c(stats::setNames("", i18n()$t("No census")),
                            if (nrow(cs) > 0) {
                              stats::setNames(as.character(cs$id_sub_plots),
                                              census_label(cs))
                            })
        # The latest census is the usual home of a missing value.
        shiny::updateSelectInput(
          session, "msr_census", choices = census_choices,
          selected = if (nrow(cs) > 0) as.character(cs$id_sub_plots[nrow(cs)]) else ""
        )
      })

      msr_trait_row <- shiny::reactive({
        traits <- msr_traits()
        shiny::req(traits, input$msr_trait)
        traits[as.character(traits$id_trait) == input$msr_trait, , drop = FALSE]
      })

      # Where a stem sits is a property of the tree, not of a campaign: such
      # features are never attached to a census, so the census select is
      # switched off for them rather than silently ignored.
      msr_policy <- shiny::reactive({
        tr <- msr_trait_row()
        shiny::req(nrow(tr) == 1)
        unname(with_main(function(con) .feature_census_link(tr$trait, con))[1])
      })

      shiny::observe({
        shinyjs::toggleState("msr_census", condition = !identical(msr_policy(), "never"))
      })

      msr_people <- shiny::reactive({
        shiny::req(record())
        with_main(function(con) {
          .upd_lookup_choices("table_colnam", "id_table_colnam", "colnam", con)
        })
      })

      output$msr_value_ui <- shiny::renderUI({
        msr_value_reset()
        tr <- msr_trait_row()
        shiny::req(nrow(tr) == 1)
        vt <- tr$valuetype
        unit <- if ("expectedunit" %in% names(tr) && !is.na(tr$expectedunit) &&
                    nzchar(tr$expectedunit)) {
          paste0(" (", tr$expectedunit, ")")
        } else {
          ""
        }
        num_bound <- function(col) {
          if (!col %in% names(tr)) return(NA)
          suppressWarnings(as.numeric(tr[[col]]))
        }

        if (!is.na(vt) && grepl("^table_colnam", vt)) {
          shiny::selectizeInput(
            ns("msr_value"), i18n()$t("Value"),
            choices = c(stats::setNames("", ""), msr_people()),
            options = list(placeholder = i18n()$t("Type a name..."))
          )
        } else if (!is.na(vt) && vt %in% c("numeric", "integer")) {
          shiny::numericInput(
            ns("msr_value"), paste0(i18n()$t("Value"), unit), value = NA,
            min = num_bound("minallowedvalue"), max = num_bound("maxallowedvalue")
          )
        } else {
          shiny::textInput(ns("msr_value"), paste0(i18n()$t("Value"), unit))
        }
      })

      output$msr_info <- shiny::renderUI({
        n_pending <- NROW(msr_staged())
        policy <- tryCatch(msr_policy(), error = function(e) NULL)
        shiny::tagList(
          if (identical(policy, "never")) {
            shiny::div(
              class = "alert alert-info", shiny::icon("info-circle"), " ",
              i18n()$t("This feature describes the tree itself, not one census, so it is recorded without a census.")
            )
          },
          if (n_pending > 0) {
            shiny::div(
              class = "alert alert-warning",
              shiny::icon("exclamation-triangle"), " ",
              sprintf(i18n()$t("%d measurement(s) to add for this individual. Nothing is written until you apply them in section 5."),
                      n_pending)
            )
          }
        )
      })

      output$msr_tbl <- DT::renderDT({
        st <- msr_staged()
        shiny::req(st, nrow(st) > 0)
        tb <- data.frame(
          st$.trait,
          ifelse(is.na(st$.census), "-", st$.census),
          st$.label,
          ifelse(is.na(st$issue), "", st$issue),
          i18n()$t("to add"),
          stringsAsFactors = FALSE
        )
        names(tb) <- c(i18n()$t("Feature"), i18n()$t("Census"), i18n()$t("Value"),
                       i18n()$t("Issue"), i18n()$t("Status"))
        DT::formatStyle(
          DT::datatable(tb, selection = "multiple", rownames = FALSE,
                        options = list(dom = "t", paging = FALSE)),
          i18n()$t("Status"), target = "row", backgroundColor = "#d4edda"
        )
      })

      shiny::observeEvent(input$msr_undo, {
        st <- msr_staged()
        rows <- input$msr_tbl_rows_selected
        if (length(rows) == 0 || is.null(st) || nrow(st) == 0) {
          shiny::showNotification(i18n()$t("Select the rows to take back first."),
                                  type = "warning")
          return()
        }
        st <- st[-rows, , drop = FALSE]
        msr_staged(if (nrow(st) == 0) NULL else st)
        diff_tbl(NULL)
      })

      shiny::observeEvent(input$msr_add, {
        r <- record()
        tr <- msr_trait_row()
        shiny::req(r, nrow(tr) == 1)

        census <- input$msr_census
        census <- if (is.null(census) || !nzchar(census)) NA_integer_ else as.integer(census)
        plot_name <- tryCatch(
          with_main(function(con) {
            DBI::dbGetQuery(con, glue::glue_sql(
              "SELECT plot_name FROM data_liste_plots WHERE id_liste_plots = {r$id_table_liste_plots_n}",
              .con = con
            ))$plot_name[1]
          }),
          error = function(e) NA_character_
        )

        row <- tryCatch(
          .upd_ind_measure_row(
            r, tr, input$msr_value, id_sub_plots = census,
            year = input$msr_year, month = input$msr_month, day = input$msr_day,
            issue = input$msr_issue, plot_name = plot_name
          ),
          error = function(e) {
            shiny::showNotification(conditionMessage(e), type = "error")
            NULL
          }
        )
        shiny::req(row)

        staged <- msr_staged()
        check <- .upd_ind_measure_check(row, tr, policy = msr_policy(),
                                        stored = msr_stored(), staged = staged,
                                        censuses = msr_censuses())
        if (length(check$errors) > 0) {
          lo <- if ("minallowedvalue" %in% names(tr)) tr$minallowedvalue else NA
          hi <- if ("maxallowedvalue" %in% names(tr)) tr$maxallowedvalue else NA
          text <- vapply(check$errors, function(code) switch(
            code,
            census_missing = i18n()$t("Choose the census the value was measured at."),
            duplicate      = i18n()$t("A value of this feature is already recorded for this census. To correct it, edit it in section 4."),
            below_min      = sprintf(i18n()$t("The value is below the lowest allowed for this feature (%s)."), lo),
            above_max      = sprintf(i18n()$t("The value is above the highest allowed for this feature (%s)."), hi),
            code
          ), character(1))
          shiny::showNotification(paste(text, collapse = " "), type = "error",
                                  duration = 10)
          return()
        }
        if ("lower_than_previous" %in% check$warnings) {
          shiny::showNotification(
            i18n()$t("The value is lower than at an earlier census. It is added with an issue saying so; check it before applying."),
            type = "warning", duration = 10
          )
        }

        row <- check$row
        cs <- msr_censuses()
        census_text <- if (is.na(row$id_sub_plots) || is.null(cs)) {
          NA_character_
        } else {
          census_label(cs[cs$id_sub_plots == row$id_sub_plots, , drop = FALSE])
        }
        value_label <- if (!is.na(tr$valuetype) && grepl("^table_colnam", tr$valuetype)) {
          people <- msr_people()
          hit <- names(people)[people == as.character(row$traitvalue)]
          if (length(hit) == 1) hit else NA_character_
        } else {
          NA_character_
        }
        row <- .upd_ind_measure_label(row, tr$trait, census_text, value_label, staged)
        msr_staged(if (is.null(staged)) row else rbind(staged, row))
        msr_value_reset(msr_value_reset() + 1)
        diff_tbl(NULL)
      })
    }

    # =========================================================================
    # 5. PREVIEW & APPLY
    # =========================================================================

    # Turn a table_colnam id back into the name it stands for, so the diff
    # reads the way the form did. Fetched at most once per preview.
    colnam_names <- NULL
    resolve_reference <- function(id) {
      if (is.null(id) || is.na(id)) return("-")
      if (is.null(colnam_names)) {
        colnam_names <<- tryCatch(
          with_main(function(con) {
            .upd_lookup_choices("table_colnam", "id_table_colnam", "colnam", con)
          }),
          error = function(e) character(0)
        )
      }
      hit <- names(colnam_names)[colnam_names == as.character(id)]
      if (length(hit) == 1) hit else as.character(id)
    }

    build_diff <- function() {
      r <- record()
      if (is.null(r)) return(NULL)
      # The form on screen is the one for input$feature_pick, whether or not the
      # select observer has caught up with it.
      harvest_feature(input$feature_pick)

      fl <- fields()
      values <- direct_inputs()
      rows <- list()

      for (f_name in names(values)) {
        # A field the form did not supply (the taxon picker while untouched) is
        # not a request to clear anything - leave it out of the diff entirely.
        new_value <- values[[f_name]]
        old_value <- r[[f_name]]
        rows[[length(rows) + 1]] <- data.frame(
          scope   = i18n()$t("record column"),
          target  = paste0(spec$table, ".", f_name),
          current = .upd_fmt(old_value),
          new     = .upd_fmt(new_value),
          changed = !.upd_same(new_value, old_value),
          stringsAsFactors = FALSE
        )
      }

      # The parent link is two columns written as one, so the diff shows both
      # rows whenever either moves - a relation on its own is meaningless.
      pl <- plot_link()
      lv <- link_values()
      if (!is.null(pl) && !is.null(lv)) {
        parent_name <- function(pid) {
          if (is.na(pid)) return("-")
          hit <- names(pl$candidates)[pl$candidates == as.character(pid)]
          if (length(hit) == 1) hit else as.character(pid)
        }
        link_changed <- !.upd_same(lv$id_parent_plot, pl$id_parent_plot) ||
          !.upd_same(lv$parent_relation, pl$parent_relation)

        rows[[length(rows) + 1]] <- data.frame(
          scope   = i18n()$t("parent plot"),
          target  = paste0(spec$table, ".id_parent_plot"),
          current = if (is.na(pl$id_parent_plot)) "-" else .upd_fmt(pl$parent_name),
          new     = parent_name(lv$id_parent_plot),
          changed = link_changed,
          stringsAsFactors = FALSE
        )
        rows[[length(rows) + 1]] <- data.frame(
          scope   = i18n()$t("parent plot"),
          target  = paste0(spec$table, ".parent_relation"),
          current = .upd_fmt(pl$parent_relation),
          new     = .upd_fmt(lv$parent_relation),
          changed = link_changed,
          stringsAsFactors = FALSE
        )
      }

      fr <- feat_records()
      for (rid in names(pending_feat())) {
        changes <- pending_feat()[[rid]]
        rec <- fr[as.character(fr$record_id) == rid, , drop = FALSE]
        if (nrow(rec) != 1) next

        value_col <- .upd_value_column(rec$valuetype, entity)
        is_ref <- !is.na(rec$valuetype) && grepl("^table_", rec$valuetype)

        for (column in names(changes)) {
          old_value <- switch(
            column,
            typevalue       = rec$value_num,
            traitvalue      = rec$value_num,
            typevalue_char  = rec$value_char,
            traitvalue_char = rec$value_char,
            rec[[column]]
          )
          # A reference feature stores an id; the diff must still read as names,
          # which is what the user picked and what an extracted table shows.
          show_as_name <- is_ref && identical(column, value_col)
          rows[[length(rows) + 1]] <- data.frame(
            scope   = sprintf("%s [%s = %s]", rec$feature, spec$feature_id, rid),
            target  = paste0(spec$feature_table, ".", column),
            current = if (show_as_name) .upd_fmt(rec$value_display) else .upd_fmt(old_value),
            new     = if (show_as_name) resolve_reference(changes[[column]])
                      else .upd_fmt(changes[[column]]),
            changed = TRUE,
            stringsAsFactors = FALSE
          )
        }
      }

      # Observation features (section 4b): whole rows added or removed.
      oc <- obs_changes()
      if (!is.null(oc)) {
        stored <- obs_records()
        for (fid in oc$remove) {
          s <- if (.upd_obs_has_rows(stored)) {
            stored[stored$id_subplot_feat == fid, , drop = FALSE]
          } else {
            NULL
          }
          if (is.null(s) || nrow(s) != 1) next
          label <- if (!is.na(s$colnam)) s$colnam
                   else if (!is.na(s$typevalue)) s$typevalue
                   else s$typevalue_char
          rows[[length(rows) + 1]] <- data.frame(
            scope   = sprintf("%s [id_sub_plots = %s]", s$type, s$id_sub_plots),
            target  = sprintf("data_subplot_feat (id_subplot_feat = %s)", fid),
            current = .upd_fmt(label),
            new     = i18n()$t("(removed)"),
            changed = TRUE,
            stringsAsFactors = FALSE
          )
        }
        add <- oc$add
        for (i in seq_len(NROW(add))) {
          rows[[length(rows) + 1]] <- data.frame(
            scope   = sprintf("%s [id_sub_plots = %s]", add$.type[i], add$id_sub_plots[i]),
            target  = i18n()$t("data_subplot_feat (new row)"),
            current = "-",
            new     = .upd_fmt(add$.label[i]),
            changed = TRUE,
            stringsAsFactors = FALSE
          )
        }
      }

      # New measurements of an individual (section 4b): whole rows added.
      ms <- msr_staged()
      for (i in seq_len(NROW(ms))) {
        rows[[length(rows) + 1]] <- data.frame(
          scope   = if (is.na(ms$.census[i])) ms$.trait[i]
                    else sprintf("%s [%s]", ms$.trait[i], ms$.census[i]),
          target  = i18n()$t("data_traits_measures (new row)"),
          current = "-",
          new     = .upd_fmt(ms$.label[i]),
          changed = TRUE,
          stringsAsFactors = FALSE
        )
      }

      if (length(rows) == 0) return(NULL)
      do.call(rbind, rows)
    }

    shiny::observeEvent(input$preview, {
      d <- build_diff()
      if (is.null(d)) {
        shiny::showNotification(i18n()$t("Load a record first."), type = "warning")
        return()
      }
      diff_tbl(d)
    })

    output$diff_ui <- shiny::renderUI({
      d <- diff_tbl()
      if (is.null(d)) return(NULL)
      changed <- d[d$changed, , drop = FALSE]

      header <- if (nrow(changed) == 0) {
        shiny::div(class = "alert alert-secondary",
                   i18n()$t("Nothing differs from the stored values."))
      } else {
        shiny::div(class = "alert alert-warning",
                   sprintf(i18n()$t("%d value(s) will be written."), nrow(changed)))
      }
      if (nrow(changed) == 0) return(header)

      # Writing idtax_n while a specimen governs the identification is legal but
      # inert as far as extractions go. Say it here, where the user is about to
      # do it.
      specimen_note <- local({
        ident <- identification()
        writes_idtax <- any(changed$target == paste0(spec$table, ".idtax_n"))
        if (!writes_idtax || is.null(ident) ||
            !ident$governed_by %in% c("specimen", "group")) {
          return(NULL)
        }
        if (identical(ident$governed_by, "group")) {
          return(shiny::div(
            class = "alert alert-warning",
            shiny::icon("exclamation-triangle"), " ",
            sprintf(i18n()$t("idtax_n will be written, but extractions use the most precise identification of the tree, stored on individual %s: they will change only if this one becomes more precise."),
                    ident$idtax_group_from)
          ))
        }
        shiny::div(
          class = "alert alert-warning",
          shiny::icon("exclamation-triangle"), " ",
          sprintf(i18n()$t("idtax_n will be written, but this individual is linked to specimen %s: extractions will keep showing the specimen's identification (idtax_individual_f). Re-identify the specimen to change what they show."),
                  .upd_fmt(.upd_specimen_label(ident$specimen)))
        )
      })

      shiny::tagList(
        header,
        specimen_note,
        shiny::tags$table(
          class = "table table-sm table-bordered",
          shiny::tags$thead(
            class = "thead-light",
            shiny::tags$tr(
              shiny::tags$th(i18n()$t("Scope")),
              shiny::tags$th(i18n()$t("Target")),
              shiny::tags$th(i18n()$t("Current")),
              shiny::tags$th(i18n()$t("New"))
            )
          ),
          shiny::tags$tbody(
            lapply(seq_len(nrow(changed)), function(i) {
              shiny::tags$tr(
                style = "background-color: #fff3cd;",
                shiny::tags$td(changed$scope[i]),
                shiny::tags$td(shiny::tags$code(changed$target[i])),
                shiny::tags$td(changed$current[i]),
                shiny::tags$td(shiny::span(style = "color:#155724; font-weight:600;",
                                           changed$new[i]))
              )
            })
          )
        )
      )
    })

    shiny::observeEvent(input$apply, {
      r <- record()
      if (is.null(r)) {
        shiny::showNotification(i18n()$t("Load a record first."), type = "warning")
        return()
      }
      d <- build_diff()
      if (is.null(d) || sum(d$changed) == 0) {
        shiny::showNotification(i18n()$t("Nothing differs from the stored values."),
                                type = "message")
        diff_tbl(d)
        return()
      }
      # A link the database would refuse is refused here, before anything else
      # in the same transaction is written and rolled back.
      problems <- link_problems()
      if (length(problems) > 0) {
        diff_tbl(d)
        shiny::showNotification(
          paste(i18n()$t("The parent link is not valid:"),
                paste(vapply(problems, .upd_link_problem_text, character(1),
                             i18n = i18n()), collapse = " ")),
          type = "error", duration = NULL
        )
        return()
      }
      diff_tbl(d)

      id_value <- as.integer(r[[spec$id_column]])
      values   <- direct_inputs()
      features <- pending_feat()
      link     <- link_values()
      obs      <- obs_changes()
      measures <- msr_staged()

      shiny::withProgress(message = i18n()$t("Applying update..."), value = 0, {
        result <- tryCatch({
          out <- with_main(function(con) {
            .upd_apply_all(entity, id_value, values, features, con, link = link,
                           obs = obs, measures = measures)
          })
          shiny::incProgress(0.5)
          c(list(ok = TRUE), out)
        }, error = function(e) list(ok = FALSE, err = conditionMessage(e)))

        shiny::incProgress(1)
      })

      if (isTRUE(result$ok)) {
        # Re-read from the database so the card, the form and any further diff
        # show what is now stored rather than what we hoped to write.
        # load_record() clears apply_status, so report the outcome after it.
        load_record(id_value)
      }
      apply_status(result)
    })

    output$apply_result <- shiny::renderUI({
      res <- apply_status()
      if (is.null(res)) return(NULL)
      if (isTRUE(res$ok)) {
        shiny::div(
          class = "alert alert-success", shiny::icon("check-circle"), " ",
          sprintf(i18n()$t("Applied: %d record column(s) and %d feature value(s) written."),
                  res$n_direct, res$n_feature),
          if (isTRUE(res$n_link > 0)) {
            shiny::tagList(" ", i18n()$t("The parent link was updated."))
          },
          if (isTRUE(res$n_obs_added > 0 || res$n_obs_removed > 0)) {
            shiny::tagList(" ", sprintf(
              i18n()$t("Observation features: %d added, %d removed."),
              res$n_obs_added, res$n_obs_removed
            ))
          },
          if (isTRUE(res$n_measures_added > 0)) {
            shiny::tagList(" ", sprintf(
              i18n()$t("New measurements: %d added."), res$n_measures_added
            ))
          }
        )
      } else {
        shiny::div(class = "alert alert-danger", shiny::icon("times-circle"), " ",
                   paste(i18n()$t("Update failed:"), res$err))
      }
    })

    invisible(NULL)
  })
}


# -----------------------------------------------------------------------------
# SMALL HELPERS
# -----------------------------------------------------------------------------

#' Are two scalar values the same, treating NA / "" / NULL as one absent value?
#' @keywords internal
.upd_same <- function(a, b) {
  norm <- function(x) {
    if (is.null(x) || length(x) == 0) return(NA_character_)
    if (is.na(x)) return(NA_character_)
    x <- trimws(as.character(x))
    if (!nzchar(x)) return(NA_character_)
    # 12.50 and 12.5 are the same stored number, not an edit.
    num <- suppressWarnings(as.numeric(x))
    if (!is.na(num)) return(format(num, trim = TRUE, scientific = FALSE))
    x
  }
  identical(norm(a), norm(b))
}

#' Relation choices for the parent-plot select
#'
#' The stored values are the closed vocabulary the CHECK constraint allows; the
#' labels say what each one means for arithmetic, which is the whole reason the
#' column exists and the only thing that makes the choice decidable.
#'
#' @param i18n A resolved `shiny.i18n` translator.
#' @return Named character vector, label -> stored value, blank entry first.
#' @keywords internal
.upd_relation_choices <- function(i18n) {
  labels <- c(
    nested_subsample = i18n$t("nested_subsample - overlaps the parent on the ground, usually a different protocol. Never sum the two."),
    block_member     = i18n$t("block_member - tiles part of the parent. Summing the two is correct.")
  )
  relations <- .plot_parent_relations()
  labels <- labels[relations]
  c(stats::setNames("", i18n$t("No relation")),
    stats::setNames(relations, unname(labels)))
}

#' A parent-link problem code as a sentence
#'
#' @param code One code from [.upd_validate_plot_link()].
#' @param i18n A resolved `shiny.i18n` translator.
#' @return A single string.
#' @keywords internal
.upd_link_problem_text <- function(code, i18n) {
  switch(
    code,
    relation_missing = i18n$t("A parent plot is selected but no relation. Say whether this plot overlaps the parent (nested_subsample) or tiles it (block_member) - the database refuses one without the other."),
    parent_missing   = i18n$t("A relation is selected but no parent plot. Pick a parent, or clear the relation."),
    unknown_relation = i18n$t("That relation is not one the database allows."),
    self_parent      = i18n$t("A plot cannot be its own parent."),
    parent_not_found = i18n$t("That parent plot no longer exists."),
    cycle            = i18n$t("That plot already sits inside this one, so the link would make a loop."),
    code
  )
}

#' Format a value for the diff table
#' @keywords internal
.upd_fmt <- function(x) {
  if (is.null(x) || length(x) == 0 || all(is.na(x))) return("-")
  x <- as.character(x)
  if (!nzchar(trimws(x))) "-" else x
}
