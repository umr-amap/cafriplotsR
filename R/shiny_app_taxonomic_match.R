# Main Shiny App for Taxonomic Name Standardization
#
# Step-by-step app: one step on screen at a time, in the order the work is
# done. The rules that decide which step may be reached live in
# taxo_match_wizard.R; this file wires them to the modules.
#
# Every step's module stays mounted for the whole session, and only which step
# is visible changes. Rebuilding a step on each visit would drop what the user
# had entered in it, so going back to change a setting would cost the review
# already done.

#' Taxonomic Name Standardization App
#'
#' Main Shiny application for standardizing taxonomic names against the
#' backbone database. The user is taken through the work one step at a time:
#' load the names, check the name column, check the settings and start the
#' matching, review the names left unmatched, export, and optionally add
#' traits.
#'
#' @param data Optional data.frame or reactive, pre-loaded data to standardize
#' @param name_column Optional character, pre-selected column name containing taxa
#' @param language Character, initial language ("en" or "fr"), default: "fr"
#' @param max_suggestions Integer, most suggestions listed per name in Review, default: 20
#' @param mode Character, review mode ("interactive" or "batch"), default: "interactive"
#' @param pool_taxa Optional connection pool for taxa database (will prompt for login if NULL)
#'
#' @return Shiny app object
#'
#' @keywords internal
#' @import shiny
app_taxonomic_match <- function(
  data = NULL,
  name_column = NULL,
  language = "fr",
  max_suggestions = 20,
  mode = "interactive",
  pool_taxa = NULL
) {

  # Validate parameters
  language <- match.arg(language, c("en", "fr"))
  mode <- match.arg(mode, c("interactive", "batch"))

  # Initialize translator (must be before UI for usei18n)
  translator <- init_translator()

  # Shiny caps uploads at 5 MB by default, which a real species list in .xlsx
  # can exceed. Raised here rather than in the served entry point so a local
  # launch_taxonomic_match_app() behaves the same as the hosted app. Must stay
  # in step with nginx.ingress.kubernetes.io/proxy-body-size in
  # deployment/taxonomic_match/values.yaml: whichever is smaller is the real
  # limit, and the ingress one rejects the upload before the app sees it.
  options(shiny.maxRequestSize = 50 * 1024^2)  # 50 MB upload limit

  # Offline mode reads a backbone cache from the machine running R. That is
  # the point for a local user on a slow link to the database - but on a
  # served deployment the cache lives in the container, shared by every
  # visitor and empty on a fresh pod. The button would therefore never show
  # up, or show up only once some earlier visitor happened to populate the
  # cache in the shared R process, which is worse: the login screen differs
  # between visitors for no reason they can see. Nothing is lost by dropping
  # it, because the case it serves there - using the app without an account -
  # is already covered by the public read-only login.
  allow_offline <- !.is_served()

  # Title and help at the top of a step. Outputs, not static text, so they
  # follow the language toggle.
  step_header <- function(step_id) {
    shiny::div(
      class = "taxo-step-header",
      shiny::h3(shiny::textOutput(paste0("step_title_", step_id), inline = TRUE)),
      shiny::p(
        class = "taxo-step-help",
        shiny::textOutput(paste0("step_help_", step_id), inline = TRUE)
      )
    )
  }

  # UI
  ui <- shiny::fluidPage(

    # Browser tab / bookmark title. Without it a served deployment shows only
    # the bare hostname, which is what people end up saving and sharing.
    # Fixed at the app's initial language: this lands in <head> at UI
    # construction, so it does not follow the in-app language toggle.
    title = if (language == "fr") {
      "Standardisation de noms taxonomiques | CAFRI"
    } else {
      "Taxonomic Name Standardization | CAFRI"
    },

    # Add shiny.i18n (required for automatic translation)
    shiny.i18n::usei18n(translator),

    # Add shinyjs for dynamic show/hide
    shinyjs::useShinyjs(),

    shiny::tags$head(
      shiny::tags$style(shiny::HTML("
        .taxo-header h1 { color: #2c3e50; margin: 20px 0 8px 0; }
        .taxo-subtitle { color: #7f8c8d; font-size: 16px; margin-bottom: 4px; }
        .taxo-doc-link { font-size: 0.9em; margin-bottom: 18px; }

        /* Step bar: done steps are ticked, the current one is filled, the
           ones not reached yet are greyed. Only reachable steps react to the
           pointer, so a click that would do nothing never looks possible. */
        .taxo-steps {
          display: flex; list-style: none; padding: 0; margin: 0 0 24px 0;
          counter-reset: none; gap: 4px;
        }
        .taxo-step {
          flex: 1; display: flex; align-items: center; gap: 8px;
          padding: 10px 12px; border-bottom: 3px solid #dee2e6;
          color: #95a5a6; user-select: none;
        }
        .taxo-step-marker {
          display: inline-flex; align-items: center; justify-content: center;
          width: 28px; height: 28px; border-radius: 50%; flex-shrink: 0;
          border: 2px solid #ced4da; font-weight: bold; font-size: 0.9em;
        }
        .taxo-step-label { font-weight: 600; }
        .taxo-step-done { color: #2c7a3f; border-bottom-color: #2c7a3f; }
        .taxo-step-done .taxo-step-marker {
          background: #2c7a3f; border-color: #2c7a3f; color: #fff;
        }
        .taxo-step-current { color: #2c3e50; border-bottom-color: #3498db; }
        .taxo-step-current .taxo-step-marker {
          background: #3498db; border-color: #3498db; color: #fff;
        }
        .taxo-step-clickable { cursor: pointer; }
        .taxo-step-clickable:hover { background: #f4f9fd; }
        .taxo-step-locked { cursor: default; }

        .taxo-step-header h3 { margin-top: 0; color: #2c3e50; }
        .taxo-step-help { color: #5d6d7e; font-size: 15px; margin-bottom: 20px; }

        .taxo-card {
          background: #f8f9fa; border: 1px solid #e3e7eb; border-radius: 5px;
          padding: 15px; margin-bottom: 15px;
        }
        .taxo-card h4 { margin-top: 0; }
        .taxo-summary { background: #ffffff; border-color: #3498db; }
        .taxo-summary-table td { padding: 3px 14px 3px 0; vertical-align: top; }
        .taxo-summary-table td:first-child { color: #5d6d7e; white-space: nowrap; }

        /* Back / Next stay in view however long the step is: the review step
           runs well past one screen. */
        .taxo-nav {
          position: sticky; bottom: 0; z-index: 900; background: #ffffff;
          border-top: 1px solid #dee2e6; margin-top: 25px; padding: 12px 0;
          display: flex; align-items: center; justify-content: space-between;
          gap: 15px;
        }
        .taxo-nav-hint { color: #856404; text-align: center; flex: 1; }
      "))
    ),

    # Login panel (shown if pool_taxa not provided)
    shiny::conditionalPanel(
      condition = "!output.authenticated",
      mod_database_login_ui(
        "login", allow_public = TRUE, allow_offline = allow_offline
      )
    ),

    # Main app interface (shown after authentication)
    shiny::conditionalPanel(
      condition = "output.authenticated",

      # Language toggle (top right)
      shiny::absolutePanel(
        top = 10,
        right = 20,
        fixed = TRUE,
        draggable = FALSE,
        style = "z-index: 1000;",
        shiny::radioButtons(
          inputId = "selected_language",
          label = NULL,
          choices = c("EN" = "en", "FR" = "fr"),
          selected = language,
          inline = TRUE
        )
      ),

      shiny::div(
        class = "container-fluid",

        # Title
        shiny::div(
          class = "taxo-header",
          shiny::h1(shiny::textOutput("app_title", inline = TRUE)),
          shiny::p(class = "taxo-subtitle", shiny::textOutput("app_subtitle", inline = TRUE)),
          shiny::uiOutput("doc_link", class = "taxo-doc-link")
        ),

        # Where the user stands
        shiny::uiOutput("step_bar"),

        # One body per step; only the current one is visible.
        shiny::tabsetPanel(
          id = "wizard",
          type = "hidden",

          shiny::tabPanelBody(
            "data",
            step_header("data"),
            shiny::fluidRow(
              shiny::column(width = 7, mod_data_input_ui("data_input"))
            )
          ),

          shiny::tabPanelBody(
            "names",
            step_header("names"),
            shiny::fluidRow(
              shiny::column(width = 5, mod_column_select_ui("column_select")),
              # What the selected column actually contains, before any run.
              # A wrong column costs a full matching pass to discover
              # otherwise.
              shiny::column(width = 7, mod_name_preview_ui("name_preview"))
            )
          ),

          shiny::tabPanelBody(
            "settings",
            step_header("settings"),
            shiny::uiOutput("stale_warning"),
            shiny::fluidRow(
              shiny::column(
                width = 6,
                shiny::div(
                  class = "taxo-card",
                  shiny::h4(
                    shiny::icon("sliders-h"), " ",
                    shiny::textOutput("settings_heading", inline = TRUE)
                  ),
                  shiny::numericInput(
                    inputId = "min_similarity",
                    label = shiny::textOutput("min_sim_label", inline = TRUE),
                    value = .default_min_similarity() * 100,
                    min = 0,
                    max = 100,
                    step = 5
                  ),
                  shiny::helpText(shiny::textOutput("min_sim_help", inline = TRUE)),
                  shiny::uiOutput("name_backbone_ui")
                )
              ),
              shiny::column(
                width = 6,
                # Everything the run is about to use, in one place, next to
                # the button that starts it.
                shiny::uiOutput("run_summary"),
                mod_auto_matching_ui("auto_match")
              )
            )
          ),

          shiny::tabPanelBody(
            "results",
            step_header("results"),
            mod_progress_tracker_ui("progress"),
            shiny::hr(),
            mod_name_review_ui("review")
          ),

          shiny::tabPanelBody(
            "export",
            step_header("export"),
            mod_results_export_ui("export"),
            shiny::hr(),
            # Equivalent R code for the matching, beside the results it
            # produced.
            mod_taxo_match_r_code_ui("r_code")
          ),

          shiny::tabPanelBody(
            "traits",
            step_header("traits"),
            mod_traits_enrichment_ui("traits")
          )
        ),

        # Back / Next
        shiny::div(
          class = "taxo-nav",
          shiny::actionButton(
            inputId = "wizard_back",
            label = shiny::textOutput("wizard_back_label", inline = TRUE),
            icon = shiny::icon("arrow-left"),
            class = "btn-default"
          ),
          shiny::uiOutput("wizard_hint", class = "taxo-nav-hint"),
          shiny::actionButton(
            inputId = "wizard_next",
            label = shiny::textOutput("wizard_next_label", inline = TRUE),
            icon = shiny::icon("arrow-right"),
            class = "btn-primary"
          )
        ),

        # Footer
        shiny::div(
          style = "text-align: center; color: #7f8c8d; padding: 20px;",
          shiny::p(
            shiny::icon("leaf"),
            shiny::textOutput("footer_text", inline = TRUE),
            style = "font-size: 14px;"
          )
        )
      )
    ) # End conditionalPanel for main app
  )

  # Server
  server <- function(input, output, session) {

    # Database authentication
    if (is.null(pool_taxa)) {
      # Use login module for authentication.
      #
      # `intro` matters because this app is also served standalone at a public
      # URL, where the login screen is the landing page: everything below sits
      # inside the authenticated panel and is invisible until someone gets in.
      # Without an intro the first (and possibly only) thing a visitor reads
      # is the module's generic header, which advertises forest plot data.
      login_output <- mod_database_login_server(
        "login",
        allow_public = TRUE,
        allow_offline = allow_offline,
        intro = list(
          title = "Taxonomic Name Standardization for Tropical African Plants",
          body = c(
            paste0(
              "This application performs two sequential tasks: (1) semi-automatically standardize ",
              "the nomenclature of tropical African plant taxon names, and (2) enrich the ",
              "standardized list with traits and attributes available in the database."
            ),
            paste0(
              "Your list is matched against the taxonomic backbone, synonyms are resolved to ",
              "accepted names, and the standardized result can be downloaded as Excel, CSV or RDS."
            )
          )
        )
      )

      pool_main_reactive <- login_output$pool_main
      pool_taxa_reactive <- login_output$pool_taxa
      authenticated_reactive <- login_output$authenticated
      is_offline_reactive <- login_output$is_offline

      # Sync language from login module to app language selector
      shiny::observe({
        lang <- login_output$language()
        shiny::req(lang)
        shiny::updateRadioButtons(session, "selected_language", selected = lang)
      })
    } else {
      # Pool provided, mark as authenticated
      pool_taxa_reactive <- shiny::reactive(pool_taxa)
      pool_main_reactive <- shiny::reactive(NULL)  # Not needed for taxonomic matching
      authenticated_reactive <- shiny::reactive(TRUE)
      is_offline_reactive <- shiny::reactive(FALSE)

      # Store in global env
      .db_env$pool_taxa <- pool_taxa
      # Note: Pool cleanup is handled by cleanup_connections() below
    }

    # On session end: locally, free connections and quit R when the browser
    # closes. When served (SSP Cloud / shiny-server) a single process handles
    # many sessions, so we must NOT cleanup global state or stop the app -
    # idle pools are reclaimed by the pool package's eviction instead.
    session$onSessionEnded(function() {
      if (.is_served()) {
        return(invisible(NULL))
      }
      # Clean up all connections and credentials
      tryCatch({
        cleanup_connections()
      }, error = function(e) {
        cli::cli_alert_warning("Failed to cleanup connections: {e$message}")
      })
      shiny::stopApp()
    })

    # Output for conditional panel (needs to be suspendable=FALSE)
    output$authenticated <- shiny::reactive({
      authenticated_reactive()
    })
    shiny::outputOptions(output, "authenticated", suspendWhenHidden = FALSE)

    # Cached backbone is loaded once for offline mode and passed down to
    # modules that would otherwise hit the DB (review, fuzzy suggestions).
    # In online mode this stays NULL — modules use their normal SQL paths.
    app_backbone <- shiny::reactive({
      if (isTRUE(is_offline_reactive())) {
        load_backbone_cache()
      } else {
        NULL
      }
    })

    # Create reactive translator (shiny.i18n recommended pattern)
    i18n <- shiny::reactive({
      selected <- input$selected_language
      if (length(selected) > 0 && selected %in% translator$get_languages()) {
        translator$set_translation_language(selected)
      }
      translator
    })

    # ------------------------------------------------------------------------
    # Static texts
    # ------------------------------------------------------------------------

    output$app_title <- shiny::renderText({
      i18n()$t("Taxonomic Name Standardization for Tropical African Plants")
    })

    # Says what the app does rather than restating the title: the two tasks,
    # in one sentence.
    output$app_subtitle <- shiny::renderText({
      i18n()$t(paste0(
        "This application performs two sequential tasks: (1) semi-automatically standardize ",
        "the nomenclature of tropical African plant taxon names, and (2) enrich the ",
        "standardized list with traits and attributes available in the database."
      ))
    })

    output$doc_link <- shiny::renderUI({
      shiny::tagList(
        shiny::icon("book"), " ",
        i18n()$t("Full documentation:"), " ",
        shiny::tags$a(
          # Straight to this app's own vignette rather than the site root, and
          # to the copy in the language the interface is already in - the two
          # exist as separate pkgdown articles.
          href = if (identical(input$selected_language %||% language, "en")) {
            "https://umr-amap.github.io/cafriplotsR/articles/taxonomic-app.html"
          } else {
            "https://umr-amap.github.io/cafriplotsR/articles/taxonomic-app-fr.html"
          },
          target = "_blank",
          rel = "noopener noreferrer",
          i18n()$t("Using the Taxonomic Name Standardization App")
        )
      )
    })

    output$footer_text <- shiny::renderText({
      paste(
        i18n()$t("Taxonomic Name Standardization Tool"),
        "|",
        i18n()$t("Powered by CafriplotsR package")
      )
    })

    # Title and help of every step, including the traits step even when it is
    # not offered: its body exists either way.
    all_steps <- .taxo_wizard_steps()
    for (sid in all_steps$id) {
      local({
        step_id <- sid
        output[[paste0("step_title_", step_id)]] <- shiny::renderText({
          i18n()$t(all_steps$title[all_steps$id == step_id])
        })
        output[[paste0("step_help_", step_id)]] <- shiny::renderText({
          i18n()$t(all_steps$help[all_steps$id == step_id])
        })
      })
    }

    output$wizard_back_label <- shiny::renderText(i18n()$t("Back"))
    output$wizard_next_label <- shiny::renderText(i18n()$t("Next"))

    output$settings_heading <- shiny::renderText(i18n()$t("Matching settings"))
    output$min_sim_label <- shiny::renderText({
      i18n()$t("Minimum similarity (%):")
    })
    output$min_sim_help <- shiny::renderText({
      i18n()$t("Minimum similarity percentage for fuzzy matching. Names with similarity below this threshold will not be matched. Higher values = more strict matching (fewer but more accurate matches).")
    })

    # ------------------------------------------------------------------------
    # Settings owned by the app
    # ------------------------------------------------------------------------
    # The threshold and the output backbone used to sit with the module that
    # uses them (threshold) or in the sidebar (backbone), and were easy to
    # miss. Both now live on the settings step, next to the Start button.

    min_similarity <- shiny::reactive(
      .taxo_threshold_from_percent(input$min_similarity)
    )
    name_backbone <- shiny::reactive(input$name_backbone %||% "internal")

    # Backbones this database offers as a source of names, code -> full name.
    # Empty when offline: without a connection there are no backbone links to
    # follow, whichever one was picked.
    name_backbone_choices <- shiny::reactive({
      shiny::req(authenticated_reactive())
      if (isTRUE(is_offline_reactive())) return(character(0))
      tryCatch({
        bb <- list_backbones(call.mydb.taxa(), name_sources_only = TRUE)
        if (is.null(bb) || nrow(bb) == 0) return(character(0))
        stats::setNames(bb$code, bb$name)
      }, error = function(e) {
        character(0)
      })
    })

    # Absent when this database offers no backbone beyond the internal one,
    # which leaves nothing to choose between.
    output$name_backbone_ui <- shiny::renderUI({
      choices <- name_backbone_choices()
      if (length(choices) == 0) return(NULL)

      shiny::tagList(
        shiny::selectInput(
          inputId  = "name_backbone",
          label    = i18n()$t("Names in the output"),
          choices  = c(
            stats::setNames("internal", i18n()$t("Internal backbone")),
            choices
          ),
          # Kept across a language switch, which re-renders the menu
          selected = shiny::isolate(input$name_backbone) %||% "internal"
        ),
        shiny::helpText(
          i18n()$t(paste0(
            "By default, names are standardized against the internal taxonomic backbone. ",
            "Choose another reference to have the standardized name replaced by that ",
            "reference's accepted name wherever the taxon is linked to it. Taxa absent from ",
            "the chosen reference keep their internal backbone name."
          ))
        ),
        shiny::uiOutput("name_backbone_citation")
      )
    })

    # What to cite once a reference other than the internal backbone is
    # chosen. The package states this on the console the first time a
    # backbone is read, which in a hosted app reaches the server log and
    # nobody else, so the app has to say it where the choice is made. Its own
    # output rather than part of the block above, so switching reference does
    # not rebuild - and reset - the menu.
    output$name_backbone_citation <- shiny::renderUI({
      chosen <- name_backbone()
      if (identical(chosen, "internal")) return(NULL)

      lang <- if (identical(input$selected_language %||% language, "fr")) {
        "fr"
      } else {
        "en"
      }
      ref <- tryCatch(
        backbone_reference(chosen, call.mydb.taxa(), language = lang),
        error = function(e) NULL
      )
      # a citation is a courtesy: it never blocks the choice it describes
      if (is.null(ref) || nrow(ref) == 0 || is.na(ref$citation[1])) {
        return(NULL)
      }

      shiny::div(
        class = "alert alert-info",
        style = "padding: 8px 10px; margin-top: 8px; font-size: 0.85em;",
        shiny::tags$strong(
          shiny::icon("quote-left"), " ",
          i18n()$t("Please cite this reference")
        ),
        shiny::tags$p(
          style = "margin: 6px 0 0 0;",
          ref$citation[1]
        ),
        if (!is.na(ref$homepage[1]) && nzchar(ref$homepage[1])) {
          shiny::tags$p(
            style = "margin: 6px 0 0 0;",
            shiny::tags$a(
              href = ref$homepage[1],
              target = "_blank",
              rel = "noopener noreferrer",
              ref$homepage[1]
            )
          )
        }
      )
    })

    # ------------------------------------------------------------------------
    # Modules
    # ------------------------------------------------------------------------

    rv <- shiny::reactiveValues(
      modules_initialized = FALSE,
      step = 1L,       # index of the step shown
      furthest = 1L,   # furthest step visited since the data last changed
      preload_done = FALSE
    )

    # Module return values, filled once the modules start. A plain
    # environment: the reactives read from it take their dependency from
    # rv$modules_initialized, which flips once everything is in place.
    mods <- new.env(parent = emptyenv())

    # Set by the matching module while a run is in progress
    matching_running <- shiny::reactiveVal(FALSE)

    # Only initialize modules after authentication (runs once)
    shiny::observe({
      shiny::req(authenticated_reactive() == TRUE)
      shiny::req(!rv$modules_initialized)  # Only run once

      cli::cli_alert_info("Initializing app modules...")

      mods$user_data <- mod_data_input_server(
        "data_input",
        provided_data = data,
        i18n = i18n
      )

      mods$column_info <- mod_column_select_server(
        "column_select",
        data = mods$user_data,
        initial_column = name_column,
        i18n = i18n
      )

      # Preview of the names the next run would look up. Fed by the same two
      # reactives as the matching module, so what it shows is what will run.
      mod_name_preview_server(
        "name_preview",
        data = shiny::reactive(mods$column_info()$data),
        column_name = shiny::reactive(mods$column_info()$column),
        i18n = i18n
      )

      # Use data from column_info (may be modified with combined column)
      mods$match_results <- mod_auto_matching_server(
        "auto_match",
        data = shiny::reactive(mods$column_info()$data),
        column_name = shiny::reactive(mods$column_info()$column),
        include_authors = shiny::reactive(mods$column_info()$include_authors),
        i18n = i18n,
        name_backbone = name_backbone,
        is_offline = is_offline_reactive,
        min_similarity = min_similarity,
        running = matching_running
      )

      # Equivalent R code for the automatic matching. Driven by the
      # auto-matching output, so it only appears once a run has completed and
      # always reflects the settings that run actually used.
      mod_taxo_match_r_code_server(
        "r_code",
        match_results = mods$match_results,
        column_info   = mods$column_info,
        name_backbone = name_backbone,
        is_offline    = is_offline_reactive,
        i18n          = i18n
      )

      # Manual review module — pass cached backbone for offline custom search
      mods$reviewed_results <- mod_name_review_server(
        "review",
        match_results = mods$match_results,
        mode = mode,
        max_suggestions = max_suggestions,
        # Starting point for the suggestions slider only; the same default the
        # threshold field starts from, so the two agree until the user moves
        # one of them.
        min_similarity = .default_min_similarity(),
        i18n = i18n,
        backbone = app_backbone
      )

      # Progress tracker (uses reviewed_results to include manual reviews)
      mod_progress_tracker_server(
        "progress",
        match_results = mods$reviewed_results,
        i18n = i18n
      )

      # Results export module (use reviewed results instead of just matched results)
      mod_results_export_server(
        "export",
        results = mods$reviewed_results,
        # Post-selection data: carries the `_input` renames applied to columns
        # that clash with the matching output, so the drop below matches.
        original_data = shiny::reactive(mods$column_info()$data),
        i18n = i18n,
        # So the export can say what the names have to be cited as
        name_backbone = name_backbone,
        language = shiny::reactive(input$selected_language %||% language)
      )

      mod_traits_enrichment_server(
        "traits",
        results = mods$reviewed_results,
        column_name = shiny::reactive(mods$column_info()$column),
        i18n = i18n
      )

      # New data: the names step has to be seen again before anything after
      # it. Data handed in from R skips the data step instead, since there is
      # nothing to load. Not ignoreInit: the data module may already hold
      # data handed in from R by the time this first looks, and ignoring that
      # first value would skip the jump. ignoreNULL covers the empty start.
      shiny::observeEvent(mods$user_data(), {
        if (!rv$preload_done && !is.null(data)) {
          rv$preload_done <- TRUE
          show_step(2L)
        } else {
          rv$furthest <- rv$step
        }
      })

      # A finished run moves on to its results. Only from the settings step:
      # anything else would yank a user who went back to look at something.
      # Before any run the reactive stops at req(), so this does not fire.
      shiny::observeEvent(mods$match_results(), {
        if (identical(rv$step, 3L)) go_to(4L)
      })

      rv$modules_initialized <- TRUE
      cli::cli_alert_success("All modules initialized successfully!")
    })

    # ------------------------------------------------------------------------
    # Navigation
    # ------------------------------------------------------------------------

    steps <- shiny::reactive({
      .taxo_wizard_steps(offline = isTRUE(is_offline_reactive()))
    })

    # Errors from req() inside a module reactive mean "not ready", which is
    # what the gates below need to know - not a reason to stop.
    safely <- function(r) tryCatch(r(), error = function(e) NULL)

    wizard_state <- shiny::reactive({
      shiny::req(rv$modules_initialized)

      d <- mods$user_data()
      has_data <- !is.null(d) && nrow(d) > 0

      ci <- if (has_data) safely(mods$column_info)
      names_ok <- !is.null(ci) && .taxo_n_names_to_match(ci$data, ci$column) > 0

      res <- if (names_ok) safely(mods$match_results)
      stale <- !is.null(res) && .taxo_results_stale(
        res$params,
        list(
          column = ci$column,
          include_authors = ci$include_authors,
          min_similarity = min_similarity(),
          name_backbone = name_backbone()
        )
      )

      list(
        has_data = has_data,
        names_ok = names_ok,
        results_ok = !is.null(res) && !stale,
        running = isTRUE(matching_running()),
        stale = stale
      )
    })

    reachable <- shiny::reactive({
      .taxo_wizard_reachable(wizard_state(), nrow(steps()))
    })

    show_step <- function(k) {
      rv$step <- k
      rv$furthest <- max(rv$furthest, k)
      shiny::updateTabsetPanel(session, "wizard", selected = steps()$id[k])
      shinyjs::runjs("window.scrollTo(0, 0);")
    }

    # Move to step k if the current state allows it
    go_to <- function(k) {
      k <- as.integer(k)
      if (length(k) != 1L || is.na(k) || k < 1L || k > nrow(steps())) return()
      if (k > reachable()) return()
      show_step(k)
    }

    shiny::observeEvent(input$wizard_next, {
      st <- wizard_state()
      sid <- steps()$id[rv$step]
      if (is.null(.taxo_wizard_next_block(sid, st))) go_to(rv$step + 1L)
    })

    shiny::observeEvent(input$wizard_back, {
      if (!isTRUE(matching_running())) go_to(rv$step - 1L)
    })

    shiny::observeEvent(input$wizard_goto, {
      k <- as.integer(input$wizard_goto)
      if (isTRUE(matching_running())) return()
      if (k <= min(rv$furthest, reachable())) go_to(k)
    })

    output$step_bar <- shiny::renderUI({
      st <- steps()
      labels <- vapply(st$label, function(l) i18n()$t(l), character(1),
                       USE.NAMES = FALSE)
      # While a run is going, the user stays on the settings step: leaving it
      # to change the data would discard the run's input mid-way.
      clickable <- if (isTRUE(wizard_state()$running)) {
        0L
      } else {
        min(rv$furthest, reachable())
      }
      .taxo_wizard_step_bar(labels, rv$step, clickable)
    })

    # Buttons follow the state: Next only when this step is done, Back unless
    # a run is in progress, no Next on the last step.
    shiny::observe({
      st <- wizard_state()
      k <- rv$step
      n <- nrow(steps())
      block <- .taxo_wizard_next_block(steps()$id[k], st)

      shinyjs::toggle("wizard_next", condition = k < n)
      shinyjs::toggleState("wizard_next", condition = is.null(block))
      shinyjs::toggleState("wizard_back", condition = k > 1L && !st$running)
      # Settings stay as they are while a run uses them
      shinyjs::toggleState("min_similarity", condition = !st$running)
      shinyjs::toggleState("name_backbone", condition = !st$running)
    })

    # Why Next is greyed out, or - on the review step - what moving on means
    output$wizard_hint <- shiny::renderUI({
      st <- wizard_state()
      sid <- steps()$id[rv$step]
      block <- .taxo_wizard_next_block(sid, st)

      if (!is.null(block)) {
        return(shiny::tagList(shiny::icon("info-circle"), " ", i18n()$t(block)))
      }

      if (identical(sid, "results")) {
        n_left <- safely(mods$reviewed_results)$stats$n_unmatched %||% 0L
        if (n_left > 0) {
          return(shiny::tagList(
            shiny::icon("info-circle"), " ",
            sprintf(
              i18n()$t("%d name(s) not reviewed: they will be exported without a match."),
              n_left
            )
          ))
        }
      }
      NULL
    })

    # Results computed with settings changed since: say so where the
    # settings are.
    output$stale_warning <- shiny::renderUI({
      if (!isTRUE(wizard_state()$stale)) return(NULL)
      shiny::div(
        class = "alert alert-warning",
        shiny::icon("exclamation-triangle"), " ",
        i18n()$t("The settings changed since the last run: start the matching again.")
      )
    })

    # What the run is about to use, read back in one place before Start.
    output$run_summary <- shiny::renderUI({
      shiny::req(rv$modules_initialized)
      ci <- safely(mods$column_info)
      shiny::req(ci)

      column_txt <- if (identical(ci$mode, "multiple")) {
        parts <- c(ci$genus_column, ci$species_column, ci$family_column)
        paste(parts[nzchar(parts)], collapse = " + ")
      } else {
        ci$column
      }

      chosen <- name_backbone()
      backbone_txt <- if (identical(chosen, "internal")) {
        i18n()$t("Internal backbone")
      } else {
        choices <- name_backbone_choices()
        names(choices)[choices == chosen][1] %||% chosen
      }

      row <- function(label, value) {
        shiny::tags$tr(shiny::tags$td(i18n()$t(label)), shiny::tags$td(shiny::strong(value)))
      }

      shiny::div(
        class = "taxo-card taxo-summary",
        shiny::h4(shiny::icon("clipboard-check"), " ", i18n()$t("Ready to run")),
        shiny::tags$table(
          class = "taxo-summary-table",
          row("Unique names to match:", format(
            .taxo_n_names_to_match(ci$data, ci$column), big.mark = " "
          )),
          row("Rows:", format(nrow(ci$data), big.mark = " ")),
          row("Name column:", column_txt),
          row("Author names:", if (isTRUE(ci$include_authors)) {
            i18n()$t("used for matching")
          } else {
            i18n()$t("ignored")
          }),
          row("Similarity threshold:", paste0(round(min_similarity() * 100), " %")),
          row("Names in the output:", backbone_txt)
        )
      )
    })
  }

  # Return Shiny app object
  shiny::shinyApp(ui, server)
}
