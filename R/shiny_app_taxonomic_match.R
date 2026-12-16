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
#' @param project_dir Optional character, folder where projects are saved when
#'   the app runs locally. Default: a folder under
#'   `tools::R_user_dir("CafriplotsR", "data")`. Ignored when the app is
#'   served, where projects are only kept for the session and downloaded.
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
  pool_taxa = NULL,
  project_dir = NULL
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

        /* Which project the work is saved in, above the step bar */
        .taxo-project-bar {
          display: flex; align-items: center; flex-wrap: wrap; gap: 10px;
          padding: 8px 12px; margin-bottom: 14px; border-radius: 5px;
          background: #f4f9fd; border: 1px solid #d6e4f0;
        }
        .taxo-project-none { background: #f8f9fa; border-color: #e3e7eb; color: #7f8c8d; }
        .taxo-project-saved { color: #2c7a3f; font-size: 0.9em; }
        .taxo-project-unsaved { color: #856404; font-size: 0.9em; }
        .taxo-project-bar .btn { margin-left: auto; }

        .taxo-project-row {
          display: flex; align-items: center; gap: 8px; padding: 8px 0;
          border-bottom: 1px solid #e3e7eb;
        }
        .taxo-project-row:last-child { border-bottom: none; }
        .taxo-project-info { flex: 1; min-width: 0; }
        .taxo-project-info .taxo-project-name {
          font-weight: 600; overflow: hidden; text-overflow: ellipsis; white-space: nowrap;
        }
        .taxo-project-info small { color: #7f8c8d; }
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

        # Which project the work is saved in
        shiny::uiOutput("project_bar"),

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
              shiny::column(width = 7, mod_data_input_ui("data_input")),
              # The other way in: work saved earlier
              shiny::column(
                width = 5,
                shiny::div(
                  class = "taxo-card",
                  shiny::h4(
                    shiny::icon("folder-open"), " ",
                    shiny::textOutput("project_panel_title", inline = TRUE)
                  ),
                  shiny::uiOutput("project_list_ui"),
                  shiny::fileInput(
                    inputId = "project_upload",
                    label = shiny::textOutput("project_upload_label", inline = TRUE),
                    accept = paste0(".", .taxo_project_ext)
                  ),
                  shiny::helpText(shiny::textOutput("project_panel_help", inline = TRUE))
                )
              )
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
    # The menu only exists once the settings step has been shown; until then a
    # reopened project's choice stands in for it. Offline there is nothing but
    # the internal backbone, whatever a project asked for.
    backbone_pref <- shiny::reactiveVal("internal")
    name_backbone <- shiny::reactive({
      if (isTRUE(is_offline_reactive())) return("internal")
      input$name_backbone %||% backbone_pref()
    })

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
          selected = shiny::isolate(input$name_backbone) %||%
            shiny::isolate(backbone_pref())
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

    # What a reopened project hands to each module (see open_project()), and
    # where the loaded names came from (file name or label)
    restore_data <- shiny::reactiveVal(NULL)
    restore_columns <- shiny::reactiveVal(NULL)
    restore_results <- shiny::reactiveVal(NULL)
    restore_decisions <- shiny::reactiveVal(NULL)
    data_source <- shiny::reactiveVal(NULL)

    # The project the work is saved in. `restoring` is TRUE between opening a
    # project and every module having taken its part back; nothing is saved
    # in between, so half-restored settings never overwrite the saved ones.
    proj <- shiny::reactiveValues(
      path = NULL,
      name = NULL,
      restoring = FALSE,
      restore_started = NULL,
      pending_step = NULL,
      expected_settings = NULL,
      last_change = NULL,
      last_download = NULL,
      list_tick = 0L
    )
    # Bookkeeping that nothing needs to react to
    project_mem <- new.env(parent = emptyenv())

    # Only initialize modules after authentication (runs once)
    shiny::observe({
      shiny::req(authenticated_reactive() == TRUE)
      shiny::req(!rv$modules_initialized)  # Only run once

      cli::cli_alert_info("Initializing app modules...")

      mods$user_data <- mod_data_input_server(
        "data_input",
        provided_data = data,
        i18n = i18n,
        restore = restore_data,
        source_name = data_source
      )

      mods$column_info <- mod_column_select_server(
        "column_select",
        data = mods$user_data,
        initial_column = name_column,
        i18n = i18n,
        restore = restore_columns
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
        running = matching_running,
        restore = restore_results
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
        backbone = app_backbone,
        restore = restore_decisions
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
        df <- mods$user_data()

        # The names of a project being reopened: its own restore takes the
        # user to the right step.
        if (!is.null(project_mem$restored_df) &&
            identical(df, project_mem$restored_df)) {
          project_mem$restored_df <- NULL
          return(invisible(NULL))
        }

        # New names: the project that was open stays as it was saved, and the
        # next run starts another one.
        proj$path <- NULL
        proj$name <- NULL
        restore_columns(NULL)

        if (!rv$preload_done && !is.null(data)) {
          rv$preload_done <- TRUE
          show_step(2L)
        } else {
          rv$furthest <- rv$step
        }
      })

      # -- Saving as the work goes ---------------------------------------------

      shiny::observeEvent(mods$match_results(), {
        if (is.null(proj$path) || isTRUE(proj$restoring)) return(invisible(NULL))
        res <- mods$match_results()
        project_put("match_results", list(
          data = res$data, stats = res$stats, params = res$params
        ))
        # A finished run leaves nothing to resume
        project_drop("checkpoint")
        project_mem$checkpoint_mtime <- NULL
        project_meta(list(
          n_names = res$stats$total_names,
          n_unmatched = length(res$unmatched)
        ))
      })

      shiny::observeEvent(mods$reviewed_results(), {
        if (is.null(proj$path) || isTRUE(proj$restoring)) return(invisible(NULL))
        rr <- mods$reviewed_results()
        if (identical(rr$decisions, project_mem$saved_decisions)) return(invisible(NULL))
        if (project_put("review_decisions", rr$decisions)) {
          project_mem$saved_decisions <- rr$decisions
        }
        project_meta(list(
          n_reviewed = rr$stats$n_reviewed,
          n_unmatched = rr$stats$n_unmatched
        ))
      })

      # Registered after the matching module's own handler, which stops the
      # run and has it write its checkpoint: this then keeps that checkpoint
      # in the project, so the run resumes from there next time.
      session$onSessionEnded(function() {
        shiny::isolate({
          if (!is.null(proj$path) && isTRUE(matching_running())) {
            tryCatch(save_checkpoint(), error = function(e) NULL)
          }
        })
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

    # ------------------------------------------------------------------------
    # Projects
    # ------------------------------------------------------------------------
    # Locally the project file is written as the work goes, in a folder that
    # outlives the session, and listed on the next launch. Served, the file
    # lives in a folder of this session only, removed when it ends: the
    # server is shared and wiped on every redeploy, so the copy the user
    # downloads is the only one.

    served <- .is_served()
    projects_folder <- if (served) {
      file.path(tempdir(), paste0("taxo_projects_", session$token))
    } else {
      project_dir %||% .taxo_project_dir()
    }
    if (!dir.exists(projects_folder)) {
      dir.create(projects_folder, recursive = TRUE, showWarnings = FALSE)
    }
    if (served) {
      session$onSessionEnded(function() {
        unlink(projects_folder, recursive = TRUE)
      })
    }

    project_error <- function(e) {
      message("Project not saved: ", conditionMessage(e))
      shiny::showNotification(
        paste(shiny::isolate(i18n())$t("The project could not be saved:"),
              conditionMessage(e)),
        type = "error", duration = 8
      )
      FALSE
    }

    # Write to the open project, if any. TRUE when written.
    project_put <- function(key, value) {
      path <- shiny::isolate(proj$path)
      if (is.null(path)) return(FALSE)
      ok <- tryCatch({
        .taxo_project_put(path, key, value)
        TRUE
      }, error = project_error)
      if (ok) proj$last_change <- Sys.time()
      ok
    }
    project_drop <- function(key) {
      path <- shiny::isolate(proj$path)
      if (is.null(path)) return(FALSE)
      tryCatch({
        .taxo_project_drop(path, key)
        TRUE
      }, error = project_error)
    }
    project_meta <- function(values) {
      path <- shiny::isolate(proj$path)
      if (is.null(path)) return(FALSE)
      tryCatch({
        .taxo_project_meta_set(path, values)
        TRUE
      }, error = project_error)
    }

    # Everything a run depends on that the user sets, in the form saved
    settings_now <- shiny::reactive({
      shiny::req(rv$modules_initialized)
      ci <- safely(mods$column_info)
      shiny::req(ci)
      list(
        mode = ci$mode,
        column = ci$column,
        genus_column = ci$genus_column,
        species_column = ci$species_column,
        family_column = ci$family_column,
        include_authors = isTRUE(ci$include_authors),
        min_similarity = min_similarity(),
        name_backbone = name_backbone()
      )
    })
    settings_settled <- shiny::debounce(settings_now, 1000)

    shiny::observe({
      s <- settings_settled()
      shiny::req(proj$path, !isTRUE(proj$restoring))
      if (identical(s, project_mem$saved_settings)) return(invisible(NULL))
      if (project_put("settings", s)) project_mem$saved_settings <- s
    })

    shiny::observe({
      shiny::req(proj$path, !isTRUE(proj$restoring))
      project_meta(list(step = rv$step, furthest = rv$furthest))
    })

    # -- The checkpoint of a run in progress -----------------------------------
    # The matching worker writes it every few names to a file of this R
    # session. Copied into the project now and then, so that it survives a
    # restart of R, a closed tab or - served - the end of the session.

    checkpoint_file_now <- function() {
      ci <- safely(mods$column_info)
      if (is.null(ci) || !isTRUE(ci$column %in% names(ci$data))) return(NULL)
      .checkpoint_path(.compute_input_hash(unique(ci$data[[ci$column]])))
    }

    save_checkpoint <- function() {
      f <- checkpoint_file_now()
      if (is.null(f) || !file.exists(f)) return(FALSE)
      mtime <- file.mtime(f)
      if (identical(mtime, project_mem$checkpoint_mtime)) return(FALSE)
      chk <- tryCatch(readRDS(f), error = function(e) NULL)
      if (is.null(chk)) return(FALSE)
      if (project_put("checkpoint", chk)) project_mem$checkpoint_mtime <- mtime
      TRUE
    }

    shiny::observe({
      shiny::req(isTRUE(matching_running()), proj$path)
      shiny::invalidateLater(20000)
      shiny::isolate(save_checkpoint())
    })

    # A run starting is the moment the work becomes worth keeping: the project
    # is created then, with the names and the settings it runs on. A run
    # ending keeps the checkpoint it may have left (cancelled, failed).
    shiny::observeEvent(matching_running(), {
      if (isTRUE(matching_running())) {
        if (is.null(proj$path) && !isTRUE(proj$restoring)) create_project()
      } else if (!is.null(proj$path)) {
        save_checkpoint()
      }
    }, ignoreInit = TRUE)

    create_project <- function() {
      df <- mods$user_data()
      if (is.null(df)) return(invisible(NULL))
      source <- data_source() %||% NA_character_
      name <- .taxo_project_default_name(source)
      path <- .taxo_project_path(projects_folder, name)

      ok <- tryCatch({
        .taxo_project_create(path, name, source)
        .taxo_project_put(path, "input_data", df)
        TRUE
      }, error = project_error)
      if (!ok) return(invisible(NULL))

      proj$path <- path
      proj$name <- name
      proj$last_change <- Sys.time()
      proj$last_download <- NULL
      proj$list_tick <- proj$list_tick + 1L
      project_mem$saved_decisions <- NULL
      project_mem$checkpoint_mtime <- NULL

      s <- safely(settings_now)
      if (!is.null(s) && project_put("settings", s)) project_mem$saved_settings <- s
      ci <- safely(mods$column_info)
      project_meta(list(
        step = rv$step,
        furthest = rv$furthest,
        n_names = if (!is.null(ci)) .taxo_n_names_to_match(ci$data, ci$column)
      ))
      invisible(path)
    }

    # -- Reopening -------------------------------------------------------------

    open_project <- function(path) {
      tr <- shiny::isolate(i18n())
      if (isTRUE(matching_running())) {
        shiny::showNotification(
          tr$t("Wait for the matching to finish before opening another project."),
          type = "warning"
        )
        return(invisible(NULL))
      }
      if (!.taxo_is_project_file(path)) {
        shiny::showNotification(
          tr$t("This file is not a project of this app, or it was saved by a newer version of the package."),
          type = "error", duration = 8
        )
        return(invisible(NULL))
      }
      p <- tryCatch(.taxo_project_read(path), error = function(e) NULL)
      if (is.null(p) || is.null(p$input_data) || nrow(p$input_data) == 0) {
        shiny::showNotification(tr$t("This project holds no names."), type = "error")
        return(invisible(NULL))
      }

      s <- p$settings
      if (!is.null(s) && isTRUE(is_offline_reactive())) s$name_backbone <- "internal"

      n_steps <- nrow(steps())
      as_step <- function(x, default) {
        x <- suppressWarnings(as.integer(x %||% NA))
        if (is.na(x)) default else max(1L, min(x, n_steps))
      }
      target <- as_step(p$meta$step, 2L)
      # Without results - or with results from settings changed since -
      # nothing past the settings step can be shown
      if (is.null(p$match_results) ||
          .taxo_results_stale(p$match_results$params, s)) {
        target <- min(target, 3L)
      }
      target <- max(target, 2L)

      proj$path <- path
      proj$name <- p$meta$name %||% tools::file_path_sans_ext(basename(path))
      proj$restoring <- TRUE
      proj$restore_started <- Sys.time()
      proj$pending_step <- target
      proj$expected_settings <- s
      proj$last_change <- NULL
      proj$last_download <- NULL

      project_mem$restored_df <- p$input_data
      project_mem$saved_settings <- p$settings
      project_mem$saved_decisions <- p$review_decisions
      project_mem$checkpoint_mtime <- NULL

      # An interrupted run: put its checkpoint where the matching looks for
      # one, so that Start offers to resume it.
      chk <- p$checkpoint
      if (!is.null(chk$input_hash)) {
        tryCatch(saveRDS(chk, .checkpoint_path(chk$input_hash)),
                 error = function(e) NULL)
      }

      if (!is.null(s$min_similarity)) {
        shiny::updateNumericInput(session, "min_similarity",
                                  value = round(s$min_similarity * 100, 2))
      }
      backbone_pref(s$name_backbone %||% "internal")
      shiny::updateSelectInput(session, "name_backbone", selected = backbone_pref())

      stamp <- Sys.time()
      restore_columns(s)
      restore_results(list(results = p$match_results, stamp = stamp))
      restore_decisions(list(
        decisions = p$review_decisions %||% list(),
        params = p$match_results$params,
        stamp = stamp
      ))
      restore_data(list(data = p$input_data, label = p$source_name, stamp = stamp))

      rv$furthest <- as_step(p$meta$furthest, target)
      shiny::showNotification(
        paste(tr$t("Project opened:"), proj$name),
        type = "message", duration = 4
      )
      invisible(path)
    }

    # Once every module has its part back - the settings as saved, and the
    # step the project was left at reachable - go to that step and start
    # saving again. A project that cannot be restored in full is opened as
    # far as it goes rather than left hanging.
    shiny::observe({
      shiny::req(isTRUE(proj$restoring))
      shiny::invalidateLater(400)

      target <- proj$pending_step
      r <- safely(reachable) %||% 1L
      settled <- .taxo_settings_restored(proj$expected_settings, safely(settings_now))
      waited <- as.numeric(difftime(Sys.time(), proj$restore_started, units = "secs"))

      if ((r >= target && settled) || waited > 15) {
        complete <- r >= target && settled
        proj$restoring <- FALSE
        proj$pending_step <- NULL
        # From now on the controls follow the user's own choices
        restore_columns(NULL)
        if (complete) {
          project_mem$saved_settings <- safely(settings_now)
        } else {
          shiny::showNotification(
            i18n()$t("Part of the project could not be restored. Check the settings and run the matching again if needed."),
            type = "warning", duration = 10
          )
        }
        show_step(min(target, r))
      }
    })

    # -- Project bar -----------------------------------------------------------

    output$project_bar <- shiny::renderUI({
      shiny::req(rv$modules_initialized)

      if (is.null(proj$path)) {
        return(shiny::div(
          class = "taxo-project-bar taxo-project-none",
          shiny::icon("folder"), " ",
          i18n()$t("No project yet: one is created when you start the matching, so the work can be picked up later.")
        ))
      }

      unsaved <- served && !is.null(proj$last_change) &&
        (is.null(proj$last_download) || proj$last_change > proj$last_download)

      shiny::div(
        class = "taxo-project-bar",
        shiny::icon("folder-open"),
        shiny::span(i18n()$t("Project:"), shiny::strong(proj$name)),
        if (!served) {
          shiny::span(
            class = "taxo-project-saved",
            shiny::icon("check"), " ",
            i18n()$t("saved automatically on this computer")
          )
        },
        if (unsaved) {
          shiny::span(
            class = "taxo-project-unsaved",
            shiny::icon("exclamation-triangle"), " ",
            i18n()$t("Changes not downloaded yet: this server does not keep projects.")
          )
        },
        shiny::downloadButton(
          "project_download",
          label = if (served) {
            i18n()$t("Download project")
          } else {
            i18n()$t("Download a copy")
          },
          class = if (unsaved) "btn-warning btn-sm" else "btn-default btn-sm"
        )
      )
    })

    output$project_download <- shiny::downloadHandler(
      filename = function() {
        basename(shiny::isolate(proj$path) %||% paste0("project.", .taxo_project_ext))
      },
      content = function(file) {
        path <- shiny::isolate(proj$path)
        shiny::req(path)
        file.copy(path, file, overwrite = TRUE)
        proj$last_download <- Sys.time()
      }
    )

    # -- Continue a project (data step) ----------------------------------------

    output$project_panel_title <- shiny::renderText(i18n()$t("Continue a project"))
    output$project_upload_label <- shiny::renderText(i18n()$t("Open a project file (.cafritaxo)"))
    output$project_panel_help <- shiny::renderText({
      if (served) {
        i18n()$t("Projects are not kept on this server. Download yours from the bar at the top of the page, then open it here to carry on.")
      } else {
        i18n()$t("Projects are saved on this computer as you work. A project file downloaded elsewhere can also be opened here.")
      }
    })

    projects_list <- shiny::reactive({
      proj$list_tick
      if (served) return(NULL)
      .taxo_list_projects(projects_folder)
    })

    output$project_list_ui <- shiny::renderUI({
      if (served) return(NULL)
      pl <- projects_list()
      if (is.null(pl) || nrow(pl) == 0) {
        return(shiny::p(class = "text-muted", i18n()$t("No saved project yet.")))
      }
      pl <- utils::head(pl, 8)
      js_value <- function(x) jsonlite::toJSON(x, auto_unbox = TRUE)

      shiny::div(
        style = "margin-bottom: 12px;",
        lapply(seq_len(nrow(pl)), function(i) {
          row <- pl[i, ]
          is_open <- identical(row$path, proj$path)
          details <- c(
            row$updated_at,
            if (!is.na(row$n_names)) sprintf(i18n()$t("%d names"), row$n_names),
            if (!is.na(row$n_unmatched) && row$n_unmatched > 0) {
              sprintf(i18n()$t("%d left to review"), row$n_unmatched)
            }
          )
          shiny::div(
            class = "taxo-project-row",
            shiny::div(
              class = "taxo-project-info",
              shiny::div(class = "taxo-project-name", title = row$path, row$name),
              shiny::tags$small(paste(stats::na.omit(details), collapse = " · "))
            ),
            if (is_open) {
              shiny::tags$span(class = "label label-info", i18n()$t("open"))
            } else {
              shiny::tagList(
                shiny::tags$button(
                  type = "button", class = "btn btn-primary btn-xs",
                  onclick = sprintf(
                    "Shiny.setInputValue('project_open', %s, {priority: 'event'})",
                    js_value(row$path)
                  ),
                  i18n()$t("Open")
                ),
                shiny::tags$button(
                  type = "button", class = "btn btn-default btn-xs",
                  title = i18n()$t("Delete"),
                  onclick = sprintf(
                    "Shiny.setInputValue('project_delete', %s, {priority: 'event'})",
                    js_value(row$path)
                  ),
                  shiny::icon("trash")
                )
              )
            }
          )
        })
      )
    })

    # Paths arrive from the browser: only ever act on one from the list
    listed_path <- function(path) {
      pl <- projects_list()
      if (is.null(pl) || is.null(path) || !path %in% pl$path) return(NULL)
      path
    }

    shiny::observeEvent(input$project_open, {
      path <- listed_path(input$project_open)
      if (!is.null(path)) open_project(path)
    })

    shiny::observeEvent(input$project_delete, {
      path <- listed_path(input$project_delete)
      shiny::req(path, !identical(path, proj$path))
      project_mem$pending_delete <- path
      shiny::showModal(shiny::modalDialog(
        title = i18n()$t("Delete this project?"),
        shiny::p(shiny::strong(basename(path))),
        shiny::p(i18n()$t("The file is removed from this computer. This cannot be undone.")),
        footer = shiny::tagList(
          shiny::modalButton(i18n()$t("Cancel")),
          shiny::actionButton("project_delete_confirm", i18n()$t("Delete"),
                              class = "btn-danger")
        ),
        easyClose = TRUE
      ))
    })

    shiny::observeEvent(input$project_delete_confirm, {
      shiny::removeModal()
      path <- listed_path(project_mem$pending_delete)
      project_mem$pending_delete <- NULL
      shiny::req(path, !identical(path, proj$path))
      unlink(path)
      proj$list_tick <- proj$list_tick + 1L
    })

    shiny::observeEvent(input$project_upload, {
      f <- input$project_upload
      shiny::req(f$datapath)
      if (!.taxo_is_project_file(f$datapath)) {
        shiny::showNotification(
          i18n()$t("This file is not a project of this app, or it was saved by a newer version of the package."),
          type = "error", duration = 8
        )
        return(invisible(NULL))
      }
      meta <- .taxo_project_meta(f$datapath)
      dest <- .taxo_project_path(
        projects_folder,
        meta$name %||% tools::file_path_sans_ext(f$name)
      )
      if (!isTRUE(file.copy(f$datapath, dest))) {
        shiny::showNotification(
          i18n()$t("The project file could not be copied."),
          type = "error"
        )
        return(invisible(NULL))
      }
      proj$list_tick <- proj$list_tick + 1L
      open_project(dest)
    })
  }

  # Return Shiny app object
  shiny::shinyApp(ui, server)
}
