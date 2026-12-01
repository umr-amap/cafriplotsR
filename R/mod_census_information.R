# Census Information Collection Module
#
# Module for collecting census information for permanent plots after metadata import

#' Census Information Module - UI
#'
#' @param id Module namespace ID
#' @param i18n Translator object from shiny.i18n
#' @keywords internal
#' @export
mod_census_information_ui <- function(id, i18n) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::h3(
      shiny::icon("clipboard-list"),
      i18n$t("Optional: Add Census Information"),
      style = "color: #495057; margin-bottom: 20px;"
    ),

    shiny::p(
      i18n$t("If your plots are permanent (tagged stems that will be recensused), you can add census information now."),
      style = "color: #6c757d; font-size: 16px; margin-bottom: 30px;"
    ),

    # Ask if plots are permanent
    shiny::div(
      class = "card",
      style = "padding: 20px; background-color: #f8f9fa; margin-bottom: 30px;",
      shiny::radioButtons(
        ns("are_plots_permanent"),
        shiny::strong(i18n$t("Are these plots permanent?")),
        choices = setNames(
          c("yes", "no"),
          c(i18n$t("Yes - stems are tagged and will be recensused"),
            i18n$t("No - temporary plots or non-tagged stems"))
        ),
        selected = character(0)
      )
    ),

    # Conditional census information form
    shiny::conditionalPanel(
      condition = sprintf("input['%s'] == 'yes'", ns("are_plots_permanent")),

      shiny::div(
        class = "alert alert-info",
        shiny::icon("info-circle"),
        " ",
        i18n$t("Census information will be added as subplot features. This helps track measurements across time.")
      ),

      shiny::hr(),

      shiny::h4(i18n$t("Census Details"), style = "margin-bottom: 20px;"),

      shiny::checkboxInput(
        ns("use_plot_dates"),
        i18n$t("Use the date of each plot, from its metadata (the date below is then only used for plots without one)"),
        value = TRUE,
        width = "100%"
      ),

      shiny::fluidRow(
        shiny::column(
          3,
          shiny::numericInput(
            ns("census_number"),
            i18n$t("Census Number"),
            value = 1,
            min = 1,
            step = 1
          )
        ),
        shiny::column(
          3,
          shiny::numericInput(
            ns("census_year"),
            i18n$t("Year *"),
            value = as.integer(format(Sys.Date(), "%Y")),
            min = 1900,
            max = 2100,
            step = 1
          )
        ),
        shiny::column(
          3,
          shiny::numericInput(
            ns("census_month"),
            i18n$t("Month"),
            value = NA,
            min = 1,
            max = 12,
            step = 1
          )
        ),
        shiny::column(
          3,
          shiny::numericInput(
            ns("census_day"),
            i18n$t("Day"),
            value = NA,
            min = 1,
            max = 31,
            step = 1
          )
        )
      ),

      shiny::hr(),

      shiny::h4(i18n$t("People Information from Metadata"), style = "margin-bottom: 20px;"),

      # Show all table_colnam features from uploaded metadata (read-only)
      shiny::uiOutput(ns("people_features_display")),

      shiny::hr(),

      # Preview census data
      shiny::h4(i18n$t("Census Data Preview"), style = "margin-bottom: 20px;"),

      shiny::uiOutput(ns("census_preview")),

      shiny::hr(),

      # Add census button
      shiny::div(
        style = "text-align: center; margin-top: 30px;",
        shiny::actionButton(
          ns("add_census"),
          shiny::tagList(shiny::icon("save"), paste0(" ", i18n$t("Add Census Information"))),
          class = "btn-primary btn-lg"
        )
      )
    ),

    # Result message
    shiny::uiOutput(ns("result_message"))
  )
}


#' Census Information Module - Server
#'
#' @param id Module namespace ID
#' @param imported_plots Reactive containing the imported plot data with plot_name and id_liste_plots
#' @param con Reactive containing database connection pool
#' @param i18n Reactive returning translator object from shiny.i18n
#' @return Reactive containing census addition result
#' @keywords internal
#' @export
mod_census_information_server <- function(id, imported_plots, con, i18n) {
  shiny::moduleServer(id, function(input, output, session) {

    # Store census addition result
    census_result <- shiny::reactiveVal(NULL)

    # Query people features that were just imported for these plots
    people_features_in_database <- shiny::reactive({
      shiny::req(imported_plots(), con())

      plots <- imported_plots()

      tryCatch({
        plot_ids <- plots$id_liste_plots

        cli::cli_alert_info("Querying subplot features for plot IDs: {paste(plot_ids, collapse=', ')}")

        subplot_results <- query_plot_features(plot_ids = plot_ids, con = con())

        # Check if we have subplot data
        if (is.null(subplot_results) || is.null(subplot_results$features_raw)) {
          cli::cli_alert_warning("No subplot data returned")
          return(NULL)
        }

        all_subplots <- subplot_results$features_raw

        cli::cli_alert_info("Total subplots returned: {nrow(all_subplots)}")

        # Filter for people features (valuetype == "table_colnam")
        people_features <- all_subplots[all_subplots$valuetype == "table_colnam", ]

        cli::cli_alert_info("Found {nrow(people_features)} people feature records")

        # Debug: show sample of people_features
        if (nrow(people_features) > 0) {
          print("****************people_features sample*****************")
          print(people_features[1:min(3, nrow(people_features)), c("type", "typevalue", "valuetype", "id_table_liste_plots")])
        }

        if (nrow(people_features) == 0) {
          return(NULL)
        }

        # The typevalue column contains the id_table_colnam
        # Get the colnam values for display
        people_ids <- unique(people_features$typevalue[!is.na(people_features$typevalue)])

        if (length(people_ids) == 0) {
          return(NULL)
        }

        # Query table_colnam to get names
        people_query <- sprintf("SELECT id_table_colnam, colnam FROM table_colnam WHERE id_table_colnam IN (%s)",
                               paste(people_ids, collapse = ", "))
        people_names <- DBI::dbGetQuery(con(), people_query)

        # Merge names back to people_features
        people_features$full_name <- people_names$colnam[match(people_features$typevalue, people_names$id_table_colnam)]

        # Group by feature type for display
        features_by_type <- split(people_features, people_features$type)

        # Build summary for display
        features_summary <- list()
        for (feat_type in names(features_by_type)) {
          names_list <- unique(features_by_type[[feat_type]]$full_name)
          names_list <- names_list[!is.na(names_list) & trimws(names_list) != ""]
          if (length(names_list) > 0) {
            features_summary[[feat_type]] <- names_list
          }
        }

        if (length(features_summary) == 0) {
          return(NULL)
        }

        # Also return the raw data for copying to census
        return(list(
          summary = features_summary,
          raw_data = people_features
        ))

      }, error = function(e) {
        cli::cli_alert_warning("Could not query people features from database: {e$message}")
        return(NULL)
      })
    })

    # Display all table_colnam features from database (read-only)
    output$people_features_display <- shiny::renderUI({
      features_result <- people_features_in_database()

      if (is.null(features_result)) {
        return(
          shiny::div(
            class = "alert alert-secondary",
            shiny::icon("info-circle"),
            " ",
            i18n()$t("No people information found in uploaded metadata.")
          )
        )
      }

      features_data <- features_result$summary

      # Build display
      shiny::div(
        class = "alert alert-success",
        style = "margin-bottom: 20px;",
        shiny::strong(i18n()$t("The following people information from your metadata will be added to the census:")),
        shiny::tags$ul(
          style = "margin-top: 10px; margin-bottom: 0;",
          lapply(names(features_data), function(col) {
            label <- switch(col,
              "team_leader" = i18n()$t("Team Leader"),
              "principal_investigator" = i18n()$t("Principal Investigator"),
              "data_manager" = i18n()$t("Data Manager"),
              "additional_people" = i18n()$t("Additional People"),
              col  # Use column name as fallback
            )
            shiny::tags$li(
              shiny::strong(paste0(label, ": ")),
              paste(features_data[[col]], collapse = ", ")
            )
          })
        ),
        shiny::div(
          style = "margin-top: 10px; font-size: 13px; color: #155724;",
          shiny::icon("check-circle"),
          " ",
          i18n()$t("These values will be automatically added from your uploaded data.")
        )
      )
    })

    # Dates of the imported plots, as stored with their metadata
    plot_dates <- shiny::reactive({
      shiny::req(imported_plots(), con())
      tryCatch(
        DBI::dbGetQuery(con(), glue::glue_sql(
          "SELECT id_liste_plots, date_y, date_m, date_d
             FROM data_liste_plots
            WHERE id_liste_plots IN ({ids*})",
          ids = as.integer(imported_plots()$id_liste_plots), .con = con()
        )),
        error = function(e) {
          cli::cli_alert_warning("Could not read the plot dates: {e$message}")
          NULL
        }
      )
    })

    # Censuses to record, one row per plot
    census_rows <- shiny::reactive({
      shiny::req(imported_plots(), input$census_number)
      .resolve_census_dates(
        imported_plots(), plot_dates(), input$census_number,
        input$census_year, input$census_month, input$census_day,
        use_plot_dates = isTRUE(input$use_plot_dates)
      )
    })

    # Preview census data
    output$census_preview <- shiny::renderUI({
      shiny::req(imported_plots(), input$census_number)

      plots <- imported_plots()

      # Show preview
      shiny::tagList(
        shiny::p(
          sprintf(i18n()$t("Census information will be added for %d plot(s)"), nrow(plots)),
          style = "color: #6c757d;"
        ),
        DT::DTOutput(session$ns("census_preview_table"))
      )
    })

    output$census_preview_table <- DT::renderDT({
      census_data <- census_rows()
      census_data$id_liste_plots <- NULL

      DT::datatable(
        census_data,
        options = list(
          paging = FALSE,
          scrollX = TRUE,
          scrollY = "300px",
          scrollCollapse = TRUE,
          dom = 't'
        ),
        rownames = FALSE,
        class = "display cell-border stripe"
      )
    })

    # Add census information
    shiny::observeEvent(input$add_census, {
      shiny::req(imported_plots(), con())

      # Without the plot dates, one date would be given to every plot
      if (isTRUE(input$use_plot_dates) && is.null(plot_dates())) {
        shiny::showNotification(
          i18n()$t("The dates of the plots could not be read. Untick their use to enter one date for all plots."),
          type = "error",
          duration = 10
        )
        return()
      }

      # Validate required fields
      if (anyNA(census_rows()$year)) {
        shiny::showNotification(
          i18n()$t("Year is required"),
          type = "error",
          duration = 5
        )
        return()
      }

      shiny::withProgress({
        shiny::setProgress(0.3, message = i18n()$t("Adding census information..."))

        plots <- imported_plots()

        people <- NULL
        people_features_result <- people_features_in_database()
        if (!is.null(people_features_result)) {
          people <- people_features_result$raw_data
          types <- subplot_list(con())
          people$id_type_sub_plot <- types$id_subplotype[match(people$type, types$type)]
        }

        result <- tryCatch({
          saved <- .save_plot_censuses(census_rows(), people, con())

          msg <- sprintf(
            i18n()$t("Census recorded for %d plot(s): %d created, %d date(s) updated, %d already complete. %d people added."),
            nrow(plots), saved$n_created, saved$n_updated, saved$n_unchanged,
            saved$n_people
          )
          cli::cli_alert_success(msg)

          list(success = TRUE, message = msg)

        }, error = function(e) {
          cli::cli_alert_danger("Failed to add census information: {e$message}")
          list(success = FALSE, message = paste("Error:", e$message))
        })

        shiny::setProgress(1, message = i18n()$t("Complete!"))

        census_result(result)

        if (result$success) {
          shiny::showNotification(
            result$message,
            type = "message",
            duration = 5
          )
        } else {
          shiny::showNotification(
            result$message,
            type = "error",
            duration = 10
          )
        }

      }, message = i18n()$t("Adding census information..."))
    })

    # Result message
    output$result_message <- shiny::renderUI({
      shiny::req(census_result())

      result <- census_result()

      if (result$success) {
        shiny::div(
          class = "alert alert-success",
          style = "margin-top: 30px;",
          shiny::icon("check-circle"),
          " ",
          shiny::strong(i18n()$t("Success!")),
          " ",
          result$message
        )
      } else {
        shiny::div(
          class = "alert alert-danger",
          style = "margin-top: 30px;",
          shiny::icon("exclamation-circle"),
          " ",
          shiny::strong(i18n()$t("Error")),
          " ",
          result$message
        )
      }
    })

    # Return result
    return(shiny::reactive(census_result()))
  })
}
