# Import Wizard - Step 5: Data Validation
#
# Module for validating user data before import

#' Step 5 Module: Data Validation - UI
#'
#' @param id Module namespace ID
#' @param i18n Translator object from shiny.i18n
#' @keywords internal
mod_step5_validation_ui <- function(id, i18n) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::h3(
      shiny::icon("check-circle"),
      i18n$t("Step 5: Validate Your Data"),
      style = "color: #495057; margin-bottom: 20px;"
    ),

    shiny::p(
      i18n$t("Run validation checks on your data to identify any errors or warnings before importing."),
      style = "color: #6c757d; font-size: 16px; margin-bottom: 30px;"
    ),

    # Run validation button
    shiny::actionButton(
      ns("run_validation"),
      shiny::tagList(shiny::icon("play"), paste0(" ", i18n$t("Run Validation"))),
      class = "btn-primary btn-lg",
      style = "margin-bottom: 30px;"
    ),

    # Validation results
    shiny::uiOutput(ns("validation_results"))
  )
}


#' Step 5 Module: Data Validation - Server
#'
#' @param id Module namespace ID
#' @param data Reactive containing uploaded user data (should be matched data from Step 4)
#' @param mappings Reactive containing column mappings
#' @param config Reactive containing import configuration
#' @param con Reactive containing database connection pool
#' @param i18n Reactive returning translator object from shiny.i18n
#' @return Reactive containing validation results
#' @keywords internal
mod_step5_validation_server <- function(id, data, mappings, config, con, i18n) {
  shiny::moduleServer(id, function(input, output, session) {

    # Validation results storage
    validation_result <- shiny::reactiveVal(NULL)

    # Run validation when button clicked
    shiny::observeEvent(input$run_validation, {
      shiny::req(data(), mappings(), config(), con())

      shiny::withProgress({
        shiny::setProgress(0.3, message = i18n()$t("Validating data..."))

        cli::cli_alert_info("Running validation on {nrow(data())} rows...")

        # Check import type and call appropriate validation function
        is_individuals <- "idtax_n" %in% config()$import_config$required_columns

        # Run validation (non-interactive for Shiny)
        result <- tryCatch({
          if (is_individuals) {
            # For individuals: need to rename columns and separate direct from features
            cli::cli_alert_info(i18n()$t("Validating individuals data..."))

            # Step 1: Rename columns according to mappings (user col -> db col)
            # Filter out NA mappings (skipped columns)
            valid_mappings <- mappings()[!is.na(mappings())]

            renamed_data <- data()
            reverse_mappings <- setNames(names(valid_mappings), unlist(valid_mappings))

            for (db_col in names(reverse_mappings)) {
              user_col <- reverse_mappings[[db_col]]
              if (user_col %in% names(renamed_data) && db_col != user_col) {
                names(renamed_data)[names(renamed_data) == user_col] <- db_col
              }
            }

            # Remove any columns that were not mapped (skipped columns)
            skipped_cols <- names(mappings())[is.na(mappings())]
            if (length(skipped_cols) > 0) {
              renamed_data <- renamed_data[, !(names(renamed_data) %in% skipped_cols), drop = FALSE]
              cli::cli_alert_info("Removed {length(skipped_cols)} skipped column(s) from individuals data")
            }

            # Step 2: Only add truly required columns if missing (not all possible columns)
            # Required columns for individuals: plot_name, idtax_n, original_tax_name
            required_cols <- config()$import_config$required_columns
            missing_required <- setdiff(required_cols, names(renamed_data))

            # Only add missing required columns as NA (they should trigger validation errors)
            for (col in missing_required) {
              renamed_data[[col]] <- NA
            }

            # Note: We do NOT add all possible columns (like multi_tiges_id, herbarium_nbe_char)
            # Only columns that were actually mapped by the user should be present

            # Step 3: Separate direct columns from features
            # Add .row_idx for reliable 1:1 linking between individuals and features
            # (avoids cartesian products when tags are duplicated within a plot)
            renamed_data$.row_idx <- seq_len(nrow(renamed_data))

            direct_cols <- config()$direct_columns
            individuals_cols <- intersect(names(renamed_data), direct_cols)
            individuals_data <- renamed_data[, c(individuals_cols, ".row_idx"), drop = FALSE]

            # Step 4: Build features_data from mappings to handle duplicate feature
            # mappings correctly (e.g. height_2010, height_2015 both -> plant_height).
            # Using intersect(names(renamed_data), feature_cols_all) would only keep
            # the first renamed column; here we look at valid_mappings directly so
            # every user column mapped to a feature is preserved.
            feature_cols_all <- config()$feature_columns
            feature_mappings <- Filter(function(db) db %in% feature_cols_all, valid_mappings)

            features_data <- if (length(feature_mappings) > 0) {
              original_data <- data()
              feat_df <- data.frame(.row_idx = renamed_data$.row_idx, stringsAsFactors = FALSE)
              db_col_counts <- list()
              for (user_col in names(feature_mappings)) {
                db_col <- feature_mappings[[user_col]]
                n <- if (is.null(db_col_counts[[db_col]])) 0L else db_col_counts[[db_col]]
                db_col_counts[[db_col]] <- n + 1L
                # Duplicate feature mappings get a disambiguating suffix (__2, __3 ...)
                # .prepare_features_data() strips this suffix before trait lookup
                col_name <- if (n == 0L) db_col else paste0(db_col, "__", n + 1L)
                feat_df[[col_name]] <- original_data[[user_col]]
              }
              feat_df
            } else {
              NULL
            }

            validate_individual_data(
              individuals_data = individuals_data,
              features_data = features_data,
              method = NULL,
              con = con(),
              strict = FALSE,
              interactive = FALSE,
              fix_on_fly = TRUE
            )
          } else {
            # For plots: use plot validation
            cli::cli_alert_info(i18n()$t("Validating plot metadata..."))
            validate_plot_metadata(
              data = data(),
              column_mappings = mappings(),
              config = config(),
              con = con(),
              strict = FALSE,
              interactive = FALSE,
              fix_on_fly = TRUE
            )
          }
        }, error = function(e) {
          hdr <- .get_debug_header()
          call_str <- paste(deparse(conditionCall(e)), collapse = "")

          # Dump full diagnostic context to R console for developer
          message(hdr)
          message("ERROR in Step 5 validation [import type: ",
                  if (is_individuals) "individuals" else "plots", "]")
          message("  message : ", conditionMessage(e))
          message("  call    : ", call_str)
          message("  data    : ", nrow(data()), " rows x ", ncol(data()), " cols")
          message("  columns : ", paste(names(data()), collapse = ", "))

          cli::cli_alert_danger("Validation failed: {conditionMessage(e)}")

          # Show user-facing notification that includes version for bug reports
          shiny::showNotification(
            shiny::tagList(
              shiny::strong(i18n()$t("Validation error:")),
              shiny::br(),
              conditionMessage(e),
              shiny::br(),
              shiny::tags$small(hdr, style = "color: #999; font-family: monospace;")
            ),
            type = "error",
            duration = 15
          )
          return(NULL)
        })

        shiny::setProgress(1, message = i18n()$t("Validation complete!"))

        if (!is.null(result)) {
          # Guard against malformed return value (e.g. if a sub-function returned
          # an atomic vector instead of a list, $-access would throw elsewhere)
          expected_names <- c("valid", "summary", "errors", "warnings", "changes_made")
          if (!is.list(result) || !all(expected_names %in% names(result))) {
            hdr <- .get_debug_header()
            message(hdr)
            message("ERROR: validate_individual_data() returned unexpected structure")
            message("  class : ", paste(class(result), collapse = ", "))
            message("  names : ", paste(names(result), collapse = ", "))
            shiny::showNotification(
              shiny::tagList(
                shiny::strong("Internal error: unexpected validation result structure"),
                shiny::br(),
                shiny::tags$small(hdr, style = "color: #999; font-family: monospace;")
              ),
              type = "error",
              duration = 15
            )
          } else {
          validation_result(result)

          cli::cli_alert_success("Validation complete: {result$summary$errors} errors, {result$summary$warnings} warnings")

          if (result$valid) {
            shiny::showNotification(
              i18n()$t("Validation passed! Your data is ready to import."),
              type = "message",
              duration = 5
            )
          } else {
            shiny::showNotification(
              sprintf("Validation found %d error(s). Please review and fix.", result$summary$errors),
              type = "warning",
              duration = 10
            )
          }
          } # end else (valid result structure)
        }

      }, message = i18n()$t("Running validation..."))
    })

    # Render validation results
    output$validation_results <- shiny::renderUI({
      shiny::req(validation_result())

      result <- validation_result()

      shiny::tagList(
        # Summary cards
        shiny::fluidRow(
          shiny::column(
            3,
            shiny::div(
              class = "card",
              style = "padding: 20px; background-color: #f8f9fa; border-left: 4px solid #007bff; text-align: center;",
              shiny::h3(result$summary$total_individuals, style = "margin: 0; color: #007bff;"),
              shiny::p(i18n()$t("Total Rows"), style = "margin: 5px 0 0 0; color: #6c757d;")
            )
          ),
          shiny::column(
            3,
            shiny::div(
              class = "card",
              style = sprintf(
                "padding: 20px; background-color: #f8f9fa; border-left: 4px solid %s; text-align: center;",
                if (result$summary$errors == 0) "#28a745" else "#dc3545"
              ),
              shiny::h3(result$summary$errors, style = sprintf("margin: 0; color: %s;", if (result$summary$errors == 0) "#28a745" else "#dc3545")),
              shiny::p(i18n()$t("Errors"), style = "margin: 5px 0 0 0; color: #6c757d;")
            )
          ),
          shiny::column(
            3,
            shiny::div(
              class = "card",
              style = "padding: 20px; background-color: #f8f9fa; border-left: 4px solid #ffc107; text-align: center;",
              shiny::h3(result$summary$warnings, style = "margin: 0; color: #ffc107;"),
              shiny::p(i18n()$t("Warnings"), style = "margin: 5px 0 0 0; color: #6c757d;")
            )
          ),
          shiny::column(
            3,
            shiny::div(
              class = "card",
              style = "padding: 20px; background-color: #f8f9fa; border-left: 4px solid #17a2b8; text-align: center;",
              shiny::h3(result$summary$changes_made, style = "margin: 0; color: #17a2b8;"),
              shiny::p(i18n()$t("Auto-Fixed"), style = "margin: 5px 0 0 0; color: #6c757d;")
            )
          )
        ),

        shiny::hr(),

        # Overall status
        if (result$valid) {
          shiny::div(
            class = "alert alert-success",
            style = "font-size: 16px;",
            shiny::icon("check-circle", style = "font-size: 24px;"),
            shiny::strong(paste0(" ", i18n()$t("Validation Passed!"), " ")),
            i18n()$t("Your data meets all requirements and is ready to import."),
            if (result$summary$warnings > 0) {
              shiny::tagList(
                shiny::br(),
                shiny::tags$small(
                  sprintf("Note: %d warning(s) were found but do not prevent import.", result$summary$warnings),
                  style = "color: #856404;"
                )
              )
            }
          )
        } else {
          shiny::div(
            class = "alert alert-danger",
            style = "font-size: 16px;",
            shiny::icon("exclamation-circle", style = "font-size: 24px;"),
            shiny::strong(paste0(" ", i18n()$t("Validation Failed"), " ")),
            sprintf("Found %d error(s) that must be fixed before import.", result$summary$errors)
          )
        },

        # Report to keep once the app is closed
        shiny::downloadButton(
          session$ns("download_report"),
          i18n()$t("Download validation report (Excel)"),
          class = "btn-outline-primary"
        ),

        # Errors table
        if (nrow(result$errors) > 0) {
          shiny::tagList(
            shiny::h4(
              shiny::icon("times-circle", style = "color: #dc3545;"),
              " Errors",
              style = "color: #dc3545; margin-top: 30px;"
            ),
            DT::DTOutput(session$ns("errors_table"))
          )
        },

        # Warnings table
        if (nrow(result$warnings) > 0) {
          shiny::tagList(
            shiny::h4(
              shiny::icon("exclamation-triangle", style = "color: #ffc107;"),
              " Warnings",
              style = "color: #ffc107; margin-top: 30px;"
            ),
            DT::DTOutput(session$ns("warnings_table"))
          )
        },

        # Identifications that differ within a tree
        if (NROW(result$details$identifications) > 0) {
          shiny::tagList(
            shiny::h4(
              shiny::icon("leaf", style = "color: #ffc107;"),
              paste0(" ", i18n()$t("Identifications to check")),
              style = "color: #ffc107; margin-top: 30px;"
            ),
            shiny::p(
              i18n()$t("Stems identified otherwise than the main stem of their tree. 'different' is a contradiction; 'different level' is the same identification, more or less precise. The complete list is in the validation report."),
              style = "color: #6c757d;"
            ),
            DT::DTOutput(session$ns("identifications_table"))
          )
        },

        # Changes made table
        if (nrow(result$changes_made) > 0) {
          shiny::tagList(
            shiny::h4(
              shiny::icon("wrench", style = "color: #17a2b8;"),
              paste0(" ", i18n()$t("Auto-Applied Fixes")),
              style = "color: #17a2b8; margin-top: 30px;"
            ),
            shiny::p(
              i18n()$t("The following values were automatically corrected during validation:"),
              style = "color: #6c757d;"
            ),
            DT::DTOutput(session$ns("changes_table"))
          )
        }
      )
    })

    # Errors table
    output$errors_table <- DT::renderDT({
      shiny::req(validation_result())
      DT::datatable(
        validation_result()$errors,
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          dom = 'frtip'
        ),
        rownames = FALSE,
        class = "display cell-border stripe"
      ) %>%
        DT::formatStyle(
          columns = 1:ncol(validation_result()$errors),
          backgroundColor = "#fff5f5"
        )
    })

    # Warnings table
    output$warnings_table <- DT::renderDT({
      shiny::req(validation_result())
      DT::datatable(
        validation_result()$warnings,
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          dom = 'frtip'
        ),
        rownames = FALSE,
        class = "display cell-border stripe"
      ) %>%
        DT::formatStyle(
          columns = 1:ncol(validation_result()$warnings),
          backgroundColor = "#fffbf0"
        )
    })

    # Identifications table
    output$identifications_table <- DT::renderDT({
      shiny::req(validation_result()$details$identifications)
      x <- validation_result()$details$identifications
      DT::datatable(
        x[, c("row", "plot_name", "tag", "original_tax_name", "taxon",
              "main_plot", "main_tag", "main_taxon", "main_identified_by",
              "comparison")],
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          dom = 'frtip'
        ),
        rownames = FALSE,
        class = "display cell-border stripe"
      ) %>%
        DT::formatStyle(
          "comparison",
          target = "row",
          backgroundColor = DT::styleEqual("different", "#fff3cd")
        )
    })

    # Report
    output$download_report <- shiny::downloadHandler(
      filename = function() {
        sprintf("validation_report_%s.xlsx", format(Sys.time(), "%Y%m%d_%H%M%S"))
      },
      content = function(file) {
        writexl::write_xlsx(.validation_report_sheets(validation_result()), file)
      }
    )

    # Changes table
    output$changes_table <- DT::renderDT({
      shiny::req(validation_result())
      DT::datatable(
        validation_result()$changes_made,
        options = list(
          pageLength = 10,
          scrollX = TRUE,
          dom = 'frtip'
        ),
        rownames = FALSE,
        class = "display cell-border stripe"
      ) %>%
        DT::formatStyle(
          columns = 1:ncol(validation_result()$changes_made),
          backgroundColor = "#f0f8ff"
        )
    })

    # Return validation result
    return(shiny::reactive(validation_result()))
  })
}
