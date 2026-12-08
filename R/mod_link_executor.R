# Link Executor Module (Step 6: apply the confirmed changes)
#
# Applies the plan confirmed in Step 5: removes the stored links the user
# unticked and creates the new links kept, in one transaction. A dry run
# reports what would change without writing.

#' Link Executor Module - UI
#'
#' @param id Module namespace ID
#' @param i18n Translator object from shiny.i18n
#' @keywords internal
#' @export
mod_link_executor_ui <- function(id, i18n) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::div(
      class = "section-card",
      shiny::h3(
        shiny::icon("link"),
        " ",
        i18n$t("Step 6: Apply Changes"),
        style = "color: #495057; margin-bottom: 20px;"
      ),

      shiny::p(
        i18n$t("Create and remove the links confirmed in the review. All changes are made together, or none if one fails."),
        style = "color: #6c757d; font-size: 16px; margin-bottom: 30px;"
      ),

      shiny::uiOutput(ns("links_summary")),

      shiny::div(
        style = "margin-top: 20px; margin-bottom: 20px;",
        shiny::checkboxInput(
          ns("dry_run"),
          shiny::tagList(
            shiny::icon("flask"),
            " ",
            i18n$t("Dry run (preview only, no database changes)")
          ),
          value = TRUE
        )
      ),

      shiny::actionButton(
        ns("create_links"),
        shiny::tagList(shiny::icon("save"), paste0(" ", i18n$t("Apply Changes"))),
        class = "btn-success btn-lg",
        style = "margin-bottom: 30px;"
      ),

      shiny::uiOutput(ns("execution_results"))
    )
  )
}


#' Link Executor Module - Server
#'
#' @param id Module namespace ID
#' @param validated_links Reactive containing the plan confirmed in Step 5
#'   (see `.link_review_plan()`)
#' @param con Reactive database connection pool
#' @param i18n Reactive returning translator object
#' @return Reactive list containing execution results
#' @keywords internal
#' @export
mod_link_executor_server <- function(id, validated_links, con, i18n) {
  shiny::moduleServer(id, function(input, output, session) {

    execution_results <- shiny::reactiveVal(NULL)
    execution_complete <- shiny::reactiveVal(FALSE)

    # A new plan invalidates the results of the previous one
    shiny::observeEvent(validated_links(), {
      execution_results(NULL)
      execution_complete(FALSE)
    }, ignoreNULL = FALSE)

    output$links_summary <- shiny::renderUI({
      shiny::req(validated_links())
      plan <- validated_links()
      tr <- i18n()

      card <- function(value, label, colour) {
        shiny::column(
          3,
          shiny::div(
            class = "card",
            style = sprintf(
              "padding: 20px; background-color: #f8f9fa; border-left: 4px solid %s; text-align: center;",
              colour
            ),
            shiny::h3(value, style = sprintf("margin: 0; color: %s;", colour)),
            shiny::p(label, style = "margin: 5px 0 0 0; color: #6c757d;")
          )
        )
      }

      shiny::tagList(
        shiny::h4(tr$t("Changes to apply"), style = "margin-bottom: 15px;"),
        shiny::fluidRow(
          card(sum(plan$create$link_type == "type_individual"),
               tr$t("Type links to create"), "#28a745"),
          card(sum(plan$create$link_type == "referenced_individual"),
               tr$t("Referenced links to create"), "#ffc107"),
          card(nrow(plan$remove), tr$t("Links to remove"), "#a71d2a"),
          card(nrow(plan$id_changes), tr$t("Trees changing identification"), "#fd7e14")
        ),
        if (nrow(plan$id_changes) > 0) {
          shiny::tagList(
            shiny::h5(tr$t("Identification changes"), style = "margin-top: 20px;"),
            DT::dataTableOutput(session$ns("id_changes_table"))
          )
        },
        if (nrow(plan$remove) > 0) {
          shiny::tagList(
            shiny::h5(tr$t("Links to remove"), style = "margin-top: 20px;"),
            DT::dataTableOutput(session$ns("remove_table"))
          )
        },
        shiny::hr()
      )
    })

    small_table <- function(data) {
      DT::datatable(data, rownames = FALSE, selection = "none",
                    options = list(pageLength = 10, scrollX = TRUE, dom = "tip"))
    }

    output$id_changes_table <- DT::renderDataTable({
      shiny::req(validated_links())
      small_table(validated_links()$id_changes)
    })

    output$remove_table <- DT::renderDataTable({
      shiny::req(validated_links())
      small_table(validated_links()$remove)
    })

    shiny::observeEvent(input$create_links, {
      shiny::req(validated_links(), con())

      plan <- validated_links()
      dry_run <- isTRUE(input$dry_run)

      shiny::withProgress(
        message = if (dry_run) i18n()$t("Checking changes...") else i18n()$t("Applying changes..."),
        value = 0.3, {
          tryCatch({
            result <- .apply_link_plan(con(), plan, dry_run = dry_run)
            shiny::incProgress(0.7)

            execution_results(c(list(success = TRUE), result))
            if (!dry_run) execution_complete(TRUE)

            shiny::showNotification(
              sprintf(
                if (dry_run) {
                  i18n()$t("Dry run: %d links would be created, %d removed.")
                } else {
                  i18n()$t("%d links created, %d removed.")
                },
                result$n_created, result$n_removed
              ),
              type = "message", duration = 6
            )
          }, error = function(e) {
            execution_results(list(success = FALSE, dry_run = dry_run, error = e$message))
            shiny::showNotification(
              paste(i18n()$t("Error applying changes:"), e$message),
              type = "error", duration = NULL
            )
          })
        }
      )
    })

    output$execution_results <- shiny::renderUI({
      shiny::req(execution_results())
      results <- execution_results()
      tr <- i18n()

      if (!isTRUE(results$success)) {
        return(shiny::div(
          class = "alert alert-danger",
          style = "margin-top: 30px;",
          shiny::h4(shiny::icon("times-circle"), " ", tr$t("Changes Not Applied")),
          shiny::p(results$error),
          shiny::p(tr$t("Nothing was written: the database is unchanged."))
        ))
      }

      skipped <- if (isTRUE(results$n_existing > 0)) {
        shiny::p(sprintf(tr$t("%d links were already in the database and are skipped."),
                         results$n_existing))
      }

      if (results$dry_run) {
        shiny::tagList(
          shiny::div(
            class = "alert alert-info",
            style = "margin-top: 30px;",
            shiny::h4(shiny::icon("flask"), " ", tr$t("Dry Run Results")),
            shiny::p(sprintf(tr$t("%d links would be created and %d removed."),
                             results$n_created, results$n_removed)),
            skipped,
            shiny::p(tr$t("Uncheck 'Dry run' and click 'Apply Changes' again to perform the actual operation."))
          ),
          if (!is.null(results$preview) && nrow(results$preview) > 0) {
            shiny::tagList(
              shiny::h5(tr$t("Preview of links to create:")),
              DT::dataTableOutput(session$ns("dry_run_preview"))
            )
          }
        )
      } else {
        shiny::div(
          class = "alert alert-success",
          style = "margin-top: 30px;",
          shiny::h4(shiny::icon("check-circle"), " ", tr$t("Changes Applied")),
          shiny::p(sprintf(tr$t("%d links created and %d removed."),
                           results$n_created, results$n_removed)),
          skipped,
          shiny::p(tr$t("Build the review again in Step 5 to see the links as they now are."))
        )
      }
    })

    output$dry_run_preview <- DT::renderDataTable({
      shiny::req(execution_results())
      results <- execution_results()
      shiny::req(isTRUE(results$dry_run), !is.null(results$preview))
      small_table(results$preview %>%
                    dplyr::select(-dplyr::any_of(c("created_at", "created_by"))))
    })

    return(list(
      results = execution_results,
      is_complete = execution_complete
    ))
  })
}
