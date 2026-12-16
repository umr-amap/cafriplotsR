# Step-by-step workflow of the taxonomic matching app
#
# The app used to show every control at once: data input, column selection
# and an output option in a sidebar, four tabs beside them. People started the
# matching before they had seen the options that change its result, because
# nothing on screen said what came first. The app now walks through one step at
# a time. Everything here is plain R, with no reactive context, so the rules
# that decide which step can be reached are testable on their own; the Shiny
# side (shiny_app_taxonomic_match.R) only feeds them the current state.

#' Steps of the taxonomic matching workflow
#'
#' @param offline Logical. Without a database connection the traits step has
#'   nothing to fetch from, so it is left out.
#'
#' @return A data.frame with one row per step, in order: `id`, `label` (short,
#'   for the step bar), `title` and `help` (shown at the top of the step). The
#'   texts are English translation keys.
#'
#' @keywords internal
.taxo_wizard_steps <- function(offline = FALSE) {
  steps <- data.frame(
    id = c("data", "names", "settings", "results", "export", "traits"),
    label = c("Data", "Names", "Settings", "Review", "Export", "Traits"),
    title = c(
      "Load your names",
      "Check the names to match",
      "Settings and matching",
      "Results and review",
      "Download the results",
      "Add traits (optional)"
    ),
    help = c(
      paste0(
        "Upload an Excel or CSV file, or paste a list of names. Nothing is ",
        "matched yet: you will check the column and the settings first."
      ),
      paste0(
        "Choose the column that holds the taxon names, or the genus and ",
        "epithet columns if they are separate. The preview shows exactly ",
        "what will be looked up."
      ),
      paste0(
        "These settings decide which names are matched automatically and ",
        "which names appear in the output. Check them, then start the ",
        "matching. Changing them afterwards means running it again."
      ),
      paste0(
        "Names left unmatched can be reviewed one by one, with suggestions. ",
        "Reviewing is optional: you can continue and export them unmatched."
      ),
      paste0(
        "Download the standardized table. Your original columns are kept; ",
        "the name to use is in the corrected_name column."
      ),
      paste0(
        "Retrieve the trait measurements available in the database for each ",
        "matched taxon."
      )
    ),
    stringsAsFactors = FALSE
  )
  if (isTRUE(offline)) steps <- steps[steps$id != "traits", , drop = FALSE]
  rownames(steps) <- NULL
  steps
}

#' Furthest step the current state allows
#'
#' Each step needs what the ones before it produce: names need data, the
#' settings step needs a usable name column, and everything after it needs
#' matching results computed with the current settings.
#'
#' @param state List with logical elements `has_data`, `names_ok` and
#'   `results_ok`.
#' @param n_steps Integer, number of steps in the workflow.
#'
#' @return Integer, index of the last step that may be shown.
#'
#' @keywords internal
.taxo_wizard_reachable <- function(state, n_steps) {
  if (!isTRUE(state$has_data)) return(1L)
  if (!isTRUE(state$names_ok)) return(2L)
  if (!isTRUE(state$results_ok)) return(3L)
  as.integer(n_steps)
}

#' Why the Next button is blocked on a step
#'
#' @param step_id Character, id of the current step (see
#'   [.taxo_wizard_steps()]).
#' @param state List with logical elements `has_data`, `names_ok`,
#'   `results_ok`, `running` and `stale`.
#'
#' @return `NULL` when the user may move on, otherwise the reason, as an
#'   English translation key.
#'
#' @keywords internal
.taxo_wizard_next_block <- function(step_id, state) {
  switch(
    step_id,
    data = if (!isTRUE(state$has_data)) {
      "Load a file or paste names to continue."
    },
    names = if (!isTRUE(state$names_ok)) {
      "Choose the column holding the names to continue."
    },
    settings = if (isTRUE(state$running)) {
      "Wait for the matching to finish."
    } else if (isTRUE(state$stale)) {
      "The settings changed since the last run: start the matching again."
    } else if (!isTRUE(state$results_ok)) {
      "Start the matching to continue."
    },
    NULL
  )
}

#' Whether matching results were computed with other settings
#'
#' The matching module already discards its results when the data or the name
#' column change. The threshold and the output backbone are set on another
#' step, so a result can outlive them; this says when it has.
#'
#' @param run_params List, the settings the last run used (`params` element of
#'   the matching results), or `NULL` when nothing has run.
#' @param current List with the same elements as they stand now: `column`,
#'   `include_authors`, `min_similarity` and `name_backbone`.
#'
#' @return `TRUE` when the results no longer reflect the current settings.
#'   `FALSE` when they do, or when there are no results to be stale.
#'
#' @keywords internal
.taxo_results_stale <- function(run_params, current) {
  if (is.null(run_params)) return(FALSE)
  !identical(run_params$column, current$column) ||
    !identical(isTRUE(run_params$include_authors),
               isTRUE(current$include_authors)) ||
    !isTRUE(all.equal(as.numeric(run_params$min_similarity),
                      as.numeric(current$min_similarity))) ||
    !identical(run_params$name_backbone %||% "internal",
               current$name_backbone %||% "internal")
}

#' Whether the controls show the settings a project was saved with
#'
#' Reopening a project sets the controls through the browser, a round trip
#' at a time; until they all read back as saved, nothing may be written to
#' the project.
#'
#' @param expected List, the settings saved in the project (see
#'   `settings_now` in the app), or `NULL` when it saved none.
#' @param current The same list as the controls stand now, or `NULL` when
#'   they are not ready.
#'
#' @return `TRUE` once every saved setting is back.
#'
#' @keywords internal
.taxo_settings_restored <- function(expected, current) {
  if (is.null(expected)) return(TRUE)
  if (is.null(current)) return(FALSE)
  same <- function(a, b) identical(as.character(a %||% ""), as.character(b %||% ""))

  mode <- expected$mode %||% "single"
  columns_ok <- if (identical(mode, "multiple")) {
    same(expected$genus_column, current$genus_column) &&
      same(expected$species_column, current$species_column) &&
      same(expected$family_column, current$family_column)
  } else {
    same(expected$column, current$column)
  }
  threshold_ok <- is.null(expected$min_similarity) || isTRUE(all.equal(
    as.numeric(expected$min_similarity), as.numeric(current$min_similarity),
    tolerance = 1e-6
  ))

  same(mode, current$mode) &&
    columns_ok &&
    identical(isTRUE(expected$include_authors), isTRUE(current$include_authors)) &&
    threshold_ok &&
    same(expected$name_backbone %||% "internal", current$name_backbone %||% "internal")
}

#' Similarity threshold from the percentage field
#'
#' @param percent Numeric value of the field, possibly `NULL` or `NA` while
#'   the user is typing.
#'
#' @return The threshold as a proportion in 0-1. An empty field falls back to
#'   [.default_min_similarity()]; values outside 0-100 are clamped.
#'
#' @keywords internal
.taxo_threshold_from_percent <- function(percent) {
  if (is.null(percent) || length(percent) != 1L || is.na(percent)) {
    return(.default_min_similarity())
  }
  min(max(as.numeric(percent), 0), 100) / 100
}

#' Step bar of the taxonomic matching workflow
#'
#' @param labels Character, translated step labels, in order.
#' @param current Integer, index of the step shown.
#' @param clickable Integer, index of the last step the user may jump to.
#' @param input_id Character, Shiny input that receives the index of a clicked
#'   step.
#'
#' @return A `shiny.tag`. Steps before `current` are marked done, steps up to
#'   `clickable` (other than the current one) can be clicked.
#'
#' @keywords internal
.taxo_wizard_step_bar <- function(labels, current, clickable,
                                  input_id = "wizard_goto") {
  shiny::tags$ol(
    class = "taxo-steps",
    lapply(seq_along(labels), function(i) {
      status <- if (i == current) {
        "current"
      } else if (i < current) {
        "done"
      } else {
        "todo"
      }
      can_click <- i != current && i <= clickable
      marker <- if (status == "done") shiny::icon("check") else as.character(i)

      shiny::tags$li(
        class = paste(
          "taxo-step", paste0("taxo-step-", status),
          if (can_click) "taxo-step-clickable" else "taxo-step-locked"
        ),
        onclick = if (can_click) {
          sprintf(
            "Shiny.setInputValue('%s', %d, {priority: 'event'})",
            input_id, i
          )
        },
        `aria-current` = if (status == "current") "step",
        shiny::tags$span(class = "taxo-step-marker", marker),
        shiny::tags$span(class = "taxo-step-label", labels[i])
      )
    })
  )
}

#' Number of distinct names a matching run would look up
#'
#' @param data data.frame.
#' @param column Character, name column.
#'
#' @return Integer, distinct non-missing values in `column` (0 when the column
#'   is absent).
#'
#' @keywords internal
.taxo_n_names_to_match <- function(data, column) {
  if (is.null(data) || is.null(column) || !column %in% names(data)) {
    return(0L)
  }
  values <- data[[column]]
  length(unique(values[!.is_missing_name(values)]))
}
