# Taxonomic Validator Module (Step 5: review links)
#
# For every tree of the batch, shows the links proposed from its herbarium
# columns together with the links already stored in the database, checks them
# (taxonomy, type conflicts, identification the tree will take) and lets the
# user decide which links the tree keeps. A ticked link exists after
# confirmation: unticking a new link skips it, unticking a stored link removes
# it. The data model lives in R/specimen_link_review.R.

#' Taxonomic Validator Module - UI
#'
#' @param id Module namespace ID
#' @param i18n Translator object from shiny.i18n
#' @keywords internal
#' @export
mod_taxonomic_validator_ui <- function(id, i18n) {
  ns <- shiny::NS(id)

  shiny::tagList(
    shiny::div(
      class = "section-card",
      shiny::h3(
        shiny::icon("check-circle"),
        " ",
        i18n$t("Step 5: Review Links"),
        style = "color: #495057; margin-bottom: 20px;"
      ),

      shiny::p(
        i18n$t("For each tree, the links proposed from the herbarium columns are shown with the links already in the database. A ticked link will exist after confirmation: untick a new link to skip it, untick a stored link to remove it."),
        style = "color: #6c757d; font-size: 16px; margin-bottom: 30px;"
      ),

      shiny::actionButton(
        ns("validate_taxonomy"),
        shiny::tagList(shiny::icon("microscope"), paste0(" ", i18n$t("Build Review"))),
        class = "btn-primary btn-lg",
        style = "margin-bottom: 30px;"
      ),

      shiny::uiOutput(ns("validation_summary")),
      shiny::uiOutput(ns("filter_controls")),
      shiny::uiOutput(ns("review_table_ui"))
    )
  )
}


#' Taxonomic Validator Module - Server
#'
#' @param id Module namespace ID
#' @param preliminary_links Reactive containing the references retrieved in
#'   Step 4 (one row per reference, `id_specimen` missing when not found)
#' @param con_taxa Reactive taxa database connection pool. Kept for
#'   compatibility: taxon names are read through `add_taxa_table_taxa()`.
#' @param i18n Reactive returning translator object
#' @param con Reactive main database connection pool, used to read the stored
#'   links, trees and specimens.
#' @return List of reactives: `validated_links`, the plan of changes from
#'   `.link_review_plan()` once confirmed, and `is_complete`
#' @keywords internal
#' @export
mod_taxonomic_validator_server <- function(id, preliminary_links, con_taxa, i18n,
                                           con = NULL) {
  shiny::moduleServer(id, function(input, output, session) {

    review <- shiny::reactiveVal(NULL)
    final_plan <- shiny::reactiveVal(NULL)
    validation_complete <- shiny::reactiveVal(FALSE)
    # Bumped when a review is built (full table render) and when decisions
    # change (data replaced in place, keeping sort and page)
    review_built <- shiny::reactiveVal(0)
    decisions_changed <- shiny::reactiveVal(0)
    proxy <- DT::dataTableProxy("review_table", session = session)

    main_con <- function() if (is.function(con)) con() else con

    visible_rows <- function() {
      .review_visible_rows(
        review(), input$show_trees, input$filter_plots, isTRUE(input$hide_unchanged)
      )
    }

    set_review <- function(new_review) {
      review(.assess_link_review(new_review))
      validation_complete(FALSE)
      decisions_changed(decisions_changed() + 1)
    }

    # New specimens (or none) make the review stale: clear it and its table
    shiny::observeEvent(preliminary_links(), {
      review(NULL)
      final_plan(NULL)
      validation_complete(FALSE)
      review_built(0)
    }, ignoreNULL = FALSE, ignoreInit = TRUE)

    # ---- Build the review ---------------------------------------------------
    shiny::observeEvent(input$validate_taxonomy, {
      shiny::req(preliminary_links())

      if (is.null(main_con())) {
        shiny::showNotification(i18n()$t("No database connection."), type = "error")
        return()
      }

      links <- preliminary_links()

      shiny::withProgress(message = i18n()$t("Building review..."), value = 0, {
        tryCatch({
          con_main <- main_con()
          batch_ids <- unique(links$id_n)
          found_ids <- links$id_specimen[links$match_status %in% "found"]

          taxa_con <- if (is.function(con_taxa)) con_taxa() else con_taxa

          # Rows of the same tree (id_n_reference): their links and their
          # identification count for the tree, as in merge_individuals_taxa()
          shiny::incProgress(0.1, detail = i18n()$t("Reading trees and specimens..."))
          batch_rows <- .fetch_review_individuals(con_main, batch_ids)
          groups <- .same_tree_groups(batch_rows, con_main, taxa_con)
          member_ids <- unique(c(batch_ids, groups$id_n))

          shiny::incProgress(0.2, detail = i18n()$t("Reading links already in the database..."))
          stored <- .fetch_review_links(con_main, member_ids, found_ids)

          individuals <- .fetch_review_individuals(con_main, c(member_ids, stored$id_n))
          specimens <- .fetch_review_specimens(con_main, c(found_ids, stored$id_specimen))
          history <- .fetch_review_id_history(con_main, individuals$id_n)
          census <- .fetch_review_first_census(con_main, individuals$id_liste_plots)

          shiny::incProgress(0.3, detail = i18n()$t("Querying taxonomic information..."))
          taxa <- tryCatch(
            .fetch_review_taxa(c(specimens$spec_idtax, individuals$ind_idtax,
                                 history$idtax_before)),
            error = function(e) {
              message("Note: Could not read taxon names (", e$message, ").")
              shiny::showNotification(
                i18n()$t("Taxon names could not be read: taxonomic checks are not available."),
                type = "warning", duration = 10
              )
              .fetch_review_taxa(integer(0))
            }
          )

          linktypes <- get_linktypes(con_main, scope = "individual")

          shiny::incProgress(0.2, detail = i18n()$t("Comparing taxonomy..."))
          built <- .build_link_review(links, stored, individuals, specimens, taxa,
                                      linktypes, groups = groups, history = history,
                                      census = census)

          review(built)
          final_plan(NULL)
          validation_complete(FALSE)
          review_built(review_built() + 1)

          plan <- .link_review_plan(built)
          shiny::showNotification(
            sprintf(
              i18n()$t("%d trees: %d new links proposed, %d links already in the database."),
              length(unique(built$id_n[built$in_batch])),
              sum(built$source == "new"),
              sum(built$source %in% c("db", "both"))
            ),
            type = if (plan$n_errors > 0) "warning" else "message",
            duration = 8
          )
        }, error = function(e) {
          shiny::showNotification(
            paste(i18n()$t("Error building the review:"), e$message),
            type = "error", duration = NULL
          )
        })
      })
    })

    # ---- Summary ------------------------------------------------------------
    output$validation_summary <- shiny::renderUI({
      shiny::req(review())
      .link_review_cards(review(), i18n())
    })

    # ---- Filters and bulk actions ---------------------------------------------
    output$filter_controls <- shiny::renderUI({
      shiny::req(review_built() > 0)
      rv <- shiny::isolate(review())
      ns <- session$ns
      tr <- i18n()

      plots <- sort(unique(stats::na.omit(rv$plot_name)))

      shiny::div(
        style = "margin-bottom: 20px;",
        shiny::h5(tr$t("Filter Trees")),
        shiny::fluidRow(
          shiny::column(
            4,
            shiny::selectInput(
              ns("show_trees"), tr$t("Show trees"),
              choices = stats::setNames(
                c("all", "with_new", "with_issues", "id_changes", "with_removals", "not_found"),
                c(tr$t("All"), tr$t("With new links"), tr$t("With issues"),
                  tr$t("Whose identification changes"), tr$t("With links to remove"),
                  tr$t("With specimens not found"))
              ),
              selected = "all"
            )
          ),
          shiny::column(
            4,
            shiny::selectizeInput(
              ns("filter_plots"), tr$t("Plots"), choices = plots, multiple = TRUE,
              options = list(placeholder = tr$t("All plots"))
            )
          ),
          shiny::column(
            4,
            shiny::div(
              style = "margin-top: 25px;",
              shiny::checkboxInput(
                ns("hide_unchanged"),
                tr$t("Hide stored links with nothing to review"),
                value = FALSE
              )
            )
          )
        ),
        shiny::div(
          shiny::p(
            tr$t("These buttons apply to the links shown. Stored links are removed one by one, by unticking them."),
            style = "color: #6c757d; font-size: 12px; margin-bottom: 5px;"
          ),
          shiny::actionButton(ns("tick_new"), tr$t("Create new links shown"),
                              class = "btn-success btn-sm link-review-bulk"),
          shiny::actionButton(ns("untick_new"), tr$t("Skip new links shown"),
                              class = "btn-secondary btn-sm link-review-bulk", style = "margin-left: 5px;"),
          shiny::actionButton(ns("keep_stored"), tr$t("Keep stored links shown"),
                              class = "btn-secondary btn-sm link-review-bulk", style = "margin-left: 5px;"),
          shiny::actionButton(ns("confirm_selection"), tr$t("Confirm Selection"),
                              class = "btn-primary", style = "margin-left: 15px;")
        )
      )
    })

    bulk_set <- function(sources, value, message_key) {
      shiny::req(review())
      rv <- review()
      rows <- intersect(visible_rows(), which(rv$source %in% sources))
      rv$keep[rows] <- value
      set_review(rv)
      shiny::showNotification(sprintf(i18n()$t(message_key), length(rows)),
                              type = "message", duration = 3)
    }

    shiny::observeEvent(input$tick_new, bulk_set("new", TRUE, "%d new links will be created."))
    shiny::observeEvent(input$untick_new, bulk_set("new", FALSE, "%d new links skipped."))
    shiny::observeEvent(input$keep_stored, bulk_set(c("db", "both"), TRUE, "%d stored links kept."))

    shiny::observeEvent(input$toggle_row, {
      shiny::req(review())
      rv <- review()
      i <- match(input$toggle_row, rv$row_key)
      if (is.na(i) || rv$source[i] == "not_found") return()
      rv$keep[i] <- !isTRUE(rv$keep[i])
      set_review(rv)
    })

    # ---- Confirmation -------------------------------------------------------
    shiny::observeEvent(input$confirm_selection, {
      shiny::req(review())
      plan <- .link_review_plan(review())

      if (plan$n_errors > 0) {
        shiny::showNotification(
          sprintf(i18n()$t("%d links are in error (a specimen can be the type of one tree only). Untick the wrong ones before confirming."),
                  plan$n_errors),
          type = "error", duration = 10
        )
        return()
      }

      if (nrow(plan$create) == 0 && nrow(plan$remove) == 0) {
        shiny::showNotification(
          i18n()$t("Nothing to change: no link to create or remove."),
          type = "warning", duration = 5
        )
        return()
      }

      final_plan(plan)
      validation_complete(TRUE)

      shiny::showNotification(
        sprintf(i18n()$t("Confirmed: %d links to create, %d to remove, %d trees change identification."),
                nrow(plan$create), nrow(plan$remove), nrow(plan$id_changes)),
        type = "message", duration = 6
      )
    })

    # ---- Table --------------------------------------------------------------
    output$review_table_ui <- shiny::renderUI({
      shiny::req(review_built() > 0)
      shiny::tagList(
        shiny::h4(i18n()$t("Links by tree"), style = "margin-top: 20px; margin-bottom: 15px;"),
        DT::dataTableOutput(session$ns("review_table"))
      )
    })

    display_data <- function() {
      rv <- review()
      .link_review_display(rv[visible_rows(), , drop = FALSE],
                           session$ns("toggle_row"), i18n())
    }

    output$review_table <- DT::renderDataTable({
      shiny::req(review_built() > 0)
      input$show_trees
      input$filter_plots
      input$hide_unchanged

      data <- shiny::isolate(display_data())
      .link_review_datatable(data, i18n())
    })

    shiny::observeEvent(decisions_changed(), {
      shiny::req(review())
      DT::replaceData(proxy, display_data(), rownames = FALSE, resetPaging = FALSE)
    }, ignoreInit = TRUE)

    return(list(
      validated_links = final_plan,
      is_complete = validation_complete
    ))
  })
}


# =============================================================================
# Display helpers
# =============================================================================

#' Rows of a Link Review Shown by the Filters (Internal Helper)
#'
#' Filters select whole trees, so that the links of a tree are always seen
#' together; only `hide_unchanged` drops single rows.
#'
#' @param review Assessed review tibble
#' @param show_trees `"all"`, `"with_new"`, `"with_issues"`, `"id_changes"`,
#'   `"with_removals"` or `"not_found"`; `NULL` means all.
#' @param plots Plot names to keep; empty or `NULL` keeps all.
#' @param hide_unchanged Logical. Drop stored links that are kept and raise no
#'   issue.
#'
#' @return Integer row positions, in table order
#' @keywords internal
.review_visible_rows <- function(review, show_trees = "all", plots = NULL,
                                 hide_unchanged = FALSE) {
  if (is.null(review) || nrow(review) == 0) return(integer(0))

  kept <- review$keep %in% TRUE
  stored <- review$source %in% c("db", "both")

  hit <- switch(
    if (is.null(show_trees)) "all" else show_trees,
    with_new = review$source == "new",
    with_issues = review$severity %in% c("error", "warning"),
    id_changes = review$id_changes %in% TRUE,
    with_removals = stored & !kept,
    not_found = review$source == "not_found",
    rep(TRUE, nrow(review))
  )
  keep_row <- review$id_n %in% unique(review$id_n[hit])

  if (length(plots) > 0) {
    keep_row <- keep_row & review$plot_name %in% plots
  }
  if (isTRUE(hide_unchanged)) {
    keep_row <- keep_row & !(stored & kept & review$severity == "ok")
  }

  which(keep_row)
}


#' Issue Text of Each Review Row (Internal Helper)
#'
#' @param review Assessed review tibble
#' @param tr Translator with a `t()` method
#' @return Character vector, empty strings when there is no issue
#' @keywords internal
.link_review_issues <- function(review, tr) {
  kept <- review$keep %in% TRUE
  linked <- !is.na(review$id_specimen)

  parts <- list(
    ifelse(review$type_conflict & kept,
           tr$t("Specimen is the type of several trees: keep only one"), NA),
    ifelse(review$type_conflict & !kept,
           tr$t("Specimen is the type of another tree"), NA),
    ifelse(review$two_types, tr$t("Linked to this specimen under two types"), NA),
    ifelse(review$specimens_disagree & kept & linked,
           paste0(tr$t("Specimens of this tree disagree:"), " ", review$disagreeing_genera), NA),
    ifelse(review$taxonomic_match %in% "different_family",
           tr$t("Family differs from the field identification"), NA),
    ifelse(review$taxonomic_match %in% "same_family",
           tr$t("Genus differs from the field identification"), NA),
    ifelse(review$taxonomic_match %in% "same_genus",
           tr$t("Species differs from the field identification"), NA),
    ifelse(review$source == "not_found",
           dplyr::coalesce(review$match_note, tr$t("Specimen not found in the database")), NA),
    ifelse(!(if ("group_in_batch" %in% names(review)) review$group_in_batch else review$in_batch),
           tr$t("Tree outside the selection"), NA)
  )

  apply(do.call(cbind, parts), 1, function(x) paste(stats::na.omit(x), collapse = "; "))
}


#' Display Table of a Link Review (Internal Helper)
#'
#' @param review Assessed review rows to show
#' @param toggle_input Namespaced input id the tick boxes report to
#' @param tr Translator with a `t()` method
#' @return Data frame ready for `.link_review_datatable()`
#' @keywords internal
.link_review_display <- function(review, toggle_input, tr) {
  esc <- function(x) {
    x <- dplyr::coalesce(as.character(x), "")
    x <- gsub("&", "&amp;", x, fixed = TRUE)
    x <- gsub("<", "&lt;", x, fixed = TRUE)
    x <- gsub(">", "&gt;", x, fixed = TRUE)
    gsub("\"", "&quot;", x, fixed = TRUE)
  }
  kept <- review$keep %in% TRUE
  stored <- review$source %in% c("db", "both")

  if (nrow(review) == 0) {
    return(data.frame(.group = character(), .severity = character(),
                      stringsAsFactors = FALSE))
  }

  tick <- ifelse(
    review$source == "not_found", "",
    sprintf(
      '<input type="checkbox" %s onclick="Shiny.setInputValue(\'%s\', \'%s\', {priority: \'event\'})">',
      ifelse(kept, "checked", ""), toggle_input, review$row_key
    )
  )

  change <- dplyr::case_when(
    review$source == "not_found" ~ "",
    review$source == "new" & kept ~ tr$t("Create"),
    review$source == "new" ~ tr$t("Skip"),
    stored & kept ~ tr$t("Keep"),
    TRUE ~ tr$t("Remove")
  )

  source_label <- dplyr::case_when(
    review$source == "new" ~ tr$t("New"),
    review$source == "both" ~ tr$t("In DB + herbarium column"),
    review$source == "db" ~ tr$t("In DB"),
    TRUE ~ tr$t("Not found")
  )

  match_label <- dplyr::case_when(
    review$taxonomic_match %in% "exact" ~ tr$t("Exact"),
    review$taxonomic_match %in% "same_genus" ~ tr$t("Same genus"),
    review$taxonomic_match %in% "same_family" ~ tr$t("Same family"),
    review$taxonomic_match %in% "different_family" ~ tr$t("Different family"),
    review$taxonomic_match %in% "unknown" ~ "?",
    TRUE ~ ""
  )

  col <- function(name, default = NA) {
    if (name %in% names(review)) review[[name]] else rep(default, nrow(review))
  }
  dot <- " \u00b7 "

  # The row a link is on, when it is another row of the tree
  primary_id <- dplyr::coalesce(as.integer(col("primary_id_n")), review$id_n)
  other_row <- review$id_n != primary_id
  source_label <- ifelse(
    other_row,
    paste0(source_label, dot, tr$t("on"), " ", dplyr::coalesce(review$plot_name, "?"),
           " ", tr$t("tag"), " ", dplyr::coalesce(as.character(review$tag), "?")),
    source_label
  )

  # Field identification, with when it was last changed
  field_from_other <- dplyr::coalesce(as.integer(col("idtax_group_from")), review$id_n) != primary_id
  modif_date <- col("field_modif_date", as.Date(NA))
  modif_note <- ifelse(
    !is.na(modif_date),
    paste0(
      tr$t("changed"), " ", format(modif_date, "%Y-%m-%d"),
      ifelse(is.na(col("field_modif_by")), "", paste0(" ", tr$t("by"), " ", col("field_modif_by"))),
      ifelse(is.na(col("field_before_name")), "",
             paste0(", ", tr$t("before"), ": ", col("field_before_name")))
    ),
    paste0(
      tr$t("no recorded change"),
      ifelse(is.na(col("field_first_census")), "",
             paste0(", ", tr$t("1st census"), " ", col("field_first_census")))
    )
  )
  field_part <- paste0(
    tr$t("field"), ": ", dplyr::coalesce(review$ind_name, "?"), " (", modif_note,
    ifelse(field_from_other,
           paste0(", ", tr$t("from"), " ", dplyr::coalesce(col("field_plot"), "?"), " ",
                  tr$t("tag"), " ", dplyr::coalesce(as.character(col("field_tag")), "?")),
           ""),
    ")"
  )

  # Identification the tree takes, with the determination it rests on
  describe <- function(name, from_specimen, det) {
    paste0(
      dplyr::coalesce(name, "?"),
      ifelse(from_specimen,
             ifelse(is.na(det), paste0(" (", tr$t("specimen"), ")"),
                    paste0(" (", tr$t("det."), " ", det, ")")),
             paste0(" (= ", tr$t("field"), ")"))
    )
  }
  now_part <- describe(review$id_now_name, col("id_now_from_specimen", FALSE) %in% TRUE,
                       col("id_now_det"))
  after_part <- describe(review$id_after_name, col("id_after_from_specimen", FALSE) %in% TRUE,
                         col("id_after_det"))
  id_part <- ifelse(review$id_changes,
                    paste0(tr$t("ID"), ": ", now_part, " \u2192 ", after_part, " \u26a0"),
                    paste0(tr$t("ID"), ": ", now_part))

  in_scope <- col("group_in_batch", NA)
  in_scope <- ifelse(is.na(in_scope), review$in_batch, in_scope)
  group <- paste0(
    dplyr::coalesce(col("primary_plot"), review$plot_name, "?"), dot, tr$t("tag"), " ",
    dplyr::coalesce(as.character(col("primary_tag")), as.character(review$tag), "?"), dot,
    field_part, dot, id_part,
    ifelse(in_scope, "", paste0(dot, tr$t("outside the selection")))
  )

  from <- ifelse(
    is.na(review$original_value), "",
    paste0(esc(review$original_value), " <small>(",
           ifelse(review$source_column %in% "herbarium_nbe_type", "type", "char"),
           ")</small>")
  )

  out <- data.frame(
    .order = seq_len(nrow(review)),
    .group = esc(group),
    .severity = review$severity,
    tick = tick,
    change = change,
    source = source_label,
    link_type = sub("_individual$", "", review$link_type),
    specimen = esc(review$spec_label),
    specimen_taxon = esc(review$spec_name),
    match = match_label,
    det_year = ifelse(is.na(review$det_date), "", format(review$det_date, "%Y")),
    issues = esc(.link_review_issues(review, tr)),
    from = from,
    stringsAsFactors = FALSE
  )

  names(out)[4:13] <- c(
    "\u2713", tr$t("Change"), tr$t("Source"), tr$t("Link type"), tr$t("Specimen"),
    tr$t("Specimen taxon"), tr$t("Match"), tr$t("Det."), tr$t("Issues"),
    tr$t("Herbarium column")
  )
  out
}


#' DT Widget for a Link Review (Internal Helper)
#'
#' Rows are grouped by tree with the RowGroup extension; the group, order and
#' severity columns are hidden, severity colouring whole rows.
#'
#' @param data Data frame from `.link_review_display()`
#' @param tr Translator with a `t()` method
#' @keywords internal
.link_review_datatable <- function(data, tr) {
  if (nrow(data) == 0) {
    return(DT::datatable(data.frame(Message = tr$t("No link to show with these filters")),
                         rownames = FALSE, options = list(dom = "t")))
  }

  change_col <- tr$t("Change")

  DT::datatable(
    data,
    rownames = FALSE,
    escape = FALSE,
    selection = "none",
    extensions = "RowGroup",
    callback = .link_review_keep_scroll_js(),
    class = "compact hover",
    options = list(
      pageLength = 50,
      lengthMenu = c(25, 50, 100, 250),
      scrollX = TRUE,
      dom = "lfrtip",
      rowGroup = list(dataSrc = 1),
      ordering = FALSE,
      columnDefs = list(
        list(visible = FALSE, targets = 0:2),
        list(width = "30px", targets = 3),
        list(className = "dt-center", targets = 3)
      )
    )
  ) %>%
    DT::formatStyle(
      ".severity", target = "row",
      backgroundColor = DT::styleEqual(
        c("error", "warning", "info"),
        c("#f8d7da", "#fff3cd", "#f1f3f5")
      )
    ) %>%
    DT::formatStyle(
      change_col,
      fontWeight = "bold",
      color = DT::styleEqual(
        c(tr$t("Create"), tr$t("Remove"), tr$t("Skip")),
        c("#155724", "#a71d2a", "#6c757d")
      )
    )
}


#' Keep the Scroll Position When the Review Table Redraws (Internal Helper)
#'
#' Ticking a link sends the change to the server, which recomputes the review
#' and reloads the table data in place (`DT::replaceData()`, page kept). While
#' DataTables rebuilds the body and its row groups the page is briefly
#' shorter, and the browser scrolls back to the top. The position (of the page
#' and of the table's horizontal scroll) is recorded when a tick box or a bulk
#' button is pressed, and restored once the table is drawn again.
#'
#' @return A `DT::JS()` callback for `DT::datatable()`
#' @keywords internal
.link_review_keep_scroll_js <- function() {
  DT::JS(
    "var wrapper = $(table.table().container());",
    "var scrollBody = function() { return wrapper.find('.dataTables_scrollBody'); };",
    "var save = function() {",
    "  window.__linkReviewScroll = {y: window.pageYOffset, x: scrollBody().scrollLeft()};",
    "};",
    "wrapper.on('mousedown keydown', 'input[type=checkbox]', save);",
    "$(document).off('mousedown.linkReview keydown.linkReview')",
    "  .on('mousedown.linkReview keydown.linkReview', '.link-review-bulk', save);",
    "table.on('draw.dt', function() {",
    "  var s = window.__linkReviewScroll;",
    "  if (!s) return;",
    "  var restore = function() { window.scrollTo(0, s.y); scrollBody().scrollLeft(s.x); };",
    "  restore();",
    "  setTimeout(function() { restore(); window.__linkReviewScroll = null; }, 50);",
    "});"
  )
}


#' Summary Cards of a Link Review (Internal Helper)
#'
#' @param review Assessed review tibble
#' @param tr Translator with a `t()` method
#' @keywords internal
.link_review_cards <- function(review, tr) {
  plan <- .link_review_plan(review)
  kept <- review$keep %in% TRUE

  card <- function(value, label, colour, width = 2) {
    shiny::column(
      width,
      shiny::div(
        class = "card",
        style = sprintf(
          "padding: 12px; background-color: #f8f9fa; border-left: 4px solid %s; text-align: center; margin-bottom: 10px;",
          colour
        ),
        shiny::h4(value, style = sprintf("margin: 0; color: %s;", colour)),
        shiny::p(label, style = "margin: 5px 0 0 0; color: #6c757d; font-size: 12px;")
      )
    )
  }

  shiny::tagList(
    shiny::h4(tr$t("Review"), style = "margin-top: 10px; margin-bottom: 15px;"),
    shiny::fluidRow(
      card(length(unique(review$id_n[review$in_batch])), tr$t("Trees"), "#007bff"),
      card(nrow(plan$create), tr$t("Links to create"), "#28a745"),
      card(sum(review$source %in% c("db", "both") & kept), tr$t("Stored links kept"), "#6c757d"),
      card(nrow(plan$remove), tr$t("Links to remove"), "#a71d2a"),
      card(nrow(plan$id_changes), tr$t("Trees changing identification"), "#fd7e14"),
      card(plan$n_errors, tr$t("Errors to fix"), if (plan$n_errors > 0) "#dc3545" else "#6c757d")
    ),
    if (any(review$source == "not_found")) {
      shiny::p(
        sprintf(tr$t("%d references were not found among the specimens (shown in grey)."),
                sum(review$source == "not_found")),
        style = "color: #6c757d; font-size: 12px;"
      )
    },
    shiny::hr()
  )
}
