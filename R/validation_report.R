# What a user takes away from the validation step of the import wizard
#
# The messages shown on screen quote a few stems each and are gone once the app
# is closed. The report holds them with the complete list of stems behind them.


#' Table of the stems linked to a main stem of the parent plot
#'
#' One row per stem, whether or not its link resolves and whether or not there
#' is something to review, so that the links can be checked one by one.
#'
#' @param data Individuals data frame.
#' @param links \code{links} of \code{.resolve_main_stems()}.
#' @param child_quadrat Quadrat of each row of \code{links}.
#' @param facts \code{.fetch_main_stem_facts()} of the named stems, one row per
#'   row of \code{links}.
#' @param comparison \code{.compare_main_stem_taxa()}, one per row of
#'   \code{links}.
#' @param dbh_min Diameter (cm) from which a stem belongs to the parent plot.
#' @param con_taxa Connection or pool to the taxa database, or \code{NULL}.
#' @return Data frame. \code{main_idtax_n} is the identification of the main
#'   stem after \code{.fetch_stem_identification()}, and
#'   \code{main_identified_by} where it comes from. \code{to_review} names the checks the stem fails;
#'   \code{row} is its row in the imported table, header excluded.
#' @keywords internal
.main_stem_link_table <- function(data, links, child_quadrat, facts, comparison,
                                  dbh_min = 10, con_taxa = NULL) {

  column <- function(x) {
    if (x %in% names(data)) data[[x]][links$row] else rep(NA, nrow(links))
  }
  idtax <- suppressWarnings(as.integer(column("idtax_n")))
  q_child <- .quadrat_root(child_quadrat)
  q_main  <- .quadrat_root(facts$quadrat)

  checks <- list(
    "link not resolved"    = links$status != "ok",
    "quadrat"              = !is.na(q_child) & !is.na(q_main) & q_child != q_main,
    "diameter"             = !is.na(facts$stem_diameter) &
      facts$stem_diameter < dbh_min,
    "main stem dead"       = facts$stem_status %in% c("dead", "presumed_dead"),
    "identification"       = comparison %in% "different",
    "identification level" = comparison %in% "compatible"
  )
  to_review <- vapply(seq_len(nrow(links)), function(i) {
    paste(names(checks)[vapply(checks, `[`, logical(1), i)], collapse = "; ")
  }, character(1))

  data.frame(
    row               = links$row,
    plot_name         = links$plot_name,
    tag               = links$tag,
    quadrat           = child_quadrat,
    original_tax_name = as.character(column("original_tax_name")),
    idtax_n           = idtax,
    taxon             = .taxon_labels(idtax, con_taxa),
    main_plot         = links$parent_plot,
    main_tag          = links$main_tag,
    main_quadrat      = facts$quadrat,
    main_diameter     = facts$stem_diameter,
    main_status       = facts$stem_status,
    main_idtax_n      = links$main_idtax,
    main_taxon        = .taxon_labels(links$main_idtax, con_taxa),
    main_identified_by = if ("main_source" %in% names(links)) {
      links$main_source
    } else {
      rep(NA_character_, nrow(links))
    },
    main_id_n         = links$named_id,
    grouped_under_id_n = links$main_id,
    from_group        = links$inherited,
    link              = links$status,
    comparison        = comparison,
    to_review         = to_review,
    stringsAsFactors  = FALSE
  )
}


#' Table of the identifications of the stems of one plot's multi-stem groups
#'
#' @param data Individuals data frame with \code{multi_tiges_id}.
#' @param con_taxa Connection or pool to the taxa database, or \code{NULL}.
#' @return Data frame, one row per secondary stem whose main stem is in the
#'   same table, with the columns of \code{.main_stem_link_table()} it can fill.
#' @keywords internal
.multi_stem_table <- function(data, con_taxa = NULL) {

  needed <- c("plot_name", "tag", "multi_tiges_id", "idtax_n")
  if (!all(needed %in% names(data))) return(NULL)

  tag  <- .normalize_tag(data$tag)
  lead <- .normalize_tag(data$multi_tiges_id)
  main <- match(paste(data$plot_name, lead), paste(data$plot_name, tag))
  main[is.na(lead)] <- NA
  rows <- which(!is.na(main) & main != seq_along(main))
  if (length(rows) == 0) return(NULL)

  main <- main[rows]
  idtax <- suppressWarnings(as.integer(data$idtax_n))
  name <- if ("original_tax_name" %in% names(data)) {
    as.character(data$original_tax_name)
  } else {
    rep(NA_character_, nrow(data))
  }

  data.frame(
    row               = rows,
    plot_name         = as.character(data$plot_name)[rows],
    tag               = tag[rows],
    original_tax_name = name[rows],
    idtax_n           = idtax[rows],
    taxon             = .taxon_labels(idtax[rows], con_taxa),
    main_plot         = as.character(data$plot_name)[main],
    main_tag          = tag[main],
    main_idtax_n      = idtax[main],
    main_taxon        = .taxon_labels(idtax[main], con_taxa),
    main_identified_by = "tree",
    comparison        = .compare_main_stem_taxa(idtax[rows], idtax[main], con_taxa),
    stringsAsFactors  = FALSE
  )
}


#' Stems identified otherwise than the main stem of their tree
#'
#' @param links \code{.main_stem_link_table()} or \code{NULL}.
#' @param groups \code{.multi_stem_table()} or \code{NULL}.
#' @return Data frame, contradictions first, then differences of level; no row
#'   when there is none.
#' @keywords internal
.identification_table <- function(links = NULL, groups = NULL) {

  cols <- c("row", "plot_name", "tag", "original_tax_name", "idtax_n", "taxon",
            "main_plot", "main_tag", "main_idtax_n", "main_taxon",
            "main_identified_by", "comparison")
  parts <- Filter(function(x) !is.null(x) && nrow(x) > 0, list(links, groups))
  out <- do.call(rbind, lapply(parts, function(x) x[, cols, drop = FALSE]))
  if (is.null(out)) return(NULL)

  out <- out[out$comparison %in% c("different", "compatible"), , drop = FALSE]
  # A stem of a group linked to the parent plot can be in both tables
  out <- out[!duplicated(out[c("row", "main_plot", "main_tag")]), , drop = FALSE]
  out <- out[order(out$comparison != "different", out$row), , drop = FALSE]
  out$comparison <- c(different = "different",
                      compatible = "different level")[out$comparison]
  rownames(out) <- NULL
  out
}


#' Accepted names of a set of taxa, for a table
#'
#' @param idtax Integer vector.
#' @param con_taxa Connection or pool to the taxa database, or \code{NULL}.
#' @return Character vector, \code{NA} where the name cannot be read.
#' @keywords internal
.taxon_labels <- function(idtax, con_taxa = NULL) {
  idtax <- .resolve_idtax(idtax, .fetch_accepted_idtax(idtax, con_taxa))
  taxa <- .fetch_taxon_names(idtax, con_taxa)
  as.character(taxa$taxon_name[match(idtax, taxa$idtax_n)])
}


#' Sheets of the validation report
#'
#' @param result Result of \code{validate_individual_data()} or
#'   \code{validate_plot_metadata()}.
#' @return Named list of data frames, for \code{writexl::write_xlsx()}. Tables
#'   without rows are left out, except the summary.
#' @keywords internal
.validation_report_sheets <- function(result) {

  s <- result$summary
  s <- s[lengths(s) == 1]
  summary <- data.frame(
    item  = c("date", names(s)),
    value = c(format(Sys.time(), "%Y-%m-%d %H:%M"),
              vapply(s, as.character, character(1))),
    stringsAsFactors = FALSE, row.names = NULL
  )

  sheets <- c(
    list(errors = result$errors, warnings = result$warnings),
    list(identifications = result$details$identifications,
         main_stem_links = result$details$main_stem_links,
         corrections = result$changes_made)
  )
  sheets <- Filter(function(x) is.data.frame(x) && nrow(x) > 0, sheets)

  lapply(c(list(summary = summary), sheets), function(x) {
    x <- as.data.frame(x, stringsAsFactors = FALSE)
    for (col in names(x)) {
      if (is.list(x[[col]])) {
        x[[col]] <- vapply(x[[col]], function(v) {
          paste(as.character(v), collapse = "; ")
        }, character(1))
      }
      # The longest text an Excel cell can hold
      if (is.character(x[[col]])) x[[col]] <- substr(x[[col]], 1, 32767)
    }
    x
  })
}
