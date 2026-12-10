# One tree recorded in several inventories
#
# A phenological observatory records canopy trees that also stand in a
# permanent plot. Each inventory keeps its own row of data_individuals; the
# observatory row names the permanent-plot row in `id_n_reference`, and the
# group of a tree is that reference and every row pointing at it.
#
# The column comes from inst/migrations/id_n_reference.R (applied 2026-12-02);
# everything here is a no-op on a database where it has not run. See
# inst/docs/design_note_same_tree_identity.md for the reasoning.


#' Does data_individuals have the id_n_reference column?
#'
#' @param con Database connection or pool to the main database.
#' @return Logical. \code{FALSE} when it cannot be established.
#' @keywords internal
.has_id_n_reference <- function(con) {
  if (is.null(con)) return(FALSE)
  tryCatch(
    "id_n_reference" %in% DBI::dbListFields(con, "data_individuals"),
    error = function(e) FALSE
  )
}


#' Groups of individuals linked through id_n_reference
#'
#' The group of a tree is its reference (the row others name) and every row
#' naming it; an individual with no link is a group of one. Links are few, so
#' every linked row is read in one query and the groups are built here, rather
#' than sending the ids of a whole extraction to the database.
#'
#' **The group's identification without a specimen** (decided 2026-12-03) is
#' the most precise `idtax_n` among its rows, on the scale of
#' [.taxon_precision()] (family < genus < species); on a tie, the reference's.
#' An observatory row identified to *Morinda* therefore names a plot row left
#' unidentified. Precision is read from the taxa database: without `con_taxa`
#' it cannot be ranked, and the reference's `idtax_n` applies.
#'
#' Row-level security may hide some members from the account: the group is then
#' built from the rows it can see.
#'
#' @param individuals Data frame with `id_n` and `idtax_n`.
#' @param con Connection to the main database.
#' @param con_taxa Connection to the taxa database, for the precision of each
#'   identification. Optional.
#' @return Tibble with one row per individual of `individuals` and per member
#'   of their groups not in it: `id_n`, `id_n_group` (the reference's id_n),
#'   `idtax_group` (the identification that governs the group without a
#'   specimen), `idtax_group_from` (the row it is stored on) and `in_input`.
#' @keywords internal
.same_tree_groups <- function(individuals, con, con_taxa = NULL) {
  own <- dplyr::tibble(
    id_n    = as.integer(individuals$id_n),
    idtax_n = as.integer(individuals$idtax_n)
  ) %>%
    dplyr::distinct(id_n, .keep_all = TRUE)

  alone <- own %>%
    dplyr::transmute(id_n, id_n_group = id_n, idtax_group = idtax_n,
                     idtax_group_from = id_n, in_input = TRUE)

  if (nrow(own) == 0 || !.has_id_n_reference(con)) return(alone)

  linked <- tryCatch(
    dplyr::as_tibble(DBI::dbGetQuery(con, "
      SELECT id_n, id_n_reference, idtax_n
        FROM data_individuals
       WHERE id_n_reference IS NOT NULL
          OR id_n IN (SELECT id_n_reference FROM data_individuals
                       WHERE id_n_reference IS NOT NULL)")),
    error = function(e) {
      message("Note: could not read id_n_reference (", conditionMessage(e), ")")
      NULL
    })
  if (is.null(linked) || nrow(linked) == 0) return(alone)

  linked <- linked %>%
    dplyr::mutate(id_n = as.integer(id_n),
                  id_n_reference = as.integer(id_n_reference),
                  idtax_n = as.integer(idtax_n),
                  id_n_group = dplyr::coalesce(id_n_reference, id_n))

  input_groups <- own %>%
    dplyr::left_join(linked %>% dplyr::select(id_n, id_n_group), by = "id_n") %>%
    dplyr::mutate(id_n_group = dplyr::coalesce(id_n_group, id_n))

  extra <- linked %>%
    dplyr::filter(id_n_group %in% input_groups$id_n_group,
                  !id_n %in% own$id_n) %>%
    dplyr::select(id_n, idtax_n, id_n_group)

  rows <- dplyr::bind_rows(
    input_groups %>% dplyr::mutate(in_input = TRUE),
    extra %>% dplyr::mutate(in_input = FALSE)
  )

  # Rank the identifications of the groups with several rows only: a group of
  # one keeps its own, and an extraction of a whole country reads no taxa here
  multi <- rows %>%
    dplyr::add_count(id_n_group, name = "n_rows") %>%
    dplyr::filter(n_rows > 1)
  precision <- .fetch_taxon_names(multi$idtax_n, con_taxa) %>%
    dplyr::select(idtax_n, precision)

  chosen <- multi %>%
    dplyr::filter(!is.na(idtax_n)) %>%
    dplyr::left_join(precision, by = "idtax_n") %>%
    dplyr::mutate(is_reference = id_n == id_n_group,
                  precision = dplyr::coalesce(precision, -1L)) %>%
    dplyr::arrange(id_n_group, dplyr::desc(precision),
                   dplyr::desc(is_reference), id_n) %>%
    dplyr::group_by(id_n_group) %>%
    dplyr::slice(1) %>%
    dplyr::ungroup() %>%
    dplyr::select(id_n_group, idtax_group = idtax_n, idtax_group_from = id_n)

  rows %>%
    dplyr::left_join(chosen, by = "id_n_group") %>%
    dplyr::mutate(
      idtax_group_from = dplyr::if_else(is.na(idtax_group), id_n, idtax_group_from),
      idtax_group      = dplyr::coalesce(idtax_group, idtax_n)) %>%
    dplyr::select(id_n, id_n_group, idtax_group, idtax_group_from, in_input)
}


#' The specimen that governs each group
#'
#' The rule `merge_individuals_taxa()` applies per individual, applied to the
#' links of every member of a group: highest link priority, then most recent
#' determination. A specimen collected on the observatory row of a tree was
#' collected from that tree, and governs its permanent-plot row too.
#'
#' @param links Data frame with `id_n`, `id_specimen`, `priority`, `det_date`,
#'   and optionally `linktype` (from `linktypelist`).
#' @param groups Output of [.same_tree_groups()].
#' @return Tibble `id_n_group`, `id_specimen`, one row per group with a link,
#'   plus `specimen_link_type` (the chosen link's `linktype`) when `links` has
#'   `linktype`.
#' @keywords internal
.pick_specimen_per_group <- function(links, groups) {
  links %>%
    dplyr::inner_join(groups %>% dplyr::select(id_n, id_n_group), by = "id_n") %>%
    dplyr::arrange(id_n_group, dplyr::desc(priority), dplyr::desc(det_date)) %>%
    dplyr::group_by(id_n_group) %>%
    dplyr::slice(1) %>%
    dplyr::ungroup() %>%
    dplyr::select(id_n_group, id_specimen,
                  dplyr::any_of(c(specimen_link_type = "linktype")))
}


#' The other rows of the tree of each individual
#'
#' @param individual_ids Integer vector of requested individuals.
#' @param con Connection to the main database.
#' @return Tibble `id_n` (a requested individual) and `id_n_source` (another
#'   row of its tree), one row per pair; empty when nothing is linked or the
#'   column does not exist.
#' @keywords internal
.same_tree_sources <- function(individual_ids, con) {
  empty <- dplyr::tibble(id_n = integer(0), id_n_source = integer(0))
  if (length(individual_ids) == 0) return(empty)

  groups <- .same_tree_groups(
    dplyr::tibble(id_n = individual_ids, idtax_n = NA_integer_), con)

  groups %>%
    dplyr::filter(in_input) %>%
    dplyr::select(id_n, id_n_group) %>%
    dplyr::inner_join(groups %>% dplyr::select(id_n_source = id_n, id_n_group),
                      by = "id_n_group", relationship = "many-to-many") %>%
    dplyr::filter(id_n != id_n_source) %>%
    dplyr::select(id_n, id_n_source)
}


#' Give each individual the measurements of the other rows of its tree
#'
#' A measurement borrowed from another row is copied onto the requested
#' individual (`id_data_individuals`), and `id_n_source` says which row it was
#' recorded on (`NA` for the individual's own). It keeps everything else it was
#' recorded with - its plot (`id_table_liste_plots`), its census
#' (`id_sub_plots`), its date - so a shared measurement is never mistaken for
#' one of the plot's own.
#'
#' Census-linked measurements of another row are shared only when
#' `share_census` is `TRUE`: a diameter measured in the observatory is not one
#' of the permanent plot's censuses, and must not enter its census series, its
#' census selection or its computations (decided 2026-12-03, design note §5).
#'
#' @param raw_data Measurements as read by [fetch_trait_measurements()], for
#'   the requested individuals and the rows of `sources`.
#' @param individual_ids Requested individuals.
#' @param sources Output of [.same_tree_sources()].
#' @param share_census Logical. Share census-linked measurements too.
#' @return `raw_data` restricted to the requested individuals, with the
#'   borrowed measurements added and the column `id_n_source`.
#' @keywords internal
.share_same_tree_measurements <- function(raw_data, individual_ids, sources,
                                          share_census = FALSE) {
  own <- raw_data %>%
    dplyr::filter(id_data_individuals %in% individual_ids) %>%
    dplyr::mutate(id_n_source = NA_integer_)

  if (nrow(sources) == 0) return(own)

  borrowed <- raw_data %>%
    dplyr::inner_join(sources, by = c("id_data_individuals" = "id_n_source"),
                      relationship = "many-to-many") %>%
    dplyr::mutate(id_n_source = as.integer(id_data_individuals),
                  id_data_individuals = id_n) %>%
    dplyr::select(-id_n)

  if (!share_census) {
    borrowed <- borrowed %>% dplyr::filter(is.na(id_sub_plots))
  }

  dplyr::bind_rows(own, borrowed)
}


# ============================================================
# Extractions holding several rows of one tree
# ============================================================

#' Warn when an extraction holds several rows of the same tree
#'
#' The observatory row and the permanent-plot row of a tree are two rows of
#' one tree: a count of stems or a total of basal area taken across both counts
#' it twice. Pairs of plots already linked by the plot hierarchy are reported by
#' [.warn_overlapping_plot_links()]; this warning covers the trees whose rows sit
#' in plots with no such link.
#'
#' @param individuals Extraction with `id_n`, `id_n_group` and
#'   `id_table_liste_plots_n` (wide or long).
#' @param edges The result of [.plot_link_edges()], or `NULL`.
#' @param max_show Integer, how many pairs of plots to name.
#' @return Invisibly, the trees reported (`id_n_group`, `n_rows`, `plots`).
#' @keywords internal
.warn_same_tree_in_extraction <- function(individuals, edges = NULL, max_show = 5L) {
  need <- c("id_n", "id_n_group", "id_table_liste_plots_n")
  if (!is.data.frame(individuals) || !all(need %in% names(individuals))) {
    return(invisible(NULL))
  }

  rows <- individuals %>%
    dplyr::distinct(id_n, id_n_group, id_table_liste_plots_n) %>%
    dplyr::filter(!is.na(id_n_group))
  multi <- rows %>%
    dplyr::group_by(id_n_group) %>%
    dplyr::filter(dplyr::n_distinct(id_n) > 1) %>%
    dplyr::ungroup()
  if (nrow(multi) == 0) return(invisible(NULL))

  # Pairs of plots of each tree, minus the pairs the plot hierarchy covers
  pairs <- multi %>%
    dplyr::inner_join(multi, by = "id_n_group", suffix = c("_a", "_b"),
                      relationship = "many-to-many") %>%
    dplyr::filter(id_table_liste_plots_n_a < id_table_liste_plots_n_b) %>%
    dplyr::distinct(id_n_group, plot_a = id_table_liste_plots_n_a,
                    plot_b = id_table_liste_plots_n_b)
  if (!is.null(edges) && nrow(edges) > 0) {
    linked <- edges %>%
      dplyr::transmute(plot_a = pmin(plot_id, linked_plot_id),
                       plot_b = pmax(plot_id, linked_plot_id)) %>%
      dplyr::distinct()
    pairs <- pairs %>% dplyr::anti_join(linked, by = c("plot_a", "plot_b"))
  }
  if (nrow(pairs) == 0) return(invisible(NULL))

  trees <- unique(pairs$id_n_group)
  cli::cli_alert_warning(
    "{length(trees)} tree{?s} {?is/are} returned more than once, as rows of
     different inventories linked by {.field id_n_reference}. Totals taken
     across them count {?this tree/these trees} twice."
  )
  by_pair <- pairs %>% dplyr::count(plot_a, plot_b, name = "n_trees")
  shown <- utils::head(by_pair, max_show)
  cli::cli_ul(sprintf("plots %s and %s: %s tree(s)", shown$plot_a,
                      shown$plot_b, shown$n_trees))
  if (nrow(by_pair) > max_show) {
    cli::cli_alert_info("... and {nrow(by_pair) - max_show} more pair(s) of plots.")
  }
  cli::cli_alert_info(
    "The column {.field id_n_group} gives the tree each row belongs to; keep one
     row per tree before aggregating."
  )
  invisible(pairs)
}


# ============================================================
# Checking the links
# ============================================================

#' Check the links between rows of the same tree
#'
#' Lists what a person should look at in the groups of rows linked by
#' `data_individuals.id_n_reference` (one physical tree recorded in several
#' inventories). Nothing is changed. Taxonomy never blocks a link: these are
#' things to review, not errors.
#'
#' @param plot_name Character vector, optional. Only the trees with a row in
#'   these plots.
#' @param con Connection to the main database. Created when `NULL`.
#' @param con_taxa Connection to the taxa database, for taxon names and
#'   precision. Optional: without it, identifications are compared on their
#'   accepted ids only.
#' @return Invisibly, a list of tibbles:
#'   \describe{
#'     \item{`summary`}{One row per check, with the number of trees concerned.}
#'     \item{`chains`}{Rows pointing at a row that itself points elsewhere.
#'       The database trigger forbids them; any found predate it.}
#'     \item{`reference_not_visible`}{Rows whose reference this account cannot
#'       read (row-level security): their tree is resolved without it.}
#'     \item{`same_plot`}{Trees with two rows in the same plot: a duplicate to
#'       merge, not a link to keep.}
#'     \item{`identification`}{Trees whose rows carry different accepted
#'       identifications, with the one that governs the tree.}
#'     \item{`specimens`}{Trees with several specimens at the highest link
#'       priority that disagree.}
#'     \item{`measurements`}{The same feature measured on the same date on two
#'       rows of a tree, with different values.}
#'   }
#' @examples
#' \dontrun{
#' res <- check_same_tree_links(plot_name = "bouamir_pheno_observatory")
#' res$identification
#' }
#' @export
check_same_tree_links <- function(plot_name = NULL, con = NULL, con_taxa = NULL) {

  if (is.null(con)) con <- call.mydb()
  cli::cli_h2("Links between rows of the same tree (id_n_reference)")

  empty_out <- list(summary = dplyr::tibble(check = character(0), n_trees = integer(0)))
  if (!.has_id_n_reference(con)) {
    cli::cli_alert_info("No id_n_reference column in this database: nothing to check")
    return(invisible(empty_out))
  }

  rows <- dplyr::as_tibble(DBI::dbGetQuery(con, "
    SELECT i.id_n, i.id_n_reference, i.idtax_n, i.tag,
           i.id_table_liste_plots_n, p.plot_name
      FROM data_individuals i
      LEFT JOIN data_liste_plots p ON p.id_liste_plots = i.id_table_liste_plots_n
     WHERE i.id_n_reference IS NOT NULL
        OR i.id_n IN (SELECT id_n_reference FROM data_individuals
                       WHERE id_n_reference IS NOT NULL)")) %>%
    dplyr::mutate(dplyr::across(c(id_n, id_n_reference, idtax_n,
                                  id_table_liste_plots_n), as.integer),
                  id_n_group = dplyr::coalesce(id_n_reference, id_n))

  if (!is.null(plot_name)) {
    keep <- unique(rows$id_n_group[rows$plot_name %in% plot_name])
    rows <- rows %>% dplyr::filter(id_n_group %in% keep)
  }
  if (nrow(rows) == 0) {
    cli::cli_alert_info("No linked row")
    return(invisible(empty_out))
  }

  # -- structure ----------------------------------------------------------------
  chains <- rows %>%
    dplyr::filter(!is.na(id_n_reference)) %>%
    dplyr::inner_join(rows %>% dplyr::select(id_n, ref_of_ref = id_n_reference),
                      by = c("id_n_reference" = "id_n")) %>%
    dplyr::filter(!is.na(ref_of_ref))

  reference_not_visible <- rows %>%
    dplyr::filter(!is.na(id_n_reference), !id_n_reference %in% rows$id_n) %>%
    dplyr::select(id_n, id_n_reference, plot_name, tag)

  same_plot <- rows %>%
    dplyr::group_by(id_n_group, id_table_liste_plots_n) %>%
    dplyr::filter(dplyr::n() > 1) %>%
    dplyr::ungroup() %>%
    dplyr::select(id_n_group, id_n, plot_name, tag, idtax_n)

  # -- identification -------------------------------------------------------------
  accepted <- tryCatch(
    dplyr::as_tibble(DBI::dbGetQuery(con, glue::glue_sql(
      "SELECT idtax_n, idtax_good_n FROM table_idtax WHERE idtax_n IN ({ids*})",
      ids = unique(stats::na.omit(rows$idtax_n)), .con = con))),
    error = function(e) dplyr::tibble(idtax_n = integer(0), idtax_good_n = integer(0)))
  rows <- rows %>%
    dplyr::left_join(accepted %>% dplyr::mutate(dplyr::across(dplyr::everything(), as.integer)),
                     by = "idtax_n") %>%
    dplyr::mutate(idtax_accepted = dplyr::coalesce(idtax_good_n, idtax_n)) %>%
    dplyr::select(-idtax_good_n)

  groups <- .same_tree_groups(rows %>% dplyr::select(id_n, idtax_n), con, con_taxa)
  names_tbl <- .fetch_taxon_names(c(rows$idtax_n, rows$idtax_accepted), con_taxa) %>%
    dplyr::select(idtax_n, taxon_name, precision)

  identification <- rows %>%
    dplyr::group_by(id_n_group) %>%
    dplyr::filter(dplyr::n_distinct(idtax_accepted, na.rm = TRUE) > 1) %>%
    dplyr::ungroup() %>%
    dplyr::left_join(groups %>% dplyr::select(id_n, idtax_group, idtax_group_from),
                     by = "id_n") %>%
    dplyr::left_join(names_tbl, by = c("idtax_accepted" = "idtax_n")) %>%
    dplyr::mutate(governs = id_n == idtax_group_from) %>%
    dplyr::select(id_n_group, id_n, plot_name, tag, idtax_n, idtax_accepted,
                  dplyr::any_of(c("taxon_name", "precision")), governs) %>%
    dplyr::arrange(id_n_group, dplyr::desc(governs))

  # -- specimens --------------------------------------------------------------------
  specimens <- tryCatch({
    links <- dplyr::as_tibble(DBI::dbGetQuery(con, glue::glue_sql("
      SELECT ls.id_n, ls.id_specimen, s.idtax_n AS idtax_specimen,
             COALESCE(lt.priority, 0) AS priority
        FROM data_link_specimens ls
        LEFT JOIN specimens s ON s.id_specimen = ls.id_specimen
        LEFT JOIN linktypelist lt ON lt.id_linktype = ls.id_linktype
       WHERE ls.id_n IN ({ids*})", ids = rows$id_n, .con = con)))
    links %>%
      dplyr::mutate(id_n = as.integer(id_n)) %>%
      dplyr::inner_join(rows %>% dplyr::select(id_n, id_n_group, plot_name), by = "id_n") %>%
      dplyr::group_by(id_n_group) %>%
      dplyr::filter(priority == max(priority)) %>%
      dplyr::filter(dplyr::n_distinct(idtax_specimen, na.rm = TRUE) > 1) %>%
      dplyr::ungroup() %>%
      dplyr::arrange(id_n_group)
  }, error = function(e) {
    message("Note: could not read specimen links (", conditionMessage(e), ")")
    dplyr::tibble(id_n_group = integer(0))
  })

  # -- measurements ------------------------------------------------------------------
  measurements <- tryCatch({
    tm <- dplyr::as_tibble(DBI::dbGetQuery(con, glue::glue_sql("
      SELECT tm.id_trait_measures, tm.id_data_individuals AS id_n, tl.trait,
             tm.traitvalue, tm.traitvalue_char, tm.year, tm.month, tm.day
        FROM data_traits_measures tm
        LEFT JOIN traitlist tl ON tl.id_trait = tm.traitid
       WHERE tm.id_data_individuals IN ({ids*})
         AND tm.year IS NOT NULL", ids = rows$id_n, .con = con)))
    tm %>%
      dplyr::mutate(id_n = as.integer(id_n),
                    value = dplyr::coalesce(as.character(round(traitvalue, 6)),
                                            trimws(traitvalue_char))) %>%
      dplyr::inner_join(rows %>% dplyr::select(id_n, id_n_group, plot_name), by = "id_n") %>%
      dplyr::group_by(id_n_group, trait, year, month, day) %>%
      dplyr::filter(dplyr::n_distinct(id_n) > 1, dplyr::n_distinct(value) > 1) %>%
      dplyr::ungroup() %>%
      dplyr::select(id_n_group, id_n, plot_name, trait, year, month, day,
                    traitvalue, traitvalue_char, id_trait_measures) %>%
      dplyr::arrange(id_n_group, trait, year, month, day)
  }, error = function(e) {
    message("Note: could not read measurements (", conditionMessage(e), ")")
    dplyr::tibble(id_n_group = integer(0))
  })

  # -- report ---------------------------------------------------------------------------
  n_trees <- function(x) length(unique(x$id_n_group %||% integer(0)))
  summary <- dplyr::tibble(
    check = c("chains", "reference_not_visible", "same_plot",
              "identification", "specimens", "measurements"),
    n_trees = c(
      length(unique(chains$id_n_reference)),
      length(unique(reference_not_visible$id_n_reference)),
      n_trees(same_plot), n_trees(identification),
      n_trees(specimens), n_trees(measurements))
  )

  cli::cli_alert_info(
    "{length(unique(rows$id_n_group))} tree{?s} with linked rows ({nrow(rows)} rows)")
  for (i in seq_len(nrow(summary))) {
    if (summary$n_trees[i] == 0) {
      cli::cli_alert_success("{summary$check[i]}: none")
    } else {
      cli::cli_alert_warning("{summary$check[i]}: {summary$n_trees[i]} tree{?s}")
    }
  }

  invisible(list(
    summary = summary,
    chains = chains,
    reference_not_visible = reference_not_visible,
    same_plot = same_plot,
    identification = identification,
    specimens = specimens,
    measurements = measurements
  ))
}


# ============================================================
# Setting the links
# ============================================================

#' Link the rows of two plots that record the same trees
#'
#' For a plot whose trees also stand in another plot - a phenological
#' observatory inside a permanent plot - each row of `from_plot` is given, in
#' `data_individuals.id_n_reference`, the row of `to_plot` that records the same
#' tree. Run it after importing whichever of the two plots arrives second; the
#' direction is always the same: `from_plot` holds the rows that point,
#' `to_plot` the references.
#'
#' Rows are matched on their tag as written in the field (`tag_label`, through
#' `.individual_tag_key()`), or on explicit pairs. A link is written only for a
#' one-to-one match; everything else is returned for review and left unlinked.
#' The taxonomy of the two rows is compared but never blocks a link.
#'
#' @param from_plot Character. Plot whose rows point (the observatory).
#' @param to_plot Character. Plot whose rows stand for the trees (the
#'   permanent plot).
#' @param pairs Optional data frame with columns `from_tag` and `to_tag`, when
#'   the two inventories number the trees differently. Without it, rows are
#'   matched on identical tags.
#' @param con Connection to the main database. Created when `NULL`.
#' @param dry_run Logical. When `TRUE` (default), nothing is written.
#' @return Invisibly, a list of tibbles: `linked` (the links written, or to
#'   write), `unmatched` (rows of `from_plot` with no counterpart), `ambiguous`
#'   (several counterparts), `conflicts` (rows already linked elsewhere, or
#'   whose link would make a chain) and `taxonomy` (links whose two rows carry
#'   different identifications).
#' @examples
#' \dontrun{
#' # The full inventory of a DynAfFor plot arrives after the observatory
#' link_same_tree(from_plot = "loundoungou_pheno_observatory",
#'                to_plot = "loundoungou_P1Ouest")
#' }
#' @export
link_same_tree <- function(from_plot, to_plot, pairs = NULL, con = NULL,
                           dry_run = TRUE) {

  stopifnot(is.character(from_plot), length(from_plot) == 1,
            is.character(to_plot), length(to_plot) == 1, from_plot != to_plot)
  if (is.null(con)) con <- call.mydb()
  if (!.has_id_n_reference(con)) {
    cli::cli_abort("No id_n_reference column: apply inst/migrations/id_n_reference.R first.")
  }

  label_col <- if ("tag_label" %in% DBI::dbListFields(con, "data_individuals")) {
    ", i.tag_label" } else ""
  fetch <- function(plot) {
    dplyr::as_tibble(DBI::dbGetQuery(con, glue::glue_sql(paste0("
      SELECT i.id_n, i.tag", label_col, ", i.idtax_n, i.id_n_reference
        FROM data_individuals i
        JOIN data_liste_plots p ON p.id_liste_plots = i.id_table_liste_plots_n
       WHERE p.plot_name = {plot}"), .con = con))) %>%
      dplyr::mutate(key = .individual_tag_key(.))
  }
  from <- fetch(from_plot)
  to   <- fetch(to_plot)
  if (nrow(from) == 0) cli::cli_abort("No individual in {.val {from_plot}}.")
  if (nrow(to) == 0)   cli::cli_abort("No individual in {.val {to_plot}}.")

  if (!is.null(pairs)) {
    stopifnot(all(c("from_tag", "to_tag") %in% names(pairs)))
    map <- dplyr::tibble(key = .normalize_tag(as.character(pairs$from_tag)),
                         to_key = .normalize_tag(as.character(pairs$to_tag)))
    from <- from %>% dplyr::inner_join(map, by = "key")
  } else {
    from <- from %>% dplyr::mutate(to_key = key)
  }

  matched <- from %>%
    dplyr::select(id_n, tag, to_key, idtax_n, id_n_reference) %>%
    dplyr::left_join(
      to %>% dplyr::select(id_n_to = id_n, to_key = key, idtax_to = idtax_n,
                           to_reference = id_n_reference),
      by = "to_key", relationship = "many-to-many") %>%
    dplyr::add_count(id_n, name = "n_candidates")

  unmatched <- matched %>% dplyr::filter(is.na(id_n_to)) %>%
    dplyr::select(id_n, tag)
  ambiguous <- matched %>% dplyr::filter(!is.na(id_n_to), n_candidates > 1) %>%
    dplyr::select(id_n, tag, id_n_to)
  one <- matched %>% dplyr::filter(!is.na(id_n_to), n_candidates == 1)

  # Two rows of from_plot on the same tree of to_plot: a duplicate to merge
  dup_target <- one %>% dplyr::add_count(id_n_to, name = "n_from") %>%
    dplyr::filter(n_from > 1)
  # Referenced by other rows: from-rows that are references cannot point
  referenced <- if (nrow(one) == 0) integer(0) else
    DBI::dbGetQuery(con, glue::glue_sql(
      "SELECT DISTINCT id_n_reference FROM data_individuals
        WHERE id_n_reference IN ({ids*})", ids = one$id_n, .con = con))$id_n_reference

  conflicts <- dplyr::bind_rows(
    one %>% dplyr::filter(!is.na(id_n_reference), id_n_reference != id_n_to) %>%
      dplyr::mutate(problem = "already linked to another row"),
    one %>% dplyr::filter(!is.na(to_reference)) %>%
      dplyr::mutate(problem = "the plot row itself points elsewhere (chain)"),
    one %>% dplyr::filter(id_n %in% referenced) %>%
      dplyr::mutate(problem = "other rows point at this row (chain)"),
    dup_target %>% dplyr::mutate(problem = "several rows on the same tree: merge them first")
  ) %>%
    dplyr::distinct(id_n, .keep_all = TRUE) %>%
    dplyr::select(id_n, tag, id_n_to, problem)

  already <- one %>% dplyr::filter(!is.na(id_n_reference), id_n_reference == id_n_to)
  linked <- one %>%
    dplyr::filter(!id_n %in% conflicts$id_n, !id_n %in% already$id_n) %>%
    dplyr::select(id_n, tag, id_n_reference = id_n_to, idtax_n, idtax_to)
  taxonomy <- linked %>% dplyr::filter(!is.na(idtax_n), !is.na(idtax_to),
                                       idtax_n != idtax_to)

  cli::cli_h2("Same-tree links: {from_plot} -> {to_plot}")
  cli::cli_bullets(c(
    "*" = "{nrow(from)} row{?s} to match; {nrow(linked)} link{?s} to write",
    "*" = "{nrow(already)} already linked",
    "!" = "{nrow(unmatched)} unmatched, {length(unique(ambiguous$id_n))} ambiguous, {nrow(conflicts)} in conflict",
    "i" = "{nrow(taxonomy)} link{?s} between rows identified differently (identification is then resolved over the tree)"))

  if (nrow(linked) > 0) {
    update_records(linked %>% dplyr::select(id_n, id_n_reference),
                   table_type = "individuals", method = "batch",
                   execute = !dry_run, interactive = FALSE, con = con)
  }
  if (dry_run) cli::cli_alert_info("Dry run: nothing written. Re-run with {.code dry_run = FALSE}.")

  invisible(list(linked = linked, unmatched = unmatched, ambiguous = ambiguous,
                 conflicts = conflicts, taxonomy = taxonomy))
}
