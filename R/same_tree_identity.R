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
#' @param links Data frame with `id_n`, `id_specimen`, `priority`, `det_date`.
#' @param groups Output of [.same_tree_groups()].
#' @return Tibble `id_n_group`, `id_specimen`, one row per group with a link.
#' @keywords internal
.pick_specimen_per_group <- function(links, groups) {
  links %>%
    dplyr::inner_join(groups %>% dplyr::select(id_n, id_n_group), by = "id_n") %>%
    dplyr::arrange(id_n_group, dplyr::desc(priority), dplyr::desc(det_date)) %>%
    dplyr::group_by(id_n_group) %>%
    dplyr::slice(1) %>%
    dplyr::ungroup() %>%
    dplyr::select(id_n_group, id_specimen)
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
