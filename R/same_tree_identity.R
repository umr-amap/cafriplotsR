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
