# safe_delete_individuals(): individuals outside the deletion set that point at
# a deleted one through stem_grouping, id_n_previous or id_n_reference

make_linked_db <- function(previous = FALSE, reference = FALSE) {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  DBI::dbWriteTable(con, "data_liste_plots", data.frame(
    id_liste_plots = 1:2, plot_name = c("P", "P_small"),
    stringsAsFactors = FALSE))
  ind <- data.frame(
    id_n = c(1L, 2L, 3L, 4L), id_table_liste_plots_n = c(1L, 1L, 2L, 2L),
    tag = c(45, 46, 1, 2), idtax_n = 1L, original_tax_name = "sp",
    stem_grouping = c(NA, 1L, 1L, NA), stringsAsFactors = FALSE)
  if (previous) ind$id_n_previous <- c(NA, 4L, NA, NA)
  # id 3 (plot 2, the observatory) records the same tree as id 2 (plot 1)
  if (reference) ind$id_n_reference <- c(NA, NA, 2L, NA)
  DBI::dbWriteTable(con, "data_individuals", ind)
  DBI::dbWriteTable(con, "data_traits_measures", data.frame(
    id_trait_measures = integer(0), id_data_individuals = integer(0)))
  DBI::dbWriteTable(con, "data_ind_measures_feat", data.frame(
    id_trait_measures = integer(0)))
  DBI::dbWriteTable(con, "data_link_specimens", data.frame(id_n = integer(0)))
  con
}

delete <- function(con, ...) {
  local_mocked_bindings(test_connection = function(con) TRUE)
  suppressMessages(safe_delete_individuals(con = con, force = TRUE,
                                           verbose = FALSE, ...))
}

ids_left <- function(con) {
  DBI::dbGetQuery(con, "SELECT id_n FROM data_individuals ORDER BY id_n")$id_n
}

n_grouped <- function(con) {
  DBI::dbGetQuery(
    con, "SELECT COUNT(stem_grouping) AS n FROM data_individuals")$n
}

delete_plot <- function(con, ...) {
  local_mocked_bindings(test_connection = function(con) TRUE,
                        .has_plot_hierarchy = function(con) FALSE)
  DBI::dbWriteTable(con, "data_liste_sub_plots", data.frame(
    id_sub_plots = integer(0), id_table_liste_plots = integer(0)))
  DBI::dbExecute(con, "ALTER TABLE data_link_specimens ADD COLUMN id_liste_plots INTEGER")
  suppressMessages(safe_delete_plot(con = con, force = TRUE,
                                    verbose = FALSE, ...))
}

test_that("a main stem of another plot's stem is not deleted by default", {
  skip_if_not_installed("RSQLite")
  con <- make_linked_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_error(delete(con, individual_ids = c(1L, 2L), dry_run = FALSE),
               "id_n: 3")
  expect_equal(ids_left(con), 1:4)
})

test_that("a dry run reports the pointers and changes nothing", {
  skip_if_not_installed("RSQLite")
  con <- make_linked_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  res <- delete(con, individual_ids = 1L, dry_run = TRUE)
  expect_equal(res$counts$linked_individuals, 2)
  expect_equal(ids_left(con), 1:4)
  expect_equal(n_grouped(con), 2)
})

test_that("detach keeps the stems and clears the pointer", {
  skip_if_not_installed("RSQLite")
  con <- make_linked_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  res <- delete(con, individual_ids = c(1L, 2L), dry_run = FALSE,
                linked_individuals = "detach")
  expect_true(res$success)
  expect_equal(res$detached$id_n, 3L)
  expect_equal(ids_left(con), 3:4)
  expect_equal(n_grouped(con), 0)
})

test_that("pointers inside the deletion set are no obstacle", {
  skip_if_not_installed("RSQLite")
  con <- make_linked_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  res <- delete(con, individual_ids = c(1L, 2L, 3L), dry_run = FALSE)
  expect_true(res$success)
  expect_equal(ids_left(con), 4L)
})

test_that("id_n_previous is followed where the column exists", {
  skip_if_not_installed("RSQLite")
  con <- make_linked_db(previous = TRUE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_error(delete(con, individual_ids = 4L, dry_run = FALSE), "id_n: 2")

  plain <- make_linked_db()
  on.exit(DBI::dbDisconnect(plain), add = TRUE)
  expect_true(delete(plain, individual_ids = 4L, dry_run = FALSE)$success)
})

test_that("a pointer that cannot be cleared stops before any deletion", {
  skip_if_not_installed("RSQLite")
  con <- make_linked_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  linked <- .find_linked_individuals(1L, con)
  linked$id_n[1] <- 999L   # a row the UPDATE does not reach
  expect_error(.detach_linked_individuals(linked, con), "Nothing was deleted")
  expect_equal(n_grouped(con), 2)
})

# ---- safe_delete_plot() -----------------------------------------------------

test_that("a plot holding the main stem of another plot is not deleted by default", {
  skip_if_not_installed("RSQLite")
  con <- make_linked_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_error(delete_plot(con, plot_ids = 1L, dry_run = FALSE), "id_n: 3")
  expect_equal(ids_left(con), 1:4)
})

test_that("a plot dry run reports only the pointers from other plots", {
  skip_if_not_installed("RSQLite")
  con <- make_linked_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  res <- delete_plot(con, plot_ids = 1L, dry_run = TRUE)
  # id 2 points at id 1 too, but is in the same plot
  expect_equal(res$counts$linked_individuals, 1)
  expect_equal(n_grouped(con), 2)
})

test_that("detach keeps the stems of the other plot, without the link", {
  skip_if_not_installed("RSQLite")
  con <- make_linked_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  res <- delete_plot(con, plot_ids = 1L, dry_run = FALSE,
                     linked_individuals = "detach")
  expect_true(res$success)
  expect_equal(res$detached$individuals$id_n, 3L)
  expect_equal(ids_left(con), 3:4)
  expect_equal(n_grouped(con), 0)
})

test_that("removing only the individuals of a plot is covered too", {
  skip_if_not_installed("RSQLite")
  con <- make_linked_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_error(delete_plot(con, plot_ids = 1L, dry_run = FALSE,
                           delete_plot = FALSE, delete_subplots = FALSE),
               "id_n: 3")
})

test_that("a plot record alone, or both plots together, are no obstacle", {
  skip_if_not_installed("RSQLite")
  con <- make_linked_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_null(delete_plot(con, plot_ids = 1L, dry_run = TRUE,
                          delete_individuals = FALSE)$counts$linked_individuals)

  both <- make_linked_db()
  on.exit(DBI::dbDisconnect(both), add = TRUE)
  res <- delete_plot(both, plot_ids = 1:2, dry_run = FALSE)
  expect_true(res$success)
  expect_length(ids_left(both), 0)
})

test_that("id_n_previous is followed for a whole plot", {
  skip_if_not_installed("RSQLite")
  con <- make_linked_db(previous = TRUE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # Plot 2 holds id 4, which id 2 of plot 1 used to be
  expect_error(delete_plot(con, plot_ids = 2L, dry_run = FALSE), "id_n: 2")
})


test_that("id_n_reference is followed: a tree's reference is not deleted by default", {
  skip_if_not_installed("RSQLite")
  con <- make_linked_db(reference = TRUE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_error(delete(con, individual_ids = 2L, dry_run = FALSE), "id_n: 3")
  expect_equal(ids_left(con), 1:4)
})

test_that("detach cuts the rows of a deleted reference loose", {
  skip_if_not_installed("RSQLite")
  con <- make_linked_db(reference = TRUE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  res <- delete(con, individual_ids = 2L, dry_run = FALSE,
                linked_individuals = "detach")
  expect_true(res$success)
  expect_equal(ids_left(con), c(1L, 3L, 4L))
  expect_true(is.na(DBI::dbGetQuery(
    con, "SELECT id_n_reference FROM data_individuals WHERE id_n = 3")$id_n_reference))
})

test_that("deleting a row that points at a reference is no obstacle", {
  skip_if_not_installed("RSQLite")
  con <- make_linked_db(reference = TRUE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # id 4 points at nothing and nothing points at it; id 3 points at id 2
  DBI::dbExecute(con, "UPDATE data_individuals SET stem_grouping = NULL WHERE id_n = 3")
  expect_true(delete(con, individual_ids = 3L, dry_run = FALSE)$success)
  expect_equal(ids_left(con), c(1L, 2L, 4L))
})

test_that("id_n_reference is followed for a whole plot", {
  skip_if_not_installed("RSQLite")
  con <- make_linked_db(reference = TRUE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  DBI::dbExecute(con, "UPDATE data_individuals SET stem_grouping = NULL WHERE id_n = 3")
  # Plot 1 holds id 2, the reference of id 3 in plot 2
  expect_error(delete_plot(con, plot_ids = 1L, dry_run = FALSE), "id_n: 3")
})
