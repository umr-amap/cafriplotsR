# update_records() writes all the changed columns of a record in one UPDATE.
# Columns that must move together - id_parent_plot + parent_relation, held by
# chk_plot_parent_relation_paired - were refused when written one statement
# per column (2026-12-04, Loundoungou plot hierarchy).

hierarchy_changes <- function() {
  dplyr::tibble(
    id_liste_plots = c(2, 3, 2, 3, 5),
    column = c("id_parent_plot", "id_parent_plot",
               "parent_relation", "parent_relation", "parent_relation"),
    new_value = list("1", "1", "nested_subsample", "block_member", NA)
  )
}
plots_config <- list(table = "data_liste_plots", id_column = "id_liste_plots")

capture_sql <- function(expr_fun) {
  sql <- character()
  written <- NULL
  testthat::with_mocked_bindings(
    dbExecute = function(con, statement, ...) {
      sql <<- c(sql, as.character(statement)); 1L },
    dbWriteTable = function(con, name, value, ...) { written <<- value; TRUE },
    dbGetQuery = function(con, statement, ...)
      data.frame(column_name = c("id_parent_plot", "parent_relation"),
                 data_type = c("integer", "text")),
    dbRemoveTable = function(...) TRUE,
    .package = "DBI",
    suppressMessages(expr_fun())
  )
  list(sql = sql, written = written)
}

test_that("single path: one UPDATE per record, all its columns", {
  res <- capture_sql(function()
    execute_direct_updates_single(hierarchy_changes(), plots_config, DBI::ANSI()))

  expect_length(res$sql, 3)    # records 2, 3, 5
  rec2 <- res$sql[grepl('"id_liste_plots" = 2', res$sql)]
  expect_length(rec2, 1)
  expect_match(rec2, '"id_parent_plot" = \'1\'')
  expect_match(rec2, '"parent_relation" = \'nested_subsample\'')
  rec5 <- res$sql[grepl('"id_liste_plots" = 5', res$sql)]
  expect_match(rec5, '"parent_relation" = NULL')
  expect_no_match(rec5, "id_parent_plot")
})

test_that("batch path: one UPDATE, flags keep unchanged columns", {
  res <- capture_sql(function()
    execute_direct_updates_batch(hierarchy_changes(), plots_config, DBI::ANSI()))

  expect_length(res$sql, 1)
  expect_match(res$sql, 'CASE WHEN tmp."set__id_parent_plot" THEN tmp."id_parent_plot"::integer ELSE t."id_parent_plot" END',
               fixed = TRUE)
  expect_match(res$sql, 'CASE WHEN tmp."set__parent_relation"', fixed = TRUE)

  w <- res$written[order(res$written$id_liste_plots), ]
  expect_equal(w$id_liste_plots, c(2, 3, 5))
  # record 5 changes its relation only (to NULL): its parent is not touched
  expect_equal(w$set__id_parent_plot, c(TRUE, TRUE, FALSE))
  expect_equal(w$set__parent_relation, c(TRUE, TRUE, TRUE))
  expect_true(is.na(w$parent_relation[3]))
})
