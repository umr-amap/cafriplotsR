# One tree recorded in several inventories: id_n_reference
# (inst/docs/design_note_same_tree_identity.md)

make_ref_db <- function(column = TRUE) {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  ind <- data.frame(id_n = 1:3, tag = c(1, 2, 3), stringsAsFactors = FALSE)
  if (column) ind$id_n_reference <- NA_integer_
  DBI::dbWriteTable(con, "data_individuals", ind)
  con
}

test_that(".has_id_n_reference() follows the migration", {
  skip_if_not_installed("RSQLite")
  with_col <- make_ref_db(column = TRUE)
  on.exit(DBI::dbDisconnect(with_col), add = TRUE)
  without <- make_ref_db(column = FALSE)
  on.exit(DBI::dbDisconnect(without), add = TRUE)

  expect_true(.has_id_n_reference(with_col))
  expect_false(.has_id_n_reference(without))
  expect_false(.has_id_n_reference(NULL))
})

test_that("update_records() accepts id_n_reference for individuals", {
  seen <- NULL
  local_mocked_bindings(
    get_column_routing = function(table_type, con) list(
      table = "data_individuals",
      id_column = "id_n",
      direct_columns = c("plot_name", "tag"),
      update_columns = c("stem_grouping", "id_n_reference"),
      feature_columns = character(0)
    ),
    detect_direct_changes = function(data, columns, config, con, ...) {
      seen <<- columns
      data.frame()
    }
  )

  expect_no_error(suppressMessages(update_records(
    data.frame(id_n = 334972L, id_n_reference = 297340L),
    table_type = "individuals", execute = FALSE,
    con = structure(list(), class = "fake"), interactive = FALSE
  )))
  expect_equal(seen, "id_n_reference")
})

test_that("get_column_routing() offers id_n_reference only once migrated", {
  skip_if_not_installed("RSQLite")
  # get_column_routing() builds the configuration of every table type; only
  # the presence of the column is under test, so the rest is stubbed
  local_mocked_bindings(
    get_table_columns = function(table_name, con) c("plot_name", "tag"),
    get_available_individual_features = function(con) character(0),
    get_available_subplot_types = function(con) character(0),
    get_metadata_mappings_individuals = function(con) list(),
    get_metadata_mappings_plots = function(con) list(),
    get_metadata_mappings_specimens = function(con) list(),
    .has_id_n_previous = function(con) FALSE
  )
  with_col <- make_ref_db(column = TRUE)
  on.exit(DBI::dbDisconnect(with_col), add = TRUE)
  without <- make_ref_db(column = FALSE)
  on.exit(DBI::dbDisconnect(without), add = TRUE)

  expect_true("id_n_reference" %in%
                get_column_routing("individuals", with_col)$update_columns)
  expect_false("id_n_reference" %in%
                 get_column_routing("individuals", without)$update_columns)
})
