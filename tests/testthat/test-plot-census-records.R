# Tests for R/plot_census_records.R: one record per plot and census number

# Two plots surveyed on different days, one person in each of two roles and two
# in a third: what step 8 of the plot import got wrong
pc_db <- function(census = NULL) {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  DBI::dbWriteTable(con, "subplotype_list", data.frame(
    id_subplotype = c(1L, 249L, 250L),
    type = c("census", "additional_people", "team_leader"),
    valuetype = c("numeric", "table_colnam", "table_colnam")
  ))
  DBI::dbExecute(con, "CREATE TABLE data_liste_sub_plots (
    id_sub_plots INTEGER PRIMARY KEY, id_table_liste_plots INTEGER,
    id_type_sub_plot INTEGER, typevalue REAL, year INTEGER, month INTEGER,
    day INTEGER, date_modif_d INTEGER, date_modif_m INTEGER,
    date_modif_y INTEGER)")
  DBI::dbExecute(con, "CREATE TABLE data_subplot_feat (
    id_subplot_feat INTEGER PRIMARY KEY, id_sub_plots INTEGER,
    id_type_sub_plot INTEGER, typevalue REAL, date_modif_d INTEGER,
    date_modif_m INTEGER, date_modif_y INTEGER)")
  if (!is.null(census)) {
    census$id_type_sub_plot <- 1L
    DBI::dbAppendTable(con, "data_liste_sub_plots", census)
  }
  con
}

pc_plots <- function() {
  data.frame(plot_name = c("A", "B"), id_liste_plots = c(10L, 20L))
}

pc_dates <- function() {
  # Another order than the plots: they are matched by id
  data.frame(id_liste_plots = c(20L, 10L), date_y = c(2026, 2026),
             date_m = c(2, 2), date_d = c(25, 21))
}

pc_rows <- function(...) {
  .resolve_census_dates(pc_plots(), pc_dates(), census = 1, year = 2025, ...)
}

pc_people <- function() {
  data.frame(id_table_liste_plots = c(10L, 10L, 10L, 20L),
             id_type_sub_plot = c(249L, 249L, 250L, 250L),
             typevalue = c(5, 6, 7, 8))
}

pc_census <- function(con) {
  DBI::dbGetQuery(con, "SELECT id_table_liste_plots AS plot, typevalue, year,
    month, day FROM data_liste_sub_plots ORDER BY plot, id_sub_plots")
}

# SQLite numbers $n placeholders by order of appearance, unlike PostgreSQL, so
# .db_append_table() would shuffle the columns here
local_mocked_bindings(
  .db_append_table = function(con, table, data, ...) {
    DBI::dbAppendTable(con, table, data)
  }
)

# -- .plot_date_parts() --------------------------------------------------------

test_that(".plot_date_parts() reads dates of any type and tolerates none", {
  expect_equal(
    .plot_date_parts(data.frame(date_y = "2026", date_m = 2, date_d = NA)),
    data.frame(year = 2026L, month = 2L, day = NA_integer_)
  )
  expect_equal(
    .plot_date_parts(data.frame(plot_name = c("A", "B"))),
    data.frame(year = rep(NA_integer_, 2), month = NA_integer_, day = NA_integer_)
  )
})

# -- .resolve_census_dates() ---------------------------------------------------

test_that("each plot keeps its own date", {
  expect_equal(pc_rows()$day, c(21L, 25L))
  expect_equal(pc_rows()$year, c(2026L, 2026L))
})

test_that("the entered date replaces them when asked", {
  out <- pc_rows(month = 7, use_plot_dates = FALSE)
  expect_equal(out$year, c(2025L, 2025L))
  expect_equal(out$month, c(7L, 7L))
  expect_true(all(is.na(out$day)))
})

test_that("a plot without a year takes the entered date, whole", {
  dates <- pc_dates()
  dates$date_y[1] <- NA                  # plot B
  out <- .resolve_census_dates(pc_plots(), dates, 1, 2025, 7, NULL)
  expect_equal(out$year, c(2026L, 2025L))
  expect_equal(out$month, c(2L, 7L))
  expect_equal(out$day, c(21L, NA))
})

test_that("a known year is not completed with the entered month", {
  dates <- pc_dates()
  dates$date_m[2] <- dates$date_d[2] <- NA   # plot A
  out <- .resolve_census_dates(pc_plots(), dates, 1, 2025, 7, 14)
  expect_equal(out$month, c(NA, 2L))
})

# -- .save_plot_censuses() -----------------------------------------------------

test_that("a census is created per plot, with its date and all its people", {
  con <- pc_db()
  withr::defer(DBI::dbDisconnect(con))
  res <- .save_plot_censuses(pc_rows(), pc_people(), con)
  expect_equal(res, list(n_created = 2L, n_updated = 0L, n_unchanged = 0L,
                         n_people = 4L))
  expect_equal(pc_census(con)$day, c(21, 25))
  n <- DBI::dbGetQuery(con, "SELECT sp.id_table_liste_plots AS plot, count(*) AS n
    FROM data_subplot_feat f JOIN data_liste_sub_plots sp
      ON sp.id_sub_plots = f.id_sub_plots GROUP BY plot ORDER BY plot")
  expect_equal(n$n, c(3, 1))
})

test_that("an undated record is completed, not doubled", {
  con <- pc_db(data.frame(id_table_liste_plots = c(10L, 20L), typevalue = 1))
  withr::defer(DBI::dbDisconnect(con))
  res <- .save_plot_censuses(pc_rows(), pc_people(), con)
  expect_equal(res$n_created, 0L)
  expect_equal(res$n_updated, 2L)
  expect_equal(nrow(pc_census(con)), 2)
  expect_equal(pc_census(con)$day, c(21, 25))
})

test_that("recording twice changes nothing", {
  con <- pc_db()
  withr::defer(DBI::dbDisconnect(con))
  .save_plot_censuses(pc_rows(), pc_people(), con)
  res <- .save_plot_censuses(pc_rows(), pc_people(), con)
  expect_equal(res, list(n_created = 0L, n_updated = 0L, n_unchanged = 2L,
                         n_people = 0L))
})

test_that("another census of the plot is left alone", {
  con <- pc_db(data.frame(id_table_liste_plots = 10L, typevalue = 2, year = 2030L))
  withr::defer(DBI::dbDisconnect(con))
  res <- .save_plot_censuses(pc_rows(), NULL, con)
  expect_equal(res$n_created, 2L)
  expect_equal(pc_census(con)$year[pc_census(con)$typevalue == 2], 2030)
})

test_that("a census already recorded twice stops, and nothing is written", {
  con <- pc_db(data.frame(id_table_liste_plots = c(20L, 20L), typevalue = 1))
  withr::defer(DBI::dbDisconnect(con))
  expect_error(.save_plot_censuses(pc_rows(), NULL, con), "more than once for: B")
  expect_equal(nrow(pc_census(con)), 2)
})

test_that("a failure on the people rolls the censuses back", {
  con <- pc_db()
  withr::defer(DBI::dbDisconnect(con))
  DBI::dbExecute(con, "DROP TABLE data_subplot_feat")
  expect_error(.save_plot_censuses(pc_rows(), pc_people(), con))
  expect_equal(nrow(pc_census(con)), 0)
})

test_that("a missing year or number is refused", {
  rows <- pc_rows()
  rows$year[2] <- NA
  expect_error(.save_plot_censuses(rows, NULL, NULL), "year is required for: B")
  rows <- pc_rows()
  rows$census <- NA
  expect_error(.save_plot_censuses(rows, NULL, NULL), "number is required")
})

# -- .check_new_censuses() -----------------------------------------------------

test_that("existing, repeated and undated censuses are found", {
  data <- data.frame(id_liste_plots = c(10, 10, 20, 20, NA),
                     census = c("1", "2", "3", "3", "1"),
                     year = c(2020, NA, 2021, 2021, 2021))
  existing <- data.frame(id_table_liste_plots = 10L, census_num = 1)
  expect_equal(.check_new_censuses(data, existing),
               list(exists = 1L, repeated = 4L, no_year = 2L))
})

test_that("rows without a census number are not duplicates of each other", {
  data <- data.frame(id_liste_plots = c(10, 10), census = c(NA, NA))
  existing <- data.frame(id_table_liste_plots = integer(0), census_num = numeric(0))
  expect_equal(lengths(.check_new_censuses(data, existing)),
               c(exists = 0L, repeated = 0L, no_year = 0L))
})

test_that("a file without a year column is undated throughout", {
  data <- data.frame(id_liste_plots = c(10, 20), census = 1)
  existing <- data.frame(id_table_liste_plots = integer(0), census_num = numeric(0))
  expect_equal(.check_new_censuses(data, existing)$no_year, 1:2)
})

# -- .summarise_plot_censuses() ------------------------------------------------

pc_features <- function(typevalue, year, month = NA, day = NA) {
  data.frame(id_table_liste_plots = 10L, plot_name = "A",
             typevalue = typevalue, year = year, month = month, day = day)
}

test_that("an undated duplicate is not counted and does not hide the date", {
  expect_message(
    out <- .summarise_plot_censuses(
      pc_features(c(1, 1), c(NA, 2026), c(NA, 2), c(NA, 21))),
    "recorded more than once: A"
  )
  expect_equal(out$n_census, 1L)
  expect_equal(out$first_census, "2026-02-21")
  expect_equal(out$last_census, "2026-02-21")
})

test_that("first and last follow the census number", {
  expect_silent(out <- .summarise_plot_censuses(
    pc_features(c(2, 1), c(2021, 2015), c(6, 3), c(NA, 4))))
  expect_equal(out$n_census, 2L)
  expect_equal(out$first_census, "2015-03-04")
  expect_equal(out$last_census, "2021-06")
})

test_that("an undated census is counted, with no date", {
  out <- .summarise_plot_censuses(pc_features(1, NA_integer_))
  expect_equal(out$n_census, 1L)
  expect_equal(out$first_census, NA_character_)
})

test_that("a record without a number is not a census", {
  expect_equal(nrow(.summarise_plot_censuses(pc_features(NA_real_, 2020))), 0)
})

# -- Plot metadata import ------------------------------------------------------

test_that("the plot import gives a census the date of its plot", {
  local_mocked_bindings(subplot_list = function(con = NULL) data.frame(
    type = c("census", "soil"), valuetype = "numeric", id_subplotype = 1:2))
  data <- data.frame(plot_name = c("A", "B"), census = c(1, NA), soil = c(3, 4),
                     date_y = 2026, date_m = 2, date_d = c(21, 25))
  out <- .extract_and_process_subplot_features(
    data, config = NULL, con = NULL, interactive = FALSE, dry_run = FALSE,
    progress = FALSE)$other_features
  expect_equal(as.list(as.data.frame(out$census)),
               list(plot_name = "A", census = 1, year = 2026L, month = 2L,
                    day = 21L))
  expect_named(out$soil, c("plot_name", "soil"))
})
