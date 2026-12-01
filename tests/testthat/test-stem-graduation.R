# Stems that outgrow a nested plot (R/stem_graduation.R)

# Plot 1 (P) holds the 1 ha stems; plot 2 (P_small) is nested in it. P_small:
#   201 tag 1, alone
#   202 tag 2, main stem of 203 (tag 3) and 204 (tag 4)
#   205 tag 5, secondary of 101, a stem of P
#   206 tag 45, same tag as 101 in P
make_grad_db <- function(column = TRUE) {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  DBI::dbWriteTable(con, "data_liste_plots", data.frame(
    id_liste_plots  = 1:3, plot_name = c("P", "P_small", "Q"),
    id_parent_plot  = c(NA, 1L, NA),
    parent_relation = c(NA, "nested_subsample", NA),
    stringsAsFactors = FALSE))
  ind <- data.frame(
    id_n = c(101L, 102L, 201L, 202L, 203L, 204L, 205L, 206L),
    id_table_liste_plots_n = c(1L, 1L, rep(2L, 6)),
    tag = c(45, 46, 1, 2, 3, 4, 5, 45),
    tag_label = c("45", "46", "1", "2", "3", "4", "5", "45"),
    idtax_n = 1L,
    stem_grouping = c(NA, NA, NA, NA, 202L, 202L, 101L, NA),
    stringsAsFactors = FALSE)
  if (column) ind$id_n_previous <- NA_integer_
  DBI::dbWriteTable(con, "data_individuals", ind)
  DBI::dbWriteTable(con, "followup_updates_individuals", data.frame(
    id_fol_up_ind = integer(0), id_n = integer(0), tag = numeric(0),
    stem_grouping = integer(0), id_n_previous = integer(0),
    modif_type = character(0), date_modified = character(0),
    data_modif_y = integer(0), data_modif_m = integer(0),
    data_modif_d = integer(0), stringsAsFactors = FALSE))
  DBI::dbWriteTable(con, "traitlist", data.frame(
    id_trait = c(1L, 2L, 107L),
    trait = c("quadrat", "stem_diameter", "stem_status"),
    stringsAsFactors = FALSE))
  DBI::dbWriteTable(con, "data_liste_sub_plots", data.frame(
    id_sub_plots = 1:2, year = c(2026L, 2030L), month = c(2L, NA),
    day = NA_integer_))
  DBI::dbWriteTable(con, "data_traits_measures", data.frame(
    id_trait_measures = 1L, id_data_individuals = 201L, traitid = 1L,
    traitvalue = NA_real_, traitvalue_char = "20_20_A",
    id_sub_plots = NA_integer_, stringsAsFactors = FALSE))
  con
}

# New 1 ha rows, as .insert_census_recruits() would have just written them
add_recruits <- function(con, id, tag, grouping = NA) {
  DBI::dbAppendTable(con, "data_individuals", data.frame(
    id_n = id, id_table_liste_plots_n = 1L, tag = tag,
    tag_label = as.character(tag), idtax_n = 1L,
    stem_grouping = as.integer(grouping), id_n_previous = NA_integer_,
    stringsAsFactors = FALSE))
  data.frame(id_individuals = id, tag = as.character(tag), plot_name = "P",
             stringsAsFactors = FALSE)
}

recruit <- function(tag, previous, plot = "P", idtax = 1L) {
  data.frame(plot_name = plot, tag = as.character(tag), idtax_n = idtax,
             previous_smalltree_tag = previous, stringsAsFactors = FALSE)
}

column <- function(con, col) {
  x <- DBI::dbGetQuery(con, "SELECT * FROM data_individuals ORDER BY id_n")
  stats::setNames(x[[col]], x$id_n)
}

all_text <- function(x) paste(unlist(x), collapse = "\n")


# ---- dates ------------------------------------------------------------------

test_that("a partly known date has bounds", {
  y <- c(2026, 2026, 2026, NA)
  m <- c(2, 12, NA, 1)
  d <- c(10, NA, NA, 1)
  expect_equal(.date_lower(y, m, d),
               as.Date(c("2026-02-10", "2026-12-01", "2026-01-01", NA)))
  expect_equal(.date_upper(y, m, d),
               as.Date(c("2026-02-10", "2026-12-31", "2026-12-31", NA)))
  expect_length(.date_lower(integer(0), integer(0), integer(0)), 0)
})


# ---- reading ----------------------------------------------------------------

test_that("without the column there is no graduation", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db(column = FALSE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_false(.has_id_n_previous(con))
  expect_equal(nrow(.fetch_graduations(201L, con)), 0)
  expect_false(.has_id_n_previous(NULL))
})

test_that("a graduation is dated by the first census of the new row", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  add_recruits(con, 301L, 500)
  DBI::dbExecute(con, "UPDATE data_individuals SET id_n_previous = 201 WHERE id_n = 301")
  g <- .fetch_graduations(c(201L, 202L), con)
  expect_equal(g$id_n_new, 301L)
  expect_true(is.na(g$graduation_date))

  DBI::dbExecute(con, "INSERT INTO data_traits_measures VALUES (9, 301, 2, 10.4, NULL, 2)")
  expect_equal(.fetch_graduations(201L, con)$graduation_date, as.Date("2030-01-01"))
})

test_that("a graduated stem is not expected in the next census of its plot", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  add_recruits(con, 301L, 500)
  DBI::dbExecute(con, "UPDATE data_individuals SET id_n_previous = 201 WHERE id_n = 301")

  existing <- suppressMessages(.fetch_plot_individuals("P_small", con))
  expect_equal(existing$last_status[existing$id_n == 201L], "graduated")
  expect_true(is.na(existing$last_status[existing$id_n == 202L]))
})


# ---- status -----------------------------------------------------------------

status_table <- function(has_diam, status, obs_dead = FALSE) {
  n <- length(has_diam)
  data.frame(
    id_n = 201L, id_table_liste_plots = 2L,
    census_name = paste0("census_", seq_len(n)), census_rank = seq_len(n),
    has_diam = has_diam, eligible = seq_len(n) > 1, obs_dead = obs_dead,
    flag_dead = FALSE, stem_vital_status = status,
    evidence_source = "missing_diam", stringsAsFactors = FALSE)
}
censuses <- data.frame(
  id_table_liste_plots = 2L, census_name = paste0("census_", 1:4),
  census_year = c(2026L, 2028L, 2030L, 2032L), census_month = NA_integer_,
  census_day = NA_integer_)
graduation <- function(date) {
  data.frame(id_n = 201L, id_n_new = 301L, graduation_date = as.Date(date))
}

test_that("an absent stem recruited in the enclosing plot is graduated, not dead", {
  x <- status_table(c(TRUE, FALSE, FALSE, FALSE),
                    c("alive", "presumed_dead", "dead", "dead"))
  res <- .apply_graduation_status(x, graduation("2027-05-01"), censuses)
  expect_equal(res$stem_vital_status,
               c("alive", "graduated", "graduated", "graduated"))
  expect_match(res$evidence_source[2], "id_n 301")
})

test_that("a census that ended before the recruitment only missed the stem", {
  x <- status_table(c(TRUE, FALSE, FALSE, FALSE),
                    c("alive", "presumed_dead", "dead", "dead"))
  res <- .apply_graduation_status(x, graduation("2029-06-01"), censuses)
  expect_equal(res$stem_vital_status,
               c("alive", "alive", "graduated", "graduated"))
})

test_that("an explicit death before the recruitment is left to be seen", {
  x <- status_table(c(TRUE, FALSE, FALSE), c("alive", "dead", "dead"),
                    obs_dead = c(FALSE, TRUE, FALSE))
  res <- .apply_graduation_status(x, graduation("2029-06-01"), censuses)
  expect_equal(res$stem_vital_status, c("alive", "dead", "graduated"))
})

test_that("the same campaign in an uncertain order is graduated", {
  # both only dated to the year
  x <- status_table(c(TRUE, FALSE), c("alive", "presumed_dead"))
  res <- .apply_graduation_status(x, graduation("2028-01-01"), censuses)
  expect_equal(res$stem_vital_status, c("alive", "graduated"))
})

test_that("a census at which the stem was measured in its plot is left alone", {
  x <- status_table(c(TRUE, TRUE, FALSE), c("alive", "alive", "presumed_dead"))
  res <- .apply_graduation_status(x, graduation("2027-05-01"), censuses)
  expect_equal(res$stem_vital_status, c("alive", "alive", "graduated"))
})

test_that("an undated recruitment, and stems without one", {
  x <- status_table(c(TRUE, FALSE), c("alive", "presumed_dead"))
  expect_equal(
    .apply_graduation_status(x, graduation(NA), censuses)$stem_vital_status,
    c("alive", "graduated"))
  other <- graduation("2027-05-01")
  other$id_n <- 999L
  expect_equal(.apply_graduation_status(x, other, censuses), x)
  expect_equal(.apply_graduation_status(x, other[0, ], censuses), x)
  # never measured: not eligible, still NA
  y <- status_table(c(FALSE, FALSE), c(NA, NA))
  y$eligible <- FALSE
  expect_true(all(is.na(
    .apply_graduation_status(y, graduation("2027-05-01"), censuses)$stem_vital_status)))
})


# ---- mortality --------------------------------------------------------------

test_that("compute_mortality counts a graduated stem as a survivor", {
  ind <- data.frame(
    id_n = 1:4, tag = 1:4, plot_name = "P_small", id_table_liste_plots_n = 2L,
    stem_diameter_census_1 = c(5, 9.8, 4, NA),
    stem_diameter_census_2 = c(6, NA, NA, 2.1),
    date_census_julian_1 = 0, date_census_julian_2 = 3652.5)
  local_mocked_bindings(
    query_plots = function(...) list(
      individuals = ind, census_features = data.frame(plot_name = "P_small")),
    .fetch_graduations = function(ids, con) data.frame(id_n = 2L)
  )
  res <- suppressMessages(compute_mortality(plot_ids = 2, mindbh = 20, con = "mock"))
  expect_equal(res$summary$N_outset, 3)
  expect_equal(res$summary$N_dead, 1)
  expect_equal(res$summary$N_graduated, 1)
  expect_equal(res$summary$N_survivor, 2)
  expect_equal(res$dead_individuals$id_n, 3L)
})

test_that("a graduated stem missed at an earlier census follows the usual rule", {
  ind <- data.frame(
    id_n = 1L, tag = 1, plot_name = "P_small", id_table_liste_plots_n = 2L,
    stem_diameter_census_1 = 9, stem_diameter_census_2 = NA_real_,
    stem_diameter_census_3 = 9.9, stem_diameter_census_4 = NA_real_)
  local_mocked_bindings(
    query_plots = function(...) list(
      individuals = ind, census_features = data.frame(plot_name = "P_small")),
    .fetch_graduations = function(ids, con) data.frame(id_n = 1L)
  )
  res <- suppressMessages(compute_mortality(plot_ids = 2, mindbh = 20, con = "mock"))
  expect_equal(res$summary$N_graduated, c(0, 0, 1))
})


# ---- resolving and validating -----------------------------------------------

test_that("a tag resolves in the nested plot, never in the recruit's own", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  links <- suppressMessages(.resolve_previous_stems(recruit(500, "45"), con))$links
  expect_equal(links$previous_id, 206L)
  expect_equal(links$status, "ok")
})

test_that("what cannot be resolved is an error that says why", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  errs <- function(r) {
    all_text(suppressMessages(.validate_previous_stems(r, NULL, con))$errors)
  }
  expect_match(errs(recruit(500, "999")), "does not exist in the nested plot")
  expect_match(errs(recruit(500, "1", plot = "Q")), "no plot nested")
  expect_match(errs(recruit(500, "abc")), "not a tag number")
  expect_match(errs(recruit(500:501, c("1", "1"))), "same small tree")
  expect_equal(errs(recruit(500, NA)), "")

  add_recruits(con, 301L, 499)
  DBI::dbExecute(con, "UPDATE data_individuals SET id_n_previous = 201 WHERE id_n = 301")
  expect_match(errs(recruit(500, "1")), "already recruited")

  DBI::dbExecute(con, "UPDATE data_individuals SET tag = 3, tag_label = '3' WHERE id_n = 204")
  expect_match(errs(recruit(500, "3")), "several stems")
})

test_that("the migration is asked for when it has not run", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db(column = FALSE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_match(all_text(.validate_previous_stems(recruit(500, "1"), NULL, con)$errors),
               "id_n_previous.R")
  expect_error(.apply_previous_stems(recruit(500, "1"), NULL, con), "id_n_previous.R")
  # ... but not of an import that does not use it
  expect_length(.validate_previous_stems(recruit(500, NA), NULL, con)$errors, 0)
  expect_equal(.apply_previous_stems(recruit(500, " "), NULL, con), 0L)
})

test_that("another quadrat or taxon is a warning", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  res <- suppressMessages(.validate_previous_stems(
    recruit(500, "1", idtax = 9L),
    data.frame(plot_name = "P", tag = "500", quadrat = "40_40"), con))
  expect_length(res$errors, 0)
  expect_match(all_text(res$warnings), "not in the quadrat")
  expect_match(all_text(res$warnings), "another identification")

  fine <- suppressMessages(.validate_previous_stems(
    recruit(500, "1"),
    data.frame(plot_name = "P", tag = "500", quadrat = "20_20"), con))
  expect_no_match(all_text(fine$warnings), "REVIEW")
})


# ---- recording --------------------------------------------------------------

test_that("a single stem is linked, and gets no group", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  before <- column(con, "stem_grouping")
  new <- add_recruits(con, 301L, 500)
  expect_equal(suppressMessages(.apply_previous_stems(recruit(500, "1"), new, con)), 1L)
  expect_equal(column(con, "id_n_previous")[["301"]], 201L)
  expect_equal(column(con, "stem_grouping")[names(before)], before)
  expect_true(is.na(column(con, "stem_grouping")[["301"]]))
})

test_that("a main stem that graduates takes its group with it", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  new <- add_recruits(con, 301L, 500)
  suppressMessages(.apply_previous_stems(recruit(500, "2"), new, con))
  sg <- column(con, "stem_grouping")
  expect_equal(unname(sg[c("202", "203", "204")]), rep(301L, 3))
  expect_true(is.na(sg[["301"]]))

  # ... and the rows that existed before are in the audit table, as they were
  audit <- DBI::dbGetQuery(con, "SELECT * FROM followup_updates_individuals ORDER BY id_n")
  expect_equal(audit$id_n, 202:204)
  expect_equal(audit$stem_grouping, c(NA, 202L, 202L))
  expect_true(all(audit$modif_type == "stem_grouping"))
})

test_that("a secondary stem that graduates first becomes the main stem", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  new <- add_recruits(con, 301L, 500)
  suppressMessages(.apply_previous_stems(recruit(500, "3"), new, con))
  sg <- column(con, "stem_grouping")
  expect_equal(unname(sg[c("202", "203", "204")]), rep(301L, 3))
  expect_true(is.na(sg[["301"]]))
})

test_that("a stem of a 1 ha tree joins that tree", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  new <- add_recruits(con, 301L, 500)
  suppressMessages(.apply_previous_stems(recruit(500, "5"), new, con))
  sg <- column(con, "stem_grouping")
  expect_equal(sg[["301"]], 101L)
  expect_equal(sg[["205"]], 101L)
  expect_true(is.na(sg[["101"]]))
})

test_that("several stems of a group graduating together make one group", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  new <- rbind(add_recruits(con, 301L, 500), add_recruits(con, 302L, 501))
  # Secondary first in the file: the former main stem still leads
  suppressMessages(.apply_previous_stems(recruit(500:501, c("3", "2")), new, con))
  sg <- column(con, "stem_grouping")
  expect_true(is.na(sg[["302"]]))
  expect_equal(unname(sg[c("202", "203", "204", "301")]), rep(302L, 4))
  expect_equal(unname(column(con, "id_n_previous")[c("301", "302")]), c(203L, 202L))
})

test_that("the main stem given in the file is kept", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # multi_tiges_id already resolved to 102, a stem of P
  new <- add_recruits(con, 301L, 500, grouping = 102L)
  suppressMessages(.apply_previous_stems(recruit(500, "3"), new, con))
  sg <- column(con, "stem_grouping")
  expect_equal(unname(sg[c("202", "203", "204", "301")]), rep(102L, 4))
})

test_that("a recruit grouped under a demoted stem follows it", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  # 302 is an unrelated new recruit the file grouped under 301, and 301 turns
  # out to belong to the tree of 101
  new <- rbind(add_recruits(con, 301L, 500),
               add_recruits(con, 302L, 501, grouping = 301L))
  suppressMessages(.apply_previous_stems(recruit(500:501, c("5", NA)), new, con))
  sg <- column(con, "stem_grouping")
  expect_equal(unname(sg[c("301", "302")]), c(101L, 101L))
})

test_that("no group ever chains, whatever graduates", {
  skip_if_not_installed("RSQLite")
  for (tags in list("1", "2", "3", "5", c("2", "3"), c("3", "4"), c("4", "2", "3"),
                    c("1", "2", "5"), c("5", "45"))) {
    con <- make_grad_db()
    ids <- 300L + seq_along(tags)
    new <- do.call(rbind, lapply(seq_along(tags), function(i) {
      add_recruits(con, ids[i], 500 + i)
    }))
    suppressMessages(.apply_previous_stems(recruit(500 + seq_along(tags), tags), new, con))
    sg <- column(con, "stem_grouping")
    mains <- as.character(unique(sg[!is.na(sg)]))
    expect_true(all(is.na(sg[mains])), info = paste(tags, collapse = ","))
    expect_null(suppressMessages(check_nested_stem_links(con)),
                info = paste(tags, collapse = ","))
    DBI::dbDisconnect(con)
  }
})

test_that("nothing is recorded by halves", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  new <- rbind(add_recruits(con, 301L, 500), add_recruits(con, 302L, 501))
  expect_error(
    suppressMessages(.apply_previous_stems(recruit(500:501, c("1", "999")), new, con)),
    "1 recruit")
  expect_true(all(is.na(column(con, "id_n_previous"))))

  # A row the account may not change (row-level security): no error from SQL,
  # only a count of 0
  local_mocked_bindings(dbExecute = function(conn, statement, ...) 0L,
                        .package = "DBI")
  expect_error(
    suppressMessages(.apply_previous_stems(recruit(500, "1"), new[1, ], con)),
    "Write access")
})


# ---- consistency --------------------------------------------------------------

test_that("check_nested_stem_links finds each kind of broken link", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_null(suppressMessages(check_nested_stem_links(con)))

  set <- function(col, id, value) DBI::dbExecute(con, sprintf(
    "UPDATE data_individuals SET %s = %s WHERE id_n = %s", col, value, id))
  found <- function(...) names(suppressMessages(check_nested_stem_links(con, ...)))

  set("stem_grouping", 201, 999)
  expect_equal(found(), "dangling_group")
  set("stem_grouping", 201, 201)
  expect_null(found())                   # an old-style main stem
  set("stem_grouping", 206, 201)
  expect_null(found())                   # and its secondary stem
  set("stem_grouping", 206, "NULL")
  set("stem_grouping", 201, 203)
  expect_equal(found(), "chained_group")
  set("stem_grouping", 201, "NULL")

  set("stem_grouping", 102, 206)         # a 1 ha stem under a small tree
  expect_equal(found(), "foreign_group")
  expect_null(suppressMessages(check_nested_stem_links(con, plot_names = "P_small")))
  set("stem_grouping", 102, "NULL")

  set("id_n_previous", 206, 102)         # the wrong way round
  expect_equal(found(), "previous_not_nested")
  set("id_n_previous", 206, "NULL")

  set("id_n_previous", 102, 201)
  expect_null(suppressMessages(check_nested_stem_links(con)))
  DBI::dbExecute(con, "INSERT INTO data_traits_measures VALUES
    (10, 102, 2, 10.5, NULL, 1), (11, 201, 2, 9.0, NULL, 2)")
  expect_equal(found(), "measured_after_graduation")
})

test_that("check_nested_stem_links works before the migration", {
  skip_if_not_installed("RSQLite")
  con <- make_grad_db(column = FALSE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  expect_null(suppressMessages(check_nested_stem_links(con)))
})
