# Small stems that belong to a tree of the parent plot
# (R/main_stem_parent_link.R, and the code that reads its result)

# P_small (1) is nested in P (2); Q (3) tiles a block; HIDDEN's parent (99) is
# not readable. P holds tag 45 (main), 45.1 (secondary of 45) and tag 7 twice.
make_nested_db <- function() {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  DBI::dbWriteTable(con, "data_liste_plots", data.frame(
    id_liste_plots  = 1:5,
    plot_name       = c("P_small", "P", "Q", "HIDDEN_small", "EMPTY_small"),
    id_parent_plot  = c(2L, NA, 2L, 99L, 3L),
    parent_relation = c("nested_subsample", NA, "block_member",
                        "nested_subsample", "nested_subsample"),
    stringsAsFactors = FALSE))
  DBI::dbWriteTable(con, "data_individuals", data.frame(
    id_n = c(101L, 102L, 103L, 104L, 105L, 201L),
    id_table_liste_plots_n = c(2L, 2L, 2L, 2L, 2L, 1L),
    tag = c(45, 45.1, 7, 7, 50, 45),
    tag_label = c("45", "45.1", "7", "7", "50", "45"),
    idtax_n = c(1L, 1L, 2L, 2L, 3L, 9L),
    stem_grouping = c(NA, 101L, NA, NA, NA, NA),
    stringsAsFactors = FALSE))
  DBI::dbWriteTable(con, "traitlist", data.frame(
    id_trait = c(1L, 2L, 107L),
    trait = c("quadrat", "stem_diameter", "stem_status"),
    stringsAsFactors = FALSE))
  DBI::dbWriteTable(con, "data_liste_sub_plots", data.frame(
    id_sub_plots = c(1L, 2L), year = c(2015L, 2020L), month = c(1L, 1L)))
  DBI::dbWriteTable(con, "data_traits_measures", data.frame(
    id_trait_measures = 1:7,
    id_data_individuals = c(101L, 101L, 101L, 105L, 105L, 105L, 105L),
    traitid = c(1L, 2L, 2L, 1L, 2L, 2L, 107L),
    traitvalue = c(NA, 25, 20, NA, 9.1, NA, NA),
    traitvalue_char = c("20_20   ", NA, NA, "60_60", NA, NA, "dead  "),
    id_sub_plots = c(NA, 2L, 1L, NA, 2L, 2L, 2L),
    stringsAsFactors = FALSE))
  # 102 has two specimens, 101 one that is not identified
  DBI::dbWriteTable(con, "data_link_specimens", data.frame(
    id_n = c(102L, 102L, 101L), id_specimen = 1:3, id_linktype = c(1L, 2L, 1L)))
  DBI::dbWriteTable(con, "linktypelist", data.frame(
    id_linktype = 1:2, priority = c(0L, 5L)))
  DBI::dbWriteTable(con, "specimens", data.frame(
    id_specimen = 1:3, idtax_n = c(8L, 4L, NA), id_colnam = 1L,
    colnbr = c(11L, 12L, 13L), suffix = NA_character_,
    dety = c(2020L, 2010L, NA), detm = NA_integer_, detd = NA_integer_))
  DBI::dbWriteTable(con, "table_colnam", data.frame(
    id_table_colnam = 1L, colnam = "Collector"))
  con
}

stems <- function(tag, main, multi = NA, plot = "P_small", idtax = 1L) {
  data.frame(plot_name = plot, tag = tag, idtax_n = idtax,
             multi_tiges_id = multi, main_stem_parent_tag = main,
             stringsAsFactors = FALSE)
}

all_text <- function(x) paste(unlist(x), collapse = "\n")


# ---- comments ---------------------------------------------------------------

test_that("only a comment stating a 1 ha main stem is read", {
  expect_equal(
    .extract_main_stem_tag(c(
      "Tige principale 185", "Tige principale : 258", "tige principale: 355.1",
      " Tige  principale tag 22.10 ", "Tige principale 244."
    )),
    c("185", "258", "355.1", "22.10", "244")
  )
  expect_true(all(is.na(.extract_main_stem_tag(c(
    "Tige tag 166",
    "Tige principale encore a recruter faisant 11 (tronc par liane)",
    "Tige principale 11 cm", "Tige principale 12 et 13",
    "Tige du 349 et 350", "", NA
  )))))
})


# ---- spreading over the group -----------------------------------------------

test_that("a tag is spread over the whole multi-stem group, from any member", {
  from_leader <- .expand_main_stem_tags(
    stems(c("10", "11", "12", "13"), c("45", NA, NA, NA), c(NA, "10", "10", NA)))
  expect_equal(from_leader$tag, c("45", "45", "45", NA))
  expect_equal(from_leader$inherited, c(FALSE, TRUE, TRUE, FALSE))

  from_member <- .expand_main_stem_tags(
    stems(c("10", "11"), c(NA, "45"), c(NA, "10")))
  expect_equal(from_member$tag, c("45", "45"))
})

test_that("members naming different trees are a conflict, nothing is spread", {
  res <- .expand_main_stem_tags(
    stems(c("10", "11", "12"), c("45", "50", NA), c(NA, "10", "10")))
  expect_length(res$conflict, 1)
  expect_equal(res$tag, c("45", "50", NA))
})

test_that("a leader tag used twice is not spread", {
  res <- .expand_main_stem_tags(
    stems(c("10", "10", "11"), c("45", NA, NA), c(NA, NA, "10")))
  expect_length(res$ambiguous, 1)
  expect_equal(res$tag, c("45", NA, NA))
})

test_that("the same tag in another plot is another group", {
  res <- .expand_main_stem_tags(
    stems(c("10", "11"), c("45", NA), c(NA, "10"), plot = c("A", "B")))
  expect_equal(res$tag, c("45", NA))
})

test_that("a value that is not a tag is reported, blanks are not", {
  res <- .expand_main_stem_tags(stems(c("1", "2", "3"), c("abc", " ", NA)))
  expect_equal(res$invalid, 1L)
  expect_true(all(is.na(res$tag)))
})


# ---- resolution -------------------------------------------------------------

test_that("a tag resolves in the parent plot, never in the stem's own plot", {
  skip_if_not_installed("RSQLite")
  con <- make_nested_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  # P_small has a tag 45 of its own (id 201)
  links <- .resolve_main_stems(stems("10", "45"), con)$links
  expect_equal(links$main_id, 101L)
  expect_equal(links$parent_plot, "P")
})

test_that("a secondary stem of the parent plot leads to its main stem", {
  skip_if_not_installed("RSQLite")
  con <- make_nested_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  links <- .resolve_main_stems(stems("10", "45.1"), con)$links
  expect_equal(links$named_id, 102L)
  expect_equal(links$main_id, 101L)
})

test_that("what cannot be resolved says why", {
  skip_if_not_installed("RSQLite")
  con <- make_nested_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  status <- function(main, plot) {
    .resolve_main_stems(stems("10", main, plot = plot), con)$links$status
  }
  expect_equal(status("999", "P_small"), "not_found")
  expect_equal(status("7", "P_small"), "ambiguous")
  expect_equal(status("45", "Q"), "no_parent")        # block_member
  expect_equal(status("45", "P"), "no_parent")
  expect_equal(status("45", "HIDDEN_small"), "no_access")
  expect_equal(status("45", "EMPTY_small"), "no_access")
})

test_that("no linked stem asks the database nothing", {
  res <- .resolve_main_stems(stems("10", NA), con = NULL)
  expect_equal(nrow(res$links), 0)
})


# ---- validation -------------------------------------------------------------

test_that("the last dated diameter counts, not the last inserted", {
  skip_if_not_installed("RSQLite")
  con <- make_nested_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  facts <- .fetch_main_stem_facts(c(101L, 103L), con)
  expect_equal(facts$stem_diameter, c(25, NA))
  expect_equal(facts$quadrat, c("20_20", NA))
})

test_that("a plausible link passes without anything to review", {
  skip_if_not_installed("RSQLite")
  con <- make_nested_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  res <- .validate_main_stem_parent(
    stems("10", "45"),
    data.frame(plot_name = "P_small", tag = "10", quadrat = "20_20_A"), con)
  expect_length(res$errors, 0)
  expect_no_match(all_text(res$warnings), "REVIEW")
  expect_match(all_text(res$warnings), "links 1 stem")
})

test_that("quadrat, diameter, status and taxon are reviewed, never blocking", {
  skip_if_not_installed("RSQLite")
  con <- make_nested_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  res <- .validate_main_stem_parent(
    stems("10", "50"),
    data.frame(plot_name = "P_small", tag = "10", quadrat = "20_20_A"), con)
  expect_length(res$errors, 0)
  expect_match(all_text(res$warnings), "not in the quadrat")
  expect_match(all_text(res$warnings), "below 10 cm")
  expect_match(all_text(res$warnings), "recorded as dead")
  expect_match(all_text(res$warnings), "another identification")
})

test_that("features are matched on .row_idx when the wizard supplies it", {
  skip_if_not_installed("RSQLite")
  con <- make_nested_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  data <- stems(c("10", "10"), c(NA, "45"))
  data$.row_idx <- 1:2
  feat <- data.frame(.row_idx = 2:1, quadrat = c("20_20_B", "60_60_A"))
  expect_no_match(all_text(.validate_main_stem_parent(data, feat, con)$warnings),
                  "not in the quadrat")
})

test_that("a quadrat recorded on one side only is said to be unchecked", {
  skip_if_not_installed("RSQLite")
  con <- make_nested_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  res <- .validate_main_stem_parent(stems("10", "45"), NULL, con)
  expect_match(all_text(res$warnings), "could not be compared for 1 of 1")
})

test_that("the identification of the specimen prevails over that of the tree", {
  skip_if_not_installed("RSQLite")
  con <- make_nested_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  x <- .fetch_stem_identification(c(102L, 101L, NA, 105L), c(1L, 1L, NA, 3L), con)
  expect_equal(x$idtax, c(4L, 1L, NA, 3L))
  expect_equal(x$source, c("specimen Collector 12", "tree", NA, "tree"))

  res <- .validate_main_stem_parent(stems("10", "45.1", idtax = 4L), NULL, con)
  expect_no_match(all_text(res$warnings), "another identification")
  expect_equal(res$links$comparison, "same")
  expect_equal(res$links$main_identified_by, "specimen Collector 12")
  res <- .validate_main_stem_parent(stems("10", "45.1", idtax = 1L), NULL, con)
  expect_equal(res$links$comparison, "different")

  # Same priority: the latest determination
  DBI::dbExecute(con, "UPDATE linktypelist SET priority = 0")
  expect_equal(.fetch_stem_identification(102L, 1L, con)$idtax, 8L)

  DBI::dbExecute(con, "DROP TABLE data_link_specimens")
  res <- .validate_main_stem_parent(stems("10", "45.1", idtax = 1L), NULL, con)
  expect_equal(res$links$comparison, "same")
  expect_match(all_text(res$warnings), "specimens linked .* could not be read")
})

test_that("unresolvable links are errors", {
  skip_if_not_installed("RSQLite")
  con <- make_nested_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  errs <- function(...) {
    all_text(.validate_main_stem_parent(stems(...), NULL, con)$errors)
  }
  expect_match(errs("10", "999"), "does not exist in the parent plot")
  expect_match(errs("10", "7"), "used by several stems")
  expect_match(errs("10", "45", plot = "Q"), "nested_subsample")
  expect_match(errs("10", "45", plot = "HIDDEN_small"), "access")
  expect_match(errs("10", "abc"), "not a tag number")
})

test_that("quadrat labels are compared on the 20 x 20 m part", {
  expect_equal(.quadrat_root(c("20_20_A", "20_20", "A", "", NA)),
               c("20_20", "20_20", NA, NA, NA))
})


# ---- identifications --------------------------------------------------------

test_that("identifications are compared through synonyms and levels", {
  local_mocked_bindings(
    .fetch_accepted_idtax = function(idtax, con_taxa) data.frame(
      idtax_n = c(1L, 2L), idtax_accepted = c(1L, 1L)),
    .fetch_taxon_names = function(idtax, con_taxa) data.frame(
      idtax_n = c(1L, 3L, 4L, 5L, 6L),
      taxon_name = c("Diospyros iturensis", "Diospyros", "Baphia",
                     "Diospyros gilletii", "Ebenaceae"),
      tax_level = c("species", "genus", "genus", "species", "family"),
      stringsAsFactors = FALSE)
  )
  expect_equal(
    .compare_main_stem_taxa(c(1L, 1L, 1L, 1L, 1L, NA),
                            c(2L, 3L, 4L, 5L, 6L, 1L)),
    c("same", "compatible", "different", "different", "compatible", NA)
  )
})


# ---- import -----------------------------------------------------------------

test_that("the import points a whole group at the main stem of the parent plot", {
  skip_if_not_installed("RSQLite")
  con <- make_nested_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  captured <- NULL
  local_mocked_bindings(
    dbExecute = function(conn, statement, ...) {
      captured <<- statement
      1L
    },
    .package = "DBI")

  data <- stems(c("10", "11", "12", "13"), c("45", NA, NA, NA),
                c(NA, "10", NA, "12"))
  ids <- data.frame(id_individuals = 301:304, tag = data$tag,
                    plot_name = "P_small", stringsAsFactors = FALSE)

  expect_equal(.apply_stem_grouping(data, ids, con, progress = FALSE), 3L)
  # Leader and secondary at the 1 ha stem; the unrelated group untouched
  expect_match(captured, "(301, 101)", fixed = TRUE)
  expect_match(captured, "(302, 101)", fixed = TRUE)
  expect_match(captured, "(304, 303)", fixed = TRUE)
})

test_that("main_stem_parent_tag alone, without multi_tiges_id, is enough", {
  skip_if_not_installed("RSQLite")
  con <- make_nested_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  captured <- NULL
  local_mocked_bindings(
    dbExecute = function(conn, statement, ...) {
      captured <<- statement
      1L
    },
    .package = "DBI")
  data <- stems("10", "45")
  data$multi_tiges_id <- NULL
  ids <- data.frame(id_individuals = 301L, tag = "10", plot_name = "P_small",
                    stringsAsFactors = FALSE)
  expect_equal(.apply_stem_grouping(data, ids, con, progress = FALSE), 1L)
  expect_match(captured, "(301, 101)", fixed = TRUE)
})

test_that("the staging column is never inserted", {
  res <- .prepare_individuals_data(
    cbind(stems("10", "45"), id_table_liste_plots_n = 1L), progress = FALSE)
  expect_false("main_stem_parent_tag" %in% names(res))
})


# ---- concatenation ----------------------------------------------------------

test_that("stems are concatenated within a plot only", {
  ind <- dplyr::tibble(
    id_n = c(1L, 2L, 3L, 4L, 5L),
    plot_name = c("P", "P", "P_small", "P_small", "P_small"),
    stem_grouping = c(NA, 1L, 1L, 1L, NA)
  )
  res <- suppressMessages(process_stems(ind, concatenate = TRUE))
  expect_equal(sort(res$id_n), c(1L, 3L, 5L))
  expect_equal(res$number_of_stem[order(res$id_n)], c(2L, 2L, NA))
  expect_equal(res$plot_name[res$id_n == 3L], "P_small")
})

test_that("stems of one plot are concatenated under the main stem, in any order", {
  ind <- dplyr::tibble(id_n = c(2L, 1L, 3L), plot_name = "P",
                       stem_grouping = c(1L, NA, NA))
  res <- suppressMessages(process_stems(ind, concatenate = TRUE))
  expect_equal(sort(res$id_n), c(1L, 3L))
})
