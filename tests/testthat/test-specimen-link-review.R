# Individual-specimen linking: parsing, matching and the Step 5 review
#
# The review puts, for each tree, the links proposed from its herbarium columns
# next to the links already stored. These tests cover the pure functions and,
# on an SQLite database, the reads and the transactional write.

# =============================================================================
# Parsing herbarium cells
# =============================================================================

refs_of <- function(x) {
  r <- .extract_herbarium_refs(x)
  paste(r$collector, r$number, dplyr::coalesce(r$suffix, "-"))
}

test_that(".extract_herbarium_refs() reads every reference of a cell", {
  expect_identical(refs_of("Dauby 1234"), "Dauby 1234 -")
  expect_identical(refs_of("Dauby 1234; 1240"), c("Dauby 1234 -", "Dauby 1240 -"))
  expect_identical(refs_of("Dauby 1234 et 1240"), c("Dauby 1234 -", "Dauby 1240 -"))
  expect_identical(refs_of("Dauby 1234 1240"), c("Dauby 1234 -", "Dauby 1240 -"))
  expect_identical(refs_of("Dauby 1234 / Senterre 55"), c("Dauby 1234 -", "Senterre 55 -"))
})

test_that(".extract_herbarium_refs() keeps letter suffixes, in lower case", {
  expect_identical(refs_of("Dauby 1234a"), "Dauby 1234 a")
  expect_identical(refs_of("Dauby 1234, Senterre 55A"), c("Dauby 1234 -", "Senterre 55 a"))
  expect_identical(refs_of("Dauby 1234bis"), "Dauby 1234 bis")
})

test_that(".extract_herbarium_refs() handles the usual writing variants", {
  expect_identical(refs_of("Dauby-1234"), "Dauby 1234 -")
  expect_identical(refs_of("Dauby n° 1234 (BRLU)"), "Dauby 1234 -")
  expect_identical(refs_of("1234 Dauby"), "Dauby 1234 -")
  expect_identical(refs_of("Dauby & Senterre 1234"), "Dauby & Senterre 1234 -")
})

test_that(".extract_herbarium_refs() returns no row when nothing can be read", {
  for (x in list(NA, "", "Dauby", "   ", c("a 1", "b 2"))) {
    expect_equal(nrow(.extract_herbarium_refs(x)), 0)
  }
})

test_that(".parse_herbarium_columns() keeps several links per tree", {
  individuals <- data.frame(
    id_n = c(1L, 2L, 3L),
    tag = c(10, 20, 30),
    code_individu = NA,
    plot_name = "P1",
    idtax_n = c(100L, 200L, 300L),
    herbarium_nbe_char = c("Dauby 5", "Dauby 7", NA),
    herbarium_nbe_type = c("Dauby 1; 2", "Dauby 7", NA),
    stringsAsFactors = FALSE
  )

  parsed <- .parse_herbarium_columns(individuals)

  tree1 <- parsed[parsed$id_n == 1, ]
  expect_equal(nrow(tree1), 3)
  expect_setequal(paste(tree1$link_type, tree1$extracted_number),
                  c("type_individual 1", "type_individual 2", "referenced_individual 5"))

  # the same reference in both columns is the tree's type specimen
  tree2 <- parsed[parsed$id_n == 2, ]
  expect_equal(nrow(tree2), 1)
  expect_identical(tree2$link_type, "type_individual")

  expect_false(3 %in% parsed$id_n)
  expect_true(all(c("extracted_suffix", "original_value") %in% names(parsed)))
})

# =============================================================================
# Matching references to specimens
# =============================================================================

test_that(".match_parsed_to_specimens() matches on suffix and reports near misses", {
  parsed <- dplyr::tibble(
    id_n = 1:4, id_colnam = 9L,
    extracted_collector = "Dauby",
    extracted_number = c(100L, 100L, 200L, 300L),
    extracted_suffix = c(NA, "a", NA, NA),
    link_type = "type_individual"
  )
  specimens <- dplyr::tibble(
    id_specimen = c(1L, 2L, 3L),
    id_colnam = 9L,
    colnbr = c(100, 100, 200),
    suffix = c(NA, "A", "b"),
    idtax_f = 5L,
    colnam = "Dauby"
  )

  matched <- .match_parsed_to_specimens(parsed, specimens)

  expect_equal(nrow(matched), 4)
  expect_identical(matched$id_specimen, c(1L, 2L, NA, NA))
  expect_identical(matched$match_status, c("found", "found", "suffix_differs", "not_found"))
  expect_match(matched$match_note[3], "suffix: b")
})

# =============================================================================
# Building and assessing the review
# =============================================================================

taxa_fixture <- function() {
  dplyr::tibble(
    idtax_n = c(1L, 2L, 3L, 4L),
    family = c("Fabaceae", "Fabaceae", "Fabaceae", "Annonaceae"),
    genus = c("Afzelia", "Afzelia", "Dialium", "Annickia"),
    species = c("bipindensis", "pachyloba", "pachyphyllum", "affinis"),
    name = c("Afzelia bipindensis", "Afzelia pachyloba", "Dialium pachyphyllum",
             "Annickia affinis")
  )
}

linktypes_fixture <- function() {
  dplyr::tibble(
    id_linktype = 1:2,
    linktype = c("type_individual", "referenced_individual"),
    priority = c(100L, 50L)
  )
}

# Tree 1 (field: Afzelia bipindensis): proposes specimen 11 as type (new) and
#   12 as referenced (already stored); also has 13 stored as type.
# Tree 2 (field: Dialium pachyphyllum): proposes specimen 11 as type too, and
#   a reference that was not found.
# Tree 99 is outside the batch and stores specimen 11 as its type.
review_fixture <- function() {
  proposed <- dplyr::tibble(
    id_n = c(1L, 1L, 2L, 2L),
    link_type = c("type_individual", "referenced_individual",
                  "type_individual", "referenced_individual"),
    id_specimen = c(11L, 12L, 11L, NA),
    match_status = c("found", "found", "found", "not_found"),
    extracted_collector = "Dauby",
    extracted_number = c(1L, 2L, 1L, 9L),
    extracted_suffix = NA_character_,
    original_value = c("Dauby 1", "Dauby 2", "Dauby 1", "Dauby 9"),
    source_column = c("herbarium_nbe_type", "herbarium_nbe_char",
                      "herbarium_nbe_type", "herbarium_nbe_char")
  )
  stored <- dplyr::tibble(
    id_link_specimens = c(501L, 502L, 503L),
    id_n = c(1L, 1L, 99L),
    id_specimen = c(12L, 13L, 11L),
    link_type = c("referenced_individual", "type_individual", "type_individual")
  )
  individuals <- dplyr::tibble(
    id_n = c(1L, 2L, 99L), tag = c(10, 20, 990), plot_name = c("P1", "P1", "P9"),
    ind_idtax = c(1L, 3L, 1L)
  )
  specimens <- dplyr::tibble(
    id_specimen = c(11L, 12L, 13L), colnam = "Dauby", colnbr = c(1, 2, 3),
    suffix = NA_character_, spec_idtax = c(1L, 1L, 2L),
    dety = c(2020L, 2015L, 2010L), detm = NA_integer_, detd = NA_integer_
  )
  .build_link_review(proposed, stored, individuals, specimens, taxa_fixture(),
                     linktypes_fixture())
}

row_of <- function(review, id_n, id_specimen, link_type) {
  which(review$id_n == id_n & review$id_specimen %in% id_specimen &
          review$link_type == link_type)
}

test_that(".build_link_review() puts proposals and stored links side by side", {
  rv <- review_fixture()

  expect_identical(rv$source[row_of(rv, 1, 11, "type_individual")], "new")
  expect_identical(rv$source[row_of(rv, 1, 12, "referenced_individual")], "both")
  expect_identical(rv$source[row_of(rv, 1, 13, "type_individual")], "db")
  expect_identical(rv$source[row_of(rv, 99, 11, "type_individual")], "db")
  expect_equal(sum(rv$source == "not_found"), 1)

  # stored rows carry their link id, new rows none
  expect_identical(rv$row_key[row_of(rv, 1, 12, "referenced_individual")], "L501")
  expect_true(is.na(rv$id_link_specimens[row_of(rv, 1, 11, "type_individual")]))
  expect_false(rv$in_batch[row_of(rv, 99, 11, "type_individual")])
  expect_false(anyDuplicated(rv$row_key) > 0)
})

test_that("stored links are kept and conflicting new links unticked by default", {
  rv <- review_fixture()

  expect_true(all(rv$keep[rv$source %in% c("db", "both")]))
  expect_true(all(is.na(rv$keep[rv$source == "not_found"])))

  # specimen 11 is stored as type of tree 99: both proposals start unticked
  expect_false(rv$keep[row_of(rv, 1, 11, "type_individual")])
  expect_false(rv$keep[row_of(rv, 2, 11, "type_individual")])
  expect_identical(.link_review_plan(rv)$n_errors, 0L)
})

test_that("a type conflict appears and clears as links are ticked and unticked", {
  rv <- review_fixture()

  rv$keep[row_of(rv, 1, 11, "type_individual")] <- TRUE
  rv <- .assess_link_review(rv)
  expect_identical(rv$severity[row_of(rv, 1, 11, "type_individual")], "error")
  expect_identical(.link_review_plan(rv)$n_errors, 2L)

  # removing the stored type link of tree 99 settles it
  rv$keep[row_of(rv, 99, 11, "type_individual")] <- FALSE
  rv <- .assess_link_review(rv)
  expect_identical(.link_review_plan(rv)$n_errors, 0L)

  plan <- .link_review_plan(rv)
  expect_equal(nrow(plan$create), 1)
  expect_identical(plan$remove$id_link_specimens, 503L)
})

test_that("the identification a tree takes follows its kept links", {
  rv <- review_fixture()
  r1 <- row_of(rv, 1, 13, "type_individual")

  # tree 1 now: type link to 13 (Afzelia pachyloba) wins over referenced 12
  expect_identical(rv$id_now_name[r1], "Afzelia pachyloba")
  expect_false(rv$id_changes[r1])

  # removing it leaves the referenced specimen 12 (Afzelia bipindensis)
  rv$keep[r1] <- FALSE
  rv <- .assess_link_review(rv)
  expect_identical(rv$id_after_name[r1], "Afzelia bipindensis")
  expect_true(rv$id_changes[r1])
  expect_equal(nrow(.link_review_plan(rv)$id_changes), 1)
})

test_that("between type links the most recent determination wins", {
  rv <- review_fixture()
  rv$keep[row_of(rv, 1, 11, "type_individual")] <- TRUE
  rv$keep[row_of(rv, 99, 11, "type_individual")] <- FALSE
  rv <- .assess_link_review(rv)

  # 11 (determined 2020, A. bipindensis) beats 13 (2010, A. pachyloba)
  expect_identical(rv$id_after_name[rv$id_n == 1][1], "Afzelia bipindensis")
})

test_that("checks flag two types on one pair and disagreeing specimens", {
  rv <- review_fixture()
  rv$keep[row_of(rv, 1, 11, "type_individual")] <- TRUE
  rv$keep[row_of(rv, 99, 11, "type_individual")] <- FALSE
  rv <- .assess_link_review(rv)

  # tree 1 keeps specimens of Afzelia only: no disagreement
  expect_false(any(rv$specimens_disagree[rv$id_n == 1]))

  # a Dialium specimen kept on tree 1 makes them disagree
  extra <- rv[row_of(rv, 1, 12, "referenced_individual"), ]
  extra$link_type <- "type_individual"
  extra$id_link_specimens <- NA_integer_
  extra$source <- "new"
  extra$row_key <- "extra"
  rv2 <- .assess_link_review(dplyr::bind_rows(rv, extra))
  expect_true(any(rv2$two_types))

  extra2 <- extra
  extra2$id_specimen <- 14L
  extra2$spec_genus <- "Dialium"
  extra2$row_key <- "extra2"
  rv3 <- .assess_link_review(dplyr::bind_rows(rv, extra2))
  expect_true(all(rv3$specimens_disagree[rv3$id_n == 1]))
  expect_identical(rv3$disagreeing_genera[rv3$id_n == 1][1], "Afzelia, Dialium")
})

test_that(".classify_taxonomic_match() grades the agreement", {
  expect_identical(
    .classify_taxonomic_match(
      ind_idtax = c(1L, 1L, 1L, 1L, 1L, 1L, NA),
      spec_idtax = c(1L, 2L, 3L, 4L, 9L, NA, 5L),
      ind_family = "Fab", spec_family = c("Fab", "Fab", "Fab", "Ann", NA, NA, "Fab"),
      ind_genus = "Afz", spec_genus = c("Afz", "Afz", "Dia", "Ann", NA, NA, "Afz"),
      ind_species = "bip", spec_species = c("bip", "pac", "pac", "aff", NA, NA, "bip")
    ),
    # the last one: no taxon ID on the tree, but the same genus and species
    c("exact", "same_genus", "same_family", "different_family", "unknown", NA, "exact")
  )
})

test_that(".det_date() tolerates missing parts", {
  d <- .det_date(c(2020, 2020, NA), c(NA, 13, 5), c(NA, 40, 1))
  expect_identical(format(d), c("2020-01-01", "2020-01-01", NA))
})

# =============================================================================
# Filters and display
# =============================================================================

test_that(".review_visible_rows() filters whole trees", {
  rv <- review_fixture()

  expect_identical(.review_visible_rows(rv), seq_len(nrow(rv)))

  # tree 2 has no stored link but a new one: all its rows come along
  with_new <- .review_visible_rows(rv, "with_new")
  expect_setequal(unique(rv$id_n[with_new]), c(1L, 2L))

  not_found <- .review_visible_rows(rv, "not_found")
  expect_setequal(unique(rv$id_n[not_found]), 2L)
  expect_equal(length(not_found), sum(rv$id_n == 2))

  expect_true(all(rv$plot_name[.review_visible_rows(rv, plots = "P9")] == "P9"))

  hidden <- .review_visible_rows(rv, hide_unchanged = TRUE)
  expect_false(any(rv$source[hidden] %in% c("db", "both") &
                     rv$keep[hidden] & rv$severity[hidden] == "ok"))

  expect_identical(.review_visible_rows(rv[0, ]), integer(0))
})

test_that(".link_review_display() builds tick boxes and escapes text", {
  tr <- list(t = function(x) x)
  rv <- review_fixture()
  rv$original_value[1] <- "<b>Dauby</b> 1"

  shown <- .link_review_display(rv, "validator-toggle_row", tr)

  expect_equal(nrow(shown), nrow(rv))
  expect_identical(names(shown)[1:3], c(".order", ".group", ".severity"))

  ticks <- shown[["✓"]]
  expect_true(all(grepl("checked", ticks[rv$keep %in% TRUE])))
  expect_true(all(ticks[rv$source == "not_found"] == ""))
  expect_true(all(grepl("validator-toggle_row", ticks[rv$source != "not_found"])))

  expect_false(any(grepl("<b>", shown[["Herbarium column"]], fixed = TRUE)))
  expect_true(all(shown$Change[rv$source == "new" & !rv$keep] == "Skip"))
})

# =============================================================================
# Database: reads, .add_link_specimens() outcome, transactional apply
# =============================================================================

local_link_db <- function(env = parent.frame()) {
  skip_if_not_installed("RSQLite")
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  withr::defer(DBI::dbDisconnect(con), envir = env)

  DBI::dbExecute(con, "CREATE TABLE data_link_specimens (
    id_link_specimens INTEGER PRIMARY KEY, id_specimen INTEGER, id_n INTEGER,
    id_linktype INTEGER, id_liste_plots INTEGER, type TEXT,
    created_by TEXT, created_at REAL)")
  DBI::dbExecute(con, "INSERT INTO data_link_specimens
    (id_link_specimens, id_specimen, id_n, id_linktype, id_liste_plots, type) VALUES
    (501, 12, 1, 2, NULL, 'referenced_individual'),
    (502, 13, 1, NULL, NULL, 'type_individual'),
    (503, 11, 99, 1, NULL, 'type_individual'),
    (504, 12, 98, 2, NULL, 'referenced_individual'),
    (505, 11, NULL, 3, 7, 'reference_plot')")

  DBI::dbWriteTable(con, "linktypelist", data.frame(
    id_linktype = 1:3,
    linktype = c("type_individual", "referenced_individual", "reference_plot"),
    priority = c(100L, 50L, 10L),
    scope = c("individual", "individual", "plot")
  ))
  DBI::dbWriteTable(con, "specimens", data.frame(
    id_specimen = c(11L, 12L, 13L), id_colnam = 9L, colnbr = c(1, 2, 3),
    suffix = c(NA, "a", NA), idtax_n = c(1L, 7L, 2L), detby = "Dauby",
    dety = c(2020L, NA, 2010L), detm = NA_integer_, detd = NA_integer_
  ))
  DBI::dbWriteTable(con, "table_colnam", data.frame(id_table_colnam = 9L, colnam = "Dauby"))
  DBI::dbWriteTable(con, "table_idtax", data.frame(idtax_n = c(7L, 3L), idtax_good_n = c(1L, NA)))
  DBI::dbWriteTable(con, "data_individuals", data.frame(
    id_n = c(1L, 2L, 98L, 99L), tag = c(10, 20, 980, 990),
    id_table_liste_plots_n = c(7L, 7L, 8L, 8L), idtax_n = c(1L, 7L, 3L, 1L)
  ))
  DBI::dbWriteTable(con, "data_liste_plots", data.frame(
    id_liste_plots = c(7L, 8L), plot_name = c("P1", "P9")
  ))
  con
}

test_that(".fetch_review_links() returns the batch links and outside type links", {
  con <- local_link_db()

  links <- .fetch_review_links(con, id_n = c(1, 2), id_specimen = c(11, 12))

  # 501, 502 belong to tree 1; 503 makes 11 the type of tree 99; 504 is a
  # referenced link of another tree and 505 a plot link: both left out
  expect_setequal(links$id_link_specimens, c(501L, 502L, 503L))
  expect_identical(links$link_type[links$id_link_specimens == 502], "type_individual")

  expect_equal(nrow(.fetch_review_links(con, integer(0), NA)), 0)
})

test_that("tree and specimen details resolve synonyms", {
  con <- local_link_db()

  spec <- .fetch_review_specimens(con, c(12, 13, NA))
  expect_identical(spec$spec_idtax[spec$id_specimen == 12], 1L)  # 7 -> 1
  expect_identical(spec$colnam[1], "Dauby")

  ind <- .fetch_review_individuals(con, c(2, 98))
  expect_identical(ind$ind_idtax[ind$id_n == 2], 1L)   # 7 -> 1
  expect_identical(ind$ind_idtax[ind$id_n == 98], 3L)  # no accepted name: kept
  expect_identical(ind$plot_name[ind$id_n == 98], "P9")
})

test_that(".add_link_specimens() reports the links already stored", {
  con <- local_link_db()

  result <- suppressMessages(.add_link_specimens(
    dplyr::tibble(id_specimen = c(12L, 13L), id_n = c(1L, 2L), id_linktype = c(2L, 2L)),
    col_names_select = c("id_specimen", "id_n", "id_linktype"),
    launch_adding_data = FALSE, validate = FALSE, con = con
  ))

  expect_equal(nrow(result), 1)
  expect_equal(attr(result, "n_existing"), 1)
  expect_equal(attr(result, "n_added"), 0L)
})

plan_fixture <- function(create_specimen = 13L) {
  list(
    create = dplyr::tibble(id_n = 2L, id_specimen = create_specimen,
                           link_type = "type_individual"),
    remove = dplyr::tibble(id_link_specimens = 503L),
    id_changes = dplyr::tibble(),
    n_errors = 0L
  )
}

count_links <- function(con) {
  DBI::dbGetQuery(con, "SELECT COUNT(*) AS n FROM data_link_specimens")$n
}

test_that(".apply_link_plan() changes nothing in a dry run", {
  con <- local_link_db()

  result <- suppressMessages(.apply_link_plan(con, plan_fixture(), dry_run = TRUE))

  expect_true(result$dry_run)
  expect_equal(result$n_created, 1)
  expect_equal(result$n_removed, 1)
  expect_equal(count_links(con), 5)
})

test_that(".apply_link_plan() removes and creates in one go", {
  con <- local_link_db()

  result <- suppressMessages(.apply_link_plan(con, plan_fixture(), dry_run = FALSE))

  expect_equal(result$n_created, 1)
  expect_equal(result$n_removed, 1)
  ids <- DBI::dbGetQuery(con, "SELECT id_link_specimens, id_n, id_specimen FROM data_link_specimens")
  expect_false(503 %in% ids$id_link_specimens)
  expect_true(any(ids$id_n == 2 & ids$id_specimen == 13))
})

test_that(".apply_link_plan() rolls the removal back when the creation fails", {
  con <- local_link_db()

  # specimen 777 does not exist: validation fails after the removal
  expect_error(
    suppressMessages(.apply_link_plan(con, plan_fixture(777L), dry_run = FALSE)),
    "Missing specimen"
  )
  expect_equal(count_links(con), 5)
  expect_true(503 %in% DBI::dbGetQuery(con, "SELECT id_link_specimens FROM data_link_specimens")$id_link_specimens)
})

# =============================================================================
# Step 5 and Step 6 modules
# =============================================================================

fake_i18n <- function() shiny::reactive(list(t = function(x) x))

test_that("Step 5 builds the review, toggles links and confirms a plan", {
  skip_if_not_installed("shiny")
  db <- local_link_db()

  proposed <- dplyr::tibble(
    id_n = c(1L, 2L), tag = c(10, 20), plot_name = "P1",
    link_type = "type_individual", id_specimen = c(11L, 13L),
    match_status = "found", extracted_collector = "Dauby",
    extracted_number = c(1L, 3L), extracted_suffix = NA_character_,
    original_value = c("Dauby 1", "Dauby 3"),
    source_column = "herbarium_nbe_type"
  )

  testthat::local_mocked_bindings(
    .fetch_review_taxa = function(idtax) taxa_fixture(),
    .package = "CafriplotsR"
  )

  shiny::testServer(
    mod_taxonomic_validator_server,
    args = list(
      preliminary_links = shiny::reactive(proposed),
      con_taxa = shiny::reactive(NULL),
      i18n = fake_i18n(),
      con = shiny::reactive(db)
    ), {
      session$setInputs(validate_taxonomy = 1)
      rv <- review()
      expect_false(is.null(rv))

      # tree 1 proposes 11, already the type of tree 99: unticked, no error
      new_11 <- rv$row_key[rv$id_n == 1 & rv$id_specimen %in% 11 & rv$source == "new"]
      expect_false(rv$keep[rv$row_key == new_11])

      # the table renders
      expect_no_error(output$review_table)

      # ticking it creates a conflict that blocks confirmation
      session$setInputs(toggle_row = new_11)
      expect_true(review()$keep[review()$row_key == new_11])
      session$setInputs(confirm_selection = 1)
      expect_false(validation_complete())

      # removing tree 99's stored type link settles it
      session$setInputs(toggle_row = "L503")
      session$setInputs(confirm_selection = 2)
      expect_true(validation_complete())

      plan <- final_plan()
      # tree 2's proposal of 13 stays unticked: 13 is stored as tree 1's type
      expect_identical(plan$create$id_specimen, 11L)
      expect_identical(plan$remove$id_link_specimens, 503L)

      # any later change asks for a new confirmation
      session$setInputs(toggle_row = new_11)
      expect_false(validation_complete())

      # bulk actions apply to the links shown
      session$setInputs(show_trees = "all", filter_plots = NULL, hide_unchanged = FALSE)
      session$setInputs(untick_new = 1)
      expect_false(any(review()$keep[review()$source == "new"]))
      session$setInputs(tick_new = 1)
      expect_true(all(review()$keep[review()$source == "new"]))
    }
  )
})

test_that("Step 6 applies a plan, dry run first", {
  skip_if_not_installed("shiny")
  db <- local_link_db()

  shiny::testServer(
    mod_link_executor_server,
    args = list(
      validated_links = shiny::reactive(plan_fixture()),
      con = shiny::reactive(db),
      i18n = fake_i18n()
    ), {
      session$setInputs(dry_run = TRUE, create_links = 1)
      expect_true(execution_results()$dry_run)
      expect_equal(count_links(db), 5)
      expect_false(execution_complete())

      session$setInputs(dry_run = FALSE, create_links = 2)
      expect_true(execution_results()$success)
      expect_equal(execution_results()$n_created, 1)
      expect_equal(execution_results()$n_removed, 1)
      expect_true(execution_complete())
      expect_equal(count_links(db), 5)  # one removed, one added
    }
  )
})

# =============================================================================
# Rows of one tree, identification history and determinations
# =============================================================================

# Tree 1 (batch) and row 5 (not in batch) are two rows of the same tree, 5
# being the reference. Row 5 stores specimen 13 as its type, and governs the
# field identification (Annickia affinis, changed in 2024 from A. pachyloba).
group_fixture <- function() {
  proposed <- dplyr::tibble(
    id_n = 1L, link_type = "type_individual", id_specimen = 13L,
    match_status = "found", extracted_collector = "Dauby", extracted_number = 3L,
    original_value = "Dauby 3", source_column = "herbarium_nbe_type"
  )
  stored <- dplyr::tibble(
    id_link_specimens = 601L, id_n = 5L, id_specimen = 13L,
    link_type = "type_individual"
  )
  individuals <- dplyr::tibble(
    id_n = c(1L, 5L), tag = c(10, 50), id_liste_plots = c(7L, 8L),
    plot_name = c("P1", "OBS"), idtax_n = c(1L, 4L), ind_idtax = c(1L, 4L)
  )
  specimens <- dplyr::tibble(
    id_specimen = 13L, colnam = "Dauby", colnbr = 3, suffix = NA_character_,
    spec_idtax = 2L, detby = "Hawthorne", dety = 2019L, detm = NA_integer_,
    detd = NA_integer_
  )
  groups <- dplyr::tibble(
    id_n = c(1L, 5L), id_n_group = 5L, idtax_group = 4L, idtax_group_from = 5L,
    in_input = c(TRUE, FALSE)
  )
  history <- dplyr::tibble(
    id_n = 5L, modif_date = as.Date("2024-06-12"), idtax_before = 2L,
    modif_by = "gdauby"
  )
  census <- dplyr::tibble(id_liste_plots = c(7L, 8L), first_census_year = c(2012L, 2020L))

  .build_link_review(proposed, stored, individuals, specimens, taxa_fixture(),
                     linktypes_fixture(), groups = groups, history = history,
                     census = census)
}

test_that("the links of the other rows of a tree are reviewed with it", {
  rv <- group_fixture()

  expect_equal(nrow(rv), 2)
  expect_true(all(rv$id_n_group == 5L))
  expect_true(all(rv$group_in_batch))
  # the block is headed by the batch row
  expect_true(all(rv$primary_id_n == 1L))

  # one tree with one type specimen on two of its rows: no conflict
  expect_false(any(rv$type_conflict))
  expect_true(rv$keep[rv$source == "db"])
  # the new link starts unticked for another reason: the specimen (Fabaceae)
  # and the tree's field identification (Annonaceae) differ in family
  expect_identical(rv$taxonomic_match[rv$source == "new"], "different_family")
  expect_false(rv$keep[rv$source == "new"])
})

test_that("the field identification comes from the row governing the tree", {
  rv <- group_fixture()

  expect_true(all(rv$ind_name == "Annickia affinis"))
  expect_true(all(rv$field_modif_date == as.Date("2024-06-12")))
  expect_true(all(rv$field_before_name == "Afzelia pachyloba"))
  expect_true(all(rv$field_first_census == 2020L))

  # the specimen linked on row 5 governs the identification of the tree
  expect_true(all(rv$id_now_name == "Afzelia pachyloba"))
  expect_true(all(rv$id_now_det == "Hawthorne 2019"))
  expect_true(all(rv$id_now_from_specimen))
})

test_that("the tree header dates the field identification and the determination", {
  tr <- list(t = function(x) x)
  shown <- .link_review_display(group_fixture(), "toggle", tr)

  header <- shown$.group[1]
  expect_match(header, "P1 \u00b7 tag 10", fixed = TRUE)
  expect_match(header, "field: Annickia affinis (changed 2024-06-12 by gdauby, before: Afzelia pachyloba, from OBS tag 50)", fixed = TRUE)
  expect_match(header, "ID: Afzelia pachyloba (det. Hawthorne 2019)", fixed = TRUE)

  # the stored link sits on the other row of the tree
  expect_match(shown$Source[shown$Source != "New"], "on OBS tag 50", fixed = TRUE)
})

test_that("without a recorded change the header gives the first census", {
  tr <- list(t = function(x) x)
  rv <- review_fixture()
  rv$field_first_census <- 2012L
  shown <- .link_review_display(rv, "toggle", tr)

  expect_match(shown$.group[1], "(no recorded change, 1st census 2012)", fixed = TRUE)
  # no determiner recorded on that specimen: the year alone
  expect_match(shown$.group[1], "(det. 2010)", fixed = TRUE)

  # tree 2 keeps no specimen: its identification is the field one
  header_2 <- shown$.group[rv$id_n == 2][1]
  expect_match(header_2, "ID: Dialium pachyphyllum (= field)", fixed = TRUE)
})

test_that("history and census are read from the database, tolerating old schemas", {
  con <- local_link_db()

  # before the followup_idtax migration: dates only
  DBI::dbWriteTable(con, "followup_updates_individuals", data.frame(
    id_n = c(1L, 1L, 2L), modif_type = c("idtax_n", "idtax_n", "tag"),
    date_modified = c("2020-01-05", "2023-03-01", "2024-01-01"),
    data_modif_y = NA, data_modif_m = NA, data_modif_d = NA
  ))
  hist <- .fetch_review_id_history(con, c(1, 2))
  expect_equal(nrow(hist), 1)
  expect_identical(hist$modif_date, as.Date("2023-03-01"))
  expect_true(is.na(hist$idtax_before))

  # after it: the taxon before and the author
  DBI::dbExecute(con, "ALTER TABLE followup_updates_individuals ADD COLUMN idtax_n INTEGER")
  DBI::dbExecute(con, "ALTER TABLE followup_updates_individuals ADD COLUMN idtax_n_new INTEGER")
  DBI::dbExecute(con, "ALTER TABLE followup_updates_individuals ADD COLUMN created_by TEXT")
  DBI::dbExecute(con, "INSERT INTO followup_updates_individuals
    (id_n, modif_type, date_modified, idtax_n, idtax_n_new, created_by)
    VALUES (1, 'idtax_n', '2025-07-14', 3, 1, 'gdauby')")
  hist <- .fetch_review_id_history(con, 1)
  expect_identical(hist$idtax_before, 3L)
  expect_identical(hist$modif_by, "gdauby")

  # no followup table at all: empty, no error
  DBI::dbExecute(con, "DROP TABLE followup_updates_individuals")
  expect_equal(nrow(suppressMessages(.fetch_review_id_history(con, 1))), 0)

  DBI::dbWriteTable(con, "subplotype_list", data.frame(id_subplotype = c(1L, 2L),
                                                       type = c("census", "soil")))
  DBI::dbWriteTable(con, "data_liste_sub_plots", data.frame(
    id_table_liste_plots = c(7L, 7L, 7L, 8L), id_type_sub_plot = c(1L, 1L, 2L, 1L),
    year = c(2016L, 2012L, 2001L, 2020L)
  ))
  census <- .fetch_review_first_census(con, c(7, 8))
  expect_identical(census$first_census_year[census$id_liste_plots == 7], 2012L)
  expect_identical(census$first_census_year[census$id_liste_plots == 8], 2020L)
})

test_that("groups read through .same_tree_groups() bring the other rows' links", {
  con <- local_link_db()
  DBI::dbExecute(con, "ALTER TABLE data_individuals ADD COLUMN id_n_reference INTEGER")
  # row 99 (another plot) is the reference of tree 1
  DBI::dbExecute(con, "UPDATE data_individuals SET id_n_reference = 99 WHERE id_n = 1")

  batch_rows <- .fetch_review_individuals(con, 1)
  groups <- suppressMessages(.same_tree_groups(batch_rows, con, NULL))
  expect_setequal(groups$id_n, c(1L, 99L))

  stored <- .fetch_review_links(con, groups$id_n, 11)
  # 503 (type of 11) is on row 99: a link of the same tree now
  expect_true(503L %in% stored$id_link_specimens)

  proposed <- dplyr::tibble(
    id_n = 1L, link_type = "type_individual", id_specimen = 11L,
    match_status = "found", original_value = "Dauby 1",
    source_column = "herbarium_nbe_type"
  )
  individuals <- .fetch_review_individuals(con, c(groups$id_n, stored$id_n))
  specimens <- .fetch_review_specimens(con, c(11, stored$id_specimen))

  rv <- .build_link_review(proposed, stored, individuals, specimens, taxa_fixture(),
                           linktypes_fixture(), groups = groups)

  # specimen 11, type of row 99 and proposed for row 1: the same tree, no conflict
  expect_false(any(rv$type_conflict))
  expect_true(all(rv$group_in_batch))
  expect_true(all(rv$primary_id_n == 1L))
})

# ---- Starting over: each step clears itself when the step before changes ----

test_that("Step 2 clears its parse when the selection of individuals changes", {
  skip_if_not_installed("shiny")
  individuals <- shiny::reactiveVal(data.frame(
    id_n = 1L, tag = 10, code_individu = NA, plot_name = "P1", idtax_n = 100L,
    herbarium_nbe_char = NA, herbarium_nbe_type = "Dauby 1",
    stringsAsFactors = FALSE
  ))

  shiny::testServer(
    mod_herbarium_parser_server,
    args = list(individuals_data = individuals, i18n = fake_i18n()), {
      session$setInputs(parse_herbarium = 1)
      expect_equal(nrow(parsed_data()), 1)
      expect_true(parsing_complete())

      individuals(NULL)
      session$flushReact()
      expect_null(parsed_data())
      expect_false(parsing_complete())
    }
  )
})

test_that("Step 3 clears applied matches when asked to reset", {
  skip_if_not_installed("shiny")
  reset <- shiny::reactiveVal(0)

  shiny::testServer(
    mod_lookup_matcher_server,
    args = list(
      invalid_values = shiny::reactive(list(collector = "Dauby")),
      con = shiny::reactive(NULL),
      reset = reset
    ), {
      session$setInputs(skip_matching = 1)
      expect_true(matches_applied())

      reset(1)
      session$flushReact()
      expect_false(matches_applied())
      expect_identical(user_matches(), list())
    }
  )
})

test_that("Step 4 clears retrieved specimens when its inputs change", {
  skip_if_not_installed("shiny")
  parsed <- shiny::reactiveVal(data.frame(id_n = 1L))

  shiny::testServer(
    mod_specimen_retriever_server,
    args = list(
      parsed_data = parsed,
      collector_matches = shiny::reactive(list(collector = list(Dauby = "1"))),
      con = shiny::reactive(NULL),
      i18n = fake_i18n()
    ), {
      session$flushReact()
      retrieved_specimens(data.frame(id_n = 1L))
      retrieval_complete(TRUE)

      parsed(NULL)
      session$flushReact()
      expect_null(retrieved_specimens())
      expect_false(retrieval_complete())
    }
  )
})

test_that("Step 5 clears the review when the retrieved specimens change", {
  skip_if_not_installed("shiny")
  db <- local_link_db()
  proposed <- shiny::reactiveVal(dplyr::tibble(
    id_n = 2L, tag = 20, plot_name = "P1",
    link_type = "type_individual", id_specimen = 13L,
    match_status = "found", extracted_collector = "Dauby",
    extracted_number = 3L, extracted_suffix = NA_character_,
    original_value = "Dauby 3", source_column = "herbarium_nbe_type"
  ))

  testthat::local_mocked_bindings(
    .fetch_review_taxa = function(idtax) taxa_fixture(),
    .package = "CafriplotsR"
  )

  shiny::testServer(
    mod_taxonomic_validator_server,
    args = list(
      preliminary_links = proposed,
      con_taxa = shiny::reactive(NULL),
      i18n = fake_i18n(),
      con = shiny::reactive(db)
    ), {
      session$setInputs(validate_taxonomy = 1)
      expect_false(is.null(review()))
      expect_gt(review_built(), 0)

      proposed(NULL)
      session$flushReact()
      expect_null(review())
      expect_null(final_plan())
      expect_false(validation_complete())
      expect_equal(review_built(), 0)
    }
  )
})
