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


# ---- groups and identification ----------------------------------------------
#
# 10 <- 20 : a plot row (10) and its observatory row (20), both to species
# 30       : unlinked
# 40 <- 50 : a tree whose only specimen is linked to the observatory row (50)
# 60 <- 70 : a plot row left unidentified (60), its observatory row to genus
#            (70, "Morinda"): the id_n 354067 case

make_group_db <- function(column = TRUE) {
  con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
  ind <- data.frame(
    id_n = c(10L, 20L, 30L, 40L, 50L, 60L, 70L),
    idtax_n = c(100L, 200L, 300L, 400L, 400L, 900L, 901L),
    original_tax_name = NA_character_,
    stringsAsFactors = FALSE)
  if (column) ind$id_n_reference <- c(NA, 10L, NA, NA, 40L, NA, 60L)
  DBI::dbWriteTable(con, "data_individuals", ind)
  DBI::dbWriteTable(con, "table_idtax", data.frame(
    idtax_n = c(100L, 200L, 300L, 400L, 401L, 900L, 901L),
    idtax_good_n = NA_integer_))
  # The taxa table, read for the precision of each identification (the tests
  # pass this same connection as con_taxa)
  DBI::dbWriteTable(con, "table_taxa", data.frame(
    idtax_n   = c(100L, 200L, 300L, 400L, 401L, 900L, 901L),
    tax_fam   = c("A", "B", "C", "D", "D", NA, "Rubiaceae"),
    tax_gen   = c("Aa", "Bb", "Cc", "Dd", "Dd", NA, "Morinda"),
    tax_esp   = c("x", "y", "z", "w", "v", NA, NA),
    tax_rank01 = NA_character_, tax_nam01 = NA_character_,
    tax_level = c("species", "species", "species", "species", "species",
                  "higher", "genus"),
    morpho_species = FALSE, idtax_good_n = NA_integer_,
    stringsAsFactors = FALSE))
  DBI::dbWriteTable(con, "data_link_specimens", data.frame(
    id_n = 50L, id_specimen = 9L, id_linktype = 1L))
  DBI::dbWriteTable(con, "specimens", data.frame(
    id_specimen = 9L, idtax_n = 401L, id_colnam = 3L, colnbr = "1234",
    suffix = NA_character_, dety = 2025L, detm = 3L, detd = 1L,
    id_tropicos = NA_integer_, id_brlu = NA_integer_))
  DBI::dbWriteTable(con, "table_colnam", data.frame(
    id_table_colnam = 3L, colnam = "Pheno Tree"))
  DBI::dbWriteTable(con, "linktypelist", data.frame(
    id_linktype = 1L, priority = 100L))
  con
}

test_that(".same_tree_groups() adds the other rows of the tree", {
  skip_if_not_installed("RSQLite")
  con <- make_group_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  g <- .same_tree_groups(data.frame(id_n = c(20L, 30L), idtax_n = c(200L, 300L)), con)
  g <- g[order(g$id_n), ]
  expect_equal(g$id_n, c(10L, 20L, 30L))
  expect_equal(g$id_n_group, c(10L, 10L, 30L))
  # the reference's idtax_n governs the group, not the member's own
  expect_equal(g$idtax_group, c(100L, 100L, 300L))
  expect_equal(g$in_input, c(FALSE, TRUE, TRUE))
  expect_equal(g$idtax_group_from, c(10L, 10L, 30L))

  # from the reference side, the member is found too
  g2 <- .same_tree_groups(data.frame(id_n = 40L, idtax_n = 400L), con)
  expect_setequal(g2$id_n, c(40L, 50L))
  expect_true(all(g2$id_n_group == 40L))
})

test_that(".same_tree_groups() takes the most precise identification of the tree", {
  skip_if_not_installed("RSQLite")
  con <- make_group_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  # a genus on the observatory row names the unidentified plot row
  g <- .same_tree_groups(data.frame(id_n = 60L, idtax_n = 900L), con, con_taxa = con)
  expect_setequal(g$id_n, c(60L, 70L))
  expect_true(all(g$idtax_group == 901L))
  expect_true(all(g$idtax_group_from == 70L))

  # two species: a tie, the reference's wins
  g2 <- .same_tree_groups(data.frame(id_n = 20L, idtax_n = 200L), con, con_taxa = con)
  expect_true(all(g2$idtax_group == 100L))

  # without the taxa database precision cannot be ranked: the reference's
  g3 <- .same_tree_groups(data.frame(id_n = 60L, idtax_n = 900L), con, con_taxa = NULL)
  expect_true(all(g3$idtax_group == 900L))
})

test_that(".same_tree_groups() leaves every individual alone without the column", {
  skip_if_not_installed("RSQLite")
  con <- make_group_db(column = FALSE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  g <- .same_tree_groups(data.frame(id_n = c(20L, 30L), idtax_n = c(200L, 300L)), con)
  expect_equal(g$id_n, g$id_n_group)
  expect_equal(g$idtax_group, c(200L, 300L))
  expect_true(all(g$in_input))
})

test_that(".pick_specimen_per_group() ranks the links of every member together", {
  groups <- data.frame(id_n = c(10L, 20L, 30L), id_n_group = c(10L, 10L, 30L))
  links <- data.frame(
    id_n        = c(10L, 20L, 20L, 30L),
    id_specimen = c(1L, 2L, 3L, 4L),
    priority    = c(50L, 100L, 100L, 0L),
    det_date    = as.Date(c("2024-01-01", "2010-01-01", "2020-01-01", "2000-01-01")))
  res <- .pick_specimen_per_group(links, groups)
  res <- res[order(res$id_n_group), ]
  # group 10: priority first (100 beats 50), then the most recent determination
  expect_equal(res$id_specimen, c(3L, 4L))
})

test_that(".upd_identification() resolves a member over its tree", {
  skip_if_not_installed("RSQLite")
  con <- make_group_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  ident <- .upd_identification(20L, con, con_taxa = con)
  expect_equal(ident$idtax_n, 200L)            # its own, stored and kept
  expect_equal(ident$idtax_group_n, 100L)      # a tie: the reference's
  expect_equal(ident$idtax_group_from, 10L)
  expect_equal(ident$idtax_individual_f, 100L)
  expect_equal(ident$governed_by, "group")
  expect_equal(ident$id_n_group, 10L)
  expect_setequal(ident$group_members, c(10L, 20L))

  ref <- .upd_identification(10L, con, con_taxa = con)
  expect_equal(ref$governed_by, "individual")
  expect_equal(ref$idtax_individual_f, 100L)

  # the unidentified plot row takes the observatory's genus
  plot_row <- .upd_identification(60L, con, con_taxa = con)
  expect_equal(plot_row$governed_by, "group")
  expect_equal(plot_row$idtax_group_from, 70L)
  expect_equal(plot_row$idtax_individual_f, 901L)
})

test_that(".upd_identification() lets a member's specimen govern the reference", {
  skip_if_not_installed("RSQLite")
  con <- make_group_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  ident <- .upd_identification(40L, con, con_taxa = con)
  expect_equal(ident$governed_by, "specimen")
  expect_equal(ident$specimen$id_n, 50L)       # the link is on the other row
  expect_equal(ident$idtax_individual_f, 401L)

  alone <- .upd_identification(30L, con, con_taxa = con)
  expect_equal(alone$governed_by, "individual")
  expect_equal(alone$idtax_individual_f, 300L)
})

test_that("merge_individuals_taxa() gives every row of a tree the group's identification", {
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("dbplyr")
  con <- make_group_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  local_mocked_bindings(
    .validate_backbone = function(backbone = "internal", ...) backbone,
    try_open_postgres_table = function(table, con) dplyr::tbl(con, table),
    add_taxa_table_taxa = function(ids = NULL, backbone = "internal")
      dplyr::tibble(idtax_n = unique(as.integer(ids)))
  )

  res <- suppressMessages(merge_individuals_taxa(
    id_individual = c(10L, 20L, 30L, 40L, 50L, 60L, 70L), con = con, con_taxa = con))
  res <- res[order(res$id_n), ]
  # 10/20: a tie, the reference's; 40/50: the specimen on the observatory row;
  # 60/70: the observatory's genus over the unidentified plot row
  expect_equal(res$idtax_individual_f, c(100L, 100L, 300L, 401L, 401L, 901L, 901L))
  expect_equal(res$id_n_group, c(10L, 10L, 30L, 40L, 40L, 60L, 60L))
  expect_equal(res$idtax_n, c(100L, 200L, 300L, 400L, 400L, 900L, 901L))   # stored values kept

  # extracting one row alone still resolves it over its whole tree
  one <- suppressMessages(merge_individuals_taxa(
    id_individual = 20L, con = con, con_taxa = con))
  expect_equal(nrow(one), 1L)
  expect_equal(one$idtax_individual_f, 100L)
  plot_row <- suppressMessages(merge_individuals_taxa(
    id_individual = 40L, con = con, con_taxa = con))
  expect_equal(plot_row$idtax_individual_f, 401L)
  morinda <- suppressMessages(merge_individuals_taxa(
    id_individual = 60L, con = con, con_taxa = con))
  expect_equal(morinda$idtax_individual_f, 901L)
})

test_that("merge_individuals_taxa() is unchanged without id_n_reference", {
  skip_if_not_installed("RSQLite")
  skip_if_not_installed("dbplyr")
  con <- make_group_db(column = FALSE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  local_mocked_bindings(
    .validate_backbone = function(backbone = "internal", ...) backbone,
    try_open_postgres_table = function(table, con) dplyr::tbl(con, table),
    add_taxa_table_taxa = function(ids = NULL, backbone = "internal")
      dplyr::tibble(idtax_n = unique(as.integer(ids)))
  )

  res <- suppressMessages(merge_individuals_taxa(
    id_individual = c(10L, 20L, 30L, 40L, 50L, 60L, 70L), con = con, con_taxa = con))
  res <- res[order(res$id_n), ]
  # each row its own: 50 keeps its specimen, 40 does not see it, 60 stays indet
  expect_equal(res$idtax_individual_f, c(100L, 200L, 300L, 400L, 401L, 900L, 901L))
  expect_equal(res$id_n_group, res$id_n)
})


# ---- features shared over the tree ------------------------------------------
#
# 10 <- 20 again. The plot row (10) has a diameter at its census; the
# observatory row (20) has a leaf area (no census) and a diameter at the
# observatory's census.

make_feature_db <- function(column = TRUE) {
  con <- make_group_db(column = column)
  DBI::dbWriteTable(con, "traitlist", data.frame(
    id_trait = c(1L, 2L), trait = c("stem_diameter", "leaf_area"),
    valuetype = "numeric", traitdescription = NA_character_,
    expectedunit = c("cm", "cm2"), minallowedvalue = 0, maxallowedvalue = 1e4,
    stringsAsFactors = FALSE))
  DBI::dbWriteTable(con, "data_traits_measures", data.frame(
    id_trait_measures = 1:3,
    id_data_individuals = c(10L, 20L, 20L),
    id_sub_plots = c(101L, NA, 202L),
    traitvalue = c(55.2, 87.5, 54.0),
    traitvalue_char = NA_character_,
    issue = NA_character_,
    traitid = c(1L, 2L, 1L),
    id_table_liste_plots = c(1L, 2L, 2L),
    year = 2024L, month = 3L, day = 1L,
    stringsAsFactors = FALSE))
  con
}

test_that(".share_same_tree_measurements() copies, and keeps census rows apart", {
  raw <- data.frame(id_data_individuals = c(10L, 20L, 20L),
                    id_sub_plots = c(101L, NA, 202L),
                    trait = c("stem_diameter", "leaf_area", "stem_diameter"))
  src <- data.frame(id_n = 10L, id_n_source = 20L)

  wide <- .share_same_tree_measurements(raw, 10L, src, share_census = FALSE)
  expect_equal(nrow(wide), 2L)
  expect_true(all(wide$id_data_individuals == 10L))
  expect_equal(wide$id_n_source[wide$trait == "leaf_area"], 20L)
  expect_true(is.na(wide$id_n_source[wide$trait == "stem_diameter"]))

  long <- .share_same_tree_measurements(raw, 10L, src, share_census = TRUE)
  expect_equal(nrow(long), 3L)
  expect_equal(sum(long$id_n_source %in% 20L), 2L)
})

test_that("query_individual_features() shares a tree's measurements", {
  skip_if_not_installed("RSQLite")
  con <- make_feature_db()
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  q <- function(...) suppressMessages(query_individual_features(
    individual_ids = 10L, census_strategy = "mean", con = con, ...))

  # long: everything, each borrowed row naming its source
  long <- q(format = "long")
  expect_setequal(long$id_trait_measures, 1:3)
  expect_true(all(long$id_data_individuals == 10L))
  expect_equal(sort(long$id_n_source[!is.na(long$id_n_source)]), c(20L, 20L))
  # a borrowed measurement keeps its own plot and census
  borrowed_dbh <- long[long$id_trait_measures == 3L, ]
  expect_equal(borrowed_dbh$id_table_liste_plots, 2L)
  expect_equal(borrowed_dbh$id_sub_plots, 202L)

  # wide: the leaf area comes over, the observatory's diameter does not
  wide <- q(format = "wide")
  expect_equal(nrow(wide), 1L)
  expect_equal(wide$leaf_area, 87.5)
  expect_equal(wide$stem_diameter, 55.2)

  # switched off: the individual's own only
  own <- q(format = "long", include_same_tree = FALSE)
  expect_equal(own$id_trait_measures, 1L)
})

test_that("query_individual_features() shares nothing without the column", {
  skip_if_not_installed("RSQLite")
  con <- make_feature_db(column = FALSE)
  on.exit(DBI::dbDisconnect(con), add = TRUE)

  long <- suppressMessages(query_individual_features(
    individual_ids = 10L, census_strategy = "mean", con = con, format = "long"))
  expect_equal(long$id_trait_measures, 1L)
})
