# Tables behind the validation messages (R/validation_report.R)

taxa_names <- function(idtax, con_taxa) data.frame(
  idtax_n = c(1L, 2L, 3L),
  taxon_name = c("Diospyros iturensis", "Diospyros", "Baphia"),
  tax_level = c("species", "genus", "genus"),
  stringsAsFactors = FALSE)
no_synonyms <- function(idtax, con_taxa) data.frame(
  idtax_n = integer(0), idtax_accepted = integer(0))

links <- function(...) {
  data.frame(row = 1:3, plot_name = "P_small", tag = c("10", "11", "12"),
             main_tag = c("45", "50", "999"), inherited = FALSE,
             parent_plot = "P", named_id = c(101L, 105L, NA),
             main_id = c(101L, 105L, NA), main_idtax = c(1L, 3L, NA),
             status = c("ok", "ok", "not_found"), stringsAsFactors = FALSE)
}

test_that("every link is listed, with the checks it fails", {
  local_mocked_bindings(.fetch_taxon_names = taxa_names)
  data <- data.frame(plot_name = "P_small", tag = 10:12, idtax_n = c(2, 1, 1),
                     original_tax_name = c("a", "b", "c"))
  facts <- data.frame(quadrat = c("20_20", "60_60", NA),
                      stem_diameter = c(25, 9.1, NA),
                      stem_status = c("alive", "dead", NA))
  x <- .main_stem_link_table(data, links(), c("20_20_A", "20_20_A", NA), facts,
                             c("compatible", "different", NA))
  expect_equal(x$to_review,
               c("identification level",
                 "quadrat; diameter; main stem dead; identification",
                 "link not resolved"))
  expect_equal(x$taxon[1], "Diospyros")
  expect_equal(x$main_taxon, c("Diospyros iturensis", "Baphia", NA))

  id <- .identification_table(x)
  expect_equal(id$tag, c("11", "10"))
  expect_equal(unname(id$comparison), c("different", "different level"))
})

test_that("stems of a group are compared with the main stem of their own plot", {
  local_mocked_bindings(.fetch_taxon_names = taxa_names,
                        .fetch_accepted_idtax = no_synonyms)
  data <- data.frame(plot_name = c("A", "A", "B", "A"), tag = c(1, 2, 1, 3),
                     multi_tiges_id = c(NA, 1, NA, 9), idtax_n = c(1, 3, 3, 1))
  x <- .multi_stem_table(data)
  expect_equal(x$row, 2L)
  expect_equal(x$main_plot, "A")
  expect_equal(x$comparison, "different")
  expect_equal(nrow(.identification_table(NULL, x)), 1)

  data$multi_tiges_id <- NA
  expect_null(.multi_stem_table(data))
  expect_null(.identification_table(NULL, NULL))
})

test_that("a stem in both tables with one main stem is listed once", {
  local_mocked_bindings(.fetch_taxon_names = taxa_names,
                        .fetch_accepted_idtax = no_synonyms)
  x <- .multi_stem_table(data.frame(plot_name = "A", tag = 1:2,
                                    multi_tiges_id = c(NA, 1), idtax_n = c(1, 3)))
  expect_equal(nrow(.identification_table(x, x)), 1)
})

test_that("the report is a workbook that can be read back", {
  skip_if_not_installed("readxl")
  result <- list(
    summary = list(total_individuals = 3, valid = TRUE, other = 1:2),
    errors = data.frame(),
    warnings = data.frame(severity = "warning", message = strrep("x", 40000)),
    changes_made = data.frame(row = 1, value = I(list(c("a", "b")))),
    details = list(identifications = NULL,
                   main_stem_links = data.frame(tag = "10")))
  f <- tempfile(fileext = ".xlsx")
  on.exit(unlink(f))
  writexl::write_xlsx(.validation_report_sheets(result), f)
  expect_equal(readxl::excel_sheets(f),
               c("summary", "warnings", "main_stem_links", "corrections"))
  expect_equal(readxl::read_excel(f, "corrections")$value, "a; b")

  # Plot metadata: no details
  result$details <- NULL
  expect_named(.validation_report_sheets(result),
               c("summary", "warnings", "corrections"))
})
