herbarium_df <- function() {
  data.frame(
    colnam = "IRD plot",
    colnbr = c(4353, 4354, 4355),
    suffix = c(NA, NA, "A"),
    add_col = c("J. Ngansop", NA, NA),
    tax_fam = c("Fabaceae", "Annonaceae", NA),
    tax_name = c("Amphimas pterocarpoides",
                 "Synsepalum longecuneatum subsp. longecuneatum", NA),
    country = c("Cameroon", "Cameroon", NA),
    locality = c("Dja Faunal Reserve", "Mpem et Djim", NA),
    plot_name = c("dja012", NA, NA),
    ddlat = c(3.3712, -1.5, NA),
    ddlon = c(12.7321, 11.2, NA),
    forest_description = c("Old-growth forest", NA, NA),
    description = c(
      paste(rep("Tree of 34.2 cm of diameter measured at 1.3 m.", 20),
            collapse = " "),
      NA, NA
    ),
    data_provider = c("DYCOFAC", NA, NA),
    herbier_liste = c("BRLU, P", "BRLU", NA),
    cold = c(12, NA, NA), colm = c(3, 11, NA), coly = c(2024, 2023, NA),
    detby = c("G. Dauby", NA, NA), detm = c(5, NA, NA), dety = c(2025, NA, NA),
    stringsAsFactors = FALSE
  )
}

pdf_pages <- function(path) {
  ## page count of the root /Pages node (pdf() writes it uncompressed)
  bytes <- readBin(path, "raw", file.size(path))
  hits <- grepRaw("/Count [0-9]+", bytes, all = TRUE, value = TRUE)
  max(as.integer(sub("/Count ", "", vapply(hits, rawToChar, character(1)))))
}

test_that(".herbarium_locality() joins locality, plot and coordinates", {
  out <- CafriplotsR:::.herbarium_locality(
    locality = c("Dja.", "Mpem", "", ""),
    plot     = c("dja012", "", "p1", ""),
    lat      = c(3.3712, -1.5, NA, 95),
    lon      = c(12.7321, -11.2, 10, 10)
  )
  expect_equal(out, c(
    "Dja. Plot dja012. 3.3712° N, 12.7321° E.",
    "Mpem. 1.5000° S, 11.2000° W.",
    "Plot p1.",
    ""
  ))
})

test_that(".split_taxon_name() sets rank abbreviations upright", {
  segs <- CafriplotsR:::.split_taxon_name("Synsepalum aff. longecuneatum subsp. x")
  expect_equal(segs$text,
               c("Synsepalum", "aff.", "longecuneatum", "subsp.", "x"))
  expect_equal(segs$italic, c(TRUE, FALSE, TRUE, FALSE, TRUE))
  expect_equal(nrow(CafriplotsR:::.split_taxon_name("")), 0L)
})

test_that(".split_balanced() splits at the most balanced word boundary", {
  expect_equal(
    CafriplotsR:::.split_balanced("Laboratoire de Botanique Systematique et d'Ecologie",
                                  nchar),
    c("Laboratoire de Botanique", "Systematique et d'Ecologie")
  )
  expect_equal(CafriplotsR:::.split_balanced("Herbarium", nchar), "Herbarium")
})

test_that("generate_herbarium_labels() handles a title too long for one line", {
  out <- tempfile(fileext = ".pdf")
  on.exit(unlink(out), add = TRUE)
  expect_no_error(generate_herbarium_labels(
    herbarium_df(), out,
    header_title = "Laboratoire de Botanique Systematique et d'Ecologie",
    header_subtitle = "Ecological voucher", device = "pdf", family = "sans"
  ))
})

test_that(".clean_label_text() strips NA tokens but keeps words", {
  expect_equal(
    CafriplotsR:::.clean_label_text(c("Xylopia NA", NA, "Annonaceae", NaN)),
    c("Xylopia", "", "Annonaceae", "")
  )
})

test_that("generate_herbarium_labels() writes one page per 6 labels", {
  out <- tempfile(fileext = ".pdf")
  on.exit(unlink(out), add = TRUE)
  df <- herbarium_df()[rep(1:3, 3), ]   # 9 labels -> 2 pages
  res <- generate_herbarium_labels(
    df, out, header_title = "Herbarium of Cameroon",
    header_subtitle = "Forest plots", footer_text = "Funded by X",
    footer_note = "Send new identifications to curator@example.org",
    device = "pdf", family = "sans"
  )
  expect_identical(res, out)
  expect_true(file.exists(out))
  expect_equal(pdf_pages(out), 2L)
})

test_that("generate_herbarium_labels() works without header or footer", {
  out <- tempfile(fileext = ".pdf")
  on.exit(unlink(out), add = TRUE)
  expect_no_error(generate_herbarium_labels(
    herbarium_df()[3, ], out, footer_cols = NULL, device = "pdf",
    family = "sans"
  ))
  expect_equal(pdf_pages(out), 1L)
})

test_that("generate_herbarium_labels() tolerates missing columns", {
  out <- tempfile(fileext = ".pdf")
  on.exit(unlink(out), add = TRUE)
  expect_no_error(generate_herbarium_labels(
    data.frame(colnbr = 1:2), out, device = "pdf", family = "sans"
  ))
})

test_that("generate_herbarium_labels() draws png logos", {
  skip_if_not_installed("png")
  logo <- tempfile(fileext = ".png")
  out <- tempfile(fileext = ".pdf")
  on.exit(unlink(c(logo, out)), add = TRUE)
  png::writePNG(array(0.5, dim = c(10, 30, 3)), logo)
  expect_no_error(generate_herbarium_labels(
    herbarium_df(), out, header_title = "T", logo_left = logo,
    logo_right = logo, device = "pdf", family = "sans"
  ))
})

test_that("generate_herbarium_labels() validates its arguments", {
  out <- tempfile(fileext = ".pdf")
  expect_error(generate_herbarium_labels(list(), out), "data.frame")
  expect_error(generate_herbarium_labels(herbarium_df()[0, ], out), "no rows")
  expect_error(generate_herbarium_labels(herbarium_df(), tempdir()),
               "not a directory")
  expect_error(generate_herbarium_labels(herbarium_df(), out,
                                         header_title = c("a", "b")),
               "single character")
  expect_error(generate_herbarium_labels(herbarium_df(), out,
                                         logo_left = "nope.png"),
               "not found")
})
