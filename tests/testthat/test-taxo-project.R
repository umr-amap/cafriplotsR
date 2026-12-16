# Project files of the taxonomic matching app (R/taxo_project_store.R) and
# the pieces that put a project back (review decisions, saved results)

skip_if_not_installed("RSQLite")

new_project <- function(name = "my names_2026-12-16") {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  path <- CafriplotsR:::.taxo_project_path(dir, name)
  CafriplotsR:::.taxo_project_create(path, name, source = "my names.xlsx")
  path
}

# -- store -----------------------------------------------------------------------

test_that("a new project is recognised and carries its metadata", {
  path <- new_project()
  expect_true(file.exists(path))
  expect_true(CafriplotsR:::.taxo_is_project_file(path))

  meta <- CafriplotsR:::.taxo_project_meta(path)
  expect_identical(meta$name, "my names_2026-12-16")
  expect_identical(meta$source, "my names.xlsx")
  expect_identical(meta$format, "cafriplotsr-taxo-match")
  expect_false(is.na(meta$created_at))
})

test_that("objects round-trip with their types intact", {
  path <- new_project()
  df <- data.frame(
    taxon = c("Garcinia kola", NA),
    n = c(1L, 2L),
    when = as.Date(c("2026-01-01", "2026-02-01")),
    stringsAsFactors = FALSE
  )
  CafriplotsR:::.taxo_project_put(path, "input_data", df)
  expect_identical(CafriplotsR:::.taxo_project_get(path, "input_data"), df)

  # overwriting replaces
  CafriplotsR:::.taxo_project_put(path, "input_data", df[1, ])
  expect_identical(CafriplotsR:::.taxo_project_get(path, "input_data"), df[1, ])

  expect_null(CafriplotsR:::.taxo_project_get(path, "absent"))
  CafriplotsR:::.taxo_project_drop(path, "input_data")
  expect_null(CafriplotsR:::.taxo_project_get(path, "input_data"))
})

test_that("metadata values are stored as text, NULL and NA as missing", {
  path <- new_project()
  CafriplotsR:::.taxo_project_meta_set(path, list(step = 4L, n_names = NULL,
                                                  n_unmatched = NA))
  meta <- CafriplotsR:::.taxo_project_meta(path)
  expect_identical(meta$step, "4")
  expect_true(is.na(meta$n_names))
  expect_true(is.na(meta$n_unmatched))

  CafriplotsR:::.taxo_project_meta_set(path, list(step = 5L))
  expect_identical(CafriplotsR:::.taxo_project_meta(path)$step, "5")
})

test_that("creating over an existing file is refused", {
  path <- new_project()
  expect_error(CafriplotsR:::.taxo_project_create(path, "again"), "already exists")
})

test_that("files that are not projects are told apart", {
  dir <- withr::local_tempdir()

  text <- file.path(dir, "notes.cafritaxo")
  writeLines("not a database", text)
  expect_false(CafriplotsR:::.taxo_is_project_file(text))
  expect_false(CafriplotsR:::.taxo_is_project_file(file.path(dir, "missing")))

  other <- file.path(dir, "other.sqlite")
  con <- DBI::dbConnect(RSQLite::SQLite(), other)
  DBI::dbExecute(con, "CREATE TABLE meta (key TEXT PRIMARY KEY, value TEXT)")
  DBI::dbExecute(con, "INSERT INTO meta VALUES ('format', 'something else')")
  DBI::dbDisconnect(con)
  expect_false(CafriplotsR:::.taxo_is_project_file(other))
})

test_that("a project from a newer format version is refused", {
  path <- new_project()
  CafriplotsR:::.taxo_project_meta_set(path, list(format_version = 99L))
  expect_false(CafriplotsR:::.taxo_is_project_file(path))
})

test_that(".taxo_project_read() returns every part, NULL when absent", {
  path <- new_project()
  CafriplotsR:::.taxo_project_put(path, "input_data", data.frame(x = "a"))
  CafriplotsR:::.taxo_project_put(path, "settings", list(column = "x"))

  p <- CafriplotsR:::.taxo_project_read(path)
  expect_identical(p$settings, list(column = "x"))
  expect_identical(p$source_name, "my names.xlsx")
  expect_null(p$match_results)
  expect_null(p$review_decisions)
  expect_null(p$checkpoint)
})

# -- names and listing -------------------------------------------------------------

test_that(".taxo_project_path() makes safe, unused file names", {
  dir <- withr::local_tempdir()
  p1 <- CafriplotsR:::.taxo_project_path(dir, "Inventaire forêt: lot 1/2")
  expect_match(basename(p1), "^Inventaire_for.*lot_1_2\\.cafritaxo$")
  expect_false(grepl("[/:]", basename(p1)))

  file.create(p1)
  p2 <- CafriplotsR:::.taxo_project_path(dir, "Inventaire forêt: lot 1/2")
  expect_match(basename(p2), "-2\\.cafritaxo$")

  p3 <- CafriplotsR:::.taxo_project_path(dir, "///")
  expect_identical(basename(p3), "project.cafritaxo")
})

test_that(".taxo_project_default_name() uses the file name and the date", {
  name <- CafriplotsR:::.taxo_project_default_name
  date <- as.Date("2026-12-16")
  expect_identical(name("C:/data/my list.xlsx", date), "my list_2026-12-16")
  expect_identical(name(NULL, date), "names_2026-12-16")
  expect_identical(name(NA_character_, date), "names_2026-12-16")
})

test_that(".taxo_list_projects() lists projects only, most recent first", {
  dir <- withr::local_tempdir()
  a <- CafriplotsR:::.taxo_project_path(dir, "a")
  b <- CafriplotsR:::.taxo_project_path(dir, "b")
  CafriplotsR:::.taxo_project_create(a, "a")
  CafriplotsR:::.taxo_project_create(b, "b")
  CafriplotsR:::.taxo_project_meta_set(a, list(updated_at = "2026-01-01 10:00:00",
                                               n_names = 120L, step = 4L))
  CafriplotsR:::.taxo_project_meta_set(b, list(updated_at = "2026-06-01 10:00:00"))
  writeLines("junk", file.path(dir, "junk.cafritaxo"))
  writeLines("other", file.path(dir, "notes.txt"))

  pl <- CafriplotsR:::.taxo_list_projects(dir)
  expect_identical(pl$name, c("b", "a"))
  expect_identical(pl$n_names, c(NA_integer_, 120L))
  expect_identical(pl$step, c(NA_integer_, 4L))
})

test_that(".taxo_list_projects() handles an empty or missing folder", {
  expect_identical(nrow(CafriplotsR:::.taxo_list_projects(withr::local_tempdir())), 0L)
  expect_identical(nrow(CafriplotsR:::.taxo_list_projects(NULL)), 0L)
  expect_identical(nrow(CafriplotsR:::.taxo_list_projects(file.path(tempdir(), "nope"))), 0L)
})

# -- review decisions ----------------------------------------------------------------

matched <- function() {
  data.frame(
    id_data = 1:5,
    taxon = c("Garcina kola", "Garcina kola", "Afzelia", "Unknown sp", "Afzelia"),
    notes = c("Afzelia", NA, NA, NA, NA),
    idtax_n = c(NA, NA, 10, NA, 10),
    idtax_good_n = c(NA, NA, 10, NA, 10),
    matched_name = c(NA, NA, "Afzelia", NA, "Afzelia"),
    corrected_name = c(NA, NA, "Afzelia", NA, "Afzelia"),
    match_method = c(NA, NA, "exact", NA, "exact"),
    match_score = c(NA, NA, 1, NA, 1),
    stringsAsFactors = FALSE
  )
}

decision <- function(type = "suggestion", idtax = 42) {
  list(type = type, idtax_n = idtax, idtax_good_n = idtax,
       matched_name = "Garcinia kola", corrected_name = "Garcinia kola",
       match_method = "fuzzy", match_score = 1)
}

test_that(".apply_review_decisions() fills every unmatched row of the name", {
  out <- CafriplotsR:::.apply_review_decisions(
    matched(), "taxon", list("Garcina kola" = decision())
  )
  expect_identical(out$idtax_n[1:2], c(42, 42))
  expect_identical(out$corrected_name[1:2], c("Garcinia kola", "Garcinia kola"))
  expect_identical(out$match_method[1:2], c("fuzzy", "fuzzy"))
  # other rows untouched
  expect_identical(out[3:5, ], matched()[3:5, ])
})

test_that(".apply_review_decisions() never overwrites an automatic match", {
  out <- CafriplotsR:::.apply_review_decisions(
    matched(), "taxon", list("Afzelia" = decision(idtax = 99))
  )
  expect_identical(out, matched())
})

test_that(".apply_review_decisions() looks only at the matched column", {
  # "Afzelia" also sits in `notes` on row 1, which must not be touched
  out <- CafriplotsR:::.apply_review_decisions(
    matched(), "taxon", list("Unknown sp" = decision(idtax = 7))
  )
  expect_identical(out$idtax_n, c(NA, NA, 10, 7, 10))
})

test_that(".apply_review_decisions() skips unresolved names and odd input", {
  unresolved <- list("Unknown sp" = list(
    type = "unresolved", idtax_n = NA, idtax_good_n = NA, matched_name = NA,
    corrected_name = NA, match_method = "unresolved", match_score = NA
  ))
  expect_identical(
    CafriplotsR:::.apply_review_decisions(matched(), "taxon", unresolved),
    matched()
  )
  expect_identical(CafriplotsR:::.apply_review_decisions(matched(), "taxon", list()), matched())
  expect_identical(CafriplotsR:::.apply_review_decisions(matched(), "absent", list(x = decision())), matched())
  expect_null(CafriplotsR:::.apply_review_decisions(NULL, "taxon", list(x = decision())))
})

test_that(".review_name_column() prefers the recorded column", {
  res <- list(data = matched(), unmatched = c("Garcina kola", "Unknown sp"),
              params = list(column = "taxon"))
  expect_identical(CafriplotsR:::.review_name_column(res), "taxon")

  res$params <- NULL
  expect_identical(CafriplotsR:::.review_name_column(res), "taxon")

  res$unmatched <- "nowhere"
  expect_null(CafriplotsR:::.review_name_column(res))
})

test_that(".review_seed_fits() matches decisions to results of the same names", {
  fits <- CafriplotsR:::.review_seed_fits
  p <- list(column = "taxon", input_hash = "n3_c20_s100")
  expect_true(fits(p, p))
  expect_true(fits(NULL, p))
  expect_false(fits(p, utils::modifyList(p, list(column = "other"))))
  expect_false(fits(p, utils::modifyList(p, list(input_hash = "n4_c20_s100"))))
})

# -- saved results ---------------------------------------------------------------

test_that(".restored_results_fit() checks names, column and author setting", {
  df <- data.frame(taxon = c("Garcinia kola", "Afzelia", NA, "Afzelia"),
                   stringsAsFactors = FALSE)
  params <- list(
    column = "taxon", include_authors = FALSE,
    input_hash = CafriplotsR:::.compute_input_hash(unique(df$taxon))
  )
  fit <- CafriplotsR:::.restored_results_fit

  expect_true(fit(params, df, "taxon", FALSE))
  expect_false(fit(params, df, "taxon", TRUE))
  expect_false(fit(params, df, "other", FALSE))
  expect_false(fit(params, df[1, , drop = FALSE], "taxon", FALSE))
  expect_false(fit(params[c("column", "include_authors")], df, "taxon", FALSE))
  expect_false(fit(NULL, df, "taxon", FALSE))
  expect_false(fit(params, NULL, "taxon", FALSE))
})

# -- settings read back ---------------------------------------------------------------

test_that(".taxo_settings_restored() waits for every saved setting", {
  saved <- list(mode = "single", column = "taxon", genus_column = "",
                species_column = "", family_column = "", include_authors = TRUE,
                min_similarity = 0.75, name_backbone = "wcvp")
  done <- CafriplotsR:::.taxo_settings_restored

  expect_true(done(NULL, NULL))
  expect_false(done(saved, NULL))
  expect_true(done(saved, saved))
  expect_true(done(saved, utils::modifyList(saved, list(min_similarity = 75 / 100))))
  expect_false(done(saved, utils::modifyList(saved, list(column = "other"))))
  expect_false(done(saved, utils::modifyList(saved, list(include_authors = FALSE))))
  expect_false(done(saved, utils::modifyList(saved, list(min_similarity = 0.6))))
  expect_false(done(saved, utils::modifyList(saved, list(name_backbone = "internal"))))
})

test_that(".taxo_settings_restored() compares the right columns per mode", {
  done <- CafriplotsR:::.taxo_settings_restored
  multi <- list(mode = "multiple", column = "taxonomic_name_combined",
                genus_column = "genus", species_column = "sp", family_column = "",
                include_authors = FALSE)
  expect_true(done(multi, multi))
  expect_false(done(multi, utils::modifyList(multi, list(species_column = ""))))
  # a missing backbone reads as the internal one
  expect_true(done(multi, utils::modifyList(multi, list(name_backbone = "internal"))))
})
