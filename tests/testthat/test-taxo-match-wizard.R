# Rules of the step-by-step taxonomic matching app (R/taxo_match_wizard.R)

state <- function(has_data = TRUE, names_ok = TRUE, results_ok = TRUE,
                  running = FALSE, stale = FALSE) {
  list(has_data = has_data, names_ok = names_ok, results_ok = results_ok,
       running = running, stale = stale)
}

# -- steps ---------------------------------------------------------------------

test_that(".taxo_wizard_steps() lists the six steps in working order", {
  steps <- CafriplotsR:::.taxo_wizard_steps()
  expect_identical(
    steps$id,
    c("data", "names", "settings", "results", "export", "traits")
  )
  expect_true(all(nzchar(steps$label)))
  expect_true(all(nzchar(steps$title)))
  expect_true(all(nzchar(steps$help)))
})

test_that(".taxo_wizard_steps() drops the traits step offline", {
  steps <- CafriplotsR:::.taxo_wizard_steps(offline = TRUE)
  expect_false("traits" %in% steps$id)
  expect_identical(nrow(steps), 5L)
  expect_identical(rownames(steps), as.character(1:5))
})

test_that("every step text has a translation", {
  dict <- jsonlite::fromJSON(
    system.file("translations", "translation.json", package = "CafriplotsR"),
    simplifyDataFrame = FALSE
  )
  known <- vapply(dict$translation, function(x) x$en, character(1))
  steps <- CafriplotsR:::.taxo_wizard_steps()
  texts <- c(steps$label, steps$title, steps$help)
  expect_identical(setdiff(texts, known), character(0))
})

# -- reachable -----------------------------------------------------------------

test_that(".taxo_wizard_reachable() stops at the first unmet requirement", {
  reach <- CafriplotsR:::.taxo_wizard_reachable
  expect_identical(reach(state(has_data = FALSE), 6), 1L)
  expect_identical(reach(state(names_ok = FALSE), 6), 2L)
  expect_identical(reach(state(results_ok = FALSE), 6), 3L)
  expect_identical(reach(state(), 6), 6L)
  expect_identical(reach(state(), 5), 5L)
})

test_that(".taxo_wizard_reachable() treats missing or NA flags as unmet", {
  reach <- CafriplotsR:::.taxo_wizard_reachable
  expect_identical(reach(list(), 6), 1L)
  expect_identical(reach(state(names_ok = NA), 6), 2L)
})

# -- next block ----------------------------------------------------------------

test_that(".taxo_wizard_next_block() blocks each step on its own requirement", {
  block <- CafriplotsR:::.taxo_wizard_next_block
  expect_type(block("data", state(has_data = FALSE)), "character")
  expect_null(block("data", state(names_ok = FALSE)))

  expect_type(block("names", state(names_ok = FALSE)), "character")
  expect_null(block("names", state(results_ok = FALSE)))

  expect_type(block("settings", state(results_ok = FALSE)), "character")
  expect_null(block("settings", state()))
})

test_that("on the settings step, a run in progress outranks stale results", {
  block <- CafriplotsR:::.taxo_wizard_next_block
  running <- block("settings", state(running = TRUE, stale = TRUE,
                                     results_ok = FALSE))
  stale <- block("settings", state(stale = TRUE, results_ok = FALSE))
  never <- block("settings", state(results_ok = FALSE))
  expect_false(identical(running, stale))
  expect_false(identical(stale, never))
})

test_that("the review and export steps never block Next", {
  block <- CafriplotsR:::.taxo_wizard_next_block
  expect_null(block("results", state(results_ok = FALSE)))
  expect_null(block("export", state(has_data = FALSE)))
})

test_that("every reason Next can give has a translation", {
  dict <- jsonlite::fromJSON(
    system.file("translations", "translation.json", package = "CafriplotsR"),
    simplifyDataFrame = FALSE
  )
  known <- vapply(dict$translation, function(x) x$en, character(1))
  block <- CafriplotsR:::.taxo_wizard_next_block
  reasons <- c(
    block("data", state(has_data = FALSE)),
    block("names", state(names_ok = FALSE)),
    block("settings", state(running = TRUE)),
    block("settings", state(stale = TRUE)),
    block("settings", state(results_ok = FALSE))
  )
  expect_length(reasons, 5)
  expect_identical(setdiff(reasons, known), character(0))
})

# -- stale results -------------------------------------------------------------

run <- list(column = "taxon", include_authors = FALSE, min_similarity = 0.6,
            name_backbone = "internal")

test_that(".taxo_results_stale() is FALSE with no run or unchanged settings", {
  stale <- CafriplotsR:::.taxo_results_stale
  expect_false(stale(NULL, run))
  expect_false(stale(run, run))
  # the percentage field round-trips through a division
  expect_false(stale(run, utils::modifyList(run, list(min_similarity = 60 / 100))))
})

test_that(".taxo_results_stale() notices each setting changing", {
  stale <- CafriplotsR:::.taxo_results_stale
  expect_true(stale(run, utils::modifyList(run, list(column = "other"))))
  expect_true(stale(run, utils::modifyList(run, list(include_authors = TRUE))))
  expect_true(stale(run, utils::modifyList(run, list(min_similarity = 0.8))))
  expect_true(stale(run, utils::modifyList(run, list(name_backbone = "wcvp"))))
})

test_that(".taxo_results_stale() reads a missing backbone as the internal one", {
  stale <- CafriplotsR:::.taxo_results_stale
  no_bb <- run[names(run) != "name_backbone"]
  expect_false(stale(no_bb, run))
})

# -- threshold -----------------------------------------------------------------

test_that(".taxo_threshold_from_percent() converts, clamps and falls back", {
  thr <- CafriplotsR:::.taxo_threshold_from_percent
  default <- CafriplotsR:::.default_min_similarity()
  expect_equal(thr(75), 0.75)
  expect_equal(thr(0), 0)
  expect_equal(thr(140), 1)
  expect_equal(thr(-5), 0)
  expect_equal(thr(NA), default)
  expect_equal(thr(NULL), default)
  expect_equal(thr(numeric(0)), default)
})

# -- names to match ------------------------------------------------------------

test_that(".taxo_n_names_to_match() counts distinct non-missing names", {
  n <- CafriplotsR:::.taxo_n_names_to_match
  df <- data.frame(
    taxon = c("Garcinia kola", "Garcinia kola", " ", NA, "Afzelia"),
    stringsAsFactors = FALSE
  )
  expect_identical(n(df, "taxon"), 2L)
  expect_identical(n(df, "absent"), 0L)
  expect_identical(n(NULL, "taxon"), 0L)
  expect_identical(n(df, NULL), 0L)
  expect_identical(n(df[0, , drop = FALSE], "taxon"), 0L)
})

# -- step bar ------------------------------------------------------------------

test_that(".taxo_wizard_step_bar() marks done, current and reachable steps", {
  bar <- CafriplotsR:::.taxo_wizard_step_bar(
    labels = c("A", "B", "C", "D"), current = 2, clickable = 3
  )
  items <- bar$children[[1]]
  classes <- vapply(items, function(li) li$attribs$class, character(1))

  expect_match(classes[1], "taxo-step-done")
  expect_match(classes[1], "taxo-step-clickable")
  expect_match(classes[2], "taxo-step-current")
  expect_match(classes[2], "taxo-step-locked")   # already there
  expect_match(classes[3], "taxo-step-todo")
  expect_match(classes[3], "taxo-step-clickable")
  expect_match(classes[4], "taxo-step-locked")

  expect_null(items[[2]]$attribs$onclick)
  expect_null(items[[4]]$attribs$onclick)
  expect_match(items[[3]]$attribs$onclick, "wizard_goto', 3")
  expect_identical(items[[2]]$attribs$`aria-current`, "step")
})

test_that(".taxo_wizard_step_bar() locks every step when clickable is 0", {
  bar <- CafriplotsR:::.taxo_wizard_step_bar(c("A", "B", "C"), current = 3,
                                             clickable = 0)
  items <- bar$children[[1]]
  expect_true(all(vapply(items, function(li) is.null(li$attribs$onclick),
                         logical(1))))
})
