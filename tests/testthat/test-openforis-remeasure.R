# process_openforis_census(): remeasure-form exports
#
# The remeasure form writes the trees already tagged (arbre.xlsx) and the
# recruits (recrue.xlsx) to two workbooks, shows the previous light,
# observations and POM and asks whether they changed. Two teams on the same
# plots each export their own workbooks.

write_xlsx_tmp <- function(df, dir, name) {
  path <- file.path(dir, name)
  writexl::write_xlsx(df, path)
  path
}

make_device <- function(trees, recruits = NULL, plots) {
  dir <- tempfile("device")
  dir.create(dir)
  write_xlsx_tmp(trees, dir, "arbre.xlsx")
  if (!is.null(recruits)) write_xlsx_tmp(recruits, dir, "recrue.xlsx")
  write_xlsx_tmp(plots, dir, "plot.xlsx")
  dir
}

tablet_trees <- function() {
  data.frame(
    plot_plot_name = "P1",
    arbre = c("1", "2", "3", "4"),
    previous_status = c("alive", "alive", "alive", "alive"),
    quadrat = "0_0",
    stem_status = c("1", "1", "3", "2"),
    stem_status2 = c(NA, NA, "1", "2"),
    species_code = "10",
    species_scientific_name = "Sp a",
    dbh = c(20.1, 30.2, NA, 15),
    previous_pom_obs = c("1", NA, "1", "2"),
    pom_obs_changed = c("no", NA, "no", "yes"),
    `pom_observations[1]` = c(NA, NA, NA, NA),
    previous_pom = c(1.3, 1.3, 1.3, 1.3),
    pom_changed = c("no", "yes", "no", "no"),
    height_of_stem_diameter = c(NA, 2.1, NA, NA),
    multi_stem = "no",
    number_multi_stem = NA,
    remaining_main_axis = c(NA, NA, NA, 4),
    crown_left = NA,
    previous_light = c("2", "3", "2", NA),
    light_changed = c("no", "yes", "no", NA),
    light = c(NA, "4", NA, "1"),
    previous_obs = c("2;5", NA, "3", "5"),
    obs_changed = c("no", NA, "no", "yes"),
    `observation[1]` = NA_character_,
    `observation[2]` = NA_character_,
    comment = NA,
    any_voucher = c("1", "2", "2", "2"),
    specimen_number = c(5001, 4999, NA, NA),
    specimes_descriptipn = NA,
    branch_position = NA,
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

tablet_recruits <- function() {
  data.frame(
    plot_plot_name = "P1",
    nearest_tree = c("2", "4"),
    tag = c("2.1", "4.1"),
    new_stem = c("no", "yes"),
    main_stem_tag = c(NA, "4"),
    quadrat = "0_0",
    species_code = c("11", "10"),
    species_scientific_name = c("Sp b", "Sp a"),
    dbh = c(10.2, 10.5),
    height_of_stem_diameter = 1.3,
    multi_stem = "no",
    light = "1",
    `observation[1]` = c("5", NA),
    comment = NA,
    any_voucher = c("1", "2"),
    specimen_number = c(5002, NA),
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

phone_trees <- function() {
  data.frame(
    plot_plot_name = c("P1", "P2"),
    arbre = c("5", "1"),
    previous_status = "alive",
    quadrat = c("0_20", "0_0"),
    stem_status = "1",
    species_code = "10",
    species_scientific_name = "Sp a",
    dbh = c(12, 40),
    previous_pom = 1.3,
    pom_changed = "no",
    height_of_stem_diameter = NA,
    light_changed = "no",
    previous_light = "1",
    light = NA,
    any_voucher = "2",
    specimen_number = NA,
    check.names = FALSE, stringsAsFactors = FALSE
  )
}

plots_tab <- function() data.frame(plot_name = "P1", date_year = 2026,
                                   date_month = 11, date_day = 14)
plots_phone <- function() data.frame(plot_name = c("P1", "P2"), date_year = 2026,
                                     date_month = 11, date_day = c(13, 16))

make_codes <- function() {
  dir <- tempfile("codes")
  dir.create(dir)
  utils::write.csv(data.frame(
    item_code = c(2, 3, 5), item_label_en = c("Large liana", "Small liana", "Small liana low")
  ), file.path(dir, "code_list_observations.csv"), row.names = FALSE)
  utils::write.csv(data.frame(
    item_code = c(1, 2), item_label_en = c("Trunk not cylindrical", "Trunk with bumps")
  ), file.path(dir, "code_list_pom_observations.csv"), row.names = FALSE)
  utils::write.csv(data.frame(
    light_code = 1:5,
    light_label_en = c("lower understorey", "upper understorey", "lower canopy",
                       "canopy", "emergent")
  ), file.path(dir, "code_light.csv"), row.names = FALSE)
  utils::write.csv(data.frame(
    status1_code = c(1, 2, 2, 2, 2, 3, 3, 3, 3, 4),
    status1_label_en = c("alive and healthy stem", rep("alive stem with some damages", 4),
                         rep("dead stem", 4), "stem and tag not found"),
    status2_code = c(NA, NA, 1, 2, 3, NA, 1, 2, 3, NA),
    status2_label_en = c(NA, NA, "standing", "broken", "uprooted", NA,
                         "standing", "broken", "uprooted", NA)
  ), file.path(dir, "code_recensus_status.csv"), row.names = FALSE)
  dir
}

run_remeasure <- function(...) {
  suppressWarnings(suppressMessages(
    process_openforis_census(..., codes_dir = make_codes())
  ))
}

test_that("two devices are read together, recruits from recrue.xlsx", {
  skip_if_not_installed("writexl")
  d1 <- make_device(tablet_trees(), tablet_recruits(), plots_tab())
  d2 <- make_device(phone_trees(), NULL, plots_phone())

  res <- run_remeasure(data_dir = c(d1, d2),
                       census = c(P1 = 4, P2 = 2), specimen_prefix = "PIRD")

  expect_equal(res$format, "remeasure")
  expect_equal(nrow(res$all_stems), 4 + 2 + 2)
  expect_null(res$duplicated_stems)
  expect_setequal(res$recruits$tag, c("2.1", "4.1"))
  expect_equal(res$summary$n_existing, 6)

  # One census row per plot, dated from the first day, census per plot
  cm <- res$census_metadata
  expect_equal(nrow(cm), 2)
  expect_equal(cm$date_day[cm$plot_name == "P1"], 13)
  expect_equal(cm$census[cm$plot_name == "P1"], 4)
  expect_equal(cm$census[cm$plot_name == "P2"], 2)
})

test_that("unchanged values are carried to this census, on live stems only", {
  skip_if_not_installed("writexl")
  d1 <- make_device(tablet_trees(), tablet_recruits(), plots_tab())
  res <- run_remeasure(data_dir = d1, census = 4)
  m <- res$measurements
  val <- function(tag, trait) m[m$tag == tag & m$trait_name == trait, , drop = FALSE]

  # POM: carried where not changed; the new value where changed
  expect_equal(val("1", "height_of_stem_diameter")$traitvalue, 1.3)
  expect_equal(val("2", "height_of_stem_diameter")$traitvalue, 2.1)
  # dead stem: nothing carried
  expect_equal(nrow(val("3", "height_of_stem_diameter")), 0)
  expect_equal(nrow(val("3", "light")), 0)

  # Light carried / new
  expect_equal(nrow(val("1", "light")), 1)
  expect_equal(nrow(val("2", "light")), 1)

  # Observations "2;5" carried as two observations
  expect_equal(nrow(val("1", "observation")), 2)
  # "changed = yes" with no new value: the observation is gone
  expect_equal(nrow(val("4", "observation")[val("4", "observation")$traitvalue_char != "broken main stem, 4 m remaining axis", ]), 0)
  # POM observation carried on stem 1, not on stem 4 (changed = yes)
  expect_equal(nrow(val("1", "pom_observation")), 1)
  expect_equal(nrow(val("4", "pom_observation")), 0)

  expect_equal(unname(res$carried_forward["height_of_stem_diameter"]), 2)

  # Without carry_forward, only what was entered
  res2 <- run_remeasure(data_dir = d1, census = 4, carry_forward = FALSE)
  m2 <- res2$measurements
  expect_equal(nrow(m2[m2$tag == "1" & m2$trait_name == "height_of_stem_diameter", ]), 0)
})

test_that("specimens: number kept only on stems marked as collected", {
  skip_if_not_installed("writexl")
  d1 <- make_device(tablet_trees(), tablet_recruits(), plots_tab())
  res <- run_remeasure(data_dir = d1, census = 4, specimen_prefix = "PIRD")

  expect_setequal(res$specimens$colnbr, c(5001, 5002))
  expect_equal(res$dropped_specimens$tag, "2")
  expect_equal(res$dropped_specimens$specimen_number, "4999")
})

test_that("recruits on an existing tree are listed in new_stems", {
  skip_if_not_installed("writexl")
  d1 <- make_device(tablet_trees(), tablet_recruits(), plots_tab())
  res <- run_remeasure(data_dir = d1, census = 4)
  expect_equal(res$new_stems$tag, "4.1")
  expect_equal(res$new_stems$main_stem_tag, "4")
})

test_that("a tag entered on both devices is a duplicate", {
  skip_if_not_installed("writexl")
  ph <- phone_trees()
  ph$arbre[1] <- "1"
  d1 <- make_device(tablet_trees(), tablet_recruits(), plots_tab())
  d2 <- make_device(ph, NULL, plots_phone())
  res <- run_remeasure(data_dir = c(d1, d2), census = c(P1 = 4, P2 = 2))
  expect_equal(nrow(res$duplicated_stems), 2)
})

test_that("tables with plot_name / tag columns are read too", {
  skip_if_not_installed("writexl")
  tr <- tablet_trees()
  names(tr)[names(tr) == "plot_plot_name"] <- "plot_name"
  names(tr)[names(tr) == "arbre"] <- "tag"
  rc <- tablet_recruits()
  names(rc)[names(rc) == "plot_plot_name"] <- "plot_name"
  d1 <- make_device(tr, rc, plots_tab())
  res <- run_remeasure(data_dir = d1, census = 4)
  expect_equal(nrow(res$all_stems), 6)
  expect_setequal(res$recruits$tag, c("2.1", "4.1"))
})

test_that("a missing census number for a plot stops", {
  skip_if_not_installed("writexl")
  d2 <- make_device(phone_trees(), NULL, plots_phone())
  expect_error(run_remeasure(data_dir = d2, census = c(P1 = 4)), "P2")
})

test_that("legacy single-table exports are still read", {
  skip_if_not_installed("writexl")
  dir <- tempfile("legacy"); dir.create(dir)
  write_xlsx_tmp(data.frame(
    plot_plot_name = "P1", arbre = c("1", NA), label_recrut = c(NA, "1.1"),
    state = c("alive", "recruted"), dbh = c(20, 10),
    herbarium_nbe_char = NA_character_, stringsAsFactors = FALSE
  ), dir, "arbre.xlsx")
  write_xlsx_tmp(plots_tab(), dir, "plot.xlsx")
  res <- run_remeasure(data_dir = dir, census = 3)
  expect_equal(res$format, "legacy")
  expect_equal(res$recruits$tag, "1.1")
  expect_equal(res$census_metadata$census, 3)
})
