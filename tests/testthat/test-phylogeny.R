# Small backbone covering the situations met in table_taxa
taxa_ex <- function() {
  x <- utils::read.table(header = TRUE, sep = "|", strip.white = TRUE,
                         na.strings = "NA", quote = "", text = "
idtax_n|idtax_good_n|id_parent|tax_fam|tax_gen|tax_esp|tax_level|author1
1|NA|NA|FamA|Aaa|one|species|L.
2|3|NA|FamA|Aaa|two|species|L.
3|4|NA|FamA|Aaa|three|species|L.
4|NA|NA|FamB|Bbb|four|species|L.
5|4|NA|FamA|Aaa|homonym|species|ZZ auct.
6|NA|NA|FamA|Aaa|homonym|species|Vahl
7|1|NA|FamA|Aaa|auctonly|species|ZZ auct.
8|NA|NA|FamC|Ccc|many|species|L.
9|NA|NA|FamC|Ccc|many|species|L.
10|1|NA|FamC|Ccc|ambig|species|L.
11|4|NA|FamC|Ccc|ambig|species|Lam.
12|NA|4|FamB|Bbb|four|infraspecific|L.
13|12|NA|FamC|Ccc|tosub|species|L.
14|NA|NA|FamC|NA|NA|family|NA
15|14|NA|FamC|Ccc|tofamily|species|L.
")
  x[c("idtax_n", "idtax_good_n", "id_parent")] <-
    lapply(x[c("idtax_n", "idtax_good_n", "id_parent")], as.integer)
  x
}

test_that(".accepted_idtax() follows chains and survives loops and gaps", {
  tx <- taxa_ex()
  expect_equal(.accepted_idtax(c(1L, 2L, 3L, NA, 999L), tx),
               c(1L, 4L, 4L, NA, NA))
  expect_length(.accepted_idtax(integer(0), tx), 0)

  loop <- data.frame(idtax_n = 1:3, idtax_good_n = c(2L, 1L, NA))
  expect_equal(.accepted_idtax(1:3, loop), c(NA, NA, 3L))
})

test_that(".match_phylo_tips() tells homonyms apart", {
  tips <- c("Aaa_one", "Aaa_two", "Aaa_homonym", "Aaa_auctonly", "Ccc_many",
            "Ccc_ambig", "Zzz_absent", "OUT_Taxus")
  res <- .match_phylo_tips(tips, taxa_ex())
  expect_equal(res$tip_label, tips)
  expect_equal(res$idtax_n, c(1L, 2L, 6L, NA, 8L, NA, NA, NA))
  expect_equal(res$match_type,
               c("accepted", "synonym", "accepted", "misapplied_only",
                 "accepted", "ambiguous", "not_in_backbone", "outgroup"))
})

test_that(".match_phylo_tips() uses a previous id only when it is sound", {
  tips <- c("Aaa_homonym", "Ccc_many", "Ccc_ambig", "Aaa_one")
  # 5 is the misapplied homonym; 999 no longer exists
  res <- .match_phylo_tips(tips, taxa_ex(), c(5L, 9L, 11L, 999L))
  expect_equal(res$idtax_n, c(6L, 9L, 11L, 1L))
})

test_that(".resolve_phylo_tips() gives the current species", {
  tips <- data.frame(
    tip_label = c("Aaa_two", "Ccc_tosub", "Ccc_tofamily", "Zzz_absent"),
    idtax_n = c(2L, 13L, 15L, NA), match_type = "synonym"
  )
  res <- .resolve_phylo_tips(tips, taxa_ex())
  expect_equal(res$species,
               c("Bbb four", "Bbb four", "Ccc tofamily", "Zzz absent"))
  expect_equal(res$idtax_species, c(4L, 4L, NA, NA))
  expect_equal(res$family, c("FamB", "FamB", NA, NA))
})

test_that(".resolve_phylo_tips() keeps the tip published under the accepted name", {
  tips <- data.frame(tip_label = c("Aaa_two", "Bbb_four", "Aaa_three"),
                     idtax_n = c(2L, 4L, 3L), match_type = "x")
  res <- .resolve_phylo_tips(tips, taxa_ex())
  expect_equal(res$n_tips, c(3L, 3L, 3L))
  expect_equal(res$kept, c(FALSE, TRUE, FALSE))
  # no tip with the accepted name: first one
  expect_equal(.resolve_phylo_tips(tips[-2, ], taxa_ex())$kept, c(TRUE, FALSE))
})

test_that("duplicates are found by name, also for unlinked tips", {
  tips <- data.frame(tip_label = c("Aaa_two", "Bbb_four"),
                     idtax_n = c(2L, NA), match_type = "x")
  expect_equal(.resolve_phylo_tips(tips, taxa_ex())$kept, c(FALSE, TRUE))
})

test_that("phylo_tips describes every tip of the published tree", {
  expect_equal(phylo_tips$tip_label, phylo_janssens$tip.label)
  expect_equal(anyDuplicated(phylo_tips$tip_label), 0L)
  linked <- phylo_tips$match_type %in% c("accepted", "synonym")
  expect_equal(linked, !is.na(phylo_tips$idtax_n))
  expect_equal(sum(phylo_tips$match_type == "outgroup"), 5L)
})

test_that("get_phylo_tree() returns the published tree offline", {
  skip_if_not_installed("ape")
  full <- get_phylo_tree("original", outgroups = TRUE)
  expect_identical(full, phylo_janssens)

  tree <- get_phylo_tree("original")
  expect_length(tree$tip.label, length(phylo_janssens$tip.label) - 5)
  expect_true(ape::is.rooted(tree))
})

test_that("get_phylo_tree() applies names and drops duplicates", {
  skip_if_not_installed("ape")
  tips <- phylo_tips
  tips$species <- gsub("_", " ", tips$tip_label)
  tips$idtax_species <- tips$idtax_n
  tips$kept <- TRUE
  first <- which(!is.na(tips$idtax_n))[1:2]
  tips$species[first] <- "New name"
  tips$idtax_species[first] <- -1L

  expect_error(get_phylo_tree(tips = tips), "same label")

  tips$kept[first[2]] <- FALSE
  tree <- get_phylo_tree(tips = tips)
  expect_equal(sum(tree$tip.label == "New_name"), 1)
  expect_false(tips$tip_label[first[1]] %in% tree$tip.label)
  expect_length(tree$tip.label, nrow(tips) - 6)

  # the order of `tips` does not matter
  expect_equal(get_phylo_tree(tips = tips[rev(seq_len(nrow(tips))), ]), tree)

  linked <- get_phylo_tree(tips = tips, unmatched = "drop", outgroups = TRUE)
  expect_length(linked$tip.label, sum(!is.na(tips$idtax_n)) - 1 + 5)

  expect_error(get_phylo_tree(tips = tips[-10, ]), "missing from")
  expect_error(get_phylo_tree(tips = phylo_tips), "resolve_phylo_tips")
})

test_that("the decision made for each tip is stated", {
  tips <- data.frame(tip_label = c("Aaa_two", "Bbb_four", "Aaa_one"),
                     idtax_n = c(2L, 4L, 1L), match_type = "x")
  expect_equal(.resolve_phylo_tips(tips, taxa_ex())$decision,
               c("same species as Bbb_four", "accepted name", "only tip"))
  tips <- data.frame(tip_label = c("Aaa_two", "Aaa_three"),
                     idtax_n = 2:3, match_type = "x")
  expect_equal(.resolve_phylo_tips(tips, taxa_ex())$decision,
               c("first in tree", "same species as Aaa_two"))
})

test_that("additional tips can be kept under a distinct label", {
  skip_if_not_installed("ape")
  tips <- phylo_tips
  tips$species <- gsub("_", " ", tips$tip_label)
  tips$idtax_species <- tips$idtax_n
  tips$kept <- TRUE
  tips$species[2] <- tips$species[1]
  tips$kept[2] <- FALSE
  tree <- get_phylo_tree(tips = tips, duplicates = "keep")
  expect_length(tree$tip.label, nrow(tips) - 5)
  expect_equal(tree$tip.label[1:2],
               c(tips$tip_label[1],
                 paste0(tips$tip_label[1], "__", tips$tip_label[2])))
})

test_that("the attached table gives the same tree again, also from a csv", {
  skip_if_not_installed("ape")
  tips <- .resolve_phylo_tips(phylo_tips, taxa_ex())
  tips$resolved_on <- as.Date("2026-01-01")
  tree <- get_phylo_tree(tips = tips)
  used <- attr(tree, "tips")
  expect_equal(nrow(used), nrow(phylo_tips))
  expect_identical(get_phylo_tree(tips = used), tree)

  file <- withr::local_tempfile(fileext = ".csv")
  utils::write.csv(used, file, row.names = FALSE)
  again <- get_phylo_tree(tips = utils::read.csv(file))
  attr(again, "tips") <- attr(tree, "tips") <- NULL
  expect_identical(again, tree)
})

test_that("get_phylo_tree() says when ape is missing", {
  fn <- get_phylo_tree
  environment(fn) <- list2env(list(requireNamespace = function(...) FALSE),
                              parent = environment(get_phylo_tree))
  expect_error(fn(), "install.packages\\(\"ape\"\\)")
})
