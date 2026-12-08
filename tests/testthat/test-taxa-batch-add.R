test_that(".parse_batch_links() splits code:id pairs", {
  expect_equal(.parse_batch_links("wcvp:123; apd:A-45"),
               c(wcvp = "123", apd = "A-45"))
  expect_equal(.parse_batch_links(" wcvp : 9 ;"), c(wcvp = "9"))
  expect_length(.parse_batch_links(NA_character_), 0)
  expect_length(.parse_batch_links(""), 0)
})

test_that(".compare_epithets() tells spelling variants from other taxa", {
  # spelling variants
  expect_equal(.compare_epithets("Cola nitida", "Cola nitidda"), "near_duplicate")
  expect_equal(.compare_epithets("Diospyros iturensis", "Diospyros iturense"),
               "near_duplicate")
  # the genus alone, a congener, the same epithet in another genus
  expect_equal(.compare_epithets("Monanthotaxis", "Monanthotaxis confusa"), "none")
  expect_equal(.compare_epithets("Vernonia klingii", "Vernonia klattii"), "none")
  expect_equal(.compare_epithets("Diospyros iturensis", "Diospyros sankurensis"), "none")
  expect_equal(.compare_epithets("Euclea katangensis", "Euploca katangensis"), "none")
  expect_equal(.compare_epithets("Dracaena × masseffiana", "Dracaena masoniana"),
               "none")
  # the same epithet at another rank
  expect_equal(.compare_epithets("Uvaria poggei var. anisotricha", "Uvaria anisotricha"),
               "rank_change")
  expect_equal(.compare_epithets("Cyperus cyperoides subsp. pseudoflavus",
                                 "Cyperus pseudoflavus"), "rank_change")
  # but not a variety against its parent species
  expect_equal(.compare_epithets("Uvaria poggei", "Uvaria poggei var. anisotricha"),
               "none")
})

test_that(".check_batch_review() rejects foreign tables and cleans spreadsheet values", {
  expect_error(.check_batch_review(data.frame(a = 1)), "missing column")

  sheet <- data.frame(
    input_name = "A b", status = "ready", tax_fam = "Fam", tax_gen = "A",
    tax_esp = "b", tax_rank1 = "", tax_name1 = "", author1 = "L.",
    tax_order = "Ord", tax_famclass = "Cls", tax_tax = "A b L.",
    links = "wcvp:1", stringsAsFactors = FALSE
  )
  out <- .check_batch_review(sheet)
  expect_true(is.na(out$tax_rank1))
  expect_true(is.na(out$tax_name1))
  expect_true(all(c("idtax_n", "note", "n_synonymy_candidates") %in% names(out)))
})

test_that(".batch_input_names() finds the names column of a plain data frame", {
  expect_equal(.batch_input_names(data.frame(x = c("A b", "C d"))), c("A b", "C d"))
  expect_equal(.batch_input_names(dplyr::tibble(Taxon = "A b", n = 3)), "A b")
  expect_equal(.batch_input_names(data.frame(name = factor("A b"), plot = "P1")), "A b")
  # ambiguous or no names column
  expect_error(.batch_input_names(data.frame(a = "A b", b = "C d")),
               "which column holds the names")
  expect_error(.batch_input_names(data.frame(name = "A b", taxon = "C d")),
               "which column holds the names")
  expect_error(.batch_input_names(data.frame()), "which column holds the names")
})

test_that(".write_batch_review() writes nothing when no row is ready", {
  review <- dplyr::tibble(input_name = "A b", status = "not_found")
  expect_identical(.write_batch_review(review, con = NULL), review)
})

test_that(".review_batch_names() classifies names", {
  hit <- function(code, id, name, match_type = "exact", family = "Acanthaceae") {
    parts <- strsplit(name, " ")[[1]]
    dplyr::tibble(
      backbone = code, backbone_name = code, is_name_source = TRUE,
      external_id = id, accepted_external_id = NA_character_,
      taxon_name = name, family = family, genus = parts[1], species = parts[2],
      infra_rank = NA_character_, infra_epithet = NA_character_,
      authors = "Auth.", rank = "species", status = "accepted",
      status_raw = "Accepted", match_type = match_type
    )
  }

  local_mocked_bindings(
    match_taxonomic_names = function(names, ...) {
      dplyr::tibble(
        input_name = c("Known one", "Close one", "Good one", "Good one"),
        match_rank = c(1L, 1L, 1L, 2L),
        matched_name = c("Known one", "Close onne", "Good",
                         "Good other var. one"),
        idtax_n = c(1L, 2L, 3L, 4L),
        match_method = c("exact", "fuzzy", "genus_constrained",
                         "genus_constrained"),
        match_score = c(1, 0.7, 0.6, 0.55)
      )
    },
    search_all_backbones = function(name, ...) {
      switch(name,
        "Good one" = dplyr::bind_rows(hit("apd", "a1", "Good one"),
                                      hit("wcvp", "w1", "Good one",
                                          family = "Wrongaceae")),
        "Twin one" = dplyr::bind_rows(hit("wcvp", "w2", "Twin one"),
                                      hit("wcvp", "w3", "Twin one")),
        "Typo one" = hit("wcvp", "w4", "Typo onne", match_type = "fuzzy"),
        "Orphan one" = hit("wcvp", "w5", "Orphan one", family = "Nowhereaceae"),
        hit("wcvp", "x", "x")[0, ]
      )
    },
    .internal_genus_family = function(con, genus) {
      if (genus == "Good") "Acanthaceae" else NA_character_
    },
    .internal_family_hierarchy = function(con, family) {
      if (family == "Acanthaceae") {
        data.frame(tax_fam = "Acanthaceae", tax_order = "Lamiales",
                   tax_famclass = "Magnoliopsida")
      } else NULL
    },
    .backbone_synonymy_candidates = function(external_id, backbone, con) {
      if (backbone != "wcvp") return(data.frame())
      data.frame(idtax_n = 99L, external_id = "w9", backbone_name = "Old one",
                 status = "synonym", status_raw = "Synonym", tax_gen = "Old",
                 tax_esp = "one", tax_rank01 = NA, tax_nam01 = NA)
    }
  )

  names <- c("Known one", "Close one", "Good one", "Twin one", "Typo one",
             "Orphan one", "Missing one", "Good one")
  out <- .review_batch_names(names, min_similarity = 0.5,
                             prefer = c("wcvp", "apd"), con = NULL)

  status <- stats::setNames(out$status, out$input_name)
  expect_equal(nrow(out), 7)
  expect_equal(unname(status[c("Known one", "Close one", "Good one", "Twin one",
                               "Typo one", "Orphan one", "Missing one")]),
               c("in_internal", "similar_internal", "ready", "ambiguous",
                 "fuzzy_only", "missing_family", "not_found"))

  good <- out[out$input_name == "Good one", ]
  # every backbone is linked; fields come from the preferred one
  expect_equal(.parse_batch_links(good$links), c(apd = "a1", wcvp = "w1"))
  expect_equal(good$names_from, "wcvp")
  # the internal genus keeps its family over the backbone's
  expect_equal(good$tax_fam, "Acanthaceae")
  expect_match(good$note, "Wrongaceae")
  # a genus match does not block; a rank change is noted, not blocking
  expect_match(good$note, "rank_change\\? .*Good other var\\. one")
  expect_match(good$internal_match, "idtax_n 4")
  expect_equal(good$tax_order, "Lamiales")
  expect_equal(good$n_synonymy_candidates, 1L)
  expect_match(good$synonymy_candidates, "Old one \\(99\\)")
})

test_that(".review_batch_names() reports synonyms and backbone conflicts", {
  hit <- function(code, id, name, accepted = NA_character_) {
    parts <- strsplit(name, " ")[[1]]
    dplyr::tibble(
      backbone = code, backbone_name = code, is_name_source = TRUE,
      external_id = id, accepted_external_id = accepted, taxon_name = name,
      family = "Acanthaceae", genus = parts[1], species = parts[2],
      infra_rank = NA_character_, infra_epithet = NA_character_,
      authors = "Auth.", rank = "species",
      status = if (is.na(accepted)) "accepted" else "synonym",
      status_raw = if (is.na(accepted)) "Accepted" else "Synonym",
      match_type = "exact"
    )
  }

  local_mocked_bindings(
    match_taxonomic_names = function(names, method = "auto", ...) {
      # the screen finds nothing; the exact lookup of accepted names finds one
      if (method == "exact" && names == "Other one") {
        return(dplyr::tibble(input_name = names, match_rank = 1L,
                             matched_name = "Other one", idtax_n = 50L,
                             match_method = "exact", match_score = 1))
      }
      dplyr::tibble(input_name = character(), match_rank = integer(),
                    matched_name = character(), idtax_n = integer(),
                    match_method = character(), match_score = numeric())
    },
    search_all_backbones = function(name, ...) {
      switch(name,
        # A -> B in APD, A accepted in WCVP
        "Split one" = dplyr::bind_rows(hit("apd", "a1", "Split one", "a0"),
                                       hit("wcvp", "w1", "Split one")),
        # a synonym in the one backbone that has it, accepted name not internal
        "Syn one" = hit("wcvp", "w2", "Syn one", "w0")
      )
    },
    .backbone_name_by_id = function(external_id, backbone, con) {
      c(a0 = "Other one", w0 = "Gone one")[[external_id]]
    },
    .internal_genus_family = function(con, genus) NA_character_,
    .internal_family_hierarchy = function(con, family) {
      data.frame(tax_fam = "Acanthaceae", tax_order = "Lamiales",
                 tax_famclass = "Magnoliopsida")
    },
    .backbone_synonymy_candidates = function(...) data.frame()
  )

  out <- .review_batch_names(c("Split one", "Syn one"), min_similarity = 0.5,
                             prefer = c("wcvp", "apd"), con = NULL)
  split <- out[out$input_name == "Split one", ]
  syn <- out[out$input_name == "Syn one", ]

  # a conflict is flagged, both views kept, the name still added
  expect_equal(split$status, "ready")
  expect_true(split$backbone_conflict)
  expect_equal(split$backbone_status, "apd: synonym of Other one | wcvp: Accepted")
  expect_match(split$note, "^CONFLICT between backbones")
  # the accepted name is found internally by name, without a backbone link
  expect_match(split$note, "synonym of Other one (apd), internal idtax_n 50",
               fixed = TRUE)
  expect_equal(split$n_synonymy_candidates, 1L)
  expect_match(split$synonymy_candidates, "Other one (50) [accepted name in apd]",
               fixed = TRUE)

  # a plain synonym is not a conflict; a missing accepted name is reported
  expect_false(syn$backbone_conflict)
  expect_equal(syn$status, "ready")
  expect_match(syn$note, "synonym of Gone one (wcvp), not in the internal backbone",
               fixed = TRUE)
  expect_equal(syn$n_synonymy_candidates, 0L)
})
