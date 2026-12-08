# Specimen Link Review
#
# Data model behind Step 5 of the individual-specimen linking app. The review
# table puts, for every tree of the batch, the links proposed from its
# herbarium columns next to the links already stored in the database, so that
# the user decides which links the tree should have once the step is
# confirmed:
#
# - a proposed link not yet stored (source "new") is created when kept;
# - a stored link (source "db", or "both" when the herbarium columns also
#   propose it) is removed when not kept;
# - a proposal whose specimen was not found (source "not_found") is shown for
#   information only.
#
# `keep` therefore always means "this link exists after confirmation". The
# checks (.assess_link_review()) and the identification a tree takes from its
# links are recomputed from it after every change.
#
# Database access is limited to the .fetch_* helpers; everything else is pure
# and tested without a database.


# =============================================================================
# Database reads
# =============================================================================

#' Integer IDs for an SQL IN list (Internal Helper)
#'
#' @param x Vector of IDs
#' @return Character string of the unique, non-missing IDs separated by commas,
#'   or `NULL` when there are none
#' @keywords internal
.sql_id_list <- function(x) {
  ids <- unique(suppressWarnings(as.integer(x)))
  ids <- ids[!is.na(ids)]
  if (length(ids) == 0) NULL else paste(ids, collapse = ",")
}


#' Run a Read Query on a Connection or Pool (Internal Helper)
#' @keywords internal
.review_query <- function(con, sql) {
  actual_con <- if (inherits(con, "Pool")) pool::poolCheckout(con) else con
  on.exit({
    if (inherits(con, "Pool")) pool::poolReturn(actual_con)
  }, add = TRUE)
  dplyr::as_tibble(DBI::dbGetQuery(actual_con, sql))
}


#' Fetch Stored Links Relevant to a Review (Internal Helper)
#'
#' Returns the individual-level links of the trees under review, and the
#' `type_individual` links that attach the proposed specimens to any other
#' tree (a specimen is collected from one tree only, so these can conflict
#' with the proposals). Legacy rows without `id_linktype` are named from the
#' free-text `type` column.
#'
#' Row-level security applies: links in plots the user cannot read are not
#' returned.
#'
#' @param con Main database connection or pool
#' @param id_n Integer vector. Trees under review.
#' @param id_specimen Integer vector. Specimens proposed for them.
#'
#' @return Tibble with id_link_specimens, id_n, id_specimen, link_type
#' @keywords internal
.fetch_review_links <- function(con, id_n, id_specimen) {
  ind_list <- .sql_id_list(id_n)
  spec_list <- .sql_id_list(id_specimen)

  conditions <- c(
    if (!is.null(ind_list)) sprintf("ls.id_n IN (%s)", ind_list),
    if (!is.null(spec_list)) sprintf(
      "(ls.id_specimen IN (%s) AND COALESCE(lt.linktype, ls.type) = 'type_individual')",
      spec_list
    )
  )

  if (length(conditions) == 0) {
    return(dplyr::tibble(
      id_link_specimens = integer(), id_n = integer(),
      id_specimen = integer(), link_type = character()
    ))
  }

  sql <- sprintf(
    "SELECT ls.id_link_specimens, ls.id_n, ls.id_specimen,
            COALESCE(lt.linktype, ls.type) AS link_type
     FROM data_link_specimens ls
     LEFT JOIN linktypelist lt ON ls.id_linktype = lt.id_linktype
     WHERE ls.id_n IS NOT NULL AND (%s)",
    paste(conditions, collapse = " OR ")
  )

  .review_query(con, sql) %>%
    dplyr::mutate(
      id_link_specimens = as.integer(.data$id_link_specimens),
      id_n = as.integer(.data$id_n),
      id_specimen = as.integer(.data$id_specimen)
    )
}


#' Fetch Specimen Details for a Review (Internal Helper)
#'
#' @param con Main database connection or pool
#' @param id_specimen Integer vector of specimen IDs
#'
#' @return Tibble with id_specimen, colnam, colnbr, suffix, spec_idtax (the
#'   accepted taxon, synonyms resolved through `table_idtax`), detby, dety,
#'   detm, detd
#' @keywords internal
.fetch_review_specimens <- function(con, id_specimen) {
  ids <- .sql_id_list(id_specimen)
  if (is.null(ids)) {
    return(dplyr::tibble(
      id_specimen = integer(), colnam = character(), colnbr = numeric(),
      suffix = character(), spec_idtax = integer(), detby = character(),
      dety = integer(), detm = integer(), detd = integer()
    ))
  }

  .review_query(con, sprintf(
    "SELECT s.id_specimen, c.colnam, s.colnbr, s.suffix,
            COALESCE(ti.idtax_good_n, s.idtax_n) AS spec_idtax,
            s.detby, s.dety, s.detm, s.detd
     FROM specimens s
     LEFT JOIN table_colnam c ON s.id_colnam = c.id_table_colnam
     LEFT JOIN table_idtax ti ON s.idtax_n = ti.idtax_n
     WHERE s.id_specimen IN (%s)", ids
  )) %>%
    dplyr::mutate(
      id_specimen = as.integer(.data$id_specimen),
      spec_idtax = as.integer(.data$spec_idtax)
    )
}


#' Fetch Tree Details for a Review (Internal Helper)
#'
#' @param con Main database connection or pool
#' @param id_n Integer vector of individual IDs
#'
#' @return Tibble with id_n, tag, id_liste_plots, plot_name, idtax_n (as
#'   stored) and ind_idtax (the field identification, synonyms resolved
#'   through `table_idtax`: the `idtax_f` of `merge_individuals_taxa()`)
#' @keywords internal
.fetch_review_individuals <- function(con, id_n) {
  ids <- .sql_id_list(id_n)
  if (is.null(ids)) {
    return(dplyr::tibble(
      id_n = integer(), tag = numeric(), id_liste_plots = integer(),
      plot_name = character(), idtax_n = integer(), ind_idtax = integer()
    ))
  }

  .review_query(con, sprintf(
    "SELECT i.id_n, i.tag, i.id_table_liste_plots_n AS id_liste_plots, p.plot_name,
            i.idtax_n, COALESCE(ti.idtax_good_n, i.idtax_n) AS ind_idtax
     FROM data_individuals i
     LEFT JOIN data_liste_plots p ON i.id_table_liste_plots_n = p.id_liste_plots
     LEFT JOIN table_idtax ti ON i.idtax_n = ti.idtax_n
     WHERE i.id_n IN (%s)", ids
  )) %>%
    dplyr::mutate(
      id_n = as.integer(.data$id_n),
      id_liste_plots = as.integer(.data$id_liste_plots),
      idtax_n = as.integer(.data$idtax_n),
      ind_idtax = as.integer(.data$ind_idtax)
    )
}


#' Fetch the Last Change of Field Identification (Internal Helper)
#'
#' Changes of `data_individuals.idtax_n` are logged in
#' `followup_updates_individuals` with `modif_type = 'idtax_n'`. Since the
#' `followup_idtax` migration a row also holds the taxon before (`idtax_n`) and
#' after (`idtax_n_new`) and who made it (`created_by`); older rows only date
#' the change. A tree with no row has no recorded change - which is not proof
#' that its identification dates from the plot installation, as changes were
#' not always logged.
#'
#' @param con Main database connection or pool
#' @param id_n Integer vector of individual IDs
#'
#' @return Tibble with id_n, modif_date (Date), idtax_before, modif_by, one row
#'   per individual with a recorded change (the latest); empty when the table
#'   cannot be read
#' @keywords internal
.fetch_review_id_history <- function(con, id_n) {
  empty <- dplyr::tibble(id_n = integer(), modif_date = as.Date(character()),
                         idtax_before = integer(), modif_by = character())
  ids <- .sql_id_list(id_n)
  if (is.null(ids)) return(empty)

  tryCatch({
    fields <- DBI::dbListFields(con, "followup_updates_individuals")
    pick <- function(col, alias = col) {
      if (col %in% fields) paste0("f.", col, " AS ", alias) else paste0("NULL AS ", alias)
    }

    raw <- .review_query(con, sprintf(
      "SELECT f.id_n, %s, %s, %s, %s, %s, %s
       FROM followup_updates_individuals f
       WHERE f.modif_type = 'idtax_n' AND f.id_n IN (%s)",
      pick("date_modified"), pick("data_modif_y"), pick("data_modif_m"),
      pick("data_modif_d"),
      # before the followup_idtax migration the table had no taxon column
      if ("idtax_n_new" %in% fields) "f.idtax_n AS idtax_before" else "NULL AS idtax_before",
      pick("created_by", "modif_by"),
      ids
    ))
    if (nrow(raw) == 0) return(empty)

    raw %>%
      dplyr::mutate(
        id_n = as.integer(.data$id_n),
        modif_date = dplyr::coalesce(
          as.Date(substr(as.character(.data$date_modified), 1, 10), format = "%Y-%m-%d"),
          .det_date(.data$data_modif_y, .data$data_modif_m, .data$data_modif_d)
        ),
        idtax_before = suppressWarnings(as.integer(.data$idtax_before)),
        modif_by = as.character(.data$modif_by)
      ) %>%
      dplyr::arrange(.data$id_n, dplyr::desc(.data$modif_date)) %>%
      dplyr::distinct(.data$id_n, .keep_all = TRUE) %>%
      dplyr::select(dplyr::all_of(c("id_n", "modif_date", "idtax_before", "modif_by")))
  }, error = function(e) {
    message("Note: Could not read identification history (", e$message, ").")
    empty
  })
}


#' Fetch the First Census Year of Plots (Internal Helper)
#'
#' Census years are stored on the census records of `data_liste_sub_plots`
#' (feature type `census`), not on the measurements.
#'
#' @param con Main database connection or pool
#' @param id_liste_plots Integer vector of plot IDs
#'
#' @return Tibble with id_liste_plots and first_census_year; empty when the
#'   tables cannot be read
#' @keywords internal
.fetch_review_first_census <- function(con, id_liste_plots) {
  empty <- dplyr::tibble(id_liste_plots = integer(), first_census_year = integer())
  ids <- .sql_id_list(id_liste_plots)
  if (is.null(ids)) return(empty)

  tryCatch(
    .review_query(con, sprintf(
      "SELECT sp.id_table_liste_plots AS id_liste_plots,
              MIN(sp.year) AS first_census_year
       FROM data_liste_sub_plots sp
       JOIN subplotype_list spt ON sp.id_type_sub_plot = spt.id_subplotype
       WHERE spt.type = 'census' AND sp.id_table_liste_plots IN (%s)
       GROUP BY sp.id_table_liste_plots", ids
    )) %>%
      dplyr::mutate(
        id_liste_plots = as.integer(.data$id_liste_plots),
        first_census_year = as.integer(.data$first_census_year)
      ),
    error = function(e) {
      message("Note: Could not read census years (", e$message, ").")
      empty
    }
  )
}


#' Fetch Taxon Names for a Review (Internal Helper)
#'
#' @param idtax Integer vector of taxon IDs
#'
#' @return Tibble with idtax_n, family, genus, species and name (genus,
#'   species and infraspecific rank when present)
#' @keywords internal
.fetch_review_taxa <- function(idtax) {
  ids <- unique(suppressWarnings(as.integer(idtax)))
  ids <- ids[!is.na(ids)]

  empty <- dplyr::tibble(
    idtax_n = integer(), family = character(), genus = character(),
    species = character(), name = character()
  )
  if (length(ids) == 0) return(empty)

  taxa <- add_taxa_table_taxa(ids = ids)
  if (inherits(taxa, c("tbl_lazy", "tbl_dbi"))) taxa <- dplyr::collect(taxa)
  if (is.null(taxa) || !is.data.frame(taxa) || nrow(taxa) == 0) return(empty)

  blank <- function(x) is.na(x) | x == ""

  taxa %>%
    dplyr::transmute(
      idtax_n = as.integer(.data$idtax_n),
      family = .data$tax_fam,
      genus = .data$tax_gen,
      species = .data$tax_esp,
      name = dplyr::case_when(
        !blank(.data$tax_esp) & !blank(.data$tax_nam01) ~
          paste(.data$tax_gen, .data$tax_esp, .data$tax_rank01, .data$tax_nam01),
        !blank(.data$tax_esp) ~ paste(.data$tax_gen, .data$tax_esp),
        !blank(.data$tax_gen) ~ .data$tax_gen,
        !blank(.data$tax_fam) ~ .data$tax_fam,
        TRUE ~ NA_character_
      )
    ) %>%
    dplyr::distinct(.data$idtax_n, .keep_all = TRUE)
}


# =============================================================================
# Building the review
# =============================================================================

#' Build the Link Review Table (Internal Helper)
#'
#' Combines the links proposed from the herbarium columns with the links
#' already stored, one row per (tree, specimen, link type), then attaches tree,
#' specimen and taxon details and sets the default decisions.
#'
#' @param proposed Data frame from the specimen retriever: id_n, link_type,
#'   id_specimen (`NA` when not found), match_status, extracted_collector,
#'   extracted_number, extracted_suffix, original_value, source_column and
#'   optionally match_note.
#' @param stored Stored links, as returned by `.fetch_review_links()`.
#' @param individuals Tree details, as returned by
#'   `.fetch_review_individuals()`.
#' @param specimens Specimen details, as returned by `.fetch_review_specimens()`.
#' @param taxa Taxon names, as returned by `.fetch_review_taxa()`.
#' @param linktypes Link types with linktype and priority columns.
#' @param groups Groups of rows of one tree, as returned by
#'   `.same_tree_groups()` for the trees under review. Their stored links are
#'   reviewed with the tree's, and the tree's identification is worked out over
#'   the whole group, as `merge_individuals_taxa()` does. `NULL`: every tree is
#'   a group of one.
#' @param history Last change of field identification per individual, as
#'   returned by `.fetch_review_id_history()`. Optional.
#' @param census First census year per plot, as returned by
#'   `.fetch_review_first_census()`. Optional.
#'
#' @details
#' The field identification of a tree is the `idtax_f` of
#' `merge_individuals_taxa()`: its `idtax_n` with synonymy resolved, taken from
#' the row of its group that governs it (`idtax_group_from`). The history and
#' first census year are those of that row.
#'
#' @return The review tibble, assessed by `.assess_link_review()`
#' @keywords internal
.build_link_review <- function(proposed, stored, individuals, specimens, taxa,
                               linktypes, groups = NULL, history = NULL,
                               census = NULL) {
  chr <- function(df, col) {
    if (col %in% names(df)) as.character(df[[col]]) else rep(NA_character_, nrow(df))
  }

  proposed <- dplyr::as_tibble(proposed)
  batch_ids <- unique(as.integer(proposed$id_n))

  found <- proposed$match_status %in% "found" & !is.na(proposed$id_specimen)

  proposals <- dplyr::tibble(
    id_n = as.integer(proposed$id_n),
    id_specimen = as.integer(proposed$id_specimen),
    link_type = as.character(proposed$link_type),
    original_value = chr(proposed, "original_value"),
    source_column = chr(proposed, "source_column"),
    match_status = chr(proposed, "match_status"),
    match_note = chr(proposed, "match_note"),
    searched = trimws(paste0(
      dplyr::coalesce(chr(proposed, "extracted_collector"), ""), " ",
      dplyr::coalesce(chr(proposed, "extracted_number"), ""),
      dplyr::coalesce(chr(proposed, "extracted_suffix"), "")
    ))
  )

  found_props <- proposals[found, , drop = FALSE] %>%
    dplyr::distinct(.data$id_n, .data$id_specimen, .data$link_type, .keep_all = TRUE)
  missing_props <- proposals[!found, , drop = FALSE] %>%
    dplyr::distinct(.data$id_n, .data$searched, .data$link_type, .keep_all = TRUE)

  stored <- dplyr::as_tibble(stored) %>%
    dplyr::mutate(
      id_link_specimens = as.integer(.data$id_link_specimens),
      id_n = as.integer(.data$id_n),
      id_specimen = as.integer(.data$id_specimen)
    ) %>%
    dplyr::distinct(.data$id_n, .data$id_specimen, .data$link_type, .keep_all = TRUE)

  # Rows of one tree: the batch rows and the other rows of their groups
  groups <- if (is.null(groups) || nrow(groups) == 0) {
    dplyr::tibble(id_n = batch_ids, id_n_group = batch_ids, idtax_group_from = batch_ids)
  } else {
    dplyr::as_tibble(groups) %>%
      dplyr::transmute(
        id_n = as.integer(.data$id_n),
        id_n_group = as.integer(.data$id_n_group),
        idtax_group_from = as.integer(.data$idtax_group_from)
      ) %>%
      dplyr::distinct(.data$id_n, .keep_all = TRUE)
  }
  batch_groups <- unique(groups$id_n_group[groups$id_n %in% batch_ids])
  member_ids <- union(batch_ids, groups$id_n[groups$id_n_group %in% batch_groups])

  # Stored links of other trees matter only when they make the specimen the
  # type of another tree than one the batch proposes it as type for
  batch_type_specimens <- found_props %>%
    dplyr::filter(.data$link_type == "type_individual")
  outside <- stored %>%
    dplyr::filter(!.data$id_n %in% member_ids) %>%
    dplyr::semi_join(batch_type_specimens, by = c("id_specimen", "link_type"))
  stored <- dplyr::bind_rows(
    stored %>% dplyr::filter(.data$id_n %in% member_ids),
    outside
  )

  key <- c("id_n", "id_specimen", "link_type")
  linked <- dplyr::full_join(
    found_props,
    stored %>% dplyr::mutate(.stored = TRUE),
    by = key
  ) %>%
    dplyr::mutate(
      source = dplyr::case_when(
        !is.na(.data$.stored) & !is.na(.data$match_status) ~ "both",
        !is.na(.data$.stored) ~ "db",
        TRUE ~ "new"
      ),
      keep = TRUE
    ) %>%
    dplyr::select(-dplyr::all_of(".stored"))

  missing_rows <- missing_props %>%
    dplyr::mutate(
      id_specimen = NA_integer_,
      id_link_specimens = NA_integer_,
      source = "not_found",
      keep = NA
    )

  review <- dplyr::bind_rows(linked, missing_rows) %>%
    dplyr::mutate(in_batch = .data$id_n %in% batch_ids)

  # Details of the row each link is on
  individuals <- dplyr::as_tibble(individuals) %>%
    dplyr::mutate(id_n = as.integer(.data$id_n)) %>%
    dplyr::distinct(.data$id_n, .keep_all = TRUE)
  for (col in c("tag", "plot_name", "ind_idtax", "id_liste_plots")) {
    if (!col %in% names(individuals)) individuals[[col]] <- NA
  }
  review <- review %>%
    dplyr::left_join(individuals %>% dplyr::select(dplyr::all_of(c("id_n", "tag", "plot_name"))),
                     by = "id_n")

  # Group of each row; a tree outside the batch is a group of one
  review <- review %>%
    dplyr::left_join(groups, by = "id_n") %>%
    dplyr::mutate(
      id_n_group = dplyr::coalesce(.data$id_n_group, .data$id_n),
      idtax_group_from = dplyr::coalesce(.data$idtax_group_from, .data$id_n),
      group_in_batch = .data$id_n_group %in% batch_groups
    )

  # The row heading each tree's block: a batch row when there is one
  primary <- review %>%
    dplyr::distinct(.data$id_n, .data$id_n_group, .data$in_batch, .data$tag, .data$plot_name) %>%
    dplyr::arrange(.data$id_n_group, dplyr::desc(.data$in_batch), .data$plot_name,
                   .data$tag, .data$id_n) %>%
    dplyr::distinct(.data$id_n_group, .keep_all = TRUE) %>%
    dplyr::transmute(id_n_group = .data$id_n_group, primary_id_n = .data$id_n,
                     primary_tag = .data$tag, primary_plot = .data$plot_name)
  review <- review %>% dplyr::left_join(primary, by = "id_n_group")

  # Field identification of the tree: the idtax_f of the row governing its
  # group, with that row's last recorded change and its plot's first census
  history <- if (is.null(history)) .fetch_review_id_history(NULL, integer(0)) else history
  census <- if (is.null(census)) .fetch_review_first_census(NULL, integer(0)) else census

  field <- individuals %>%
    dplyr::transmute(
      idtax_group_from = .data$id_n,
      ind_idtax = as.integer(.data$ind_idtax),
      field_tag = .data$tag,
      field_plot = .data$plot_name,
      field_plot_id = as.integer(.data$id_liste_plots)
    ) %>%
    dplyr::left_join(
      dplyr::as_tibble(history) %>%
        dplyr::transmute(idtax_group_from = as.integer(.data$id_n),
                         field_modif_date = .data$modif_date,
                         field_before_idtax = as.integer(.data$idtax_before),
                         field_modif_by = .data$modif_by),
      by = "idtax_group_from"
    ) %>%
    dplyr::left_join(
      dplyr::as_tibble(census) %>%
        dplyr::transmute(field_plot_id = as.integer(.data$id_liste_plots),
                         field_first_census = as.integer(.data$first_census_year)),
      by = "field_plot_id"
    )
  review <- review %>% dplyr::left_join(field, by = "idtax_group_from")

  # Specimen details
  specimens <- dplyr::as_tibble(specimens) %>%
    dplyr::mutate(id_specimen = as.integer(.data$id_specimen)) %>%
    dplyr::distinct(.data$id_specimen, .keep_all = TRUE)
  review <- review %>%
    dplyr::left_join(specimens, by = "id_specimen") %>%
    dplyr::mutate(
      spec_label = dplyr::if_else(
        is.na(.data$id_specimen),
        .data$searched,
        trimws(paste0(
          dplyr::coalesce(.data$colnam, "?"), " ",
          dplyr::coalesce(.format_colnbr(.data$colnbr), "?"),
          dplyr::coalesce(as.character(.data$suffix), "")
        ))
      ),
      det_date = .det_date(.data$dety, .data$detm, .data$detd)
    )

  # Taxon names, for the specimen and for the tree's field identification
  taxa <- dplyr::as_tibble(taxa)
  spec_taxa <- taxa %>%
    dplyr::rename(spec_idtax = "idtax_n", spec_family = "family", spec_genus = "genus",
                  spec_species = "species", spec_name = "name")
  ind_taxa <- taxa %>%
    dplyr::rename(ind_idtax = "idtax_n", ind_family = "family", ind_genus = "genus",
                  ind_species = "species", ind_name = "name")
  review <- review %>%
    dplyr::left_join(spec_taxa, by = "spec_idtax") %>%
    dplyr::left_join(ind_taxa, by = "ind_idtax") %>%
    dplyr::left_join(
      taxa %>% dplyr::select(dplyr::all_of(c("idtax_n", "name"))) %>%
        dplyr::rename(field_before_idtax = "idtax_n", field_before_name = "name"),
      by = "field_before_idtax"
    )

  # Link type priority decides which link gives the tree its identification
  review <- review %>%
    dplyr::left_join(
      dplyr::as_tibble(linktypes) %>%
        dplyr::select(dplyr::all_of(c("linktype", "priority"))) %>%
        dplyr::distinct(.data$linktype, .keep_all = TRUE),
      by = c("link_type" = "linktype")
    ) %>%
    dplyr::mutate(priority = dplyr::coalesce(as.numeric(.data$priority), 0))

  review$row_key <- ifelse(
    !is.na(review$id_link_specimens),
    paste0("L", review$id_link_specimens),
    ifelse(review$source == "new",
           paste("N", review$id_n, review$id_specimen, review$link_type, sep = "_"),
           paste0("X", seq_len(nrow(review))))
  )

  review <- review %>%
    dplyr::arrange(.data$primary_plot, .data$primary_tag, .data$id_n_group,
                   .data$id_n != .data$primary_id_n, .data$plot_name, .data$tag,
                   match(.data$source, c("both", "db", "new", "not_found")),
                   dplyr::desc(.data$priority), .data$spec_label)

  # Default decisions: every stored link is kept; a new link starts unticked
  # when it conflicts or when the families differ
  review <- .assess_link_review(review)
  untick <- review$source == "new" &
    (review$type_conflict | review$taxonomic_match %in% "different_family")
  if (any(untick)) {
    review$keep[untick] <- FALSE
    review <- .assess_link_review(review)
  }

  review
}


#' Format Collection Numbers Without Scientific Notation (Internal Helper)
#' @keywords internal
.format_colnbr <- function(x) {
  out <- ifelse(is.na(x), NA_character_, format(x, scientific = FALSE, trim = TRUE,
                                                 drop0trailing = TRUE))
  as.character(out)
}


#' Determination Date from Its Parts (Internal Helper)
#'
#' Missing parts default to January, the first of the month; a missing year
#' gives `NA`.
#' @keywords internal
.det_date <- function(y, m, d) {
  y <- suppressWarnings(as.integer(y))
  m <- dplyr::coalesce(suppressWarnings(as.integer(m)), 1L)
  d <- dplyr::coalesce(suppressWarnings(as.integer(d)), 1L)
  m[m < 1L | m > 12L] <- 1L
  d[d < 1L | d > 31L] <- 1L
  # An explicit format gives NA for an impossible date (31 February) instead
  # of the error as.Date() raises when no element can be read
  out <- as.Date(sprintf("%04d-%02d-%02d", y, m, d), format = "%Y-%m-%d")
  out[is.na(y)] <- as.Date(NA)
  out
}


# =============================================================================
# Checks
# =============================================================================

#' Compare a Specimen's Taxon with a Tree's (Internal Helper)
#'
#' @return Character vector: `"exact"`, `"same_genus"`, `"same_family"`,
#'   `"different_family"`, `"unknown"` (a name is missing), or `NA` when
#'   there is no specimen
#' @keywords internal
.classify_taxonomic_match <- function(ind_idtax, spec_idtax,
                                      ind_family, spec_family,
                                      ind_genus, spec_genus,
                                      ind_species, spec_species) {
  same <- function(a, b) !is.na(a) & !is.na(b) & a == b

  dplyr::case_when(
    is.na(spec_idtax) & is.na(spec_genus) & is.na(spec_family) ~ NA_character_,
    same(ind_idtax, spec_idtax) ~ "exact",
    same(ind_genus, spec_genus) & same(ind_species, spec_species) ~ "exact",
    same(ind_genus, spec_genus) ~ "same_genus",
    same(ind_family, spec_family) ~ "same_family",
    !is.na(ind_family) & !is.na(spec_family) ~ "different_family",
    TRUE ~ "unknown"
  )
}


#' Index of the Link That Gives a Tree Its Identification (Internal Helper)
#'
#' Highest link type priority first, then the most recent determination, then
#' the lowest specimen ID, as `merge_individuals_taxa()` orders them.
#' @keywords internal
.primary_link <- function(priority, det_date, id_specimen) {
  if (length(priority) == 0) return(integer(0))
  date_num <- as.numeric(det_date)
  date_num[is.na(date_num)] <- as.numeric(as.Date("1900-01-01"))
  order(-priority, -date_num, id_specimen)[1]
}


#' Assess a Link Review (Internal Helper)
#'
#' Recomputes every check from the current `keep` decisions. A tree is the
#' group of its rows (`id_n_group`, see `.same_tree_groups()`), as in
#' `merge_individuals_taxa()`: a specimen linked to any row of the tree takes
#' part in its identification, and two rows of one tree sharing a type
#' specimen are no conflict.
#'
#' - `taxonomic_match`: the specimen's taxon against the tree's field
#'   identification (see `.classify_taxonomic_match()`).
#' - `type_conflict`: the specimen would be the `type_individual` of more than
#'   one tree among the kept links. An error: a specimen comes from one tree.
#' - `two_types`: the tree would be linked to the same specimen under two link
#'   types.
#' - `specimens_disagree`: the kept specimens of the tree are of different
#'   genera.
#' - `id_now_*`, `id_after_*`: the identification the tree takes from its
#'   stored links, and from its kept links; the field identification when it
#'   has none. `*_det` gives the determiner and year of the specimen,
#'   `*_from_specimen` whether one governs. `id_changes` when they differ.
#' - `severity`: `"error"` (blocks confirmation), `"warning"`, `"info"` (not
#'   found) or `"ok"`.
#'
#' @param review Review tibble from `.build_link_review()`
#' @return The review with the check columns (re)computed
#' @keywords internal
.assess_link_review <- function(review) {
  kept <- review$keep %in% TRUE
  linked <- !is.na(review$id_specimen)

  # A tree is a group of rows (id_n_reference); without groups, one row
  tree <- if ("id_n_group" %in% names(review)) {
    dplyr::coalesce(as.integer(review$id_n_group), as.integer(review$id_n))
  } else {
    as.integer(review$id_n)
  }
  tree_key <- as.character(tree)

  review$taxonomic_match <- .classify_taxonomic_match(
    review$ind_idtax, review$spec_idtax,
    review$ind_family, review$spec_family,
    review$ind_genus, review$spec_genus,
    review$ind_species, review$spec_species
  )

  # Distinct values of x per group g, as a named list (empty when no rows)
  distinct_by <- function(x, g) lapply(split(x, g), function(v) sort(unique(v)))

  # One specimen, type of several trees. Two rows of one tree are one tree.
  is_type <- kept & linked & review$link_type %in% "type_individual"
  type_trees <- distinct_by(tree[is_type], review$id_specimen[is_type])
  conflicting <- names(type_trees)[lengths(type_trees) > 1]
  review$type_conflict <- linked & review$link_type %in% "type_individual" &
    as.character(review$id_specimen) %in% conflicting

  # One row and specimen under two link types
  pair <- paste(review$id_n, review$id_specimen)
  pair_types <- distinct_by(review$link_type[kept & linked], pair[kept & linked])
  doubled <- names(pair_types)[lengths(pair_types) > 1]
  review$two_types <- kept & linked & pair %in% doubled

  # Specimens of one tree that disagree
  has_genus <- kept & linked & !is.na(review$spec_genus)
  tree_genera <- distinct_by(review$spec_genus[has_genus], tree[has_genus])
  tree_genera <- tree_genera[lengths(tree_genera) > 1]
  review$specimens_disagree <- tree_key %in% names(tree_genera)
  review$disagreeing_genera <- vapply(tree_key, function(k) {
    if (k %in% names(tree_genera)) paste(tree_genera[[k]], collapse = ", ") else NA_character_
  }, character(1), USE.NAMES = FALSE)

  # Identification of the tree from its stored links, then from its kept
  # links, over every row of the tree; its field identification without one
  stored <- review$source %in% c("db", "both")
  det_label <- function(i) {
    by <- if ("detby" %in% names(review)) review$detby[i] else NA
    year <- if (is.na(review$det_date[i])) NA else format(review$det_date[i], "%Y")
    parts <- stats::na.omit(c(by, year))
    parts <- parts[nzchar(trimws(parts))]
    if (length(parts) == 0) NA_character_ else paste(parts, collapse = " ")
  }

  for (col in c("id_now_name", "id_after_name", "id_now_det", "id_after_det")) {
    review[[col]] <- NA_character_
  }
  review$id_now_idtax <- NA_integer_
  review$id_after_idtax <- NA_integer_
  review$id_now_from_specimen <- FALSE
  review$id_after_from_specimen <- FALSE

  for (k in unique(tree)) {
    rows <- which(tree == k)
    field_idtax <- review$ind_idtax[rows[1]]
    field_name <- review$ind_name[rows[1]]

    pick <- function(candidates) {
      if (length(candidates) == 0) {
        return(list(idtax = field_idtax, name = field_name, det = NA_character_,
                    specimen = FALSE))
      }
      i <- candidates[.primary_link(review$priority[candidates],
                                    review$det_date[candidates],
                                    review$id_specimen[candidates])]
      list(idtax = review$spec_idtax[i], name = review$spec_name[i],
           det = det_label(i), specimen = TRUE)
    }

    now <- pick(rows[stored[rows] & linked[rows]])
    after <- pick(rows[kept[rows] & linked[rows]])

    review$id_now_idtax[rows] <- now$idtax
    review$id_now_name[rows] <- now$name
    review$id_now_det[rows] <- now$det
    review$id_now_from_specimen[rows] <- now$specimen
    review$id_after_idtax[rows] <- after$idtax
    review$id_after_name[rows] <- after$name
    review$id_after_det[rows] <- after$det
    review$id_after_from_specimen[rows] <- after$specimen
  }

  review$id_changes <- !(
    (is.na(review$id_now_idtax) & is.na(review$id_after_idtax)) |
      (!is.na(review$id_now_idtax) & !is.na(review$id_after_idtax) &
         review$id_now_idtax == review$id_after_idtax)
  )

  review$severity <- dplyr::case_when(
    review$source == "not_found" ~ "info",
    kept & review$type_conflict ~ "error",
    kept & (review$two_types | review$specimens_disagree |
              review$taxonomic_match %in% c("same_family", "different_family")) ~ "warning",
    !kept & review$type_conflict ~ "warning",
    TRUE ~ "ok"
  )

  review
}


#' Changes a Confirmed Review Makes (Internal Helper)
#'
#' @param review Assessed review tibble
#'
#' @return List with `create` (new links kept: id_n, id_specimen, link_type),
#'   `remove` (stored links not kept, with id_link_specimens), `id_changes`
#'   (one row per tree whose identification changes) and `n_errors` (kept
#'   links in error, which block confirmation)
#' @keywords internal
.link_review_plan <- function(review) {
  kept <- review$keep %in% TRUE
  detail <- c("id_n", "tag", "plot_name", "id_specimen", "spec_label", "link_type")

  create <- review[review$source == "new" & kept, , drop = FALSE] %>%
    dplyr::select(dplyr::any_of(detail))

  remove <- review[review$source %in% c("db", "both") & !kept, , drop = FALSE] %>%
    dplyr::select(dplyr::any_of(c("id_link_specimens", detail)))

  changed <- review[review$id_changes %in% TRUE, , drop = FALSE]
  tree_col <- if ("id_n_group" %in% names(changed)) "id_n_group" else "id_n"
  id_changes <- changed %>%
    dplyr::distinct(dplyr::across(dplyr::all_of(tree_col)), .keep_all = TRUE) %>%
    dplyr::mutate(
      tag = if ("primary_tag" %in% names(.)) .data$primary_tag else .data$tag,
      plot_name = if ("primary_plot" %in% names(.)) .data$primary_plot else .data$plot_name
    ) %>%
    dplyr::select(dplyr::any_of(c("id_n", "tag", "plot_name",
                                  "id_now_name", "id_after_name")))

  list(
    create = create,
    remove = remove,
    id_changes = id_changes,
    n_errors = sum(review$severity == "error")
  )
}


# =============================================================================
# Writing
# =============================================================================

#' Apply a Link Review Plan (Internal Helper)
#'
#' Removes the stored links the user unticked and creates the new links kept,
#' in one transaction: either every change is made or none. In a dry run
#' nothing is written; the links that would be created are worked out by
#' `.add_link_specimens()` in its own dry-run mode.
#'
#' @param con Main database connection or pool
#' @param plan List from `.link_review_plan()`
#' @param dry_run Logical. Default `TRUE`.
#'
#' @return List with dry_run, n_removed, n_created, n_existing (new links
#'   found already stored and skipped) and preview (the links that would be
#'   created, dry run only)
#' @keywords internal
.apply_link_plan <- function(con, plan, dry_run = TRUE) {
  create <- plan$create
  remove_ids <- unique(as.integer(plan$remove$id_link_specimens))
  remove_ids <- remove_ids[!is.na(remove_ids)]

  actual_con <- if (inherits(con, "Pool")) pool::poolCheckout(con) else con
  on.exit({
    if (inherits(con, "Pool")) pool::poolReturn(actual_con)
  }, add = TRUE)

  to_add <- NULL
  if (nrow(create) > 0) {
    linktypes <- get_linktypes(actual_con, scope = "individual")
    to_add <- create %>%
      dplyr::left_join(
        linktypes %>% dplyr::select(dplyr::all_of(c("linktype", "id_linktype"))),
        by = c("link_type" = "linktype")
      ) %>%
      dplyr::distinct(.data$id_specimen, .data$id_n, .data$id_linktype) %>%
      dplyr::select(dplyr::all_of(c("id_specimen", "id_n", "id_linktype")))

    if (any(is.na(to_add$id_linktype))) {
      stop("Some links have a link type missing from linktypelist")
    }
  }

  add_links <- function(launch) {
    if (is.null(to_add)) return(NULL)
    result <- .add_link_specimens(
      new_data = to_add,
      col_names_select = c("id_specimen", "id_n", "id_linktype"),
      launch_adding_data = launch,
      validate = TRUE,
      con = actual_con
    )
    errors <- attr(result, "validation_errors")
    if (length(errors) > 0) stop(paste(errors, collapse = "; "))
    result
  }

  if (dry_run) {
    preview <- add_links(launch = FALSE)
    return(list(
      dry_run = TRUE,
      n_removed = length(remove_ids),
      n_created = if (is.null(preview)) 0L else nrow(preview),
      n_existing = attr(preview, "n_existing") %||% 0L,
      preview = preview
    ))
  }

  DBI::dbBegin(actual_con)
  outcome <- tryCatch({
    n_removed <- 0L
    if (length(remove_ids) > 0) {
      n_removed <- DBI::dbExecute(actual_con, sprintf(
        "DELETE FROM data_link_specimens WHERE id_link_specimens IN (%s)",
        paste(remove_ids, collapse = ",")
      ))
      if (n_removed != length(remove_ids)) {
        stop(sprintf(
          "Only %d of the %d links to remove could be removed (missing rights on some plots?)",
          n_removed, length(remove_ids)
        ))
      }
    }

    added <- add_links(launch = TRUE)
    DBI::dbCommit(actual_con)

    list(
      dry_run = FALSE,
      n_removed = as.integer(n_removed),
      n_created = attr(added, "n_added") %||% 0L,
      n_existing = attr(added, "n_existing") %||% 0L,
      preview = NULL
    )
  }, error = function(e) {
    try(DBI::dbRollback(actual_con), silent = TRUE)
    stop(conditionMessage(e), call. = FALSE)
  })

  outcome
}
