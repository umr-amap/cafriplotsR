# Repair: recruits imported through the Import Wizard got their features with
# no census link (id_sub_plots NULL). Attach them to the census they were
# measured in, then upload only the measurements that are not stored yet.
#
#   source("repair_recruit_census_link.R")
#   con <- CafriplotsR::call.mydb()
#   fix <- link_recruit_features(con, result$recruits, census_num = 2)  # rehearsal
#   fix <- link_recruit_features(con, result$recruits, census_num = 2, dry_run = FALSE)
#   meas <- measurements_not_stored(con, result$measurements, result$recruits)
#   writexl::write_xlsx(meas, "measurements_to_upload.xlsx")  # -> Feature Wizard

# Recruits of `recruits` as data_individuals rows, with their plot's census
.recruit_rows <- function(con, recruits, census_num) {
  plots <- DBI::dbGetQuery(con, sprintf(
    "SELECT id_liste_plots, plot_name FROM data_liste_plots
      WHERE plot_name IN (%s)",
    paste(DBI::dbQuoteString(con, unique(recruits$plot_name)), collapse = ", ")
  ))
  recruits$id_liste_plots <- plots$id_liste_plots[
    match(recruits$plot_name, plots$plot_name)]

  inds <- DBI::dbGetQuery(con, sprintf(
    "SELECT id_n, tag, tag_label, id_table_liste_plots_n FROM data_individuals
      WHERE id_table_liste_plots_n IN (%s)",
    paste(plots$id_liste_plots, collapse = ", ")
  ))
  # Keyed on the label, as the wizards do: 22.10 is not 22.1
  hit <- CafriplotsR:::.match_tag_to_individual(
    recruits$id_liste_plots, recruits$tag, inds, inds$id_table_liste_plots_n)
  recruits$id_n <- inds$id_n[hit]

  census <- DBI::dbGetQuery(con, sprintf(
    "SELECT sp.id_sub_plots, sp.id_table_liste_plots
       FROM data_liste_sub_plots sp
       JOIN subplotype_list spl ON sp.id_type_sub_plot = spl.id_subplotype
      WHERE spl.type = 'census' AND sp.typevalue = %d
        AND sp.id_table_liste_plots IN (%s)",
    as.integer(census_num), paste(plots$id_liste_plots, collapse = ", ")
  ))
  if (anyDuplicated(census$id_table_liste_plots)) {
    stop("A plot has more than one census ", census_num, ": resolve by hand")
  }
  recruits$id_sub_plots <- census$id_sub_plots[
    match(recruits$id_liste_plots, census$id_table_liste_plots)]

  bad <- is.na(recruits$id_n) | is.na(recruits$id_sub_plots)
  if (any(bad)) {
    cli::cli_alert_warning(
      "{sum(bad)} recruit(s) without an individual or a census {census_num}: left out")
    print(recruits[bad, intersect(c("plot_name", "tag", "id_n", "id_sub_plots"),
                                  names(recruits))])
  }
  unique(recruits[!bad, c("plot_name", "tag", "id_n", "id_sub_plots")])
}

link_recruit_features <- function(con, recruits, census_num = 2, dry_run = TRUE) {
  rec <- .recruit_rows(con, recruits, census_num)

  rows <- DBI::dbGetQuery(con, sprintf(
    "SELECT m.id_trait_measures, m.id_data_individuals, t.trait,
            m.traitvalue, m.traitvalue_char
       FROM data_traits_measures m
       JOIN traitlist t ON t.id_trait = m.traitid
      WHERE m.id_sub_plots IS NULL AND m.id_data_individuals IN (%s)",
    paste(rec$id_n, collapse = ", ")
  ))

  # Position, quadrat, ... belong to the tree, not the census: keep them unlinked
  policy <- CafriplotsR:::.feature_census_link(unique(rows$trait), con)
  rows <- rows[policy[rows$trait] != "never", , drop = FALSE]
  rows$id_sub_plots <- rec$id_sub_plots[match(rows$id_data_individuals, rec$id_n)]

  cli::cli_alert_info(
    "{nrow(rows)} feature row(s) on {length(unique(rows$id_data_individuals))} recruit(s) to link to census {census_num}")
  print(table(rows$trait))
  if (dry_run || nrow(rows) == 0) return(invisible(rows))

  DBI::dbWithTransaction(con, {
    for (sp in unique(rows$id_sub_plots)) {
      ids <- rows$id_trait_measures[rows$id_sub_plots == sp]
      DBI::dbExecute(con, sprintf(
        "UPDATE data_traits_measures SET id_sub_plots = %d
          WHERE id_sub_plots IS NULL AND id_trait_measures IN (%s)",
        as.integer(sp), paste(ids, collapse = ", ")))
    }
  })
  cli::cli_alert_success("Linked {nrow(rows)} row(s)")
  invisible(rows)
}

# `measurements` minus the recruit rows already in the database (same tree,
# trait and value). Existing stems pass through untouched; what is left of the
# recruits is what the Import Wizard never wrote, e.g. observation = "recruit".
measurements_not_stored <- function(con, measurements, recruits, census_num = 2) {
  rec <- .recruit_rows(con, recruits, census_num)
  stored <- DBI::dbGetQuery(con, sprintf(
    "SELECT m.id_data_individuals AS id_n, t.trait AS trait_name,
            m.traitvalue, m.traitvalue_char
       FROM data_traits_measures m
       JOIN traitlist t ON t.id_trait = m.traitid
      WHERE m.id_data_individuals IN (%s)",
    paste(rec$id_n, collapse = ", ")
  ))
  stored <- dplyr::left_join(stored, rec[, c("id_n", "plot_name", "tag")],
                             by = "id_n")

  val <- function(d) ifelse(is.na(d$traitvalue_char),
                            format(round(as.numeric(d$traitvalue), 6)),
                            trimws(d$traitvalue_char))
  key <- function(d) paste(d$plot_name, CafriplotsR:::.normalize_tag(d$tag),
                           d$trait_name, val(d), sep = "\r")

  is_rec <- paste(measurements$plot_name,
                  CafriplotsR:::.normalize_tag(measurements$tag)) %in%
            paste(rec$plot_name, CafriplotsR:::.normalize_tag(rec$tag))
  dup <- is_rec & key(measurements) %in% key(stored)

  cli::cli_alert_info(
    "Dropping {sum(dup)} recruit row(s) already stored; {sum(is_rec & !dup)} recruit row(s) still to upload")
  print(table(measurements$trait_name[is_rec & !dup]))
  measurements[!dup, , drop = FALSE]
}

# Remove every feature the Import Wizard wrote for the recruits, so they can be
# re-added once, census-linked, from `measurements`. Also clears the yes/no
# flag that landed in multi_tiges_id. Traits that `measurements` does not carry
# (quadrat, ...) are flagged in the rehearsal: deleting them loses them.
#
#   rm <- remove_recruit_features(con, rw_data$recruits, rw_data$measurements)
#   rm <- remove_recruit_features(con, rw_data$recruits, rw_data$measurements,
#                                 dry_run = FALSE)
remove_recruit_features <- function(con, recruits, measurements,
                                    census_num = 2, dry_run = TRUE) {
  rec <- .recruit_rows(con, recruits, census_num)
  ids <- paste(rec$id_n, collapse = ", ")

  rows <- DBI::dbGetQuery(con, sprintf(
    "SELECT m.id_trait_measures, m.id_data_individuals, t.trait
       FROM data_traits_measures m
       JOIN traitlist t ON t.id_trait = m.traitid
      WHERE m.id_data_individuals IN (%s)", ids))
  n_feat <- if (nrow(rows) == 0) 0L else DBI::dbGetQuery(con, sprintf(
    "SELECT count(*) AS n FROM data_ind_measures_feat
      WHERE id_trait_measures IN (%s)",
    paste(rows$id_trait_measures, collapse = ", ")))$n
  multi <- DBI::dbGetQuery(con, sprintf(
    "SELECT multi_tiges_id, count(*) AS n FROM data_individuals
      WHERE id_n IN (%s) AND multi_tiges_id IS NOT NULL
      GROUP BY multi_tiges_id", ids))

  cli::cli_alert_info(
    "{nrow(rows)} trait row(s) on {length(unique(rows$id_data_individuals))} recruit(s), {n_feat} linked data_ind_measures_feat row(s)")
  print(table(rows$trait))
  lost <- setdiff(unique(rows$trait), unique(measurements$trait_name))
  if (length(lost) > 0) {
    cli::cli_alert_warning(
      "Not in measurements, so not re-added later: {.val {lost}}")
  }
  if (nrow(multi) > 0) {
    cli::cli_alert_info("multi_tiges_id values to clear:")
    print(multi)
  }
  if (dry_run) return(invisible(rows))

  DBI::dbWithTransaction(con, {
    if (nrow(rows) > 0) {
      m_ids <- paste(rows$id_trait_measures, collapse = ", ")
      DBI::dbExecute(con, sprintf(
        "DELETE FROM data_ind_measures_feat WHERE id_trait_measures IN (%s)",
        m_ids))
      DBI::dbExecute(con, sprintf(
        "DELETE FROM data_traits_measures WHERE id_trait_measures IN (%s)",
        m_ids))
    }
    DBI::dbExecute(con, sprintf(
      "UPDATE data_individuals SET multi_tiges_id = NULL WHERE id_n IN (%s)",
      ids))
  })
  cli::cli_alert_success("Removed {nrow(rows)} trait row(s); multi_tiges_id cleared")
  invisible(rows)
}
