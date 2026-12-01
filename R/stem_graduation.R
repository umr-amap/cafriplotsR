# Stems that outgrow a nested plot
#
# A small tree that passes 10 cm is recruited in the 1 ha plot its own plot is
# nested in, under a new tag and as a new row of data_individuals. The new row
# names the old one in `id_n_previous`. The old row has then "graduated": it is
# no longer measured in its plot, and it did not die.
#
# The status is derived from the link and never recorded in the field, because
# compute_stem_vital_status() recomputes every status it finds.
#
# The column comes from inst/migrations/id_n_previous.R; everything here is a
# no-op on a database where that has not run. See
# inst/docs/design_note_nested_inventories.md for the reasoning.


# ============================================================
# Reading the link
# ============================================================

#' Does data_individuals have the id_n_previous column?
#'
#' @param con Database connection or pool to the main database.
#' @return Logical. \code{FALSE} when it cannot be established.
#' @keywords internal
.has_id_n_previous <- function(con) {
  if (is.null(con)) return(FALSE)
  tryCatch(
    "id_n_previous" %in% DBI::dbListFields(con, "data_individuals"),
    error = function(e) FALSE
  )
}


#' Vital statuses of a stem that is no longer standing in its plot
#'
#' Dead, supposed dead, or recruited in the enclosing plot. A stem with one of
#' these is not part of its plot at that census.
#'
#' @return Character vector.
#' @keywords internal
.left_plot_status <- function() c("dead", "presumed_dead", "graduated")


#' Run a function on a connection, checked out when a pool is given
#'
#' @param con Connection or pool.
#' @param f Function of one argument, the connection.
#' @return The value of \code{f}.
#' @keywords internal
.with_connection <- function(con, f) {
  if (!inherits(con, "Pool")) return(f(con))
  actual <- pool::poolCheckout(con)
  on.exit(pool::poolReturn(actual), add = TRUE)
  f(actual)
}


#' Earliest possible date of a partly known date
#'
#' @param year,month,day Integer vectors, \code{NA} where unknown.
#' @return Date vector, \code{NA} without a year or for an impossible date.
#' @keywords internal
.date_lower <- function(year, month, day) {
  month_known <- !is.na(month)
  day[!month_known] <- NA
  txt <- sprintf("%04d-%02d-%02d", as.integer(year),
                 ifelse(month_known, as.integer(month), 1L),
                 ifelse(is.na(day), 1L, as.integer(day)))
  txt[is.na(year)] <- NA
  as.Date(txt, format = "%Y-%m-%d")
}


#' Latest possible date of a partly known date
#'
#' @inheritParams .date_lower
#' @return Date vector, as \code{.date_lower()}.
#' @keywords internal
.date_upper <- function(year, month, day) {
  lower <- .date_lower(year, month, day)
  full <- !is.na(year) & !is.na(month) & !is.na(day)
  # The day before the first of the next month, or the last of the year
  next_year  <- ifelse(is.na(month) | month == 12, year + 1, year)
  next_month <- ifelse(is.na(month) | month == 12, 1, month + 1)
  upper <- .date_lower(next_year, next_month, rep(1L, length(year))) - 1
  upper[full] <- lower[full]
  upper
}


#' Stems recruited in the enclosing plot, and since when
#'
#' @param ids Integer vector of \code{id_n}.
#' @param con Database connection or pool to the main database.
#' @return Data frame with \code{id_n} (the old row), \code{id_n_new} and
#'   \code{graduation_date}, the earliest date of the first census at which the
#'   new row was measured (\code{NA} if it has none). No row without the column,
#'   or for a new row this account cannot read.
#' @keywords internal
.fetch_graduations <- function(ids, con) {

  empty <- data.frame(id_n = integer(0), id_n_new = integer(0),
                      graduation_date = as.Date(character(0)),
                      stringsAsFactors = FALSE)
  ids <- unique(as.integer(ids[!is.na(ids)]))
  if (length(ids) == 0 || !.has_id_n_previous(con)) return(empty)

  .with_connection(con, function(actual) {
    out <- DBI::dbGetQuery(actual, glue::glue_sql(
      "SELECT id_n_previous AS id_n, id_n AS id_n_new
         FROM data_individuals
        WHERE id_n_previous IN ({ids*})",
      ids = ids, .con = actual
    ))
    if (nrow(out) == 0) return(empty)

    out$id_n <- as.integer(out$id_n)
    out$id_n_new <- as.integer(out$id_n_new)
    out$graduation_date <- as.Date(NA)

    m <- tryCatch(DBI::dbGetQuery(actual, glue::glue_sql(
      "SELECT m.id_data_individuals AS id_n_new, sp.year, sp.month, sp.day
         FROM data_traits_measures m
         JOIN traitlist t ON t.id_trait = m.traitid
         JOIN data_liste_sub_plots sp ON sp.id_sub_plots = m.id_sub_plots
        WHERE t.trait = 'stem_diameter'
          AND m.traitvalue > 0
          AND m.id_data_individuals IN ({new_ids*})",
      new_ids = out$id_n_new, .con = actual
    )), error = function(e) {
      message("Note: could not date the recruitment of graduated stems (",
              conditionMessage(e), ").")
      NULL
    })
    if (!is.null(m) && nrow(m) > 0) {
      m$date <- .date_lower(m$year, m$month, m$day)
      m <- m[!is.na(m$date), , drop = FALSE]
      m <- m[order(m$date), , drop = FALSE]
      out$graduation_date <- m$date[match(out$id_n_new, m$id_n_new)]
    }
    out
  })
}


# ============================================================
# Deriving the status
# ============================================================

#' Apply the graduated status to a table of stem statuses
#'
#' From the first census after its last measurement, a stem with a row in the
#' enclosing plot is \code{"graduated"}, whatever the diameter rule made of its
#' absence. A census that ended before the recruitment is the exception: the
#' stem was only missed there, and is \code{"alive"}, unless it was explicitly
#' recorded dead, which is a contradiction left for a person to see.
#'
#' A census at which the stem was measured in its own plot is left alone.
#'
#' @param x Data frame, one row per stem and census, as built by
#'   [compute_stem_vital_status()]: \code{id_n}, \code{id_table_liste_plots},
#'   \code{census_name}, \code{census_rank}, \code{has_diam}, \code{eligible},
#'   \code{obs_dead}, \code{flag_dead}, \code{stem_vital_status},
#'   \code{evidence_source}.
#' @param graduations Data frame from \code{.fetch_graduations()}.
#' @param census_subplots Census records of the plots, with
#'   \code{id_table_liste_plots}, \code{census_name}, \code{census_year},
#'   \code{census_month}, \code{census_day}.
#' @return \code{x}, with \code{stem_vital_status} and \code{evidence_source}
#'   updated.
#' @keywords internal
.apply_graduation_status <- function(x, graduations, census_subplots) {

  if (nrow(x) == 0 || nrow(graduations) == 0) return(x)

  g <- match(x$id_n, graduations$id_n)

  measured_rank <- ifelse(x$has_diam %in% TRUE, x$census_rank, NA)
  last_rank <- stats::ave(
    as.numeric(measured_rank), x$id_n,
    FUN = function(r) if (all(is.na(r))) NA_real_ else max(r, na.rm = TRUE)
  )

  ends <- .date_upper(census_subplots$census_year, census_subplots$census_month,
                      census_subplots$census_day)
  end <- ends[match(paste(x$id_table_liste_plots, x$census_name, sep = "\r"),
                    paste(census_subplots$id_table_liste_plots,
                          census_subplots$census_name, sep = "\r"))]
  start <- graduations$graduation_date[g]

  after <- !is.na(g) & x$eligible %in% TRUE & !is.na(last_rank) &
    x$census_rank > last_rank
  before <- after & !is.na(end) & !is.na(start) & end < start
  graduated <- after & !before
  missed <- before & !(x$obs_dead %in% TRUE) & !(x$flag_dead %in% TRUE)

  note <- function(source, text) {
    source[is.na(source) | source == "none"] <- ""
    trimws(paste(source, text))
  }
  x$stem_vital_status[graduated] <- "graduated"
  x$evidence_source[graduated] <- note(
    x$evidence_source[graduated],
    sprintf("[graduated: id_n %d in the enclosing plot]",
            graduations$id_n_new[g[graduated]])
  )
  x$stem_vital_status[missed] <- "alive"
  x$evidence_source[missed] <- note(
    x$evidence_source[missed],
    sprintf("[corrected: recruited later in the enclosing plot, id_n %d]",
            graduations$id_n_new[g[missed]])
  )
  x
}


# ============================================================
# Recording the link: previous_smalltree_tag
# ============================================================

#' Fetch the plots nested in a set of plots
#'
#' @param plot_names Character vector of plot names.
#' @param con Connection or pool to the main database.
#' @return Data frame with \code{plot_name} and \code{child_plot}, one row per
#'   nested plot this account can read.
#' @keywords internal
.fetch_nested_plots <- function(plot_names, con) {

  empty <- data.frame(plot_name = character(0), child_plot = character(0),
                      stringsAsFactors = FALSE)
  plot_names <- unique(as.character(plot_names[!is.na(plot_names)]))
  if (length(plot_names) == 0 || !.has_plot_hierarchy(con)) return(empty)

  .with_connection(con, function(actual) {
    DBI::dbGetQuery(actual, glue::glue_sql(
      "SELECT p.plot_name, c.plot_name AS child_plot
         FROM data_liste_plots c
         JOIN data_liste_plots p ON p.id_liste_plots = c.id_parent_plot
        WHERE c.parent_relation = 'nested_subsample'
          AND p.plot_name IN ({plot_names*})",
      plot_names = plot_names, .con = actual
    ))
  })
}


#' Resolve previous_smalltree_tag to the row the stem had before
#'
#' The tag is looked up in the plots nested in the recruit's plot, never in the
#' recruit's own plot.
#'
#' @param recruits Data frame with \code{plot_name}, \code{tag} and
#'   \code{previous_smalltree_tag}.
#' @param con Connection or pool to the main database.
#' @return List with \code{links}, one row per recruit naming a tag -
#'   \code{row}, \code{plot_name}, \code{tag}, \code{previous_tag},
#'   \code{child_plot}, \code{previous_id}, \code{previous_idtax},
#'   \code{previous_status} and \code{status} (\code{"ok"}, \code{"no_child"},
#'   \code{"not_found"}, \code{"ambiguous"}, \code{"taken"} or
#'   \code{"repeated"}) - and \code{invalid}, the rows whose value is not a tag.
#' @keywords internal
.resolve_previous_stems <- function(recruits, con) {

  raw <- .normalize_tag(recruits$previous_smalltree_tag)
  invalid <- which(!is.na(raw) & is.na(.tag_numeric(raw)))
  rows <- setdiff(which(!is.na(raw)), invalid)
  n <- length(rows)

  links <- data.frame(
    row             = rows,
    plot_name       = as.character(recruits$plot_name)[rows],
    tag             = .normalize_tag(recruits$tag)[rows],
    previous_tag    = raw[rows],
    child_plot      = rep(NA_character_, n),
    previous_id     = rep(NA_integer_, n),
    previous_idtax  = rep(NA_integer_, n),
    previous_status = rep(NA_character_, n),
    status          = rep("no_child", n),
    stringsAsFactors = FALSE
  )
  if (n == 0) return(list(links = links, invalid = invalid))

  nested <- .fetch_nested_plots(links$plot_name, con)
  if (nrow(nested) == 0) return(list(links = links, invalid = invalid))

  inds <- .fetch_plot_individuals(unique(nested$child_plot), con,
                                  with_status = TRUE)
  key <- .individual_tag_key(inds)

  for (i in seq_len(n)) {
    children <- nested$child_plot[nested$plot_name == links$plot_name[i]]
    if (length(children) == 0) next
    hits <- which(inds$plot_name %in% children & key == links$previous_tag[i])
    if (length(hits) == 0) {
      links$status[i] <- "not_found"
    } else if (length(hits) > 1) {
      links$status[i] <- "ambiguous"
    } else {
      links$status[i] <- "ok"
      links$child_plot[i] <- inds$plot_name[hits]
      links$previous_id[i] <- as.integer(inds$id_n[hits])
      links$previous_idtax[i] <- as.integer(inds$idtax_n[hits])
      links$previous_status[i] <- as.character(inds$last_status[hits])
    }
  }

  # A stem moves up once: not if it already did, not twice in one file
  taken <- .fetch_graduations(links$previous_id, con)$id_n
  links$status[links$status == "ok" & links$previous_id %in% taken] <- "taken"
  same <- links$previous_id[links$status == "ok"]
  same <- same[duplicated(same)]
  links$status[links$status == "ok" & links$previous_id %in% same] <- "repeated"

  list(links = links, invalid = invalid)
}


#' Validate previous_smalltree_tag
#'
#' A link that does not resolve leaves the small tree to be counted as dead, so
#' it is an error. One that resolves to an unlikely stem is a warning.
#'
#' @param recruits Data frame of recruits.
#' @param features Data frame with \code{plot_name}, \code{tag} and, where
#'   recorded, \code{quadrat}, or \code{NULL}.
#' @param con Connection or pool to the main database.
#' @param con_taxa Connection or pool to the taxa database, or \code{NULL}.
#' @param i18n Translator object from shiny.i18n, or \code{NULL}.
#' @return List with \code{errors} and \code{warnings}.
#' @keywords internal
.validate_previous_stems <- function(recruits, features = NULL, con,
                                     con_taxa = NULL, i18n = NULL) {

  t <- function(x) if (!is.null(i18n)) i18n$t(x) else x

  errors <- list()
  warnings <- list()
  if (is.null(recruits) || !"previous_smalltree_tag" %in% names(recruits) ||
      all(is.na(.normalize_tag(recruits$previous_smalltree_tag)))) {
    return(list(errors = errors, warnings = warnings))
  }

  if (!.has_id_n_previous(con)) {
    return(list(errors = list(
      t("previous_smalltree_tag cannot be recorded: the database has no id_n_previous column yet. Apply inst/migrations/id_n_previous.R first.")
    ), warnings = warnings))
  }

  resolved <- .resolve_previous_stems(recruits, con)
  links <- resolved$links

  if (length(resolved$invalid) > 0) {
    errors <- c(errors, list(sprintf(
      t("previous_smalltree_tag is not a tag number in %d row(s) (e.g. %s)."),
      length(resolved$invalid),
      .shorten_list(as.character(recruits$previous_smalltree_tag)[resolved$invalid], 5)
    )))
  }

  name_link <- function(l) {
    sprintf("%s tag %s <- %s %s", l$plot_name, l$tag,
            ifelse(is.na(l$child_plot), "tag", paste(l$child_plot, "tag")),
            l$previous_tag)
  }
  with_status <- function(status) links[links$status == status, , drop = FALSE]
  refuse <- function(status, text) {
    l <- with_status(status)
    if (nrow(l) == 0) return(NULL)
    list(sprintf(t(text), nrow(l), .shorten_list(name_link(l))))
  }
  errors <- c(errors,
    refuse("no_child", "%d recruit(s) have a previous_smalltree_tag, but no plot nested in theirs can be read with this account: %s."),
    refuse("not_found", "%d recruit(s) name a small-tree tag that does not exist in the nested plot: %s."),
    refuse("ambiguous", "%d recruit(s) name a small-tree tag used by several stems: %s."),
    refuse("taken", "%d recruit(s) name a small tree already recruited earlier: %s."),
    refuse("repeated", "%d recruit(s) name the same small tree as another recruit: %s.")
  )

  ok <- with_status("ok")
  if (nrow(ok) == 0) return(list(errors = errors, warnings = warnings))

  dead <- ok$previous_status %in% c("dead", "presumed_dead")
  if (any(dead)) {
    warnings <- c(warnings, list(sprintf(
      t("REVIEW: %d recruit(s) name a small tree recorded as dead: %s."),
      sum(dead), .shorten_list(name_link(ok[dead, ]))
    )))
  }

  facts <- tryCatch(.fetch_main_stem_facts(ok$previous_id, con),
                    error = function(e) NULL)
  if (!is.null(facts) && !is.null(features) && "quadrat" %in% names(features)) {
    at <- match(paste(ok$plot_name, ok$tag),
                paste(features$plot_name, .normalize_tag(features$tag)))
    q_new <- .quadrat_root(as.character(features$quadrat)[at])
    q_old <- .quadrat_root(facts$quadrat[match(ok$previous_id, facts$id_n)])
    off <- !is.na(q_new) & !is.na(q_old) & q_new != q_old
    if (any(off)) {
      warnings <- c(warnings, list(sprintf(
        t("REVIEW: %d recruit(s) are not in the quadrat of the small tree they name: %s."),
        sum(off),
        .shorten_list(sprintf("%s (%s / %s)", name_link(ok[off, ]), q_new[off], q_old[off]))
      )))
    }
  }

  if ("idtax_n" %in% names(recruits)) {
    ident <- .fetch_stem_identification(ok$previous_id, ok$previous_idtax, con)
    if (!is.null(attr(ident, "error"))) {
      warnings <- c(warnings, list(sprintf(
        t("The specimens linked to the stems in the database could not be read, so identifications were compared without them: %s"),
        attr(ident, "error")
      )))
    }
    taxa <- .compare_main_stem_taxa(recruits$idtax_n[ok$row], ident$idtax,
                                    con_taxa)
    off <- taxa %in% "different"
    if (any(off)) {
      warnings <- c(warnings, list(sprintf(
        t("REVIEW: %d recruit(s) have another identification than the small tree they name: %s. Check the tag, then the identification."),
        sum(off), .shorten_list(name_link(ok[off, ]))
      )))
    }
  }

  warnings <- c(warnings, list(sprintf(
    t("previous_smalltree_tag links %d recruit(s) to the row they had as small trees; their multi-stem groups will follow."),
    nrow(ok)
  )))

  list(errors = errors, warnings = warnings)
}


#' First elements of a list of labels, and how many more there are
#'
#' @param x Character vector.
#' @param n Number of elements to show.
#' @return Single string.
#' @keywords internal
.shorten_list <- function(x, n = 10) {
  x <- unique(x)
  paste0(paste(utils::head(x, n), collapse = "; "),
         if (length(x) > n) sprintf(" ... (+%d)", length(x) - n) else "")
}


#' Work out the multi-stem groups after stems have graduated
#'
#' \code{stem_grouping} has one level and the main stem of a group is the one
#' in the enclosing plot. So when a stem graduates:
#' \itemize{
#'   \item if its group already points into the enclosing plot, the new row
#'     joins it;
#'   \item otherwise the group moves to the enclosing plot, under the main stem
#'     the file gives for the recruit, or the new row of the former main stem
#'     if it graduated, or else the first graduated stem.
#' }
#' The old row stays a member of the group: it is what the small-tree plot
#' recorded of that tree. A single-stem tree needs no group and gets none.
#'
#' @param grads Data frame with \code{old}, \code{new} (\code{id_n}) and
#'   \code{root}, the main stem of the old row's group (itself if it has none),
#'   in the order the recruits were given.
#' @param rows Data frame with \code{id_n}, \code{plot_id} and
#'   \code{stem_grouping} of every old row, new row, root, member of a root's
#'   group, and stem grouped under a new row.
#' @return Data frame with \code{id_n} and \code{stem_grouping}, the rows to
#'   change and their new value.
#' @keywords internal
.plan_regrouping <- function(grads, rows) {

  target <- stats::setNames(rows$stem_grouping, rows$id_n)
  get_group <- function(id) target[[as.character(id)]]
  plot_of <- function(id) rows$plot_id[match(id, rows$id_n)]

  for (root in unique(grads$root)) {
    g <- grads[grads$root == root, , drop = FALSE]
    members <- unique(c(root, rows$id_n[rows$stem_grouping %in% root]))
    members <- setdiff(members, g$new)
    given <- vapply(g$new, function(id) as.integer(get_group(id)), integer(1))

    main <- if (plot_of(root) %in% plot_of(g$new)) {
      root
    } else if (any(!is.na(given) & !given %in% g$new)) {
      given[!is.na(given) & !given %in% g$new][1]
    } else if (root %in% g$old) {
      g$new[match(root, g$old)]
    } else {
      c(g$new[is.na(given)], g$new)[1]
    }

    # One stem, alone in its group, and nothing else to move
    if (length(members) == 1 && nrow(g) == 1 && main != root) next

    # Stems the file grouped under a graduated stem that is not the main one
    followers <- rows$id_n[rows$stem_grouping %in% setdiff(g$new, main)]
    for (id in setdiff(c(members, g$new, followers), main)) {
      target[[as.character(id)]] <- main
    }
    if (main %in% g$new) target[[as.character(main)]] <- NA_integer_
  }

  out <- data.frame(id_n = rows$id_n,
                    stem_grouping = as.integer(target[as.character(rows$id_n)]))
  changed <- !mapply(identical, as.integer(rows$stem_grouping), out$stem_grouping)
  out[changed, , drop = FALSE]
}


#' Copy individuals to the audit table before changing them
#'
#' Literal values rather than \code{INSERT ... SELECT}: the shared columns of
#' the two tables are not all of the same type.
#'
#' @param ids Integer vector of \code{id_n}.
#' @param modif_type What is about to change.
#' @param con Database connection inside an open transaction.
#' @return Number of rows copied.
#' @keywords internal
.archive_individuals <- function(ids, modif_type, con) {

  if (length(ids) == 0) return(0L)
  audit <- DBI::dbListFields(con, "followup_updates_individuals")
  current <- DBI::dbGetQuery(con, sprintf(
    "SELECT * FROM data_individuals WHERE id_n IN (%s)",
    paste(as.integer(ids), collapse = ",")
  ))
  shared <- setdiff(intersect(names(current), audit),
                    c("date_modified", "modif_type"))
  snapshot <- current[, shared, drop = FALSE]
  snapshot$modif_type <- modif_type
  snapshot$date_modified <- format(Sys.Date(), "%Y-%m-%d")
  if ("data_modif_y" %in% audit) {
    snapshot$data_modif_y <- as.integer(format(Sys.Date(), "%Y"))
    snapshot$data_modif_m <- as.integer(format(Sys.Date(), "%m"))
    snapshot$data_modif_d <- as.integer(format(Sys.Date(), "%d"))
  }

  DBI::dbExecute(con, sprintf(
    "INSERT INTO followup_updates_individuals (%s) VALUES %s",
    paste(DBI::dbQuoteIdentifier(con, names(snapshot)), collapse = ", "),
    .sql_values_rows(snapshot)
  ))
  nrow(snapshot)
}


#' Record id_n_previous for the recruits of a census
#'
#' Runs inside the caller's transaction, after the recruits and their own
#' multi-stem grouping are written, and stops on anything it cannot record, so
#' that the whole import rolls back. A stem left unlinked would be counted as
#' dead in its small-tree plot and as new in the 1 ha plot.
#'
#' Regrouping changes rows of the nested plot too, so it needs write access to
#' it. Rows that existed before the import are archived first.
#'
#' @param recruits Data frame of recruits, in the order they were inserted.
#' @param new_individuals Result of [.insert_census_recruits()].
#' @param con Database connection inside the open transaction.
#' @return Number of stems linked.
#' @keywords internal
.apply_previous_stems <- function(recruits, new_individuals, con) {

  if (is.null(recruits) || !"previous_smalltree_tag" %in% names(recruits) ||
      all(is.na(.normalize_tag(recruits$previous_smalltree_tag)))) {
    return(0L)
  }
  if (!.has_id_n_previous(con)) {
    stop("The database has no id_n_previous column: apply inst/migrations/id_n_previous.R first.",
         call. = FALSE)
  }

  resolved <- .resolve_previous_stems(recruits, con)
  links <- resolved$links
  bad <- links$status != "ok"
  if (any(bad) || length(resolved$invalid) > 0) {
    stop(sprintf("previous_smalltree_tag could not be resolved for %d recruit(s).",
                 sum(bad) + length(resolved$invalid)), call. = FALSE)
  }

  update_one <- function(column, value, id) {
    n <- DBI::dbExecute(con, sprintf(
      "UPDATE data_individuals SET %s = %s WHERE id_n = %d", column,
      if (is.na(value)) "NULL" else as.character(as.integer(value)),
      as.integer(id)
    ))
    # Row-level security hides a row from an UPDATE without an error
    if (n != 1) {
      stop(sprintf("individual %d could not be changed with this account (%s). Write access to the nested plot is needed.",
                   as.integer(id), column), call. = FALSE)
    }
  }

  grads <- data.frame(
    old = links$previous_id,
    new = as.integer(new_individuals$id_individuals[links$row])
  )
  for (i in seq_len(nrow(grads))) {
    update_one("id_n_previous", grads$old[i], grads$new[i])
  }

  # ---- multi-stem groups ----
  fetch <- function(where, ids) {
    DBI::dbGetQuery(con, sprintf(
      "SELECT id_n, id_table_liste_plots_n AS plot_id, stem_grouping
         FROM data_individuals WHERE %s IN (%s)",
      where, paste(unique(as.integer(ids)), collapse = ",")
    ))
  }
  old_rows <- fetch("id_n", grads$old)
  root <- old_rows$stem_grouping[match(grads$old, old_rows$id_n)]
  grads$root <- as.integer(ifelse(is.na(root), grads$old, root))

  rows <- rbind(old_rows,
                fetch("id_n", grads$new), fetch("id_n", grads$root),
                fetch("stem_grouping", grads$root),
                fetch("stem_grouping", grads$new))
  rows <- rows[!duplicated(rows$id_n), , drop = FALSE]
  rows$id_n <- as.integer(rows$id_n)
  rows$stem_grouping <- as.integer(rows$stem_grouping)

  missing_root <- setdiff(grads$root, rows$id_n)
  if (length(missing_root) > 0) {
    stop(sprintf("the main stem(s) %s of the recruits cannot be read with this account.",
                 paste(missing_root, collapse = ", ")), call. = FALSE)
  }

  plan <- .plan_regrouping(grads, rows)
  if (nrow(plan) > 0) {
    existing <- setdiff(plan$id_n, as.integer(new_individuals$id_individuals))
    .archive_individuals(existing, "stem_grouping", con)
    for (i in seq_len(nrow(plan))) {
      update_one("stem_grouping", plan$stem_grouping[i], plan$id_n[i])
    }
  }

  nrow(grads)
}


# ============================================================
# Consistency
# ============================================================

#' Check the links between stems of nested plots
#'
#' @description
#' \code{data_individuals} holds two pointers to another individual:
#' \code{stem_grouping}, the main stem of the same tree, and
#' \code{id_n_previous}, the row the same stem had in a nested plot. What makes
#' them right spans several rows, so no constraint can check it. Read-only.
#'
#' Checks performed:
#' \describe{
#'   \item{`dangling_group`}{`stem_grouping` names an individual that does not
#'     exist, or that this account cannot read.}
#'   \item{`chained_group`}{`stem_grouping` names a stem that is itself
#'     grouped under another: the group is split in two.}
#'   \item{`foreign_group`}{The main stem is neither in the same plot nor in the
#'     plot this one is nested in.}
#'   \item{`previous_not_nested`}{`id_n_previous` names a stem of a plot that is
#'     not nested in the plot of the stem. Skipped where the column does not
#'     exist.}
#'   \item{`measured_after_graduation`}{A graduated stem has a diameter in its
#'     own plot in a year after the one it was first measured in the enclosing
#'     plot. Usually a mistaken link.}
#' }
#'
#' A main stem grouped under itself is not an issue: older data mark the main
#' stem of a group that way, newer data leave its `stem_grouping` empty.
#'
#' @param con Database connection or pool to the main database. If NULL,
#'   connects with [call.mydb()].
#' @param plot_names Optional character vector: only check stems of these
#'   plots.
#' @param limit Integer. Maximum rows returned per issue type. Default 100.
#'
#' @return `NULL` if everything is consistent, otherwise a named list of data
#'   frames, one per issue type found.
#'
#' @examples
#' \dontrun{
#' con <- call.mydb()
#' check_nested_stem_links(con, plot_names = "mbalmayo001_smalltree")
#' }
#'
#' @seealso [check_plot_hierarchy_consistency()] for the links between plots.
#' @export
check_nested_stem_links <- function(con = NULL, plot_names = NULL, limit = 100) {

  if (is.null(con)) con <- call.mydb()
  limit <- max(1L, as.integer(limit))
  hierarchy <- .has_plot_hierarchy(con)
  previous  <- .has_id_n_previous(con)

  issues <- .with_connection(con, function(actual) {

    scope <- if (is.null(plot_names)) {
      ""
    } else {
      sprintf("AND p.plot_name IN (%s)", paste(
        DBI::dbQuoteString(actual, as.character(plot_names)), collapse = ", "))
    }
    run <- function(where, joins = "", columns = "i.stem_grouping") {
      DBI::dbGetQuery(actual, sprintf(
        "SELECT i.id_n, p.plot_name, i.tag, %s
           FROM data_individuals i
           JOIN data_liste_plots p ON p.id_liste_plots = i.id_table_liste_plots_n
           %s
          WHERE %s %s
          ORDER BY i.id_n
          LIMIT %d", columns, joins, where, scope, limit))
    }
    main <- "LEFT JOIN data_individuals m ON m.id_n = i.stem_grouping"
    # NULL-safe: a plot without a parent has NULL on both columns
    nested_in <- if (hierarchy) {
      "AND (p.id_parent_plot IS NULL
            OR p.parent_relation <> 'nested_subsample'
            OR p.id_parent_plot <> m.id_table_liste_plots_n)"
    } else ""

    out <- list(
      dangling_group = run("i.stem_grouping IS NOT NULL AND m.id_n IS NULL", main),
      chained_group  = run(
        # A stem under itself marks a main stem, it does not chain
        "m.stem_grouping <> m.id_n AND i.stem_grouping <> i.id_n", main,
        "i.stem_grouping, m.stem_grouping AS main_grouped_under"),
      foreign_group  = run(
        paste("m.id_table_liste_plots_n <> i.id_table_liste_plots_n", nested_in), main,
        "i.stem_grouping, m.id_table_liste_plots_n AS main_plot_id")
    )

    if (previous && hierarchy) {
      out$previous_not_nested <- run(
        "(q.id_parent_plot IS NULL
          OR q.parent_relation <> 'nested_subsample'
          OR q.id_parent_plot <> i.id_table_liste_plots_n)",
        "JOIN data_individuals o ON o.id_n = i.id_n_previous
         JOIN data_liste_plots q ON q.id_liste_plots = o.id_table_liste_plots_n",
        "i.id_n_previous, q.plot_name AS previous_plot")
    }
    if (previous) {
      year_of <- function(agg, id) sprintf(
        "(SELECT %s(sp.year) FROM data_traits_measures m2
            JOIN traitlist t ON t.id_trait = m2.traitid
            JOIN data_liste_sub_plots sp ON sp.id_sub_plots = m2.id_sub_plots
           WHERE t.trait = 'stem_diameter' AND m2.traitvalue > 0
             AND m2.id_data_individuals = %s)", agg, id)
      out$measured_after_graduation <- run(
        sprintf("i.id_n_previous IS NOT NULL AND %s > %s",
                year_of("MAX", "i.id_n_previous"), year_of("MIN", "i.id_n")),
        columns = "i.id_n_previous")
    }
    out
  })

  issues <- Filter(function(x) nrow(x) > 0, issues)
  if (length(issues) == 0) {
    cli::cli_alert_success("Links between stems are consistent")
    return(NULL)
  }
  for (nm in names(issues)) {
    n <- nrow(issues[[nm]])
    cli::cli_alert_warning("{nm}: {n} stem{?s}{if (n == limit) ' (limit reached)' else ''}")
  }
  issues
}
