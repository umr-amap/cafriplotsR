# Small stems that belong to a tree of the parent plot
#
# A small-tree plot (stems 2 <= D < 10 cm in a few quadrats of a 1 ha plot) is
# a plot of its own, linked to the 1 ha plot as a `nested_subsample`. Some of
# its stems are secondary stems of a tree whose main stem is >= 10 cm and is
# therefore tagged in the 1 ha plot, not in the small-tree plot.
#
# `multi_tiges_id` cannot say so: it names a tag of the stem's own plot, and
# both plots number their tags from 1. `main_stem_parent_tag` is a second
# staging column, always read as a tag of the PARENT plot. Neither is what is
# stored in the end: the import resolves both to `stem_grouping`, the id_n of
# the main stem, which may sit in another plot.
#
# See inst/docs/design_note_nested_inventories.md for the reasoning.


#' Read the tag of the 1 ha main stem out of a field comment
#'
#' The small-tree form has no field for it, so teams write
#' \code{"Tige principale : 258"} in the comment. Only a comment that is
#' nothing but that phrase and a tag is read: \code{"Tige tag 166"} names a
#' small-tree tag and \code{"Tige principale encore a recruter faisant 11"} a
#' diameter, and neither may become a link.
#'
#' @param comment Character vector of comments.
#' @return Character vector of normalised tags, \code{NA} where none is stated.
#' @keywords internal
.extract_main_stem_tag <- function(comment) {
  x <- trimws(as.character(comment))
  pattern <- paste0("^tige\\s+principale\\s*:?\\s*(?:tag\\s*:?\\s*)?",
                    "([0-9]+(?:[.][0-9]+)?)\\s*[.]?$")
  hit <- !is.na(x) & grepl(pattern, x, ignore.case = TRUE, perl = TRUE)
  out <- rep(NA_character_, length(x))
  out[hit] <- sub(pattern, "\\1", x[hit], ignore.case = TRUE, perl = TRUE)
  .normalize_tag(out)
}


#' Spread the 1 ha main stem over the whole multi-stem group
#'
#' \code{stem_grouping} has one level. When a small stem is the leader of a
#' group and is itself secondary to a tree of the parent plot, every stem of
#' its group must point at that tree, not at the leader. The same holds when
#' the tag is written on any other member: the group is one tree.
#'
#' Nothing is spread when two members name different trees (a conflict), or
#' when the leader's tag is used by several rows, because then the group is
#' not known.
#'
#' @param data Data frame with \code{plot_name}, \code{tag},
#'   \code{main_stem_parent_tag} and optionally \code{multi_tiges_id}.
#' @return List with \code{tag} (the parent-plot tag that applies to each row,
#'   or \code{NA}), \code{inherited} (logical), \code{invalid} (rows whose
#'   value is not a tag number), \code{conflict} and \code{ambiguous} (group
#'   labels).
#' @keywords internal
.expand_main_stem_tags <- function(data) {

  n <- nrow(data)
  raw <- if ("main_stem_parent_tag" %in% names(data)) {
    .normalize_tag(data$main_stem_parent_tag)
  } else {
    rep(NA_character_, n)
  }
  invalid <- which(!is.na(raw) & is.na(.tag_numeric(raw)))
  own <- raw
  own[invalid] <- NA_character_

  out <- list(tag = own, inherited = rep(FALSE, n), invalid = invalid,
              conflict = character(0), ambiguous = character(0))

  if (all(is.na(own)) || !"multi_tiges_id" %in% names(data)) return(out)

  plot <- as.character(data$plot_name)
  tag  <- .normalize_tag(data$tag)
  lead <- .normalize_tag(data$multi_tiges_id)
  lead[is.na(.tag_numeric(lead))] <- NA_character_

  root  <- ifelse(is.na(lead), tag, lead)
  known <- !is.na(plot) & !is.na(root)
  key   <- ifelse(known, paste(plot, root, sep = "\r"), NA_character_)

  # Only groups with a secondary stem and at least one tag to spread
  groups <- intersect(unique(key[known & !is.na(lead)]),
                      unique(key[known & !is.na(own)]))

  for (g in groups) {
    rows <- which(key == g)
    tags <- unique(own[rows][!is.na(own[rows])])
    label <- paste0("group of tag ", root[rows[1]], " in '", plot[rows[1]], "'")
    if (length(tags) > 1) {
      out$conflict <- c(out$conflict, label)
    } else if (sum(is.na(lead[rows])) > 1) {
      out$ambiguous <- c(out$ambiguous, label)
    } else {
      fill <- rows[is.na(own[rows])]
      out$tag[fill] <- tags
      out$inherited[fill] <- TRUE
    }
  }
  out
}


#' Fetch the plot each plot is nested in
#'
#' @param plot_names Character vector of plot names.
#' @param con Connection or pool to the main database.
#' @return Data frame with \code{plot_name}, \code{id_parent_plot},
#'   \code{parent_plot} and \code{parent_relation}. \code{parent_plot} is
#'   \code{NA} with \code{id_parent_plot} set when row-level security hides the
#'   parent from this account.
#' @keywords internal
.fetch_parent_plots <- function(plot_names, con) {

  is_pool <- inherits(con, "Pool")
  actual <- if (is_pool) pool::poolCheckout(con) else con
  on.exit(if (is_pool) pool::poolReturn(actual), add = TRUE)

  plot_names <- unique(as.character(plot_names[!is.na(plot_names)]))

  DBI::dbGetQuery(actual, glue::glue_sql(
    "SELECT c.plot_name, c.id_parent_plot, c.parent_relation,
            p.plot_name AS parent_plot
       FROM data_liste_plots c
       LEFT JOIN data_liste_plots p ON p.id_liste_plots = c.id_parent_plot
      WHERE c.plot_name IN ({plot_names*})",
    plot_names = plot_names, .con = actual
  ))
}


#' Resolve main_stem_parent_tag to the id_n of the 1 ha main stem
#'
#' The tag is looked up in the parent plot only. If the stem it names is itself
#' secondary there, the link goes to the main stem of that group, so
#' \code{stem_grouping} never chains.
#'
#' @param data Individuals data frame (\code{plot_name}, \code{tag},
#'   \code{main_stem_parent_tag}, optionally \code{multi_tiges_id}).
#' @param con Connection or pool to the main database.
#' @return List with \code{links}, one row per stem to link - \code{row},
#'   \code{plot_name}, \code{tag}, \code{main_tag}, \code{inherited},
#'   \code{parent_plot}, \code{named_id} (the stem the tag names),
#'   \code{main_id} (the stem to point at), \code{main_idtax} and
#'   \code{status} (\code{"ok"}, \code{"no_parent"}, \code{"no_access"},
#'   \code{"not_found"} or \code{"ambiguous"}) - and \code{expanded}, the
#'   result of \code{.expand_main_stem_tags()}.
#' @keywords internal
.resolve_main_stems <- function(data, con) {

  expanded <- .expand_main_stem_tags(data)
  rows <- which(!is.na(expanded$tag) & !is.na(data$plot_name))
  n <- length(rows)

  links <- data.frame(
    row         = rows,
    plot_name   = as.character(data$plot_name)[rows],
    tag         = .normalize_tag(data$tag)[rows],
    main_tag    = expanded$tag[rows],
    inherited   = expanded$inherited[rows],
    parent_plot = rep(NA_character_, n),
    named_id    = rep(NA_integer_, n),
    main_id     = rep(NA_integer_, n),
    main_idtax  = rep(NA_integer_, n),
    status      = rep("no_parent", n),
    stringsAsFactors = FALSE
  )
  if (n == 0) return(list(links = links, expanded = expanded))

  parents <- .fetch_parent_plots(links$plot_name, con)
  p <- match(links$plot_name, parents$plot_name)
  nested <- !is.na(p) & !is.na(parents$id_parent_plot[p]) &
    parents$parent_relation[p] %in% "nested_subsample"
  links$parent_plot[nested] <- as.character(parents$parent_plot[p[nested]])
  links$status[nested & is.na(links$parent_plot)] <- "no_access"

  todo <- which(!is.na(links$parent_plot))
  if (length(todo) == 0) return(list(links = links, expanded = expanded))

  inds <- .fetch_plot_individuals(unique(links$parent_plot[todo]), con,
                                  with_status = FALSE)
  # A parent plot the account sees, but whose stems it does not
  hidden <- todo[!links$parent_plot[todo] %in% inds$plot_name]
  links$status[hidden] <- "no_access"

  db_key <- paste(inds$plot_name, .individual_tag_key(inds), sep = "\r")
  key <- paste(links$parent_plot, links$main_tag, sep = "\r")
  for (i in setdiff(todo, hidden)) {
    hits <- which(db_key == key[i])
    if (length(hits) == 0) {
      links$status[i] <- "not_found"
    } else if (length(hits) > 1) {
      links$status[i] <- "ambiguous"
    } else {
      links$named_id[i] <- as.integer(inds$id_n[hits])
      main <- as.integer(inds$stem_grouping[hits])
      links$main_id[i] <- if (is.na(main)) links$named_id[i] else main
      links$main_idtax[i] <- as.integer(inds$idtax_n[hits])
      links$status[i] <- "ok"
    }
  }
  list(links = links, expanded = expanded)
}


#' Latest quadrat, diameter and status of a set of stems
#'
#' @param id_n Integer vector of individual ids.
#' @param con Connection or pool to the main database.
#' @return Data frame with \code{id_n}, \code{quadrat}, \code{stem_diameter}
#'   and \code{stem_status}, one row per id, \code{NA} where not recorded.
#' @keywords internal
.fetch_main_stem_facts <- function(id_n, con) {

  id_n <- unique(as.integer(id_n[!is.na(id_n)]))
  n <- length(id_n)
  out <- data.frame(id_n = id_n,
                    quadrat = rep(NA_character_, n),
                    stem_diameter = rep(NA_real_, n),
                    stem_status = rep(NA_character_, n),
                    stringsAsFactors = FALSE)
  if (n == 0) return(out)

  is_pool <- inherits(con, "Pool")
  actual <- if (is_pool) pool::poolCheckout(con) else con
  on.exit(if (is_pool) pool::poolReturn(actual), add = TRUE)

  m <- DBI::dbGetQuery(actual, glue::glue_sql(
    "SELECT m.id_trait_measures, m.id_data_individuals AS id_n, t.trait,
            m.traitvalue, m.traitvalue_char, sp.year, sp.month
       FROM data_traits_measures m
       JOIN traitlist t ON t.id_trait = m.traitid
       LEFT JOIN data_liste_sub_plots sp ON sp.id_sub_plots = m.id_sub_plots
      WHERE t.trait IN ('quadrat', 'stem_diameter', 'stem_status')
        AND m.id_data_individuals IN ({ids*})",
    ids = id_n, .con = actual
  ))
  if (nrow(m) == 0) return(out)

  m$trait <- trimws(m$trait)
  m$traitvalue_char <- trimws(as.character(m$traitvalue_char))
  # The date is on the census subplot; a measure without one sorts first
  m <- m[order(!is.na(m$year), m$year, !is.na(m$month), m$month,
               m$id_trait_measures), , drop = FALSE]

  latest <- function(trait, col) {
    x <- m[m$trait == trait & !is.na(m[[col]]), , drop = FALSE]
    x <- x[!duplicated(x$id_n, fromLast = TRUE), , drop = FALSE]
    x[[col]][match(id_n, x$id_n)]
  }
  out$quadrat       <- latest("quadrat", "traitvalue_char")
  out$stem_diameter <- as.numeric(latest("stem_diameter", "traitvalue"))
  out$stem_status   <- latest("stem_status", "traitvalue_char")
  out
}


#' Identification an extraction uses for a set of stems
#'
#' The one of the linked specimen when there is one, else the stem's own
#' \code{idtax_n}: the rule of \code{merge_individuals_taxa()}, which also
#' orders the links of a stem by priority, then date of determination. Synonyms
#' are left to the caller.
#'
#' Not to be called inside a transaction: a table this account cannot read
#' would abort it.
#'
#' @param id_n Integer vector of individual ids, \code{NA} allowed.
#' @param idtax_n Their \code{data_individuals.idtax_n}.
#' @param con Connection or pool to the main database.
#' @return Data frame, one row per element of \code{id_n}: \code{idtax} and
#'   \code{source}, the number of the specimen it comes from (\code{"tree"} for
#'   the stem's own). Attribute \code{error}, the reason why the specimens could
#'   not be read, or \code{NULL}.
#' @keywords internal
.fetch_stem_identification <- function(id_n, idtax_n, con) {

  id_n <- as.integer(id_n)
  out <- data.frame(idtax = as.integer(idtax_n),
                    source = ifelse(is.na(id_n), NA_character_, "tree"),
                    stringsAsFactors = FALSE)
  ids <- unique(id_n[!is.na(id_n)])
  if (length(ids) == 0) return(out)

  is_pool <- inherits(con, "Pool")
  actual <- if (is_pool) pool::poolCheckout(con) else con
  on.exit(if (is_pool) pool::poolReturn(actual), add = TRUE)

  links <- tryCatch(
    DBI::dbGetQuery(actual, glue::glue_sql(
      "SELECT ls.id_n, ls.id_specimen, ls.id_linktype, s.idtax_n, s.colnbr,
              s.suffix, s.dety, s.detm, s.detd, cn.colnam
         FROM data_link_specimens ls
         LEFT JOIN specimens s ON s.id_specimen = ls.id_specimen
         LEFT JOIN table_colnam cn ON cn.id_table_colnam = s.id_colnam
        WHERE ls.id_n IN ({ids*})",
      ids = ids, .con = actual
    )),
    error = function(e) e
  )
  if (inherits(links, "error")) {
    out$source[!is.na(id_n)] <- "tree (specimen not checked)"
    attr(out, "error") <- conditionMessage(links)
    return(out)
  }
  if (nrow(links) == 0) return(out)

  # Without the table every link has the same priority
  types <- tryCatch(
    DBI::dbGetQuery(actual, "SELECT id_linktype, priority FROM linktypelist"),
    error = function(e) data.frame(id_linktype = integer(0), priority = integer(0))
  )
  or <- function(x, default) {
    x <- suppressWarnings(as.numeric(x))
    ifelse(is.na(x), default, x)
  }
  priority <- or(types$priority[match(links$id_linktype, types$id_linktype)], 0)
  links <- links[order(-priority, -or(links$dety, 1900), -or(links$detm, 1),
                       -or(links$detd, 1)), , drop = FALSE]
  links <- links[!duplicated(links$id_n), , drop = FALSE]

  l <- links[match(id_n, links$id_n), , drop = FALSE]
  by_specimen <- !is.na(l$idtax_n)
  out$idtax[by_specimen] <- as.integer(l$idtax_n[by_specimen])
  label <- function(x) ifelse(is.na(x), "", trimws(as.character(x)))
  out$source[by_specimen] <- trimws(gsub("\\s+", " ", paste(
    "specimen", label(l$colnam), label(l$colnbr), label(l$suffix)
  )))[by_specimen]
  out
}


#' The 20 x 20 m quadrat in a quadrat label
#'
#' A small tree is located to its 10 x 10 m sub-quadrat (\code{"20_20_A"}), a
#' 1 ha stem to its quadrat (\code{"20_20"}); only the first part is shared.
#'
#' @param x Character vector of quadrat labels.
#' @return \code{"X_Y"}, or \code{NA} where the label has another form.
#' @keywords internal
.quadrat_root <- function(x) {
  x <- trimws(as.character(x))
  pattern <- "^([0-9]+_[0-9]+)(_[A-Za-z])?$"
  ifelse(!is.na(x) & grepl(pattern, x), sub(pattern, "\\1", x), NA_character_)
}


#' Compare the identification of linked stems with that of their main stem
#'
#' Synonyms are resolved first. A difference is \code{"compatible"} when one
#' side is determined no further than the family, or when both accepted names
#' share a genus and at least one is not determined below it. Two different
#' species are \code{"different"} even within a genus.
#'
#' @param child,main Vectors of \code{idtax_n}.
#' @param con_taxa Connection or pool to the taxa database, or \code{NULL} to
#'   compare the raw ids.
#' @return Character vector: \code{"same"}, \code{"compatible"},
#'   \code{"different"}, or \code{NA} where either id is missing.
#' @keywords internal
.compare_main_stem_taxa <- function(child, main, con_taxa = NULL) {

  child <- suppressWarnings(as.integer(child))
  main  <- suppressWarnings(as.integer(main))
  out <- rep(NA_character_, length(child))
  both <- !is.na(child) & !is.na(main)
  if (!any(both)) return(out)

  map <- .fetch_accepted_idtax(c(child[both], main[both]), con_taxa)
  child <- .resolve_idtax(child, map)
  main  <- .resolve_idtax(main, map)
  out[both] <- ifelse(child[both] == main[both], "same", "different")

  differs <- which(out %in% "different")
  if (length(differs) == 0) return(out)

  taxa <- .fetch_taxon_names(c(child[differs], main[differs]), con_taxa)
  if (nrow(taxa) == 0) return(out)

  a <- taxa[match(child[differs], taxa$idtax_n), ]
  b <- taxa[match(main[differs], taxa$idtax_n), ]
  level_a <- trimws(tolower(a$tax_level))
  level_b <- trimws(tolower(b$tax_level))
  fine <- c("genus", "species", "infraspecific")
  genus <- function(x) sub("\\s.*$", "", x)

  # An unknown level is not evidence of anything: the difference stands
  coarse <- (!is.na(level_a) & !level_a %in% fine) |
    (!is.na(level_b) & !level_b %in% fine)
  same_genus <- level_a %in% fine & level_b %in% fine &
    (level_a == "genus" | level_b == "genus") &
    genus(a$taxon_name) == genus(b$taxon_name)

  out[differs[coarse | same_genus]] <- "compatible"
  out
}


#' Quadrat of the stems to link, from the features to import
#'
#' @param data Individuals data frame.
#' @param features Features data frame or \code{NULL}.
#' @param links \code{links} of \code{.resolve_main_stems()}.
#' @return Character vector, one quadrat per row of \code{links}.
#' @keywords internal
.link_quadrats <- function(data, features, links) {
  if (is.null(features) || !"quadrat" %in% names(features)) {
    return(rep(NA_character_, nrow(links)))
  }
  at <- if (".row_idx" %in% names(features) && ".row_idx" %in% names(data)) {
    match(data$.row_idx[links$row], features$.row_idx)
  } else if (all(c("plot_name", "tag") %in% names(features))) {
    match(paste(links$plot_name, links$tag),
          paste(features$plot_name, .normalize_tag(features$tag)))
  } else {
    rep(NA_integer_, nrow(links))
  }
  as.character(features$quadrat)[at]
}


#' Validate main_stem_parent_tag
#'
#' A link that cannot be resolved would be silently missing after the import,
#' so it is an error. One that resolves to an unlikely stem is a warning: a
#' mistyped tag usually names an existing stem, and only the field data can
#' tell. The quadrat is the stronger test, as it does not depend on the
#' identification, which can differ between two teams.
#'
#' @param data Individuals data frame.
#' @param features Features data frame or \code{NULL}; its \code{quadrat}
#'   column is compared with the quadrat of the main stem.
#' @param con Connection or pool to the main database.
#' @param con_taxa Connection or pool to the taxa database, or \code{NULL}.
#' @param dbh_min Diameter (cm) from which a stem belongs to the parent plot.
#' @param i18n Translator object from shiny.i18n, or \code{NULL} to leave the
#'   messages in English.
#' @return List with \code{errors}, \code{warnings} and \code{links}, the
#'   complete table behind them (\code{.main_stem_link_table()}), or
#'   \code{NULL} when no stem is linked.
#' @keywords internal
.validate_main_stem_parent <- function(data, features = NULL, con,
                                       con_taxa = NULL, dbh_min = 10,
                                       i18n = NULL) {

  t <- function(x) if (!is.null(i18n)) i18n$t(x) else x

  errors <- list()
  warnings <- list()
  if (!all(c("plot_name", "tag", "main_stem_parent_tag") %in% names(data))) {
    return(list(errors = errors, warnings = warnings))
  }

  resolved <- .resolve_main_stems(data, con)
  links <- resolved$links
  expanded <- resolved$expanded

  shorten <- .shorten_list
  name_link <- function(l) {
    sprintf("%s tag %s -> %s tag %s", l$plot_name, l$tag, l$parent_plot,
            l$main_tag)
  }

  if (length(expanded$invalid) > 0) {
    errors <- c(errors, list(sprintf(
      t("main_stem_parent_tag is not a tag number in %d row(s) (e.g. %s). It must hold the tag of the main stem in the parent plot."),
      length(expanded$invalid),
      shorten(as.character(data$main_stem_parent_tag)[expanded$invalid], 5)
    )))
  }
  if (length(expanded$conflict) > 0) {
    errors <- c(errors, list(sprintf(
      t("Stems of one multi-stem group name different main stems in the parent plot: %s."),
      shorten(expanded$conflict)
    )))
  }
  if (length(expanded$ambiguous) > 0) {
    warnings <- c(warnings, list(sprintf(
      t("main_stem_parent_tag was not passed on to the other stems of a group whose main tag is used by several rows: %s."),
      shorten(expanded$ambiguous)
    )))
  }
  if (nrow(links) == 0) return(list(errors = errors, warnings = warnings))

  # ---- links that do not resolve ----
  with_status <- function(status) links[links$status == status, , drop = FALSE]

  l <- with_status("no_parent")
  if (nrow(l) > 0) {
    errors <- c(errors, list(sprintf(
      t("main_stem_parent_tag is filled for plot(s) not linked to a parent plot as 'nested_subsample': %s. Set the parent plot first (launch_data_update_app())."),
      shorten(l$plot_name)
    )))
  }
  l <- with_status("no_access")
  if (nrow(l) > 0) {
    errors <- c(errors, list(sprintf(
      t("The parent plot of %s has no stem this account can read, so main_stem_parent_tag cannot be resolved. Ask for access to the parent plot, or check that its stems are imported."),
      shorten(l$plot_name)
    )))
  }
  l <- with_status("not_found")
  if (nrow(l) > 0) {
    errors <- c(errors, list(sprintf(
      t("%d stem(s) name a main stem that does not exist in the parent plot: %s."),
      nrow(l), shorten(name_link(l))
    )))
  }
  l <- with_status("ambiguous")
  if (nrow(l) > 0) {
    errors <- c(errors, list(sprintf(
      t("%d stem(s) name a tag used by several stems of the parent plot: %s."),
      nrow(l), shorten(name_link(l))
    )))
  }

  ok <- with_status("ok")
  child_quadrat <- .link_quadrats(data, features, links)
  no_facts <- data.frame(quadrat = rep(NA_character_, nrow(links)),
                         stem_diameter = NA_real_,
                         stem_status = NA_character_,
                         stringsAsFactors = FALSE)
  if (nrow(ok) == 0) {
    return(list(
      errors = errors, warnings = warnings,
      links = .main_stem_link_table(data, links, child_quadrat, no_facts,
                                    rep(NA_character_, nrow(links)), dbh_min,
                                    con_taxa)
    ))
  }
  is_ok <- links$status == "ok"
  ok_quadrat <- child_quadrat[is_ok]

  # ---- links that resolve to an unlikely stem ----
  facts <- tryCatch(.fetch_main_stem_facts(ok$named_id, con), error = function(e) {
    warnings <<- c(warnings, list(sprintf(
      t("Could not check the quadrat, diameter and status of the main stems: %s"),
      conditionMessage(e)
    )))
    NULL
  })
  if (!is.null(facts)) {
    f <- facts[match(ok$named_id, facts$id_n), , drop = FALSE]

    q_child <- .quadrat_root(ok_quadrat)
    q_main  <- .quadrat_root(f$quadrat)

    off <- !is.na(q_child) & !is.na(q_main) & q_child != q_main
    if (any(off)) {
      warnings <- c(warnings, list(sprintf(
        t("REVIEW: %d stem(s) are not in the quadrat of their main stem: %s."),
        sum(off),
        shorten(sprintf("%s (%s / %s)", name_link(ok[off, ]),
                        ok_quadrat[off], f$quadrat[off]))
      )))
    }
    unchecked <- is.na(q_child) | is.na(q_main)
    if (any(unchecked)) {
      warnings <- c(warnings, list(sprintf(
        t("The quadrat could not be compared for %d of %d link(s) to a main stem, because one of the two is not recorded."),
        sum(unchecked), nrow(ok)
      )))
    }

    thin <- !is.na(f$stem_diameter) & f$stem_diameter < dbh_min
    if (any(thin)) {
      warnings <- c(warnings, list(sprintf(
        t("REVIEW: %d stem(s) have a main stem below %s cm at its last measurement: %s."),
        sum(thin), dbh_min,
        shorten(sprintf("%s (%s cm)", name_link(ok[thin, ]), f$stem_diameter[thin]))
      )))
    }
    dead <- f$stem_status %in% c("dead", "presumed_dead")
    if (any(dead)) {
      warnings <- c(warnings, list(sprintf(
        t("REVIEW: %d stem(s) have a main stem recorded as dead: %s."),
        sum(dead),
        shorten(sprintf("%s (%s)", name_link(ok[dead, ]), f$stem_status[dead]))
      )))
    }
  }

  taxa <- rep(NA_character_, nrow(ok))
  if ("idtax_n" %in% names(data)) {
    ident <- .fetch_stem_identification(ok$named_id, ok$main_idtax, con)
    ok$main_idtax <- ident$idtax
    links$main_idtax[is_ok] <- ident$idtax
    links$main_source <- NA_character_
    links$main_source[is_ok] <- ident$source
    if (!is.null(attr(ident, "error"))) {
      warnings <- c(warnings, list(sprintf(
        t("The specimens linked to the stems in the database could not be read, so identifications were compared without them: %s"),
        attr(ident, "error")
      )))
    }
    taxa <- .compare_main_stem_taxa(data$idtax_n[ok$row], ok$main_idtax, con_taxa)
    off <- taxa %in% "different"
    if (any(off)) {
      warnings <- c(warnings, list(sprintf(
        t("REVIEW: %d stem(s) have another identification than their main stem: %s. Check the tag, then the identification."),
        sum(off), shorten(name_link(ok[off, ]))
      )))
    }
    near <- taxa %in% "compatible"
    if (any(near)) {
      warnings <- c(warnings, list(sprintf(
        t("%d stem(s) and their main stem are not identified to the same level, without contradiction: %s."),
        sum(near), shorten(name_link(ok[near, ]))
      )))
    }
  }

  redirected <- ok$main_id != ok$named_id
  if (any(redirected)) {
    warnings <- c(warnings, list(sprintf(
      t("%d stem(s) name a secondary stem of the parent plot; they will be grouped under the main stem of that tree: %s."),
      sum(redirected), shorten(name_link(ok[redirected, ]))
    )))
  }

  warnings <- c(warnings, list(sprintf(
    t("main_stem_parent_tag links %d stem(s) to %d tree(s) of the parent plot(s), %d of them through their multi-stem group; stem_grouping will be set from it after the insert."),
    nrow(ok), length(unique(ok$main_id)), sum(ok$inherited)
  )))

  all_facts <- no_facts
  if (!is.null(facts)) all_facts[is_ok, ] <- f[, names(no_facts)]
  comparison <- rep(NA_character_, nrow(links))
  comparison[is_ok] <- taxa

  list(errors = errors, warnings = warnings,
       links = .main_stem_link_table(data, links, child_quadrat, all_facts,
                                     comparison, dbh_min, con_taxa))
}
