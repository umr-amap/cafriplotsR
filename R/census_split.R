# Census table splitting
#
# A field table for a new census mixes stems already known to the database
# (remeasures) with stems seen for the first time (recruits). Which is which
# depends on what the database holds, not on anything readable off the
# spreadsheet, so splitting the table by hand is guesswork — and a mistyped
# tag on a remeasure row silently becomes a duplicate tree.
#
# These functions do the split from the database's own tag list and report
# every case where the answer is doubtful. The logic is pure: pass `existing`
# and no connection is needed.


#' Normalise a tag for matching
#'
#' Tags travel between Excel (often numeric), the database (often integer or
#' text) and free typing, so they have to be compared on a common form.
#' Numeric tags are formatted without scientific notation — `as.character()`
#' would turn a six-digit tag into `"1e+05"` and break every match.
#'
#' A tag written as text is a label, not a number. Recruits are tagged off
#' their nearest stem — `22.1`, ..., `22.9`, `22.10`, `22.11` — so `"22.10"`
#' and `"22.1"` are two trees and must stay two keys. Only what cannot tell
#' two trees apart is normalised away: leading zeros (`"0101"` is `"101"`) and
#' an all-zero decimal (`"45.0"` is `"45"`, no recruit is numbered 0). Anything
#' with a letter or a separator in it is left exactly as written.
#'
#' A numeric input has already lost the distinction — `22.10` and `22.1` are
#' the same double — so it can only be formatted as its shortest form. That is
#' why the database side keys on `data_individuals.tag_label`, see
#' [.individual_tag_key()], and why tag columns should be read as text.
#'
#' @param x Vector of tags.
#' @return Character vector, blanks returned as `NA`.
#' @keywords internal
#' @export
.normalize_tag <- function(x) {
  if (is.numeric(x)) {
    x <- ifelse(
      is.na(x),
      NA_character_,
      format(x, digits = 15, scientific = FALSE, trim = TRUE,
             drop0trailing = TRUE)
    )
  }
  x <- trimws(as.character(x))
  x[!is.na(x) & !nzchar(x)] <- NA_character_

  numeric_like <- !is.na(x) & grepl("^[0-9]+([.][0-9]+)?$", x)
  if (any(numeric_like)) {
    v <- x[numeric_like]
    # A number cell read as text comes at full binary precision: readxl gives
    # 8.1999999999999993 for the 8.2 shown in Excel. No field label carries
    # 16 significant digits after a decimal point, so these are re-rounded.
    float_noise <- grepl("[.]", v) & nchar(gsub("[^0-9]", "", v)) > 15
    if (any(float_noise)) {
      v[float_noise] <- vapply(as.numeric(v[float_noise]), format,
                               character(1), digits = 15, scientific = FALSE,
                               trim = TRUE, drop0trailing = TRUE)
    }
    v <- sub("^0+(?=[0-9])", "", v, perl = TRUE)
    v <- sub("[.]0+$", "", v)
    x[numeric_like] <- v
  }
  x
}


#' Matching key for individuals read from the database
#'
#' `tag_label` is the tag as written in the field and tells `22.10` from
#' `22.1`; `tag` is its numeric value and cannot. The label is used wherever
#' it is filled, the numeric tag otherwise — rows written before the column
#' existed, or a frame built without it.
#'
#' @param existing Data frame with `tag` and, optionally, `tag_label`.
#' @return Character vector of normalised tags, one per row.
#' @keywords internal
#' @export
.individual_tag_key <- function(existing) {
  key <- if ("tag_label" %in% names(existing)) {
    .normalize_tag(as.character(existing$tag_label))
  } else {
    rep(NA_character_, nrow(existing))
  }
  fallback <- is.na(key)
  if (any(fallback)) key[fallback] <- .normalize_tag(existing$tag[fallback])
  key
}


#' Find the recorded individual each plot + tag names
#'
#' File tags are normalised as labels and compared with
#' [.individual_tag_key()], so `22.10` resolves to the stem labelled `22.10`
#' and never to `22.1`. A missing plot or tag matches nothing. Where a plot +
#' tag names several stems the first is returned, as `match()` does —
#' callers that must not guess check for that separately.
#'
#' @param plot,tag Plot identifiers and tags of the rows to resolve.
#' @param existing Recorded individuals, with `tag` and optionally
#'   `tag_label`.
#' @param existing_plot Plot identifiers of `existing`, comparable to `plot`.
#' @return Integer row index into `existing`, `NA` where nothing matches.
#' @keywords internal
#' @export
.match_tag_to_individual <- function(plot, tag, existing, existing_plot) {
  key <- function(p, t) {
    ifelse(is.na(p) | is.na(t), NA_character_,
           paste(as.character(p), t, sep = "\r"))
  }
  db_key <- key(existing_plot, .individual_tag_key(existing))
  db_key[is.na(db_key)] <- ""
  match(key(plot, .normalize_tag(tag)), db_key)
}


#' Order tag labels the way a field team counts them
#'
#' `sort()` on labels puts `"22.10"` before `"22.2"` and `"100"` before
#' `"22"`; `sort()` on numbers cannot tell `22.10` from `22.1`. Labels are
#' ordered on their whole part, then their recruit suffix read as a count
#' (`.2` before `.10`), then as text. Labels that are not numeric go last.
#'
#' @param x Vector of tags (normalised labels or numbers).
#' @return Integer permutation, as [order()] returns it.
#' @keywords internal
#' @export
.tag_order <- function(x) {
  x <- .normalize_tag(x)
  numeric_like <- !is.na(x) & grepl("^[0-9]+([.][0-9]+)?$", x)
  whole  <- rep(NA_real_, length(x))
  suffix <- rep(0, length(x))
  whole[numeric_like] <- as.numeric(sub("[.].*$", "", x[numeric_like]))
  has_suffix <- numeric_like & grepl("[.]", x)
  suffix[has_suffix] <- as.numeric(sub("^[0-9]+[.]", "", x[has_suffix]))
  order(whole, suffix, x, na.last = TRUE)
}


#' Order rows by plot, then by tag in field order
#'
#' @param plot Vector of plot names.
#' @param tag Vector of tags, see [.tag_order()].
#' @return Integer permutation, as [order()] returns it. Ties keep their
#'   input order.
#' @keywords internal
#' @export
.plot_tag_order <- function(plot, tag) {
  tag_rank <- integer(length(tag))
  tag_rank[.tag_order(tag)] <- seq_along(tag)
  order(plot, tag_rank)
}


#' Recruit tags whose trailing zero looks lost
#'
#' A recruit suffix counts up `.1, ..., .9, .10, .11`, either per parent stem
#' or as one counter across the plot. When a plot holds `.11` to `.19` but no
#' `.10` anywhere, the tenth recruit was almost certainly written `.10` and
#' read as a number — a numeric Excel cell, a CSV converted on read — and now
#' sits under a `.1` tag beside the real one, or was dropped as its duplicate.
#' The same holds for `.20` against `.21` to `.29`, and so on. Checked per
#' plot rather than per parent so that the plot-wide counter is caught too.
#'
#' @param plot_name,tag Vectors of plot names and normalised tags.
#' @return Data frame, one row per plot and missing suffix, with
#'   `missing_suffix` (e.g. `".10"`), `evidence` (the two-digit tags that
#'   show the series reached it) and `candidates` (the one-digit tags it may
#'   have been read as).
#' @keywords internal
#' @export
.lost_tag_zeros <- function(plot_name, tag) {

  out <- data.frame(plot_name = character(0), missing_suffix = character(0),
                    evidence = character(0), candidates = character(0),
                    stringsAsFactors = FALSE)

  ok <- !is.na(plot_name) & !is.na(tag) & grepl("^[0-9]+[.][0-9]+$", tag)
  if (!any(ok)) return(out)
  plot_name <- plot_name[ok]
  tag <- unique(data.frame(plot_name = plot_name, tag = tag[ok],
                           stringsAsFactors = FALSE))
  tag$suffix <- sub("^[0-9]+[.]", "", tag$tag)

  rows <- list()
  for (pl in unique(tag$plot_name)) {
    t_pl <- tag[tag$plot_name == pl, , drop = FALSE]
    two <- t_pl$suffix[nchar(t_pl$suffix) == 2]
    for (d in unique(substr(two, 1, 1))) {
      if (d == "0") next
      decade <- paste0(d, "0")
      followers <- t_pl$tag[t_pl$suffix %in% paste0(d, 1:9)]
      if (length(followers) == 0 || decade %in% t_pl$suffix) next
      rows[[length(rows) + 1]] <- data.frame(
        plot_name      = pl,
        missing_suffix = paste0(".", decade),
        evidence       = paste(utils::head(sort(followers), 5), collapse = ", "),
        candidates     = paste(sort(t_pl$tag[t_pl$suffix == d]), collapse = ", "),
        stringsAsFactors = FALSE
      )
    }
  }
  if (length(rows) == 0) return(out)
  do.call(rbind, rows)
}


#' Is `a` `b` with two adjacent characters swapped?
#'
#' Transposing two digits is one of the commonest tag typos, yet it costs 2 in
#' edit distance and so hides below a distance-1 threshold. It gets its own
#' test.
#'
#' @param a,b Single strings.
#' @return `TRUE` when the two differ only by one adjacent swap.
#' @keywords internal
#' @export
.is_adjacent_transposition <- function(a, b) {
  if (length(a) != 1 || length(b) != 1) return(FALSE)
  if (is.na(a) || is.na(b) || nchar(a) != nchar(b) || nchar(a) < 2) return(FALSE)
  ca <- strsplit(a, "")[[1]]
  cb <- strsplit(b, "")[[1]]
  d  <- which(ca != cb)
  length(d) == 2 && d[2] == d[1] + 1 &&
    ca[d[1]] == cb[d[2]] && ca[d[2]] == cb[d[1]]
}


#' Numeric value of a tag, or `NA` when it is not a plain number
#'
#' @param x Character vector of normalised tags.
#' @return Numeric vector.
#' @keywords internal
#' @export
.tag_numeric <- function(x) {
  numeric_like <- !is.na(x) & grepl("^[0-9]+([.][0-9]+)?$", x)
  out <- rep(NA_real_, length(x))
  out[numeric_like] <- as.numeric(x[numeric_like])
  out
}


#' Does each tag follow the one before it?
#'
#' Stems of one individual are tagged in sequence, and the step depends on
#' the tag's shape: whole tags count up (`72`, `73`), decimal tags count up
#' their suffix under the same whole part (`13.2`, `13.3`; `120.9`,
#' `120.10`), and a whole tag can be followed by its first decimal (`373`,
#' `373.1`). Adding 1 to the numeric value gets only the first of these right.
#'
#' @param tags Character vector of normalised tags, in field order.
#' @return Logical vector, one per tag; the first is always `TRUE`, and a
#'   label that is not a plain number never follows anything.
#' @keywords internal
#' @export
.tags_consecutive <- function(tags) {
  n <- length(tags)
  out <- rep(TRUE, n)
  if (n < 2) return(out)

  plain <- !is.na(tags) & grepl("^[0-9]+([.][0-9]+)?$", tags)
  whole <- ifelse(plain, sub("[.].*$", "", tags), NA_character_)
  suffix <- ifelse(plain & grepl("[.]", tags), sub("^[0-9]+[.]", "", tags),
                   NA_character_)
  whole_num <- suppressWarnings(as.numeric(whole))
  suffix_num <- suppressWarnings(as.numeric(suffix))

  for (k in 2:n) {
    j <- k - 1
    if (!plain[k] || !plain[j]) {
      out[k] <- FALSE
    } else if (is.na(suffix[j]) && is.na(suffix[k])) {
      out[k] <- whole_num[k] == whole_num[j] + 1
    } else if (is.na(suffix[j])) {
      out[k] <- whole[k] == whole[j] && suffix_num[k] == 1
    } else if (!is.na(suffix[k])) {
      out[k] <- whole[k] == whole[j] && suffix_num[k] == suffix_num[j] + 1
    } else {
      out[k] <- FALSE
    }
  }
  out
}


#' Which unknown tags follow a recognised recruit-tagging convention?
#'
#' Field teams tag recruits in one of two ways, sometimes both within a plot:
#' by continuing the plot's numbering (`600, 601, 602`), or by hanging a
#' decimal off the nearest already-tagged neighbour (`45` gets `45.1`, then
#' `45.2`). Either way the new tag lands a character or two from a tag already
#' in use, so the typo guard would flag nearly every genuine recruit. This
#' recognises the conventions so only the tags that fit neither are held back.
#'
#' @param value Numeric values of the candidate tags.
#' @param pool_num Numeric values of the tags already recorded in that plot.
#' @param file_num Numeric values of the tags for the same plot in the file;
#'   the whole-numbered ones count as parents too, so a recruit hung off
#'   another recruit is recognised.
#' @param schemes Character vector of conventions to honour: `"sequential"`,
#'   `"decimal"`, or neither.
#' @return Data frame with one row per candidate: `exempt` and, where it is
#'   `TRUE`, the `reason` to record on the row.
#' @keywords internal
#' @export
.recruit_tag_exempt <- function(value, pool_num, file_num = numeric(0),
                                schemes = c("sequential", "decimal")) {

  out <- data.frame(
    exempt = rep(FALSE, length(value)),
    reason = rep(NA_character_, length(value)),
    stringsAsFactors = FALSE
  )
  if (length(value) == 0) return(out)

  pool_num <- pool_num[!is.na(pool_num)]

  if ("sequential" %in% schemes && length(pool_num) > 0) {
    max_existing <- max(pool_num)
    hit <- !is.na(value) & value > max_existing
    out$reason[hit] <- "continues the plot's numbering"
    out$exempt <- out$exempt | hit
  }

  if ("decimal" %in% schemes) {
    # A recruit's parent is normally a stem already in the database, but it can
    # also be a recruit measured for the first time in this same table. Only
    # whole-numbered file tags count as parents — taking the whole part of the
    # candidates themselves would make every decimal tag its own parent.
    file_parents <- file_num[!is.na(file_num) & file_num %% 1 == 0]
    parents <- unique(c(floor(pool_num), file_parents))
    is_child <- !is.na(value) & value %% 1 != 0 & floor(value) %in% parents

    hit <- is_child & !out$exempt
    out$reason[hit] <- sprintf(
      "a decimal suffix on tag %s",
      format(floor(value[hit]), scientific = FALSE, trim = TRUE,
             drop0trailing = TRUE)
    )
    out$exempt <- out$exempt | is_child
  }

  out
}


#' Find the nearest existing tag for each candidate
#'
#' @param candidates Character vector of tags with no exact match.
#' @param pool Character vector of tags known for the same plot.
#' @param max_dist Maximum edit distance to report.
#' @return Data frame with `tag`, `nearest_tag`, `distance` and `transposed`;
#'   `nearest_tag` is `NA` when nothing is close enough.
#' @keywords internal
#' @export
.nearest_tags <- function(candidates, pool, max_dist = 1L) {

  candidates <- as.character(candidates)
  n <- length(candidates)
  out <- data.frame(
    tag         = candidates,
    nearest_tag = rep(NA_character_, n),
    distance    = rep(NA_integer_, n),
    transposed  = rep(FALSE, n),
    stringsAsFactors = FALSE
  )

  pool <- unique(pool[!is.na(pool)])
  if (length(candidates) == 0 || length(pool) == 0) return(out)

  d <- utils::adist(candidates, pool)

  for (i in seq_along(candidates)) {
    if (is.na(candidates[i])) next
    di   <- d[i, ]
    j    <- which.min(di)
    best <- di[j]
    transposed <- FALSE

    # Not near enough on edit distance — look for a swapped pair of characters
    if (best > max_dist) {
      near <- which(di == 2L)
      if (length(near) > 0) {
        hit <- near[vapply(pool[near], .is_adjacent_transposition,
                           logical(1), b = candidates[i])]
        if (length(hit) > 0) {
          j <- hit[1]
          best <- di[j]
          transposed <- TRUE
        }
      }
    }

    if (best <= max_dist || transposed) {
      out$nearest_tag[i] <- pool[j]
      out$distance[i]    <- as.integer(best)
      out$transposed[i]  <- transposed
    }
  }

  out
}


#' Fetch the individuals already recorded for a set of plots
#'
#' Thin database layer behind [split_census_table()]. Kept separate so the
#' splitting logic stays testable without a connection.
#'
#' @param plot_names Character vector of plot names.
#' @param con Database connection or pool.
#' @param with_status Logical. Also fetch each stem's most recent
#'   `stem_status`? Failure to do so is not fatal — `last_status` comes back
#'   as `NA`.
#' @return Data frame with `plot_name`, `id_n`, `tag`, `tag_label`, `idtax_n`,
#'   `stem_grouping` and `last_status`.
#' @keywords internal
#' @export
.fetch_plot_individuals <- function(plot_names, con, with_status = TRUE) {

  plot_names <- unique(plot_names[!is.na(plot_names)])

  empty <- data.frame(
    plot_name = character(0), id_n = integer(0), tag = character(0),
    tag_label = character(0), idtax_n = integer(0), stem_grouping = integer(0),
    last_status = character(0), stringsAsFactors = FALSE
  )
  if (length(plot_names) == 0) return(empty)

  is_pool    <- inherits(con, "Pool")
  actual_con <- if (is_pool) pool::poolCheckout(con) else con
  on.exit(if (is_pool) pool::poolReturn(actual_con), add = TRUE)

  individuals <- DBI::dbGetQuery(actual_con, glue::glue_sql(
    "SELECT dlp.plot_name,
            di.id_n,
            di.tag,
            di.tag_label,
            di.idtax_n,
            di.stem_grouping
       FROM data_individuals di
       JOIN data_liste_plots dlp
         ON di.id_table_liste_plots_n = dlp.id_liste_plots
      WHERE dlp.plot_name IN ({plot_names*})",
    plot_names = plot_names, .con = actual_con
  ))

  if (nrow(individuals) == 0) return(empty)
  individuals$last_status <- NA_character_

  if (!with_status) return(individuals)

  # Latest recorded vital status per stem. Optional context for the
  # missing-stem report, never a reason to fail the split.
  status <- tryCatch({
    DBI::dbGetQuery(actual_con, glue::glue_sql(
      "SELECT DISTINCT ON (m.id_data_individuals)
              m.id_data_individuals AS id_n,
              TRIM(m.traitvalue_char) AS last_status
         FROM data_traits_measures m
         LEFT JOIN data_liste_sub_plots sp
           ON m.id_sub_plots = sp.id_sub_plots
        WHERE m.traitid = 107
          AND m.id_data_individuals IN ({ids*})
        ORDER BY m.id_data_individuals,
                 sp.year DESC NULLS LAST,
                 sp.month DESC NULLS LAST",
      ids = as.integer(individuals$id_n), .con = actual_con
    ))
  }, error = function(e) {
    message("Note: could not fetch stem status (", e$message,
            "). Missing stems will be reported without it.")
    NULL
  })

  if (!is.null(status) && nrow(status) > 0) {
    individuals$last_status <- status$last_status[match(individuals$id_n, status$id_n)]
  }

  # The link is there as soon as the stem is recruited; the status only once it
  # has been recomputed
  graduated <- .fetch_graduations(individuals$id_n, actual_con)$id_n
  individuals$last_status[individuals$id_n %in% graduated] <- "graduated"


  individuals
}


#' Split a flat census table into remeasures and recruits
#'
#' @description
#' Takes the single flat table a field team actually produces for a new census
#' — existing stems and recruits interleaved — and classifies every row against
#' the individuals already recorded for those plots. The classification comes
#' from the database, not from the user, which is the whole point: a field team
#' has no way of knowing which tags the database already holds.
#'
#' Rows whose tag is suspiciously close to an existing tag are **not** called
#' recruits. They are set aside as `"review"`, because creating a new
#' individual from a mistyped tag is silent and hard to undo, whereas a
#' rejected review row costs one look.
#'
#' @details
#' Roles assigned to each row of `data`:
#' \describe{
#'   \item{`remeasure`}{plot + tag matches exactly one recorded stem —
#'     measurements attach to its `id_n`.}
#'   \item{`recruit`}{tag unknown for that plot and unlike any existing tag —
#'     a new individual.}
#'   \item{`review`}{either the tag is unknown but within `typo_max_dist` of an
#'     existing tag (or an adjacent-character swap away from one) *and* follows
#'     no recognised recruit-tagging convention — see `recruit_tags`; or plot +
#'     tag matches more than one recorded stem. Needs a human decision.}
#'   \item{`invalid`}{plot name or tag missing.}
#' }
#'
#' Only plot and tag decide whether a row is a remeasure. `idtax_n` is never
#' part of that test — an identification revised between two censuses is
#' expected, and letting it break the match would turn every correction into a
#' spurious recruit. Revisions are reported in `taxon_drift` instead.
#'
#' Comparing the two ids straight would also call a *renaming* a revision: a
#' synonym is a row of its own in `table_taxa`, so a file and a database
#' following different nomenclatures disagree on the id of every tree they
#' agree about. Given `con_taxa` (or `synonyms`), both sides are resolved
#' through `idtax_good_n` first, and the pairs that meet there are reported
#' separately in `taxon_synonyms` rather than as revisions.
#'
#' @section Tags that are not unique:
#' Some plots number tags per quadrat rather than per plot, so one plot + tag
#' pair can name several recorded stems. Taking the first of them — which is
#' what a plain `match()` does, silently — would attach a census to the wrong
#' tree. Those rows are held for review and listed in `ambiguous` instead. The
#' columns that once told such stems apart are no longer maintained, so there
#' is nothing left to disambiguate them with; the split reports them rather
#' than guessing.
#'
#' A repeated plot + tag is a defect in the recorded data, not in the census —
#' the pair is meant to name one stem. `ambiguous` only shows the ones this
#' census happens to measure, which understates it: the rest sit there until
#' some later census walks into them. `existing_duplicates` therefore extracts
#' every recorded stem caught in such a collision across the plots in scope —
#' the `existing` rows themselves, so they join straight back on `id_n` —
#' with `n_stems` giving the size of the collision and `in_census` marking
#' which are live in this table.
#'
#' Pass `existing` to run without a database — that is the form used by the
#' tests and by anyone working from an exported tag list.
#'
#' @param data Data frame: the flat census table, one row per stem.
#' @param plot_names Character vector restricting the split to these plots.
#'   Rows of `data` for other plots are returned in `out_of_scope`. Defaults to
#'   every plot present in `data`.
#' @param con Database connection or pool. Required unless `existing` is given.
#' @param con_taxa Connection or pool for the **taxa** database, used to tell
#'   a redetermination from a mere renaming. Without it — and without
#'   `synonyms` — taxa are compared on the raw `idtax_n`, and every stem whose
#'   identification moved between two synonyms is reported as revised.
#' @param existing Data frame of individuals already recorded, with at least
#'   `plot_name` and `tag`; `id_n`, `idtax_n` and `last_status` are used when
#'   present. Fetched from `con` when `NULL`.
#' @param synonyms Data frame with `idtax_n` and `idtax_accepted`, as
#'   [.fetch_accepted_idtax()] returns it. Supplied directly it replaces the
#'   `con_taxa` lookup, which is how this is tested without a connection.
#' @param plot_col,tag_col,idtax_col Column names in `data`.
#' @param typo_max_dist Maximum edit distance at which an unknown tag is
#'   treated as a possible typo rather than a recruit. `0` disables the check.
#' @param recruit_tags Character vector of recruit-tagging conventions to
#'   honour, any of `"sequential"` and `"decimal"`. A tag that follows one of
#'   them is a genuine recruit whatever its edit distance from an existing tag.
#'   Without this nearly every recruit sits a character or two from a tag
#'   already in use and the real typos are lost in the noise. Pass
#'   `character(0)` to hold every close tag for review.
#'   \describe{
#'     \item{`"sequential"`}{the team continues the plot's numbering, so a
#'       numeric tag above every tag already used in that plot is a recruit.}
#'     \item{`"decimal"`}{the team hangs a decimal off the nearest already
#'       tagged neighbour — `45` gets `45.1`, then `45.2` — so a tag with a
#'       fractional part whose whole part is already used in that plot is a
#'       recruit. The parent may itself be a recruit first measured in this
#'       same table.}
#'   }
#' @param exclude_status Vital statuses to leave out of the missing-stem
#'   report; stems already recorded dead, or recruited in the plot theirs is
#'   nested in, are not expected to reappear.
#'
#' @return An object of class `census_split`, a list with:
#'   \describe{
#'     \item{`data`}{`data` plus `row_id`, `row_role`, `id_n` and `split_note`.}
#'     \item{`remeasures`, `recruits`, `review`, `invalid`}{the four subsets.}
#'     \item{`possible_typos`}{review rows with their nearest existing tag.}
#'     \item{`ambiguous`}{review rows whose plot + tag matches several recorded
#'       stems, with the candidate `id_n`s.}
#'     \item{`taxon_drift`}{remeasures whose taxon differs from the database —
#'       a report, not a reclassification.}
#'     \item{`taxon_synonyms`}{remeasures whose taxon id differs but resolves
#'       to the same accepted taxon, with that `idtax_accepted`. The tree was
#'       renamed, not redetermined, so it is kept out of `taxon_drift`.}
#'     \item{`missing_stems`}{recorded stems with no row in `data`.}
#'     \item{`duplicates`}{plot + tag appearing more than once in `data`.}
#'     \item{`existing_duplicates`}{the rows of `existing` whose plot + tag
#'       names more than one *recorded* stem, whether or not this census
#'       measures it, plus `n_stems` and `in_census` — a data-quality report on
#'       the recorded data itself, one row per stem so it joins back on
#'       `id_n`.}
#'     \item{`lost_tag_zeros`}{plots whose recruit suffixes reach `.11` (or
#'       `.21`, ...) with no `.10` (or `.20`) in the file or the database —
#'       see [.lost_tag_zeros()]. A warning: the split cannot tell which `.1`
#'       was a `.10`.}
#'     \item{`out_of_scope`}{rows for plots outside `plot_names`.}
#'     \item{`summary`}{per-plot counts.}
#'   }
#'
#' @examples
#' existing <- data.frame(
#'   plot_name = c("P1", "P1", "P1"),
#'   tag       = c("101", "102", "103"),
#'   id_n      = c(11L, 12L, 13L),
#'   stringsAsFactors = FALSE
#' )
#' census <- data.frame(
#'   plot_name = c("P1", "P1", "P1", "P1", "P1"),
#'   tag       = c("101", "102", "104", "102.1", "1O3"),
#'   dbh       = c(21.1, 33.4, 10.2, 8.5, 45.0),
#'   stringsAsFactors = FALSE
#' )
#' split <- split_census_table(census, existing = existing)
#' split
#'
#' # 101 and 102 are remeasures; 104 continues the numbering and 102.1 hangs a
#' # decimal off tag 102, so both are recruits; 1O3 (letter O) is held for
#' # review against tag 103.
#' split$data[, c("tag", "row_role", "id_n", "split_note")]
#'
#' @seealso [export_census_split()] to write the pieces out for the wizards.
#' @export
split_census_table <- function(data,
                               plot_names     = NULL,
                               con            = NULL,
                               con_taxa       = NULL,
                               existing       = NULL,
                               synonyms       = NULL,
                               plot_col       = "plot_name",
                               tag_col        = "tag",
                               idtax_col      = "idtax_n",
                               typo_max_dist  = 1L,
                               recruit_tags   = c("sequential", "decimal"),
                               exclude_status = c("dead", "graduated")) {

  if (!is.data.frame(data)) {
    stop("`data` must be a data frame.", call. = FALSE)
  }
  missing_cols <- setdiff(c(plot_col, tag_col), names(data))
  if (length(missing_cols) > 0) {
    stop(sprintf("`data` is missing column(s): %s",
                 paste(missing_cols, collapse = ", ")), call. = FALSE)
  }
  if (!is.numeric(typo_max_dist) || length(typo_max_dist) != 1 || typo_max_dist < 0) {
    stop("`typo_max_dist` must be a single non-negative number.", call. = FALSE)
  }
  recruit_tags <- if (is.null(recruit_tags)) character(0) else as.character(recruit_tags)
  unknown_scheme <- setdiff(recruit_tags, c("sequential", "decimal"))
  if (length(unknown_scheme) > 0) {
    stop(sprintf("`recruit_tags` must be \"sequential\", \"decimal\" or both; got: %s",
                 paste(unknown_scheme, collapse = ", ")), call. = FALSE)
  }

  data <- as.data.frame(data, stringsAsFactors = FALSE)
  data$row_id <- seq_len(nrow(data))

  file_plot <- trimws(as.character(data[[plot_col]]))
  file_plot[!is.na(file_plot) & !nzchar(file_plot)] <- NA_character_
  file_tag  <- .normalize_tag(data[[tag_col]])

  if (is.null(plot_names)) {
    plot_names <- unique(file_plot[!is.na(file_plot)])
  } else {
    plot_names <- unique(trimws(as.character(plot_names)))
  }

  # Rows for plots the caller did not ask about are set aside, not classified
  in_scope <- !is.na(file_plot) & file_plot %in% plot_names
  out_of_scope <- data[!in_scope & !is.na(file_plot), , drop = FALSE]

  if (is.null(existing)) {
    if (is.null(con)) {
      stop("Supply either `existing` or `con`.", call. = FALSE)
    }
    existing <- .fetch_plot_individuals(plot_names, con)
  }
  existing <- as.data.frame(existing, stringsAsFactors = FALSE)
  if (!all(c("plot_name", "tag") %in% names(existing))) {
    stop("`existing` must have `plot_name` and `tag` columns.", call. = FALSE)
  }
  for (cl in c("id_n", "idtax_n", "last_status")) {
    if (!cl %in% names(existing)) existing[[cl]] <- NA
  }

  db_plot <- trimws(as.character(existing$plot_name))
  db_tag  <- .individual_tag_key(existing)
  existing <- existing[db_plot %in% plot_names, , drop = FALSE]
  db_tag   <- db_tag[db_plot %in% plot_names]
  db_plot  <- db_plot[db_plot %in% plot_names]

  file_key <- paste(file_plot, file_tag, sep = "\r")
  db_key   <- paste(db_plot, db_tag, sep = "\r")

  # ---- role assignment ----------------------------------------------------

  role <- rep(NA_character_, nrow(data))
  note <- rep(NA_character_, nrow(data))
  id_n <- rep(NA_integer_, nrow(data))

  role[!in_scope] <- "out_of_scope"
  note[!in_scope] <- "plot not among the plots being imported"

  invalid <- in_scope & (is.na(file_plot) | is.na(file_tag))
  role[is.na(file_plot)] <- "invalid"
  note[is.na(file_plot)] <- "missing plot name"
  role[in_scope & is.na(file_tag)] <- "invalid"
  note[in_scope & is.na(file_tag)] <- "missing tag"

  undecided <- is.na(role)
  hit <- match(file_key, db_key)

  # How many recorded stems each row could be. match() hands back the first of
  # several without a word, which is how a census ends up on the wrong tree.
  db_key_count <- table(db_key)
  n_match <- as.integer(db_key_count[file_key])
  n_match[is.na(n_match)] <- 0L

  is_remeasure <- undecided & n_match == 1L
  role[is_remeasure] <- "remeasure"
  id_n[is_remeasure] <- suppressWarnings(
    as.integer(existing$id_n[hit[is_remeasure]])
  )

  ambiguous <- data.frame(
    row_id = integer(0), plot_name = character(0), tag = character(0),
    n_matches = integer(0), id_n_candidates = character(0),
    stringsAsFactors = FALSE
  )

  ambiguous_rows <- which(undecided & n_match > 1L)
  if (length(ambiguous_rows) > 0) {
    role[ambiguous_rows] <- "review"
    note[ambiguous_rows] <- sprintf(
      "tag matches %d recorded stems in this plot — cannot tell which one this row measures",
      n_match[ambiguous_rows]
    )

    ambiguous <- data.frame(
      row_id          = data$row_id[ambiguous_rows],
      plot_name       = file_plot[ambiguous_rows],
      tag             = file_tag[ambiguous_rows],
      n_matches       = n_match[ambiguous_rows],
      id_n_candidates = vapply(
        file_key[ambiguous_rows],
        function(k) paste(utils::head(as.character(existing$id_n[db_key == k]), 10),
                          collapse = ", "),
        character(1), USE.NAMES = FALSE
      ),
      stringsAsFactors = FALSE
    )
  }

  candidate <- which(undecided & n_match == 0L)
  role[candidate] <- "recruit"

  # ---- typo guard ---------------------------------------------------------

  typos <- data.frame(
    row_id = integer(0), plot_name = character(0), tag = character(0),
    nearest_tag = character(0), distance = integer(0),
    transposed = logical(0), nearest_id_n = integer(0),
    stringsAsFactors = FALSE
  )

  if (typo_max_dist > 0 && length(candidate) > 0) {
    for (pl in unique(file_plot[candidate])) {
      rows <- candidate[file_plot[candidate] == pl]
      # Tags repeat within some plots, and a repeated candidate only costs time
      pool <- unique(db_tag[db_plot == pl])
      near <- .nearest_tags(file_tag[rows], pool, max_dist = as.integer(typo_max_dist))

      flagged <- !is.na(near$nearest_tag)

      # A recruit is tagged off the tags already in use — the next number up,
      # or a decimal on its nearest neighbour — so it sits a character or two
      # from an existing tag by construction. Flagging those would bury the
      # real typos, so a tag that follows a convention the caller recognises
      # is let through and the reason recorded.
      if (length(recruit_tags) > 0 && any(flagged)) {
        exempt <- .recruit_tag_exempt(
          value    = .tag_numeric(file_tag[rows]),
          pool_num = .tag_numeric(pool),
          file_num = .tag_numeric(file_tag[in_scope & file_plot == pl]),
          schemes  = recruit_tags
        )
        rescued <- flagged & exempt$exempt
        if (any(rescued)) {
          note[rows[rescued]] <- sprintf(
            "close to existing tag %s but %s",
            near$nearest_tag[rescued], exempt$reason[rescued]
          )
        }
        flagged <- flagged & !exempt$exempt
      }

      if (!any(flagged)) next

      role[rows[flagged]] <- "review"
      note[rows[flagged]] <- sprintf(
        "tag unknown but %s existing tag %s",
        ifelse(near$transposed[flagged], "a swapped pair away from",
               sprintf("%d character(s) from", near$distance[flagged])),
        near$nearest_tag[flagged]
      )

      typos <- rbind(typos, data.frame(
        row_id       = data$row_id[rows[flagged]],
        plot_name    = pl,
        tag          = file_tag[rows[flagged]],
        nearest_tag  = near$nearest_tag[flagged],
        distance     = near$distance[flagged],
        transposed   = near$transposed[flagged],
        nearest_id_n = suppressWarnings(as.integer(
          existing$id_n[match(paste(pl, near$nearest_tag[flagged], sep = "\r"), db_key)]
        )),
        stringsAsFactors = FALSE
      ))
    }
  }

  data$row_role   <- role
  data$id_n       <- id_n
  data$split_note <- note

  # ---- duplicated stems in the file ---------------------------------------

  dup_keys <- file_key[in_scope & !invalid]
  dup_tbl  <- table(dup_keys)
  dup_tbl  <- dup_tbl[dup_tbl > 1]
  duplicates <- if (length(dup_tbl) == 0) {
    data.frame(plot_name = character(0), tag = character(0),
               n = integer(0), stringsAsFactors = FALSE)
  } else {
    parts <- do.call(rbind, strsplit(names(dup_tbl), "\r", fixed = TRUE))
    data.frame(
      plot_name = parts[, 1], tag = parts[, 2],
      n = as.integer(dup_tbl), stringsAsFactors = FALSE
    )
  }

  # ---- duplicated stems already in the database ---------------------------
  #
  # A plot + tag naming two stems is a defect in the recorded data, not in the
  # census: nothing downstream can tell those stems apart. Only the ones the
  # census happens to measure surface as `ambiguous`, which understates the
  # problem — the rest sit there until some later census walks into them. They
  # are all listed here so they can be fixed at the source.

  # One row per stem rather than one per collision: the point is to go back to
  # the records and fix them, which means joining on `id_n` and reading the
  # rest of what was recorded.

  db_dup_tbl <- table(db_key[!is.na(db_tag)])
  db_dup_tbl <- db_dup_tbl[db_dup_tbl > 1]

  dup_stem_rows <- which(!is.na(db_tag) & db_key %in% names(db_dup_tbl))
  existing_duplicates <- existing[dup_stem_rows, , drop = FALSE]
  existing_duplicates$n_stems <- as.integer(db_dup_tbl[db_key[dup_stem_rows]])
  # FALSE means no census row hit this tag — a collision nothing looks at yet
  existing_duplicates$in_census <- db_key[dup_stem_rows] %in% file_key[in_scope]
  existing_duplicates <- existing_duplicates[
    order(db_plot[dup_stem_rows], .tag_numeric(db_tag[dup_stem_rows]),
          db_tag[dup_stem_rows], existing_duplicates$id_n), , drop = FALSE]
  rownames(existing_duplicates) <- NULL

  # Counted per colliding plot + tag, not per stem — 12 repeated tags, not 24
  # rows. `existing_duplicates` carries the rows.
  dup_pair_plot <- if (length(db_dup_tbl) == 0) character(0) else {
    vapply(strsplit(names(db_dup_tbl), "\r", fixed = TRUE), `[`, character(1), 1L)
  }

  # ---- taxon drift on remeasured stems ------------------------------------

  drift <- data.frame(
    row_id = integer(0), plot_name = character(0), tag = character(0),
    idtax_file = character(0), idtax_db = character(0),
    stringsAsFactors = FALSE
  )
  taxon_synonyms <- data.frame(
    row_id = integer(0), plot_name = character(0), tag = character(0),
    idtax_file = character(0), idtax_db = character(0),
    idtax_accepted = integer(0),
    stringsAsFactors = FALSE
  )

  if (idtax_col %in% names(data) && any(!is.na(existing$idtax_n))) {
    rows <- which(data$row_role == "remeasure")
    if (length(rows) > 0) {
      in_file <- trimws(as.character(data[[idtax_col]][rows]))
      in_db   <- trimws(as.character(existing$idtax_n[hit[rows]]))
      differs <- !is.na(in_file) & nzchar(in_file) & !is.na(in_db) & in_file != in_db

      # A different id is not a different plant. `table_taxa` keeps a synonym
      # as a row of its own pointing at the accepted name, so a file written
      # against one nomenclature and a database written against another
      # disagree on every id while naming the same trees throughout. Comparing
      # the raw ids turns that into a census-wide list of identifications to
      # review, which is worse than useless: the real redeterminations are
      # buried in it.
      if (is.null(synonyms) && !is.null(con_taxa) && any(differs)) {
        synonyms <- .fetch_accepted_idtax(
          c(in_file[differs], in_db[differs]), con_taxa
        )
      }
      accepted_file <- .resolve_idtax(in_file, synonyms)
      accepted_db   <- .resolve_idtax(in_db,   synonyms)
      same_taxon <- differs & !is.na(accepted_file) & !is.na(accepted_db) &
        accepted_file == accepted_db

      revised <- differs & !same_taxon
      if (any(revised)) {
        drift <- data.frame(
          row_id     = data$row_id[rows[revised]],
          plot_name  = file_plot[rows[revised]],
          tag        = file_tag[rows[revised]],
          idtax_file = in_file[revised],
          idtax_db   = in_db[revised],
          stringsAsFactors = FALSE
        )
      }
      if (any(same_taxon)) {
        taxon_synonyms <- data.frame(
          row_id     = data$row_id[rows[same_taxon]],
          plot_name  = file_plot[rows[same_taxon]],
          tag        = file_tag[rows[same_taxon]],
          idtax_file = in_file[same_taxon],
          idtax_db   = in_db[same_taxon],
          idtax_accepted = accepted_file[same_taxon],
          stringsAsFactors = FALSE
        )
      }
    }
  }

  # ---- recorded stems absent from the file --------------------------------

  seen <- db_key %in% file_key[in_scope]
  drop_status <- !is.na(existing$last_status) &
    trimws(existing$last_status) %in% exclude_status
  keep <- !seen & !drop_status

  missing_stems <- data.frame(
    plot_name   = db_plot[keep],
    tag         = db_tag[keep],
    id_n        = suppressWarnings(as.integer(existing$id_n[keep])),
    last_status = as.character(existing$last_status[keep]),
    stringsAsFactors = FALSE
  )

  # ---- per-plot summary ---------------------------------------------------

  counts <- function(pl, what) sum(data$row_role[file_plot %in% pl] == what, na.rm = TRUE)
  summary_df <- do.call(rbind, lapply(plot_names, function(pl) data.frame(
    plot_name    = pl,
    n_rows       = sum(file_plot %in% pl, na.rm = TRUE),
    n_remeasure  = counts(pl, "remeasure"),
    n_recruit    = counts(pl, "recruit"),
    n_review     = counts(pl, "review"),
    n_ambiguous  = sum(ambiguous$plot_name %in% pl),
    n_invalid    = counts(pl, "invalid"),
    n_missing    = sum(missing_stems$plot_name == pl),
    n_in_db      = sum(db_plot == pl),
    n_dup_in_db  = sum(dup_pair_plot == pl),
    stringsAsFactors = FALSE
  )))
  if (is.null(summary_df)) {
    summary_df <- data.frame(
      plot_name = character(0), n_rows = integer(0), n_remeasure = integer(0),
      n_recruit = integer(0), n_review = integer(0), n_ambiguous = integer(0),
      n_invalid = integer(0), n_missing = integer(0), n_in_db = integer(0),
      n_dup_in_db = integer(0), stringsAsFactors = FALSE
    )
  }

  # File and database together: the .10 may be missing from either
  lost_zeros <- .lost_tag_zeros(
    c(file_plot[in_scope], db_plot),
    c(file_tag[in_scope], db_tag)
  )

  pick <- function(what) data[which(data$row_role == what), , drop = FALSE]

  structure(
    list(
      data           = data,
      remeasures     = pick("remeasure"),
      recruits       = pick("recruit"),
      review         = pick("review"),
      invalid        = pick("invalid"),
      possible_typos = typos,
      ambiguous      = ambiguous,
      taxon_drift    = drift,
      taxon_synonyms = taxon_synonyms,
      missing_stems  = missing_stems,
      duplicates     = duplicates,
      existing_duplicates = existing_duplicates,
      lost_tag_zeros = lost_zeros,
      out_of_scope   = out_of_scope,
      summary        = summary_df
    ),
    class = "census_split"
  )
}


#' @param x A `census_split` object.
#' @param ... Ignored.
#' @rdname split_census_table
#' @export
print.census_split <- function(x, ...) {

  cli::cli_h2("Census table split")
  cli::cli_text("{nrow(x$data)} row{?s} over {nrow(x$summary)} plot{?s}")

  cli::cli_ul()
  cli::cli_li("{nrow(x$remeasures)} remeasure{?s} (stem already in the database)")
  cli::cli_li("{nrow(x$recruits)} recruit{?s} (new individual{?s} to create)")
  cli::cli_end()

  n_typo <- nrow(x$review) - nrow(x$ambiguous)
  if (n_typo > 0) {
    cli::cli_alert_warning(paste(
      "{n_typo} row{?s} held for review — the tag is unknown but",
      "close to an existing one. See `$possible_typos`."
    ))
  }
  if (nrow(x$ambiguous) > 0) {
    cli::cli_alert_warning(paste(
      "{nrow(x$ambiguous)} row{?s} match{?es/} more than one recorded stem and",
      "cannot be assigned. See `$ambiguous`."
    ))
  }
  if (nrow(x$invalid) > 0) {
    cli::cli_alert_danger("{nrow(x$invalid)} row{?s} without a usable plot name or tag.")
  }
  if (nrow(x$duplicates) > 0) {
    cli::cli_alert_warning("{nrow(x$duplicates)} plot+tag combination{?s} appear{?s/} more than once.")
  }
  if (nrow(x$existing_duplicates) > 0) {
    n_stems <- nrow(x$existing_duplicates)
    n_pairs <- sum(x$summary$n_dup_in_db)
    n_latent <- sum(!x$existing_duplicates$in_census)
    cli::cli_alert_danger(paste(
      "{n_pairs} plot+tag combination{?s} name{?s/} more than one recorded stem",
      "in the database. The recorded data cannot tell them apart —",
      "see `$existing_duplicates` for the {n_stems} stem{?s} concerned",
      "({n_latent} untouched by this census)."
    ))
  }
  if (!is.null(x$lost_tag_zeros) && nrow(x$lost_tag_zeros) > 0) {
    cli::cli_alert_warning(paste(
      "{nrow(x$lost_tag_zeros)} recruit series reach .11 (or .21, ...) with no",
      ".10 (or .20) - probably read as a number, so 22.10 became 22.1.",
      "See `$lost_tag_zeros`."
    ))
  }
  if (nrow(x$taxon_drift) > 0) {
    cli::cli_alert_warning("{nrow(x$taxon_drift)} remeasured stem{?s} carr{?ies/y} a different taxon than the database.")
  }
  if (!is.null(x$taxon_synonyms) && nrow(x$taxon_synonyms) > 0) {
    n_syn <- nrow(x$taxon_synonyms)
    cli::cli_alert_info(paste(
      "{n_syn} further remeasured stem{?s} carr{?ies/y} a different taxon id",
      "that resolves to the same accepted name - renamed, not redetermined.",
      "See `$taxon_synonyms`."
    ))
  }
  if (nrow(x$missing_stems) > 0) {
    cli::cli_alert_info("{nrow(x$missing_stems)} recorded stem{?s} ha{?s/ve} no row in this table.")
  }
  if (nrow(x$out_of_scope) > 0) {
    cli::cli_alert_info("{nrow(x$out_of_scope)} row{?s} belong{?s/} to plots outside the split.")
  }

  invisible(x)
}


#' Write a census split out for the import wizards
#'
#' Produces the files the existing wizards already accept, so the split can be
#' used today without waiting on a dedicated import mode: the recruit file
#' goes to `launch_import_wizard()`, the measurement file to
#' `launch_feature_wizard()`'s *Add Individual Measurements* mode.
#'
#' Review rows are written to their own file and are deliberately absent from
#' the recruit file — importing them unchecked is what the split exists to
#' prevent.
#'
#' @param x A `census_split` object from [split_census_table()].
#' @param dir Directory to write into. Created if absent.
#' @param prefix Optional file name prefix.
#' @param overwrite Overwrite existing files?
#' @return Invisibly, the character vector of paths written.
#'
#' @examples
#' \dontrun{
#' split <- split_census_table(census, plot_names = "P1", con = con)
#' export_census_split(split, dir = "census_2026")
#' }
#' @export
export_census_split <- function(x, dir = ".", prefix = NULL, overwrite = FALSE) {

  if (!inherits(x, "census_split")) {
    stop("`x` must be a census_split object from split_census_table().",
         call. = FALSE)
  }
  if (!dir.exists(dir)) dir.create(dir, recursive = TRUE)

  pieces <- list(
    "01_recruits"      = x$recruits,
    "02_measurements"  = x$data[x$data$row_role %in% c("remeasure", "recruit"), , drop = FALSE],
    "03_review"        = x$review,
    "04_missing_stems" = x$missing_stems,
    "05_report"        = x$summary,
    "06_ambiguous"     = x$ambiguous,
    "07_existing_duplicates" = x$existing_duplicates,
    "08_taxon_synonyms"      = x$taxon_synonyms,
    "09_lost_tag_zeros"      = x$lost_tag_zeros
  )

  written <- character(0)
  for (nm in names(pieces)) {
    piece <- pieces[[nm]]
    if (is.null(piece) || nrow(piece) == 0) next

    file <- file.path(dir, paste0(if (is.null(prefix)) "" else paste0(prefix, "_"),
                                  nm, ".xlsx"))
    if (file.exists(file) && !overwrite) {
      cli::cli_alert_warning("{.file {file}} exists — skipped (use overwrite = TRUE)")
      next
    }
    writexl::write_xlsx(dplyr::as_tibble(piece), file)
    written <- c(written, file)
  }

  if (length(written) > 0) {
    cli::cli_alert_success("Wrote {length(written)} file{?s} to {.file {dir}}")
  } else {
    cli::cli_alert_info("Nothing to write.")
  }

  invisible(written)
}
