# Batch addition of taxa from the taxonomic backbones
#
# The taxon-addition app handles one name at a time: search every backbone,
# pick the hit, check the family, create the taxon, link it to each backbone,
# then review the synonymies the backbones suggest. add_taxa_from_backbones()
# runs the same steps over a list of names, with a review table in between:
# a dry run reports what would be written, and only the rows still marked
# "ready" are written afterwards. Synonymies are reported, never applied.


#' Add many taxa at once from the taxonomic backbones
#'
#' @description
#' Batch counterpart of the "add taxon" step of [launch_taxo_backbone_app()],
#' for lists of names that are not in the internal backbone yet. It works in
#' two passes:
#'
#' 1. **Dry run** (the default): each name is screened against the internal
#'    backbone - [match_taxonomic_names()] fetches the candidates scoring at
#'    least `min_similarity`, and a candidate sets the name aside only when it
#'    has the same genus and an epithet differing by at most one letter in
#'    four (a spelling variant). The whole-name score alone is not used: the
#'    genus weighs so much in it that any congener scores about 0.5. The same
#'    epithet at another rank in the same genus (a species against a variety)
#'    does not block the name but is reported in `note` as `rank_change?`.
#'    The remaining names are looked up in every backbone with
#'    [search_all_backbones()]. The result is a review table, one row per name,
#'    with what would be written and a `status`.
#' 2. **Write** (`dry_run = FALSE`): pass the review table back, edited or not.
#'    Only the rows whose `status` is `"ready"` are added, each with
#'    `.add_taxa_noninteractive()`, and each is linked to **every** backbone
#'    listed in its `links` column with [save_backbone_links()].
#'
#' A name is `"ready"` when at least one backbone has an unambiguous exact
#' match for it (the rule of `.auto_backbone_selection()`, which the app uses
#' to pre-select links) and its family exists in the internal backbone, so
#' that order and class can be filled in. When the genus already exists
#' internally, its family is used and any disagreement with the backbone is
#' written in `note`.
#'
#' When a backbone treats the name as a synonym, its accepted name is searched
#' in the internal backbone by name and reported in `note`. Backbones that
#' disagree on the accepted name are flagged in `backbone_conflict`; each
#' one's view is kept in `backbone_status` and none is preferred.
#'
#' Synonymies suggested by the backbones (internal taxa sharing the accepted
#' name of the new one) are listed in `synonymy_candidates` but never applied:
#' set them in the app, or with the synonymy functions, after review.
#'
#' @param x Names to add (genus, species and optionally infraspecific rank
#'   and epithet, without authors), as a character vector or as a data frame
#'   such as a spreadsheet read with `readxl::read_excel()`: its only column,
#'   or else its column named `input_name`, `name`, `names`, `taxon`, `taxa`
#'   or `species` (any case). Or the data frame returned by a previous dry
#'   run, recognised by its `status` column.
#' @param min_similarity Numeric in 0-1. Internal names scoring at least this
#'   against a name are examined as possible duplicates of it. Default `0.5`.
#' @param prefer Character vector of backbone codes, in the order in which they
#'   supply the name fields (authors, family, ...) when several match. Links
#'   are saved to all of them regardless. Default `c("wcvp", "apd")`.
#' @param dry_run Logical. If `TRUE` (default), nothing is written.
#' @param con_taxa Connection or pool to the taxa database, with write access
#'   when `dry_run = FALSE`. If `NULL`, calls [call.mydb.taxa()].
#'
#' @return A tibble with one row per name:
#'   \describe{
#'     \item{input_name}{The name as given.}
#'     \item{status}{`"ready"`, `"in_internal"` (exact internal match),
#'       `"similar_internal"` (internal spelling variant: same genus, nearly
#'       the same epithet),
#'       `"ambiguous"` (several exact hits in every backbone that has one),
#'       `"fuzzy_only"` (backbones have only approximate hits, likely a typo),
#'       `"not_found"`, `"missing_family"`; after a write, `"added"` or
#'       `"error"`.}
#'     \item{note}{Why a name is not ready, or what was adjusted.}
#'     \item{internal_match}{Best internal match and its score.}
#'     \item{names_from}{Backbone that supplied the name fields.}
#'     \item{tax_fam, tax_gen, tax_esp, tax_rank1, tax_name1, author1,
#'       tax_order, tax_famclass, tax_tax}{What will be written.}
#'     \item{links}{Backbone identifiers to link, as
#'       `"wcvp:12345; apd:678"`.}
#'     \item{backbone_status}{How each linked backbone places the name, e.g.
#'       `"apd: synonym of B | wcvp: Accepted"`.}
#'     \item{backbone_conflict}{`TRUE` when the backbones give the name
#'       different accepted names. The row stays `"ready"` - the name exists
#'       in both - and `note` starts with `CONFLICT`.}
#'     \item{n_synonymy_candidates, synonymy_candidates}{Internal taxa the
#'       backbones consider the same species: those linked to a name sharing
#'       its accepted name, and the accepted name itself when the name is a
#'       synonym, found by name even without a backbone link.}
#'     \item{idtax_n}{The new taxon's id, after a write.}
#'   }
#'
#' @seealso [launch_taxo_backbone_app()] to add a single taxon interactively,
#'   [get_taxon_backbone_links()] to check the links of an added taxon.
#'
#' @examples
#' \dontrun{
#' con_taxa <- call.mydb.taxa()
#' review <- add_taxa_from_backbones(
#'   c("Crabbea zambiana", "Justicia ukambensis"),
#'   con_taxa = con_taxa
#' )
#' table(review$status)
#'
#' # Or a list of names kept in a spreadsheet
#' review <- add_taxa_from_backbones(readxl::read_excel("new_names.xlsx"),
#'                                   con_taxa = con_taxa)
#'
#' # Optional: review in Excel, set status to anything but "ready" to skip a row
#' writexl::write_xlsx(review, "taxa_review.xlsx")
#' review <- readxl::read_excel("taxa_review.xlsx")
#'
#' added <- add_taxa_from_backbones(review, dry_run = FALSE, con_taxa = con_taxa)
#' }
#'
#' @export
add_taxa_from_backbones <- function(x,
                                    min_similarity = 0.5,
                                    prefer = c("wcvp", "apd"),
                                    dry_run = TRUE,
                                    con_taxa = NULL) {

  if (is.null(con_taxa)) con_taxa <- call.mydb.taxa()

  actual_con <- if (inherits(con_taxa, "Pool")) pool::poolCheckout(con_taxa) else con_taxa
  on.exit({
    if (inherits(con_taxa, "Pool")) pool::poolReturn(actual_con)
  }, add = TRUE)

  # A data frame with a status column is a review table coming back; any other
  # data frame is a list of names, e.g. a spreadsheet read with readxl
  if (is.data.frame(x) && !"status" %in% names(x)) x <- .batch_input_names(x)

  review <- if (is.data.frame(x)) {
    .check_batch_review(x)
  } else {
    .review_batch_names(x, min_similarity = min_similarity, prefer = prefer,
                        con = actual_con)
  }

  print(table(review$status))

  if (isTRUE(dry_run)) {
    cli::cli_alert_info(
      "Dry run: nothing written. Pass this table back with {.code dry_run = FALSE} to add the {sum(review$status == 'ready')} ready name{?s}."
    )
    return(review)
  }

  .write_batch_review(review, con = actual_con)
}


# Build the review table from a vector of names
.review_batch_names <- function(names, min_similarity, prefer, con) {

  names <- unique(stringr::str_squish(as.character(names)))
  names <- names[!is.na(names) & nzchar(names)]
  if (length(names) == 0) stop("No names given", call. = FALSE)

  review <- dplyr::tibble(
    input_name = names, status = NA_character_, note = NA_character_,
    internal_match = NA_character_, names_from = NA_character_,
    tax_fam = NA_character_, tax_gen = NA_character_, tax_esp = NA_character_,
    tax_rank1 = NA_character_, tax_name1 = NA_character_,
    author1 = NA_character_, tax_order = NA_character_,
    tax_famclass = NA_character_, tax_tax = NA_character_,
    links = NA_character_, backbone_status = NA_character_,
    backbone_conflict = FALSE, n_synonymy_candidates = 0L,
    synonymy_candidates = NA_character_, idtax_n = NA_integer_
  )

  # 1. Screen against the internal backbone. The trigram score of a whole name
  # is dominated by the genus, so any congener scores about 0.5: candidates
  # are fetched with it, then judged on the epithet by .compare_epithets()
  cli::cli_alert_info("Screening {length(names)} name{?s} against the internal backbone")
  internal <- match_taxonomic_names(names, min_similarity = min_similarity,
                                    max_matches = 10, con = con, verbose = FALSE)
  internal <- internal[!is.na(internal$idtax_n), , drop = FALSE]

  for (row in seq_along(names)) {
    cands <- internal[internal$input_name == names[row], , drop = FALSE]
    if (nrow(cands) == 0) next

    exact <- cands[cands$match_method %in% "exact", , drop = FALSE]
    if (nrow(exact) > 0) {
      review$status[row] <- "in_internal"
      review$internal_match[row] <- sprintf("%s (idtax_n %s)",
                                            exact$matched_name[1], exact$idtax_n[1])
      next
    }

    verdict <- vapply(cands$matched_name, .compare_epithets, character(1),
                      name = names[row], USE.NAMES = FALSE)
    describe <- function(i) {
      sprintf("%s (idtax_n %s, score %.2f)", cands$matched_name[i],
              cands$idtax_n[i], cands$match_score[i])
    }

    if (any(verdict == "near_duplicate")) {
      hits <- which(verdict == "near_duplicate")
      review$status[row] <- "similar_internal"
      review$internal_match[row] <- paste(vapply(hits, describe, character(1)),
                                          collapse = "; ")
    } else if (any(verdict == "rank_change")) {
      hits <- which(verdict == "rank_change")
      review$internal_match[row] <- paste(vapply(hits, describe, character(1)),
                                          collapse = "; ")
      review$note[row] <- paste0(
        "rank_change? same epithet at another rank: ",
        paste(cands$matched_name[hits], collapse = "; ")
      )
    }
  }

  # 2. Look up the remaining names in every backbone
  todo <- which(is.na(review$status))
  cli::cli_alert_info("Searching the backbones for {length(todo)} name{?s}")
  cli::cli_progress_bar("Searching backbones", total = length(todo))

  for (row in todo) {
    cli::cli_progress_update()
    name <- review$input_name[row]
    hits <- search_all_backbones(name, con)
    selected <- .auto_backbone_selection(hits, name)

    if (length(selected) == 0) {
      exact_rows <- hits$match_type == "exact" &
        tolower(hits$taxon_name) == tolower(name)
      review$status[row] <- if (any(exact_rows, na.rm = TRUE)) {
        "ambiguous"
      } else if (nrow(hits) > 0) {
        "fuzzy_only"
      } else {
        "not_found"
      }
      if (nrow(hits) > 0) {
        review$note[row] <- .append_note(review$note[row], paste(
          utils::head(unique(paste0(hits$backbone, ": ", hits$taxon_name, " ",
                                    ifelse(is.na(hits$authors), "", hits$authors))),
                      5),
          collapse = " | "
        ))
      }
      next
    }

    review$links[row] <- paste0(names(selected), ":", selected, collapse = "; ")

    # How each backbone places the name. They may disagree (A a synonym of B
    # in one, accepted or the other way round in another): every view is kept
    # and the disagreement flagged, never settled here
    placement <- .backbone_placement(hits, selected, con)
    review$backbone_status[row] <- paste(placement$label, collapse = " | ")
    review$backbone_conflict[row] <-
      length(unique(tolower(placement$accepted_name))) > 1
    if (review$backbone_conflict[row]) {
      review$note[row] <- .append_note(
        paste0("CONFLICT between backbones: ", review$backbone_status[row]),
        review$note[row]
      )
    }

    # Accepted names other than the name itself, looked up in the internal
    # backbone by name: a taxon there may have no link to that backbone yet
    others <- placement[placement$is_synonym, , drop = FALSE]
    accepted_internal <- NULL
    for (b in unique(others$accepted_name)) {
      found <- match_taxonomic_names(b, method = "exact", max_matches = 1,
                                     con = con, verbose = FALSE)
      found <- found[!is.na(found$idtax_n), , drop = FALSE]
      said_by <- paste(others$backbone[others$accepted_name == b], collapse = ", ")
      if (nrow(found) == 0) {
        review$note[row] <- .append_note(review$note[row], sprintf(
          "synonym of %s (%s), not in the internal backbone", b, said_by
        ))
      } else {
        review$note[row] <- .append_note(review$note[row], sprintf(
          "synonym of %s (%s), internal idtax_n %s", b, said_by, found$idtax_n[1]
        ))
        accepted_internal <- rbind(accepted_internal, data.frame(
          idtax_n = found$idtax_n[1],
          label = sprintf("%s (%s) [accepted name in %s]", found$matched_name[1],
                          found$idtax_n[1], said_by)
        ))
      }
    }

    # Name fields from the preferred backbone among those selected
    order_codes <- c(intersect(prefer, names(selected)),
                     setdiff(names(selected), prefer))
    src <- order_codes[1]
    hit <- hits[hits$backbone == src &
                  as.character(hits$external_id) == selected[[src]], ][1, ]

    infra <- !is.na(hit$infra_rank) && nzchar(trimws(hit$infra_rank))
    review$names_from[row] <- src
    review$tax_gen[row] <- hit$genus
    review$tax_esp[row] <- hit$species
    review$tax_fam[row] <- hit$family
    review$author1[row] <- hit$authors
    review$tax_rank1[row] <- if (infra) hit$infra_rank else NA_character_
    review$tax_name1[row] <- if (infra) hit$infra_epithet else NA_character_
    review$tax_tax[row] <- trimws(paste(hit$taxon_name,
                                        ifelse(is.na(hit$authors), "", hit$authors)))

    # Keep the hierarchy consistent: a genus already in the backbone keeps
    # its family, whatever this backbone says
    genus_fam <- .internal_genus_family(con, hit$genus)
    if (!is.na(genus_fam) && !identical(tolower(genus_fam), tolower(hit$family))) {
      review$note[row] <- .append_note(review$note[row], sprintf(
        "Family taken from internal genus (%s); %s says %s",
        genus_fam, src, hit$family
      ))
      review$tax_fam[row] <- genus_fam
    }

    fam <- .internal_family_hierarchy(con, review$tax_fam[row])
    if (is.null(fam)) {
      review$status[row] <- "missing_family"
      review$note[row] <- .append_note(review$note[row], sprintf(
        "Family %s not found (or without order/class) in the internal backbone",
        review$tax_fam[row]
      ))
      next
    }
    review$tax_fam[row] <- fam$tax_fam
    review$tax_order[row] <- fam$tax_order
    review$tax_famclass[row] <- fam$tax_famclass

    # Internal taxa the backbones consider the same species
    frames <- lapply(names(selected), function(code) {
      cands <- .backbone_synonymy_candidates(selected[[code]], code, con)
      if (is.null(cands) || nrow(cands) == 0) return(NULL)
      cands$backbone <- code
      cands$backbone_label <- code
      cands
    })
    cands <- .merge_synonymy_candidates(frames)
    labels <- character(0)
    if (!is.null(cands)) {
      labels <- stats::setNames(paste0(
        cands$tax_gen, " ", cands$tax_esp,
        ifelse(!is.na(cands$tax_nam01) & cands$tax_nam01 != "",
               paste0(" ", cands$tax_rank01, " ", cands$tax_nam01), ""),
        " (", cands$idtax_n, ") [", cands$sources, "]"
      ), cands$idtax_n)
    }
    if (!is.null(accepted_internal)) {
      extra <- accepted_internal[!as.character(accepted_internal$idtax_n) %in%
                                   names(labels), , drop = FALSE]
      labels <- c(labels, stats::setNames(extra$label, extra$idtax_n))
    }
    if (length(labels) > 0) {
      review$n_synonymy_candidates[row] <- length(labels)
      review$synonymy_candidates[row] <- paste(labels, collapse = "; ")
    }

    review$status[row] <- "ready"
  }
  cli::cli_progress_done()

  review
}


# The names column of a data frame that is not a review table: its only
# column, or else the one called input_name, name, taxon or species
.batch_input_names <- function(df) {
  if (ncol(df) == 1) return(as.character(df[[1]]))
  candidates <- c("input_name", "name", "names", "taxon", "taxa", "species")
  col <- names(df)[tolower(names(df)) %in% candidates]
  if (length(col) != 1) {
    stop("Cannot tell which column holds the names: pass a data frame with ",
         "one column, or one column named ",
         paste(candidates, collapse = ", "),
         " (or a review table from a dry run, which has a status column)",
         call. = FALSE)
  }
  as.character(df[[col]])
}


# A dry-run table coming back, possibly through a spreadsheet
.check_batch_review <- function(review) {
  needed <- c("input_name", "status", "tax_fam", "tax_gen", "tax_esp",
              "tax_rank1", "tax_name1", "author1", "tax_order",
              "tax_famclass", "tax_tax", "links")
  missing <- setdiff(needed, names(review))
  if (length(missing) > 0) {
    stop("Not a review table from add_taxa_from_backbones(); missing column(s): ",
         paste(missing, collapse = ", "), call. = FALSE)
  }
  review <- dplyr::as_tibble(review)
  # Spreadsheets turn NA into empty strings and ids into numbers
  review[needed] <- lapply(review[needed], function(v) {
    v <- as.character(v)
    v[!is.na(v) & !nzchar(trimws(v))] <- NA_character_
    v
  })
  if (!"idtax_n" %in% names(review)) review$idtax_n <- NA_integer_
  if (!"note" %in% names(review)) review$note <- NA_character_
  if (!"n_synonymy_candidates" %in% names(review)) review$n_synonymy_candidates <- 0L
  review
}


# Insert the ready rows, then link each to every backbone in `links`
.write_batch_review <- function(review, con) {

  ready <- which(review$status == "ready")
  if (length(ready) == 0) {
    cli::cli_alert_info("No row with status \"ready\": nothing to add")
    return(review)
  }

  cli::cli_alert_info("Adding {length(ready)} taxon/taxa")
  na_null <- function(v) if (is.na(v)) NULL else v

  for (row in ready) {
    r <- review[row, ]
    new_id <- tryCatch(
      .add_taxa_noninteractive(
        tax_gen = na_null(r$tax_gen), tax_esp = na_null(r$tax_esp),
        tax_fam = na_null(r$tax_fam), tax_order = na_null(r$tax_order),
        tax_famclass = na_null(r$tax_famclass),
        tax_rank1 = na_null(r$tax_rank1), tax_name1 = na_null(r$tax_name1),
        author1 = na_null(r$author1), tax_tax = na_null(r$tax_tax),
        con = con
      ),
      error = function(e) {
        review$status[row] <<- "error"
        review$note[row] <<- conditionMessage(e)
        cli::cli_alert_danger("{r$input_name}: {conditionMessage(e)}")
        NULL
      }
    )
    if (is.null(new_id)) next

    review$idtax_n[row] <- as.integer(new_id)
    review$status[row] <- "added"

    links <- .parse_batch_links(r$links)
    for (code in names(links)) {
      tryCatch(
        save_backbone_links(
          data.frame(idtax_n = as.integer(new_id), external_id = links[[code]],
                     match_type = "exact", match_score = 1, verified = TRUE,
                     stringsAsFactors = FALSE),
          code, con_taxa = con, replace = FALSE, verbose = FALSE
        ),
        error = function(e) {
          review$note[row] <<- paste0(
            ifelse(is.na(review$note[row]), "", paste0(review$note[row], "; ")),
            "link to ", code, " not saved: ", conditionMessage(e)
          )
          cli::cli_alert_warning("{r$input_name}: link to {code} not saved ({conditionMessage(e)})")
        }
      )
    }
  }

  n_added <- sum(review$status == "added")
  n_error <- sum(review$status == "error")
  cli::cli_alert_success("{n_added} taxon/taxa added")
  if (n_error > 0) cli::cli_alert_danger("{n_error} failed - see the note column")
  if (any(review$status == "added" & review$n_synonymy_candidates > 0, na.rm = TRUE)) {
    cli::cli_alert_info("Some added taxa have synonymy candidates: review the synonymy_candidates column")
  }

  review
}


# Is an internal name a spelling variant (epithets within one edit in four,
# so gender endings such as -ensis/-ense count) of `name`, or the same epithet at
# another rank? Only within the same genus: a genus alone, a congener with a
# different epithet, or the same epithet in another genus are other taxa.
# Returns "near_duplicate", "rank_change" or "none".
.compare_epithets <- function(matched, name) {
  parse <- function(x) {
    words <- strsplit(trimws(gsub("×", " ", tolower(x))), "\\s+")[[1]]
    words <- words[nzchar(words) & words != "x"]
    markers <- c("var.", "var", "subsp.", "subsp", "ssp.", "f.", "forma")
    list(genus = words[1], epithets = setdiff(words[-1], markers))
  }
  a <- parse(name)
  b <- parse(matched)

  if (length(b$epithets) == 0 || length(a$epithets) == 0) return("none")
  if (!identical(a$genus, b$genus)) return("none")

  if (length(a$epithets) == length(b$epithets)) {
    close <- mapply(function(x, y) {
      utils::adist(x, y)[1, 1] <= max(1, round(min(nchar(x), nchar(y)) / 4))
    }, a$epithets, b$epithets)
    return(if (all(close)) "near_duplicate" else "none")
  }

  # Last epithet only: a variety must not flag its own parent species
  if (identical(utils::tail(a$epithets, 1), utils::tail(b$epithets, 1))) {
    return("rank_change")
  }
  "none"
}


.append_note <- function(note, text) {
  if (is.na(note) || !nzchar(note)) text else paste(note, text, sep = "; ")
}


# One row per selected backbone: is the name a synonym there, and of what
.backbone_placement <- function(hits, selected, con) {
  rows <- lapply(names(selected), function(code) {
    hit <- hits[hits$backbone == code &
                  as.character(hits$external_id) == selected[[code]], ][1, ]
    acc_id <- hit$accepted_external_id
    is_synonym <- !is.na(acc_id) && nzchar(acc_id) &&
      !identical(as.character(acc_id), as.character(hit$external_id))
    accepted <- if (is_synonym) .backbone_name_by_id(acc_id, code, con) else NA
    if (is_synonym && is.na(accepted)) accepted <- paste0("id ", acc_id)
    status <- if (!is.na(hit$status_raw) && nzchar(hit$status_raw)) {
      hit$status_raw
    } else {
      hit$status
    }
    data.frame(
      backbone = code,
      is_synonym = is_synonym,
      accepted_name = if (is_synonym) accepted else hit$taxon_name,
      label = if (is_synonym) {
        sprintf("%s: synonym of %s", code, accepted)
      } else {
        sprintf("%s: %s", code, status)
      },
      stringsAsFactors = FALSE
    )
  })
  do.call(rbind, rows)
}


# Name of a backbone entry from its identifier, NA when not found
.backbone_name_by_id <- function(external_id, backbone, con) {
  info <- tryCatch(.backbone_info(backbone, con), error = function(e) NULL)
  if (is.null(info)) return(NA_character_)
  res <- tryCatch(
    .backbone_query(con, paste0(
      "SELECT taxon_name FROM ", .quote_backbone_view(info$names_view),
      " WHERE external_id = $1 LIMIT 1"),
      params = list(as.character(external_id))),
    error = function(e) NULL
  )
  if (is.null(res) || nrow(res) == 0) NA_character_ else res$taxon_name[1]
}


# "wcvp:123; apd:456" -> c(wcvp = "123", apd = "456")
.parse_batch_links <- function(links) {
  if (is.na(links) || !nzchar(trimws(links))) return(character(0))
  parts <- trimws(strsplit(links, ";", fixed = TRUE)[[1]])
  parts <- parts[nzchar(parts)]
  code <- trimws(sub(":.*$", "", parts))
  id <- trimws(sub("^[^:]*:", "", parts))
  stats::setNames(id, code)
}


# Family of an accepted genus of the internal backbone, NA if none
.internal_genus_family <- function(con, genus) {
  if (is.na(genus) || !nzchar(genus)) return(NA_character_)
  res <- DBI::dbGetQuery(con,
    "SELECT tax_fam FROM table_taxa
      WHERE LOWER(tax_gen) = LOWER($1) AND tax_level = 'genus'
        AND idtax_good_n IS NULL AND tax_fam IS NOT NULL
      LIMIT 1",
    params = list(genus))
  if (nrow(res) == 0) NA_character_ else res$tax_fam[1]
}


# Order and class of an accepted family, as the app reads them; NULL if the
# family is unknown or either is missing
.internal_family_hierarchy <- function(con, family) {
  if (is.na(family) || !nzchar(family)) return(NULL)
  res <- DBI::dbGetQuery(con,
    "SELECT f.tax_fam, COALESCE(p.tax_order, f.tax_order) AS tax_order,
            tc.tax_famclass
       FROM table_taxa f
       LEFT JOIN table_taxa p ON p.idtax_n = f.id_parent
       LEFT JOIN table_tax_famclass tc ON tc.id_tax_famclass = f.id_tax_famclass
      WHERE LOWER(f.tax_fam) = LOWER($1) AND f.tax_level = 'family'
        AND f.idtax_good_n IS NULL
      LIMIT 1",
    params = list(family))
  if (nrow(res) == 0 || is.na(res$tax_order[1]) || is.na(res$tax_famclass[1])) {
    return(NULL)
  }
  res[1, ]
}
