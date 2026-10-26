# NOT YET APPLIED. Written 2026-10-23.
#
# This file is not part of the package namespace. It is installed under
# inst/migrations/ so that what is done to the database stays readable.
#
# The problem (taxa database)
# ---------------------------
# Some genera exist several times at genus level in `table_taxa`, each copy
# hanging off a different family entry. Fuerstia is the case that raised it:
#
#   idtax_n  tax_fam    id_parent
#   321977   Labiatae   7933      (7933 Labiatae is a synonym of 351372)
#   354861   Lamiaceae  351372    (351372 Lamiaceae, accepted)
#
# The mechanism: a genus finds its parent by `tax_fam` (see `.parent_keys()` in
# R/taxa_hierarchy_links.R). Two spellings of one family, both present as
# family rows, give two parents, and every genus entered under both spellings
# ends up twice. Species follow their genus the same way, so a species may be
# duplicated under the two copies as well.
#
# duplicate_family_taxa.R does not cover this. It merges rows repeating the
# *same* name and refuses, on purpose, to merge across names. Here the names
# differ at family level and are equal at genus level.
#
# What the report classifies
# --------------------------
# Each group of genus rows sharing a name is put in one of these classes:
#
#   family_synonym   the rows' parent families resolve, through idtax_good_n,
#                    to the same accepted family (Fuerstia). Mergeable: keep
#                    the row under the accepted family.
#   same_family      the rows sit under the same family entry, or under two
#                    entries with the same name. Mergeable the same way; the
#                    family rows themselves are duplicate_family_taxa.R's job.
#   different_family the accepted families differ. Either a genus moved between
#                    families and the old row was never synonymised, or a true
#                    homonym. Not mine to decide: listed for review.
#   no_parent        at least one row has no id_parent, so the families cannot
#                    be compared. Listed for review.
#
# It also lists every synonym family that still has children. Moving those
# children to the accepted family is NOT automatically right: a family split
# (Flacourtiaceae into Salicaceae and Achariaceae, Sterculiaceae into
# Malvaceae...) has one idtax_good_n but its genera went to several families.
# Those genera need their family from a backbone, not from the synonymy.
#
# The first report (2026-10-23) found 1,750 genus names on 3,523 rows. Most of
# the "different_family" groups were not homonyms but old family names still
# accepted beside the current ones (Compositae and Asteraceae, Leguminosae-Pap.
# and Fabaceae...), plus 101 moss genera entered a second time under
# Asparagaceae. duplicate_genus_family_map.csv lists those pairs.
#
# The merge
# ---------
# For each line of the map, a genus copy under from_family is merged into the
# accepted copy under to_family. Its species are matched to the keeper's by
# epithet and author, and its infraspecific taxa by rank, epithet and author:
# a pair is merged, an unmatched child just follows its parent to the keeper.
#
# Authors decide two things (seen on the Labiatae rehearsal, 2026-10-23):
#   - different authors are different names. "ZZ auct." rows are invalid,
#     misapplied names and are never merged with the valid name; homonyms
#     (Clerodendrum fischeri Gürke / H.B.Naithani & Bennet) neither.
#   - the HMIG rows are author-less copies of JAN rows, with the same backbone
#     links and sometimes a wrong status (Hoslundia oppositifolia accepted in
#     HMIG, a synonym of H. opposita in JAN). The row with an author survives,
#     with its id and status, whichever genus copy it was under.
# A pair still undecidable (statuses disagree, authors on both sides or
# neither; or a name matching several rows) stays as two rows under the merged
# genus and is listed in $unresolved.
#
# A genus is skipped, and reported, when there are several accepted copies
# under to_family, or when its copy is a synonym of something other than the
# keeper.
#
# Merging follows duplicate_family_taxa.R, whose helpers it uses: every
# foreign key to table_taxa and every idtax column of the main database is
# repointed to the keeper, and only then is the duplicate deleted. Main
# database first, then the taxa database in one transaction per map line. The
# flat columns (tax_fam, tax_order, tax_famclass) of the keeper's whole subtree
# are then rewritten from its family row.
#
# To run:
#   source("inst/migrations/duplicate_family_taxa.R")   # shared helpers
#   source("inst/migrations/duplicate_genus_taxa.R")
#   con_taxa <- CafriplotsR::call.mydb.taxa()
#   con_main <- CafriplotsR::call.mydb()
#   map <- read_genus_family_map("inst/migrations/duplicate_genus_family_map.csv")
#
#   rep <- report_duplicate_genus_taxa(con_taxa, map = map)   # read-only
#   rep$groups            # one row per genus row involved, with its class
#   rep$species_overlap   # species present under several copies of a genus
#   rep$synonym_families  # synonym families that still have children
#   rep$family_pairs      # family pairs behind the duplicates, and whether
#                         # the map covers them
#
#   # rehearsal, one map line at a time
#   plan <- merge_duplicate_genus_taxa(con_taxa, con_main, map,
#                                      from_family = "Compositae")
#   plan$Compositae$skipped
#   # apply
#   merge_duplicate_genus_taxa(con_taxa, con_main, map,
#                              from_family = "Compositae", dry_run = FALSE)
#
# Take a dump of `table_taxa`, `taxa_backbone_link`, `table_traits_measures`
# and the main database's idtax columns before the first run with
# dry_run = FALSE. The repointing is reversible only from a backup.


# ---- Shared ------------------------------------------------------------------

# Connection from a connection or a pool; the caller returns it with on.exit
.dupgen_con <- function(con) {
  if (inherits(con, "Pool")) pool::poolCheckout(con) else con
}

.dupgen_ids <- function(x) paste(as.integer(x), collapse = ", ")

# Prefix for the followup rows the table_taxa archive trigger writes during
# this transaction (table_taxa_archive_trigger.R). A merge also leaves
# taxa_merge_map(from_id, to_id) in the session, from which the trigger records
# the replacement of each deleted row.
.dupgen_archive_label <- function(con) {
  DBI::dbGetQuery(con, "SELECT set_config('cafriplots.taxa_modif', 'taxa cleanup', true)")
  invisible(NULL)
}


# Every genus row whose name occurs more than once at genus level, with what
# its parent family resolves to and how much hangs off it.
.dupgen_rows <- function(con, genus = NULL) {
  out <- DBI::dbGetQuery(con, "
    WITH gen AS (
      SELECT idtax_n, idtax_good_n, tax_gen, tax_fam, tax_order, tax_source,
             id_parent
      FROM table_taxa
      WHERE tax_level = 'genus' AND tax_gen IS NOT NULL
    ),
    dup AS (
      SELECT lower(tax_gen) AS gkey FROM gen
      GROUP BY lower(tax_gen) HAVING count(*) > 1
    )
    SELECT g.idtax_n, g.idtax_good_n, g.tax_gen, g.tax_fam, g.tax_order,
           g.tax_source, g.id_parent,
           p.tax_fam AS parent_family,
           p.tax_level AS parent_level,
           p.idtax_good_n AS parent_good_n,
           COALESCE(p.idtax_good_n, p.idtax_n) AS parent_accepted_id,
           COALESCE(pa.tax_fam, p.tax_fam) AS parent_accepted_family,
           (pa.idtax_good_n IS NOT NULL) AS parent_chain,
           (SELECT count(*)::int FROM table_taxa c
             WHERE c.id_parent = g.idtax_n) AS n_children,
           (SELECT count(*)::int FROM table_taxa s
             WHERE s.idtax_good_n = g.idtax_n) AS n_synonyms_to_it,
           (SELECT count(*)::int FROM taxa_backbone_link l
             WHERE l.idtax_n = g.idtax_n) AS n_links
    FROM gen g
    JOIN dup ON lower(g.tax_gen) = dup.gkey
    LEFT JOIN table_taxa p  ON p.idtax_n = g.id_parent
    LEFT JOIN table_taxa pa ON pa.idtax_n = p.idtax_good_n
    ORDER BY lower(g.tax_gen), (g.idtax_good_n IS NOT NULL), g.idtax_n")

  if (!is.null(genus) && nrow(out) > 0) {
    out <- out[tolower(out$tax_gen) %in% tolower(genus), , drop = FALSE]
  }
  out
}


# Class and proposed keeper of one group of genus rows sharing a name.
#
# The keeper is the accepted row under an accepted family; among several, the
# one with the most children, then the lowest id. That is a proposal for the
# reader, not a decision: nothing is merged from here.
.dupgen_classify <- function(rows) {
  if (any(is.na(rows$id_parent))) {
    cls <- "no_parent"
  } else {
    fam_ids <- unique(rows$parent_accepted_id)
    fam_names <- unique(tolower(rows$parent_accepted_family))
    cls <- if (length(unique(rows$id_parent)) == 1 ||
               length(unique(tolower(rows$parent_family))) == 1) {
      "same_family"
    } else if (length(fam_ids) == 1 || length(fam_names) == 1) {
      "family_synonym"
    } else {
      "different_family"
    }
  }

  keeper <- NA_integer_
  if (cls %in% c("same_family", "family_synonym")) {
    ok <- is.na(rows$idtax_good_n) & !is.na(rows$id_parent) &
      is.na(rows$parent_good_n)
    if (!any(ok)) ok <- is.na(rows$idtax_good_n)
    if (any(ok)) {
      cand <- rows[ok, , drop = FALSE]
      keeper <- cand$idtax_n[order(-cand$n_children, cand$idtax_n)][1]
    }
  }

  list(class = cls, keeper = keeper)
}


# Species found under more than one row of the same genus name: these have to
# be merged too, or the genus merge leaves two copies of each side by side.
.dupgen_species_overlap <- function(con, genus_ids) {
  if (length(genus_ids) == 0) return(data.frame())
  sp <- DBI::dbGetQuery(con, sprintf("
    SELECT idtax_n, idtax_good_n, id_parent, tax_gen, tax_esp, tax_fam
    FROM table_taxa
    WHERE tax_level = 'species' AND id_parent IN (%s)", .dupgen_ids(genus_ids)))
  if (nrow(sp) == 0) return(sp)

  sp$key <- paste(tolower(sp$tax_gen), tolower(sp$tax_esp))
  n_parents <- tapply(sp$id_parent, sp$key, function(x) length(unique(x)))
  sp <- sp[sp$key %in% names(n_parents)[n_parents > 1], , drop = FALSE]
  sp[order(sp$key, !is.na(sp$idtax_good_n), sp$idtax_n),
     setdiff(names(sp), "key"), drop = FALSE]
}


# Synonym family rows that still have children in the tree.
.dupgen_synonym_families <- function(con) {
  DBI::dbGetQuery(con, "
    SELECT f.idtax_n, f.tax_fam, f.idtax_good_n,
           a.tax_fam AS accepted_family,
           count(c.idtax_n)::int AS n_children,
           count(c.idtax_n) FILTER (WHERE c.idtax_good_n IS NULL)::int
             AS n_accepted_children,
           count(c.idtax_n) FILTER (
             WHERE EXISTS (
               SELECT 1 FROM table_taxa twin
               WHERE twin.tax_level = c.tax_level
                 AND lower(twin.tax_gen) = lower(c.tax_gen)
                 AND twin.id_parent = f.idtax_good_n)
           )::int AS n_children_with_twin
    FROM table_taxa f
    JOIN table_taxa c ON c.id_parent = f.idtax_n
    LEFT JOIN table_taxa a ON a.idtax_n = f.idtax_good_n
    WHERE f.tax_level = 'family' AND f.idtax_good_n IS NOT NULL
    GROUP BY f.idtax_n, f.tax_fam, f.idtax_good_n, a.tax_fam
    ORDER BY n_children DESC, f.tax_fam")
}


# ---- Report ------------------------------------------------------------------

#' Report genera entered several times (read-only)
#'
#' @param con_taxa Taxa database connection or pool.
#' @param genus Optional character vector of genus names to restrict to.
#' @param map Optional family map from [read_genus_family_map()]; the family
#'   pairs it does not cover are then counted.
#'
#' @return Invisibly, a list: `groups` (one row per genus row involved, with
#'   `class` and `proposed_keeper`), `species_overlap`, `synonym_families` and
#'   `family_pairs`.
report_duplicate_genus_taxa <- function(con_taxa, genus = NULL, map = NULL) {
  con <- .dupgen_con(con_taxa)
  if (inherits(con_taxa, "Pool")) on.exit(pool::poolReturn(con), add = TRUE)

  cli::cli_h1("Genera entered more than once")
  rows <- .dupgen_rows(con, genus)

  groups <- rows
  if (nrow(rows) > 0) {
    key <- tolower(rows$tax_gen)
    cls <- lapply(split(rows, factor(key, levels = unique(key))),
                  .dupgen_classify)
    groups$class <- vapply(cls, `[[`, "", "class")[key]
    groups$proposed_keeper <- vapply(cls, function(x) as.integer(x$keeper),
                                     integer(1))[key]

    by_class <- table(vapply(cls, `[[`, "", "class"))
    cli::cli_alert_warning("{length(cls)} genus name{?s} on {nrow(rows)} rows")
    for (k in names(by_class)) cli::cli_alert_info("{k}: {by_class[[k]]}")
    if (any(rows$parent_chain, na.rm = TRUE)) {
      cli::cli_alert_warning("Some parent families are synonyms of synonyms: \\
                             see {.field parent_chain}")
    }
  } else {
    cli::cli_alert_success("No genus name occurs twice at genus level.")
  }

  overlap <- .dupgen_species_overlap(con, rows$idtax_n)
  if (nrow(overlap) > 0) {
    cli::cli_alert_warning("{length(unique(paste(overlap$tax_gen, overlap$tax_esp)))} \\
                           species name{?s} present under several copies of \\
                           their genus")
  }

  syn_fam <- .dupgen_synonym_families(con)
  if (nrow(syn_fam) > 0) {
    cli::cli_h2("Synonym families that still have children")
    cli::cli_alert_warning("{nrow(syn_fam)} famil{?y/ies}, \\
                           {sum(syn_fam$n_children)} child row{?s}, of which \\
                           {sum(syn_fam$n_children_with_twin)} also exist under \\
                           the accepted family")
  }

  pairs <- .dupgen_family_pairs(groups, map)
  if (!is.null(map) && nrow(pairs) > 0) {
    left <- pairs[!pairs$in_map, , drop = FALSE]
    cli::cli_h2("Family map")
    cli::cli_alert_info("{sum(pairs$n_genera[pairs$in_map])} genus name{?s} \\
                        covered by the map")
    if (nrow(left) > 0) {
      cli::cli_alert_warning("{sum(left$n_genera)} genus name{?s} on \\
                             {nrow(left)} family pair{?s} not covered: see \\
                             {.code $family_pairs[!$family_pairs$in_map, ]}")
    }
  }

  invisible(list(groups = groups, species_overlap = overlap,
                 synonym_families = syn_fam, family_pairs = pairs))
}


# Family names each duplicated genus sits under, counted by combination, and
# whether a map line covers the combination (both its families in it).
.dupgen_family_pairs <- function(groups, map = NULL) {
  if (nrow(groups) == 0) {
    return(data.frame(pair = character(), n_genera = integer(),
                      in_map = logical()))
  }
  fams <- ifelse(is.na(groups$parent_family), "(no parent)", groups$parent_family)
  pair <- tapply(fams, tolower(groups$tax_gen),
                 function(x) paste(sort(unique(x)), collapse = " | "))
  n <- table(pair)
  out <- data.frame(pair = names(n), n_genera = as.integer(n),
                    stringsAsFactors = FALSE)

  out$in_map <- if (is.null(map)) NA else vapply(out$pair, function(p) {
    set <- tolower(strsplit(p, " | ", fixed = TRUE)[[1]])
    any(tolower(map$from_family) %in% set & tolower(map$to_family) %in% set)
  }, logical(1))
  out[order(-out$n_genera, out$pair), , drop = FALSE]
}


# ---- Family map ----------------------------------------------------------------

.dupgen_kinds <- c("rename", "absorbed", "split", "misplaced")

#' Read and check the family map
#'
#' @param path CSV with columns from_family, to_family, kind (and an optional
#'   note). Lines starting with `#` are ignored.
#' @return Data frame, one row per map line.
read_genus_family_map <- function(
    path = "inst/migrations/duplicate_genus_family_map.csv") {
  map <- utils::read.csv(path, stringsAsFactors = FALSE, strip.white = TRUE,
                         comment.char = "#", na.strings = "")
  miss <- setdiff(c("from_family", "to_family", "kind"), names(map))
  if (length(miss) > 0) {
    cli::cli_abort("The family map lacks column{?s} {.field {miss}}.")
  }
  bad <- setdiff(map$kind, .dupgen_kinds)
  if (length(bad) > 0) {
    cli::cli_abort("Unknown kind{?s} {.val {bad}}: use {.val {(.dupgen_kinds)}}.")
  }
  dup <- duplicated(tolower(paste(map$from_family, map$to_family)))
  if (any(dup)) {
    cli::cli_abort("Repeated map line{?s}: {.val {map$from_family[dup]}}.")
  }
  map
}


# ---- Planning --------------------------------------------------------------------

# Genus rows sitting, directly or through a synonym family, under any of these
# families. Same columns as .dupgen_rows(), without the duplicate filter: a
# genus with no copy under the target family is still needed, to move it.
.dupgen_genera_of <- function(con, families) {
  fams <- paste(DBI::dbQuoteString(con, tolower(unique(families))),
                collapse = ", ")
  DBI::dbGetQuery(con, sprintf("
    SELECT g.idtax_n, g.idtax_good_n, g.tax_gen, g.tax_fam, g.id_parent,
           p.tax_fam AS parent_family,
           p.idtax_good_n AS parent_good_n,
           COALESCE(p.idtax_good_n, p.idtax_n) AS parent_accepted_id,
           COALESCE(pa.tax_fam, p.tax_fam) AS parent_accepted_family,
           (SELECT count(*)::int FROM table_taxa c
             WHERE c.id_parent = g.idtax_n) AS n_children
    FROM table_taxa g
    JOIN table_taxa p ON p.idtax_n = g.id_parent
    LEFT JOIN table_taxa pa ON pa.idtax_n = p.idtax_good_n
    WHERE g.tax_level = 'genus' AND g.tax_gen IS NOT NULL
      AND (lower(p.tax_fam) IN (%s) OR lower(pa.tax_fam) IN (%s))
    ORDER BY g.tax_gen, g.idtax_n", fams, fams))
}


# Which genus rows of `from` go into which keeper under `to`, which have no
# copy there (`rest`), and which are left alone and why. Pure: works on the
# output of .dupgen_genera_of(). `from == to` merges copies under one name.
.dupgen_plan_genera <- function(genera, from, to, kind, genus = NULL) {
  low <- function(x) tolower(trimws(x))
  same <- low(from) == low(to)
  pick <- if (same) {
    low(genera$parent_accepted_family) == low(to)
  } else {
    low(genera$parent_family) == low(from)
  }
  pick[is.na(pick)] <- FALSE
  src <- genera[pick, , drop = FALSE]
  if (!is.null(genus)) src <- src[low(src$tax_gen) %in% low(genus), , drop = FALSE]

  merges  <- data.frame(tax_gen = character(), from_id = integer(),
                        to_id = integer(), stringsAsFactors = FALSE)
  rest    <- data.frame(tax_gen = character(), idtax_n = integer(),
                        stringsAsFactors = FALSE)
  skipped <- data.frame(tax_gen = character(), idtax_n = integer(),
                        why = character(), stringsAsFactors = FALSE)
  skip <- function(g, ids, why) {
    skipped <<- rbind(skipped, data.frame(tax_gen = g, idtax_n = as.integer(ids),
                                          why = why, stringsAsFactors = FALSE))
  }

  for (gk in unique(low(src$tax_gen))) {
    copies <- src[low(src$tax_gen) == gk, , drop = FALSE]
    label  <- copies$tax_gen[1]

    if (kind == "split" && is.null(genus)) {
      skip(label, copies$idtax_n, "split family: name the genus to merge it")
      next
    }

    if (same) {
      acc <- copies[is.na(copies$idtax_good_n), , drop = FALSE]
      if (nrow(acc) == 0) {
        skip(label, copies$idtax_n, "no accepted copy")
        next
      }
      top <- acc[is.na(acc$parent_good_n), , drop = FALSE]
      if (nrow(top) == 0) top <- acc
      keeper <- top$idtax_n[order(-top$n_children, top$idtax_n)][1]
      dupes  <- copies[copies$idtax_n != keeper, , drop = FALSE]
    } else {
      twins <- genera[low(genera$tax_gen) == gk &
                        !genera$idtax_n %in% copies$idtax_n &
                        is.na(genera$idtax_good_n) &
                        (low(genera$parent_family) %in% low(to) |
                           low(genera$parent_accepted_family) %in% low(to)), ,
                      drop = FALSE]
      if (nrow(twins) > 1) {
        top <- twins[is.na(twins$parent_good_n), , drop = FALSE]
        if (nrow(top) >= 1) twins <- top
      }
      if (nrow(twins) > 1) {
        skip(label, copies$idtax_n, sprintf(
          "several accepted copies under %s (%s)", to, .dupgen_ids(twins$idtax_n)))
        next
      }
      # No accepted copy under `to`, but one that is a synonym of the same
      # genus as the copies (Notonia: both copies synonyms of Kleinia): the
      # same name with the same status, so the same merge.
      if (nrow(twins) == 0) {
        goods <- unique(copies$idtax_good_n)
        if (length(goods) == 1 && !is.na(goods)) {
          twins <- genera[low(genera$tax_gen) == gk &
                            !genera$idtax_n %in% copies$idtax_n &
                            genera$idtax_good_n %in% goods &
                            (low(genera$parent_family) %in% low(to) |
                               low(genera$parent_accepted_family) %in% low(to)), ,
                          drop = FALSE]
        }
        if (nrow(twins) != 1) {
          rest <- rbind(rest, data.frame(tax_gen = label, idtax_n = copies$idtax_n,
                                         stringsAsFactors = FALSE))
          next
        }
      }
      keeper <- twins$idtax_n[1]
      keeper_good <- twins$idtax_good_n[1]
      dupes  <- copies
    }

    for (i in seq_len(nrow(dupes))) {
      good <- dupes$idtax_good_n[i]
      if (is.na(good) || good == keeper ||
          (!same && !is.na(keeper_good) && good == keeper_good)) {
        merges <- rbind(merges, data.frame(tax_gen = label,
                                           from_id = dupes$idtax_n[i],
                                           to_id = keeper,
                                           stringsAsFactors = FALSE))
      } else {
        skip(label, dupes$idtax_n[i], sprintf(
          "synonym of %d, not of the copy kept (%d)", good, keeper))
      }
    }
  }

  list(merges = merges, rest = rest, skipped = skipped)
}


# Rank written without dots or spaces, so "var." and "var" agree
.dupgen_norm_rank <- function(x) {
  gsub("[. ]", "", tolower(ifelse(is.na(x), "", x)))
}

# Author reduced for comparison: lower case, no spaces or dots. NA when absent.
.dupgen_norm_author <- function(x) {
  x <- gsub("[. ]", "", tolower(trimws(x)))
  ifelse(is.na(x) | !nzchar(x), NA_character_, x)
}

# Infraspecific name as a comparison key, both levels: "subsp. myricoides" and
# "subsp. myricoides var. discolor" hang off the same species and differ only
# at the second. NA when the row has no infraspecific name.
.dupgen_infra_key <- function(rank1, nam1, rank2 = NA, nam2 = NA) {
  low <- function(x) tolower(trimws(ifelse(is.na(x), "", x)))
  ifelse(is.na(nam1) | !nzchar(trimws(nam1)), NA_character_,
         paste(.dupgen_norm_rank(rank1), low(nam1),
               .dupgen_norm_rank(rank2), low(nam2)))
}

# A misapplied name ("auct.", "sensu auct. non ..."): a concept of its own,
# never the same taxon as the name with an author.
.dupgen_is_auct <- function(x) !is.na(x) & grepl("auct", tolower(x))

# Pair the children of each merged parent with the other parent's children of
# the same name. Pure. `parents` has from_id, to_id and root (the genus being
# merged); `kids` has idtax_n, idtax_good_n, id_parent, tax_esp, tax_rank01,
# tax_nam01, tax_rank02, tax_nam02 and author.
#
# Same name means same epithet (and rank) and same author, or an author on one
# side only. Different authors are homonyms or misapplications, kept apart.
#
# Which row survives: the one with an author - the curated entry, the other
# being an author-less copy (the HMIG rows) - with its id and its status; with
# authors on both sides or neither, the keeper's side. A pair whose statuses
# disagree with nobody to break the tie, or a name matching several rows, is
# not merged.
#
# Returns the merges (from_id, to_id, root, rule) and the pairs left alone
# (root, why).
.dupgen_match_children <- function(parents, kids, level = c("species", "infra")) {
  level <- match.arg(level)
  merges <- data.frame(from_id = integer(), to_id = integer(),
                       root = integer(), rule = character(),
                       stringsAsFactors = FALSE)
  unresolved <- data.frame(root = integer(), why = character(),
                           stringsAsFactors = FALSE)
  if (nrow(parents) == 0 || nrow(kids) == 0) {
    return(list(merges = merges, unresolved = unresolved))
  }

  kids$key <- if (level == "species") {
    tolower(trimws(kids$tax_esp))
  } else {
    .dupgen_infra_key(kids$tax_rank01, kids$tax_nam01,
                      kids$tax_rank02, kids$tax_nam02)
  }
  if (!"author" %in% names(kids)) kids$author <- NA_character_
  kids$auct <- .dupgen_is_auct(kids$author)
  kids$au <- .dupgen_norm_author(kids$author)

  same_id <- function(p, q) !is.na(p) && !is.na(q) && p == q
  compatible <- function(x, y) {
    x$auct == y$auct && (is.na(x$au) || is.na(y$au) || x$au == y$au)
  }
  agree <- function(x, y) {
    (is.na(x$idtax_good_n) && is.na(y$idtax_good_n)) ||
      same_id(x$idtax_good_n, y$idtax_good_n) ||
      same_id(x$idtax_good_n, y$idtax_n) || same_id(y$idtax_good_n, x$idtax_n)
  }

  for (i in seq_len(nrow(parents))) {
    a <- kids[kids$id_parent == parents$from_id[i] & !is.na(kids$key), , drop = FALSE]
    b <- kids[kids$id_parent == parents$to_id[i] & !is.na(kids$key), , drop = FALSE]
    if (nrow(a) == 0 || nrow(b) == 0) next

    problems <- character()
    pairs <- list()
    for (j in seq_len(nrow(a))) {
      x <- a[j, ]
      cand <- b[b$key == x$key, , drop = FALSE]
      if (nrow(cand) == 0) next
      cand <- cand[vapply(seq_len(nrow(cand)),
                          function(k) compatible(x, cand[k, ]), logical(1)), ,
                   drop = FALSE]
      # several of the same name: one with the very same author settles it
      if (nrow(cand) > 1 && !is.na(x$au)) {
        exact <- cand[!is.na(cand$au) & cand$au == x$au, , drop = FALSE]
        if (nrow(exact) == 1) cand <- exact
      }
      if (nrow(cand) == 0) next
      if (nrow(cand) > 1) {
        problems <- c(problems, sprintf("%s %s matches %s", level, x$idtax_n,
                                        .dupgen_ids(cand$idtax_n)))
        next
      }
      pairs[[length(pairs) + 1]] <- list(x = x, y = cand[1, ])
    }

    # a row of the keeper's side claimed twice
    ys <- vapply(pairs, function(p) p$y$idtax_n, integer(1))
    twice <- unique(ys[duplicated(ys)])
    if (length(twice) > 0) {
      problems <- c(problems, sprintf("%s %s matches several rows", level,
                                      .dupgen_ids(twice)))
    }

    rows <- list()
    for (p in pairs) {
      x <- p$x
      y <- p$y
      if (y$idtax_n %in% twice) next
      x_only <- !is.na(x$au) && is.na(y$au)
      y_only <- is.na(x$au) && !is.na(y$au)

      if (agree(x, y)) {
        keep <- if (x_only) x else y
        rule <- if (x_only) "same status, author kept" else "same status"
      } else if (x_only || y_only) {
        keep <- if (x_only) x else y
        rule <- "status of the row with an author"
      } else {
        problems <- c(problems, sprintf("%s copies disagree on status: %d/%d",
                                        level, x$idtax_n, y$idtax_n))
        next
      }
      lose <- if (identical(keep$idtax_n, x$idtax_n)) y else x
      # the survivor pointing at the row it absorbs would become its own synonym
      if (same_id(keep$idtax_good_n, lose$idtax_n)) {
        problems <- c(problems, sprintf("%s %d is a synonym of its copy %d", level,
                                        keep$idtax_n, lose$idtax_n))
        next
      }
      rows[[length(rows) + 1]] <- data.frame(
        from_id = lose$idtax_n, to_id = keep$idtax_n, root = parents$root[i],
        rule = rule, stringsAsFactors = FALSE)
    }

    # An undecidable pair stays as two rows under the merged parent - no worse
    # than today - and is listed; it does not hold back the rest of the genus.
    if (length(problems) > 0) {
      unresolved <- rbind(unresolved, data.frame(root = parents$root[i],
                                                 why = problems,
                                                 stringsAsFactors = FALSE))
    }
    if (length(rows) > 0) merges <- rbind(merges, do.call(rbind, rows))
  }
  list(merges = merges, unresolved = unresolved)
}


.dupgen_children <- function(con, parent_ids) {
  if (length(parent_ids) == 0) {
    return(data.frame(idtax_n = integer(), idtax_good_n = integer(),
                      id_parent = integer(), tax_esp = character(),
                      tax_rank01 = character(), tax_nam01 = character(),
                      tax_rank02 = character(), tax_nam02 = character(),
                      author = character()))
  }
  # The author of the row's own rank: infraspecific rows carry theirs in
  # author2 or author3, with author1 sometimes repeating the species'.
  DBI::dbGetQuery(con, sprintf("
    SELECT idtax_n, idtax_good_n, id_parent, tax_esp, tax_rank01, tax_nam01,
           tax_rank02, tax_nam02,
           coalesce(author3, author2, author1) AS author
    FROM table_taxa WHERE id_parent IN (%s)", .dupgen_ids(unique(parent_ids))))
}


# The whole plan for one map line: genus merges, then species and
# infraspecific pairs under them. Pairs that cannot be decided are left as two
# rows and listed in $unresolved.
.dupgen_plan_line <- function(con, from, to, kind, genus = NULL) {
  genera <- .dupgen_genera_of(con, c(from, to))
  plan <- .dupgen_plan_genera(genera, from, to, kind, genus)
  gm <- plan$merges

  sp_parents <- data.frame(from_id = gm$from_id, to_id = gm$to_id,
                           root = gm$from_id)
  sp_kids <- .dupgen_children(con, c(gm$from_id, gm$to_id))
  sp <- .dupgen_match_children(sp_parents, sp_kids, "species")

  in_parents <- sp$merges
  in_kids <- .dupgen_children(con, c(in_parents$from_id, in_parents$to_id))
  infra <- .dupgen_match_children(in_parents, in_kids, "infra")

  left <- rbind(sp$unresolved, infra$unresolved)
  plan$unresolved <- data.frame(tax_gen = gm$tax_gen[match(left$root, gm$from_id)],
                                why = left$why, stringsAsFactors = FALSE)

  plan$species <- sp$merges[, c("from_id", "to_id", "rule"), drop = FALSE]
  plan$infra <- infra$merges[, c("from_id", "to_id", "rule"), drop = FALSE]
  plan$all <- rbind(gm[, c("from_id", "to_id")],
                    plan$species[, c("from_id", "to_id")],
                    plan$infra[, c("from_id", "to_id")])
  plan
}


#' Show the species behind a skipped genus (read-only)
#'
#' Every species and infraspecific row under any copy of these genera whose
#' name occurs more than once across the copies, side by side: under which
#' genus copy and family, with what status, author, source and backbone links.
#' What `$skipped` only names by id.
#'
#' @param con_taxa Taxa database connection or pool.
#' @param genus Character vector of genus names.
#' @return Data frame, one row per taxon, grouped by name.
explain_duplicate_genus_conflicts <- function(con_taxa, genus) {
  con <- .dupgen_con(con_taxa)
  if (inherits(con_taxa, "Pool")) on.exit(pool::poolReturn(con), add = TRUE)

  gens <- paste(DBI::dbQuoteString(con, tolower(unique(genus))), collapse = ", ")
  out <- DBI::dbGetQuery(con, sprintf("
    WITH kids AS (
      SELECT c.*, g.idtax_n AS genus_id, f.tax_fam AS genus_family
      FROM table_taxa g
      JOIN table_taxa f ON f.idtax_n = g.id_parent
      JOIN table_taxa c ON c.id_parent = g.idtax_n
      WHERE g.tax_level = 'genus' AND lower(g.tax_gen) IN (%s)
      UNION ALL
      SELECT i.*, g.idtax_n, f.tax_fam
      FROM table_taxa g
      JOIN table_taxa f ON f.idtax_n = g.id_parent
      JOIN table_taxa c ON c.id_parent = g.idtax_n
      JOIN table_taxa i ON i.id_parent = c.idtax_n
      WHERE g.tax_level = 'genus' AND lower(g.tax_gen) IN (%s)
    )
    SELECT k.tax_gen, k.tax_esp, k.tax_rank01, k.tax_nam01, k.tax_rank02,
           k.tax_nam02,
           k.idtax_n, k.genus_id, k.genus_family,
           CASE WHEN k.idtax_good_n IS NULL THEN 'accepted' ELSE 'synonym' END
             AS status,
           k.idtax_good_n,
           concat_ws(' ', a.tax_gen, a.tax_esp, a.tax_rank01, a.tax_nam01,
                     a.tax_rank02, a.tax_nam02) AS accepted_name,
           coalesce(k.author3, k.author2, k.author1) AS author,
           k.tax_source,
           (SELECT string_agg(b.code || ':' || l.external_id, '; ')
              FROM taxa_backbone_link l
              JOIN backbone_list b ON b.id_backbone = l.id_backbone
             WHERE l.idtax_n = k.idtax_n) AS links
    FROM kids k
    LEFT JOIN table_taxa a ON a.idtax_n = k.idtax_good_n", gens, gens))
  if (nrow(out) == 0) return(out)

  key <- paste(tolower(out$tax_gen), tolower(out$tax_esp),
               .dupgen_infra_key(out$tax_rank01, out$tax_nam01,
                                 out$tax_rank02, out$tax_nam02))
  out <- out[key %in% key[duplicated(key)], , drop = FALSE]
  key <- key[key %in% key[duplicated(key)]]
  out[order(key, out$genus_family, out$idtax_n), , drop = FALSE]
}


# ---- Families split in several --------------------------------------------------------
#
# A split family (Flacourtiaceae, Scrophulariaceae s.l., Euphorbiaceae s.l...)
# has no single successor, so neither its map line nor its synonymy can say
# where a genus goes. The backbone can: review_family_genera() asks it, genus
# by genus, and proposes; apply_family_review() runs the merge with the
# proposals the reader kept. It works for any family, not only split ones.

#' Where each genus of a family belongs, per a backbone (read-only)
#'
#' @param con_taxa Taxa database connection or pool.
#' @param from_family Family whose genera are reviewed.
#' @param backbone Backbone code, `"wcvp"` by default.
#' @return Data frame, one row per genus row under `from_family`: its copies
#'   elsewhere, the backbone's family for the genus name, and `action`:
#'   `stays`, `merge` (a copy exists under the backbone's family), `move`
#'   (no copy, one accepted family row to move it to), or `check: ...`.
review_family_genera <- function(con_taxa, from_family, backbone = "wcvp",
                                 allow_ferns = FALSE) {
  con <- .dupgen_con(con_taxa)
  if (inherits(con_taxa, "Pool")) on.exit(pool::poolReturn(con), add = TRUE)
  low <- function(x) tolower(trimws(x))

  # WCVP classifies ferns after Christenhusz & Chase (2014): a broad
  # Polypodiaceae and Aspleniaceae, no Dryopteridaceae. The internal backbone
  # follows PPG I (decided 2026-10-23, after this review moved 92
  # Dryopteridaceae genera into Polypodiaceae and they had to be moved back),
  # so a fern family's backbone proposals are not to be applied as they come.
  cls <- DBI::dbGetQuery(con, sprintf(
    "SELECT DISTINCT tax_famclass FROM table_taxa
     WHERE tax_level = 'family' AND lower(tax_fam) = lower(%s)",
    DBI::dbQuoteString(con, from_family)))$tax_famclass
  if (any(.dupgen_is_fern_class(cls)) && !allow_ferns) {
    cli::cli_abort(c(
      "{from_family} is a fern or lycophyte family ({cls}).",
      "i" = "WCVP's fern families are not PPG I, which the internal backbone \\
             follows. Settle these genera by hand, or pass \\
             {.code allow_ferns = TRUE} and check every proposal against PPG I."))
  }

  genera <- .dupgen_genera_of(con, from_family)
  genera <- genera[low(genera$parent_family) == low(from_family), , drop = FALSE]
  if (nrow(genera) == 0) {
    cli::cli_alert_info("No genus under {from_family}.")
    return(invisible(genera))
  }
  names_sql <- paste(DBI::dbQuoteString(con, unique(genera$tax_gen)), collapse = ", ")

  # The backbone's genus-rank names; homonyms give several rows
  info <- CafriplotsR:::.backbone_info(backbone, con)
  view <- CafriplotsR:::.quote_backbone_view(info$names_view)
  bb <- DBI::dbGetQuery(con, sprintf("
    SELECT genus, family, status, authors FROM %s
    WHERE lower(rank) = 'genus' AND genus IN (%s)", view, names_sql))

  # Every other genus row of the same names, with its family
  copies <- DBI::dbGetQuery(con, sprintf("
    SELECT g.idtax_n, g.tax_gen, g.idtax_good_n, f.tax_fam AS family
    FROM table_taxa g JOIN table_taxa f ON f.idtax_n = g.id_parent
    WHERE g.tax_level = 'genus' AND g.tax_gen IN (%s)", names_sql))

  fam_rows <- DBI::dbGetQuery(con, "
    SELECT lower(tax_fam) AS fam, count(*)::int AS n FROM table_taxa
    WHERE tax_level = 'family' AND idtax_good_n IS NULL GROUP BY 1")

  # Second source, for a genus name the backbone does not hold at genus rank:
  # the families of the backbone names its species are linked to.
  kids_fam <- DBI::dbGetQuery(con, sprintf("
    SELECT c.id_parent, v.family, count(*)::int AS n
    FROM table_taxa c
    JOIN taxa_backbone_link l ON l.idtax_n = c.idtax_n AND l.id_backbone = %d
    JOIN %s v ON v.external_id = l.external_id
    WHERE c.id_parent IN (%s)
    GROUP BY 1, 2", as.integer(info$id_backbone), view,
    .dupgen_ids(genera$idtax_n)))

  out <- genera[, c("idtax_n", "tax_gen", "idtax_good_n", "n_children")]
  out$backbone_family <- NA_character_
  out$backbone_status <- NA_character_
  out$source <- NA_character_
  out$copies <- NA_character_
  out$action <- NA_character_
  candidates <- vector("list", nrow(out))

  # What to do once the family is known
  decide <- function(i, fam) {
    other <- copies[copies$tax_gen == out$tax_gen[i] &
                      copies$idtax_n != out$idtax_n[i], , drop = FALSE]
    if (low(fam) == low(from_family)) return("stays")
    if (any(low(other$family) == low(fam) & is.na(other$idtax_good_n))) {
      return("merge")
    }
    n <- fam_rows$n[fam_rows$fam == low(fam)]
    if (length(n) == 0) return(sprintf("check: no family row for %s", fam))
    if (n > 1) return(sprintf("check: %d accepted family rows for %s", n, fam))
    "move"
  }

  for (i in seq_len(nrow(out))) {
    g <- out$tax_gen[i]
    hits <- bb[bb$genus == g, , drop = FALSE]
    acc <- hits[hits$status == "accepted", , drop = FALSE]
    pick <- if (nrow(acc) > 0) acc else hits
    fams <- unique(pick$family)

    other <- copies[copies$tax_gen == g & copies$idtax_n != out$idtax_n[i], ,
                    drop = FALSE]
    if (nrow(other) > 0) {
      out$copies[i] <- paste(sprintf("%s:%d%s", other$family, other$idtax_n,
                                     ifelse(is.na(other$idtax_good_n), "", " (syn)")),
                             collapse = "; ")
    }
    if (length(fams) == 0) {
      kf <- kids_fam[kids_fam$id_parent == out$idtax_n[i], , drop = FALSE]
      if (length(unique(kf$family)) == 1) {
        out$backbone_family[i] <- kf$family[1]
        out$source[i] <- sprintf("%d linked species", sum(kf$n))
        out$action[i] <- decide(i, kf$family[1])
      } else if (nrow(kf) > 1) {
        out$backbone_family[i] <- paste(unique(kf$family), collapse = " | ")
        out$source[i] <- "linked species"
        out$action[i] <- "check: species linked in several families"
      } else {
        out$action[i] <- "check: not in the backbone"
      }
      next
    }
    if (length(fams) > 1) {
      out$backbone_family[i] <- paste(fams, collapse = " | ")
      out$source[i] <- "genus name"
      out$action[i] <- "check: homonyms in several families"
      candidates[[i]] <- fams
      next
    }
    out$backbone_family[i] <- fams
    out$backbone_status[i] <- if (nrow(acc) > 0) "accepted" else unique(pick$status)[1]
    out$source[i] <- "genus name"
    out$action[i] <- decide(i, fams)
  }

  # Homonyms: the genus under this family is the one whose family is among
  # those the family's other genera go to (Samyda: Salicaceae, not Meliaceae).
  # Settled only when exactly one candidate qualifies.
  successors <- unique(low(c(from_family,
    out$backbone_family[!grepl("^check", out$action) & !is.na(out$action)])))
  for (i in which(lengths(candidates) > 0)) {
    keep <- candidates[[i]][low(candidates[[i]]) %in% successors]
    if (length(keep) == 1) {
      out$backbone_family[i] <- keep
      out$source[i] <- "genus name, homonym settled by the family's other genera"
      out$action[i] <- decide(i, keep)
    }
  }

  cli::cli_h2("{from_family}: {nrow(out)} genus row{?s}")
  tab <- table(sub(":.*", "", out$action))
  for (k in names(tab)) cli::cli_alert_info("{k}: {tab[[k]]}")
  out[order(out$action, out$backbone_family, out$tax_gen), , drop = FALSE]
}


# Classes as table_taxa writes them. Ferns are "Pteropsida" there, which a
# pattern on "pterid" misses - it did, once, on 2026-10-23.
.dupgen_is_fern_class <- function(cls) {
  grepl("pterop|pterid|polypodiop|lycopod|lycops|equiset|psilot",
        tolower(ifelse(is.na(cls), "", cls)))
}

# Seed plants: the only classes whose families the backbone's genus families
# can be compared with. Anything else - Musci, Algae, Fungi, Lichens,
# Marchantiomorpha, Charophyta, or no class - is not.
.dupgen_is_seed_class <- function(cls) {
  grepl("magnoliops|liliops|pinops|gnetops|cycadops|ginkgo|coniferops|spermat",
        tolower(ifelse(is.na(cls), "", cls)))
}


#' What to do with each genus still entered under several families (read-only)
#'
#' For the long tail left once the map lines are done - pairs of one to four
#' genera each, too many to map - the backbone decides genus by genus: the
#' accepted copy under the backbone's family is kept and the copies under
#' other families are merged into it. A name the backbone holds in several
#' families is a set of homonyms and is left apart; fern and lycophyte copies
#' (PPG I, not the backbone's families) and names outside the backbone
#' (mosses, liverworts, algae) are left for a decision.
#'
#' @param con_taxa Taxa database connection or pool.
#' @param rep Output of report_duplicate_genus_taxa().
#' @param backbone Backbone code.
#' @return Data frame, one row per genus row, with `backbone_family`,
#'   `keeper` and `action`: `keep`, `merge`, `homonyms` or `check: ...`.
review_remaining_duplicates <- function(con_taxa, rep, backbone = "wcvp") {
  con <- .dupgen_con(con_taxa)
  if (inherits(con_taxa, "Pool")) on.exit(pool::poolReturn(con), add = TRUE)
  low <- function(x) tolower(trimws(x))

  g <- rep$groups[rep$groups$class %in% c("different_family", "family_synonym"), ,
                  drop = FALSE]
  if (nrow(g) == 0) {
    cli::cli_alert_success("No genus left under several families.")
    return(invisible(g))
  }
  names_sql <- paste(DBI::dbQuoteString(con, unique(g$tax_gen)), collapse = ", ")
  info <- CafriplotsR:::.backbone_info(backbone, con)
  view <- CafriplotsR:::.quote_backbone_view(info$names_view)
  bb <- DBI::dbGetQuery(con, sprintf("
    SELECT genus, family, status FROM %s
    WHERE lower(rank) = 'genus' AND genus IN (%s)", view, names_sql))
  cls <- DBI::dbGetQuery(con, "
    SELECT lower(tax_fam) AS fam, max(tax_famclass) AS cls FROM table_taxa
    WHERE tax_level = 'family' GROUP BY 1")

  g$family <- ifelse(is.na(g$parent_accepted_family), g$parent_family,
                     g$parent_accepted_family)
  g$class <- cls$cls[match(low(g$family), cls$fam)]
  g$fern <- .dupgen_is_fern_class(g$class)
  # The backbone covers vascular plants only: a copy filed under a moss, alga,
  # fungus or lichen family is another genus that happens to share the name,
  # and the backbone cannot see it.
  g$seed <- .dupgen_is_seed_class(g$class)
  g$backbone_family <- NA_character_
  g$keeper <- NA_integer_
  g$action <- NA_character_

  for (gk in unique(low(g$tax_gen))) {
    i <- which(low(g$tax_gen) == gk)
    rows <- g[i, , drop = FALSE]
    hits <- bb[low(bb$genus) == gk, , drop = FALSE]
    acc <- hits[hits$status == "accepted", , drop = FALSE]
    fams <- unique((if (nrow(acc) > 0) acc else hits)$family)
    # Every family the backbone has a genus of this name in, synonyms
    # included: Benthamia Lindl. (Cornaceae, a synonym of Cornus) is a
    # homonym of the accepted Benthamia A.Rich. (Orchidaceae), not a copy.
    fams_all <- unique(hits$family)

    if (any(rows$fern)) {
      g$action[i] <- "check: fern, settle by PPG I"
      next
    }
    if (!all(rows$seed)) {
      g$action[i] <- ifelse(rows$seed, "homonyms: another group shares the name",
                            "homonyms: not a vascular plant")
      next
    }
    if (length(fams) == 0) {
      g$action[i] <- "check: not in the backbone"
      next
    }
    g$backbone_family[i] <- paste(fams, collapse = " | ")
    if (length(fams) > 1) {
      # Homonyms when every copy sits in one of the backbone's families
      g$action[i] <- if (all(low(rows$family) %in% low(fams))) {
        "homonyms"
      } else {
        "check: homonyms, a copy outside their families"
      }
      next
    }
    keep <- rows[low(rows$family) == low(fams) & is.na(rows$idtax_good_n), ,
                 drop = FALSE]
    if (nrow(keep) != 1) {
      g$action[i] <- sprintf("check: %d accepted copies under %s", nrow(keep), fams)
      next
    }
    g$keeper[i] <- keep$idtax_n
    g$action[i] <- ifelse(
      rows$idtax_n == keep$idtax_n, "keep",
      ifelse(low(rows$family) == low(fams),
             "check: another copy under the same family",
             ifelse(low(rows$family) %in% low(fams_all),
                    "homonyms: the backbone has this name in that family too",
                    "merge")))
  }

  out <- g[, c("tax_gen", "idtax_n", "idtax_good_n", "parent_family", "family",
               "n_children", "backbone_family", "keeper", "action")]
  cli::cli_h2("{length(unique(low(out$tax_gen)))} genus name{?s}")
  tab <- table(sub(":.*", "", out$action))
  for (k in names(tab)) cli::cli_alert_info("{k}: {tab[[k]]} row{?s}")
  out[order(out$action, out$tax_gen), , drop = FALSE]
}


#' Merge the copies review_remaining_duplicates() marked `merge`
#'
#' One merge_duplicate_genus_taxa() run per pair of families, nothing moved:
#' only copies whose keeper exists are touched.
#'
#' @param review Output of review_remaining_duplicates(), possibly edited.
#' @inheritParams merge_duplicate_genus_taxa
apply_remaining_duplicates <- function(con_taxa, con_main, review,
                                       dry_run = TRUE, skip_main = FALSE,
                                       never_repoint = character()) {
  todo <- review[review$action == "merge", , drop = FALSE]
  if (nrow(todo) == 0) {
    cli::cli_alert_info("Nothing to merge.")
    return(invisible(list()))
  }
  todo$to <- sub(" \\|.*", "", todo$backbone_family)
  pairs <- unique(todo[, c("parent_family", "to")])
  out <- list()
  for (p in seq_len(nrow(pairs))) {
    from <- pairs$parent_family[p]
    to <- pairs$to[p]
    line <- data.frame(from_family = from, to_family = to, kind = "split")
    gen <- unique(todo$tax_gen[todo$parent_family == from & todo$to == to])
    out[[paste(from, to, sep = " -> ")]] <- merge_duplicate_genus_taxa(
      con_taxa, con_main, line, from_family = from, genus = gen,
      dry_run = dry_run, reparent_kinds = character(), skip_main = skip_main,
      never_repoint = never_repoint)[[1]]
  }
  invisible(out)
}


#' Move back the genera a review moved out of a family
#'
#' Undoes the `move` rows of an applied review: each genus is put back under
#' the accepted family row named `from_family`, and the flat family columns
#' of its subtree are rewritten from it. `merge` rows are not undone - the
#' copy merged into may well sit in the right family - they are listed for a
#' decision.
#'
#' @param review The review that was applied, as it was applied.
#' @param from_family The family the genera came from.
#' @param genus Optional subset of genus names to move back.
#' @inheritParams merge_duplicate_genus_taxa
undo_family_review <- function(con_taxa, con_main, review, from_family,
                               genus = NULL, dry_run = TRUE) {
  con <- .dupgen_con(con_taxa)
  if (inherits(con_taxa, "Pool")) on.exit(pool::poolReturn(con), add = TRUE)

  back <- review[review$action == "move", , drop = FALSE]
  if (!is.null(genus)) back <- back[back$tax_gen %in% genus, , drop = FALSE]
  merged <- review[review$action == "merge", c("tax_gen", "backbone_family", "copies"),
                   drop = FALSE]

  fam <- DBI::dbGetQuery(con, sprintf(
    "SELECT idtax_n FROM table_taxa WHERE tax_level = 'family'
       AND lower(tax_fam) = lower(%s) AND idtax_good_n IS NULL",
    DBI::dbQuoteString(con, from_family)))$idtax_n
  if (length(fam) != 1) {
    cli::cli_abort("{length(fam)} accepted family row{?s} named {from_family}.")
  }

  # Only genera still where the review sent them
  now <- if (nrow(back) > 0) DBI::dbGetQuery(con, sprintf("
    SELECT g.idtax_n, f.tax_fam FROM table_taxa g
    JOIN table_taxa f ON f.idtax_n = g.id_parent
    WHERE g.idtax_n IN (%s)", .dupgen_ids(back$idtax_n))) else
      data.frame(idtax_n = integer(), tax_fam = character())
  back$now_under <- now$tax_fam[match(back$idtax_n, now$idtax_n)]
  back <- back[!is.na(back$now_under) &
                 tolower(back$now_under) != tolower(from_family), , drop = FALSE]

  cli::cli_h1("Undo moves out of {from_family}{if (dry_run) ' (rehearsal)' else ''}")
  if (nrow(back) > 0) print(table(now_under = back$now_under))
  cli::cli_alert_info("{nrow(back)} genus row{?s} to put back under {from_family} ({fam})")
  if (nrow(merged) > 0) {
    cli::cli_alert_warning("{nrow(merged)} merge{?s} not undone - check them \\
                           (returned as {.code $merged})")
  }
  if (dry_run || nrow(back) == 0) {
    return(invisible(list(back = back, merged = merged)))
  }

  flat_cols <- intersect(c("tax_fam", "tax_order", "tax_famclass"),
                         DBI::dbListFields(con, "table_taxa"))
  DBI::dbBegin(con)
  .dupgen_archive_label(con)
  ok <- tryCatch({
    DBI::dbExecute(con, sprintf(
      "UPDATE table_taxa SET id_parent = %d WHERE idtax_n IN (%s)",
      as.integer(fam), .dupgen_ids(back$idtax_n)))
    n_flat <- .dupgen_rewrite_flat(con, back$idtax_n, flat_cols)
    DBI::dbCommit(con)
    cli::cli_alert_success("{nrow(back)} genera put back, {n_flat} flat row{?s} rewritten")
    TRUE
  }, error = function(e) {
    DBI::dbRollback(con)
    cli::cli_alert_danger("rolled back - {conditionMessage(e)}")
    FALSE
  })
  if (ok) {
    cmain <- if (is.null(con_main)) NULL else .dupgen_con(con_main)
    if (inherits(con_main, "Pool")) on.exit(pool::poolReturn(cmain), add = TRUE)
    .dupfam_refresh_link_table(con, cmain)
  }
  invisible(list(back = back, merged = merged))
}


#' Species and infraspecific names entered twice under one genus (read-only)
#'
#' The genus merges leave a name as two rows when the copies disagree on
#' status, or when one matches several rows; older duplicates exist too. This
#' lists them all, whatever their origin. Rows with different authors, or a
#' misapplied ("auct.") row beside a valid one, are different names and are
#' not listed.
#'
#' @param con_taxa Taxa database connection or pool.
#' @return Data frame, one row per taxon, with `group` (rows sharing a value
#'   are one name) and `kind`: `same status` (a plain duplicate, mergeable with
#'   merge_taxa_rows()) or `status conflict` (decide which status is right).
list_species_duplicates <- function(con_taxa) {
  con <- .dupgen_con(con_taxa)
  if (inherits(con_taxa, "Pool")) on.exit(pool::poolReturn(con), add = TRUE)

  rows <- DBI::dbGetQuery(con, "
    WITH s AS (
      SELECT t.idtax_n, t.id_parent, t.tax_gen, t.tax_esp, t.tax_rank01,
             t.tax_nam01, t.tax_rank02, t.tax_nam02, t.idtax_good_n,
             t.tax_source, coalesce(t.author3, t.author2, t.author1) AS author,
             count(*) OVER (PARTITION BY t.id_parent, lower(t.tax_esp),
                            lower(coalesce(t.tax_nam01, '')),
                            lower(coalesce(t.tax_nam02, ''))) AS n
      FROM table_taxa t
      WHERE t.tax_level IN ('species', 'infraspecific')
        AND t.id_parent IS NOT NULL AND t.tax_esp IS NOT NULL
    )
    SELECT s.*, concat_ws(' ', a.tax_gen, a.tax_esp, a.tax_rank01, a.tax_nam01)
             AS accepted_name
    FROM s LEFT JOIN table_taxa a ON a.idtax_n = s.idtax_good_n
    WHERE s.n > 1")
  if (nrow(rows) == 0) {
    cli::cli_alert_success("No name entered twice under one genus.")
    return(invisible(rows))
  }

  rows$key <- paste(rows$id_parent, tolower(rows$tax_esp),
                    .dupgen_infra_key(rows$tax_rank01, rows$tax_nam01,
                                      rows$tax_rank02, rows$tax_nam02))
  rows$auct <- .dupgen_is_auct(rows$author)
  rows$au <- .dupgen_norm_author(rows$author)

  # Within a key, keep the rows that are one name: same "auct." flag, and
  # authors equal or absent on one side. Rows with an author nobody else in
  # the key shares (and that are not author-less) are other names.
  out <- list()
  for (k in unique(rows$key)) {
    r <- rows[rows$key == k & !rows$auct, , drop = FALSE]
    if (nrow(r) < 2) next
    authors <- unique(stats::na.omit(r$au))
    if (length(authors) > 1) {
      # several authors: only an author-less row and the rows of one author
      # it could be form a name - too ambiguous to list as one
      next
    }
    goods <- ifelse(is.na(r$idtax_good_n), "accepted", as.character(r$idtax_good_n))
    r$kind <- if (length(unique(goods)) == 1) "same status" else "status conflict"
    out[[length(out) + 1]] <- r
  }
  if (length(out) == 0) {
    cli::cli_alert_success("No name entered twice under one genus with \\
                           matching authors.")
    return(invisible(data.frame()))
  }
  out <- do.call(rbind, out)
  out$group <- match(out$key, unique(out$key))
  out <- out[order(out$kind, out$tax_gen, out$tax_esp, out$idtax_n),
             c("group", "kind", "tax_gen", "tax_esp", "tax_rank01", "tax_nam01",
               "tax_nam02", "idtax_n", "idtax_good_n", "accepted_name", "author",
               "tax_source")]
  tab <- table(out$kind[!duplicated(out$group)])
  for (k in names(tab)) cli::cli_alert_info("{k}: {tab[[k]]} name{?s}")
  out
}


#' Merge the `same status` names found by list_species_duplicates()
#'
#' Within each name, the row kept is one with an author, then the most
#' referenced across both databases (so the fewest references move), then
#' the lowest id. The others are merged into it with merge_taxa_rows().
#'
#' @param sd Output of list_species_duplicates(), possibly filtered.
#' @inheritParams merge_duplicate_genus_taxa
merge_species_duplicates <- function(con_taxa, con_main, sd, dry_run = TRUE,
                                     skip_main = FALSE,
                                     never_repoint = character()) {
  sd <- sd[sd$kind == "same status", , drop = FALSE]
  if (nrow(sd) == 0) {
    cli::cli_alert_info("No same-status duplicate.")
    return(invisible(NULL))
  }
  con <- .dupgen_con(con_taxa)
  if (inherits(con_taxa, "Pool")) on.exit(pool::poolReturn(con), add = TRUE)
  cmain <- NULL
  if (!is.null(con_main)) {
    cmain <- .dupgen_con(con_main)
    if (inherits(con_main, "Pool")) on.exit(pool::poolReturn(cmain), add = TRUE)
  }
  sweep_main <- .dupfam_sweep_main(con, cmain)
  main_cols <- if (sweep_main) .dupfam_main_classified(cmain, never_repoint) else NULL
  weigh <- .dupfam_weigher(con, .dupfam_fks(con), if (sweep_main) cmain else NULL,
                           main_cols)
  w <- weigh(sd$idtax_n)
  sd$refs <- unname(w[as.character(sd$idtax_n)])

  # The author first: the survivor keeps only its own columns, and moving a
  # few more references costs nothing (Pavetta termitaria: 32868 had more
  # references, 72330 the author).
  keep <- vapply(split(sd, sd$group), function(r) {
    r$idtax_n[order(is.na(r$author), -r$refs, r$idtax_n)][1]
  }, integer(1))
  sd$keeper <- unname(keep[as.character(sd$group)])
  pairs <- sd[sd$idtax_n != sd$keeper, , drop = FALSE]
  cli::cli_alert_info("{length(keep)} name{?s}: {nrow(pairs)} row{?s} to merge into \\
                      {length(keep)} kept")

  merge_taxa_rows(con_taxa, con_main, from_id = pairs$idtax_n, to_id = pairs$keeper,
                  dry_run = dry_run, skip_main = skip_main,
                  never_repoint = never_repoint)
  invisible(sd)
}


#' Which copy of a `status conflict` name is right, per the backbone (read-only)
#'
#' Both copies are one name with one author, so they link to one backbone
#' record, and that record says the name's status. The copy that agrees is
#' kept; a copy that is a synonym of its own twin is merged into it whatever
#' the backbone says. Ferns are left out (PPG I, not the backbone).
#'
#' @param con_taxa Taxa database connection or pool.
#' @param sd Output of list_species_duplicates().
#' @param backbone Backbone code.
#' @return Data frame, one row per taxon of a conflict, with `backbone_says`,
#'   `keeper` and `rule` (`NA` keeper: left for a decision, `rule` says why).
review_status_conflicts <- function(con_taxa, sd, backbone = "wcvp") {
  con <- .dupgen_con(con_taxa)
  if (inherits(con_taxa, "Pool")) on.exit(pool::poolReturn(con), add = TRUE)
  norm <- function(x) {
    x <- gsub("[.]", "", tolower(trimws(x)))
    gsub("\\s+", " ", x)
  }

  cf <- sd[sd$kind == "status conflict", , drop = FALSE]
  if (nrow(cf) == 0) return(invisible(cf))
  ids <- .dupgen_ids(cf$idtax_n)

  info <- CafriplotsR:::.backbone_info(backbone, con)
  view <- CafriplotsR:::.quote_backbone_view(info$names_view)
  links <- DBI::dbGetQuery(con, sprintf("
    SELECT l.idtax_n, v.status, v.taxon_name, acc.taxon_name AS accepted_name
    FROM taxa_backbone_link l
    JOIN %s v ON v.external_id = l.external_id
    LEFT JOIN %s acc ON acc.external_id = v.accepted_external_id
    WHERE l.id_backbone = %d AND l.is_preferred AND l.idtax_n IN (%s)",
    view, view, as.integer(info$id_backbone), ids))
  cls <- DBI::dbGetQuery(con, sprintf("
    SELECT c.idtax_n, f.tax_famclass FROM table_taxa c
    JOIN table_taxa g ON g.idtax_n = c.id_parent
    JOIN table_taxa f ON f.idtax_n = g.id_parent
    WHERE c.idtax_n IN (%s)", ids))
  cf$fern <- .dupgen_is_fern_class(cls$tax_famclass[match(cf$idtax_n, cls$idtax_n)])
  cf$own_name <- norm(paste(cf$tax_gen, cf$tax_esp,
                            ifelse(is.na(cf$tax_nam01), "",
                                   paste(cf$tax_rank01, cf$tax_nam01))))
  cf$backbone_says <- NA_character_
  cf$keeper <- NA_integer_
  cf$rule <- NA_character_

  for (k in unique(cf$group)) {
    i <- which(cf$group == k)
    r <- cf[i, , drop = FALSE]

    twin <- r$idtax_n[r$idtax_n %in% r$idtax_good_n]
    if (length(twin) == 1) {
      cf$keeper[i] <- twin
      cf$rule[i] <- "a copy is a synonym of its twin"
      next
    }
    if (any(r$fern)) {
      cf$rule[i] <- "fern: settle by PPG I"
      next
    }
    l <- links[links$idtax_n %in% r$idtax_n, , drop = FALSE]
    says <- unique(ifelse(l$status == "accepted", "accepted",
                          ifelse(is.na(l$accepted_name), l$status,
                                 paste("synonym of", l$accepted_name))))
    if (length(says) == 0) {
      cf$rule[i] <- "no backbone link"
      next
    }
    cf$backbone_says[i] <- paste(says, collapse = " | ")
    if (length(says) > 1) {
      cf$rule[i] <- "the copies link to records that disagree"
      next
    }
    agree <- if (says == "accepted") {
      r$idtax_n[is.na(r$idtax_good_n)]
    } else if (startsWith(says, "synonym of ")) {
      target <- norm(sub("^synonym of ", "", says))
      r$idtax_n[!is.na(r$accepted_name) & norm(r$accepted_name) == target]
    } else {
      integer()
    }
    if (length(agree) == 1) {
      cf$keeper[i] <- agree
      cf$rule[i] <- "agrees with the backbone"
    } else if (length(agree) > 1) {
      # Several copies are synonyms of the backbone's accepted name, through
      # two rows of that name: either is right. The one with an author, then
      # the lowest id; the accepted name's own rows are list_species_duplicates()'s
      # business.
      a <- r[r$idtax_n %in% agree, , drop = FALSE]
      cf$keeper[i] <- a$idtax_n[order(is.na(a$author), a$idtax_n)][1]
      cf$rule[i] <- "agrees with the backbone, via a duplicated accepted name"
    } else {
      cf$rule[i] <- sprintf("%d copies agree with the backbone", length(agree))
    }
  }

  tab <- table(cf$rule[!duplicated(cf$group)])
  for (k in names(tab)) cli::cli_alert_info("{k}: {tab[[k]]} name{?s}")
  cf[, c("group", "tax_gen", "tax_esp", "tax_nam01", "idtax_n", "idtax_good_n",
         "accepted_name", "author", "backbone_says", "keeper", "rule")]
}


#' Merge the conflicts review_status_conflicts() settled
#'
#' @param rv Output of review_status_conflicts(), possibly edited.
#' @inheritParams merge_duplicate_genus_taxa
apply_status_conflicts <- function(con_taxa, con_main, rv, dry_run = TRUE,
                                   skip_main = FALSE,
                                   never_repoint = character()) {
  pairs <- rv[!is.na(rv$keeper) & rv$idtax_n != rv$keeper, , drop = FALSE]
  if (nrow(pairs) == 0) {
    cli::cli_alert_info("Nothing settled to merge.")
    return(invisible(NULL))
  }
  cli::cli_alert_info("{length(unique(pairs$group))} name{?s}: {nrow(pairs)} \\
                      row{?s} to merge")
  merge_taxa_rows(con_taxa, con_main, from_id = pairs$idtax_n, to_id = pairs$keeper,
                  dry_run = dry_run, skip_main = skip_main,
                  never_repoint = never_repoint)
}


#' Merge given taxon rows into others, one by one
#'
#' For the odd species filed under the wrong homonym (Acrocarpus corymbosus,
#' a red alga, under the Fabaceae Acrocarpus): the same repointing and delete
#' as the genus merge, on rows named by hand. The survivor keeps its status,
#' its parent and its flat columns.
#'
#' @param from_id,to_id Integer vectors of equal length: each `from_id` row is
#'   merged into the `to_id` row beside it.
#' @inheritParams merge_duplicate_genus_taxa
merge_taxa_rows <- function(con_taxa, con_main, from_id, to_id, dry_run = TRUE,
                            skip_main = FALSE, never_repoint = character()) {
  stopifnot(length(from_id) == length(to_id), !any(from_id %in% to_id))
  if (!dry_run && is.null(con_main) && !isTRUE(skip_main)) {
    cli::cli_abort("No main database connection; pass {.code con_main} or \\
                    {.code skip_main = TRUE}.")
  }
  con <- .dupgen_con(con_taxa)
  if (inherits(con_taxa, "Pool")) on.exit(pool::poolReturn(con), add = TRUE)
  cmain <- NULL
  if (!is.null(con_main)) {
    cmain <- .dupgen_con(con_main)
    if (inherits(con_main, "Pool")) on.exit(pool::poolReturn(cmain), add = TRUE)
  }

  rows <- DBI::dbGetQuery(con, sprintf("
    SELECT idtax_n, tax_gen, tax_esp, tax_nam01, idtax_good_n, id_parent
    FROM table_taxa WHERE idtax_n IN (%s)", .dupgen_ids(c(from_id, to_id))))
  missing <- setdiff(c(from_id, to_id), rows$idtax_n)
  if (length(missing) > 0) cli::cli_abort("No such row{?s}: {missing}.")
  show <- function(id) {
    r <- rows[rows$idtax_n == id, ]
    sprintf("%d %s %s%s", id, r$tax_gen, r$tax_esp,
            if (is.na(r$idtax_good_n)) "" else sprintf(" (syn of %d)", r$idtax_good_n))
  }
  cli::cli_h1("Merge taxon rows{if (dry_run) ' (rehearsal)' else ''}")
  for (i in seq_along(from_id)) {
    cli::cli_alert_info("{show(from_id[i])}  ->  {show(to_id[i])}")
  }

  sweep_main <- .dupfam_sweep_main(con, cmain)
  main_cols <- if (sweep_main) .dupfam_main_classified(cmain, never_repoint) else NULL
  fks <- .dupfam_fks(con)
  if (!any(fks$tbl == "table_taxa" & fks$col == "id_parent")) {
    fks <- rbind(fks, data.frame(tbl = "table_taxa", col = "id_parent"))
  }
  if (dry_run) {
    refs <- .dupfam_refs_taxa(con, from_id, fks)
    for (i in which(refs$n > 0)) {
      cli::cli_alert_info("would repoint {refs$n[i]} row{?s} in {.field {refs$what[i]}}")
    }
    if (sweep_main) {
      m <- .dupfam_refs_main(cmain, from_id, never_repoint, main_cols)$repoint
      for (i in seq_len(nrow(m))) {
        cli::cli_alert_info("main database: would repoint {m$n[i]} row{?s} in \\
                            {.field {m$table_name[i]}}.{.field {m$column_name[i]}}")
      }
    }
    return(invisible(rows))
  }

  plan <- list(all = data.frame(from_id = as.integer(from_id), to_id = as.integer(to_id)),
               merges = data.frame(to_id = integer()),
               moved = data.frame(idtax_n = integer()))
  ok <- .dupgen_apply(con, cmain, sweep_main, main_cols, fks, character(), plan,
                      to_fam = integer(), from = "hand-picked rows", to = "",
                      kind = "split", genus = "-")
  if (ok) .dupfam_refresh_link_table(con, cmain)
  invisible(ok)
}


#' Rewrite the flat family columns under a family row
#'
#' Every genus under `family_id`, and everything under those genera, gets
#' tax_fam, tax_order and tax_famclass from the family row. For a family row
#' whose own columns were just corrected (Asparagaceae 30314, filed under
#' class "Algae" with no order until 2026-10-23).
#'
#' @param con_taxa Taxa database connection or pool.
#' @param family_id idtax_n of the family row.
#' @return Number of rows changed.
rewrite_family_flat <- function(con_taxa, family_id) {
  con <- .dupgen_con(con_taxa)
  if (inherits(con_taxa, "Pool")) on.exit(pool::poolReturn(con), add = TRUE)
  ids <- DBI::dbGetQuery(con, sprintf(
    "SELECT idtax_n FROM table_taxa WHERE id_parent = %d AND tax_level = 'genus'",
    as.integer(family_id)))$idtax_n
  if (length(ids) == 0) return(0L)
  cols <- intersect(c("tax_fam", "tax_order", "tax_famclass"),
                    DBI::dbListFields(con, "table_taxa"))
  n <- .dupgen_rewrite_flat(con, ids, cols)
  cli::cli_alert_success("{n} row{?s} rewritten under {length(ids)} genera")
  invisible(n)
}


#' Families recognised today that the internal backbone has no row for
#'
#' Found by the 2026-10-23 review of the split families: their genera cannot
#' be moved until the family exists. Order per APG IV and PPG I.
.dupgen_missing_families <- function() {
  data.frame(
    family = c("Calceolariaceae", "Mazaceae", "Paulowniaceae", "Peraceae",
               "Picramniaceae", "Petrosaviaceae", "Philesiaceae", "Ripogonaceae",
               "Petenaeaceae", "Lonchitidaceae", "Saccolomataceae",
               "Didymochlaenaceae"),
    order = c("Lamiales", "Lamiales", "Lamiales", "Malpighiales",
              "Picramniales", "Petrosaviales", "Liliales", "Liliales",
              "Huerteales", "Polypodiales", "Polypodiales", "Polypodiales"),
    stringsAsFactors = FALSE)
}

#' Create family rows that do not exist yet, under their order
#'
#' Each family is created at family level, linked to its order row; an order
#' that does not exist either is created under its class. The class is read
#' from the existing order row of that name, or else from `class`.
#'
#' @param con_taxa Taxa database connection or pool.
#' @param families Data frame with `family`, `order` and optionally `class`.
#' @param class Class used for an order that does not exist yet.
#' @param dry_run TRUE (the default) prints what it would create.
#' @return Invisibly, `families` with `existing`, `class` and `idtax_n`.
ensure_family_rows <- function(con_taxa, families = .dupgen_missing_families(),
                               class = "Magnoliopsida", dry_run = TRUE) {
  con <- .dupgen_con(con_taxa)
  if (inherits(con_taxa, "Pool")) on.exit(pool::poolReturn(con), add = TRUE)
  q <- function(x) DBI::dbQuoteString(con, x)

  if (is.null(families$class)) families$class <- NA_character_
  families$existing <- NA_integer_
  families$idtax_n <- NA_integer_

  cli::cli_h1("Family rows{if (dry_run) ' (rehearsal)' else ''}")
  for (i in seq_len(nrow(families))) {
    fam <- families$family[i]
    ord <- families$order[i]
    families$existing[i] <- DBI::dbGetQuery(con, sprintf(
      "SELECT count(*)::int AS n FROM table_taxa
       WHERE tax_level = 'family' AND lower(tax_fam) = lower(%s)", q(fam)))$n
    if (is.na(families$class[i])) {
      cls <- DBI::dbGetQuery(con, sprintf(
        "SELECT tax_famclass FROM table_taxa
         WHERE tax_level = 'order' AND lower(tax_order) = lower(%s)
           AND tax_famclass IS NOT NULL LIMIT 1", q(ord)))$tax_famclass
      families$class[i] <- if (length(cls) == 1) cls else class
      order_known <- length(cls) == 1
    } else {
      order_known <- TRUE
    }

    if (families$existing[i] > 0) {
      cli::cli_alert_info("{fam}: already there ({families$existing[i]} row{?s})")
      next
    }
    if (dry_run) {
      cli::cli_alert_info("would create {fam} under {ord} ({families$class[i]})\\
                          {if (!order_known) ' - and the order, not found' else ''}")
      next
    }

    DBI::dbBegin(con)
    id <- tryCatch({
      id <- CafriplotsR:::.find_or_create_parent_entry(
        con, tax_fam = fam, tax_order = ord, tax_famclass = families$class[i],
        level = "genus")
      DBI::dbCommit(con)
      id
    }, error = function(e) {
      DBI::dbRollback(con)
      cli::cli_alert_danger("{fam}: rolled back - {conditionMessage(e)}")
      NA_integer_
    })
    families$idtax_n[i] <- as.integer(id)
    if (!is.na(id)) cli::cli_alert_success("{fam}: created, idtax_n {id}")
  }
  invisible(families)
}


#' Merge or move the genera of a reviewed family
#'
#' Runs merge_duplicate_genus_taxa() once per target family, with the genera
#' whose `action` is `merge` or `move`. Edit the review first - drop rows, or
#' change `backbone_family` and `action` - to overrule the backbone.
#'
#' @param review Output of review_family_genera(), possibly edited.
#' @param from_family The family reviewed.
#' @inheritParams merge_duplicate_genus_taxa
apply_family_review <- function(con_taxa, con_main, review, from_family,
                                dry_run = TRUE, skip_main = FALSE,
                                never_repoint = character()) {
  todo <- review[review$action %in% c("merge", "move"), , drop = FALSE]
  if (nrow(todo) == 0) {
    cli::cli_alert_info("Nothing to merge or move.")
    return(invisible(list()))
  }
  out <- list()
  for (to in unique(todo$backbone_family)) {
    line <- data.frame(from_family = from_family, to_family = to, kind = "split")
    out[[to]] <- merge_duplicate_genus_taxa(
      con_taxa, con_main, line, from_family = from_family,
      genus = unique(todo$tax_gen[todo$backbone_family == to]),
      dry_run = dry_run, reparent_kinds = "split", skip_main = skip_main,
      never_repoint = never_repoint)[[1]]
  }
  invisible(out)
}


# ---- The merge ---------------------------------------------------------------------

#' Merge genera entered under an old family into their current copy
#'
#' @param con_taxa Taxa database connection or pool.
#' @param con_main Main database connection or pool. Required to apply, unless
#'   `skip_main = TRUE`.
#' @param map Family map from [read_genus_family_map()].
#' @param from_family Map lines to run, by from_family. NULL runs every line;
#'   start with one.
#' @param genus Restrict to these genus names. Required for `split` lines.
#' @param dry_run TRUE (the default) prints what it would do and changes
#'   nothing.
#' @param reparent_kinds Kinds of map line whose genera with no copy under
#'   to_family are moved there. `"rename"` by default; add `"absorbed"` once
#'   the rehearsal's list of such genera has been checked.
#' @param skip_main,never_repoint As in merge_duplicate_family_taxa().
#'
#' @return Invisibly, the plan of each map line run, named by from_family.
merge_duplicate_genus_taxa <- function(con_taxa, con_main = NULL, map,
                                       from_family = NULL, genus = NULL,
                                       dry_run = TRUE,
                                       reparent_kinds = "rename",
                                       skip_main = FALSE,
                                       never_repoint = character()) {
  if (!exists(".dupfam_fks", mode = "function")) {
    cli::cli_abort("Source {.file inst/migrations/duplicate_family_taxa.R} first: \\
                    its helpers do the repointing.")
  }
  if (!dry_run && is.null(con_main) && !isTRUE(skip_main)) {
    cli::cli_abort(c(
      "No main database connection.",
      "i" = "Individuals and specimens carry {.field idtax} columns too; \\
             deleting a taxon they point at would leave them dangling.",
      "i" = "Pass {.code con_main}, or {.code skip_main = TRUE} if there is \\
             genuinely no main database."))
  }

  lines <- map
  if (!is.null(from_family)) {
    lines <- map[tolower(map$from_family) %in% tolower(from_family), , drop = FALSE]
  }
  if (nrow(lines) == 0) {
    cli::cli_abort("No map line for {.val {from_family}}.")
  }

  con <- .dupgen_con(con_taxa)
  if (inherits(con_taxa, "Pool")) on.exit(pool::poolReturn(con), add = TRUE)
  cmain <- NULL
  if (!is.null(con_main)) {
    cmain <- .dupgen_con(con_main)
    if (inherits(con_main, "Pool")) on.exit(pool::poolReturn(cmain), add = TRUE)
  }
  sweep_main <- .dupfam_sweep_main(con, cmain)
  main_cols  <- if (sweep_main) .dupfam_main_classified(cmain, never_repoint) else NULL
  fks        <- .dupfam_fks(con)
  # Children follow their parent through this column: it must be repointed
  # even if the constraint were ever dropped.
  if (!any(fks$tbl == "table_taxa" & fks$col == "id_parent")) {
    fks <- rbind(fks, data.frame(tbl = "table_taxa", col = "id_parent"))
  }
  flat_cols  <- intersect(c("tax_fam", "tax_order", "tax_famclass"),
                          DBI::dbListFields(con, "table_taxa"))

  cli::cli_h1("Merge duplicated genera{if (dry_run) ' (rehearsal)' else ''}")
  done <- list()

  for (l in seq_len(nrow(lines))) {
    from <- lines$from_family[l]
    to   <- lines$to_family[l]
    kind <- lines$kind[l]
    cli::cli_h2("{from} -> {to} ({kind})")

    plan <- .dupgen_plan_line(con, from, to, kind, genus)

    to_fam <- DBI::dbGetQuery(con, sprintf(
      "SELECT idtax_n FROM table_taxa WHERE tax_level = 'family'
         AND lower(tax_fam) = lower(%s) AND idtax_good_n IS NULL",
      DBI::dbQuoteString(con, to)))$idtax_n
    move <- if (kind %in% reparent_kinds) plan$rest else plan$rest[0, , drop = FALSE]
    if (nrow(move) > 0 && length(to_fam) != 1) {
      cli::cli_alert_danger("{nrow(move)} genera to move, but {length(to_fam)} \\
                            accepted family row{?s} named {to}: not moved")
      move <- move[0, , drop = FALSE]
    }
    plan$moved <- move

    cli::cli_alert_info("{nrow(plan$merges)} genus cop{?y/ies}, \\
                        {nrow(plan$species)} species and {nrow(plan$infra)} \\
                        infraspecific row{?s} to merge")
    if (nrow(plan$rest) > 0) {
      cli::cli_alert_info("{nrow(plan$rest)} genus row{?s} with no copy under \\
                          {to}: {if (nrow(move) > 0) 'moved there' else 'left in place'} \\
                          (see {.code $rest})")
    }
    if (nrow(plan$unresolved) > 0) {
      cli::cli_alert_warning("{nrow(plan$unresolved)} child pair{?s} left as two \\
                              rows (see {.code $unresolved})")
    }
    if (nrow(plan$skipped) > 0) {
      cli::cli_alert_warning("{nrow(plan$skipped)} genus row{?s} skipped \\
                             (see {.code $skipped})")
    }
    if (nrow(plan$all) == 0 && nrow(move) == 0) {
      done[[from]] <- plan
      next
    }

    dupes <- plan$all$from_id
    if (dry_run && length(dupes) == 0) {
      # only genera to move: nothing is repointed or deleted
      cli::cli_alert_info("would move {nrow(move)} genus row{?s}, delete nothing")
      done[[from]] <- plan
      next
    }
    if (dry_run) {
      refs <- .dupfam_refs_taxa(con, dupes, fks)
      for (i in which(refs$n > 0)) {
        cli::cli_alert_info("would repoint {refs$n[i]} row{?s} in \\
                            {.field {refs$what[i]}}")
      }
      if (sweep_main) {
        mrefs <- .dupfam_refs_main(cmain, dupes, never_repoint, main_cols)
        for (i in seq_len(nrow(mrefs$repoint))) {
          cli::cli_alert_info("main database: would repoint {mrefs$repoint$n[i]} \\
                              row{?s} in {.field {mrefs$repoint$table_name[i]}}.\\
                              {.field {mrefs$repoint$column_name[i]}}")
        }
        for (i in seq_len(nrow(mrefs$left))) {
          cli::cli_alert_warning("main database, left alone: {mrefs$left$n[i]} \\
                                 row{?s} in {.field {mrefs$left$table_name[i]}}.\\
                                 {.field {mrefs$left$column_name[i]}} - \\
                                 {mrefs$left$why[i]}")
        }
      }
      cli::cli_alert_info("would delete {length(dupes)} row{?s}")
      done[[from]] <- plan
      next
    }

    ok <- .dupgen_apply(con, cmain, sweep_main, main_cols, fks, flat_cols,
                        plan, to_fam, from, to, kind, genus)
    if (ok) done[[from]] <- plan
  }

  if (!dry_run && length(done) > 0) .dupfam_refresh_link_table(con, cmain)
  invisible(done)
}


# Apply one map line. Main database first, in its own transaction, then the
# taxa database in one transaction. If the taxa side fails, the main rows
# point at the keepers, which exist either way.
.dupgen_apply <- function(con, cmain, sweep_main, main_cols, fks, flat_cols,
                          plan, to_fam, from, to, kind, genus) {
  map <- data.frame(from_id = as.integer(plan$all$from_id),
                    to_id = as.integer(plan$all$to_id))

  if (sweep_main && nrow(map) > 0) {
    cols <- main_cols[main_cols$why == "", , drop = FALSE]
    DBI::dbBegin(cmain)
    ok_main <- tryCatch({
      DBI::dbWriteTable(cmain, "taxa_merge_map", map, temporary = TRUE,
                        overwrite = TRUE, row.names = FALSE)
      for (i in seq_len(nrow(cols))) {
        col <- DBI::dbQuoteIdentifier(cmain, cols$column_name[i])
        n <- DBI::dbExecute(cmain, sprintf(
          "UPDATE %s t SET %s = m.to_id FROM taxa_merge_map m WHERE t.%s = m.from_id",
          DBI::dbQuoteIdentifier(cmain, cols$table_name[i]), col, col))
        if (n > 0) {
          cli::cli_alert_success("main database: repointed {n} row{?s} in \\
                                 {.field {cols$table_name[i]}}.\\
                                 {.field {cols$column_name[i]}}")
        }
      }
      DBI::dbExecute(cmain, "DROP TABLE taxa_merge_map")
      DBI::dbCommit(cmain)
      TRUE
    }, error = function(e) {
      DBI::dbRollback(cmain)
      cli::cli_alert_danger("{from}: main database rolled back - \\
                            {conditionMessage(e)}")
      FALSE
    })
    if (!ok_main) return(FALSE)
  }

  DBI::dbBegin(con)
  .dupgen_archive_label(con)
  tryCatch({
    DBI::dbWriteTable(con, "taxa_merge_map", map, temporary = TRUE,
                      overwrite = TRUE, row.names = FALSE)

    n_syn <- DBI::dbExecute(con, "
      UPDATE table_taxa t SET idtax_good_n = m.to_id
      FROM taxa_merge_map m WHERE t.idtax_good_n = m.from_id")

    # A keeper that is itself a synonym would leave those rows a synonym of a
    # synonym: send them on to the keeper's accepted name. Happens when an
    # accepted copy is merged into its twin that the backbone calls a synonym.
    n_syn <- n_syn + DBI::dbExecute(con, "
      UPDATE table_taxa t SET idtax_good_n = k.idtax_good_n
      FROM table_taxa k
      WHERE t.idtax_good_n = k.idtax_n AND k.idtax_good_n IS NOT NULL
        AND k.idtax_n IN (SELECT to_id FROM taxa_merge_map)
        AND t.idtax_n <> k.idtax_good_n")

    .dupgen_settle_backbone_links(con)

    n_fk <- 0L
    for (i in seq_len(nrow(fks))) {
      tbl <- DBI::dbQuoteIdentifier(con, fks$tbl[i])
      col <- DBI::dbQuoteIdentifier(con, fks$col[i])
      keycols <- .dupfam_unique_key(con, fks$tbl[i], fks$col[i])
      if (length(keycols) > 0) {
        same <- paste(sprintf("k.%s = d.%s",
                              DBI::dbQuoteIdentifier(con, keycols),
                              DBI::dbQuoteIdentifier(con, keycols)),
                      collapse = " AND ")
        DBI::dbExecute(con, sprintf(
          "DELETE FROM %s d USING taxa_merge_map m WHERE d.%s = m.from_id
             AND EXISTS (SELECT 1 FROM %s k WHERE k.%s = m.to_id AND %s)",
          tbl, col, tbl, col, same))
      }
      n_fk <- n_fk + DBI::dbExecute(con, sprintf(
        "UPDATE %s t SET %s = m.to_id FROM taxa_merge_map m WHERE t.%s = m.from_id",
        tbl, col, col))
    }

    if (nrow(plan$moved) > 0) {
      DBI::dbExecute(con, sprintf(
        "UPDATE table_taxa SET id_parent = %d WHERE idtax_n IN (%s)",
        as.integer(to_fam), .dupgen_ids(plan$moved$idtax_n)))
    }

    # A keeper that ends up its own synonym means a status disagreement got
    # through the plan: refuse rather than write it.
    self <- DBI::dbGetQuery(con, "
      SELECT count(*)::int AS n FROM table_taxa
      WHERE idtax_good_n = idtax_n
        AND idtax_n IN (SELECT to_id FROM taxa_merge_map)")$n
    if (self > 0) stop(self, " keeper(s) would become their own synonym")

    n_del <- DBI::dbExecute(con, "
      DELETE FROM table_taxa WHERE idtax_n IN (SELECT from_id FROM taxa_merge_map)")

    roots <- unique(c(plan$merges$to_id, plan$moved$idtax_n))
    n_flat <- if (length(roots) > 0 && length(flat_cols) > 0) {
      .dupgen_rewrite_flat(con, roots, flat_cols)
    } else 0L

    fam_note <- ""
    if (kind %in% c("rename", "absorbed") && is.null(genus) && length(to_fam) == 1) {
      left <- DBI::dbGetQuery(con, sprintf("
        SELECT count(*)::int AS n FROM table_taxa c
        JOIN table_taxa f ON f.idtax_n = c.id_parent
        WHERE f.tax_level = 'family' AND lower(f.tax_fam) = lower(%s)",
        DBI::dbQuoteString(con, from)))$n
      if (left == 0) {
        n_fam <- DBI::dbExecute(con, sprintf("
          UPDATE table_taxa SET idtax_good_n = %d
          WHERE tax_level = 'family' AND lower(tax_fam) = lower(%s)
            AND idtax_good_n IS NULL",
          as.integer(to_fam), DBI::dbQuoteString(con, from)))
        if (n_fam > 0) fam_note <- sprintf("; %s now a synonym of %s", from, to)
      } else {
        fam_note <- sprintf("; %s keeps %d child row(s), left as it is", from, left)
      }
    }

    DBI::dbExecute(con, "DROP TABLE taxa_merge_map")
    DBI::dbCommit(con)
    cli::cli_alert_success(
      "{from}: {n_syn} synonym link{?s} and {n_fk} referencing row{?s} \\
       repointed, {nrow(plan$moved)} genera moved, {n_del} row{?s} deleted, \\
       {n_flat} flat row{?s} rewritten{fam_note}")
    TRUE
  }, error = function(e) {
    DBI::dbRollback(con)
    cli::cli_alert_danger("{from}: taxa database rolled back - \\
                          {conditionMessage(e)}")
    FALSE
  })
}


# Make the backbone links of the rows in taxa_merge_map fit on their keeper before
# they are moved there. taxa_backbone_link allows one row per (taxon,
# backbone, external id) - its primary key - and one *preferred* row per
# (taxon, backbone), through the partial unique index
# taxa_backbone_link_one_preferred. The index is not a constraint, so
# .dupfam_unique_key() does not see it; the Labiatae run of 2026-10-23 rolled
# back on it (313922). Two copies of a name usually carry the same preferred
# link, so this is the common case, not the odd one.
#
# A link the keeper already has, or that an earlier copy merging into the same
# keeper has, is dropped. A preferred link where the keeper, or such an earlier
# copy, already has a preferred one for that backbone stays, unpreferred.
.dupgen_settle_backbone_links <- function(con) {
  if (!DBI::dbExistsTable(con, "taxa_backbone_link")) return(invisible(NULL))

  n_drop <- DBI::dbExecute(con, "
    DELETE FROM taxa_backbone_link d USING taxa_merge_map m
    WHERE d.idtax_n = m.from_id
      AND (EXISTS (SELECT 1 FROM taxa_backbone_link k
                   WHERE k.idtax_n = m.to_id AND k.id_backbone = d.id_backbone
                     AND k.external_id = d.external_id)
           OR EXISTS (SELECT 1 FROM taxa_backbone_link o
                      JOIN taxa_merge_map mo ON o.idtax_n = mo.from_id
                      WHERE mo.to_id = m.to_id AND o.idtax_n < d.idtax_n
                        AND o.id_backbone = d.id_backbone
                        AND o.external_id = d.external_id))")

  n_pref <- DBI::dbExecute(con, "
    UPDATE taxa_backbone_link d SET is_preferred = false
    FROM taxa_merge_map m
    WHERE d.idtax_n = m.from_id AND d.is_preferred
      AND (EXISTS (SELECT 1 FROM taxa_backbone_link k
                   WHERE k.idtax_n = m.to_id AND k.id_backbone = d.id_backbone
                     AND k.is_preferred)
           OR EXISTS (SELECT 1 FROM taxa_backbone_link o
                      JOIN taxa_merge_map mo ON o.idtax_n = mo.from_id
                      WHERE mo.to_id = m.to_id AND o.idtax_n < d.idtax_n
                        AND o.id_backbone = d.id_backbone AND o.is_preferred))")

  if (n_drop + n_pref > 0) {
    cli::cli_alert_info("backbone links: {n_drop} already held by the keeper \\
                        dropped, {n_pref} kept as not preferred")
  }
  invisible(NULL)
}


# Rewrite the flat family columns of each root genus and its whole subtree
# from the genus's family row. Returns the number of rows changed.
.dupgen_rewrite_flat <- function(con, roots, flat_cols) {
  q <- function(x) DBI::dbQuoteIdentifier(con, x)
  sel_root <- paste(sprintf("f.%s", q(flat_cols)), collapse = ", ")
  sel_kid  <- paste(sprintf("s.%s", q(flat_cols)), collapse = ", ")
  set      <- paste(sprintf("%s = COALESCE(s.%s, t.%s)", q(flat_cols),
                            q(flat_cols), q(flat_cols)), collapse = ", ")
  differs  <- paste(sprintf("t.%s IS DISTINCT FROM COALESCE(s.%s, t.%s)",
                            q(flat_cols), q(flat_cols), q(flat_cols)),
                    collapse = " OR ")
  DBI::dbExecute(con, sprintf("
    WITH RECURSIVE s AS (
      SELECT g.idtax_n, %s, 1 AS depth
      FROM table_taxa g JOIN table_taxa f ON f.idtax_n = g.id_parent
      WHERE g.idtax_n IN (%s)
      UNION ALL
      SELECT c.idtax_n, %s, s.depth + 1
      FROM table_taxa c JOIN s ON c.id_parent = s.idtax_n
      WHERE s.depth < 5
    )
    UPDATE table_taxa t SET %s FROM s
    WHERE t.idtax_n = s.idtax_n AND (%s)",
    sel_root, .dupgen_ids(roots), sel_kid, set, differs))
}
