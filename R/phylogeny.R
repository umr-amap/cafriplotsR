# =============================================================================
# PHYLOGENY: ORIGINAL TREE + TAXON IDS
#
# The published tree (`phylo_janssens`) is never edited. `phylo_tips` links its
# tips to the taxonomic backbone through idtax_n, and current names are looked
# up when the tree is requested. `phylo_tips` is built by inst/phylogeny/build_phylogeny.R.
# =============================================================================

#' Get the phylogeny with up-to-date species names
#'
#' @description
#' Returns the megaphylogeny of Janssens et al. (2020) with its tips named
#' after the current taxonomic backbone. The published tree
#' ([phylo_janssens]) is stored unchanged; names are resolved from the taxon id
#' of each tip ([phylo_tips]) at the time of the call, so the tree does not
#' become outdated when the taxonomy is revised.
#'
#' @details
#' Several published tips can now be the same species. Only one of them can
#' have the species name, because most functions computing phylogenetic
#' diversity look tips up by name and give no warning when a name is repeated.
#' The choice is never random: see [resolve_phylo_tips()] for the rule. The
#' other tips are removed, or kept under a distinct label, depending on
#' `duplicates`.
#'
#' @section Reproducibility:
#' The names depend on the backbone on the day of the call. The table that was
#' used, with its date and the decision made for each tip, is attached to the
#' tree: `attr(tree, "tips")`. Save it with your results, and give it back
#' through `tips` to get exactly the same tree later, whatever happened to the
#' backbone in between. The attribute is lost when the tree is modified with
#' \pkg{ape}, so extract it first.
#'
#' The published tree is read by \pkg{ape} as unrooted only because its
#' outgroups form a trichotomy at the base. Without them (the default) the
#' tree is rooted.
#'
#' The package \pkg{ape} is needed. It is not installed with CafriplotsR: use
#' `install.packages("ape")`.
#'
#' @param labels Character. What to use as tip labels:
#'   * `"name"` (default): current species name, as `Genus_species`.
#'   * `"idtax_n"`: id of the current species. Prefer `"name"` to join with
#'     other data: some species are entered more than once in the backbone,
#'     under different ids.
#'   * `"original"`: names as published. All tips are kept and no database
#'     connection is needed.
#' @param unmatched Character. Tips that are not linked to a species of the
#'   backbone are kept under their published name (`"keep"`, default) or
#'   removed (`"drop"`).
#' @param duplicates Character. What to do with the additional tips of a
#'   species: remove them (`"drop"`, default) or keep them (`"keep"`), labelled
#'   with the current and the published name, as
#'   `Bridelia_scleroneura__Bridelia_tomentosa`.
#' @param outgroups Logical. Keep the five gymnosperm outgroups? Default
#'   `FALSE`.
#' @param tips Data frame returned by [resolve_phylo_tips()]. By default it is
#'   computed with the current backbone. Supply it to reuse or adjust it.
#' @param con_taxa Connection to the taxa database. If `NULL`,
#'   [call.mydb.taxa()] is used.
#'
#' @return An object of class `phylo`. Except with `labels = "original"`, the
#'   table of tips is attached as attribute `"tips"`.
#'
#' @seealso [resolve_phylo_tips()], [phylo_janssens], [phylo_tips]
#'
#' @examples
#' \dontrun{
#' tree <- get_phylo_tree()
#'
#' # which tips were removed, and why
#' tips <- attr(tree, "tips")
#' subset(tips, !kept)
#'
#' # save the table, and get the same tree again later
#' write.csv(tips, "phylo_tips_used.csv", row.names = FALSE)
#' tree <- get_phylo_tree(tips = read.csv("phylo_tips_used.csv"))
#' }
#' @export
get_phylo_tree <- function(labels = c("name", "idtax_n", "original"),
                           unmatched = c("keep", "drop"),
                           duplicates = c("drop", "keep"),
                           outgroups = FALSE,
                           tips = NULL,
                           con_taxa = NULL) {

  labels <- match.arg(labels)
  unmatched <- match.arg(unmatched)
  duplicates <- match.arg(duplicates)

  if (!requireNamespace("ape", quietly = TRUE)) {
    stop("Package 'ape' is needed to get the phylogeny. ",
         "Install it with: install.packages(\"ape\")", call. = FALSE)
  }

  tree <- CafriplotsR::phylo_janssens

  if (labels == "original") {
    tips <- CafriplotsR::phylo_tips
    tips$kept <- TRUE
    new_labels <- tips$tip_label
  } else {
    if (is.null(tips)) tips <- resolve_phylo_tips(con_taxa = con_taxa)
    needed <- c("tip_label", "idtax_n", "match_type", "idtax_species",
                "species", "kept")
    if (!all(needed %in% names(tips))) {
      stop("`tips` must be a table returned by resolve_phylo_tips()",
           call. = FALSE)
    }
    new_labels <- gsub(" ", "_", tips$species)
    if (labels == "idtax_n") {
      new_labels <- ifelse(is.na(tips$idtax_species), new_labels,
                           as.character(tips$idtax_species))
    }
    if (duplicates == "keep") {
      extra <- !tips$kept %in% TRUE
      new_labels[extra] <- paste0(new_labels[extra], "__",
                                  tips$tip_label[extra])
    }
  }

  pos <- match(tree$tip.label, tips$tip_label)
  if (anyNA(pos)) {
    stop(sum(is.na(pos)), " tip(s) of the tree are missing from `tips`",
         call. = FALSE)
  }
  tips <- tips[pos, ]

  is_outgroup <- tips$match_type == "outgroup"
  keep <- tips$kept %in% TRUE | duplicates == "keep"
  if (unmatched == "drop") {
    id <- if (labels == "original") tips$idtax_n else tips$idtax_species
    keep <- keep & !is.na(id)
  }
  # outgroups are never in the backbone: only `outgroups` decides for them
  keep[is_outgroup] <- isTRUE(outgroups)

  tree$tip.label <- new_labels[pos]
  if (anyDuplicated(tree$tip.label[keep])) {
    stop("`tips` gives the same label to several tips that are kept",
         call. = FALSE)
  }
  if (!all(keep)) tree <- ape::drop.tip(tree, which(!keep))

  if (labels != "original") {
    rownames(tips) <- NULL
    attr(tree, "tips") <- tips
  }
  tree
}


#' Link the tips of the phylogeny to current species
#'
#' @description
#' Looks up the current accepted species of each tip of the phylogeny, and
#' shows which tips [get_phylo_tree()] keeps when several of them are now the
#' same species.
#'
#' @details
#' Synonyms are followed to the accepted taxon, and infraspecific taxa are
#' brought back to their species. Tips without a taxon id, or whose taxon is
#' no longer placed in a species, keep their published name.
#'
#' Among tips that are now the same species, the one published under the
#' accepted name is kept, otherwise the first one in the tree.
#'
#' @param tips Data frame with columns `tip_label`, `idtax_n` and `match_type`.
#'   Default is [phylo_tips].
#' @param con_taxa Connection to the taxa database. If `NULL`,
#'   [call.mydb.taxa()] is used.
#'
#' @return The `tips` table, in the same order, with the additional columns:
#'   \describe{
#'     \item{idtax_species}{Id of the current accepted species, `NA` if none}
#'     \item{species}{Current species name (published name if no species)}
#'     \item{family}{Current family, `NA` if no species}
#'     \item{n_tips}{Number of tips that are this species}
#'     \item{kept}{Does the tip represent the species in [get_phylo_tree()]?
#'       Can be edited to make another choice}
#'     \item{decision}{Why: `"only tip"`, `"accepted name"`,
#'       `"first in tree"`, or `"same species as <tip>"` for tips not kept}
#'     \item{resolved_on}{Date of the taxonomy used}
#'   }
#'
#' @seealso [get_phylo_tree()]
#'
#' @examples
#' \dontrun{
#' tips <- resolve_phylo_tips()
#' # tips that are now the same species
#' subset(tips, n_tips > 1)
#' }
#' @export
resolve_phylo_tips <- function(tips = NULL, con_taxa = NULL) {

  if (is.null(tips)) tips <- CafriplotsR::phylo_tips
  if (is.null(con_taxa)) con_taxa <- call.mydb.taxa()

  taxa <- .fetch_phylo_taxa(tips$idtax_n, con_taxa)
  res <- .resolve_phylo_tips(tips, taxa)
  res$resolved_on <- Sys.Date()

  n_in <- sum(!res$match_type %in% "outgroup")
  n_species <- sum(!is.na(res$idtax_species))
  n_dropped <- sum(!res$kept)
  cli::cli_alert_info(
    "Phylogeny: {n_species} of {n_in} tips linked to a current species"
  )
  if (n_dropped > 0) {
    cli::cli_alert_info(
      "{n_dropped} tip{?s} {?is/are} the same species as another tip (see {.code kept} and {.code decision} in the table of tips)"
    )
  }

  res
}


#' Fetch the taxa needed to resolve a set of ids
#'
#' Fetches the ids, then the accepted taxa and parents they point to, until
#' nothing is missing (synonyms can point to other synonyms).
#'
#' @param ids Integer vector of idtax_n
#' @param con_taxa Connection or pool to the taxa database
#' @return Data frame, one row per taxon
#' @keywords internal
#' @noRd
.fetch_phylo_taxa <- function(ids, con_taxa) {

  fetch <- function(x) {
    DBI::dbGetQuery(con_taxa, paste0(
      "SELECT idtax_n::int AS idtax_n, idtax_good_n::int AS idtax_good_n,
              id_parent::int AS id_parent, tax_fam, tax_gen, tax_esp, tax_level
       FROM table_taxa
       WHERE idtax_n IN (", paste(x, collapse = ","), ")"
    ))
  }

  done <- integer(0)
  todo <- unique(stats::na.omit(as.integer(ids)))
  if (length(todo) == 0) return(fetch("NULL"))

  res <- list()
  while (length(todo) > 0) {
    new <- fetch(todo)
    res[[length(res) + 1]] <- new
    done <- c(done, todo)
    # the parent is only needed to bring infraspecific taxa back to species
    parents <- new$id_parent[new$tax_level %in% "infraspecific"]
    todo <- setdiff(stats::na.omit(c(new$idtax_good_n, parents)), done)
  }

  do.call(rbind, res)
}


#' Follow synonyms to the accepted taxon
#'
#' @param ids Integer vector of idtax_n
#' @param taxa Data frame with idtax_n and idtax_good_n
#' @return Integer vector of accepted ids. `NA` if the id, or a taxon it points
#'   to, is absent from `taxa`, or if synonyms point to each other.
#' @keywords internal
#' @noRd
.accepted_idtax <- function(ids, taxa) {

  current <- ids
  for (step in 1:20) {
    pos <- match(current, taxa$idtax_n)
    target <- taxa$idtax_good_n[pos]
    following <- ifelse(is.na(target), current, target)
    following[is.na(pos)] <- NA
    moved <- !is.na(following) & following != current
    current <- following
    if (!any(moved)) return(current)
  }

  current[moved] <- NA
  current
}


#' Resolve tips with a taxonomy held in memory
#'
#' @param tips Data frame with tip_label, idtax_n, match_type
#' @param taxa Data frame with idtax_n, idtax_good_n, id_parent, tax_fam,
#'   tax_gen, tax_esp, tax_level
#' @return See [resolve_phylo_tips()]
#' @keywords internal
#' @noRd
.resolve_phylo_tips <- function(tips, taxa) {

  id <- .accepted_idtax(tips$idtax_n, taxa)

  # infraspecific taxa: go to the species, which can itself be a synonym
  pos <- match(id, taxa$idtax_n)
  parent <- taxa$id_parent[pos]
  infra <- taxa$tax_level[pos] %in% "infraspecific" & !is.na(parent)
  id[infra] <- .accepted_idtax(parent[infra], taxa)

  pos <- match(id, taxa$idtax_n)
  is_species <- taxa$tax_level[pos] %in% c("species", "infraspecific") &
    !is.na(taxa$tax_gen[pos]) & !is.na(taxa$tax_esp[pos])

  published <- gsub("_", " ", tips$tip_label)
  tips$idtax_species <- ifelse(is_species, id, NA_integer_)
  tips$species <- ifelse(
    is_species, paste(taxa$tax_gen[pos], taxa$tax_esp[pos]), published
  )
  tips$family <- ifelse(is_species, taxa$tax_fam[pos], NA_character_)

  # Duplicates are searched by name, not by id: the same species can be entered
  # several times in the backbone, and an unlinked tip can have the name of a
  # linked one.
  tips$n_tips <- as.integer(
    stats::ave(seq_along(tips$species), tips$species, FUN = length)
  )
  # published under the accepted name first, then order in the tree
  ranked <- order(published != tips$species, seq_along(published))
  tips$kept <- FALSE
  tips$kept[ranked] <- !duplicated(tips$species[ranked])

  kept_tip <- tips$tip_label[tips$kept][match(tips$species,
                                              tips$species[tips$kept])]
  tips$decision <- ifelse(
    !tips$kept, paste("same species as", kept_tip),
    ifelse(tips$n_tips == 1, "only tip",
           ifelse(published == tips$species, "accepted name", "first in tree"))
  )

  tips
}


#' Match published tip names to the taxonomic backbone
#'
#' Used by inst/phylogeny/build_phylogeny.R to build [phylo_tips]. The id returned is that
#' of the published name itself, not of its accepted name: synonymy is resolved
#' later, by [resolve_phylo_tips()].
#'
#' The tree gives names without authors, so homonyms have to be told apart:
#' \enumerate{
#'   \item misapplied names (author "auct.") are never used
#'   \item an accepted entry is preferred to a synonym
#'   \item among several accepted entries, the previous id is used if it is one
#'     of them, otherwise the smallest id
#'   \item among synonyms, the same applies if they all lead to the same
#'     accepted taxon. Otherwise only the previous id can decide, and without
#'     it the tip is left unmatched
#' }
#'
#' @param tip_label Character vector, as Genus_species
#' @param taxa Data frame with idtax_n, idtax_good_n, tax_gen, tax_esp,
#'   tax_level, author1
#' @param previous_id Integer vector along `tip_label`: ids from an earlier
#'   matching (`NA` if none)
#' @return Data frame with tip_label, idtax_n, match_type
#' @keywords internal
#' @noRd
.match_phylo_tips <- function(tip_label, taxa,
                              previous_id = rep(NA_integer_, length(tip_label))) {

  stopifnot(length(previous_id) == length(tip_label),
            !anyDuplicated(tip_label))

  published <- gsub("_", " ", tip_label)
  taxa$species <- paste(taxa$tax_gen, taxa$tax_esp)

  entries <- taxa[taxa$tax_level %in% "species" & taxa$species %in% published, ]
  entries$accepted <- .accepted_idtax(entries$idtax_n, taxa)
  entries$misapplied <- grepl("\\bauct\\b", entries$author1, ignore.case = TRUE)
  entries <- entries[order(entries$idtax_n), ]
  by_name <- split(entries, entries$species)

  match_one <- function(name, previous) {
    e <- by_name[[name]]
    if (is.null(e)) return(list(NA_integer_, "not_in_backbone"))

    e <- e[!e$misapplied, ]
    if (nrow(e) == 0) return(list(NA_integer_, "misapplied_only"))

    own <- e[e$accepted %in% e$idtax_n & e$accepted == e$idtax_n, ]
    candidates <- if (nrow(own) > 0) own else e
    type <- if (nrow(own) > 0) "accepted" else "synonym"

    if (previous %in% candidates$idtax_n) return(list(previous, type))
    if (type == "synonym" && length(unique(candidates$accepted)) > 1) {
      return(list(NA_integer_, "ambiguous"))
    }
    list(candidates$idtax_n[1], type)
  }

  res <- Map(match_one, published, as.integer(previous_id))
  match_type <- vapply(res, function(x) x[[2]], character(1), USE.NAMES = FALSE)
  match_type[startsWith(tip_label, "OUT_")] <- "outgroup"

  data.frame(
    tip_label = tip_label,
    idtax_n = vapply(res, function(x) x[[1]], integer(1), USE.NAMES = FALSE),
    match_type = match_type
  )
}
