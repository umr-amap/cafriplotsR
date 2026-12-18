# =============================================================================
# How the phylogeny data of the package are built
#
#   phylo_janssens  the published tree, unchanged
#   phylo_tips      link between its tips and the taxonomic backbone (idtax_n)
#
# Run it again when species have been added to, or corrected in, the backbone.
# It is NOT needed after a change of synonymy: synonyms are resolved each time
# get_phylo_tree() is called.
#
#   source(system.file("phylogeny", "build_phylogeny.R", package = "CafriplotsR"))
#
# The database is only read. The new table and the list of changes are left in
# the session as `phylo_tips` and `phylo_tips_changes`. They are written to
# data/ only when the script is run from the root of the package sources.
#
# Matching rules: see .match_phylo_tips() in R/phylogeny.R.
# =============================================================================

library(CafriplotsR)

# 1. published tree -----------------------------------------------------------
# File "oo_330891.tre", from Janssens et al. 2020,
# https://doi.org/10.3897/BDJ.8.e39677
# It is included in the package as `phylo_janssens`. To build it from the
# original file, set `dir_phylo` to its folder before running the script.

if (exists("dir_phylo")) {
  phylo_janssens <- ape::read.nexus(file.path(dir_phylo, "oo_330891.tre"))
} else {
  phylo_janssens <- CafriplotsR::phylo_janssens
}
stopifnot(length(phylo_janssens$tip.label) == 36106,
          !anyDuplicated(phylo_janssens$tip.label))

# 2. taxonomic backbone -------------------------------------------------------
# A data frame `taxa` already in the session is used as is, for instance a
# saved copy of this query

if (!exists("taxa")) {
  taxa <- DBI::dbGetQuery(
    call.mydb.taxa(),
    "SELECT idtax_n::int AS idtax_n, idtax_good_n::int AS idtax_good_n,
            id_parent::int AS id_parent, tax_fam, tax_gen, tax_esp, tax_level,
            author1
     FROM table_taxa"
  )
}

# 3. ids already chosen -------------------------------------------------------
# They only decide between entries that are equally good (same name entered
# several times). The first version (December 2026) started from a matching
# made in 2021, match_tips_rainbio_tax_backbone.csv, after which each version
# starts from the previous one.

previous <- CafriplotsR::phylo_tips
previous_id <- previous$idtax_n[match(phylo_janssens$tip.label,
                                      previous$tip_label)]

# 4. matching -----------------------------------------------------------------

phylo_tips <- CafriplotsR:::.match_phylo_tips(
  phylo_janssens$tip.label, taxa, previous_id
)

# 5. review -------------------------------------------------------------------

print(table(phylo_tips$match_type))

phylo_tips_changes <- data.frame(
  tip_label = phylo_tips$tip_label,
  previous = previous_id,
  new = phylo_tips$idtax_n,
  match_type = phylo_tips$match_type
)
phylo_tips_changes <- phylo_tips_changes[
  !(phylo_tips_changes$previous == phylo_tips_changes$new) %in% TRUE &
    !(is.na(phylo_tips_changes$previous) & is.na(phylo_tips_changes$new)), ]
message(nrow(phylo_tips_changes), " tip(s) changed, see `phylo_tips_changes`")

# 6. save ---------------------------------------------------------------------

in_sources <- file.exists("DESCRIPTION") &&
  identical(read.dcf("DESCRIPTION", "Package")[[1]], "CafriplotsR")

if (in_sources) {
  save(phylo_janssens, file = "data/phylo_janssens.rda", compress = "xz",
       version = 3)
  save(phylo_tips, file = "data/phylo_tips.rda", compress = "xz", version = 3)
  message("Saved to data/: review the changes, then commit and reinstall")
}
