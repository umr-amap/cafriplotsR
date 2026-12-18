#' phylo_janssens
#'
#' Megaphylogeny of Janssens et al. (2020), exactly as published: 36,106 tips,
#' including five gymnosperm outgroups (`OUT_...`). The names are those of the
#' publication and are never updated here. Use [get_phylo_tree()] to get the
#' tree with current species names.
#'
#' @docType data
#'
#' @usage data(phylo_janssens)
#'
#' @format An object of class phylo.
#'
#' @keywords datasets
#'
#' @references Janssens S. et al. (2020) A large-scale species level dated
#'   angiosperm phylogeny for evolutionary and ecological analyses.
#'   Biodiversity Data Journal 8: e39677. \doi{10.3897/BDJ.8.e39677}
#'
#' @seealso [get_phylo_tree()], [phylo_tips]
"phylo_janssens"


#' phylo_tips
#'
#' Link between the tips of [phylo_janssens] and the taxonomic backbone. The id
#' is that of the published name, which can be a synonym: the current species is
#' looked up by [resolve_phylo_tips()].
#'
#' The script that builds it is installed with the package:
#' `system.file("phylogeny", "build_phylogeny.R", package = "CafriplotsR")`.
#'
#' @docType data
#'
#' @usage data(phylo_tips)
#'
#' @format A data frame with one row per tip, in the order of the tree:
#' \describe{
#'   \item{tip_label}{Published name, as in `phylo_janssens$tip.label`}
#'   \item{idtax_n}{Taxon id of that name, `NA` if not linked}
#'   \item{match_type}{`"accepted"` or `"synonym"` (status of the name when it
#'     was linked), or why it is not linked: `"not_in_backbone"`,
#'     `"misapplied_only"` (only known as a misapplied name), `"ambiguous"`
#'     (homonyms that are different species) or `"outgroup"`}
#' }
#'
#' @keywords datasets
#'
#' @seealso [get_phylo_tree()]
"phylo_tips"


#' phylo_tree
#'
#' Phylogeny from Janssens et al 2020, with names updated in 2021. Kept only to
#' reproduce earlier results: use [get_phylo_tree()] instead.
#'
#' @details
#' In this version 81 tips were given the name of another species, because
#' their name was confused with a misapplied name or a homonym. For instance
#' *Erythrophleum suaveolens* is named *E. lasianthum*, and *Albizia zygia* is
#' named *Newtonia devredii*. When two tips ended up with the same name the
#' first one was kept, which was not always the right one.
#'
#' @docType data
#'
#' @usage data(phylo_tree)
#'
#' @format An object of class phylo
#'
#' @keywords datasets
#'
#'
#' @examples
#' data(phylo_tree)
"phylo_tree"



#' model_wd_2
#'
#' Linear model to predict whole-tree wood density from Global Wood Density database
#'
#' @docType data
#'
#' @usage data(model_wd_2)
#'
#' @format An object of class lm
#'
#' @keywords datasets
#' @references Momo et al 2020
#'
#'
#' @examples
#' data(model_wd_2)
"model_wd_2"


#' model_wd_1
#'
#' Linear model to predict whole-tree wood density from small branches wood density
#'
#' @docType data
#'
#' @usage data(model_wd_2)
#'
#' @format An object of class lm
#'
#' @keywords datasets
#' @references Momo et al 2020
#'
#' @examples
#' data(model_wd_2)
"model_wd_1"
