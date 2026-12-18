# Link the rows of two plots that record the same trees

For a plot whose trees also stand in another plot - a phenological
observatory inside a permanent plot - each row of \`from_plot\` is
given, in \`data_individuals.id_n_reference\`, the row of \`to_plot\`
that records the same tree. Run it after importing whichever of the two
plots arrives second; the direction is always the same: \`from_plot\`
holds the rows that point, \`to_plot\` the references.

## Usage

``` r
link_same_tree(from_plot, to_plot, pairs = NULL, con = NULL, dry_run = TRUE)
```

## Arguments

- from_plot:

  Character. Plot whose rows point (the observatory).

- to_plot:

  Character. Plot whose rows stand for the trees (the permanent plot).

- pairs:

  Optional data frame with columns \`from_tag\` and \`to_tag\`, when the
  two inventories number the trees differently. Without it, rows are
  matched on identical tags.

- con:

  Connection to the main database. Created when \`NULL\`.

- dry_run:

  Logical. When \`TRUE\` (default), nothing is written.

## Value

Invisibly, a list of tibbles: \`linked\` (the links written, or to
write), \`unmatched\` (rows of \`from_plot\` with no counterpart),
\`ambiguous\` (several counterparts), \`conflicts\` (rows already linked
elsewhere, or whose link would make a chain) and \`taxonomy\` (links
whose two rows carry different identifications).

## Details

Rows are matched on their tag as written in the field (\`tag_label\`,
through \`.individual_tag_key()\`), or on explicit pairs. A link is
written only for a one-to-one match; everything else is returned for
review and left unlinked. The taxonomy of the two rows is compared but
never blocks a link.

## Examples

``` r
if (FALSE) { # \dontrun{
# The full inventory of a DynAfFor plot arrives after the observatory
link_same_tree(from_plot = "loundoungou_pheno_observatory",
               to_plot = "loundoungou_P1Ouest")
} # }
```
