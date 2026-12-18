# Check the links between rows of the same tree

Lists what a person should look at in the groups of rows linked by
\`data_individuals.id_n_reference\` (one physical tree recorded in
several inventories). Nothing is changed. Taxonomy never blocks a link:
these are things to review, not errors.

## Usage

``` r
check_same_tree_links(plot_name = NULL, con = NULL, con_taxa = NULL)
```

## Arguments

- plot_name:

  Character vector, optional. Only the trees with a row in these plots.

- con:

  Connection to the main database. Created when \`NULL\`.

- con_taxa:

  Connection to the taxa database, for taxon names and precision.
  Optional: without it, identifications are compared on their accepted
  ids only.

## Value

Invisibly, a list of tibbles:

- \`summary\`:

  One row per check, with the number of trees concerned.

- \`chains\`:

  Rows pointing at a row that itself points elsewhere. The database
  trigger forbids them; any found predate it.

- \`reference_not_visible\`:

  Rows whose reference this account cannot read (row-level security):
  their tree is resolved without it.

- \`same_plot\`:

  Trees with two rows in the same plot: a duplicate to merge, not a link
  to keep.

- \`identification\`:

  Trees whose rows carry different accepted identifications, with the
  one that governs the tree.

- \`specimens\`:

  Trees with several specimens at the highest link priority that
  disagree.

- \`measurements\`:

  The same feature measured on the same date on two rows of a tree, with
  different values.

## Examples

``` r
if (FALSE) { # \dontrun{
res <- check_same_tree_links(plot_name = "bouamir_pheno_observatory")
res$identification
} # }
```
