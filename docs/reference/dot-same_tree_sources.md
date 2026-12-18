# The other rows of the tree of each individual

The other rows of the tree of each individual

## Usage

``` r
.same_tree_sources(individual_ids, con)
```

## Arguments

- individual_ids:

  Integer vector of requested individuals.

- con:

  Connection to the main database.

## Value

Tibble \`id_n\` (a requested individual) and \`id_n_source\` (another
row of its tree), one row per pair; empty when nothing is linked or the
column does not exist.
