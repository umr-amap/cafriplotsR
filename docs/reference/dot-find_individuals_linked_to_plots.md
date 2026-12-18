# Find the individuals of other plots pointing into a set of plots

Same as
[`.find_linked_individuals()`](https://umr-amap.github.io/cafriplotsR/reference/dot-find_linked_individuals.md)
for the deletion of whole plots: a join on the plot instead of a list of
every individual in it.

## Usage

``` r
.find_individuals_linked_to_plots(plot_ids, con)
```

## Arguments

- plot_ids:

  Integer vector of `id_liste_plots` about to be emptied.

- con:

  Database connection or pool.

## Value

Data frame as
[`.find_linked_individuals()`](https://umr-amap.github.io/cafriplotsR/reference/dot-find_linked_individuals.md)
returns it.
