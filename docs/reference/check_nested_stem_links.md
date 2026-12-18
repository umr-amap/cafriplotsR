# Check the links between stems of nested plots

`data_individuals` holds two pointers to another individual:
`stem_grouping`, the main stem of the same tree, and `id_n_previous`,
the row the same stem had in a nested plot. What makes them right spans
several rows, so no constraint can check it. Read-only.

Checks performed:

- \`dangling_group\`:

  \`stem_grouping\` names an individual that does not exist, or that
  this account cannot read.

- \`chained_group\`:

  \`stem_grouping\` names a stem that is itself grouped under another:
  the group is split in two.

- \`foreign_group\`:

  The main stem is neither in the same plot nor in the plot this one is
  nested in.

- \`previous_not_nested\`:

  \`id_n_previous\` names a stem of a plot that is not nested in the
  plot of the stem. Skipped where the column does not exist.

- \`measured_after_graduation\`:

  A graduated stem has a diameter in its own plot in a year after the
  one it was first measured in the enclosing plot. Usually a mistaken
  link.

A main stem grouped under itself is not an issue: older data mark the
main stem of a group that way, newer data leave its \`stem_grouping\`
empty.

## Usage

``` r
check_nested_stem_links(con = NULL, plot_names = NULL, limit = 100)
```

## Arguments

- con:

  Database connection or pool to the main database. If NULL, connects
  with \[call.mydb()\].

- plot_names:

  Optional character vector: only check stems of these plots.

- limit:

  Integer. Maximum rows returned per issue type. Default 100.

## Value

\`NULL\` if everything is consistent, otherwise a named list of data
frames, one per issue type found.

## See also

\[check_plot_hierarchy_consistency()\] for the links between plots.

## Examples

``` r
if (FALSE) { # \dontrun{
con <- call.mydb()
check_nested_stem_links(con, plot_names = "mbalmayo001_smalltree")
} # }
```
