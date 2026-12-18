# Give each individual the measurements of the other rows of its tree

A measurement borrowed from another row is copied onto the requested
individual (\`id_data_individuals\`), and \`id_n_source\` says which row
it was recorded on (\`NA\` for the individual's own). It keeps
everything else it was recorded with - its plot
(\`id_table_liste_plots\`), its census (\`id_sub_plots\`), its date - so
a shared measurement is never mistaken for one of the plot's own.

## Usage

``` r
.share_same_tree_measurements(
  raw_data,
  individual_ids,
  sources,
  share_census = FALSE
)
```

## Arguments

- raw_data:

  Measurements as read by \[fetch_trait_measurements()\], for the
  requested individuals and the rows of \`sources\`.

- individual_ids:

  Requested individuals.

- sources:

  Output of \[.same_tree_sources()\].

- share_census:

  Logical. Share census-linked measurements too.

## Value

\`raw_data\` restricted to the requested individuals, with the borrowed
measurements added and the column \`id_n_source\`.

## Details

Census-linked measurements of another row are shared only when
\`share_census\` is \`TRUE\`: a diameter measured in the observatory is
not one of the permanent plot's censuses, and must not enter its census
series, its census selection or its computations (decided 2026-12-03,
design note §5).
