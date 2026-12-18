# Warn when an extraction holds several rows of the same tree

The observatory row and the permanent-plot row of a tree are two rows of
one tree: a count of stems or a total of basal area taken across both
counts it twice. Pairs of plots already linked by the plot hierarchy are
reported by \[.warn_overlapping_plot_links()\]; this warning covers the
trees whose rows sit in plots with no such link.

## Usage

``` r
.warn_same_tree_in_extraction(individuals, edges = NULL, max_show = 5L)
```

## Arguments

- individuals:

  Extraction with \`id_n\`, \`id_n_group\` and
  \`id_table_liste_plots_n\` (wide or long).

- edges:

  The result of \[.plot_link_edges()\], or \`NULL\`.

- max_show:

  Integer, how many pairs of plots to name.

## Value

Invisibly, the trees reported (\`id_n_group\`, \`n_rows\`, \`plots\`).
