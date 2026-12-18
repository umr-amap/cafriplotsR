# Flat individual columns offered by the census mapping

The columns of \`data_individuals\` that describe the tree itself and
are written only for recruits. \`sous_plot_name\` is deliberately
absent: the column is superseded and no longer maintained, so a file
column naming a subplot belongs on the \`quadrat\` feature instead of
here.

## Usage

``` r
.census_individual_fields()
```

## Value

Character vector of column names.

## Details

\`main_stem_parent_tag\` and \`previous_smalltree_tag\` are not columns
of the table: they name a stem of the enclosing or of the nested plot,
and are resolved to \`stem_grouping\` and \`id_n_previous\`.
