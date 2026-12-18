# Table of the identifications of the stems of one plot's multi-stem groups

Table of the identifications of the stems of one plot's multi-stem
groups

## Usage

``` r
.multi_stem_table(data, con_taxa = NULL)
```

## Arguments

- data:

  Individuals data frame with `multi_tiges_id`.

- con_taxa:

  Connection or pool to the taxa database, or `NULL`.

## Value

Data frame, one row per secondary stem whose main stem is in the same
table, with the columns of
[`.main_stem_link_table()`](https://umr-amap.github.io/cafriplotsR/reference/dot-main_stem_link_table.md)
it can fill.
