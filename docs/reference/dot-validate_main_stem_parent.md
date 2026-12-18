# Validate main_stem_parent_tag

A link that cannot be resolved would be silently missing after the
import, so it is an error. One that resolves to an unlikely stem is a
warning: a mistyped tag usually names an existing stem, and only the
field data can tell. The quadrat is the stronger test, as it does not
depend on the identification, which can differ between two teams.

## Usage

``` r
.validate_main_stem_parent(
  data,
  features = NULL,
  con,
  con_taxa = NULL,
  dbh_min = 10,
  i18n = NULL
)
```

## Arguments

- data:

  Individuals data frame.

- features:

  Features data frame or `NULL`; its `quadrat` column is compared with
  the quadrat of the main stem.

- con:

  Connection or pool to the main database.

- con_taxa:

  Connection or pool to the taxa database, or `NULL`.

- dbh_min:

  Diameter (cm) from which a stem belongs to the parent plot.

- i18n:

  Translator object from shiny.i18n, or `NULL` to leave the messages in
  English.

## Value

List with `errors`, `warnings` and `links`, the complete table behind
them
([`.main_stem_link_table()`](https://umr-amap.github.io/cafriplotsR/reference/dot-main_stem_link_table.md)),
or `NULL` when no stem is linked.
