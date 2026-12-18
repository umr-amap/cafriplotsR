# Validate previous_smalltree_tag

A link that does not resolve leaves the small tree to be counted as
dead, so it is an error. One that resolves to an unlikely stem is a
warning.

## Usage

``` r
.validate_previous_stems(
  recruits,
  features = NULL,
  con,
  con_taxa = NULL,
  i18n = NULL
)
```

## Arguments

- recruits:

  Data frame of recruits.

- features:

  Data frame with `plot_name`, `tag` and, where recorded, `quadrat`, or
  `NULL`.

- con:

  Connection or pool to the main database.

- con_taxa:

  Connection or pool to the taxa database, or `NULL`.

- i18n:

  Translator object from shiny.i18n, or `NULL`.

## Value

List with `errors` and `warnings`.
