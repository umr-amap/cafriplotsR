# Query individual features with improved architecture

Query individual features with improved architecture

## Usage

``` r
query_individual_features(
  individual_ids = NULL,
  trait_ids = NULL,
  id_trait_measures = NULL,
  include_multi_census = FALSE,
  format = c("wide", "long"),
  issues = c("remove", "include", "ignore"),
  include_metadata = FALSE,
  include_individuals = FALSE,
  census_strategy = c("last", "first", "mean"),
  con = NULL,
  backbone = "internal",
  include_same_tree = TRUE,
  share_census_measurements = NULL
)
```

## Arguments

- individual_ids:

  Numeric vector of individual IDs

- trait_ids:

  Numeric vector of trait IDs (optional filter)

- id_trait_measures:

  Integer vector of trait measurement IDs to filter on (optional). When
  provided, only the specified measurements are returned.

- include_multi_census:

  Include multiple census data

- format:

  Output format: "wide" (pivot) or "long" (raw)

- issues:

  Character. How to handle flagged measurements: "remove" (default, drop
  flagged rows), "include" (keep rows and add issue column), or "ignore"
  (keep rows, no issue column).

- include_metadata:

  Include trait measurement features (only available with format="long")

- include_individuals:

  Include linked individual data

- census_strategy:

  Character. Which census to keep when \`include_multi_census = FALSE\`:
  "last" (default), "first", or "mean" (no census filtering, all
  measurements kept). The census is selected per plot across all traits,
  so a trait with no measurement at the selected census is dropped from
  the result and named in a warning.

- con:

  Database connection (optional)

- backbone:

  Character. Backbone used for synonym resolution when fetching linked
  individuals: `"internal"` (default) for `table_taxa`, or the code of a
  backbone registered in the taxa database (see
  [`list_backbones()`](https://umr-amap.github.io/cafriplotsR/reference/list_backbones.md)),
  such as `"wcvp"`.

- include_same_tree:

  Logical. Also return the measurements recorded on the other rows of
  the same tree - an observatory row and its permanent-plot row, linked
  by `data_individuals.id_n_reference`. Default `TRUE`. A borrowed
  measurement is attached to the requested individual and keeps its
  plot, census and date; the column `id_n_source` gives the row it was
  recorded on (`NA` for the individual's own). Ignored when
  `id_trait_measures` is given, and on a database without the column.
  Functions that compute from an individual's own series (stem status,
  growth) pass `FALSE`.

- share_census_measurements:

  Logical. With `include_same_tree`, also share the measurements of
  another row that are linked to a census. Default `NULL`: in long
  format only. In wide format a census of another plot would mix with
  the individual's own series, so only measurements recorded without a
  census are shared.

## Value

Tibble with individual features in requested format
