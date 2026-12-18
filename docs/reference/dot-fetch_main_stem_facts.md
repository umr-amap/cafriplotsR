# Latest quadrat, diameter and status of a set of stems

Latest quadrat, diameter and status of a set of stems

## Usage

``` r
.fetch_main_stem_facts(id_n, con)
```

## Arguments

- id_n:

  Integer vector of individual ids.

- con:

  Connection or pool to the main database.

## Value

Data frame with `id_n`, `quadrat`, `stem_diameter` and `stem_status`,
one row per id, `NA` where not recorded.
