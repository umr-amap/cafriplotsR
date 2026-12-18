# Fetch the First Census Year of Plots (Internal Helper)

Census years are stored on the census records of
\`data_liste_sub_plots\` (feature type \`census\`), not on the
measurements.

## Usage

``` r
.fetch_review_first_census(con, id_liste_plots)
```

## Arguments

- con:

  Main database connection or pool

- id_liste_plots:

  Integer vector of plot IDs

## Value

Tibble with id_liste_plots and first_census_year; empty when the tables
cannot be read
