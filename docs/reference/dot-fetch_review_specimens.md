# Fetch Specimen Details for a Review (Internal Helper)

Fetch Specimen Details for a Review (Internal Helper)

## Usage

``` r
.fetch_review_specimens(con, id_specimen)
```

## Arguments

- con:

  Main database connection or pool

- id_specimen:

  Integer vector of specimen IDs

## Value

Tibble with id_specimen, colnam, colnbr, suffix, spec_idtax (the
accepted taxon, synonyms resolved through \`table_idtax\`), detby, dety,
detm, detd
