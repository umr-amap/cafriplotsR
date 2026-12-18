# Fetch Taxon Names for a Review (Internal Helper)

Fetch Taxon Names for a Review (Internal Helper)

## Usage

``` r
.fetch_review_taxa(idtax)
```

## Arguments

- idtax:

  Integer vector of taxon IDs

## Value

Tibble with idtax_n, family, genus, species and name (genus, species and
infraspecific rank when present)
