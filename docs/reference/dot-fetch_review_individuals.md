# Fetch Tree Details for a Review (Internal Helper)

Fetch Tree Details for a Review (Internal Helper)

## Usage

``` r
.fetch_review_individuals(con, id_n)
```

## Arguments

- con:

  Main database connection or pool

- id_n:

  Integer vector of individual IDs

## Value

Tibble with id_n, tag, id_liste_plots, plot_name, idtax_n (as stored)
and ind_idtax (the field identification, synonyms resolved through
\`table_idtax\`: the \`idtax_f\` of \`merge_individuals_taxa()\`)
