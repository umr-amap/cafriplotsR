# Taxonomic Validator Module - Server

Taxonomic Validator Module - Server

## Usage

``` r
mod_taxonomic_validator_server(
  id,
  preliminary_links,
  con_taxa,
  i18n,
  con = NULL
)
```

## Arguments

- id:

  Module namespace ID

- preliminary_links:

  Reactive containing the references retrieved in Step 4 (one row per
  reference, \`id_specimen\` missing when not found)

- con_taxa:

  Reactive taxa database connection pool. Kept for compatibility: taxon
  names are read through \`add_taxa_table_taxa()\`.

- i18n:

  Reactive returning translator object

- con:

  Reactive main database connection pool, used to read the stored links,
  trees and specimens.

## Value

List of reactives: \`validated_links\`, the plan of changes from
\`.link_review_plan()\` once confirmed, and \`is_complete\`
