# Fetch the Last Change of Field Identification (Internal Helper)

Changes of \`data_individuals.idtax_n\` are logged in
\`followup_updates_individuals\` with \`modif_type = 'idtax_n'\`. Since
the \`followup_idtax\` migration a row also holds the taxon before
(\`idtax_n\`) and after (\`idtax_n_new\`) and who made it
(\`created_by\`); older rows only date the change. A tree with no row
has no recorded change - which is not proof that its identification
dates from the plot installation, as changes were not always logged.

## Usage

``` r
.fetch_review_id_history(con, id_n)
```

## Arguments

- con:

  Main database connection or pool

- id_n:

  Integer vector of individual IDs

## Value

Tibble with id_n, modif_date (Date), idtax_before, modif_by, one row per
individual with a recorded change (the latest); empty when the table
cannot be read
