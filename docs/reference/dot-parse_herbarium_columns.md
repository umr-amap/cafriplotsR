# Parse Herbarium Columns (Internal Helper)

Extracts every collector and specimen number from the herbarium_nbe_char
and herbarium_nbe_type columns, one row per reference. A tree can carry
several references: several numbers in one cell, and both columns
filled.

## Usage

``` r
.parse_herbarium_columns(individuals)
```

## Arguments

- individuals:

  Data frame with columns: id_n, herbarium_nbe_char, herbarium_nbe_type,
  and optionally tag, code_individu, plot_name, idtax_n

## Value

Data frame with one row per reference: id_n, tag, code_individu,
plot_name, idtax_n, extracted_collector, extracted_number,
extracted_suffix, link_type, source_column, original_value

## Details

\- herbarium_nbe_type gives \`type_individual\` links: the specimen was
collected from this tree. - herbarium_nbe_char gives
\`referenced_individual\` links: the tree was identified as the same
species as the specimen.

The same reference written in both columns of one tree is kept once, as
\`type_individual\`.
