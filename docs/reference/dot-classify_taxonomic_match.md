# Compare a Specimen's Taxon with a Tree's (Internal Helper)

Compare a Specimen's Taxon with a Tree's (Internal Helper)

## Usage

``` r
.classify_taxonomic_match(
  ind_idtax,
  spec_idtax,
  ind_family,
  spec_family,
  ind_genus,
  spec_genus,
  ind_species,
  spec_species
)
```

## Value

Character vector: \`"exact"\`, \`"same_genus"\`, \`"same_family"\`,
\`"different_family"\`, \`"unknown"\` (a name is missing), or \`NA\`
when there is no specimen
