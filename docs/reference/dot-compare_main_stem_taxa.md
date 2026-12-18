# Compare the identification of linked stems with that of their main stem

Synonyms are resolved first. A difference is `"compatible"` when one
side is determined no further than the family, or when both accepted
names share a genus and at least one is not determined below it. Two
different species are `"different"` even within a genus.

## Usage

``` r
.compare_main_stem_taxa(child, main, con_taxa = NULL)
```

## Arguments

- child, main:

  Vectors of `idtax_n`.

- con_taxa:

  Connection or pool to the taxa database, or `NULL` to compare the raw
  ids.

## Value

Character vector: `"same"`, `"compatible"`, `"different"`, or `NA` where
either id is missing.
