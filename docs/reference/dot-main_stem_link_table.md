# Table of the stems linked to a main stem of the parent plot

One row per stem, whether or not its link resolves and whether or not
there is something to review, so that the links can be checked one by
one.

## Usage

``` r
.main_stem_link_table(
  data,
  links,
  child_quadrat,
  facts,
  comparison,
  dbh_min = 10,
  con_taxa = NULL
)
```

## Arguments

- data:

  Individuals data frame.

- links:

  `links` of
  [`.resolve_main_stems()`](https://umr-amap.github.io/cafriplotsR/reference/dot-resolve_main_stems.md).

- child_quadrat:

  Quadrat of each row of `links`.

- facts:

  [`.fetch_main_stem_facts()`](https://umr-amap.github.io/cafriplotsR/reference/dot-fetch_main_stem_facts.md)
  of the named stems, one row per row of `links`.

- comparison:

  [`.compare_main_stem_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/dot-compare_main_stem_taxa.md),
  one per row of `links`.

- dbh_min:

  Diameter (cm) from which a stem belongs to the parent plot.

- con_taxa:

  Connection or pool to the taxa database, or `NULL`.

## Value

Data frame. `main_idtax_n` is the identification of the main stem after
[`.fetch_stem_identification()`](https://umr-amap.github.io/cafriplotsR/reference/dot-fetch_stem_identification.md),
and `main_identified_by` where it comes from. `to_review` names the
checks the stem fails; `row` is its row in the imported table, header
excluded.
