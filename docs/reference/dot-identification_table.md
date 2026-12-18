# Stems identified otherwise than the main stem of their tree

Stems identified otherwise than the main stem of their tree

## Usage

``` r
.identification_table(links = NULL, groups = NULL)
```

## Arguments

- links:

  [`.main_stem_link_table()`](https://umr-amap.github.io/cafriplotsR/reference/dot-main_stem_link_table.md)
  or `NULL`.

- groups:

  [`.multi_stem_table()`](https://umr-amap.github.io/cafriplotsR/reference/dot-multi_stem_table.md)
  or `NULL`.

## Value

Data frame, contradictions first, then differences of level; no row when
there is none.
