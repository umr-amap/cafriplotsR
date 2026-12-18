# Similarity threshold from the percentage field

Similarity threshold from the percentage field

## Usage

``` r
.taxo_threshold_from_percent(percent)
```

## Arguments

- percent:

  Numeric value of the field, possibly \`NULL\` or \`NA\` while the user
  is typing.

## Value

The threshold as a proportion in 0-1. An empty field falls back to
\[.default_min_similarity()\]; values outside 0-100 are clamped.
