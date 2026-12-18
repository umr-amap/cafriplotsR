# Clear the pointers found by .find_linked_individuals()

One transaction. Row-level security can hide a row from an UPDATE
without an error, so the number of rows changed is checked.

## Usage

``` r
.detach_linked_individuals(linked, con)
```

## Arguments

- linked:

  Data frame from
  [`.find_linked_individuals()`](https://umr-amap.github.io/cafriplotsR/reference/dot-find_linked_individuals.md).

- con:

  Database connection (not a pool).

## Value

Number of pointers cleared, invisibly.
