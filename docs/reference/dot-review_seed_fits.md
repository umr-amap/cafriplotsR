# Whether saved decisions belong to a matching result

Whether saved decisions belong to a matching result

## Usage

``` r
.review_seed_fits(saved_params, params)
```

## Arguments

- saved_params:

  \`params\` of the results the decisions were made on, or \`NULL\` when
  the saved project held no results.

- params:

  \`params\` of the results now available.

## Value

\`TRUE\` when both ran on the same column of the same names - or when
there were no saved results, in which case the saved decisions (if any)
can only be an empty start.
