# Whether saved matching results belong to the data now loaded

Whether saved matching results belong to the data now loaded

## Usage

``` r
.restored_results_fit(params, data, column, include_authors)
```

## Arguments

- params:

  \`params\` of the saved results.

- data:

  data.frame now loaded (after column selection).

- column:

  Character, name column now selected.

- include_authors:

  Logical, author matching now selected.

## Value

\`TRUE\` when the results were computed on this column of these names,
with the same author setting.
