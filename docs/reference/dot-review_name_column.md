# Name column of a matching result

Name column of a matching result

## Usage

``` r
.review_name_column(results)
```

## Arguments

- results:

  List returned by the matching module.

## Value

The column the run matched on, from \`results\$params\`. Results that do
not record it fall back to the first text column holding an unmatched
name, which is how decisions were placed before the column was recorded.
