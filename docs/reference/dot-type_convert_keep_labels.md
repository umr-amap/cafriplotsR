# Convert text columns to their natural type, unless that merges values

\`read.csv()\` turns a column of \`"22.1"\` and \`"22.10"\` into two
equal numbers, and those are two recruits. Each column is converted as
\`read.csv()\` would convert it, except a column where two different
strings would become the same number: that one stays text, so nothing
written in the field is lost. In an Excel workbook the question does not
arise - readxl types a column from its cells, and a cell typed as a
number already holds \`22.1\`.

## Usage

``` r
.type_convert_keep_labels(df)
```

## Arguments

- df:

  Data frame of character columns.

## Value

\`df\` with converted columns.
