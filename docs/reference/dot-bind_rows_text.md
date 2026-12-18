# Bind data frames read from several workbooks

Two exports of the same form can give one column two types (a column
empty in one workbook is read as logical), so every column is bound as
text. A single table is returned as it was read.

## Usage

``` r
.bind_rows_text(...)
```

## Arguments

- ...:

  Data frames.

## Value

One data frame.
