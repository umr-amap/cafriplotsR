# Codes of a multiple attribute, one string per row

OpenForis writes a multiple code attribute as `name[1]`, `name[2]`, ...
columns.

## Usage

``` r
.openforis_multi_codes(df, stem)
```

## Arguments

- df:

  Data frame.

- stem:

  Attribute name, e.g. `"observation"`.

## Value

Character vector, codes joined by ";", NA when none.
