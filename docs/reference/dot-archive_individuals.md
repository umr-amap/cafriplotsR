# Copy individuals to the audit table before changing them

Literal values rather than `INSERT ... SELECT`: the shared columns of
the two tables are not all of the same type.

## Usage

``` r
.archive_individuals(ids, modif_type, con)
```

## Arguments

- ids:

  Integer vector of `id_n`.

- modif_type:

  What is about to change.

- con:

  Database connection inside an open transaction.

## Value

Number of rows copied.
