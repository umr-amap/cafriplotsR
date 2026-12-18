# Stems recruited in the enclosing plot, and since when

Stems recruited in the enclosing plot, and since when

## Usage

``` r
.fetch_graduations(ids, con)
```

## Arguments

- ids:

  Integer vector of `id_n`.

- con:

  Database connection or pool to the main database.

## Value

Data frame with `id_n` (the old row), `id_n_new` and `graduation_date`,
the earliest date of the first census at which the new row was measured
(`NA` if it has none). No row without the column, or for a new row this
account cannot read.
