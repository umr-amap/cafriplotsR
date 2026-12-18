# Identification an extraction uses for a set of stems

The one of the linked specimen when there is one, else the stem's own
`idtax_n`: the rule of
[`merge_individuals_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/merge_individuals_taxa.md),
which also orders the links of a stem by priority, then date of
determination. Synonyms are left to the caller.

## Usage

``` r
.fetch_stem_identification(id_n, idtax_n, con)
```

## Arguments

- id_n:

  Integer vector of individual ids, `NA` allowed.

- idtax_n:

  Their `data_individuals.idtax_n`.

- con:

  Connection or pool to the main database.

## Value

Data frame, one row per element of `id_n`: `idtax` and `source`, the
number of the specimen it comes from (`"tree"` for the stem's own).
Attribute `error`, the reason why the specimens could not be read, or
`NULL`.

## Details

Not to be called inside a transaction: a table this account cannot read
would abort it.
