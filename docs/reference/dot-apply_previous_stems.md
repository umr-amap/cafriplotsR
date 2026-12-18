# Record id_n_previous for the recruits of a census

Runs inside the caller's transaction, after the recruits and their own
multi-stem grouping are written, and stops on anything it cannot record,
so that the whole import rolls back. A stem left unlinked would be
counted as dead in its small-tree plot and as new in the 1 ha plot.

## Usage

``` r
.apply_previous_stems(recruits, new_individuals, con)
```

## Arguments

- recruits:

  Data frame of recruits, in the order they were inserted.

- new_individuals:

  Result of \[.insert_census_recruits()\].

- con:

  Database connection inside the open transaction.

## Value

Number of stems linked.

## Details

Regrouping changes rows of the nested plot too, so it needs write access
to it. Rows that existed before the import are archived first.
