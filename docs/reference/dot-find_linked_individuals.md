# Find the individuals pointing at a set of individuals

Find the individuals pointing at a set of individuals

## Usage

``` r
.find_linked_individuals(ids, con)
```

## Arguments

- ids:

  Integer vector of `id_n` about to be deleted.

- con:

  Database connection or pool.

## Value

Data frame, one row per pointer held by an individual outside `ids`:
`id_n`, `plot_name`, `tag`, `column` and `points_at`.
