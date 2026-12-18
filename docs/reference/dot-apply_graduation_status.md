# Apply the graduated status to a table of stem statuses

From the first census after its last measurement, a stem with a row in
the enclosing plot is `"graduated"`, whatever the diameter rule made of
its absence. A census that ended before the recruitment is the
exception: the stem was only missed there, and is `"alive"`, unless it
was explicitly recorded dead, which is a contradiction left for a person
to see.

## Usage

``` r
.apply_graduation_status(x, graduations, census_subplots)
```

## Arguments

- x:

  Data frame, one row per stem and census, as built by
  \[compute_stem_vital_status()\]: `id_n`, `id_table_liste_plots`,
  `census_name`, `census_rank`, `has_diam`, `eligible`, `obs_dead`,
  `flag_dead`, `stem_vital_status`, `evidence_source`.

- graduations:

  Data frame from
  [`.fetch_graduations()`](https://umr-amap.github.io/cafriplotsR/reference/dot-fetch_graduations.md).

- census_subplots:

  Census records of the plots, with `id_table_liste_plots`,
  `census_name`, `census_year`, `census_month`, `census_day`.

## Value

`x`, with `stem_vital_status` and `evidence_source` updated.

## Details

A census at which the stem was measured in its own plot is left alone.
