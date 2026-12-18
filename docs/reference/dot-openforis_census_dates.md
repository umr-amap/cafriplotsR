# One row of census dates per plot

Several devices each export a plot row: the census is dated from its
first day. Accepts `date_year`/`date_month`/`date_day` columns or a
single `date` column.

## Usage

``` r
.openforis_census_dates(plots)
```

## Arguments

- plots:

  Plot table(s), bound.

## Value

Data frame: plot_name, date_year, date_month, date_day.
