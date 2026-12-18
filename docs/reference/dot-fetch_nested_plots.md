# Fetch the plots nested in a set of plots

Fetch the plots nested in a set of plots

## Usage

``` r
.fetch_nested_plots(plot_names, con)
```

## Arguments

- plot_names:

  Character vector of plot names.

- con:

  Connection or pool to the main database.

## Value

Data frame with `plot_name` and `child_plot`, one row per nested plot
this account can read.
