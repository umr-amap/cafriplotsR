# Fetch the plot each plot is nested in

Fetch the plot each plot is nested in

## Usage

``` r
.fetch_parent_plots(plot_names, con)
```

## Arguments

- plot_names:

  Character vector of plot names.

- con:

  Connection or pool to the main database.

## Value

Data frame with `plot_name`, `id_parent_plot`, `parent_plot` and
`parent_relation`. `parent_plot` is `NA` with `id_parent_plot` set when
row-level security hides the parent from this account.
