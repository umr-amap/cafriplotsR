# Date of the census of each plot

Date of the census of each plot

## Usage

``` r
.resolve_census_dates(
  plots,
  plot_dates,
  census,
  year,
  month = NA,
  day = NA,
  use_plot_dates = TRUE
)
```

## Arguments

- plots:

  Data frame with \`id_liste_plots\` and \`plot_name\`.

- plot_dates:

  Data frame with \`id_liste_plots\` and \`date_y\`, \`date_m\`,
  \`date_d\`, as stored in \`data_liste_plots\`.

- census:

  Census number.

- year, month, day:

  Date entered by the user.

- use_plot_dates:

  If TRUE, a plot whose year is known keeps its own date, whole, and the
  entered date only serves the others. A month is never borrowed from
  another plot.

## Value

Data frame with \`plot_name\`, \`id_liste_plots\`, \`census\`, \`year\`,
\`month\`, \`day\`.
