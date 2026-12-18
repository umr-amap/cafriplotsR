# Number, first and last census of each plot

Counts census numbers, not records: a census recorded twice is one
census. Its date is then that of a dated record, so that an undated
duplicate does not hide it. Plots with duplicates are named in a
warning.

## Usage

``` r
.summarise_plot_censuses(census_features)
```

## Arguments

- census_features:

  Census records with \`id_table_liste_plots\`, \`plot_name\`,
  \`typevalue\`, \`year\`, \`month\`, \`day\`.

## Value

Data frame with \`id_table_liste_plots\`, \`n_census\`, \`first_census\`
and \`last_census\`.
