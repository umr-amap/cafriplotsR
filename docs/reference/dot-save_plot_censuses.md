# Record a census for each plot, completing the ones already there

A plot that has no record of the census gets one. A plot that has one
keeps it, with its date set when it differs. People missing from the
census are added, whatever their number per role. Everything is one
transaction.

## Usage

``` r
.save_plot_censuses(censuses, people = NULL, con)
```

## Arguments

- censuses:

  Output of \`.resolve_census_dates()\`.

- people:

  Data frame with \`id_table_liste_plots\`, \`id_type_sub_plot\` and
  \`typevalue\` (id of the person), or NULL.

- con:

  Database connection or pool.

## Value

List with \`n_created\`, \`n_updated\`, \`n_unchanged\` and
\`n_people\`.

## Details

Meant for plots that were just imported: the date given wins over the
one recorded.
