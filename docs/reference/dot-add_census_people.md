# Add to each census the people of its plot that it does not have yet

Add to each census the people of its plot that it does not have yet

## Usage

``` r
.add_census_people(censuses, people, con)
```

## Arguments

- censuses:

  Data frame with \`id_liste_plots\` and \`id_sub_plots\`.

- people:

  Data frame with \`id_table_liste_plots\`, \`id_type_sub_plot\` and
  \`typevalue\` (id of the person), or NULL.

- con:

  Database connection or pool.

## Value

Number of people records added.
