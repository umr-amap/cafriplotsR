# Census numbers about to be recorded twice, and censuses without a year

Census numbers about to be recorded twice, and censuses without a year

## Usage

``` r
.check_new_censuses(data, existing)
```

## Arguments

- data:

  Rows about to be imported, with \`id_liste_plots\`, \`census\` and
  possibly \`year\`.

- existing:

  Census records of these plots, from \`.fetch_census_subplots()\`.

## Value

List of row indices: \`exists\` (already in the database), \`repeated\`
(repeats an earlier row of the file) and \`no_year\`.
