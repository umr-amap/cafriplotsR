# Tell the remeasure-form export from the legacy single-table export

The remeasure form writes the trees already tagged and the recruits to
two workbooks (`arbre`, `recrue`) and asks whether the light, the
observations and the POM changed since the last census. The legacy form
wrote one table with a `state` column marking recruits.

## Usage

``` r
.detect_openforis_census_format(tree_file, recruit_file = NULL)
```

## Arguments

- tree_file:

  Path to one tree workbook.

- recruit_file:

  Path(s) to recruit workbooks, or NULL.

## Value

`"remeasure"` or `"legacy"`.
