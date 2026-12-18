# Resolve previous_smalltree_tag to the row the stem had before

The tag is looked up in the plots nested in the recruit's plot, never in
the recruit's own plot.

## Usage

``` r
.resolve_previous_stems(recruits, con)
```

## Arguments

- recruits:

  Data frame with `plot_name`, `tag` and `previous_smalltree_tag`.

- con:

  Connection or pool to the main database.

## Value

List with `links`, one row per recruit naming a tag - `row`,
`plot_name`, `tag`, `previous_tag`, `child_plot`, `previous_id`,
`previous_idtax`, `previous_status` and `status` (`"ok"`, `"no_child"`,
`"not_found"`, `"ambiguous"`, `"taken"` or `"repeated"`) - and
`invalid`, the rows whose value is not a tag.
