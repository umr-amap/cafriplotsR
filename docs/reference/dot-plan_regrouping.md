# Work out the multi-stem groups after stems have graduated

`stem_grouping` has one level and the main stem of a group is the one in
the enclosing plot. So when a stem graduates:

- if its group already points into the enclosing plot, the new row joins
  it;

- otherwise the group moves to the enclosing plot, under the main stem
  the file gives for the recruit, or the new row of the former main stem
  if it graduated, or else the first graduated stem.

The old row stays a member of the group: it is what the small-tree plot
recorded of that tree. A single-stem tree needs no group and gets none.

## Usage

``` r
.plan_regrouping(grads, rows)
```

## Arguments

- grads:

  Data frame with `old`, `new` (`id_n`) and `root`, the main stem of the
  old row's group (itself if it has none), in the order the recruits
  were given.

- rows:

  Data frame with `id_n`, `plot_id` and `stem_grouping` of every old
  row, new row, root, member of a root's group, and stem grouped under a
  new row.

## Value

Data frame with `id_n` and `stem_grouping`, the rows to change and their
new value.
