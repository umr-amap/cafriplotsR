# Spread the 1 ha main stem over the whole multi-stem group

`stem_grouping` has one level. When a small stem is the leader of a
group and is itself secondary to a tree of the parent plot, every stem
of its group must point at that tree, not at the leader. The same holds
when the tag is written on any other member: the group is one tree.

## Usage

``` r
.expand_main_stem_tags(data)
```

## Arguments

- data:

  Data frame with `plot_name`, `tag`, `main_stem_parent_tag` and
  optionally `multi_tiges_id`.

## Value

List with `tag` (the parent-plot tag that applies to each row, or `NA`),
`inherited` (logical), `invalid` (rows whose value is not a tag number),
`conflict` and `ambiguous` (group labels).

## Details

Nothing is spread when two members name different trees (a conflict), or
when the leader's tag is used by several rows, because then the group is
not known.
