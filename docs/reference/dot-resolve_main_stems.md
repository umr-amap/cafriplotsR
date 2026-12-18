# Resolve main_stem_parent_tag to the id_n of the 1 ha main stem

The tag is looked up in the parent plot only. If the stem it names is
itself secondary there, the link goes to the main stem of that group, so
`stem_grouping` never chains.

## Usage

``` r
.resolve_main_stems(data, con)
```

## Arguments

- data:

  Individuals data frame (`plot_name`, `tag`, `main_stem_parent_tag`,
  optionally `multi_tiges_id`).

- con:

  Connection or pool to the main database.

## Value

List with `links`, one row per stem to link - `row`, `plot_name`, `tag`,
`main_tag`, `inherited`, `parent_plot`, `named_id` (the stem the tag
names), `main_id` (the stem to point at), `main_idtax` and `status`
(`"ok"`, `"no_parent"`, `"no_access"`, `"not_found"` or `"ambiguous"`) -
and `expanded`, the result of
[`.expand_main_stem_tags()`](https://umr-amap.github.io/cafriplotsR/reference/dot-expand_main_stem_tags.md).
