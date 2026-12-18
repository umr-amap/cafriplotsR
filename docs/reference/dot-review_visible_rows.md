# Rows of a Link Review Shown by the Filters (Internal Helper)

Filters select whole trees, so that the links of a tree are always seen
together; only \`hide_unchanged\` drops single rows.

## Usage

``` r
.review_visible_rows(
  review,
  show_trees = "all",
  plots = NULL,
  hide_unchanged = FALSE
)
```

## Arguments

- review:

  Assessed review tibble

- show_trees:

  \`"all"\`, \`"with_new"\`, \`"with_issues"\`, \`"id_changes"\`,
  \`"with_removals"\` or \`"not_found"\`; \`NULL\` means all.

- plots:

  Plot names to keep; empty or \`NULL\` keeps all.

- hide_unchanged:

  Logical. Drop stored links that are kept and raise no issue.

## Value

Integer row positions, in table order
