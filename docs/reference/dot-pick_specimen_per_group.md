# The specimen that governs each group

The rule \`merge_individuals_taxa()\` applies per individual, applied to
the links of every member of a group: highest link priority, then most
recent determination. A specimen collected on the observatory row of a
tree was collected from that tree, and governs its permanent-plot row
too.

## Usage

``` r
.pick_specimen_per_group(links, groups)
```

## Arguments

- links:

  Data frame with \`id_n\`, \`id_specimen\`, \`priority\`, \`det_date\`.

- groups:

  Output of \[.same_tree_groups()\].

## Value

Tibble \`id_n_group\`, \`id_specimen\`, one row per group with a link.
