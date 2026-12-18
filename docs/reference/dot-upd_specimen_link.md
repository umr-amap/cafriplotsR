# The specimen whose identification governs an individual

Highest link priority first, then the most recent determination date -
the order \`merge_individuals_taxa()\` sorts by before taking one link
per individual, or per group of the same tree when \`id_ind\` holds its
members.

## Usage

``` r
.upd_specimen_link(id_ind, con)
```

## Arguments

- id_ind:

  Integer vector: an individual, or every member of its group.

## Value

A one-row data frame (with the \`id_n\` the link is on), or \`NULL\`
when nothing is linked.
