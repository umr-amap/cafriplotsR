# Groups of individuals linked through id_n_reference

The group of a tree is its reference (the row others name) and every row
naming it; an individual with no link is a group of one. Links are few,
so every linked row is read in one query and the groups are built here,
rather than sending the ids of a whole extraction to the database.

## Usage

``` r
.same_tree_groups(individuals, con, con_taxa = NULL)
```

## Arguments

- individuals:

  Data frame with \`id_n\` and \`idtax_n\`.

- con:

  Connection to the main database.

- con_taxa:

  Connection to the taxa database, for the precision of each
  identification. Optional.

## Value

Tibble with one row per individual of \`individuals\` and per member of
their groups not in it: \`id_n\`, \`id_n_group\` (the reference's id_n),
\`idtax_group\` (the identification that governs the group without a
specimen), \`idtax_group_from\` (the row it is stored on) and
\`in_input\`.

## Details

\*\*The group's identification without a specimen\*\* (decided
2026-12-03) is the most precise \`idtax_n\` among its rows, on the scale
of \[.taxon_precision()\] (family \< genus \< species); on a tie, the
reference's. An observatory row identified to \*Morinda\* therefore
names a plot row left unidentified. Precision is read from the taxa
database: without \`con_taxa\` it cannot be ranked, and the reference's
\`idtax_n\` applies.

Row-level security may hide some members from the account: the group is
then built from the rows it can see.
