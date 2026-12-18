# Assess a Link Review (Internal Helper)

Recomputes every check from the current \`keep\` decisions. A tree is
the group of its rows (\`id_n_group\`, see \`.same_tree_groups()\`), as
in \`merge_individuals_taxa()\`: a specimen linked to any row of the
tree takes part in its identification, and two rows of one tree sharing
a type specimen are no conflict.

## Usage

``` r
.assess_link_review(review)
```

## Arguments

- review:

  Review tibble from \`.build_link_review()\`

## Value

The review with the check columns (re)computed

## Details

\- \`taxonomic_match\`: the specimen's taxon against the tree's field
identification (see \`.classify_taxonomic_match()\`). -
\`type_conflict\`: the specimen would be the \`type_individual\` of more
than one tree among the kept links. An error: a specimen comes from one
tree. - \`two_types\`: the tree would be linked to the same specimen
under two link types. - \`specimens_disagree\`: the kept specimens of
the tree are of different genera. - \`id_now\_\*\`, \`id_after\_\*\`:
the identification the tree takes from its stored links, and from its
kept links; the field identification when it has none. \`\*\_det\` gives
the determiner and year of the specimen, \`\*\_from_specimen\` whether
one governs. \`id_changes\` when they differ. - \`severity\`:
\`"error"\` (blocks confirmation), \`"warning"\`, \`"info"\` (not found)
or \`"ok"\`.
