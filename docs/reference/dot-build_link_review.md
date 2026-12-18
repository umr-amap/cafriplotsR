# Build the Link Review Table (Internal Helper)

Combines the links proposed from the herbarium columns with the links
already stored, one row per (tree, specimen, link type), then attaches
tree, specimen and taxon details and sets the default decisions.

## Usage

``` r
.build_link_review(
  proposed,
  stored,
  individuals,
  specimens,
  taxa,
  linktypes,
  groups = NULL,
  history = NULL,
  census = NULL
)
```

## Arguments

- proposed:

  Data frame from the specimen retriever: id_n, link_type, id_specimen
  (\`NA\` when not found), match_status, extracted_collector,
  extracted_number, extracted_suffix, original_value, source_column and
  optionally match_note.

- stored:

  Stored links, as returned by \`.fetch_review_links()\`.

- individuals:

  Tree details, as returned by \`.fetch_review_individuals()\`.

- specimens:

  Specimen details, as returned by \`.fetch_review_specimens()\`.

- taxa:

  Taxon names, as returned by \`.fetch_review_taxa()\`.

- linktypes:

  Link types with linktype and priority columns.

- groups:

  Groups of rows of one tree, as returned by \`.same_tree_groups()\` for
  the trees under review. Their stored links are reviewed with the
  tree's, and the tree's identification is worked out over the whole
  group, as \`merge_individuals_taxa()\` does. \`NULL\`: every tree is a
  group of one.

- history:

  Last change of field identification per individual, as returned by
  \`.fetch_review_id_history()\`. Optional.

- census:

  First census year per plot, as returned by
  \`.fetch_review_first_census()\`. Optional.

## Value

The review tibble, assessed by \`.assess_link_review()\`

## Details

The field identification of a tree is the \`idtax_f\` of
\`merge_individuals_taxa()\`: its \`idtax_n\` with synonymy resolved,
taken from the row of its group that governs it (\`idtax_group_from\`).
The history and first census year are those of that row.
