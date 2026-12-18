# Whether matching results were computed with other settings

The matching module already discards its results when the data or the
name column change. The threshold and the output backbone are set on
another step, so a result can outlive them; this says when it has.

## Usage

``` r
.taxo_results_stale(run_params, current)
```

## Arguments

- run_params:

  List, the settings the last run used (\`params\` element of the
  matching results), or \`NULL\` when nothing has run.

- current:

  List with the same elements as they stand now: \`column\`,
  \`include_authors\`, \`min_similarity\` and \`name_backbone\`.

## Value

\`TRUE\` when the results no longer reflect the current settings.
\`FALSE\` when they do, or when there are no results to be stale.
