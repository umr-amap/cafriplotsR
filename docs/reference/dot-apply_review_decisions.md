# Apply review decisions to the matching output

Fills the match columns of the rows whose name is one a decision was
made for. Only rows still unmatched are filled, so a decision never
overwrites an automatic match. Decisions marking a name as unresolved
change nothing.

## Usage

``` r
.apply_review_decisions(data, column, decisions)
```

## Arguments

- data:

  data.frame, the matching output.

- column:

  Character, the name column the matching ran on.

- decisions:

  Named list, one element per reviewed name, each a list with \`type\`,
  \`idtax_n\`, \`idtax_good_n\`, \`matched_name\`, \`corrected_name\`,
  \`match_method\` and \`match_score\`.

## Value

\`data\` with the decisions applied.
