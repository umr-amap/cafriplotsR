# Find the recorded individual each plot + tag names

File tags are normalised as labels and compared with
\[.individual_tag_key()\], so \`22.10\` resolves to the stem labelled
\`22.10\` and never to \`22.1\`. A missing plot or tag matches nothing.
Where a plot + tag names several stems the first is returned, as
\`match()\` does — callers that must not guess check for that
separately.

## Usage

``` r
.match_tag_to_individual(plot, tag, existing, existing_plot)
```

## Arguments

- plot, tag:

  Plot identifiers and tags of the rows to resolve.

- existing:

  Recorded individuals, with \`tag\` and optionally \`tag_label\`.

- existing_plot:

  Plot identifiers of \`existing\`, comparable to \`plot\`.

## Value

Integer row index into \`existing\`, \`NA\` where nothing matches.
