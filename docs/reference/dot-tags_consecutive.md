# Does each tag follow the one before it?

Stems of one individual are tagged in sequence, and the step depends on
the tag's shape: whole tags count up (\`72\`, \`73\`), decimal tags
count up their suffix under the same whole part (\`13.2\`, \`13.3\`;
\`120.9\`, \`120.10\`), and a whole tag can be followed by its first
decimal (\`373\`, \`373.1\`). Adding 1 to the numeric value gets only
the first of these right.

## Usage

``` r
.tags_consecutive(tags)
```

## Arguments

- tags:

  Character vector of normalised tags, in field order.

## Value

Logical vector, one per tag; the first is always \`TRUE\`, and a label
that is not a plain number never follows anything.
