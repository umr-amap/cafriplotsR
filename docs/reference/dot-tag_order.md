# Order tag labels the way a field team counts them

\`sort()\` on labels puts \`"22.10"\` before \`"22.2"\` and \`"100"\`
before \`"22"\`; \`sort()\` on numbers cannot tell \`22.10\` from
\`22.1\`. Labels are ordered on their whole part, then their recruit
suffix read as a count (\`.2\` before \`.10\`), then as text. Labels
that are not numeric go last.

## Usage

``` r
.tag_order(x)
```

## Arguments

- x:

  Vector of tags (normalised labels or numbers).

## Value

Integer permutation, as \[order()\] returns it.
