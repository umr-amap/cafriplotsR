# Normalise a tag for matching

Tags travel between Excel (often numeric), the database (often integer
or text) and free typing, so they have to be compared on a common form.
Numeric tags are formatted without scientific notation —
\`as.character()\` would turn a six-digit tag into \`"1e+05"\` and break
every match.

## Usage

``` r
.normalize_tag(x)
```

## Arguments

- x:

  Vector of tags.

## Value

Character vector, blanks returned as \`NA\`.

## Details

A tag written as text is a label, not a number. Recruits are tagged off
their nearest stem — \`22.1\`, ..., \`22.9\`, \`22.10\`, \`22.11\` — so
\`"22.10"\` and \`"22.1"\` are two trees and must stay two keys. Only
what cannot tell two trees apart is normalised away: leading zeros
(\`"0101"\` is \`"101"\`) and an all-zero decimal (\`"45.0"\` is
\`"45"\`, no recruit is numbered 0). Anything with a letter or a
separator in it is left exactly as written.

A numeric input has already lost the distinction — \`22.10\` and
\`22.1\` are the same double — so it can only be formatted as its
shortest form. That is why the database side keys on
\`data_individuals.tag_label\`, see \[.individual_tag_key()\], and why
tag columns should be read as text.
