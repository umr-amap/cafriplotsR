# Matching key for individuals read from the database

\`tag_label\` is the tag as written in the field and tells \`22.10\`
from \`22.1\`; \`tag\` is its numeric value and cannot. The label is
used wherever it is filled, the numeric tag otherwise — rows written
before the column existed, or a frame built without it.

## Usage

``` r
.individual_tag_key(existing)
```

## Arguments

- existing:

  Data frame with \`tag\` and, optionally, \`tag_label\`.

## Value

Character vector of normalised tags, one per row.
