# Read the tag of the 1 ha main stem out of a field comment

The small-tree form has no field for it, so teams write
`"Tige principale : 258"` in the comment. Only a comment that is nothing
but that phrase and a tag is read: `"Tige tag 166"` names a small-tree
tag and `"Tige principale encore a recruter faisant 11"` a diameter, and
neither may become a link.

## Usage

``` r
.extract_main_stem_tag(comment)
```

## Arguments

- comment:

  Character vector of comments.

## Value

Character vector of normalised tags, `NA` where none is stated.
