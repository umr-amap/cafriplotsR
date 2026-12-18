# Steps of the taxonomic matching workflow

Steps of the taxonomic matching workflow

## Usage

``` r
.taxo_wizard_steps(offline = FALSE)
```

## Arguments

- offline:

  Logical. Without a database connection the traits step has nothing to
  fetch from, so it is left out.

## Value

A data.frame with one row per step, in order: \`id\`, \`label\` (short,
for the step bar), \`title\` and \`help\` (shown at the top of the
step). The texts are English translation keys.
