# Step bar of the taxonomic matching workflow

Step bar of the taxonomic matching workflow

## Usage

``` r
.taxo_wizard_step_bar(labels, current, clickable, input_id = "wizard_goto")
```

## Arguments

- labels:

  Character, translated step labels, in order.

- current:

  Integer, index of the step shown.

- clickable:

  Integer, index of the last step the user may jump to.

- input_id:

  Character, Shiny input that receives the index of a clicked step.

## Value

A \`shiny.tag\`. Steps before \`current\` are marked done, steps up to
\`clickable\` (other than the current one) can be clicked.
