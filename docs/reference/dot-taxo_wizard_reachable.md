# Furthest step the current state allows

Each step needs what the ones before it produce: names need data, the
settings step needs a usable name column, and everything after it needs
matching results computed with the current settings.

## Usage

``` r
.taxo_wizard_reachable(state, n_steps)
```

## Arguments

- state:

  List with logical elements \`has_data\`, \`names_ok\` and
  \`results_ok\`.

- n_steps:

  Integer, number of steps in the workflow.

## Value

Integer, index of the last step that may be shown.
