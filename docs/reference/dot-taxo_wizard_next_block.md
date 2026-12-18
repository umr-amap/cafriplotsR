# Why the Next button is blocked on a step

Why the Next button is blocked on a step

## Usage

``` r
.taxo_wizard_next_block(step_id, state)
```

## Arguments

- step_id:

  Character, id of the current step (see \[.taxo_wizard_steps()\]).

- state:

  List with logical elements \`has_data\`, \`names_ok\`, \`results_ok\`,
  \`running\` and \`stale\`.

## Value

\`NULL\` when the user may move on, otherwise the reason, as an English
translation key.
