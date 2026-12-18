# Whether the controls show the settings a project was saved with

Reopening a project sets the controls through the browser, a round trip
at a time; until they all read back as saved, nothing may be written to
the project.

## Usage

``` r
.taxo_settings_restored(expected, current)
```

## Arguments

- expected:

  List, the settings saved in the project (see \`settings_now\` in the
  app), or \`NULL\` when it saved none.

- current:

  The same list as the controls stand now, or \`NULL\` when they are not
  ready.

## Value

\`TRUE\` once every saved setting is back.
