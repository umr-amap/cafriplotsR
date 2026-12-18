# DataTables options that keep the page across a re-render

A table redrawn by \`DT::renderDT()\` restarts on page 1, so every edit
sends the user back to the top of a long list. Pass the table's last
state (\`input\$\<id\>\_state\`, read inside \`shiny::isolate()\`) and
the new table opens on the same page, with the same page length and
search.

## Usage

``` r
.dt_keep_page_options(state, page_length = 25)
```

## Arguments

- state:

  The table's \`input\$\<id\>\_state\`, or \`NULL\` for a fresh table.

- page_length:

  Page length when \`state\` has none.

## Value

A list to merge into \`DT::datatable(options = )\`.

## Details

\`stateSave\` is what makes DT report that state at all. Restoring from
the browser's storage is turned off: the state comes only from the
server, so a table showing another plot can be started afresh by passing
\`NULL\`.
