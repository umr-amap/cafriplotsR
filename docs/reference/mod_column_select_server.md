# Column Select Module - Server

Column Select Module - Server

## Usage

``` r
mod_column_select_server(id, data, initial_column = NULL, i18n, restore = NULL)
```

## Arguments

- id:

  Character, module ID

- data:

  Reactive data.frame from data input module

- initial_column:

  Character, optional pre-selected column name

- i18n:

  Reactive returning shiny.i18n translator

- restore:

  Optional reactive returning column settings saved in a project - a
  list with \`mode\`, \`column\`, \`genus_column\`, \`species_column\`,
  \`family_column\` and \`include_authors\` - or \`NULL\`. While set,
  these are the selections offered whenever the data has the columns
  they name.

## Value

Reactive list with \$column (selected column name), \$include_authors
(logical), \$data (potentially modified data), \$mode ("single" or
"multiple") and, in multiple mode, \$genus_column / \$species_column /
\$family_column
