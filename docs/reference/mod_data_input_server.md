# Data Input Module - Server

Data Input Module - Server

## Usage

``` r
mod_data_input_server(
  id,
  provided_data = NULL,
  i18n,
  restore = NULL,
  source_name = NULL
)
```

## Arguments

- id:

  Character, module ID

- provided_data:

  Reactive or data.frame, optional pre-loaded data

- i18n:

  Reactive returning shiny.i18n translator

- restore:

  Optional reactive returning names saved in a project: a list with
  \`data\` (data.frame) and \`label\` (where they first came from).

- source_name:

  Optional
  [`shiny::reactiveVal()`](https://rdrr.io/pkg/shiny/man/reactiveVal.html),
  kept set to the name of the file the data came from (or a label for
  pasted names).

## Value

Reactive data.frame with user data
