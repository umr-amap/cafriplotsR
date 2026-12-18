# Name Review Module - Server

Name Review Module - Server

## Usage

``` r
mod_name_review_server(
  id,
  match_results,
  mode = "interactive",
  max_suggestions = 20,
  min_similarity = .default_min_similarity(),
  i18n,
  backbone = shiny::reactive(NULL),
  restore = NULL
)
```

## Arguments

- id:

  Character, module ID

- match_results:

  Reactive list from auto matching module

- mode:

  Character, review mode ("interactive" or "batch")

- max_suggestions:

  Integer, most suggestions listed per name

- min_similarity:

  Numeric, initial value of the suggestions slider. The slider takes
  over once the user moves it.

- i18n:

  Reactive returning shiny.i18n translator

- backbone:

  Reactive returning the cached backbone tibble (or NULL). When
  non-NULL, custom searches and selection lookups go through the cached
  backbone — required for offline mode.

- restore:

  Optional reactive returning decisions saved in a project: a list with
  \`decisions\` (named list, as in the returned \`decisions\`) and
  \`params\` (the \`params\` of the matching results they were made on,
  or \`NULL\`). They are applied once matching results with the same
  name column and the same names are available.

## Value

Reactive list with updated match results
