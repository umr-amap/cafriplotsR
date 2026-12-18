# Auto Matching Module - Server

Auto Matching Module - Server

## Usage

``` r
mod_auto_matching_server(
  id,
  data,
  column_name,
  include_authors,
  i18n,
  name_backbone = NULL,
  is_offline = shiny::reactive(FALSE),
  min_similarity = shiny::reactive(.default_min_similarity()),
  running = NULL,
  restore = NULL
)
```

## Arguments

- id:

  Character, module ID

- data:

  Reactive data.frame from data input module

- column_name:

  Reactive character, name of column to match

- include_authors:

  Reactive logical, whether to include author names

- i18n:

  Reactive returning shiny.i18n translator

- name_backbone:

  Reactive returning the code of the backbone whose names should appear
  in the output, or `"internal"` (the default) to keep the internal
  ones. See
  [`list_backbones()`](https://umr-amap.github.io/cafriplotsR/reference/list_backbones.md).

- is_offline:

  Reactive logical, TRUE when working from the backbone cache without a
  database connection.

- min_similarity:

  Reactive returning the similarity threshold for fuzzy matching, as a
  proportion in 0-1.

- running:

  Optional
  [`shiny::reactiveVal()`](https://rdrr.io/pkg/shiny/man/reactiveVal.html),
  set to TRUE while a run is in progress and FALSE otherwise, so the app
  can hold navigation still during a run.

- restore:

  Optional reactive returning results saved in a project: a list whose
  \`results\` element is \`NULL\` or a list with \`data\`, \`stats\` and
  \`params\` (as returned by this module). They replace the module's
  results once its data and name column match those the run used.

## Value

Reactive list containing:

- `data`: Updated data frame with match results

- `unmatched`: Data frame of unmatched names

- `stats`: List of matching statistics

- `params`: Settings used by the last run (column, similarity threshold,
  author matching, name backbone, offline flag)
