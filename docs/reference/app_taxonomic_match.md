# Taxonomic Name Standardization App

Main Shiny application for standardizing taxonomic names against the
backbone database. The user is taken through the work one step at a
time: load the names, check the name column, check the settings and
start the matching, review the names left unmatched, export, and
optionally add traits.

## Usage

``` r
app_taxonomic_match(
  data = NULL,
  name_column = NULL,
  language = "fr",
  max_suggestions = 20,
  mode = "interactive",
  pool_taxa = NULL,
  project_dir = NULL
)
```

## Arguments

- data:

  Optional data.frame or reactive, pre-loaded data to standardize

- name_column:

  Optional character, pre-selected column name containing taxa

- language:

  Character, initial language ("en" or "fr"), default: "fr"

- max_suggestions:

  Integer, most suggestions listed per name in Review, default: 20

- mode:

  Character, review mode ("interactive" or "batch"), default:
  "interactive"

- pool_taxa:

  Optional connection pool for taxa database (will prompt for login if
  NULL)

- project_dir:

  Optional character, folder where projects are saved when the app runs
  locally. Default: a folder under \`tools::R_user_dir("CafriplotsR",
  "data")\`. Ignored when the app is served, where projects are only
  kept for the session and downloaded.

## Value

Shiny app object
