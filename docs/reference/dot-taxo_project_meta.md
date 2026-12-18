# Read or write project metadata

Metadata are short strings (name, step reached, counts) that the project
list reads without loading the saved objects.

## Usage

``` r
.taxo_project_meta(path)

.taxo_project_meta_set(path, values)
```

## Arguments

- path:

  Character path of the project file.

- values:

  Named list of values; each is stored as text.

## Value

\`.taxo_project_meta()\`: named list of character values.
\`.taxo_project_meta_set()\`: \`path\`, invisibly.
