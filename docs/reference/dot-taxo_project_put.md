# Save, read or drop an R object in a project

Objects are serialised and compressed, so data frames keep their column
types exactly.

## Usage

``` r
.taxo_project_put(path, key, value)

.taxo_project_get(path, key)

.taxo_project_drop(path, key)
```

## Arguments

- path:

  Character path of the project file.

- key:

  Character, name of the object.

- value:

  Any R object.

## Value

\`.taxo_project_put()\` and \`.taxo_project_drop()\`: \`path\`,
invisibly. \`.taxo_project_get()\`: the object, or \`NULL\` when absent.
