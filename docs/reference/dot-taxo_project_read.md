# Everything needed to reopen a project

Everything needed to reopen a project

## Usage

``` r
.taxo_project_read(path)
```

## Arguments

- path:

  Character path of the project file.

## Value

A list: \`meta\` (named list), \`input_data\`, \`source_name\`,
\`settings\`, \`match_results\`, \`review_decisions\` and \`checkpoint\`
(raw bytes of the matching checkpoint, or \`NULL\`). Absent objects are
\`NULL\`.
