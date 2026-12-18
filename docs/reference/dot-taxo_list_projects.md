# Projects in a folder

Projects in a folder

## Usage

``` r
.taxo_list_projects(dir)
```

## Arguments

- dir:

  Character, folder to look in.

## Value

A data.frame, most recently updated first, with \`path\`, \`name\`,
\`source\`, \`updated_at\`, \`step\`, \`n_names\`, \`n_unmatched\` and
\`n_reviewed\`. Files that are not projects are left out.
