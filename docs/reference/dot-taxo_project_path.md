# File name for a new project

File name for a new project

## Usage

``` r
.taxo_project_path(dir, name)
```

## Arguments

- dir:

  Character, folder the project goes in.

- name:

  Character, project name; reduced to characters that are safe in a file
  name on every system.

## Value

Character path in \`dir\` that does not exist yet: \`name.cafritaxo\`,
or \`name-2.cafritaxo\` and so on when it does.
