# The value an input should come back with when its UI is redrawn

The mapping blocks are rebuilt whenever a key column, the format or the
feature list changes. Rebuilt with their defaults, they silently undo
what the user chose: a column set to features_field went back to
metadata and its values were never imported. Read in isolation, so
keeping a choice does not make the block depend on it.

## Usage

``` r
.kept_choice(input, id, choices, default)
```

## Arguments

- input:

  Shiny input object.

- id:

  Input id, without namespace.

- choices:

  Allowed values (a grouped list is flattened). \`""\` is always
  allowed: it is how a dropdown records "skip".

- default:

  Value for a first draw, or when the kept one is no longer offered.

## Value

A single value.
