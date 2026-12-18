# Process multiple stems

Concatenate multiple stems if requested. Stems are concatenated within a
plot: \`stem_grouping\` may point at a main stem in the plot this one is
nested in (a small stem of a tree of the 1 ha plot), and merging the two
would mix inventories with different diameter thresholds. Stems whose
main stem is not in the same plot, or not in the table, are concatenated
together under the \`id_n\` of the first of them.

## Usage

``` r
process_stems(individuals, concatenate = FALSE)
```

## Arguments

- individuals:

  Data frame of individuals

- concatenate:

  If TRUE, concatenate multiple stems

## Value

Data frame with processed stems
