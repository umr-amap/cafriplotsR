# Recruit tags whose trailing zero looks lost

A recruit suffix counts up \`.1, ..., .9, .10, .11\`, either per parent
stem or as one counter across the plot. When a plot holds \`.11\` to
\`.19\` but no \`.10\` anywhere, the tenth recruit was almost certainly
written \`.10\` and read as a number — a numeric Excel cell, a CSV
converted on read — and now sits under a \`.1\` tag beside the real one,
or was dropped as its duplicate. The same holds for \`.20\` against
\`.21\` to \`.29\`, and so on. Checked per plot rather than per parent
so that the plot-wide counter is caught too.

## Usage

``` r
.lost_tag_zeros(plot_name, tag)
```

## Arguments

- plot_name, tag:

  Vectors of plot names and normalised tags.

## Value

Data frame, one row per plot and missing suffix, with \`missing_suffix\`
(e.g. \`".10"\`), \`evidence\` (the two-digit tags that show the series
reached it) and \`candidates\` (the one-digit tags it may have been read
as).
