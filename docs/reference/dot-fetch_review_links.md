# Fetch Stored Links Relevant to a Review (Internal Helper)

Returns the individual-level links of the trees under review, and the
\`type_individual\` links that attach the proposed specimens to any
other tree (a specimen is collected from one tree only, so these can
conflict with the proposals). Legacy rows without \`id_linktype\` are
named from the free-text \`type\` column.

## Usage

``` r
.fetch_review_links(con, id_n, id_specimen)
```

## Arguments

- con:

  Main database connection or pool

- id_n:

  Integer vector. Trees under review.

- id_specimen:

  Integer vector. Specimens proposed for them.

## Value

Tibble with id_link_specimens, id_n, id_specimen, link_type

## Details

Row-level security applies: links in plots the user cannot read are not
returned.
