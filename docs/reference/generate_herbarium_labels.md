# Generate classical herbarium labels (6 per A4 page)

Produce a print-ready, multi-page PDF of classical herbarium labels, to
be cut out and glued on mounted herbarium sheets. By default the A4 page
is divided into a 2 x 3 grid of 105 mm x 99 mm cells (6 labels per
page).

Each label shows, from top to bottom:

- a **header**, identical on every label: an optional title, an optional
  subtitle and up to two logos (left and right);

- the country (left) and the family (right), in bold capitals;

- the scientific name in bold italic, rank abbreviations (`subsp.`,
  `var.`, `cf.` ...) in upright type, followed by the determination: the
  determiner on the left (`"Det.: G. Dauby"`) and the determination date
  on the right (`"Det. date: may 2025"`), or on a line of its own when
  both do not fit side by side;

- the locality paragraph: locality, plot name and decimal coordinates
  (`"Dja. Plot dja012. 3.3712° N, 12.7321° E."`);

- a habitat paragraph and a notes paragraph (the specimen description),
  word-wrapped;

- the collector and number (bold, left), the collection date (right) and
  the additional collectors, anchored at the bottom;

- a **footer**, built from `footer_cols`, `footer_text` and
  `footer_note`, in that order.

Paragraphs that do not fit are drawn in a smaller font (down to 6 pt)
and cropped as a last resort, so text never spills onto a neighbouring
label.

Like
[`generate_specimen_labels()`](https://umr-amap.github.io/cafriplotsR/reference/generate_specimen_labels.md),
the function relies only on the base grid and grDevices packages. Logos
need png (for `.png` files) or jpeg (for `.jpg` / `.jpeg`).

## Usage

``` r
generate_herbarium_labels(
  data,
  output_file,
  header_title = NULL,
  header_subtitle = NULL,
  logo_left = NULL,
  logo_right = NULL,
  footer_cols = c(`Data:` = "data_provider", `Dupl.:` = "herbier_liste"),
  footer_text = NULL,
  footer_note = NULL,
  collector_col = "colnam",
  number_col = "colnbr",
  suffix_col = "suffix",
  add_col_col = "add_col",
  family_col = "tax_fam",
  name_col = "tax_name",
  country_col = "country",
  locality_col = "locality",
  plot_col = "plot_name",
  lat_col = "ddlat",
  lon_col = "ddlon",
  habitat_col = "forest_description",
  description_col = "description",
  date_cols = c(day = "cold", month = "colm", year = "coly"),
  det_cols = c(by = "detby", day = "detd", month = "detm", year = "dety"),
  page_width = 210,
  page_height = 297,
  n_cols = 2L,
  n_rows = 3L,
  margin = 4,
  family = "Calibri",
  base_size = 9,
  draw_guides = TRUE,
  device = c("cairo_pdf", "pdf")
)
```

## Arguments

- data:

  A data.frame (or tibble) with one row per label, e.g. the output of
  [`query_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/query_specimens.md)
  enriched with plot information.

- output_file:

  Character. Path to the PDF file to create.

- header_title:

  Character or `NULL`. Bold title printed at the top of every label
  (upper-cased), e.g. `"Herbarium of Cameroon"`.

- header_subtitle:

  Character or `NULL`. Italic line printed below the title.

- logo_left, logo_right:

  Character or `NULL`. Paths to logo images (`.png`, `.jpg` or `.jpeg`)
  drawn on either side of the title. When `header_title`,
  `header_subtitle` and both logos are `NULL`, no header is drawn.

- footer_cols:

  Named character vector or `NULL`. Columns of `data` printed on the
  footer line, each preceded by its name, e.g.
  `c("Data:" = "data_provider", "Dupl.:" = "herbier_liste")` (default).
  Empty values are skipped on a per-label basis; an unnamed element is
  printed without prefix.

- footer_text:

  Character or `NULL`. Static text printed below the `footer_cols` line,
  identical on every label (e.g. a project or funding acknowledgement).

- footer_note:

  Character or `NULL`. A second static footnote, printed in italics on
  the very last line of every label, below `footer_text`, e.g.
  `"Send new identifications to curator@example.org"`.

- collector_col, number_col, suffix_col, add_col_col:

  Character. Columns holding the collector, the collection number, its
  suffix (e.g. `"A"`, appended to the number) and the additional
  collectors (printed as `"with ..."`).

- family_col, name_col:

  Character. Columns holding the family and the full scientific name.

- country_col, locality_col, plot_col, lat_col, lon_col:

  Character. Columns holding the country, the locality, the plot name
  and the decimal latitude / longitude.

- habitat_col, description_col:

  Character. Columns printed as the `"Habitat:"` and `"Notes:"`
  paragraphs.

- date_cols, det_cols:

  Named character vectors giving the day / month / year columns of the
  collection date, and the determiner (`by`) and day / month / year
  columns of the determination. Defaults match
  [`query_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/query_specimens.md).

- page_width, page_height:

  Numeric. Page size in millimetres (default A4: 210 x 297).

- n_cols, n_rows:

  Integer. Labels per row and per column (default 2 x 3). Each cell is
  `page_width / n_cols` wide and `page_height / n_rows` high.

- margin:

  Numeric. Inner margin of each label, in millimetres (default 4).

- family:

  Character. Font family (default `"Calibri"`; see
  [`generate_specimen_labels()`](https://umr-amap.github.io/cafriplotsR/reference/generate_specimen_labels.md)
  for device notes).

- base_size:

  Numeric. Body font size in points (default 9); the other sizes are
  derived from it.

- draw_guides:

  Logical. Draw dashed cutting lines around each label (default `TRUE`).

- device:

  Character. `"cairo_pdf"` (default) or `"pdf"`.

## Value

(Invisibly) the path to the created PDF file.

## Details

Any column that is absent from `data` is printed blank, so the function
accepts partial data. Missing values and stray `"NA"` tokens are cleaned
as in
[`generate_specimen_labels()`](https://umr-amap.github.io/cafriplotsR/reference/generate_specimen_labels.md).
Coordinates are printed only when both latitude and longitude are
available.

Labels are filled left-to-right then top-to-bottom; the last page is
padded with blank cells.

## Examples

``` r
df <- data.frame(
  colnam = "IRD plot", colnbr = c(4353, 4357), suffix = NA,
  add_col = c("J. Ngansop", NA),
  tax_fam = c("Fabaceae", "Sapotaceae"),
  tax_name = c("Amphimas pterocarpoides",
               "Synsepalum longecuneatum subsp. longecuneatum"),
  country = "Cameroon",
  locality = c("Dja Faunal Reserve", "Ngovayang massif"),
  plot_name = c("dja012", "ngov003"),
  ddlat = c(3.3712, 3.2601), ddlon = c(12.7321, 10.5512),
  forest_description = c("Old-growth semi-deciduous forest", NA),
  description = c("Tree of 34.2 cm of diameter measured at 1.3 m.", NA),
  data_provider = c("DYCOFAC", "LaBosystE"),
  cold = c(12, 20), colm = c(3, 2), coly = c(2024, 2025),
  detby = c("G. Dauby", NA), detm = c(5, NA), dety = c(2025, NA)
)
out <- tempfile(fileext = ".pdf")
generate_herbarium_labels(df, out,
                          header_title = "Herbarium of Cameroon",
                          footer_cols = c("Data:" = "data_provider"))
```
