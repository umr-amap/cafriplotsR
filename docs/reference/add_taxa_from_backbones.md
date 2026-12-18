# Add many taxa at once from the taxonomic backbones

Batch counterpart of the "add taxon" step of
\[launch_taxo_backbone_app()\], for lists of names that are not in the
internal backbone yet. It works in two passes:

1\. \*\*Dry run\*\* (the default): each name is screened against the
internal backbone - \[match_taxonomic_names()\] fetches the candidates
scoring at least \`min_similarity\`, and a candidate sets the name aside
only when it has the same genus and an epithet differing by at most one
letter in four (a spelling variant). The whole-name score alone is not
used: the genus weighs so much in it that any congener scores about 0.5.
The same epithet at another rank in the same genus (a species against a
variety) does not block the name but is reported in \`note\` as
\`rank_change?\`. The remaining names are looked up in every backbone
with \[search_all_backbones()\]. The result is a review table, one row
per name, with what would be written and a \`status\`. 2. \*\*Write\*\*
(\`dry_run = FALSE\`): pass the review table back, edited or not. Only
the rows whose \`status\` is \`"ready"\` are added, each with
\`.add_taxa_noninteractive()\`, and each is linked to \*\*every\*\*
backbone listed in its \`links\` column with \[save_backbone_links()\].

A name is \`"ready"\` when at least one backbone has an unambiguous
exact match for it (the rule of \`.auto_backbone_selection()\`, which
the app uses to pre-select links) and its family exists in the internal
backbone, so that order and class can be filled in. When the genus
already exists internally, its family is used and any disagreement with
the backbone is written in \`note\`.

When a backbone treats the name as a synonym, its accepted name is
searched in the internal backbone by name and reported in \`note\`.
Backbones that disagree on the accepted name are flagged in
\`backbone_conflict\`; each one's view is kept in \`backbone_status\`
and none is preferred.

Synonymies suggested by the backbones (internal taxa sharing the
accepted name of the new one) are listed in \`synonymy_candidates\` but
never applied: set them in the app, or with the synonymy functions,
after review.

## Usage

``` r
add_taxa_from_backbones(
  x,
  min_similarity = 0.5,
  prefer = c("wcvp", "apd"),
  dry_run = TRUE,
  con_taxa = NULL
)
```

## Arguments

- x:

  Names to add (genus, species and optionally infraspecific rank and
  epithet, without authors), as a character vector or as a data frame
  such as a spreadsheet read with \`readxl::read_excel()\`: its only
  column, or else its column named \`input_name\`, \`name\`, \`names\`,
  \`taxon\`, \`taxa\` or \`species\` (any case). Or the data frame
  returned by a previous dry run, recognised by its \`status\` column.

- min_similarity:

  Numeric in 0-1. Internal names scoring at least this against a name
  are examined as possible duplicates of it. Default \`0.5\`.

- prefer:

  Character vector of backbone codes, in the order in which they supply
  the name fields (authors, family, ...) when several match. Links are
  saved to all of them regardless. Default \`c("wcvp", "apd")\`.

- dry_run:

  Logical. If \`TRUE\` (default), nothing is written.

- con_taxa:

  Connection or pool to the taxa database, with write access when
  \`dry_run = FALSE\`. If \`NULL\`, calls \[call.mydb.taxa()\].

## Value

A tibble with one row per name:

- input_name:

  The name as given.

- status:

  \`"ready"\`, \`"in_internal"\` (exact internal match),
  \`"similar_internal"\` (internal spelling variant: same genus, nearly
  the same epithet), \`"ambiguous"\` (several exact hits in every
  backbone that has one), \`"fuzzy_only"\` (backbones have only
  approximate hits, likely a typo), \`"not_found"\`,
  \`"missing_family"\`; after a write, \`"added"\` or \`"error"\`.

- note:

  Why a name is not ready, or what was adjusted.

- internal_match:

  Best internal match and its score.

- names_from:

  Backbone that supplied the name fields.

- tax_fam, tax_gen, tax_esp, tax_rank1, tax_name1, author1, tax_order,
  tax_famclass, tax_tax:

  What will be written.

- links:

  Backbone identifiers to link, as \`"wcvp:12345; apd:678"\`.

- backbone_status:

  How each linked backbone places the name, e.g. \`"apd: synonym of B \|
  wcvp: Accepted"\`.

- backbone_conflict:

  \`TRUE\` when the backbones give the name different accepted names.
  The row stays \`"ready"\` - the name exists in both - and \`note\`
  starts with \`CONFLICT\`.

- n_synonymy_candidates, synonymy_candidates:

  Internal taxa the backbones consider the same species: those linked to
  a name sharing its accepted name, and the accepted name itself when
  the name is a synonym, found by name even without a backbone link.

- idtax_n:

  The new taxon's id, after a write.

## See also

\[launch_taxo_backbone_app()\] to add a single taxon interactively,
\[get_taxon_backbone_links()\] to check the links of an added taxon.

## Examples

``` r
if (FALSE) { # \dontrun{
con_taxa <- call.mydb.taxa()
review <- add_taxa_from_backbones(
  c("Crabbea zambiana", "Justicia ukambensis"),
  con_taxa = con_taxa
)
table(review$status)

# Or a list of names kept in a spreadsheet
review <- add_taxa_from_backbones(readxl::read_excel("new_names.xlsx"),
                                  con_taxa = con_taxa)

# Optional: review in Excel, set status to anything but "ready" to skip a row
writexl::write_xlsx(review, "taxa_review.xlsx")
review <- readxl::read_excel("taxa_review.xlsx")

added <- add_taxa_from_backbones(review, dry_run = FALSE, con_taxa = con_taxa)
} # }
```
