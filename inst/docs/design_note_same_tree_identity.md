# Design note — one tree recorded in several inventories (PROPOSED)

**Status:** PROPOSED, design decisions of 2026-12-02 recorded (§5, §8). Schema
in place: `inst/migrations/id_n_reference.R`, applied 2026-12-02.
`update_records()` writes the column. 151 links recorded on 2026-12-03 (§6).
Identification is resolved over the group (`merge_individuals_taxa()`,
`.upd_identification()`), and features are shared (`include_same_tree` in
`query_individual_features()` and `query_plots()`), both on 2026-12-03.
**Discussion held:** 2026-12-02, while re-importing the Loundoungou phenological
observatory.
**Trigger to start:** the full inventory of the Loundoungou DynAfFor plots
arriving in the database, or the next import that records the same trees as an
existing plot. Bouamir and Mbalmayo already need it (§3).

**Related:** `design_note_nested_inventories.md` (one plot per `id_n`,
`stem_grouping`, `id_n_previous`), `design_note_tag_identity.md` (`tag_label`),
`inst/migrations/plot_hierarchy.R`, `R/update_app_resolver.R`
(identification cascade), `R/specimen_linking_functions.R` (link types),
`R/feature_census_link.R` (tree-level vs census-level features).

---

## 1. The question

A phenological observatory records canopy trees whose crowns were delineated.
Most of them stand inside a permanent plot that is, or will be, in the database
as well. The same physical tree then has two rows in `data_individuals`, one per
plot, and everything that hangs off `id_n` is split between them:

- a trait measured on the observatory tree (leaf traits, wood density, crown
  area) is invisible from the plot tree, and the reverse;
- a specimen collected on one of them identifies that row only;
- a taxonomic revision made on one row leaves the other one as it was, so the
  two identifications drift apart.

## 2. What exists today

| Fact | Where |
|---|---|
| One plot per `id_n`; one `id_n` in two plots was considered and rejected | `design_note_nested_inventories.md` §2 |
| `stem_grouping` = same tree, **another stem** (points at the main stem) | idem §3 |
| `id_n_previous` = same stem, **re-tagged when it crossed 10 cm**; drives the `graduated` status | idem §4 |
| `tag_label` = the tag as written in the field, the census matching key | `inst/migrations/tag_label.R` |
| `id_parent_plot` + `parent_relation` (`nested_subsample`, `block_member`) | `inst/migrations/plot_hierarchy.R` |
| Trait `tag_permanent_plot` (id_trait 69): integer 1-5000, "tag from another permanent inventory where that same tree is also included" | `traitlist` |

Neither `stem_grouping` nor `id_n_previous` can carry "same tree": the first
would count the observatory row as a second stem of the plot tree, the second
would give the observatory row the status `graduated`.

`tag_permanent_plot` is how the link has been recorded so far. Nothing in `R/`
reads it, and it cannot do the job:

1. it holds a tag, not a plot: the tree it names is only found if the tag is
   unique across every plot of the locality;
2. it is an integer from 1 to 5000, so it can hold neither a recruit label such
   as `22.10` nor a composite label such as `113_123`;
3. it is a value, not a reference: nothing checks that the tree exists, nothing
   follows it, and a re-tagged tree leaves it silently wrong.

### How an individual's identification is computed

`merge_individuals_taxa()` resolves `data_individuals.idtax_n` through synonymy
into `idtax_f`, resolves the identification of the linked specimen the same way
into `idtax_specimen_f`, and uses

```
idtax_individual_f = coalesce(idtax_specimen_f, idtax_f)
```

everywhere downstream. When several specimens are linked, the one used is
chosen by `linktypelist.priority` first, then the most recent determination:

| Link type | Priority | Meaning |
|---|---|---|
| `type_individual` | 100 | collected from this tree |
| `referenced_individual` | 50 | same species, collected from another tree |
| `reference_plot` | 10 | collected in the plot, tree unknown |

All of this is computed **per `id_n`**.

## 3. Where the problem already is

| Site | Observatory plot | Other inventory | State |
|---|---|---|---|
| Bouamir | `bouamir_pheno_observatory` | IRD 1 ha plots | 52 trees carry `tag_permanent_plot`; recording was not systematic |
| Mbalmayo | `mbalmayo_pheno_observatory` | IRD 1 ha plots | same practice, not counted |
| Loundoungou | `loundoungou_pheno_observatory` (1409 trees) | DynAfFor 9 ha plots P1/P2 Ouest/Est, full inventory D >= 10 cm, not yet in the database | every observatory tree lies inside one of the four plots |

At Loundoungou the observatory is being re-imported (December 2026) with
`tag_label` = the field identifier (`"113_123"`: 1 ha square 113, tree 123), the
same label a full inventory of the plots would carry. The planned plot hierarchy
is a 36 ha parent `loundoungou_dynaffor`, the four 9 ha plots as
`block_member`, and the observatory as `nested_subsample`.

The Bouamir and Mbalmayo observatory trees also carry "Pheno Tree" specimens,
created from leaf samples and linked to the observatory rows: their
identification does not reach the 1 ha plots today.

## 4. Options considered

**A. One `id_n`; the observatory becomes a marker.** Observatory trees are
imported into the permanent plots, and membership of the observatory is a
tree-level feature. The cleanest model, nothing to build. Rejected as the
general answer: row-level security works per plot, so one team's data would
sit in another team's plot; a plot holding only its canopy trees is a partial
inventory for an indefinite time; the observatories would stop being plots
comparable with each other; and adding the remaining trees later is not a
census (`split_census_table()` would read them as recruits).

**B. Two `id_n`, one reference.** Each row keeps its plot, its owner and its
access rights; one column names the row the others are the same tree as, and
identification and tree-level features are resolved over the group. This note
proposes B.

**C. Move specimen links and traits onto one row when the link is set.** No
query changes, but anything recorded later on the other row (a new collecting
campaign on the observatory trees) would not follow unless every import path
knew to redirect it. Rejected for specimens and traits; the order in which data
arrive must not matter.

## 5. Proposal

### Data

`data_individuals.id_n_reference`:

- nullable integer, foreign key to `data_individuals(id_n)`,
  `ON DELETE SET NULL` (as `id_n_previous`, so that the safe delete functions
  do not depend on the order in which plots are deleted);
- `CHECK (id_n_reference <> id_n)`;
- **no chains**, enforced by a **trigger** (decided 2026-12-02), so that no
  writer - R, the update app, direct SQL - can get round it. A `CHECK` cannot
  see another row. The trigger refuses both directions: the row named must
  itself have `id_n_reference IS NULL`, and a row that other rows name as their
  reference cannot itself be given one;
- not unique: a tree recorded in three inventories gives two rows pointing at
  the third;
- also added to `followup_updates_individuals`, whose audit copy goes by column
  name (`R/updates_tables_functions.R`).

The group of a tree is its reference plus every row pointing at it.

**Which row is the reference.** The row in the permanent plot: it carries the
census series and the identification that is followed up. The observatory row
points at it. When the permanent plot arrives after the observatory, the link
is set at that import (§7).

The link does not depend on the plot hierarchy. At Loundoungou the two plots
will be linked by `nested_subsample`, but a tree can be shared by plots that
have no parent relation (an old inventory and a new one on overlapping ground).

### Identification, resolved over the group

1. **Pool the specimens.** The candidate links are those of every member of
   the group, and the existing rule picks one: highest priority, then most
   recent determination. A `type_individual` specimen collected on the
   observatory row was collected from the same tree, so it is a
   `type_individual` of the reference too.
2. **One identification for the group.** With a specimen, its identification
   applies to every member, the reference included. Without one, **the most
   precise `idtax_n` among the members** applies to all of them, on the scale of
   `.taxon_precision()` (family < genus < species, morphospecies as species);
   on a tie, the reference's (decided 2026-12-03). The first rule, the
   reference's `idtax_n` always, left a plot row unidentified when its
   observatory row was identified to *Morinda* (id_n 354067). Precision is read
   from the taxa database; without it, the reference's `idtax_n` applies. The
   other members' `idtax_n` stays stored and counts only if it becomes the most
   precise.
3. **Revisions go to the reference.** `update_records()`, the census taxon
   revision step and `launch_data_update_app()` write `idtax_n` to the
   reference when given a member, and say so; the app already explains when a
   specimen governs the name, and would show the group the same way.
4. **Conflicts are reported, not resolved.** `check_same_tree_links()`
   (2026-12-03) lists the trees where specimens at the highest link priority
   disagree, whose rows carry different accepted identifications (with the one
   that governs), whose rows measured the same feature on the same date with
   different values, and the structural cases: chains, references the account
   cannot see, two rows of a tree in one plot. Taxonomy never blocks a link,
   as in the nested-stem validation.

### Features, resolved over the group

Every feature is shared, census-level ones included (decided 2026-12-02): a
diameter measured on the observatory row is a diameter of the tree, and a user
of the permanent plot should see it.

- `query_individual_features()` and `query_plots()` take
  `include_same_tree`, **`TRUE` by default** (decided 2026-12-03): a leaf trait
  measured in the observatory appears on the plot row without being asked for;
  `FALSE` gives the individual's own measurements only. A borrowed value is
  attached to the requested individual and keeps the plot, census
  (`id_sub_plots`) and date it was recorded with; in the long format the column
  `id_n_source` names the row it comes from (`NA` for the individual's own).
- **A shared census measurement is not one of the plot's censuses.** An
  observatory diameter has its own date and, if any, the observatory's census;
  it is never merged into `census_1`, `census_2`, ... of the permanent plot.
  **Shared census measurements appear in the long format only** (decided
  2026-12-02, confirmed 2026-12-03): in the wide format - the default of
  `query_plots()`, with or without `show_multiple_census` - only measurements
  recorded without a census are shared, so a census of another plot never
  enters this plot's series or its census selection. The census pairs format
  shares nothing.
- **Computations stay within their plot.** `compute_stem_vital_status()`,
  `compute_mortality()`, growth and `split_census_table()` keep reading the
  plot's own rows: a status or a diameter recorded by another inventory must
  not make a stem alive, dead or recruited in this one. Combining both series
  for growth is an analysis choice made explicitly, not a default. Every
  internal caller of `query_individual_features()` that computes from a series
  (stem status, observation standardisation, the height-diameter table, census
  pairs) passes `include_same_tree = FALSE`; so does the removal of dead stems
  in the long format of `query_plots()`, which reads the individual's own
  `stem_status` only.
- Conflicting values for the same feature and date across members are
  reported by the check function of §5, as identification conflicts are.

Plots linked this way are never summed: the existing warning of `query_plots()`
for plots linked by the hierarchy covers the nested case, and
`.warn_same_tree_in_extraction()` (2026-12-03) warns when an extraction returns
several rows of one tree from plots the hierarchy does not link; the column
`id_n_group` lets the user keep one row per tree.

## 6. Backfill from `tag_permanent_plot`

### What a tag alone resolves

Bouamir, 2026-12-02: the 52 observatory trees carrying the trait, each tag
looked up among the individuals of the IRD 1 ha plots of the locality.

| Candidates for the tag | Trees | of which one candidate has the same species |
|---|---|---|
| 1 | 3 | 1 |
| 2-5 | 8 | 6 |
| 6-11 | 41 | 34 |

One tree in 52 is resolved by the tag with a concordant species. Tags are
numbered per plot, so the same tag exists in up to 11 plots; the trait never
said which one. **The plot has to be found first, the tag second.**

Species is a weak filter on its own: 34 of the 41 trees with 6-11 candidates
have a same-species candidate somewhere among them, which says little when the
candidates are spread over 11 plots.

### Procedure

1. **Find the plot by position.** The observatory row has a crown centroid
   (`centroid_ddlat`, `centroid_ddlon`); the 1 ha plots have their corners.
   The plot whose polygon contains the centroid, allowing a margin for crowns
   overhanging an edge, is the candidate. Where the centroid lies within the
   margin of two plots, both are candidates.
2. **Find the tree by tag within that plot**, as a label through
   `.individual_tag_key()`.
3. **Write `id_n_reference` only when exactly one tree remains** and its
   accepted species agrees, or differs only at a level the link is meant to
   resolve (genus vs species, synonyms). Where the plot tree has a position,
   the distance to the crown centroid is a further test.
4. **List every other case** with its candidates: no plot, no tag, several
   trees, species disagreement. These go to a person; a wrong link would
   overwrite the identification of a plot tree (§5).

### What position resolves

Same 2026-12-02 check (`check_same_tree_links.R`, outside the package), with
the crown taken from the delineated polygons (`Bouamir_crowns_2025_03_03.gpkg`,
`Mbalmayo_crowns_2024_04_05.gpkg`, both carrying the observatory `id_n`) and
the plot outlines rebuilt with `extract_corners()`. The crown files also carry
the permanent-plot tag (`tag_plot`) for more trees than the database trait
(99 against 52 at Bouamir; 64 at Mbalmayo, where the trait is not recorded).

`extract_corners()` returns the full grid of quadrat corners, not the four plot
corners; the outline is their convex hull.

| Site | Trees | One candidate, same species | same genus only | other genus | tag not found |
|---|---|---|---|---|---|
| Bouamir | 99 | 85 | 7 | 7 | 0 |
| Mbalmayo | 64 | 37 | 16 | 10 | 1 |

Once the plot is known, **no tree has more than one candidate**: position
removes the ambiguity entirely. What remains is taxonomic disagreement, 40 of
163 trees, far more frequent at Mbalmayo (26 of 64) than at Bouamir (14 of 99).
These are the cases the link exists for, but they cannot all be identification
differences: a tag misread in the field gives the same signature. They go to a
person, with the distance between crown and stem where stems are positioned.

Distance between the crown point and the stem, for the same-species cases
whose stem is positioned in its plot:

| Site | n | median | 90th percentile | max |
|---|---|---|---|---|
| Bouamir | 83 | 3.8 m | 10.9 m | 29.7 m (before the `bouamir005` fix) |
| Mbalmayo | 37 | 5.5 m | 12.7 m | 21.7 m |

A crown is not centred on its stem, and canopy trees lean; a few metres is the
expected offset. The distance said more about the plots than about the links:

- **`bouamir005`, median 20 m:** a quadrat error, not a shift. At installation
  (December 2023) a change of quadrat code inside quadrat 60_40 was counted as
  a new quadrat, so the quadrats of tags 228-388 ran one step ahead along the
  serpentine path. Found by testing, pair by pair, whether the crown-stem
  offset is a multiple of the 20 m quadrat; confirmed by the recruits scanned
  in 2025 and the `new_quadrat` flags of the installation data; corrected on
  2026-12-02 (158 trees, `fix_bouamir005_quadrats.R`). Median afterwards: 4.2 m.
- **`bouamir003`, median 9.7 m:** the same offset for every pair (2 m residual
  after one translation): the plot or the orthomosaic is shifted, not the
  trees. Its two computed outlines also disagree by 3.5° of rotation (the
  other plots agree to 0.1°), so its corner GPS points are inconsistent; the
  `extract_corners()` frame fits the crowns worse (13.6 m), not better. Not
  resolved; the six pairs all lie in the northern band of the plot, which
  cannot constrain a rotation.
- `mbalmayo007`, median 9.2 m: not examined.

A fixed distance threshold would reject sound links in such plots, so distance
is read **relative to the other pairs of the same plot**. A plot whose pairs are
all far, by a common translation or by whole quadrats, is reported as a
georeferencing or quadrat problem. The check of links is, in passing, a check
of the plots' stem maps.

### Review of 2026-12-02

The 163 cases were reviewed by hand in the exported table (column `action`:
empty = link, `check`, `skip`): 152 links accepted, including the
`one_tree_other_taxon` cases explained by an identification revised in one of
the two inventories; 10 to check; 1 skipped (encoding error). The reviewed
table (`same_tree_check_20261202.xlsx`) is the input of the backfill.

Two observatory rows name the same plot tree, `mbalmayo007` #297340 (*Antrocaryon
klaineanum*, `tag_plot` 238 on both). Their polygons touch (under 1 % overlap),
were delineated a year apart (2023-02 and 2024-03) and add up to 305 m²: one
crown drawn in two parts, the second taken for a new tree. That is a duplicate
inside the observatory, to merge into one row before linking - not a group of
two. Touching polygons with the same species and the same `tag_plot` are the
signature to search for in every crown file.

### Backfill of 2026-12-03

The Mbalmayo duplicate was merged first (`merge_mbalmayo_duplicate_crown.R`,
outside the package): id_n 343416 (observatory tag 1554) into 334972 (tag 1086),
measurements and specimen links moved, crown polygons merged. Then
`backfill_id_n_reference.R` (outside the package) wrote the reviewed links with
`update_records()`, the old value archived in `followup_updates_individuals`:
**151 links**, the 152 accepted at review less the merged row.
`check_id_n_reference_migration()`: 151 rows linked to 151 references, no
chain. The 10 cases marked `check` and the one `skip` are not linked.

The trait stays as the historical record and is not written again; its
description should say so.

## 7. Setting links on new imports

**Done for both orders by `link_same_tree(from_plot, to_plot)`** (2026-12-03),
run after the second import: it matches the rows of the two plots on
`tag_label` (or on explicit `pairs` when the inventories number the trees
differently), writes the one-to-one matches through `update_records()`, and
returns the unmatched, ambiguous and conflicting rows and the links between
rows identified differently. The staging columns below, which would set the
link during the import itself, are not built.

- **Permanent plot after the observatory** (Loundoungou): at the import of the
  plot, match the new rows to the observatory by `tag_label` and set
  `id_n_reference` on the observatory rows. A staging column of the import, in
  the manner of `main_stem_parent_tag` and `previous_smalltree_tag`, names the
  plot to look in.
- **Observatory after the plot** (new crowns delineated in a 1 ha plot): the
  observatory import takes the plot and tag of the tree, and sets the link on
  the new row.
- **After the fact:** `update_records()` accepts `id_n_reference`.

## 8. Consequences to handle

- `safe_delete_individuals()` / `safe_delete_plot()`: deleting a reference
  would leave its group without one. Refuse, as for `stem_grouping` and
  `id_n_previous`, unless `linked_individuals = "detach"`. With `"detach"`,
  **every member is cut loose** (decided 2026-12-02): their `id_n_reference` is
  cleared and each becomes independent. No member is promoted to reference
  behind the user's back; relinking is done explicitly. Implemented
  2026-12-03 by adding `id_n_reference` to `.individual_pointer_columns()`,
  which the find / refuse / detach steps of both functions already go through
  for `stem_grouping` and `id_n_previous`. Deleting a row that points at a
  reference is no obstacle.
- Row-level security: a member may sit in a plot the user cannot see. The
  group is then resolved from what is visible, and the extraction should say
  that the group is incomplete rather than return a different identification
  silently.
- `process_stems()`, multi-stem groups and `id_n_previous` are unaffected: they
  stay within their own meaning.
- `compute_stem_vital_status()`, `compute_mortality()`, growth and
  `split_census_table()` must read the plot's own rows only (§5, Features), and
  need a test that a shared measurement does not reach them.

## 9. Left open

Settled on 2026-12-02: the name (`id_n_reference`), the no-chain rule (a
trigger), deletion (members detached), shared census measurements (long
format only).

- **Specimen link types:** pooling may deserve a distinct reading when the only
  specimen of the group is a `referenced_individual` of one member.
- **Within-plot duplicates:** a tree recorded twice in the same plot (the 20
  duplicated rows found at Loundoungou) is a data error to merge, not a group;
  the link must not become the way such duplicates are kept.
