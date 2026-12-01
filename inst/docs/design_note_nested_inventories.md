# Design note — stems shared by nested inventories

**Status:** IMPLEMENTED on branch `feature/nested-inventory-main-stem`, both the
small stem of a 1 ha tree (§3) and the stem crossing 10 cm (§4). The migration
of §4, `inst/migrations/id_n_previous.R`, was applied on 2026-12-01.
**Discussion held:** 2026-09-07/08 (transcript lost, see §1), 2026-11-30 and
2026-12-01.

**Related:** `inst/migrations/plot_hierarchy.R`, `R/main_stem_parent_link.R`,
`R/stem_graduation.R`, `R/openforis_small_tree_processing.R`,
`R/stem_status_functions.R`,
`design_note_tag_identity.md`.

---

## 1. The question

A small-tree plot inventories stems 2 <= D < 10 cm in three 20 x 20 m quadrats
of a 1 ha plot where stems >= 10 cm are monitored. Both are permanent, both
number their tags from 1. Two things cross the boundary:

1. a small stem that **grows past 10 cm** and becomes a recruit of the 1 ha plot;
2. a small stem that is **another stem of a tree** whose main stem is already
   tagged in the 1 ha plot.

The plot side was settled and built in September 2026. The stem side was
discussed at the same time but never written down; this note replaces the lost
discussion.

## 2. What was already settled

| Decision | Where |
|---|---|
| Small trees are a plot of their own, `<parent>_smalltree` | `process_openforis_small_trees()` |
| It is linked by `id_parent_plot` + `parent_relation = 'nested_subsample'` | `plot_hierarchy.R` |
| The two are never summed: same ground, different diameter thresholds | `query_plots()` warns |
| `data_individuals` holds one plot per `id_n` | unchanged |

The alternative of moving plot membership to `data_traits_measures`, so that one
`id_n` could sit in two plots, is rejected: tags, row-level security, the census
code and most queries rely on one plot per individual.

## 3. Small stem of a 1 ha tree — implemented

### Rules

- **The main stem is the one >= 10 cm.**
- **No new database column.** `stem_grouping` holds an `id_n`, so it can already
  name a stem of another plot. `main_stem_parent_tag` is a staging column of
  the import file only, always read as a tag of the **parent** plot.
  `multi_tiges_id` keeps meaning a tag of the stem's own plot. One column for
  both would be ambiguous, as tag 45 exists in both series.
- **One level.** If the leader of a small-tree group belongs to a 1 ha tree,
  every stem of the group points at the 1 ha stem. If the 1 ha tag named is
  itself a secondary stem, the link goes to its main stem.

### Where the tag comes from

The OpenForis form has no field for it. Teams wrote `Tige principale : N` in the
comment; N is always a 1 ha tag (confirmed 2026-11-30).
`process_openforis_small_trees()` fills the column only from a comment that is
nothing but that phrase and a tag. `Tige tag 166` (a small-tree tag) and `Tige
principale encore a recruter faisant 11` (a diameter) are not read; any comment
mentioning "tige principale" without a readable tag is listed.

On the first Mbalmayo census: 20 stems (11 in mbalmayo009, 9 in mbalmayo012),
plus 15 through their group (13 and 2), no conflict. mbalmayo011 tag 183 is
pending: its main stem was recruited by the remeasurement team that came just
after, so the tag is to be found among the recent recruits of that quadrat and
written in the raw data.

### Validation

| Check | Result |
|---|---|
| not a tag; plot not nested; parent not readable; tag absent or used twice | error |
| members of one group naming different trees | error |
| other 20 x 20 m quadrat | review (warning) |
| other accepted taxon, after synonyms | review; a note if one side is at family level or above, or both share a genus and one is only at genus |
| main stem < 10 cm at its last measurement, or recorded dead | review |

Taxonomy never blocks: two teams can identify one tree differently. The quadrat
is the stronger test because it does not depend on the identification. Once the
positions of small trees are imported (estimated by another method, not part of
the OpenForis survey), the **distance to the main stem** would be stronger still.

### Consequences handled

- `process_stems()` concatenates within a plot only.
- `safe_delete_individuals()` and `safe_delete_plot()` refuse to delete a stem
  that an individual outside the deletion points at, through `stem_grouping` or
  `id_n_previous`, unless `linked_individuals = "detach"`. In
  `safe_delete_plot()` this is independent of `child_plots`: detaching a child
  plot does not detach its stems.

## 4. Stem crossing 10 cm — implemented

### Data

The stem gets a **new row** in `data_individuals`, in the 1 ha plot, with its
new tag. The new row carries **`id_n_previous`**, the `id_n` of its small-tree
row:

- nullable, `UNIQUE` (a stem graduates once), `CHECK (id_n_previous <> id_n)`,
  foreign key to `data_individuals(id_n)` with `ON DELETE SET NULL`: the safe
  delete functions work plot by plot and in batches, so a plain foreign key
  would make deleting both plots together depend on their order;
- also added to `followup_updates_individuals`, whose audit copy goes by column
  name.

`id_n_previous` is the **same stem**; `stem_grouping` is the **same tree, another
stem**. They must not be merged.

### Field protocol

Not finally decided; expected: a new 1 ha tag is set and the small-tree tag is
left on. The team must record the old tag at recruitment, and the two series
should look different, since tag 45 can exist in both. Positions, once
imported, give a second way to match.

The old tag enters through `previous_smalltree_tag`, a staging column of the
census import, filled on recruits only and looked up in the plots nested in the
recruit's. Unlike `main_stem_parent_tag`, one that does not resolve stops the
import: the stem would be counted as dead in one plot and as new in the other.

### Status

`graduated` must be **derived** from `id_n_previous`, not recorded in the field:
`compute_stem_vital_status()` recomputes statuses, overwrites them, and deletes
those it can no longer justify, so a hand-typed one would not last.

Rule: a small-tree row that another row names is `graduated` at every census after
its last measurement, whatever other evidence there is: a death recorded in the
small-tree sheet after the recruitment concerns the 1 ha row. The exception is a
census that certainly ended before the recruitment. The stem was only missed
there and is `alive`, unless explicitly recorded dead, which is a contradiction
left to be seen. Dates are often known only to the year, so both are taken as
intervals and an overlap counts as graduated.

| Code | Before, for a crossed stem | Now |
|---|---|---|
| `compute_stem_vital_status()` | `presumed_dead`, then `dead` | `graduated` |
| `compute_mortality()` | dead: it only looks at diameters | survivor, counted in `N_graduated` |
| `query_plots()`, first/last census | kept in the plot | left out, as dead stems are |
| `split_census_table()` | missing stem at each recensus | not expected (read from the link, without waiting for the status) |

In the 1 ha plot it is an ordinary recruit and nothing changes.

### Order of censuses

The two inventories may be recensused at different times.

- **Small trees first:** a stem measured at 10.3 cm stays in the small-tree plot
  until it is tagged in the 1 ha plot.
- **1 ha first:** it is recruited and linked there, and no longer measured as a
  small tree.
- **Same campaign:** the diameter is recorded on both rows, so neither growth
  series has a gap. The plots are never summed, so this does not double-count.

A 1 ha stem that later shrinks below 10 cm stays in the 1 ha plot.

### Groups

- A secondary small stem that crosses keeps the `stem_grouping` of its tree.
- If it crosses before its main stem, it becomes the main stem and its group is
  repointed at its new row.
- If a main small stem crosses, the stems grouped under its old row are
  repointed at its new one.
- The old row stays a member of the group, as what the small-tree plot recorded
  of that tree. A single-stem tree needs no group and gets none. Any count of the
  stems of a tree across both plots must leave out rows another row names in
  `id_n_previous`.

Regrouping changes rows of the small-tree plot, so the import needs write access
to it; without it, everything rolls back. Those rows are archived in
`followup_updates_individuals` first.

## 5. Left open

- **`traitlist.factorlevels` of `stem_status`** (id_trait 107) reads `alive, dead,
  presumed_dead`; `graduated` is to be added. Nothing that derives the status
  reads it: it is shown as help, and checked when values are entered by hand.
- **Both rows at the same campaign:** the diameter has to be given in both files;
  the import does not copy it from one to the other.
- **A crossing recorded after the import**, when the old tag was not noted:
  `update_records()` accepts `id_n_previous`, but does not move the multi-stem
  group. `check_nested_stem_links()` shows what is left.
- **A main stem recruited in the same file** as the small stem that names it: not
  found. Import the 1 ha recruits first.
- **Already imported stems:** the wizard resolves the column for new
  individuals only. Not needed for Mbalmayo, not imported on 2026-11-30.
- **Multi-stem step of the Feature Wizard:** it lists the tags of one plot, so it
  shows a link to the parent plot as `id:NNN`.
- **Access:** row-level security hides plots from accounts without a grant. An
  import or a deletion done with access to only one of the two plots cannot see
  the links. The import says so; the deletion cannot.
- **Growth:** chaining both rows would give one series from 2 cm upward.
- **OpenForis:** fields for the 1 ha main stem tag and, at recruitment, the old
  small-tree tag (next field work).
