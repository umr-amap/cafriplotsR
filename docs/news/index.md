# Changelog

## CafriplotsR 1.9.8 (Development)

#### Breaking Changes

- **[`safe_delete_individuals()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_individuals.md)
  and
  [`safe_delete_plot()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_plot.md)
  refuse to leave an individual pointing at a deleted one**
  (`R/safe_delete_individuals.R`, `R/safe_delete_plot.R`) -
  `stem_grouping` holds the `id_n` of the main stem, and nothing checked
  it, so deleting a main stem left its secondary stems naming an
  individual that no longer existed. With small trees now linked to
  trees of the 1 ha plot, the stem left behind can be in another plot

  - New argument `linked_individuals = c("stop", "detach")`. The default
    refuses and lists them; `"detach"` keeps them, clears the link, and
    returns them in `summary$detached`. A dry run reports them either
    way
  - The links are cleared in one transaction before anything is deleted,
    and the number of rows changed is checked, because row-level
    security can hide a row from an `UPDATE` without an error
  - In
    [`safe_delete_plot()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_plot.md)
    it is independent of `child_plots`: detaching a child plot does not
    detach its stems. `id_n_previous` is followed too once the column
    exists

- **[`process_stems()`](https://umr-amap.github.io/cafriplotsR/reference/process_stems.md)
  concatenates within a plot** (`R/functions_manip_db.R`) - used by
  `query_plots(concatenate_stem = TRUE)`. Stems of two plots linked by
  `stem_grouping` are no longer merged into one row. A group whose main
  stem is not in the result takes the `id_n` of its first stem, not that
  of the absent main stem

- **Tags are returned as text labels by the OpenForis processors and the
  import paths** (`R/openforis_processing.R`,
  `R/openforis_new_plot_processing.R`,
  `R/openforis_small_tree_processing.R`,
  `R/import_individuals_validation.R`) -
  [`process_openforis_census()`](https://umr-amap.github.io/cafriplotsR/reference/process_openforis_census.md),
  [`process_openforis_new_plot()`](https://umr-amap.github.io/cafriplotsR/reference/process_openforis_new_plot.md)
  and
  [`process_openforis_small_trees()`](https://umr-amap.github.io/cafriplotsR/reference/process_openforis_small_trees.md)
  now return `tag` (and `multi_tiges_id`, `group_tag`) as character -
  `"22.10"`, not `22.1`.
  [`.generate_sequential_tags()`](https://umr-amap.github.io/cafriplotsR/reference/dot-generate_sequential_tags.md)
  keeps a text tag column as text. Code that does arithmetic on these
  columns should go through
  [`.tag_numeric()`](https://umr-amap.github.io/cafriplotsR/reference/dot-tag_numeric.md);
  sorting should use
  [`.tag_order()`](https://umr-amap.github.io/cafriplotsR/reference/dot-tag_order.md)
  or
  [`.plot_tag_order()`](https://umr-amap.github.io/cafriplotsR/reference/dot-plot_tag_order.md),
  since [`sort()`](https://rdrr.io/r/base/sort.html) on labels puts
  `"22.10"` before `"22.2"`

- **`get_database_fk()` removed** - superseded by
  `draw_database_structure()` in
  `inst/scripts/draw_database_structure.R`, which is a script rather
  than an exported function:
  `source(system.file("scripts", "draw_database_structure.R", package = "CafriplotsR"))`,
  then `draw_database_structure(include = CORE_TABLES)` for the
  equivalent overview. The outdated `man/figures/mydb_structure.png` was
  removed with it

- **[`define_user_policy()`](https://umr-amap.github.io/cafriplotsR/reference/define_user_policy.md)
  no longer grants `DELETE`, and now revokes the privileges it was not
  asked for** (`R/connections_db.R`) - two defects in one function, both
  of which handed out more than the caller asked for

  - `grant_privileges = TRUE` granted `SELECT, INSERT, UPDATE, DELETE`
    unconditionally, whatever `operations` said.
    [`define_read_only_policy()`](https://umr-amap.github.io/cafriplotsR/reference/define_read_only_policy.md),
    whose entire purpose is read-only access, therefore granted full DML
    to every account it touched. The privileges are now derived from
    `operations`, and **anything not asked for is revoked**, so
    narrowing an account’s `operations` narrows its privileges instead
    of silently leaving the old ones in place. `UPDATE` and `DELETE`
    imply `SELECT`, which they need to evaluate their own `WHERE` clause
  - `operations = "ALL"` used to mean all four commands and to create a
    `_delete` policy. It is how **13,913 of 14,018 plot grants came to
    carry `DELETE`** - nine accounts on more than 1,100 plots each -
    because `"ALL"` is the natural thing to type when handing out
    access. `"ALL"` now stops short of `DELETE`; a caller who wants it
    passes `operations = "DELETE"` explicitly and is told what that
    means
  - **No account loses the ability to delete its own plots.**
    `creator_access_delete` covers the plots an account created, which
    is the case this was almost always used for. What goes away is
    deleting other people’s

- **`plots_transects` now enforces row-level security on the six child
  tables** - `data_liste_sub_plots`, `data_subplot_feat`,
  `data_individuals`, `data_traits_measures`, `data_ind_measures_feat`
  and `data_link_specimens`. Applied to the production database on
  2026-09-29 by `inst/migrations/plot_access_child_rls.R`

  - Until now row-level security covered `data_liste_plots` only. The
    ~125 per-account policies on it were real, but every account could
    read and write all ~3.2M rows beneath it whatever plots it held -
    which made the exposure a geolocated, attributed occurrence dataset
    rather than a list of plot names
  - Measured from a connection opened as an ordinary account holding 8
    of 2,194 plots: **3,205,617 rows visible before, 9,996 after**.
    `data_individuals` 446,156 to 1,081; `data_traits_measures`
    2,053,478 to 5,778; `data_ind_measures_feat` 476,701 to 2,662
  - **Scripts that read these tables now return only the caller’s
    plots.** Nothing errors - a query that used to return the whole
    table returns a subset, silently. Anything aggregating across plots
    (regional summaries, trait means, census comparisons) needs its
    access widened through `plot_access` rather than assumed.
    [`plot_access_drift()`](https://umr-amap.github.io/cafriplotsR/reference/plot_access_drift.md)
    reports disagreements between the two layers
  - Writes are unaffected for accounts that hold the plot: the policies
    key `INSERT`/`UPDATE`/`DELETE` on `plot_access.can_write`,
    deliberately **not** on `can_delete`, because deleting a measurement
    row is ordinary curation that
    [`safe_delete_individual_features()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_individual_features.md)
    performs on every re-import. `can_delete` gates `data_liste_plots`
    alone
  - `data_liste_plots` keeps its per-account policies.
    `creator_access_select` is the only thing that lets
    `INSERT ... RETURNING` return a brand-new plot, since the
    `AFTER INSERT` creator trigger has not fired when the returned row
    is checked
  - Reversible in one statement per table; the migration writes
    `restore_child_rls.sql` before it changes anything

- **`created_by` on `data_liste_plots` is set by the server, not by the
  client** (`inst/migrations/created_by_server_asserted.R`, applied
  2026-09-26) - a client could previously name anyone as the creator of
  a plot it inserted. Every permissive `INSERT` policy on the table was
  dropped and replaced with a single `insert_own` policy plus a
  `BEFORE INSERT` trigger that overwrites `created_by` with
  `current_user`

  - Any code that supplied `created_by` explicitly on a plot insert now
    has that value ignored rather than honoured

- **[`query_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/query_specimens.md)
  no longer accepts `genus`, `species` and `family`**
  (`R/functions_manip_db.R`, `R/specimen_query_builder.R`) — the three
  arguments were accepted and never applied. `filter_taxonomy()` stored
  them in R6 private fields that were never declared and never read, so
  the query ran with no taxonomic condition; worse, supplying one
  satisfied the `needs_filtering` test and sent the call down the filter
  branch, which then built a condition-free query.
  `query_specimens(genus = "Cola")` returned every specimen in the
  database and looked like a successful search

  - Passing one now fails with R’s own `unused argument`, which is the
    point: a name filter that cannot be honoured must not be silently
    absorbed
  - `idtax_n` is the only taxonomic column of `specimens`, so filtering
    by name means resolving it first —
    `query_specimens(idtax_n = query_taxa("Cola nitida")$idtax_n)`
  - `.specimen_condition_taxonomy()` was three quarters apology and is
    now `.specimen_condition_idtax()`. No caller in the package, in
    `inst/scripts/` or in the Shiny modules passed any of the three

- **[`query_subplots()`](https://umr-amap.github.io/cafriplotsR/reference/query_subplots.md)
  no longer accepts `plot_name`, `country`, `locality_name` and
  `method`** (`R/subsplots_features_function.R`, `R/utils.R`) — the
  wrapper’s filter branch called `.build_plot_query()`, a helper that
  stopped existing in 1.9.0. The October 2025 rewrite of
  [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  replaced it with `PlotFilterBuilder` and commented the definition out;
  the reorganisation two days later deleted the comment.
  [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  was migrated,
  [`query_subplots()`](https://umr-amap.github.io/cafriplotsR/reference/query_subplots.md)
  was not, so every filtered call has raised
  `could not find function ".build_plot_query"` since. Passing IDs
  skipped the branch, which is why it went unnoticed

  - Supplying one now raises
    [`lifecycle::deprecate_stop()`](https://lifecycle.r-lib.org/reference/deprecate_soft.html)
    naming
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md).
    There is no behaviour to preserve and so nothing to warn about
    gently — resolve the plots first and pass their ids:
    `query_subplots(ids_plots = query_plots(country = "Gabon")$id_liste_plots)`
  - **Calling with neither `ids_plots` nor `ids_subplots` is now an
    error.** The removed branch treated “nothing supplied” as every plot
    in the database; with nothing left to fail first, that would have
    become a live full-table scan.
    [`query_plot_features()`](https://umr-amap.github.io/cafriplotsR/reference/query_plot_features.md)
    is where asking for everything belongs
  - `".build_plot_query"` is gone from
    [`globalVariables()`](https://rdrr.io/r/utils/globalVariables.html)
    in `R/utils.R`, where it had been added to quiet `R CMD check` —
    which is what kept the missing function invisible
  - `test-specimens-subplots.R` had a test asserting the
    `could not find function` error. It now asserts the deprecation
    error for each of the four arguments, and the new abort

- **`PlotFilterBuilder`, `PlotFetcher`, `SpecimenFilterBuilder` and
  `SpecimenFetcher` are no longer exported** — the four R6 classes were
  removed along with the `R6` dependency (see *Code Refactoring*). They
  were query plumbing for
  [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  and
  [`query_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/query_specimens.md),
  with no caller anywhere else in the package; code that built a query
  through one of them should call
  [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  /
  [`query_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/query_specimens.md)
  instead. Their unused methods — `build_with_or()`,
  `add_custom_condition()`, `print_conditions()`, `filter_by_ids()`,
  `fetch_with_filter()`, `fetch_by_collector_and_number()` — have no
  replacement

- **[`update_specimen_fields()`](https://umr-amap.github.io/cafriplotsR/reference/update_specimen_fields.md)
  and
  [`update_specimens_batch()`](https://umr-amap.github.io/cafriplotsR/reference/update_specimens_batch.md)
  deprecated** in favour of `update_records(table_type = "specimens")`
  (`R/updates_tables_functions.R`). Both wrote plain columns of
  `specimens` that
  [`update_records()`](https://umr-amap.github.io/cafriplotsR/reference/update_records.md)
  already covers; keeping three write paths to one table meant three
  places to keep in sync, and they had already drifted apart (see the
  `description` fix below). Both still work, and emit a
  [`lifecycle::deprecate_warn()`](https://lifecycle.r-lib.org/reference/deprecate_soft.html)
  naming the replacement

  - [`update_records()`](https://umr-amap.github.io/cafriplotsR/reference/update_records.md)
    is the superset: it takes several specimens at once, defaults to a
    dry run (`execute = FALSE`), and backs up to the same
    `followup_updates_specimens` table
  - Migration —
    `update_specimen_fields(id_speci = 12345, new_values = list(locality = "Mont Bela"))`
    becomes
    `update_records(data.frame(id_specimen = 12345, locality = "Mont Bela"), table_type = "specimens", execute = TRUE)`.
    For
    [`update_specimens_batch()`](https://umr-amap.github.io/cafriplotsR/reference/update_specimens_batch.md),
    rename the columns of `new_data` to their database names first —
    `col_names_select` / `col_names_corresp` has no equivalent — then
    add `method = "batch"`
  - **[`update_ident_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/update_ident_specimens.md)
    is not deprecated.** It resolves genus/species/family to `idtax_n`
    and can locate a specimen by collector + number, neither of which
    [`update_records()`](https://umr-amap.github.io/cafriplotsR/reference/update_records.md)
    does — `get_metadata_mappings_specimens()` states that `idtax_n` is
    expected to be pre-resolved. It remains the identification path
  - The single in-package caller, the *“4b. Collection, locality &
    notes”* pane of
    [`launch_specimen_identification_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_specimen_identification_app.md)
    (`R/mod_specid_manual.R`), was migrated to
    [`update_records()`](https://umr-amap.github.io/cafriplotsR/reference/update_records.md)
    so the app does not trigger its own deprecation warning

- **`data_liste_plots.data_d` renamed to `date_d`** — the day-of-survey
  column has carried a typo since the database was built, beside
  `date_y` and `date_m`, and the codebase had already split around it:
  `import_templates.R` hands users a `date_d` column and the validation
  rules in `import_column_mapping.R` are keyed on `date_d`, while the
  database, the synonym table, the column descriptions and
  `get_table_columns()` said `data_d`. A day crossing from one side to
  the other had nowhere to land

  - Migration script: `inst/migrations/rename_data_d_to_date_d.R`,
    `dry_run = TRUE` by default. **Applied 2026-08-20.**
    `data_liste_plots` and `followup_updates_liste_plots` renamed in one
    transaction; 1,252 of 2,166 plot rows and 1,767 of 2,298 audit rows
    carried a day and every one survived unchanged, no view referenced
    the column, and no `data_d` column remains
  - **There is no version that accepts both spellings.** Applying the
    migration without deploying this code, or deploying this code
    without applying the migration, breaks the plot import path and
    `R/mod_census_information.R`, which names the column in raw SQL.
    They are in the same commit and must move together — relevant now
    only for a restored backup
  - The audit mirror was included because `backup_direct_records()`
    copies by column name; leaving it as `data_d` would have broken
    every plot backup insert
  - Renamed in `R/add_functions.R`, `R/import_column_mapping.R`
    (synonyms, descriptions, recommended columns),
    `R/mod_census_information.R` and `R/updates_tables_functions.R`. No
    `data_d` reference remains outside the migration itself

- **The package no longer ships a Tropicos API key**
  (`R/tropicos_key.R`, `R/mod_taxa_add.R`,
  `R/taxonomic_update_functions_old.R`) — one key was hard-coded twice:
  as the default of `add_entry_taxa(TPS_KEY = )` and as the fallback of
  `Sys.getenv("TROPICOS_API_KEY", ...)` in the Add New Taxa module. It
  was therefore in the sources, in the git history since 2024, and
  rendered into the published reference page of
  [`add_entry_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/add_entry_taxa.md)
  on the pkgdown site. A Tropicos key is personal and free on request; a
  public repository is not a way to distribute one

  - [`get_tropicos_key()`](https://umr-amap.github.io/cafriplotsR/reference/get_tropicos_key.md)
    resolves the user’s own key in the order the database credentials
    are resolved — explicit argument, session cache, `TROPICOS_API_KEY`,
    then a prompt — and caches whatever it finds.
    [`setup_tropicos_key()`](https://umr-amap.github.io/cafriplotsR/reference/setup_tropicos_key.md)
    and
    [`remove_tropicos_key()`](https://umr-amap.github.io/cafriplotsR/reference/remove_tropicos_key.md)
    write and delete it in `~/.Renviron`, as
    [`setup_db_credentials()`](https://umr-amap.github.io/cafriplotsR/reference/setup_db_credentials.md)
    does, and reload it so it works without restarting R. The cache is
    the same `credentials` environment, so
    [`cleanup_connections()`](https://umr-amap.github.io/cafriplotsR/reference/cleanup_connections.md)
    clears the key along with everything else
  - **Tropicos search stops working until a key is supplied.** In the
    app the Tropicos panel now asks for one and keeps it for the session
    — a console prompt would hang the app — and points at
    [`setup_tropicos_key()`](https://umr-amap.github.io/cafriplotsR/reference/setup_tropicos_key.md)
    for persistence. `add_entry_taxa(search_name_tps = )` errors naming
    [`?get_tropicos_key`](https://umr-amap.github.io/cafriplotsR/reference/get_tropicos_key.md)
    rather than searching with someone else’s key. The backbone search
    beside it needs no key and is unaffected, which is why it now comes
    first in the panel
  - The three generated files under `docs/` that carried the key were
    scrubbed. **That does not un-publish it**: it was live on the site
    and remains in the history, so the key must be treated as
    compromised and replaced at Tropicos
  - `tests/testthat/test-tropicos-key.R` pins the resolution order, the
    treatment of blank keys, and asserts that no UUID-shaped key appears
    anywhere in `R/`

#### Code Refactoring

- **[`query_subplots()`](https://umr-amap.github.io/cafriplotsR/reference/query_subplots.md)
  is superseded by
  [`query_plot_features()`](https://umr-amap.github.io/cafriplotsR/reference/query_plot_features.md)**
  (`R/subsplots_features_function.R`, `R/mod_census_information.R`,
  `_pkgdown.yml`) — the two are the same function.
  [`query_subplots()`](https://umr-amap.github.io/cafriplotsR/reference/query_subplots.md)
  calls
  [`query_plot_features()`](https://umr-amap.github.io/cafriplotsR/reference/query_plot_features.md)
  and renames its three results, and that is its entire body:
  `ids_plots`/`ids_subplots`/`subtype`/`extract_subplots_obs_features`
  are
  `plot_ids`/`subplot_ids`/`subplot_type`/`include_subplot_obs_features`,
  and `all_subplots`/`all_subplot_pivot`/`census_features` are
  `features_raw`/`features_aggregated`/`census_info`. It is strictly
  less capable: `format = "long"` cannot be reached through it, since
  the wrapper hardcodes `"wide"`
  - Calling it now emits
    [`lifecycle::deprecate_warn()`](https://lifecycle.r-lib.org/reference/deprecate_soft.html)
    once per session naming the replacement and the three renamed
    results. The `verbose`-gated *“Using legacy wrapper”* message it
    replaces said the same thing with less information; `verbose` is
    still accepted and now documented as ignored, since a deprecation
    warning should not be silenceable by the function’s own flag
  - The one caller left in the package, the census-information module,
    was migrated to
    [`query_plot_features()`](https://umr-amap.github.io/cafriplotsR/reference/query_plot_features.md).
    It read only `$all_subplots`, so the change is the call and one
    element name, with no behavioural difference — including on empty
    results, where both paths return the same
    [`tibble()`](https://tibble.tidyverse.org/reference/tibble.html)
  - Moved out of *Data Queries* in the pkgdown reference into a new
    *Superseded* section, so the index stops offering two equal ways to
    do one thing
  - **Not removed.** It is exported and has been on the reference site,
    so scripts outside this repository may call it. A release of
    warnings costs one version; a deletion cannot be undone for someone
    whose script breaks. Nothing inside the package depends on it any
    more, so removal at 2.0 is a two-line change
- **The four R6 classes are gone, and with them the `R6` dependency**
  (`R/plot_query_builder.R`, `R/specimen_query_builder.R`,
  `R/plot_feature_filters.R`) — `PlotFilterBuilder`, `PlotFetcher`,
  `SpecimenFilterBuilder` and `SpecimenFetcher` were the package’s only
  use of `R6`. None of them held state between calls: a builder was
  constructed inside
  [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  or
  [`query_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/query_specimens.md),
  fed the filter arguments, `build()`-ed and discarded, its private
  field accumulating SQL condition strings. Functions returning those
  strings do the same work
  - Each filter argument is now translated by its own
    `.plot_condition_*()` / `.specimen_condition_*()`, which returns
    that argument’s condition(s) as a character vector: none when the
    argument is `NULL`, and the unsatisfiable `FALSE` when its value
    matched nothing. `.assemble_plot_query()` and
    `.assemble_specimen_query()` join the set into one SELECT, and
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    reaches all of it through a single `.plot_filter_query()` call
  - The feature clauses moved to `R/plot_feature_filters.R`, beside the
    validation and lookup-resolution they belong with.
    `.plot_ids_matching_features()` no longer instantiates a builder to
    reach them
  - **No cost to the query.** The SQL text is unchanged and so is the
    number of round trips — the lookups that resolve names to ids, then
    one SELECT. What disappears is an R6 environment per query
  - `.assemble_plot_query()` is deliberately not named
    `.build_plot_query()`: that name is called by the legacy
    [`query_subplots()`](https://umr-amap.github.io/cafriplotsR/reference/query_subplots.md)
    filter path without ever having been defined, and
    `test-specimens-subplots.R` pins the resulting error. Naming the
    assembler that would have shadowed a known gap with a silent
    signature mismatch
  - Behaviour is unchanged with one exception:
    `query_specimens(genus =, species =, family =)` now says out loud
    that it is not applying them. `filter_taxonomy()` stored them in R6
    private fields that were never declared and never read, so the query
    ran with no taxonomic condition and returned every specimen. Resolve
    the names with
    [`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md)
    and pass `idtax_n`, which does filter
  - Tests: `test-query-plots-feature-filters.R` rewritten against the
    new functions, and a new `test-specimen-query-builder.R` covers the
    specimen path, which had none
- **Growth form traits consolidated** — collapsed 7 branching
  `growth_form_level_*` traits (ids 42–47) into 3 flat traits:
  `growth_form_level_1` (unchanged, id=41), `growth_form_level_2`
  (id=120), `growth_form_level_3` (id=121). The previous design encoded
  hierarchy branches in trait names, unnecessarily multiplying trait
  definitions. Migration script: `migrate_growth_form_traits.R`.
  Affected rows: 31,664 + 14,700 in `taxa_traits_measures`; 410 + 748 in
  `data_traits_measures`.

#### New Features

- **The taxonomic matching app saves its work as a project that can be
  reopened later** (`R/taxo_project_store.R`,
  `R/shiny_app_taxonomic_match.R`, `R/mod_auto_matching.R`,
  `R/mod_name_review.R`, `R/mod_column_select.R`,
  `R/mod_data_input.R`) - matching 10 000 names takes more than an hour,
  and a browser tab closed by mistake meant starting again from the
  upload. The checkpoint that let a run resume lived in
  [`tempdir()`](https://rdrr.io/r/base/tempfile.html), was found only by
  uploading the same file with the same column, and left out both the
  settings and every review decision

  - Starting the matching creates a project: one `.cafritaxo` file
    (SQLite) holding the names as loaded, the settings, the matching
    results, the review decisions, the step reached and the checkpoint
    of a run in progress. It is written as the work goes; the checkpoint
    is copied from the matching worker every 20 seconds and when the run
    stops. A quick lookup that is never run leaves no file behind
  - Reopening a project puts everything back and returns to the step it
    was left at; an interrupted run resumes from its checkpoint when
    Start is clicked. Results are only restored onto the same names and
    the same name column they were computed from
  - Locally, projects are saved in
    `tools::R_user_dir("CafriplotsR", "data")/taxo_projects`, or in the
    folder given by the new `project_dir` argument of
    [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md),
    and listed under *Continue a project* on the first step, where they
    can be opened or deleted
  - On the hosted app nothing is kept on the server, which is shared
    between visitors and wiped on every redeploy: the project lives in a
    folder of the session, removed when it ends. A bar at the top of the
    page offers it for download and says when there are changes not
    downloaded yet; the file is opened again on the first step. A
    project file moves freely between computers, and between the local
    and the hosted app
  - Closing the tab still stops a run; what is lost is the name being
    processed, or at worst about the last minute of matching if R itself
    is killed

- **The author option of the taxonomic matching app explains itself on
  an example** (`R/mod_column_select.R`) - *Match with author names*
  said only “slower but more precise”. It now shows what changes for
  `Afzelia africana Sm. ex Pers.`: unticked, the author is ignored;
  ticked, it chooses between homonyms and ranks suggestions, without
  ever preventing a match on the name

- **The taxonomic matching app walks through the work one step at a
  time** (`R/shiny_app_taxonomic_match.R`, `R/taxo_match_wizard.R`,
  `R/mod_auto_matching.R`) -
  [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
  used to show everything at once: data input, column selection and the
  output backbone in a sidebar, four tabs beside them and an *About this
  app* panel above. Nothing said where to start, and the matching could
  be run before the options that change its result had been seen

  - Six steps, one on screen at a time: Data, Names, Settings, Review,
    Export, Traits (the last one is not offered offline). A step bar
    shows where the user is and reopens the steps already visited; Back
    and Next stay at the bottom of the window, and Next is greyed out,
    with the reason beside it, until the current step is done
  - The similarity threshold and *Names in the output* (with its
    citation) are together on the Settings step, beside a *Ready to run*
    summary of what the run will use - unique names, rows, name column,
    author names, threshold, backbone - and the button that starts it
  - Changing the threshold or the backbone after a run marks its results
    out of date: the later steps stay closed until the matching runs
    again, so results made with other settings can no longer be exported
    unnoticed
  - While a run is in progress, Back, the step bar and the settings are
    locked; a finished run moves on to the review step. Loading a new
    file sends the user through the Names step again. Data handed in
    from R opens on the Names step
  - Every step’s module stays mounted, so going back to look at
    something does not lose the review in progress. The modules are
    unchanged apart from `mod_auto_matching`, which now receives the
    threshold from the app and reports when a run is in progress
  - The vignettes still describe the former tabbed layout

- **[`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  says how the linked herbarium specimen relates to the individual**
  (`R/taxonomic_update_functions_old.R`, `R/same_tree_identity.R`,
  `R/output_styles_config.R`, `R/column_documentation.R`) - new column
  `specimen_link_type`: `type_individual` when the specimen was
  collected from this tree, `referenced_individual` when it was
  collected from another tree and used as a reference for its
  identification. It is the `linktype` of the link
  [`merge_individuals_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/merge_individuals_taxa.md)
  picked, falling back to the legacy free-text `type` column of
  `data_link_specimens` for older links

  - `suffix` (of the collection number) and `specimen_link_type` join
    `colnbr` and `colnam_specimen` in the default individuals columns
  - The four specimen columns are described by
    [`describe_columns()`](https://umr-amap.github.io/cafriplotsR/reference/describe_columns.md)
    under the category “Herbarium specimen”; they exist in no database
    table under those names, so they had no description before

- **[`add_taxa_from_backbones()`](https://umr-amap.github.io/cafriplotsR/reference/add_taxa_from_backbones.md)
  takes a spreadsheet of names** (`R/taxa_batch_add.R`) - a data frame,
  such as one read with
  [`readxl::read_excel()`](https://readxl.tidyverse.org/reference/read_excel.html):
  its only column, or else its column named `input_name`, `name`,
  `names`, `taxon`, `taxa` or `species` (any case). A data frame with a
  `status` column is still read as the review table of a dry run coming
  back

- **[`process_openforis_census()`](https://umr-amap.github.io/cafriplotsR/reference/process_openforis_census.md)
  reads the remeasure export, and several devices at once**
  (`R/openforis_processing.R`) - the remeasure form, the standard since
  the Bouamir census of November 2026, puts the tagged trees in
  `arbre.xlsx` and the recruits in `recrue.xlsx`, and shows the previous
  POM, light and observations, asking whether they changed.
  `format = "auto"` (default) detects it; `"legacy"` still reads the
  single tree table. With `carry_forward = TRUE` (default) the previous
  value is recorded for this census on live stems where it did not
  change

  - `data_dir`, `tree_file`, `recruit_file` and `plot_file` take one
    path per device and read them together; a tag entered on two devices
    is reported in `duplicated_stems`
  - `census` can differ between plots: a vector named by plot, or a data
    frame with `plot_name` and `census`
  - New elements in the result: `new_stems` (recruits that are a new
    stem of an existing tree, to link to it), `dropped_specimens`
    (numbers left on stems not marked as collected), `carried_forward`
    and `format`

- **[`generate_herbarium_labels()`](https://umr-amap.github.io/cafriplotsR/reference/generate_herbarium_labels.md)
  prints classical herbarium labels, six per A4 page**
  (`R/generate_herbarium_labels.R`) - to cut out and glue on mounted
  sheets: a header shared by all labels (title, subtitle, up to two
  logos), country and family, the name with its determiner and
  determination date, the locality with plot and coordinates, habitat
  and description paragraphs, collector, number and collection date, and
  a footer built from columns and static text. Text that does not fit is
  set smaller (down to 6 pt), then cropped, and never spills onto the
  next label. An absent column prints blank. Logos need `png` or `jpeg`,
  added to Suggests

- **The specimen linking app reviews every link of a tree, new and
  stored** (`R/specimen_link_review.R`, `R/mod_taxonomic_validator.R`,
  `R/mod_link_executor.R`) - Step 5 of
  [`launch_individual_specimen_linking_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_individual_specimen_linking_app.md)
  used to show one proposed link per individual, with no sight of what
  was already in `data_link_specimens`. It now groups, per tree, the
  links proposed from `herbarium_nbe_type` / `herbarium_nbe_char` and
  the links stored in the database, each with a tick box

  - **Stored links can be removed**: unticking one deletes it in Step 6.
    Removals and creations are written in one transaction, rolled back
    on any error, and the number of rows deleted is checked, since
    row-level security can hide a row from a `DELETE` without an error
  - Each tree shows the identification it has now and the one it would
    have after the changes, following `idtax_individual_f`: the
    highest-priority link, then the latest determination, across the
    rows of the same tree linked by `id_n_reference`. Checks are
    recomputed on every tick: a specimen typed to two trees blocks
    confirmation, while specimens that disagree with each other or with
    the field identification are flagged
  - The field identification (`idtax_n`, synonymy resolved) shows when
    it was last changed and by whom, from
    `followup_updates_individuals`, or the first census year when it
    never was; the specimen identification shows its determiner and
    determination date (`detby`, `dety`)
  - Filters by plot and by kind of tree (with new links, with issues,
    whose identification changes, with removals, with specimens not
    found), and buttons that tick or untick the links shown. Ticking a
    link keeps the table where it was, instead of jumping back to the
    top
  - Step 6 shows the links to create and to remove and the trees
    changing identification, with a dry run first

- **“New selection” button in the specimen linking app**
  (`R/shiny_app_individual_specimen_linking.R`) - goes back to Step 1
  with Steps 2 to 6 cleared, to work on other plots without relaunching
  the app. It asks for confirmation unless the changes have just been
  applied. Each step now also clears itself when the step before it
  changes, so querying other plots in Step 1 no longer leaves the
  previous parse, matches, specimens and review in place.
  [`mod_lookup_matcher_server()`](https://umr-amap.github.io/cafriplotsR/reference/mod_lookup_matcher_server.md)
  gains an optional `reset` argument for this

- **Herbarium references: several per cell, with suffixes**
  (`R/mod_herbarium_parser.R`, `R/mod_specimen_retriever.R`) - a cell
  such as `"Dauby 1; 2a"` gives one link per number, the collector
  carried over to the numbers that follow it. Suffixes are kept and
  matched against `specimens.suffix`; a specimen found with a different
  suffix is reported as such

- **The rows of one tree recorded in several inventories can be linked**
  (`R/same_tree_identity.R`, `R/updates_tables_functions.R`) - a
  phenological observatory records canopy trees that also stand in a
  permanent plot, each inventory in its own row of `data_individuals`,
  and nothing said they were the same tree: a trait or a specimen
  recorded on one row was invisible from the other, and their
  identifications drifted apart. Until now this was noted, for some
  trees only, in the trait `tag_permanent_plot`, a bare tag that did not
  say which plot

  - `data_individuals.id_n_reference`, on the observatory row, names the
    permanent-plot row, which stands for the tree. Not unique: a tree in
    three inventories gives two rows pointing at the third. Migration
    `inst/migrations/id_n_reference.R`, `dry_run = TRUE` by default,
    **applied 2026-12-02**
  - A trigger refuses chains in both directions (the row named must not
    point elsewhere; a row that others name cannot be given a
    reference), whatever writes the column. It runs as the table owner,
    so that row-level security cannot hide a row from it.
    `check_id_n_reference_migration()` reports the schema and any chain;
    `test_id_n_reference_trigger()` exercises the trigger in a
    transaction it rolls back
  - `update_records(table_type = "individuals")` accepts
    `id_n_reference`, gated on
    [`.has_id_n_reference()`](https://umr-amap.github.io/cafriplotsR/reference/dot-has_id_n_reference.md);
    it is not offered to the import wizard
  - 151 links recorded on 2026-12-03 for the Bouamir and Mbalmayo
    observatories, found by crown position rather than by tag and
    reviewed by hand
  - **Identification is resolved over the tree**
    ([`merge_individuals_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/merge_individuals_taxa.md),
    hence
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    and
    [`query_individual_features()`](https://umr-amap.github.io/cafriplotsR/reference/query_individual_features.md);
    [`.upd_identification()`](https://umr-amap.github.io/cafriplotsR/reference/dot-upd_identification.md)
    in
    [`launch_data_update_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_data_update_app.md)):
    the specimens linked to any row of the tree are ranked together by
    the existing rule (link priority, then most recent determination),
    so a specimen collected on the observatory row governs the plot row
    too. Without a specimen, the most precise `idtax_n` among the rows
    applies to all of them
    ([`.taxon_precision()`](https://umr-amap.github.io/cafriplotsR/reference/dot-taxon_precision.md):
    family \< genus \< species), the reference’s on a tie: an
    observatory row identified to *Morinda* now names a plot row left
    unidentified. Each row’s stored `idtax_n` is unchanged. Extractions
    gain `id_n_group`, the `id_n` of the tree’s reference. Without the
    column, or without the taxa database for the ranking, behaviour is
    as before
  - The update app says when an individual’s name comes from another row
    of its tree, and on which one
  - New `link_same_tree(from_plot, to_plot)`: links the rows of two
    plots that record the same trees, matched on `tag_label` (or
    explicit tag pairs), after whichever import comes second. One-to-one
    matches only; unmatched, ambiguous and conflicting rows are returned
    for review. `dry_run = TRUE` by default
  - New
    [`check_same_tree_links()`](https://umr-amap.github.io/cafriplotsR/reference/check_same_tree_links.md):
    lists the trees to review - specimens at the highest priority that
    disagree, rows identified differently, the same feature measured on
    the same date with different values, two rows of a tree in one plot,
    chains, references the account cannot see. Changes nothing
  - [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    warns when it returns several rows of one tree from plots the plot
    hierarchy does not link, so that they are not summed; `id_n_group`
    names the tree of each row
  - [`safe_delete_individuals()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_individuals.md)
    and
    [`safe_delete_plot()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_plot.md)
    refuse to delete the reference of a tree while other rows point at
    it, as they do for `stem_grouping` and `id_n_previous`; with
    `linked_individuals = "detach"` every row of the tree is cut loose,
    none promoted to reference
  - **Measurements are shared over the tree**
    ([`query_individual_features()`](https://umr-amap.github.io/cafriplotsR/reference/query_individual_features.md),
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md),
    [`get_individual_aggregated_features()`](https://umr-amap.github.io/cafriplotsR/reference/get_individual_aggregated_features.md)):
    new argument `include_same_tree`, `TRUE` by default. In the wide
    format only measurements recorded without a census are shared (leaf
    traits, wood density…); in the long format every measurement is,
    each keeping its own plot, census and date, with `id_n_source`
    naming the row it was recorded on (`NA` for the individual’s own).
    The census pairs format, and the internal computations (stem status,
    observation standardisation, height-diameter table), read an
    individual’s own measurements only. Design:
    `inst/docs/design_note_same_tree_identity.md`

- **A small tree recruited in the 1 ha plot keeps its history, and is no
  longer counted as dead** (`R/stem_graduation.R`,
  `R/census_import_transaction.R`, `R/stem_status_functions.R`,
  `R/growth_census_functions.R`, `R/census_split.R`,
  `R/functions_manip_db.R`) - a stem passing 10 cm gets a new tag and a
  new row in the 1 ha plot; nothing linked the two rows, and the
  small-tree row read as dead

  - `data_individuals.id_n_previous`, on the new row, names the old one.
    Migration `inst/migrations/id_n_previous.R`, `dry_run = TRUE` by
    default, **applied 2026-12-01**
  - New census import column `previous_smalltree_tag`, the tag the
    recruit had in the plot nested in this one. An unresolved, repeated
    or already used tag is an error; another quadrat, another taxon or a
    tree recorded as dead are warnings
  - Multi-stem groups follow: the main stem is the one in the 1 ha plot.
    Rows changed in the nested plot are archived first, and a row the
    account may not change rolls the whole import back
  - New status `"graduated"`, derived by
    [`compute_stem_vital_status()`](https://umr-amap.github.io/cafriplotsR/reference/compute_stem_vital_status.md)
    and never entered by hand. A census that ended before the
    recruitment becomes `"alive"`: the stem was only missed there
  - [`compute_mortality()`](https://umr-amap.github.io/cafriplotsR/reference/compute_mortality.md)
    counts these stems as survivors and adds `N_graduated`;
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    leaves them out of the first or last census, as it does dead stems;
    [`split_census_table()`](https://umr-amap.github.io/cafriplotsR/reference/split_census_table.md)
    no longer expects them
  - [`check_nested_stem_links()`](https://umr-amap.github.io/cafriplotsR/reference/check_nested_stem_links.md)
    reports broken links: groups that dangle, chain or name an unrelated
    plot, and previous rows not in a nested plot
  - The census import also reads `main_stem_parent_tag`, for small stems
    found at a recensus

- **Small stems can be linked to a tree of the plot theirs is nested
  in** (`R/main_stem_parent_link.R`,
  `R/import_individuals_validation.R`,
  `R/import_individuals_with_transactions.R`,
  `R/import_column_mapping.R`) - a small-tree plot (2 \<= D \< 10 cm)
  holds secondary stems of trees whose main stem is tagged in the 1 ha
  plot. `multi_tiges_id` could not say so: it names a tag of the stem’s
  own plot, and both plots number their tags from 1

  - New import column `main_stem_parent_tag`, always read as a tag of
    the **parent** plot. It is not a database column: the import
    resolves it to `stem_grouping`. Offered by
    [`launch_import_wizard()`](https://umr-amap.github.io/cafriplotsR/reference/launch_import_wizard.md)
    where the plot hierarchy exists, and by the individuals template
  - Every stem of a multi-stem group points at the 1 ha stem, not at the
    leader of its small-tree group; a tag naming a secondary stem of the
    1 ha plot leads to its main stem. `stem_grouping` never chains
  - Validation refuses a tag that is absent, used twice, or in a parent
    plot the account cannot read, and groups naming different trees.
    Another quadrat, another accepted taxon, a main stem below 10 cm or
    recorded dead are warnings to review
  - [`process_openforis_small_trees()`](https://umr-amap.github.io/cafriplotsR/reference/process_openforis_small_trees.md)
    fills it from comments reading `Tige principale N` and nothing else,
    and lists the comments that mention a main stem without a readable
    tag
  - Design: `inst/docs/design_note_nested_inventories.md`

- **Select or deselect every backbone-suggested synonymy at once**
  (`R/mod_taxa_add.R`) - in
  [`launch_taxo_backbone_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxo_backbone_app.md),
  step 5 of adding a taxon now has *Select all* / *Deselect all* links
  above the “Synonymies suggested by the backbones” checkboxes, so a
  long list of candidates (e.g. the *Monechma* names sunk into
  *Justicia*) no longer has to be ticked one by one

- **Recruits are identified by the tag written in the field, so `22.10`
  is no longer `22.1`** - field teams tag a recruit off its nearest stem
  (`22.1` … `22.9`, `22.10`, `22.11`), either per parent stem or with a
  plot-wide counter. As numbers `22.10 = 22.1`, so the tenth recruit was
  either merged with the first or dropped as its duplicate: in
  `alpicam001` `22.10` and `22.20` never reached the database, and in
  `dengdeng001` recruits \#10 and \#20 sit under `.1`/`.2` tags. The new
  `data_individuals.tag_label` column (see Infrastructure) carries the
  label; `tag` keeps the numeric value for sorting

  - [`launch_feature_wizard()`](https://umr-amap.github.io/cafriplotsR/reference/launch_feature_wizard.md):
    the census split, recruit insert, measurement and multi-stem steps
    match on `plot + tag_label`, falling back to `tag` for legacy rows.
    The multi-stem “change group tag” field is now text, so a recruit
    such as `22.10` can be a parent
  - [`launch_import_wizard()`](https://umr-amap.github.io/cafriplotsR/reference/launch_import_wizard.md):
    text tags are kept as labels through validation and written to
    `tag_label`; multi-stem parents and the feature linkage are resolved
    on the label
  - [`process_openforis_census()`](https://umr-amap.github.io/cafriplotsR/reference/process_openforis_census.md),
    [`process_openforis_new_plot()`](https://umr-amap.github.io/cafriplotsR/reference/process_openforis_new_plot.md),
    [`process_openforis_small_trees()`](https://umr-amap.github.io/cafriplotsR/reference/process_openforis_small_trees.md):
    the tag columns (`arbre`, `label_recrut`, `tag`) are always read as
    text, whatever readxl would guess. Small-tree quadrats are still
    assigned on the tag’s numeric value
  - CSV uploads keep a column as text when converting it to numbers
    would merge two different values
    ([`.type_convert_keep_labels()`](https://umr-amap.github.io/cafriplotsR/reference/dot-type_convert_keep_labels.md))
  - **A cell stored as a number in Excel has already lost its zero** -
    formatting a column as Text only changes cells typed afterwards. So
    the series that skip `.10` are reported:
    `split_census_table()$lost_tag_zeros` (shown in the census step and
    exported as `09_lost_tag_zeros`), and `lost_tag_zeros` in the output
    of the three OpenForis processors. Each row names the plot, the
    missing suffix and the one-digit tags it may have been read as now
    shows whether pasted names were loaded\*\* (`R/mod_data_input.R`) -
    user feedback: names were pasted and the button left unclicked,
    since nothing on screen changed either way
  - Grey while the text box is empty, pulsing orange once names are
    typed or pasted but not loaded, green with the count (“42 names
    loaded”) once loaded. Editing the list afterwards turns it orange
    again
  - The data summary box now ends with a pointer to the next step: check
    the selected column, then click “Start Matching” in the Auto Match
    tab. Shown for file uploads too

- **[`launch_specimen_import_wizard()`](https://umr-amap.github.io/cafriplotsR/reference/launch_specimen_import_wizard.md)
  no longer imports specimens that are already in the database**
  (`R/specimen_duplicate_check.R`, `R/mod_specimen_import.R`) - the
  `specimens` table has no unique constraint on collector + number +
  suffix, and the wizard appended every row with `dbWriteTable()`. Its
  only duplicate check compared rows of the file with each other, and
  that was a warning that did not stop the import, so a re-uploaded or
  overlapping file silently created duplicate specimens

  - A specimen is identified by `id_colnam` + `colnbr` + `suffix`.
    Numbers are compared as values (`"123"` = `123`), and suffixes
    ignore case and surrounding spaces; an empty suffix equals a missing
    one
  - Step 4 checks each line against the database and against the rest of
    the file. A “Duplicates (not imported)” card, new statuses in the
    preview, and a warning panel list the affected lines by their
    spreadsheet line number with the collector, number and suffix as
    typed and the reason: the existing `id_specimen`(s), or the other
    lines of the file carrying the same specimen. The list can be
    downloaded as CSV
  - Lines already in the database are skipped. Lines repeated within the
    file are **all** skipped, since nothing says which copy is right;
    the user keeps one and uploads again
  - The check is re-run against the database when Import is clicked, and
    refreshed after a successful import, so clicking Import twice does
    not insert the batch twice. If the check cannot run, the import is
    blocked rather than allowed through unchecked

- **[`generate_specimen_labels()`](https://umr-amap.github.io/cafriplotsR/reference/generate_specimen_labels.md)
  can print the collection date, the determination and extra fields such
  as the description** (`R/generate_specimen_labels.R`) - the labels
  showed only number, family, name and locality, so anything else on a
  [`query_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/query_specimens.md)
  row had to be written by hand

  - `include_date = TRUE` appends the collection date to the specimen
    line in parentheses with a lower-case month,
    `IRD plot 2508 (12 mar 2024)`. It reads `cold`/`colm`/`coly`
    (`date_cols`) and drops what is missing: `(nov 2023)`, `(2022)`,
    nothing at all. A day without a month is dropped, and so is an
    out-of-range or non-numeric value
  - `include_determination = TRUE` now builds
    `det. G. Dauby (4 may 2025)` from `detby`/`detd`/`detm`/`dety`
    (`det_cols`). The line used to read a `Determination` column that
    [`query_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/query_specimens.md)
    never returns, so it always came out blank. A `determination_col`
    present in the data still takes precedence, so existing calls keep
    their output
  - `extra_cols` prints one or more columns (e.g. `"description"`) in a
    small font (`size_extra`) below the locality. Long text is
    word-wrapped to `extra_max_lines` lines per column and cropped with
    `...` rather than shrunk. When a label would overflow, extra lines
    are dropped from the bottom, so the specimen number, family and name
    are never pushed off the sticker
  - All three are off by default; a call that sets none of them prints
    the same labels as before

- **The data update app adds a missing measurement to an individual**
  (`R/mod_update_record.R`, `R/update_app_ind_measures.R`) -
  [`launch_data_update_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_data_update_app.md)
  could only edit the measurements an individual already had, so a
  single missing value (a diameter not recorded at one census) needed a
  file and the feature wizard

  - A new section *4b* in the individual section adds one measurement at
    a time: feature (those already measured on the individual first),
    census (the latest preselected), a value input matching the
    feature’s type and allowed range, an optional date and `issue`
  - New values are **staged** - marked *to add*, listed in the preview
    of section 5, and written to `data_traits_measures` by *Apply
    update* in the same transaction as the other edits. A staged value
    can be taken back before applying
  - The row is built as the feature wizard builds it (plot,
    `id_diconame` and `id_specimen` copied from the individual). A value
    is refused when no census is chosen, when the same feature is
    already recorded or staged for that census (edit it in section 4
    instead), or when it lies outside the feature’s allowed range. A
    numeric value lower than at an earlier census is accepted with
    `issue = "value lower than previous census"`
  - Features that describe the tree rather than a census
    (`traitlist.census_link = "never"`, e.g. position) are recorded
    without one; the census picker is disabled for them
  - Removing a stored measurement is not part of this change; use
    [`safe_delete_individual_features()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_individual_features.md)

- **The data update app edits the people of a census**
  (`R/mod_update_record.R`, `R/update_app_subplot_obs.R`) -
  [`launch_data_update_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_data_update_app.md)
  could edit the features of a plot, but not the features that describe
  one of those features: the rows of `data_subplot_feat`, in practice
  the `team_leader` and `additional_people` of a census. No app could
  add one to an existing census; the feature wizard only writes them
  while creating a census

  - A new section *4b* in the plot section lists, for each feature
    record of the plot (censuses first), its observation features with
    people shown by name. People types come first in the type picker,
    then the types already used in `data_subplot_feat`; a checkbox
    offers every type
  - Rows are added and removed, never edited in place - replacing a
    person is removing one and adding the other. Both are **staged**
    like every other edit: marked *to add* / *to remove* in the table,
    listed in the preview of section 5, and written by *Apply update* in
    the same transaction as the rest. A person already recorded for that
    census and type is not added twice
  - A people feature stores the person id in `typevalue`, as the feature
    wizard and
    [`add_subplot_features()`](https://umr-amap.github.io/cafriplotsR/reference/add_subplot_features.md)
    do; `typevalue_char` is left empty

- **`query_plot_features(format = "long", include_subplot_obs_features = TRUE)`
  returns the observation features unpivoted**
  (`R/subsplots_features_function.R`) - the wide format pivots
  `data_subplot_feat` into `obs_*` columns, which cannot be traced back
  to the rows they came from. In long format the rows now come back as
  they are stored, in a new `subplot_obs_features` element: one row per
  record, with `id_subplot_feat`, the subplot and its type and year, the
  feature type, `typevalue` / `typevalue_char` as stored, and `colnam`
  resolved separately for people features. The wide format is unchanged

- **[`safe_delete_subplot_obs_features()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_subplot_obs_features.md)**
  (`R/safe_delete_subplot_obs_features.R`) - deletes rows of
  `data_subplot_feat`, by `id_subplot_feat` or by subplot (optionally
  restricted to some `types`), with the safeguards of the
  `safe_delete_*` family: dry run by default, confirmation unless
  `force = TRUE`, one transaction. Nothing references the table, so
  subplots and plots are never touched. Pairs with the long format
  above: extract, pick the `id_subplot_feat`, delete

- **[`query_plot_authors()`](https://umr-amap.github.io/cafriplotsR/reference/query_plot_authors.md):
  the co-author list of a set of plots** (`R/plot_authors_function.R`) -
  who to invite on a paper drawn from a set of plots was a question the
  package could not answer, so it was answered by hand each time: two
  ad-hoc extractions, one per storage route, joined back to
  `table_colnam` and stacked. The function does that, and says what it
  found

  - Takes the plot filters of
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    under the same names - `plot_name`, `country`, `locality_name`,
    `method`, `feature_filters`, `exact_match`, `interactive` - and
    hands them to the same query builder, so
    `query_plot_authors(plot_name = "mbalmayo010")` selects the plots
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    would. `id_plot` takes already-resolved ids, and `plots` takes a
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    result in any of its shapes. Going through the builder rather than
    through
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    itself skips the individuals, the traits, the taxa connection and
    the output styling, none of which an author list needs
  - People reach a plot by two routes and both are followed.
    **Plot-level features** are rows of `data_liste_sub_plots` whose
    subplot type has `valuetype = 'table_colnam'` -
    `principal_investigator`, `data_manager`, `team_leader`,
    `additional_people`. Selecting on `valuetype` rather than on role
    names means a people type added later is picked up with no code
    change. **Subplot-observation features** are rows of
    `data_subplot_feat` carrying the same types, attached to a subplot
    of the plot; in practice the people of a census, so the census
    number and year come back with them
  - Matching is **exact by default**, unlike
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md):
    an author list is a claim about a named set of plots, so a
    `plot_name` that quietly pulls in the neighbouring plots adds people
    who do not belong on it. `exact_match = FALSE` restores the
    substring matching
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    does
  - `core_sources` decides which routes count towards `authors_core`,
    and defaults to `"plot"` and `"census"` - the plot itself and the
    events that produced its data. Someone recorded as team leader of a
    soil sample holds a core role by a route that does not confer
    authorship; they go to `authors_other` instead, stay in `by_plot`,
    and are named in the console when they are excluded. `NULL` lifts
    the restriction. It is a default rather than something read from the
    database because there is nothing there to read: `subplotype_list`
    says what a subplot type *is*, not whether running one earns a place
    on a paper, and that judgement differs by study
  - Returns `authors_core` (the three roles that normally carry an
    authorship claim, `additional_people` left out), `authors_other`,
    and `by_plot` - the detail behind both, one row per record, which is
    what to save alongside a dataset as authorship metadata.
    `core_roles` and `core_sources` move the line between the first two
  - **`authors_core` and `authors_other` split the people between
    them**: `authors_other` is everyone *not* in `authors_core`, so each
    person is in exactly one table. Someone in `authors_core` does not
    reappear in `authors_other` for a lesser role they also hold.
    [`dplyr::bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
    of the two is the complete list
  - `by_plot$id_sub_plots` feeds straight back into
    [`query_subplots()`](https://umr-amap.github.io/cafriplotsR/reference/query_subplots.md)
    for the raw record. What it points at depends on `source`: the
    census when `source == "census"`, and the people feature row itself
    when `source == "plot"`, a plot-level feature being its own row of
    `data_liste_sub_plots`. It is never `NA`, so the chain needs no
    defensive filtering - though filtering on `source` is how to follow
    only one of the two
  - `by_plot` is one row per record rather than per person x plot x
    role: the same person recorded twice against one plot in one role is
    two rows of `data_liste_sub_plots` with two ids, and both are shown
    rather than collapsed, so a duplicated entry is visible. The author
    tables are one row per person either way
  - Also returns `roles_found`, so it is visible which roles actually
    carry data, and `plots_without_people`, which names the queried
    plots that returned nobody - normally a gap in the metadata rather
    than an empty plot. A person id absent from `table_colnam` is
    dropped with a warning naming the id, not silently
  - People with no `contact` are kept and flagged `has_contact = FALSE`
    rather than dropped, since a missing address is a thing to go and
    find; `require_contact = TRUE` drops them. `subplot_type = "census"`
    ignores people hanging off any other kind of subplot
  - The person id is read from `typevalue` on both routes.
    `typevalue_char` and `id_colnam` are never read: for `table_colnam`
    features the first is empty and the second is populated only on rows
    filled in error

- **`plot_access`: one row per (account, plot), and the thing the
  policies read** (`R/plot_access.R`,
  `inst/migrations/plot_access_table.R`,
  `inst/migrations/plot_access_seed.R`) - access used to live in ~125
  hand-maintained PostgreSQL policies, one per account, each carrying a
  literal list of plot IDs. It could not be queried, joined, or reasoned
  about, and nothing could tell you what an account could see without
  parsing policy expressions

  - The table carries `can_write`, `can_delete`, `can_grant` and
    `origin`, and was seeded from the two things that granted access
    before it: the per-account policies and the creator links. 14,001
    grants, and the two layers agreed plot-for-plot
  - `plot_access_self` restricts every reader to its own rows, so an
    account cannot enumerate who else has access to what
  - [`define_user_policy()`](https://umr-amap.github.io/cafriplotsR/reference/define_user_policy.md)
    mirrors into it on every call, and
    [`deactivate_user()`](https://umr-amap.github.io/cafriplotsR/reference/deactivate_user.md)
    clears it - an account left with rows here would regain everything
    the moment the policies read them
  - [`plot_access_drift()`](https://umr-amap.github.io/cafriplotsR/reference/plot_access_drift.md)
    compares the two records at any time and names the consequence of
    each disagreement

- **[`grant_delete_right()`](https://umr-amap.github.io/cafriplotsR/reference/grant_delete_right.md)
  and
  [`revoke_delete_right()`](https://umr-amap.github.io/cafriplotsR/reference/revoke_delete_right.md)**
  (`R/plot_access.R`) - `DELETE` is now off by default for every
  account, on both layers that have to agree: the table privilege, and
  `plot_access.can_delete`. These two hand it out and take it back one
  account at a time, with `dry_run = TRUE` by default

  - [`plot_access_delete_rights()`](https://umr-amap.github.io/cafriplotsR/reference/plot_access_delete_rights.md)
    reports the two layers side by side, because the failure mode is an
    account holding the table privilege with no `can_delete` row - able
    to delete child rows but no plot

- **[`.db_append_table()`](https://umr-amap.github.io/cafriplotsR/reference/dot-db_append_table.md),
  a drop-in replacement for `dbWriteTable(append = TRUE)`**
  (`R/db_append.R`) - RPostgres implements `dbWriteTable()` and
  `dbAppendTable()` with `COPY ... FROM STDIN`, and **PostgreSQL refuses
  `COPY FROM` outright on any table where row-level security applies to
  the caller** (`HINT: Use INSERT statements instead`). The owner is
  exempt, so this could not have been found by testing as the owner.
  Every write to the seven plot-scope tables now goes through
  parametrised multi-row `INSERT` instead, which is what makes the
  import wizard keep working under the policies above

- **[`.parse_policy_plot_ids()`](https://umr-amap.github.io/cafriplotsR/reference/dot-parse_policy_plot_ids.md)
  reads an existing policy instead of guessing what it grants**
  (`R/plot_access.R`) - the seed had to know which plots each of the
  ~125 policies named, and which commands it covered. Reading the
  privileges granted on the table would have overstated it, since a
  policy can be narrower than the grant

- **Choosing APD or WCVP now asks you to cite them**
  (`R/backbone_core.R`, `R/shiny_app_taxonomic_match.R`,
  `R/mod_results_export.R`, `R/citations_functions.R`) — the name
  standardization app let you report results in the words of an external
  reference without ever saying that the reference is a published work.
  The package did state the citation, once per backbone through `cli` on
  the console, which in a hosted app reaches the server log and nobody
  else. The reminder existed; no user could see it

  - The app prints the citation and a link to the source under the
    **“Names in the output”** menu, in the interface language, as soon
    as a reference other than the internal backbone is picked. It is a
    separate output from the menu itself, so switching reference does
    not rebuild — and reset — the selector
  - The Excel export writes a `citations` sheet beside the names, as the
    traits export already does, so the source travels with the data
    instead of staying in the app. Its columns are `reference`, `code`,
    `publisher`, `version`, `accessed`, `url` and `citation`, in English
    whatever the interface language, so a file opened by a collaborator
    has the same headers everywhere. The names sheet is now called
    `taxonomy` rather than `Sheet1`. A CSV holds one table and cannot
    carry the citation; an RDS gets the sentence as an attribute
  - **[`query_citations()`](https://umr-amap.github.io/cafriplotsR/reference/query_citations.md)
    lists the backbones beside the trait citations**, which is where
    people look for them. Their rows are marked `source = "backbone"`
    and carry no `id_citation`: a backbone is described in the taxa
    database, not in `table_citations`, and no foreign key may point at
    one. The sentence to paste is in `notes`. `keys`, `dataset_names`
    and `pattern` apply to both halves of the result, `pattern` as the
    literal case-insensitive substring `ILIKE` matches rather than a
    regex
  - It never opens a taxa connection of its own. Reading the main
    database must not stop to ask for a second password to add something
    optional, so it uses a connection already open, or says it skipped
    the backbones
  - [`backbone_reference()`](https://umr-amap.github.io/cafriplotsR/reference/backbone_reference.md)
    is the seam the three share: the citation with the parts it was
    built from — publisher, site, version, access date — as a table, for
    anything needing more than the sentence.
    [`backbone_citation()`](https://umr-amap.github.io/cafriplotsR/reference/backbone_citation.md)
    now reads through it instead of repeating the query
  - The version and date cited are those of the import held in the
    database, not today’s, so a run from last year keeps citing what it
    actually used
  - Documented in both `taxonomic-app` vignettes under *Citing the
    reference you chose*, with the APD and WCVP links and the credit to
    **rWCVP** that Kew’s own wording requires

- **The African Plant Database (APD) is available as a third backbone**
  (`R/apd_integration.R`, `inst/migrations/apd_backbone.R`) —
  [`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md),
  [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md),
  [`get_backbone_names()`](https://umr-amap.github.io/cafriplotsR/reference/get_backbone_names.md)
  and the other backbone-aware functions now take `backbone = "apd"`
  beside `"internal"` and `"wcvp"`. APD (Conservatoire et Jardin
  botaniques de Genève) is the reference for African flora, which is
  what this database holds, so it answers for far more of it than a
  world checklist does

  - `import_apd_names(file, con_taxa = , dry_run = FALSE)` reads the CJB
    tab-separated export into `apd_names` and records the import in
    `backbone_import`. The export is **Latin-1**, and the importer
    refuses a file read in the wrong encoding rather than storing
    mojibake: “Aubrév.” garbled as “AubrÃ©v.” is detected and named.
    With no version tag in the export, the file’s modification date
    becomes the version unless one is passed
  - Names, authors and ranks are derived once, at import: the
    rank-marker prefixes of `nom_standard` are stripped, infraspecific
    epithets and their authors are read from the right column for the
    rank (autonyms get the species epithet), and families are
    capitalised. `v_backbone_names_apd` then exposes the same twelve
    columns as the WCVP view, so nothing downstream knows which backbone
    it is reading
  - Imported in production 2026-09-18: 104,117 names, 94,774 taxa with
    an APD name
  - `get_backbone_status("apd", con_taxa)` reports the version and the
    import date, as
    [`get_wcvp_status()`](https://umr-amap.github.io/cafriplotsR/reference/get_wcvp_status.md)
    does for WCVP;
    [`list_backbones()`](https://umr-amap.github.io/cafriplotsR/reference/list_backbones.md)
    lists what a database offers

- **[`backbone_citation()`](https://umr-amap.github.io/cafriplotsR/reference/backbone_citation.md)
  states how to cite the names a query used** (`R/backbone_core.R`,
  `inst/migrations/backbone_citation_metadata.R`) — APD asks to be cited
  with its version and the date its data were obtained, and a name read
  from a backbone is a name borrowed from its publisher. The citation is
  built from the database — publisher and homepage from `backbone_list`,
  version and date from `backbone_import` — so it is the citation of
  *that* database’s names rather than a sentence held in the package

  - `backbone_citation("apd")` returns: *African Plant Database (version
    4.0.0). Conservatoire et Jardin botaniques de la Ville de Genève and
    South African National Biodiversity Institute, Pretoria, accessed
    September 2026, from <http://africanplantdatabase.ch>.*
    `language = "fr"` writes “accès septembre 2026, de”
  - **The wording belongs to the publisher, so it is data.** Kew does
    not ask for the same sentence as Geneva — its README asks for
    *Govaerts R. (ed.) (2026). WCVP: World Checklist of Vascular Plants,
    version 13. Facilitated by the Royal Botanic Gardens, Kew. Published
    on the Internet; <http://sftp.kew.org/pub/data-repositories/WCVP/>
    Retrieved 8 January 2026.* Each backbone’s formula is stored in
    `backbone_list.citation_template` with placeholders (`{version}`,
    `{access}`, `{date}`, `{year}`, `{url}`, and the words `{accessed}`,
    `{from}`, `{retrieved}`, which follow `language`). A placeholder
    with nothing to fill it takes its punctuation with it, so a backbone
    with no version recorded does not get empty brackets. A backbone
    with no formula gets a plain one built from its name, publisher,
    version, date and site
  - WCVP’s formula ends with the rWCVP reference (Brown et al. 2023,
    *New Phytologist* 240: 1355-1365): our copy of WCVP was downloaded
    through that package, and its authors ask to be cited
  - **The access date is the version held in the database, not today.**
    Two people citing the same database a year apart cite the same
    thing, which is what makes a citation checkable. APD versions are
    dates; for a backbone whose version is not a date, such as WCVP, the
    import date is used
  - The first query of a session that reads a backbone prints the
    citation once, through
    [`.validate_backbone()`](https://umr-amap.github.io/cafriplotsR/reference/dot-validate_backbone.md).
    `options(CafriplotsR.backbone_citation = FALSE)` silences it, and a
    citation that cannot be read never warns and never stops a query
  - [`import_apd_names()`](https://umr-amap.github.io/cafriplotsR/reference/import_apd_names.md)
    gained `source_version`, the publisher’s own release number
    (`"4.0.0"`), which the export does not carry and which has to be
    read off the APD site at download time. Without it the file name is
    stored, as before, and is not cited
  - `inst/migrations/backbone_citation_metadata.R` adds
    `backbone_list.homepage` and `backbone_list.citation_template` and
    writes both formulas, the publishers, the sites and the APD version.
    **Until it runs,
    [`backbone_citation()`](https://umr-amap.github.io/cafriplotsR/reference/backbone_citation.md)
    falls back to a plain sentence and APD’s publisher is the short
    form**

- **Backbone links are matched, reviewed and replaced through three
  functions** (`R/backbone_matching.R`, `R/backbone_review.R`) — adding
  a backbone used to mean a one-shot matcher whose output went straight
  into the database. The three steps are now separate, and the middle
  one is a person

  - `match_taxa_to_backbone(backbone, con_taxa)` matches `table_taxa`
    against any backbone’s view. Each distinct **name and author** is
    matched once and joined back on both; a name whose candidates all
    disagree on authors comes back as `match_type = "author_mismatch"`
    instead of being passed to fuzzy matching; authors are compared
    normalised (basionym authors in brackets removed, everything before
    “ex” removed, spaces, dots and case ignored), so “(Klatt) B.L.Rob.”
    and “B.L.Rob.” agree
  - Three rules settle identical-name homonyms without a person: taxa at
    genus rank and above are matched with the author held in `author1`;
    when several identical names remain and exactly one is accepted,
    only that one is kept; when none is accepted, exactly one is a
    synonym and the rest are illegitimate or invalid, only the synonym
    is kept
  - `review_backbone_matches(m, review_file = "wcvp_review.rds")` opens
    a table of every fuzzy, author-mismatch and several-candidate row,
    the differing words highlighted, accepted or rejected from the
    keyboard (A / R / U) or in bulk above a score. Decisions are written
    to the file after each change and reloaded on the next call, so a
    review can be done over several sessions and survives re-matching
  - `replace_backbone_links(m, backbone, con_taxa)` compares the new
    matches with the stored links taxon by taxon — unchanged, changed,
    gained, lost, none — and prints that table before writing anything
    (`dry_run = TRUE` by default). Taxa carrying a verified link are
    left untouched, so reviewed work is never overwritten by a later
    rebuild
  - **Only exact, manual and reviewed links supply names.** A fuzzy or
    author-mismatch link is stored, but it is not preferred until a
    person accepts it, and an unpreferred link contributes no name to
    any query

- **Taxa traits can be imported in long format**
  (`R/mod_trait_column_mapping.R`, `R/mod_trait_validation.R`,
  `R/shiny_app_taxa_traits_import.R`) —
  [`launch_taxa_traits_import()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxa_traits_import.md)
  mapped one column to one trait, so a file holding one row per
  measurement, with a column naming the trait and a column holding the
  value, could not be imported at all. It is the shape a trait database
  exports and the shape `taxa_traits_measures` itself stores

  - Step 2 gained a wide/long choice. In long format the user names the
    trait column and a numeric and/or character value column, then maps
    each distinct trait name found in the file rather than each column,
    with its row count and sample values in view. Two names can point to
    the same trait — `WD` and `wood density` — and are merged; unmapped
    names are dropped
  - The table is then spread into one column per trait, one value per
    row, every other column kept. That is what
    [`add_sp_traits_measures()`](https://umr-amap.github.io/cafriplotsR/reference/add_sp_traits_measures.md)
    already expects, since it drops the empty cells trait by trait, so
    steps 3 to 6 needed no change.
    [`.long_traits_to_wide()`](https://umr-amap.github.io/cafriplotsR/reference/dot-long_traits_to_wide.md)
    is the whole conversion and is tested on its own
  - Numeric traits read the numeric value column and fall back on the
    character one, other traits the reverse, and the fallback is
    resolved within each trait’s own rows — coalescing across all rows
    first is what turns a numeric column into text as soon as one
    categorical trait is present
  - The format is preselected from the column names (`trait` + `value`
    and their usual synonyms, in English and French), and can always be
    overridden
  - A trait mapped to a name that a kept column already uses is refused
    rather than overwriting it, and validation no longer reports spread
    trait columns as mostly missing, which they are by construction

- **The citation has its own step in the taxa traits import**
  (`R/mod_trait_citation.R`, `R/mod_trait_preview_import.R`,
  `R/shiny_app_taxa_traits_import.R`) — measurements are linked to the
  source they come from through `table_citations`, but the picker sat at
  the top of the preview screen, one control away from the import
  button, where a user working through the wizard meets it only once
  everything else is settled

  - Now step 4 of 6, between the metadata mapping and the validation,
    extracted as `mod_trait_citation_ui/server` so another wizard can
    reuse it. It stays optional: an amber note states that the
    measurements will be imported with no link to a source
  - The dropdown is searchable, and the selected entry is shown in full
    — authors, year, title, journal, dataset, DOI, URL — which is what
    tells two similar keys apart. The preview step opens with a one-line
    reminder of the citation that will be written onto every measurement
  - **New citation** still writes to `table_citations` through
    [`add_citation()`](https://umr-amap.github.io/cafriplotsR/reference/add_citation.md)
    there and then, before the import, so the row exists and can be
    reused by later imports
  - The citation is deliberately outside the wizard state cascade below:
    it describes the source of the file, not its columns, so re-mapping
    a column must not discard it

- **A sheet can be chosen when importing a multi-sheet workbook**
  (`R/shiny_app_taxa_traits_import.R`, `R/helpers_xlsx_upload.R`) — the
  taxa traits upload read the first sheet of an `.xlsx` and gave no way
  to reach the others, so a workbook whose data sat on the second sheet
  imported its cover page

  - Wired to
    [`.xlsx_sheet_server()`](https://umr-amap.github.io/cafriplotsR/reference/dot-xlsx_sheet_server.md),
    the selector the feature wizard already uses, rather than a second
    implementation
  - csv columns now keep the names they are written with (`wood density`
    stays `wood density`), as in the other upload screens

- **The authorship columns can be edited from the taxonomic backbone
  app** (`R/mod_taxa_update.R`, `R/updates_tables_functions.R`) —
  [`launch_taxo_backbone_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxo_backbone_app.md)’s
  update form could edit every taxonomic rank but not `author1`,
  `author2` and `author3`, and there was no path to write them at all:
  [`update_dico_name()`](https://umr-amap.github.io/cafriplotsR/reference/update_dico_name.md)
  had no author parameter and its `UPDATE` statement did not list the
  columns. A wrong or missing authority — the `"Wilczekra congolensis"`
  case that surfaced the backbone bug below — could only be repaired
  with hand-written SQL

  - [`update_dico_name()`](https://umr-amap.github.io/cafriplotsR/reference/update_dico_name.md)
    gained `new_author1`, `new_author2` and `new_author3`, wired into
    both the change detection and the statement. An omitted argument
    rewrites its column with the current value, so existing callers are
    unaffected
  - The form gained an **Authors** block, prefilled from the selected
    taxon, and `author1` now appears in the taxon summary. A muted line
    states that `author1` is the authority of the species name and
    `author2` that of the infraspecific name, which is not guessable
    from the labels and is the kind of thing that gets entered wrong
    once and copied forever
  - Clearing a field registers as a change and writes NULL, typed as
    `NA_character_` — a bare `NA` is logical, and binding one to a text
    column is not the same request
  - [`.taxa_update_dico_params()`](https://umr-amap.github.io/cafriplotsR/reference/dot-taxa_update_dico_params.md)
    replaces the block that `.perform_update()` and
    `.perform_cascade_update()` each carried a copy of
  - **The `UPDATE` itself is covered by reading only**, since no
    database credentials were available when it was written. Worth
    exercising on a single taxon before trusting it in production

- **The taxonomic matching app shows the equivalent R code**
  (`R/mod_taxo_match_r_code.R`, `R/taxonomic_matching.R`) — the app
  standardises a name list and hands back a table, and nothing said how
  to do the same run from a script. A user who wanted it reproducible
  had to reverse-engineer the settings from the results

  - A panel driven by the auto-matching output, so the script it shows
    always reflects the settings the run actually used — column, method,
    similarity threshold, author handling, WCVP
  - [`standardize_taxonomic_batch()`](https://umr-amap.github.io/cafriplotsR/reference/standardize_taxonomic_batch.md)
    was brought to parity with
    [`match_taxonomic_names()`](https://umr-amap.github.io/cafriplotsR/reference/match_taxonomic_names.md)
    so the script it prints is runnable: it gained the `backbone`
    argument and the `corrected_name` column, and `"hierarchical"` is
    documented as the alias of `"auto"` that it always was

- **A preview step between column selection and matching**
  (`R/mod_name_preview.R`, `R/taxonomic_matching.R`) — the run was the
  first thing that told you whether the right column had been picked,
  and on a few thousand names that is a slow way to find out

  - Unique names, row count, a breakdown by detected rank, and a table
    of the distinct names with their occurrences and the normalised form
    actually searched, most frequent first. What the matcher will see,
    before it sees it
  - Warns about rows carrying no name, and about every entry reading as
    a bare genus — both signatures of a column that is not the one
    intended
  - [`clean_taxonomic_name()`](https://umr-amap.github.io/cafriplotsR/reference/clean_taxonomic_name.md)
    was vectorised to build it. No caller had ever passed a single name,
    so the per-name loop was pure overhead: 1,091 names 1.05s → 0.38s,
    5,000 names 4.78s → 1.77s, which also speeds up the batch matching
    stages

- **Author names are used when matching, as evidence rather than as a
  requirement** (`R/taxonomic_matching.R`) —
  [`parse_taxonomic_name()`](https://umr-amap.github.io/cafriplotsR/reference/parse_taxonomic_name.md)
  now splits authorship out of the name, so the genus and epithet can
  match exactly while the author varies, which is by far the common case
  in field data

  - The app’s batch exact pre-pass ignored `include_authors`, so every
    name written `Genus species Author` skipped it and paid for the slow
    per-name path. A batch stage keyed on the author-carrying name was
    added, alongside stages that match on the author-stripped name
  - Fuzzy and genus-constrained scoring no longer concatenate the author
    into both sides of the comparison. The name is scored alone and the
    author only breaks ties, on the R and SQL sides alike. A differently
    abbreviated author used to sink a correct match below the 0.6
    default — `"Gilbertodendron dewevrei (Wildeman) Leonard"` scored
    0.466 against `"Gilbertiodendron dewevrei (De Wild.) J.Leonard"`,
    and now scores 0.800
  - The name alone gates the match. Authorship can raise a candidate
    above its rivals; it can never be the reason one is accepted

- **Plots can be linked to a parent plot from the data update app**
  (`R/update_app_plot_link.R`, `R/mod_update_record.R`,
  `R/update_app_resolver.R`, `R/shiny_app_data_update.R`) —
  `inst/migrations/plot_hierarchy.R` added
  `data_liste_plots.id_parent_plot` and `parent_relation`, and until now
  the only way to set them was at import. An established plot that
  turned out to sit inside another could not be linked without raw SQL

  - [`launch_data_update_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_data_update_app.md)’s
    plot section gained **“3b. Parent plot”**: the ancestor chain the
    plot sits in, the plots sitting inside it, a searchable picker of
    candidate parents, the relation, and a detach link. Hidden entirely
    on a database where the migration has not run
  - **The pair is written in one `UPDATE`, and could not have been
    written any other way.** `chk_plot_parent_relation_paired` refuses a
    row holding a parent without a relation or the reverse, while
    `execute_direct_updates_single()` writes one column per statement —
    so attaching a parent through the ordinary path fails on the first
    statement, before the relation it needs exists.
    [`.upd_apply_plot_link()`](https://umr-amap.github.io/cafriplotsR/reference/dot-upd_apply_plot_link.md)
    moves both at once, inside the same transaction and after the same
    `followup_updates_liste_plots` backup as any other write
  - **This also fixes a live bug.**
    `get_table_columns("data_liste_plots")` lists `parent_relation` once
    the migration has run, so the app was already rendering it as a
    free-text box, alone, with no parent field beside it — a constraint
    violation for anyone who typed in it. Both columns are now in the
    plot entity’s `exclude` list and are unreachable from the generic
    form
  - **A loop cannot be built from the app.** `chk_plot_not_own_parent`
    stops A → A; nothing in the schema stops A → B → A, so the candidate
    list excludes the plot and its whole subtree, and
    [`.upd_validate_plot_link()`](https://umr-amap.github.io/cafriplotsR/reference/dot-upd_validate_plot_link.md)
    re-checks against the stored hierarchy before writing. The one
    exception is deliberate: a plot’s *current* parent stays selectable
    even where a stored cycle would have excluded it, because a blank
    select reads as “no parent” and would offer to detach a link nobody
    touched
  - The relation labels say what each value does to arithmetic rather
    than repeating the stored value — `nested_subsample` overlaps the
    parent (never sum), `block_member` tiles it (summing is correct).
    That is the only thing that makes the choice decidable, and picking
    wrong silently corrupts every aggregation over the pair. 23 strings
    added to `inst/translations/translation.json`
  - A link is stored on the child, so it is edited by loading the child.
    Children are listed read-only, pointing at
    [`safe_delete_plot()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_plot.md)
    for the delete case

- **`query_plots(extract_plot_links = TRUE)` reports the plots linked to
  the ones queried** (`R/plot_links_query.R`, `R/functions_manip_db.R`,
  `R/output_styles_helpers.R`) — an extraction could return a plot and
  the plot nested inside it with nothing saying the two describe the
  same ground

  - The metadata table gains `parent_plot_name`, `parent_relation` and
    `n_child_plots`. Every built-in style but `full` lists its
    `metadata_columns` explicitly, so these are carried through a new
    `extra_metadata_columns` path in `.apply_output_style()` — an
    explicit request outranks a style’s default tidying
  - A `plot_links` table is added, one row per link touching a queried
    plot in both directions: `plot_id`, `plot_name`, `role` (`"parent"`
    or `"child"`), `linked_plot_id`, `linked_plot_name`,
    `parent_relation`, and `linked_in_query`. Feed `linked_plot_id` back
    to `id_plot` to extract the linked plots themselves. Passed through
    the style layer like `data_sources` and `plot_sources`, so no style
    drops it
  - **The double-counting warning is not gated on the argument.** A
    parent and its child in one result overlap on the ground under
    either relation, so any total across those rows counts the same
    stems twice and nothing in the numbers reveals it. It costs one
    indexed query per call, is silent when there is nothing to say, and
    returns without querying at all on an unmigrated database
  - `parent_relation` is read off the child row in both directions of
    the walk, because that is where it is stored and what it describes

- **[`check_plot_hierarchy_consistency()`](https://umr-amap.github.io/cafriplotsR/reference/check_plot_hierarchy_consistency.md)**
  (`R/plot_hierarchy_consistency.R`) — the plot counterpart of
  [`check_hierarchy_consistency()`](https://umr-amap.github.io/cafriplotsR/reference/check_hierarchy_consistency.md),
  and the check no CHECK constraint can perform.
  `chk_plot_not_own_parent` sees one row; nothing in the schema sees a
  chain, so A → B → A is legal

  - Six checks: cycles (a recursive CTE carrying the visited path,
    stopping expansion on the row that closes the loop), self-parent,
    dangling parent, a relation without a parent, a parent without a
    relation, and a relation outside the vocabulary. Reports the shape
    of a clean hierarchy too, and warns when a chain runs deeper than
    two levels
  - `fix = TRUE` repairs only the three issues with one possible outcome
    — self-parent, dangling parent, relation-without-parent — each
    clearing **both** columns where a link dies, in one transaction,
    then re-runs the check so the caller sees the state that actually
    exists
  - **A parent with no relation is reported and never repaired.**
    Whether a child tiles its parent or overlaps it is not recoverable
    from the data, and a guess corrupts every aggregation over the pair.
    Cycles and unknown vocabulary are likewise reported, not guessed
  - Returns `invisible(NULL)` on a clean hierarchy and on a database
    where the migration has not run

- **`safe_delete_plot(child_plots =)` no longer leaves a parent delete
  to fail on a constraint** (`R/safe_delete_plot.R`) — the function
  enumerated individuals, measurements, subplots and specimen links
  without ever counting the plots pointing at the one being deleted.
  `ON DELETE SET NULL` on `id_parent_plot` is a poor backstop: it nulls
  the parent and leaves `parent_relation` behind, which
  `chk_plot_parent_relation_paired` then rejects, so the delete aborted
  with an opaque constraint error instead of saying a child existed

  - `"stop"` (default) refuses and names the children; `"detach"` keeps
    them with both columns cleared; `"delete"` walks the subtree and
    widens the deletion set before the dry run and the confirmation
    prompt, so both show what will actually go
  - All three share one mechanism: a blanket detach of every child of a
    batch immediately before the plots go. That satisfies the paired
    constraint, and it removes any requirement to order children before
    parents — fixing a latent bug where passing a parent and its child
    in one call would have aborted
  - Counts land in `summary$counts$child_plots` /
    `$child_plots_outside`, detachments in
    `summary$detached$child_plots`. The whole path is gated on
    `delete_plot` and on the migration having run

- **Plots can now carry a data-source citation, the same way taxon-level
  trait measurements already do** (`R/citations_functions.R`,
  `R/plot_query_builder.R`, `R/functions_manip_db.R`,
  `R/output_styles_helpers.R`, `inst/migrations/add_plot_citations.R`) —
  `taxa_traits_measures.id_citation` (added by `add_citations_table.R`)
  records which dataset a trait measurement came from and
  `query_taxa_traits(include_citation = TRUE)` /
  [`build_data_sources_table()`](https://umr-amap.github.io/cafriplotsR/reference/build_data_sources_table.md)
  surface it; `data_liste_plots` had no equivalent, so a plot’s
  inventory data could not be traced to a source dataset/study

  - `data_liste_plots.id_citation` is a new FK to the existing
    `table_citations` lookup — no second table, since a citation
    describes a compiled dataset whether it contributed trait
    measurements or plot inventory data. Migration
    `inst/migrations/add_plot_citations.R`, `dry_run = TRUE` by default.
    **Applied 2026-09-04**
  - [`export_plots_for_citation_backfill()`](https://umr-amap.github.io/cafriplotsR/reference/export_plots_for_citation_backfill.md)
    /
    [`apply_plot_citation_backfill()`](https://umr-amap.github.io/cafriplotsR/reference/apply_plot_citation_backfill.md)
    mirror
    [`export_taxa_traits_for_citation_backfill()`](https://umr-amap.github.io/cafriplotsR/reference/export_taxa_traits_for_citation_backfill.md)
    /
    [`apply_citation_backfill()`](https://umr-amap.github.io/cafriplotsR/reference/apply_citation_backfill.md),
    keyed on `id_liste_plots` instead of `id_trait_measures`, for
    linking many plots at once
  - `get_table_columns("data_liste_plots")` now lists `id_citation`, so
    `update_records(data.frame(id_liste_plots = ..., id_citation = ...), table_type = "plots")`
    also works for a single plot or a handful - the same pattern
    `taxa_traits_measures` already used for its `id_citation`. Like
    `country`/`method`, the id is supplied directly rather than through
    a friendly-name lookup; find it first with
    [`query_citations()`](https://umr-amap.github.io/cafriplotsR/reference/query_citations.md)
  - [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    joins `citation_key`, `citation_authors`, `citation_year`,
    `citation_title`, `citation_journal`, `citation_doi` and
    `citation_dataset_name` onto every plot (same join idiom as the
    existing `country`/`method` lookups, so it is silently a no-op until
    the migration runs), and adds a `plot_sources` element built by
    [`build_plot_data_sources_table()`](https://umr-amap.github.io/cafriplotsR/reference/build_plot_data_sources_table.md)
    — a citations × country pivot, the plot-level counterpart of the
    `data_sources` pivot already returned when
    `extract_individuals = TRUE` and `extract_traits = TRUE` resolve
    taxon-level trait citations
  - The join is built once from the one-row-per-plot snapshot taken
    before `extract_individuals` replaces the result with
    individual-level rows, so `plot_sources` reflects every queried plot
    regardless of `extract_individuals`
  - `launch_query_plots()` surfaces `plot_sources` too: a new **“Plot
    Data Sources”** tab appears on the Results page alongside the
    existing trait “Data Sources” tab, listing citation counts per
    country. Unlike the trait tab, it is populated as soon as plot
    metadata is queried, since it does not depend on individual
    extraction.
    [`mod_citation_panel_server()`](https://umr-amap.github.io/cafriplotsR/reference/mod_citation_panel_server.md)
    (`R/mod_citation_panel.R`), previously trait-specific, gained
    `count_col` and `context` arguments so the same module backs both
    tabs with the right wording and totals

- **Specimen links can attach to a plot, not only to an individual**
  (`R/specimen_linking_functions.R`,
  `inst/migrations/reference_plot_linktype.R`) — `data_link_specimens`
  has always carried an `id_liste_plots` column beside `id_n`, and no
  package code ever wrote or read it. 74 rows used it, written directly
  to the table on 2026-01-06: `id_n` NULL, `id_liste_plots` set, and the
  free-text `type` reading `reference_plot`. They record a specimen
  collected somewhere inside a plot where the tree is unknown. Every
  consumer reached a plot the long way round, through `id_n` →
  `data_individuals.id_table_liste_plots_n`, so a specimen linked only
  to a plot looked unlinked

  - **`linktypelist.scope`** — `'individual'` or `'plot'`, saying which
    of `id_n` and `id_liste_plots` a link type fills. Every pre-existing
    type is `'individual'`, which is what they are. `reference_plot` is
    seeded at priority 10, scope `'plot'`
  - **Priority 10 is deliberately below `referenced_individual` (50).**
    Priority orders the specimen that governs an individual’s
    determination
    (`idtax_individual_f = coalesce(idtax_specimen_f, idtax_f)`), and
    every one of those sorts filters on `id_n`, which a plot link has
    not got — so the value is inert there. It is not inert in
    `mod_link_preview.R`, which preselects the highest-priority type: a
    plot-level type must never become the default for pairing a specimen
    with a tree
  - [`get_linktypes()`](https://umr-amap.github.io/cafriplotsR/reference/get_linktypes.md)
    gains a `scope` argument and reconstructs the column when the
    migration has not run, so the package works against either schema.
    Both linking Shiny modules now ask for individual-level types only
  - [`.add_link_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/dot-add_link_specimens.md)
    validates each link against its type’s scope instead of demanding an
    `id_n` from every one: NAs are dropped before
    [`setdiff()`](https://generics.r-lib.org/reference/setops.html)
    (which previously reported the `NA` itself as a missing individual
    ID and aborted), plot IDs are checked against `data_liste_plots`,
    and the free-text `type` is written alongside `id_linktype` so the
    two cannot drift
  - **The duplicate key gained `id_liste_plots`.** dplyr matches `NA` to
    `NA` by default, so with the old three-column key two plot links to
    *different* plots collapsed into one
  - **[`safe_delete_plot()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_plot.md)
    and the new `fk_id_liste_plots` must move together.** The existing
    sweep deletes specimen links by `id_n` only, which never reaches a
    plot-level link; under the foreign key those links would block the
    plot deletion. A new step 5.0b clears them
  - Migration `inst/migrations/reference_plot_linktype.R`,
    `dry_run = TRUE` by default. **Applied 2026-09-01.** The foreign-key
    phase refuses while orphan plot references exist rather than letting
    `ALTER TABLE` fail; none were found

- **The login screen can introduce the app it belongs to**
  (`R/mod_database_login.R`, `R/shiny_app_taxonomic_match.R`) — all ten
  apps share one login module, whose header reads *“Connect to the
  CafriplotsR database to access forest plot data.”* For an app launched
  from an R console that is harmless: the user typed the launch call and
  knows what they asked for. For an app reachable by URL it is the
  landing page, and the only thing a first-time visitor reads — so the
  hosted taxonomic matching app at
  <https://cafri-taxomatch.lab.sspcloud.fr> introduced itself as a plot
  database, while its own title, subtitle and *About this app* panel sat
  inside the authenticated panel, invisible until the visitor had
  already decided to connect

  - [`mod_database_login_server()`](https://umr-amap.github.io/cafriplotsR/reference/mod_database_login_server.md)
    gains `intro`, defaulting to `NULL`, which keeps the generic header.
    Given a list of `title` and `body`, it renders those in its place
  - Both are **English translation keys, not final text**, and go
    through the module’s own translator, so the intro follows the
    language toggle like the rest of the screen
  - Server-side only, unlike `allow_public` and `allow_offline`: the
    header is a `uiOutput` placeholder, so
    [`mod_database_login_ui()`](https://umr-amap.github.io/cafriplotsR/reference/mod_database_login_ui.md)
    needs no matching argument and the other nine apps are untouched

- **`query_plots(feature_filters = ...)` filters plots on their
  features** (`R/plot_feature_filters.R`, `R/functions_manip_db.R`) — a
  plot carries three kinds of value stored three different ways, and the
  query function could filter on only two of them. Flat columns
  (`plot_name`, `locality_name`) and lookup ids (`country` →
  `id_country`, `method` → `id_method`) were filterable; features were
  not, although they are what the extracted table shows under names like
  `data_provider` and `principal_investigator`

  - A feature is not a column of `data_liste_plots` but a row of
    `data_liste_sub_plots` typed by `subplotype_list`, so it is matched
    with a subquery rather than a `WHERE` clause on the plots table:
    `query_plots(feature_filters = list(data_provider = "IRD", principal_investigator = c("Dauby", "Sonke")))`
  - **Values of one feature are combined with OR, different features
    with AND.** A plot must satisfy every named feature but may do so
    through different subplot records, which is the only reading that
    makes sense when each feature is a separate row
  - **Only features whose value reads as text can be used** —
    `character` features, held in `typevalue_char`, and lookup features
    such as the `table_colnam` people features, whose value is an
    `id_table_colnam` held in `typevalue` and whose names are resolved
    for you. A numeric feature (`census`, `ddlat`) is refused with an
    error naming its valuetype, rather than being matched as a string
    and returning nothing
  - Matching follows the existing `exact_match` argument: substring by
    default, equality when `TRUE`, exactly as `plot_name` and
    `locality_name` already behave
  - **Explicit ids narrow rather than override.** When
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    is given `id_plot` (or `id_individual`, `id_tax`, `id_specimen`) it
    never builds a filter query, so the feature filter would have been
    silently dropped. It is applied to the fetched ids instead, and
    reports how many plots it removed
  - `PlotFilterBuilder` gains `filter_features()`; `R6` is now declared
    in `Imports`, which it was not despite four
    [`R6::R6Class()`](https://r6.r-lib.org/reference/R6Class.html) calls
  - 37 assertions in
    `tests/testthat/test-query-plots-feature-filters.R`, run against an
    in-memory SQLite database of the same shape, covering the generated
    SQL, the plots actually selected, and every validation error
  - **[`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md)
    exposes this under Advanced Filters** (`R/mod_plot_filters.R`) — a
    feature filter cannot be a fixed input the way country and method
    are, since the user picks a feature before there are any values to
    offer. Each filter is therefore a row of its own: a feature dropdown
    built from
    [`plot_feature_filters()`](https://umr-amap.github.io/cafriplotsR/reference/plot_feature_filters.md),
    then a multi-select of that feature’s values, loaded on demand with
    [`plot_feature_values()`](https://umr-amap.github.io/cafriplotsR/reference/plot_feature_values.md)
    and cached per feature. Typing a value that is not in the list is
    allowed, and is matched as a substring
    - Rows can be added and removed freely. Two rows naming the same
      feature are merged into one filter holding both sets of values,
      because
      [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
      refuses a repeated name and the user plainly meant “either of
      these”; a row left empty is ignored rather than turned into a
      filter that matches nothing
    - The panel is a `renderUI`, rebuilt whenever a row is added or the
      language is changed, so each row’s state is held outside its
      inputs and restored on rebuild — otherwise switching language
      silently emptied every filter the user had set
    - The generated R code carries `feature_filters = list(...)` rather
      than the plot ids it resolves to, so the script the user copies
      out of the app is the same query they built, and runs on its own
    - Failing to read the feature list costs only the feature section,
      not the rest of the filters
    - Eight EN/FR pairs added to `inst/translations/translation.json`,
      and the shared `"Feature"` entry — which had `fr` set to
      `"Feature"` — is now translated. 24 assertions in
      `tests/testthat/test-app-feature-filters.R`, including that a row
      survives a panel rebuild and that the generated code parses

- **[`plot_feature_filters()`](https://umr-amap.github.io/cafriplotsR/reference/plot_feature_filters.md)
  and
  [`plot_feature_values()`](https://umr-amap.github.io/cafriplotsR/reference/plot_feature_values.md)**
  (`R/plot_feature_filters.R`) — two helpers for finding out what can be
  filtered before filtering on it.
  [`plot_feature_filters()`](https://umr-amap.github.io/cafriplotsR/reference/plot_feature_filters.md)
  lists the features accepted by `feature_filters`, with their
  valuetype, category and description;
  [`plot_feature_values()`](https://umr-amap.github.io/cafriplotsR/reference/plot_feature_values.md)
  returns the distinct values one feature actually holds, with the
  number of plots carrying each, resolving `table_colnam` ids to
  readable names.
  [`subplot_list()`](https://umr-amap.github.io/cafriplotsR/reference/subplot_list.md)
  remains the way to see every feature type, filterable or not

- **Public login is now opt-in per app** (`R/mod_database_login.R`) —
  the “Connect as public user” button sat in the shared login UI, so all
  ten apps offered it, including the import wizards, the record editor
  and the specimen apps, where a read-only account cannot carry a single
  workflow to the end

  - [`mod_database_login_ui()`](https://umr-amap.github.io/cafriplotsR/reference/mod_database_login_ui.md)
    and
    [`mod_database_login_server()`](https://umr-amap.github.io/cafriplotsR/reference/mod_database_login_server.md)
    gain `allow_public`, defaulting to `FALSE`. The separator, the
    button and the read-only notice are built only when it is `TRUE`,
    and the `connect_public` observer is guarded with
    `req(isTRUE(allow_public))`, so the public connection cannot be
    driven from a crafted client either
  - Three apps opt in:
    [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md),
    [`launch_taxo_backbone_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxo_backbone_app.md)
    — which already hid its editing controls from public users through
    `is_public` — and
    [`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md),
    where the row-level security policies decide what a public user
    actually sees
  - The seven apps that write to the database now show the credentials
    form alone

- **Offline mode is now opt-in per app** (`R/mod_database_login.R`) —
  the “Use offline (cached backbone)” button sat in the shared login UI
  beside the public one, so any app showed it as soon as a cache existed
  on disk, although only
  [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
  does anything with the result

  - Offline mode leaves the session authenticated with `pool_main` and
    `pool_taxa` set to `NULL`. In the nine other apps that means an app
    with no connection and nothing to query, import or correct — the
    button led straight into a dead end
  - [`mod_database_login_ui()`](https://umr-amap.github.io/cafriplotsR/reference/mod_database_login_ui.md)
    and
    [`mod_database_login_server()`](https://umr-amap.github.io/cafriplotsR/reference/mod_database_login_server.md)
    gain `allow_offline`, defaulting to `FALSE`; the button and its
    notice are built only when it is `TRUE` *and* a cache exists, and
    the `connect_offline` observer is guarded as well
  - [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
    is the only app that opts in, and it already hides the traits
    enrichment tab in that mode
  - `vignettes/apps-overview.Rmd` and `-fr.Rmd` document what offline
    mode gives (auto matching, fuzzy suggestions, manual review), what
    it does not (traits enrichment, which has no local substitute), the
    prerequisite that the cache is only written by an *online* run of
    the matching app, and that no other app offers it
  - 10 assertions in `tests/testthat/test-login-gating.R`, including a
    source scan asserting no second app opts in

- **[`launch_data_update_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_data_update_app.md)**
  — new Shiny app (`R/shiny_app_data_update.R`) for correcting plot
  metadata and individual data one record at a time.
  [`update_records()`](https://umr-amap.github.io/cafriplotsR/reference/update_records.md)
  can already do this, but it expects the caller to know which table a
  value lives in, which is the part that is not obvious

  - **Two sections.** *Plot metadata* loads a plot, edits the columns of
    `data_liste_plots` (with `method` and `country` as dropdowns rather
    than foreign keys), and edits its features. *Individual data* finds
    an individual by plot and tag or by `id_n`, edits
    `data_individuals`, changes the identification through the embedded
    `mod_taxa_search` picker, and edits its trait measurements
  - **Aggregated columns are resolved, never written.** Many columns of
    an extracted table are not columns of the record: plot features are
    rows of `data_liste_sub_plots`, individual features are rows of
    `data_traits_measures`, and one extracted column can be the
    aggregate of several such rows — which is why
    `detect_feature_changes()` refuses them. The app shows the aggregate
    read-only and offers the underlying records as the editable inputs,
    each labelled with its own id and its census or subplot context
  - **Each feature is described the way its own extraction summarises
    it**, not with one blanket rule. A plot’s `census` feature is not a
    value at all — it becomes `n_census`, `first_census`, `last_census`
    and `date_census_N` — so reporting the mean of censuses 1 and 2 as
    `1.5` was nonsense. An individual trait measured at several censuses
    is kept per census by
    [`aggregate_numeric_features_dt()`](https://umr-amap.github.io/cafriplotsR/reference/aggregate_numeric_features_dt.md),
    and is shown as `census_1: 12.5 | census_2: 13.1`. Numeric plot
    features are averaged, text and `table_*` features are joined, and a
    feature
    [`aggregate_plot_features()`](https://umr-amap.github.io/cafriplotsR/reference/aggregate_plot_features.md)
    does not pick up at all is named as such rather than given an
    invented value
  - **The whole record, on demand.** “Current stored values” showed a
    hand-picked set of columns; it now shows the record as
    `output_style = "full"` returns it, features included, in a `DT`
    table. It is a full extraction, so it runs only when asked for — and
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    is console-oriented, printing progress and returning widgets that
    RStudio would render into the pane the app is running in, so the
    call is made with the viewer disabled and its output captured
  - **An identification is not just `idtax_n`.** The panel used to show
    the stored `idtax_n` and its original name, which is not what an
    extraction reports:
    [`merge_individuals_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/merge_individuals_taxa.md)
    resolves synonymy (`idtax_f`), then lets a linked specimen’s
    determination override it (`idtax_specimen_f`), and
    `idtax_individual_f` is what extracted tables carry. The app now
    shows all four steps, says which one governs, and warns plainly when
    a specimen governs — editing `idtax_n` there changes nothing an
    extraction will show, and the specimen is the thing to correct, in
    [`launch_specimen_identification_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_specimen_identification_app.md)
  - **Reference features are edited by name.** A `table_colnam` feature
    is a numeric feature holding an `id_table_colnam`, stored in
    `typevalue`; the app resolves it to the collector’s name for
    display, offers a dropdown of names, and writes the id back to
    `typevalue` only. `typevalue_char` is never used for these, and
    neither is `data_liste_sub_plots.id_colnam` — it is populated on a
    negligible number of rows and only in error (`typevalue` is set on
    100% of them: additional_people 3095/3095, data_manager 858/858,
    principal_investigator 1088/1088, team_leader 2169/2169)
  - **The flat-column form is an allow-list, not the schema.**
    `data_individuals` and `data_liste_plots` both carry deprecated
    columns (`dbh`, `code_individu`, `sous_plot_name`) that nothing
    writes any more; offering them would invite corrections that change
    no behaviour, and editing `dbh` would silently disagree with the
    `stem_diameter` measurements in `data_traits_measures`.
    [`.upd_direct_fields()`](https://umr-amap.github.io/cafriplotsR/reference/dot-upd_direct_fields.md)
    intersects `get_table_columns()` with the live schema instead, and
    reports what it omitted rather than hiding it silently
  - **Writes reuse the existing machinery.**
    [`detect_direct_changes()`](https://umr-amap.github.io/cafriplotsR/reference/detect_direct_changes.md)
    and `execute_direct_updates()` re-read stored values immediately
    before writing, write only genuine differences, and back records up
    to their follow-up table where one exists. Flat columns and features
    go in one transaction, so a failure cannot leave a record
    half-updated
  - Manual editing of existing records only — adding and deleting
    measurements remain the job of
    [`launch_feature_wizard()`](https://umr-amap.github.io/cafriplotsR/reference/launch_feature_wizard.md)
    and the `safe_delete_*` functions
  - New backend in `R/update_app_resolver.R`, one module in
    `R/mod_update_record.R` serving both sections, 121 assertions in
    `tests/testthat/test-update-app-resolver.R`, and the EN/FR pairs it
    needs in `inst/translations/translation.json`. The read-only column
    notice (“N columns of `data_liste_plots` cannot be edited here”) was
    dropped: the form is an allow-list of what *can* be corrected, and
    counting the rest told the user nothing they could act on

- **Feature Wizard, Add Plot Features — what the selected plots already
  hold is now on screen** (`R/mod_feat_step3_plot_features.R`) — step 3
  let a user pick a feature type and type a value with no view of what
  the plot already carries. That is how a plot ends up with two
  principal investigators, or with the same value recorded twice for the
  same year

  - A panel at the top of the step lists every feature the selected
    plots already have, one row per plot and feature, with what an
    extraction would show for it and how many records back it. A
    checkbox narrows the list to the feature types being added. In *New
    Census* mode the same panel is where the plot’s existing censuses
    appear, as `n_census = 2 (2015-03, 2021-06)`
  - Under each feature’s input, a line naming the plots that already
    have a value for that very feature — amber, because a second record
    turns the extracted value into an aggregate that
    [`launch_data_update_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_data_update_app.md)
    can then only edit record by record
  - Step 5 warns about the same thing at validation time, per row and
    column: a record for the same year is named as such, otherwise the
    warning says how many records the plot already carries. Reported as
    warnings rather than through the “drop these rows” checkbox — one
    row of an `add_features` import is a plot carrying several feature
    columns, and dropping the row would discard the columns that were
    fine. Nothing is blocked; a second record is sometimes exactly what
    is wanted
  - The overview is the update app’s, not a second implementation of it.
    [`.upd_plot_feature_records()`](https://umr-amap.github.io/cafriplotsR/reference/dot-upd_plot_feature_records.md)
    now takes several plot ids and annotates each plot separately — a
    feature backed by one record in each of three plots is an aggregate
    in none of them — and the wording of the extraction rules and the
    table itself moved to `R/feature_overview.R`, taking a resolved
    translator so a non-Shiny caller can use them. 15 assertions in
    `tests/testthat/test-feature-overview.R`, 11 EN/FR pairs added to
    `inst/translations/translation.json`

- **Feature Wizard, Validation — the measurements the database already
  holds can be dropped from the import**
  (`R/mod_feat_step5_validation.R`) — validation has long reported *“N
  measurement(s) already exist in the database for the same individual,
  trait and census”*, but the only way to act on it was to go back and
  edit the file. A checkbox now offers to remove exactly those rows

  - **Unticked by default, and nothing is removed unless it is ticked.**
    Recording a second measurement of the same individual, feature and
    census is sometimes intentional, so the duplicate report stays a
    warning rather than becoming a rule
  - The rows are recorded as row numbers rather than counted, so they
    can be dropped precisely, and each is named in the preview’s `issue`
    column (“already recorded in the database for this census”) — the
    count can be traced back to the individuals it came from
  - Ticking the box updates the row count, the preview table and the
    “Issues by Trait” summary together, and the filtered data is what
    step 6 imports
  - Dropping every row fails validation instead of running an import of
    nothing and reporting success
  - Three EN/FR pairs added to `inst/translations/translation.json`

- **[`split_census_table()`](https://umr-amap.github.io/cafriplotsR/reference/split_census_table.md)**
  — new exported function (`R/census_split.R`) that classifies a flat
  census table against the individuals already recorded for the selected
  plots, removing the need to hand-split field data into recruits and
  remeasures before importing. Which stems are already in the database
  is something only the database knows, so splitting by hand is
  guesswork

  - Each row is labelled `remeasure` (existing stem, `id_n` attached),
    `recruit` (new individual), `review` or `invalid`, and every
    original column and row is preserved
  - **Typo guard**: an unknown tag within one edit of an existing tag —
    or one adjacent-character swap away from it — is held as `review`
    rather than becoming a new individual, since creating a duplicate
    tree from a mistyped tag is silent and hard to undo.
    `assume_new_block = TRUE` exempts numeric tags that continue the
    plot’s numbering, without which nearly every genuine recruit would
    be flagged
  - Also reports taxon drift on remeasured stems, recorded stems with no
    row in the table (excluding those already recorded dead), repeated
    plot + tag combinations, and per-plot counts
  - Pure when `existing` is supplied — no connection needed.
    [`.fetch_plot_individuals()`](https://umr-amap.github.io/cafriplotsR/reference/dot-fetch_plot_individuals.md)
    is the thin database layer, reaching `plot_name` through
    `data_liste_plots` (`data_individuals` has no such column)

- **Feature Wizard — “Import a Full Census” mode**
  (`R/mod_feat_step3_census_import.R`, `R/census_import_transaction.R`)
  — a new operation mode that takes the single flat table a field team
  actually produces and does the whole campaign in one pass, replacing
  the previous sequence of New Census → hand-split → Import Wizard → Add
  Measurements → Define Multi-Stems

  - Step 3 uploads one file, creates or reuses the census record, maps
    columns in a single pass (keys, individual attributes, traits), and
    calls
    [`split_census_table()`](https://umr-amap.github.io/cafriplotsR/reference/split_census_table.md)
    to classify every row against the database. The split review panel
    shows the counts and surfaces possible typos, taxon drift, repeated
    stems and stems absent from the file; rows held for review require
    an explicit confirmation before they can be imported as recruits
  - Step 5 validates the census identity, the recruits (including
    [`.validate_multi_stem_grouping()`](https://umr-amap.github.io/cafriplotsR/reference/dot-validate_multi_stem_grouping.md)
    on `multi_tiges_id`), and what the split flagged. Tags absent from
    the database are no longer errors in this mode — the split already
    accounted for them
  - Step 6 runs
    [`.execute_census_import()`](https://umr-amap.github.io/cafriplotsR/reference/dot-execute_census_import.md):
    census record, recruits (`INSERT ... RETURNING id_n`),
    [`.apply_stem_grouping()`](https://umr-amap.github.io/cafriplotsR/reference/dot-apply_stem_grouping.md),
    then measurements for every stem, in one transaction that rolls back
    completely on failure. Previously a failure part-way through the
    multi-app sequence left recruits inserted with no measurements
  - Recruits with no `idtax_n` are recorded as unidentified
    (Magnoliopsida, 351190), matching the Import Wizard, and step 5
    warns with the count
  - Team members are not collected in this mode; the UI directs users to
    create the census with the New Census mode first and select it here

- **[`export_census_split()`](https://umr-amap.github.io/cafriplotsR/reference/export_census_split.md)**
  — writes a `census_split` into the files the existing wizards already
  accept: recruits for
  [`launch_import_wizard()`](https://umr-amap.github.io/cafriplotsR/reference/launch_import_wizard.md),
  measurements for
  [`launch_feature_wizard()`](https://umr-amap.github.io/cafriplotsR/reference/launch_feature_wizard.md).
  Review rows are written separately and deliberately kept out of the
  recruit file

- **[`update_specimen_fields()`](https://umr-amap.github.io/cafriplotsR/reference/update_specimen_fields.md)**
  — new exported function (`R/updates_tables_functions.R`) for updating
  the non-identification columns of a single specimen: `colnbr`,
  `suffix`, `coly`, `colm`, `cold`, `add_col`, `locality`, `country`,
  `ddlat`, `ddlon`, `description`, `original_tax_name`. Until now only
  [`update_ident_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/update_ident_specimens.md)
  could write to `specimens`, and its `UPDATE` is limited to `idtax_n`,
  the `det*` columns, `colnbr` and `suffix`, leaving the other columns
  with no update path

  - Fields are whitelisted with a declared type
    ([`.specimen_editable_fields()`](https://umr-amap.github.io/cafriplotsR/reference/dot-specimen_editable_fields.md))
    and coerced accordingly; only values that actually differ from the
    stored ones are written
  - `NA` or an empty string clears a field (sets it to `NULL`); a field
    absent from `new_values`, or set to `NULL`, is left untouched
  - The backup row in `followup_updates_specimens` and the `UPDATE` run
    in a single transaction, checking out from a pool when one is
    supplied via `con`

- **Specimen identification app — edit specimen fields manually**
  (`R/mod_specid_manual.R`) — the manual pane of
  [`launch_specimen_identification_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_specimen_identification_app.md)
  gains a *“4b. Collection, locality & notes”* section for
  `coly`/`colm`/`cold`, `add_col`, `locality`, `country`, `ddlat`,
  `ddlon` and `description`, applied through
  [`update_specimen_fields()`](https://umr-amap.github.io/cafriplotsR/reference/update_specimen_fields.md)

  - Unlike the determination section (where an empty field means *keep
    the current value*), these inputs are pre-filled with the current
    values and are absolute: clearing one erases it in the database.
    Both sections now state their rule in the UI, and a “Reset to
    current values” link restores the stored values
  - The current-values card and the preview diff cover the new fields,
    and the specimen is re-queried after a successful apply so the pane
    reflects what is stored
  - Batch mode is unchanged and still updates identification only

- **Tropicos bulk upload conversion** (`R/tropicos_export_functions.R`)

  - **[`build_tropicos_upload_table()`](https://umr-amap.github.io/cafriplotsR/reference/build_tropicos_upload_table.md)**
    — converts
    [`query_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/query_specimens.md)
    output into the 31-column Tropicos bulk upload template layout
    (dates split into day/month/year, collection number + suffix, taxon
    name, `SeniorCollectorPersonID` joined from
    `table_colnam.id_tropicos_person`). Columns with no reliable
    database source (e.g. `Duplicates`, `DeterminationQualifier`,
    `AuthorityKey`) are always left blank rather than guessed
  - **[`build_specimens_from_tropicos()`](https://umr-amap.github.io/cafriplotsR/reference/build_specimens_from_tropicos.md)**
    — the reverse: converts an already-imported Tropicos specimen
    export/search-results table (a different column layout from the
    upload template, see `inst/docs/example_tropicos.csv`) into a
    [`query_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/query_specimens.md)-shaped
    tibble, ready for taxon/collector ID resolution and review before
    [`add_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/add_specimens.md).
    Resolves `id_colnam` precisely via `SeniorCollectorPersonID` →
    `table_colnam.id_tropicos_person` when a connection is supplied
    (calls
    [`call.mydb()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.md)
    if `con` is `NULL`)
  - New `table_colnam.id_tropicos_person` column (migration in
    `inst/scripts/migrate_add_tropicos_person_id.R`) links collectors to
    their Tropicos Person ID; `match_tropicos_person_ids()` /
    `apply_tropicos_person_ids()` (fuzzy-match and backfill from an MBG
    collector spreadsheet,
    `inst/scripts/tropicos_collector_matching_and_export.R`) are
    archived, ad-hoc, unexported tools for maintaining that mapping,
    along with `write_tropicos_upload_table()` for writing the upload
    table to xlsx

- **[`build_data_sources_table()`](https://umr-amap.github.io/cafriplotsR/reference/build_data_sources_table.md)**
  — new exported helper (`R/citations_functions.R`) that pivots
  long-format trait data (with citation metadata) into a wide
  **citations × traits** table, one row per source and one column per
  trait containing the measurement count, plus a `n_taxa` column

  - Used by
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    (returned as `$data_sources` when `extract_traits = TRUE`) and all
    Shiny apps that display the Data Sources panel

- **[`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  returns `$data_sources`** (`R/functions_manip_db.R`,
  `R/output_styles_helpers.R`) — when `extract_traits = TRUE`, the
  returned list now includes a `data_sources` element containing the
  citations × traits pivot table; this works for all output styles

- **`mod_citation_panel`** — Shiny module (`R/mod_citation_panel.R`)
  updated to display the citations × traits pivot as a searchable,
  sortable **DT datatable** (replacing per-citation cards); stats row
  now derives totals from the pivot columns

  - All callers (`mod_traits_enrichment`, `mod_taxa_traits_table`,
    `mod_results_display`) now call
    [`build_data_sources_table()`](https://umr-amap.github.io/cafriplotsR/reference/build_data_sources_table.md)
    instead of building a manual summary, eliminating the duplicate
    `group_by/summarise` blocks
  - [`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md)
    extracts `data_sources` directly from the
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    result instead of making a second
    [`query_taxa_traits()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa_traits.md)
    DB call

- **Data Sources export** (`R/mod_results_display.R`) — the “Data
  Sources” table is now included in Excel, CSV, and RDS downloads when
  `extract_traits = TRUE`

- **Connection failures are now diagnosed instead of echoed**
  (`R/connection_diagnostics.R`) — connecting from an institutional
  network used to fail with nothing but `timeout expired`, which says
  nothing about the cause and reads like a database or password problem.
  It is almost always neither: the database listens on port 35699, and
  many institutional, campus and corporate networks (and some VPNs)
  allow only ports 80 and 443 outbound

  - `.classify_connect_error()` maps the libpq message to one of ten
    causes (`auth`, `dns`, `timeout`, `refused`, `unreachable`,
    `too_many_clients`, `no_database`, `ssl`, `server_closed`,
    `unknown`). `SSL SYSCALL error: EOF detected` is classified as a
    dropped connection rather than a certificate problem, since the
    remedy differs
  - [`connect_database()`](https://umr-amap.github.io/cafriplotsR/reference/connect_database.md)
    now says why each retry failed, and prints the cause, the target,
    the raw server message and a numbered list of remedies before giving
    up. The thrown error carries the diagnosis too, so it survives into
    bug reports
  - Applies to
    [`create_pool_main()`](https://umr-amap.github.io/cafriplotsR/reference/create_pool_main.md)
    /
    [`create_pool_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/create_pool_taxa.md)
    as well

- **[`check_db_network()`](https://umr-amap.github.io/cafriplotsR/reference/check_db_network.md)**
  — new exported function that answers “is it me, my network, or the
  server?” without credentials. It opens a raw TCP connection to the
  database host and port and, if that fails, a control connection to
  `cran.r-project.org:443`; that second probe is what separates a
  filtered network from no connectivity at all. Returns one of three
  verdicts — `reachable`, `port_blocked`, `no_connectivity` — each with
  the corresponding action.
  [`db_diagnostic()`](https://umr-amap.github.io/cafriplotsR/reference/db_diagnostic.md)
  runs it automatically when both databases fail to connect

- **Shiny login reports the same diagnosis** (`R/mod_database_login.R`)
  — all four connection paths (main, taxa, and both public-user
  connections) print the full report to the console and add one
  translated sentence to the error box, so app users get an actionable
  message rather than raw driver text. Four EN/FR pairs added to
  `inst/translations/translation.json`, with a test asserting every hint
  string is present

- **`query_plots(verbose = ...)` cuts the console log down to what the
  caller acts on** (`R/verbosity.R`, `R/functions_manip_db.R`) — a full
  extraction narrates every internal step, and a query over sixteen
  plots scrolled roughly fifty lines past: connection notices, section
  headers, retry attempts and four separate “Query completed”. The lines
  that matter — what came back, and what was silently dropped on the way
  — were buried among them

  - Three levels. `"normal"` (the new default) reports warnings, then
    closes with a summary of what was found, what was excluded and which
    tables the result holds. `"quiet"` reports warnings and failures
    only. `"debug"` prints the full log, exactly what earlier versions
    always printed. `TRUE` and `FALSE` are accepted as `"debug"` and
    `"quiet"`, and `options(CafriplotsR.verbose = "debug")` sets a
    session default
  - **No message was rewritten to achieve this.** Every `cli` call
    signals a `cli_message` condition carrying its alert type, so a
    calling handler dismisses whole severity classes with the
    `cli_message_handled` restart. The internals still report their work
    exactly as before; only what reaches the console changes, which is
    why the `"debug"` output is unchanged rather than reconstructed
  - **Every exclusion names the argument that controls it.** A count of
    removed rows is only actionable if you know which knob puts them
    back, so the summary reads
    `130 dead individuals, absent from the last census: census_strategy, or show_multiple_census = TRUE to keep every census`
    and
    `656 measurements flagged with an issue: issues = "remove", or issues = "include" to keep them`.
    `traits_to_genera = TRUE` and `wd_fam_level = TRUE` each add a line
    stating the consequence rather than the setting — that trait values
    are genus aggregates rather than the taxon’s own, with provenance in
    the `source_*` columns
  - Counts computed deep in the pipeline reach the summary through a
    small internal tally, so muting the step log does not lose them. The
    census strategy is reported as its resolved value:
    [`match.arg()`](https://rdrr.io/r/base/match.arg.html) runs inside
    the implementation, so the wrapper still holds the raw
    `c("last", "first", "mean")` default until then
  - **Interactive prompts are never muted.**
    [`choose_prompt()`](https://umr-amap.github.io/cafriplotsR/reference/choose_prompt.md)
    and the four
    [`.link_table()`](https://umr-amap.github.io/cafriplotsR/reference/dot-link_table.md)
    call sites run inside `.verbose_output()`, which lifts the filter —
    an invisible question above a live
    [`readline()`](https://rdrr.io/r/base/readline.html) prompt is
    unanswerable
  - The chunking progress bar follows the same rule and appears at
    `"debug"` only; it is a step trace like the messages around it and
    leaves a full-width line in the scrollback
  - [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    is now a thin wrapper forwarding its 33 arguments to
    `.query_plots_impl()`, which is the previous function unchanged — a
    calling handler has to enclose an expression, and the body is some
    five hundred lines. A test asserts the two signatures match and that
    every formal is actually forwarded, so they cannot drift apart
  - `"ids removed - remove_ids = TRUE"` dropped from warning to info: it
    announces a documented default on every single call rather than
    reporting an anomaly. It is still there at `"debug"`
  - 103 assertions across 23 tests in `tests/testthat/test-verbosity.R`,
    covering which severities survive at each level, that base
    [`message()`](https://rdrr.io/r/base/message.html) and
    [`warning()`](https://rdrr.io/r/base/warning.html) are left alone,
    that the level is restored after an error, and the end-to-end
    wrapper behaviour with the implementation mocked

- **[`launch_taxo_backbone_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxo_backbone_app.md)
  works with every backbone, not only WCVP** (`R/backbone_core.R`,
  `R/mod_taxa_search.R`, `R/shiny_app_taxo_backbone.R`) — the app named
  WCVP in two places that had nothing to do with WCVP in particular: the
  Selected Taxon panel read
  [`get_wcvp_names()`](https://umr-amap.github.io/cafriplotsR/reference/get_wcvp_names.md),
  and the whole external search of the Add New Taxa tab was WCVP-shaped
  SQL. Both now go through the canonical per-backbone views, so a
  database registering APD, or a fourth backbone tomorrow, needs no
  further code

  - `get_taxon_backbone_links(idtax_n)` returns **every** link a taxon
    has in every backbone, with its match type, score and whether the
    identifier is still in the current import. The panel shows all of
    them, because that is what explains a withheld name to a curator: a
    link is badged *used for names*, *awaiting review* (unreviewed fuzzy
    or author mismatch), *not used for names*, or *ID absent from the
    current import*. Identifiers become links to the publisher’s page
    through `backbone_list.url_template`, which had been dead since the
    table was created
  - `search_backbone_names(name, backbone)` replaces the WCVP-only
    search: exact on the whole name, plus the infraspecifics of a
    binomial so a variety can be picked, falling back to the genus only
    when nothing was found
  - Backbones not yet offered as a source of names are listed too,
    marked *not yet offered as a source of names* — an identifier is
    worth recording before `is_name_source` is flipped

- **Adding a taxon searches every backbone at once and links what each
  one gives** (`R/backbone_core.R`, `R/mod_taxa_add.R`) — step 1 of the
  Add New Taxa tab made the user pick one backbone from a selector, so a
  new taxon could only ever leave with one identifier. A name usually
  exists in several backbones, and its identifier is worth keeping in
  each of them: the search is not a choice between them

  - `search_all_backbones(name)` runs the per-backbone search against
    everything the database registers and stacks the hits, adding
    `backbone`, `backbone_name` and `is_name_source`. The selector is
    gone; one button searches them all, and the results table gained a
    `backbone` column with one badge per backbone saying exact or fuzzy,
    beside a line naming those that found nothing
  - **Unambiguous matches are pre-selected.**
    [`.auto_backbone_selection()`](https://umr-amap.github.io/cafriplotsR/reference/dot-auto_backbone_selection.md)
    takes, per backbone, an exact match on the name searched for when it
    is the only one in that backbone. Homonyms, a name both accepted and
    synonymised, and the infraspecifics that come back as exact matches
    for a binomial are all left for a person. What will be linked is
    listed in step 1 and again in step 4, with a one-click *Clear all
    backbone links*
  - *Use backbone result* and *Validate backbone match only* now act on
    the selected row’s own backbone and leave the others alone, so one
    can be overridden without losing the rest. On submit the link is
    saved once per backbone, each carrying its own match type — a new
    taxon gets its APD **and** its WCVP link in one pass
  - Synonymy suggestions are gathered from every selected backbone and
    merged by taxon, so a candidate proposed by two backbones is offered
    once with both verdicts (`APD: … [Accepted] | WCVP: … [Synonym]`)
    instead of one backbone’s view
  - Choosing a Tropicos row no longer discards the backbone identifiers:
    they identify the same name whichever source filled the form, and
    step 4 lists them before anything is written

#### Bug Fixes

- **Review decisions in the taxonomic matching app land in the matched
  column and survive a new run** (`R/mod_name_review.R`) - a decision
  was written to the first text column that contained the name, which
  could be a notes column rather than the one matched. And after the
  matching was run again (another threshold, say), earlier decisions
  still counted as reviewed but were dropped from the exported table.
  Decisions are now applied to the matched column by
  [`.apply_review_decisions()`](https://umr-amap.github.io/cafriplotsR/reference/dot-apply_review_decisions.md),
  and re-applied to a new run’s results for the names it still leaves
  unmatched

- **Switching language no longer resets the column selection of the
  taxonomic matching app** (`R/mod_column_select.R`) - the controls are
  re-rendered in the new language, and came back on their defaults: the
  first text column, single-column mode, authors off

- **Archive rows written by `backup_direct_records()` are dated from the
  change** (`R/updates_tables_functions.R`) - `data_modif_y`,
  `data_modif_m` and `data_modif_d` were copied from the record, and so
  dated its previous state. They are now the day of the change, as
  [`.archive_individuals()`](https://umr-amap.github.io/cafriplotsR/reference/dot-archive_individuals.md)
  and
  [`.apply_taxon_revisions()`](https://umr-amap.github.io/cafriplotsR/reference/dot-apply_taxon_revisions.md)
  already did

- **The specimen linking app no longer loses links or miscounts them**
  (`R/mod_herbarium_parser.R`, `R/specimen_linking_functions.R`,
  `R/mod_link_executor.R`) - a tree with both `herbarium_nbe_type` and
  `herbarium_nbe_char` filled kept only one of its links; links already
  in the database were proposed again and failed as “Duplicate
  type_individual link”; and Step 6 reported links skipped as existing
  as if they had been created.
  [`.add_link_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/dot-add_link_specimens.md)
  now returns `n_added`, `n_existing` and `validation_errors` as
  attributes

- **[`update_records()`](https://umr-amap.github.io/cafriplotsR/reference/update_records.md)
  writes all the changed columns of a record in a single UPDATE**
  (`R/updates_tables_functions.R`), with both the `single` and `batch`
  methods. Columns that must move together, such as `id_parent_plot` and
  `parent_relation` (`chk_plot_parent_relation_paired`), were refused
  when written one statement per column: attaching plots to a parent
  stopped at the first column. The batch path carries, for each column,
  a flag saying the record has a new value for it, so a record changing
  one column keeps its other values

- **[`add_plot_features()`](https://umr-amap.github.io/cafriplotsR/reference/add_plot_features.md)
  no longer fails on plots that have a citation**
  (`R/add_plot_features_user_friendly.R`) - the validation step checks
  that the plots exist with
  [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  and called [`nrow()`](https://rdrr.io/r/base/nrow.html) on the result.
  [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  returns a data frame only when it has a single component: for a plot
  with `id_citation` set it adds `plot_sources` and returns a list, and
  it returns `NA` when nothing matches.
  [`nrow()`](https://rdrr.io/r/base/nrow.html) of either is `NULL`, so
  the check stopped with `missing value where TRUE/FALSE needed` before
  anything was written. The plot table is now taken from the list
  (`extract`, `metadata` or `meta_data`) when there is one, and a result
  with none counts as “no plots found”

- **Importing plots no longer records their census twice**
  (`R/plot_census_records.R`, `R/import_with_transactions.R`,
  `R/mod_census_information.R`, `R/mod_feat_step5_validation.R`,
  `R/functions_manip_db.R`) - a `census` column in the plot metadata
  stored an undated census, and the census step that follows added a
  second one

  - The census takes the date of its own plot; the census step gave the
    date of one plot to all of them
  - The census step completes an existing census, adds all the people of
    each role (it kept the first only), and writes everything or nothing
  - The feature wizard refuses a census number that already exists or is
    repeated in the file, and warns of a census without a year; people
    go to the right census when a file holds several per plot
  - [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    counts a duplicated census once, uses its dated record and names the
    plots concerned

- **[`safe_delete_individuals()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_individuals.md)
  failed on individuals without measurements**
  (`R/safe_delete_individuals.R`) - the count of measurement features
  was only set when measurements existed, and was read either way

- **`query_plots(traits_to_genera = TRUE)`: `taxa_sd_wood_density` keeps
  the observed SD of the taxon** (`R/functions_manip_db.R`) - the
  BIOMASS `sd_10` default (species 0.0708, genus 0.0941, family 0.1234)
  overwrote the SD computed from the database for every species- and
  genus-level stem, whatever the number of measures: *Xylopia
  aethiopica*, 14 values and an observed SD of about 0.10, got 0.0708
  like a species measured once. The observed SD is now kept when it is
  based on at least 10 values (the threshold `sd_10` is itself defined
  on) and was computed at the same taxonomic level as the mean;
  otherwise the BIOMASS default for that level is used.
  `source_taxa_sd_wood_density` now records which (`observed_species`,
  `observed_genus`, `biomass_default_species`, …).
  `taxa_sd_wood_density_plot_level` no longer leaks into the output (a
  missing `-` in a
  [`select()`](https://dplyr.tidyverse.org/reference/select.html))

- **Feature wizard, individual measurements: a column set as
  features_field is no longer lost before the import**
  (`R/mod_feat_step3_measurements.R`, `R/mod_feat_step6_import.R`,
  `R/shiny_app_feature_wizard.R`) - a long-format import with
  `height_of_stem_diameter` set to “Use as features_field” wrote 3,670
  diameters without their point of measurement, and said nothing. Step 3
  could lose the choice in two ways

  - The mapping block is redrawn whenever a key column, the format or
    the feature list changes (creating a feature from the wizard does
    it), and it was redrawn with its defaults: every additional column
    back to metadata, every feature dropdown back to its auto-match. The
    roles (`meta_role_*`, `col_role_*`) and feature dropdowns
    (`trait_map_*`) now keep what the user chose, through
    [`.kept_choice()`](https://umr-amap.github.io/cafriplotsR/reference/dot-kept_choice.md)
  - The prepared data is a snapshot taken on “Apply Mapping & Preview”.
    A role changed afterwards reached the screen but not the import. Any
    mapping change after Apply now withdraws the prepared data, with a
    notice to apply again, and the wizard drops its copy too
  - Step 6 now checks the feature columns against `traitlist` before
    writing
    ([`.check_feature_columns()`](https://umr-amap.github.io/cafriplotsR/reference/dot-check_feature_columns.md)):
    the dry run, and the import message, name a features_field column
    that will be skipped because its feature does not exist, and a
    column named exactly like a feature that was left out of
    features_field
  - “Keep as metadata” is now “Ignore this column”, which is what it
    did: those columns are not imported. A column named like a database
    feature is flagged as such

- **Taxonomic matching app: the Review tab’s similarity slider is in
  percent, like the Auto Match field** (`R/mod_fuzzy_suggestions.R`) -
  the Auto Match threshold was entered as a percentage (60 %) while the
  Review slider seeding from it ran from 0.3 to 1.0, so the same
  threshold showed up as two different numbers. The slider now runs
  30-100 % and is divided by 100 before it reaches the matcher. A **?**
  beside it explains what it is for: it only changes the suggestions
  listed for the name under review and does not re-run the automatic
  matching, and lowering it is how you bring up a badly misspelled name

- **Taxonomic matching app: the Review tab’s “Number of suggestions” box
  is gone** (`R/mod_fuzzy_suggestions.R`,
  `R/launch_taxonomic_match_app.R`, `vignettes/taxonomic-app.Rmd`,
  `vignettes/taxonomic-app-fr.Rmd`) - it only cut the list after the
  similarity slider had filtered it, and the matcher stops at its first
  successful tier (exact, then same-genus, then fuzzy), so most names
  get one to five candidates and the box (5-30, default 10) changed
  nothing. It mattered only for a misspelling in a large genus or at a
  low threshold, where the slider does the same job. The slider now
  alone decides which suggestions are listed; a long list stops at the
  best `max_suggestions` (default raised from 10 to 20, at most 50
  fetched), with a note such as “Showing the 20 best of 50 suggestions”
  when it does

- **Taxonomic matching app: picking a synonym during review now says
  which name will be kept** (`R/mod_name_review.R`) - the confirmation
  read “Matched to: ”, which suggested the synonym itself would be
  exported. It now also names the accepted name written to
  `corrected_name`

- **Feature Wizard multi-stem update failed with
  `No updatable columns found in data`**
  (`R/updates_tables_functions.R`) - the update writes `stem_grouping`
  through `update_records(table_type = "individuals")`, which accepted
  only the Import Wizard’s column list, where `stem_grouping` never was.
  The dry run bypasses
  [`update_records()`](https://umr-amap.github.io/cafriplotsR/reference/update_records.md),
  so only the live update failed. `get_column_routing()` now routes
  `stem_grouping` as an update-only column (`update_columns`):
  [`update_records()`](https://umr-amap.github.io/cafriplotsR/reference/update_records.md)
  writes it, the Import Wizard still does not offer it

- **Recruits’ measurements were imported twice from a
  [`process_openforis_census()`](https://umr-amap.github.io/cafriplotsR/reference/process_openforis_census.md)
  output** (`R/openforis_processing.R`) - `recruits` carried each
  recruit’s diameter, POM height, positions, observations, light, stem
  status and multi-stem flags, which `measurements` also holds.
  Importing `recruits` through the Import Wizard stored them with no
  census link, and the Feature Wizard stored them again from
  `measurements`. `recruits` now holds identity only (plot, tag,
  taxonomy, quadrat, specimens); measurements come from `measurements`
  and multi-stem groupings from `multi_stems`. `all_stems` keeps its
  wide traits for the full census import

- **Feature Wizard validation reported recruits such as `60.10` as not
  found** (`R/mod_feat_step5_validation.R`) - the validation step
  matched on the numeric `tag`, where `60.10` is `60.1`, and never read
  `tag_label`. The import step already matched on labels, so only the
  checks were wrong: the “not found” error, the existing-measurement
  check (which missed duplicates on these recruits, or pointed at their
  `.1` neighbour), the “lower than previous census” check and the
  multi-stem tag warning. All four now compare labels via
  [`.match_tag_to_individual()`](https://umr-amap.github.io/cafriplotsR/reference/dot-match_tag_to_individual.md)
  /
  [`.individual_tag_key()`](https://umr-amap.github.io/cafriplotsR/reference/dot-individual_tag_key.md)

- **Feature Wizard multi-stem tables jumped back to page 1 after every
  update** (`R/mod_feat_step3_multi_stems.R`, `R/utils.R`) - each edit
  redrew the table from scratch. The new
  [`.dt_keep_page_options()`](https://umr-amap.github.io/cafriplotsR/reference/dot-dt_keep_page_options.md)
  reopens it on the same page, page length and search; the individuals
  table still starts afresh when the plot changes

- **Large imports failed with
  `lost synchronization with server: got message type "t"`**
  (`R/db_append.R`) -
  [`.db_append_table()`](https://umr-amap.github.io/cafriplotsR/reference/dot-db_append_table.md)
  sized chunks against PostgreSQL’s 65535-parameter limit, but libpq
  drops the connection once a statement’s ParameterDescription passes
  30000 bytes (~7500 parameters), rolling back the whole import. Seen
  when the import wizard inserted 2820 feature records (19740
  parameters) in one INSERT. Chunks now bind at most 7000 parameters

- **Import wizard mapped `stem_diameter` to `multi_tiges_id`**
  (`R/import_column_mapping.R`) - the `multi_tiges_id` synonym `stem`
  matched inside every stem trait name, and the 1.5 direct-column
  multiplier let it beat the trait named exactly like the file column.
  `height_of_stem_diameter` then lost the deduplication and was left
  unmapped.
  [`.score_candidates()`](https://umr-amap.github.io/cafriplotsR/reference/dot-score_candidates.md)
  now ranks exact name matches first and searches direct and trait
  synonyms together, so the longest synonym wins;
  [`.find_synonym_match()`](https://umr-amap.github.io/cafriplotsR/reference/dot-find_synonym_match.md)
  also finds a target’s own name inside a longer column
  (`stem_diameter_cm`)

- **A `light` column was not proposed for the `light_observations`
  trait** (`R/import_individuals_column_mapping.R`) - too far apart for
  the fuzzy match and no synonym. Added `light`, `light_exposure`,
  `crown_illumination`, `dawkins`, `lumiere`, `eclairement` and variants

- **Importing new individuals warned
  `Trait 'tag_label' not found in traits_list()`**
  (`R/import_individuals_with_transactions.R`) -
  [`.prepare_features_data()`](https://umr-amap.github.io/cafriplotsR/reference/dot-prepare_features_data.md)
  joined every column returned by the individuals INSERT onto the
  features, so `tag_label` was read as a trait column. Only
  `id_individuals` is joined now

- **[`process_openforis_census()`](https://umr-amap.github.io/cafriplotsR/reference/process_openforis_census.md)
  flagged consecutive decimal stems as `tag_gap`**
  (`R/openforis_processing.R`, `R/census_split.R`) - the multi-stem
  check expected each stem to be the leader’s tag plus 1, so `13.2` →
  `13.3` was a gap (it expected `14.2`), and so was every decimal group.
  [`.tags_consecutive()`](https://umr-amap.github.io/cafriplotsR/reference/dot-tags_consecutive.md)
  now compares each stem with the one before it, by the label’s shape:
  `72` → `73`, `13.2` → `13.3`, `120.9` → `120.10`, `373` → `373.1`.
  Only the stem right after a break is flagged, not every stem after it

- **Tags from number cells read as text showed float noise**
  (`R/census_split.R`) - a cell stored as a number in Excel and read as
  text comes back at full binary precision (`8.1999999999999993` for
  `8.2`).
  [`.normalize_tag()`](https://umr-amap.github.io/cafriplotsR/reference/dot-normalize_tag.md)
  re-rounds a decimal label longer than 15 significant digits; labels
  typed as text, such as `21.10`, are untouched

- **Recruits `x.10` and `x.1` were reported as `duplicated_stems`** by
  the OpenForis processors - the tag was converted with
  [`as.numeric()`](https://rdrr.io/r/base/numeric.html) before the
  duplicate check

- **Measurements and multi-stems could be attached to the wrong stem**
  (`R/mod_feat_step6_import.R`) - in the feature wizard, the measurement
  and multi-stem imports compared `as.character(tag)` and took the first
  match, so a recruit `22.10` received the measurements of `22.1`. Both
  now resolve through
  [`.match_tag_to_individual()`](https://umr-amap.github.io/cafriplotsR/reference/dot-match_tag_to_individual.md)

- **The import wizard never warned about tags already in the database**
  (`R/import_individuals_validation.R`) -
  [`.validate_tag_conflicts_database()`](https://umr-amap.github.io/cafriplotsR/reference/dot-validate_tag_conflicts_database.md)
  queried `plot_name` on `data_individuals`, a column it does not have,
  and the error was swallowed, so the check always passed. It now joins
  through `data_liste_plots` and compares labels

- **Import wizard inserts could write a numeric `NA` as the string
  `'NA'`** (`R/import_individuals_with_transactions.R`) - the `INSERT`
  was built with [`apply()`](https://rdrr.io/r/base/apply.html) over
  rows, which turns the frame into a character matrix. It now uses
  [`.sql_values_rows()`](https://umr-amap.github.io/cafriplotsR/reference/dot-sql_values_rows.md),
  which also formats numbers to 15 significant digits rather than 7

- **Adding a new method in the Import Wizard always failed**
  (`R/mod_lookup_matcher.R`) - the “Create New Entry” option of the
  method lookup built its `INSERT INTO methodslist` by wrapping values
  already quoted by
  [`DBI::dbQuoteLiteral()`](https://dbi.r-dbi.org/reference/dbQuoteLiteral.html)
  in a second pair of quotes, so every attempt was a syntax error,
  reported only as an “Error adding method” notification. The insert now
  lives in
  [`.insert_method()`](https://umr-amap.github.io/cafriplotsR/reference/dot-insert_method.md),
  which binds the name and description as parameters

  - The name is trimmed and a blank description stored as NULL
  - A name that already exists, ignoring case and surrounding spaces, is
    refused with its `id_method` instead of being duplicated

- **The full-census validation step reported in English to a French
  user** (`R/census_import_transaction.R`,
  `R/import_individuals_validation.R`,
  `R/mod_feat_step5_validation.R`) -
  [`.validate_census_import()`](https://umr-amap.github.io/cafriplotsR/reference/dot-validate_census_import.md)
  built its errors and warnings with bare
  [`sprintf()`](https://rdrr.io/r/base/sprintf.html) and the step pasted
  them straight into the validation table, so a session running in
  French got rows like “31 row(s) held for review are excluded from this
  import” next to translated ones. Every message it produces is now
  routed through the translator, along with the ones from
  [`.validate_multi_stem_grouping()`](https://umr-amap.github.io/cafriplotsR/reference/dot-validate_multi_stem_grouping.md),
  which it calls and which had the same problem on both of its call
  paths

  - [`.validate_census_import()`](https://umr-amap.github.io/cafriplotsR/reference/dot-validate_census_import.md)
    and
    [`.validate_multi_stem_grouping()`](https://umr-amap.github.io/cafriplotsR/reference/dot-validate_multi_stem_grouping.md)
    take `i18n = NULL`, the pattern
    [`.execute_census_import()`](https://umr-amap.github.io/cafriplotsR/reference/dot-execute_census_import.md)
    already used. Passing nothing leaves the messages in English, so the
    console callers are unaffected
  - The six messages of
    [`.execute_census_import()`](https://umr-amap.github.io/cafriplotsR/reference/dot-execute_census_import.md)
    were already wrapped but had **no entry in `translation.json`**, so
    the import result itself stayed English however the wrapper was
    called. Added, with the 33 validation strings
  - Two wordings fixed while they were being translated: “%d of them
    **has** a specimen collected from that very tree” for a count that
    is usually plural, and the missing-stem warning, which said only
    “Run Compute Stem Status after the import” and now names the
    outcome - `presumed_dead` after one census absent, `dead` after two
    consecutive - matching the step 3 panel
  - The synonym count from `taxon_synonyms` is now reported in
    validation too, so the step does not silently differ from what step
    3 showed

- **The French UI named stem statuses that do not exist**
  (`inst/translations/translation.json`) - two strings in the stem
  status step translated the quoted status *codes* into prose,
  `'présumé mort'` for `'presumed_dead'` and `'vivant'` for `'alive'`,
  while every other string in the same step and the results table itself
  keep them literal. A French user reading “corrigées en ‘vivant’” then
  looked for a value that `stem_vital_status` never holds. The codes are
  now literal in both languages; the prose card labels (*Vivantes* /
  *Mortes* / *Présumées mortes*) stay translated, since they are
  headings rather than values to match against

- **A census import called a renamed stem redetermined, because
  identifications were compared on the raw `idtax_n`**
  (`R/census_split.R`, `R/census_taxon_revision.R`,
  `R/mod_feat_step3_census_import.R`) - `table_taxa` keeps a synonym as
  a row of its own pointing at the accepted name through `idtax_good_n`,
  so a file written against one nomenclature and a database written
  against another disagree on the id of every tree they agree about. On
  a real import this filled *Vérifier les identifications révisées* with
  440 stems of which 435 were the same taxon under two names, burying
  the five actual redeterminations - a reviewer clearing the list in
  bulk accepted the noise with the signal

  - Both sides are now resolved through `idtax_good_n` before being
    compared, one hop, the convention already used by
    [`query_taxa_traits()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa_traits.md)
    and the backbone functions.
    [`split_census_table()`](https://umr-amap.github.io/cafriplotsR/reference/split_census_table.md)
    gained `con_taxa` (and `synonyms`, for callers working from an
    exported list without a connection) and reports the renamed stems in
    a new `taxon_synonyms` element, shown in step 3 and exported as
    `08_taxon_synonyms.xlsx` - nothing is decided for them, but a file
    following a different nomenclature is worth knowing about
  - [`.classify_taxon_revisions()`](https://umr-amap.github.io/cafriplotsR/reference/dot-classify_taxon_revisions.md)
    drops them again on its own from the new `idtax_accepted` column of
    [`.fetch_taxon_names()`](https://umr-amap.github.io/cafriplotsR/reference/dot-fetch_taxon_names.md),
    so
    [`collect_taxon_revisions()`](https://umr-amap.github.io/cafriplotsR/reference/collect_taxon_revisions.md)
    is correct whether or not the split had a taxa connection. They are
    **dropped, not defaulted to `keep_db`**: a renamed stem is not a
    decision with an obvious answer, it is not a decision, and
    preselecting one would put it back in the list the reviewer has to
    read
  - New internals
    [`.resolve_idtax()`](https://umr-amap.github.io/cafriplotsR/reference/dot-resolve_idtax.md)
    and
    [`.fetch_accepted_idtax()`](https://umr-amap.github.io/cafriplotsR/reference/dot-fetch_accepted_idtax.md).
    An id the map does not know resolves to itself, never to `NA`, so an
    incomplete or failed lookup degrades to the previous raw comparison
    rather than making two unrelated unknown taxa compare equal

- **The “Connect as public user” button vanished silently when its
  descriptor could not be read** (`R/public_credential.R`,
  `R/mod_database_login.R`) - the login screen rendered no button and no
  notice either, because the notice was shown only when the descriptor
  carried a message, and one that could not be fetched carries none. A
  user behind a proxy saw the button simply disappear, which reads as
  the app being broken or as their access having been withdrawn, and it
  was reported as exactly that

  - The resolver now distinguishes the two kinds of unavailable. A
    descriptor that was read and says no is **withdrawn** and keeps its
    own message; one that could not be read at all is **unreachable**,
    and the login screen says so - a network, proxy or firewall problem,
    not a change to their access, with their own account unaffected.
    Both strings translated
  - A failed fetch is cached for 30 seconds rather than the full 300.
    The long TTL exists so that a withdrawal propagates and repeated
    asks do not hammer the host; applied to a failure it stranded
    someone who had just fixed their proxy and relaunched, since the
    cache lives in the package namespace and outlives the Shiny session

- **The descriptor is now read over two hostnames, so a network
  filtering one of them still resolves** (`R/public_credential.R`,
  `inst/public-access/README.md`) - the site behind the report above was
  not behind a proxy after all. Its network resets the TLS handshake to
  `*.github.io` while leaving `raw.githubusercontent.com` alone, so
  [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
  offered no public button there while the descriptor was healthy
  everywhere else, with
  `SSL connect error [umr-amap.github.io] Recv failure: connection was reset`
  in the console

  - `.public_credential_urls` holds the Pages URL and the
    `raw.githubusercontent.com` URL, tried in order. They are **not two
    descriptors**: both serve `docs/public-access.json` from the same
    commit, so rotation and the kill switch still take one push and
    reach both, and nothing has to be kept in step. Both hostnames
    resolve into GitHub’s `185.199.108-111.x` range, so a block by
    address defeats both — only the hostname case is covered
  - **The kill switch is not weakened.** A location that is *read*
    settles the question, including when it says `enabled: false`; the
    resolver falls through only when a location could not be read at
    all. A withdrawal stops everyone who can reach the first location,
    and everyone who cannot reads the same withdrawn file from the
    second
  - Resolutions are cached **per location** rather than globally, which
    is what makes `options(CafriplotsR.public_access_url = )` usable as
    the escape hatch it is documented to be. Pointing it at a mirror
    after a failed lookup now answers from the mirror, instead of
    replaying the abandoned location’s failure for the rest of its TTL;
    that previously needed a call into an internal function or a restart
    of R
  - Failures name the route they came from, and a non-200 now says so
    rather than failing silently, so the console identifies which
    hostname went wrong

- **An orphaned `@export` in `R/helpers.R` wrote ~50 bogus exports into
  `NAMESPACE` on every
  [`devtools::document()`](https://devtools.r-lib.org/reference/document.html)** -
  the roxygen block documenting
  [`.comp_print_vec()`](https://umr-amap.github.io/cafriplotsR/reference/dot-comp_print_vec.md)
  was left as roxygen when the function beneath it was commented out.
  With no object to attach to, roxygen carried the block’s tags forward
  to the next documented object and took that block’s title as the value
  of `@export`, exporting each of its words: `export(The)`,
  `export(Windows)`, `export(`utils::zip()`)`, `export(and)`,
  `export(a)`, and so on down the paragraph

  - The result was an unloadable namespace -
    [`devtools::load_all()`](https://devtools.r-lib.org/reference/load_all.html)
    reported `Objects listed as exports, but not present in namespace`
    for every one of them - and it reappeared on each `document()` run,
    so it could not be fixed by editing `NAMESPACE`
  - The block is now plain comments, like the code it describes.
    `NAMESPACE` regenerates clean

- **[`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md)
  refused to start over a `zip` package it never used**
  (`R/launch_query_plots_app.R`) — its startup check listed `zip` among
  the required packages, so a fresh install without that package stopped
  at `The following packages are required but not installed: zip`.
  Nothing in `CafriplotsR` ever called it: the two zipped downloads in
  [`mod_results_display_server()`](https://umr-amap.github.io/cafriplotsR/reference/mod_results_display_server.md)
  use [`utils::zip()`](https://rdrr.io/r/utils/zip.html), which is
  base R. The check blocked the app on a dependency that did not exist

  - `bslib` was in the same list, and in
    [`launch_taxo_backbone_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxo_backbone_app.md)’s,
    and is equally unused — nothing in `R/` references it. It passed
    only because `shiny` happens to install it, so the two entries would
    have started refusing launches the day that stopped being true. Both
    are gone from both launchers, which now check only hard `Imports`
  - Zipped downloads were genuinely fragile underneath, though, so
    removing the check alone would have moved the failure from launch to
    download time: [`utils::zip()`](https://rdrr.io/r/utils/zip.html)
    shells out to a `zip` executable, which most Windows installations
    do not have. New internal `.write_zip()` (`R/helpers.R`) prefers
    [`zip::zipr()`](https://r-lib.github.io/zip/reference/zip.html) when
    the package is available, falls back to the external tool, and
    reports `install.packages("zip")` when neither works instead of
    writing a silently truncated archive
  - `zip` is now in `Suggests`, where an optional download helper
    belongs. **The taxonomic standardization app was never affected** —
    [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
    has no package check at all

- **[`define_user_policy()`](https://umr-amap.github.io/cafriplotsR/reference/define_user_policy.md)
  granted full DML whatever its `operations` argument said**
  (`R/connections_db.R`) — with `grant_table_privileges = TRUE`, its
  default, it ran
  `GRANT SELECT, INSERT, UPDATE, DELETE ON <table> TO <user>`
  unconditionally. So
  [`define_read_only_policy()`](https://umr-amap.github.io/cafriplotsR/reference/define_read_only_policy.md),
  whose entire purpose is SELECT-only access, handed the account
  table-level INSERT, UPDATE and DELETE as well. Row-level security
  contained that only for as long as no write *policy* happened to match
  — a statement with the privilege but no policy affects zero rows —
  which made the defect look harmless right up to the moment a policy
  existed

  - It did. `CafriP_public`, the account whose credential is published
    on the pkgdown site for anyone to read, held INSERT, UPDATE and
    DELETE on `data_liste_plots` **and** `policy_CafriP_public_update` /
    `policy_CafriP_public_delete` covering 83 plot ids — both conditions
    PostgreSQL requires for a write to succeed. `user_test3` and
    `user_test4` were in the same state with INSERT. Confirmed by
    privilege audit 2026-09-26
  - P0.2 of `inst/docs/PLAN_SECURITY_REMEDIATION.md` revoked write
    `FROM PUBLIC`, which removes the grantee-0 entry from the ACL and
    nothing else; a grant made directly to a role is a separate entry.
    The post-P0.2 check reported “CafriP_public writable = 0” and was
    not wrong about what it measured — it walked the 32 tables that had
    been granted to `PUBLIC`, and `data_liste_plots` was never one of
    them
  - The privileges are now derived from `operations`, and whatever is
    not asked for is **revoked**, so narrowing a user’s `operations`
    narrows their real access instead of leaving the earlier grant in
    place. `UPDATE` and `DELETE` imply `SELECT`, which they need to
    evaluate their own `WHERE` clause
  - **Accounts set up before this change still carry the old grant.**
    `inst/migrations/revoke_stray_dml_grants.R` strips it from the
    published and test logins and drops their write policies, keeping
    SELECT so the public apps are unaffected. It refuses to run if a
    policy names more than one role, and the 32 other accounts holding
    the same grant are reported and deliberately left alone — some are
    real collaborators, and that is a per-user decision to make against
    `inst/scripts/who_actually_writes.R`

- **[`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md)
  returned every already-selected synonym twice**
  (`R/taxonomic_query_functions.R`) —
  [`.resolve_synonyms()`](https://umr-amap.github.io/cafriplotsR/reference/dot-resolve_synonyms.md)
  fetched *all* synonyms of the selected taxa, including those the query
  had already returned, through a recursive
  `query_taxa(check_synonymy = FALSE)` call. That call formats names on
  its way out and drops the legacy columns, so the second copy of a row
  carried `tax_sp_level` / `tax_infra_level*` and no `a_habit`, `fktax`,
  `id_good` or `tax_tax`, while the first carried the reverse.
  [`bind_rows()`](https://dplyr.tidyverse.org/reference/bind_rows.html)
  padded both with `NA` in complementary places, and the
  [`distinct()`](https://dplyr.tidyverse.org/reference/distinct.html)
  meant to collapse them compared all columns and kept both. The parent
  then formatted the whole frame, filling the gaps and making the two
  copies identical — after
  [`distinct()`](https://dplyr.tidyverse.org/reference/distinct.html)
  had run, and nothing ran after it

  - `query_taxa(species = "polyaltia suaveolens", exact_match = FALSE)`
    returned eight rows for seven taxa, *Polyalthia suaveolens*
    (`idtax_n` 48718) appearing at rows 1 and 5. Any taxon with synonyms
    was affected; it was visible on families with duplicated entries but
    was never about those duplicates
  - Only the ids not already present are fetched now, raw from
    `table_taxa` and with the same columns as the rows they join,
    formatting happening once on the whole frame after the helper
    returns — the pattern
    [`.include_children()`](https://umr-amap.github.io/cafriplotsR/reference/dot-include_children.md)
    already followed. The final
    [`distinct()`](https://dplyr.tidyverse.org/reference/distinct.html)
    is keyed on `idtax_n`, the primary key of `table_taxa`, so one row
    per taxon whatever the column sets bound above
  - The recursion is gone with it: one query instead of a full
    [`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md)
    round trip per call

- **One visitor’s backbone citation silenced it for every other
  visitor** (`R/backbone_core.R`) — `.backbone_citation_notice()` states
  a backbone’s citation once per session, tracked in `.backbone_cited`,
  an environment keyed by the backbone code alone. That environment
  lives as long as the R process, which in the console is one user’s
  session but in a hosted Shiny app is every visitor at once. The first
  person to select WCVP marked it cited, and nobody after them was told
  anything until the process restarted

  - The key now carries the Shiny session token when there is one, and
    the keys are dropped when the session ends so the environment does
    not grow with traffic. Outside Shiny the behaviour is unchanged: one
    notice per backbone per R session
  - It also assigned under the wrong name — the bare backbone rather
    than the key it had just tested — which the new keying makes visible

- **pkgdown could not build the reference index** (`_pkgdown.yml`) —
  [`apply_plot_citation_backfill()`](https://umr-amap.github.io/cafriplotsR/reference/apply_plot_citation_backfill.md),
  [`build_plot_data_sources_table()`](https://umr-amap.github.io/cafriplotsR/reference/build_plot_data_sources_table.md)
  and
  [`export_plots_for_citation_backfill()`](https://umr-amap.github.io/cafriplotsR/reference/export_plots_for_citation_backfill.md)
  are exported but were listed in no section, and `build_site()` stops
  rather than dropping a topic it was not told where to put. Each now
  sits beside the equivalent it mirrors, the taxa-trait version of the
  same job

  - The database schema diagram was copied into `man/figures`. pkgdown
    reads images only from there and from the vignettes, so the
    reference into `vignettes/images` resolved to nothing and the page
    showed a broken image

- **Login screen: a bare “TRUE” was printed below the connection panel**
  (`R/mod_database_login.R`) — `has_saved_credentials` is a text output
  whose only job is to feed the two `conditionalPanel` conditions that
  switch between the saved-credentials checkbox and the manual
  credentials form. It was marked “Hidden output for conditional panel”
  but nothing hid it, so Shiny rendered its value at the foot of the
  panel, under the offline-cache notice. It is now wrapped in a
  `display: none` container; the panels are unaffected, since
  `conditionalPanel` reads the value through the output binding and
  `suspendWhenHidden = FALSE` keeps a hidden output evaluating

- **Login screen: the public-access button was easy to miss**
  (`R/mod_database_login.R`) — “Connect as public user” was a
  default-size outline button (`btn-outline-secondary`) sitting under a
  full-width solid “Connect to Database” (`btn-primary btn-lg`), so the
  one route in for a visitor without an account read as a secondary
  afterthought. It is now `btn-info btn-lg btn-block`: same height and
  width as the connect button, solid rather than outlined, and a
  different colour so the two stay distinguishable. The read-only
  warning below it is unchanged, and the offline button stays an
  outline, being the narrower fallback

- **Taxonomic match app: a full-name column chosen as species epithet
  produced “Genus Genus species”** (`R/mod_column_select.R`,
  `inst/translations/translation.json`) — in multiple-column mode, a
  user selected a column holding “Garcinia kola” as the epithet; the
  combined name became “Garcinia Garcinia kola”, which matches nothing,
  and the only guidance was one sentence about combining columns

  - Each selector now carries an example: genus “Garcinia”, epithet
    “kola - not Garcinia kola” with a pointer to single-column mode for
    full names, family “Clusiaceae” (used only when genus is empty)
  - A warning appears under the selectors when at least half the epithet
    values look like full names — first word repeating the row’s genus,
    or a capitalised word followed by another — naming the column, the
    share and an example
    ([`.share_binomial_epithets()`](https://umr-amap.github.io/cafriplotsR/reference/dot-share_binomial_epithets.md)).
    `sp. 1` and `cf. nitida` do not trigger it
  - A genus repeated at the start of the epithet is dropped when
    building the name
    ([`.strip_repeated_genus()`](https://umr-amap.github.io/cafriplotsR/reference/dot-strip_repeated_genus.md)),
    so the combined column is correct even if the warning is ignored

- **Taxonomic match app: automatic matching showed no progress when run
  in-process** (`R/mod_auto_matching.R`) — progress was only published
  by the background worker, which cannot start when the package is
  loaded with
  [`devtools::load_all()`](https://devtools.r-lib.org/reference/load_all.html).
  The in-process fallback passed `progress = NULL`, so a long run showed
  nothing but “Processing…” while it silently checkpointed

  - The in-process run now reports “Fuzzy matching: i / n (name)”
    through a notification, which reaches the browser mid-run, throttled
    to two updates per second
  - Both run modes share one display, and the current step is also shown
    under “Processing…” rather than only in a corner notification

- **Taxonomic match app: Skip/Next in the Review tab took several
  seconds per name** (`R/mod_name_review.R`,
  `R/mod_fuzzy_suggestions.R`) — the suggestions for each name were
  computed with no backbone passed, so
  [`match_taxonomic_names()`](https://umr-amap.github.io/cafriplotsR/reference/match_taxonomic_names.md)
  reloaded the 365k-row cache from disk and rebuilt its name index for
  every name (~6.7 s online, ~4 s offline). The review module now loads
  and indexes the backbone once per session and hands it to the
  suggestions, the manual search and the species/infraspecific level
  filters; a name now takes well under a second. Results are unchanged:
  the function already preferred the cache when one existed

- **Taxonomic match app: selecting a suggestion sometimes did not
  advance to the next name** (`R/mod_fuzzy_suggestions.R`) — the
  selection was returned through a `reactiveVal`, which ignores a value
  identical to the one it holds. Choosing the same taxon for two names
  in a row (two spellings of one species, the same genus) fired nothing:
  no decision recorded, no move. Each click now carries a counter so
  every selection is an event

- **Taxonomic match app: “Review complete!” shown while skipped names
  remained** (`R/mod_name_review.R`) — moving on after Skip or a
  decision only walked forward one position, so reaching the last name
  announced completion regardless of names skipped earlier (e.g. 32
  remaining out of 177)

  - Skip and every decision now jump to the next name with no decision,
    wrapping past the end, via
    [`.next_pending_review_index()`](https://umr-amap.github.io/cafriplotsR/reference/dot-next_pending_review_index.md);
    completion is announced only when none remain, and skipping the last
    pending name says so
  - Next still browses in order, and at the end of the list stays
    enabled while names are pending, returning to them

- **Taxonomic match app: CSV upload mis-read French Excel exports, and
  the upload label said Excel only** (`R/mod_data_input.R`) — the field
  was labelled “Upload Excel file” / “Télécharger un fichier Excel”
  although CSV was accepted; it now reads “Upload file (Excel or CSV)”

  - [`.read_delimited_upload()`](https://umr-amap.github.io/cafriplotsR/reference/dot-read_delimited_upload.md)
    detects the delimiter (`,` `;` tab `|`), the encoding (UTF-8 with or
    without BOM, else Windows-1252) and uses `,` as decimal mark for
    `;`-separated files. A French Excel CSV previously loaded as a
    single column with garbled accents
  - Extensions are matched case-insensitively (`NAMES.CSV` was
    rejected), and `.tsv`/`.txt` are accepted
  - Legacy `.xls` files are read with
    [`readxl::read_excel()`](https://readxl.tidyverse.org/reference/read_excel.html);
    they were accepted by the input but read with
    [`read_xlsx()`](https://readxl.tidyverse.org/reference/read_excel.html),
    which fails on them
  - The first sheet of an Excel file now loads on upload. A second file
    whose first sheet had the same name as the previous one left the
    sheet selector unchanged, so nothing was loaded

- **Taxonomic match app: English text left in the French interface**
  (`R/mod_name_review.R`, `R/mod_fuzzy_suggestions.R`,
  `R/mod_data_input.R`, `R/mod_results_export.R`,
  `inst/translations/translation.json`) — the Review tab’s manual search
  panel (“Search Taxonomic Backbone”, its help text, labels, level
  choices and button), its notifications and result cards, the “no
  matches at this level” message, the sheet selector, the
  unsupported-format error and the export preview heading were
  hard-coded in English. All now go through `i18n`, with 21 new French
  entries; strings carrying a count or a name use a single
  [`sprintf()`](https://rdrr.io/r/base/sprintf.html) template so French
  is not assembled from English plurals

- **Growth form selections outlived the taxon they were entered for**
  (`R/mod_growth_form_selector.R`, `R/mod_taxa_add.R`) — adding a taxon
  in
  [`launch_taxo_backbone_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxo_backbone_app.md)
  and then another started the second one with the first one’s growth
  forms, basis of record and remarks already loaded, and **saved them
  against it** on submit. The selector keeps its state in its own
  `reactiveValues` so that stepping back and forth in the wizard does
  not lose it; nothing said when a taxon was finished, so it never let
  go

  - The module now returns a `reset()`, called by *Add another taxon*.
    It clears the stored values as well as the inputs: the
    basis-of-record observer ignores empty values on purpose, so that a
    destroyed UI cannot wipe it, and blanking the input alone would have
    left the old value in place — there is a test for exactly that
  - *Add another taxon* also clears `growth_form_data` and the
    order/class requirement flags, which were carried over the same way

- **Removing one growth form could remove several**
  (`R/mod_growth_form_selector.R`) — the ✕ beside a selected growth form
  registered its handler inside an observer that depends on the list of
  growth forms, so every change to the list added *another* handler for
  each position already there. One click then fired all the copies, each
  deleting a further entry. Positions are now registered once each, and
  a click that lands past the end of the list — after a reset, say —
  does nothing

  - `tests/testthat/test-growth-form-reset.R` drives the module with no
    database behind it: 11 assertions, 7 of which fail against the
    previous code

- **The backbone matcher gave taxa the links belonging to their
  homonyms, and the WCVP links in production carried the consequences**
  (`R/backbone_matching.R`, `R/wcvp_integration.R`,
  `inst/migrations/multi_backbone_followup.R`) — matching APD in
  production on 2026-09-15 made it visible: wrong names reached users,
  APD was switched off the same day, and the same code had matched WCVP
  in April. Four faults, all in the same function

  - **Author matching joined back by name alone.** The best candidate
    was chosen per name *and* author, then handed to every internal
    taxon sharing that name. Every one of the 2,224 APD and 1,550 WCVP
    taxa with several links held a name another taxon also holds —
    *Vigna mungo* (L.) Hepper was linked both to the accepted name and
    to the `auct.` record
  - **A name refused on its authors was matched again, fuzzily, with the
    authors dropped.** 1,167 of the 1,177 APD fuzzy links scoring 1.0
    were names whose authors disagreed: *Diospyros macrophylla* Blume
    linked to the A.Chev. name. WCVP held 10,965 of them
  - **A fuzzy link became the name-giving link** whenever it was a
    taxon’s only one. About half of a sample were a different species —
    *Bulbophyllum collinum* → *cocoinum*, *Rothmannia macrophylla* →
    *microphylla*. All 24,045 WCVP fuzzy links were preferred and none
    verified
  - **`auct.` records were linked to taxa that are not
    misapplications.** Internal `ZZ auct.` taxa are now matched against
    nothing, and backbone records marked `auct.` are left out of the
    candidates
  - A failure of the fuzzy step now aborts the run. It used to warn and
    return the exact matches only, which the comparison step would have
    read as every fuzzy link lost — a 29,489-taxon “loss” in one dry run
    was this, not the data
  - **Rebuilt in production 2026-09-18.** WCVP: 285,037 name-giving
    links of 310,921, no dangling ID, no unresolved chain. APD: 94,774
    of 98,367. The links that the old matcher had guessed are still
    stored but no longer supply names — 25,353 for WCVP, 3,587 for APD —
    and each accepted review brings one back. No link had ever been
    verified, noted or manual, so no human decision was lost in the
    rebuild
  - `rewrite_legacy_wcvp_links()` (in
    `inst/migrations/multi_backbone_followup.R`, applied the same day)
    rewrote the legacy `wcvp_idtax_link` from the corrected links, for
    deployed versions that still read it: 313,476 rows deleted, 285,037
    inserted, 282,168 taxa unchanged
  - The name a person picks in the add-taxon app (`R/mod_taxa_add.R`) is
    now saved `verified = TRUE`: it was chosen by someone, so it
    supplies names even when the search hit was fuzzy

- **The taxonomic match app reported one name requiring review that the
  Review tab never showed** (`R/taxonomic_matching_pipeline.R`,
  `R/mod_auto_matching.R`, `R/mod_name_preview.R`) — the matching
  pipeline took empty cells of the name column as one more name to look
  up (NA became the string `"NA"`), which could never match. Any dataset
  with a blank cell therefore counted one name more than the preview
  (745 against 744 on a 67 148-row file) and one “requiring review”,
  while the Review tab, which skips empty names, announced that every
  name had been matched

  - Rows with no name (NA, empty or whitespace only) are now left out of
    the names to match, by one rule,
    [`.is_missing_name()`](https://umr-amap.github.io/cafriplotsR/reference/dot-is_missing_name.md),
    shared by the preview, the pipeline and the review list. They are
    still returned, unmatched, with the rest of the data
  - The served app runs the pipeline in a background process from the
    *installed* package, so the fix reaches it only after reinstalling
    or redeploying

- **Growth forms could only be chosen at level 1 when adding a taxon**
  (`R/mod_growth_form_selector.R`, `R/taxa_traits_function.R`,
  `R/growth_form_hierarchy.R`) — collapsing the seven branch
  `growth_form_level_*` traits into `growth_form_level_1/2/3` removed
  the only place the database recorded which growth form sits under
  which: each branch trait’s description ended with `"if <parent>"`. The
  selector in step 3 of
  [`launch_taxo_backbone_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxo_backbone_app.md)’s
  *Add taxon* and the console
  [`choose_growth_form()`](https://umr-amap.github.io/cafriplotsR/reference/choose_growth_form.md)
  kept parsing that text, found no parent, and never offered level 2 or
  3

  - The nesting now lives in `.growth_form_hierarchy()`, transcribed
    from the old branch traits (ids 42 to 47). `climber` is a level 2
    value, so its four kinds are level 3. `traitlist.factorlevels` still
    decides which values are accepted; an accepted value the table
    cannot place is reported with
    [`message()`](https://rdrr.io/r/base/message.html) rather than
    silently hidden
  - A removed `selectInput` keeps its last value on the server, so a
    level 2 choice survived a change of level 1 and could be saved under
    the wrong parent. Only a value that is still a child of the choice
    above it is recorded now, and trait ids come from the level traits
    instead of the description match
  - `choice_trait_cat()` gained a `values` argument restricting what it
    offers
  - Tests: `test-growth-form-hierarchy.R`, and
    `test-growth-form-selector.R`, which drives the module with
    [`shiny::testServer()`](https://rdrr.io/pkg/shiny/man/testServer.html)
    on a cached `traitlist`

- **Taxa added from the taxonomic backbone app were left outside the
  hierarchy** (`R/taxonomic_update_functions.R`,
  `R/taxonomic_query_functions.R`, `R/taxa_hierarchy_links.R`) —
  [`.add_taxa_noninteractive()`](https://umr-amap.github.io/cafriplotsR/reference/dot-add_taxa_noninteractive.md),
  the “Add taxon” step of
  [`launch_taxo_backbone_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxo_backbone_app.md),
  wrote the flat columns (`tax_fam`, `tax_gen`, `tax_esp`…) and neither
  `tax_level` nor `id_parent`. The hierarchy view,
  [`get_taxon_ancestors()`](https://umr-amap.github.io/cafriplotsR/reference/get_taxon_ancestors.md)
  and
  [`get_taxon_children()`](https://umr-amap.github.io/cafriplotsR/reference/get_taxon_children.md)
  walk `id_parent` only, so a new species showed alone and was missing
  from its genus’s children;
  [`check_hierarchy_consistency()`](https://umr-amap.github.io/cafriplotsR/reference/check_hierarchy_consistency.md)
  could not report it either, every one of its checks filtering on
  `tax_level`. Checked on the taxa database: every recent
  `tax_source = 'NEW'` row had both columns NULL

  - The insert now names the rank from the most precise flat column
    filled (`.taxon_level()`), finds the parent entry and writes both,
    in one transaction on one connection. A missing parent — a genus new
    to the backbone — is created on the way, already linked to its own
    parent, with `tax_source = 'H_AUT'` (`tax_source` is `varchar(5)`,
    hence the hierarchy migration’s own `'H_MIG'`). The helper doing
    this,
    [`.find_or_create_parent_entry()`](https://umr-amap.github.io/cafriplotsR/reference/dot-find_or_create_parent_entry.md),
    had been written for exactly this insert and was never called — so
    its `'AUTO_HIERARCHY'`, too long for the column, had never failed
  - Parent lookup prefers an accepted entry over a synonym, reads a
    class under both spellings in use (`'class'`, `'higher'`) and
    creates one as `'higher'`, the spelling the name matching code looks
    for. A child missing a column that names its parent — a family
    recorded without its order — is inserted unlinked, with a warning,
    rather than attached to an empty-named parent
  - The new `idtax_n` is read back from the column’s own sequence on the
    inserting connection. `SELECT MAX(idtax_n)`, used before, returned
    another user’s row when two taxa were added at once; it stays only
    as the fallback for a column without an owned sequence
  - **Taxa already added were backfilled:**
    `inst/migrations/taxa_hierarchy_backfill.R`, **applied 2026-09-14**.
    All 25 taxa added without a rank were linked; two genera missing
    from the backbone, `Kuloa` and `Conchograecum`, were created under
    their families. `migrate_link_unlinked_taxa(con)` rehearses by doing
    the work in a transaction and rolling it back, so it prints exactly
    what `dry_run = FALSE` will do; `check_unlinked_taxa(con)` counts
    what is left
  - Not changed: `mod_taxa_update.R`’s `.find_or_create_taxon()` still
    creates parent entries without linking them.
    `include_orphans = TRUE` in the backfill links those too
  - Tests: `test-taxa-add-hierarchy.R`, with the database mocked

- **A mapping from the format just left survived a format switch in the
  taxa traits wizard** (`R/shiny_app_taxa_traits_import.R`) — each
  wizard step snapshotted its result only while that result was valid,
  to protect against the degraded one a module returns while its UI is
  torn down and rebuilt. The side effect was that an invalid mapping
  left the previous one standing: switching step 2 between wide and long
  kept **Next** enabled on the mapping of the format the user had just
  left, and the table cleaned by the previous validation run stayed
  available to the import

  - An invalid result is now believed while the user is looking at that
    step, and ignored otherwise, which is the distinction the original
    guard was reaching for
  - When a step’s result does change, every later snapshot is dropped. A
    metadata mapping, a validated table or a preview built on the
    previous mapping describes columns that may no longer exist — the
    validation result in particular survived on its own, being
    recomputed only on its own button
  - [`.wizard_state_update()`](https://umr-amap.github.io/cafriplotsR/reference/dot-wizard_state_update.md)
    is that rule, used by both mapping steps and tested directly,
    including the long → wide sequence
  - Results are compared with
    [`identical()`](https://rdrr.io/r/base/identical.html), so switching
    the interface language re-renders a step without discarding the work
    done in it

- **A citation key that already existed was reported as created**
  (`R/mod_trait_citation.R`) —
  [`add_citation()`](https://umr-amap.github.io/cafriplotsR/reference/add_citation.md)
  skips a row whose `citation_key` is already in the database, with a
  warning on the console. The import app called it with
  `interactive = FALSE` and announced success regardless, so the user
  was told the citation had been created while nothing had been written,
  and then imported measurements against whichever citation the dropdown
  happened to hold. A duplicate key is now refused before the call,
  pointing at the existing entry

- **A sheet selector reverted to the first sheet when a wizard step was
  revisited** (`R/helpers_xlsx_upload.R`) — Shiny redraws an output from
  its last rendered HTML when the element returns to the page, and the
  selector rendered with `selected = sheets[1]` every time. Leaving the
  upload step and coming back therefore reset the choice and silently
  reloaded the data from the first sheet. It now renders with the
  current choice, which also fixes the same trap in the feature wizard’s
  uploads

- **An infraspecific-only edit was silently dropped by the taxonomic
  backbone app** (`R/mod_taxa_update.R`, `R/updates_tables_functions.R`)
  — editing nothing but the infraspecific rank or name came back as *“No
  update performed because no values are different”*, and the form
  opened blank on an infraspecific taxon in the first place

  - Two halves of one naming trap.
    [`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md)
    returns `tax_rank01` and `tax_nam01`, while
    [`update_dico_name()`](https://umr-amap.github.io/cafriplotsR/reference/update_dico_name.md)’s
    arguments are `new_tax_rank1` and `new_tax_name1`. The
    change-detection loop matched argument names against column names,
    so those two never matched anything and the edit was reported as no
    change; the form, meanwhile, read `taxon$tax_rank1` /
    `taxon$tax_name1`, which
    [`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md)
    does not return, so the inputs started empty and clearing an epithet
    registered nothing either
  - The loop now uses an explicit argument → column map, which also
    removes a `grep("tax_rank", ...)` that matched three arguments at
    once

- **Taxa with no recorded author were missing from the cached backbone**
  (`R/cache_backbone.R`) — the download ended with
  `filter(author1 != "ZZ auct.")`, and `NA` propagates through `!=`, so
  [`filter()`](https://dplyr.tidyverse.org/reference/filter.html)
  dropped every taxon whose `author1` was null. Those names were
  unmatchable in the app while
  [`match_taxonomic_names()`](https://umr-amap.github.io/cafriplotsR/reference/match_taxonomic_names.md)
  matched them exactly against the live table, which applies no such
  filter

  - Reported for `"Wilczekra congolensis"`: the genus and both its
    species were absent from the backbone entirely, with no indication
    that anything was missing
  - The filter keeps them now, `ZZ auct.` is still excluded, and the
    rule was extracted into
    [`.shape_backbone()`](https://umr-amap.github.io/cafriplotsR/reference/dot-shape_backbone.md)
    so it is one testable thing rather than a clause at the end of a
    download
  - **The cache version was bumped to 1.1 and is now checked on load.**
    An existing cache is wrong rather than merely old, and would have
    kept the symptom alive invisibly; callers already read `NULL` as
    “download again”, so a stale cache simply re-downloads

- **A genus written with its author went to manual review instead of
  matching** (`R/taxonomic_matching.R`) — `"Centroplacus Pierre"` was
  detected as rank *genus*, and still arrived among the names to review
  with the genus found at 0.59

  - [`.split_name_authors()`](https://umr-amap.github.io/cafriplotsR/reference/dot-split_name_authors.md)
    marks a trailing word as authorship only when it carries a period, a
    bracket or a connecting word. A bare capitalised word stays in the
    name, deliberately: `"Garcinia Kola"` is a mis-capitalised epithet
    and must still match `"Garcinia kola"` exactly. So the author
    travelled into genus-constrained scoring inside the searched string,
    and that is what cost the 0.41
  - Measuring the case showed it was worse than reported —
    `"Diospyros Hiern"` came back as *Diospyros hirta* at 0.62, a
    different species
  - [`.promote_exact_genus()`](https://umr-amap.github.io/cafriplotsR/reference/dot-promote_exact_genus.md)
    runs after the genus-constrained stage: when the best candidate is
    *already* the genus-level row for exactly the parsed genus, the
    genus name did match exactly and is reported as such.
    `"Centroplacus Pierre"` → *Centroplacus* at 1.00, with *Centroplacus
    glaucinus* 0.42 still listed below it
  - **It cannot displace a species.** An earlier attempt looked the bare
    genus up inside the exact stage instead, which fixed Centroplacus
    but regressed `"Garcinia Kolla"` from *Garcinia kola* at 0.77 to the
    genus at 1.00 — a species suggestion vanishing behind a genus, the
    more useful answer lost to the rarer input. Promoting only what
    already ranks first has no such failure mode
  - `"Diospyros Hiern"` is deliberately unchanged: *D. hirta* still
    outranks the genus row, so nothing is promoted and it goes to review
    at 0.62, which is where a name that ambiguous belongs

- **Taxa matched to a synonym showed no traits in the enrichment step**
  (`R/mod_traits_enrichment.R`) —
  `"Dictyandra arborescens Welw. ex Hook.f."`, corrected to *Leptactina
  arborescens*, came back empty from `taxa_traits_wide` while
  [`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md)
  on either name returned plenty. Two independent causes, either of
  which was enough on its own

  - **The fetch asked for the matched id alone.** Trait measurements are
    keyed by the taxon they were recorded on, which may be any member of
    a synonym group — usually the accepted one.
    [`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md)
    widens the id set *before* fetching, through
    [`.resolve_synonyms()`](https://umr-amap.github.io/cafriplotsR/reference/dot-resolve_synonyms.md);
    `include_synonyms = TRUE` does not do this on its own, because
    inside
    [`query_taxa_traits()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa_traits.md)
    the fetch runs first on the ids given verbatim and
    [`resolve_taxon_synonyms()`](https://umr-amap.github.io/cafriplotsR/reference/resolve_taxon_synonyms.md)
    runs after, which regroups what came back but can no longer widen
    the search
  - **The join then used the wrong key.**
    [`query_taxa_traits()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa_traits.md)
    rewrites `idtax` to the accepted id, so measurements always come
    back keyed by the accepted taxon; joining them on `idtax_n` dropped
    every synonym even when the measurement really had been recorded on
    it
  - [`.trait_group_idtax()`](https://umr-amap.github.io/cafriplotsR/reference/dot-trait_group_idtax.md)
    builds the id set from `idtax_n` *and* `idtax_good_n` and expands it
    to the full synonym group, degrading to that pair if the taxa
    database is unreachable rather than failing.
    [`.with_accepted_idtax()`](https://umr-amap.github.io/cafriplotsR/reference/dot-with_accepted_idtax.md)
    adds `idtax_resolved`, the key the measurements actually carry,
    using the same rule as
    [`resolve_taxon_synonyms()`](https://umr-amap.github.io/cafriplotsR/reference/resolve_taxon_synonyms.md)
    — not the `> 1` guard of
    [`.resolve_synonyms()`](https://umr-amap.github.io/cafriplotsR/reference/dot-resolve_synonyms.md),
    since it is the former that drives the relabelling. All four joins,
    wide and long, key on it
  - In the long table, where several inputs resolve to one taxon, the
    matched names are now listed together rather than one picked
    arbitrarily: a measurement belongs to the group, not to one of its
    names
  - `R/mod_taxa_traits_table.R` has the same fetch-side gap and is left
    alone — a different app, where showing only the selected taxon’s own
    measurements may well be what is wanted

- **The Start Matching button never appeared unless all three taxonomic
  columns were chosen** (`R/mod_column_select.R`) — with genus and
  species picked and family left at *(none)*, the button stayed hidden.
  `req()` treats `""` as missing, so requiring the three selectors
  blocked the ordinary case. Only the existence of the inputs is
  required now; the emptiness check below already covers what must
  actually block

- **[`check_hierarchy_consistency()`](https://umr-amap.github.io/cafriplotsR/reference/check_hierarchy_consistency.md)
  accepted a connection that could not answer it**
  (`R/hierarchy_consistency.R`) — `table_taxa.id_parent` was added to
  the **taxa** database by `inst/migrations/taxa_hierarchy.R`. The main
  database carries its own `table_taxa` without that column, so a
  [`call.mydb()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.md)
  connection reached a table of the right name and the wrong shape: the
  function printed its heading, ran one check, and failed on
  `column child.id_parent does not exist`

  - [`.require_taxa_hierarchy()`](https://umr-amap.github.io/cafriplotsR/reference/dot-require_taxa_hierarchy.md)
    now runs first in
    [`check_hierarchy_consistency()`](https://umr-amap.github.io/cafriplotsR/reference/check_hierarchy_consistency.md)
    and
    [`update_taxon_parent()`](https://umr-amap.github.io/cafriplotsR/reference/update_taxon_parent.md).
    One `dbListFields()`, and it separates the two cases it cannot tell
    apart — no `table_taxa` at all means the wrong database and says to
    use
    [`call.mydb.taxa()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.taxa.md);
    a `table_taxa` without `id_parent` names both the main-database copy
    and the possibility that the migration has not been applied to this
    one
  - The documented default was always
    [`call.mydb.taxa()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.taxa.md).
    What was missing was any refusal when a caller passed something else

- **The Query Plots app tore the server down when any one visitor left**
  (`R/shiny_app_query_plots.R`) — its `onSessionEnded` handler called
  [`cleanup_connections()`](https://umr-amap.github.io/cafriplotsR/reference/cleanup_connections.md)
  and `stopApp()` unconditionally. That is correct for a local
  [`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md)
  session, where closing the tab should free the connection and return
  the console, and fatal once hosted: shiny-server runs a single R
  process for every visitor, so the first closed tab ended everyone
  else’s session and dropped their pool

  - Now guarded by
    [`.is_served()`](https://umr-amap.github.io/cafriplotsR/reference/dot-is_served.md),
    exactly as `shiny_app_taxonomic_match()` has been. Under a hosted
    server the handler returns early and the process survives; locally
    nothing changes
  - Found while preparing the SSP Cloud deployment (see
    *Infrastructure*), not in use — the app has only ever run locally,
    where the behaviour was right

- **An unmatched collector made
  [`query_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/query_specimens.md)
  return every specimen** (`R/specimen_query_builder.R`) — a collector
  name that matched no row of `table_colnam` produced no SQL condition
  rather than an unsatisfiable one, so
  `query_specimens(collector = "Dauy")` fell through to a bare
  `SELECT * FROM specimens` and reported the whole table as a successful
  result. A typo in a name quietly meant “give me everything”

  - Both no-match branches, the exact lookup and the interactive
    [`.link_table()`](https://umr-amap.github.io/cafriplotsR/reference/dot-link_table.md)
    one, now return the unsatisfiable `FALSE` that the plot conditions
    have always used. The warning naming the unmatched collector is
    unchanged; what follows it is
    `No specimens found matching the criteria`
  - It stays unsatisfiable when combined with the other filters, so
    `collector = "Nobody", number_min = 10` no longer leaks the results
    of the number filter

- **192 interface strings had no French translation**
  (`inst/translations/translation.json`, `R/mod_step3_mapping.R`) —
  `shiny.i18n` falls back to the English key and warns
  `'...' translation does not exist` for anything absent from the
  translation file, so a French user met untranslated labels sitting in
  the middle of otherwise translated panels. Sweeping every `i18n$t()`
  and `i18n()$t()` call in `R/` against the file found 192 missing keys,
  not the two the warnings happened to name

  - French added for all of them — the backbone-selection prompt and the
    fuzzy-matching progress notice that raised the warnings, and whole
    panes that had been skipped: the observation standardisation step
    and its ontology messages, specimen link creation and preview,
    citation creation in the trait import, taxon synonymy and cascade
    updates, and the DataTables labels (`Show ... entries`,
    `Showing _START_ to _END_`) shared by the individual and specimen
    search tables
  - **One key was unmatchable rather than merely missing** — the notice
    at `R/mod_step3_mapping.R:924` carried the Latin-1 mojibake of
    `'%s' → '%s'`, three garbled characters where the arrow should be,
    left by a save through a Windows codepage. The translation file has
    held the correct arrow all along, so that lookup could never hit
    whatever was added. The source is repaired; the entry needed no
    change
  - Verified by re-running the sweep: every key the package asks for at
    runtime now resolves in both languages. The merge appended only, so
    no existing entry was reformatted or overwritten

- **An uploaded file already holding an `idtax_n` column crashed the
  matching app** (`R/mod_column_select.R`, `R/mod_auto_matching.R`) —
  [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
  writes its results into the user’s own table with a
  [`left_join()`](https://dplyr.tidyverse.org/reference/mutate-joins.html),
  so a file that already carried one of the output column names came
  back with `idtax_n.x` and `idtax_n.y` and no `idtax_n` at all. Every
  later step looks for the unsuffixed name, so the run died the moment
  automatic matching finished, with `object 'idtax_n' not found` raised
  from the Review tab. This is the ordinary case of re-standardising a
  table that a previous run had already annotated

  - The clash is now resolved once, in the column-selection module,
    before anything is joined: a user column named like a pipeline
    output is parked under an `_input` suffix (`idtax_n` →
    `idtax_n_input`, `idtax_n_input2` if that is taken too) and the user
    is told which columns were renamed. Their content is kept, not
    dropped
  - **The full set is protected, not just `idtax_n`** — `idtax_good_n`,
    `matched_name`, `match_method`, `match_score`, `is_synonym`,
    `accepted_name`, `corrected_name` and the five WCVP columns would
    each have failed the same way, some of them earlier and less
    legibly: a pre-existing `is_synonym` breaks the `corrected_name`
    mutation rather than the review step
  - **The rename happens upstream of the matching module, not inside
    it**, because the selected name column may itself be a reserved
    name. Renaming the data alone would leave `column_name` pointing at
    a column that no longer exists, and the traits enrichment module
    reads that same name;
    [`mod_column_select_server()`](https://umr-amap.github.io/cafriplotsR/reference/mod_column_select_server.md)
    returns both, so it is the one place they can be kept in step
  - Export follows the rename: `original_data` is now the post-selection
    table, so *exclude original columns* still drops a renamed column
    instead of leaving it behind. `taxonomic_name_combined` is excluded
    from that drop, which is what the previous wiring did by accident
    and is worth keeping — dropping it would leave the user with no
    trace of the name that was matched

- **443 links were typed `reference_plot` when they are
  `referenced_individual`**
  (`inst/migrations/reference_plot_mistyped_links.R`) — the migration
  above read the 74 rows carrying an `id_liste_plots` as the whole
  population of the `reference_plot` label. It was not. 517 rows carried
  the string, all written on 2026-01-06 in one session, under one label
  meaning two different things. The other 443 have an `id_n` and no
  plot: one specimen serving as the identification reference for several
  trees of one plot — specimen 39793 for four trees of somalomo002,
  specimen 39789 for seven of somalomo004. That is individual-level
  data, and it is what `referenced_individual` already means

  - The backfill phase reported them as anomalies and stamped them
    anyway, giving them a plot-scope type while they hold an `id_n` —
    the exact combination
    [`.check_link_scope()`](https://umr-amap.github.io/cafriplotsR/reference/dot-check_link_scope.md)
    rejects. That phase now returns `FALSE` and stops instead, so a
    restored backup cannot repeat it
  - **The mistyping moved no determination.** Priority 10 only outranks
    a link whose `id_linktype` is NULL, and no individual holding a
    mistyped link also held one of those
  - **The correction is the step that could have moved one.** Retyping
    raises those links from 10 to 50, which cannot cost them a
    determination — `type_individual` still outranks at 100 — but turns
    a loss against an existing `referenced_individual` link into a tie
    broken by determination date.
    `report_reference_plot_mistyped_impact()` ranks every affected
    individual’s links both ways and lists those whose winning specimen
    changes; it runs as phase 1 of the migration and reported none
  - Both `id_linktype` and `type` are set, since the free-text column is
    what the earlier backfill keyed on. The migration refuses outright
    if any row carries both an individual and a plot, where neither
    reading would apply
  - Migration `inst/migrations/reference_plot_mistyped_links.R`,
    `dry_run = TRUE` by default. **Applied 2026-09-01**, directly after
    the migration that caused it. Verified: no `reference_plot` row
    carries an `id_n`, 74 remain and every one has a plot, and `type`
    and `id_linktype` agree on every link in the table

- **The taxonomic matching vignettes documented columns and values the
  app has never produced** (`vignettes/taxonomic-app.Rmd`,
  `vignettes/taxonomic-app-fr.Rmd`) — nothing in the package misbehaved,
  but anyone writing code against the documented output was writing
  against a specification that did not exist. Each claim is now checked
  against `R/taxonomic_matching.R`, `R/mod_auto_matching.R`,
  `R/mod_name_review.R` and `R/mod_results_export.R`

  - **`match_method`** was documented as `exact_species`, `exact_genus`,
    `exact_family` and `exact_class`. The engine writes none of them:
    all four exact tiers record `exact`, and the rank that matched is
    held separately in `tax_level`. The values a user can actually see
    are `exact`, `genus_constrained`, `fuzzy` and `no_match` from
    matching, plus `manual` and `unresolved` set on the Review tab. A
    filter on `match_method == "exact_species"` silently returned
    nothing
  - **The WCVP columns were named wrongly.** The vignettes promised
    `wcvp_plant_name_id` and `wcvp_accepted_plant_name_id`; the app
    attaches `wcvp_taxon_name`, `wcvp_family`, `wcvp_taxon_authors` and
    `wcvp_taxon_status`. More consequentially, enabling WCVP **replaces
    `corrected_name`** with the WCVP name wherever WCVP holds the taxon,
    which nothing said — a reader could reasonably have believed
    `corrected_name` always came from the internal backbone.
    `name_source` records which reference supplied each value and is the
    column to check
  - **`family` and `genus` were listed as output columns.** They are not
    produced; the internal `tax_gen` and `tax_fam` never surface under
    those names
  - **The Export tab was said to offer a WCVP column group.** Three
    groups toggle — matched IDs, corrected names, match metadata. WCVP
    columns are appended when the option was enabled and travel with the
    export regardless
  - **The match-quality bands did not match the interface.** The prose
    gave 0.8 and 0.5 as the thresholds worth acting on, while the app
    colours from 90 % and 70 %, so a reader comparing the two saw
    different advice in each

- **The served app no longer offers an offline button that cannot work**
  (`R/shiny_app_taxonomic_match.R`) —
  [`app_taxonomic_match()`](https://umr-amap.github.io/cafriplotsR/reference/app_taxonomic_match.md)
  passed `allow_offline = TRUE` unconditionally, but the button renders
  only when
  [`cache_exists()`](https://umr-amap.github.io/cafriplotsR/reference/cache_exists.md),
  which looks in `tools::R_user_dir("CafriplotsR", "cache")` on the
  machine running R. In a container that directory starts empty and
  `deployment/taxonomic_match/Dockerfile` never seeds it, so on a fresh
  pod the button was absent — then appeared, for everybody at once, as
  soon as any single visitor populated the cache in the shared single R
  process. The login screen therefore differed between visitors for no
  reason they could see

  - `allow_offline` is now `!.is_served()`. Nothing is lost by it:
    offline mode caches the backbone on the user’s *own* machine to
    survive a bad link to the database, which a hosted app cannot do on
    a visitor’s behalf, and working without an account is already
    covered there by the public read-only login

- **The public-access path is translated**
  (`inst/translations/translation.json`) — all eight of its strings were
  absent from the translation file, including the
  `"Connect as public user"` button itself, the `"Read-only access:"`
  heading and the notice saying what the account can and cannot do.
  `shiny.i18n` falls back to the key, so on the hosted app — which sets
  `CAFRI_LANGUAGE=fr` — the entire credential-free route rendered in
  English to a French-speaking visitor, on the one screen offering no
  other way in

  - The two offline strings whose French had been typed without accents
    (`referentiel`, `telecharger`) are repaired, and the sidebar’s
    `"Output options"` heading, also untranslated, is added

- **The generated R snippet no longer prints the public account’s
  credentials** (`R/mod_taxa_r_code.R`) —
  [`.build_combined_taxa_code()`](https://umr-amap.github.io/cafriplotsR/reference/dot-build_combined_taxa_code.md)
  wrote `call.mydb(user = "CafriP_public", pass = "...")` into the
  copyable workflow script whenever the visitor had connected publicly,
  which handed the credential to every visitor of the hosted app and to
  anyone they passed the snippet on to. The snippet is a starting point
  for work in R, and work in R is done under one’s own account, so both
  branches now show the interactive
  [`call.mydb()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.md)
  form; the public branch adds a line saying an account of one’s own is
  needed to run it

- **`docs/PUBLIC_ACCESS_PLAN.html` removed from the published site**,
  along with its 12 entries in `docs/search.json`. It carried the public
  password in full and was served from the pkgdown site. The page also
  described an access model that the P0 remediation has since superseded

- **`description` could not be updated through
  [`update_records()`](https://umr-amap.github.io/cafriplotsR/reference/update_records.md)**
  (`R/updates_tables_functions.R`) — `get_table_columns()` returns a
  hardcoded column list for `specimens`, and `description` was missing
  from it. `update_records(table_type = "specimens")` therefore reported
  it as an unrecognised column, dropped it, and — since it was usually
  the only column being written — aborted with “No updatable columns
  found in data”. The column is now listed, bringing
  [`update_records()`](https://umr-amap.github.io/cafriplotsR/reference/update_records.md)
  to full parity with
  [`.specimen_editable_fields()`](https://umr-amap.github.io/cafriplotsR/reference/dot-specimen_editable_fields.md),
  the list the deprecated
  [`update_specimen_fields()`](https://umr-amap.github.io/cafriplotsR/reference/update_specimen_fields.md)
  accepted

- **The interactive matching prompt asked for a number without saying
  which one** (`R/link_table_functions.R`) — when a
  [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  filter value does not match exactly,
  [`.find_cat()`](https://umr-amap.github.io/cafriplotsR/reference/dot-find_cat.md)
  prints the near misses and asks the user to pick one. The table it
  printed carried two bare integer columns: a row-number column called
  `ID`, and the lookup table’s own key — `id_country`, `id_method`,
  `id_trait` — with nothing distinguishing them. `country = "Gab"`
  offered a list where both `ID` and `id_country` were plausible
  readings of “type a number”

  - The column to type is now called `Choice`, comes first, is bold, and
    the table is captioned “Type the number in the **Choice** column,
    not the id”
  - The searched column is shown under its own name (`country`,
    `method`, `trait`) instead of `comp_value`,
    [`.find_cat()`](https://umr-amap.github.io/cafriplotsR/reference/dot-find_cat.md)’s
    internal name for it, and the `perfect_match` flag is no longer
    shown at all — it is always `FALSE` at this prompt, since an exact
    match never reaches it
  - **The prompt said “Type a number (1-10)” on every page**, but the
    numbering is continuous across pages: pressing ENTER on a 25-match
    list showed rows numbered 11-20, and 1-10 were no longer on screen.
    It now names the range actually displayed and says how many matches
    there are in total
  - The choice number still indexes `sorted_matches` exactly as before,
    so every caller that slices the returned table by it is unaffected.
    The display construction is split out into `.find_cat_display()`,
    which is testable without the
    [`readline()`](https://rdrr.io/r/base/readline.html) loop; 14
    assertions in `tests/testthat/test-link-table.R`

- **A filter that matched nothing returned every plot instead of none**
  (`R/functions_manip_db.R`) — `PlotFilterBuilder$filter_country()` and
  `filter_method()` resolve a readable name to an id before filtering on
  it. When the name matched no row of `table_countries` or
  `methodslist`, both warned and then `return(self)` — dropping the
  condition entirely. `query_plots(country = "Atlantis")` therefore ran
  with no country condition at all and returned every plot the user was
  allowed to see, which reads as a successful query rather than as a
  mistake

  - Five paths were affected: the interactive and non-interactive
    branches of `filter_country()` and `filter_method()`, and the
    interactive branch of `filter_plot_name()`. All five now add an
    unsatisfiable condition through the new private `add_impossible()`,
    so an unmatched value returns no plots and the warning is borne out
    by the result
  - The non-interactive branches of `filter_plot_name()` and
    `filter_locality()` never had the bug: they match against
    `data_liste_plots` directly, so an unmatched name already yielded
    nothing

- **[`try_open_postgres_table()`](https://umr-amap.github.io/cafriplotsR/reference/try_open_postgres_table.md)
  opened a second connection it never used** (`R/connections_db.R`) —
  the function took a connection as its `con` argument and then called
  [`call.mydb()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.md)
  on its first line, assigning the result to a local `mydb` that nothing
  read. On a session without cached credentials that meant a credential
  prompt (or a connection attempt) triggered by a function that had
  already been handed a working connection, including from inside
  `filter_country()`. The dead line is gone

- **[`print_table()`](https://umr-amap.github.io/cafriplotsR/reference/print_table.md)
  no longer kills a Shiny app by taking over the RStudio Viewer**
  (`R/helpers.R`) — running any query in
  [`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md)
  that returned fewer than 100 rows froze the app. The console showed
  the query succeeding — `Query completed`, `Found 1 plot(s)`,
  `Selected 1 plots: 1188` — and then
  `All connections closed and credentials cleared`, with the Results tab
  never rendering

  - [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    calls
    [`print_table()`](https://umr-amap.github.io/cafriplotsR/reference/print_table.md)
    on its result whenever `nrow(res) < 100`
    (`R/functions_manip_db.R:688`). That builds a `kableExtra` HTML
    table and [`print()`](https://rdrr.io/r/base/print.html)s it, which
    in RStudio navigates the Viewer pane — the pane the app is running
    in. The websocket closed, so the session died mid-flush: the
    observers already scheduled finished and logged, no output on the
    newly selected tab ever rendered, and `session$onSessionEnded()` ran
    [`cleanup_connections()`](https://umr-amap.github.io/cafriplotsR/reference/cleanup_connections.md).
    From the user’s side the app simply stopped responding
  - [`print_table()`](https://umr-amap.github.io/cafriplotsR/reference/print_table.md)
    now returns invisibly when
    [`shiny::getDefaultReactiveDomain()`](https://rdrr.io/pkg/shiny/man/domains.html)
    is non-`NULL`, so it prints from the console exactly as before and
    stays out of the way inside an app. The guard sits in
    [`print_table()`](https://umr-amap.github.io/cafriplotsR/reference/print_table.md)
    rather than at the call site because the same trap was reachable
    from
    [`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md)
    (`R/taxonomic_query_functions.R:702`, `:1034`) and the specimen
    queries (`R/functions_manip_db.R:3221`, `:3233`), which the
    taxonomic and specimen apps call

- **DT export buttons now actually render**
  (`R/mod_plot_metadata_viewer.R`, `R/mod_results_display.R`,
  `R/mod_taxa_search.R`, `R/mod_citation_panel.R`) — five tables set
  `dom = "Bfrtip"` and listed `buttons = c("copy", "csv", "excel")`
  without declaring `extensions = "Buttons"`. DataTables silently
  ignores an unregistered `B` in `dom`, so the copy/CSV/Excel buttons
  were never drawn and nobody got an error saying why

  - The column-documentation table also asked for `B` but configured no
    buttons; it gets the same copy/CSV/Excel set as its neighbours
  - `mod_citation_panel.R` spelled the argument `extension =`, which
    only worked through R’s partial matching; corrected to
    `extensions =`

- **Feature Wizard — the same mode can be chosen again after changing
  the plot selection** (`R/mod_feat_step2_choose_mode.R`,
  `R/shiny_app_feature_wizard.R`) — selecting a plot, choosing a mode,
  going back to step 1, selecting another plot and choosing the *same*
  mode again left Next disabled with no way out. Choosing a different
  mode worked, which made it look arbitrary

  - The wizard clears its copy of the mode whenever the plot selection
    changes — rightly, since everything downstream was built for the old
    plots. Step 2 kept its own copy, so clicking the same card set a
    `reactiveVal` to the value it already held, which notifies nobody:
    the wizard never heard about the choice and `rv$operation_mode`
    stayed `NULL`, which is what `can_proceed()` reads. The step still
    displayed “Selected: Add Plot Features. Click Next to continue.”
    beside a Next button that refused
  - Step 2 now takes a `reset` reactive and clears its selection, and
    its card highlighting, when the plot selection changes, so the next
    click is a real change. Step 3 clears prepared data on the same
    signal, where the same trap was waiting one step later: preparing
    identical data a second time (plots A → B → A) would not have
    reached the wizard either

- **Feature Wizard, Validation — the “already in the database” check now
  says which comparison it made** (`R/mod_feat_step5_validation.R`) —
  the check treats a row carrying a census and a row carrying none
  differently, but reported both under one message naming the census,
  which misdescribed half of what it found

  - A row with a census is a repeat only of a measurement recorded
    **during that same census**; a row with none — a position, a
    quadrat, anything the census link policy keeps off a campaign — is a
    repeat of **any** value recorded for that feature on that
    individual, there being no campaign to narrow it to. Both were
    already computed this way; only the reporting conflated them
  - The two are now counted and worded separately, and the preview’s
    `issue` column says “already recorded in the database for this
    census” or “…for this individual” accordingly. The removal checkbox
    offers the union, as before
  - The matching moved out of the validation observer into
    [`.existing_measurement_rows()`](https://umr-amap.github.io/cafriplotsR/reference/dot-existing_measurement_rows.md),
    which is vectorised and covered by 27 assertions. The per-row loop
    it replaces re-subset two data frames for every row: at the reported
    scale of 2,459 rows the whole comparison now takes 0.03 s
  - One EN/FR pair added to `inst/translations/translation.json`

- **Feature Wizard, Choose Mode — clicking an operation card now
  registers visibly** (`R/mod_feat_step2_choose_mode.R`,
  `R/shiny_app_feature_wizard.R`) — selecting a card set a 2px border
  and a pale tint, easy to miss among eight cards taller than the
  viewport, and the confirmation and the Next button both sat below the
  fold

  - The chosen card takes a 3px border, a tint, a drop shadow and a
    circled check mark in its corner; the other seven fade to 45%
    opacity with light grayscale, and restore on hover so re-choosing
    still reads normally. Card titles carry a permanent right padding so
    the badge never reflows the heading
  - The nav buttons are scrolled into view, but only when they are
    actually off screen, and after a short delay so the confirmation is
    on the page before the browser measures
  - The Next button pulses while the current step is satisfied — on
    every step, not only this one
  - [`.mode_selection_js()`](https://umr-amap.github.io/cafriplotsR/reference/dot-mode_selection_js.md)
    was extracted from the observer so the generated JavaScript can be
    asserted, including with `node --check`
  - No new translation strings: both confirmation strings already
    existed

- **Feature Wizard, Add Measurements — the “Link to census” box now
  reflects what was actually mapped**
  (`R/mod_feat_step3_measurements.R`) — the box pre-selected the latest
  census for every plot no matter what the file contained, so a
  position-only import arrived at the write step carrying a census it
  had no business carrying

  - Pre-selection is now driven by the policy: when none of the mapped
    features belong to a census nothing is pre-selected, and the box
    says so. The selection is only revised when the mapped set genuinely
    crosses that boundary, so a hand-picked census is never wiped by an
    unrelated dropdown change
  - Features the policy excludes are named under the selector —
    “Recorded for the tree itself, not attached to a census” — rather
    than being silently dropped later
  - [`.apply_wide_mapping()`](https://umr-amap.github.io/cafriplotsR/reference/dot-apply_wide_mapping.md)
    and
    [`.apply_long_mapping()`](https://umr-amap.github.io/cafriplotsR/reference/dot-apply_long_mapping.md)
    clear the link on those rows before the data leaves the step, so
    what the screen shows and what is prepared agree
  - A collapsed “What linking to a census changes” panel states the
    three consequences, each traced to the code that causes it: one
    column per campaign from
    [`aggregate_numeric_features_dt()`](https://umr-amap.github.io/cafriplotsR/reference/aggregate_numeric_features_dt.md),
    the census date from
    [`enrich_census_info()`](https://umr-amap.github.io/cafriplotsR/reference/enrich_census_info.md),
    and pairing by
    [`compute_growth()`](https://umr-amap.github.io/cafriplotsR/reference/compute_growth.md),
    which greps `^stem_diameter_census_\d+$` and needs at least two
  - **Fixes a pre-existing blocker**: the Apply button lived inside the
    census selector, which rendered nothing when the selected plots had
    no census at all — measurements for those plots could not be
    prepared. It now always renders
  - Ten EN/FR pairs added to `inst/translations/translation.json`

- **Census links are now decided by policy on every write path**
  (`R/feature_census_link.R`, `R/mod_feat_step6_import.R`,
  `R/census_import_transaction.R`) — a measurement whose feature does
  not belong to a campaign is no longer stamped with `id_sub_plots`.
  Mapping a `quadrat` or a `position_x` in the Add Measurements step
  used to write a census-linked position, which
  `query_plots(show_multiple_census = TRUE)` then pivots into
  `quadrat_census_1`, `quadrat_census_2` … repeating one unchanging
  value as though the stem had been re-located at each campaign

  - [`.unlink_never_features()`](https://umr-amap.github.io/cafriplotsR/reference/dot-unlink_never_features.md)
    clears the link on every row the policy calls `"never"` and names
    the features it left out;
    [`.never_linked_features()`](https://umr-amap.github.io/cafriplotsR/reference/dot-never_linked_features.md)
    answers the same question for callers deciding what to *offer*
    rather than what to *write*
  - [`.execute_measurements_import()`](https://umr-amap.github.io/cafriplotsR/reference/dot-execute_measurements_import.md)
    re-reads the policy from `traitlist.census_link` immediately before
    building its records, so the screen cannot decide it
  - [`.execute_census_import()`](https://umr-amap.github.io/cafriplotsR/reference/dot-execute_census_import.md)
    now calls the shared helper instead of its own inline copy — the
    only path that already enforced this. Behaviour there is unchanged

- **[`query_colnam()`](https://umr-amap.github.io/cafriplotsR/reference/query_colnam.md)**
  — fixed collector search in
  [`launch_specimen_identification_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_specimen_identification_app.md)
  manual mode failing with `` `.con` is absent but must be supplied ``.
  The pattern-search branch built its SQL via
  [`paste0()`](https://rdrr.io/r/base/paste.html) and passed it to
  [`glue::glue_sql()`](https://glue.tidyverse.org/reference/glue_sql.html)
  without the required `.con` argument; it now uses proper `glue_sql()`
  parameter interpolation with `.con = mydb`, which also closes a
  SQL-injection gap (the collector name was previously spliced directly
  into the query string).

- **[`update_ident_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/update_ident_specimens.md)**
  — applying an update in the specimen identification app (manual or
  batch mode) no longer appears to freeze the app. The function’s
  internal
  [`query_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/query_specimens.md)
  calls used the default `show_html = TRUE`, which prints an HTML
  `kableExtra` table via the RStudio Viewer/browser; when the app itself
  runs in that same Viewer pane, this hijacked it away from the live
  Shiny session right after the database write succeeded, making the app
  look dead. Both calls now pass `show_html = FALSE`, matching the
  convention already used elsewhere in the app.

- **`output_styles_helpers.R` / `.extract_individuals_table()`** —
  `idtax_individual_f` is now always preserved in the individuals output
  table alongside `id_n`, regardless of output style. Previously this
  linking column was silently dropped during style processing,
  preventing downstream citation lookup in the Shiny app.

- **`mod_taxonomic_validator`** — clicking “Confirm Selection” no longer
  resets the Action column or misclassifies previously accepted rows as
  rejected. The fix separates the display data (`validated_data`) from
  the confirmed output (`final_validated_links`): confirming no longer
  overwrites the table’s data, so row indices used by `user_decisions`
  remain stable.

- **`mod_link_executor` /
  [`.add_link_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/dot-add_link_specimens.md)**
  — duplicate links (same `id_n` + `id_specimen` + `id_linktype`) are
  now prevented at two levels: internal duplicates within a new batch
  are removed before insertion, and the existing-DB check now matches on
  all three key columns instead of only `id_n` + `id_specimen`.

- **A trait not measured at the selected census vanished without a
  word** (`R/individual_features_function.R`) —
  `query_plots(show_multiple_census = FALSE)` keeps one census per plot,
  and
  [`filter_to_census()`](https://umr-amap.github.io/cafriplotsR/reference/filter_to_census.md)
  chooses it **per plot, across all traits at once**. Tree height is
  typically measured at the first census or two and not re-measured, so
  on a plot with four censuses every height row was dropped — and
  because the wide pivot builds columns from trait/census combinations
  that carry data, the result had no `tree_height` column at all rather
  than a column of `NA`. That is indistinguishable from a plot where
  height was never measured

  - The filtering itself is unchanged and deliberate: no value from
    another census is carried into a column labelled with this one. What
    was missing was any notice, so every dropped trait is now named,
    with the remedy on the next line:
    `Dropped 4 traits with no measurement at the selected (last) census: "crown_width", "flag5_rainfor", "height_of_first_branch", "tree_height"`
    /
    `Keep them with show_multiple_census = TRUE or census_strategy = "mean"`.
    At `"debug"` each trait also reports the censuses where it does
    exist
  - [`filter_to_census()`](https://umr-amap.github.io/cafriplotsR/reference/filter_to_census.md)
    now dates the census-linked measurements once and reuses that
    ordering for both the selection and the report, so the two cannot
    disagree. Row counts and the census chosen are identical to before
  - Height and diameter were never actually lost:
    `output_style = "full"` returns them for every census in the
    `height_diameter` table, which is built from an unfiltered fetch
  - 12 assertions across 7 tests in
    `tests/testthat/test-census-filter-dropped-traits.R`, including that
    the report stays silent when every trait survives and that
    non-census measurements pass through untouched

- **`update_records(table_type = "individuals")` now actually writes
  trait corrections instead of only reporting them**
  (`R/updates_tables_functions.R`) — `detect_feature_changes()` already
  resolved a trait-name column (e.g. `quadrat`) to the individual’s
  current single measurement and reported how many rows would change,
  but `execute_feature_updates()` was a stub that printed “Feature
  updates not implemented” and did nothing. Correcting a trait therefore
  meant bypassing this path entirely: querying
  `query_individual_features(format = "long")` by hand, joining it back
  to find `id_trait_measures`, and calling
  `update_records(..., table_type = "individual_features")` on that
  instead

  - `detect_feature_changes()` now also resolves `id_trait_measures` and
    the trait’s `valuetype` per individual, and returns the row-level
    comparison rather than a bare count. `execute_feature_updates()`
    feeds that straight into the existing `execute_direct_updates()` —
    the same backup-then-write path already used for
    `table_type = "individual_features"` — picking `traitvalue` vs
    `traitvalue_char` via
    [`.upd_value_column()`](https://umr-amap.github.io/cafriplotsR/reference/dot-upd_value_column.md)
  - Scope is deliberately narrow: only an existing single measurement is
    corrected. An individual with no existing measurement for that trait
    is reported and left untouched rather than inserted, since that
    would need `id_sub_plots` and other context this path doesn’t have —
    insert with
    [`add_traits_measures()`](https://umr-amap.github.io/cafriplotsR/reference/add_traits_measures.md)
    instead. An individual with more than one measurement for the trait
    still aborts with the existing “value is an AGGREGATION” guidance,
    unchanged
  - Net effect:
    `update_records(data.frame(id_n = ..., quadrat = ...), table_type = "individuals", execute = TRUE)`
    now does the correction directly, with no manual `id_trait_measures`
    lookup required

#### Infrastructure

- **`RSQLite` moves from Suggests to Imports** - project files of the
  taxonomic matching app are SQLite databases. The hosted app’s image
  installs Imports only, so it picks `RSQLite` up at its next build

- **`data_individuals.tag_label`** (`inst/migrations/tag_label.R`,
  applied 2026-10-13) - a text column holding the tag as written in the
  field, on `data_individuals` and `followup_updates_individuals`,
  backfilled from `tag::text`. Two `CHECK`s keep it trimmed and, when it
  reads as a number, equal to `tag`; a trigger fills or re-derives it
  when code writes `tag` alone; an index on
  `(id_table_liste_plots_n, tag_label)` serves the census match. Rows
  whose zero was already lost cannot be recovered by the backfill and
  are corrected by hand from the field sheets

- **`inst/scripts/draw_database_structure.R` draws both databases from
  the live catalogue** - replaces `get_database_fk()` (see Breaking
  Changes). The old diagram covered ten hard-coded tables of the main
  database and their declared keys only; the script reads `pg_catalog`
  each time it runs, so it does not go stale as the schema changes

  - Draws `plots_transects` and `rainbio` side by side, tables coloured
    by domain, with approximate row counts
  - Shows three kinds of link: declared foreign keys (solid), undeclared
    joins the package relies on (dashed grey, from `LINK_HINTS` plus
    column-name matching), and `idtax_n` links across the two databases
    (dashed red). Most joins in `R/` use columns with no FOREIGN KEY
    constraint, so declared keys alone left most tables unconnected
  - `include = CORE_TABLES` gives a compact overview; `columns = "all"`
    lists every column with its type; `out_file` saves SVG, PNG or PDF
  - Audit (`followup_*`), scratch and backup tables, and the stale
    `table_taxa` copy on the main database, are left out by default
  - `rsvg` added to Suggests (PNG/PDF output); `dm` removed from
    Suggests, as nothing else used it

- **Six indexes on the columns that link plot data back to a plot**
  (`inst/migrations/fk_indexes_plot_scope.R`, applied) - one per child
  table. A row-level security predicate is evaluated per row, so the
  child-table policies would have been a sequential scan per query
  without them

  - `inst/scripts/check_plot_access_cost.R` measured the predicate at
    both ends of the grant range before anything was enforced. The
    finding worth keeping: **cost tracks the number of hops between a
    row and its plot, and the floor scales with table size** - a 0-hop
    predicate on `data_ind_measures_feat` (476,701 rows) costs 71 ms at
    2,036 plots, not the 3 ms measured on `data_liste_plots` (2,194
    rows)

- **`data_ind_measures_feat` carries its own plot key**
  (`inst/migrations/denormalise_ind_measures_plot.R`, applied) - the
  largest child table reached its plot in two joins, through
  `data_traits_measures` and `data_individuals`. It now has
  `id_table_liste_plots`, backfilled for all 476,701 rows, so its policy
  is a direct comparison

  - `data_traits_measures` has a similar denormalised column and its
    policy deliberately does **not** use it: it is `NULL` on 256,179
    rows and disagrees with the individual on 8,575. That policy routes
    through `data_individuals`

- **Foreign keys and an orphan cleanup on the plot tables**
  (`inst/migrations/fk_subplot_plot_integrity.R`,
  `inst/migrations/delete_orphan_plot_rows.R`, both applied) -
  `data_liste_sub_plots.id_table_liste_plots` and
  `data_traits_measures.id_data_individuals` had no constraint, so rows
  could point at plots that did not exist. Rows nothing could attribute
  to a plot were exported to CSV and deleted first, since under the
  policies above they would have become invisible to everyone but the
  owner

- **132 offline assertions over the policy SQL**
  (`R/plot_scope_policies.R`,
  `tests/testthat/test-plot-scope-policies.R`) - the predicates live in
  `R/` rather than in the migration because enabling row-level security
  with a wrong policy fails silently: it hides rows or blocks writes,
  and the owner sees neither. The tests pin every route, that `SELECT`
  reads the full grant list while writes read the `can_write` list, that
  no child policy keys on `can_delete`, and that every `UPDATE` policy
  carries `WITH CHECK` as well as `USING`

- **The plot tables now enforce that a subplot belongs to a plot**
  (`inst/migrations/delete_orphan_plot_rows.R`,
  `inst/migrations/fk_subplot_plot_integrity.R`, both applied
  2026-09-28) — `data_liste_sub_plots.id_table_liste_plots` and
  `data_traits_measures.id_table_liste_plots` each name a plot and
  neither had a foreign key, so nothing had been stopping either from
  holding an id that does not exist. 890 subplot rows were in exactly
  that state, and would have become invisible to everyone but the table
  owner the moment row-level security reached the table — a policy
  follows a key, and a key that names nothing matches no policy

  - Removed first, after export to CSV: 890 `data_liste_sub_plots` rows
    (23 with no plot id, 867 naming a plot absent from
    `data_liste_plots`), the 139 `data_subplot_feat` rows hanging off
    them, and 3 `data_traits_measures` rows with no individual. None was
    recoverable — the 23 carry `original_subplot_name` values
    `GD0301`-`GD0314` matching no plot name, 189 of the 193 missing plot
    ids appear in no table including `followup_updates_liste_plots`, and
    the 3 measurements carry no `original_tag_plot` to name the tree.
    The CSVs are under `%LOCALAPPDATA%\cafri_deleted_rows\<timestamp>\`
  - Then constrained: both foreign keys `ON DELETE NO ACTION`, matching
    every other plot key, so deleting a plot that still has subplots
    fails rather than cascading silently — the cascade stays explicit
    and counted in
    [`safe_delete_plot()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_plot.md).
    `data_liste_sub_plots.id_table_liste_plots` is additionally
    `NOT NULL`, since a foreign key alone still permits NULL and NULL
    was half the problem
  - **What you may notice.**
    [`add_subplot_features()`](https://umr-amap.github.io/cafriplotsR/reference/add_subplot_features.md)
    asks “Remove features not linked to plot?” when a row has no plot
    id. Answering *no* used to insert it with a NULL plot — which is how
    those 23 rows were created — and now raises a not-null violation
    instead. Both Shiny wizards pass `interactive = FALSE` and drop such
    rows automatically, so neither is affected; this only reaches
    someone calling the function from the console
  - **The cause was never found, and that is why the constraint
    matters.** Plot deletion was ruled out:
    [`safe_delete_plot()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_plot.md)
    is the only path that deletes plots and it removes subplots first,
    so a failure there strands the opposite orphan. The plot import was
    ruled out:
    [`import_plot_metadata()`](https://umr-amap.github.io/cafriplotsR/reference/import_plot_metadata.md)
    holds one transaction across the plot insert and the
    [`add_subplot_features()`](https://umr-amap.github.io/cafriplotsR/reference/add_subplot_features.md)
    calls and passes its checked-out connection down. The 867 rows are
    from 2025, their missing plot ids running in contiguous blocks —
    1998-2000 with 44 subplots each, 2453-2473 with 10 — which reads as
    one bulk operation writing subplots whose plots never persisted.
    Whatever it was, a constrained column now refuses it at the moment
    of the write
  - Verified end to end by `inst/scripts/verify_write_paths.R`, which
    inserts through the real code paths inside a rolled-back
    transaction: all five write targets succeed, and each constraint is
    proven to reject the bad row **by matching the error text** rather
    than by treating any error as success

- **Writes to the plot tables no longer go through `COPY`**
  (`R/db_append.R`, 13 call sites) — RPostgres implements
  `dbWriteTable(append = TRUE)` and `dbAppendTable()` with
  `COPY ... FROM STDIN`, and PostgreSQL refuses `COPY FROM` on any table
  where row-level security applies to the current user: *“COPY FROM not
  supported with row level security. Use INSERT statements instead.”*
  The table owner is exempt, which is the only reason this has never
  bitten — almost every write to this database is made by `dauby`, who
  owns all 38 tables. It would have bitten every account in
  `plots_transects-rw` the moment RLS reached the child tables, and it
  would have looked like a broken import rather than a permission model

  - [`.db_append_table()`](https://umr-amap.github.io/cafriplotsR/reference/dot-db_append_table.md)
    is the “use INSERT statements instead”: parametrised multi-row
    `INSERT`, columns matched to the table by name as `dbWriteTable()`
    does, values bound rather than interpolated. One statement per chunk
    rather than per row, because a round trip per row against a remote
    managed instance turns a ten-thousand-row import into minutes of
    latency; placeholders are laid out column-major so the parameter
    list is one [`as.list()`](https://rdrr.io/r/base/list.html) per
    column instead of a loop over every cell, and chunk size is derived
    from the column count to stay under PostgreSQL’s limit of 65535
    bound parameters
  - Given a `pool`, one connection is held for the whole call. A pool
    hands out a connection per operation, so a multi-chunk insert would
    otherwise spread across backends and a failing chunk would leave the
    earlier ones committed — `COPY` was one statement on one connection,
    and this matches it
  - The 13 sites cover all seven plot-scoped tables: `R/add_functions.R`
    (plots, subplots, subplot features, individuals, measurement
    features), `R/import_individuals_with_transactions.R`
    (`data_traits_measures`), `R/mod_feat_step6_import.R` (three),
    `R/mod_census_information.R`, `R/observations_standardization.R`,
    `R/specimen_linking_functions.R`, `R/stem_status_functions.R`. No
    behaviour changes while RLS is off, so this is safe to run on well
    before any policy exists
  - 23 assertions in `tests/testthat/test-db-append.R`, most of them on
    the placeholder arithmetic: a mistake there would write every value
    into the wrong column, silently

- **Groundwork for row-level security on the plot child tables**
  (`inst/migrations/`) — P4.2 and P4.4 of
  `inst/docs/PLAN_SECURITY_REMEDIATION.md`: RLS guards the 2,194-row
  `data_liste_plots` while 3.2 M rows underneath it are unfiltered, and
  `data_traits_measures` carries its own copy of the coordinates, dates
  and collectors. Three migrations prepare the ground without changing
  what anyone can see, each rehearsing by default

  - `fk_indexes_plot_scope.R` builds the six missing indexes on the
    columns that reach a plot. Four are declared foreign keys;
    PostgreSQL indexes the referenced side and never the referencing
    side, so every “rows belonging to these plots” lookup is a
    sequential scan today — measured at 75 ms and 24,219 buffer reads on
    `data_traits_measures`, 116 ms two-hop. `CONCURRENTLY`, so no lock
    and no transaction, re-runnable, and it aborts if an earlier failed
    build left an invalid index behind. Worth applying on its own merits
    whatever is decided about RLS
  - `plot_scope_orphans.R` resolves the rows a policy could not find. A
    policy follows a key, so a NULL key matches nothing and the row
    becomes invisible to everyone including its owner: 23
    `data_liste_sub_plots` rows have no plot and 3
    `data_traits_measures` rows have no individual. It infers a
    subplot’s plot where every measurement on it agrees, and reports the
    ambiguous cases rather than guessing — attributing a row to the
    wrong plot is attributing it to the wrong team. An `OR key IS NULL`
    clause in the policy would have been the easy fix and would have
    made every future orphan world-readable
  - **The audit corrected the plan’s stated fix.** P4.4 offered RLS
    keyed on `data_traits_measures.id_table_liste_plots` as the faster
    option; that column is NULL on 256,179 rows whose individual *does*
    have a plot, and names a different plot from the individual on 8,575
    more. Keyed on it, 256,179 rows would go dark and 8,575 would be
    scoped to the wrong plot’s grant list — the fix would create an
    exposure of its own. The key is `id_data_individuals`, non-null on
    2,053,478 of 2,053,481 rows and a real foreign key

- **The Query Plots app can be deployed on SSP Cloud**
  (`deployment/query_plots/`, `inst/app/query_plots/app.R`,
  `.github/workflows/docker-query-plots.yml`) — a second hosted app
  alongside the taxonomic matcher, published at
  `cafri-queryplots.lab.sspcloud.fr`. The scaffold mirrors
  `deployment/taxonomic_match/` deliberately, so there is one deployment
  procedure to know rather than two: a shiny-server entry point
  returning the app object, a `rocker/shiny` Dockerfile installing only
  hard dependencies, a Helm chart wrapping InseeFrLab’s generic `shiny`
  chart, and a CI job pushing `ghcr.io/umr-amap/cafri-queryplots` to the
  GitHub Container Registry

  - Both releases share one `cafri-public-credential` Secret and one
    namespace; the probe-patch hook is templated on the release name, so
    nothing collides. `deployment/query_plots/README.md` records only
    what differs from the taxonomic-match deployment
  - The image adds the `zip` system package, which the taxonomic-match
    image does not need — `mod_results_display` shells out to
    [`utils::zip()`](https://rdrr.io/r/utils/zip.html) for the CSV and
    shapefile downloads, and without the binary both buttons fail at
    runtime rather than at build time
  - **Read the security note in that README before making the hostname
    public.** `*.lab.sspcloud.fr` is world-reachable, so the read-only
    public login becomes world-usable, and this app hands out bulk
    inventory exports where the taxonomic matcher hands out names. What
    that exposes is whatever `CafriP_public` is granted in PostgreSQL

- **The public account’s password is no longer shipped in the package**
  (`R/public_credential.R`, `R/mod_database_login.R`) —
  `CafriP_public`’s credential was a literal at
  `R/mod_database_login.R:151-152` in a public repository, and was also
  rendered into the pkgdown site. The account is read-only and reaches
  data the project intends to publish, so the value was never a secret;
  what it could not be was *withdrawn*. The database runs on OVH
  Webcloud, where no per-role connection limit can be set
  (`inst/docs/PLAN_SECURITY_REMEDIATION.md`, P0.4), which leaves
  withdrawal as the only control over a published login exhausting
  `max_connections` — and a password compiled into the package stays
  valid in every installed copy until every user reinstalls

  - The package now ships a URL.
    [`.public_credential()`](https://umr-amap.github.io/cafriplotsR/reference/dot-public_credential.md)
    resolves the credential at each app launch from `CAFRI_PUBLIC_USER`
    / `CAFRI_PUBLIC_PASS` if set, otherwise from a descriptor published
    at `https://umr-amap.github.io/cafriplotsR/public-access.json`.
    There is deliberately **no fallback value anywhere in the source**
  - **Rotating is now an edit to one file** —
    `pkgdown/assets/public-access.json`, mirrored into `docs/`, which
    GitHub Pages serves from `master` — picked up by every installation
    however old, rather than a release. Setting `"enabled": false` there
    is a kill switch that removes the button everywhere within five
    minutes; its `message` field is shown in its place. See
    `inst/public-access/README.md` for the descriptor, the publishing
    procedure and the rotation and withdrawal runbooks
  - **No exported signature changes and nothing to do for users.**
    `allow_public` still means the same thing. Public login is simply
    absent rather than broken whenever the credential cannot be resolved
    — no network, a blocked host, a malformed descriptor, or access
    switched off upstream. The separator and the “or” label moved into
    the same renderer, so an app that asked for public login is not left
    with a rule across an empty space
  - **The descriptor is world-readable, and that is the trade.** Serving
    it from the published site means the value sits in a public
    repository exactly as the old literal did; what changes is that it
    can now be rotated or withdrawn in one commit instead of one
    release. Keeping the value out of the repository entirely would mean
    hosting the descriptor off it — the URL is a single constant in
    `R/public_credential.R`, overridable with
    `options(CafriplotsR.public_access_url = ...)`
  - **Served deployments should set the environment variables.** They
    take precedence over the descriptor, so a hosted app never depends
    on GitHub Pages being reachable to let anyone in, and the credential
    never leaves the server. `deployment/taxonomic_match/` supplies them
    from a Kubernetes Secret named by `publicCredential.secretName`,
    injected by the existing post-install hook with `optional: true` — a
    missing Secret degrades to the descriptor rather than taking the pod
    down. It must not go in the image, which is world-pullable from
    ghcr.io
  - `curl` and `jsonlite` move to `Imports` (`jsonlite` was in
    `Suggests`); the descriptor is read on every launch of an app that
    offers public login
  - 26 assertions in `tests/testthat/test-public-credential.R`,
    including that the source tree contains no embedded credential, so a
    later edit cannot quietly restore one. None of them touch the
    network

#### Documentation

- **Taxonomic matching app: the export says which column holds the name
  to use** (`R/mod_results_export.R`, `vignettes/taxonomic-app.Rmd`,
  `vignettes/taxonomic-app-fr.Rmd`) - user feedback asked which of
  `matched_name`, `accepted_name`, `corrected_name` and
  `backbone_taxon_name` was the valid name. Nothing said so: the
  descriptions sat in a collapsed panel in database order, and
  `accepted_name` - empty for every non-synonym - looked like the
  obvious candidate

  - The Export tab opens with an always-visible “Which name should I
    use?” box: *input name → `matched_name` → `corrected_name`*, with
    `corrected_name` named as the valid name
  - Column descriptions now list `corrected_name` first and say of
    `accepted_name` and `backbone_taxon_name` that they are already
    copied into it
  - Export and Traits column groups renamed: *Standardized names*,
    *Taxon identifiers*, *Match details* (were *Corrected names*, which
    also held the uncorrected `matched_name`; *Matched IDs*, *Match
    metadata*)
  - Both vignettes gain a “Which name should I use?” section with a
    worked synonym example (*Chlorophora excelsa* → *Milicia excelsa*),
    checked against the backbone

- **Taxonomic matching app: one word per concept in French**
  (`inst/translations/translation.json`,
  `vignettes/taxonomic-app-fr.Rmd`) - matching was *appariement* and
  *correspondance*, fuzzy was *approximative*, *approchée* and *floue*,
  the backbone was *référentiel* and *référence taxonomique*, so “la
  correspondance” and “le nom apparié” read as two different things when
  they were the same one. Now *appariement*, *approximatif*,
  *référentiel* and *nom saisi* throughout the app’s strings and the
  French vignette, which also now uses the French tab and button labels
  the interface actually shows. The English vignette’s “Traits
  Enrichment” tab is now “Enrich with Traits”, as in the app

- **The census import says what happens to a stem missing from the
  file** (`R/mod_feat_step3_census_import.R`) - the panel read “Run
  Compute Stem Status after the import to mark them”, which names a
  chore and not its consequence, so there was no way to tell from the
  wizard whether ten absent stems were about to be recorded as dead

  - Verified against `R/stem_status_functions.R`: evidence C ranks each
    plot’s censuses by date and counts consecutive censuses with no
    positive `stem_diameter` after the stem was first measured - one
    gives `presumed_dead`, two or more give `dead`, and a later
    remeasurement retroactively restores `alive`. The panel now states
    all three.
    [`split_census_table()`](https://umr-amap.github.io/cafriplotsR/reference/split_census_table.md)
    excludes only stems already recorded `dead`, so the two-consecutive
    case is genuinely reachable from this list
  - The literal status values are used rather than a translation of
    them, because that is what the stem status step and the database
    itself show

- **The taxon drift panel no longer promises the database value is
  kept** (`R/mod_feat_step3_census_import.R`) - it said so
  unconditionally, written before step 3b existed; accepting a revision
  there does overwrite it. It now says “unless a revision is accepted
  below”

- **[`devtools::document()`](https://devtools.r-lib.org/reference/document.html)
  runs clean again** (`R/functions_manip_db.R`, `R/add_functions.R`) —
  roxygen2 reported 44 problems on every run, from two causes.
  [`add_method()`](https://umr-amap.github.io/cafriplotsR/reference/add_method.md)
  had a bare `@param new_description_method` with no description. The R6
  classes carried a hand-written `@section Methods:` list on the class
  block, which roxygen2 does not read as documentation of the methods it
  generates topics for; the prose was moved into per-method
  `@description` / `@param` / `@return` tags, the pattern `PlotFetcher`
  already used and the reason it alone went unreported. Those classes
  have since been removed, but the same fix now applies to any R6 class
  added later

- **The taxonomic matching app explains itself**
  (`R/shiny_app_taxonomic_match.R`) — the *About this app* panel was a
  `<details>` element styled as a tinted info banner with an
  `info-circle` icon and collapsed by default, so it read as a static
  notice rather than a control. The workflow description it holds went
  unread by the first-time visitors it was written for

  - It now opens on arrival, and is restyled as a bordered card with a
    hover state and a chevron that rotates on open; the native
    disclosure triangle is suppressed in favour of the chevron.
    Collapsing it is still one click
  - The subtitle no longer paraphrases the title. It carries a sentence
    that had been sitting in `translation.json`, translated but
    referenced by nothing, since the panel was written — the one line
    that names both of the app’s tasks: standardizing names, then
    enriching them with traits
  - An **Export** item joins the walkthrough, which had described every
    tab except that one. It points at the per-column descriptions the
    Export tab already renders rather than restating them. A lead-in
    names the reference the app matches against, and the panel closes
    with a link straight to this app’s own vignette — to the French or
    the English copy, following the interface language, rather than to
    the site root a reader would then have to search from
  - `fluidPage()` gains a `title`, so the browser tab and any bookmark
    carry the app’s name instead of the bare hostname. It is fixed at
    the app’s initial language, because it lands in `<head>` when the UI
    is built and so cannot follow the in-app toggle

- **The taxonomic matching vignettes describe what the app actually
  does** (`vignettes/taxonomic-app.Rmd`,
  `vignettes/taxonomic-app-fr.Rmd`) — the walkthrough named every tab
  but described several of them at a level well below what the interface
  offers. Both languages gained, at parity:

  - **The backbone copy dialog**, which asks whether to match against
    the cached backbone or download a fresh one, and was documented
    nowhere. The guidance is the useful part: cached for ordinary use,
    fresh after taxa have been added or revised
  - **The two fuzzy stages, told apart.** The strategy was written as
    five tiers ending in one “fuzzy matching” step; there are in fact
    two, and they differ in how much they should be trusted. A
    genus-constrained match compares only against species in a genus
    already recognised, so at equal score it is worth more than a match
    drawn from the whole backbone
  - **How traits are aggregated.** A taxon carries many measurements of
    one trait, and the vignette described the categorical modes without
    ever saying what happens to numeric traits: they come back as mean,
    sd and **n**. Reading `n` first is the point — a mean over one
    measurement and a mean over forty are the same number carrying very
    different weight
  - **The Export tab’s per-column descriptions**, which the app renders
    beside the preview and the vignette never mentioned, so readers had
    no idea the reference was already in front of them
  - **`id_data`**, the internal row identifier the app adds and strips
    again on export, and **when to enable WCVP** — including that the
    box must be ticked before matching, since the enrichment happens
    during that step

- **The vignettes tell public access apart from offline mode**
  (`vignettes/taxonomic-app.Rmd`, `vignettes/taxonomic-app-fr.Rmd`) —
  the *“Without credentials”* section was headed “public access mode”
  but described only offline mode, and never mentioned the public
  read-only account at all. It also told readers to click a button the
  hosted app does not show, under a French label that did not match the
  one in the interface

  - Both routes are now described separately: the public account as the
    one available everywhere, the hosted app included, and offline mode
    as local-only, with the reason it is local-only

- **The app catalogs name the hosted taxonomic app**
  (`vignettes/apps-overview.Rmd`, `vignettes/apps-overview-fr.Rmd`) —
  the taxonomic name standardization app has been deployed on SSP Cloud
  at <https://cafri-taxomatch.lab.sspcloud.fr> since the
  `deployment/taxonomic_match/` chart landed, and nothing outside that
  directory said so. A reader looking for a way to try the package
  without installing R had no reason to suspect one existed

  - Named twice per language: in the introduction, beside the note that
    three apps open without credentials, since “needs no account” and
    “needs no install” are the two questions a newcomer actually has;
    and in the app’s own section, beside the offline note, where it
    matters that the hosted copy queries the same database and so
    returns the same `idtax_n` values as a local run
  - Left out of the *Which app do I need?* table, which answers a
    different question — which app, not where to run it — and has no
    column that would hold a URL without distorting it

- **`apps-overview` vignette, in English and French**
  (`vignettes/apps-overview.Rmd`, `vignettes/apps-overview-fr.Rmd`) —
  ten apps and no single page saying what each one is for. The overview
  groups them by what they do (explore and standardize, import and
  update, herbarium specimens), states for every app whether the public
  account suffices or your own is required, and spells out what public
  access covers and why the write apps do not offer it. Listed under
  Getting Started and Français - Démarrage

- **README — the access note now says what actually needs credentials**
  — the note claimed the database is restricted, full stop, which
  discourages newcomers and is not true: taxonomic standardization,
  backbone browsing and plot querying all run through the public
  account. Only inventory writes and per-account plot visibility are
  restricted. Reworded in `README.md`, `README.fr.md`, `README-fr.md`
  and `vignettes/readme-fr.Rmd`

- **pkgdown no longer publishes local working notes** —
  `pkgdown:::package_mds()` globs `*.md` at the package root and offers
  no way to exclude a file, so a mail draft, the workshop programme, a
  newsletter draft and the internal `CLAUDE.md` had all been rendered
  onto the public site; gitignoring them never helped, since pkgdown
  reads the working directory rather than the index. The notes moved to
  `inst/notes/`, which the glob does not reach, and `^inst/notes$` was
  added to `.Rbuildignore` so they are not installed with the package
  either. The pages already generated from them were deleted, along with
  their search-index and sitemap entries. `CLAUDE.md` must stay at the
  root to be read, so its generated pages are gitignored instead

- **Feature Wizard, Add Individual Measurements — “trait” reworded to
  “feature” throughout the step** (`R/mod_feat_step3_measurements.R`,
  `R/mod_feat_step2_choose_mode.R`) — what this step records is whatever
  is measured on a stem, and half of it is not a trait *sensu stricto*:
  `position_x` and `position_y`, a quadrat, a transect section. The rest
  of the wizard already says feature (Add Plot Features, the feature
  catalog,
  [`query_individual_features()`](https://umr-amap.github.io/cafriplotsR/reference/query_individual_features.md)),
  so the step now agrees with it

  - 26 user-facing strings reworded across the format chooser, the
    key-column panel, both mapping panels and the error notifications,
    plus the mode card in Choose Operation. 24 new EN/FR pairs added and
    the 21 strings left with no caller removed from
    `inst/translations/translation.json`
  - `features_field` keeps its own name: its radio label is now
    “Measured feature” vs “Measurement metadata”, since the two roles
    sit in the same radio group and would otherwise be indistinguishable
    once the first was called a feature
  - Nothing changed but wording — trait names, `traits_field` /
    `features_field` arguments, element ids and the `traitlist`
    categories are untouched

- **[`mod_step1_choose_type_ui()`](https://umr-amap.github.io/cafriplotsR/reference/mod_step1_choose_type_ui.md)**
  — reworded the taxonomic-standardization requirement checkbox to
  explain the
  [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
  workflow more precisely (standardize the taxa list, keep original
  names, obtain `idtax_n`) and to correct the column-mapping guidance,
  which previously referred to a non-existent `idtax` column instead of
  `idtax_n`. French translation synced.

- **Newsletter vignettes** (`newsletter.Rmd`, `newsletter-fr.Rmd`) —
  copyedited the WCVP and aggregated-traits sections: dropped marketing
  language tied to the Barcelona presentation, fixed example calls,
  added a
  [`get_wcvp_status()`](https://umr-amap.github.io/cafriplotsR/reference/get_wcvp_status.md)
  snippet, and clarified the public-access/data-sovereignty note.

- **README — “Troubleshooting Connections”** — new section explaining
  the `timeout expired` failure that appears on institutional networks,
  why port 35699 is the reason, the three
  [`check_db_network()`](https://umr-amap.github.io/cafriplotsR/reference/check_db_network.md)
  verdicts and the action for each, plus a table of the other common
  connection errors (rejected credentials, no free connection slots, DNS
  failure, dropped connection).

- **`census_strategy` documents that the census is chosen per plot, not
  per trait** (`R/functions_manip_db.R`) — the parameter said
  individuals recruited or dead outside the selected census “will have
  NA values”, which describes a column that exists. It now states that
  one census is selected from all of a plot’s measurements and every
  census-linked trait filtered to it, that a trait never measured there
  returns no column rather than a column of `NA`, that tree height is
  the common case, and that `height_diameter` under
  `output_style = "full"` still spans every census

  - [`query_individual_features()`](https://umr-amap.github.io/cafriplotsR/reference/query_individual_features.md)
    and
    [`get_individual_aggregated_features()`](https://umr-amap.github.io/cafriplotsR/reference/get_individual_aggregated_features.md)
    had no `@param census_strategy` at all, despite both accepting it —
    an `R CMD check` warning waiting to happen. Both now document it

#### New Features

- **[`connect_cafri()`](https://umr-amap.github.io/cafriplotsR/reference/connect_cafri.md)
  — single entry point for both databases** (`R/connections_db.R`)
  - Opens connections to the main (`plots_transects`) and taxa
    (`rainbio`) databases from one credential prompt instead of
    requiring separate
    [`call.mydb()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.md)
    and
    [`call.mydb.taxa()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.taxa.md)
    calls
  - Returns a list with `$main` and `$taxa` connections; both are also
    stashed in `.db_env` so existing package functions calling
    [`call.mydb()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.md)
    /
    [`call.mydb.taxa()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.taxa.md)
    later in the session reuse them transparently
  - Supports `taxa = FALSE` for sessions that only need the main
    database (taxa is opened lazily when a query needs it, still with
    cached credentials)
  - [`call.mydb()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.md)
    and
    [`call.mydb.taxa()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.taxa.md)
    remain available unchanged for backward compatibility
- **`.Renviron` credentials are now used by default**
  (`R/connections_db.R`)
  - `use_env_credentials = TRUE` is now the default on
    [`connect_cafri()`](https://umr-amap.github.io/cafriplotsR/reference/connect_cafri.md),
    [`connect_database()`](https://umr-amap.github.io/cafriplotsR/reference/connect_database.md),
    [`call.mydb()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.md),
    [`call.mydb.taxa()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.taxa.md),
    [`create_pool_main()`](https://umr-amap.github.io/cafriplotsR/reference/create_pool_main.md),
    and
    [`create_pool_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/create_pool_taxa.md).
    Users who previously ran
    [`setup_db_credentials()`](https://umr-amap.github.io/cafriplotsR/reference/setup_db_credentials.md)
    no longer need to remember the flag — `MYDB_USER` / `MYDB_PASS` are
    picked up automatically when neither explicit nor cached credentials
    are available
  - The “Using stored credentials from environment” message is now
    emitted only once per session (cleared by
    [`cleanup_connections()`](https://umr-amap.github.io/cafriplotsR/reference/cleanup_connections.md)
    and
    [`remove_db_credentials()`](https://umr-amap.github.io/cafriplotsR/reference/remove_db_credentials.md))
  - Resolution priority is now: explicit `user`/`pass` arguments →
    cached session credentials → `.Renviron` → interactive prompt
  - Set `use_env_credentials = FALSE` to opt out and always prompt
  - New internal helpers `.get_env_credentials()` and
    `.resolve_credentials()` share the lookup logic between the connect
    and pool builders
- **Standardize free-text observations into mortality and dawkins
  traits** (`R/observations_standardization.R`,
  `R/mod_feat_step_observations.R`)
  - New
    [`standardize_observations()`](https://umr-amap.github.io/cafriplotsR/reference/standardize_observations.md)
    parses the free-text `observations` trait (id 13) and decodes
    `flag1_rainfor` (id 19) into two derived traits:
    `mortality_risk_flag` (multi-token; one DB row per matched token)
    and `dawkins_index` (id 15; never overwrites existing values)
  - Editable regex ontology shipped in
    `inst/ontology/observations_ontology.csv` (22 mortality tokens + 5
    dawkins classes); `.gitignore` updated with `!inst/ontology/*.csv`
    exception so the file is tracked
  - PCRE word-boundary preprocessor
    [`.fix_word_boundaries()`](https://umr-amap.github.io/cafriplotsR/reference/dot-fix_word_boundaries.md)
    converts `\b` to unicode-safe `(?<![[:alpha:]])` / `(?![[:alpha:]])`
    so accented French tokens (cassé, déraciné) match correctly
  - `flag1_rainfor` letter codes are decoded via
    [`.flag1_to_mortality_map()`](https://umr-amap.github.io/cafriplotsR/reference/dot-flag1_to_mortality_map.md)
    and merged with text-derived tokens; source provenance is preserved
    in the comment (`"text: ..."` vs `"flag1_rainfor: b"`)
  - `bootstrap_mortality_risk_flag_trait()` inserts the new categorical
    trait into `traitlist` with 22 factor levels including the distinct
    `uprooted` category
  - Wizard integration: new “Standardize Observations” card in
    [`launch_feature_wizard()`](https://umr-amap.github.io/cafriplotsR/reference/launch_feature_wizard.md)
    step 2 under a new **Derived / Computed Traits** section alongside
    Compute Stem Status; step 3 module
    (`mod_feat_step3_standardize_obs_*`) provides compute → review
    derived rows → review unresolved phrases → confirm flow; step 4
    (lookup) is skipped; step 6 dispatches to
    [`.execute_standardize_observations_import()`](https://umr-amap.github.io/cafriplotsR/reference/dot-execute_standardize_observations_import.md)
- **Inspectable and customisable `output_style` for
  [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)**
  — built-in styles are now transparent and users can define their own
  - [`list_output_styles()`](https://umr-amap.github.io/cafriplotsR/reference/list_output_styles.md)
    returns a tibble summarising every built-in style (description,
    additional tables, column/pattern counts)
  - `get_output_style(name)` returns the configuration of a built-in
    style as a `plot_output_style` object with a dedicated print method
    that groups fields by purpose (column selection, pattern filters,
    renames, additional tables, flags); use
    [`unclass()`](https://rdrr.io/r/base/class.html) to see the raw list
  - `output_style(...)` builds a custom style; pass
    `based_on = "<built-in>"` to inherit and override only the fields
    you care about (replace, not append, semantics — pass
    [`character()`](https://rdrr.io/r/base/character.html) to clear a
    vector field while keeping the rest)
  - [`validate_output_style()`](https://umr-amap.github.io/cafriplotsR/reference/validate_output_style.md)
    checks the shape of a custom config; called automatically by the
    constructor and by
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    when a raw list is passed
  - `query_plots(output_style = ...)` accepts a built-in name string, a
    `plot_output_style` object, or a raw list. The
    `"permanent_plot" → "permanent_plot_multi_census"` auto-upgrade and
    the `census_pairs` override only apply to character input; custom
    objects are respected as-is
  - Custom styles live only in the current R session (no registry, no
    disk cache); to reuse, assign to a variable,
    [`saveRDS()`](https://rdrr.io/r/base/readRDS.html), or put the
    constructor call in `.Rprofile`
  - Tests: 42 new unit tests in
    `tests/testthat/test-output-styles-custom.R`
- **Offline mode for
  [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)**
  — auto-matching and manual review now work without a live database
  connection
  - New “Use offline (cached backbone)” button on the login screen,
    shown automatically when a backbone cache is present on disk
    (`mod_database_login.R`)
  - [`match_taxonomic_names()`](https://umr-amap.github.io/cafriplotsR/reference/match_taxonomic_names.md)
    gains a `backbone` parameter; when supplied (or when a cache exists
    and no `con` is given) all matching runs in R via `stringdist`’s
    trigram-Jaccard, mirroring PostgreSQL’s `pg_trgm` `SIMILARITY()` —
    no network round-trips
  - Auto-matching, fuzzy suggestions, and the Review tab’s custom search
    are all routed through the cached backbone in offline mode
    (`mod_auto_matching.R`, `mod_fuzzy_suggestions.R`,
    `mod_name_review.R`)
  - Traits enrichment and WCVP option are hidden when offline (require
    live DB)
  - Performance: R-side path is typically faster than the SQL-side
    per-name loop on slow connections (no network round-trips). For
    online users with a cache, matching also uses the R-side path by
    default
  - R-side trigram-Jaccard agrees with PostgreSQL `pg_trgm`
    `SIMILARITY()` at correlation ~0.99 (mean delta ~0.03) on
    representative names, so existing `min_similarity` thresholds carry
    over without retuning
  - Tests: 37 new unit tests in `tests/testthat/test-r-side-matching.R`
    against a synthetic backbone (no DB required)
- **Aggregated taxa traits from individual measurements**
  (`R/aggregate_individual_traits.R`)
  - New
    [`rebuild_aggregated_taxa_traits()`](https://umr-amap.github.io/cafriplotsR/reference/rebuild_aggregated_taxa_traits.md)
    aggregates individual-level measurements (`data_traits_measures`)
    into taxa-level rows in `taxa_traits_measures`, driven by
    declarative rules in a new `trait_aggregation_config` table
  - Config CRUD helpers:
    [`add_trait_aggregation()`](https://umr-amap.github.io/cafriplotsR/reference/add_trait_aggregation.md),
    [`remove_trait_aggregation()`](https://umr-amap.github.io/cafriplotsR/reference/remove_trait_aggregation.md),
    [`list_trait_aggregations()`](https://umr-amap.github.io/cafriplotsR/reference/list_trait_aggregations.md)
  - Aggregation kernel
    [`.compute_aggregate()`](https://umr-amap.github.io/cafriplotsR/reference/dot-compute_aggregate.md)
    supports `mean`, `median`, `min`, `max`, `sum`, `sd`, `percentile`
    (with `method_param`), `mode`, `concat`, `count`
  - Auto-derived target traits preserve the transformation method in the
    trait identity (e.g. `stem_diameter_p95`); pass
    `target_trait_id = source_trait_id` to keep the original trait name,
    or an explicit integer to write into a chosen trait
  - Aggregation is restricted to taxa identified at species or lower
    (configurable via `allowed_tax_levels`)
  - RLS-safe insert path via parametrised `INSERT` (replaces
    `dbWriteTable`/`COPY`, which PostgreSQL refuses on RLS-protected
    tables)
  - Citation `CafriplotsR_aggregated` (auto-managed,
    `is_public = FALSE`) tags all aggregated rows; `RESTRICTIVE` RLS
    policy hides them from the public role
  - Migration / rollback helpers in
    `inst/scripts/migrate_add_aggregated_traits.R`
- **`mod_extraction_config` — UI redesign with CSS-only tooltips and
  section cards**
  - Replaced dynamically-rendered UI with a static layout featuring
    coloured section cards (`.cfg-card`) and collapsible advanced
    options via native `<details>`
  - Added CSS-only question-mark tooltips (`.tip`) requiring no
    JavaScript
- **`mod_taxa_add` — WCVP backbone search integrated into Step 1**
  - [`mod_taxa_add_server()`](https://umr-amap.github.io/cafriplotsR/reference/mod_taxa_add_server.md)
    gains a `pool_main` parameter and new reactive values
    (`wcvp_results`, `wcvp_selected_id`, `wcvp_synonymy_candidates`)
  - Step 1 now searches both Tropicos and the WCVP backbone
    simultaneously; results are displayed in separate panels with
    distinct visual styling
- **WCVP backbone integration** — all major query functions now accept
  `backbone = "wcvp"` to use the World Checklist of Vascular Plants as
  an alternative to the internal taxonomy
  - New file `R/wcvp_integration.R` with schema setup
    ([`setup_wcvp_schema()`](https://umr-amap.github.io/cafriplotsR/reference/setup_wcvp_schema.md)),
    data import
    ([`import_wcvp_names()`](https://umr-amap.github.io/cafriplotsR/reference/import_wcvp_names.md)),
    taxon matching
    ([`match_taxa_to_wcvp()`](https://umr-amap.github.io/cafriplotsR/reference/match_taxa_to_wcvp.md),
    [`save_wcvp_links()`](https://umr-amap.github.io/cafriplotsR/reference/save_wcvp_links.md)),
    lookup
    ([`get_wcvp_names()`](https://umr-amap.github.io/cafriplotsR/reference/get_wcvp_names.md)),
    and status utilities
    ([`get_wcvp_status()`](https://umr-amap.github.io/cafriplotsR/reference/get_wcvp_status.md),
    [`check_wcvp_update()`](https://umr-amap.github.io/cafriplotsR/reference/check_wcvp_update.md))
  - When `backbone = "wcvp"`, standard taxonomy columns (`tax_fam`,
    `tax_gen`, `tax_esp`, `tax_sp_level`, `tax_infra_level`,
    `tax_infra_level_auth`) are replaced in-place with WCVP values; two
    extra columns are added: `name_source` (`"wcvp"` or `"internal"`)
    and `alt_taxon_name` (the internal name preserved for reference)
  - WCVP ID columns `wcvp_plant_name_id` and
    `wcvp_accepted_plant_name_id` are added as analogs of `idtax_n` /
    `idtax_good_n`; internal IDs are never replaced
  - Taxa with no WCVP match fall back silently to the internal backbone
    with `name_source = "internal"`
  - `backbone` parameter propagated through:
    [`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md),
    [`add_taxa_table_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/add_taxa_table_taxa.md),
    [`resolve_taxon_synonyms()`](https://umr-amap.github.io/cafriplotsR/reference/resolve_taxon_synonyms.md),
    [`merge_individuals_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/merge_individuals_taxa.md),
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    /
    [`process_individuals()`](https://umr-amap.github.io/cafriplotsR/reference/process_individuals.md),
    [`query_individual_features()`](https://umr-amap.github.io/cafriplotsR/reference/query_individual_features.md),
    [`query_taxa_traits()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa_traits.md)
  - [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md):
    WCVP option now appears in the backbone-selection modal when WCVP
    data is present in the taxa database; fixed availability check that
    was always returning `FALSE` due to a missing `is_current` field in
    [`get_wcvp_status()`](https://umr-amap.github.io/cafriplotsR/reference/get_wcvp_status.md)
    return value
- **[`describe_columns()`](https://umr-amap.github.io/cafriplotsR/reference/describe_columns.md)
  — new function for documenting query result columns**
  - Reverse-maps every output column back to its database origin,
    accounting for output style renames (e.g. `ddlat` → `latitude`),
    census column renames (e.g. `stem_diameter_census_1` →
    `dbh_census_1`), and pivot suffixes (`_mean`, `_sd`, `char_`,
    `issue_agg_`, `_census_N`, `_0`/`_1` pairs)
  - Accepts a `plot_query_list` (from
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md))
    or a plain `data.frame`; returns a named list of documentation
    tables (one per result table) or a single table
  - Each documentation table has columns: `column_name`,
    `original_name`, `description`, `category`, `unit`, `notes`
  - `con` defaults to `NULL` and uses the active connection via
    [`call.mydb()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.md),
    matching
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    behaviour
  - A dedicated **Column Documentation** tab is shown alongside the
    results tables in the `launch_query_plots()` Shiny app (replaces
    per-table collapsible panel); combines all tables’ column docs into
    one filterable table with a leading *Table* column
  - Column documentation can be included in Excel, CSV (zip), and RDS
    exports via the *Select tables to include* checkbox (selected by
    default)
- **[`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  new `census_pairs` output format for individual features**
  - New `individual_features_format = "census_pairs"` option produces
    one row per consecutive census pair per individual
  - Columns include `dbh_0`, `dbh_1`, `date_census_0`, `date_census_1`,
    `time` (days between censuses), and `stem_status` at the second
    census
  - Available in both the R function and the Query Plots Shiny app
    extraction config
- **[`safe_delete_specimen_links()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_specimen_links.md)
  — new function for removing individual–specimen links**
  - Dry-run mode (default) previews what would be deleted before any
    change is made
  - Selection by individual IDs, specimen ID, or direct link ID
  - Wrapped in a database transaction with rollback on error
  - Replaces the old internal `.delete_link_individual_specimen()`
- **[`add_traits_measures()`](https://umr-amap.github.io/cafriplotsR/reference/add_traits_measures.md)
  — redesigned API for inserting individual-level trait measurements**
  - Clearer parameter names: `plot_name_col`, `tag_col`,
    `id_individual_col` (removed ambiguous `id_plot_name`,
    `id_tag_plot`, `individual_plot_field`)
  - Bulk insert via temp table + COPY protocol — tested on 112 000+ rows
  - `census_col` and `id_sub_plots_col` for flexible census linking
- **Feature Wizard Shiny app**
  ([`launch_feature_wizard()`](https://umr-amap.github.io/cafriplotsR/reference/launch_feature_wizard.md))
  - New 6-step guided wizard for adding features and census data to
    existing plots
  - Step 1: Login and multi-select plot selector with summary (reuses
    `mod_database_login`)
  - Step 2: Choose operation mode — New Census, Add Plot Features, Add
    Individual Measurements, Define Multi-Stems, or Add Recruits
    (redirects to Import Wizard)
  - Step 3 (plot features): Form or xlsx upload with column mapping for
    census metadata and arbitrary subplot features
  - Step 3 (measurements): xlsx upload with trait mapping grouped by
    category, showing description, unit, factor levels, and column
    content preview; supports wide and long formats
  - Step 3 (multi-stems): Upload or interactively define stem groups;
    enriches data by joining with DB to resolve `id_n`, `group_id_n`,
    and existing `stem_grouping`; shows all plot individuals alongside
    grouped ones for manual editing (remove, reassign, reset)
  - Step 4: Lookup matching for people columns (skipped for measurements
    and multi-stems)
  - Step 5: Validation with context-aware checks — duplicate detection
    (numeric traits only), previous census value comparison with `issue`
    column, issue summary table by trait; multi-stems uses pre-resolved
    IDs with “tag not found” as warning
  - Step 6: Import execution with dry-run support — bulk insert via
    single `dbAppendTable()` in explicit transaction for measurements;
    [`update_records()`](https://umr-amap.github.io/cafriplotsR/reference/update_records.md)
    for multi-stem `stem_grouping` updates; context-aware labels (import
    vs update)
  - Full EN/FR internationalization
- **Taxonomic Matching app
  ([`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md))
  — auto-matching checkpoint/resume**
  - Matching progress is saved to a temp file after each name; closing
    the browser mid-session no longer loses work
  - On next launch with the same dataset and column, the app detects the
    saved checkpoint and offers to resume from where it stopped or start
    fresh
  - Fuzzy matching loop exits immediately when the browser is closed
    (previously kept running in R until completion)
- **Taxonomic Matching app
  ([`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md))
  WCVP integration refactored**
  - WCVP is no longer offered as a backbone selection option during
    auto-matching (removed from modal)
  - Only internal backbone is used for the matching process (automated
    via `mod_backbone_cache_selection`)
  - New sidebar checkbox “Use WCVP names in output” allows users to
    enrich matched results with WCVP taxonomic names when available
  - WCVP enrichment happens immediately after matching completes, so
    corrected names display WCVP values in Review and Export tabs
  - Gracefully falls back to internal names when WCVP data is
    unavailable
  - Checkbox appears conditionally only when WCVP tables exist in the
    taxa database
- **Taxonomic Backbone app
  ([`launch_taxo_backbone_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxo_backbone_app.md))
  enhancements**
  - Browse & Search tab now displays **morphotaxon status** (Yes/No) in
    the selected taxon info panel
  - WCVP link information displayed when available: **WCVP ID**, **WCVP
    Status** (Accepted/Synonym), and **WCVP Name** from the WCVP
    database
  - Update Taxa tab now allows modifying the **morphotaxon status** via
    a checkbox in the “Other attributes” section
  - When toggling only morphotaxon status with no other field changes,
    the update now correctly bypasses the
    [`update_dico_name()`](https://umr-amap.github.io/cafriplotsR/reference/update_dico_name.md)
    call and applies the morpho_species change via direct SQL
- **[`add_subplot_features()`](https://umr-amap.github.io/cafriplotsR/reference/add_subplot_features.md)
  people resolution**
  - For features with `valuetype == "table_colnam"` (team_leader,
    additional_people, etc.), comma-delimited person names are now split
    and matched to `table_colnam` IDs before insertion
- **[`safe_delete_individuals()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_individuals.md)
  specimen link cascade**
  - Now counts and deletes specimen links (`data_link_specimens`) in
    cascade when deleting individuals
- **[`safe_delete_plot()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_plot.md)
  `delete_plot` parameter**
  - New `delete_plot = TRUE` parameter; set to `FALSE` to remove only
    individuals and their features while preserving all plot metadata
    and subplot features

#### Bug Fixes

- **Authentication failures no longer cache a bad password**
  (`R/connections_db.R`)

  - Previously, a wrong password was cached in memory and every
    subsequent
    [`call.mydb()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.md)
    reused it, forcing users to discover the `reset = TRUE` flag
  - [`connect_database()`](https://umr-amap.github.io/cafriplotsR/reference/connect_database.md)
    now distinguishes authentication errors
    (`password authentication failed`, `role does not exist`, etc.) from
    network errors via the internal `.is_auth_error()` helper; on auth
    failure, cached credentials are cleared and the user is re-prompted
    automatically in interactive sessions
  - Network/transient errors retain the existing retry-with-backoff
    behaviour

- **Username is now prompted before password** in
  [`connect_database()`](https://umr-amap.github.io/cafriplotsR/reference/connect_database.md),
  matching standard login-form ordering (previously password was asked
  first)

- **Import Wizard Step 3 — column auto-mapping with category-aware
  scoring**

  - Fixed “plot” column mapping to “plot_name” (direct) instead of
    feature “plot”
  - Fixed “subplot” column mapping to “quadrat” (individual feature)
    instead of no match
  - Replaced first-match-wins sequential strategy with category-aware
    scoring: all possible matches across exact/synonym/fuzzy are scored;
    direct/required columns get multiplier bonuses (2.0x for required
    direct, 1.5x for other direct, 1.0x for features)
  - Added word-boundary aware pattern matching in synonym resolution to
    prevent “plot” from matching within “subplot”
  - New function
    [`.score_candidates()`](https://umr-amap.github.io/cafriplotsR/reference/dot-score_candidates.md)
    evaluates all alternatives for each user column; alternatives stored
    in result for potential future UI enhancements
  - All schema columns remain available in Step 3 dropdown for user
    override (no columns hidden from choices)

- **Import Wizard synonym dictionary merging for individuals**

  - Fixed synonym dictionary merging to use
    [`modifyList()`](https://rdrr.io/r/utils/modifyList.html) instead of
    [`c()`](https://rdrr.io/r/base/c.html) when combining base column
    synonyms with trait-specific and feature-specific synonyms
  - This ensures trait-specific definitions (e.g., `stem_diameter` with
    “dbh” synonym) properly override base definitions
  - Fixes “dbh” column now correctly mapping to “stem_diameter” via
    synonym match

- **[`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  dead/presumed_dead individual filtering at
  `census_strategy = "first"/"last"`**

  - When `show_multiple_census = FALSE` and `census_strategy` is
    `"first"` or `"last"`, individuals with `stem_status` of `"dead"` or
    `"presumed_dead"` at the selected census are now automatically
    removed from the result
  - A warning is emitted when no `stem_status` data is found (requires
    the stem_status workflow to have been run for the plot)
  - Applies to both wide and long `individual_features_format` output
    paths

- **[`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  `stem_diameter = NA` with `show_multiple_census = FALSE`**

  - Older measurements stored without `id_table_liste_plots` were
    silently dropped during census filtering; fixed by coalescing the
    plot ID from the subplot table

- **[`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  /
  [`query_individual_features()`](https://umr-amap.github.io/cafriplotsR/reference/query_individual_features.md)
  — consolidated issue-handling parameter**

  - Replaced the confusing pair `remove_obs_with_issue` +
    `include_issue` with a single
    `issues = c("remove", "include", "ignore")` parameter throughout the
    call stack (including Shiny apps)

- **[`update_records()`](https://umr-amap.github.io/cafriplotsR/reference/update_records.md)
  — setting values to `NA`/`NULL` now detected and applied**

  - Change detection previously ignored rows where the new value is
    `NA`; now both “fill” and “clear” directions are handled
  - Single and batch execution paths both emit `SET col = NULL`
    correctly

- **`output_styles_config` — `census_date` added to permanent plot
  styles**

  - `census_date` now included in `individuals_columns` and
    `keep_patterns` for `permanent_plot` and
    `permanent_plot_multi_census` output styles

- **Import wizard `.row_idx` column leak**

  - Internal `.row_idx` column excluded from trait validation, data
    preview display, and xlsx/csv exports

- **`mod_taxa_add` unused `con` parameter**

  - Removed unused `con = pool()` argument from
    [`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md)
    call that could cause errors

- **[`register_user()`](https://umr-amap.github.io/cafriplotsR/reference/register_user.md)
  validation simplification**

  - Fixed registry table permissions (GRANT ALL to creator); removed
    redundant role existence check that could fail for users without
    `pg_roles` access

- **`output_styles_config` additional keep patterns**

  - Added `position_`, `strate`, `transect_part` to default
    keep_patterns for transect output

- **Import wizard subplot feature insertion type mismatches**

  - Fixed
    [`add_subplot_features()`](https://umr-amap.github.io/cafriplotsR/reference/add_subplot_features.md)
    using bare `NA` in [`ifelse()`](https://rdrr.io/r/base/ifelse.html)
    statements, causing logical-to-numeric/character type errors
  - Now uses `NA_real_` and `NA_character_` for proper type matching
    with database schema

- **Import wizard map preview crash on non-numeric coordinates**

  - Fixed `mod_step6_preview.R` calling
    [`abs()`](https://rdrr.io/r/base/MathFun.html) on potentially
    non-numeric coordinate columns
  - Added coercion to numeric with proper fallback handling for invalid
    coordinates

- **Import transaction error messages unclear**

  - Improved error handling in import transactions to capture and
    display actual error messages instead of empty strings

- **[`.link_table()`](https://umr-amap.github.io/cafriplotsR/reference/dot-link_table.md)
  dynamic column selection failure**

  - Fixed [`pull()`](https://dplyr.tidyverse.org/reference/pull.html)
    and [`select()`](https://dplyr.tidyverse.org/reference/select.html)
    using incorrect `{{}}` embrace syntax with string variable column
    names
  - Changed to
    [`rlang::sym()`](https://rlang.r-lib.org/reference/sym.html) for
    proper symbol conversion in
    [`pull()`](https://dplyr.tidyverse.org/reference/pull.html) and
    [`select()`](https://dplyr.tidyverse.org/reference/select.html)
    calls

- **Import wizard silent failure during subplot feature insertion**

  - Fixed
    [`add_subplot_features()`](https://umr-amap.github.io/cafriplotsR/reference/add_subplot_features.md)
    missing `id_colnam` column in `data_to_add` tibble (required by
    `data_liste_sub_plots` schema)
  - Fixed `.link_colnam()` call using incorrect
    `id_field = "subplotype"` parameter (should be
    `id_field = "id_colnam"`)

- **Feature Wizard compute_stem_status mode column mismatches**

  - Fixed
    [`compute_stem_vital_status()`](https://umr-amap.github.io/cafriplotsR/reference/compute_stem_vital_status.md)
    using incorrect column name `p.id_table_liste_plots` in LEFT JOIN
    (correct: `p.id_liste_plots`)
  - Fixed step 1 plot selection module passing `id_liste_plots` but step
    3 expecting `id_table_liste_plots`
  - Fixed step 3 result missing `tag` column in final output; now
    propagated through joins for display in review table
  - Fixed step 5 validation auto-validation for `compute_stem_status`
    mode missing `$summary` sub-list structure, causing “argument is of
    length zero” error
  - Added fallback: non-lookup features now get
    `id_colnam = NA_integer_` for proper database constraint handling

- **Import wizard `table_colnam` feature insertion with pre-matched
  IDs**

  - Fixed
    [`add_subplot_features()`](https://umr-amap.github.io/cafriplotsR/reference/add_subplot_features.md)
    silent failure when Shiny import wizard Step 4 pre-matches person
    names to `id_table_colnam` IDs
  - When feature values are already numeric IDs (e.g., `"123, 456"` from
    wizard matching), bypass `.link_colnam()` to prevent it from trying
    to match ID strings as names and falling into an interactive
    [`readline()`](https://rdrr.io/r/base/readline.html) loop that hangs
    in Shiny
  - Added validation of pre-matched IDs against `table_colnam` before
    assignment
  - Non-numeric values still flow through `.link_colnam()` for
    interactive name-to-ID resolution

#### Documentation

- Newsletter text refined (EN/FR): concise TWDD description, clarified
  citation tracking panel wording, added function names for interactive
  apps

- **Structured citation tracking for taxa-level trait measurements**

  - New `table_citations` table in the main database (`plots_transects`)
    with fields for authors, year, title, journal, DOI, URL, and dataset
    name
  - `migrate_add_citations_table()`: migration function to create the
    table and add `id_citation` FK column to `taxa_traits_measures`
  - [`query_citations()`](https://umr-amap.github.io/cafriplotsR/reference/query_citations.md),
    [`add_citation()`](https://umr-amap.github.io/cafriplotsR/reference/add_citation.md),
    [`update_citation()`](https://umr-amap.github.io/cafriplotsR/reference/update_citation.md):
    CRUD functions for managing citation records
  - [`export_taxa_traits_for_citation_backfill()`](https://umr-amap.github.io/cafriplotsR/reference/export_taxa_traits_for_citation_backfill.md)
    /
    [`apply_citation_backfill()`](https://umr-amap.github.io/cafriplotsR/reference/apply_citation_backfill.md):
    workflow for bulk-assigning citations to existing measurements via
    an exported Excel file
  - [`grant_lookup_table_permissions()`](https://umr-amap.github.io/cafriplotsR/reference/grant_lookup_table_permissions.md)
    now includes `table_citations` by default
  - [`add_sp_traits_measures()`](https://umr-amap.github.io/cafriplotsR/reference/add_sp_traits_measures.md)
    accepts `id_citation` to tag new measurements at import
  - [`fetch_taxa_trait_measurements()`](https://umr-amap.github.io/cafriplotsR/reference/fetch_taxa_trait_measurements.md)
    and
    [`query_taxa_traits()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa_traits.md)
    gain `include_citation = FALSE` parameter to join full citation
    metadata

- **Citation source panel in taxa traits enrichment module**
  (`shiny_app_taxo_match`)

  - New “Data Sources” tab in the trait enrichment results showing
    per-citation measurement/taxa/trait counts
  - Acknowledgement banner emphasising the importance of citing data
    sources
  - Excel downloads (wide and long format) include a `citations` sheet
    alongside trait data

- **Citation selector in taxa traits import app**
  (`shiny_app_taxa_traits_import`)

  - Dropdown to pick the citation for all rows being imported, with a
    “New citation” modal to create one on the fly

- **Multi-row selection in taxo backbone app**
  (`shiny_app_taxo_backbone`)

  - Search results table now supports multi-row selection (Ctrl/Cmd
    click)
  - Selected taxon panel lists all selected taxa when multiple are
    chosen; Update/Synonymy tabs act on the first selected
  - Tree view shows an explicit message instead of silently showing the
    first taxon when multiple are selected
  - Trait text panel redirects to “Extract as Table” when multiple taxa
    are selected

- **New module: taxa trait table extraction** (`mod_taxa_traits_table`)

  - “Extract as Table” button in the taxo backbone search panel fetches
    wide and long trait tables for selected taxa
  - Results include Wide Format, Long Format, and Data Sources tabs with
    per-citation cards
  - Excel downloads include a `citations` sheet

- **New module: equivalent R code preview** (`mod_taxa_r_code`)

  - Collapsible “Show Equivalent R Code” panel in the taxo backbone
    search section
  - Generates
    [`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md)
    call matching current search filters (including `include_children`)
  - Generates
    [`query_taxa_traits()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa_traits.md)
    calls once “Extract as Table” is triggered
  - Produces a complete workflow script; when user is connected as
    public, includes the public connection credentials automatically
  - Notes for Shiny-only options (`include_synonyms`, `synonymy_filter`)
    that require post-processing in R

- **`include_children` parameter in
  [`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md)**

  - New `include_children = FALSE` parameter recursively fetches all
    descendant taxa via the `id_parent` foreign key (up to 10
    iterations)
  - New internal helper
    [`.include_children()`](https://umr-amap.github.io/cafriplotsR/reference/dot-include_children.md)
    used by both the name-based and ID-based query paths
  - The taxo backbone Shiny app now delegates child fetching to this
    parameter instead of a manual loop

#### Bug Fixes

- **[`pivot_numeric_traits()`](https://umr-amap.github.io/cafriplotsR/reference/pivot_numeric_traits.md)
  namespace fix**
  - `str_remove()` qualified as
    [`stringr::str_remove()`](https://stringr.tidyverse.org/reference/str_remove.html)
    to avoid ambiguity when package is not attached

#### Code Refactoring

- **[`safe_delete_plot()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_plot.md)
  batch transactions**
  - Replaced single large transaction covering all deletions with
    per-batch transactions (batch size 2000)
  - Pre-resolves individual and trait-measure IDs before deletion to
    avoid expensive nested subqueries
  - Prevents lock timeouts on plots with large numbers of individuals
- **Output styles config**
  - Added `phenology` and `succession_guild` to default individual
    output columns
- **Public access login option in all Shiny apps**
  - `mod_database_login` now offers a “Connect as public user” button
    alongside the personal credentials form
  - Public connection uses a dedicated read-only database user
    (`CafriP_public`) with access restricted to taxonomy and taxa-level
    trait tables only — no plot data exposed
  - A yellow warning notice on the login panel informs users that public
    access is read-only and does not allow adding or modifying data
  - [`mod_database_login_server()`](https://umr-amap.github.io/cafriplotsR/reference/mod_database_login_server.md)
    returns a new `is_public` reactive so parent apps can adapt their UI
    accordingly
  - `shiny_app_taxo_backbone`: the existing write-permission check
    (`has_table_privilege`) automatically detects the public user and
    displays the amber “Read-Only Mode” badge — no additional changes
    required
  - Applies to both
    [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
    and
    [`launch_taxo_backbone_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxo_backbone_app.md)
- **Taxa traits import Shiny app** (`shiny_app_taxa_traits_import()`)
  - New interactive app for importing taxa-level trait measurements into
    the database
  - Modules: column mapping (`mod_trait_column_mapping`), metadata
    mapping (`mod_trait_metadata_mapping`), validation
    (`mod_trait_validation`), preview & import
    (`mod_trait_preview_import`)
  - Supports dry run preview before committing data
  - Duplicate detection against existing database records
  - Transactional import: trait measures and features inserted
    atomically (single transaction)
- **Internationalization (i18n) on login module**
  - `mod_database_login` now includes an EN/FR language toggle at the
    login step
  - Language choice is synced to the main app language selector across
    all 7 Shiny apps
  - Checkbox “Use saved credentials” now correctly hidden when no saved
    credentials are detected

#### Bug Fixes

- **`.traits_to_genera_aggreg()` incorrect `source` assignment**
  - Fixed hardcoded `source = "species"` for all non-NA trait values;
    traits assigned via a genus-level `idtax` were incorrectly labelled
    as species-level
  - `tax_level` (already present in `individuals` via
    `add_taxa_table_taxa`) is now carried through `dataset_subset` and
    used to set `source` correctly (`"species"` for
    species/infraspecific, the actual level otherwise)
  - Applies to both categorical and numeric trait paths
  - `tax_level` is dropped before `pivot_wider` to avoid column
    duplication on join-back
- **[`register_user()`](https://umr-amap.github.io/cafriplotsR/reference/register_user.md)
  NULL parameter crash**
  - Fixed “Expected string vector of length 1” error when `institution`
    or `notes` are NULL; `glue_sql` requires length-1 values, so NULLs
    are now converted to `NA_character_` before SQL construction
- **[`add_sp_traits_measures()`](https://umr-amap.github.io/cafriplotsR/reference/add_sp_traits_measures.md)
  robustness improvements**
  - Added `con` parameter to accept an existing connection/pool instead
    of always calling
    [`call.mydb.taxa()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.taxa.md)
  - Fixed `else { new_data_renamed <- new_data }` branch that silently
    discarded the `idtax` column rename
  - Replaced deprecated
    [`dplyr::filter_at()`](https://dplyr.tidyverse.org/reference/filter_all.html)
    /
    [`dplyr::any_vars()`](https://dplyr.tidyverse.org/reference/all_vars.html)
    with
    [`dplyr::if_any()`](https://dplyr.tidyverse.org/reference/across.html)
  - Fixed [`ifelse()`](https://rdrr.io/r/base/ifelse.html) type coercion
    bug: numeric trait values were silently converted to character
  - Transaction now wraps both trait measures and features inserts (was
    committing before features)
  - `dbRollback()` errors no longer mask the original insertion error
  - Fixed [`apply()`](https://rdrr.io/r/base/apply.html) converting
    tibble rows to character vectors; replaced with
    [`lapply()`](https://rdrr.io/r/base/lapply.html)
- **`add_sp_traits_measures_features()` fixes**
  - Added `in_transaction` parameter to prevent nested `dbBegin()`
    errors when called within an outer transaction
  - Added `interactive` parameter passthrough (was defaulting to `TRUE`,
    showing console prompts in Shiny)
  - Fixed `valuetype` variable name collision with
    [`dplyr::select()`](https://dplyr.tidyverse.org/reference/select.html)
  - Added [`is.numeric()`](https://rdrr.io/r/base/numeric.html) guard on
    zero-value check to prevent NA crash with character trait columns
- **[`.link_sp_trait()`](https://umr-amap.github.io/cafriplotsR/reference/dot-link_sp_trait.md)
  range validation fix**
  - Added `!is.na()` guards on `minallowedvalue` / `maxallowedvalue`
    checks to prevent NA propagation crash when optional range limits
    are NULL
- **Trait table references migrated to main database**
  - `table_traits` → `traitlist`, `table_traits_measures` →
    `taxa_traits_measures` across all query, add, update, delete, and
    link functions
  - `mydb_taxa` → `mydb` for trait operations (traits now in
    `plots_transects` database)

#### Code Refactoring

- Switched all trait operations from taxa database (`rainbio`) to main
  database (`plots_transects`)
- Updated `R/taxa_traits_function.R`, `R/delete_functions.R`,
  `R/updates_tables_functions.R`, `R/link_table_functions.R`,
  `R/individual_features_function.R`, `R/mod_taxa_add.R`,
  `R/mod_growth_form_selector.R`

------------------------------------------------------------------------

## CafriplotsR 1.9.4 (Development)

#### New Features

- **User management system** (`R/user_management.R`)
  - [`create_user_registry()`](https://umr-amap.github.io/cafriplotsR/reference/create_user_registry.md):
    Create a `user_registry` table in the main database for tracking
    user metadata (email, institution, etc.)
  - [`register_user()`](https://umr-amap.github.io/cafriplotsR/reference/register_user.md):
    Add or update user metadata in the registry
  - [`setup_user_permissions()`](https://umr-amap.github.io/cafriplotsR/reference/setup_user_permissions.md):
    Grant/configure user permissions on main and taxa databases
  - [`get_registered_users()`](https://umr-amap.github.io/cafriplotsR/reference/get_registered_users.md):
    List registered users with their metadata
  - [`get_user_emails()`](https://umr-amap.github.io/cafriplotsR/reference/get_user_emails.md):
    Retrieve user email addresses for communications
  - [`deactivate_user()`](https://umr-amap.github.io/cafriplotsR/reference/deactivate_user.md)
    /
    [`reactivate_user()`](https://umr-amap.github.io/cafriplotsR/reference/reactivate_user.md):
    Manage user active status
- **Feature and trait categories**
  - New `category` parameter in
    [`add_trait()`](https://umr-amap.github.io/cafriplotsR/reference/add_trait.md)
    and
    [`add_subplottype()`](https://umr-amap.github.io/cafriplotsR/reference/add_subplottype.md)
    for grouping features in the UI
  - Import wizard (step 3) now shows a category selector when adding new
    traits or subplot features
- **Census summary columns in
  [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  metadata output**
  - New columns `n_census`, `first_census`, `last_census` in plot-level
    metadata
  - Exposed in all output styles
- **Grouped schema column dropdowns in import wizard**
  - [`get_schema_choices_grouped()`](https://umr-amap.github.io/cafriplotsR/reference/get_schema_choices_grouped.md):
    Builds optgroup-organized choices for column mapping dropdowns
  - Columns grouped by category, with most-similar matches sorted to the
    top per group
- **Apply fuzzy matches button in specimen lookup module**
  - Users can now review and confirm fuzzy collector/specimen matches
    before applying them
- **Long format output for individual features in
  [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)**
  - New `individual_features_format = c("wide", "long")` parameter
    (default: `"wide"`)
  - Wide format (existing behaviour): one row per individual with trait
    columns pivoted wide
  - Long format: one row per individual × measurement (`trait`,
    `traitvalue`, `traitvalue_char`, `valuetype`, `census_date`)
  - Census filtering (`census_strategy`, `show_multiple_census`) applies
    to both formats
  - `concatenate_stem = TRUE` is incompatible with long format and
    raises an informative error
  - Option exposed in the **Census Handling** section of the interactive
    query-plots Shiny app
- **Consistent `plot_id` column across all output styles**
  - `id_liste_plots` is now always renamed to `plot_id` in metadata
    output, regardless of output style
  - Enables reliable chaining:
    `query_plots(id_plot = metadata$metadata$plot_id, ...)`
  - `remove_patterns` regex updated to also preserve `id_liste_plots`
    (like `id_n`)

#### Bug Fixes

- **Shiny app query-plots — results reset when query parameters change**
  - Going back to the query builder and changing filters, plot
    selection, or extraction options now clears the results section
  - Prevents stale extraction results from being displayed alongside a
    new metadata query
- **Shiny app query-plots — generated R code now reflects actual
  extraction**
  - Code preview captures plot IDs at extraction time (not live
    selection state)
  - Individuals code always uses `metadata$metadata$plot_id` when a
    metadata query preceded extraction, regardless of how many plots
    were selected
  - Fixed metadata viewer failing to find the `plot_id` column (was only
    checking legacy names `id_liste_plots` / `id_plot`)

#### Documentation

- Updated vignettes (`using-query-plots.Rmd`,
  `using-query-plots-fr.Rmd`) with `individual_features_format`
  parameter in the **Census Handling** section

------------------------------------------------------------------------

## CafriplotsR 1.9.3 (Development)

#### New Features

- **Improved parameter naming in
  [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)**
  - New `extract_coordinates` parameter replaces `show_all_coordinates`
    for better clarity
  - More intuitive name better describes the action: extracting
    coordinate data from subplots
  - When TRUE, returns `coordinates` (raw data) and `coordinates_sf`
    (spatial features) in output list
  - Old parameter `show_all_coordinates` still works but shows
    deprecation warning
  - Will be removed in a future version (2.0.0)
- **Enhanced column mapping with pattern/substring synonym matching**
  - Column mapping now recognizes synonyms embedded in larger strings
    (e.g., “DBH \[cm\]” matches “dbh” → `stem_diameter`)
  - Normalizes both user columns and synonyms by removing special
    characters, brackets, spaces
  - Minimum 3-character synonym length to avoid false positives
  - Composite scoring: prioritizes longest synonym match (×100), then
    column similarity (×10) as tiebreaker
  - Dynamic confidence scoring (0.80-0.90) based on similarity for
    pattern matches
  - Works across all import types: plots, individuals, and traits
  - Dramatically improves auto-mapping success rate for datasets with
    unit annotations
- **Smart deduplication for duplicate column mappings**
  - Automatically detects when multiple user columns map to the same
    database column
  - Keeps only the best mapping based on priority: exact match \> exact
    synonym \> pattern synonym \> fuzzy
  - Unmaps lower-quality duplicates (sets to skip) to prevent data
    conflicts
  - Console/log output shows which columns were kept and which were
    unmarked
  - Example: “original_tax_name”, “Espece”, “Espece N” all mapping to
    `original_tax_name` → keeps exact match, skips others
  - Prevents import errors from ambiguous column data sources
- **Similarity-based dropdown sorting in column mapping UI**
  - Import wizard dropdowns now show database columns sorted by
    similarity to user column name
  - Each user column gets its own relevance-ranked dropdown (not global
    alphabetical)
  - Most similar options appear first, making manual mapping intuitive
  - Uses same string similarity algorithm as fuzzy matching
  - Significantly improves UX for columns that weren’t auto-mapped
- **Auto-fill missing taxonomy with Magnoliopsida**
  - Missing `idtax_n` values are automatically filled with 351190
    (Magnoliopsida class)
  - Converts taxonomy validation errors to warnings for missing
    `idtax_n` and `original_tax_name`
  - Clear messaging: “Missing idtax_n are considered to be unidentified
    stems”
  - Allows import to proceed for unidentified individuals while
    providing placeholder taxonomy
  - Users can update taxonomy later when identification becomes
    available
- **Enhanced validation error messages with expected units**
  - Min/max range validation errors now include expected unit
    information
  - Example: “Trait ‘height_of_stem_diameter’ has 5930 value(s) above
    maximum allowed (30) (expected unit: m)”
  - Helps users quickly identify unit mismatches (cm vs m, mm vs cm,
    etc.)
  - Only appends unit info when trait has `expectedunit` defined in
    database
  - Reduces debugging time and prevents data import errors
- **Database backup and restore functions**
  - New
    [`backup_database()`](https://umr-amap.github.io/cafriplotsR/reference/backup_database.md)
    function creates timestamped PostgreSQL backups using pg_dump
  - Supports both main (`plots_transects`) and taxa (`rainbio`)
    databases
  - Backup files use format: `database_backup_YYYY-MM-DD_HH-MM-SS.dump`
  - Optional compression (enabled by default) for smaller file sizes
  - New
    [`list_backups()`](https://umr-amap.github.io/cafriplotsR/reference/list_backups.md)
    function shows all available backups with timestamps and sizes
  - New
    [`restore_database()`](https://umr-amap.github.io/cafriplotsR/reference/restore_database.md)
    function restores from backup with safety confirmations
  - New
    [`cleanup_old_backups()`](https://umr-amap.github.io/cafriplotsR/reference/cleanup_old_backups.md)
    function removes backups older than specified days (with dry-run
    mode)
  - Proper Windows path handling using short path names (8.3 format) to
    avoid space issues
  - Secure password handling via PGPASSWORD environment variable
  - Requires PostgreSQL client tools (pg_dump/pg_restore) installed and
    in PATH

#### Bug Fixes

- **Fixed missing `stringr::` namespace prefix in coordinate
  extraction**
  - Added `stringr::` prefix to `str_split()` calls in coordinate
    extraction code
  - Fixes “impossible de trouver la fonction ‘str_split’” error in
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    with `show_all_coordinates = TRUE`
  - Affects `functions_manip_db.R` lines 351-354 in coordinate
    processing
  - `stringr` was already in package dependencies, just needed proper
    namespace usage
- **Fixed missing `purrr` dependency for coordinate extraction**
  - Added `purrr` to package Imports (required by
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    with `show_all_coordinates = TRUE`)
  - Fixed unnamespaced `map_chr()` calls to use
    [`purrr::map_chr()`](https://purrr.tidyverse.org/reference/map.html)
    in coordinate processing
  - Resolves “dépendance ‘tidytable’ pas chargée (necessaire pour
    coordinates)” error message
  - Affects `functions_manip_db.R` coordinate extraction when querying
    subplot coordinates

#### Code Refactoring

- **Refactored `generate_rmd_export_plot.R` script**
  - Better structure with clear configuration, validation, and
    processing sections
  - Comprehensive error handling for each quadrat and plot
  - Improved user feedback with `cli` package progress messages
  - Validates output directory and template existence before processing
  - Tracks results and errors for each operation
  - Final summary with counts of generated files and any errors
  - Optional cleanup of individual PDFs after merging
  - Remains as internal/non-exported script for user convenience

#### Documentation

- **Added FUTURE_IMPROVEMENTS.md**
  - Documents enhancement idea for database-backed synonym system for
    traits
  - Currently trait synonyms are hardcoded in R; proposal to store in
    `table_traits` table
  - Includes implementation roadmap and related files for future
    development

## CafriplotsR 1.9.2 (Development)

#### Bug Fixes

- **Fixed empty specimen handling in
  [`merge_individuals_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/merge_individuals_taxa.md)**
  - When no specimens are linked to individuals, function was creating
    empty tibble without proper column structure
  - Caused “Column ‘id_specimen’ doesn’t exist” error in
    [`dplyr::select()`](https://dplyr.tidyverse.org/reference/select.html)
  - Now creates empty tibble with correct column structure (id_specimen,
    idtax_specimen_f, colnam_specimen, colnbr, suffix)
  - Fixes error in
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    with `extract_individuals = TRUE` when plots have no linked
    specimens
- **Fixed connection retry logic for trait measurement features
  queries**
  - Replaced direct
    [`DBI::dbGetQuery()`](https://dbi.r-dbi.org/reference/dbGetQuery.html)
    calls with
    [`func_try_fetch()`](https://umr-amap.github.io/cafriplotsR/reference/func_try_fetch.md)
    in measurement features functions
  - Automatic retry (up to 10 attempts) when database connections are
    lost or timeout
  - Affected functions:
    [`count_measurement_features()`](https://umr-amap.github.io/cafriplotsR/reference/count_measurement_features.md),
    [`fetch_measurement_features_raw()`](https://umr-amap.github.io/cafriplotsR/reference/fetch_measurement_features_raw.md),
    [`fetch_taxa_trait_measurements()`](https://umr-amap.github.io/cafriplotsR/reference/fetch_taxa_trait_measurements.md),
    [`pivot_table_references()`](https://umr-amap.github.io/cafriplotsR/reference/pivot_table_references.md)
  - Prevents “server closed the connection unexpectedly” errors in
    long-running Shiny sessions
  - Users no longer need to manually rerun queries after connection
    failures
- **Fixed duplicate rows when including measurement features**
  - [`query_taxa_traits()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa_traits.md)
    and
    [`query_individual_features()`](https://umr-amap.github.io/cafriplotsR/reference/query_individual_features.md)
    with `include_measurement_features = TRUE` were creating duplicate
    rows for same `id_trait_measures`
  - Root cause: Multiple feature records per measurement (e.g., separate
    records for `try_dataset_id` and `try_observation_id`) were being
    kept as separate rows
  - Modified
    [`pivot_features_by_type()`](https://umr-amap.github.io/cafriplotsR/reference/pivot_features_by_type.md)
    and
    [`pivot_table_references()`](https://umr-amap.github.io/cafriplotsR/reference/pivot_table_references.md)
    to aggregate features by `id_trait_measures` only
  - Multiple feature values are now properly concatenated with `|`
    separator in single row
  - Added safety check in
    [`pivot_measurement_features()`](https://umr-amap.github.io/cafriplotsR/reference/pivot_measurement_features.md)
    to ensure one row per measurement
- **Fixed missing id_col in pivoted measurement features**
  - `id_ind_meas_feat` (individuals) and `id_taxa_trait_feat` (taxa)
    columns were lost during pivot operations
  - Modified
    [`pivot_measurement_features()`](https://umr-amap.github.io/cafriplotsR/reference/pivot_measurement_features.md)
    to pre-aggregate feature IDs separately and join back after pivoting
  - Feature IDs are now properly preserved and concatenated when
    multiple features exist per measurement
  - Prevents “objet ‘id_ind_meas_feat’ introuvable” errors in downstream
    code
- **Fixed census-linked measurements exclusion in
  [`query_individual_features()`](https://umr-amap.github.io/cafriplotsR/reference/query_individual_features.md)**
  - When `include_multi_census = FALSE`, measurements linked to
    subplots/censuses (having `id_sub_plots`) were incorrectly excluded
    from results
  - Now properly aggregates census-linked measurements by individual
    when `include_multi_census = FALSE`
  - When `include_multi_census = TRUE`, still keeps separate rows for
    each subplot/census
  - Affects both numeric and character trait pivoting
- **Fixed R code generation bug in Shiny app for individual features**
  - `mod_code_preview` was always generating `individuals$extract$id_n`
    regardless of `output_style`
  - Now correctly generates `individuals$individuals$id_n` for standard
    output styles
  - Only uses `individuals$extract$id_n` when `output_style = "full"`
  - Prevents “Column ‘id_n’ not found” errors when copying generated
    code
- **Optimized
  [`merge_individuals_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/merge_individuals_taxa.md)
  performance**
  - Was loading entire `table_idtax` synonym table (could be millions of
    rows) causing long delays
  - Now fetches individuals first, then loads only the synonyms needed
    for those specific taxa
  - Also optimized specimen and specimen-link queries to filter early
  - Added detailed progress indicators at each step
  - Dramatically improves query speed for large databases
- **Fixed timeout errors for large individual features queries**
  - Count query with huge IN clauses (\>10,000 measurements) was causing
    “SSL SYSCALL error: EOF detected”
  - Now skips count query for very large datasets to avoid timeout
  - Reduced chunking threshold from 15,000 to 5,000 for more aggressive
    chunking
  - Added better progress indicators throughout the query process

#### New Features

- **Comprehensive permission management for import wizard**
  - New
    [`setup_import_wizard_permissions()`](https://umr-amap.github.io/cafriplotsR/reference/setup_import_wizard_permissions.md) -
    one-command setup for all import permissions
  - New
    [`grant_all_table_permissions()`](https://umr-amap.github.io/cafriplotsR/reference/grant_all_table_permissions.md) -
    grant on ALL existing tables and sequences
  - New
    [`grant_plot_insert_permissions()`](https://umr-amap.github.io/cafriplotsR/reference/grant_plot_insert_permissions.md) -
    grant specific table permissions
  - New
    [`diagnose_plot_permissions()`](https://umr-amap.github.io/cafriplotsR/reference/diagnose_plot_permissions.md) -
    diagnose permission issues
  - New
    [`diagnose_add_person_setup()`](https://umr-amap.github.io/cafriplotsR/reference/diagnose_add_person_setup.md) -
    check if secure functions are available
  - Automatic sequence discovery - finds and grants permissions on all
    sequences for tables
  - Handles missing tables gracefully - skips non-existent tables
    without failing
  - Comprehensive error messages guide users through permission setup
  - Supports granting to specific users or PUBLIC (all users)
  - RLS policies remain intact - table permissions don’t affect
    row-level security
- **Safe plot deletion with transaction support**
  - New
    [`safe_delete_plot()`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_plot.md)
    function for safely deleting plots and all related data
  - **Dry-run mode by default** - preview what will be deleted before
    actually deleting
  - Shows detailed counts: individuals, trait measurements, measurement
    features, subplots
  - Requires explicit confirmation (can be bypassed with `force = TRUE`)
  - Uses database transactions - rolls back all changes if any step
    fails
  - Correct cascade deletion order respects foreign key constraints:
    1.  Measurement features → 2. Trait measurements → 3. Individuals
        → 4. Subplots → 5. Plot
  - Detailed progress logging at each step
  - Options to keep individuals or subplots if needed
  - Returns deletion summary for verification
  - See documentation:
    [`?safe_delete_plot`](https://umr-amap.github.io/cafriplotsR/reference/safe_delete_plot.md)
- **Secure function for adding people without INSERT permissions**
  - New
    [`setup_add_person_function()`](https://umr-amap.github.io/cafriplotsR/reference/setup_add_person_function.md)
    creates a PostgreSQL SECURITY DEFINER function
  - Database administrators run this once to enable all users to add
    people to `table_colnam`
  - Users without INSERT permission can now add people through the
    import wizard
  - Automatic fallback: tries secure function first, then direct INSERT
    if available
  - Improved error messages guide users to contact admin if permissions
    lacking
  - New functions:
    [`add_person_to_db()`](https://umr-amap.github.io/cafriplotsR/reference/add_person_to_db.md),
    [`grant_lookup_table_permissions()`](https://umr-amap.github.io/cafriplotsR/reference/grant_lookup_table_permissions.md)
  - See documentation:
    [`?setup_add_person_function`](https://umr-amap.github.io/cafriplotsR/reference/setup_add_person_function.md)
- **Improved user experience for individual features display**
  - Removed internal `id_ind_meas_feat` column from results when
    metadata is included
  - Added informative note in Shiny app explaining `id_data_individuals`
    corresponds to `id_n` in individuals table
  - Helps users understand how to join individual features with
    individuals data
  - Bilingual support (English/French)
- **Long format traits table in taxonomic match Shiny app**
  - Added tabbed interface to traits enrichment module in
    [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
  - Two views now available after fetching traits:
    - **Wide Format (Aggregated)**: One row per taxon with trait columns
      (existing functionality preserved)
    - **Long Format (Detailed)**: One row per measurement with all
      metadata
  - Long format automatically includes:
    - Measurement remarks (`include_remarks = TRUE`)
    - Measurement features (`include_measurement_features = TRUE`)
    - Original input names, matched names, and corrected names for
      traceability
    - All measurement metadata (basisofrecord, traitdescription,
      expectedunit, etc.)
  - Separate download buttons for each format (`.xlsx` export)
  - Full bilingual support (English/French) with 9 new translations
  - Equivalent to calling
    `query_taxa_traits(format = "long", include_remarks = TRUE, include_measurement_features = TRUE)`
- **Individual Features Query in Plot Query App**
  - Added optional individual-level features extraction to
    [`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md)
  - New collapsible configuration panel for querying individual features
    separately using
    [`query_individual_features()`](https://umr-amap.github.io/cafriplotsR/reference/query_individual_features.md)
  - Extracts features from already-loaded individuals data (uses `id_n`
    column)
  - Configurable parameters:
    - Trait selection (all traits or specific trait IDs)
    - Output format (wide with aggregation or long without aggregation)
    - Multi-census data inclusion
    - Measurement metadata inclusion
    - Census strategy
  - Results displayed in separate “Individual Features” tab
  - Included in all export formats (Excel, CSV, RDS)
  - Dynamic R code generation shows equivalent
    [`query_individual_features()`](https://umr-amap.github.io/cafriplotsR/reference/query_individual_features.md)
    call
  - Format explanations:
    - Wide format: one row per individual, measurements as columns
      (aggregated if multiple observations)
    - Long format: one row per measurement (complete representation, no
      aggregation)
  - Full bilingual support with 30+ new translations
  - Positioned logically after individual extraction button for
    intuitive workflow

## CafriplotsR 1.9.1 (2026-01-18)

#### New Features

- **Census Information Module for Import Wizard**
  - New Step 8 in plot metadata import wizard for adding first census
    information
  - Automatically detects and displays people features (team_leader,
    principal_investigator, etc.) from imported plot metadata
  - Auto-prefills census date fields from plot database
  - Non-interactive census creation suitable for Shiny environment
  - Directly inserts people features into `data_subplot_feat` bypassing
    string-to-ID conversion issues
  - Shows read-only summary of people information that will be copied to
    census
  - Full bilingual support (English/French) with 42 new translations
- **Taxonomic Backbone Management App**
  - New interactive Shiny app
    [`launch_taxo_backbone_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxo_backbone_app.md)
    for managing the taxonomic reference database
  - Browse and search taxonomic entries at all hierarchical levels
    (family, genus, species, infraspecific)
  - Visualize full taxonomic hierarchy using the hybrid system (flat
    columns + id_parent tree structure)
  - Add new taxa with automatic parent linking and hierarchy validation
  - Modify existing taxa with automatic cascade updates to maintain
    consistency
  - Comprehensive synonymy management:
    - Set new synonymy relationships
    - Reverse synonymy (swap synonym with accepted name)
    - Cancel synonymy (make taxon independent)
  - Hierarchy consistency checking with automatic fixing of missing
    parent links
  - Full bilingual support (English/French) with shiny.i18n integration
- **Cascade Update System for Taxonomic Hierarchy**
  - When modifying upper taxonomic fields (tax_fam, tax_order,
    tax_famclass), changes automatically cascade to all descendants
  - Detects all affected taxa via id_parent relationships (recursive
    traversal)
  - Shows warning modal with list of affected descendants before
    execution
  - Automatically finds or creates upper taxon entries (e.g., creates
    “Asterales” order when referenced)
  - Updates both flat taxonomic columns AND id_parent relationships
    atomically
  - Maintains consistency between denormalized columns and hierarchical
    structure
  - Transaction-safe with automatic rollback on errors
- **Enhanced Hierarchy Consistency Checking**
  - [`check_hierarchy_consistency()`](https://umr-amap.github.io/cafriplotsR/reference/check_hierarchy_consistency.md)
    now detects taxa with missing parent links
  - Six types of consistency checks:
    1.  Species → genus mismatch
    2.  Genus → family mismatch
    3.  Family → order mismatch
    4.  Order → class mismatch
    5.  Infraspecific → species mismatch
    6.  **NEW**: Missing parent links (taxa with upper fields but no
        id_parent)
  - `fix = TRUE` parameter automatically resolves all detected issues
  - Finds and links appropriate parent entries for orphaned taxa
- **Search with Child Taxa Inclusion**
  - New “Include child taxa” option in taxonomic search
  - Recursively retrieves all descendants via id_parent relationships
  - Example: Search “Fabaceae” → returns family + all genera + all
    species in that family
  - Supports up to 10 levels of recursion for safety
  - Automatically adds traits to all retrieved child taxa
- **Comprehensive Vignettes for Backbone Management**
  - Bilingual vignettes explaining the taxonomic backbone app:
    - English: `vignettes/taxonomic-backbone-app.Rmd`
    - French: `vignettes/taxonomic-backbone-app-fr.Rmd`
  - Detailed documentation of:
    - Hybrid taxonomic system architecture
    - All app features with step-by-step workflows
    - Cascade update examples with real scenarios
    - Best practices for taxonomy management
    - Troubleshooting common issues
  - Added to pkgdown site under “Tools” section

#### Bug Fixes

- **Fixed Import Wizard Mapping Reset on New File Upload**
  - Column mappings now properly reset when user uploads a new file
    mid-workflow
  - Detects data changes by tracking column names between uploads
  - Resets user_modified_mappings and recreates observers when data
    structure changes
  - Prevents “indice hors limites” errors when old mappings reference
    non-existent columns
- **Fixed Census Module Input Initialization Crash**
  - Added proper NULL/length checks before comparing input values
  - Uses [`shiny::req()`](https://rdrr.io/pkg/shiny/man/req.html) to
    wait for UI inputs to initialize before accessing them
  - Prevents “l’argument est de longueur nulle” (argument is of zero
    length) errors on module load
- **Fixed Exact Match Search Behavior**
  - Removed automatic fuzzy fallback when `exact_match = TRUE`
  - Now returns NULL when no exact match found instead of falling back
    to fuzzy matching
  - Changed default to fuzzy matching (exact match checkbox unchecked by
    default)
- **Fixed Synonym Priority in Search Results**
  - When duplicates exist (e.g., multiple “Fabaceae” entries), accepted
    taxa now appear first
  - SQL queries prioritize entries where `idtax_good_n IS NULL`
    (accepted names)
  - Fixed PostgreSQL `SELECT DISTINCT` + `ORDER BY` compatibility issue
    using subqueries
  - `check_synonymy = FALSE` now properly excludes synonyms instead of
    just skipping resolution
- **Fixed Pool Connection Errors**
  - Fixed “Not supported for pool objects” errors in multiple modules:
    - Cancel synonymy operation
    - Modify taxon operation
    - Search with include children option
  - Added proper `con` parameter passing to
    [`update_dico_name()`](https://umr-amap.github.io/cafriplotsR/reference/update_dico_name.md)
    calls
  - Added `tryCatch` wrappers for `poolReturn()` to handle “already
    returned” errors gracefully
- **Fixed NA Value Handling in Taxonomic Operations**
  - Created `na_to_empty()` helper function for safe NA/NULL handling
  - Fixed “valeur manquante là où TRUE / FALSE est requis” errors in:
    - Taxon modification form prefill
    - Taxon field change tracking
    - Taxon display rendering
  - Fixed hierarchy visualization crashes when viewing upper taxa
    (family, order, class)
  - Added safe NA checks in hierarchy tree building and breadcrumb path
    generation
  - Created `has_value()` helper for safe field validation with NA/NULL
    handling

#### Code Refactoring

- **Enhanced
  [`query_subplots()`](https://umr-amap.github.io/cafriplotsR/reference/query_subplots.md)
  Pool Connection Support**
  - Added `con` parameter to support pool connections in Shiny
    environments
  - Passes connection through to
    [`query_plot_features()`](https://umr-amap.github.io/cafriplotsR/reference/query_plot_features.md)
    for consistent connection handling
  - Prevents unnecessary connection creation when using connection pools
- **Non-Interactive Census Creation**
  - Refactored census addition to bypass
    [`add_subplot_observations_feat()`](https://umr-amap.github.io/cafriplotsR/reference/add_subplot_observations_feat.md)
    string-to-ID conversion
  - Two-step process: creates census records first, then directly
    inserts people features into `data_subplot_feat`
  - Properly structures dataframe to match `data_subplot_feat` schema
    with all required columns
  - Uses `typevalue` column for census number storage (not a dedicated
    `census` column)
- **Improved Taxonomic Hierarchy Functions**
  - [`get_taxon_hierarchy()`](https://umr-amap.github.io/cafriplotsR/reference/get_taxon_hierarchy.md)
    now uses safe NA handling throughout
  - [`build_hierarchy_tree_html()`](https://umr-amap.github.io/cafriplotsR/reference/build_hierarchy_tree_html.md)
    safely compares IDs with explicit NA checks
  - [`build_breadcrumb_path()`](https://umr-amap.github.io/cafriplotsR/reference/build_breadcrumb_path.md)
    validates current level before comparisons
- **Enhanced Synonym Management**
  - Reverse synonym feature with automatic cascade to other synonyms
  - Direct SQL updates for atomic synonym operations
  - Warns about affected taxa before executing changes

#### Documentation

- **Updated Search UI Labels**
  - Changed “Binomial search” to “Name search (any taxonomic level)”
  - Updated placeholders to show family/genus/species examples
  - Clarified that search works for all taxonomic levels, not just
    binomials
- **Enhanced CLAUDE.md Guidelines**
  - Documented plot data storage architecture (flat columns vs lookup
    columns vs features)
  - Clarified `subplotype_list` feature type categories
  - Added examples for dynamic lookup feature identification

## CafriplotsR 1.9.0 (2026-01-09)

#### New Features

- **Herbarium Specimen Linking System**
  - New interactive Shiny app
    [`launch_individual_specimen_linking_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_individual_specimen_linking_app.md)
    for linking herbarium specimens to individual trees
  - Creates formal database-level connections between inventory
    individuals and herbarium specimens
  - Enables automatic taxonomic updates: when specimens are revised by
    taxonomists, linked individuals inherit updated taxonomy
  - Supports two link types:
    - `type_individual`: Direct evidence (specimen collected FROM this
      specific tree)
    - `referenced_individual`: Indirect evidence (tree field-identified
      as same species as specimen tree)
  - Extends specimen utility: one specimen can provide taxonomic updates
    to multiple field-identified trees
  - Six-step workflow: Select individuals → Parse herbarium info → Match
    collectors → Retrieve specimens → Validate taxonomy → Create links
  - Comprehensive taxonomic validation with family/genus/species
    comparison and visual indicators
  - Full bilingual support (English/French) with shiny.i18n integration
- **Specimen Linking Documentation**
  - Comprehensive bilingual vignettes explaining specimen linking
    workflow and scientific rationale
  - English: `vignettes/specimen_linking_workflow.Rmd`
  - French: `vignettes/specimen_linking_workflow-fr.Rmd`
  - README.md section highlighting specimen linking as key feature for
    long-term data quality
  - French README vignette (`vignettes/readme-fr.Rmd`) updated with
    specimen linking section
  - Clear explanation of the two-column system (`herbarium_nbe_type` vs
    `herbarium_nbe_char`)
  - Rationale for extending specimen utility while acknowledging
    confidence trade-offs
- **Modular Specimen Linking Architecture**
  - New R6 classes for efficient batch querying:
    - `SpecimenFilterBuilder`: Build complex specimen queries with
      multiple filters
    - `SpecimenFetcher`: Execute batch specimen retrieval with
      connection pooling
  - New Shiny modules for specimen linking workflow:
    - `mod_herbarium_parser`: Parse herbarium references from text
      (collector names, specimen numbers)
    - `mod_specimen_retriever`: Batch-retrieve specimens by collector
      and number ranges
    - `mod_taxonomic_validator`: Validate taxonomic concordance with
      visual indicators
    - `mod_individual_search`: Search individuals with herbarium
      information
    - `mod_specimen_search`: Search specimens database
    - `mod_link_preview`: Preview and review proposed links before
      creation
    - `mod_link_executor`: Execute batch link creation with validation
  - Reusable components support both individual-specimen and
    specimen-only workflows

#### Performance Improvements

- **Optimized Batch Validation**
  - Link validation now uses batch queries instead of row-by-row checks
  - Performance improvement: ~200x faster (3 queries vs 639 queries for
    213 links)
  - Validates all specimen IDs, individual IDs, and link type IDs in
    parallel
  - Eliminates app hanging during validation step
- **Optimized Specimen Retrieval**
  - Batch retrieval by collector with min/max specimen number ranges
  - Instead of N individual queries (one per specimen), makes 1 query
    per collector
  - Example: 222 specimens from 3 collectors = 3 queries instead of 222

#### Bug Fixes

- **Fixed Taxonomic Match Classification**
  - “Same Genus” and “Same Family” categories now correctly count links
  - Previously, links where genus AND species matched were incorrectly
    classified as “same_genus”
  - Now properly handles synonym cases: if genus+species both match even
    when idtax_n differs → classified as “exact”
  - Categories are now mutually exclusive: exact → same_genus (species
    differs) → same_family (genus differs) → different_family
- **Fixed Taxonomic Validation for Specimen Links**
  - Dynamically constructs full taxonomic names (`full_name_no_auth`)
    from base columns (`tax_gen`, `tax_esp`, `tax_nam01`)
  - Handles all taxonomic levels: infraspecific, species, genus
  - Fixes “Missing columns in taxa_info” error in validation step

#### User Experience Improvements

- **Opt-Out Selection System for Link Validation**
  - All links now pre-selected by default (opt-out instead of opt-in)
  - Users can uncheck links to reject rather than checking 200+ links
    individually
  - New selection controls:
    - “Select All” - Re-select all links
    - “Deselect All” - Clear all selections
    - “Reject Different Family” - Auto-reject links with taxonomic
      family mismatches
  - Visual selection status column with ✓/✗ indicators and color coding
  - Interactive table: click rows to toggle selection
- **Prerequisites Information in Linking App**
  - Prominent yellow warning box explaining prerequisites before
    starting
  - Clear explanation of two column types (`herbarium_nbe_type` vs
    `herbarium_nbe_char`)
  - Distinguishes direct evidence (high confidence) from indirect
    evidence (lower confidence)
  - Explains rationale for extending specimen utility across multiple
    trees

#### Database Schema

- **New Tables and Migrations**
  - `link_individual_specimen`: Stores specimen-individual links with
    audit trails
  - `linktypelist`: Lookup table for link types (type_individual,
    referenced_individual)
  - Migration functions for adding audit columns and link type tracking
  - Functions: `run_specimen_links_migration()`,
    `verify_specimen_links_migration()`

------------------------------------------------------------------------

## CafriplotsR 1.8.2 (2026-01-05)

#### Bug Fixes

- **Fixed multiple Import Wizard issues for individuals import**
  - Automatic column matching now includes trait/feature columns
    (stem_diameter, tree_height, etc.)
  - Fixed “objet de type ‘closure’ non indiçable” i18n error in lookup
    matching step when no lookups needed
  - Fixed “Not supported for pool objects” error in taxonomy validation
    by using dplyr instead of DBI::dbReadTable
  - Fixed “nombre de dimensions incorrect” error in dry run by detecting
    import type and calling correct import function
  - Fixed preview showing unmapped columns (like multi_tiges_id) - now
    only shows columns actually mapped by user
  - Preview module now correctly handles individuals import list
    structure (individuals + features data frames)
  - Import Step 7 now properly detects and handles both plots and
    individuals imports
- **Fixed validation issues for flexible data import**
  - Duplicate tags within plots now trigger warnings instead of errors
    (allows intentional duplicates)
  - Fixed taxa table name from incorrect “taxonomic_table” to correct
    “table_taxa”
  - Validation now only adds truly required columns, not all possible
    optional columns
- **Improved database connection resilience for laptop sleep/wake
  cycles**
  - Added connection validation every 60 seconds to detect stale
    connections
  - Added onActivate callback to validate connections before use
  - Prevents “SSL SYSCALL error: EOF detected” after laptop wakes from
    sleep
  - Applied to both main and taxa database connection pools

#### New Features

- **Added French translations for Import Wizard validation section**
  - All validation messages, progress indicators, and UI labels now
    translated
  - Includes error messages, summary cards, and alert messages
  - Follows i18n best practices with i18n()\$t() pattern in server
    functions

#### Dependencies

- Added `plotly` to package Imports (required by plot statistics module
  in shiny_app_query_plots)

------------------------------------------------------------------------

## CafriplotsR 1.8.1 (2025-12-12)

#### New Features

- **Taxonomic backbone caching system for improved performance**
  - Local caching for taxonomic backbone dramatically improves
    performance with slow internet
  - After first download, subsequent app launches load backbone from
    cache (~1 second vs 5-30 seconds)
  - Performance improvement: 10-70x faster on subsequent runs
  - Interactive modal allows choosing between cached or fresh backbone
  - Cache displays age and file size for informed decision-making
  - Cache location: platform-appropriate user cache directory via
    `rappdirs`
  - New exported function
    [`delete_backbone_cache()`](https://umr-amap.github.io/cafriplotsR/reference/delete_backbone_cache.md)
    for manual cache clearing
  - Added `rappdirs` package dependency
- **Row-level security improvements with `created_by` migration**
  - New `created_by` column tracks which user created each plot
  - Migration function `migrate_add_created_by()` safely adds column and
    updates policies
  - Simplified import function: automatic privilege management
  - Users automatically get access to plots they create
  - Function `check_created_by_migration()` checks migration status
- **Enhanced
  [`define_user_policy()`](https://umr-amap.github.io/cafriplotsR/reference/define_user_policy.md)
  with automatic privilege grants**
  - Automatically grants necessary table privileges (SELECT, INSERT,
    UPDATE) when creating policies
  - Eliminates manual privilege management for administrators
  - Covers all relevant tables: plots, subplots, individuals, features,
    traits
- **Improved plot ID query with multi-column matching**
  - Plot retrieval now matches on multiple identifying columns beyond
    just `id_table_liste_plots`
  - Handles `admin_code`, `plot_code`, and `plot_name` for flexible
    querying
  - Reduces need to know exact internal IDs

#### Bug Fixes

- **Fixed
  [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  ignoring provided database connections**
  - Function now properly respects `con` parameter when provided
  - Prevents unnecessary connection creation when using connection pools
  - Critical for Shiny apps using reactive database connections
- **Fixed
  [`.link_subplotype()`](https://umr-amap.github.io/cafriplotsR/reference/dot-link_subplotype.md)
  missing connection parameter**
  - Function now accepts and uses provided database connection
  - Ensures transaction consistency during imports
  - Prevents connection errors in multi-step workflows
- **Fixed multiple RLS policy issues preventing imports**
  - INSERT operations now work correctly for non-admin users
  - RETURNING clause properly returns inserted plot IDs despite RLS
    restrictions
  - SELECT policy adjusted to allow RETURNING without exposing other
    users’ data
  - All users can now import plots regardless of RLS configuration
- **Fixed Import Wizard lookup matcher performance issues**
  - Eliminated UI freeze when matching large lookup tables
  - Enhanced name matching with better fuzzy algorithms
  - Improved responsiveness during interactive matching
- **Fixed Import Wizard validation and conversion issues**
  - Exact-matched lookup values now properly converted to IDs before
    validation
  - Prevents validation errors for values that were successfully matched
  - Duplicate column mapping now detected and prevented in Step 3
- **Fixed multiple i18n reactive call errors in Import Wizard**
  - Corrected reactive i18n calls in Step 1, Step 2, and other modules
  - Fixed missing i18n parameters in module calls
  - Removed duplicate translations from translation.json
- **Fixed graphics parameter error in mapview map creation**
  - Added error handling for graphics device issues
  - Required BIOMASS \>= 2.2.4 to prevent
    [`par()`](https://rdrr.io/r/graphics/par.html) parameter errors
  - Graceful fallback when map creation fails

#### Documentation

- **Added critical security warnings for database credentials**
  - CLAUDE.md now includes prominent warnings about credential
    management
  - Clear guidelines for using placeholder credentials in examples
  - Instructions for credential leak response
- **Updated Import Wizard documentation**
  - Vignettes restructured to feature Shiny Import Wizard prominently
  - Added i18n and translation management guidelines to CLAUDE.md
- **Added package citation information**
  - Citation section added to README files (EN and FR)
  - Updated DESCRIPTION with proper author roles and ORCID
  - Package now citable via `citation("CafriplotsR")`

#### Infrastructure

- **Cleaned up version control**
  - Removed xlsx, csv, gpkg data files from tracking
  - Removed geospatial temporary and KML files
  - Removed R Markdown cache and generated files
  - Removed RStudio Connect deployment files
  - Added working .Rmd files to .gitignore to prevent credential leaks
  - Added .Rprofile to .gitignore
- **GitHub Actions workflows**
  - Added Claude Code Review workflow for automated code review
  - Added Claude PR Assistant workflow for pull request automation

#### Code Refactoring

- **Improved Step 7 messaging in Import Wizard**
  - Clearer explanations of row-level security and access models
  - Better guidance on admin contact for access grants
  - Updated UI based on user feedback

------------------------------------------------------------------------

## CafriplotsR 1.8.0 (2025-01-15)

#### New Features

- **Interactive Import Wizard Shiny App - Complete 7-Step Workflow**
  - New
    [`launch_import_wizard()`](https://umr-amap.github.io/cafriplotsR/reference/launch_import_wizard.md)
    function provides comprehensive plot metadata import interface
  - Full internationalization support (English/French)
  - Reuses existing validation and import functions for consistency
  - See version 1.7.2 entries below for detailed step-by-step feature
    descriptions
- **Plot Statistics & Visualizations module**
  - New “Statistics” tab in
    [`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md)
    with comprehensive summaries
  - Summary statistics: number of plots, individuals, species, families
  - Diameter statistics: mean, median, min, max
  - Interactive visualizations with ggplot2 + plotly:
    - Diameter distribution histogram with hover tooltips
    - Top N species composition bar chart (adjustable slider: 5-30
      species)
  - Download summary statistics as CSV
  - Fully bilingual (EN/FR) with i18n support
  - Smart column mapping adapts to different output styles
- **Code preview and export features**
  - Query plots app now includes code preview for reproducibility
  - Generated R code can be copied or downloaded
  - Helps users transition from GUI to programmatic workflows

#### Bug Fixes

- **Fixed census date parsing error with missing/invalid data**
  - Gracefully handles missing year/month values in census dates
  - Prevents errors when date components are NA or invalid
  - Returns NA for unparseable dates instead of crashing

#### Infrastructure

- **Added stringdist package dependency**
  - Required for fuzzy string matching in import wizard
  - Fixes import wizard initialization errors
- **Updated pkgdown website**
  - Documentation website updated with latest function references
  - Added logo to package site
  - All vignettes updated with new features

------------------------------------------------------------------------

## CafriplotsR 1.7.2 (2024-12-15)

#### New Features

- **Import Wizard: Duplicate plot detection during validation**
  - New validation step checks for potential duplicate plots in database
  - Matches on method, country, and coordinates (rounded to 3 decimals ≈
    111m precision)
  - Prevents re-importing existing plots with different names (e.g.,
    “FND32” vs “Releve32”)
  - Returns warnings (not errors) with existing plot names for user
    awareness
  - Respects row-level security (only checks plots user can access)
- **Import Wizard: UTM coordinate detection and conversion**
  - Two-stage detection system for UTM coordinates:
    - **Stage 1 (Validation)**: Detects coordinates \> 1000 with
      specific error message
    - **Stage 2 (Preview)**: Interactive converter with zone and
      hemisphere inputs
  - Uses sf package for coordinate transformation (EPSG 326XX/327XX →
    4326)
  - Converts in-place and updates preview map automatically
  - Guides users to convert rather than rejecting data
- **Import Wizard: Interactive map preview in Step 6**
  - Leaflet map displays plot locations with marker clustering
  - Auto-zoom to plot extent
  - Clickable popups show plot details (name, coordinates, method,
    country)
  - Warnings for invalid coordinates and unusual ranges
  - Info box guides users to fix reversed lat/lon by switching column
    mappings
  - Helps catch common errors: reversed coordinates, wrong coordinate
    system
- **Interactive Import Wizard Shiny App for Plot Metadata**
  - New
    [`launch_import_wizard()`](https://umr-amap.github.io/cafriplotsR/reference/launch_import_wizard.md)
    function provides comprehensive 7-step workflow for importing plot
    metadata
  - **Step 1: Choose Type** - Select import type (plots or individuals)
  - **Step 2: Upload Data** - Upload Excel/CSV files or download
    template
  - **Step 3: Map Columns** - Intelligent fuzzy column mapping with
    confidence scores and descriptions
  - **Step 4: Match Lookups** - Proactive lookup matching before
    validation
    - Analyzes all lookup columns (method, country, people fields)
    - Identifies exact matches vs. values needing matching
    - Interactive fuzzy matching with similarity scores for all
      possibilities
    - Displays method descriptions when selecting matches
    - Supports comma-separated people values (e.g., “Gilles Dauby, Hugo
      Leblanc”)
    - Each person matched individually and aggregated back
  - **Step 5: Validate** - Comprehensive data validation using matched
    values
    - Validates both IDs (after matching) and names (before matching)
    - Clear error reporting with actionable messages
  - **Step 6: Preview** - Preview cleaned data with readable names
    - Displays lookup names instead of IDs for user-friendly preview
    - Handles comma-separated people fields (shows aggregated names)
    - Download enriched data as Excel or CSV with human-readable values
  - **Step 7: Execute Import** - Live import with transaction support
    - Dry run mode for testing without database changes
    - Uses existing
      [`import_plot_metadata()`](https://umr-amap.github.io/cafriplotsR/reference/import_plot_metadata.md)
      function
    - Displays admin code for row-level security access
    - Copy to clipboard and download as .R file options
  - New module files: `R/mod_step1_choose_type.R`,
    `R/mod_step2_upload.R`, `R/mod_step3_mapping.R`,
    `R/mod_step4_lookup_matching.R`, `R/mod_step5_validation.R`,
    `R/mod_step6_preview.R`, `R/mod_step7_import.R`,
    `R/mod_lookup_matcher.R`
  - Reuses existing validation and import functions for consistency
  - Full connection pool support with proper cleanup
- **Plot Statistics & Visualizations module for Query Plots Shiny App**
  - New “Statistics” tab in
    [`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md)
    displays comprehensive plot statistics
  - Smart column mapping system automatically adapts to different output
    styles (`minimal`, `standard`, `permanent_plot`, etc.)
  - Detects column names regardless of renaming (e.g.,
    `stem_diameter`/`dbh`/`D`, `tax_sp_level`/`species`)
  - Summary statistics cards: number of plots, individuals, species
    (richness), families
  - Diameter statistics: mean, median, min, max (when diameter data
    available)
  - Interactive visualizations using `ggplot2` + `plotly`:
    - Diameter distribution histogram with hover tooltips
    - Top N species composition bar chart (adjustable slider: 5-30
      species)
  - Graceful degradation: sections automatically hide when data
    unavailable
  - Download summary statistics as CSV
  - Fully bilingual (EN/FR) with integrated i18n support
  - New module files: `R/mod_plot_statistics.R` (UI/server functions)
  - Added 24 translation strings to `inst/translations/translation.json`
  - Designed for easy expansion (guild analysis, height-diameter plots,
    basal area, etc.)
- **Bilingual support for Taxonomic Matching Shiny App**
  - Implemented full internationalization using shiny.i18n package
  - French and English interfaces with instant language switching
  - French is now the default language
  - Migrated all 7 modules to use centralized i18n translation system:
    - `mod_auto_matching` - Auto matching tab
    - `mod_column_select` - Column selection
    - `mod_data_input` - Data upload/input
    - `mod_fuzzy_suggestions` - Fuzzy match suggestions
    - `mod_name_review` - Manual review interface
    - `mod_results_export` - Results export
    - `mod_traits_enrichment` - Traits enrichment
  - Added `utils_i18n.R` with
    [`init_translator()`](https://umr-amap.github.io/cafriplotsR/reference/init_translator.md)
    and translation utilities
  - Created `inst/translations/translation.json` with comprehensive
    translations
  - Language toggle located in top-right corner of app
  - Set via `launch_taxonomic_match_app(language = "fr")` or
    `language = "en"`
- **Taxonomic Matching: Backbone caching system for improved
  performance**
  - Added local caching for taxonomic backbone to dramatically improve
    performance with slow internet connections
  - After first download, subsequent app uses load backbone from local
    cache (~1 second) instead of downloading from database (5-30
    seconds)
  - Performance improvement: 10-70x faster on subsequent runs
  - Users can choose between cached or fresh backbone via modal dialog
  - Cache displays age (e.g., “3 days ago”) and file size for informed
    decision-making
  - Cache location: `rappdirs::user_cache_dir('CafriplotsR')`
    (platform-appropriate)
  - New exported function
    [`delete_backbone_cache()`](https://umr-amap.github.io/cafriplotsR/reference/delete_backbone_cache.md)
    allows manual cache clearing
  - Added `rappdirs` package dependency
- **Taxonomic Matching: Improved similarity threshold UI**
  - Similarity threshold now displays as percentage (0-100%) instead of
    decimal (0-1)
  - Default value: 60% (previously 0.6)
  - More explicit help text: “Minimum similarity percentage for fuzzy
    matching. Names with similarity below this threshold will not be
    matched. Higher values = more strict matching (fewer but more
    accurate matches).”
  - Label updated to “Minimum similarity (%)” for clarity
  - Internal calculations still use decimal format (0-1) for
    compatibility with matching algorithms

#### Bug Fixes

- **Taxonomic Matching: Fixed progress bar not updating after manual
  review**
  - Progress bar calculation now correctly includes manually reviewed
    names in completion percentage
  - Previously only counted automatically matched names
    (exact/genus/fuzzy), causing progress to appear stuck at ~60% even
    after reviewing all remaining names
  - Connected progress tracker to review module results instead of
    auto-matching results
  - Added “Manually reviewed” line (displayed in green) to progress
    breakdown when manual reviews are performed
  - Progress now correctly shows 100% when all names are either
    auto-matched or manually reviewed
- **Import Wizard: Fixed mixed IDs and names in people column preview**
  - Preview was showing mix of numeric IDs (169, 85) and text names
    (Théophile Ayol)
  - Now processes each value individually in comma-separated lists
  - Converts numeric IDs to names, keeps text names as-is
  - Applies to all lookup columns (method, country, people fields)
- **Import Wizard: Fixed skipped columns still appearing in preview**
  - Columns set to “skip” in column mapping were still appearing in data
    preview
  - Now properly filters out NA mappings in both validation and preview
    steps
  - Removed skipped columns from data before processing
- **Import Wizard: Fixed mapping state not persisting on navigation**
  - Manual changes (e.g., skipping columns) were lost when navigating
    back
  - Added persistent `user_modified_mappings` ReactiveVal to track
    changes
  - Observers now track dropdown changes without cascade triggering
  - Returns both `mappings` (no NAs) and `mappings_with_skips` (includes
    NAs)
- **Fixed import failing with unmapped columns**
  - Import now filters out columns that were skipped during column
    mapping
  - Prevents “ERROR: column ‘X’ of relation ‘data_liste_plots’ does not
    exist”
  - Only mapped columns are included in database insertion
- **Fixed type mismatch error when joining subplot features**
  - Added explicit character type conversion for `plot_name` before
    joins
  - Prevents “Can’t join due to incompatible types” errors
  - Applies to both people features and other subplot features
- **Fixed `poolWithTransaction()` warning in Shiny app imports**
  - Import now properly handles connection pools by checking out
    dedicated connections
  - Uses
    [`pool::poolCheckout()`](http://rstudio.github.io/pool/reference/poolCheckout.md)
    and
    [`pool::poolReturn()`](http://rstudio.github.io/pool/reference/poolCheckout.md)
    for proper pool management
  - Eliminates “Please use `poolWithTransaction()` instead” warnings
- **Fixed validation errors after lookup matching**
  - Validation now correctly handles both IDs (after Step 4 matching)
    and names (before matching)
  - Detects if values are numeric (IDs) or character (names) and
    validates accordingly
  - Applies to method, country, and people column validation
- **Fixed preview and downloads showing IDs instead of names**
  - Preview now enriches lookup columns by replacing IDs with readable
    names
  - Method IDs → Method names (e.g., 18 → “Plot_40x40”)
  - Country IDs → Country names (e.g., 5 → “Cameroon”)
  - People IDs → People names with comma-separated aggregation
  - Excel and CSV downloads export enriched data with names
- **Fixed
  [`query_individual_features()`](https://umr-amap.github.io/cafriplotsR/reference/query_individual_features.md)
  ignoring `trait_ids` parameter with large datasets**
  - When querying more than 1000 individuals, the chunking mechanism was
    not passing `trait_ids` filter
  - This caused all traits to be returned instead of only the requested
    ones
  - Fixed by passing `trait_ids` parameter through
    [`fetch_with_chunking()`](https://umr-amap.github.io/cafriplotsR/reference/fetch_with_chunking.md)
    to
    [`build_trait_query()`](https://umr-amap.github.io/cafriplotsR/reference/build_trait_query.md)
  - Affects `individual_features_function.R:1319` and
    `individual_features_function.R:1270`

#### Documentation

- **Updated Taxonomic App vignettes for bilingual support**
  - English vignette (`taxonomic-app.Rmd`) now documents language
    switching feature
  - French vignette (`taxonomic-app-fr.Rmd`) includes parallel
    documentation
  - Documented EN/FR toggle button usage
  - Documented programmatic language selection
  - Noted French as default language

#### Code Refactoring

- **Removed obsolete `table_taxa_tb` dataset**
  - Deleted `data/table_taxa_tb.RData` and associated documentation
  - Data is no longer needed as taxonomy queries now use direct database
    connections
  - Reduced package size and maintenance burden

------------------------------------------------------------------------

## CafriplotsR 1.7.1 (2025-11-18)

#### New Features

- **New
  [`get_user_accessible_plots()`](https://umr-amap.github.io/cafriplotsR/reference/get_user_accessible_plots.md)
  function**
  - Extracts plot IDs that a user can access based on row-level security
    policies
  - Parses policy expressions to return clean vector of accessible plot
    IDs
  - Useful for checking user permissions and debugging access issues

#### Bug Fixes

- **Fixed Shiny apps crashing RStudio when browser is closed**
  - Removed duplicate `onSessionEnded` callbacks that caused “Can’t
    access reactive value outside of reactive consumer” errors
  - Updated
    [`cleanup_connections()`](https://umr-amap.github.io/cafriplotsR/reference/cleanup_connections.md)
    to properly close pool connections used by Shiny apps
  - Removed `q("no")` calls that were quitting R entirely and crashing
    RStudio
  - Affects
    [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
    and
    [`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md)
- **Fixed
  [`list_user_policies()`](https://umr-amap.github.io/cafriplotsR/reference/list_user_policies.md)
  returning empty results**
  - Added `::name` type cast for proper comparison with PostgreSQL
    `name[]` array
  - Function now correctly filters policies by username

#### Documentation

- **New vignette: “Database Connections Guide”**
  - Complete guide to database connection workflows
  - Explains both
    [`call.mydb()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.md)
    and
    [`call.mydb.taxa()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.taxa.md)
    functions
  - Credential management options (interactive, .Renviron, direct)
  - Connection cleanup best practices with
    [`cleanup_connections()`](https://umr-amap.github.io/cafriplotsR/reference/cleanup_connections.md)
  - Row-level security and checking plot accessibility
  - Troubleshooting common connection issues
  - Best practices summary for users

------------------------------------------------------------------------

## CafriplotsR 1.7 (2025-01-13)

#### New Features

- **Interactive Shiny app for plot querying and data extraction**
  - New
    [`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md)
    function provides user-friendly interface for
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  - Two-stage workflow: (1) filter and discover plots, (2) select and
    extract individual data
  - Filter interface: query by country, plot name, locality, method,
    tags, and IDs (including comma-separated values)
  - Interactive leaflet map with multiple basemaps showing plot
    locations
  - Metadata table viewer with sortable/searchable columns
  - Plot selection: all plots selected by default, users can deselect
    specific plots
  - Configurable extraction options: output styles, census strategies,
    data organization, trait extraction
  - Results viewer with dynamic tabs for each data table
  - Multi-format download: Excel (.xlsx), CSV (zipped), R object (.rds),
    and shapefile (.zip) formats
  - Row-level security aware: filter options respect user’s database
    access permissions
  - Modular architecture with dedicated UI/server modules for
    extensibility
  - Database login integration with support for saved credentials from
    .Renviron
- **Complete individual tree data import workflow**
  - New
    [`import_individual_data()`](https://umr-amap.github.io/cafriplotsR/reference/import_individual_data.md)
    function with transaction-based imports and automatic rollback on
    errors
  - Interactive column mapping with
    [`map_individual_columns()`](https://umr-amap.github.io/cafriplotsR/reference/map_individual_columns.md) -
    automatically matches user columns to database schema
  - Comprehensive validation with
    [`validate_individual_data()`](https://umr-amap.github.io/cafriplotsR/reference/validate_individual_data.md) -
    checks plots, taxonomy, tags, traits before import
  - Template generation with
    [`get_individual_template()`](https://umr-amap.github.io/cafriplotsR/reference/get_individual_template.md) -
    creates Excel templates with guidance
  - Dry-run mode to preview imports without committing changes
  - Support for both flat table and two-table (individuals + features)
    data structures
  - Auto-generates sequential tags when missing
  - Imports into `data_individuals` and `data_traits_measures` tables
  - See new vignette “Importing Plot Data into the Database” for
    complete workflow
- **Intelligent column mapping system**
  - Fuzzy matching of user column names to database columns and traits
  - Interactive classification: feature/trait vs individual
    identification columns
  - Manual selection with ranked suggestions based on similarity scores
  - Synonym support for common column name variations
  - Automatic detection of linking columns (plot_name, tag)
  - Mapping audit trail preserved for reproducibility
- **Comprehensive data validation before import**
  - Required columns validation (plot_name, idtax_n)
  - Plot existence verification with exact name matching
  - Taxonomy ID validation against database
  - Tag uniqueness within plots
  - Tag conflict detection with existing database records
  - Trait value validation (numeric vs categorical)
  - Feature-to-individual linkage verification
  - Method-specific requirements validation
  - Detailed error reporting with actionable messages
- **[`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  exact name matching**
  - New `exact_match` parameter (default FALSE) for precise plot name
    filtering
  - Prevents unintended pattern matching (e.g., “41” matching “Plot-41”,
    “4100”)
  - Uses SQL IN clause for exact matching vs LIKE for pattern matching
  - Applied throughout PlotFilterBuilder pipeline
- **Taxonomic matching app: Class-level taxonomic support**
  - Now recognizes and matches class-level taxa (e.g., names ending in
    -opsida, -psida)
  - Searches in `tax_famclass` column for class names
  - Both exact and fuzzy matching supported for classes
  - Expands hierarchical matching beyond family/order/genus/species
- **Taxonomic matching app: Improved large dataset handling**
  - Excel file reading now uses `guess_max = 30000` for better column
    type detection
  - Prevents type mismatches when taxonomic names appear late in large
    datasets
  - Ensures consistent data type inference across entire dataset

#### Documentation

- **New vignette: “Importing Plot Data into the Database”**
  - Complete workflow from plot metadata to individual tree data
  - Step-by-step examples with expected output
  - Interactive and programmatic workflows
  - Common issues and troubleshooting guide
  - Best practices for data import
  - Advanced topics: custom column synonyms

#### Bug Fixes

- **Fixed Shiny apps crashing RStudio when browser is closed**
  - Removed duplicate `onSessionEnded` callbacks that caused “Can’t
    access reactive value outside of reactive consumer” errors
  - Updated
    [`cleanup_connections()`](https://umr-amap.github.io/cafriplotsR/reference/cleanup_connections.md)
    to properly close pool connections used by Shiny apps
  - Removed `q("no")` calls that were quitting R entirely and crashing
    RStudio
  - Affects
    [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
    and
    [`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md)
- **Fixed
  [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  with `output_style` throwing errors on missing columns**
  - Changed column selection from
    [`all_of()`](https://tidyselect.r-lib.org/reference/all_of.html) to
    [`any_of()`](https://tidyselect.r-lib.org/reference/all_of.html) in
    output style transformations
  - Functions now gracefully handle missing columns instead of throwing
    errors
  - Applies to `.extract_metadata_table()`,
    `.extract_individuals_table()`, and
    `.extract_height_diameter_pairs()`
  - Dynamic column selection for `height_of_stem_diameter` (POM) when
    creating height-diameter pairs
  - Output styles (`permanent_plot`, `standard`, etc.) now work reliably
    with varying data structures
- **Fixed
  [`.find_cat()`](https://umr-amap.github.io/cafriplotsR/reference/dot-find_cat.md)
  return value handling in column mapping**
  - Interactive column selection was returning wrong columns due to
    table reordering
  - Now correctly extracts selected value from `result$sorted_matches`
    instead of original table
  - Applies to both individual column and trait column selection
- **Fixed traits_list() column name**
  - Changed `description` to `traitdescription` to match actual column
    name
  - Prevents errors during trait column display
- **Fixed tag propagation from individuals to features**
  - Auto-generated tags now correctly synced to features sheet during
    validation
  - Ensures features can link to individuals via tag column

#### Infrastructure

- **[`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  improvements for Shiny integration**
  - New `con` parameter accepts optional database connection (defaults
    to
    [`call.mydb()`](https://umr-amap.github.io/cafriplotsR/reference/call.mydb.md)
    if NULL)
  - Enables Shiny apps to pass reactive connection pools without
    triggering reactive context errors
  - Consistent `metadata` naming in return list regardless of
    `output_style` (previously `meta_data` for “full” style, `metadata`
    for others)
  - Ensures predictable list structure for programmatic access
- **Improved package dependency management**
  - Moved `getPass` and `dm` from Imports to Suggests
  - Reduces installation requirements - only needed for specific
    optional features
  - `getPass`: Used only for secure password prompts (has fallbacks to
    rstudioapi and readline)
  - `dm`: Used only for database structure visualization with
    `get_database_fk()`
  - Both packages now checked with
    [`requireNamespace()`](https://rdrr.io/r/base/ns-load.html) before
    use with helpful error messages
  - Fixes installation errors for users without these packages: “ERROR:
    dependencies ‘getPass’, ‘dm’ are not available”

#### Breaking Changes

- **Taxonomic matching app: Stricter default similarity threshold**
  - Default `min_similarity` increased from 0.3 to 0.7 in
    [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
  - Reduces false positive matches by requiring higher similarity scores
  - Previous behavior available by setting `min_similarity = 0.3`
    explicitly
  - **Action required**: Users relying on low-quality fuzzy matches may
    need to adjust threshold or improve input data quality
  - Rationale: Quality over quantity - fewer but more reliable matches
    improve data integrity

## CafriplotsR 1.5

#### New Features

- **Interactive validation with fuzzy matching for plot metadata
  import**
  - [`validate_plot_metadata()`](https://umr-amap.github.io/cafriplotsR/reference/validate_plot_metadata.md)
    now has `interactive = TRUE` and `fix_on_fly = TRUE` parameters
    (both default to TRUE)
  - Integrates with existing `resolve_multiple_values()` for on-the-fly
    fixing of lookup mismatches (Country, Method)
  - Returns enhanced structure with three data versions:
    - `original_data`: Unchanged user input
    - `cleaned_data`: Data with interactive fixes applied
    - `changes_made`: Complete audit trail of all corrections (column,
      row, original, corrected, method)
  - Eliminates tedious manual Excel editing - users interactively match
    mismatches (e.g., “Cameroun” → “CAMEROON”) with fuzzy suggestions
  - Pattern search (“G” option) available for large lookup tables
  - Non-breaking: Old code works but gets enhanced behavior
    automatically
- **Complete subplot features import system**
  - Plot import now handles ALL subplot feature types, not just people
    features
  - New
    [`.extract_and_process_subplot_features()`](https://umr-amap.github.io/cafriplotsR/reference/dot-extract_and_process_subplot_features.md)
    dynamically queries
    [`subplot_list()`](https://umr-amap.github.io/cafriplotsR/reference/subplot_list.md)
    to identify all subplot features
  - Automatically separates into two categories:
    - People features (`valuetype == "table_colnam"`): Linked to
      `table_colnam` via `.link_colnam()`
    - Other features (numeric, character, etc.): Direct value insertion
  - No hardcoded feature lists - fully dynamic based on database schema
  - Identifies subplot features by excluding flat table columns
    (plot_name, ddlat, ddlon, elevation, etc.)
  - Both types inserted as subplot features in Step 6 of import workflow
- **Row-Level Security (RLS) safe plot import for non-admin users**
  - Uses PostgreSQL `INSERT ... RETURNING` clause to retrieve plot IDs
    during insertion
  - Bypasses RLS SELECT restrictions that would prevent non-admin users
    from reading their own inserted plots
  - Enables subplot features to be linked even when user doesn’t have
    SELECT permission yet
  - More secure than alternative approaches (no exposure of other users’
    plot IDs)
  - Critical fix: Previously, non-admin imports would fail at Step 6
    (subplot features) with empty plot_id_data

#### Bug Fixes

- **Fixed Shiny apps crashing RStudio when browser is closed**
  - Removed duplicate `onSessionEnded` callbacks that caused “Can’t
    access reactive value outside of reactive consumer” errors
  - Updated
    [`cleanup_connections()`](https://umr-amap.github.io/cafriplotsR/reference/cleanup_connections.md)
    to properly close pool connections used by Shiny apps
  - Removed `q("no")` calls that were quitting R entirely and crashing
    RStudio
  - Affects
    [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
    and
    [`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md)
- **Restored missing helper functions** accidentally commented out
  - [`.rename_data()`](https://umr-amap.github.io/cafriplotsR/reference/dot-rename_data.md)
    (R/helpers.R:307) - Renames columns in datasets
  - [`.add_modif_field()`](https://umr-amap.github.io/cafriplotsR/reference/dot-add_modif_field.md)
    (R/helpers.R:283) - Adds modification date fields (date_modif_d/m/y)
  - Both functions now properly exported and available
  - Fixes errors: “impossible de trouver la fonction .rename_data” and
    “.add_modif_field”
- **Fixed transaction connection management throughout import workflow**
  - [`try_open_postgres_table()`](https://umr-amap.github.io/cafriplotsR/reference/try_open_postgres_table.md)
    now properly handles errors and maintains connection scope
  - [`.link_table()`](https://umr-amap.github.io/cafriplotsR/reference/dot-link_table.md)
    now uses passed `db_connection` parameter instead of creating new
    connection
  - `.link_colnam()` now uses passed `db_connection` parameter instead
    of creating new connection
  - [`add_subplot_features()`](https://umr-amap.github.io/cafriplotsR/reference/add_subplot_features.md)
    added `con` parameter to accept transaction connection
  - All functions now respect transaction boundaries (no more “Invalid
    connection” errors)
  - Prevents connection invalidation during multi-step import process
- **Fixed invalid cli package parameter**
  - Removed unsupported `line = 2` parameter from
    [`cli::cli_rule()`](https://rdrr.io/pkg/cli/man/cli_rule.html) calls
    in import success messages
  - Fixes error: “argument inutilisé (line = 2)”

#### Code Refactoring

- **Renamed and expanded subplot features processing**
  - `.extract_and_link_people()` →
    [`.extract_and_process_subplot_features()`](https://umr-amap.github.io/cafriplotsR/reference/dot-extract_and_process_subplot_features.md)
  - Function now handles all subplot feature types, not just people
    features
  - Enhanced documentation reflects expanded scope and hierarchical
    processing logic

#### Breaking Changes

- **[`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
  now returns a list by default instead of a flat data frame**
  - Output is automatically structured based on inventory method using
    the new output styles system
  - Different styles organize data into separate tables: metadata,
    individuals, censuses, height-diameter, etc.
  - **Action required**: To preserve old behavior (flat data frame), use
    `output_style = "full"`
  - Rationale: Structured output makes it easier to work with complex
    plot data without overwhelming column counts
  - See documentation for
    [`?query_plots`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    for details on available output styles

#### New Features

- **Census selection strategy for multi-census plots**
  - New `census_strategy` parameter in
    [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)
    with three options:
    - `"last"` (default): Extract data from most recent census only
    - `"first"`: Extract data from earliest census only
    - `"mean"`: Average across all censuses (previous default behavior)
  - When using “first” or “last” strategy:
    - Individuals recruited after first census show NA values
      (biologically correct)
    - Individuals dead before last census show NA values (biologically
      correct)
    - Single `census_date` column shows the date of the selected census
      (instead of `date_census_1`, `date_census_2`, etc.)
  - Census selection based on actual census dates using proper date
    computation
  - Applies to individual-level features (stem diameter, tree height,
    etc.)
  - When `show_multiple_census = TRUE`, all census data shown regardless
    of strategy
- **Configurable output styles system for
  [`query_plots()`](https://umr-amap.github.io/cafriplotsR/reference/query_plots.md)**
  - 6 predefined output styles: `minimal`, `standard`, `permanent_plot`,
    `permanent_plot_multi_census`, `transect`, `full`
  - Auto-detection of appropriate style based on `method` field (e.g.,
    “1 ha plot” → `permanent_plot`)
  - Manual style selection via `output_style` parameter
  - Each style returns a structured list with relevant tables (e.g.,
    `$metadata`, `$individuals`, `$censuses`)
  - Column renaming from database names to user-friendly names (e.g.,
    `ddlat` → `latitude`, `tax_sp_level` → `species`)
  - New configuration files: `R/output_styles_config.R`,
    `R/output_styles_helpers.R`
- **Specialized output tables for permanent plots**
  - `$censuses` table: plot_name, census_number, census_date,
    team_leader, principal_investigator
  - `$height_diameter` table: Paired height-diameter measurements (id_n,
    D, H, POM) with issue filtering
  - Handles multiple censuses with automatic pivoting from wide to long
    format
  - Census-specific column renaming (e.g., `stem_diameter_census_1` →
    `dbh_census_1`)
- **Custom print method for query results**
  - New S3 class `plot_query_list` with informative print method
  - Shows table dimensions, column names, and geometry type for sf
    objects
  - Makes it easy to understand query result structure
- **Preservation of spatial data**
  - `coordinates_sf` table automatically included when
    `show_all_coordinates = TRUE`
  - Print method detects and displays sf geometry information

#### Code Refactoring

- **Modular output style configuration**
  - Centralized style definitions in `.plot_output_styles` list
  - Method-to-style mapping in `.method_to_style_map`
  - Style auto-detection function `.detect_style_from_method()`
  - Easy to add new output styles by extending configuration
- **Improved metadata extraction**
  - Uses `res_meta_data` table (created before individual extraction)
    for metadata source
  - Ensures all plot-level columns available even when
    `extract_individuals = TRUE`
  - Consistent variable naming and error handling

#### Bug Fixes

- **Fixed Shiny apps crashing RStudio when browser is closed**
  - Removed duplicate `onSessionEnded` callbacks that caused “Can’t
    access reactive value outside of reactive consumer” errors
  - Updated
    [`cleanup_connections()`](https://umr-amap.github.io/cafriplotsR/reference/cleanup_connections.md)
    to properly close pool connections used by Shiny apps
  - Removed `q("no")` calls that were quitting R entirely and crashing
    RStudio
  - Affects
    [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
    and
    [`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md)
- **Fixed commented `@export` tag causing roxygen2 errors**
  - Removed `@export` from commented-out
    [`subplot_list()`](https://umr-amap.github.io/cafriplotsR/reference/subplot_list.md)
    function in `R/subsplots_features_function.R`
  - Prevents documentation build failures

## CafriplotsR 1.4 (development version)

#### New Features

- **Traits enrichment module in taxonomic matching Shiny app**
  - New tab “Enrich with Traits” allows enriching matched taxonomic
    names with trait data from the taxa database
  - Aggregates multiple input names that match to the same taxon into a
    single row
  - Concatenates all input names (e.g., “cola edulis \| coula edrulis” →
    “Coula edulis”)
  - Configurable options for categorical trait aggregation (mode vs
    concatenation)
  - User can select which columns to include (original names, corrected
    names, IDs, metadata)
  - Downloads enriched data as Excel file
  - Filters out `id_trait_measures` columns for cleaner output
  - Module:
    [`mod_traits_enrichment_ui()`](https://umr-amap.github.io/cafriplotsR/reference/mod_traits_enrichment_ui.md)
    and
    [`mod_traits_enrichment_server()`](https://umr-amap.github.io/cafriplotsR/reference/mod_traits_enrichment_server.md)
- **Enhanced file upload in taxonomic matching Shiny app**
  - CSV file support added (in addition to Excel .xlsx and .xls)
  - Excel sheet selector allows choosing which sheet to import from
    multi-sheet workbooks
  - Sheet selector appears dynamically after Excel file upload
  - Default sheet selection is the first sheet
  - CSV files are loaded directly without sheet selection

#### Bug Fixes

- **Fixed Shiny apps crashing RStudio when browser is closed**
  - Removed duplicate `onSessionEnded` callbacks that caused “Can’t
    access reactive value outside of reactive consumer” errors
  - Updated
    [`cleanup_connections()`](https://umr-amap.github.io/cafriplotsR/reference/cleanup_connections.md)
    to properly close pool connections used by Shiny apps
  - Removed `q("no")` calls that were quitting R entirely and crashing
    RStudio
  - Affects
    [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
    and
    [`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md)
- **Fixed NA input names appearing in trait enrichment**
  - Enrichment module now filters out rows where the input taxonomic
    name is NA or empty
  - Prevents invalid NA entries from being matched to taxa or included
    in enriched output
  - Applied in both trait fetching and result aggregation steps
- **Fixed incorrect input names in enrichment output**
  - Enrichment now correctly uses the user-selected taxonomic name
    column (not first column of dataset)
  - `column_name` parameter now passed from main app to enrichment
    module
  - Ensures `input_names` column shows actual taxonomic names from the
    selected column

#### Code Refactoring

- **Optimized taxonomic name cleaning for faster matching**
  - Name cleaning (removing “sp.”, “cf.”, “aff.”, etc.) now happens
    **before** batch exact matching
  - Previously, cleaning only occurred during slow fuzzy matching phase
  - Names like “Coula edulis sp.” now match exactly to “Coula edulis” in
    fast batch step
  - Significantly reduces number of names sent to slower fuzzy matching
  - Cleaning happens once at beginning, benefiting all matching steps
    (species, genus, family)
  - Both original and cleaned names preserved in matching pipeline
  - Added underscore replacement in
    [`clean_taxonomic_name()`](https://umr-amap.github.io/cafriplotsR/reference/clean_taxonomic_name.md)
    (e.g., “Coula_edulis” → “Coula edulis”)

#### Breaking Changes

- **[`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md)
  default behavior changed**: `exact_match` parameter now defaults to
  `TRUE` (was `FALSE`)
  - Exact matching is now the default for family/genus/order queries to
    prevent unexpected fuzzy matching results
  - For species queries, if exact match fails, the function
    automatically falls back to intelligent fuzzy matching
  - **Action required**: Code relying on fuzzy matching by default
    should explicitly set `exact_match = FALSE`
  - Rationale: Higher taxonomic ranks are standardized names where fuzzy
    matching rarely helps and can introduce errors

#### New Features

- **Intelligent taxonomic name matching** with genus-constrained fuzzy
  search
  - New
    [`match_taxonomic_names()`](https://umr-amap.github.io/cafriplotsR/reference/match_taxonomic_names.md)
    function implements hierarchical matching strategy:
    1.  Exact matching (fastest)
    2.  Genus-constrained fuzzy matching (searches species only within
        matched genus)
    3.  Full fuzzy matching (last resort)
  - Dramatically improves match quality by restricting fuzzy search
    space
  - Includes synonym detection and resolution
  - Supports scoring and ranking of multiple matches
  - New helper functions:
    [`parse_taxonomic_name()`](https://umr-amap.github.io/cafriplotsR/reference/parse_taxonomic_name.md),
    [`.match_exact_sql()`](https://umr-amap.github.io/cafriplotsR/reference/dot-match_exact_sql.md),
    [`.match_genus_constrained_sql()`](https://umr-amap.github.io/cafriplotsR/reference/dot-match_genus_constrained_sql.md),
    [`.match_fuzzy_sql()`](https://umr-amap.github.io/cafriplotsR/reference/dot-match_fuzzy_sql.md)
- **Auto fuzzy fallback for species queries**
  - [`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md)
    automatically retries with fuzzy matching when exact species match
    fails
  - Transparent user feedback shows match quality (similarity score)
  - Handles typos and spelling variations automatically
  - Only applies to species queries; family/genus/order use exact
    matching only
- **Database enhancement: `tax_level` field added to `table_taxa`**
  - New column explicitly indicates taxonomic level: “species”, “genus”,
    “family”, “order”, “infraspecific”, “higher”
  - Indexed for query performance
  - Eliminates ambiguity between missing data and genus/family-level
    taxa
  - Script provided: `add_tax_level_field.R` for database migration
  - All query functions updated to use new field for cleaner, more
    reliable filtering

#### Code Refactoring

- **Complete rewrite of
  [`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md)**
  to use new intelligent matching functions
  - Eliminated redundancy with `helpers.R` functions
  - 8 new modular helper functions replace complex inline logic
  - Cleaner separation of concerns: matching, filtering, synonym
    resolution, formatting, trait addition
  - ~160 lines of code removed through better abstraction
  - Better maintainability and extensibility
  - Deprecated `query_fuzzy_match()` and `query_exact_match()` in favor
    of
    [`match_taxonomic_names()`](https://umr-amap.github.io/cafriplotsR/reference/match_taxonomic_names.md)
- **Simplified taxonomic level filtering** using `tax_level` field
  - Replaced complex multi-column checks (e.g.,
    `is.na(tax_esp) & is.na(tax_gen)`) with simple
    `tax_level == "family"`
  - Applied in
    [`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md)
    for clearer intent and better performance via index usage

#### Bug Fixes

- **Fixed Shiny apps crashing RStudio when browser is closed**
  - Removed duplicate `onSessionEnded` callbacks that caused “Can’t
    access reactive value outside of reactive consumer” errors
  - Updated
    [`cleanup_connections()`](https://umr-amap.github.io/cafriplotsR/reference/cleanup_connections.md)
    to properly close pool connections used by Shiny apps
  - Removed `q("no")` calls that were quitting R entirely and crashing
    RStudio
  - Affects
    [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
    and
    [`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md)
- **Fixed
  [`query_taxa()`](https://umr-amap.github.io/cafriplotsR/reference/query_taxa.md)
  empty results with `only_family = TRUE`**
  - Previously, fuzzy matching by default caused empty results when
    filtering for family-level taxa
  - Now uses exact matching by default for higher taxonomic ranks

#### Dependencies

- Added new package dependencies to DESCRIPTION:
  - `cli` - User-friendly command line interfaces (moved from Suggests
    to Imports)
  - `lifecycle` - Manage function lifecycle (deprecation warnings)
  - `data.table` - High-performance data manipulation
  - `glue` - String interpolation for SQL queries
  - `RecordLinkage` - String similarity calculations

## CafriplotsR 1.0

#### Breaking Changes

- **Database schema change**: Renamed column `ind_num_sous_plot` to
  `tag` in `data_individuals` and `followup_updates_individuals` tables
  - All R package functions updated to use new column name
  - **Action required**: External scripts accessing `ind_num_sous_plot`
    must be updated to use `tag`
  - Updated files: `R/functions_manip_db.R`,
    `R/individual_features_function.R`, `R/functions_divid_plot.R`,
    `R/generate_plot_summary.Rmd`, `structure.yml`
  - Default parameter in
    [`approximate_isolated_xy()`](https://umr-amap.github.io/cafriplotsR/reference/approximate_isolated_xy.md)
    changed from `tag = "ind_num_sous_plot"` to `tag = "tag"`

#### New Features

- Initial release of package structure with comprehensive database query
  functions
- **Enhanced
  [`update_ident_specimens()`](https://umr-amap.github.io/cafriplotsR/reference/update_ident_specimens.md)**:
  Now shows summary of linked individuals before updating specimen
  identification
  - Displays which plots and how many individuals will inherit the new
    identification
  - Shows current taxonomic identification of linked individuals
  - Provides better context for informed decision-making before
    confirmation
  - New helper function
    [`.get_linked_individuals_summary()`](https://umr-amap.github.io/cafriplotsR/reference/dot-get_linked_individuals_summary.md)
    queries and summarizes impact

#### Bug Fixes

- **Fixed Shiny apps crashing RStudio when browser is closed**
  - Removed duplicate `onSessionEnded` callbacks that caused “Can’t
    access reactive value outside of reactive consumer” errors
  - Updated
    [`cleanup_connections()`](https://umr-amap.github.io/cafriplotsR/reference/cleanup_connections.md)
    to properly close pool connections used by Shiny apps
  - Removed `q("no")` calls that were quitting R entirely and crashing
    RStudio
  - Affects
    [`launch_taxonomic_match_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_taxonomic_match_app.md)
    and
    [`launch_query_plots_app()`](https://umr-amap.github.io/cafriplotsR/reference/launch_query_plots_app.md)
- **Connection error with complex home paths**: Fixed
  [`create_db_config()`](https://umr-amap.github.io/cafriplotsR/reference/create_db_config.md)
  function that failed when home directory path contained spaces or
  special characters (e.g., OneDrive paths like
  `C:/Users/NOBUS CAPITAL/OneDrive/Documents/`)
  - Added proper error handling with
    [`tryCatch()`](https://rdrr.io/r/base/conditions.html) for file
    creation
  - Creates parent directories if they don’t exist
  - Falls back to in-memory configuration if file cannot be written
  - Users now get informative warnings instead of connection failures

#### Documentation

- Added comprehensive README.md with package overview, quick start
  guide, and function reference
- README includes prominent link to NEWS.md for tracking updates

#### Infrastructure

- Added NEWS.md to track package changes and updates
- Established git branching workflow for all code modifications

#### Code Refactoring

- **Major refactoring**: Reorganized `R/functions_manip_db.R`
  (previously 10,528 lines) into modular, domain-specific files
  - Created `R/growth_census_functions.R` (556 lines) - Growth
    computation and census analysis functions
  - Created `R/specimen_linking_functions.R` (406 lines) - Herbarium
    specimen linking and querying functions
  - Created `R/taxonomic_query_functions.R` (944 lines) - Taxonomic
    query functions with synonym resolution
  - Created `R/taxonomic_update_functions.R` (838 lines) - Taxonomic
    data update and entry functions
  - Expanded `R/connections_db.R` with database query utilities
    (`func_try_fetch`, `try_open_postgres_table`)
  - Removed ~6,800 lines from `R/functions_manip_db.R` through
    extraction to specialized modules
  - All functions verified as moved (not duplicated) to new locations
  - Improved code maintainability and discoverability

------------------------------------------------------------------------
