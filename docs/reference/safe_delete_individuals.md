# Safely delete individual(s) with all related data

\*\*DANGER: This permanently deletes data from the database!\*\*

This function safely deletes one or more individuals and all related
data in the correct order to respect foreign key constraints: 1.
Individual measurement features 2. Trait measurements 3. Individuals

\*\*Plot metadata is preserved\*\* (plot, subplots, and subplot features
remain intact).

\*\*Safety features:\*\* - Dry-run mode to preview what will be
deleted - Shows counts of all related data - Requires explicit
confirmation (unless force = TRUE) - Uses database transaction (rolls
back on error) - Detailed logging of each step

## Usage

``` r
safe_delete_individuals(
  plot_name = NULL,
  individual_ids = NULL,
  tags = NULL,
  con = NULL,
  dry_run = TRUE,
  force = FALSE,
  verbose = TRUE,
  linked_individuals = c("stop", "detach")
)
```

## Arguments

- plot_name:

  Character vector. Plot name(s) to delete individuals from

- individual_ids:

  Integer vector. Specific individual ID(s) to delete (id_n from
  data_individuals). If NULL, deletes ALL individuals in the specified
  plot(s). Default NULL.

- tags:

  Numeric vector. Specific tag numbers to delete. Alternative to
  individual_ids. If provided along with plot_name, deletes individuals
  matching those tags in those plots. Default NULL.

- con:

  Database connection. If NULL, will connect automatically.

- dry_run:

  Logical. If TRUE, shows what would be deleted without deleting.
  Default TRUE for safety.

- force:

  Logical. If TRUE, skips confirmation prompts. Default FALSE. \*\*USE
  WITH EXTREME CAUTION!\*\*

- verbose:

  Logical. Show detailed progress? Default TRUE.

- linked_individuals:

  Character. What to do about individuals outside the deletion set whose
  `stem_grouping`, `id_n_previous` or `id_n_reference` names a deleted
  one: `"stop"` (default) or `"detach"`.

## Value

List with deletion summary (invisible)

## Individuals pointing at the deleted ones

`data_individuals.stem_grouping` holds the `id_n` of the main stem,
which may be in another plot: a small tree can be a secondary stem of a
tree of the 1 ha plot its own plot is nested in. `id_n_previous`, where
the column exists, holds the `id_n` the same stem had before.
`id_n_reference`, where the column exists, holds the `id_n` of the row
that stands for the same tree in another inventory (an observatory row
naming its permanent-plot row). Deleting the individual they name would
leave them pointing at nothing, and `linked_individuals` decides what
happens instead:

- `"stop"`:

  (default) Refuse while any individual outside the deletion set points
  into it, and name them.

- `"detach"`:

  Keep them and clear the pointer. They are listed in
  `summary$detached`. For a deleted reference, every row of its tree is
  cut loose; none is promoted to reference.

A dry run reports them either way. Only individuals this account can
read are seen: run it with access to the nested plots too.

## Examples

``` r
if (FALSE) { # \dontrun{
con <- call.mydb()

# STEP 1: Always do dry-run first!
# Delete all individuals in a plot
safe_delete_individuals(plot_name = "mbalmayo010", dry_run = TRUE)

# Delete specific individuals by ID
safe_delete_individuals(individual_ids = c(12345, 12346), dry_run = TRUE)

# Delete specific individuals by tag and plot
safe_delete_individuals(plot_name = "mbalmayo010", tags = c(1, 2, 3), dry_run = TRUE)

# STEP 2: Review the output, then delete if sure
safe_delete_individuals(plot_name = "mbalmayo010", dry_run = FALSE)

# Delete multiple plots' individuals
safe_delete_individuals(plot_name = c("mbalmayo010", "mbalmayo011"))
} # }
```
