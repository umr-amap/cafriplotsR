# ARCHIVED MIGRATION - applied 2026-12-01, kept for the record
#
# This file is not part of the package namespace. It is installed under
# inst/migrations/ so that what was done to the database stays readable.
# See README.md in this directory for what each migration changed and the
# evidence that it ran.
#
# To run it (should not be necessary - this is one-shot), with the account that
# owns the tables:
#   source(system.file("migrations", "id_n_previous.R", package = "CafriplotsR"))
#   con <- CafriplotsR::call.mydb()
#   migrate_id_n_previous(con)                   # rehearsal: prints, changes nothing
#   migrate_id_n_previous(con, dry_run = FALSE)  # apply
#   check_id_n_previous_migration(con)


#' Migration: link the two rows of a stem that moved to the enclosing plot
#'
#' A small tree (2 <= D < 10 cm) is recorded in a plot of its own, nested in a
#' 1 ha plot. When it passes 10 cm it is recruited in the 1 ha plot, under a
#' new tag and as a new row of `data_individuals`, because a row belongs to one
#' plot. Nothing then says that the two rows are one stem: the small-tree row
#' stops being measured and reads as dead, and the growth from 2 cm upward is
#' cut at 10 cm.
#'
#' `id_n_previous`, on the new row, holds the `id_n` of the old one.
#'
#' It is not `stem_grouping`. `stem_grouping` names another stem of the same
#' tree; `id_n_previous` names the same stem. Merging the two would make a tree
#' that grew look like a tree with two stems.
#'
#' @details
#' * Nullable, no backfill: no stem has crossed yet when this runs.
#' * `UNIQUE`: a stem moves up once, so two rows cannot claim the same past.
#'   The index it creates also serves the foreign key and the lookup from the
#'   old row to the new one, which is the direction every reader takes.
#' * Foreign key `ON DELETE SET NULL`. The safe delete functions refuse to
#'   leave a pointer behind or clear it themselves; this is the backstop for
#'   the case they do not control, two linked plots deleted in one call, plot
#'   by plot, where a plain key would make the outcome depend on the order.
#' * `CHECK (id_n_previous <> id_n)`. That the old row sits in a plot nested in
#'   the new row's plot spans rows, so no `CHECK` can say it:
#'   `check_nested_stem_links()` in `R/` does.
#' * `followup_updates_individuals` gets the column too, with no constraint.
#'   The backup writes only the columns the two tables share, so leaving it out
#'   would drop the link from the audit trail.
#'
#' The package works either way: `.has_id_n_previous()` gates every reader, so
#' the migration and the code can be applied in either order.
#'
#' @section Locking:
#' Adding a nullable column is a catalogue change. The foreign key, the check
#' and the index each scan `data_individuals` once (about 440,000 rows), under
#' a lock that blocks writes, inside one transaction. A `lock_timeout` makes it
#' fail fast instead of queueing behind a long query.
#'
#' @param con Database connection with rights to ALTER these tables.
#' @param dry_run If TRUE (the default), run every check and print what would
#'   be executed without altering anything.
#' @return Invisibly, TRUE when the column is in place, FALSE after a dry run.
#' @keywords internal
migrate_id_n_previous <- function(con, dry_run = TRUE) {

  cli::cli_h1("Migration: data_individuals.id_n_previous")

  if (!DBI::dbIsValid(con)) {
    cli::cli_abort("Invalid database connection")
  }

  # -- Step 1: current state ------------------------------------------------
  cli::cli_h2("Step 1: Current columns")

  cols <- DBI::dbGetQuery(con, "
    SELECT table_name, column_name, data_type
      FROM information_schema.columns
     WHERE table_schema = 'public'
       AND table_name IN ('data_individuals', 'followup_updates_individuals')
       AND column_name IN ('id_n', 'id_n_previous')
     ORDER BY table_name, column_name")
  print(cols)

  tables <- c("data_individuals", "followup_updates_individuals")
  present <- tables %in% cols$table_name[cols$column_name == "id_n_previous"]
  if (all(present)) {
    cli::cli_alert_success("id_n_previous already exists on both tables - nothing to do")
    return(invisible(TRUE))
  }
  if (any(present)) {
    cli::cli_abort(c(
      "id_n_previous exists on {tables[present]} but not {tables[!present]}.",
      i = "A partial earlier run? Inspect before continuing."
    ))
  }

  # The column has to be of the type of the key it references
  type <- cols$data_type[cols$table_name == "data_individuals" &
                           cols$column_name == "id_n"]
  if (length(type) != 1 || !type %in% c("integer", "bigint")) {
    cli::cli_abort("data_individuals.id_n is {.val {type}}, expected integer or bigint.")
  }
  cli::cli_alert_success("data_individuals.id_n is {type}; id_n_previous will be too")

  key <- DBI::dbGetQuery(con, "
    SELECT count(*)::numeric AS n
      FROM pg_constraint c
      JOIN pg_attribute a ON a.attrelid = c.conrelid AND a.attnum = c.conkey[1]
     WHERE c.conrelid = 'public.data_individuals'::regclass
       AND c.contype IN ('p', 'u')
       AND array_length(c.conkey, 1) = 1
       AND a.attname = 'id_n'")$n
  if (key == 0) {
    cli::cli_abort("id_n is neither the primary key nor unique: it cannot be referenced.")
  }
  cli::cli_alert_success("id_n can be referenced by a foreign key")

  # -- Step 2: does this account own the tables? -----------------------------
  cli::cli_h2("Step 2: Ownership")

  owners <- DBI::dbGetQuery(con, "
    SELECT tablename, tableowner, current_user AS me,
           pg_has_role(current_user, tableowner, 'MEMBER') AS can_alter
      FROM pg_tables
     WHERE schemaname = 'public'
       AND tablename IN ('data_individuals', 'followup_updates_individuals')")
  print(owners)
  if (!all(owners$can_alter)) {
    msg <- "This account does not own both tables: ALTER TABLE will be refused."
    if (dry_run) cli::cli_alert_warning(msg) else cli::cli_abort(msg)
  }

  # -- Step 3: the change ---------------------------------------------------
  cli::cli_h2("Step 3: Statements")

  statements <- c(
    sprintf("ALTER TABLE data_individuals ADD COLUMN id_n_previous %s", type),
    sprintf("ALTER TABLE followup_updates_individuals ADD COLUMN id_n_previous %s", type),

    "COMMENT ON COLUMN data_individuals.id_n_previous IS
       'id_n of the row this same stem had in a nested plot (small trees) before it was recruited here. Not stem_grouping, which names another stem of the same tree.'",

    "ALTER TABLE data_individuals
       ADD CONSTRAINT uq_data_individuals_id_n_previous UNIQUE (id_n_previous)",
    "ALTER TABLE data_individuals
       ADD CONSTRAINT chk_id_n_previous_not_self CHECK (id_n_previous <> id_n)",
    "ALTER TABLE data_individuals
       ADD CONSTRAINT fk_data_individuals_id_n_previous
       FOREIGN KEY (id_n_previous) REFERENCES data_individuals (id_n)
       ON DELETE SET NULL"
  )

  if (dry_run) {
    # Passed as a value: a statement is text to print, not a template
    for (s in statements) cli::cli_alert_info("Would execute: {.code {s}}")
    cli::cli_alert_info("Dry run - nothing was altered. Re-run with {.code dry_run = FALSE}.")
    return(invisible(FALSE))
  }

  DBI::dbBegin(con)
  ok <- tryCatch({
    DBI::dbExecute(con, "SET LOCAL lock_timeout = '30s'")
    for (s in statements) {
      first_line <- strsplit(s, "\n")[[1]][1]
      cli::cli_alert_info("Executing: {.code {first_line}}")
      DBI::dbExecute(con, s)
    }
    DBI::dbCommit(con)
    TRUE
  }, error = function(e) {
    try(DBI::dbRollback(con), silent = TRUE)
    cli::cli_alert_danger("Migration rolled back: {conditionMessage(e)}")
    FALSE
  })
  if (!ok) stop("Migration failed - no change was committed.", call. = FALSE)

  # -- Step 4: confirm ------------------------------------------------------
  invisible(check_id_n_previous_migration(con))
}


#' Check that the id_n_previous migration is in place
#'
#' Read-only. Reports the column on both tables and the three constraints, with
#' the delete rule of the foreign key, and counts the links recorded.
#'
#' @param con Database connection.
#' @return Invisibly, TRUE when every check passes.
#' @keywords internal
check_id_n_previous_migration <- function(con) {

  cli::cli_h2("id_n_previous migration status")

  cols <- DBI::dbGetQuery(con, "
    SELECT table_name
      FROM information_schema.columns
     WHERE table_schema = 'public'
       AND table_name IN ('data_individuals', 'followup_updates_individuals')
       AND column_name = 'id_n_previous'")$table_name

  checks <- c(
    column_main     = "data_individuals" %in% cols,
    column_followup = "followup_updates_individuals" %in% cols
  )

  con_def <- DBI::dbGetQuery(con, "
    SELECT conname, convalidated, confdeltype::text AS confdeltype
      FROM pg_constraint
     WHERE conrelid = 'public.data_individuals'::regclass
       AND conname IN ('uq_data_individuals_id_n_previous',
                       'chk_id_n_previous_not_self',
                       'fk_data_individuals_id_n_previous')")

  checks[["unique"]]      <- "uq_data_individuals_id_n_previous" %in% con_def$conname
  checks[["not_self"]]    <- "chk_id_n_previous_not_self" %in% con_def$conname
  fk <- con_def[con_def$conname == "fk_data_individuals_id_n_previous", , drop = FALSE]
  checks[["foreign_key"]] <- nrow(fk) == 1 && isTRUE(fk$convalidated) &&
    identical(fk$confdeltype, "n")

  for (nm in names(checks)) {
    if (checks[[nm]]) {
      cli::cli_alert_success(nm)
    } else {
      cli::cli_alert_danger("{nm}: missing")
    }
  }

  # Not part of the migration: where stem_status lists its allowed values, the
  # status derived from the link is a new one
  levels <- tryCatch(
    DBI::dbGetQuery(con, "SELECT factorlevels FROM traitlist WHERE id_trait = 107")$factorlevels,
    error = function(e) NA_character_
  )
  if (length(levels) == 1 && !is.na(levels) && nzchar(trimws(levels)) &&
      !grepl("graduated", levels, fixed = TRUE)) {
    cli::cli_alert_warning(
      "traitlist lists the values of stem_status without {.val graduated}: {levels}"
    )
  }

  if (checks[["column_main"]]) {
    n <- DBI::dbGetQuery(con, "
      SELECT count(id_n_previous)::numeric AS n FROM data_individuals")$n
    cli::cli_alert_info("{n} stem{?s} linked to a previous row")
  }

  invisible(all(checks))
}
