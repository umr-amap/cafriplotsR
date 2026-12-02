# ARCHIVED MIGRATION - applied 2026-12-02, kept for the record
#
# This file is not part of the package namespace. It is installed under
# inst/migrations/ so that what is done to the database stays readable.
# See README.md in this directory for what each migration changed and the
# evidence that it ran. Design: inst/docs/design_note_same_tree_identity.md.
#
# To run it (should not be necessary - this is one-shot), with the account that
# owns the tables:
#   source(system.file("migrations", "id_n_reference.R", package = "CafriplotsR"))
#   con <- CafriplotsR::call.mydb()
#   migrate_id_n_reference(con)                   # rehearsal: prints, changes nothing
#   migrate_id_n_reference(con, dry_run = FALSE)  # apply
#   check_id_n_reference_migration(con)           # schema in place
#   test_id_n_reference_trigger(con)              # the trigger refuses chains,
#                                                 # inside a transaction rolled back


#' Migration: link the rows of one tree recorded in several inventories
#'
#' A phenological observatory records canopy trees that also stand in a
#' permanent plot. Each inventory has its own row in `data_individuals`, because
#' a row belongs to one plot, and nothing says that the two rows are one tree:
#' a trait or a specimen recorded on one is invisible from the other, and their
#' identifications drift apart.
#'
#' `id_n_reference`, on the observatory row, holds the `id_n` of the row that
#' stands for the tree - the one in the permanent plot. The group of a tree is
#' its reference and every row pointing at it.
#'
#' It is neither of the two existing links. `stem_grouping` names another stem
#' of the same tree; `id_n_previous` names the same stem before it was
#' recruited in the enclosing plot, and makes the old row `graduated`. Reusing
#' either would count the observatory row as a second stem, or as a stem that
#' left its plot.
#'
#' @details
#' * Nullable, no backfill. The links recorded so far as the trait
#'   `tag_permanent_plot` are converted separately, after review (design note
#'   §6), not by this migration.
#' * Not unique: a tree recorded in three inventories gives two rows pointing
#'   at the third.
#' * Foreign key `ON DELETE SET NULL`, as for `id_n_previous`. The safe delete
#'   functions are to refuse, or detach every member (design note §8); the
#'   foreign key is the backstop when two linked plots are deleted in one call.
#' * A partial index on the column. It serves the lookup "which rows name this
#'   one", and above all the foreign key: without it, every row deleted from
#'   `data_individuals` would scan the whole table to clear its pointers.
#' * `CHECK (id_n_reference <> id_n)`.
#' * **No chains**, enforced by the trigger `trg_data_individuals_id_n_reference`
#'   (decided 2026-12-02), so that no writer - R, the update app, direct SQL -
#'   can get round it. It refuses both directions: the row named must itself
#'   have `id_n_reference IS NULL`, and a row that others name cannot itself be
#'   given a reference.
#'   - It locks the row named (`FOR SHARE`) before reading it. Two
#'     transactions building A -> B and B -> C at the same time therefore run
#'     one after the other, and the second sees the first and refuses.
#'   - `SECURITY DEFINER`, owned by the table owner, with a fixed
#'     `search_path`. Row-level security would otherwise hide from an account
#'     the rows of plots it cannot see, and a chain through such a row would
#'     pass unnoticed. The function reads two values and raises; it returns no
#'     data to the caller.
#' * `followup_updates_individuals` gets the column too, with no constraint.
#'   The backup writes only the columns the two tables share, so leaving it out
#'   would drop the link from the audit trail.
#'
#' Nothing in `R/` reads the column yet. The readers to come are to be gated on
#' its presence, as `.has_id_n_previous()` gates theirs, so the migration and
#' the code can be applied in either order.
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
migrate_id_n_reference <- function(con, dry_run = TRUE) {

  cli::cli_h1("Migration: data_individuals.id_n_reference")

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
       AND column_name IN ('id_n', 'id_n_reference')
     ORDER BY table_name, column_name")
  print(cols)

  tables <- c("data_individuals", "followup_updates_individuals")
  present <- tables %in% cols$table_name[cols$column_name == "id_n_reference"]
  if (all(present)) {
    cli::cli_alert_success("id_n_reference already exists on both tables - nothing to do")
    return(invisible(TRUE))
  }
  if (any(present)) {
    cli::cli_abort(c(
      "id_n_reference exists on {tables[present]} but not {tables[!present]}.",
      i = "A partial earlier run? Inspect before continuing."
    ))
  }

  # The column has to be of the type of the key it references
  type <- cols$data_type[cols$table_name == "data_individuals" &
                           cols$column_name == "id_n"]
  if (length(type) != 1 || !type %in% c("integer", "bigint")) {
    cli::cli_abort("data_individuals.id_n is {.val {type}}, expected integer or bigint.")
  }
  cli::cli_alert_success("data_individuals.id_n is {type}; id_n_reference will be too")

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

  # -- Step 2: ownership and existing triggers ------------------------------
  cli::cli_h2("Step 2: Ownership and triggers")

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

  # SECURITY DEFINER runs as the function's owner: it must be the table owner,
  # who is not subject to row-level security on its own table unless forced
  table_owner <- owners$tableowner[owners$tablename == "data_individuals"]
  forced <- DBI::dbGetQuery(con, "
    SELECT relforcerowsecurity AS forced
      FROM pg_class
     WHERE oid = 'public.data_individuals'::regclass")$forced
  if (isTRUE(forced)) {
    cli::cli_alert_warning(paste(
      "data_individuals has FORCE ROW LEVEL SECURITY: the table owner is",
      "filtered too, and the trigger could miss rows of plots it cannot see."))
  } else {
    cli::cli_alert_success(
      "Row-level security is not forced: the trigger, run as {table_owner}, sees every row")
  }

  triggers <- DBI::dbGetQuery(con, "
    SELECT tgname AS trigger, pg_get_triggerdef(oid) AS definition
      FROM pg_trigger
     WHERE tgrelid = 'public.data_individuals'::regclass
       AND NOT tgisinternal
     ORDER BY tgname")
  if (nrow(triggers) > 0) {
    cli::cli_alert_info("Existing triggers on data_individuals:")
    for (i in seq_len(nrow(triggers))) {
      cli::cli_text("  {.code {triggers$definition[i]}}")
    }
  }

  # -- Step 3: the change ---------------------------------------------------
  cli::cli_h2("Step 3: Statements")

  statements <- c(
    sprintf("ALTER TABLE data_individuals ADD COLUMN id_n_reference %s", type),
    sprintf("ALTER TABLE followup_updates_individuals ADD COLUMN id_n_reference %s", type),

    "COMMENT ON COLUMN data_individuals.id_n_reference IS
       'id_n of the row that stands for this same physical tree in another inventory (an observatory row points at the permanent-plot row). Identification and features are resolved over the group. Not stem_grouping (another stem) nor id_n_previous (the same stem before recruitment).'",

    "ALTER TABLE data_individuals
       ADD CONSTRAINT chk_id_n_reference_not_self CHECK (id_n_reference <> id_n)",
    "ALTER TABLE data_individuals
       ADD CONSTRAINT fk_data_individuals_id_n_reference
       FOREIGN KEY (id_n_reference) REFERENCES data_individuals (id_n)
       ON DELETE SET NULL",
    "CREATE INDEX idx_data_individuals_id_n_reference
       ON data_individuals (id_n_reference)
       WHERE id_n_reference IS NOT NULL",

    "CREATE OR REPLACE FUNCTION data_individuals_id_n_reference_no_chain()
       RETURNS trigger
       LANGUAGE plpgsql
       SECURITY DEFINER
       SET search_path = pg_catalog, public
     AS $fn$
     DECLARE
       target_reference data_individuals.id_n_reference%TYPE;
     BEGIN
       IF NEW.id_n_reference IS NULL THEN
         RETURN NEW;
       END IF;

       -- The row named must stand for its tree, not point elsewhere. Locked
       -- first, so that a concurrent change to it is seen, not raced.
       SELECT id_n_reference INTO target_reference
         FROM data_individuals
        WHERE id_n = NEW.id_n_reference
          FOR SHARE;
       IF FOUND AND target_reference IS NOT NULL THEN
         RAISE EXCEPTION
           'id_n_reference: individual % points at %, which itself points at %',
           NEW.id_n, NEW.id_n_reference, target_reference
           USING ERRCODE = 'check_violation',
                 HINT = format('Point at %s, the reference of the group.', target_reference);
       END IF;

       -- A row that others name is a reference, and cannot be given one.
       IF EXISTS (SELECT 1 FROM data_individuals
                   WHERE id_n_reference = NEW.id_n
                     AND id_n <> NEW.id_n) THEN
         RAISE EXCEPTION
           'id_n_reference: individual % is the reference of other rows and cannot point at %',
           NEW.id_n, NEW.id_n_reference
           USING ERRCODE = 'check_violation',
                 HINT = 'Point those rows at the new reference first.';
       END IF;

       RETURN NEW;
     END
     $fn$",
    "REVOKE ALL ON FUNCTION data_individuals_id_n_reference_no_chain() FROM PUBLIC",
    "CREATE TRIGGER trg_data_individuals_id_n_reference
       BEFORE INSERT OR UPDATE OF id_n_reference ON data_individuals
       FOR EACH ROW EXECUTE FUNCTION data_individuals_id_n_reference_no_chain()"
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
  invisible(check_id_n_reference_migration(con))
}


#' Check that the id_n_reference migration is in place
#'
#' Read-only. Reports the column on both tables, the check, the foreign key
#' with its delete rule, the index, the trigger and its function, then counts
#' the links and looks for chains - which the trigger forbids, so any found
#' were written before it existed or with it disabled.
#'
#' @param con Database connection.
#' @return Invisibly, TRUE when every check passes.
#' @keywords internal
check_id_n_reference_migration <- function(con) {

  cli::cli_h2("id_n_reference migration status")

  cols <- DBI::dbGetQuery(con, "
    SELECT table_name
      FROM information_schema.columns
     WHERE table_schema = 'public'
       AND table_name IN ('data_individuals', 'followup_updates_individuals')
       AND column_name = 'id_n_reference'")$table_name

  checks <- c(
    column_main     = "data_individuals" %in% cols,
    column_followup = "followup_updates_individuals" %in% cols
  )

  con_def <- DBI::dbGetQuery(con, "
    SELECT conname, convalidated, confdeltype::text AS confdeltype
      FROM pg_constraint
     WHERE conrelid = 'public.data_individuals'::regclass
       AND conname IN ('chk_id_n_reference_not_self',
                       'fk_data_individuals_id_n_reference')")
  checks[["not_self"]] <- "chk_id_n_reference_not_self" %in% con_def$conname
  fk <- con_def[con_def$conname == "fk_data_individuals_id_n_reference", , drop = FALSE]
  checks[["foreign_key"]] <- nrow(fk) == 1 && isTRUE(fk$convalidated) &&
    identical(fk$confdeltype, "n")

  checks[["index"]] <- DBI::dbGetQuery(con, "
    SELECT count(*)::numeric AS n
      FROM pg_indexes
     WHERE schemaname = 'public'
       AND tablename = 'data_individuals'
       AND indexname = 'idx_data_individuals_id_n_reference'")$n == 1

  trg <- DBI::dbGetQuery(con, "
    SELECT t.tgenabled::text AS enabled, p.prosecdef AS security_definer,
           pg_get_userbyid(p.proowner) AS function_owner
      FROM pg_trigger t
      JOIN pg_proc p ON p.oid = t.tgfoid
     WHERE t.tgrelid = 'public.data_individuals'::regclass
       AND t.tgname = 'trg_data_individuals_id_n_reference'")
  checks[["trigger_enabled"]] <- nrow(trg) == 1 && trg$enabled == "O"
  checks[["trigger_security_definer"]] <- nrow(trg) == 1 && isTRUE(trg$security_definer)

  owner <- DBI::dbGetQuery(con, "
    SELECT tableowner FROM pg_tables
     WHERE schemaname = 'public' AND tablename = 'data_individuals'")$tableowner
  checks[["function_owned_by_table_owner"]] <- nrow(trg) == 1 &&
    identical(trg$function_owner, owner)

  for (nm in names(checks)) {
    if (checks[[nm]]) {
      cli::cli_alert_success(nm)
    } else {
      cli::cli_alert_danger("{nm}: missing or wrong")
    }
  }

  if (checks[["column_main"]]) {
    links <- DBI::dbGetQuery(con, "
      SELECT count(id_n_reference)::numeric AS members,
             count(DISTINCT id_n_reference)::numeric AS references
        FROM data_individuals")
    cli::cli_alert_info(
      "{links$members} row{?s} linked to {links$references} reference{?s}")

    chains <- DBI::dbGetQuery(con, "
      SELECT count(*)::numeric AS n
        FROM data_individuals m
        JOIN data_individuals r ON r.id_n = m.id_n_reference
       WHERE r.id_n_reference IS NOT NULL")$n
    checks[["no_chain"]] <- chains == 0
    if (chains == 0) {
      cli::cli_alert_success("no chain")
    } else {
      cli::cli_alert_danger("{chains} row{?s} point at a row that itself points elsewhere")
    }
  }

  invisible(all(checks))
}


#' Exercise the no-chain trigger without changing any data
#'
#' Picks three unlinked individuals A, B and C, and inside one transaction that
#' is always rolled back: links B -> C (accepted), then tries A -> B (B is not a
#' reference) and C -> A (C is a reference): both must be refused. Each refused
#' statement runs under a savepoint, so that its error does not abort the test.
#'
#' Needs write access to the three rows: run it with the account that applied
#' the migration.
#'
#' @param con Database connection.
#' @return Invisibly, TRUE when the trigger behaved as designed.
#' @keywords internal
test_id_n_reference_trigger <- function(con) {

  cli::cli_h2("id_n_reference trigger test (rolled back)")

  ids <- DBI::dbGetQuery(con, "
    SELECT id_n
      FROM data_individuals d
     WHERE id_n_reference IS NULL
       AND NOT EXISTS (SELECT 1 FROM data_individuals o
                        WHERE o.id_n_reference = d.id_n)
     ORDER BY id_n
     LIMIT 3")$id_n
  if (length(ids) < 3) cli::cli_abort("Fewer than three unlinked individuals visible.")
  id_a <- ids[1]; id_b <- ids[2]; id_c <- ids[3]
  cli::cli_alert_info("A = {id_a}, B = {id_b}, C = {id_c}")

  set_ref <- function(from, to) {
    DBI::dbExecute(con, sprintf(
      "UPDATE data_individuals SET id_n_reference = %s WHERE id_n = %s", to, from))
  }
  refused <- function(from, to) {
    DBI::dbExecute(con, "SAVEPOINT t")
    out <- tryCatch({
      set_ref(from, to)
      FALSE
    }, error = function(e) {
      cli::cli_alert_info("  refused: {conditionMessage(e)}")
      TRUE
    })
    DBI::dbExecute(con, "ROLLBACK TO SAVEPOINT t")
    out
  }

  DBI::dbBegin(con)
  on.exit(try(DBI::dbRollback(con), silent = TRUE), add = TRUE)

  res <- c(
    b_to_c_accepted = isTRUE(set_ref(id_b, id_c) == 1),
    a_to_b_refused  = refused(id_a, id_b),
    c_to_a_refused  = refused(id_c, id_a),
    self_refused    = refused(id_a, id_a)
  )

  for (nm in names(res)) {
    if (res[[nm]]) cli::cli_alert_success(nm) else cli::cli_alert_danger(nm)
  }
  cli::cli_alert_info("Rolled back: no data changed")

  invisible(all(res))
}
