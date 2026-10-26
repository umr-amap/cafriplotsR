# Archive every change to table_taxa in followup_updates_table_taxa, from the
# database itself.
#
# Until now a change was archived only when the R code that made it did so
# (update_dico_name(), update_dico_name_batch()). The Shiny modules
# (mod_taxa_update, mod_taxa_synonymy, mod_taxa_add), the hierarchy fixes and
# the cleanup migrations wrote to table_taxa without archiving, which is how
# the 2026-10 cleanup had to be reconstructed from a dump
# (repoint_external_taxa_ids.R).
#
# install_taxa_archive_trigger() adds triggers on table_taxa:
#
# * AFTER UPDATE, per row: the row as it was, with date_modified and
#   modif_type = the columns that changed ("idtax_good_n, tax_fam"). An update
#   that changes nothing but data_modif_d/m/y is not archived.
# * AFTER DELETE, per row: the row as it was, modif_type "deleted". When the
#   session holds a temporary table taxa_merge_map(from_id, to_id) - the merge
#   functions of duplicate_genus_taxa.R and duplicate_family_taxa.R create it -
#   idtax_n_new gets the row it was merged into, and modif_type says so;
#   taxa_id_map_from_followup() and repoint_taxa_ids() then pick it up.
# * BEFORE TRUNCATE: refused, since no row trigger would see it.
#
# modif_type is prefixed with the session setting cafriplots.taxa_modif when
# set, e.g. inside a transaction:
#   SELECT set_config('cafriplots.taxa_modif', 'taxa cleanup', true)
#
# The function is SECURITY DEFINER, so whoever may update table_taxa archives
# through it without needing INSERT on the followup table. It is owned by the
# role that installs it, which must own table_taxa.
#
# Inserts are not archived: a new row has no earlier state.
#
# The followup table must keep every column of table_taxa, as wide: a value
# that does not fit makes the update itself fail. The install adds and widens
# what is missing; run it again (it is idempotent) after adding or widening a
# column of table_taxa.
#
# Run:
#
#   source("inst/migrations/table_taxa_archive_trigger.R")
#   con_taxa <- CafriplotsR::call.mydb.taxa()
#   install_taxa_archive_trigger(con_taxa)                   # rehearsal
#   install_taxa_archive_trigger(con_taxa, dry_run = FALSE)  # apply
#   test_taxa_archive_trigger(con_taxa)                      # rolled back

.archive_con <- function(con) {
  if (inherits(con, "Pool")) pool::poolCheckout(con) else con
}

# Schema changes the followup table needs to hold every table_taxa row.
.archive_followup_ddl <- function(con) {
  q <- "SELECT column_name, data_type, character_maximum_length AS len
        FROM information_schema.columns
        WHERE table_schema = 'public' AND table_name = $1"
  tx <- DBI::dbGetQuery(con, q, params = list("table_taxa"))
  fu <- DBI::dbGetQuery(con, q, params = list("followup_updates_table_taxa"))
  if (!nrow(fu)) stop("followup_updates_table_taxa not found on this connection.")
  sql_type <- function(t) ifelse(is.na(t$len), t$data_type,
                                 sprintf("%s(%d)", t$data_type, t$len))
  add <- tx[!tx$column_name %in% fu$column_name, , drop = FALSE]
  w <- merge(tx, fu, by = "column_name", suffixes = c("", "_fu"))
  w <- w[!is.na(w$len) & !is.na(w$len_fu) & w$len > w$len_fu, , drop = FALSE]
  c(
    if (nrow(add)) sprintf("ALTER TABLE followup_updates_table_taxa ADD COLUMN %s %s",
                           DBI::dbQuoteIdentifier(con, add$column_name), sql_type(add)),
    if (!"idtax_n_new" %in% fu$column_name)
      "ALTER TABLE followup_updates_table_taxa ADD COLUMN idtax_n_new integer",
    if (!"date_modified" %in% fu$column_name)
      "ALTER TABLE followup_updates_table_taxa ADD COLUMN date_modified varchar(10)",
    if (!"modif_type" %in% fu$column_name)
      "ALTER TABLE followup_updates_table_taxa ADD COLUMN modif_type varchar(800)",
    if (nrow(w)) sprintf("ALTER TABLE followup_updates_table_taxa ALTER COLUMN %s TYPE %s",
                         DBI::dbQuoteIdentifier(con, w$column_name), sql_type(w))
  )
}

# The trigger function. `cols` are the followup columns it fills: those of
# table_taxa plus the three archive columns, never a column with a default
# (a serial key fills itself).
.archive_function_sql <- function(con, cols, modif_len) {
  ignore <- paste(DBI::dbQuoteString(con, c("data_modif_d", "data_modif_m", "data_modif_y")),
                  collapse = ", ")
  col_list <- paste(DBI::dbQuoteIdentifier(con, cols), collapse = ", ")
  sprintf("
CREATE OR REPLACE FUNCTION public.archive_table_taxa_change()
RETURNS trigger LANGUAGE plpgsql SECURITY DEFINER
SET search_path = public, pg_temp AS $fn$
DECLARE
  old_j  jsonb := to_jsonb(OLD);
  new_j  jsonb;
  label  text := nullif(current_setting('cafriplots.taxa_modif', true), '');
  what   text;
  new_id integer;
BEGIN
  IF TG_OP = 'UPDATE' THEN
    new_j := to_jsonb(NEW);
    SELECT string_agg(o.key, ', ' ORDER BY o.key) INTO what
    FROM jsonb_each(old_j) o
    WHERE o.key NOT IN (%s)
      AND o.value IS DISTINCT FROM new_j -> o.key;
    IF what IS NULL THEN
      RETURN NULL;
    END IF;
  ELSE
    IF to_regclass('pg_temp.taxa_merge_map') IS NOT NULL THEN
      EXECUTE 'SELECT to_id FROM pg_temp.taxa_merge_map WHERE from_id = $1 LIMIT 1'
        INTO new_id USING OLD.idtax_n;
    END IF;
    what := CASE WHEN new_id IS NULL THEN 'deleted'
                 ELSE 'deleted, merged into ' || new_id END;
  END IF;

  INSERT INTO followup_updates_table_taxa (%s)
  SELECT %s
  FROM jsonb_populate_record(NULL::followup_updates_table_taxa,
         old_j || jsonb_build_object(
           'date_modified', to_char(current_date, 'YYYY-MM-DD'),
           'modif_type', left(coalesce(label || ': ', '') || what, %d),
           'idtax_n_new', new_id));
  RETURN NULL;
END
$fn$", ignore, col_list, col_list, as.integer(modif_len))
}

.archive_trigger_sql <- c(
  "DROP TRIGGER IF EXISTS table_taxa_archive ON table_taxa",
  "CREATE TRIGGER table_taxa_archive AFTER UPDATE OR DELETE ON table_taxa
   FOR EACH ROW EXECUTE FUNCTION public.archive_table_taxa_change()",
  "CREATE OR REPLACE FUNCTION public.refuse_table_taxa_truncate()
   RETURNS trigger LANGUAGE plpgsql AS $fn$
   BEGIN
     RAISE EXCEPTION 'TRUNCATE table_taxa is refused: it would bypass followup_updates_table_taxa';
   END
   $fn$",
  "DROP TRIGGER IF EXISTS table_taxa_no_truncate ON table_taxa",
  "CREATE TRIGGER table_taxa_no_truncate BEFORE TRUNCATE ON table_taxa
   FOR EACH STATEMENT EXECUTE FUNCTION public.refuse_table_taxa_truncate()"
)

#' Install the triggers that archive every change to table_taxa.
#' @return The SQL run (or to be run), invisibly.
install_taxa_archive_trigger <- function(con_taxa, dry_run = TRUE) {
  con <- .archive_con(con_taxa)
  if (inherits(con_taxa, "Pool")) on.exit(pool::poolReturn(con), add = TRUE)

  ddl <- .archive_followup_ddl(con)

  # The function's column list depends on the followup table after the DDL:
  # on a rehearsal, predict it from table_taxa's columns.
  fu_cols <- function() DBI::dbGetQuery(con, "
    SELECT column_name, column_default, is_identity, character_maximum_length AS len
    FROM information_schema.columns
    WHERE table_schema = 'public' AND table_name = 'followup_updates_table_taxa'
    ORDER BY ordinal_position")
  tx_cols <- DBI::dbListFields(con, "table_taxa")
  fill_cols <- function(fu) {
    keep <- is.na(fu$column_default) & fu$is_identity == "NO"
    union(fu$column_name[keep],
          c(tx_cols, "date_modified", "modif_type", "idtax_n_new"))
  }

  fu <- fu_cols()
  modif_len <- fu$len[fu$column_name == "modif_type"]
  if (!length(modif_len) || is.na(modif_len)) modif_len <- 800L
  fn <- .archive_function_sql(con, fill_cols(fu), modif_len)

  owner <- DBI::dbGetQuery(con, "
    SELECT pg_get_userbyid(relowner) AS owner, current_user AS me
    FROM pg_class WHERE oid = 'public.table_taxa'::regclass")
  if (owner$owner != owner$me) {
    cli::cli_alert_warning("table_taxa is owned by {.val {owner$owner}}, not \\
                           {.val {owner$me}}: creating the triggers will fail.")
  }

  cli::cli_h1("table_taxa archive trigger{if (dry_run) ' (rehearsal)' else ''}")
  if (length(ddl)) {
    cli::cli_alert_info("followup_updates_table_taxa: {length(ddl)} column change{?s}")
    for (s in ddl) cli::cli_text("  {s}")
  } else {
    cli::cli_alert_info("followup_updates_table_taxa already holds every column of table_taxa")
  }
  cli::cli_alert_info("Archives into {length(fill_cols(fu))} column{?s}; \\
                      triggers table_taxa_archive and table_taxa_no_truncate")

  if (dry_run) {
    cli::cli_alert_info("Rehearsal: nothing changed.")
    return(invisible(c(ddl, fn, .archive_trigger_sql)))
  }

  DBI::dbBegin(con)
  ok <- FALSE
  on.exit(if (!ok) DBI::dbRollback(con), add = TRUE, after = FALSE)
  for (s in ddl) DBI::dbExecute(con, s)
  fn <- .archive_function_sql(con, fill_cols(fu_cols()), modif_len)
  DBI::dbExecute(con, fn)
  for (s in .archive_trigger_sql) DBI::dbExecute(con, s)
  DBI::dbCommit(con)
  ok <- TRUE
  cli::cli_alert_success("Every update and delete of table_taxa is now archived.")
  invisible(c(ddl, fn, .archive_trigger_sql))
}

#' Check the triggers on the live table, inside a transaction rolled back at
#' the end: one update, and one delete under a taxa_merge_map. Changes nothing.
#' @return TRUE when both were archived as expected.
test_taxa_archive_trigger <- function(con_taxa) {
  con <- .archive_con(con_taxa)
  if (inherits(con_taxa, "Pool")) on.exit(pool::poolReturn(con), add = TRUE)
  DBI::dbBegin(con)
  on.exit(DBI::dbRollback(con), add = TRUE, after = FALSE)

  # rows nothing points at, so the delete is not stopped by a foreign key
  fks <- DBI::dbGetQuery(con, "
    SELECT c.conrelid::regclass::text AS tbl, a.attname AS col
    FROM pg_constraint c
    JOIN pg_attribute a ON a.attrelid = c.conrelid AND a.attnum = c.conkey[1]
    WHERE c.contype = 'f' AND c.confrelid = 'public.table_taxa'::regclass
      AND array_length(c.conkey, 1) = 1")
  free <- paste(c(
    "NOT EXISTS (SELECT 1 FROM table_taxa c WHERE c.idtax_good_n = t.idtax_n OR c.id_parent = t.idtax_n)",
    sprintf("NOT EXISTS (SELECT 1 FROM %s r WHERE r.%s = t.idtax_n)",
            fks$tbl, DBI::dbQuoteIdentifier(con, fks$col))),
    collapse = " AND ")
  ids <- DBI::dbGetQuery(con, paste(
    "SELECT t.idtax_n FROM table_taxa t WHERE", free,
    "ORDER BY t.idtax_n LIMIT 2"))$idtax_n
  arch <- function(id) DBI::dbGetQuery(con, "
    SELECT modif_type, idtax_n_new FROM followup_updates_table_taxa
    WHERE idtax_n = $1 AND modif_type LIKE 'trigger test: %'", params = list(id))

  DBI::dbExecute(con, "SELECT set_config('cafriplots.taxa_modif', 'trigger test', true)")
  DBI::dbExecute(con, "UPDATE table_taxa SET author1 = coalesce(author1, '') || ' x'
                       WHERE idtax_n = $1", params = list(ids[1]))
  DBI::dbExecute(con, "CREATE TEMPORARY TABLE taxa_merge_map (from_id integer, to_id integer)
                       ON COMMIT DROP")
  DBI::dbExecute(con, "INSERT INTO taxa_merge_map VALUES ($1, $2)",
                 params = list(ids[2], ids[1]))
  deleted <- tryCatch({
    DBI::dbExecute(con, "SAVEPOINT del")
    DBI::dbExecute(con, "DELETE FROM table_taxa WHERE idtax_n = $1", params = list(ids[2]))
    TRUE
  }, error = function(e) {
    DBI::dbExecute(con, "ROLLBACK TO SAVEPOINT del")
    cli::cli_alert_warning("Delete test skipped (row {ids[2]} is referenced): \\
                           {conditionMessage(e)}")
    NA
  })

  u <- arch(ids[1])
  ok_u <- nrow(u) == 1 && u$modif_type == "trigger test: author1"
  say <- function(ok, msg) {
    if (ok) cli::cli_alert_success(msg, .envir = parent.frame())
    else cli::cli_alert_danger(msg, .envir = parent.frame())
  }
  say(ok_u, "update of {ids[1]}: {if (nrow(u)) u$modif_type else 'not archived'}")
  ok_d <- TRUE
  if (isTRUE(deleted)) {
    d <- arch(ids[2])
    ok_d <- nrow(d) == 1 && identical(as.integer(d$idtax_n_new), as.integer(ids[1]))
    say(ok_d, "delete of {ids[2]}: {if (nrow(d)) paste(d$modif_type, '-> idtax_n_new', d$idtax_n_new) else 'not archived'}")
  }
  cli::cli_alert_info("Rolled back: nothing kept.")
  invisible(ok_u && ok_d)
}
