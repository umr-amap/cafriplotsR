# Archive the table_taxa cleanup in followup_updates_table_taxa, then repoint
# taxon ids held outside the two package databases.
#
# The cleanup (duplicate_genus_taxa.R, duplicate_family_taxa.R) repointed every
# idtax column of the taxa and main databases, then deleted the merged-away
# rows, and wrote nothing to followup_updates_table_taxa. Other databases also
# store ids of the OVH table_taxa, chiefly the local RAINBIO database
# (rainbio_n: table_records.idtax_n), whose records are resolved with
# CafriplotsR::query_taxa(). Their merged-away ids now point at nothing.
#
# 1. archive_taxa_changes() compares a copy of table_taxa taken before the
#    changes with the current table and writes one followup row per changed or
#    deleted row, as the package does on every update: the row as it was, plus
#    date_modified and modif_type. A deleted row also gets idtax_n_new, the row
#    that replaced it. No merge was logged, so that row is found by name: a
#    merge only ever joined rows of the same name - same rank, same
#    genus/epithet/infraspecific name, an author on both sides being equal.
#    Where several current rows carry the name (homonyms kept apart), the
#    family breaks the tie, then the accepted status. What is still undecided
#    is archived with no idtax_n_new and reported.
# 2. repoint_taxa_ids() reads the old -> new ids back from the followup table
#    and repoints every idtax column of another database.
#
# The copy for the changes made so far: rainbio_backup_2026-10-23_15-09-54.dump
# (backup_database(), taken before the first merge). Restore its table_taxa
# into a scratch database:
#
#   createdb -U postgres rainbio_before_cleanup
#   pg_restore -U postgres --no-owner --no-privileges -t table_taxa \
#     -d rainbio_before_cleanup D:/rainbio_backup_2026-10-23_15-09-54.dump
#
# Changes made after table_taxa_archive_trigger.R was installed are archived by
# the database itself, replacements included: do not run archive_taxa_changes()
# for them, it would archive them twice. Only repoint_taxa_ids() is needed after
# a later merge.
#
# Run:
#
#   source("inst/migrations/duplicate_genus_taxa.R")   # name helpers
#   source("inst/migrations/repoint_external_taxa_ids.R")
#   con_old  <- DBI::dbConnect(RPostgres::Postgres(), dbname = "rainbio_before_cleanup",
#                              host = "localhost", user = "eee", password = "sss")
#   con_taxa <- CafriplotsR::call.mydb.taxa()
#   arc <- archive_taxa_changes(con_old, con_taxa)                  # rehearsal
#   arc <- archive_taxa_changes(con_old, con_taxa, dry_run = FALSE) # apply
#
#   con_local <- DBI::dbConnect(RPostgres::Postgres(), dbname = "rainbio_n",
#                               host = "localhost", user = "eee", password = "sss")
#   map <- taxa_id_map_from_followup(con_taxa)
#   repoint_taxa_ids(con_local, map, con_taxa)                   # rehearsal
#   repoint_taxa_ids(con_local, map, con_taxa, dry_run = FALSE)  # apply

# Columns whose change alone is not a modification of the taxon.
.archive_ignore <- c("data_modif_d", "data_modif_m", "data_modif_y")

# A row's name as a comparison key: its rank and the names that rank needs.
.repoint_key <- function(t) {
  low <- function(x) tolower(trimws(ifelse(is.na(x), "", x)))
  name <- ifelse(
    t$tax_level == "family", low(t$tax_fam),
    ifelse(t$tax_level == "order", low(t$tax_order),
    ifelse(t$tax_level == "genus", low(t$tax_gen),
    ifelse(t$tax_level == "species", paste(low(t$tax_gen), low(t$tax_esp)),
           paste(low(t$tax_gen), low(t$tax_esp),
                 .dupgen_infra_key(t$tax_rank01, t$tax_nam01,
                                   t$tax_rank02, t$tax_nam02))))))
  paste(low(t$tax_level), name, sep = "|")
}

.repoint_author <- function(t) {
  a <- t$author3
  a[is.na(a)] <- t$author2[is.na(a)]
  a[is.na(a)] <- t$author1[is.na(a)]
  a
}

# Families a family name went to in the cleanup: itself, plus its to_family in
# the family map for renames and absorbed families.
.repoint_family_targets <- function(fam, fm) {
  unique(c(fam, fm$to_family[tolower(fm$from_family) == tolower(fam)]))
}

# For each row of `gone` (rows of the old table no longer present), the
# current row that replaced it. Pure. Returns gone$idtax_n, to_id (NA when
# undecided) and rule.
.match_replacements <- function(gone, cur, fm) {
  gone$key <- .repoint_key(gone)
  gone$author <- .repoint_author(gone)
  cur$key <- .repoint_key(cur)
  cur$author <- .repoint_author(cur)
  cur$na <- .dupgen_norm_author(cur$author)
  by_key <- split(seq_len(nrow(cur)), cur$key)

  out <- data.frame(from_id = gone$idtax_n, to_id = NA_integer_,
                    rule = NA_character_, stringsAsFactors = FALSE)
  for (i in seq_len(nrow(gone))) {
    g <- gone[i, ]
    c_i <- by_key[[g$key]]
    if (is.null(c_i)) {
      # no row of that name left: its accepted name, when that survived
      if (!is.na(g$idtax_good_n) && g$idtax_good_n %in% cur$idtax_n) {
        out$to_id[i] <- g$idtax_good_n
        out$rule[i] <- "name gone, old accepted name"
      } else {
        out$rule[i] <- "name gone"
      }
      next
    }
    c <- cur[c_i, , drop = FALSE]
    a <- .dupgen_norm_author(g$author)
    # a misapplied name is only ever its own copy
    c <- c[.dupgen_is_auct(c$author) == .dupgen_is_auct(g$author), , drop = FALSE]
    if (!is.na(a) && any(c$na %in% a)) {
      c <- c[c$na %in% a, , drop = FALSE]
    } else {
      c <- c[is.na(c$na) | is.na(a), , drop = FALSE]
    }
    rule <- "same name"
    if (nrow(c) > 1 && !is.na(g$tax_fam) && g$tax_level != "family") {
      f <- c[tolower(c$tax_fam) %in% tolower(.repoint_family_targets(g$tax_fam, fm)), ,
             drop = FALSE]
      if (nrow(f)) {
        c <- f
        rule <- "same name, family"
      }
    }
    if (nrow(c) > 1 && any(is.na(c$idtax_good_n))) {
      c <- c[is.na(c$idtax_good_n), , drop = FALSE]
      rule <- paste0(rule, ", accepted")
    }
    if (nrow(c) == 1) {
      out$to_id[i] <- c$idtax_n
      out$rule[i] <- rule
    } else {
      out$rule[i] <- if (nrow(c)) sprintf("ambiguous, %d rows", nrow(c)) else "authors differ"
    }
  }
  out
}

# Columns that differ between two aligned data frames, per row. Pure.
.changed_columns <- function(a, b, cols) {
  diff <- vapply(cols, function(cl) {
    x <- as.character(a[[cl]])
    y <- as.character(b[[cl]])
    !((is.na(x) & is.na(y)) | (!is.na(x) & !is.na(y) & x == y))
  }, logical(nrow(a)))
  if (!is.matrix(diff)) diff <- matrix(diff, nrow = nrow(a), dimnames = list(NULL, cols))
  apply(diff, 1, function(r) paste(cols[r], collapse = ", "))
}

#' Archive every change between a baseline copy of table_taxa and the current
#' table in followup_updates_table_taxa.
#' @param replacements data.frame from_id, to_id: replacements decided by hand,
#'   overriding the name match for those deleted rows.
#' @return list(deleted, changed, columns_added) as written (or to be written).
archive_taxa_changes <- function(con_old, con_taxa, old_table = "table_taxa",
                                 date_modified = format(Sys.Date()),
                                 label = "taxa cleanup", replacements = NULL,
                                 map_path = "inst/migrations/duplicate_genus_family_map.csv",
                                 dry_run = TRUE) {
  old <- DBI::dbGetQuery(con_old, paste("SELECT * FROM",
                                        DBI::dbQuoteIdentifier(con_old, old_table)))
  cur <- DBI::dbGetQuery(con_taxa, "SELECT * FROM table_taxa")
  cols <- intersect(names(old), names(cur))

  # deleted rows and their replacement
  gone <- old[!old$idtax_n %in% cur$idtax_n, cols, drop = FALSE]
  fm <- read_genus_family_map(map_path)
  fm <- fm[fm$kind %in% c("rename", "absorbed"), , drop = FALSE]
  rep <- .match_replacements(gone, cur, fm)
  if (!is.null(replacements) && nrow(replacements)) {
    bad <- setdiff(replacements$to_id, cur$idtax_n)
    if (length(bad)) stop("Replacement id(s) not in table_taxa: ", paste(bad, collapse = ", "))
    hit <- match(rep$from_id, replacements$from_id)
    rep$to_id[!is.na(hit)] <- replacements$to_id[hit[!is.na(hit)]]
    rep$rule[!is.na(hit)] <- "set by hand"
  }
  gone$idtax_n_new <- rep$to_id
  gone$modif_type <- ifelse(
    is.na(rep$to_id),
    sprintf("%s: deleted, no replacement found (%s)", label, rep$rule),
    sprintf("%s: deleted, merged into %s (%s)", label, rep$to_id, rep$rule))

  # rows still there, any taxonomic column changed
  kept <- old[old$idtax_n %in% cur$idtax_n, cols, drop = FALSE]
  now <- cur[match(kept$idtax_n, cur$idtax_n), cols, drop = FALSE]
  what <- .changed_columns(kept, now, setdiff(cols, c("idtax_n", .archive_ignore)))
  changed <- kept[nzchar(what), , drop = FALSE]
  changed$idtax_n_new <- NA_integer_
  changed$modif_type <- sprintf("%s: %s", label, what[nzchar(what)])

  arc <- rbind(gone, changed)
  arc$date_modified <- date_modified

  # columns the followup table lacks: table_taxa's own, plus idtax_n_new
  types <- DBI::dbGetQuery(con_taxa, "
    SELECT column_name, data_type, character_maximum_length AS len
    FROM information_schema.columns
    WHERE table_schema = 'public' AND table_name = 'table_taxa'")
  fu <- DBI::dbGetQuery(con_taxa, "
    SELECT column_name, data_type, character_maximum_length AS len
    FROM information_schema.columns
    WHERE table_schema = 'public' AND table_name = 'followup_updates_table_taxa'")
  if (!nrow(fu)) stop("followup_updates_table_taxa not found on this connection.")
  add <- types[types$column_name %in% setdiff(cols, fu$column_name), , drop = FALSE]
  sql_type <- function(t) ifelse(is.na(t$len), t$data_type,
                                 sprintf("%s(%d)", t$data_type, t$len))
  ddl <- c(
    if (nrow(add)) sprintf("ALTER TABLE followup_updates_table_taxa ADD COLUMN %s %s",
                           add$column_name, sql_type(add)),
    if (!"idtax_n_new" %in% fu$column_name)
      "ALTER TABLE followup_updates_table_taxa ADD COLUMN idtax_n_new integer"
  )
  # varchar columns narrower in the followup table than in table_taxa
  w <- merge(types, fu, by = "column_name", suffixes = c("", "_fu"))
  w <- w[!is.na(w$len) & !is.na(w$len_fu) & w$len > w$len_fu, , drop = FALSE]
  ddl <- c(ddl, if (nrow(w)) sprintf(
    "ALTER TABLE followup_updates_table_taxa ALTER COLUMN %s TYPE %s",
    w$column_name, sql_type(w)))

  # skip what an earlier run already archived
  done <- DBI::dbGetQuery(con_taxa, "
    SELECT idtax_n, modif_type FROM followup_updates_table_taxa
    WHERE modif_type LIKE $1", params = list(paste0(label, ":%")))
  arc <- arc[!paste(arc$idtax_n, arc$modif_type) %in%
               paste(done$idtax_n, done$modif_type), , drop = FALSE]

  n_del <- sum(grepl(": deleted", arc$modif_type, fixed = TRUE))
  cli::cli_alert_info(
    "{n_del} deleted row(s), {nrow(arc) - n_del} changed row(s) to archive; {sum(is.na(arc$idtax_n_new) & grepl(': deleted', arc$modif_type, fixed = TRUE))} deleted without a replacement.")
  if (length(ddl)) cli::cli_alert_info("Schema: {length(ddl)} column change(s) on followup_updates_table_taxa.")

  res <- list(deleted = arc[grepl(": deleted", arc$modif_type, fixed = TRUE), , drop = FALSE],
              changed = arc[!grepl(": deleted", arc$modif_type, fixed = TRUE), , drop = FALSE],
              ddl = ddl)
  if (dry_run) {
    cli::cli_alert_info("Rehearsal: nothing written.")
    return(invisible(res))
  }

  DBI::dbBegin(con_taxa)
  ok <- FALSE
  on.exit(if (!ok) DBI::dbRollback(con_taxa), add = TRUE)
  for (s in ddl) DBI::dbExecute(con_taxa, s)
  if (nrow(arc)) DBI::dbAppendTable(con_taxa, "followup_updates_table_taxa", arc)
  DBI::dbCommit(con_taxa)
  ok <- TRUE
  cli::cli_alert_success("Archived {nrow(arc)} row(s) in followup_updates_table_taxa.")
  invisible(res)
}

#' Old id -> current id, read from the archive. A replacement deleted in a
#' later step is followed to its own replacement.
taxa_id_map_from_followup <- function(con_taxa) {
  m <- DBI::dbGetQuery(con_taxa, "
    SELECT DISTINCT idtax_n AS from_id, idtax_n_new AS to_id
    FROM followup_updates_table_taxa WHERE idtax_n_new IS NOT NULL")
  if (anyDuplicated(m$from_id)) {
    stop("Some ids were archived with two different replacements: ",
         paste(utils::head(unique(m$from_id[duplicated(m$from_id)]), 10), collapse = ", "))
  }
  for (k in 1:20) {
    nxt <- m$to_id[match(m$to_id, m$from_id)]
    if (all(is.na(nxt))) break
    m$to_id <- ifelse(is.na(nxt), m$to_id, nxt)
  }
  m
}

#' Repoint every idtax column of `con` that still holds a deleted id.
#'
#' Columns: numeric columns of base tables in the public schema whose name
#' starts with "idtax", skipping tables named like `exclude` (a stale local
#' copy of table_taxa keeps its own ids). Only ids absent from the current
#' table_taxa are touched, so a second run changes nothing.
repoint_taxa_ids <- function(con, map, con_taxa, exclude = "taxa", dry_run = TRUE) {
  cols <- DBI::dbGetQuery(con, "
    SELECT c.table_name, c.column_name
    FROM information_schema.columns c
    JOIN information_schema.tables t
      ON t.table_schema = c.table_schema AND t.table_name = c.table_name
    WHERE c.table_schema = 'public' AND t.table_type = 'BASE TABLE'
      AND c.column_name LIKE 'idtax%'
      AND c.data_type IN ('integer', 'bigint', 'smallint', 'numeric', 'double precision')")
  if (length(exclude)) {
    cols <- cols[!grepl(paste(exclude, collapse = "|"), cols$table_name), , drop = FALSE]
  }
  if (!nrow(cols)) {
    cli::cli_alert_warning("No idtax column found.")
    return(invisible(NULL))
  }

  live <- DBI::dbGetQuery(con_taxa, "SELECT idtax_n FROM table_taxa")$idtax_n
  m <- map[!is.na(map$to_id) & !map$from_id %in% live, c("from_id", "to_id"), drop = FALSE]

  DBI::dbBegin(con)
  ok <- FALSE
  on.exit(if (!ok) DBI::dbRollback(con), add = TRUE)
  DBI::dbWriteTable(con, "repoint_map", m, temporary = TRUE, overwrite = TRUE)
  DBI::dbWriteTable(con, "repoint_live", data.frame(idtax_n = live),
                    temporary = TRUE, overwrite = TRUE)
  # indexed and analysed, or the lookups below scan the whole list per row
  DBI::dbExecute(con, "ALTER TABLE repoint_map ADD PRIMARY KEY (from_id)")
  DBI::dbExecute(con, "ALTER TABLE repoint_live ADD PRIMARY KEY (idtax_n)")
  DBI::dbExecute(con, "ANALYZE repoint_map")
  DBI::dbExecute(con, "ANALYZE repoint_live")

  res <- cols
  res$n_repointed <- NA_real_
  res$n_still_missing <- NA_real_
  for (i in seq_len(nrow(cols))) {
    tb <- DBI::dbQuoteIdentifier(con, cols$table_name[i])
    cl <- DBI::dbQuoteIdentifier(con, cols$column_name[i])
    res$n_repointed[i] <- DBI::dbGetQuery(con, sprintf(
      "SELECT count(*) AS n FROM %s t JOIN repoint_map m ON t.%s = m.from_id", tb, cl))$n |> as.numeric()
    if (!dry_run) {
      DBI::dbExecute(con, sprintf(
        "UPDATE %s t SET %s = m.to_id FROM repoint_map m WHERE t.%s = m.from_id", tb, cl, cl))
    }
    # ids pointing at nothing once the map is applied
    res$n_still_missing[i] <- DBI::dbGetQuery(con, sprintf(
      "SELECT count(*) AS n FROM %s t
       WHERE t.%s IS NOT NULL
         AND NOT EXISTS (SELECT 1 FROM repoint_live l WHERE l.idtax_n = t.%s)
         AND NOT EXISTS (SELECT 1 FROM repoint_map m WHERE m.from_id = t.%s)",
      tb, cl, cl, cl))$n |> as.numeric()
  }

  if (dry_run) {
    DBI::dbRollback(con)
    cli::cli_alert_info("Rehearsal: nothing changed.")
  } else {
    DBI::dbCommit(con)
    cli::cli_alert_success("Repointed {sum(res$n_repointed)} value(s).")
  }
  ok <- TRUE
  res
}
