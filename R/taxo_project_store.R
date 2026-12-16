# Project files of the taxonomic matching app
#
# A project is one SQLite file holding everything a matching session needs to
# be picked up later: the names as loaded, the settings, the matching results,
# the review decisions, and the checkpoint of a matching run that was
# interrupted. A list of 10 000 names can take more than an hour to match, and
# a browser tab closed by mistake used to mean starting again from the upload.
#
# One file, so that it can be downloaded from a served app and uploaded again
# later: on SSP Cloud nothing is kept on the server between sessions, and the
# file in the user's hands is the only copy. Locally the app saves the same
# file as it goes, in a projects folder, and lists it on the next launch.
#
# Every function opens the file, does its work and closes it again. Nothing
# holds a connection between two calls, so the file on disk is always complete
# - which matters when it is copied for a download, or deleted from the list.

# What a project file says it is. Checked on open, so that some other SQLite
# file is refused rather than half-read.
.taxo_project_format <- "cafriplotsr-taxo-match"

# Bumped when the layout changes in a way older code cannot read.
.taxo_project_format_version <- 1L

.taxo_project_ext <- "cafritaxo"

#' Default folder for the project files of the matching app
#'
#' @return Character path, created if needed.
#' @keywords internal
.taxo_project_dir <- function() {
  d <- file.path(tools::R_user_dir("CafriplotsR", which = "data"), "taxo_projects")
  if (!dir.exists(d)) dir.create(d, recursive = TRUE, showWarnings = FALSE)
  d
}

# Open, run `fun(con)`, close - whatever happens in between.
.taxo_project_with <- function(path, fun) {
  # synchronous = NULL: keep the default, and no warning when the file
  # turns out not to be a database at all
  con <- DBI::dbConnect(RSQLite::SQLite(), path, synchronous = NULL)
  on.exit(DBI::dbDisconnect(con), add = TRUE)
  fun(con)
}

#' Create a project file
#'
#' @param path Character, path of the file to create. Must not exist.
#' @param name Character, name shown for the project.
#' @param source Character, where the names came from (file name, "pasted
#'   names", ...).
#'
#' @return `path`, invisibly.
#' @keywords internal
.taxo_project_create <- function(path, name, source = NA_character_) {
  if (file.exists(path)) stop("A file already exists at ", path)
  .taxo_project_with(path, function(con) {
    DBI::dbExecute(con, "CREATE TABLE meta (key TEXT PRIMARY KEY, value TEXT)")
    DBI::dbExecute(con, paste(
      "CREATE TABLE objects (key TEXT PRIMARY KEY, value BLOB NOT NULL,",
      "updated_at TEXT NOT NULL)"
    ))
  })
  now <- .taxo_now()
  .taxo_project_meta_set(path, list(
    format = .taxo_project_format,
    format_version = .taxo_project_format_version,
    name = name,
    source = source,
    created_at = now,
    updated_at = now,
    app_version = as.character(utils::packageVersion("CafriplotsR"))
  ))
  invisible(path)
}

.taxo_now <- function() format(Sys.time(), "%Y-%m-%d %H:%M:%S")

#' Whether a file is a project of the matching app
#'
#' @param path Character path.
#'
#' @return `TRUE` when the file opens as SQLite and declares the project
#'   format with a version this code can read.
#' @keywords internal
.taxo_is_project_file <- function(path) {
  isTRUE(tryCatch({
    if (!file.exists(path)) return(FALSE)
    meta <- .taxo_project_meta(path)
    identical(meta$format, .taxo_project_format) &&
      !is.na(suppressWarnings(as.integer(meta$format_version))) &&
      as.integer(meta$format_version) <= .taxo_project_format_version
  }, error = function(e) FALSE))
}

#' Read or write project metadata
#'
#' Metadata are short strings (name, step reached, counts) that the project
#' list reads without loading the saved objects.
#'
#' @param path Character path of the project file.
#' @param values Named list of values; each is stored as text.
#'
#' @return `.taxo_project_meta()`: named list of character values.
#'   `.taxo_project_meta_set()`: `path`, invisibly.
#' @keywords internal
.taxo_project_meta <- function(path) {
  res <- .taxo_project_with(path, function(con) {
    DBI::dbGetQuery(con, "SELECT key, value FROM meta")
  })
  as.list(stats::setNames(res$value, res$key))
}

#' @rdname dot-taxo_project_meta
#' @keywords internal
.taxo_project_meta_set <- function(path, values) {
  if (length(values) == 0) return(invisible(path))
  vals <- vapply(values, function(v) {
    if (is.null(v) || length(v) == 0 || is.na(v[1])) NA_character_ else as.character(v[1])
  }, character(1))
  .taxo_project_with(path, function(con) {
    DBI::dbWithTransaction(con, {
      for (k in names(vals)) {
        DBI::dbExecute(
          con,
          "INSERT INTO meta (key, value) VALUES (?, ?)
             ON CONFLICT(key) DO UPDATE SET value = excluded.value",
          params = list(k, vals[[k]])
        )
      }
    })
  })
  invisible(path)
}

#' Save, read or drop an R object in a project
#'
#' Objects are serialised and compressed, so data frames keep their column
#' types exactly.
#'
#' @param path Character path of the project file.
#' @param key Character, name of the object.
#' @param value Any R object.
#'
#' @return `.taxo_project_put()` and `.taxo_project_drop()`: `path`,
#'   invisibly. `.taxo_project_get()`: the object, or `NULL` when absent.
#' @keywords internal
.taxo_project_put <- function(path, key, value) {
  blob <- memCompress(serialize(value, NULL), type = "gzip")
  now <- .taxo_now()
  .taxo_project_with(path, function(con) {
    DBI::dbWithTransaction(con, {
      DBI::dbExecute(
        con,
        "INSERT INTO objects (key, value, updated_at) VALUES (?, ?, ?)
           ON CONFLICT(key) DO UPDATE SET value = excluded.value,
                                          updated_at = excluded.updated_at",
        params = list(key, list(blob), now)
      )
      DBI::dbExecute(
        con,
        "INSERT INTO meta (key, value) VALUES ('updated_at', ?)
           ON CONFLICT(key) DO UPDATE SET value = excluded.value",
        params = list(now)
      )
    })
  })
  invisible(path)
}

#' @rdname dot-taxo_project_put
#' @keywords internal
.taxo_project_get <- function(path, key) {
  res <- .taxo_project_with(path, function(con) {
    DBI::dbGetQuery(con, "SELECT value FROM objects WHERE key = ?",
                    params = list(key))
  })
  if (nrow(res) == 0) return(NULL)
  unserialize(memDecompress(res$value[[1]], type = "gzip"))
}

#' @rdname dot-taxo_project_put
#' @keywords internal
.taxo_project_drop <- function(path, key) {
  .taxo_project_with(path, function(con) {
    DBI::dbExecute(con, "DELETE FROM objects WHERE key = ?", params = list(key))
  })
  invisible(path)
}

#' File name for a new project
#'
#' @param dir Character, folder the project goes in.
#' @param name Character, project name; reduced to characters that are safe
#'   in a file name on every system.
#'
#' @return Character path in `dir` that does not exist yet: `name.cafritaxo`,
#'   or `name-2.cafritaxo` and so on when it does.
#' @keywords internal
.taxo_project_path <- function(dir, name) {
  stem <- gsub("[^A-Za-z0-9._-]+", "_", iconv(name, to = "ASCII//TRANSLIT", sub = "_"))
  stem <- gsub("^[._]+|[._]+$", "", stem)
  if (is.na(stem) || !nzchar(stem)) stem <- "project"
  stem <- substr(stem, 1, 80)

  path <- file.path(dir, paste0(stem, ".", .taxo_project_ext))
  i <- 2L
  while (file.exists(path)) {
    path <- file.path(dir, paste0(stem, "-", i, ".", .taxo_project_ext))
    i <- i + 1L
  }
  path
}

#' Default name of a new project
#'
#' @param source Character, file the names came from, or `NULL`.
#' @param date Date, default today.
#'
#' @return The file name without its extension, followed by the date.
#' @keywords internal
.taxo_project_default_name <- function(source, date = Sys.Date()) {
  stem <- if (is.null(source) || is.na(source) || !nzchar(source)) {
    "names"
  } else {
    tools::file_path_sans_ext(basename(source))
  }
  paste0(stem, "_", format(date, "%Y-%m-%d"))
}

#' Projects in a folder
#'
#' @param dir Character, folder to look in.
#'
#' @return A data.frame, most recently updated first, with `path`, `name`,
#'   `source`, `updated_at`, `step`, `n_names`, `n_unmatched` and
#'   `n_reviewed`. Files that are not projects are left out.
#' @keywords internal
.taxo_list_projects <- function(dir) {
  empty <- data.frame(
    path = character(0), name = character(0), source = character(0),
    updated_at = character(0), step = integer(0), n_names = integer(0),
    n_unmatched = integer(0), n_reviewed = integer(0),
    stringsAsFactors = FALSE
  )
  if (is.null(dir) || !dir.exists(dir)) return(empty)

  files <- list.files(dir, pattern = paste0("\\.", .taxo_project_ext, "$"),
                      full.names = TRUE)
  rows <- lapply(files, function(f) {
    meta <- tryCatch(.taxo_project_meta(f), error = function(e) NULL)
    if (is.null(meta) || !identical(meta$format, .taxo_project_format)) return(NULL)
    num <- function(x) suppressWarnings(as.integer(x %||% NA))
    data.frame(
      path = f,
      name = meta$name %||% tools::file_path_sans_ext(basename(f)),
      source = meta$source %||% NA_character_,
      updated_at = meta$updated_at %||% NA_character_,
      step = num(meta$step),
      n_names = num(meta$n_names),
      n_unmatched = num(meta$n_unmatched),
      n_reviewed = num(meta$n_reviewed),
      stringsAsFactors = FALSE
    )
  })
  rows <- rows[!vapply(rows, is.null, logical(1))]
  if (length(rows) == 0) return(empty)

  out <- do.call(rbind, rows)
  out <- out[order(out$updated_at, decreasing = TRUE, na.last = TRUE), , drop = FALSE]
  rownames(out) <- NULL
  out
}

#' Everything needed to reopen a project
#'
#' @param path Character path of the project file.
#'
#' @return A list: `meta` (named list), `input_data`, `source_name`,
#'   `settings`, `match_results`, `review_decisions` and `checkpoint` (raw
#'   bytes of the matching checkpoint, or `NULL`). Absent objects are `NULL`.
#' @keywords internal
.taxo_project_read <- function(path) {
  meta <- .taxo_project_meta(path)
  list(
    meta = meta,
    input_data = .taxo_project_get(path, "input_data"),
    source_name = meta$source %||% NA_character_,
    settings = .taxo_project_get(path, "settings"),
    match_results = .taxo_project_get(path, "match_results"),
    review_decisions = .taxo_project_get(path, "review_decisions"),
    checkpoint = .taxo_project_get(path, "checkpoint")
  )
}
