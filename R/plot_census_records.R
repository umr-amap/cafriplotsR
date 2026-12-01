# Census records of plots: one per plot and census number
#
# A census is a row of data_liste_sub_plots (type "census", number in
# typevalue). It can be written by the plot import (a `census` column), by the
# step that follows it, and by the feature wizard. Two rows for one census
# split the measurements of a campaign between them, so these helpers let each
# writer see, and complete, what another one wrote.


#' Date parts of each plot, under the names the plot features use
#'
#' @param data Data frame of plots with any of `date_y`, `date_m`, `date_d`.
#' @return Data frame with integer `year`, `month`, `day`, one row per plot.
#' @keywords internal
.plot_date_parts <- function(data) {
  part <- function(col) {
    if (!col %in% names(data)) return(rep(NA_integer_, nrow(data)))
    suppressWarnings(as.integer(as.character(data[[col]])))
  }
  data.frame(year = part("date_y"), month = part("date_m"), day = part("date_d"))
}


#' Date of the census of each plot
#'
#' @param plots Data frame with `id_liste_plots` and `plot_name`.
#' @param plot_dates Data frame with `id_liste_plots` and `date_y`, `date_m`,
#'   `date_d`, as stored in `data_liste_plots`.
#' @param census Census number.
#' @param year,month,day Date entered by the user.
#' @param use_plot_dates If TRUE, a plot whose year is known keeps its own
#'   date, whole, and the entered date only serves the others. A month is never
#'   borrowed from another plot.
#' @return Data frame with `plot_name`, `id_liste_plots`, `census`, `year`,
#'   `month`, `day`.
#' @keywords internal
.resolve_census_dates <- function(plots, plot_dates, census, year,
                                  month = NA, day = NA,
                                  use_plot_dates = TRUE) {
  as_part <- function(x) {
    if (length(x) == 0 || is.na(x[1])) NA_integer_ else as.integer(x[1])
  }
  n <- nrow(plots)
  out <- data.frame(
    plot_name      = plots$plot_name,
    id_liste_plots = as.integer(plots$id_liste_plots),
    census         = rep(as_part(census), n),
    year           = rep(as_part(year), n),
    month          = rep(as_part(month), n),
    day            = rep(as_part(day), n),
    stringsAsFactors = FALSE
  )

  if (isTRUE(use_plot_dates) && !is.null(plot_dates) && nrow(plot_dates) > 0) {
    own <- .plot_date_parts(plot_dates)[
      match(out$id_liste_plots, as.integer(plot_dates$id_liste_plots)), ,
      drop = FALSE]
    has_own <- !is.na(own$year)
    out[has_own, c("year", "month", "day")] <- own[has_own, ]
  }
  out
}


#' Record a census for each plot, completing the ones already there
#'
#' A plot that has no record of the census gets one. A plot that has one keeps
#' it, with its date set when it differs. People missing from the census are
#' added, whatever their number per role. Everything is one transaction.
#'
#' Meant for plots that were just imported: the date given wins over the one
#' recorded.
#'
#' @param censuses Output of `.resolve_census_dates()`.
#' @param people Data frame with `id_table_liste_plots`, `id_type_sub_plot` and
#'   `typevalue` (id of the person), or NULL.
#' @param con Database connection or pool.
#' @return List with `n_created`, `n_updated`, `n_unchanged` and `n_people`.
#' @keywords internal
.save_plot_censuses <- function(censuses, people = NULL, con) {

  if (anyNA(censuses$census)) {
    stop("A census number is required.", call. = FALSE)
  }
  if (anyNA(censuses$year)) {
    stop("A census year is required for: ",
         paste(censuses$plot_name[is.na(censuses$year)], collapse = ", "),
         call. = FALSE)
  }

  if (inherits(con, "Pool")) {
    pool_con <- con
    con <- pool::poolCheckout(pool_con)
    on.exit(pool::poolReturn(con), add = TRUE)
  }

  DBI::dbWithTransaction(con, {

    number   <- censuses$census[1]
    existing <- .fetch_census_subplots(censuses$id_liste_plots, con)
    existing <- existing[!is.na(existing$census_num) &
                           as.numeric(existing$census_num) == number, ,
                         drop = FALSE]

    twice <- unique(existing$id_table_liste_plots[
      duplicated(existing$id_table_liste_plots)])
    if (length(twice) > 0) {
      stop(sprintf(
        "Census %s is recorded more than once for: %s. Delete the extra record first (safe_delete_plot_features()).",
        number,
        paste(censuses$plot_name[censuses$id_liste_plots %in% twice],
              collapse = ", ")
      ), call. = FALSE)
    }

    at <- match(censuses$id_liste_plots, existing$id_table_liste_plots)
    censuses$id_sub_plots <- existing$id_sub_plots[at]

    # -- Records already there: set the date when it differs
    part_differs <- function(col) {
      old <- suppressWarnings(as.integer(existing[[col]][at]))
      new <- censuses[[col]]
      is.na(old) != is.na(new) | (!is.na(old) & !is.na(new) & old != new)
    }
    found  <- !is.na(at)
    differ <- found &
      (part_differs("year") | part_differs("month") | part_differs("day"))

    today <- as.integer(format(Sys.Date(), c("%d", "%m", "%Y")))
    sql_int <- function(x) if (is.na(x)) "NULL" else as.character(as.integer(x))
    for (i in which(differ)) {
      n <- DBI::dbExecute(con, sprintf(
        "UPDATE data_liste_sub_plots
            SET year = %s, month = %s, day = %s,
                date_modif_d = %d, date_modif_m = %d, date_modif_y = %d
          WHERE id_sub_plots = %s",
        sql_int(censuses$year[i]), sql_int(censuses$month[i]),
        sql_int(censuses$day[i]), today[1], today[2], today[3],
        sql_int(censuses$id_sub_plots[i])
      ))
      # Row-level security refuses an update by finding no row
      if (n != 1) {
        stop("This account could not update the census of ",
             censuses$plot_name[i], ".", call. = FALSE)
      }
    }

    # -- Plots without a record: one insert per distinct date
    todo <- which(!found)
    date_key <- paste(censuses$year, censuses$month, censuses$day)
    for (idx in split(todo, date_key[todo])) {
      new <- .create_census_subplots(
        plot_ids = censuses$id_liste_plots[idx], census_number = number,
        year = censuses$year[idx[1]], month = censuses$month[idx[1]],
        day = censuses$day[idx[1]], con = con
      )
      censuses$id_sub_plots[idx] <- new$id_sub_plots[
        match(censuses$id_liste_plots[idx], new$id_table_liste_plots)]
    }

    n_people <- .add_census_people(censuses, people, con)

    list(
      n_created   = length(todo),
      n_updated   = sum(differ),
      n_unchanged = sum(found & !differ),
      n_people    = n_people
    )
  })
}


#' Add to each census the people of its plot that it does not have yet
#'
#' @param censuses Data frame with `id_liste_plots` and `id_sub_plots`.
#' @inheritParams .save_plot_censuses
#' @return Number of people records added.
#' @keywords internal
.add_census_people <- function(censuses, people, con) {

  if (is.null(people) || nrow(people) == 0) return(0L)

  records <- data.frame(
    typevalue        = as.numeric(people$typevalue),
    id_sub_plots     = as.integer(censuses$id_sub_plots[
      match(people$id_table_liste_plots, censuses$id_liste_plots)]),
    id_type_sub_plot = as.integer(people$id_type_sub_plot)
  )
  records <- unique(records[stats::complete.cases(records), , drop = FALSE])
  if (nrow(records) == 0) return(0L)

  known <- DBI::dbGetQuery(con, glue::glue_sql(
    "SELECT id_sub_plots, id_type_sub_plot, typevalue
       FROM data_subplot_feat
      WHERE id_sub_plots IN ({ids*})",
    ids = unique(records$id_sub_plots), .con = con
  ))
  key <- function(d) {
    paste(as.numeric(d$id_sub_plots), as.numeric(d$id_type_sub_plot),
          as.numeric(d$typevalue))
  }
  records <- records[!key(records) %in% key(known), , drop = FALSE]
  if (nrow(records) == 0) return(0L)

  records$date_modif_d <- as.integer(format(Sys.Date(), "%d"))
  records$date_modif_m <- as.integer(format(Sys.Date(), "%m"))
  records$date_modif_y <- as.integer(format(Sys.Date(), "%Y"))
  .db_append_table(con, "data_subplot_feat", records)
  nrow(records)
}


#' Census numbers about to be recorded twice, and censuses without a year
#'
#' @param data Rows about to be imported, with `id_liste_plots`, `census` and
#'   possibly `year`.
#' @param existing Census records of these plots, from
#'   `.fetch_census_subplots()`.
#' @return List of row indices: `exists` (already in the database), `repeated`
#'   (repeats an earlier row of the file) and `no_year`.
#' @keywords internal
.check_new_censuses <- function(data, existing) {

  number <- suppressWarnings(as.numeric(as.character(data$census)))
  usable <- !is.na(number) & !is.na(data$id_liste_plots)
  key    <- paste(data$id_liste_plots, number)
  known  <- paste(existing$id_table_liste_plots,
                  as.numeric(existing$census_num))
  no_year <- if ("year" %in% names(data)) {
    is.na(suppressWarnings(as.integer(as.character(data$year))))
  } else {
    rep(TRUE, nrow(data))
  }

  list(
    exists   = which(usable & key %in% known),
    repeated = which(usable & duplicated(ifelse(usable, key, seq_along(key)))),
    no_year  = which(usable & no_year)
  )
}


#' Number, first and last census of each plot
#'
#' Counts census numbers, not records: a census recorded twice is one census.
#' Its date is then that of a dated record, so that an undated duplicate does
#' not hide it. Plots with duplicates are named in a warning.
#'
#' @param census_features Census records with `id_table_liste_plots`,
#'   `plot_name`, `typevalue`, `year`, `month`, `day`.
#' @return Data frame with `id_table_liste_plots`, `n_census`, `first_census`
#'   and `last_census`.
#' @keywords internal
.summarise_plot_censuses <- function(census_features) {

  d <- census_features[!is.na(census_features$typevalue), , drop = FALSE]

  duplicated_census <- duplicated(d[, c("id_table_liste_plots", "typevalue")])
  if (any(duplicated_census)) {
    plots <- unique(d$plot_name[duplicated_census])
    shown <- paste(utils::head(plots, 10), collapse = ", ")
    if (length(plots) > 10) shown <- paste0(shown, ", ...")
    cli::cli_alert_warning(
      "{length(plots)} plot{?s} with a census recorded more than once: {shown}"
    )
  }

  date_parts <- function(year, month, day) {
    dplyr::case_when(
      is.na(year)  ~ NA_character_,
      is.na(month) ~ as.character(year),
      is.na(day)   ~ paste(year, sprintf("%02d", as.integer(month)), sep = "-"),
      TRUE ~ paste(year, sprintf("%02d", as.integer(month)),
                   sprintf("%02d", as.integer(day)), sep = "-")
    )
  }

  d %>%
    dplyr::mutate(
      census_date = date_parts(.data$year, .data$month, .data$day)
    ) %>%
    # NA sorts last, so the first record of a census is a dated one
    dplyr::arrange(.data$id_table_liste_plots, .data$typevalue,
                   .data$year, .data$month, .data$day) %>%
    dplyr::distinct(.data$id_table_liste_plots, .data$typevalue,
                    .keep_all = TRUE) %>%
    dplyr::group_by(.data$id_table_liste_plots) %>%
    dplyr::summarise(
      n_census     = dplyr::n(),
      first_census = dplyr::first(.data$census_date),
      last_census  = dplyr::last(.data$census_date),
      .groups = "drop"
    )
}
