#' @title Generate classical herbarium labels (6 per A4 page)
#'
#' @description
#' Produce a print-ready, multi-page PDF of classical herbarium labels, to be
#' cut out and glued on mounted herbarium sheets. By default the A4 page is
#' divided into a 2 x 3 grid of 105 mm x 99 mm cells (6 labels per page).
#'
#' Each label shows, from top to bottom:
#' \itemize{
#'   \item a \strong{header}, identical on every label: an optional title,
#'     an optional subtitle and up to two logos (left and right);
#'   \item the country (left) and the family (right), in bold capitals;
#'   \item the scientific name in bold italic, rank abbreviations
#'     (\code{subsp.}, \code{var.}, \code{cf.} ...) in upright type, followed
#'     by the determination: the determiner on the left
#'     (\code{"Det.: G. Dauby"}) and the determination date on the right
#'     (\code{"Det. date: may 2025"}), or on a line of its own when both do
#'     not fit side by side;
#'   \item the locality paragraph: locality, plot name and decimal
#'     coordinates (\code{"Dja. Plot dja012. 3.3712° N, 12.7321° E."});
#'   \item a habitat paragraph and a notes paragraph (the specimen
#'     description), word-wrapped;
#'   \item the collector and number (bold, left), the collection date
#'     (right) and the additional collectors, anchored at the bottom;
#'   \item a \strong{footer}, built from \code{footer_cols},
#'     \code{footer_text} and \code{footer_note}, in that order.
#' }
#' Paragraphs that do not fit are drawn in a smaller font (down to 6 pt) and
#' cropped as a last resort, so text never spills onto a neighbouring label.
#'
#' Like \code{\link{generate_specimen_labels}()}, the function relies only on
#' the base \pkg{grid} and \pkg{grDevices} packages. Logos need \pkg{png}
#' (for \code{.png} files) or \pkg{jpeg} (for \code{.jpg} / \code{.jpeg}).
#'
#' @param data A data.frame (or tibble) with one row per label, e.g. the
#'   output of \code{\link{query_specimens}()} enriched with plot
#'   information.
#' @param output_file Character. Path to the PDF file to create.
#' @param header_title Character or \code{NULL}. Bold title printed at the
#'   top of every label (upper-cased), e.g. \code{"Herbarium of Cameroon"}.
#' @param header_subtitle Character or \code{NULL}. Italic line printed below
#'   the title.
#' @param logo_left,logo_right Character or \code{NULL}. Paths to logo
#'   images (\code{.png}, \code{.jpg} or \code{.jpeg}) drawn on either side
#'   of the title. When \code{header_title}, \code{header_subtitle} and both
#'   logos are \code{NULL}, no header is drawn.
#' @param footer_cols Named character vector or \code{NULL}. Columns of
#'   \code{data} printed on the footer line, each preceded by its name, e.g.
#'   \code{c("Data:" = "data_provider", "Dupl.:" = "herbier_liste")}
#'   (default). Empty values are skipped on a per-label basis; an unnamed
#'   element is printed without prefix.
#' @param footer_text Character or \code{NULL}. Static text printed below
#'   the \code{footer_cols} line, identical on every label (e.g. a project or
#'   funding acknowledgement).
#' @param footer_note Character or \code{NULL}. A second static footnote,
#'   printed in italics on the very last line of every label, below
#'   \code{footer_text}, e.g. \code{"Send new identifications to
#'   curator@@example.org"}.
#' @param collector_col,number_col,suffix_col,add_col_col Character. Columns
#'   holding the collector, the collection number, its suffix (e.g.
#'   \code{"A"}, appended to the number) and the additional collectors
#'   (printed as \code{"with ..."}).
#' @param family_col,name_col Character. Columns holding the family and the
#'   full scientific name.
#' @param country_col,locality_col,plot_col,lat_col,lon_col Character.
#'   Columns holding the country, the locality, the plot name and the decimal
#'   latitude / longitude.
#' @param habitat_col,description_col Character. Columns printed as the
#'   \code{"Habitat:"} and \code{"Notes:"} paragraphs.
#' @param date_cols,det_cols Named character vectors giving the day / month /
#'   year columns of the collection date, and the determiner (\code{by}) and
#'   day / month / year columns of the determination. Defaults match
#'   \code{\link{query_specimens}()}.
#' @param page_width,page_height Numeric. Page size in millimetres (default
#'   A4: 210 x 297).
#' @param n_cols,n_rows Integer. Labels per row and per column (default
#'   2 x 3). Each cell is \code{page_width / n_cols} wide and
#'   \code{page_height / n_rows} high.
#' @param margin Numeric. Inner margin of each label, in millimetres
#'   (default 4).
#' @param family Character. Font family (default \code{"Calibri"}; see
#'   \code{\link{generate_specimen_labels}()} for device notes).
#' @param base_size Numeric. Body font size in points (default 9); the other
#'   sizes are derived from it.
#' @param draw_guides Logical. Draw dashed cutting lines around each label
#'   (default \code{TRUE}).
#' @param device Character. \code{"cairo_pdf"} (default) or \code{"pdf"}.
#'
#' @details
#' Any column that is absent from \code{data} is printed blank, so the
#' function accepts partial data. Missing values and stray \code{"NA"}
#' tokens are cleaned as in \code{\link{generate_specimen_labels}()}.
#' Coordinates are printed only when both latitude and longitude are
#' available.
#'
#' Labels are filled left-to-right then top-to-bottom; the last page is
#' padded with blank cells.
#'
#' @return (Invisibly) the path to the created PDF file.
#'
#' @examples
#' df <- data.frame(
#'   colnam = "IRD plot", colnbr = c(4353, 4357), suffix = NA,
#'   add_col = c("J. Ngansop", NA),
#'   tax_fam = c("Fabaceae", "Sapotaceae"),
#'   tax_name = c("Amphimas pterocarpoides",
#'                "Synsepalum longecuneatum subsp. longecuneatum"),
#'   country = "Cameroon",
#'   locality = c("Dja Faunal Reserve", "Ngovayang massif"),
#'   plot_name = c("dja012", "ngov003"),
#'   ddlat = c(3.3712, 3.2601), ddlon = c(12.7321, 10.5512),
#'   forest_description = c("Old-growth semi-deciduous forest", NA),
#'   description = c("Tree of 34.2 cm of diameter measured at 1.3 m.", NA),
#'   data_provider = c("DYCOFAC", "LaBosystE"),
#'   cold = c(12, 20), colm = c(3, 2), coly = c(2024, 2025),
#'   detby = c("G. Dauby", NA), detm = c(5, NA), dety = c(2025, NA)
#' )
#' out <- tempfile(fileext = ".pdf")
#' generate_herbarium_labels(df, out,
#'                           header_title = "Herbarium of Cameroon",
#'                           footer_cols = c("Data:" = "data_provider"))
#'
#' @export
generate_herbarium_labels <- function(
    data,
    output_file,
    header_title = NULL,
    header_subtitle = NULL,
    logo_left = NULL,
    logo_right = NULL,
    footer_cols = c("Data:" = "data_provider", "Dupl.:" = "herbier_liste"),
    footer_text = NULL,
    footer_note = NULL,
    collector_col = "colnam",
    number_col = "colnbr",
    suffix_col = "suffix",
    add_col_col = "add_col",
    family_col = "tax_fam",
    name_col = "tax_name",
    country_col = "country",
    locality_col = "locality",
    plot_col = "plot_name",
    lat_col = "ddlat",
    lon_col = "ddlon",
    habitat_col = "forest_description",
    description_col = "description",
    date_cols = c(day = "cold", month = "colm", year = "coly"),
    det_cols = c(by = "detby", day = "detd", month = "detm", year = "dety"),
    page_width = 210,
    page_height = 297,
    n_cols = 2L,
    n_rows = 3L,
    margin = 4,
    family = "Calibri",
    base_size = 9,
    draw_guides = TRUE,
    device = c("cairo_pdf", "pdf")) {

  device <- match.arg(device)

  if (!is.data.frame(data)) {
    stop("`data` must be a data.frame.", call. = FALSE)
  }
  if (missing(output_file) || !is.character(output_file) ||
      length(output_file) != 1L) {
    stop("`output_file` must be a single file path.", call. = FALSE)
  }
  if (dir.exists(output_file)) {
    stop("`output_file` must be a path to a file, not a directory: ",
         output_file, call. = FALSE)
  }
  if (!dir.exists(dirname(output_file))) {
    stop("Output directory does not exist: ", dirname(output_file),
         call. = FALSE)
  }
  n <- nrow(data)
  if (n == 0L) {
    stop("`data` has no rows.", call. = FALSE)
  }
  check_text <- function(x, arg) {
    if (!is.null(x) && !(is.character(x) && length(x) == 1L)) {
      stop("`", arg, "` must be NULL or a single character string.",
           call. = FALSE)
    }
  }
  check_text(header_title, "header_title")
  check_text(header_subtitle, "header_subtitle")
  check_text(footer_text, "footer_text")
  check_text(footer_note, "footer_note")
  if (!is.null(footer_cols) && !is.character(footer_cols)) {
    stop("`footer_cols` must be NULL or a (named) character vector.",
         call. = FALSE)
  }

  ## --- columns ---
  get_col <- function(col) {
    if (is.null(col) || length(col) != 1L || is.na(col) ||
        !col %in% names(data)) {
      return(rep("", n))
    }
    .clean_label_text(data[[col]])
  }
  raw_col <- function(col) {
    if (is.null(col) || length(col) != 1L || is.na(col) ||
        !col %in% names(data)) {
      return(rep(NA, n))
    }
    data[[col]]
  }

  collector <- get_col(collector_col)
  number    <- paste0(get_col(number_col), get_col(suffix_col))
  add_col   <- get_col(add_col_col)
  fam       <- toupper(get_col(family_col))
  sci_name  <- get_col(name_col)
  country   <- toupper(get_col(country_col))
  habitat   <- get_col(habitat_col)
  descr     <- get_col(description_col)

  col_date <- .format_label_date(raw_col(unname(date_cols["day"])),
                                 raw_col(unname(date_cols["month"])),
                                 raw_col(unname(date_cols["year"])))
  det_date <- .format_label_date(raw_col(unname(det_cols["day"])),
                                 raw_col(unname(det_cols["month"])),
                                 raw_col(unname(det_cols["year"])))
  det_by <- get_col(unname(det_cols["by"]))

  loc_par <- .herbarium_locality(
    locality = get_col(locality_col),
    plot     = get_col(plot_col),
    lat      = suppressWarnings(as.numeric(raw_col(lat_col))),
    lon      = suppressWarnings(as.numeric(raw_col(lon_col)))
  )

  footer_line <- rep("", n)
  if (length(footer_cols)) {
    prefixes <- names(footer_cols)
    if (is.null(prefixes)) prefixes <- rep("", length(footer_cols))
    parts <- lapply(seq_along(footer_cols), function(k) {
      v <- get_col(unname(footer_cols[k]))
      out <- trimws(paste(prefixes[k], v))
      out[!nzchar(v)] <- ""
      out
    })
    footer_line <- apply(do.call(cbind, parts), 1L, function(p) {
      paste(p[nzchar(p)], collapse = "   ·   ")
    })
  }
  footer_text <- if (is.null(footer_text)) "" else footer_text
  footer_note <- if (is.null(footer_note)) "" else footer_note

  logos <- list(left = .read_label_logo(logo_left),
                right = .read_label_logo(logo_right))
  has_header <- !is.null(header_title) || !is.null(header_subtitle) ||
    !is.null(logos$left) || !is.null(logos$right)

  ## --- geometry & text helpers ---
  cell_w  <- page_width / n_cols
  cell_h  <- page_height / n_rows
  x0      <- margin
  x1      <- cell_w - margin
  inner_w <- x1 - x0
  pt2mm   <- 25.4 / 72

  gp <- function(fs, face = 1L, colr = "black") {
    grid::gpar(fontsize = fs, fontface = face, fontfamily = family,
               col = colr)
  }
  text_w <- function(txt, fs, face) {
    grid::convertWidth(grid::grobWidth(grid::textGrob(txt, gp = gp(fs, face))),
                       "mm", valueOnly = TRUE)
  }
  shrink <- function(txt, fs, face, width, min_fs = 6) {
    while (fs > min_fs && text_w(txt, fs, face) > width) fs <- fs - 0.5
    fs
  }
  ## greedy word wrap; the first line may be narrower (bold lead-in)
  wrap <- function(txt, fs, first_w, width) {
    words <- strsplit(txt, " ", fixed = TRUE)[[1]]
    out <- character(0)
    cur <- ""
    for (w in words) {
      avail <- if (length(out) == 0L) first_w else width
      cand <- if (nzchar(cur)) paste(cur, w) else w
      if (!nzchar(cur) || text_w(cand, fs, 1L) <= avail) {
        cur <- cand
      } else {
        out <- c(out, cur)
        cur <- w
      }
    }
    c(out, cur)
  }
  txt_at <- function(label, x, y, just = "left", fs = base_size, face = 1L,
                     colr = "black") {
    grid::grid.text(label, x = grid::unit(x, "mm"), y = grid::unit(y, "mm"),
                    just = just, gp = gp(fs, face, colr))
  }
  hrule <- function(y, lwd = 0.8, colr = "black") {
    grid::grid.lines(grid::unit(c(x0, x1), "mm"), grid::unit(c(y, y), "mm"),
                     gp = grid::gpar(lwd = lwd, col = colr))
  }

  ## --- one label in cell (col, row), 0-based, top-left origin ---
  draw_label <- function(i, col, row) {
    grid::pushViewport(grid::viewport(
      x = grid::unit(col * cell_w, "mm"),
      y = grid::unit(page_height - row * cell_h, "mm"),
      width = grid::unit(cell_w, "mm"), height = grid::unit(cell_h, "mm"),
      just = c("left", "top"), clip = "on"))
    on.exit(grid::popViewport(), add = TRUE)

    if (draw_guides) {
      grid::grid.rect(gp = grid::gpar(col = "grey75", fill = NA, lwd = 0.4,
                                      lty = "dashed"))
    }
    y <- cell_h - margin   # top cursor, moving down

    ## ---- header ----
    if (has_header) {
      logo_h <- 11
      ## logo sizes first: they set the width left to the title
      logo_dim <- lapply(logos, function(img) {
        if (is.null(img)) return(NULL)
        lw <- min(logo_h * dim(img)[2] / dim(img)[1], inner_w * 0.22)
        c(w = lw, h = lw * dim(img)[1] / dim(img)[2])
      })
      used <- vapply(logo_dim, function(d) if (is.null(d)) 0 else d[["w"]] + 2,
                     numeric(1))
      tx0 <- x0 + used[["left"]]
      tx1 <- x1 - used[["right"]]
      xc  <- (tx0 + tx1) / 2
      tw  <- tx1 - tx0

      ## header text lines: the title stays on one line when it fits at its
      ## full size, otherwise it is split in two balanced lines, which keeps
      ## a long name (e.g. a laboratory) far more legible than shrinking it
      hdr <- list()
      if (!is.null(header_title)) {
        ttl <- toupper(header_title)
        fs_t <- base_size + 2
        ttl_lines <- if (text_w(ttl, fs_t, 2L) <= tw) ttl else
          .split_balanced(ttl, function(s) text_w(s, fs_t, 2L))
        widest <- ttl_lines[which.max(vapply(ttl_lines, text_w, numeric(1),
                                             fs = fs_t, face = 2L))]
        fs_t <- shrink(widest, fs_t, 2L, tw)
        for (l in ttl_lines) hdr[[length(hdr) + 1L]] <- list(l, fs_t, 2L)
      }
      if (!is.null(header_subtitle)) {
        hdr[[length(hdr) + 1L]] <- list(
          header_subtitle, shrink(header_subtitle, base_size - 1, 3L, tw), 3L)
      }
      hdr_lh <- vapply(hdr, function(h) h[[2]] * pt2mm * 1.25, numeric(1))
      hdr_h  <- max(logo_h, sum(hdr_lh) + 1)

      for (side in c("left", "right")) {
        d <- logo_dim[[side]]
        if (is.null(d)) next
        grid::grid.raster(
          logos[[side]],
          x = grid::unit(if (side == "left") x0 else x1, "mm"),
          y = grid::unit(y - (hdr_h - d[["h"]]) / 2, "mm"),
          width = grid::unit(d[["w"]], "mm"),
          height = grid::unit(d[["h"]], "mm"),
          just = c(side, "top"))
      }
      ## text block centred vertically in the header band
      yt <- y - (hdr_h - sum(hdr_lh)) / 2
      for (k in seq_along(hdr)) {
        txt_at(hdr[[k]][[1]], xc, yt - hdr_lh[k] / 2, "centre",
               hdr[[k]][[2]], hdr[[k]][[3]])
        yt <- yt - hdr_lh[k]
      }
      y <- y - hdr_h - 1.5
      hrule(y)
      y <- y - 1
    }

    ## ---- country / family ----
    fs_cf <- base_size + 1
    y <- y - fs_cf * pt2mm * 0.9
    txt_at(country[i], x0, y, "left", fs_cf, 2L)
    txt_at(fam[i], x1, y, "right", fs_cf, 2L)

    ## ---- scientific name + determination ----
    segs <- .split_taxon_name(sci_name[i])
    seg_face <- ifelse(segs$italic, 4L, 2L)   # bold italic / bold
    ## a trailing space on every word but the last keeps the spacing
    seg_txt <- segs$text
    if (length(seg_txt) > 1L) {
      seg_txt[-length(seg_txt)] <- paste0(seg_txt[-length(seg_txt)], " ")
    }
    name_w <- function(fs) {
      sum(vapply(seq_along(seg_txt), function(k) {
        text_w(seg_txt[k], fs, seg_face[k])
      }, numeric(1)))
    }
    fs_name <- base_size + 4
    while (fs_name > 7 && length(seg_txt) > 0L && name_w(fs_name) > inner_w) {
      fs_name <- fs_name - 0.5
    }
    y <- y - fs_name * pt2mm * 1.5
    xx <- x0
    for (k in seq_along(seg_txt)) {
      txt_at(seg_txt[k], xx, y, "left", fs_name, seg_face[k])
      xx <- xx + text_w(seg_txt[k], fs_name, seg_face[k])
    }
    ## determiner on the left ("Det.: G. Dauby"), determination date on the
    ## right ("Det. date: may 2025"); the date drops to its own line when
    ## both do not fit side by side
    det_parts <- list(
      c(lead = "Det.: ", val = det_by[i]),
      c(lead = "Det. date: ", val = det_date[i])
    )
    det_parts <- Filter(function(p) nzchar(p[["val"]]), det_parts)
    if (length(det_parts)) {
      fs_det <- base_size - 1
      part_w <- vapply(det_parts, function(p) {
        text_w(p[["lead"]], fs_det, 2L) + text_w(p[["val"]], fs_det, 1L)
      }, numeric(1))
      det_x0 <- x0 + 3
      same_line <- sum(part_w) + 4 <= x1 - det_x0
      for (k in seq_along(det_parts)) {
        p <- det_parts[[k]]
        if (k == 1L || !same_line) y <- y - base_size * pt2mm * 1.35
        lead_w <- text_w(p[["lead"]], fs_det, 2L)
        ## right-align the date only when it shares the determiner's line
        x_lead <- if (k == 2L && same_line) x1 - part_w[k] else det_x0
        txt_at(p[["lead"]], x_lead, y, "left", fs_det, 2L)
        txt_at(p[["val"]], x_lead + lead_w, y, "left",
               shrink(p[["val"]], fs_det, 1L, x1 - x_lead - lead_w))
      }
    }
    y <- y - 2

    ## ---- bottom block, built upwards ----
    yb <- margin
    small <- base_size - 2
    ## bottom to top: footer_note (italic), footer_text, footer_cols line
    foot <- c(footer_note, footer_text, footer_line[i])
    foot_face <- c(3L, 1L, 1L)
    for (k in seq_along(foot)) {
      ft <- foot[k]
      if (!nzchar(ft)) next
      fs_ft <- shrink(ft, small, foot_face[k], inner_w, min_fs = 5)
      yb <- yb + fs_ft * pt2mm * 0.5
      txt_at(ft, cell_w / 2, yb, "centre", fs_ft, foot_face[k], "grey30")
      yb <- yb + fs_ft * pt2mm * 0.5 + 0.8
    }
    if (any(nzchar(foot))) {
      yb <- yb + 0.2
      hrule(yb, lwd = 0.4, colr = "grey50")
      yb <- yb + 1.2
    }
    if (nzchar(add_col[i])) {
      with_txt <- paste("with", add_col[i])
      fs_w <- shrink(with_txt, base_size - 1, 1L, inner_w)
      yb <- yb + fs_w * pt2mm * 0.5
      txt_at(with_txt, x0, yb, "left", fs_w)
      yb <- yb + fs_w * pt2mm * 0.5 + 0.8
    }
    coll_txt <- trimws(paste(collector[i], number[i]))
    fs_c <- base_size + 1
    yb <- yb + fs_c * pt2mm * 0.5
    txt_at(coll_txt, x0, yb, "left", fs_c, 2L)
    txt_at(col_date[i], x1, yb, "right", fs_c, 1L)
    yb <- yb + fs_c * pt2mm * 0.5 + 1.5

    ## ---- body paragraphs between y (top) and yb (bottom) ----
    blocks <- list(
      list(lead = "",          txt = loc_par[i]),
      list(lead = "Habitat: ", txt = habitat[i]),
      list(lead = "Notes: ",   txt = descr[i])
    )
    blocks <- Filter(function(b) nzchar(b$txt), blocks)
    if (!length(blocks)) return(invisible())
    para_gap <- 1.2
    s <- base_size
    repeat {
      lh <- s * pt2mm * 1.2
      wrapped <- lapply(blocks, function(b) {
        lead_w <- if (nzchar(b$lead)) text_w(b$lead, s, 2L) else 0
        wrap(b$txt, s, inner_w - lead_w, inner_w)
      })
      need <- sum(lengths(wrapped)) * lh + para_gap * (length(blocks) - 1L)
      if (need <= y - yb || s <= 6) break
      s <- s - 0.5
    }
    yy <- y
    for (b in seq_along(blocks)) {
      lead <- blocks[[b]]$lead
      for (k in seq_along(wrapped[[b]])) {
        yy <- yy - lh
        if (yy < yb) return(invisible())   # last resort: crop
        x_txt <- x0
        if (k == 1L && nzchar(lead)) {
          grid::grid.text(lead, x = grid::unit(x0, "mm"),
                          y = grid::unit(yy, "mm"),
                          just = c("left", "bottom"), gp = gp(s, 2L))
          x_txt <- x0 + text_w(lead, s, 2L)
        }
        grid::grid.text(wrapped[[b]][k], x = grid::unit(x_txt, "mm"),
                        y = grid::unit(yy, "mm"),
                        just = c("left", "bottom"), gp = gp(s))
      }
      yy <- yy - para_gap
    }
    invisible()
  }

  ## --- open the PDF device ---
  w_in <- page_width / 25.4
  h_in <- page_height / 25.4
  cairo_ok <- isTRUE(unname(capabilities("cairo")))
  if (device == "cairo_pdf" && !cairo_ok) {
    warning("cairo is not available; falling back to pdf(). Non-standard ",
            "fonts (e.g. 'Calibri') may be substituted.", call. = FALSE)
  }
  if (device == "cairo_pdf" && cairo_ok) {
    grDevices::cairo_pdf(filename = output_file, width = w_in, height = h_in,
                         onefile = TRUE)
  } else {
    if (!family %in% names(grDevices::pdfFonts())) {
      message("Font '", family, "' is not available on the pdf() device; ",
              "using 'sans' instead.")
      family <- "sans"
    }
    grDevices::pdf(file = output_file, width = w_in, height = h_in,
                   onefile = TRUE, paper = "special")
  }
  on.exit(grDevices::dev.off(), add = TRUE)

  per_page <- n_cols * n_rows
  for (p in seq_len(ceiling(n / per_page))) {
    grid::grid.newpage()
    for (i in ((p - 1L) * per_page + 1L):min(p * per_page, n)) {
      slot <- (i - 1L) %% per_page
      draw_label(i, col = slot %% n_cols, row = slot %/% n_cols)
    }
  }

  invisible(output_file)
}

#' Build the locality paragraph of a herbarium label
#'
#' Vectorised. Joins locality, \code{"Plot <name>"} and decimal coordinates
#' (\code{"3.3712° N, 12.7321° E"}, printed only when both are available)
#' into \code{"<locality>. Plot <plot>. <coords>."}; empty parts are skipped
#' and a row with nothing gives \code{""}.
#'
#' @param locality,plot Character vectors (\code{""} for missing).
#' @param lat,lon Numeric vectors.
#' @return A character vector.
#' @keywords internal
#' @noRd
.herbarium_locality <- function(locality, plot, lat, lon) {
  ok <- !is.na(lat) & !is.na(lon) &
    abs(lat) <= 90 & abs(lon) <= 180
  coords <- rep("", length(locality))
  coords[ok] <- sprintf("%.4f° %s, %.4f° %s",
                        abs(lat[ok]), ifelse(lat[ok] >= 0, "N", "S"),
                        abs(lon[ok]), ifelse(lon[ok] >= 0, "E", "W"))
  plot_txt <- ifelse(nzchar(plot), paste("Plot", plot), "")
  vapply(seq_along(locality), function(i) {
    parts <- c(sub("\\.$", "", locality[i]), plot_txt[i], coords[i])
    parts <- parts[nzchar(parts)]
    if (!length(parts)) "" else paste0(paste(parts, collapse = ". "), ".")
  }, character(1))
}

#' Split a text in two lines of balanced width
#'
#' Tries every word boundary and keeps the one whose wider line is the
#' narrowest. A single word cannot be split and is returned as is.
#'
#' @param x A single character string.
#' @param width_fun A function returning the printed width of a string (any
#'   unit; only comparisons are made).
#' @return A character vector of one or two lines.
#' @keywords internal
#' @noRd
.split_balanced <- function(x, width_fun) {
  words <- strsplit(trimws(x), "\\s+")[[1]]
  if (length(words) < 2L) return(x)
  cand <- lapply(seq_len(length(words) - 1L), function(k) {
    c(paste(words[seq_len(k)], collapse = " "),
      paste(words[-seq_len(k)], collapse = " "))
  })
  widest <- vapply(cand, function(l) max(width_fun(l[1]), width_fun(l[2])),
                   numeric(1))
  cand[[which.min(widest)]]
}

#' Split a scientific name into italic and upright segments
#'
#' Rank and qualifier abbreviations (\code{subsp.}, \code{var.}, \code{f.},
#' \code{cf.}, \code{aff.}, \code{sp.}, \code{spp.}, \code{ssp.},
#' \code{nov.}, \code{indet.}) are set upright by botanical convention; every
#' other word is italic.
#'
#' @param x A single character string.
#' @return A data.frame with columns \code{text} and \code{italic}, one row
#'   per word (zero rows for an empty string).
#' @keywords internal
#' @noRd
.split_taxon_name <- function(x) {
  words <- strsplit(trimws(x), "\\s+")[[1]]
  words <- words[nzchar(words)]
  upright <- c("subsp.", "ssp.", "var.", "f.", "forma", "cf.", "aff.",
               "sp.", "spp.", "nov.", "indet.", "sp", "cf", "aff")
  data.frame(text = words, italic = !tolower(words) %in% upright,
             stringsAsFactors = FALSE)
}

#' Read a logo image for a label
#'
#' @param path Character or \code{NULL}. A \code{.png}, \code{.jpg} or
#'   \code{.jpeg} file.
#' @return A raster array, or \code{NULL} when \code{path} is \code{NULL}.
#' @keywords internal
#' @noRd
.read_label_logo <- function(path) {
  if (is.null(path)) return(NULL)
  if (!is.character(path) || length(path) != 1L || !file.exists(path)) {
    stop("Logo file not found: ", paste(path, collapse = ", "), call. = FALSE)
  }
  ext <- tolower(tools::file_ext(path))
  pkg <- switch(ext, png = "png", jpg = , jpeg = "jpeg",
                stop("Unsupported logo format '.", ext,
                     "': use a .png, .jpg or .jpeg file.", call. = FALSE))
  if (!requireNamespace(pkg, quietly = TRUE)) {
    stop("Package '", pkg, "' is needed to read ", path,
         ". Install it with install.packages(\"", pkg, "\").", call. = FALSE)
  }
  if (pkg == "png") png::readPNG(path) else jpeg::readJPEG(path)
}
