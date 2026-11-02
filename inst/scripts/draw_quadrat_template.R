# =============================================================================
# Draw the template of a 1 ha plot divided into its 25 quadrats
#
# Companion to extract_corners() and divid_plot() (R/functions_divid_plot.R).
# It draws, on a blank landscape page, the layout those two functions assume
# for a 100 m x 100 m plot:
#
#   * the plot outline and the 20 m grid giving 5 x 5 = 25 quadrats
#   * the 36 corners ("jalons"), each labelled "X_Y" with its relative
#     coordinates in metres, as in the `jalon` column of extract_corners()
#   * each quadrat labelled by its origin corner (its smallest X and Y), as in
#     the `sousplot` column of extract_corners() and the `quadrat` column of
#     divid_plot(), e.g. "40_20" is the quadrat spanning X 40-60 and Y 20-40
#   * the origin (0_0) and the orientation of the axes: X runs west to east,
#     Y runs south to north, with the cardinal points around the plot
#   * optionally, the small-tree quadrats (20_20, 40_40 and 60_60 by default),
#     where stems D >= 2 cm are inventoried on top of the stems D >= 10 cm,
#     split into their four 10 x 10 m sub-quadrats A-D. The letters follow the
#     OpenForis small-tree form (process_openforis_small_trees(), code list
#     code_subquadrat_smalltree.csv), laid out as an N (up the west column, then
#     up the east column):
#
#         B | D        north
#         --+--
#         A | C        south, A at the quadrat origin
#
#     The sub-quadrats are inventoried in the order A -> C -> D -> B (a loop
#     ending back next to A, so not in letter order), drawn as arrows on the
#     plot and in the legend.
#   * optionally, the path along which stems are recorded within a quadrat.
#     Rows of quadrats are walked back and forth. In rows 1, 3 and 5 from the
#     south (Y = 0, 40, 80) the loop goes from the south-west corner north,
#     then east, then south to finish at the south-east corner, e.g. quadrat
#     0_0: 0_0 -> 0_20 -> 20_20 -> 20_0. In rows 2 and 4 (Y = 20, 60) it is
#     mirrored, e.g. quadrat 80_20: 100_20 -> 100_40 -> 80_40 -> 80_20.
#     Small-tree sub-quadrats follow the same rule: A and C like the odd rows,
#     D and B mirrored. Shown once per direction (quadrats 0_0 and 80_20, and
#     sub-quadrats C and D of the first small-tree quadrat, by default).
#
# All text on the page is in French, for field teams. The result is written to
# a PDF, ready to print for the field or to attach to a report.
#
# Not a package function: it lives in inst/scripts/ so it is installed but
# never sourced into the namespace. Only ggplot2 (already imported by the
# package) is needed.
#
# Usage:
#
#   source(system.file("scripts", "draw_quadrat_template.R",
#                      package = "CafriplotsR"))
#   # or, from a local checkout:
#   source("inst/scripts/draw_quadrat_template.R")
#
#   draw_quadrat_template("quadrat_template.pdf")
#   draw_quadrat_template("template_10cm_only.pdf", small_trees = FALSE)
#   draw_quadrat_template("template_letter.pdf", paper = "letter")
# =============================================================================

#' Draw a 1 ha plot template with its 25 quadrats and 36 corners
#'
#' @param file Character. Path of the PDF to write.
#' @param small_trees Logical. Show the small-tree quadrats, divided into their
#'   four 10 x 10 m sub-quadrats A-D.
#' @param small_tree_quadrats Character. Names ("X_Y") of the small-tree
#'   quadrats.
#' @param stem_path Logical. Show the path along which stems are recorded,
#'   once per direction: in quadrats `stem_path_quadrats` and, when
#'   `small_trees`, in sub-quadrats C and D of the first small-tree quadrat
#'   (whose inventory route arrows are then left out, as the other small-tree
#'   quadrats show them).
#' @param stem_path_quadrats Character. Names ("X_Y") of the quadrats used to
#'   show the stem path, typically one in an eastward row and one in a
#'   westward row; must not be small-tree quadrats. The direction of the loop
#'   follows from the row of each quadrat.
#' @param plot_size Numeric. Side of the square plot in metres.
#' @param quadrat_size Numeric. Side of a quadrat in metres; must divide
#'   `plot_size`.
#' @param paper Character. "a4" or "letter".
#'
#' @return Invisibly, the ggplot object (also written to `file`).
draw_quadrat_template <- function(file = "quadrat_template.pdf",
                                  small_trees = TRUE,
                                  small_tree_quadrats = c("20_20", "40_40",
                                                          "60_60"),
                                  stem_path = TRUE,
                                  stem_path_quadrats = c("0_0", "80_20"),
                                  plot_size = 100,
                                  quadrat_size = 20,
                                  paper = c("a4", "letter")) {
  paper <- match.arg(paper)

  if (plot_size %% quadrat_size != 0) {
    stop("`quadrat_size` must divide `plot_size` exactly.")
  }

  breaks <- seq(0, plot_size, by = quadrat_size)
  n_side <- length(breaks) - 1

  # Corners (jalons): every grid intersection, labelled "X_Y"
  corners <- expand.grid(x = breaks, y = breaks)
  corners$label <- paste(corners$x, corners$y, sep = "_")
  corners$is_origin <- corners$x == 0 & corners$y == 0
  # Labels sit inside the quadrat to the upper right of each corner, except on
  # the last row/column, where they are pushed back inside the plot
  corners$hjust <- ifelse(corners$x == plot_size, 1.08, -0.08)
  corners$vjust <- ifelse(corners$y == plot_size, 1.5, -0.6)

  # Quadrats: named after their origin corner (smallest X and Y)
  quadrats <- expand.grid(x0 = breaks[-length(breaks)],
                          y0 = breaks[-length(breaks)])
  quadrats$label <- paste(quadrats$x0, quadrats$y0, sep = "_")
  quadrats$xc <- quadrats$x0 + quadrat_size / 2
  quadrats$yc <- quadrats$y0 + quadrat_size / 2
  # Alternate shading, like a checkerboard, to tell quadrats apart at a glance
  quadrats$shade <- as.character(
    ((quadrats$x0 + quadrats$y0) / quadrat_size) %% 2
  )

  if (small_trees) {
    unknown <- setdiff(small_tree_quadrats, quadrats$label)
    if (length(unknown) > 0) {
      stop("Unknown small-tree quadrat(s): ",
           paste(unknown, collapse = ", "))
    }
    quadrats$shade[quadrats$label %in% small_tree_quadrats] <- "small"

    # Sub-quadrats A-D laid out as an N: A SW, B NW, C SE, D NE
    half <- quadrat_size / 2
    small <- quadrats[quadrats$label %in% small_tree_quadrats, ]
    subquadrats <- do.call(rbind, lapply(seq_len(nrow(small)), function(i) {
      data.frame(
        x = small$x0[i] + c(0.5, 1.5, 0.5, 1.5) * half,
        y = small$y0[i] + c(0.5, 0.5, 1.5, 1.5) * half,
        label = c("A", "C", "B", "D")  # SW, SE, NW, NE
      )
    }))
    dividers <- rbind(
      data.frame(x = small$xc, xend = small$xc,
                 y = small$y0, yend = small$y0 + quadrat_size),
      data.frame(x = small$x0, xend = small$x0 + quadrat_size,
                 y = small$yc, yend = small$yc)
    )
    # The stem path examples take sub-quadrats C and D of the first
    # small-tree quadrat, so that quadrat does not also carry the route arrows
    route_quadrats <- if (stem_path && nrow(small) > 1) {
      small[small$label != small_tree_quadrats[1], ]
    } else {
      small
    }
    route <- do.call(rbind, lapply(seq_len(nrow(route_quadrats)), function(i) {
      .inventory_route(route_quadrats$x0[i], route_quadrats$y0[i],
                       quadrat_size)
    }))
  }

  # Rows of quadrats, counted from the south, are walked back and forth:
  # eastward in rows 1, 3, 5... (Y = 0, 40, 80), westward in rows 2, 4...
  # (Y = 20, 60), where the stem loop is mirrored
  row_y <- breaks[-length(breaks)]
  east_y <- row_y[seq(1, length(row_y), by = 2)]
  west_y <- row_y[seq(2, length(row_y), by = 2)]

  if (stem_path) {
    unknown <- setdiff(stem_path_quadrats, quadrats$label)
    if (length(unknown) > 0) {
      stop("Unknown `stem_path_quadrats`: ", paste(unknown, collapse = ", "))
    }
    if (small_trees && any(stem_path_quadrats %in% small_tree_quadrats)) {
      stop("`stem_path_quadrats` must not be small-tree quadrats.")
    }
    path_q <- quadrats[match(stem_path_quadrats, quadrats$label), ]
    stems <- do.call(rbind, lapply(seq_len(nrow(path_q)), function(i) {
      .stem_path(path_q$x0[i], path_q$y0[i], quadrat_size,
                 inset = quadrat_size * 0.175,
                 mirror = path_q$y0[i] %in% west_y)
    }))
    if (small_trees) {
      # sub-quadrats C (south row, eastward) and D (north row, westward)
      path_sq <- quadrats[quadrats$label == small_tree_quadrats[1], ]
      stems <- rbind(
        stems,
        .stem_path(path_sq$x0 + half, path_sq$y0, half, inset = half * 0.2),
        .stem_path(path_sq$x0 + half, path_sq$y0 + half, half,
                   inset = half * 0.2, mirror = TRUE)
      )
    }
  }

  axis_col <- "#c0392b"
  small_col <- "#b9770e"
  stem_col <- "#1f5fa8"
  fills <- c("0" = "#f2f5ec", "1" = "#ffffff", "small" = "#fbeccb")
  arrow_off <- plot_size * 0.07
  label_size <- 2.9 * 5 / n_side + 0.4
  mid <- plot_size / 2

  # Cardinal points just outside the middle of each side
  cardinals <- data.frame(
    x = c(mid, mid, -arrow_off * 2.2, plot_size + arrow_off * 0.6),
    y = c(plot_size + arrow_off * 0.6, -arrow_off * 2.2, mid, mid),
    label = c("N", "S", "O", "E")
  )

  p <- ggplot2::ggplot() +
    ggplot2::geom_rect(
      data = quadrats,
      ggplot2::aes(xmin = x0, xmax = x0 + quadrat_size,
                   ymin = y0, ymax = y0 + quadrat_size,
                   fill = shade),
      colour = "grey35", linewidth = 0.4
    ) +
    ggplot2::scale_fill_manual(values = fills, guide = "none")

  if (small_trees) {
    p <- p +
      ggplot2::geom_segment(
        data = dividers,
        ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
        colour = small_col, linewidth = 0.6, linetype = "22"
      ) +
      ggplot2::geom_text(
        data = subquadrats,
        ggplot2::aes(x = x, y = y, label = label),
        size = label_size * 1.6, fontface = "bold", colour = small_col
      )
  }

  # Quadrat names, boxed so they stay legible over the sub-quadrat dividers
  quadrat_names <- function(data, size) {
    do.call(ggplot2::geom_label, c(
      list(
        data = data,
        mapping = ggplot2::aes(x = xc, y = yc, label = label, fill = shade),
        size = size, fontface = "bold", colour = "#2d5016",
        label.padding = ggplot2::unit(0.12, "lines")
      ),
      # no border around the box; the argument was renamed in ggplot2 3.5.0
      if (utils::packageVersion("ggplot2") >= "3.5.0") {
        list(linewidth = 0)
      } else {
        list(label.size = 0)
      }
    ))
  }
  is_small <- quadrats$shade == "small"

  p <- p +
    # plot outline drawn over the grid
    ggplot2::annotate("rect", xmin = 0, xmax = plot_size,
                      ymin = 0, ymax = plot_size,
                      fill = NA, colour = "black", linewidth = 1.1) +
    quadrat_names(quadrats[!is_small, ], label_size * 1.7) +
    # smaller in the small-tree quadrats, to clear the C -> D arrow
    quadrat_names(quadrats[is_small, ], label_size * 1.2) +
    # corners
    ggplot2::geom_point(
      data = corners,
      ggplot2::aes(x = x, y = y, colour = is_origin, size = is_origin)
    ) +
    ggplot2::scale_colour_manual(values = c("FALSE" = "black",
                                            "TRUE" = axis_col),
                                 guide = "none") +
    ggplot2::scale_size_manual(values = c("FALSE" = 2, "TRUE" = 3.5),
                               guide = "none") +
    ggplot2::geom_text(
      data = corners,
      ggplot2::aes(x = x, y = y, label = label,
                   hjust = hjust, vjust = vjust),
      size = label_size, colour = "grey15"
    ) +
    # X axis: west to east, along the whole south side
    ggplot2::annotate(
      "segment", x = 0, xend = plot_size, y = -arrow_off, yend = -arrow_off,
      arrow = grid::arrow(length = grid::unit(3, "mm")),
      linewidth = 0.7, colour = axis_col
    ) +
    ggplot2::annotate(
      "text", x = mid, y = -arrow_off, vjust = 1.6,
      label = "Axe X (m) : d'Ouest en Est",
      colour = axis_col, fontface = "bold", size = 3.8
    ) +
    # Y axis: south to north, along the whole west side
    ggplot2::annotate(
      "segment", x = -arrow_off, xend = -arrow_off, y = 0, yend = plot_size,
      arrow = grid::arrow(length = grid::unit(3, "mm")),
      linewidth = 0.7, colour = axis_col
    ) +
    ggplot2::annotate(
      "text", x = -arrow_off, y = mid, vjust = -0.8, angle = 90,
      label = "Axe Y (m) : du Sud au Nord",
      colour = axis_col, fontface = "bold", size = 3.8
    ) +
    ggplot2::annotate(
      "text", x = 0, y = 0, hjust = 1.2, vjust = 1.4, label = "origine",
      colour = axis_col, size = 3, fontface = "italic"
    ) +
    ggplot2::geom_text(
      data = cardinals,
      ggplot2::aes(x = x, y = y, label = label),
      size = 6, fontface = "bold", colour = "grey20"
    )

  if (small_trees) {
    # inventory route, drawn last so the quadrat names do not hide it
    p <- p +
      ggplot2::geom_segment(
        data = route,
        ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
        colour = small_col, linewidth = 0.5,
        arrow = grid::arrow(length = grid::unit(1.6, "mm"), type = "closed")
      )
  }

  if (stem_path) {
    # path along which stems are recorded, with a dot at its start
    starts <- stems[!duplicated(stems$path), ]
    p <- p +
      ggplot2::geom_segment(
        data = stems,
        ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
        colour = stem_col, linewidth = 0.6,
        arrow = grid::arrow(length = grid::unit(1.6, "mm"), type = "closed")
      ) +
      ggplot2::geom_point(
        data = starts, ggplot2::aes(x = x, y = y),
        colour = stem_col, size = 1.8
      )
  }

  # Legend, in the free space to the east of the plot (landscape page) ------

  lx <- plot_size + arrow_off * 2.2   # left edge of the legend
  sw <- plot_size * 0.08              # swatch side
  tx <- lx + sw * 1.4                 # legend text
  text_size <- 3.4

  legend_row <- function(y, fill, text, divided = FALSE) {
    out <- list(
      ggplot2::annotate("rect", xmin = lx, xmax = lx + sw,
                        ymin = y - sw / 2, ymax = y + sw / 2,
                        fill = fill, colour = "grey35", linewidth = 0.4),
      ggplot2::annotate("text", x = tx, y = y, label = text,
                        hjust = 0, vjust = 0.5, size = text_size,
                        lineheight = 1.15, colour = "grey15")
    )
    if (divided) {
      out <- c(out, list(
        ggplot2::annotate("segment", x = lx + sw / 2, xend = lx + sw / 2,
                          y = y - sw / 2, yend = y + sw / 2,
                          colour = small_col, linewidth = 0.6,
                          linetype = "22"),
        ggplot2::annotate("segment", x = lx, xend = lx + sw,
                          y = y, yend = y, colour = small_col,
                          linewidth = 0.6, linetype = "22")
      ))
    }
    out
  }

  ge <- "≥"
  p <- p +
    ggplot2::annotate("text", x = lx, y = plot_size, label = "Légende",
                      hjust = 0, vjust = 1, size = 5, fontface = "bold") +
    legend_row(
      plot_size * 0.85, fills[["1"]],
      sprintf("Quadrat de %g x %g m :\ntiges D %s 10 cm",
              quadrat_size, quadrat_size, ge)
    ) +
    ggplot2::annotate("point", x = lx + sw / 2, y = plot_size * 0.745,
                      size = 2) +
    ggplot2::annotate("text", x = tx, y = plot_size * 0.745,
                      label = "Jalon X_Y (coordonnées\nrelatives en m)",
                      hjust = 0, vjust = 0.5, size = text_size,
                      lineheight = 1.15, colour = "grey15")

  if (stem_path) {
    # one row per direction, each with a sketch of its loop
    stem_row <- function(y, mirror, text) {
      sketch <- .stem_path(lx, y - sw / 2, sw, inset = sw * 0.2,
                           mirror = mirror)
      c(
        legend_row(y, fills[["1"]], text),
        list(
          ggplot2::geom_segment(
            data = sketch,
            ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
            colour = stem_col, linewidth = 0.6,
            arrow = grid::arrow(length = grid::unit(1.3, "mm"),
                                type = "closed")
          ),
          ggplot2::annotate("point", x = sketch$x[1], y = sketch$y[1],
                            colour = stem_col, size = 1.5)
        )
      )
    }
    sub_east <- if (small_trees) " et\nsous-quadrats A, C" else ""
    sub_west <- if (small_trees) " et\nsous-quadrats D, B" else ""
    p <- p +
      ggplot2::annotate("text", x = lx, y = plot_size * 0.69,
                        label = "Sens de relevé des tiges :", hjust = 0,
                        vjust = 0.5, size = text_size, fontface = "bold",
                        colour = "grey15") +
      stem_row(
        plot_size * 0.625, FALSE,
        paste0("Quadrats Y = ", paste(east_y, collapse = ", "), sub_east,
               " : départ\nau coin Sud-Ouest, puis Nord, Est, Sud")
      ) +
      stem_row(
        plot_size * 0.52, TRUE,
        paste0("Quadrats Y = ", paste(west_y, collapse = ", "), sub_west,
               " : départ\nau coin Sud-Est, puis Nord, Ouest, Sud")
      )
  }

  if (small_trees) {
    # Mini sketch of the A-D layout and inventory route, as on the plot
    sk <- sw * 2.2
    sky <- plot_size * 0.235
    sketch_route <- .inventory_route(lx, sky - sk, sk)
    p <- p +
      legend_row(
        plot_size * 0.4, fills[["small"]],
        paste0(
          "Quadrat petites tiges (",
          paste(small_tree_quadrats, collapse = ", "), ") :\n",
          "tiges D ", ge, " 10 cm sur tout le quadrat\n",
          "+ tiges 2 ", "≤", " D < 10 cm, relevées par\n",
          "sous-quadrat de ", quadrat_size / 2, " x ", quadrat_size / 2,
          " m (A à D)"
        ),
        divided = TRUE
      ) +
      ggplot2::annotate("text", x = lx, y = sky + sk * 0.2,
                        label = "Ordre d'inventaire des sous-quadrats :",
                        hjust = 0,
                        vjust = 0, size = text_size, colour = "grey15") +
      ggplot2::annotate("rect", xmin = lx, xmax = lx + sk,
                        ymin = sky - sk, ymax = sky,
                        fill = fills[["small"]], colour = "grey35",
                        linewidth = 0.4) +
      ggplot2::annotate("segment", x = lx + sk / 2, xend = lx + sk / 2,
                        y = sky - sk, yend = sky, colour = small_col,
                        linewidth = 0.6, linetype = "22") +
      ggplot2::annotate("segment", x = lx, xend = lx + sk,
                        y = sky - sk / 2, yend = sky - sk / 2,
                        colour = small_col, linewidth = 0.6,
                        linetype = "22") +
      ggplot2::geom_segment(
        data = sketch_route,
        ggplot2::aes(x = x, xend = xend, y = y, yend = yend),
        colour = small_col, linewidth = 0.6,
        arrow = grid::arrow(length = grid::unit(2, "mm"), type = "closed")
      ) +
      ggplot2::annotate("text",
                        x = lx + sk * c(0.25, 0.75, 0.25, 0.75),
                        y = sky - sk * c(0.75, 0.75, 0.25, 0.25),
                        label = c("A", "C", "B", "D"), fontface = "bold",
                        colour = small_col, size = 4.2) +
      ggplot2::annotate("point", x = lx, y = sky - sk, size = 2.5,
                        colour = axis_col) +
      ggplot2::annotate("text", x = lx + sk * 1.2, y = sky - sk / 2,
                        label = paste0(
                          "1. A : Sud-Ouest (origine)\n",
                          "2. C : Sud-Est\n3. D : Nord-Est\n",
                          "4. B : Nord-Ouest"
                        ),
                        hjust = 0, vjust = 0.5, size = text_size,
                        lineheight = 1.15, colour = "grey15")
  }

  p <- p +
    ggplot2::coord_equal(
      xlim = c(-arrow_off * 2.6, plot_size * 1.75),
      ylim = c(-arrow_off * 2.6, plot_size + arrow_off),
      expand = FALSE, clip = "off"
    ) +
    ggplot2::labs(
      caption = paste0(
        "Les jalons sont nommés X_Y (coordonnées relatives en m) ; ",
        "chaque quadrat porte le nom de son jalon d'origine ",
        "(plus petites valeurs de X et de Y).\n",
        "L'axe X va d'Ouest en Est, l'axe Y du Sud au Nord."
      )
    ) +
    ggplot2::theme_void(base_size = 12) +
    ggplot2::theme(
      plot.caption = ggplot2::element_text(size = 9, colour = "grey30",
                                           hjust = 0, lineheight = 1.3,
                                           margin = ggplot2::margin(t = 10)),
      plot.margin = ggplot2::margin(15, 20, 15, 20)
    )

  # Landscape page
  page <- switch(paper,
                 a4 = c(width = 11.69, height = 8.27),
                 letter = c(width = 11, height = 8.5))

  ggplot2::ggsave(file, p, width = page[["width"]], height = page[["height"]],
                  units = "in", device = grDevices::cairo_pdf)
  message("Template written to ", normalizePath(file, mustWork = FALSE))

  invisible(p)
}

#' Arrows of the small-tree inventory route A -> C -> D -> B
#'
#' @param x0,y0 Numeric. Origin (south-west corner) of the quadrat.
#' @param side Numeric. Side of the quadrat.
#'
#' @return Data frame of three segments (x, y, xend, yend), joining the
#'   sub-quadrat centres and shortened at both ends to clear the letters.
.inventory_route <- function(x0, y0, side) {
  # sub-quadrat centres in route order: A (SW), C (SE), D (NE), B (NW)
  cx <- x0 + side * c(0.25, 0.75, 0.75, 0.25)
  cy <- y0 + side * c(0.25, 0.25, 0.75, 0.75)
  from <- 1:3
  to <- 2:4
  trim <- 0.3
  data.frame(
    x = cx[from] + trim * (cx[to] - cx[from]),
    y = cy[from] + trim * (cy[to] - cy[from]),
    xend = cx[to] - trim * (cx[to] - cx[from]),
    yend = cy[to] - trim * (cy[to] - cy[from])
  )
}

#' Arrows of the path along which stems are recorded in a (sub-)quadrat
#'
#' Eastward rows: start at the south-west corner, north up the west side, east
#' along the north side, then south down the east side to finish at the
#' south-east corner, e.g. quadrat 0_0: 0_0 -> 0_20 -> 20_20 -> 20_0.
#' Westward rows (`mirror = TRUE`): the same loop mirrored, e.g. quadrat
#' 80_20: 100_20 -> 100_40 -> 80_40 -> 80_20.
#'
#' @param x0,y0 Numeric. Origin (south-west corner) of the (sub-)quadrat.
#' @param side Numeric. Side of the (sub-)quadrat.
#' @param inset Numeric. Distance kept from the sides, so the arrows do not
#'   sit on the grid lines and corner labels.
#' @param mirror Logical. Mirrored loop, for the westward rows.
#'
#' @return Data frame of three segments (path, x, y, xend, yend).
.stem_path <- function(x0, y0, side, inset, mirror = FALSE) {
  lo <- inset
  hi <- side - inset
  # SW -> NW -> NE -> SE, or SE -> NE -> NW -> SW when mirrored
  px <- x0 + if (mirror) c(hi, hi, lo, lo) else c(lo, lo, hi, hi)
  py <- y0 + c(lo, hi, hi, lo)
  data.frame(
    path = paste(x0, y0, sep = "_"),
    x = px[1:3], y = py[1:3],
    xend = px[2:4], yend = py[2:4]
  )
}
