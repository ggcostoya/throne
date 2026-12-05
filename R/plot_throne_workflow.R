#' Plot the throne workflow
#'
#' Draws the `throne` workflow as a flow chart: the field data, the software used
#' to process it, the package's functions, their key arguments and the data each
#' step produces. Parts of the workflow can be highlighted, and everything else is
#' faded, to show where a step fits in the whole process.
#'
#' @param highlight What to highlight. `"all"` (the default) shows the whole
#'   workflow at full colour. Otherwise, a character vector of steps and/or node
#'   ids. Steps are `"collect_thermal_images"`, `"collect_otm_data"`,
#'   `"rnp_flights_data"`, `"rnp_otms_data"`, `"gen_otm_splines"`,
#'   `"correct_flights_data"`, `"match_data"` and `"predict_thermal_landscape"`.
#'   Each step highlights the function together with its inputs, arguments and
#'   output. Node ids (e.g. `"otm_splines"`, `"knot_p"`) highlight single boxes.
#' @param base_family Font family for the labels. By default `"Assistant"` if
#'   it is installed and the graphics device can use system fonts (e.g. the
#'   `ragg` or `svglite` devices, RStudio), otherwise `"sans"`.
#' @param code_family Font family for function and argument names. By default
#'   `"JetBrains Mono"` under the same conditions, otherwise `"mono"`.
#' @param text_size Size of the main labels, in mm. The layout is designed for a
#'   figure about 9 x 7.5 inches; scale `text_size` with the figure.
#'
#' @return A `ggplot` object.
#'
#' @details Requires the `ggplot2` package.
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE)) {
#'   plot_throne_workflow()
#'   plot_throne_workflow(highlight = c("match_data", "predict_thermal_landscape"))
#' }
#'
#' @md
#' @export
plot_throne_workflow <- function(highlight = "all", base_family = NULL,
                                 code_family = NULL, text_size = 3.5) {

  if (!requireNamespace("ggplot2", quietly = TRUE)) {
    stop("`plot_throne_workflow()` requires the ggplot2 package. ",
         "Install it with install.packages(\"ggplot2\").", call. = FALSE)
  }

  custom_fonts <- device_has_system_fonts()
  base_family <- base_family %||%
    if (custom_fonts) font_or("Assistant", "sans") else "sans"
  code_family <- code_family %||%
    if (custom_fonts) font_or("JetBrains Mono", "mono") else "mono"

  nodes <- workflow_nodes()
  on <- resolve_highlight(highlight, nodes$id)
  nodes$on <- nodes$id %in% on

  # colours for each node type
  pal <- list(
    software = c(fill = "#b73779", text = "#ffffff"),
    file     = c(fill = "#fcd8a0", text = "#1d1730"),
    data     = c(fill = "#feaf77", text = "#1d1730"),
    fun      = c(fill = "#3b0f70", text = "#ffffff"),
    param    = c(fill = "#fff1e3", text = "#8c2981")
  )
  ink <- "#1d1730"
  nodes$fill <- vapply(nodes$type, function(t) pal[[t]][["fill"]], "")
  nodes$text <- vapply(nodes$type, function(t) pal[[t]][["text"]], "")
  nodes$border <- ink
  faded <- !nodes$on
  nodes$fill[faded] <- fade(nodes$fill[faded], 0.75)
  nodes$text[faded] <- fade(nodes$text[faded], 0.6)
  nodes$border[faded] <- fade(ink, 0.8)

  # shapes
  shapes <- do.call(rbind, lapply(seq_len(nrow(nodes)), function(i) {
    node_shape(nodes[i, ])
  }))
  shapes$group <- factor(shapes$group, levels = unique(shapes$group))

  # edges
  edges <- workflow_edges(nodes)
  edges$on <- nodes$on[match(edges$from, nodes$id)] &
    nodes$on[match(edges$to, nodes$id)]
  edges$colour <- ifelse(edges$on, ink, fade(ink, 0.8))
  # faded edges are drawn first, so highlighted ones sit on top
  edges <- edges[order(edges$on, edges$edge, edges$order), ]
  edges$edge <- factor(edges$edge, levels = unique(edges$edge))

  # labels
  nodes$label_y <- nodes$y + ifelse(nodes$type == "file", -0.05, 0) +
    ifelse(is.na(nodes$sub), 0, 0.08)
  nodes$family <- ifelse(nodes$type %in% c("fun", "param"), code_family,
                         base_family)
  nodes$face <- ifelse(nodes$type == "param", "plain", "bold")
  # monospaced names run wider than the labels, so they are set a bit smaller
  nodes$size <- ifelse(nodes$type %in% c("fun", "param"), 0.92, 1) * text_size
  subs <- nodes[!is.na(nodes$sub), ]
  subs$sub_y <- subs$y + ifelse(subs$type == "file", -0.05, 0) - 0.17 -
    0.08 * (lengths(regmatches(subs$label, gregexpr("\n", subs$label))))

  ggplot2::ggplot() +
    ggplot2::geom_path(
      data = edges[edges$linetype == "solid", ],
      ggplot2::aes(x = .data$x, y = .data$y, group = .data$edge,
                   colour = .data$colour),
      linewidth = 0.55, lineend = "round", linejoin = "round",
      arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")
    ) +
    ggplot2::geom_path(
      data = edges[edges$linetype == "dashed", ],
      ggplot2::aes(x = .data$x, y = .data$y, group = .data$edge,
                   colour = .data$colour),
      linewidth = 0.55, linetype = "22", lineend = "round",
      arrow = grid::arrow(length = grid::unit(2.2, "mm"), type = "closed")
    ) +
    ggplot2::geom_polygon(
      data = shapes,
      ggplot2::aes(x = .data$x, y = .data$y, group = .data$group,
                   fill = .data$fill, colour = .data$border),
      linewidth = 0.45
    ) +
    ggplot2::geom_text(
      data = nodes,
      ggplot2::aes(x = .data$x, y = .data$label_y, label = .data$label,
                   colour = .data$text, family = .data$family,
                   fontface = .data$face, size = .data$size),
      lineheight = 0.9
    ) +
    ggplot2::geom_text(
      data = subs,
      ggplot2::aes(x = .data$x, y = .data$sub_y, label = .data$sub,
                   colour = .data$text),
      family = base_family, size = text_size * 0.8
    ) +
    ggplot2::scale_fill_identity() +
    ggplot2::scale_size_identity() +
    ggplot2::scale_colour_identity() +
    ggplot2::coord_fixed(xlim = c(0, 10.7), ylim = c(0.95, 9.5),
                         expand = FALSE) +
    ggplot2::theme_void() +
    ggplot2::theme(
      plot.background = ggplot2::element_rect(fill = NA, colour = NA),
      plot.margin = ggplot2::margin(4, 4, 4, 4)
    )
}

# ---------------------------------------------------------------------------
# Internal helpers
# ---------------------------------------------------------------------------

`%||%` <- function(x, y) if (is.null(x)) y else x

# the first family if installed (as seen by systemfonts), else the fallback
font_or <- function(family, fallback) {
  if (requireNamespace("systemfonts", quietly = TRUE) &&
      family %in% systemfonts::system_fonts()$family) {
    family
  } else {
    fallback
  }
}

# Can the device the plot will be drawn on use system fonts? PDF and PostScript
# devices only know their own font database and fail on other families.
device_has_system_fonts <- function() {
  font_devices <- c("ragg_png", "agg_png", "agg_jpeg", "agg_tiff", "svglite",
                    "cairo_pdf", "CairoPNG", "CairoSVG", "svg")
  if (isTRUE(getOption("knitr.in.progress")) &&
      requireNamespace("knitr", quietly = TRUE)) {
    return(any(knitr::opts_current$get("dev") %in% font_devices))
  }
  current <- names(grDevices::dev.cur())
  if (current == "null device") return(interactive())
  !current %in% c("pdf", "postscript", "xfig", "pictex")
}

# blend colours towards white
fade <- function(col, amount) {
  rgb <- grDevices::col2rgb(col) / 255
  rgb <- rgb + (1 - rgb) * amount
  grDevices::rgb(rgb[1, ], rgb[2, ], rgb[3, ])
}

# layout: x columns and y rows of the flow chart
workflow_nodes <- function() {
  fl <- 0.85; l <- 3.2; r <- 6.6; fr <- 9.4
  r1 <- 8.95; r2 <- 7.85; r3 <- 6.85; r4 <- 5.95; r5 <- 5.05; r6 <- 4.15
  r7 <- 3.25; r8 <- 2.35; r9 <- 1.4

  n <- function(id, label, type, x, y, w, h, sub = NA_character_) {
    data.frame(id = id, label = label, sub = sub, type = type, x = x, y = y,
               w = w, h = h, stringsAsFactors = FALSE)
  }

  rbind(
    n("logger_software", "Temperature logger\nprocessing software", "software",
      l, r1, 2.2, 0.85, "(e.g., OneWireViewer)"),
    n("photogrammetry", "Photogrammetry\nsoftware", "software",
      r, r1, 2.2, 0.85, "(e.g., Pix4D)"),
    n("thermal_images", "Thermal images", "file", fr, r1, 2.0, 0.66, "(.jpg / .png)"),
    n("op_temps", "Operative temperatures", "file", l, r2, 2.3, 0.66, "(.csv)"),
    n("orthomosaics", "Thermal orthomosaics", "file", r, r2, 2.3, 0.66, "(.tif)"),
    n("otms_metadata", "OTMs metadata", "data", fl + 0.1, r3, 1.75, 0.46),
    n("rnp_otms_data", "rnp_otms_data", "fun", l, r3, 2.0, 0.44),
    n("rnp_flights_data", "rnp_flights_data", "fun", r, r3, 2.2, 0.44),
    n("flights_metadata", "Flights metadata", "data", fr, r3 + 0.3, 1.95, 0.46),
    n("resolution", "resolution", "param", fr, r3 - 0.3, 1.5, 0.36),
    n("otms_data", "OTMs data", "data", l, r4, 1.75, 0.46),
    n("flights_data", "Flights data", "data", r, r4, 1.75, 0.46),
    n("knot_p", "knot_p", "param", fl, r5, 1.2, 0.36),
    n("gen_otm_splines", "gen_otm_splines", "fun", l, r5, 2.1, 0.44),
    n("correct_flights_data", "correct_flights_data", "fun", r, r5, 2.3, 0.44),
    n("eval_flights_correction", "eval_flights_correction", "fun", fr, r5, 2.45, 0.44),
    n("otm_splines", "OTM splines", "data", l, r6, 1.75, 0.46),
    n("corrected_flights_data", "Corrected flights data", "data", r, r6, 2.35, 0.46),
    n("match_data", "match_data", "fun", r, r7, 1.7, 0.44),
    n("coverage_per", "coverage_per", "param", fr, r7 + 0.27, 1.55, 0.36),
    n("error_max", "error_max", "param", fr, r7 - 0.27, 1.55, 0.36),
    n("doy", "doy(s)", "param", fl, r8 + 0.27, 1.2, 0.36),
    n("mod", "mod(s)", "param", fl, r8 - 0.27, 1.2, 0.36),
    n("predict_thermal_landscape", "predict_thermal_landscape", "fun",
      l, r8, 2.95, 0.44),
    n("matches", "Tile\u2013OTM matches", "data", r, r8, 2.1, 0.46),
    n("predicted", "Predicted thermal\nlandscape", "data", l, r9, 2.1, 0.62)
  )
}

# nodes highlighted by each step
workflow_steps <- function() {
  list(
    collect_thermal_images = c("thermal_images", "photogrammetry", "orthomosaics"),
    collect_otm_data = c("logger_software", "op_temps"),
    rnp_flights_data = c("orthomosaics", "flights_metadata", "resolution",
                         "rnp_flights_data", "flights_data"),
    rnp_otms_data = c("op_temps", "otms_metadata", "rnp_otms_data", "otms_data"),
    gen_otm_splines = c("otms_data", "knot_p", "gen_otm_splines", "otm_splines"),
    correct_flights_data = c("flights_data", "otm_splines", "correct_flights_data",
                             "eval_flights_correction", "corrected_flights_data"),
    match_data = c("corrected_flights_data", "otm_splines", "coverage_per",
                   "error_max", "match_data", "matches"),
    predict_thermal_landscape = c("otm_splines", "matches", "doy", "mod",
                                  "predict_thermal_landscape", "predicted")
  )
}

resolve_highlight <- function(highlight, ids) {
  if (!is.character(highlight) || length(highlight) == 0) {
    stop("`highlight` must be a character vector.", call. = FALSE)
  }
  if (identical(highlight, "all")) return(ids)
  steps <- workflow_steps()
  unknown <- setdiff(highlight, c(names(steps), ids))
  if (length(unknown) > 0) {
    stop("Unknown `highlight` value(s): ", paste0("\"", unknown, "\"", collapse = ", "),
         ".\nUse \"all\", a step (", paste0("\"", names(steps), "\"", collapse = ", "),
         ")\nor a node id (", paste0("\"", ids, "\"", collapse = ", "), ").",
         call. = FALSE)
  }
  unique(c(unlist(steps[intersect(highlight, names(steps))], use.names = FALSE),
           intersect(highlight, ids)))
}

# polygon(s) for one node; files (cylinders) are a body plus a top ellipse
node_shape <- function(nd) {
  x <- nd$x; y <- nd$y; w <- nd$w; h <- nd$h
  out <- function(px, py, part) {
    data.frame(x = px, y = py, group = paste(nd$id, part),
               fill = nd$fill, border = nd$border, stringsAsFactors = FALSE)
  }
  switch(
    nd$type,
    software = {
      r <- h / 2
      t1 <- seq(pi / 2, 3 * pi / 2, length.out = 30)
      t2 <- seq(-pi / 2, pi / 2, length.out = 30)
      out(c(x - w / 2 + r + r * cos(t1), x + w / 2 - r + r * cos(t2)),
          c(y + r * sin(t1), y + r * sin(t2)), "body")
    },
    file = {
      ry <- 0.09
      t_bot <- seq(pi, 2 * pi, length.out = 40)
      t_top <- seq(0, pi, length.out = 40)
      top_y <- y + h / 2 - ry
      bot_y <- y - h / 2 + ry
      body <- out(c(x + w / 2 * cos(t_bot), x + w / 2 * cos(t_top)),
                  c(bot_y + ry * sin(t_bot), top_y + ry * sin(t_top)), "body")
      t <- seq(0, 2 * pi, length.out = 80)
      lid <- out(x + w / 2 * cos(t), top_y + ry * sin(t), "lid")
      rbind(body, lid)
    },
    data = {
      s <- 0.16
      out(c(x - w / 2, x + w / 2 - s, x + w / 2, x - w / 2 + s),
          c(y - h / 2, y - h / 2, y + h / 2, y + h / 2), "body")
    },
    {
      out(c(x - w / 2, x + w / 2, x + w / 2, x - w / 2),
          c(y - h / 2, y - h / 2, y + h / 2, y + h / 2), "body")
    }
  )
}

# edges as poly-lines between node sides; the arrow is drawn at the last point
workflow_edges <- function(nodes) {
  nd <- function(id) nodes[nodes$id == id, ]
  top <- function(id) { a <- nd(id); c(a$x, a$y + a$h / 2) }
  bottom <- function(id) { a <- nd(id); c(a$x, a$y - a$h / 2) }
  left <- function(id) {
    a <- nd(id); c(a$x - a$w / 2 + ifelse(a$type == "data", 0.08, 0), a$y)
  }
  right <- function(id) {
    a <- nd(id); c(a$x + a$w / 2 - ifelse(a$type == "data", 0.08, 0), a$y)
  }

  edges <- list()
  add <- function(from, to, pts, linetype = "solid") {
    pts <- do.call(rbind, pts)
    edges[[length(edges) + 1]] <<- data.frame(
      edge = paste(from, to, sep = "->"), from = from, to = to,
      x = pts[, 1], y = pts[, 2], order = seq_len(nrow(pts)),
      linetype = linetype, stringsAsFactors = FALSE)
  }
  down <- function(from, to) add(from, to, list(bottom(from), top(to)))
  # horizontal hop into a node's side through a vertical bus at x = xm
  bus <- function(from, to, xm, into = c("right", "left")) {
    into <- match.arg(into)
    start <- if (into == "right") left(from) else right(from)
    end <- if (into == "right") right(to) else left(to)
    add(from, to, list(start, c(xm, start[2]), c(xm, end[2]), end))
  }

  down("logger_software", "op_temps")
  add("thermal_images", "photogrammetry",
      list(left("thermal_images"), right("photogrammetry")))
  down("photogrammetry", "orthomosaics")
  down("op_temps", "rnp_otms_data")
  add("otms_metadata", "rnp_otms_data",
      list(right("otms_metadata"), left("rnp_otms_data")))
  down("orthomosaics", "rnp_flights_data")
  xm <- (right("rnp_flights_data")[1] + left("flights_metadata")[1]) / 2
  bus("flights_metadata", "rnp_flights_data", xm)
  bus("resolution", "rnp_flights_data", xm)
  down("rnp_otms_data", "otms_data")
  down("rnp_flights_data", "flights_data")
  down("otms_data", "gen_otm_splines")
  add("knot_p", "gen_otm_splines", list(right("knot_p"), left("gen_otm_splines")))
  down("gen_otm_splines", "otm_splines")
  down("flights_data", "correct_flights_data")
  fd <- right("flights_data")
  add("flights_data", "eval_flights_correction",
      list(fd, c(nd("eval_flights_correction")$x, fd[2]),
           top("eval_flights_correction")))
  add("eval_flights_correction", "correct_flights_data",
      list(left("eval_flights_correction"), right("correct_flights_data")),
      linetype = "dashed")
  down("correct_flights_data", "corrected_flights_data")
  xs <- (right("otm_splines")[1] + left("correct_flights_data")[1]) / 2
  bus("otm_splines", "correct_flights_data", xs, into = "left")
  bus("otm_splines", "match_data", xs, into = "left")
  down("corrected_flights_data", "match_data")
  xm <- (right("match_data")[1] + left("coverage_per")[1]) / 2
  bus("coverage_per", "match_data", xm)
  bus("error_max", "match_data", xm)
  down("match_data", "matches")
  add("matches", "predict_thermal_landscape",
      list(left("matches"), right("predict_thermal_landscape")))
  down("otm_splines", "predict_thermal_landscape")
  xm <- (right("doy")[1] + left("predict_thermal_landscape")[1]) / 2
  bus("doy", "predict_thermal_landscape", xm, into = "left")
  bus("mod", "predict_thermal_landscape", xm, into = "left")
  down("predict_thermal_landscape", "predicted")

  do.call(rbind, edges)
}
