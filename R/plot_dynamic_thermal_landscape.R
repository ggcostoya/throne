#' Animate a predicted thermal landscape as a GIF
#'
#' Turns a thermal landscape predicted at several moments in time (the output of
#' [predict_thermal_landscape()]) into an animated GIF, one frame per day of the
#' year and minute of the day. All frames share one colour scale, so colours
#' compare across time.
#'
#' @param prediction A data frame from [predict_thermal_landscape()], with columns
#'   `x`, `y`, `mod`, `pred_op_temp` and, optionally, `doy`.
#' @param file Path of the GIF to write.
#' @param fps Frames per second.
#' @param width,height Size of each frame, in inches.
#' @param dpi Resolution, in dots per inch. The GIF is `width * dpi` by
#'   `height * dpi` pixels.
#' @param limits Range of the colour scale, in °C. By default the range of
#'   `pred_op_temp` across all frames.
#' @param title Optional title shown above the landscape in every frame.
#' @param loop Should the GIF loop forever?
#' @param base_family Font family. By default `"Assistant"` if installed (and
#'   the `ragg` package is available), otherwise `"sans"`.
#' @param progress Show a progress bar while rendering frames?
#'
#' @return The path of the GIF, invisibly.
#'
#' @details Requires the `ggplot2` and `gifski` packages. Frames are drawn with
#'   the `ragg` device when it is installed, which supports system fonts.
#'
#' @seealso [predict_thermal_landscape()] to obtain `prediction`.
#'
#' @examples
#' if (requireNamespace("ggplot2", quietly = TRUE) &&
#'     requireNamespace("gifski", quietly = TRUE)) {
#'   splines <- gen_otm_splines(throne::otms_data, knot_p = 0.1, verbose = FALSE)
#'   prediction <- predict_thermal_landscape(throne::matches, splines, doy = 237,
#'                                           mod = seq(6 * 60, 18 * 60, by = 120))
#'   gif <- plot_dynamic_thermal_landscape(prediction,
#'                                         file.path(tempdir(), "landscape.gif"),
#'                                         dpi = 72)
#' }
#'
#' @md
#' @export
plot_dynamic_thermal_landscape <- function(prediction, file,
                                           fps = 6, width = 6, height = 6,
                                           dpi = 200, limits = NULL,
                                           title = NULL, loop = TRUE,
                                           base_family = NULL,
                                           progress = interactive()) {

  for (pkg in c("ggplot2", "gifski")) {
    if (!requireNamespace(pkg, quietly = TRUE)) {
      stop("`plot_dynamic_thermal_landscape()` requires the ", pkg,
           " package. Install it with install.packages(\"", pkg, "\").",
           call. = FALSE)
    }
  }
  if (missing(file) || !is.character(file) || length(file) != 1) {
    stop("`file` must be the path of the GIF to write, e.g. \"landscape.gif\".",
         call. = FALSE)
  }
  needed <- c("x", "y", "mod", "pred_op_temp")
  missing <- setdiff(needed, names(prediction))
  if (length(missing) > 0) {
    stop("`prediction` must have the columns ", paste(needed, collapse = ", "),
         " (as returned by predict_thermal_landscape()); missing: ",
         paste(missing, collapse = ", "), ".", call. = FALSE)
  }
  if (!is.numeric(fps) || length(fps) != 1 || fps <= 0 || fps > 100) {
    stop("`fps` must be a single number between 0 and 100.", call. = FALSE)
  }

  prediction <- as.data.frame(prediction)
  prediction <- prediction[!is.na(prediction$mod), ]
  if (nrow(prediction) == 0) stop("`prediction` has no rows.", call. = FALSE)
  if (!"doy" %in% names(prediction)) prediction$doy <- NA_integer_

  # one frame per doy and mod, in time order
  frames <- unique(prediction[, c("doy", "mod")])
  frames <- frames[order(frames$doy, frames$mod), ]
  limits <- limits %||% range(prediction$pred_op_temp, na.rm = TRUE)

  use_ragg <- requireNamespace("ragg", quietly = TRUE)
  base_family <- base_family %||%
    if (use_ragg) font_or("Assistant", "sans") else "sans"

  # fixed extent so the landscape does not jump between frames
  xr <- range(prediction$x)
  yr <- range(prediction$y)

  px_w <- round(width * dpi)
  px_h <- round(height * dpi)
  tmp <- tempfile("throne_frames_")
  dir.create(tmp)
  on.exit(unlink(tmp, recursive = TRUE), add = TRUE)
  pngs <- file.path(tmp, sprintf("frame_%04d.png", seq_len(nrow(frames))))

  ink <- "#1d1730"
  muted <- "#6b6478"
  pb <- if (progress) utils::txtProgressBar(0, nrow(frames), style = 3)

  for (i in seq_len(nrow(frames))) {
    d <- frames$doy[i]
    m <- frames$mod[i]
    frame <- prediction[prediction$mod == m &
                          (is.na(d) | prediction$doy %in% d), ]
    label <- sprintf("%02d:%02d", m %/% 60, round(m %% 60))
    day <- if (is.na(d)) NULL else paste("Day", d)

    p <- ggplot2::ggplot(frame, ggplot2::aes(x = .data$x, y = .data$y,
                                             fill = .data$pred_op_temp)) +
      ggplot2::geom_raster() +
      ggplot2::scale_fill_viridis_c(
        option = "magma", limits = limits, oob = scales_squish,
        na.value = "transparent", name = "Operative\ntemperature (\u00b0C)"
      ) +
      ggplot2::coord_equal(xlim = xr, ylim = yr, expand = TRUE) +
      ggplot2::labs(title = label, subtitle = paste(c(day, title), collapse = "  \u00b7  ")) +
      ggplot2::theme_void(base_family = base_family, base_size = 13) +
      ggplot2::theme(
        plot.background = ggplot2::element_rect(fill = "white", colour = NA),
        plot.title = ggplot2::element_text(colour = ink, face = "bold",
                                           size = ggplot2::rel(2.1),
                                           margin = ggplot2::margin(b = 2)),
        plot.subtitle = ggplot2::element_text(colour = muted,
                                              margin = ggplot2::margin(b = 8)),
        legend.title = ggplot2::element_text(colour = ink, size = ggplot2::rel(0.85)),
        legend.text = ggplot2::element_text(colour = muted),
        legend.key.height = ggplot2::unit(2.2, "lines"),
        plot.margin = ggplot2::margin(14, 14, 14, 14)
      )

    if (use_ragg) {
      ragg::agg_png(pngs[i], width = px_w, height = px_h, res = dpi,
                    background = "white")
    } else {
      grDevices::png(pngs[i], width = px_w, height = px_h, res = dpi,
                     bg = "white")
    }
    print(p)
    grDevices::dev.off()
    if (!is.null(pb)) utils::setTxtProgressBar(pb, i)
  }
  if (!is.null(pb)) close(pb)

  gifski::gifski(pngs, gif_file = file, width = px_w, height = px_h,
                 delay = 1 / fps, loop = loop, progress = FALSE)
  invisible(file)
}

# keep values outside `limits` at the ends of the scale (as scales::squish)
scales_squish <- function(x, range = c(0, 1), only.finite = TRUE) {
  x[x < range[1]] <- range[1]
  x[x > range[2]] <- range[2]
  x
}
