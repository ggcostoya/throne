## Synthetic fixtures with known answers ##

# Daily operative temperature curve of a synthetic OTM: a sine wave peaking at
# 13:00 whose amplitude and baseline depend on the OTM.
otm_curve <- function(mod, base, amplitude) {
  base + amplitude * sin(pi * (mod - 420) / 720)
}

# Nested otm_splines tibble, in the format returned by gen_otm_splines(), for
# OTMs described by `params` (columns otm_id, base, amplitude, x, y) on the
# given days.
make_otm_splines <- function(params, year = 2023, doys = 166) {
  mod <- seq(360, 1200, by = 10)
  rows <- expand.grid(i = seq_len(nrow(params)), doy = doys)
  tibble::tibble(
    otm_id = params$otm_id[rows$i],
    year = year,
    doy = rows$doy,
    x = params$x[rows$i],
    y = params$y[rows$i],
    spline = lapply(rows$i, function(i) {
      stats::smooth.spline(mod, otm_curve(mod, params$base[i], params$amplitude[i]),
                           nknots = 40)
    })
  )
}

# Flight times (in minutes of the day) used by the matching fixtures
fixture_flights <- function(year = 2023, doy = 166) {
  data.frame(
    year = year,
    doy = doy,
    mod_start = c(480, 600, 720, 840, 960),
    mod_end = c(490, 610, 730, 850, 970)
  )
}

# Mean predicted temperature of an OTM during a flight, computed the same way
# as throne: the spline averaged over every minute of the flight
mean_flight_temp <- function(spline, mod_start, mod_end) {
  mean(stats::predict(spline, mod_start:mod_end)$y)
}

# Flights data on a whole-metre grid in which every tile copies one OTM exactly.
# `assignment` is a data frame with columns x, y and otm_id.
make_matched_flights <- function(assignment, otm_splines, flights = fixture_flights()) {
  rows <- lapply(seq_len(nrow(flights)), function(f) {
    spl <- otm_splines[otm_splines$year == flights$year[f] &
                         otm_splines$doy == flights$doy[f], ]
    temps <- vapply(spl$spline, mean_flight_temp, numeric(1),
                    mod_start = flights$mod_start[f], mod_end = flights$mod_end[f])
    names(temps) <- spl$otm_id
    data.frame(
      x = assignment$x,
      y = assignment$y,
      year = flights$year[f],
      doy = flights$doy[f],
      mod_start = flights$mod_start[f],
      mod_end = flights$mod_end[f],
      op_temp = unname(temps[assignment$otm_id])
    )
  })
  do.call(rbind, rows)
}

# Synthetic orthomosaics. Each flight covers the same ground at its own native
# resolution, has a border of zeros (no data, as in Pix4D exports) and a smooth
# surface temperature field. Returns the folder and the metadata.
write_flight_tiffs <- function(dir,
                               native_res = c(0.07, 0.09, 0.11),
                               xmin = 500000, ymin = 4000000,
                               width = 20, height = 15,
                               crs = "EPSG:32612") {
  dir.create(dir, showWarnings = FALSE, recursive = TRUE)
  ids <- sprintf("F%02d", seq_along(native_res))
  for (i in seq_along(native_res)) {
    r <- terra::rast(
      xmin = xmin, xmax = xmin + width, ymin = ymin, ymax = ymin + height,
      resolution = native_res[i], crs = crs
    )
    xy <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
    temp <- 30 + 5 * i + 3 * sin((xy[, 1] - xmin) / 3) + 2 * cos((xy[, 2] - ymin) / 4)
    # no-data border of 1.2 m on every side. Its edge is kept at least 0.2 m
    # (more than one native pixel) away from the tile edges of 1, 1.2 and 2 m
    # grids, so every flight covers exactly the same tiles.
    edge <- xy[, 1] < xmin + 1.2 | xy[, 1] > xmin + width - 1.2 |
      xy[, 2] < ymin + 1.2 | xy[, 2] > ymin + height - 1.2
    temp[edge] <- 0
    terra::values(r) <- temp
    terra::writeRaster(r, file.path(dir, paste0(ids[i], ".tif")), overwrite = TRUE)
  }
  metadata <- data.frame(
    flight_id = ids,
    date = "06/15/2023",
    time_start = sprintf("%02d:00", 8 + 2 * seq_along(ids)),
    time_end = sprintf("%02d:15", 8 + 2 * seq_along(ids))
  )
  list(path = dir, metadata = metadata)
}
