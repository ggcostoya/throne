otm_metadata <- function(ids) {
  data.frame(
    otm_id = ids,
    microhabitat = "rock",
    latitude = 33.5,
    longitude = -111.0
  )
}

write_otm_csv <- function(dir, id, datetimes, temps, separate = FALSE) {
  if (separate) {
    parts <- do.call(rbind, strsplit(datetimes, " "))
    d <- data.frame(date = parts[, 1], time = parts[, 2], temp = temps)
  } else {
    d <- data.frame(datetime = datetimes, temp = temps)
  }
  utils::write.csv(d, file.path(dir, paste0(id, ".csv")), row.names = FALSE)
}

test_that("date-times with and without seconds are read correctly", {
  dir <- withr::local_tempdir()
  write_otm_csv(dir, "O1", c("06/15/2023 13:30", "06/15/2023 13:45"), c(30, 31))
  write_otm_csv(dir, "O2", c("06/15/2023 13:30:00", "06/16/2023 01:45:00 PM"), c(32, 33))
  file.create(file.path(dir, "readme.txt"))

  otms <- rnp_otms_data(dir, date_col = 1, op_temp_col = 2,
                        metadata = otm_metadata(c("O1", "O2")), verbose = FALSE)
  otms <- otms[order(otms$otm_id, otms$doy, otms$mod), ]
  expect_equal(otms$year, rep(2023, 4))
  expect_equal(otms$doy, c(166, 166, 166, 167))
  expect_equal(otms$mod, c(810, 825, 810, 825))
  expect_equal(otms$op_temp, c(30, 31, 32, 33))
  expect_true(all(c("x", "y", "microhabitat") %in% names(otms)))
})

test_that("separate date and time columns are read correctly", {
  dir <- withr::local_tempdir()
  write_otm_csv(dir, "O1", c("06/15/2023 13:30:00", "06/16/2023 08:05"), c(30, 31),
                separate = TRUE)

  otms <- rnp_otms_data(dir, date_col = 1, time_col = 2, op_temp_col = 3,
                        metadata = otm_metadata("O1"), verbose = FALSE)
  expect_equal(otms$doy, c(166, 167))
  expect_equal(otms$mod, c(810, 485))
})

test_that("a single file can be read and missing metadata warns", {
  dir <- withr::local_tempdir()
  write_otm_csv(dir, "O1", "06/15/2023 13:30", 30)
  write_otm_csv(dir, "O2", "06/15/2023 13:30", 31)

  otms <- rnp_otms_data(file.path(dir, "O2.csv"), date_col = 1, op_temp_col = 2,
                        metadata = otm_metadata(c("O1", "O2")), verbose = FALSE)
  expect_equal(otms$otm_id, "O2")

  expect_warning(
    otms <- rnp_otms_data(dir, date_col = 1, op_temp_col = 2,
                          metadata = otm_metadata("O1"), verbose = FALSE),
    "no metadata found for OTM\\(s\\), they will be dropped: O2"
  )
  expect_equal(unique(otms$otm_id), "O1")
})

test_that("splines are NA for days with too few measurements", {
  otm_data <- data.frame(
    otm_id = "O1", year = 2023,
    doy = c(rep(166, 100), rep(167, 3)),
    mod = c(seq(400, 1390, by = 10), 600, 610, 620),
    op_temp = c(30 + sin(seq(400, 1390, by = 10) / 200), 30, 31, 32)
  )
  expect_message(
    splines <- gen_otm_splines(otm_data, knot_p = 0.5),
    "1 OTM-day\\(s\\) had too few measurements"
  ) |> suppressMessages() |> utils::capture.output() |> invisible()
  expect_s3_class(splines$spline[[which(splines$doy == 166)]], "smooth.spline")
  expect_true(is.na(splines$spline[[which(splines$doy == 167)]]))
  expect_silent(gen_otm_splines(otm_data[otm_data$doy == 166, ], 0.5, verbose = FALSE))
})

test_that("OTM coordinates are projected to one UTM zone in either hemisphere", {
  dir <- withr::local_tempdir()
  write_otm_csv(dir, "O1", "06/15/2023 13:30", 30)
  write_otm_csv(dir, "O2", "06/15/2023 13:30", 31)

  # two OTMs on either side of the boundary between UTM zones 11 and 12
  north <- data.frame(otm_id = c("O1", "O2"), latitude = 39.87,
                      longitude = c(-114.001, -113.999))
  otms <- rnp_otms_data(dir, date_col = 1, op_temp_col = 2, metadata = north,
                        verbose = FALSE)
  expected <- terra::geom(terra::project(
    terra::vect(data.frame(lon = north$longitude, lat = north$latitude),
                geom = c("lon", "lat"), crs = "+proj=longlat"),
    "+proj=utm +zone=12 +datum=WGS84 +units=m"))
  expect_equal(otms$x[order(otms$otm_id)], expected[, "x"])
  expect_equal(otms$y[order(otms$otm_id)], expected[, "y"])
  expect_equal(diff(otms$x[order(otms$otm_id)]), 171, tolerance = 0.01)

  south <- data.frame(otm_id = c("O1", "O2"), latitude = -33.9, longitude = 18.4)
  otms <- rnp_otms_data(dir, date_col = 1, op_temp_col = 2, metadata = south,
                        verbose = FALSE)
  expect_true(all(otms$y > 6e6 & otms$y < 1e7)) # false northing of the south
})

test_that("day-first and year-first dates are read when month-first fails", {
  dir <- withr::local_tempdir()
  write_otm_csv(dir, "O1", c("15/06/2023 13:30", "16/06/2023 08:05"), c(30, 31))
  write_otm_csv(dir, "O2", c("2023/06/15 13:30", "2023/06/16 08:05"), c(30, 31))

  otms <- rnp_otms_data(dir, date_col = 1, op_temp_col = 2,
                        metadata = otm_metadata(c("O1", "O2")), verbose = FALSE)
  otms <- otms[order(otms$otm_id, otms$doy), ]
  expect_equal(otms$doy, c(166, 167, 166, 167))
  expect_equal(otms$mod, c(810, 485, 810, 485))
})

test_that("non-numeric temperatures give an informative error", {
  dir <- withr::local_tempdir()
  write_otm_csv(dir, "O1", c("06/15/2023 13:30", "06/15/2023 13:45"), c("30,5", "31,0"))

  expect_error(
    rnp_otms_data(dir, date_col = 1, op_temp_col = 2,
                  metadata = otm_metadata("O1"), verbose = FALSE),
    "non-numeric temperature\\(s\\) in O1.csv \\(e.g., '30,5'\\)"
  )
})
