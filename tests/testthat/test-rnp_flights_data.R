is_on_grid <- function(v, tile) all(abs(v / tile - round(v / tile)) < 1e-6)

test_that("flights are returned with correctly labelled columns", {
  fx <- write_flight_tiffs(withr::local_tempdir())
  flights <- rnp_flights_data(fx$path, fx$metadata, resolution = 1, verbose = FALSE)

  expect_named(flights, c("x", "y", "surf_temp", "year", "doy", "mod_start", "mod_end"))
  expect_true(all(flights$year == 2023))
  expect_true(all(flights$doy == 166))
  expect_setequal(unique(flights$mod_start), c(600, 720, 840))
  expect_setequal(unique(flights$mod_end), c(615, 735, 855))
  expect_true(all(flights$surf_temp > 25 & flights$surf_temp < 50))
})

test_that("all flights share one exact grid without gaps", {
  fx <- write_flight_tiffs(withr::local_tempdir())

  for (resolution in c(1, 1.44, 4)) {
    tile <- round(sqrt(resolution), 1)
    flights <- rnp_flights_data(fx$path, fx$metadata, resolution, verbose = FALSE)
    expect_true(is_on_grid(flights$x, tile))
    expect_true(is_on_grid(flights$y, tile))

    # each flight has one row per tile and no missing rows or columns
    by_flight <- split(flights[, c("x", "y")], flights$mod_start)
    for (f in by_flight) {
      expect_false(anyDuplicated(f) > 0)
      expect_equal(unique(round(diff(sort(unique(f$x))), 6)), tile)
      expect_equal(unique(round(diff(sort(unique(f$y))), 6)), tile)
      expect_equal(nrow(f), length(unique(f$x)) * length(unique(f$y)))
    }
    # flights at different native resolutions cover the same tiles
    tiles <- lapply(by_flight, function(f) sort(paste(f$x, f$y)))
    expect_identical(tiles[[1]], tiles[[2]])
    expect_identical(tiles[[1]], tiles[[3]])
  }
})

test_that("no-data zeros are not averaged into edge tiles", {
  fx <- write_flight_tiffs(withr::local_tempdir())
  flights <- rnp_flights_data(fx$path, fx$metadata, resolution = 1, verbose = FALSE)

  # the synthetic temperature field never falls below 30 in any flight
  expect_true(min(flights$surf_temp) >= 30 - 1e-6)

  # tiles fully inside the mapped area match the field at the tile centre
  flights <- flights[flights$x >= 500002 & flights$x <= 500018 &
                       flights$y >= 4000002 & flights$y <= 4000013, ]
  i <- (flights$mod_start - 480) / 120
  expected <- 30 + 5 * i + 3 * sin((flights$x - 500000) / 3) +
    2 * cos((flights$y - 4000000) / 4)
  expect_lt(max(abs(flights$surf_temp - expected)), 0.1)
})

test_that("metadata is matched by file name and other files are ignored", {
  fx <- write_flight_tiffs(withr::local_tempdir())
  file.create(file.path(fx$path, c("F01.tif.aux.xml", "F02.tfw", "a_notes.txt")))
  metadata <- fx$metadata[c(3, 1, 2), ]

  flights <- rnp_flights_data(fx$path, metadata, resolution = 1, verbose = FALSE)
  # in the fixture each flight is 5 degrees warmer than the previous one
  means <- as.vector(tapply(flights$surf_temp, flights$mod_start, mean))
  expect_equal(diff(means), c(5, 5), tolerance = 0.01)
})

test_that("metadata problems give clear errors", {
  fx <- write_flight_tiffs(withr::local_tempdir())

  expect_error(
    rnp_flights_data(fx$path, fx$metadata[-2, ], 1, verbose = FALSE),
    "no metadata found for flight\\(s\\): F02"
  )
  expect_error(
    rnp_flights_data(fx$path, rbind(fx$metadata, fx$metadata[1, ]), 1, verbose = FALSE),
    "duplicated `flight_id`"
  )
  bad <- fx$metadata
  bad$time_end[2] <- "1:03"
  expect_error(rnp_flights_data(fx$path, bad, 1, verbose = FALSE), "end after they start")
  bad <- fx$metadata
  bad$date <- "not a date"
  expect_error(rnp_flights_data(fx$path, bad, 1, verbose = FALSE), "incorrect `date`")
  expect_error(rnp_flights_data(fx$path, fx$metadata, 0.2), "resolution must be >= 0.5")
  expect_error(
    rnp_flights_data(withr::local_tempdir(), fx$metadata, 1),
    "no .tif files"
  )
})

test_that("dates in all three formats give the same flights", {
  fx <- write_flight_tiffs(withr::local_tempdir(), native_res = 0.1)
  md <- fx$metadata
  out <- lapply(c("06/15/2023", "15/06/2023", "2023/06/15"), function(d) {
    md$date <- d
    rnp_flights_data(fx$path, md, 1, verbose = FALSE)
  })
  expect_identical(out[[1]], out[[2]])
  expect_identical(out[[1]], out[[3]])
})

test_that("the tile side length is reported", {
  fx <- write_flight_tiffs(withr::local_tempdir(), native_res = 0.1)
  expect_message(
    rnp_flights_data(fx$path, fx$metadata, 1.5, verbose = TRUE),
    "tiles of 1.2 m side length"
  ) |> suppressMessages() |> utils::capture.output() |> invisible()
})
