otm_params <- data.frame(
  otm_id = c("A", "B", "C"),
  base = c(20, 30, 25),
  amplitude = c(15, 5, 25),
  x = 0, y = 0
)

# 12 x 12 grid of 1 m tiles. With throne 1.0 most of these tiles shared an id
# (e.g. offsets (1, 12), (2, 6), (3, 4), ...) and were matched on pooled data.
grid_assignment <- function() {
  grid <- expand.grid(x = 500001:500012, y = 4000001:4000012)
  grid$otm_id <- c("A", "B", "C")[(grid$x + 2 * grid$y) %% 3 + 1]
  grid
}

test_that("every tile on a 1 m grid is matched using only its own data", {
  splines <- make_otm_splines(otm_params)
  grid <- grid_assignment()
  flights <- make_matched_flights(grid, splines)

  matches <- match_data(flights, splines, coverage_per = 0.9, verbose = FALSE)

  expect_equal(nrow(matches), nrow(grid))
  expect_named(matches, c("x", "y", "coverage", "error", "otm_id"))
  matches <- merge(matches, grid, by = c("x", "y"), suffixes = c("", "_true"))
  expect_identical(matches$otm_id, matches$otm_id_true)
  expect_true(all(matches$error < 1e-8))
})

test_that("a tile's error does not depend on any other tile", {
  splines <- make_otm_splines(otm_params)
  grid <- grid_assignment()
  flights <- make_matched_flights(grid, splines)

  # shift one tile by a known amount in every flight
  target <- flights$x == 500003 & flights$y == 4000004
  flights$op_temp[target] <- flights$op_temp[target] + 1.5

  matches <- match_data(flights, splines, coverage_per = 0.9, verbose = FALSE)
  is_target <- matches$x == 500003 & matches$y == 4000004
  expect_equal(matches$error[is_target], 1.5, tolerance = 1e-8)
  expect_true(all(matches$error[!is_target] < 1e-8))
})

test_that("tiles below the coverage threshold are excluded", {
  splines <- make_otm_splines(otm_params)
  grid <- grid_assignment()
  flights <- make_matched_flights(grid, splines)

  # remove one tile from two of the five flights (coverage 0.6)
  drop <- flights$x == 500005 & flights$y == 4000005 & flights$mod_start %in% c(480, 600)
  flights <- flights[!drop, ]

  matches <- match_data(flights, splines, coverage_per = 0.8, verbose = FALSE)
  expect_false(any(matches$x == 500005 & matches$y == 4000005))
  expect_equal(nrow(matches), nrow(grid) - 1)

  matches <- match_data(flights, splines, coverage_per = 0.6, verbose = FALSE)
  tile <- matches[matches$x == 500005 & matches$y == 4000005, ]
  expect_equal(tile$coverage, 0.6)
  expect_equal(tile$error, 0, tolerance = 1e-8)
})

test_that("low coverage warns instead of prompting", {
  splines <- make_otm_splines(otm_params)
  grid <- grid_assignment()
  flights <- make_matched_flights(grid, splines)
  flights <- flights[!(flights$x > 500004 & flights$mod_start == 480), ]

  expect_warning(
    match_data(flights, splines, coverage_per = 1, verbose = FALSE),
    "Coverage was >= 100% in only"
  )
})

test_that("matches above error_max are unassigned", {
  splines <- make_otm_splines(otm_params)
  grid <- grid_assignment()
  flights <- make_matched_flights(grid, splines)
  far <- flights$x == 500001
  flights$op_temp[far] <- flights$op_temp[far] + 50

  expect_warning(
    matches <- match_data(flights, splines, coverage_per = 0.9, error_max = 10,
                          verbose = FALSE),
    NA
  )
  expect_true(all(is.na(matches$otm_id[matches$x == 500001])))
  expect_true(all(is.na(matches$error[matches$x == 500001])))
  expect_false(anyNA(matches$otm_id[matches$x != 500001]))

  flights$op_temp[flights$x <= 500003] <- flights$op_temp[flights$x <= 500003] + 50
  expect_warning(
    match_data(flights, splines, coverage_per = 0.9, error_max = 10, verbose = FALSE),
    "could not be assigned"
  )
})

test_that("surf_temp is used when op_temp is absent", {
  splines <- make_otm_splines(otm_params)
  grid <- grid_assignment()
  flights <- make_matched_flights(grid, splines)
  names(flights)[names(flights) == "op_temp"] <- "surf_temp"

  expect_warning(
    matches <- match_data(flights, splines, coverage_per = 0.9, verbose = FALSE),
    "surf_temp"
  )
  expect_true(all(matches$error < 1e-8))

  flights$surf_temp <- NULL
  expect_error(match_data(flights, splines, verbose = FALSE), "No column")
})

test_that("OTM-days without a spline are treated as missing", {
  splines <- make_otm_splines(otm_params, doys = c(166, 167))
  grid <- grid_assignment()
  flights <- rbind(
    make_matched_flights(grid, splines, fixture_flights(doy = 166)),
    make_matched_flights(grid, splines, fixture_flights(doy = 167))
  )
  splines$spline[splines$otm_id == "C" & splines$doy == 167] <- list(NA)

  matches <- match_data(flights, splines, coverage_per = 0.9, verbose = FALSE)
  matches <- merge(matches, grid, by = c("x", "y"), suffixes = c("", "_true"))
  expect_identical(matches$otm_id, matches$otm_id_true)
})

test_that("ties go to the first otm_id in alphabetical order", {
  twins <- data.frame(otm_id = c("Z", "M"), base = 25, amplitude = 10, x = 0, y = 0)
  splines <- make_otm_splines(twins)
  grid <- data.frame(x = 1:3, y = 1, otm_id = "Z")
  flights <- make_matched_flights(grid, splines)

  matches <- match_data(flights, splines, coverage_per = 0.9, verbose = FALSE)
  expect_true(all(matches$otm_id == "M"))
})

test_that("invalid arguments are rejected", {
  splines <- make_otm_splines(otm_params)
  flights <- make_matched_flights(grid_assignment(), splines)
  expect_error(match_data(flights, splines, coverage_per = 2), "coverage_per")
  expect_error(match_data(flights, splines, error_max = -1), "error_max")
})
