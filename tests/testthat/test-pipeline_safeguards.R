## Safeguards against silent errors along the pipeline ##

test_that("splines are not used outside the minutes an OTM recorded", {
  mod <- c(seq(360, 600, by = 10), seq(900, 1200, by = 10)) # gap from 600 to 900
  spline <- stats::smooth.spline(mod, otm_curve(mod, 20, 10), nknots = 30)

  expect_equal(throne:::in_spline_range(spline, c(300, 355, 480, 750, 1205, 1300)),
               c(FALSE, TRUE, TRUE, FALSE, TRUE, FALSE))
  expect_true(is.na(throne:::mean_spline_temp(spline, 700, 710)))
  expect_false(is.na(throne:::mean_spline_temp(spline, 480, 490)))
  expect_true(is.na(throne:::mean_spline_temp(NA, 480, 490)))

  # predictions in the gap are removed too
  splines <- tibble::tibble(otm_id = "A", year = 2023, doy = 166, x = 1, y = 1,
                            spline = list(spline))
  matches <- data.frame(x = 1, y = 1, coverage = 1, error = 0, otm_id = "A")
  expect_message(p <- predict_thermal_landscape(matches, splines, 166, c(480, 750, 1000)),
                 "were removed")
  expect_equal(p$mod, c(480, 1000))
})

test_that("gen_otm_splines copes with duplicated minutes and checks knot_p", {
  otm_data <- data.frame(otm_id = "A", year = 2023, doy = 166,
                         mod = c(400, 400, seq(410, 1000, by = 10)), op_temp = NA)
  otm_data$op_temp <- otm_curve(otm_data$mod, 20, 10)

  splines <- gen_otm_splines(otm_data, knot_p = 1, verbose = FALSE)
  expect_s3_class(splines$spline[[1]], "smooth.spline")
  expect_error(gen_otm_splines(otm_data, verbose = FALSE), "single number")
  expect_error(gen_otm_splines(otm_data, knot_p = 2, verbose = FALSE), "between 0 & 1")
})

# OTMs A, B and C on a 10 x 10 grid of tiles, each tile copying one OTM, with
# surface temperature a linear function of operative temperature
linear_flights <- function(){
  otms <- data.frame(otm_id = c("A", "B", "C"), base = c(20, 30, 25),
                     amplitude = c(15, 5, 25), x = c(2, 5, 8), y = c(3, 6, 9))
  splines <- make_otm_splines(otms)
  grid <- expand.grid(x = 1:10, y = 1:10)
  grid$otm_id <- c("A", "B", "C")[(grid$x + grid$y) %% 3 + 1]
  grid$otm_id[grid$x == 2 & grid$y == 3] <- "A"
  grid$otm_id[grid$x == 5 & grid$y == 6] <- "B"
  grid$otm_id[grid$x == 8 & grid$y == 9] <- "C"
  truth <- make_matched_flights(grid, splines)
  flights <- truth
  flights$surf_temp <- 3 + 0.8 * flights$op_temp
  flights$op_temp <- NULL
  list(splines = splines, truth = truth, flights = flights)
}

test_that("OTMs outside the flights are dropped with a warning", {
  d <- linear_flights()
  far <- make_otm_splines(data.frame(otm_id = "D", base = 20, amplitude = 5,
                                     x = 500, y = 3))
  expect_warning(pairs <- eval_flights_correction(d$flights, rbind(d$splines, far)),
                 "more than one tile away from the flights were dropped: D")
  expect_equal(nrow(pairs), 3 * 5)
})

test_that("both calibrations recover operative temperatures and keep the model", {
  d <- linear_flights()
  for(calibration in c("inverse", "direct")){
    corrected <- correct_flights_data(d$flights, d$splines, time_correction = FALSE,
                                      flight_specific_correction = FALSE,
                                      calibration = calibration)
    expect_s3_class(attr(corrected, "correction_model"), "lm")
    both <- merge(corrected, d$truth, by = c("x", "y", "year", "doy", "mod_start", "mod_end"))
    expect_equal(both$op_temp.x, both$op_temp.y, tolerance = 1e-6)
  }
  expect_error(correct_flights_data(d$flights, d$splines, FALSE,
                                    flight_specific_correction = FALSE,
                                    calibration = "other"),
               "`calibration` must be")
})

test_that("flights without recording OTMs warn instead of silently becoming NA", {
  d <- linear_flights()
  late <- d$flights[d$flights$mod_start == 960, ]
  late$mod_start <- 1300 # after the OTMs stopped recording (1200)
  late$mod_end <- 1310
  flights <- rbind(d$flights, late)

  expect_warning(
    corrected <- correct_flights_data(flights, d$splines, time_correction = TRUE,
                                      time_correction_metric = "mean",
                                      flight_specific_correction = FALSE),
    "1 flight\\(s\\) had no tiles with recording OTMs"
  )
  expect_true(all(is.na(corrected$op_temp[corrected$mod_start == 1300])))
  expect_false(anyNA(corrected$op_temp[corrected$mod_start != 1300]))
})

test_that("orthomosaics in longitude/latitude are refused", {
  dir <- withr::local_tempdir()
  r <- terra::rast(xmin = -111.001, xmax = -111, ymin = 33.5, ymax = 33.501,
                   resolution = 0.0001, crs = "EPSG:4326")
  terra::values(r) <- 30
  terra::writeRaster(r, file.path(dir, "F01.tif"))
  metadata <- data.frame(flight_id = "F01", date = "06/15/2023",
                         time_start = "10:00", time_end = "10:15")
  expect_error(rnp_flights_data(dir, metadata, resolution = 1, verbose = FALSE),
               "longitude/latitude")
})

test_that("match_data shows its defaults", {
  expect_equal(formals(match_data)$coverage_per, 0.9)
  expect_equal(formals(match_data)$error_max, 100)
})
