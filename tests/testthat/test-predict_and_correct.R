two_year_splines <- function() {
  rbind(
    make_otm_splines(data.frame(otm_id = "A", base = 20, amplitude = 10, x = 1, y = 1),
                     year = 2023, doys = 166:167),
    make_otm_splines(data.frame(otm_id = "A", base = 40, amplitude = 10, x = 1, y = 1),
                     year = 2024, doys = 166:167)
  )
}

test_that("predictions use the spline of the requested year", {
  splines <- two_year_splines()
  matches <- data.frame(x = 1:2, y = 1, coverage = 1, error = 0, otm_id = "A")

  expect_error(predict_thermal_landscape(matches, splines, doy = 166, mod = 780),
               "more than one year")
  expect_error(predict_thermal_landscape(matches, splines, 166, 780, year = 2025),
               "`year` must be one of")

  p23 <- predict_thermal_landscape(matches, splines, 166, 780, year = 2023)
  p24 <- predict_thermal_landscape(matches, splines, 166, 780, year = 2024)
  expect_equal(p23$pred_op_temp, rep(30, 2), tolerance = 0.01)
  expect_equal(p24$pred_op_temp, rep(50, 2), tolerance = 0.01)

  one_year <- splines[splines$year == 2023, ]
  expect_equal(predict_thermal_landscape(matches, one_year, 166, 780), p23)
})

test_that("mod and doy are validated", {
  splines <- two_year_splines()[1:2, ]
  matches <- data.frame(x = 1, y = 1, coverage = 1, error = 0, otm_id = "A")
  expect_error(predict_thermal_landscape(matches, splines, 166, 1500), "outside day range")
  expect_error(predict_thermal_landscape(matches, splines, 166, -5), "outside day range")
  expect_error(predict_thermal_landscape(matches, splines, 170, 780), "not available")
})

test_that("predictions outside the recording window are removed", {
  splines <- two_year_splines()[1:2, ] # splines cover 360-1200 on both days
  matches <- data.frame(x = 1, y = 1, coverage = 1, error = 0, otm_id = "A")
  expect_message(
    p <- predict_thermal_landscape(matches, splines, doy = 166:167, mod = c(300, 780, 1300)),
    "were removed"
  )
  # splines are not extrapolated before or after the recordings of any day
  expect_equal(p$doy, c(166, 167))
  expect_equal(p$mod, c(780, 780))
})

test_that("flight correction recovers operative temperatures and respects year", {
  otms <- data.frame(otm_id = c("A", "B", "C"), base = c(20, 30, 25),
                     amplitude = c(15, 5, 25), x = c(2, 5, 8), y = c(3, 6, 9))
  splines <- rbind(
    make_otm_splines(otms, year = 2023, doys = 166),
    # same OTMs, days and positions but a different year that must be ignored
    make_otm_splines(transform(otms, base = base + 30), year = 2024, doys = 166)
  )
  splines$spline[splines$otm_id == "C" & splines$year == 2024] <- list(NA)

  grid <- expand.grid(x = 1:10, y = 1:10)
  grid$otm_id <- c("A", "B", "C")[(grid$x + grid$y) %% 3 + 1]
  grid$otm_id[grid$x == 2 & grid$y == 3] <- "A"
  grid$otm_id[grid$x == 5 & grid$y == 6] <- "B"
  grid$otm_id[grid$x == 8 & grid$y == 9] <- "C"
  truth <- make_matched_flights(grid, splines[splines$year == 2023, ])

  # surface temperature is a linear function of operative temperature
  flights <- truth
  flights$surf_temp <- 3 + 0.8 * flights$op_temp
  flights$op_temp <- NULL

  corrected <- correct_flights_data(flights, splines, time_correction = FALSE,
                                    flight_specific_correction = FALSE)
  corrected <- merge(corrected, truth, by = c("x", "y", "year", "doy", "mod_start", "mod_end"))
  expect_equal(corrected$op_temp.x, corrected$op_temp.y, tolerance = 1e-6)

  raw <- eval_flights_correction(flights, splines)
  expect_equal(nrow(raw), 3 * 5)
  summ <- suppressMessages(eval_flights_correction(flights, splines, summary = TRUE))
  expect_equal(nrow(summ), 5)
  expect_true("mean_bias" %in% names(summ))
})
