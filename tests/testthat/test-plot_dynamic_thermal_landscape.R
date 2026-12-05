test_that("plot_dynamic_thermal_landscape() writes an animated GIF", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("gifski")

  prediction <- data.frame(
    x = rep(1:4, times = 8), y = rep(rep(1:2, each = 4), times = 4),
    doy = 237, mod = rep(c(360, 600, 840, 1080), each = 8),
    pred_op_temp = seq(10, 50, length.out = 32)
  )
  gif <- withr::local_tempfile(fileext = ".gif")

  out <- plot_dynamic_thermal_landscape(prediction, gif, width = 2, height = 2,
                                        dpi = 40, progress = FALSE)
  expect_identical(out, gif)
  expect_true(file.exists(gif))
  bytes <- readBin(gif, "raw", 6)
  expect_identical(rawToChar(bytes), "GIF89a")
})

test_that("frames work without a doy column and with NA mods", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("gifski")

  prediction <- data.frame(x = rep(1:2, 3), y = 1, mod = c(60, 60, 120, 120, NA, NA),
                           pred_op_temp = c(10, 12, 20, 22, NA, NA))
  gif <- withr::local_tempfile(fileext = ".gif")
  expect_no_error(
    plot_dynamic_thermal_landscape(prediction, gif, width = 2, height = 2,
                                   dpi = 40, progress = FALSE)
  )
  expect_true(file.exists(gif))
})

test_that("invalid input gives informative errors", {
  skip_if_not_installed("ggplot2")
  skip_if_not_installed("gifski")

  gif <- withr::local_tempfile(fileext = ".gif")
  ok <- data.frame(x = 1, y = 1, mod = 60, pred_op_temp = 20)
  expect_error(plot_dynamic_thermal_landscape(ok), "`file` must be")
  expect_error(plot_dynamic_thermal_landscape(data.frame(x = 1, y = 1), gif),
               "must have the columns")
  expect_error(plot_dynamic_thermal_landscape(ok, gif, fps = 0), "`fps`")
  expect_error(plot_dynamic_thermal_landscape(ok[0, ], gif), "no rows")
})

test_that("values outside `limits` are squished to its ends", {
  expect_equal(throne:::scales_squish(c(-5, 5, 50), c(0, 40)), c(0, 5, 40))
})
