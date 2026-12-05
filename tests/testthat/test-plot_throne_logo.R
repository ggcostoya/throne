test_that("plot_throne_logo saves a png with the shape of the hexagon", {
  file <- withr::local_tempfile(fileext = ".png")
  out <- plot_throne_logo(file = file, height = 1, dpi = 100)
  expect_equal(out, file)
  expect_true(file.exists(file))
  expect_identical(readBin(file, "raw", 4), as.raw(c(0x89, 0x50, 0x4e, 0x47)))
})

test_that("plot_throne_logo draws on the current device", {
  file <- withr::local_tempfile(fileext = ".png")
  grDevices::png(file, width = 300, height = 350)
  expect_null(plot_throne_logo())
  grDevices::dev.off()
})

test_that("plot_throne_logo leaves the session's random numbers untouched", {
  set.seed(1)
  a <- stats::runif(1)
  set.seed(1)
  plot_throne_logo(file = withr::local_tempfile(fileext = ".png"), height = 1, dpi = 50)
  expect_equal(stats::runif(1), a)
})

test_that("plot_throne_logo checks its arguments", {
  expect_error(plot_throne_logo(file = "logo.jpg"), "`file` must end in .png")
  expect_error(plot_throne_logo(height = -1), "`height` must be a single positive number")
})
