test_that("startup message shows the version, guide and citation", {
  msg <- throne:::startup_message(colour = FALSE)
  expect_match(msg, paste("throne", utils::packageVersion("throne")), fixed = TRUE)
  expect_match(msg, "https://ggcostoya.github.io/throne/", fixed = TRUE)
  expect_match(msg, "citation(\"throne\")", fixed = TRUE)
  expect_false(grepl("\033", msg, fixed = TRUE))
})

test_that("startup message is coloured only when asked", {
  expect_true(grepl("\033[38;5;", throne:::startup_message(colour = TRUE), fixed = TRUE))
})

test_that("NO_COLOR turns colours off", {
  withr::local_envvar(NO_COLOR = "1")
  expect_false(throne:::use_colour())
})
