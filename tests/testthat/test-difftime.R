
test_that("short time formats name the unit the number is in", {

  # the formatters return a placeholder while tests are running
  renv_scope_envvars(TESTTHAT = NULL)

  # https://github.com/rstudio/renv/issues/2616
  expect_equal(renv_difftime_format_short(as.difftime(0.05, units = "secs")), "50ms")
  expect_equal(renv_difftime_format_short(as.difftime(0.001, units = "secs")), "1.0ms")

  expect_equal(renv_difftime_format_short(as.difftime(0.28, units = "secs")), "0.28s")
  expect_equal(renv_difftime_format_short(as.difftime(5, units = "secs")), "5.0s")
  expect_equal(renv_difftime_format_short(as.difftime(72, units = "secs")), "72s")

  # only times in seconds are converted to milliseconds
  expect_equal(renv_difftime_format_short(as.difftime(0.05, units = "mins")), "0.05m")
  expect_equal(renv_difftime_format_short(as.difftime(1.2, units = "hours")), "1.2h")

})
