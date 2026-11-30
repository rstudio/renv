
test_that("output that is turned off is written to the debug log", {

  logfile <- renv_scope_tempfile("renv-log-")
  renv_scope_binding(the, "log_level", 1L)
  renv_scope_binding(the, "log_file", logfile)
  renv_scope_binding(the, "log_scopes", NULL)
  renv_scope_options(renv.verbose = FALSE, renv.caution.verbose = FALSE)

  output <- capture.output({
    writef("writef: %s", "hello")
    printf("printf: %s", "hello")
    caution("caution: %s", "hello")
  })

  expect_equal(output, character())

  contents <- readLines(logfile)
  expect_length(contents, 3L)
  expect_match(contents[[1L]], "output: writef: hello", fixed = TRUE)
  expect_match(contents[[2L]], "output: printf: hello", fixed = TRUE)
  expect_match(contents[[3L]], "output: caution: hello", fixed = TRUE)

})

test_that("output that is turned off is dropped when the debug log is off", {

  logfile <- renv_scope_tempfile("renv-log-")
  renv_scope_binding(the, "log_level", 4L)
  renv_scope_binding(the, "log_file", logfile)
  renv_scope_binding(the, "log_scopes", NULL)
  renv_scope_options(renv.verbose = FALSE, renv.caution.verbose = FALSE)

  output <- capture.output({
    writef("writef: %s", "hello")
    printf("printf: %s", "hello")
    caution("caution: %s", "hello")
  })

  expect_equal(output, character())
  expect_false(file.exists(logfile))

})

test_that("output that is turned on is printed, and not logged", {

  logfile <- renv_scope_tempfile("renv-log-")
  renv_scope_binding(the, "log_level", 1L)
  renv_scope_binding(the, "log_file", logfile)
  renv_scope_binding(the, "log_scopes", NULL)
  renv_scope_options(renv.verbose = TRUE, renv.caution.verbose = TRUE)

  output <- capture.output({
    writef("writef: %s", "hello")
    printf("printf: %s\n", "hello")
    caution("caution: %s", "hello")
  })

  expect_equal(output, c("writef: hello", "printf: hello", "caution: hello"))
  expect_false(file.exists(logfile))

})
