
# the lookups made during one call to renv share a dynamic scope, but each one
# made from a test would get a scope of its own. this begins a scope lasting as
# long as 'scope' does, to stand in for a call
renv_tests_scope_dynamic <- function(scope = parent.frame()) {
  renv_dynamic_reset()
  the$dynamic_envir <- renv_dynamic_envir(scope)
}

# https://github.com/rstudio/renv/issues/2577
test_that("the P3M database is downloaded at most once per call", {

  root <- renv_scope_tempfile("renv-p3m-")
  renv_scope_envvars(RENV_PATHS_P3M = root)
  renv_scope_binding(the, "p3m_database_unreachable", FALSE)

  urls <- character()
  local_mocked_bindings(download = function(url, destfile, ...) {
    urls <<- c(urls, url)
    saveRDS(list(), file = destfile)
    invisible(destfile)
  })

  # there is no database yet, so the first lookup downloads it
  renv_tests_scope_dynamic()
  renv_p3m_database_refresh(explicit = FALSE)
  expect_identical(urls, renv_p3m_database_url())

  # later lookups in the same call use that copy
  renv_p3m_database_refresh(explicit = FALSE)
  renv_p3m_database_refresh(explicit = FALSE)
  expect_length(urls, 1L)

  # so does the next call, as the copy is still current
  renv_tests_scope_dynamic()
  renv_p3m_database_refresh(explicit = FALSE)
  expect_length(urls, 1L)

  # an explicit refresh downloads it whenever it's asked for
  renv_p3m_database_refresh(explicit = TRUE)
  renv_p3m_database_refresh(explicit = TRUE)
  expect_length(urls, 3L)

})

# https://github.com/rstudio/renv/issues/2577
test_that("a failed download of the P3M database isn't repeated within a call", {

  root <- renv_scope_tempfile("renv-p3m-")
  renv_scope_envvars(RENV_PATHS_P3M = root)
  renv_scope_binding(the, "p3m_database_unreachable", FALSE)

  # the server answers each request with an error; curl reports those with
  # exit code 22
  urls <- character()
  local_mocked_bindings(download = function(url, destfile, ...) {
    urls <<- c(urls, url)
    renv_download_error(url, "error code %i", 22L, method = "curl", status = 22L)
  })

  renv_tests_scope_dynamic()
  expect_error(renv_p3m_database_refresh(explicit = FALSE), "error code 22")
  expect_error(renv_p3m_database_refresh(explicit = FALSE), "error code 22")
  expect_length(urls, 1L)

  # the server did answer, so the next call asks again
  renv_tests_scope_dynamic()
  expect_error(renv_p3m_database_refresh(explicit = FALSE), "error code 22")
  expect_length(urls, 2L)

})

# https://github.com/rstudio/renv/issues/2577
test_that("the P3M database isn't requested again once its host can't be reached", {

  root <- renv_scope_tempfile("renv-p3m-")
  renv_scope_envvars(RENV_PATHS_P3M = root)
  renv_scope_binding(the, "p3m_database_unreachable", FALSE)

  # every request times out, as curl reports it
  urls <- character()
  local_mocked_bindings(download = function(url, destfile, ...) {
    urls <<- c(urls, url)
    renv_download_error(url, "error code %i", 28L, method = "curl", status = 28L)
  })

  renv_tests_scope_dynamic()
  expect_warning(
    expect_error(renv_p3m_database_refresh(explicit = FALSE), "error code 28"),
    "renv will not try to download the P3M database again",
    fixed = TRUE
  )

  # later lookups make no request and say nothing more, whether in this call
  # or in a later one
  expect_no_warning(
    expect_error(renv_p3m_database_refresh(explicit = FALSE), "error code 28")
  )

  renv_tests_scope_dynamic()
  expect_no_warning(
    expect_error(
      renv_p3m_database_refresh(explicit = FALSE),
      "could not be reached earlier in this R session"
    )
  )

  expect_length(urls, 1L)

})
