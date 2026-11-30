
# a wrapper around testthat::test_that(), which also tries
# to confirm that the test hasn't mutated any global state
test_that <- function(desc, code) {

  # skip tests when run on CRAN's macOS machine
  cran <- !interactive() && !identical(Sys.getenv("NOT_CRAN"), "true")
  testthat::skip_if(cran && renv_platform_macos())

  # record global state before test execution
  before <- renv_test_state(cran)

  # run the test with a condition handler that skips on download errors
  # under the assumption that such errors are spotty / intermittent
  call <- sys.call()
  call[[1L]] <- quote(testthat::test_that)
  call[[3L]] <- renv_test_wrap(call[[3L]])
  eval(call, envir = parent.frame())

  # record global state after test execution
  after <- renv_test_state(cran)

  # check for unexpected changes
  diffs <- waldo::compare(before, after)
  if (length(diffs)) {
    fdiffs <- paste(format(diffs), collapse = "\n\n")
    stopf("Test '%s' has modified global state:\n%s\n", desc, fdiffs)
  }

}

renv_test_wrap <- function(code) {

  expr(
    withCallingHandlers(
      !!code,
      error = function(cnd) {
        msg <- conditionMessage(cnd)
        if (is.character(msg)) {
          pattern <- "SSL connect error|code 22|code 56"
          if (any(grepl(pattern, msg))) {
            testthat::skip(msg)
          }
        }
      }
    )
  )

}

renv_test_state <- function(cran) {

  repopath <- renv_tests_repopath()
  userpath <- file.path(renv_bootstrap_user_dir(), "library")

  opts <- options()
  opts <- opts[grep("^diffobj", names(opts), invert = TRUE)]
  opts$ambiguousMethodSelection <- NULL
  opts$restart <- NULL
  opts$repos[opts$repos == "@CRAN@"] <- "https://cloud.r-project.org"
  opts$mc.cores <- NULL
  opts <- opts[csort(names(opts))]

  envvars <- as.list(Sys.getenv())

  # environment variable names are case-insensitive on Windows, and setting a
  # variable through a differently-cased name rewrites the stored name
  if (renv_platform_windows())
    names(envvars) <- toupper(names(envvars))

  envvars <- envvars[grep("^RENV_DEFAULT_", names(envvars), invert = TRUE)]
  envvars <- envvars[grep("^R_PACKRAT_", names(envvars), invert = TRUE)]
  envvars <- envvars[grep("^_R_", names(envvars), invert = TRUE)]
  envvars <- envvars[grep("^CALLR_", names(envvars), invert = TRUE)]
  envvars$RETICULATE_MINICONDA_PYTHON_ENVPATH <- NULL
  envvars$OMP_NUM_THREADS <- NULL
  envvars$OPENBLAS <- NULL
  envvars <- envvars[csort(names(envvars))]

  list(
    libpaths    = if (!cran) .libPaths(),
    connections = getAllConnections(),
    options     = opts,
    repofiles   = list.files(repopath, all.files = TRUE, no.. = TRUE),
    userfiles   = list.files(userpath, all.files = TRUE, no.. = TRUE),
    envvars     = envvars
  )

}

# run R code for the given number of seconds; R checks its time limits as it
# evaluates code
renv_test_spin <- function(seconds) {
  start <- Sys.time()
  while (difftime(Sys.time(), start, units = "secs") < seconds)
    NULL
}
