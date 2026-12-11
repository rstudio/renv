
test_that("invalid lockfile entries are reported", {

  renv_tests_scope()
  renv_scope_options(repos = NULL)

  expect_warning(renv_load_r(getwd(), NULL))
  expect_warning(renv_load_r(getwd(), list()))

  # this used to be a warning, but now we just write as an info message
  # expect_warning(renv_load_r(getwd(), list(Version = "1.0.0")))

})

test_that("a lockfile R version that is not a version number is accepted", {

  # https://github.com/rstudio/renv/issues/2629
  renv_tests_scope()
  renv_scope_options(repos = NULL, renv.verbose = TRUE)

  # older versions of renv could write an empty array
  for (version in list("", "devel", "4.6.1 Patched", list())) {
    output <- capture.output(renv_load_r(getwd(), list(Version = version)))
    expect_false(any(grepl("lockfile was generated with R", output, fixed = TRUE)))
  }

  output <- capture.output(renv_load_r(getwd(), list(Version = "1.0.0")))
  expect_true(any(grepl("lockfile was generated with R 1.0.0", output, fixed = TRUE)))

})

test_that("renv/settings.R is sourced on load if available", {
  renv_tests_scope()
  ensure_directory("renv")
  writeLines("options(renv.test.dummy = 1)", con = "renv/settings.R")
  renv_load_settings(getwd())
  expect_equal(getOption("renv.test.dummy"), 1)
  options(renv.test.dummy = NULL)
})

test_that("errors when sourcing user profile are reported", {
  skip_on_cran()
  renv_tests_scope()
  renv_scope_options(renv.config.user.profile = TRUE)
  profile <- renv_scope_tempfile("renv-profile-", fileext = ".R")
  writeLines("stop(1)", con = profile)
  renv_scope_envvars(R_PROFILE_USER = profile)
  tryCatch(expect_warning(renv_load_rprofile(getwd())), error = identity)
})

test_that("load() installs packages if needed", {

  renv_tests_scope("breakfast")
  renv_scope_envvars(RENV_CONFIG_STARTUP_QUIET = "FALSE")
  renv_scope_options(renv.config.synchronized.check = TRUE)

  install("bread")
  init()
  unlink("renv/library", recursive = TRUE)

  load()
  expect_true(renv_package_installed("breakfast"))

})

test_that("load() reports on problems", {

  skip_on_cran()

  renv_scope_libpaths()
  renv_tests_scope()
  renv_scope_envvars(RENV_CONFIG_STARTUP_QUIET = "FALSE")
  renv_scope_options(renv.config.synchronized.check = TRUE)

  renv_tests_scope("egg")
  init()
  record("egg@2.0.0", enrich = FALSE)

  expect_snapshot(load())

})

test_that("load() checks synchronization by default only in interactive sessions", {

  project <- renv_tests_scope()
  renv_scope_options(renv.config.synchronized.check = NULL)
  renv_scope_envvars(RENV_CONFIG_SYNCHRONIZED_CHECK = NULL)

  checks <- 0L
  local_mocked_bindings(renv_load_report_synchronized = function(...) {
    checks <<- checks + 1L
  })

  # the session running the tests is only ever of one kind,
  # so pretend to be in each kind in turn
  local({
    renv_scope_binding(baseenv(), "interactive", function() FALSE)
    renv_load_finish(project)
  })
  expect_identical(checks, 0L)

  local({
    renv_scope_binding(baseenv(), "interactive", function() TRUE)
    renv_load_finish(project)
  })
  expect_identical(checks, 1L)

  # an explicit setting wins over the session type
  local({
    renv_scope_binding(baseenv(), "interactive", function() FALSE)
    renv_scope_envvars(RENV_CONFIG_SYNCHRONIZED_CHECK = "TRUE")
    renv_load_finish(project)
  })
  expect_identical(checks, 2L)

  local({
    renv_scope_binding(baseenv(), "interactive", function() TRUE)
    renv_scope_options(renv.config.synchronized.check = FALSE)
    renv_load_finish(project)
  })
  expect_identical(checks, 2L)

})

test_that("load() delegates to base::load() when appropriate", {

  renv_tests_scope()

  value <- 42
  save(value, file = ".RData")
  rm(value)

  load(".RData")
  expect_equal(value, 42)
  rm(value)

  load(file = ".RData")
  expect_equal(value, 42)
  rm(value)

  envir <- new.env(parent = emptyenv())
  load(".RData", envir = envir)
  expect_equal(envir$value, 42)

})

test_that("renv_load_check_namespaces flags packages loaded from outside libpaths", {

  # https://github.com/rstudio/renv/issues/2300 -- packages loaded
  # from a library that isn't part of the project's active .libPaths()
  # break renv's encapsulation; warn about them on project load.

  renv_tests_scope()
  renv_scope_options(renv.caution.verbose = TRUE)

  # install bread into a "user" library and load its namespace from there
  userlib <- renv_scope_tempfile("renv-userlib-")
  ensure_directory(userlib)
  install("bread", library = userlib)

  # indirect the package name through a variable so R CMD check doesn't
  # flag bread as an undeclared dependency
  pkg <- "bread"
  renv_scope_libpaths(c(userlib, .libPaths()))
  loadNamespace(pkg)
  defer(unloadNamespace(pkg))

  # restrict .libPaths() to just the project lib and .Library; bread is
  # still loaded but its location is no longer visible
  projlib <- renv_scope_tempfile("renv-projlib-")
  ensure_directory(projlib)
  renv_scope_libpaths(c(projlib, .Library))

  # the check only considers namespaces which were loaded before renv began
  # loading the project; load() normally records these for us
  renv_scope_binding(the, "preloaded_namespaces", loadedNamespaces())

  # we test the helper directly; renv_load_check() only wires it up
  # during autoloader-driven startup, which doesn't fire in tests
  expect_output(
    result <- renv_load_check_namespaces(getwd()),
    "bread"
  )
  expect_false(result)

})

test_that("renv_load_check_namespaces is silent when all loaded packages are on libpaths", {

  renv_tests_scope()
  renv_scope_options(renv.caution.verbose = TRUE)

  # extend .libPaths() to include every location from which a non-base
  # namespace was loaded; the check should then find no externals
  loaded <- setdiff(loadedNamespaces(), c(renv_packages_base(), "renv"))
  paths <- vapply(loaded, function(p) dirname(renv_namespace_path(p)), character(1))
  renv_scope_libpaths(unique(c(paths, .libPaths())))
  renv_scope_binding(the, "preloaded_namespaces", loadedNamespaces())

  expect_silent(result <- renv_load_check_namespaces(getwd()))
  expect_true(result)

})

test_that("renv_load_check_namespaces tolerates packages linked from the cache", {

  # https://github.com/rstudio/renv/issues/2344 -- R records a namespace's
  # path in resolved form, so a package linked into the library from the
  # renv cache must not be mistaken for one loaded from outside .libPaths()

  skip_on_os("windows")

  renv_tests_scope()
  renv_scope_options(renv.caution.verbose = TRUE)

  # install bread, then stage it as the cache does: the real package lives
  # outside the library, which merely holds a symlink pointing at it
  cache <- renv_scope_tempfile("renv-cache-")
  ensure_directory(cache)
  install("bread", library = cache)

  projlib <- renv_scope_tempfile("renv-projlib-")
  ensure_directory(projlib)

  pkg <- "bread"
  file.symlink(file.path(cache, pkg), file.path(projlib, pkg))

  renv_scope_libpaths(c(projlib, .Library))
  loadNamespace(pkg, lib.loc = projlib)
  defer(unloadNamespace(pkg))

  # consider only bread, so that the check's verdict is unambiguous
  renv_scope_binding(the, "preloaded_namespaces", pkg)

  # the namespace path points into the cache, not the library ...
  expect_false(dirname(renv_namespace_path(pkg)) %in% renv_libpaths_all())

  # ... but the package is reachable via the library, so it's managed
  expect_silent(result <- renv_load_check_namespaces(getwd()))
  expect_true(result)

})

test_that("renv_load_check_namespaces ignores namespaces renv loaded itself", {

  # https://github.com/rstudio/renv/issues/2344 -- renv loads BiocManager
  # while resolving Bioconductor repositories, well after project load has
  # begun; such packages must not be reported as loaded before renv started

  renv_tests_scope()
  renv_scope_options(renv.caution.verbose = TRUE)

  # oatmeal lives in the project library; bread does not
  projlib <- renv_scope_tempfile("renv-projlib-")
  ensure_directory(projlib)
  install("oatmeal", library = projlib)

  userlib <- renv_scope_tempfile("renv-userlib-")
  ensure_directory(userlib)
  install("bread", library = userlib)

  managed <- "oatmeal"
  external <- "bread"

  renv_scope_libpaths(c(projlib, userlib, .Library))
  loadNamespace(managed)
  defer(unloadNamespace(managed))
  loadNamespace(external)
  defer(unloadNamespace(external))

  # drop bread's library, leaving it loaded from outside .libPaths()
  renv_scope_libpaths(c(projlib, .Library))

  # renv loaded bread only after project load began, so it isn't reported
  renv_scope_binding(the, "preloaded_namespaces", managed)
  expect_silent(result <- renv_load_check_namespaces(getwd()))
  expect_true(result)

  # whereas had it been loaded beforehand, it would be
  renv_scope_binding(the, "preloaded_namespaces", c(managed, external))
  expect_output(result <- renv_load_check_namespaces(getwd()), external)
  expect_false(result)

})

test_that("a project can be loaded while working in another directory", {

  # pre-commit keeps the environment for R hooks in an renv project outside the
  # repository the hooks run in; this mirrors how it activates that project, in
  # https://github.com/pre-commit/pre-commit/blob/main/pre_commit/languages/r.py
  skip_on_cran()

  envdir <- renv_tests_scope("bread")
  init()
  renv_imbue_impl(project = envdir, force = TRUE)

  profile <- sprintf(
    'suppressWarnings({old <- setwd("%1$s"); source("renv/activate.R"); setwd(old); renv::load("%1$s");})',
    envdir
  )
  writeLines(profile, con = "activate.R")

  # the repository may have a profile of its own, which should not be read
  repo <- renv_scope_tempfile("renv-repo-")
  ensure_directory(repo)
  rprofile <- file.path(repo, ".Rprofile")
  writeLines("stop('the repository profile was sourced')", con = rprofile)
  renv_scope_wd(repo)

  # unset TESTTHAT, as load() never switches projects under testthat
  #
  # unset R_LIBS, as R CMD check sets it and R_CMD; with both set, activate.R
  # skips loading and sources R_PROFILE_USER, which here sources activate.R again
  renv_scope_envvars(
    R_PROFILE_USER = file.path(envdir, "activate.R"),
    RENV_PROJECT = NULL,
    R_LIBS = NULL,
    TESTTHAT = NULL
  )

  hook <- renv_test_code({
    paths <- c(getwd(), renv::project(), find.package("bread"))
    writeLines(normalizePath(paths, winslash = "/"))
  })

  exe <- if (renv_platform_windows()) "Rscript.exe" else "Rscript"
  rscript <- file.path(R.home("bin"), exe)
  args <- c(
    "--no-save", "--no-restore", "--no-site-file", "--no-environ",
    renv_shell_path(hook)
  )
  output <- renv_system_exec(rscript, args, action = "running a hook")

  library <- renv_paths_library(project = envdir)
  expected <- c(
    renv_path_normalize(repo),
    envdir,
    renv_path_normalize(file.path(library, "bread"))
  )
  expect_equal(tail(output, n = 3L), expected)

})
