
test_that("we can check out packages from our local repository", {

  # enter test scope
  project <- renv_tests_scope()
  init()

  # check out a package + its dependencies; this invocation is
  # similar in spirit to a plain `install()` call
  renv_tests_dependencies("breakfast")
  checkout(packages = "breakfast")

  # check that they were installed
  expect_true(renv_package_installed("breakfast"))
  expect_true(renv_package_installed("bread"))

})

test_that("checkout with actions = 'snapshot' creates a lockfile without installing", {

  project <- renv_tests_scope()
  init()

  # checkout with snapshot action only -- no packages should be installed
  checkout(packages = "breakfast", actions = "snapshot")

  # packages should not be installed
  expect_false(renv_package_installed("breakfast"))
  expect_false(renv_package_installed("bread"))

  # lockfile should exist and contain the full dependency tree
  lockfile <- renv_lockfile_read(paths$lockfile(project = project))
  records <- renv_lockfile_records(lockfile)

  expect_true("breakfast" %in% names(records))
  expect_true("oatmeal" %in% names(records))
  expect_true("toast" %in% names(records))
  expect_true("bread" %in% names(records))

  # records should have dependency metadata
  expect_identical(records$breakfast$Source, "Repository")
  expect_identical(records$breakfast$Version, "1.0.0")
  expect_true(!is.null(records$breakfast$Depends))

})

test_that("activate.R has no unreplaced placeholders after checkout", {

  project <- renv_tests_scope("breakfast")
  init()

  checkout(packages = "breakfast", actions = c("snapshot", "restore"))

  activate <- renv_paths_activate(project = project)
  contents <- readLines(activate)
  placeholders <- grep("\\.\\.[a-zA-Z0-9]+\\.\\.", contents, value = TRUE)
  expect_length(placeholders, 0)

})

test_that("renv_infrastructure_write_activate is skipped during checkout", {

  project <- renv_tests_scope("breakfast")
  init()

  renv_scope_binding(the, "activate_deferred", TRUE)
  result <- renv_infrastructure_write_activate(project = project)
  expect_false(result)

})

test_that("we can check out packages from the package manager instance", {

  skip_on_cran()

  renv_tests_scope()
  init()

  # ensure we reset repos on exit
  renv_scope_options(repos = getOption("repos"))

  # install renv from an old snapshot (pure R, no compiled code)
  . <- checkout(date = "2023-01-02", packages = "renv")

})

test_that("checkout() respects dev argument and snapshot.dev setting", {

  project <- renv_tests_scope()
  # checkout(actions = "restore") runs renv::activate() in a --vanilla
  # subprocess that does not inherit the renv.userdir.override option
  renv_scope_envvars(
    RENV_PATHS_LIBRARY_ROOT = file.path(renv_bootstrap_user_dir(), "library")
  )
  init()

  writeLines(c(
    "Package: example",
    "Version: 1.0.0",
    "Imports: bread",
    "Suggests: toast"
  ), con = "DESCRIPTION")

  lockpath <- paths$lockfile(project = project)

  # with actions = "snapshot", dev defaults to settings$snapshot.dev() (FALSE)
  checkout(actions = "snapshot")
  records <- renv_lockfile_records(renv_lockfile_read(lockpath))
  expect_true("bread" %in% names(records))
  expect_false("toast" %in% names(records))

  # explicit dev = TRUE includes dev dependencies
  checkout(actions = "snapshot", dev = TRUE)
  records <- renv_lockfile_records(renv_lockfile_read(lockpath))
  expect_true(all(c("bread", "toast") %in% names(records)))

  # settings$snapshot.dev(TRUE) is respected when dev is NULL, and overridden by dev = FALSE
  settings$snapshot.dev(TRUE)
  checkout(actions = "snapshot")
  records <- renv_lockfile_records(renv_lockfile_read(lockpath))
  expect_true(all(c("bread", "toast") %in% names(records)))

  checkout(actions = "snapshot", dev = FALSE)
  records <- renv_lockfile_records(renv_lockfile_read(lockpath))
  expect_true("bread" %in% names(records))
  expect_false("toast" %in% names(records))

  # restore respects dev = FALSE and defaults to dev = TRUE
  settings$snapshot.dev(FALSE)
  checkout(actions = "restore", dev = FALSE)
  expect_true(renv_package_installed("bread"))
  expect_false(renv_package_installed("toast"))

  checkout(actions = "restore")
  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_installed("toast"))

})

test_that("checkout() passes dev to snapshot() when actions includes both restore and snapshot", {

  project <- renv_tests_scope()
  # checkout(actions = "restore") runs renv::activate() in a --vanilla
  # subprocess that does not inherit the renv.userdir.override option
  renv_scope_envvars(
    RENV_PATHS_LIBRARY_ROOT = file.path(renv_bootstrap_user_dir(), "library")
  )
  init()

  writeLines(c(
    "Package: example",
    "Version: 1.0.0",
    "Imports: bread",
    "Suggests: toast"
  ), con = "DESCRIPTION")

  lockpath <- paths$lockfile(project = project)

  checkout(actions = c("snapshot", "restore"), dev = FALSE)
  records <- renv_lockfile_records(renv_lockfile_read(lockpath))
  expect_true(renv_package_installed("bread"))
  expect_false(renv_package_installed("toast"))
  expect_true("bread" %in% names(records))
  expect_false("toast" %in% names(records))

  # with dev = NULL, restore installs dev dependencies while snapshot follows snapshot.dev (FALSE)
  expect_false(settings$snapshot.dev())
  checkout(actions = c("snapshot", "restore"))
  records <- renv_lockfile_records(renv_lockfile_read(lockpath))
  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_installed("toast"))
  expect_true("bread" %in% names(records))
  expect_false("toast" %in% names(records))

  checkout(actions = c("snapshot", "restore"), dev = TRUE)
  records <- renv_lockfile_records(renv_lockfile_read(lockpath))
  expect_true(renv_package_installed("toast"))
  expect_true(all(c("bread", "toast") %in% names(records)))

})
