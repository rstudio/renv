
test_that("reports if status not possible", {

  renv_tests_scope()
  expect_snapshot(. <- status())

  init(bare = TRUE)
  expect_snapshot(. <- status())

  snapshot()
  unlink("renv/library", recursive = TRUE)
  expect_snapshot(. <- status())

})

test_that("reports when project is synchronised", {

  renv_tests_scope()
  init()

  expect_snapshot(. <- status())

})

test_that("reports installation problems with non-installed packages", {

  skip_on_cran()

  renv_tests_scope()
  init()

  writeLines(c("library(egg)", "library(bread)"), con = "script.R")
  record("egg")
  record("oatmeal")

  expect_snapshot(. <- status())

})

test_that("suggests restore() for missing packages recorded in the lockfile", {

  skip_on_cran()

  renv_tests_scope()
  init()

  writeLines("library(egg)", con = "script.R")
  record("egg")

  expect_snapshot(. <- status())

})

test_that("suggests install() for missing packages not in the lockfile", {

  skip_on_cran()

  renv_tests_scope()
  init()

  writeLines("library(egg)", con = "script.R")

  expect_snapshot(. <- status())

})

test_that("does not suggest restore() for a missing package that is not used", {

  skip_on_cran()

  renv_tests_scope()
  init()

  record("egg")

  expect_snapshot(. <- status())

})

test_that("reports synchronisation problems with installed packages", {

  skip_on_cran()

  renv_tests_scope()
  init()
  install(c("egg", "bread"))

  writeLines("library(bread)", con = "script.R")
  record("egg")

  expect_snapshot(. <- status())

})

test_that("reports version differences", {

  skip_on_cran()

  renv_tests_scope(c("egg", "oatmeal"))
  init()

  # these versions aren't available from the repository, so change the
  # versions of the existing records, rather than resolving new ones
  lockfile <- renv_lockfile_read("renv.lock")
  records <- renv_lockfile_records(lockfile)
  records$egg$Version <- "2.0.0"
  records$oatmeal$Version <- "0.9.0"
  record(records[c("egg", "oatmeal")])

  expect_snapshot(. <- status())

})

test_that("status compares package versions numerically", {

  record <- function(package, version) {
    list(Package = package, Version = version, Source = "Repository", Repository = "CRAN")
  }

  lockfile <- list(
    apple = record("apple", "1.10-1"),
    berry = record("berry", "1.9-1"),
    cherry = record("cherry", "1.0")
  )
  library <- lockfile
  library$apple$Version <- "1.9-1"
  library$berry$Version <- "1.10-1"
  library$cherry$Version <- "1.0.0"

  renv_scope_options(renv.caution.verbose = TRUE)
  output <- capture.output(renv_status_check_synchronized(lockfile, library))
  expect_identical(grep("^- ", output, value = TRUE), c(
    "- apple    downgrade [1.10-1 != 1.9-1]",
    "- berry    upgrade   [1.9-1 != 1.10-1]",
    "- cherry   other     [1.0 != 1.0.0]"
  ))

})

test_that("status() notifies user if R version does not match", {

  skip_on_cran()

  project <- renv_tests_scope()
  init()

  # simulate a different version of R in lockfile
  local({
    renv_scope_options(renv.verbose = FALSE)
    lockfile <- renv_lockfile_read(file = "renv.lock")
    lockfile$R$Version <- "1.0.0"
    renv_lockfile_write(lockfile, file = "renv.lock")
  })

  expect_snapshot(. <- status())

})

test_that("status() notifies user if packages are missing and inconsistent", {

  skip_on_cran()

  project <- renv_tests_scope("bread")
  init()

  writeLines("library(breakfast)", con = "_deps.R")
  install("bread@0.1.0")

  expect_snapshot(. <- status())

})

test_that("status() version check can be disabled", {

  skip_on_cran()

  project <- renv_tests_scope("bread")
  init()

  # write an incompatible R version into the lockfile
  lockfile <- renv_lockfile_read(file = "renv.lock")
  lockfile$R$Version <- "1.0.0"
  renv_lockfile_write(lockfile, file = "renv.lock")

  renv_scope_options(renv.status.check_version = TRUE)
  expect_snapshot(. <- renv::status())

  renv_scope_options(renv.status.check_version = FALSE)
  expect_snapshot(. <- renv::status())

})

test_that("status() accepts a lockfile whose R version is not a version number", {

  # https://github.com/rstudio/renv/issues/2629
  skip_on_cran()

  project <- renv_tests_scope("bread")
  init()

  lockfile <- renv_lockfile_read(file = "renv.lock")
  lockfile$R$Version <- "devel"
  renv_lockfile_write(lockfile, file = "renv.lock")

  expect_true(status()$synchronized)

})

test_that("status() uses settings$snapshot.dev() as default for dev parameter", {

  renv_tests_scope()
  init()

  # Create a project that would have dev dependencies
  writeLines("PackageUseDevtools: Yes", con = "project.Rproj")

  project <- getwd()

  # Verify default setting is FALSE
  expect_false(settings$snapshot.dev())

  # Test that the setting can be set and retrieved
  settings$snapshot.dev(TRUE)
  expect_true(settings$snapshot.dev())

  settings$snapshot.dev(FALSE)
  expect_false(settings$snapshot.dev())

  # Test that dependencies discovered with dev=FALSE don't include devtools
  deps1 <- renv_snapshot_dependencies(project, dev = FALSE)
  expect_false("devtools" %in% deps1)

  # Test that dependencies discovered with dev=TRUE do include devtools
  deps2 <- renv_snapshot_dependencies(project, dev = TRUE)
  expect_true("devtools" %in% deps2)

})
