
test_that("lockfiles can be modified non-interactively", {

  skip_on_cran()
  renv_tests_scope()
  init()

  modify(changes = list(R = list(Version = "1.0.0")))
  lockfile <- renv_lockfile_load(project = getwd())
  expect_equal(lockfile$R$Version, "1.0.0")

})

test_that("modifications that 'break' the lockfile are not persisted", {

  skip_on_cran()
  project <- renv_tests_scope()
  init()

  old <- renv_lockfile_load(project)
  expect_error(modify(changes = list(Packages = 42)))
  new <- renv_lockfile_load(project)
  expect_equal(old, new)

})

test_that("interactive modifications are saved to the lockfile", {

  skip_on_cran()
  project <- renv_tests_scope()
  init()

  renv_scope_binding(baseenv(), "interactive", function() TRUE)
  local_mocked_bindings(renv_file_edit = function(path) {
    lockfile <- renv_lockfile_read(path)
    lockfile$R$Version <- "1.0.0"
    renv_lockfile_write(lockfile, file = path)
  })

  modify(project = project)
  expect_equal(renv_lockfile_load(project)$R$Version, "1.0.0")

})

test_that("interactive modifications that can't be parsed are not persisted", {

  skip_on_cran()
  project <- renv_tests_scope()
  init()

  renv_scope_binding(baseenv(), "interactive", function() TRUE)
  local_mocked_bindings(renv_file_edit = function(path) {
    writeLines("{ broken", path)
  })

  old <- renv_lockfile_load(project)
  expect_error(modify(project = project), "unable to parse")
  new <- renv_lockfile_load(project)
  expect_equal(old, new)

})
