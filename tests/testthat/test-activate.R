
test_that("renv can bootstrap itself if not installed", {

  skip_on_cran()
  skip_on_os("windows")

  # initialize bare project
  renv_tests_scope()
  init(bare = TRUE)

  # simulate bootstrap of renv from mock library
  renv_infrastructure_write_activate(version = "1.0.0")
  renv_scope_envvars(
    RENV_BOOTSTRAP_INSTALL_ONLY = "1",
    RENV_CONFIG_REPOS_OVERRIDE  = getOption("repos")
  )

  # perform bootstrap
  args <- c("-s", "-e", shQuote("library(renv)"))
  stdout <- stderr <- if (interactive()) "" else FALSE
  status <- system2(R(), args, stdout = stdout, stderr = stderr)
  expect_equal(status, 0L)

})


test_that("renv can bootstrap a dev version", {

  skip_slow()

  renv_tests_scope()
  init(bare = TRUE, restart = FALSE)

  version <- "1.0.0"
  attr(version, "sha") <- "5049cef8a"
  renv_infrastructure_write_activate(version = version)

  args <- c("-s", "-e", shQuote("requireNamespace(\"renv\")"))
  stdout <- stderr <- if (interactive()) "" else FALSE
  status <- system2(R(), args, stdout = stdout, stderr = stderr)
  expect_equal(status, 0L)

  # And should be fine if we run it again
  status <- system2(R(), args, stdout = stdout, stderr = stderr)
  expect_equal(status, 0L)
})

test_that("activate_prompt behaves as expected", {
  renv_scope_options(renv.menu.choice = 2)
  expect_snapshot(val <- renv_activate_prompt_impl("snapshot"))
  expect_false(val)

  renv_tests_scope()
  renv_scope_options(renv.menu.choice = 1, renv.config.synchronized.check = TRUE)
  expect_snapshot(val <- renv_activate_prompt_impl("snapshot"))
  expect_true(val)
})

test_that("the generated activate.R has no trailing whitespace", {

  # pre-commit's trailing-whitespace hook would otherwise rewrite it,
  # and renv would then put the whitespace back -- #2411
  renv_tests_scope()
  init(bare = TRUE, restart = FALSE)
  renv_infrastructure_write_activate()

  contents <- readLines(renv_paths_activate())
  expect_false(any(grepl("[ \t]+$", contents)))

})

test_that("a disabled autoloader does not source the profile R is running", {

  skip_on_cran()

  project <- renv_tests_scope()
  renv_infrastructure_write_activate(project, version = "1.0.0")

  # R reads this file in place of the project profile, as it is named by
  # R_PROFILE_USER; pre-commit activates the environment for R hooks this way
  profile <- renv_test_code({
    writeLines("profile sourced")
    source("renv/activate.R")
  })

  renv_scope_envvars(
    R_PROFILE_USER = profile,
    RENV_CONFIG_AUTOLOADER_ENABLED = "FALSE",
    RENV_CONFIG_USER_PROFILE = NULL
  )

  # skip environ files, as one can set R_PROFILE_USER and so replace the
  # profile under test; the one callr writes for rcmdcheck does, and on
  # Windows it is still in effect for sessions started from the tests
  code <- renv_shell_quote("writeLines('session started')")
  output <- renv_system_exec(
    command = R(),
    args    = c("--no-environ", "-s", "-e", code),
    action  = "starting R with the autoloader disabled"
  )

  expect_equal(output, c("profile sourced", "session started"))

})

test_that("a disabled autoloader sources the user profile", {

  skip_on_cran()
  skip_on_os("windows")

  project <- renv_tests_scope()
  renv_infrastructure_write_activate(project, version = "1.0.0")
  writeLines("source('renv/activate.R')", con = ".Rprofile")

  home <- renv_scope_tempfile("renv-home-")
  ensure_directory(home)
  writeLines(
    "writeLines('user profile sourced')",
    con = file.path(home, ".Rprofile")
  )

  renv_scope_envvars(
    HOME = home,
    R_PROFILE_USER = NULL,
    RENV_CONFIG_AUTOLOADER_ENABLED = "FALSE",
    RENV_CONFIG_USER_PROFILE = NULL
  )

  # skip environ files, as one can set R_PROFILE_USER
  code <- renv_shell_quote("writeLines('session started')")
  output <- renv_system_exec(
    command = R(),
    args    = c("--no-environ", "-s", "-e", code),
    action  = "starting R with the autoloader disabled"
  )

  expect_equal(output, c("user profile sourced", "session started"))

})

test_that("a disabled autoloader does not source a profile that is also the user profile", {

  skip_on_cran()
  skip_on_os("windows")

  # a project in the home directory: its profile is the user profile too
  project <- renv_tests_scope()
  renv_infrastructure_write_activate(project, version = "1.0.0")
  writeLines(
    c("writeLines('profile sourced')", "source('renv/activate.R')"),
    con = ".Rprofile"
  )

  renv_scope_envvars(
    HOME = project,
    R_PROFILE_USER = NULL,
    RENV_CONFIG_AUTOLOADER_ENABLED = "FALSE",
    RENV_CONFIG_USER_PROFILE = NULL
  )

  # skip environ files, as one can set R_PROFILE_USER
  code <- renv_shell_quote("writeLines('session started')")
  output <- renv_system_exec(
    command = R(),
    args    = c("--no-environ", "-s", "-e", code),
    action  = "starting R with the autoloader disabled"
  )

  expect_equal(output, c("profile sourced", "session started"))

})
