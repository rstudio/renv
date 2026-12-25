
test_that("config variables read from appropriate scope", {

  local({
    renv_scope_options(renv.config.test = "hello")
    expect_equal(renv_config_get("test"), "hello")
  })

  local({
    renv_scope_envvars(RENV_CONFIG_TEST = "hello")
    expect_equal(renv_config_get("test"), "hello")
  })

})

test_that("invalid configuration options are reported", {

  local({
    renv_scope_options(renv.config.test = "apple")
    expect_warning(renv_config_get("test", type = "integer[1]"))
  })

})

test_that("values are coerced as appropriate", {

  local({
    renv_scope_options(renv.config.test = 1)
    expect_identical(renv_config_get("test", type = "numeric[1]"), 1)
    expect_identical(renv_config_get("test", type = "integer[1]"), 1L)
    expect_identical(renv_config_get("test", type = "logical[1]"), TRUE)
  })

  local({
    renv_scope_options(renv.config.test = 0)
    expect_identical(renv_config_get("test", type = "numeric[1]"), 0)
    expect_identical(renv_config_get("test", type = "integer[1]"), 0L)
    expect_identical(renv_config_get("test", type = "logical[1]"), FALSE)
  })

})

test_that("functions are returned as-is for '*' types", {

  local({
    helper <- function() {}
    renv_scope_options(renv.config.helper = helper)
    value <- renv_config_get("helper", type = "*")
    expect_identical(value, helper)
  })

})

test_that("we can query options without warnings", {

  local({
    renv_scope_envvars(RENV_CONFIG_EXTERNAL_LIBRARIES = "/tmp")
    expect_identical(config$external.libraries(), "/tmp")
  })

})

# https://github.com/rstudio/renv/issues/1657
test_that("dependencies.limit can be set to Inf", {

  local({
    renv_scope_options(renv.config.dependencies.limit = Inf)
    expect_silent(limit <- config$dependencies.limit())
    expect_identical(limit, Inf)
  })

  local({
    renv_scope_envvars(RENV_CONFIG_DEPENDENCIES_LIMIT = "Inf")
    expect_silent(limit <- config$dependencies.limit())
    expect_identical(limit, Inf)
  })

  local({
    renv_scope_options(renv.config.dependencies.limit = 5L)
    expect_equal(config$dependencies.limit(), 5)
  })

})

test_that("invalid configuration options trigger a warning", {

  local({
    renv_scope_options(renv.config.connect.timeout = "oops")
    expect_warning(config$connect.timeout())
  })

})

test_that("we can query the default configuration values without issue", {

  for (key in names(config))
    config[[key]]()

  expect_true(TRUE)

})

test_that("multiple library paths can be set in RENV_CONFIG_EXTERNAL_LIBRARIES", {

  renv_scope_envvars(RENV_CONFIG_EXTERNAL_LIBRARIES = "/a:/b:/c")
  libpaths <- config$external.libraries()
  expect_equal(libpaths, c("/a", "/b", "/c"))

})

test_that("whitespace around RENV_CONFIG_EXTERNAL_LIBRARIES delimiters is dropped", {

  renv_scope_envvars(RENV_CONFIG_EXTERNAL_LIBRARIES = "/a, /b ; /c")
  expect_equal(config$external.libraries(), c("/a", "/b", "/c"))

  renv_scope_envvars(RENV_CONFIG_EXTERNAL_LIBRARIES = "C:/a, D:/b")
  expect_equal(config$external.libraries(), c("C:/a", "D:/b"))

})

test_that("cache symlinks are disabled if the cache and project library lie in different volumes", {

  skip_on_cran()
  skip_if(renv_platform_unix())

  project <- renv_tests_scope()

  renv_scope_envvars(RENV_PATHS_CACHE = "//network/drive")
  expect_false(renv_cache_config_symlinks(project = project))

  projlib <- renv_paths_library(project = project)
  renv_scope_envvars(RENV_PATHS_CACHE = dirname(projlib))
  expect_true(renv_cache_config_symlinks(project = project))


})

test_that("RENV_CONFIG_EXTERNAL_LIBRARIES is decoded appropriately", {

  envname <- "RENV_CONFIG_EXTERNAL_LIBRARIES"

  expect_equal(
    renv_config_decode_envvar(envname, "/apple"),
    "/apple"
  )

  expect_equal(
    renv_config_decode_envvar(envname, "C:/apple"),
    "C:/apple"
  )

  expect_equal(
    renv_config_decode_envvar(envname, "C:/apple:C:/banana"),
    c("C:/apple", "C:/banana")
  )

  expect_equal(
    renv_config_decode_envvar(envname, "C:/apple;C:/banana"),
    c("C:/apple", "C:/banana")
  )

  expect_equal(
    renv_config_decode_envvar(envname, "C:/apple,C:/banana"),
    c("C:/apple", "C:/banana")
  )

  expect_equal(
    renv_config_decode_envvar(envname, "/apple:/banana"),
    c("/apple", "/banana")
  )

  expect_equal(
    renv_config_decode_envvar(envname, "/apple;/banana"),
    c("/apple", "/banana")
  )

  expect_equal(
    renv_config_decode_envvar(envname, "/apple,/banana"),
    c("/apple", "/banana")
  )

})

test_that("RENV_CONFIG_REPOS_OVERRIDE is decoded appropriately", {

  envname <- "RENV_CONFIG_REPOS_OVERRIDE"

  # single unnamed repository becomes CRAN
  expect_equal(
    renv_config_decode_envvar(envname, "https://cloud.r-project.org"),
    c(CRAN = "https://cloud.r-project.org")
  )

  # single named repository
  expect_equal(
    renv_config_decode_envvar(envname, "CRAN=https://cloud.r-project.org"),
    c(CRAN = "https://cloud.r-project.org")
  )

  # multiple named repositories
  expect_equal(
    renv_config_decode_envvar(envname, "CRAN=https://cran.r-project.org;RSPM=https://packagemanager.posit.co"),
    c(CRAN = "https://cran.r-project.org", RSPM = "https://packagemanager.posit.co")
  )

  # multiple repositories with different names
  expect_equal(
    renv_config_decode_envvar(envname, "Repo1=https://repo1.com;Repo2=https://repo2.com;Repo3=https://repo3.com"),
    c(Repo1 = "https://repo1.com", Repo2 = "https://repo2.com", Repo3 = "https://repo3.com")
  )

})

test_that("the documented default of each option is the default renv uses", {

  skip_if_not_installed("yaml")

  entries <- yaml::read_yaml(system.file("config.yml", package = "renv"))
  expect_true(length(entries) > 0L)

  for (entry in entries) {
    documented <- renv_roxygen_config_default(entry) %||% next
    used <- formals(config[[entry$name]])$default
    expect_identical(parse(text = documented)[[1L]], used, info = entry$name)
  }

})

test_that("a default given as code is left to the option's description", {

  entry <- list(name = "example", code = "interactive()\n")
  expect_null(renv_roxygen_config_default(entry))

  entry <- list(name = "example", default = 20L)
  expect_identical(renv_roxygen_config_default(entry), "20L")

  entry <- list(name = "example", default = NULL)
  expect_identical(renv_roxygen_config_default(entry), "NULL")

})

# https://github.com/rstudio/renv/issues/2628
test_that("a NULL value for a configuration option gives the default", {

  local({
    renv_scope_envvars(RENV_CONFIG_TEST = "NULL")
    expect_silent(value <- renv_config_get("test", type = "numeric[1]", default = 42))
    expect_identical(value, 42)
    expect_null(renv_config_get("test", type = "numeric[1]"))
    expect_identical(renv_config_get("test", type = "logical[1]", default = TRUE), TRUE)
    expect_identical(renv_config_get("test", type = "character[*]", default = "*"), "*")
    expect_identical(renv_config_get("test", type = "*", default = "auto"), "auto")
  })

  local({
    renv_scope_options(renv.config.test = function() NULL)
    expect_silent(
      value <- renv_config_get(
        name    = "test",
        type    = "integer[1]",
        default = 4L,
        args    = list()
      )
    )
    expect_identical(value, 4L)
  })

})

# https://github.com/rstudio/renv/issues/2628
test_that("the install timeout can be set to NULL in the environment", {

  renv_scope_envvars(RENV_CONFIG_INSTALL_TIMEOUT = "NULL")
  expect_silent(timeout <- renv_graph_install_timeout())
  expect_identical(timeout, Inf)

})
