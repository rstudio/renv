
test_that("we can query our local repository during tests", {

  expected <- list.files("packages")
  drop <- c("today", if (.Platform$OS.type == "unix") "windowsonly" else "unixonly")
  expected <- setdiff(expected, drop)

  renv_tests_scope()
  ap <- available_packages(type = "source")[[1]]
  expect_setequal(ap$Package, expected)

})

test_that("repository names are not lost in the lockfile", {

  url <- "https://cloud.r-project.org"
  renv_scope_options(repos = c(Example = url))
  lockfile <- renv_lockfile_init(project = getwd())
  expect_equal(lockfile$R$Repositories, list(Example = url))

})

test_that("trailing slashes are removed from repositories on load", {
  renv_scope_options(repos = NULL)
  renv_load_r_repos(list(CRAN = "https://cloud.r-project.org/"))
  expect_equal(getOption("repos"), c(CRAN = "https://cloud.r-project.org"))
})

test_that("renv emits an error if repos option is malformed", {
  renv_tests_scope()

  # disallow malformed repos
  expect_error(snapshot(repos = 1))

  # disallow unnamed repositories
  expect_error(snapshot(repos = c("a", "b")))

  # allow zero-length repos
  lockfile <- snapshot(repos = NULL, lockfile = NULL)
  expect_true(empty(lockfile$R$Repositories))

  # explicitly allow single unnamed repository
  lockfile <- snapshot(repos = "https://cloud.r-project.org", lockfile = NULL)
  expect_equal(lockfile$R$Repositories, list(CRAN = "https://cloud.r-project.org"))

  # allow custom named repositories
  repos <- list(
    CRAN = "https://cran.rstudio.com",
    RSPM = "https://packagemanager.rstudio.com/all/latest"
  )

  lockfile <- snapshot(repos = repos, lockfile = NULL)
  expect_equal(lockfile$R$Repositories, repos)

})

test_that("renv_repos_baseurl strips contrib.url suffixes", {

  expect_equal(
    renv_repos_baseurl("https://cloud.r-project.org/src/contrib"),
    "https://cloud.r-project.org"
  )

  expect_equal(
    renv_repos_baseurl("https://cloud.r-project.org/bin/macosx/big-sur-arm64/contrib/4.4"),
    "https://cloud.r-project.org"
  )

  expect_equal(
    renv_repos_baseurl("https://cloud.r-project.org/bin/windows/contrib/4.4"),
    "https://cloud.r-project.org"
  )

})

# https://github.com/rstudio/renv/issues/2188
test_that("renv_repos_baseurl keeps a repository's own 'bin' components", {

  binurl <- "https://packagemanager.posit.co/cran/latest/bin/linux/noble-x86_64/4.5"
  expect_equal(renv_repos_baseurl(binurl), binurl)
  expect_equal(renv_repos_baseurl(file.path(binurl, "src/contrib")), binurl)

})

# https://github.com/rstudio/renv/issues/2583
test_that("renv_repos_baseurl strips the suffixes of custom binary package types", {

  repo <- "https://example.org/repo"

  suffixes <- c(
    "bin/linux/ubuntu-jammy/contrib/4.6",
    "bin/linux/contrib/4.6",
    "bin/macos/arm64/contrib/4.6",
    "bin/windows/aarch64/contrib/4.6"
  )

  for (suffix in suffixes)
    expect_equal(renv_repos_baseurl(file.path(repo, suffix)), repo)

  # a repository root which itself looks like part of such a suffix is kept
  binurl <- "https://packagemanager.posit.co/cran/latest/bin/linux/noble-x86_64/4.5"
  url <- file.path(binurl, "bin/linux/ubuntu-noble/contrib/4.5")
  expect_equal(renv_repos_baseurl(url), binurl)

})

test_that("repository names are always set", {

  skip_on_cran()
  renv_tests_scope()

  repos <- c(
    CRAN = "https://cran.r-project.org",
    PPM  = "https://packagemanager.posit.co",
    "https://renv.github.io/drat"
  )

  expected <- c(
    CRAN = "https://cran.r-project.org",
    PPM  = "https://packagemanager.posit.co",
    "https://renv.github.io/drat" = "https://renv.github.io/drat"
  )

  actual <- renv_repos_normalize(repos)
  expect_equal(actual, expected)

})

