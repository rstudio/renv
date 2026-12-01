
test_that("update() finds packages requiring updates from CRAN", {

  skip_on_cran()

  renv_tests_scope()
  init()

  install("breakfast@0.1.0")
  expect_true(renv_package_version("breakfast") == "0.1.0")

  update()
  expect_true(renv_package_version("breakfast") == "1.0.0")

})

test_that("update() can upgrade GitHub packages", {

  skip_if(getRversion() < "3.5.3")
  skip_on_cran()
  skip_if_no_github_auth()
  skip_slow()

  renv_tests_scope()
  init()

  # download old commit from GitHub and track master
  install("kevinushey/skeleton@5fd5d3bc616794f869e47fdf3a8b4bcaa2afcf53")

  pkgpath <- find.package("skeleton")
  descpath <- file.path(pkgpath, "DESCRIPTION")

  dcf <- renv_dcf_read(descpath)
  expect_true(dcf$Version == "0.0.0.9000")

  remotes <- dcf[grep("^Remote", names(dcf))]
  remotes$RemoteRef <- "master"
  renv_package_augment(pkgpath, remotes)

  # try updating
  update(packages = "skeleton")

  # check for new version of package
  dcf <- renv_dcf_read(descpath)
  expect_true(dcf$Version == "1.0.1")

})

test_that("update() can upgrade Git packages", {

  skip_if(getRversion() < "3.5.3")
  skip_on_cran()
  skip_if_no_github_auth()
  skip_slow()

  # this test appears to fail on CI (ssh clone from GitHub disallowed?)
  testthat::skip_on_ci()

  renv_tests_scope()
  init()

  # download old commit from GitHub and track master
  local({
    renv_scope_envvars(RENV_AUTOLOADER_ENABLED = FALSE)
    remotes::install_git(
      url          = "https://github.com/kevinushey/skeleton",
      ref          = "5fd5d3bc616794f869e47fdf3a8b4bcaa2afcf53",
      quiet        = TRUE,
      INSTALL_opts = "--no-multiarch"
    )
  })

  pkgpath <- find.package("skeleton")
  descpath <- file.path(pkgpath, "DESCRIPTION")

  dcf <- renv_dcf_read(descpath)
  expect_true(dcf$Version == "0.0.0.9000")

  remotes <- dcf[grep("^Remote", names(dcf))]
  remotes$RemoteRef <- "master"
  renv_package_augment(pkgpath, remotes)

  # try updating
  update(packages = "skeleton")

  # check for new version of package
  dcf <- renv_dcf_read(descpath)
  expect_true(dcf$Version == "1.0.1")

})

test_that("can upgrade bitbucket", {

  skip_on_cran()

  latest <- outdated <- renv_remotes_resolve("bitbucket::kevinushey/skeleton")
  outdated$Version <- "1.0.0"
  outdated$RemoteSha <- "5fd5d3b"

  updated <- renv_update_find(list(outdated))

  expect_equal(updated$skeleton$Version, latest$Version)
  expect_equal(updated$skeleton$RemoteSha, latest$RemoteSha)

})

test_that("can upgrade gitlab", {

  skip_on_cran()

  latest <- outdated <- renv_remotes_resolve("gitlab::kevinushey/skeleton")
  outdated$Version <- "1.0.0"
  outdated$RemoteSha <- "5fd5d3b"

  updated <- renv_update_find(list(outdated))

  expect_equal(updated$skeleton$Version, latest$Version)
  expect_equal(updated$skeleton$RemoteSha, latest$RemoteSha)

})

test_that("we guard against invalid mc.cores values", {

  skip_on_windows()
  renv_scope_options(renv.config.updates.parallel = TRUE)

  local({
    renv_scope_options(mc.cores = 4L)
    expect_equal(renv_parallel_cores(), 4L)
  })

  local({
    renv_scope_options(mc.cores = NA)
    expect_equal(renv_parallel_cores(), 1L)
  })

  local({
    renv_scope_options(mc.cores = "oops")
    expect_equal(renv_parallel_cores(), 1L)
  })

})

test_that("we don't fork in Positron", {

  skip_on_windows()
  renv_scope_options(renv.config.updates.parallel = TRUE, mc.cores = 4L)
  renv_scope_envvars(POSITRON = "1")

  expect_equal(renv_parallel_cores(), 1L)

})

test_that("update() ignores packages in other libraries by default", {

  skip_on_cran()
  renv_tests_scope()

  # set up dummy library path
  library <- renv_scope_tempfile("renv-library-")
  ensure_directory(library)
  .libPaths(c(.libPaths()[[1L]], library, .Library))

  # install an older version of a package into that library
  install("bread@0.1.0", library = library)
  expect_equal(renv_package_version("bread"), "0.1.0")

  # call update(); nothing should happen
  update()
  expect_equal(renv_package_version("bread"), "0.1.0")

  # use update(all = TRUE); updated version should be installed
  update(all = TRUE)
  expect_equal(renv_package_version("bread"), "1.0.0")

})

# https://github.com/rstudio/renv/issues/2204
test_that("update() finds newer versions of packages in the cellar", {

  skip_on_cran()
  renv_tests_scope()

  cellar <- renv_scope_tempfile("renv-cellar-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)
  renv_scope_options(renv.config.cache.enabled = FALSE)

  # install a package that is only available from the cellar
  file.copy(renv_tests_path("local/skeleton/skeleton_1.0.0.tar.gz"), cellar)
  install("skeleton")
  expect_equal(renv_package_version("skeleton"), "1.0.0")

  # nothing newer is in the cellar yet
  update()
  expect_equal(renv_package_version("skeleton"), "1.0.0")

  # a newer version is then added to the cellar, along with a
  # file whose name does not hold a valid version
  file.copy(renv_tests_path("local/skeleton/skeleton_1.0.1.tar.gz"), cellar)
  file.create(file.path(cellar, "skeleton_1.0.1 (1).tar.gz"))
  updates <- update(check = TRUE)
  expect_equal(updates$new$skeleton$Version, "1.0.1")

  update()
  expect_equal(renv_package_version("skeleton"), "1.0.1")

})
