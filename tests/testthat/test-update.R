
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

# write the index that the test repository serves for packages of a binary
# type, listing the packages given as the text of their index entries
renv_tests_update_binary_index <- function(type, entries) {

  url <- contrib.url(getOption("repos")[["CRAN"]], type)
  prefix <- if (renv_platform_windows()) "^file:///" else "^file://"
  contrib <- sub(prefix, "", url)

  ensure_directory(contrib)
  writeLines(paste(entries, collapse = "\n\n"), con = file.path(contrib, "PACKAGES"))

}

# https://github.com/rstudio/renv/issues/1188
test_that("update() waits for binaries of the types a project names", {

  skip_on_cran()
  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  # a binary type for a platform other than the one running the tests, and
  # the only kind of platform that falafel supports
  type <- if (renv_platform_windows()) "mac.binary.big-sur-arm64" else "win.binary"
  ostype <- .Platform$OS.type

  descriptions <- list(
    heredoc("
      Package: tahini
      Version: 1.0.0
      NeedsCompilation: yes
    "),
    heredoc("
      Package: tahini
      Version: 2.0.0
      NeedsCompilation: yes
    "),
    heredoc("
      Package: hummus
      Version: 1.0.0
      Imports: tahini
      NeedsCompilation: no
    "),
    heredoc("
      Package: hummus
      Version: 2.0.0
      Imports: tahini (>= 1.0.0)
      NeedsCompilation: no
    "),
    heredoc("
      Package: baba
      Version: 1.0.0
      Imports: tahini
      NeedsCompilation: no
    "),
    heredoc("
      Package: baba
      Version: 2.0.0
      Imports: tahini (>= 2.0.0)
      NeedsCompilation: no
    "),
    heredoc("
      Package: fattoush
      Version: 1.0.0
      Imports: baba
      NeedsCompilation: no
    "),
    heredoc("
      Package: fattoush
      Version: 2.0.0
      Imports: baba (>= 2.0.0)
      NeedsCompilation: no
    "),
    heredoc("
      Package: falafel
      Version: 1.0.0
      NeedsCompilation: yes
      OS_type: <ostype>
    "),
    heredoc("
      Package: falafel
      Version: 2.0.0
      NeedsCompilation: yes
      OS_type: <ostype>
    ")
  )

  descriptions <- lapply(descriptions, gsub, pattern = "<ostype>", replacement = ostype)
  renv_tests_scope_repos_custom(descriptions)

  install(c("tahini@1.0.0", "hummus@1.0.0", "falafel@1.0.0", "baba@1.0.0", "fattoush@1.0.0"))
  settings$update.filter(type)

  # the other platform only has a binary of the older tahini
  index <- heredoc("
    Package: tahini
    Version: 1.0.0
  ")

  renv_tests_update_binary_index(type, index)

  # tahini is held back, and so is baba, whose update needs the newer tahini,
  # and in turn fattoush, whose update needs the newer baba. hummus has no
  # compiled code and is content with the installed tahini, and falafel does
  # not support the other platform, so neither has to wait
  updates <- update(check = TRUE)
  expect_setequal(names(updates$new), c("hummus", "falafel"))

  # baba waits for tahini even when it is the only package being updated
  update("baba")
  expect_equal(renv_package_version("tahini"), "1.0.0")
  expect_equal(renv_package_version("baba"), "1.0.0")

  # and fattoush waits for baba
  update("fattoush")
  expect_equal(renv_package_version("baba"), "1.0.0")
  expect_equal(renv_package_version("fattoush"), "1.0.0")

  update()
  expect_equal(renv_package_version("tahini"), "1.0.0")
  expect_equal(renv_package_version("baba"), "1.0.0")
  expect_equal(renv_package_version("fattoush"), "1.0.0")
  expect_equal(renv_package_version("hummus"), "2.0.0")
  expect_equal(renv_package_version("falafel"), "2.0.0")

  expect_snapshot(. <- update(check = TRUE), transform = function(output) {
    gsub(type, "<type>", output, fixed = TRUE)
  })

  # once the binary of the newer tahini is published, tahini is updated
  index <- heredoc("
    Package: tahini
    Version: 2.0.0
  ")

  renv_tests_update_binary_index(type, index)

  update()
  expect_equal(renv_package_version("tahini"), "2.0.0")
  expect_equal(renv_package_version("baba"), "2.0.0")
  expect_equal(renv_package_version("fattoush"), "2.0.0")

  # with nothing left to update, there is nothing to hold back
  expect_true(update(check = TRUE))

})

# https://github.com/rstudio/renv/issues/2658
test_that("update() only upgrades dependencies to versions allowed by update.filter", {

  skip_on_cran()
  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  type <- if (renv_platform_windows()) "mac.binary.big-sur-arm64" else "win.binary"
  settings$update.filter(type)
  index <- "Package: tahini\nVersion: 1.0.0"
  descriptions <- list(
    "Package: tahini\nVersion: 1.0.0\nNeedsCompilation: yes",
    "Package: tahini\nVersion: 2.0.0\nNeedsCompilation: yes",
    "Package: hummus\nVersion: 1.0.0\nImports: tahini\nNeedsCompilation: no",
    "Package: hummus\nVersion: 2.0.0\nImports: tahini (>= 2.0.0)\nNeedsCompilation: no",
    "Package: baba\nVersion: 1.0.0\nImports: hummus\nNeedsCompilation: no",
    "Package: baba\nVersion: 2.0.0\nImports: hummus\nNeedsCompilation: no"
  )

  renv_tests_scope_repos_custom(descriptions)
  renv_tests_update_binary_index(type, index)
  original <- c("tahini@1.0.0", "hummus@1.0.0", "baba@1.0.0")
  for (packages in list(NULL, "baba")) {
    install(original)
    expect_identical(names(update(packages, check = TRUE)$new), "baba")
    update(packages, prompt = FALSE)
    expect_equal(renv_package_version("baba"), "2.0.0")
    expect_equal(renv_package_version("hummus"), "1.0.0")
    expect_equal(renv_package_version("tahini"), "1.0.0")
  }

  # Only the unrequested hummus 3 needs cumin, so its requirement on
  # tahini mustn't prevent a selective update of baba.
  descriptions <- c(descriptions, list(
    "Package: hummus\nVersion: 3.0.0\nImports: cumin\nNeedsCompilation: no",
    "Package: cumin\nVersion: 1.0.0\nImports: tahini (>= 2.0.0)\nNeedsCompilation: no"
  ))
  renv_tests_scope_repos_custom(descriptions)
  renv_tests_update_binary_index(type, index)
  install("baba@1.0.0")
  update("baba", prompt = FALSE)
  expect_equal(renv_package_version("baba"), "2.0.0")
  expect_equal(renv_package_version("hummus"), "1.0.0")
  expect_false(renv_package_installed("cumin"))

  # Now baba itself needs cumin. The initial check can't see the
  # requirement, as cumin isn't installed.
  descriptions <- c(descriptions, list(
    "Package: baba\nVersion: 3.0.0\nImports: cumin\nNeedsCompilation: no",
    "Package: pita\nVersion: 1.0.0\nNeedsCompilation: no",
    "Package: pita\nVersion: 2.0.0\nNeedsCompilation: no"
  ))
  renv_tests_scope_repos_custom(descriptions)
  renv_tests_update_binary_index(type, index)

  # A conflict discovered after the update plan has been confirmed must
  # leave the library unchanged, including independent updates in the plan.
  install("pita@1.0.0")
  expect_error(
    update(c("baba", "pita"), prompt = FALSE),
    "'cumin' requires 'tahini >= 2.0.0'",
    fixed = TRUE
  )
  expect_equal(renv_package_version("pita"), "1.0.0")
  expect_equal(renv_package_version("baba"), "2.0.0")
  expect_equal(renv_package_version("tahini"), "1.0.0")
  expect_false(renv_package_installed("cumin"))

  # If tahini disappears after the update check, don't mistake it for
  # a new dependency, even though a cached copy is available.
  local({
    path <- file.path(renv_libpaths_active(), "tahini")
    saved <- renv_scope_tempfile("renv-tahini-")
    local_mocked_bindings(renv_install_preflight = function(...) {
      stopifnot(file.rename(path, saved))
      TRUE
    })
    expect_error(update("baba", prompt = FALSE), "'tahini' is no longer installed", fixed = TRUE)
    expect_false(renv_package_installed("tahini"))
    stopifnot(file.rename(saved, path))
  })

  # install() remains the explicit way to bypass update.filter.
  install("tahini@2.0.0")
  expect_equal(renv_package_version("tahini"), "2.0.0")

})

test_that("update.filter checks the version selected by the project", {

  skip_on_cran()
  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  type <- if (renv_platform_windows()) "mac.binary.big-sur-arm64" else "win.binary"
  settings$update.filter(type)
  renv_tests_scope_repos_custom(list(
    "Package: tahini\nVersion: 1.0.0\nNeedsCompilation: yes",
    "Package: tahini\nVersion: 1.1.0\nNeedsCompilation: yes",
    "Package: tahini\nVersion: 2.0.0\nNeedsCompilation: yes",
    "Package: baba\nVersion: 1.0.0\nImports: tahini\nNeedsCompilation: no",
    "Package: baba\nVersion: 2.0.0\nImports: tahini\nNeedsCompilation: no"
  ))
  install(c("tahini@1.0.0", "baba@1.0.0"))
  writeLines(c("Type: Project", "Imports: tahini (== 1.1.0)"), "DESCRIPTION")

  renv_tests_update_binary_index(type, "Package: tahini\nVersion: 1.0.0")
  expect_error(update("baba", prompt = FALSE), "update.filter", fixed = TRUE)
  expect_equal(renv_package_version("tahini"), "1.0.0")

  renv_tests_update_binary_index(type, "Package: tahini\nVersion: 1.1.0")
  update("baba", prompt = FALSE)
  expect_equal(renv_package_version("baba"), "2.0.0")
  expect_equal(renv_package_version("tahini"), "1.1.0")

})

# https://github.com/rstudio/renv/issues/2699
test_that("update.filter holds back updates that need a held-back package outside the project library", {

  skip_on_cran()
  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  type <- if (renv_platform_windows()) "mac.binary.big-sur-arm64" else "win.binary"
  settings$update.filter(type)
  renv_tests_scope_repos_custom(list(
    "Package: tahini\nVersion: 1.0.0\nNeedsCompilation: yes",
    "Package: tahini\nVersion: 2.0.0\nNeedsCompilation: yes",
    "Package: baba\nVersion: 1.0.0\nImports: tahini\nNeedsCompilation: no",
    "Package: baba\nVersion: 2.0.0\nImports: tahini (>= 2.0.0)\nNeedsCompilation: no",
    "Package: pita\nVersion: 1.0.0\nNeedsCompilation: no",
    "Package: pita\nVersion: 2.0.0\nNeedsCompilation: no"
  ))
  renv_tests_update_binary_index(type, "Package: tahini\nVersion: 1.0.0")

  # tahini is installed in another library, as R's recommended packages are
  projlib <- renv_libpaths_active()
  sitelib <- renv_scope_tempfile("renv-site-")
  ensure_directory(sitelib)
  install("tahini@1.0.0", library = sitelib)
  renv_scope_libpaths(c(projlib, sitelib, .libPaths()))
  install(c("baba@1.0.0", "pita@1.0.0"))
  expect_false(file.exists(file.path(projlib, "tahini")))

  # baba waits for tahini, and pita is updated
  expect_identical(names(update(check = TRUE)$new), "pita")
  update(prompt = FALSE)
  expect_equal(renv_package_version("baba"), "1.0.0")
  expect_equal(renv_package_version("pita"), "2.0.0")
  expect_equal(renv_package_version("tahini"), "1.0.0")
  expect_false(file.exists(file.path(projlib, "tahini")))

  # the same goes for a package the project ignores
  renv_scope_libpaths(c(projlib, .libPaths()[-(1:2)]))
  install(c("tahini@1.0.0", "pita@1.0.0"))
  settings$ignored.packages("tahini")

  expect_identical(names(update(check = TRUE)$new), "pita")
  update(prompt = FALSE)
  expect_equal(renv_package_version("baba"), "1.0.0")
  expect_equal(renv_package_version("pita"), "2.0.0")
  expect_equal(renv_package_version("tahini"), "1.0.0")

})

test_that("update.filter checks repository dependencies of a Git update", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")
  renv_tests_scope(isolated = TRUE)
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  type <- if (renv_platform_windows()) "mac.binary.big-sur-arm64" else "win.binary"
  settings$update.filter(type)
  renv_tests_scope_repos_custom(list(
    "Package: flour\nVersion: 1.0.0\nNeedsCompilation: yes",
    "Package: flour\nVersion: 2.0.0\nNeedsCompilation: yes",
    "Package: yeast\nVersion: 1.0.0\nNeedsCompilation: yes",
    "Package: pita\nVersion: 1.0.0\nNeedsCompilation: no",
    "Package: pita\nVersion: 2.0.0\nNeedsCompilation: no"
  ))

  repo <- renv_tests_git_init()
  url <- paste0("file://", renv_path_normalize(repo))
  renv_tests_git_scope_spec("baker/bread", list(url = url, repo = "bread"))
  renv_tests_git_commit(repo, "1.0.0", depends = "flour")
  install(c("baker/bread", "flour@1.0.0", "pita@1.0.0"))
  renv_tests_git_commit(repo, "2.0.0", depends = "flour (>= 2.0.0), yeast")

  # bread's new commit waits for flour, as its repository update would,
  # and the other updates go ahead (#2699)
  renv_tests_update_binary_index(type, "Package: flour\nVersion: 1.0.0")
  expect_identical(names(update(check = TRUE)$new), "pita")
  update(prompt = FALSE)
  expect_equal(renv_package_version("bread"), "1.0.0")
  expect_equal(renv_package_version("flour"), "1.0.0")
  expect_equal(renv_package_version("pita"), "2.0.0")

  # No binary is available for yeast, but it's a new dependency.
  expect_false(renv_package_installed("yeast"))
  renv_tests_update_binary_index(type, "Package: flour\nVersion: 2.0.0")
  update("bread", prompt = FALSE)
  expect_equal(renv_package_version("bread"), "2.0.0")
  expect_equal(renv_package_version("flour"), "2.0.0")
  expect_equal(renv_package_version("yeast"), "1.0.0")

  # An update that drops a dependency must not reinstall it from the
  # previous commit's snapshot record.
  renv_tests_git_commit(repo, "3.0.0")
  remove("yeast")
  update("bread", prompt = FALSE)
  expect_equal(renv_package_version("bread"), "3.0.0")
  expect_false(renv_package_installed("yeast"))

})

# https://github.com/rstudio/renv/issues/2687
test_that("the 'binary' filter waits for binaries in repositories activated by resolution", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")
  renv_tests_scope(isolated = TRUE)
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  settings$bioconductor.enabled(TRUE)
  settings$update.filter("binary")

  # a stand-in for Bioconductor, the only repository with binaries
  type <- setdiff(renv_pkgtype_cran(), .Platform$pkgType)[[1L]]
  renv_tests_scope_repos_custom(list(
    "Package: rye\nVersion: 1.0.0",
    "Package: BiocVersion\nVersion: 3.24.0"
  ))
  renv_tests_update_binary_index(type, "Package: caraway\nVersion: 1.0.0")
  bioc <- getOption("repos")
  local_mocked_bindings(renv_bioconductor_repos = function(...) {
    c(BioCsoft = bioc[["CRAN"]])
  })

  renv_tests_scope_repos_custom(list(
    "Package: caraway\nVersion: 1.0.0\nNeedsCompilation: yes",
    "Package: caraway\nVersion: 2.0.0\nNeedsCompilation: yes",
    "Package: BiocManager\nVersion: 1.30.26"
  ))

  repo <- renv_tests_git_init()
  url <- paste0("file://", renv_path_normalize(repo))
  renv_tests_git_scope_spec("baker/bread", list(url = url, repo = "bread"))
  renv_tests_git_commit(repo, "1.0.0", depends = "caraway")
  install(c("baker/bread", "caraway@1.0.0"))

  # The new commit needs Bioconductor, which update() can't know until
  # resolution reads its DESCRIPTION.
  renv_tests_git_commit(repo, "2.0.0", depends = "caraway (>= 2.0.0)")
  local({
    renv_scope_wd(repo)
    cat("biocViews: Software\n", file = "DESCRIPTION", append = TRUE)
    renv_system_exec("git", c("commit", "--quiet", "-am", "bioc"), action = "git commit")
  })

  expected <- sprintf(
    "'bread' requires 'caraway >= 2.0.0', but 'update.filter' is holding back 'caraway 2.0.0' (waiting for %s)",
    type
  )

  expect_error(update("bread", prompt = FALSE), expected, fixed = TRUE)
  expect_equal(renv_package_version("bread"), "1.0.0")
  expect_equal(renv_package_version("caraway"), "1.0.0")

  # The update of caraway itself was checked before Bioconductor was active.
  expect_error(update(prompt = FALSE), expected, fixed = TRUE)
  expect_equal(renv_package_version("bread"), "1.0.0")
  expect_equal(renv_package_version("caraway"), "1.0.0")

  local({
    renv_scope_options(repos = bioc)
    renv_tests_update_binary_index(type, "Package: caraway\nVersion: 2.0.0")
  })

  expect_false(renv_package_installed("BiocManager"))
  expect_false(renv_package_installed("BiocVersion"))

  # the commit declares biocViews, and so is taken to be Bioconductor's;
  # BiocManager comes with it, but not BiocVersion, which is left out
  update("bread", exclude = "BiocVersion", prompt = FALSE)
  expect_equal(renv_package_version("bread"), "2.0.0")
  expect_equal(renv_package_version("caraway"), "2.0.0")
  expect_true(renv_package_installed("BiocManager"))
  expect_false(renv_package_installed("BiocVersion"))

})

# https://github.com/rstudio/renv/issues/2697
test_that("the 'binary' filter only waits for binaries of packages that a repository builds", {

  skip_on_cran()
  renv_tests_scope(isolated = TRUE)
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  settings$update.filter("binary")

  # a repository that has binaries, but only of its own packages, as
  # Bioconductor's repositories do
  type <- setdiff(renv_pkgtype_cran(), .Platform$pkgType)[[1L]]
  renv_tests_scope_repos_custom(list(
    "Package: fennel\nVersion: 1.0.0\nNeedsCompilation: yes",
    "Package: fennel\nVersion: 2.0.0\nNeedsCompilation: yes"
  ))
  renv_tests_update_binary_index(type, "Package: fennel\nVersion: 1.0.0")
  binaries <- getOption("repos")[["CRAN"]]

  # a repository that only has sources
  renv_tests_scope_repos_custom(list(
    "Package: anise\nVersion: 1.0.0\nNeedsCompilation: yes",
    "Package: anise\nVersion: 2.0.0\nNeedsCompilation: yes"
  ))
  sources <- getOption("repos")[["CRAN"]]

  renv_scope_options(repos = c(CRAN = sources, BioCsoft = binaries))
  install(c("anise@1.0.0", "fennel@1.0.0"))

  # a type that the project names is waited for by every package
  settings$update.filter(type)
  expect_true(update(check = TRUE))

  # no binary of anise is coming, so its update has nothing to wait for;
  # fennel still waits for the binary of its new version
  settings$update.filter("binary")
  updates <- update(check = TRUE)
  expect_named(updates$new, "anise")

  update(prompt = FALSE)
  expect_equal(renv_package_version("anise"), "2.0.0")
  expect_equal(renv_package_version("fennel"), "1.0.0")

})

# https://github.com/rstudio/renv/issues/2697
test_that("binaries that a repository activated by resolution doesn't build are not waited for", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")
  renv_tests_scope(isolated = TRUE)
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  settings$bioconductor.enabled(TRUE)
  settings$update.filter("binary")

  # a stand-in for Bioconductor, with binaries of its own packages alone
  type <- setdiff(renv_pkgtype_cran(), .Platform$pkgType)[[1L]]
  renv_tests_scope_repos_custom(list(
    "Package: fennel\nVersion: 1.0.0",
    "Package: BiocVersion\nVersion: 3.24.0"
  ))
  renv_tests_update_binary_index(type, "Package: fennel\nVersion: 1.0.0")
  bioc <- getOption("repos")
  local_mocked_bindings(renv_bioconductor_repos = function(...) {
    c(BioCsoft = bioc[["CRAN"]])
  })

  renv_tests_scope_repos_custom(list(
    "Package: anise\nVersion: 1.0.0\nNeedsCompilation: yes",
    "Package: anise\nVersion: 2.0.0\nNeedsCompilation: yes",
    "Package: BiocManager\nVersion: 1.30.26"
  ))

  repo <- renv_tests_git_init()
  url <- paste0("file://", renv_path_normalize(repo))
  renv_tests_git_scope_spec("baker/bread", list(url = url, repo = "bread"))

  # anise is upgraded as a dependency of bread, and then as an update that
  # update() found itself, before Bioconductor was active
  for (packages in list("bread", NULL)) {

    renv_tests_git_commit(repo, "1.0.0", depends = "anise")
    install(c("baker/bread", "anise@1.0.0"))
    expect_equal(renv_package_version("bread"), "1.0.0")
    expect_equal(renv_package_version("anise"), "1.0.0")

    # The new commit needs Bioconductor, which update() can't know until
    # resolution reads its DESCRIPTION.
    renv_tests_git_commit(repo, "2.0.0", depends = "anise (>= 2.0.0)")
    local({
      renv_scope_wd(repo)
      cat("biocViews: Software\n", file = "DESCRIPTION", append = TRUE)
      renv_system_exec("git", c("commit", "--quiet", "-am", "bioc"), action = "git commit")
    })

    expect_false(renv_package_installed("BiocManager"))
    expect_false(renv_package_installed("BiocVersion"))

    update(packages, prompt = FALSE)
    expect_equal(renv_package_version("bread"), "2.0.0")
    expect_equal(renv_package_version("anise"), "2.0.0")
    expect_true(renv_package_installed("BiocManager"))
    expect_true(renv_package_installed("BiocVersion"))

    # for the next round
    remove(c("BiocManager", "BiocVersion"))

  }

})

test_that("updates are checked for the binaries of a repository activated by resolution", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")
  renv_tests_scope(isolated = TRUE)
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  settings$bioconductor.enabled(TRUE)
  settings$update.filter("binary")

  # a stand-in for Bioconductor, the only repository with binaries of anise
  type <- setdiff(renv_pkgtype_cran(), .Platform$pkgType)[[1L]]
  renv_tests_scope_repos_custom(list("Package: fennel\nVersion: 1.0.0"))
  renv_tests_update_binary_index(type, "Package: anise\nVersion: 1.0.0")
  bioc <- getOption("repos")
  local_mocked_bindings(renv_bioconductor_repos = function(...) {
    c(BioCsoft = bioc[["CRAN"]])
  })

  # the project's repository has binaries of the same type, but none of anise
  renv_tests_scope_repos_custom(list(
    "Package: anise\nVersion: 1.0.0\nNeedsCompilation: yes",
    "Package: anise\nVersion: 2.0.0\nNeedsCompilation: yes",
    "Package: cumin\nVersion: 1.0.0\nNeedsCompilation: yes"
  ))
  renv_tests_update_binary_index(type, "Package: cumin\nVersion: 1.0.0")

  repo <- renv_tests_git_init()
  url <- paste0("file://", renv_path_normalize(repo))
  renv_tests_git_scope_spec("baker/bread", list(url = url, repo = "bread"))
  renv_tests_git_commit(repo, "1.0.0", depends = "anise")
  install(c("baker/bread", "anise@1.0.0"))

  renv_tests_git_commit(repo, "2.0.0", depends = "anise (>= 2.0.0)")
  local({
    renv_scope_wd(repo)
    cat("biocViews: Software\n", file = "DESCRIPTION", append = TRUE)
    renv_system_exec("git", c("commit", "--quiet", "-am", "bioc"), action = "git commit")
  })

  # update() finds the update of anise while no repository has a binary of
  # it. The binary it has to wait for is only seen once the update of
  # bread has activated Bioconductor.
  expected <- sprintf(
    "'bread' requires 'anise >= 2.0.0', but 'update.filter' is holding back 'anise 2.0.0' (waiting for %s)",
    type
  )

  expect_error(update(prompt = FALSE), expected, fixed = TRUE)
  expect_equal(renv_package_version("bread"), "1.0.0")
  expect_equal(renv_package_version("anise"), "1.0.0")

})

test_that("the 'binary' filter keeps waiting for binaries of an unreachable repository", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")
  renv_tests_scope(isolated = TRUE)
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  settings$update.filter("binary")
  renv_tests_scope_repos_custom(list(
    "Package: caraway\nVersion: 1.0.0\nNeedsCompilation: yes",
    "Package: caraway\nVersion: 2.0.0\nNeedsCompilation: yes",
    "Package: cumin\nVersion: 1.0.0\nImports: caraway (>= 2.0.0)\nNeedsCompilation: no"
  ))

  repo <- renv_tests_git_init()
  url <- paste0("file://", renv_path_normalize(repo))
  renv_tests_git_scope_spec("baker/bread", list(url = url, repo = "bread"))
  renv_tests_git_commit(repo, "1.0.0", depends = "caraway")
  install(c("baker/bread", "caraway@1.0.0"))
  renv_tests_git_commit(repo, "2.0.0", depends = "cumin")

  # The index of these binaries times out, so they may yet be available.
  # update() holds back caraway 2.0.0, which cumin, a new dependency of
  # bread, requires. That's only seen during installation, which checks
  # the index again and finds it memoized.
  unreachable <- setdiff(renv_pkgtype_cran(), .Platform$pkgType)[[1L]]
  query <- renv_available_packages_query_impl
  local_mocked_bindings(renv_available_packages_query_impl = function(url, type, errors) {

    if (type != unreachable)
      return(query(url, type, errors))

    error <- simpleError("Timeout was reached")
    error$method <- "curl"
    error$status <- 28L
    assign(url, list(error), envir = errors)
    NULL

  })

  expected <- sprintf(
    "'cumin' requires 'caraway >= 2.0.0', but 'update.filter' is holding back 'caraway 2.0.0' (waiting for %s)",
    unreachable
  )

  expect_error(update(prompt = FALSE), expected, fixed = TRUE)
  expect_equal(renv_package_version("bread"), "1.0.0")
  expect_equal(renv_package_version("caraway"), "1.0.0")
  expect_false(renv_package_installed("cumin"))

})

test_that("sequential retrieval keeps the version approved by update.filter", {

  skip_on_cran()
  renv_tests_scope(isolated = TRUE)
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)
  settings$use.cache(FALSE)

  type <- if (renv_platform_windows()) "mac.binary.big-sur-arm64" else "win.binary"
  settings$update.filter(type)
  renv_tests_scope_repos_custom(list("Package: spice\nVersion: 2.0.0\nNeedsCompilation: yes"))
  renv_tests_update_binary_index(type, "Package: spice\nVersion: 2.0.0")
  first <- getOption("repos")[["CRAN"]]
  renv_tests_scope_repos_custom(list(
    "Package: spice\nVersion: 1.0.0\nNeedsCompilation: yes",
    "Package: spice\nVersion: 3.0.0\nNeedsCompilation: yes",
    "Package: sauce\nVersion: 1.0.0\nImports: spice\nRemotes: FIRST::spice",
    "Package: pie\nVersion: 1.0.0\nImports: spice (== 2.0.0)",
    "Package: dish\nVersion: 1.0.0\nImports: sauce\nNeedsCompilation: no",
    "Package: dish\nVersion: 2.0.0\nImports: sauce, pie\nNeedsCompilation: no"
  ))
  second <- getOption("repos")[["CRAN"]]
  renv_scope_options(repos = c(FIRST = first, SECOND = second))
  install(c("dish@1.0.0", "sauce@1.0.0", "spice@1.0.0"))

  # Only FIRST's version has a binary. Force the sequential download
  # path, which would otherwise select the latest version again.
  urls <- renv_graph_urls
  local_mocked_bindings(renv_graph_urls = function(descriptions) {
    info <- urls(descriptions)
    info$spice <- NULL
    info
  })
  update("dish", prompt = FALSE)
  expect_equal(renv_package_version("dish"), "2.0.0")
  expect_equal(renv_package_version("spice"), "2.0.0")

  # The same requirement can call for a downgrade. Falling back to
  # the latest version would silently leave pie's requirement unmet.
  install(c("dish@1.0.0", "spice@3.0.0"))
  expect_equal(renv_package_version("spice"), "3.0.0")
  update("dish", prompt = FALSE)
  expect_equal(renv_package_version("spice"), "2.0.0")

})

test_that("update.filter checks the download repository even on fallback", {

  skip_on_cran()
  renv_tests_scope(isolated = TRUE)
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)
  settings$use.cache(FALSE)

  type <- if (renv_platform_windows()) "mac.binary.big-sur-arm64" else "win.binary"
  settings$update.filter(type)
  renv_tests_scope_repos_custom(list("Package: spice\nVersion: 2.0.0\nNeedsCompilation: yes"))
  compiled <- getOption("repos")[["CRAN"]]
  renv_tests_scope_repos_custom(list(
    "Package: spice\nVersion: 1.0.0\nNeedsCompilation: no",
    "Package: spice\nVersion: 2.0.0\nNeedsCompilation: no\nTitle: Plain",
    "Package: pie\nVersion: 1.0.0\nImports: spice (>= 2.0.0)",
    "Package: dish\nVersion: 1.0.0\nNeedsCompilation: no",
    "Package: dish\nVersion: 2.0.0\nImports: pie\nNeedsCompilation: no"
  ))
  renv_tests_update_binary_index(type, "Package: spice\nVersion: 1.0.0")
  plain <- getOption("repos")[["CRAN"]]
  install(c("dish@1.0.0", "spice@1.0.0"))

  # Both repositories list the same version. The download comes from
  # the first repository even if the project names the second one.
  renv_scope_options(repos = c(compiled = compiled, plain = plain))
  writeLines(c("Type: Project", "Remotes: plain::spice"), "DESCRIPTION")
  expect_error(update("dish", prompt = FALSE), "update.filter", fixed = TRUE)
  expect_equal(renv_package_version("spice"), "1.0.0")

  renv_scope_options(repos = c(plain = plain, compiled = compiled))
  local({
    # A version-only request can select a binary from the second
    # repository even though the first one has uncompiled sources.
    desc <- renv_graph_init("spice@2.0.0")$spice
    local_mocked_bindings(renv_graph_urls = function(descriptions) {
      list(spice = list(repourl = contrib.url(compiled, "win.binary")))
    })
    expect_error(
      renv_update_binaries_check(desc, NULL, list(), list(always = type)),
      "update.filter",
      fixed = TRUE
    )
  })

  # Fail the parallel download and let sequential retrieval retry it.
  writeLines(c("Type: Project", "Remotes: compiled::spice"), "DESCRIPTION")
  download <- renv_download_parallel
  local_mocked_bindings(renv_download_parallel = function(urls, ...) {
    if ("spice" %in% names(urls)) {
      expect_identical(urls[["spice"]], file.path(plain, "src/contrib/spice_2.0.0.tar.gz"))
      urls[["spice"]] <- paste0(urls[["spice"]], ".missing")
    }
    download(urls, ...)
  })
  update("dish", prompt = FALSE)
  expect_equal(renv_package_version("spice"), "2.0.0")
  expect_equal(renv_description_read(renv_package_find("spice"))$Title, "Plain")

})

test_that("update() checks and installs from the overriding repository", {

  skip_on_cran()
  renv_tests_scope(isolated = TRUE)
  init(bare = TRUE)

  renv_tests_scope_repos_custom(list(
    "Package: bread\nVersion: 1.0.0",
    "Package: bread\nVersion: 2.0.0"
  ))
  install("bread@1.0.0")
  repos <- getOption("repos")

  renv_tests_scope_repos_custom(list("Package: bread\nVersion: 1.1.0"))
  renv_scope_options(renv.config.repos.override = getOption("repos"), repos = repos)
  expect_equal(update("bread", check = TRUE)$new$bread$Version, "1.1.0")
  update("bread", prompt = FALSE)
  expect_equal(renv_package_version("bread"), "1.1.0")

})

# https://github.com/rstudio/renv/issues/2631
test_that("update() says how to install the updates it holds back", {

  skip_on_cran()
  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  type <- if (renv_platform_windows()) "mac.binary.big-sur-arm64" else "win.binary"

  descriptions <- list(
    heredoc("
      Package: pita
      Version: 1.0.0
      NeedsCompilation: yes
    "),
    heredoc("
      Package: pita
      Version: 2.0.0
      NeedsCompilation: yes
    "),
    heredoc("
      Package: dolma
      Version: 1.0.0
      Imports: pita
      NeedsCompilation: no
    "),
    heredoc("
      Package: dolma
      Version: 2.0.0
      Imports: pita (>= 2.0.0)
      NeedsCompilation: no
    ")
  )

  renv_tests_scope_repos_custom(descriptions)

  install(c("pita@1.0.0", "dolma@1.0.0"))
  settings$update.filter(type)

  index <- heredoc("
    Package: pita
    Version: 1.0.0
  ")

  renv_tests_update_binary_index(type, index)

  # the report ends with the code to run, which is run here as it is given
  output <- local({
    renv_scope_options(renv.verbose = TRUE, renv.caution.verbose = TRUE)
    capture.output(update(check = TRUE))
  })

  pattern <- "^Use `(.*)` to install them anyway[.]$"
  advice <- grep(pattern, output, value = TRUE)
  expect_length(advice, 1L)

  code <- sub(pattern, "\\1", advice)
  eval(parse(text = code))
  expect_equal(renv_package_version("pita"), "2.0.0")
  expect_equal(renv_package_version("dolma"), "2.0.0")

})

test_that("the call that installs held-back updates names their sources", {

  # an update found in a Bioconductor repository is not recorded as such
  old <- list(
    pita    = list(Package = "pita", Version = "1.0.0", Source = "Repository"),
    Biobase = list(Package = "Biobase", Version = "2.68.0", Source = "Bioconductor")
  )

  new <- list(
    pita    = list(Package = "pita", Version = "2.0.0", Source = "Repository"),
    Biobase = list(Package = "Biobase", Version = "2.70.0", Source = "Repository")
  )

  new$pita$Repository <- "CRAN"
  new$Biobase$Repository <- "BioCsoft"

  code <- renv_update_binaries_install(old, new)
  expect_identical(code, 'renv::install(c("pita@2.0.0", "bioc::Biobase@2.70.0"))')

  code <- renv_update_binaries_install(old["pita"], new["pita"])
  expect_identical(code, 'renv::install("pita@2.0.0")')

  # an update from a Git repository can wait for a held-back dependency, and
  # is named by the remote it was installed from, at its new commit (#2699)
  sha <- strrep("a", 40L)
  old <- list(
    bread = list(
      Package        = "bread",
      Version        = "1.0.0",
      Source         = "GitHub",
      RemoteType     = "github",
      RemoteHost     = "github.example.com/api/v3",
      RemoteUsername = "baker",
      RemoteRepo     = "bread",
      RemoteRef      = "release",
      RemoteSha      = strrep("0", 40L)
    ),
    rye = list(
      Package      = "rye",
      Version      = "1.0.0",
      Source       = "git",
      RemoteType   = "git",
      RemoteUrl    = "https://example.com/baker/loaves.git",
      RemoteSubdir = "rye",
      RemoteRef    = "release",
      RemoteSha    = strrep("0", 40L)
    )
  )

  # the update records found for these hold less than the installed records
  new <- list(
    bread = list(Package = "bread", Version = "2.0.0", Source = "GitHub", RemoteSha = sha),
    rye   = list(Package = "rye", Version = "2.0.0", Source = "git", RemoteSha = sha)
  )

  code <- renv_update_binaries_install(old, new)
  remotes <- c(
    sprintf("github@github.example.com/api/v3::baker/bread@%s", sha),
    sprintf("git::https://example.com/baker/loaves.git:rye@%s", sha)
  )
  expect_identical(code, sprintf("renv::install(%s)", stringify(remotes)))

  remote <- renv_remotes_parse(remotes[[2L]])
  expect_identical(remote[c("url", "subdir", "ref")], list(
    url    = "https://example.com/baker/loaves.git",
    subdir = "rye",
    ref    = sha
  ))

})

test_that("the 'binary' filter waits for the binaries that CRAN builds", {

  skip_on_cran()
  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  descriptions <- list(
    heredoc("
      Package: pita
      Version: 1.0.0
      NeedsCompilation: yes
    "),
    heredoc("
      Package: pita
      Version: 2.0.0
      NeedsCompilation: yes
    ")
  )

  renv_tests_scope_repos_custom(descriptions)

  install("pita@1.0.0")
  settings$update.filter("binary")

  # a repository without binaries has none to wait for
  updates <- update(check = TRUE)
  expect_named(updates$new, "pita")

  # the binaries for the platform running the tests are left out, as an
  # index for them would have update() try to install one
  types <- setdiff(renv_pkgtype_cran(), .Platform$pkgType)

  old <- heredoc("
    Package: pita
    Version: 1.0.0
  ")

  new <- heredoc("
    Package: pita
    Version: 2.0.0
  ")

  # pita waits until every platform with binaries has the newer one
  for (type in types)
    renv_tests_update_binary_index(type, old)

  for (type in head(types, n = -1L))
    renv_tests_update_binary_index(type, new)

  update()
  expect_equal(renv_package_version("pita"), "1.0.0")

  for (type in types)
    renv_tests_update_binary_index(type, new)

  update()
  expect_equal(renv_package_version("pita"), "2.0.0")

})

test_that("the 'binary' filter keeps a type whose repository cannot be reached", {

  status <- 28L
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_update_binaries_index",
    replacement = function(type, quiet = TRUE) {
      error <- simpleError("error downloading index")
      error$method <- "curl"
      error$status <- status
      renv_condition_signal("renv.index.skip", list(url = list(error)))
      list()
    }
  )

  # the request timed out, so the repository may yet have these binaries
  expect_identical(renv_update_binaries_exists("win.binary"), NA)

  # the repository answered that it has no such index
  status <- 22L
  expect_false(renv_update_binaries_exists("win.binary"))

})

test_that("binaries for other platforms are found from a Linux binary repository", {

  # Posit Package Manager serves Linux binaries from a URL of this form,
  # and the indexes for other platforms from the repository it belongs to
  root <- renv_scope_tempfile("renv-repos-")
  fmt <- if (renv_platform_windows()) "file:///%s" else "file://%s"
  repos <- sprintf(fmt, renv_path_normalize(root, mustWork = FALSE))

  renv_scope_options(
    repos = c(CRAN = file.path(repos, "bin/linux/noble-x86_64/4.5")),
    renv.index.enabled = FALSE
  )

  contrib <- file.path(root, sub("^.*/bin/", "bin/", contrib.url(repos, "win.binary")))
  ensure_directory(contrib)

  index <- heredoc("
    Package: tahini
    Version: 2.0.0
  ")

  writeLines(index, con = file.path(contrib, "PACKAGES"))

  expect_true(renv_update_binaries_available("win.binary", "tahini", "2.0.0"))
  expect_false(renv_update_binaries_available("win.binary", "tahini", "1.0.0"))
  expect_false(renv_update_binaries_available("win.binary", "hummus", "2.0.0"))

})

test_that("update() does not wait for binaries unless a project asks", {

  skip_on_cran()
  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  descriptions <- list(
    heredoc("
      Package: tzatziki
      Version: 1.0.0
      NeedsCompilation: yes
    "),
    heredoc("
      Package: tzatziki
      Version: 2.0.0
      NeedsCompilation: yes
    ")
  )

  renv_tests_scope_repos_custom(descriptions)

  install("tzatziki@1.0.0")
  expect_identical(settings$update.filter(), character())

  update()
  expect_equal(renv_package_version("tzatziki"), "2.0.0")

})

# https://github.com/rstudio/renv/issues/2719
test_that("update(check = TRUE) holds nothing back when pak is enabled", {

  skip_on_cran()
  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  type <- if (renv_platform_windows()) "mac.binary.big-sur-arm64" else "win.binary"

  descriptions <- list(
    heredoc("
      Package: sumac
      Version: 1.0.0
      NeedsCompilation: yes
    "),
    heredoc("
      Package: sumac
      Version: 2.0.0
      NeedsCompilation: yes
    ")
  )

  renv_tests_scope_repos_custom(descriptions)

  install("sumac@1.0.0")
  settings$update.filter(type)
  renv_tests_update_binary_index(type, "Package: sumac\nVersion: 1.0.0")
  expect_true(update(check = TRUE))

  # update() leaves update.filter to pak when it's enabled, so the check
  # reports the update that it would install
  renv_scope_options(renv.config.pak.enabled = TRUE)
  updates <- update(check = TRUE)
  expect_identical(names(updates$new), "sumac")

})

# https://github.com/rstudio/renv/issues/2745
test_that("update() stops when an update needs a version that no repository has", {

  skip_on_cran()
  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  descriptions <- list(
    heredoc("
      Package: tahini
      Version: 1.0.0
    "),
    heredoc("
      Package: baba
      Version: 1.0.0
      Imports: tahini
    "),
    heredoc("
      Package: baba
      Version: 2.0.0
      Imports: tahini (>= 2.0.0)
    "),
    heredoc("
      Package: pita
      Version: 1.0.0
    "),
    heredoc("
      Package: pita
      Version: 2.0.0
    ")
  )

  renv_tests_scope_repos_custom(descriptions)
  install(c("tahini", "baba@1.0.0", "pita@1.0.0"))

  # the check doesn't look at what the updates require
  updates <- update(check = TRUE)
  expect_setequal(names(updates$new), c("baba", "pita"))

  # even when installation isn't transactional, nothing is installed
  local({
    renv_scope_options(renv.config.install.transactional = FALSE)
    expect_error(
      update(prompt = FALSE),
      "'baba' requires 'tahini >= 2.0.0', but version 1.0.0 is installed",
      fixed = TRUE
    )
  })

  expect_equal(renv_package_version("baba"), "1.0.0")
  expect_equal(renv_package_version("pita"), "1.0.0")

  update(exclude = "baba", prompt = FALSE)
  expect_equal(renv_package_version("baba"), "1.0.0")
  expect_equal(renv_package_version("pita"), "2.0.0")

})

# https://github.com/rstudio/renv/issues/1876
test_that("update(lock = TRUE) does not add non-dependency packages to the lockfile", {

  skip_on_cran()

  descriptions <- list(
    "Package: bread\nVersion: 1.0.0",
    "Package: bread\nVersion: 2.0.0",
    "Package: jam\nVersion: 1.0.0",
    "Package: toast\nVersion: 1.0.0\nImports: bread",
    "Package: toast\nVersion: 2.0.0\nImports: bread, jam",
    "Package: spatial\nVersion: 1.0.0",
    "Package: spatial\nVersion: 2.0.0"
  )

  # explicit snapshot mode: unused installed packages stay out of renv.lock,
  # while updated project dependencies and their new dependencies are locked
  local({
    project <- renv_tests_scope(isolated = TRUE)
    renv_scope_options(renv.index.enabled = FALSE)
    renv_tests_scope_repos_custom(descriptions)

    writeLines(c("Type: Project", "Imports: toast"), "DESCRIPTION")
    init(bare = TRUE, settings = list(snapshot.type = "explicit"))
    install(c("toast@1.0.0", "spatial@1.0.0"), prompt = FALSE)
    snapshot(prompt = FALSE)

    update(prompt = FALSE, lock = TRUE)
    expect_equal(renv_package_version("toast"), "2.0.0")
    expect_equal(renv_package_version("bread"), "2.0.0")
    expect_equal(renv_package_version("jam"), "1.0.0")
    expect_equal(renv_package_version("spatial"), "2.0.0")

    records <- renv_lockfile_records(renv_lockfile_load(project = project))
    expect_setequal(names(records), c("bread", "jam", "toast"))
    expect_equal(records$toast$Version, "2.0.0")
    expect_equal(records$bread$Version, "2.0.0")
    expect_equal(records$jam$Version, "1.0.0")
    expect_true(quietly(status(project = project))$synchronized)
  })

  # excluding a direct dependency from updating still allows its updated
  # transitive dependency to be recorded when no renv.lock entry exists yet
  local({
    project <- renv_tests_scope(isolated = TRUE)
    renv_scope_options(renv.index.enabled = FALSE)
    renv_tests_scope_repos_custom(descriptions)

    writeLines(c("Type: Project", "Imports: toast"), "DESCRIPTION")
    init(bare = TRUE, settings = list(snapshot.type = "explicit"))
    unlink(renv_lockfile_path(project))
    install(c("toast@1.0.0", "bread@1.0.0"), prompt = FALSE)
    expect_equal(renv_package_version("bread"), "1.0.0")

    update(exclude = "toast", prompt = FALSE, lock = TRUE)
    expect_equal(renv_package_version("toast"), "1.0.0")
    expect_equal(renv_package_version("bread"), "2.0.0")

    expect_true(file.exists(renv_lockfile_path(project)))
    records <- renv_lockfile_records(renv_lockfile_load(project = project))
    expect_setequal(names(records), "bread")
    expect_equal(records$bread$Version, "2.0.0")
  })

  # implicit snapshot mode: selectively updating a non-dependency package
  # leaves the lockfile unchanged, whereas a package already recorded in
  # the lockfile is updated
  local({
    project <- renv_tests_scope("toast", isolated = TRUE)
    renv_scope_options(renv.index.enabled = FALSE)
    renv_tests_scope_repos_custom(descriptions)

    init(bare = TRUE, settings = list(snapshot.type = "implicit"))
    install(c("toast@1.0.0", "spatial@1.0.0"), prompt = FALSE)
    snapshot(prompt = FALSE)

    update("spatial", prompt = FALSE, lock = TRUE)
    expect_equal(renv_package_version("spatial"), "2.0.0")
    records <- renv_lockfile_records(renv_lockfile_load(project = project))
    expect_setequal(names(records), c("bread", "toast"))

    # a package explicitly recorded in the lockfile via install(lock = TRUE)
    # is updated when update(lock = TRUE) runs
    install("spatial@1.0.0", prompt = FALSE, lock = TRUE)
    update("spatial", prompt = FALSE, lock = TRUE)
    records <- renv_lockfile_records(renv_lockfile_load(project = project))
    expect_equal(records$spatial$Version, "2.0.0")
  })

})
