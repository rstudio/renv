
# TODO: This test assumes 'pak' integration is disabled?
test_that("install works when DESCRIPTION contains no dependencies", {
  renv_tests_scope()
  desc <- c("Type: Package", "Package: test", "Version: 1.0")
  writeLines(desc, con = "DESCRIPTION")
  expect_length(install(), 0L)
})

test_that("binary installs are rejected on source-only macOS builds", {

  renv_tests_scope()
  platform <- .Platform
  platform$pkgType <- "source"
  renv_scope_binding(baseenv(), ".Platform", platform)
  local_mocked_bindings(renv_platform_macos = function() TRUE)

  expect_error(
    install("bread", type = "binary"),
    "type 'binary' is not supported by this build of R"
  )
  expect_false(renv_package_installed("bread"))

  expect_error(
    update("bread", type = "binary"),
    "type 'binary' is not supported by this build of R"
  )

  # only an explicit request for binaries is rejected
  expect_true(renv_install_preamble(type = "source"))
  expect_true(renv_install_preamble(type = NULL))

})

test_that("requested version in DESCRIPTION file is honored", {

  renv_tests_scope()

  desc <- c(
    "Type: Package",
    "Package: test",
    "Imports: bread (== 0.1.0), toast"
  )
  writeLines(desc, con = "DESCRIPTION")

  install()
  expect_true(renv_package_version("bread") == "0.1.0")

})

test_that("version constraints in the project DESCRIPTION are honored", {

  renv_tests_scope()
  init(bare = TRUE)

  # install an old version of 'bread'; toast depends on bread without
  # any version constraint, so installing toast would normally keep it
  install("bread@0.1.0")
  expect_equal(renv_package_version("bread"), "0.1.0")

  desc <- c(
    "Type: Project",
    "Package: myproject",
    "Imports: bread (>= 1.0.0)"
  )
  writeLines(desc, con = "DESCRIPTION")

  install("toast")
  expect_equal(renv_package_version("bread"), "1.0.0")

})

test_that("explicitly requested versions win over project DESCRIPTION constraints", {

  renv_tests_scope()
  init(bare = TRUE)

  desc <- c(
    "Type: Project",
    "Package: myproject",
    "Imports: bread (>= 1.0.0)"
  )
  writeLines(desc, con = "DESCRIPTION")

  install("bread@0.1.0")
  expect_equal(renv_package_version("bread"), "0.1.0")

})

test_that("installation failure is well-reported", {

  # TODO: test seems to fail because a connection gets
  # left open by utils::package.skeleton()
  skip_on_os("windows")

  renv_scope_tempdir()

  # init dummy library
  library <- renv_scope_tempfile("renv-library-")
  ensure_directory(library)

  # dummy environment
  envir <- new.env(parent = emptyenv())
  envir[["hello"]] <- function() {}

  # prepare dummy package
  package <- "renv.dummy.package"
  unlink(package, recursive = TRUE)
  suppressMessages(utils::package.skeleton(package, environment = envir))

  # remove broken man files
  unlink("renv.dummy.package/Read-and-delete-me")
  unlink("renv.dummy.package/man", recursive = TRUE)

  # give the package a build-time error
  writeLines("parse error", con = file.path(package, "R/error.R"))

  # try to build it and confirm error
  record <- list(Package = package, Path = package)
  expect_error(renv_install_package_impl(record))

})

# https://github.com/rstudio/renv/issues/2497
test_that("an after.install hook can be interrupted", {

  skip_on_cran()
  skip_on_os("windows")
  skip_if(getRversion() < "3.5.0", "allowInterrupts() is not available")

  renv_scope_tempdir()

  library <- renv_scope_tempfile("renv-library-")
  ensure_directory(library)
  renv_scope_libpaths(library)

  envir <- new.env(parent = emptyenv())
  envir[["hello"]] <- function() {}

  package <- "renv.hook.package"
  suppressMessages(utils::package.skeleton(package, environment = envir))
  unlink(file.path(package, "Read-and-delete-me"))
  unlink(file.path(package, "man"), recursive = TRUE)

  # the hook stands in for one that never returns, and the signal for the
  # user pressing Ctrl-C while it runs
  finished <- FALSE
  hook <- function(package) {
    tools::pskill(Sys.getpid(), tools::SIGINT)
    renv_test_spin(0.3)
    finished <<- TRUE
  }

  hooks <- list(after.install = hook)
  renv_scope_options(renv.install.package.options = list(renv.hook.package = hooks))

  # an interrupt that didn't reach the hook is still pending after the
  # install; give R the chance to signal it in here, where it is caught
  record <- list(Package = package, Path = package)
  interrupted <- tryCatch(
    {
      renv_install_package_impl(record)
      renv_test_spin(0.1)
      FALSE
    },
    interrupt = function(cnd) TRUE
  )

  expect_true(interrupted)
  expect_false(finished)

})

test_that("install forces update of dependencies as needed", {

  # TODO: this fails on CRAN presumedly because the wrong
  # version of the breakfast package is searched for; need
  # to figure out where the repositories are getting changed.
  skip_on_cran()
  renv_tests_scope("breakfast")

  # install the breakfast package
  install("breakfast")

  # ensure its dependencies were installed
  packages <- c("bread", "oatmeal", "toast")
  for (package in packages)
    expect_true(file.exists(renv_package_find(package)))

  # remove breakfast
  remove("breakfast")

  # modify 'toast' so that it's now too old
  path <- renv_package_find("toast")
  descpath <- file.path(path, "DESCRIPTION")
  desc <- renv_description_read(descpath)
  desc$Version <- "0.1.0"
  renv_dcf_write(desc, file = descpath)

  # try to install 'breakfast' again
  install("breakfast")

  # validate that 'toast' was updated to 1.0.0
  desc <- renv_description_read(package = "toast")
  expect_equal(desc$Version, "1.0.0")

})

test_that("packages can be installed from sources", {

  renv_scope_options(renv.config.cache.enabled = FALSE)

  project <- renv_tests_scope()
  init()

  # get path to package sources in local repos
  repos <- getOption("repos")[["CRAN"]]
  tarball <- file.path(repos, "src/contrib/bread_1.0.0.tar.gz")

  # try to install it
  install(tarball)
  expect_true(renv_package_version("bread") == "1.0.0")

})

test_that("various remote styles can be used during install", {

  skip_on_cran()
  skip_if_no_github_auth()

  renv_tests_scope()
  init()

  # install CRAN latest
  install("bread")
  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_version("bread") == "1.0.0")

  # install from archive
  install("bread@0.1.0")
  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_version("bread") == "0.1.0")

  # install from github
  install("kevinushey/skeleton")
  expect_true(renv_package_installed("skeleton"))
  expect_true(renv_package_version("skeleton") == "1.0.1")

  # install from github PR
  install("kevinushey/skeleton#1")
  expect_true(renv_package_installed("skeleton"))
  expect_true(renv_package_version("skeleton") == "1.0.2")

  # install from branch
  install("kevinushey/skeleton@feature/version-bump")
  expect_true(renv_package_installed("skeleton"))
  expect_true(renv_package_version("skeleton") == "1.0.2")

  # install from subdir
  install("kevinushey/subdir:subdir")
  expect_true(renv_package_installed("subdir"))
  expect_true(renv_package_version("subdir") == "0.0.0.9000")

  # install from URL to zip
  install("https://github.com/kevinushey/skeleton/archive/master.zip")
  expect_true(renv_package_installed("skeleton"))
  expect_true(renv_package_version("skeleton") == "1.0.1")

})

test_that("Remotes fields in a project DESCRIPTION are respected", {

  skip_on_cran()
  skip_if_no_github_auth()

  renv_tests_scope()
  init()

  desc <- c(
    "Type: Package",
    "Package: renv.test.package",
    "Suggests: skeleton",
    "Remotes: kevinushey/skeleton"
  )

  writeLines(desc, con = "DESCRIPTION")
  install()

  record <- renv_snapshot_description(package = "skeleton")
  expect_true(record$Source == "GitHub")

})

test_that("source packages in .zip files can be installed", {

  renv_tests_scope()

  location <- download.packages("bread", destdir = renv_scope_tempfile())

  path <- location[1, 2]
  renv_archive_decompress(path, exdir = "bread")

  zippath <- file.path(getwd(), "bread_1.0.0.zip")
  setwd("bread")
  status <- catchall(zip(zippath, files = ".", extras = "-q"))
  setwd("..")

  if (inherits(status, "condition"))
    skip("could not zip archive")

  install(zippath)
  expect_true(renv_package_installed("bread"))

})

test_that("renv warns when installing an already-loaded package", {
  skip_on_cran()
  renv_tests_scope()
  install("bread@1.0.0")
  renv_namespace_load("bread")
  defer(renv_namespace_unload("bread"))

  expect_snapshot(install("bread@0.1.0"))

})

test_that("install() writes out Github fields for backwards compatibility", {

  skip_if_no_github_auth()
  renv_tests_scope()

  install("rstudio/packrat")
  descpath <- file.path(.libPaths()[1], "packrat/DESCRIPTION")
  dcf <- renv_description_read(descpath)

  expect_equal(dcf$RemoteRepo,     dcf$GithubRepo)
  expect_equal(dcf$RemoteUsername, dcf$GithubUsername)
  expect_equal(dcf$RemoteRef,      dcf$GithubRef)
  expect_equal(dcf$RemoteSha,      dcf$GithubSHA1)

})

test_that("renv_package_augment() writes GithubSubdir for GitHub remotes", {

  renv_tests_scope()
  pkgpath <- file.path(renv_scope_tempdir(), "example")
  dir.create(pkgpath)
  writeLines(c("Package: example", "Version: 1.0.0"), file.path(pkgpath, "DESCRIPTION"))

  record <- list(
    Package        = "example",
    Version        = "1.0.0",
    Source         = "GitHub",
    RemoteType     = "github",
    RemoteHost     = "api.github.com",
    RemoteUsername = "user",
    RemoteRepo     = "repo",
    RemoteRef      = "main",
    RemoteSha      = "0123456789abcdef0123456789abcdef01234567",
    RemoteSubdir   = "pkg"
  )

  # https://github.com/rstudio/renv/issues/2165
  renv_package_augment(pkgpath, record)
  dcf <- renv_description_read(file.path(pkgpath, "DESCRIPTION"))
  expect_equal(dcf$GithubSubdir, "pkg")
  expect_equal(dcf$GithubSHA1, record$RemoteSha)

})

test_that("renv uses safe library paths on Windows", {
  skip_if_not(renv_platform_windows())
  renv_tests_scope()

  goodlib <- "Research and Development"
  expect_true(renv_libpaths_safe(goodlib) == goodlib)

  badlib <- "R&D"
  expect_false(renv_libpaths_safe(badlib) != badlib)

  ensure_directory(badlib)
  renv_libpaths_set(badlib)
  install("bread")

  descpath <- file.path(getwd(), "R&D/bread")
  desc <- renv_description_read(descpath)

  expect_true(desc$Package == "bread")
  expect_true(desc$Version == "1.0.0")

})

test_that("renv uses safe library path when needed", {

  renv_tests_scope()

  badlib <- file.path(getwd(), "Has'Single'Quote")
  dir.create(badlib)
  expect_false(renv_libpaths_safe(badlib) == badlib)

})

test_that("renv can install packages from Bitbucket", {
  skip_on_cran()
  renv_tests_scope()
  install("bitbucket::kevinushey/skeleton")
  expect_true(renv_package_installed("skeleton"))
})

test_that("install via version succeeds", {
  skip_on_cran()
  renv_tests_scope()
  install("bread@0.0.1")
  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_version("bread") == "0.0.1")

})

test_that("install() installs inferred dependencies", {

  skip_on_cran()
  renv_tests_scope("breakfast")

  # try installing packages
  records <- install()

  # validate that we've installed breakfast + deps
  expect_length(records, 4L)
  expect_true(renv_package_installed("breakfast"))

  # try calling install once more; nothing should happen
  records <- install()
  expect_length(records, 0L)

})

test_that("install() installs the dependencies of a package given by URL", {

  skip_on_cran()
  renv_tests_scope()

  # keep the copies installed from the URL out of the cache other tests use
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))

  # breakfast depends on oatmeal and toast; toast depends on bread
  repos <- getOption("repos")[["CRAN"]]
  url <- file.path(repos, "src/contrib/breakfast_1.0.0.tar.gz")
  install(url)

  expect_true(renv_package_installed("breakfast"))
  expect_true(renv_package_installed("oatmeal"))
  expect_true(renv_package_installed("toast"))
  expect_true(renv_package_installed("bread"))

  # the package is still recorded as installed from the URL
  record <- renv_snapshot_description(package = "breakfast")
  expect_equal(record$Source, "URL")
  expect_equal(record$RemoteUrl, url)

})

test_that("install() from a URL ignores the remote fields of the archive", {

  skip_on_cran()
  renv_tests_scope()

  # keep the copy installed from the URL out of the cache other tests use
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))

  # an archive can say where it was built from, as those from r-universe do
  root <- renv_scope_tempfile("renv-url-")
  ensure_directory(root)
  renv_file_copy(renv_tests_path("packages/toast"), file.path(root, "toast"))

  descpath <- file.path(root, "toast/DESCRIPTION")
  desc <- renv_description_read(descpath)
  desc$RemoteType <- "github"
  desc$RemoteUrl <- "https://github.com/baker/toast"
  desc$RemoteSha <- "0123456789abcdef"
  renv_dcf_write(desc, file = descpath)

  archive <- file.path(root, "toast_1.0.0.tar.gz")
  local({
    renv_scope_wd(root)
    tar(archive, files = "toast", compression = "gzip")
  })

  fmt <- if (renv_platform_windows()) "file:///%s" else "file://%s"
  url <- sprintf(fmt, renv_path_normalize(archive))
  install(url)

  expect_true(renv_package_installed("bread"))

  record <- renv_snapshot_description(package = "toast")
  expect_equal(record$Source, "URL")
  expect_equal(record$RemoteType, "url")
  expect_equal(record$RemoteUrl, url)

})

test_that("install() from a repository doesn't link a copy installed from a URL", {

  skip_on_cran()
  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))

  repos <- getOption("repos")[["CRAN"]]
  url <- file.path(repos, "src/contrib/oatmeal_1.0.0.tar.gz")
  install(url)

  record <- renv_snapshot_description(package = "oatmeal")
  expect_equal(record$Source, "URL")

  # https://github.com/rstudio/renv/issues/2536
  remove("oatmeal")
  install("oatmeal")

  record <- renv_snapshot_description(package = "oatmeal")
  expect_equal(record$Source, "Repository")
  expect_null(record$RemoteUrl)

})

# https://github.com/rstudio/renv/issues/2662
test_that("install() from a URL downloads a package again when its parallel download isn't an archive", {

  skip_on_cran()
  skip_if_not_installed("webfakes")
  skip_if(is.null(renv_download_parallel_supported_curl()), "curl can't download in parallel")

  # a server whose second answer, to the parallel download that follows the
  # download made to resolve the URL, is an error page. it starts before
  # renv_tests_scope() leaves it no library to load webfakes from
  app <- webfakes::new_app()
  app$locals$archive <- file.path(renv_tests_repopath(), "src/contrib/oatmeal_1.0.0.tar.gz")
  app$locals$requests <- 0L
  app$get("/oatmeal_1.0.0.tar.gz", function(req, res) {
    req$app$locals$requests <- req$app$locals$requests + 1L
    if (req$app$locals$requests == 2L)
      return(res$send("<html>try again later</html>"))
    archive <- req$app$locals$archive
    res$set_type("application/gzip")$send(readBin(archive, "raw", file.size(archive)))
  })
  app$get("/requests", function(req, res) {
    res$send(as.character(req$app$locals$requests))
  })

  server <- webfakes::new_app_process(app)
  url <- server$url("/oatmeal_1.0.0.tar.gz")

  renv_tests_scope()
  renv_scope_envvars(
    RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"),
    RENV_DOWNLOAD_METHOD = "curl"
  )

  install(url)
  expect_true(renv_package_installed("oatmeal"))

  # the archive was downloaded to resolve the URL, in parallel, and again
  expect_equal(readLines(server$url("/requests"), warn = FALSE), "3")

  path <- renv_paths_source("url", paste0(md5(url), ".tar.gz"))
  expect_equal(renv_description_read(path)$Package, "oatmeal")

})

test_that("install() prefers cellar when available", {

  skip_on_cran()
  renv_tests_scope()

  locals <- paste(
    renv_tests_path("nowhere"),
    renv_tests_path("local"),
    sep = ";"
  )

  renv_scope_options(renv.config.cache.enabled = FALSE)
  renv_scope_envvars(RENV_PATHS_CELLAR = locals)

  records <- install("skeleton")

  record <- records$skeleton
  expect_equal(record$Source, "Cellar")

  path <- renv_path_normalize(renv_tests_path("local/skeleton"))
  prefix <- if (renv_platform_windows()) "file:///" else "file://"
  uri <- paste0(prefix, path)

  expect_equal(attr(record, "url"), uri)

})

test_that("packages can be installed from the archive w/libcurl", {
  skip_on_cran()

  # validate that we have libcurl
  ok <- identical(capabilities("libcurl"), c(libcurl = TRUE))
  skip_if(!ok, "libcurl is not available")

  # perform test
  renv_tests_scope()
  renv_scope_envvars(RENV_DOWNLOAD_FILE_METHOD = "libcurl")
  install("bread@0.1.0")
  expect_true(renv_package_installed("bread"))
  expect_equal(renv_package_version("bread"), "0.1.0")

})

test_that("issue #609", {
  skip_on_cran()

  renv_tests_scope()

  renv_scope_options(configure.vars = c(breakfast = ""))
  install("bread")
  expect_true(renv_package_installed("bread"))
})

test_that("we can install packages from git remotes within subdirs", {

  skip_on_cran()
  skip_on_ci()
  skip("unreliable test")

  renv_tests_scope("subdir")

  install("git@github.com:kevinushey/subdir.git:subdir", rebuild = TRUE)
  expect_true(renv_package_installed("subdir"))

  snapshot()

  remove("subdir")
  expect_false(renv_package_installed("subdir"))

  restore(packages = "subdir", rebuild = TRUE)
  expect_true(renv_package_installed("subdir"))

})

test_that("packages embedded in the project use a project-local RemoteURL", {

  skip_if(getRversion() < "4.1")
  skip_if_not_installed("usethis")

  renv_tests_scope("example")

  usethis <- renv_namespace_load("usethis")
  skip_if(is.null(usethis$create_package))
  renv_scope_options(usethis.quiet = TRUE)
  unlink("example", recursive = TRUE)

  fields <- list(
    "Authors@R" = utils::person(
      "Kevin", "Ushey",
      email = "kevinushey@gmail.com",
      role = c("aut", "cre"),
      comment = c(ORCID = "0000-0003-2880-7407")
    )
  )

  usethis$create_package("example", fields = fields, rstudio = FALSE, open = FALSE)

  install("./example")
  lockfile <- snapshot(lockfile = NULL)
  expect_equal(lockfile$Packages$example$RemoteUrl, "./example")

  # TODO: if the user provides a "weird" path, we'll use it as-is.
  # is that okay? what about relative paths that resolve outside of
  # the project root directory?
  install("./././example")
  lockfile <- snapshot(lockfile = NULL)
  expect_equal(lockfile$Packages$example$RemoteUrl, "./././example")

})

test_that("packages installed from cellar via direct path", {

  skip_on_cran()
  renv_tests_scope("skeleton")

  locals <- paste(
    renv_tests_path("nowhere"),
    renv_tests_path("local"),
    sep = ";"
  )

  renv_scope_options(renv.config.cache.enabled = FALSE)
  renv_scope_envvars(RENV_PATHS_CELLAR = locals)

  path <- renv_tests_path("local/skeleton/skeleton_1.0.1.tar.gz")
  records <- install(path, rebuild = TRUE)
  expect_equal(records$skeleton$Source, "Cellar")

  lockfile <- snapshot(lockfile = NULL)
  expect_equal(lockfile$Packages$skeleton$Source, "Cellar")

})

test_that("staging library path has same permissions as library path", {

  skip_on_cran()
  skip_on_windows()

  renv_tests_scope()

  library <- renv_paths_library()
  ensure_directory(library)
  renv_scope_libpaths(library)

  umask <- Sys.umask("0")
  Sys.chmod(library, "0775")
  Sys.umask(umask)

  staging <- renv_install_staged_library_path()
  expect_equal(file.mode(staging), file.mode(library))

})

test_that("packages installed from a RemoteSubdir can be retrieved from cache", {

  skip_on_windows()
  skip_slow()

  renv_tests_scope()
  cachepath <- renv_scope_tempfile("renv-cache-")
  ensure_directory(cachepath)
  renv_scope_envvars(RENV_PATHS_CACHE = cachepath)

  init()

  # install first from remote
  install("kevinushey/subdir:subdir")

  # remove, and re-install from cache
  remove("subdir")
  install("kevinushey/subdir:subdir")

  expect_true(renv_package_installed("subdir"))

})

test_that("repositories containing multiple packages can be installed", {

  skip_on_windows()
  skip_slow()

  renv_tests_scope()

  install("kevinushey/subdir:pkgA")
  expect_true(renv_package_installed("pkgA"))

  install("kevinushey/subdir:pkgB")
  expect_true(renv_package_installed("pkgB"))

})

test_that("Suggest dependencies are used when requested", {

  renv_tests_scope("breakfast")
  fields <- c("Imports", "Depends", "LinkingTo", "Suggests")
  settings$package.dependency.fields(fields)
  install("breakfast")
  expect_true(renv_package_installed("egg"))

})

test_that("custom dependency fields in install are supported", {

  skip_on_cran()
  skip_on_windows()

  renv_tests_scope()

  install("breakfast", dependencies = "strong")
  expect_false(renv_package_installed("egg"))

  install("breakfast", dependencies = c("strong", "Config/Needs/protein"))
  expect_true(renv_package_installed("egg"))
})

test_that("install(dependencies = <fields>) installs what a requested package requires", {

  renv_tests_scope()

  # oatmeal and toast are in the Depends of breakfast; bread in that of toast
  install("breakfast", dependencies = "Config/Needs/protein")
  expect_true(renv_package_installed("breakfast"))
  expect_true(renv_package_installed("oatmeal"))
  expect_true(renv_package_installed("toast"))
  expect_true(renv_package_installed("bread"))

})

test_that("required dependencies are read whatever fields are selected", {

  desc <- list(
    Package   = "example",
    Depends   = "oatmeal",
    Imports   = "bread",
    LinkingTo = "toast",
    Suggests  = "egg"
  )

  # the selected fields come first, in the order given
  deps <- renv_graph_deps(desc, fields = "Suggests")
  expect_equal(deps, c("egg", "oatmeal", "bread", "toast"))

  deps <- renv_graph_deps(desc, fields = c("Imports", "Depends", "LinkingTo"))
  expect_equal(deps, c("bread", "oatmeal", "toast"))

  deps <- renv_graph_deps(desc)
  expect_equal(deps, c("oatmeal", "bread", "toast"))

})

test_that("install(dependencies = 'Imports') installs the Depends of a requested package", {

  renv_tests_scope()

  install("toast", dependencies = "Imports")
  expect_true(renv_package_installed("toast"))
  expect_true(renv_package_installed("bread"))

})

test_that("install(dependencies = <fields>) installs what the project's packages require", {

  renv_tests_scope()

  contents <- heredoc("
    Type: Project
    Imports: egg
    Config/Needs/website: breakfast
  ")

  writeLines(contents, con = "DESCRIPTION")
  install(dependencies = "Config/Needs/website")

  expect_true(renv_package_installed("breakfast"))
  expect_true(renv_package_installed("oatmeal"))
  expect_true(renv_package_installed("toast"))
  expect_true(renv_package_installed("bread"))

  # the fields still choose which of the project's packages are installed
  expect_false(renv_package_installed("egg"))

})

test_that("install(exclude = ...) leaves out an excluded Suggests dependency", {

  renv_tests_scope()

  # egg is in the Suggests of breakfast; oatmeal is in its Depends
  install("breakfast", dependencies = "most", exclude = c("egg", "oatmeal"))
  expect_true(renv_package_installed("breakfast"))
  expect_false(renv_package_installed("egg"))

  # breakfast can't be installed without oatmeal, so that request is ignored
  expect_true(renv_package_installed("oatmeal"))

})

test_that("install(exclude = ...) keeps a Suggests dependency another field needs", {

  desc <- list(
    Package  = "example",
    Imports  = "bread",
    Suggests = "bread, egg, toast"
  )

  excluded <- c("bread", "egg")

  deps <- renv_graph_deps(desc, fields = c("Imports", "Suggests"), excluded = excluded)
  expect_setequal(deps, c("bread", "toast"))

  # bread is kept even when Imports wasn't selected
  deps <- renv_graph_deps(desc, fields = "Suggests", excluded = excluded)
  expect_setequal(deps, c("bread", "toast"))

})

test_that("install has user-friendly output", {

  skip_on_cran()

  renv_scope_libpaths()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-tempcache-"))

  # sort status lines so snapshot is stable regardless of
  # completion order (socket-based collection is nondeterministic)
  transform <- function(x) {
    x <- strip_dirs(x)
    status <- grepl("\x1b\\[3[12]m", x)
    runs <- rle(status)
    pos <- 1L
    for (i in seq_along(runs$lengths)) {
      len <- runs$lengths[[i]]
      idx <- seq(pos, length.out = len)
      if (runs$values[[i]])
        x[idx] <- sort(x[idx])
      pos <- pos + len
    }
    x
  }

  renv_tests_scope("breakfast")
  expect_snapshot(install(), transform = transform)

  renv_tests_scope("breakfast")
  expect_snapshot(install(), transform = transform)

})

test_that("package sources of the form <pkg>_<sha>.zip can be installed", {
  skip_on_cran()
  skip_if(!renv_platform_windows())

  renv_tests_scope()
  renv_tests_scope_repos()

  # get path to .tar.gz
  source <- download.packages("bread", type = "source")[1, 2]

  # repack as a .zip archive
  exdir <- renv_scope_tempfile("bread-")
  ensure_directory(exdir)
  renv_archive_decompress(source, exdir = exdir)

  zipfile <- file.path(tempdir(), "bread_f96a78e23d44d68d329c2dbf168a4dee1882a1c6.zip")
  local({
    renv_scope_wd(exdir)
    zip(zipfile, files = "bread")
  })

  # now try to install it
  install(zipfile)
  expect_true(renv_package_installed("bread"))

})

test_that("package binaries of the form <pkg>_<sha>.zip can be installed", {
  skip_on_cran()
  skip_if(!renv_platform_windows())

  renv_tests_scope()
  renv_tests_scope_repos()

  # install bread
  install("bread")

  # create a zipfile from the installed package
  library <- renv_libpaths_active()
  zipfile <- file.path(tempdir(), "bread_f96a78e23d44d68d329c2dbf168a4dee1882a1c6.zip")
  local({
    renv_scope_wd(library)
    zip(zipfile, files = "bread", extras = "-q")
  })

  # remove bread
  remove("bread")
  expect_false(renv_package_installed("bread"))

  # now try to install from zipfile
  install(zipfile)
  expect_true(renv_package_installed("bread"))

})

test_that("install() reports failure when a 'bad' binary is installed", {

  skip_on_cran()
  renv_tests_scope()

  # test package load in this scope on all platforms
  renv_scope_envvars(RENV_INSTALL_TEST_LOAD = TRUE)

  # install bread
  install("bread")

  # copy the installed package, and create a 'broken' binary
  src <- renv_package_find("bread")
  tgt <- file.path(tempdir(), "bread")
  renv_file_copy(src, tgt)

  local({
    renv_scope_wd(tgt)
    dir.create("R")
    writeLines("stop('oh no')", con = "R/bread")
  })

  # try installing the broken binary
  remove("bread")
  expect_false(renv_package_installed("bread"))
  local({
    workers <- list()
    launch <- renv_graph_install_pool_launch
    renv_scope_binding(asNamespace("renv"), "renv_graph_install_pool_launch", function(...) {
      worker <- launch(...)
      workers[[worker$id]] <<- worker
      worker
    })

    connections <- getAllConnections()
    expect_error(install(tgt))
    expect_setequal(getAllConnections(), connections)
    if (getRversion() >= "4.0")
      expect_length(workers, 1L)
    for (worker in workers)
      expect_false(file.exists(worker$script))
  })
  expect_false(renv_package_installed("bread"))

  # try skipping the load test
  renv_scope_options(INSTALL_opts = c(bread = "--no-test-load"))
  install(tgt)
  expect_true(renv_package_installed("bread"))
  expect_error(renv_namespace_load(bread))
  remove("bread")

})

test_that("binary load failures identify missing system libraries", {
  output <- c(
    "unable to load shared object '/lib/example/libs/example.so':",
    "  libexample.so.1: cannot open shared object file: No such file or directory",
    "Execution halted"
  )

  test_load <- renv_install_test_impl
  environment(test_load) <- list2env(list(
    system2 = function(...) structure(output, status = 1L)
  ), parent = baseenv())

  spec <- list(R = R(), libpaths = .libPaths(), envvars = c(R_TESTS = NA_character_))
  error <- catch(test_load("example", spec))
  expect_s3_class(error, "renv_install_test_error")
  expect_match(conditionMessage(error), "unable to load shared object", fixed = TRUE)
  expect_match(
    conditionMessage(error),
    "Install the system library providing 'libexample.so.1', then try again.",
    fixed = TRUE
  )

  # A missing package-local file isn't a missing system library.
  output <- "  /lib/example/libs/example.so: cannot open shared object file: No such file or directory"
  error <- catch(test_load("example", spec))
  expect_match(conditionMessage(error), output, fixed = TRUE)
  expect_false(grepl("Install the system library", conditionMessage(error), fixed = TRUE))

  output <- "there is no package called 'example'"
  error <- catch(test_load("example", spec))
  expect_identical(conditionMessage(error), paste(
    "error testing if 'example' can be loaded [error code 1]",
    output,
    sep = "\n"
  ))
})

test_that("install() respects dependencies argument", {
  skip_on_cran()
  project <- renv_tests_scope()
  init()

  contents <- heredoc("
    Type: Project
    Depends: coffee
    Imports: bread
    Suggests: muffin
  ")

  writeLines(contents, con = "DESCRIPTION")
  install(dependencies = "Imports")

  expect_true(renv_package_installed("bread"))
  expect_false(renv_package_installed("coffee"))
  expect_false(renv_package_installed("muffin"))
})

test_that("install() succeeds even some repositories cannot be queried", {
  renv_tests_scope()

  repos <- getOption("repos")
  repos[["NARC"]] <- file.path(repos[["CRAN"]], "missing")
  renv_scope_options(repos = repos)

  init()
  install("bread")
  expect_true(renv_package_installed("bread"))
})

test_that("install() doesn't duplicate authentication headers", {

  skip_on_cran()
  skip_if_no_github_auth()

  renv_scope_envvars(RENV_DOWNLOAD_METHOD = "libcurl")
  project <- renv_tests_scope()
  init()
  install("kevinushey/skeleton")
  expect_true(renv_package_installed("skeleton"))

})

test_that("install() stores repository information for installed packages", {

  project <- renv_tests_scope(isolated = TRUE)
  init()

  # unset repository option
  repos <- getOption("repos")
  renv_scope_options(repos = character())

  # try to install a package
  writeLines("library(bread)", con = "_deps.R")
  install("bread", repos = c(TEST = unname(repos)))

  # create a lockfile
  snapshot()

  # validate that the repository information is stored
  lockfile <- renv_lockfile_read("renv.lock")
  record <- lockfile$Packages$bread
  expect_equal(!!record$Source, "Repository")
  expect_equal(!!record$Repository, !!unname(repos))

  # now, add the repository back; it should then be aliased in lockfile
  options(repos = c(TEST = unname(repos)))
  snapshot()

  lockfile <- renv_lockfile_read("renv.lock")
  record <- lockfile$Packages$bread
  expect_equal(!!record$Source, "Repository")
  expect_equal(!!record$Repository, "TEST")

})

test_that("install() lazily resolves project remotes", {

  skip_on_cran()
  skip_if_no_github_auth()

  project <- renv_tests_scope()
  init()

  writeLines("Remotes: kevinushey/skeleton", con = "DESCRIPTION")
  install("bread")
  expect_false(renv_package_installed("skeleton"))

})

# https://github.com/rstudio/renv/issues/2271
test_that("install() resolves named remotes in DESCRIPTION", {

  skip_on_cran()
  skip_if_no_github_auth()

  renv_tests_scope()

  desc <- c(
    "Type: Package",
    "Package: test",
    "Imports: skeleton",
    "Remotes: skeleton=kevinushey/skeleton"
  )
  writeLines(desc, con = "DESCRIPTION")

  init(bare = TRUE)
  install()
  expect_true(renv_package_installed("skeleton"))

})

test_that("install() records the repository used to retrieve a package", {

  project <- renv_tests_scope(isolated = TRUE)
  init()

  url <- unname(getOption("repos"))
  local({
    renv_scope_options(repos = character())
    install("bread", repos = c(TEST = url), rebuild = TRUE)
  })

  dcf <- renv_description_read(package = "bread")
  expect_equal(!!dcf$RemoteRepos, !!url)
  expect_equal(!!dcf$RemoteReposName, "TEST")

})

test_that("recursive dependency versions are properly resolved", {

  project <- renv_tests_scope()
  init()

  install("phone@0.1.0")
  install("jamie")

  expect_equal(renv_package_version("phone"), "1.0.0")

})

test_that("install(lock = TRUE) updates lockfile", {

  project <- renv_tests_scope()
  init()

  # first, get a lockfile as created via install + lock
  install("breakfast", lock = TRUE)
  actual <- renv_lockfile_load(project = project)

  # now, try re-computing the lockfile via snapshot
  writeLines("library(breakfast)", con = "dependencies.R")
  expected <- snapshot(lockfile = NULL)

  # make sure they're equal
  expect_mapequal(
    renv_lockfile_records(actual),
    renv_lockfile_records(expected)
  )

})

test_that("installation of package from local sources works", {

  project <- renv_tests_scope()
  renv_scope_options(renv.config.cache.enabled = FALSE)

  # test the shim
  repopath <- renv_tests_repopath()
  setwd(file.path(repopath, "src/contrib"))
  renv_shim_install_packages("bread_1.0.0.tar.gz", repos = NULL, type = "source")
  expect_true(renv_package_installed("bread"))

  # test a regular invocation of install
  suppressMessages(remove.packages("bread"))
  info <- download.packages("bread", destdir = tempdir())
  install(info[, 2], repos = NULL, type = "source")
  expect_true(renv_package_installed("bread"))

})

test_that("packages installed from r-universe preserve their remote metadata", {

  skip_on_cran()
  skip_on_ci()

  project <- renv_tests_scope(packages = "rlang")
  install("rlang", repos = "https://r-lib.r-universe.dev", rebuild = TRUE)
  pkgpath <- find.package("rlang", lib.loc = .libPaths())
  record <- renv_snapshot_description(pkgpath)
  expect_true(is.character(record[["RemoteSha"]]))

})

# https://github.com/rstudio/renv/issues/2071
test_that("irrelevant R version requirements don't prevent package installation", {

  renv_tests_scope()
  init()

  # package in repository not compatible with this version of R
  expect_error(install("today"))

  # but older version can be successfully installed
  install("today@0.1.0")
  expect_true(renv_package_installed("today"))
  expect_equal(renv_package_version("today"), "0.1.0")

  # other packages can be installed even if this project depends on it
  writeLines("Depends: future, today", con = "DESCRIPTION")
  install("future")
  expect_true(renv_package_installed("future"))
  remove("future")

  # but installing that package should still fail
  expect_error(install("today"))

})

# https://github.com/rstudio/renv/issues/1871
test_that("install() keeps the installed version of a package the project depends on", {

  renv_tests_scope()
  init(bare = TRUE)

  desc <- heredoc("
    Type: Package
    Package: myproject
    Version: 0.1.0
    Imports: toast
    Suggests: bread
  ")
  writeLines(desc, con = "DESCRIPTION")

  install()
  expect_equal(renv_package_version("bread"), "1.0.0")

  install("bread@0.1.0")
  expect_equal(renv_package_version("bread"), "0.1.0")

  # installing another package shouldn't bring bread back to the latest version
  install("toast")
  expect_equal(renv_package_version("bread"), "0.1.0")

  install("toast", rebuild = TRUE)
  expect_equal(renv_package_version("bread"), "0.1.0")

  install()
  expect_equal(renv_package_version("bread"), "0.1.0")

  # the inferred version isn't a pin. an explicit request still is
  writeLines(c("Package: myproject", "Imports: bread (>= 1.0.0)"), "DESCRIPTION")
  install("bread@0.1.0")
  expect_equal(renv_package_version("bread"), "0.1.0")
  install()
  expect_equal(renv_package_version("bread"), "1.0.0")

})

test_that("the remotes field in a package's DESCRIPTION is honoured", {

  skip_on_cran()
  skip_if_no_github_auth()

  renv_tests_scope("halloween")
  repopath <- renv_tests_repopath()
  pkgpath <- file.path(repopath, "src/contrib/halloween_1.0.0.tar.gz")
  install(pkgpath)

  expect_true(renv_package_installed("halloween"))
  expect_true(renv_package_installed("skeleton"))

  skeleton <- renv_description_read(package = "skeleton")
  expect_equal(skeleton$RemoteUsername, "kevinushey")
  expect_equal(skeleton$RemoteRepo, "skeleton")

})

test_that("the project's Remotes take precedence over a dependency's Remotes", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")

  # use a separate cache, since the git version of 'bread' installed here would
  # otherwise shadow the one from the test repositories in later tests
  renv_tests_scope(isolated = TRUE)
  init()

  remotes <- renv_tests_git_remotes_unpinned()

  # the project pins 'bread' to 0.5.0, while 'bagel' asks for it without a ref
  # https://github.com/rstudio/renv/issues/2395
  desc <- c(
    "Type: Project",
    "Imports: bagel, bread",
    "Remotes: baker/bread@v0.5.0"
  )

  writeLines(desc, con = "DESCRIPTION")
  install("baker/bagel")

  desc <- renv_description_read(package = "bread")
  expect_equal(desc$Version, "0.5.0")
  expect_equal(desc$RemoteSha, remotes$bread$shas$old)

})

test_that("the project's Remotes apply to indirect dependencies", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")

  # use a separate cache, since the git version of 'bread' installed here would
  # otherwise shadow the one from the test repositories in later tests
  renv_tests_scope(isolated = TRUE)
  init()

  remotes <- renv_tests_git_remotes_unpinned()

  # the project only uses 'bread' through 'bagel', but still pins it
  desc <- c(
    "Type: Project",
    "Imports: bagel",
    "Remotes: baker/bread@v0.5.0"
  )

  writeLines(desc, con = "DESCRIPTION")
  install("baker/bagel")

  desc <- renv_description_read(package = "bread")
  expect_equal(desc$Version, "0.5.0")
  expect_equal(desc$RemoteSha, remotes$bread$shas$old)

})

test_that("the project's Remotes apply when the DESCRIPTION declares no dependencies", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")

  # use a separate cache, since the git version of 'bread' installed here would
  # otherwise shadow the one from the test repositories in later tests
  renv_tests_scope(isolated = TRUE)
  init()

  remotes <- renv_tests_git_remotes_unpinned()

  # the project pins 'bread' without depending on anything itself
  desc <- c(
    "Type: Project",
    "Remotes: baker/bread@v0.5.0"
  )

  writeLines(desc, con = "DESCRIPTION")
  install("baker/bagel")

  desc <- renv_description_read(package = "bread")
  expect_equal(desc$Version, "0.5.0")
  expect_equal(desc$RemoteSha, remotes$bread$shas$old)

})

test_that("a dependency's Remotes entry for a pinned package is not resolved", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")

  # use a separate cache, since the git version of 'bread' installed here would
  # otherwise shadow the one from the test repositories in later tests
  renv_tests_scope(isolated = TRUE)
  init()

  remotes <- renv_tests_git_remotes_unpinned()

  # record the specs that get resolved
  resolve <- get("renv_remotes_resolve", envir = asNamespace("renv"))
  resolved <- character()
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_remotes_resolve",
    replacement = function(spec, ...) {
      if (is.character(spec))
        resolved <<- c(resolved, spec)
      resolve(spec, ...)
    }
  )

  desc <- c(
    "Type: Project",
    "Imports: bagel",
    "Remotes: baker/bread@v0.5.0"
  )

  writeLines(desc, con = "DESCRIPTION")
  install("baker/bagel")

  # the project's pin wins, so there is no need to resolve (here, clone) the
  # remote that 'bagel' declares for 'bread'
  expect_false("baker/bread" %in% resolved)

  desc <- renv_description_read(package = "bread")
  expect_equal(desc$RemoteSha, remotes$bread$shas$old)

})

test_that("a dependency's Remotes entry is resolved when its repository is named after a pinned package", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")

  renv_tests_scope(isolated = TRUE)
  init()

  # a repository named 'bread' that actually holds 'crumpet'
  crumpet <- renv_tests_git_init("bread")
  renv_tests_git_commit(crumpet, "1.0.0", package = "crumpet")
  crumpeturl <- paste0("file://", renv_path_normalize(crumpet))
  renv_tests_git_scope_spec("baker/bread", list(url = crumpeturl, repo = "bread"))

  bagel <- renv_tests_git_init("bagel")
  renv_tests_git_commit(
    repo    = bagel,
    version = "1.0.0",
    depends = "crumpet, bread",
    remotes = "baker/bread",
    package = "bagel"
  )
  bagelurl <- paste0("file://", renv_path_normalize(bagel))
  renv_tests_git_scope_spec("baker/bagel", list(url = bagelurl, repo = "bagel"))

  # the project pins 'bread' from the repositories; that must not stop the
  # remote named 'bread' from being resolved, as it provides 'crumpet'
  desc <- c(
    "Type: Project",
    "Imports: bagel, bread (== 0.1.0)"
  )

  writeLines(desc, con = "DESCRIPTION")
  install("baker/bagel")

  desc <- renv_description_read(package = "crumpet")
  expect_equal(desc$RemoteUrl, crumpeturl)

  desc <- renv_description_read(package = "bread")
  expect_equal(desc$Version, "0.1.0")
  expect_null(desc$RemoteUrl)

})

test_that("fallback retrieval respects indirect pins when retrieving a dependent first", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")

  renv_tests_scope(isolated = TRUE)
  init()

  remotes <- renv_tests_git_remotes_unpinned()

  # retrieve 'bagel' before 'bread', rather than relying on the order of
  # descriptions in the graph's environment. the fallback for 'bread' must
  # use the pinned record chosen by the graph
  graph_install <- get("renv_graph_install", envir = asNamespace("renv"))
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_graph_install",
    replacement = function(descriptions) {
      graph_install(descriptions[c("bagel", "bread")])
    }
  )

  desc <- c(
    "Type: Project",
    "Imports: bagel",
    "Remotes: baker/bread@v0.5.0"
  )

  writeLines(desc, con = "DESCRIPTION")
  install("baker/bagel")

  desc <- renv_description_read(package = "bread")
  expect_equal(desc$Version, "0.5.0")
  expect_equal(desc$RemoteSha, remotes$bread$shas$old)

})

test_that("fallback retrieval reuses compatible installed dependencies without repositories", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")

  renv_tests_scope(isolated = TRUE)
  init(bare = TRUE)
  install("bread@0.1.0")

  repo <- renv_tests_git_init("bagel")
  renv_tests_git_commit(repo, "1.0.0", depends = "bread", package = "bagel")
  url <- paste0("file://", renv_path_normalize(repo))
  renv_tests_git_scope_spec("baker/bagel", list(url = url, repo = "bagel"))

  # the installed 'bread' satisfies 'bagel', so installing the git remote
  # must not try to retrieve 'bread' from the now-empty repositories
  repository <- renv_scope_tempfile("renv-repository-")
  contrib <- file.path(repository, "src/contrib")
  ensure_directory(contrib)
  writeLines("", con = file.path(contrib, "PACKAGES"))

  fmt <- if (renv_platform_windows()) "file:///%s" else "file://%s"
  repos <- c(CRAN = sprintf(fmt, renv_path_normalize(repository)))
  renv_scope_options(repos = repos)

  install("baker/bagel")

  expect_true(renv_package_installed("bagel"))
  expect_equal(renv_package_version("bread"), "0.1.0")

})

test_that("the project's exact version requirements take precedence over a dependency's Remotes", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")

  # use a separate cache, since the git version of 'bread' installed here would
  # otherwise shadow the one from the test repositories in later tests
  renv_tests_scope(isolated = TRUE)
  init()

  renv_tests_git_remotes_unpinned()

  desc <- c(
    "Type: Project",
    "Imports: bagel, bread (== 0.1.0)"
  )

  writeLines(desc, con = "DESCRIPTION")
  install("baker/bagel")

  desc <- renv_description_read(package = "bread")
  expect_equal(desc$Version, "0.1.0")
  expect_null(desc$RemoteUrl)

})

test_that("a dependency's Remotes apply to project dependencies without a Remotes entry", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")

  # use a separate cache, since the git version of 'bread' installed here would
  # otherwise shadow the one from the test repositories in later tests
  renv_tests_scope(isolated = TRUE)
  init()

  remotes <- renv_tests_git_remotes_unpinned()

  # the project uses 'bread' without saying where it comes from, so the
  # Remotes field of 'bagel' decides, rather than the package repositories
  desc <- c(
    "Type: Project",
    "Imports: bagel, bread"
  )

  writeLines(desc, con = "DESCRIPTION")
  install("baker/bagel")

  # the package itself must come from git too, not just its metadata; the
  # package from the repositories declares its repository
  desc <- renv_description_read(package = "bread")
  expect_equal(desc$RemoteSha, remotes$bread$shas$new)
  expect_null(desc$Repository)

})

# https://github.com/rstudio/renv/issues/2251
test_that("install() report doesn't crash when a package has no version", {

  renv_tests_scope("missing")
  init(bare = TRUE)

  # whether the error says Bioconductor doesn't have 'missing' depends on the
  # version of R, through the catalog of its packages, so leave it out
  renv_scope_options(renv.settings.bioconductor.enabled = FALSE)

  expect_snapshot(install(), error = TRUE)

})

test_that("install from local sources shows progress", {

  skip_on_cran()

  renv_tests_scope()
  init(bare = TRUE)
  path <- renv_tests_path("packages/bread")
  expect_snapshot(install(path))

})

test_that("install() reinstalls packages loaded from outside the active libpaths", {

  # https://github.com/rstudio/renv/issues/2300 -- when a transitive
  # dependency was loaded from a library that's no longer on .libPaths()
  # (e.g. the user's HOME .Rprofile loaded it before renv activated),
  # renv_graph_needs_update used to fall back to loadedNamespaces() and
  # report the package as already installed. snapshot() then couldn't
  # record it, leaving the project stuck.

  renv_tests_scope()

  # install bread into a "user" library
  userlib <- renv_scope_tempfile("renv-userlib-")
  ensure_directory(userlib)
  install("bread", library = userlib)

  # load bread's namespace from the user library, then drop that library
  # from .libPaths() -- the namespace stays loaded but its location is
  # no longer visible to renv. indirect the package name through a
  # variable so R CMD check doesn't flag bread as an undeclared dependency
  pkg <- "bread"
  renv_scope_libpaths(c(userlib, .libPaths()))
  loadNamespace(pkg)
  defer(unloadNamespace(pkg))

  projlib <- renv_scope_tempfile("renv-projlib-")
  ensure_directory(projlib)
  renv_scope_libpaths(projlib)

  expect_true("bread" %in% loadedNamespaces())
  expect_false(file.exists(file.path(projlib, "bread", "DESCRIPTION")))

  # libpath-restricted lookup does not see the loaded-but-not-installed
  # package, even though the namespace-fallback lookup still does
  expect_null(renv_package_libpath_version("bread"))
  expect_equal(renv_package_version("bread"), "1.0.0")

  # the graph filter correctly reports that bread needs to be installed
  record <- list(
    Package    = "bread",
    Version    = "1.0.0",
    Source     = "Repository",
    Repository = "CRAN"
  )

  renv_scope_restore(
    project   = getwd(),
    library   = projlib,
    records   = list(bread = record),
    packages  = character(),
    recursive = TRUE
  )

  expect_true(renv_graph_needs_update("bread", record, list()))

})

test_that("install() doesn't report rolled-back packages as failures", {

  renv_tests_scope()

  # use a fresh cache so that breakfast is actually built (and fails)
  # rather than being copied from the cache
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile())

  # breakfast fails to install after its dependencies have been built
  renv_scope_options(install.opts = list(breakfast = "--version"))

  # https://github.com/rstudio/renv/issues/2380
  error <- expect_error(install(c("oatmeal", "breakfast"), transactional = TRUE))
  expect_match(conditionMessage(error), "breakfast")
  expect_false(grepl("oatmeal", conditionMessage(error)))
  expect_false(renv_package_installed("oatmeal"))
  expect_false(renv_package_installed("breakfast"))

})

test_that("install() reports failures when an older version remains installed", {

  renv_tests_scope()
  install("bread")

  # use a fresh cache so that bread is actually re-built (and fails)
  # rather than being copied from the cache
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile())
  renv_scope_options(install.opts = list(bread = "--version"))

  # the rollback keeps the old bread, but the requested install still failed
  # https://github.com/rstudio/renv/issues/2384
  error <- expect_error(install(c("oatmeal", "bread"), transactional = TRUE))
  expect_match(conditionMessage(error), "bread")
  expect_false(grepl("oatmeal", conditionMessage(error)))
  expect_false(renv_package_installed("oatmeal"))
  expect_true(renv_package_installed("bread"))

  # likewise when nothing else was installed, so nothing was rolled back
  error <- expect_error(install("bread", transactional = TRUE))
  expect_match(conditionMessage(error), "bread")
  expect_true(renv_package_installed("bread"))

  # and for non-transactional installs
  error <- expect_error(install("bread", transactional = FALSE))
  expect_match(conditionMessage(error), "bread")
  expect_true(renv_package_installed("bread"))

})

test_that("install() says why each package failed to install", {

  renv_tests_scope()

  # use a fresh cache so that bread is actually built (and fails)
  # rather than being copied from the cache
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile())

  # R CMD INSTALL fails, and says why
  renv_scope_options(install.opts = list(bread = "--libs-only"))
  error <- expect_error(install("bread"))
  expect_match(conditionMessage(error), "- bread: install failed: ", fixed = TRUE)

  # toast was never attempted, as it depends on bread
  error <- expect_error(install("toast"))
  expect_match(conditionMessage(error), "- toast: dependency failed (bread)", fixed = TRUE)

  # R CMD INSTALL exits successfully, without installing anything
  renv_scope_options(install.opts = list(bread = "--version"))
  error <- expect_error(install("bread"))
  expect_match(conditionMessage(error), "- bread: install succeeded, but", fixed = TRUE)

})

test_that("install() doesn't report up-to-date packages as failures after a rollback", {

  renv_tests_scope(c("bread", "oatmeal", "breakfast"))
  install("bread")

  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile())
  renv_scope_options(install.opts = list(breakfast = "--version"))

  # bread is already up to date, so it was never attempted
  error <- expect_error(install(transactional = TRUE))
  expect_match(conditionMessage(error), "breakfast")
  expect_false(grepl("- bread", conditionMessage(error), fixed = TRUE))
  expect_false(grepl("oatmeal", conditionMessage(error)))

})

# https://github.com/rstudio/renv/issues/2520
test_that("install() installs the dependencies a package gains when upgraded", {

  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  init(bare = TRUE)

  # sauce gains a dependency on garnish in 2.0.0, which dish requires
  descriptions <- list(
    heredoc("
      Package: garnish
      Version: 1.0.0
    "),
    heredoc("
      Package: sauce
      Version: 1.0.0
    "),
    heredoc("
      Package: sauce
      Version: 2.0.0
      Imports: garnish
    "),
    heredoc("
      Package: dish
      Version: 1.0.0
      Imports: sauce (>= 2.0.0)
    ")
  )

  renv_tests_scope_repos_custom(descriptions)

  # the project depends on sauce, so the installed version is kept
  # when another package is installed
  writeLines("Imports: sauce", con = "DESCRIPTION")
  install("sauce@1.0.0")
  expect_equal(renv_package_version("sauce"), "1.0.0")
  expect_false(renv_package_installed("garnish"))

  # unless that package needs a newer version
  install("dish")
  expect_true(renv_package_installed("dish"))
  expect_equal(renv_package_version("sauce"), "2.0.0")
  expect_true(renv_package_installed("garnish"))

})

test_that("install() upgrades what the new version of an upgraded package requires", {

  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  init(bare = TRUE)

  # relish 2.0.0 requires a newer pickle than relish 1.0.0 does
  descriptions <- list(
    heredoc("
      Package: pickle
      Version: 1.0.0
    "),
    heredoc("
      Package: pickle
      Version: 2.0.0
    "),
    heredoc("
      Package: relish
      Version: 1.0.0
      Imports: pickle
    "),
    heredoc("
      Package: relish
      Version: 2.0.0
      Imports: pickle (>= 2.0.0)
    "),
    heredoc("
      Package: hotdog
      Version: 1.0.0
      Imports: relish (>= 2.0.0)
    ")
  )

  renv_tests_scope_repos_custom(descriptions)

  writeLines("Imports: pickle, relish", con = "DESCRIPTION")
  install(c("pickle@1.0.0", "relish@1.0.0"))
  expect_equal(renv_package_version("pickle"), "1.0.0")
  expect_equal(renv_package_version("relish"), "1.0.0")

  # hotdog needs the newer relish, which in turn needs the newer pickle
  install("hotdog")
  expect_true(renv_package_installed("hotdog"))
  expect_equal(renv_package_version("relish"), "2.0.0")
  expect_equal(renv_package_version("pickle"), "2.0.0")

})

test_that("install() upgrades a package to a version in the cellar", {

  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  init(bare = TRUE)

  descriptions <- list(
    heredoc("
      Package: chutney
      Version: 1.0.0
    "),
    heredoc("
      Package: curry
      Version: 1.0.0
      Imports: chutney
    ")
  )

  renv_tests_scope_repos_custom(descriptions)

  # the newer chutney is only in the cellar
  cellar <- renv_scope_tempfile("renv-cellar-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)

  sources <- renv_scope_tempfile("renv-cellar-sources-")
  ensure_directory(file.path(sources, "chutney"))
  description <- heredoc("
    Package: chutney
    Version: 2.0.0
  ")
  writeLines(description, con = file.path(sources, "chutney/DESCRIPTION"))

  local({
    renv_scope_wd(sources)
    tar(file.path(cellar, "chutney_2.0.0.tar.gz"), "chutney", compression = "gzip")
  })

  install("chutney@1.0.0")
  expect_equal(renv_package_version("chutney"), "1.0.0")

  # the project's requirement is what upgrades chutney, so it has to
  # still apply once chutney comes from the cellar
  writeLines("Imports: chutney (>= 2.0.0)", con = "DESCRIPTION")
  install("curry")
  expect_true(renv_package_installed("curry"))
  expect_equal(renv_package_version("chutney"), "2.0.0")

})

# https://github.com/rstudio/renv/issues/2608
test_that("a binary older than the repository's source is installed as its own version", {

  skip_on_cran()
  skip_if(identical(.Platform$pkgType, "source"))

  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  init(bare = TRUE)

  # the repository has waffle 2.0.0 as source, which needs a package
  # that waffle 1.0.0 doesn't ...
  descriptions <- list(
    heredoc("
      Package: syrup
      Version: 1.0.0
    "),
    heredoc("
      Package: waffle
      Version: 2.0.0
      Imports: syrup
    ")
  )

  repopath <- renv_tests_scope_repos_custom(descriptions)

  # ... and only waffle 1.0.0 as a binary
  bincontrib <- paste0(repopath, contrib.url("", type = "binary"))
  ensure_directory(bincontrib)

  local({
    renv_scope_wd(bincontrib)
    ensure_directory("waffle")
    description <- heredoc("
      Package: waffle
      Version: 1.0.0
    ")
    writeLines(description, con = "waffle/DESCRIPTION")

    library <- renv_scope_tempfile("renv-library-")
    ensure_directory(library)
    args <- c("CMD", "INSTALL", "--build", "-l", renv_shell_path(library), "waffle")
    renv_system_exec(R(), args)
    unlink("waffle", recursive = TRUE)
  })

  type <- if (renv_platform_windows()) "win.binary" else "mac.binary"
  tools::write_PACKAGES(bincontrib, type = type)

  # the newer source is used when it can be built ...
  record <- list(Package = "waffle", Source = "Repository")
  renv_scope_options(pkgType = "both")
  expect_equal(renv_graph_description_repository(record)$Version, "2.0.0")

  # ... and the binary when sources aren't checked for a newer version,
  # or when only binaries are asked for
  renv_scope_options(install.packages.check.source = "no")
  expect_equal(renv_graph_description_repository(record)$Version, "1.0.0")

  renv_scope_options(pkgType = "binary")
  expect_equal(renv_graph_description_repository(record)$Version, "1.0.0")

  # a binary of the newer version in another repository is used when there
  # is one; only the index of that repository is needed to see this
  local({

    other <- renv_scope_tempfile("renv-repos-")
    index <- heredoc("
      Package: waffle
      Version: 2.0.0
      Imports: syrup
    ")

    for (type in c("source", "binary")) {
      contrib <- paste0(other, contrib.url("", type = type))
      ensure_directory(contrib)
      writeLines(index, con = file.path(contrib, "PACKAGES"))
    }

    fmt <- if (renv_platform_windows()) "file:///%s" else "file://%s"
    repos <- c(getOption("repos"), OTHER = sprintf(fmt, renv_path_normalize(other)))
    renv_scope_options(repos = repos)

    expect_equal(renv_graph_description_repository(record)$Version, "2.0.0")

  })

  records <- install("waffle")

  expect_equal(renv_package_version("waffle"), "1.0.0")
  expect_equal(records$waffle$Version, "1.0.0")
  expect_false(renv_package_installed("syrup"))

  cache <- renv_paths_cache("waffle")
  expect_equal(list.files(cache), "1.0.0")

})

# https://github.com/rstudio/renv/issues/2716
test_that("install() installs a package that a repository lists only as a binary", {

  skip_on_cran()
  skip_if(identical(.Platform$pkgType, "source"))

  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  init(bare = TRUE)
  project <- getwd()

  descriptions <- list(
    heredoc("
      Package: basil
      Version: 1.0.0
    ")
  )

  repopath <- renv_tests_scope_repos_custom(descriptions)

  # the repository has crepe 2.0.0 only as a binary; it needs basil
  bincontrib <- paste0(repopath, contrib.url("", type = "binary"))
  ensure_directory(bincontrib)

  local({
    library <- renv_scope_tempfile("renv-library-")
    ensure_directory(library)
    renv_scope_envvars(R_LIBS = library)

    basil <- file.path(repopath, "src/contrib/basil_1.0.0.tar.gz")
    args <- c("CMD", "INSTALL", "-l", renv_shell_path(library), renv_shell_path(basil))
    renv_system_exec(R(), args)

    renv_scope_wd(bincontrib)
    ensure_directory("crepe")
    description <- heredoc("
      Package: crepe
      Version: 2.0.0
      Imports: basil
    ")
    writeLines(description, con = "crepe/DESCRIPTION")

    args <- c("CMD", "INSTALL", "--build", "-l", renv_shell_path(library), "crepe")
    renv_system_exec(R(), args)
    unlink("crepe", recursive = TRUE)
  })

  type <- if (renv_platform_windows()) "win.binary" else "mac.binary"
  tools::write_PACKAGES(bincontrib, type = type)

  # the cellar has an older source archive of it, which is no reason to
  # install that one: a repository has the package
  cellar <- renv_paths_renv("cellar", project = project)
  ensure_directory(file.path(cellar, "crepe"))
  local({
    renv_scope_wd(cellar)
    description <- heredoc("
      Package: crepe
      Version: 1.0.0
    ")
    writeLines(description, con = "crepe/DESCRIPTION")
    tar("crepe_1.0.0.tar.gz", "crepe", compression = "gzip")
    unlink("crepe", recursive = TRUE)
  })

  # it is described from the repository's index, with what it depends on
  renv_scope_options(pkgType = "both")
  install("crepe", project = project)
  expect_equal(renv_package_version("crepe"), "2.0.0")
  expect_true(renv_package_installed("basil"))

})

# https://github.com/rstudio/renv/issues/2758
# https://github.com/rstudio/renv/issues/2769
test_that("install() installs a package that only P3M names a version of, with its dependencies", {

  skip_on_cran()
  skip_if(identical(.Platform$pkgType, "source"))

  renv_tests_scope(isolated = TRUE)
  init(bare = TRUE)

  # no repository lists tamale. P3M has a binary of tamale 1.0.0, which
  # imports bread from the repository
  p3m <- renv_scope_tempfile("renv-p3m-")
  ensure_directory(p3m)

  local({
    library <- renv_scope_tempfile("renv-library-")
    ensure_directory(library)

    bread <- renv_tests_path("packages/bread")
    args <- c("CMD", "INSTALL", "-l", renv_shell_path(library), renv_shell_path(bread))
    renv_system_exec(R(), args)

    renv_scope_wd(p3m)
    ensure_directory("tamale")
    description <- heredoc("
      Package: tamale
      Version: 1.0.0
      Imports: bread
    ")
    writeLines(description, con = "tamale/DESCRIPTION")

    args <- c("CMD", "INSTALL", "--build", "-l", renv_shell_path(library), "tamale")
    renv_system_exec(R(), args)
    unlink("tamale", recursive = TRUE)
  })

  entry <- new.env(parent = emptyenv())
  entry[["tamale 1.0.0"]] <- as.integer(as.Date("2024-01-15"))

  database <- new.env(parent = emptyenv())
  database[[contrib.url("", type = "binary")]] <- entry
  dbpath <- file.path(p3m, "packages.rds")
  renv_p3m_database_save(database, dbpath)

  fmt <- if (renv_platform_windows()) "file:///%s" else "file://%s"
  url <- sprintf(fmt, renv_path_normalize(p3m))

  # P3M names tamale 1.0.0, and crandb describes that version
  local_mocked_bindings(
    renv_p3m_database_refresh = function(...) TRUE,
    renv_p3m_database_path = function() dbpath,
    renv_p3m_url = function(date, suffix) url,
    renv_graph_description_crandb = function(package, version) {
      if (!identical(package, "tamale"))
        stop("not on crandb")
      list(Package = package, Version = version, Imports = "bread")
    }
  )

  renv_scope_options(pkgType = "both", renv.config.ppm.enabled = TRUE)

  # there's no download to plan until the version is known (#2758)
  expect_null(renv_graph_url_repository(renv_remotes_resolve("CRAN::tamale")))

  install("tamale")
  expect_equal(renv_package_version("tamale"), "1.0.0")
  expect_equal(renv_package_version("bread"), "1.0.0")
  hash <- renv_hash_description(renv_package_find("tamale"))

  # without crandb or the cached copy, only the binary describes tamale
  renv_scope_options(renv.config.crandb.enabled = FALSE)

  # count both individual and batched downloads of the binary
  fetch <- download
  perform <- renv_graph_install
  record <- renv_remotes_resolve("tamale@1.0.0")
  binary <- file.path(url, renv_retrieve_name(record, "binary"))
  local_mocked_bindings(
    renv_download_parallel_method = function() "sequential",
    download = function(url, ...) {
      if (url == binary) {
        requests <<- requests + 1L
        if (scenario == "failed" && requests == 1L)
          stop("inspection download failed")
      }
      fetch(url, ...)
    },
    renv_graph_install = function(descriptions) {
      info <- attr(descriptions$tamale, "download", exact = TRUE)
      if (scenario == "failed") {
        expect_null(info)
        return(perform(descriptions))
      }
      expect_true(file.exists(info$destfile))
      if (scenario == "replace") {
        shared <<- renv_retrieve_path(descriptions$tamale, type = "binary")
        ensure_parent_directory(shared)
        writeLines("another build", shared)
      } else if (scenario == "missing") {
        unlink(info$destfile)
      } else if (scenario == "cached") {
        # a different build of this version was cached after inspection
        path <- renv_paths_cache("tamale", "1.0.0", hash, "tamale")
        ensure_directory(path)
        writeLines(c(
          "Package: tamale",
          "Version: 1.0.0",
          "Imports: bread",
          "Repository: CRAN",
          "NeedsCompilation: yes"
        ), file.path(path, "DESCRIPTION"))
        expect_identical(renv_hash_description(path), hash)
        expect_identical(renv_cache_find(descriptions$tamale), path)
      }
      perform(descriptions)
    }
  )

  # only a missing download should need to be fetched again, even if
  # another install has replaced the shared copy in the meantime
  shared <- NULL
  renv_scope_options(renv.config.cache.symlinks = TRUE, renv.cache.linkable = TRUE)
  for (scenario in c("normal", "replace", "missing", "cached")) {
    requests <- 0L
    remove(c("tamale", "bread"))
    renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
    spec <- if (scenario == "normal") "CRAN::tamale" else "tamale@1.0.0"
    installed <- install(spec)
    if (scenario == "replace")
      expect_identical(readLines(shared, n = 1L, warn = FALSE), "another build")
    expect_equal(requests, if (scenario == "missing") 2L else 1L)
    expect_true(file.exists(installed$tamale$Path))
    expect_null(attr(installed$tamale, "download", exact = TRUE))
    expect_equal(renv_package_version("tamale"), "1.0.0")
    expect_equal(renv_package_version("bread"), "1.0.0")
    expect_equal(renv_description_read(package = "tamale")$RemoteReposName, "P3M")
    path <- renv_cache_find(list(Package = "tamale", Version = "1.0.0"))
    expect_true(renv_cache_package_validate(path))
    if (scenario == "cached")
      expect_identical(renv_description_read(path)$NeedsCompilation, "yes")
  }

  # when inspection fails but retrieval succeeds, the downloaded archive
  # can be installed by path to have its dependencies read
  scenario <- "failed"
  requests <- 0L
  remove(c("tamale", "bread"))
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  installed <- install("CRAN::tamale")
  expect_equal(requests, 2L)
  expect_equal(renv_package_version("tamale"), "1.0.0")
  expect_false(renv_package_installed("bread"))

  remove("tamale")
  install(installed$tamale$Path)
  expect_equal(renv_package_version("tamale"), "1.0.0")
  expect_equal(renv_package_version("bread"), "1.0.0")

  # a failed inspection can be superseded by a repository discovered later
  local({
    repos <- getOption("repos")
    renv_tests_scope_repos_custom(list(
      "Package: tamale\nVersion: 1.0.0\nImports: bread",
      "Package: pretzel\nVersion: 1.0.0"
    ))
    forge <- getOption("repos")[["CRAN"]]
    renv_scope_options(repos = repos)
    query <- renv_available_packages_query
    local_mocked_bindings(renv_available_packages_query = function(type, repos, quiet) {
      repos[repos == "https://R-Forge.R-project.org"] <- forge
      query(type, repos, quiet)
    })
    remove(c("tamale", "bread"))
    both <- c("CRAN::tamale", "R-Forge::pretzel")
    for (spec in list(both, rev(both))) {
      requests <<- 0L
      renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
      install(spec)
      expect_equal(renv_package_version("bread"), "1.0.0")
      expect_equal(renv_description_read(package = "tamale")$RemoteRepos, forge)
      remove(c("tamale", "bread", "pretzel"))
    }
  })

  # the dependencies of the requested version take precedence over
  # those of a newer version listed by the repository
  scenario <- "older"
  requests <- 0L
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  renv_tests_scope_repos_custom(list(
    "Package: tamale\nVersion: 2.0.0\nImports: dill",
    "Package: dill\nVersion: 1.0.0",
    "Package: bread\nVersion: 1.0.0"
  ))
  install("tamale@1.0.0")
  expect_equal(requests, 1L)
  expect_equal(renv_package_version("tamale"), "1.0.0")
  expect_equal(renv_package_version("bread"), "1.0.0")
  expect_false(renv_package_installed("dill"))

})

# https://github.com/rstudio/renv/issues/2769
test_that("install() resolves dependencies of a package from R-Forge", {

  renv_tests_scope(isolated = TRUE)
  init(bare = TRUE)

  # only R-Forge has pretzel and salt. the project repository has bread
  repos <- getOption("repos")
  renv_tests_scope_repos_custom(list(
    "Package: pretzel\nVersion: 1.0.0\nImports: salt",
    "Package: salt\nVersion: 1.0.0\nImports: bread"
  ))
  forge <- getOption("repos")[["CRAN"]]
  renv_scope_options(repos = repos)

  query <- renv_available_packages_query
  local_mocked_bindings(renv_available_packages_query = function(type, repos, quiet) {
    repos[repos == "https://R-Forge.R-project.org"] <- forge
    query(type, repos, quiet)
  })

  # asking for salt explicitly, before or after pretzel, must also
  # resolve its dependency on bread
  both <- c("salt@1.0.0", "R-Forge::pretzel")
  check <- function(spec = NULL, bread = "1.0.0") {
    original <- getOption("repos")
    renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
    if (is.null(spec)) install() else install(spec)
    expect_equal(renv_package_version("pretzel"), "1.0.0")
    expect_equal(renv_package_version("bread"), bread)
    expect_equal(renv_package_version("salt"), "1.0.0")
    expect_equal(renv_description_read(package = "pretzel")$RemoteRepos, forge)
    path <- renv_cache_find(list(Package = "pretzel", Version = "1.0.0"))
    expect_true(renv_cache_package_validate(path))
    expect_identical(getOption("repos"), original)
    remove(c("pretzel", "salt", "bread"))
  }

  check("R-Forge::pretzel")
  check(both)
  check(rev(both))

  # a request by name must see the same newest version in either order.
  # a cached package of the same version can also have different imports
  local({
    renv_tests_scope_repos_custom(list(
      "Package: salt\nVersion: 0.5.0\nImports: dill",
      "Package: pretzel\nVersion: 1.0.0\nImports: dill",
      "Package: dill\nVersion: 1.0.0",
      "Package: bread\nVersion: 1.0.0"
    ))
    latest <- c("salt", "R-Forge::pretzel")
    for (spec in list(latest, rev(latest))) {
      check(spec)
      expect_false(renv_package_installed("dill"))
    }

    install("pretzel")
    remove(c("pretzel", "dill"))
    install("R-Forge::pretzel")
    expect_equal(renv_description_read(package = "pretzel")$Imports, "salt")
    expect_true(renv_package_installed("bread"))
    expect_false(renv_package_installed("dill"))
    remove(c("pretzel", "salt", "bread"))
  })

  # a different version in the project repository can supply provisional
  # dependencies until the requested version is found on R-Forge
  local({
    renv_tests_scope_repos_custom(list(
      "Package: salt\nVersion: 2.0.0\nImports: dill",
      "Package: dill\nVersion: 1.0.0\nRemotes: bread@1.0.0",
      "Package: bread\nVersion: 1.0.0",
      "Package: bread\nVersion: 2.0.0"
    ))
    for (spec in list(both, rev(both))) {
      check(spec, bread = "2.0.0")
      expect_false(renv_package_installed("dill"))
    }

    # a discarded dependency's Remotes can't pin the version of bread
    install("dill")
    check(both, bread = "2.0.0")
    check(rev(both), bread = "2.0.0")
    remove("dill")
  })

  # a local package can also specify a repository for one of its imports
  ensure_directory("snack")
  for (imports in c("salt, pretzel", "pretzel, salt")) {
    writeLines(c(
      "Package: snack",
      "Version: 1.0.0",
      paste("Imports:", imports),
      "Remotes: R-Forge::pretzel"
    ), "snack/DESCRIPTION")
    check("./snack")
    remove("snack")
  }

  # install() also takes requests from the project's DESCRIPTION
  imports <- c("salt (== 1.0.0)", "pretzel")
  for (deps in list(imports, rev(imports), imports[1L])) {
    # a root can also be discovered in R code, outside the DESCRIPTION
    if (!"pretzel" %in% deps)
      writeLines("library(pretzel)", "requests.R")
    writeLines(c(
      "Package: breakfast",
      "Version: 1.0.0",
      paste("Imports:", paste(deps, collapse = ", ")),
      "Remotes: R-Forge::pretzel"
    ), "DESCRIPTION")
    check()
  }

})

# https://github.com/rstudio/renv/issues/2614
test_that("install() takes the newest version of a package in any repository", {

  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  init(bare = TRUE)

  # the repository that is listed first has the older versions
  older <- list(
    heredoc("
      Package: nacho
      Version: 1.0.0
    "),
    heredoc("
      Package: salsa
      Version: 1.0.0
    ")
  )

  newer <- list(
    heredoc("
      Package: nacho
      Version: 2.0.0
      Imports: salsa
    "),
    heredoc("
      Package: salsa
      Version: 2.0.0
    ")
  )

  renv_tests_scope_repos_custom(older)
  first <- getOption("repos")[["CRAN"]]
  renv_tests_scope_repos_custom(newer)
  second <- getOption("repos")[["CRAN"]]
  renv_scope_options(repos = c(FIRST = first, SECOND = second))

  # a repository named in the request is still the one that is asked
  install("FIRST::nacho")
  expect_equal(renv_package_version("nacho"), "1.0.0")
  expect_false(renv_package_installed("salsa"))

  # the dependencies of a package are chosen the same way
  install("nacho")
  expect_equal(renv_package_version("nacho"), "2.0.0")
  expect_equal(renv_package_version("salsa"), "2.0.0")

  # the version found is the one update() looks for
  expect_true(update(check = TRUE))

})

# https://github.com/rstudio/renv/issues/2718
test_that("install() takes the newest version when the repository named in the request doesn't have the package", {

  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  init(bare = TRUE)
  project <- getwd()

  firstpkgs <- list(
    heredoc("
      Package: basil
      Version: 1.0.0
    ")
  )

  secondpkgs <- list(
    heredoc("
      Package: pinon
      Version: 1.0.0
    ")
  )

  thirdpkgs <- list(
    heredoc("
      Package: pinon
      Version: 2.0.0
    ")
  )

  renv_tests_scope_repos_custom(firstpkgs)
  first <- getOption("repos")[["CRAN"]]
  renv_tests_scope_repos_custom(secondpkgs)
  second <- getOption("repos")[["CRAN"]]
  renv_tests_scope_repos_custom(thirdpkgs)
  third <- getOption("repos")[["CRAN"]]
  renv_scope_options(repos = c(FIRST = first, SECOND = second, THIRD = third))

  install("FIRST::pinon", project = project)
  expect_equal(renv_package_version("pinon"), "2.0.0")

})

# https://github.com/rstudio/renv/issues/2718
test_that("install() installs the version of the repository named in the request", {

  skip_on_cran()
  skip_if(identical(.Platform$pkgType, "source"))

  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  init(bare = TRUE)
  project <- getwd()

  older <- list(
    heredoc("
      Package: pesto
      Version: 1.0.0
    "),
    heredoc("
      Package: pecan
      Version: 1.0.0
    ")
  )

  newer <- list(
    heredoc("
      Package: pesto
      Version: 2.0.0
    "),
    heredoc("
      Package: pistou
      Version: 1.0.0
    "),
    heredoc("
      Package: pecan
      Version: 3.0.0
    ")
  )

  firstpath <- renv_tests_scope_repos_custom(older)
  first <- getOption("repos")[["CRAN"]]
  secondpath <- renv_tests_scope_repos_custom(newer)
  second <- getOption("repos")[["CRAN"]]
  renv_scope_options(repos = c(FIRST = first, SECOND = second))

  # the second repository has pesto 2.0.0 as a binary as well. the first one
  # has pistou 2.0.0 only as a binary, and pecan 2.0.0 as a binary
  binaries <- list(
    list(repopath = secondpath, description = newer[[1L]]),
    list(repopath = firstpath, description = heredoc("
      Package: pistou
      Version: 2.0.0
    ")),
    list(repopath = firstpath, description = heredoc("
      Package: pecan
      Version: 2.0.0
    "))
  )

  for (binary in binaries) local({

    bincontrib <- paste0(binary$repopath, contrib.url("", type = "binary"))
    ensure_directory(bincontrib)
    renv_scope_wd(bincontrib)

    package <- renv_dcf_read(text = binary$description)$Package
    ensure_directory(package)
    writeLines(binary$description, con = file.path(package, "DESCRIPTION"))

    library <- renv_scope_tempfile("renv-library-")
    ensure_directory(library)
    args <- c("CMD", "INSTALL", "--build", "-l", renv_shell_path(library), package)
    renv_system_exec(R(), args)
    unlink(package, recursive = TRUE)

    type <- if (renv_platform_windows()) "win.binary" else "mac.binary"
    tools::write_PACKAGES(bincontrib, type = type)

  })

  renv_scope_options(pkgType = "both")

  # the version a repository has only as source is kept ...
  install("FIRST::pesto", project = project)
  expect_equal(renv_package_version("pesto"), "1.0.0")
  desc <- renv_description_read(renv_package_find("pesto"))
  expect_equal(desc$RemoteReposName, "FIRST")

  # ... and so is the version it has only as a binary ...
  install("FIRST::pistou", project = project)
  expect_equal(renv_package_version("pistou"), "2.0.0")
  desc <- renv_description_read(renv_package_find("pistou"))
  expect_equal(desc$RemoteReposName, "FIRST")

  # ... and the version selected from its source and binary packages
  install("FIRST::pecan", project = project)
  expect_equal(renv_package_version("pecan"), "2.0.0")
  desc <- renv_description_read(renv_package_find("pecan"))
  expect_equal(desc$RemoteReposName, "FIRST")

})

# https://github.com/rstudio/renv/issues/2614
test_that("the newest version of a package is described when binaries are used", {

  skip_if(identical(.Platform$pkgType, "source"))

  renv_tests_scope()

  # only the indexes of the repositories are needed to describe a package
  indexes <- list(
    FIRST = heredoc("
      Package: taco
      Version: 1.0.0
    "),
    SECOND = heredoc("
      Package: taco
      Version: 2.0.0
      Imports: tortilla
    ")
  )

  fmt <- if (renv_platform_windows()) "file:///%s" else "file://%s"
  repos <- character()

  for (name in names(indexes)) {

    repopath <- renv_scope_tempfile("renv-repos-")

    for (type in c("source", "binary")) {
      contrib <- paste0(repopath, contrib.url("", type = type))
      ensure_directory(contrib)
      writeLines(indexes[[name]], con = file.path(contrib, "PACKAGES"))
    }

    repos[[name]] <- sprintf(fmt, renv_path_normalize(repopath))

  }

  renv_scope_options(repos = repos, pkgType = "both")

  record <- list(Package = "taco", Source = "Repository")
  desc <- renv_graph_description_repository(record)
  expect_equal(desc$Version, "2.0.0")
  expect_equal(desc$Imports, "tortilla")

  renv_scope_options(pkgType = "binary")
  desc <- renv_graph_description_repository(record)
  expect_equal(desc$Version, "2.0.0")

  # a repository named in the request is still the one that is asked
  record$Repository <- "FIRST"
  desc <- renv_graph_description_repository(record)
  expect_equal(desc$Version, "1.0.0")

})

# https://github.com/rstudio/renv/issues/2684
test_that("install() downloads a package from the repository it was described from", {

  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  init(bare = TRUE)

  # both repositories have the same version, with different dependencies
  firstpkgs <- list(
    heredoc("
      Package: spice
      Version: 2.0.0
      Title: First
    ")
  )

  secondpkgs <- list(
    heredoc("
      Package: spice
      Version: 2.0.0
      Title: Second
      Imports: mint
    "),
    heredoc("
      Package: mint
      Version: 1.0.0
    ")
  )

  renv_tests_scope_repos_custom(firstpkgs)
  first <- getOption("repos")[["CRAN"]]
  renv_tests_scope_repos_custom(secondpkgs)
  second <- getOption("repos")[["CRAN"]]
  renv_scope_options(repos = c(FIRST = first, SECOND = second))

  install("SECOND::spice")
  expect_true(renv_package_installed("mint"))

  desc <- renv_description_read(renv_package_find("spice"))
  expect_equal(desc$Title, "Second")

})

# https://github.com/rstudio/renv/issues/2684
test_that("install() retrieves the version described when its download fails", {

  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  init(bare = TRUE)

  older <- list(
    heredoc("
      Package: spice
      Version: 2.0.0
    ")
  )

  newer <- list(
    heredoc("
      Package: spice
      Version: 3.0.0
    ")
  )

  repopath <- renv_tests_scope_repos_custom(older)
  first <- getOption("repos")[["CRAN"]]
  renv_tests_scope_repos_custom(newer)
  second <- getOption("repos")[["CRAN"]]
  renv_scope_options(repos = c(FIRST = first, SECOND = second))

  # the index still lists a version whose archive is gone
  contrib <- file.path(repopath, "src/contrib")
  tarball <- file.path(contrib, "spice_2.0.0.tar.gz")
  moved <- renv_scope_tempfile("renv-spice-")
  file.rename(tarball, moved)

  # the newer version in the other repository isn't installed in its place
  expect_error(install("FIRST::spice"))
  expect_false(renv_package_installed("spice"))

  # the version described is found where the repository archives it
  archive <- file.path(contrib, "Archive/spice")
  ensure_directory(archive)
  file.rename(moved, file.path(archive, "spice_2.0.0.tar.gz"))

  install("FIRST::spice")
  expect_equal(renv_package_version("spice"), "2.0.0")

})

# https://github.com/rstudio/renv/issues/2684
test_that("install() retrieves a package from the repository it was described from when another one archives it", {

  # 'basil' keeps the first repository's index from being empty, as
  # write_PACKAGES() leaves an index alone when it finds no packages
  firstpkgs <- list(
    heredoc("
      Package: spice
      Version: 2.0.0
      Title: First
    "),
    heredoc("
      Package: basil
      Version: 1.0.0
    ")
  )

  secondpkgs <- list(
    heredoc("
      Package: spice
      Version: 2.0.0
      Title: Second
      Imports: mint
    "),
    heredoc("
      Package: mint
      Version: 1.0.0
    ")
  )

  firstpath <- renv_tests_scope_repos_custom(firstpkgs)
  first <- getOption("repos")[["CRAN"]]
  secondpath <- renv_tests_scope_repos_custom(secondpkgs)
  second <- getOption("repos")[["CRAN"]]
  repos <- c(FIRST = first, SECOND = second)

  # both repositories have archived their own build of the same version,
  # and only the second one's index still lists it
  for (repopath in c(firstpath, secondpath)) {
    contrib <- file.path(repopath, "src/contrib")
    archive <- file.path(contrib, "Archive/spice")
    ensure_directory(archive)
    tarball <- "spice_2.0.0.tar.gz"
    file.rename(file.path(contrib, tarball), file.path(archive, tarball))
  }

  contrib <- file.path(firstpath, "src/contrib")
  tools::write_PACKAGES(contrib, type = "source", latestOnly = FALSE)

  # a request naming the first repository is described from the second one
  # too, as the first one doesn't list the package. each request gets a
  # library, cache and download tree of its own
  for (request in c("spice", "FIRST::spice")) local({

    renv_tests_scope(isolated = TRUE)
    init(bare = TRUE)
    renv_scope_options(repos = repos)

    install(request)
    expect_true(renv_package_installed("mint"))

    desc <- renv_description_read(renv_package_find("spice"))
    expect_equal(desc$Title, "Second", info = request)

  })

  # no index lists the package now, but the second repository's archive
  # index does; the package is described from the tarball it lists
  contrib <- file.path(secondpath, "src/contrib")
  tools::write_PACKAGES(contrib, type = "source", latestOnly = FALSE)

  meta <- file.path(contrib, "Meta")
  ensure_directory(meta)
  entries <- data.frame(size = 1024L, row.names = "spice/spice_2.0.0.tar.gz")
  saveRDS(list(spice = entries), file = file.path(meta, "archive.rds"))

  local({

    renv_tests_scope(isolated = TRUE)
    init(bare = TRUE)
    renv_scope_options(
      repos = repos,
      renv.config.crandb.enabled = FALSE,
      renv.install.allowArchivedPackages = TRUE
    )

    install("spice")
    expect_true(renv_package_installed("mint"))

    desc <- renv_description_read(renv_package_find("spice"))
    expect_equal(desc$Title, "Second")

  })

})

# https://github.com/rstudio/renv/issues/2684
test_that("install() doesn't retrieve another repository's package when its download fails", {

  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  init(bare = TRUE)

  # 'basil' keeps the first repository's index from being empty, as
  # write_PACKAGES() leaves an index alone when it finds no packages
  firstpkgs <- list(
    heredoc("
      Package: spice
      Version: 2.0.0
      Title: First
    "),
    heredoc("
      Package: basil
      Version: 1.0.0
    ")
  )

  secondpkgs <- list(
    heredoc("
      Package: spice
      Version: 2.0.0
      Title: Second
      Imports: mint
    "),
    heredoc("
      Package: mint
      Version: 1.0.0
    ")
  )

  firstpath <- renv_tests_scope_repos_custom(firstpkgs)
  first <- getOption("repos")[["CRAN"]]
  secondpath <- renv_tests_scope_repos_custom(secondpkgs)
  second <- getOption("repos")[["CRAN"]]
  renv_scope_options(repos = c(FIRST = first, SECOND = second))

  # only the first repository has archived its build of the version, and
  # only the second one's index lists it, whose tarball is gone
  contrib <- file.path(firstpath, "src/contrib")
  archive <- file.path(contrib, "Archive/spice")
  ensure_directory(archive)
  tarball <- "spice_2.0.0.tar.gz"
  file.rename(file.path(contrib, tarball), file.path(archive, tarball))
  tools::write_PACKAGES(contrib, type = "source", latestOnly = FALSE)

  unlink(file.path(secondpath, "src/contrib", tarball))

  expect_error(install("spice"))
  expect_false(renv_package_installed("spice"))

})

# https://github.com/rstudio/renv/issues/2694
test_that("a failed download is retried from the repository the package was described from", {

  # every repository lists the same package, with the same dependencies
  pkgs <- list(
    heredoc("
      Package: saffron
      Version: 1.0.0
    ")
  )

  firstpath <- renv_tests_scope_repos_custom(pkgs)
  first <- getOption("repos")[["CRAN"]]
  secondpath <- renv_tests_scope_repos_custom(pkgs)
  second <- getOption("repos")[["CRAN"]]
  renv_tests_scope_repos_custom(pkgs)
  third <- getOption("repos")[["CRAN"]]
  repos <- c(FIRST = first, SECOND = second, THIRD = third)

  # the first repository's index lists a tarball that it can't supply
  tarball <- "src/contrib/saffron_1.0.0.tar.gz"
  unlink(file.path(firstpath, tarball))

  # the package is described from the second repository, and its download
  # is planned from the first one, which is listed first. each request gets
  # a library, cache and download tree of its own
  for (request in c("restore", "install")) local({

    renv_tests_scope(isolated = TRUE)
    init(bare = TRUE)
    renv_scope_options(repos = repos)

    if (request == "restore") {

      lockfile <- renv_lockfile_init(project = getwd())
      lockfile$Packages$saffron <- list(
        Package    = "saffron",
        Version    = "1.0.0",
        Source     = "Repository",
        Repository = "SECOND"
      )

      restore(lockfile = lockfile, retry = FALSE, prompt = FALSE)

    } else {
      install("SECOND::saffron")
    }

    expect_equal(renv_package_version("saffron"), "1.0.0", info = request)

    # the package is recorded as coming from the repository that supplied it
    # https://github.com/rstudio/renv/issues/2729
    record <- renv_snapshot_description(package = "saffron")
    expect_equal(record$Repository, "SECOND", info = request)

  })

  # when the second repository can't supply the package either, it isn't
  # taken from a repository it was neither planned nor described from
  unlink(file.path(secondpath, tarball))

  local({

    renv_tests_scope(isolated = TRUE)
    init(bare = TRUE)
    renv_scope_options(repos = repos)

    expect_error(install("SECOND::saffron"))
    expect_false(renv_package_installed("saffron"))

  })

})

# https://github.com/rstudio/renv/issues/2662
test_that("install() doesn't put a downloaded file that isn't an archive in the download cache", {
  skip_on_cran()
  skip_if_not_installed("webfakes")
  skip_if(is.null(renv_download_parallel_supported_curl()), "curl can't download in parallel")

  descriptions <- list(
    heredoc("
      Package: readablearchive
      Version: 1.0.0
    "),
    heredoc("
      Package: unreadablearchive
      Version: 1.0.0
    ")
  )

  repopath <- renv_tests_scope_repos_custom(descriptions)
  tarball <- file.path(repopath, "src/contrib/unreadablearchive_1.0.0.tar.gz")
  writeBin(charToRaw("abcdef"), con = tarball)

  # serve the repository over HTTP, as download() copies local files as-is.
  # the server starts before renv_tests_scope() leaves it no library to load
  # webfakes from
  app <- webfakes::new_app()
  app$use(webfakes::mw_static(root = repopath))
  server <- webfakes::new_app_process(app)
  url <- server$url()

  renv_tests_scope()
  renv_scope_options(repos = c(CRAN = url))
  renv_scope_envvars(RENV_DOWNLOAD_METHOD = "curl")

  # the file is downloaded again on its own, and rejected then
  error <- catch(install(c("readablearchive", "unreadablearchive")))
  expect_s3_class(error, "error")
  expect_match(conditionMessage(error), "unreadablearchive: error downloading .*archive cannot be read")

  # the other package in the batch was downloaded
  readable <- renv_paths_source("repository", "readablearchive", "readablearchive_1.0.0.tar.gz")
  expect_true(file.exists(readable))

  trees <- c(renv_paths_source(), renv_paths_binary())
  files <- list.files(trees, pattern = "^unreadablearchive", recursive = TRUE)
  expect_length(files, 0L)

})
