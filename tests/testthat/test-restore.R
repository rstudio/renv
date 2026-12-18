
test_that("library permissions are validated before restore", {
  skip_on_os("windows")
  inaccessible <- renv_scope_tempfile()
  dir.create(inaccessible, mode = "0100")
  expect_false(renv_install_preflight_permissions(inaccessible))
})

test_that("restore() gives an error if no lockfile exists", {
  renv_tests_scope()
  expect_false(file.exists("renv.lock"))
  expect_error(restore())
})

test_that("we can restore packages after init", {
  skip_on_cran()
  renv_tests_scope("breakfast")

  init()

  libpath <- renv_paths_library()
  before <- list.files(libpath)

  unlink(renv_paths_library(), recursive = TRUE)
  restore()

  after <- list.files(libpath)
  expect_setequal(before, after)

})

test_that("restore can recover when required packages are missing", {
  skip_on_cran()
  renv_tests_scope("breakfast")
  init()

  remove("oatmeal")
  snapshot(force = TRUE)
  unlink(renv_paths_library(), recursive = TRUE)
  restore()

  expect_true(renv_package_installed("oatmeal"))

})

test_that("restore(clean = TRUE) removes packages not in the lockfile", {

  renv_tests_scope("oatmeal")
  init()

  renv_scope_options(renv.config.auto.snapshot = FALSE)
  install("bread")
  expect_true(renv_package_installed("bread"))

  restore(clean = TRUE)
  expect_false(renv_package_installed("bread"))

})

test_that("restore(library = <lib>, clean = TRUE) removes packages from that library", {

  renv_tests_scope("egg")
  init()

  renv_scope_options(renv.config.auto.snapshot = FALSE)
  install("phone")

  other <- renv_scope_tempfile("renv-library-")
  ensure_directory(other)
  install(c("egg", "phone"), library = other)

  restore(library = other, clean = TRUE)
  expect_false(renv_package_installed("phone", lib.loc = other))
  expect_true(renv_package_installed("egg", lib.loc = other))
  expect_true(renv_package_installed("phone", lib.loc = renv_paths_library()))

})

test_that("restore(clean = TRUE) leaves a library that isn't the project's alone unless it is given (#2698)", {

  # the project is not loaded, so packages are restored into the first of
  # the session's library paths
  renv_tests_scope("bread")
  library <- renv_libpaths_active()
  expect_false(renv_file_same(library, renv_paths_library()))

  install("bread")
  snapshot()
  install("oatmeal")
  remove.packages("bread", lib = library)

  # the recorded package is still restored
  renv_scope_options(renv.verbose = TRUE)
  output <- capture.output(restore(clean = TRUE))
  expect_match(output, "not the project library", fixed = TRUE, all = FALSE)
  expect_match(output, "load the project first with `renv::load()`", fixed = TRUE, all = FALSE)
  expect_false(any(grepl("Removing", output, fixed = TRUE)))
  expect_true(renv_package_installed("bread", lib.loc = library))
  expect_true(renv_package_installed("oatmeal", lib.loc = library))

  # with only the skipped removal left, the library isn't reported as
  # synchronized with the lockfile
  output <- capture.output(restore(clean = TRUE))
  expect_match(output, "not the project library", fixed = TRUE, all = FALSE)
  expect_false(any(grepl("already synchronized", output, fixed = TRUE)))
  expect_true(renv_package_installed("oatmeal", lib.loc = library))

  # nothing is said when there is nothing to remove, or without 'clean'
  output <- capture.output(restore())
  expect_false(any(grepl("not the project library", output, fixed = TRUE)))
  expect_match(output, "already synchronized", fixed = TRUE, all = FALSE)

  quietly(restore(library = library, clean = TRUE))
  expect_false(renv_package_installed("oatmeal", lib.loc = library))
  expect_true(renv_package_installed("bread", lib.loc = library))

})

test_that("restore(clean = TRUE) removes packages once the project is loaded (#2698)", {

  # the project is not loaded, and the first of the session's library paths
  # and the project library hold the same packages
  renv_tests_scope("bread")
  session <- renv_libpaths_active()
  install("bread")
  snapshot()
  install("oatmeal")

  library <- renv_paths_library()
  ensure_directory(library)
  install(c("bread", "oatmeal"), library = library)

  # as advised when the removals are skipped
  load()
  restore(clean = TRUE)
  expect_false(renv_package_installed("oatmeal", lib.loc = library))
  expect_true(renv_package_installed("bread", lib.loc = library))
  expect_true(renv_package_installed("oatmeal", lib.loc = session))

})

test_that("a skipped restore(clean = TRUE) names a project that load() wouldn't find (#2698)", {

  renv_tests_scope("bread")
  session <- renv_libpaths_active()
  install("bread")
  snapshot()
  install("oatmeal")

  # another project, which is restored from this one's directory
  other <- renv_scope_tempfile("renv-project-")
  ensure_directory(other)
  file.copy("renv.lock", other)
  other <- renv_path_normalize(other)

  library <- renv_paths_library(project = other)
  ensure_directory(library)
  install(c("bread", "oatmeal"), library = library)

  renv_scope_options(renv.verbose = TRUE)
  output <- capture.output(restore(project = other, clean = TRUE))
  advice <- grep("load the project first", output, fixed = TRUE, value = TRUE)
  call <- sprintf("`renv::load(%s)`", renv_path_pretty(other))
  expect_match(advice, call, fixed = TRUE)
  expect_true(renv_package_installed("oatmeal", lib.loc = session))

  # the same call, once the project is loaded as advised
  code <- sub("^.*`(renv::load[(].*[)])`.*$", "\\1", advice)
  eval(parse(text = code))
  quietly(restore(project = other, clean = TRUE))
  expect_false(renv_package_installed("oatmeal", lib.loc = library))
  expect_true(renv_package_installed("bread", lib.loc = library))
  expect_true(renv_package_installed("oatmeal", lib.loc = session))

})

test_that("the call advised for a skipped restore(clean = TRUE) is valid R (#2698)", {

  # as on Windows, or with a quote in the name of a directory
  project <- "C:\\Users\\user\\the \"project\""
  code <- renv_restore_clean_advice(project)
  call <- parse(text = code)[[1L]]
  expect_equal(call[[1L]], quote(renv::load))
  expect_equal(call[[2L]], "C:/Users/user/the \"project\"")

})

test_that("restore(clean = TRUE) doesn't remove renv (#2698)", {

  renv_tests_scope("oatmeal")
  install("oatmeal")

  # a copy of renv in the library being restored into
  library <- renv_libpaths_active()
  ensure_directory(file.path(library, "renv"))
  contents <- heredoc('
    Package: renv
    Version: 99.99.99
    Repository: CRAN
  ')
  writeLines(contents, con = file.path(library, "renv/DESCRIPTION"))

  # snapshots taken while renv's tests run leave renv out, so restore()
  # would not find it; ask for the packages it may remove instead
  removable <- renv_restore_removable(c("oatmeal", "renv"), library, library)
  expect_equal(removable, "oatmeal")

})

test_that("restore(clean = TRUE) uses the project library once the user activates the project", {

  renv_tests_scope("egg")
  init()

  renv_scope_options(renv.config.auto.snapshot = FALSE)
  install("phone")

  # a second project, which is not loaded
  project <- renv_scope_tempfile("renv-project-")
  ensure_directory(project)
  file.copy("renv.lock", project)

  library <- renv_paths_library(project = project)
  ensure_directory(library)
  install("phone", library = library)

  local_mocked_bindings(renv_activate_prompt = function(...) TRUE)
  restore(project = project, clean = TRUE)
  expect_true(renv_package_installed("egg", lib.loc = library))
  expect_false(renv_package_installed("phone", lib.loc = library))
  expect_true(renv_package_installed("phone", lib.loc = renv_libpaths_active()))

})

test_that("restore() uses the libraries the project will see once the user activates it", {

  renv_tests_scope(c("toast", "oatmeal"))
  init()

  # a second project, which is not loaded
  project <- renv_scope_tempfile("renv-project-")
  ensure_directory(project)
  file.copy("renv.lock", project)

  # a system library with a package that the project's sandbox will hide
  system <- renv_scope_tempfile("renv-system-")
  ensure_directory(system)
  install("bread", library = system)
  renv_scope_binding(.BaseNamespaceEnv, ".Library", system)

  # an external library, which the project will use
  external <- renv_scope_tempfile("renv-external-")
  ensure_directory(external)
  install("oatmeal", library = external)
  renv_scope_options(renv.config.external.libraries = external)

  local_mocked_bindings(renv_activate_prompt = function(...) TRUE)
  restore(project = project)

  library <- renv_paths_library(project = project)
  expect_true(renv_package_installed("bread", lib.loc = library))
  expect_true(renv_package_installed("toast", lib.loc = library))
  expect_false(renv_package_installed("oatmeal", lib.loc = library))

})

test_that("restore(clean = TRUE) leaves recommended packages in the system library", {

  renv_tests_scope()

  system <- renv_libpaths_system()
  skip_if_not(renv_package_installed("MASS", lib.loc = system))

  removable <- renv_restore_removable("MASS", system, system)
  expect_equal(removable, character())

  # in any other library, a recommended package is removed like any other
  other <- renv_scope_tempfile("renv-library-")
  ensure_directory(file.path(other, "MASS"))
  file.copy(file.path(system, "MASS/DESCRIPTION"), file.path(other, "MASS"))

  removable <- renv_restore_removable("MASS", c(other, system), other)
  expect_equal(removable, "MASS")

})

test_that("renv.records can be used to override records during restore", {

  renv_tests_scope("bread")
  init()

  install("bread@0.1.0")
  snapshot()
  expect_equal(renv_package_version("bread"), "0.1.0")

  bread <- list(Package = "bread", Version = "1.0.0", Source = "CRAN")
  overrides <- list(bread = bread)
  renv_scope_options(renv.records = overrides)

  restore()
  expect_equal(renv_package_version("bread"), "1.0.0")

})

test_that("install.staged works as expected", {

  renv_tests_scope("breakfast")

  init()
  library <- renv_paths_library(project = getwd())

  install.opts <- list(breakfast = "--version")

  local({

    renv_scope_options(
      renv.config.install.staged = TRUE,
      renv.config.install.transactional = TRUE,
      install.opts = install.opts
    )

    renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile())

    unlink(renv_paths_library(), recursive = TRUE)
    expect_error(restore())
    files <- list.files(library)
    expect_true(length(files) == 0L)

  })

  local({

    renv_scope_options(
      renv.config.install.staged = FALSE,
      renv.config.install.transactional = FALSE,
      install.opts = install.opts
    )

    renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile())

    unlink(renv_paths_library(), recursive = TRUE)
    expect_error(restore())
    files <- list.files(library)
    expect_true(length(files) != 0L)

  })

})

test_that("restore(lockfile = '/path/to/lockfile') works", {

  renv_tests_scope("bread")

  init()

  unlink(paths$library(), recursive = TRUE)
  restore(lockfile = "renv.lock")
  expect_true(renv_package_installed("bread"))

  unlink(paths$library(), recursive = TRUE)
  lockfile <- renv_lockfile_load(project = getwd())
  restore(lockfile = "renv.lock")
  expect_true(renv_package_installed("bread"))

})

test_that("restore(packages = <...>) works", {
  renv_tests_scope("breakfast")
  init()
  unlink(paths$library(), recursive = TRUE)
  restore(packages = "toast")
  expect_length(list.files(paths$library()), 2L)
  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_installed("toast"))
})

test_that("restore ignores packages of incompatible architecture", {

  windows <- renv_platform_windows()
  compatible <- if (windows) "windowsonly" else "unixonly"
  incompatible <- if (windows) "unixonly" else "windowsonly"

  renv_tests_scope(compatible)
  init()

  expect_true(renv_package_installed(compatible))
  lockfile <- renv_lockfile_load(project = getwd())
  expect_identical(lockfile$Packages[[compatible]]$OS_type, .Platform$OS.type)

  # record a package built for the other operating system, as if the
  # lockfile had been snapshotted there
  lockfile$Packages[[incompatible]] <- list(
    Package = incompatible,
    Version = "1.0.0",
    Source  = "Repository",
    OS_type = if (windows) "unix" else "windows"
  )
  renv_lockfile_save(lockfile, project = getwd())

  # the incompatible package should be skipped, rather than treated as a
  # failure (which would roll back the rest of a transactional restore)
  # https://github.com/rstudio/renv/issues/2380
  remove(compatible)
  restore()
  expect_true(renv_package_installed(compatible))
  expect_false(renv_package_installed(incompatible))

  # explicitly requesting the incompatible package should say why it was
  # skipped, rather than only reporting the library as synchronized
  renv_scope_options(renv.verbose = TRUE)
  expect_output(restore(packages = incompatible), "different operating system")
  expect_false(renv_package_installed(incompatible))

})

test_that("restore() reports a lockfile generated with another version of R", {

  skip_on_cran()
  renv_tests_scope("bread")
  init()

  remove.packages("bread", lib = renv_libpaths_active())
  renv_scope_options(renv.verbose = TRUE)

  # no report when the versions match
  output <- capture.output(restore())
  expect_false(any(grepl("generated with R", output, fixed = TRUE)))
  expect_true(renv_package_installed("bread"))

  # only the major and minor versions are compared
  current <- unclass(getRversion())[[1L]]
  lockfile <- renv_lockfile_load(project = getwd())
  lockfile$R$Version <- sprintf("%i.%i.99", current[[1L]], current[[2L]])
  renv_lockfile_save(lockfile, project = getwd())

  output <- capture.output(restore())
  expect_false(any(grepl("generated with R", output, fixed = TRUE)))

  # https://github.com/rstudio/renv/issues/2087
  lockfile$R$Version <- "1.0.0"
  renv_lockfile_save(lockfile, project = getwd())
  remove.packages("bread", lib = renv_libpaths_active())

  expected <- sprintf(
    "- The lockfile was generated with R 1.0.0, but you're using R %s.",
    getRversion()
  )

  output <- capture.output(restore())
  expect_equal(sum(output == expected), 1L)
  expect_true(renv_package_installed("bread"))

  # when packages fail to install, the report is repeated next to the failure
  lockfile$Packages$bread$Version <- "9.9.9"
  renv_lockfile_save(lockfile, project = getwd())
  remove.packages("bread", lib = renv_libpaths_active())

  output <- capture.output(
    expect_warning(
      expect_error(restore(retry = FALSE)),
      "using dependencies from the latest version"
    )
  )

  expect_equal(sum(output == expected), 1L)
  expect_equal(sum(grepl("this may be why packages failed to install", output, fixed = TRUE)), 1L)

})

test_that("restore() accepts a lockfile whose R version is not a version number", {

  # https://github.com/rstudio/renv/issues/2629
  skip_on_cran()
  renv_tests_scope("bread")
  init()

  lockfile <- renv_lockfile_load(project = getwd())
  renv_scope_options(renv.verbose = TRUE)

  # older versions of renv could write an empty array
  for (version in list("", "devel", "4.6.1 Patched", list())) {

    lockfile$R$Version <- version
    renv_lockfile_save(lockfile, project = getwd())
    remove.packages("bread", lib = renv_libpaths_active())

    output <- capture.output(restore())
    expect_false(any(grepl("generated with R", output, fixed = TRUE)))
    expect_true(renv_package_installed("bread"))

  }

})

test_that("restore handled records without version set", {

  renv_tests_scope()

  # create dummy lockfile
  snapshot()

  # read lockfile and add record without version
  lockfile <- renv_lockfile_load(project = getwd())
  lockfile$Packages$bread <- list(Package = "bread", Source = "Repository")
  renv_lockfile_save(lockfile, project = getwd())

  # try to restore
  restore()

  # check for success
  expect_true(renv_package_installed("bread"))
  expect_equal(renv_package_version("bread"), "1.0.0")

})

test_that("restore doesn't re-use active library paths", {

  renv_tests_scope()
  renv_scope_options(renv.settings.snapshot.type = "all")

  lib1 <- renv_scope_tempfile("lib1")
  lib2 <- renv_scope_tempfile("lib2")
  ensure_directory(c(lib1, lib2))
  .libPaths(c(lib2, .libPaths()))

  install("bread", library = lib2)
  expect_true(renv_package_installed("bread", lib.loc = lib2))

  lockfile <- snapshot(library = lib2, lockfile = NULL)
  restore(library = lib1, lockfile = lockfile)
  expect_true(renv_package_installed("bread", lib.loc = lib1))

})

test_that("restore(exclude = <...>) excludes as expected", {

  renv_tests_scope("breakfast")
  init()

  remove(c("bread", "breakfast", "oatmeal", "toast"))
  restore(exclude = "breakfast")
  expect_false(renv_package_installed("breakfast"))

})

test_that("restore works with explicit Source", {

  renv_tests_scope("breakfast")
  init()

  renv_scope_envvars(
    RENV_PATHS_LOCAL = NULL,
    RENV_PATHS_CACHE = NULL
  )

  record <- list(
    Package = "skeleton",
    Version = "1.0.0",
    Source  = renv_tests_path("local/skeleton/skeleton_1.0.0.tar.gz")
  )

  renv_test_retrieve(record)

  lockfile <- renv_lockfile_init(project = getwd())
  lockfile$Packages <- list(skeleton = record)
  renv_lockfile_write(lockfile, file = "renv.lock")
  remove("skeleton")

  restore()

  expect_true(renv_package_installed("skeleton"))
  expect_true(renv_package_version("skeleton") == "1.0.0")

})

test_that("restore() restores packages with broken symlinks", {

  skip_on_cran()
  renv_scope_options(renv.settings.cache.enabled = TRUE)
  renv_tests_scope("breakfast")
  init()

  # check it's installed
  pkgpath <- renv_package_find("breakfast")
  expect_true(renv_file_exists(pkgpath))

  # break the cache
  record <- list(Package = "breakfast", Version = "1.0.0")
  cachepath <- renv_cache_find(record)
  unlink(cachepath, recursive = TRUE)

  # check that it's broken
  expect_true(renv_file_broken(pkgpath))

  # try to restore
  restore()

  # check that we're happy again
  expect_false(renv_file_broken(pkgpath))
  expect_true(renv_file_exists(pkgpath))
  expect_true(renv_package_installed("breakfast"))

})

test_that("restore() also installs packages with broken symlinks", {
  skip_on_cran()
  skip_on_os("windows")
  renv_scope_options(renv.settings.cache.enabled = TRUE)
  project <- renv_tests_scope("breakfast")
  init()

  pkgpaths <- list.files(
    path = renv_paths_library(project = project),
    full.names = TRUE
  )

  links <- Sys.readlink(pkgpaths)
  expect_true(all(nzchar(links)))

  unlink(links, recursive = TRUE)
  expect_false(renv_package_installed("breakfast"))

  restore()
  expect_true(renv_package_installed("breakfast"))
})

test_that("we can restore a package installed with a custom repository", {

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

  writeLines("library(bread)", con = "_deps.R")
  local({
    renv_scope_options(repos = character())
    snapshot()
  })

  suppressMessages(remove.packages("bread"))
  local({
    renv_scope_options(repos = character())
    restore(rebuild = TRUE)
  })

  expect_true(renv_package_installed("bread"))

})

test_that("restore uses custom repository URL from lockfile", {

  project <- renv_tests_scope(isolated = TRUE)
  init()

  # install bread from a named custom repo, with no global repos set
  url <- unname(getOption("repos"))
  local({
    renv_scope_options(repos = character())
    install("bread", repos = c(TEST = url))
  })

  # snapshot with no global repos
  writeLines("library(bread)", con = "_deps.R")
  local({
    renv_scope_options(repos = character())
    snapshot()
  })

  # check lockfile: no global repos, but package record has the custom URL
  lockfile <- renv_lockfile_read("renv.lock")
  expect_length(lockfile$R$Repositories, 0L)
  expect_equal(lockfile$Packages$bread$Repository, url)

  # remove the package and restore with no global repos
  suppressMessages(remove.packages("bread"))
  expect_false(renv_package_installed("bread"))

  local({
    renv_scope_options(repos = character())
    restore()
  })

  expect_true(renv_package_installed("bread"))

})

test_that("restore(strict = TRUE) uses only the recorded repository URL", {

  project <- renv_tests_scope(isolated = TRUE)
  init()

  # install bread from a named custom repo, with no global repos set
  url <- unname(getOption("repos"))
  local({
    renv_scope_options(repos = character())
    install("bread", repos = c(TEST = url))
  })

  # snapshot with no global repos
  writeLines("library(bread)", con = "_deps.R")
  local({
    renv_scope_options(repos = character())
    snapshot()
  })

  # verify lockfile has the custom URL
  lockfile <- renv_lockfile_read("renv.lock")
  expect_equal(lockfile$Packages$bread$Repository, url)

  # remove the package
  suppressMessages(remove.packages("bread"))
  expect_false(renv_package_installed("bread"))

  # strict restore with the correct URL should succeed
  local({
    renv_scope_options(repos = character())
    restore(strict = TRUE)
  })
  expect_true(renv_package_installed("bread"))

  # now simulate a bad repository URL in the lockfile;
  # disable the cache so we can verify the download path fails
  suppressMessages(remove.packages("bread"))
  lockfile$Packages$bread$Repository <- "file:///nonexistent/repo"
  renv_lockfile_write(lockfile, "renv.lock")

  # strict restore with a bad URL should fail
  local({
    renv_scope_options(repos = character(), renv.config.cache.enabled = FALSE)
    expect_error(restore(strict = TRUE))
  })
  expect_false(renv_package_installed("bread"))

})

test_that("restore(strict = TRUE) can use a package from the cellar", {

  project <- renv_tests_scope("bread", isolated = TRUE)
  init()

  lockfile <- renv_lockfile_read("renv.lock")
  lockfile$Packages$bread$Repository <- "file:///nonexistent/repo"
  remove("bread")

  cellar <- renv_paths_renv("cellar", project = project)
  ensure_directory(cellar)
  archive <- file.path(renv_tests_repopath(), "src/contrib/bread_1.0.0.tar.gz")
  expect_true(file.copy(archive, to = cellar))

  # restore() uses the repositories recorded in the lockfile, so clear
  # those as well; otherwise the test repository can supply the package
  lockfile$R$Repositories <- list()

  renv_scope_options(repos = character(), renv.config.cache.enabled = FALSE)
  records <- restore(lockfile = lockfile, strict = TRUE, retry = FALSE)
  expect_identical(records$bread$Source, "Cellar")
  expect_true(renv_package_installed("bread"))

})

test_that("restore(strict = TRUE) does not fall back to the lockfile's repositories", {

  project <- renv_tests_scope("bread", isolated = TRUE)
  init()

  # the lockfile's repositories have the recorded version of bread
  lockfile <- renv_lockfile_read("renv.lock")
  expect_true(length(lockfile$R$Repositories) > 0L)

  lockfile$Packages$bread$Repository <- "file:///nonexistent/repo"
  remove("bread")

  # https://github.com/rstudio/renv/issues/2548
  renv_scope_options(renv.config.cache.enabled = FALSE)
  expect_error(restore(lockfile = lockfile, strict = TRUE, retry = FALSE))
  expect_false(renv_package_installed("bread"))

  # crandb naming the recorded version as the newest doesn't change that
  renv_scope_options(renv.config.crandb.enabled = TRUE)
  local_mocked_bindings(
    renv_available_packages_crandb_query = function(package) {
      list(versions = list("1.0.0" = list(Package = package, Version = "1.0.0")))
    }
  )

  expect_error(restore(lockfile = lockfile, strict = TRUE, retry = FALSE))
  expect_false(renv_package_installed("bread"))

})

test_that("restore(strict = TRUE) fails when the recorded repository lacks the version", {

  project <- renv_tests_scope("bread", isolated = TRUE)
  init()

  # a repository with only bread 1.0.0, and no archive
  repopath <- renv_scope_tempfile("renv-repos-")
  contrib <- file.path(repopath, "src/contrib")
  ensure_directory(contrib)
  archive <- file.path(renv_tests_repopath(), "src/contrib/bread_1.0.0.tar.gz")
  expect_true(file.copy(archive, to = contrib))
  tools::write_PACKAGES(contrib, type = "source")

  fmt <- if (renv_platform_windows()) "file:///%s" else "file://%s"
  repourl <- sprintf(fmt, renv_path_normalize(repopath))

  # the lockfile's repositories have bread 0.1.0 in their archive
  lockfile <- renv_lockfile_read("renv.lock")
  expect_true(length(lockfile$R$Repositories) > 0L)

  lockfile$Packages$bread$Version <- "0.1.0"
  lockfile$Packages$bread$Hash <- NULL
  lockfile$Packages$bread$Repository <- repourl
  remove("bread")

  # the recorded repository's bread 1.0.0 stands in for the dependencies of
  # 0.1.0, but 0.1.0 is not retrieved from anywhere else
  # https://github.com/rstudio/renv/issues/2550
  renv_scope_options(renv.config.cache.enabled = FALSE)
  expect_warning(
    expect_error(restore(lockfile = lockfile, strict = TRUE, retry = FALSE)),
    "using dependencies from the latest version"
  )
  expect_false(renv_package_installed("bread"))

})

test_that("restore(packages = ..., strict = TRUE) uses only the recorded repository", {

  project <- renv_tests_scope("bread", isolated = TRUE)
  init()

  lockfile <- renv_lockfile_read("renv.lock")
  expect_true(length(lockfile$R$Repositories) > 0L)

  lockfile$Packages$bread$Repository <- "file:///nonexistent/repo"
  remove("bread")

  renv_scope_options(renv.config.cache.enabled = FALSE)
  expect_error(
    restore(lockfile = lockfile, packages = "bread", strict = TRUE, retry = FALSE)
  )
  expect_false(renv_package_installed("bread"))

})

test_that("restore(strict = TRUE) retries from the recorded repository only", {

  project <- renv_tests_scope("bread", isolated = TRUE)
  init()

  # the lockfile's repositories have bread; the recorded one is unavailable
  lockfile <- renv_lockfile_read("renv.lock")
  expect_true(length(lockfile$R$Repositories) > 0L)

  lockfile$Packages$bread$Repository <- "file:///nonexistent/repo"
  remove("bread")

  renv_scope_options(renv.config.cache.enabled = FALSE)
  expect_error(restore(lockfile = lockfile, strict = TRUE, retry = TRUE))
  expect_false(renv_package_installed("bread"))

  # a repository with only bread 1.0.0, and no archive
  repopath <- renv_scope_tempfile("renv-repos-")
  contrib <- file.path(repopath, "src/contrib")
  ensure_directory(contrib)
  archive <- file.path(renv_tests_repopath(), "src/contrib/bread_1.0.0.tar.gz")
  expect_true(file.copy(archive, to = contrib))
  tools::write_PACKAGES(contrib, type = "source")

  fmt <- if (renv_platform_windows()) "file:///%s" else "file://%s"
  repourl <- sprintf(fmt, renv_path_normalize(repopath))

  # the recorded version is not there, so the retry installs the newest
  # version that repository has, and from that repository
  lockfile$Packages$bread$Version <- "0.1.0"
  lockfile$Packages$bread$Hash <- NULL
  lockfile$Packages$bread$Repository <- repourl

  suppressWarnings(restore(lockfile = lockfile, strict = TRUE, retry = TRUE))
  expect_true(renv_package_installed("bread"))

  desc <- renv_description_read(renv_package_find("bread"))
  expect_identical(desc$Version, "1.0.0")
  expect_identical(desc$RemoteRepos, repourl)

})

test_that("a strict record's replacement names the recorded repository", {

  renv_tests_scope()

  # the newest version may be in the cellar, which names no repository
  local_mocked_bindings(
    renv_available_packages_latest = function(package, ...) {
      list(Package = package, Version = "2.0.0", Source = "Cellar")
    }
  )

  record <- list(
    Package    = "bread",
    Version    = "1.0.0",
    Source     = "Repository",
    Repository = "https://example.com/repo"
  )

  local({
    renv_scope_restore(project = getwd(), strict = TRUE)
    latest <- renv_restore_strict_latest("bread", record)
    expect_identical(latest$Repository, "https://example.com/repo")
    expect_identical(renv_restore_strict_repository(latest), "https://example.com/repo")
  })

  latest <- renv_restore_strict_latest("bread", record)
  expect_null(latest$Repository)

})

test_that("restore(strict = FALSE) falls back when the recorded URL is bad", {

  renv_tests_scope("bread")
  init()

  # doctor the lockfile with a bogus URL-valued Repository
  lockfile <- renv_lockfile_read("renv.lock")
  lockfile$Packages$bread$Repository <- "file:///nonexistent/repo"
  renv_lockfile_write(lockfile, "renv.lock")

  # remove the package and restore with the real repo still available;
  # strict = FALSE (default) should fall back and succeed
  remove("bread")
  expect_false(renv_package_installed("bread"))

  restore()
  expect_true(renv_package_installed("bread"))

})

test_that("restore(strict = TRUE) does not affect name-valued Repository fields", {

  renv_tests_scope("bread")
  init()

  # bread was installed from the test repo; its lockfile record should have
  # Repository = "CRAN" (a name, not a URL)
  lockfile <- renv_lockfile_read("renv.lock")
  expect_equal(lockfile$Packages$bread$Repository, "CRAN")

  # remove and strict-restore; name-valued Repository should resolve
  # through the configured repos as usual
  remove("bread")
  expect_false(renv_package_installed("bread"))

  restore(strict = TRUE)
  expect_true(renv_package_installed("bread"))

})

test_that("restore(strict = TRUE) resolves dependencies from standard repos", {

  project <- renv_tests_scope(isolated = TRUE)
  init()

  # install toast (depends on bread) from a custom-named repo
  url <- unname(getOption("repos"))
  local({
    renv_scope_options(repos = character())
    install("toast", repos = c(TEST = url))
  })

  # snapshot with no global repos
  writeLines("library(toast)", con = "_deps.R")
  local({
    renv_scope_options(repos = character())
    snapshot()
  })

  # verify toast has a URL-valued Repository; bread should too
  lockfile <- renv_lockfile_read("renv.lock")
  expect_equal(lockfile$Packages$toast$Repository, url)
  expect_equal(lockfile$Packages$bread$Repository, url)

  # remove both packages and strict-restore;
  # both should be retrieved from the recorded URL
  remove(c("toast", "bread"))
  expect_false(renv_package_installed("toast"))
  expect_false(renv_package_installed("bread"))

  local({
    renv_scope_options(repos = character())
    restore(strict = TRUE)
  })

  expect_true(renv_package_installed("toast"))
  expect_true(renv_package_installed("bread"))

})

test_that("restore(strict = TRUE) still works when repos.override is set", {

  skip_on_cran()
  skip_on_windows()

  renv_tests_scope("bread")
  init()

  # doctor the lockfile with a bogus URL-valued Repository
  lockfile <- renv_lockfile_read("renv.lock")
  lockfile$Packages$bread$Repository <- "file:///nonexistent/repo"
  renv_lockfile_write(lockfile, "renv.lock")

  # remove the package
  remove("bread")
  expect_false(renv_package_installed("bread"))

  # validate current behavior: repos.override nullifies the Repository
  # field before strict sees it, so restore succeeds
  renv_scope_options(renv.config.repos.override = getOption("repos"))
  restore(packages = "bread", strict = TRUE, rebuild = TRUE)
  expect_true(renv_package_installed("bread"))

})

test_that("the Repository field in a lockfile can be overridden", {

  skip_on_cran()
  skip_on_windows()

  # initialize project
  project <- renv_tests_scope("bread")
  init()

  # simulate bread having an external / unexpected repository url
  lockfile <- renv_lockfile_read("renv.lock")
  lockfile$Packages$bread$Repository <- path.expand("~")
  renv_lockfile_write(lockfile, "renv.lock")

  # try to force a specific repository URL via override
  renv_scope_options(renv.config.repos.override = getOption("repos"))
  remove("bread")
  restore(packages = "bread", rebuild = TRUE)
  expect_true(renv_package_installed("bread"))

})

test_that("restore(packages = ...) installs missing transitive dependencies", {
  skip_on_cran()
  renv_tests_scope("breakfast")
  init()

  remove("bread")
  expect_false(renv_package_installed("bread"))
  expect_true(renv_package_installed("toast"))

  restore(packages = "toast")

  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_installed("toast"))
})

test_that("restore(exclude = ...) skips a package unless a restored package needs it", {
  skip_on_cran()
  renv_tests_scope("breakfast")
  init()

  # toast is already installed, so nothing being restored needs bread
  remove("bread")
  restore(packages = "toast", exclude = "bread")
  expect_false(renv_package_installed("bread"))

  # toast depends on bread, so restoring toast installs bread regardless
  remove("toast")
  restore(packages = "toast", exclude = "bread")
  expect_true(renv_package_installed("toast"))
  expect_true(renv_package_installed("bread"))
})

test_that("restore(packages = ...) is a no-op for already-installed transitive deps", {
  skip_on_cran()
  renv_tests_scope("breakfast")
  init()

  # everything is already installed after init(); restore should succeed
  # without error and not reinstall anything
  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_installed("toast"))

  restore(packages = "toast")

  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_installed("toast"))
})

test_that("restore(packages = ...) walks the full transitive closure", {
  skip_on_cran()
  renv_tests_scope("breakfast")
  init()

  # bread is two levels deep: breakfast -> toast -> bread
  remove("bread")
  expect_false(renv_package_installed("bread"))

  restore(packages = "breakfast")

  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_installed("toast"))
  expect_true(renv_package_installed("breakfast"))
})

test_that("restore(packages = ...) works for a leaf package with no deps", {
  skip_on_cran()
  renv_tests_scope("breakfast")
  init()

  remove("oatmeal")
  expect_false(renv_package_installed("oatmeal"))

  restore(packages = "oatmeal")

  expect_true(renv_package_installed("oatmeal"))
})

test_that("restore(packages = ...) expands deps for multiple requested packages", {
  skip_on_cran()
  renv_tests_scope("breakfast")
  init()

  remove("bread")
  remove("oatmeal")
  expect_false(renv_package_installed("bread"))
  expect_false(renv_package_installed("oatmeal"))

  restore(packages = c("toast", "oatmeal"))

  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_installed("toast"))
  expect_true(renv_package_installed("oatmeal"))
})

test_that("renv_restore_recover installs latest versions of failed packages", {
  skip_on_cran()
  renv_tests_scope("bread")
  init()

  # remove bread to simulate a failed first pass
  remove.packages("bread", lib = renv_libpaths_active())
  expect_false(renv_package_installed("bread"))

  # set up restore state as restore() would
  renv_scope_restore(
    project  = getwd(),
    library  = renv_libpaths_active(),
    records  = list(bread = list(Package = "bread", Version = "1.0.0", Source = "Repository")),
    packages = "bread"
  )

  # recovery should install latest bread
  recovered <- renv_restore_recover("bread", getwd())
  expect_true("bread" %in% names(recovered))
  expect_true(renv_package_installed("bread"))
})

test_that("renv_restore_recover honors an explicit 'retry' request", {
  skip_on_cran()
  renv_tests_scope("bread")
  init()

  # remove bread to simulate a failed first pass
  remove.packages("bread", lib = renv_libpaths_active())
  expect_false(renv_package_installed("bread"))

  # set up restore state as restore() would
  renv_scope_restore(
    project  = getwd(),
    library  = renv_libpaths_active(),
    records  = list(bread = list(Package = "bread", Version = "1.0.0", Source = "Repository")),
    packages = "bread"
  )

  # retry = FALSE should skip recovery, even though ask() would say yes
  expect_null(renv_restore_recover("bread", getwd(), retry = FALSE))
  expect_false(renv_package_installed("bread"))

  # retry = TRUE should install the latest version without prompting
  recovered <- renv_restore_recover("bread", getwd(), retry = TRUE)
  expect_true("bread" %in% names(recovered))
  expect_true(renv_package_installed("bread"))
})

test_that("restore(retry = TRUE) recovers failed packages end-to-end", {
  skip_on_cran()
  renv_tests_scope("bread")
  init()

  # record a non-existent version of bread that cannot be installed
  snapshot()
  lockfile <- renv_lockfile_load(project = getwd())
  lockfile$Packages$bread$Version <- "9.9.9"
  renv_lockfile_save(lockfile, project = getwd())

  # remove bread so restore() must (try to) reinstall it
  remove.packages("bread", lib = renv_libpaths_active())
  expect_false(renv_package_installed("bread"))

  # with retry = FALSE, recovery is skipped and restore() fails outright.
  # this is the discriminating case: under tests ask() returns TRUE, so a
  # failure here can only happen if 'retry' was threaded through to the
  # recover step (otherwise the prompt path would recover and succeed).
  # resolving the fictional bread 9.9.9 falls back to the latest version's
  # dependencies, which warns; assert it so it doesn't leak from the test
  expect_warning(
    expect_error(restore(retry = FALSE)),
    "using dependencies from the latest version"
  )
  expect_false(renv_package_installed("bread"))

  # with retry = TRUE, restore should fail to install bread 9.9.9, then
  # fall back to the latest available version (1.0.0) without prompting
  expect_warning(
    restore(retry = TRUE),
    "using dependencies from the latest version"
  )
  expect_true(renv_package_installed("bread"))
  expect_equal(renv_package_version("bread"), "1.0.0")
})

test_that("restore(retry = TRUE) keeps first-pass packages under a transactional restore", {
  skip_on_cran()
  renv_tests_scope(c("bread", "oatmeal"))
  init()

  renv_scope_options(renv.config.install.transactional = TRUE)

  # record a non-existent version of bread that cannot be installed
  snapshot()
  lockfile <- renv_lockfile_load(project = getwd())
  lockfile$Packages$bread$Version <- "9.9.9"
  renv_lockfile_save(lockfile, project = getwd())

  # remove both packages so restore() must reinstall them
  remove.packages(c("bread", "oatmeal"), lib = renv_libpaths_active())
  expect_false(renv_package_installed("bread"))
  expect_false(renv_package_installed("oatmeal"))

  # the first pass installs oatmeal but fails on bread 9.9.9, so the
  # transactional rollback discards oatmeal; the retry must bring it back
  # alongside the latest version of bread
  # https://github.com/rstudio/renv/issues/2380
  expect_warning(
    restore(retry = TRUE),
    "using dependencies from the latest version"
  )
  expect_true(renv_package_installed("oatmeal"))
  expect_equal(renv_package_version("oatmeal"), "1.0.0")
  expect_true(renv_package_installed("bread"))
  expect_equal(renv_package_version("bread"), "1.0.0")
})

test_that("restore(retry = TRUE) retries failed dependencies outside the requested set", {
  skip_on_cran()
  renv_tests_scope("breakfast")
  init()

  # even a cached breakfast is blocked through toast when bread is unavailable
  renv_scope_options(renv.caution.verbose = TRUE)

  # record a non-existent version of bread, a dependency of toast
  lockfile <- renv_lockfile_load(project = getwd())
  lockfile$Packages$bread$Version <- "9.9.9"
  renv_lockfile_save(lockfile, project = getwd())

  remove(c("bread", "breakfast", "oatmeal", "toast"))

  # bread is excluded from the requested set, but is still resolved as a
  # dependency of toast; when it fails at its lockfile version, the retry
  # must resolve it to the latest available version rather than the same
  # unavailable lockfile version
  expect_warning(
    expect_output(
      restore(exclude = "bread", rebuild = "toast", retry = TRUE),
      "[breakfast]: dependency failed (toast)",
      fixed = TRUE
    ),
    "using dependencies from the latest version"
  )
  expect_true(renv_package_installed("toast"))
  expect_true(renv_package_installed("bread"))
  expect_equal(renv_package_version("bread"), "1.0.0")
})

test_that("restore(retry = TRUE) keeps the lockfile version when a dependency fails to download", {
  skip_on_cran()
  renv_tests_scope(isolated = TRUE)
  init()

  # bread 9.9.9 can't be downloaded, so toast should wait for the retry
  # https://github.com/rstudio/renv/issues/2682
  record(c("bread@9.9.9", "toast@0.1.0"), enrich = FALSE)
  renv_scope_options(renv.caution.verbose = TRUE)
  expect_warning(
    expect_output(restore(retry = TRUE), "[toast]: dependency failed (bread)", fixed = TRUE),
    "using dependencies from the latest version"
  )
  expect_equal(renv_package_version("bread"), "1.0.0")
  expect_equal(renv_package_version("toast"), "0.1.0")
})

test_that("restore(retry = TRUE) retries blocked packages at their lockfile versions", {
  skip_on_cran()

  # older versions of R attempt every package, so nothing is ever blocked
  skip_if(getRversion() < "4.0")

  renv_tests_scope("toast")
  init()

  # build from source, so that an install of bread can fail
  renv_scope_options(renv.config.cache.enabled = FALSE)

  # record older versions of bread and of toast, which depends on bread
  install(c("bread@0.1.0", "toast@0.1.0"))
  snapshot()
  remove(c("bread", "toast"))

  # make bread fail to install during the first pass only
  passes <- 0L
  install <- get("renv_graph_install", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_install",
    replacement = function(descriptions) {
      passes <<- passes + 1L
      if (passes == 1L)
        renv_scope_options(install.opts = list(bread = "--libs-only"))
      install(descriptions)
    }
  )

  # toast is never attempted in the first pass, as bread failed; only bread
  # failed at its lockfile version, so only bread is retried at the latest
  # available version
  # https://github.com/rstudio/renv/issues/2452
  renv_scope_options(renv.verbose = TRUE)
  expect_output(
    restore(retry = TRUE),
    "Retrying with the latest available versions of: bread\n",
    fixed = TRUE
  )
  expect_equal(passes, 2L)
  expect_equal(renv_package_version("bread"), "1.0.0")
  expect_equal(renv_package_version("toast"), "0.1.0")
})

test_that("restore(retry = TRUE) recovers a blocked package that fails at its lockfile version", {
  skip_on_cran()

  # older versions of R attempt every package, so nothing is ever blocked
  skip_if(getRversion() < "4.0")

  renv_tests_scope("toast")
  init()

  # build from source, so that an install can fail
  renv_scope_options(renv.config.cache.enabled = FALSE)

  # record older versions of bread and of toast, which depends on bread
  install(c("bread@0.1.0", "toast@0.1.0"))
  snapshot()
  remove(c("bread", "toast"))

  # make the recorded version of each package fail to install, whenever it
  # is attempted; the latest versions install fine
  install <- get("renv_graph_install", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_install",
    replacement = function(descriptions) {
      recorded <- Filter(function(desc) identical(desc$Version, "0.1.0"), descriptions)
      renv_scope_options(install.opts = lapply(recorded, function(desc) "--libs-only"))
      install(descriptions)
    }
  )

  # toast is never attempted in the first pass, as bread failed, so the
  # retry attempts it at its lockfile version; that fails too, so toast
  # needs the latest available version as well. a transactional restore
  # discards bread along with it, so bread has to be installed at its
  # latest version again; otherwise bread is already in the library
  # https://github.com/rstudio/renv/issues/2578
  for (transactional in c(TRUE, FALSE)) {
    renv_scope_options(renv.config.install.transactional = transactional)
    restore(retry = TRUE)
    expect_equal(renv_package_version("bread"), "1.0.0")
    expect_equal(renv_package_version("toast"), "1.0.0")
    remove(c("bread", "toast"))
  }
})

test_that("restore(retry = TRUE) gives up on a package that fails at its latest version", {
  skip_on_cran()

  # older versions of R attempt every package, so nothing is ever blocked
  skip_if(getRversion() < "4.0")

  renv_tests_scope("toast")
  init()

  # build from source, so that an install can fail
  renv_scope_options(renv.config.cache.enabled = FALSE)

  # record older versions of bread and of toast, which depends on bread
  install(c("bread@0.1.0", "toast@0.1.0"))
  snapshot()
  remove(c("bread", "toast"))

  # make the recorded version of bread fail to install, and every version
  # of toast
  passes <- 0L
  install <- get("renv_graph_install", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_install",
    replacement = function(descriptions) {
      passes <<- passes + 1L
      opts <- list(toast = "--libs-only")
      if (identical(descriptions$bread$Version, "0.1.0"))
        opts$bread <- "--libs-only"
      renv_scope_options(install.opts = opts)
      install(descriptions)
    }
  )

  # toast is attempted at its lockfile version once bread is installed, and
  # then at its latest version; after that, there is nothing left to try
  expect_error(restore(retry = TRUE), "failed to install .toast.")
  expect_equal(passes, 3L)
  expect_false(renv_package_installed("toast"))
})

# https://github.com/rstudio/renv/issues/2692
test_that("restore(retry = TRUE) retrieves a retried package at its latest version", {
  skip_on_cran()

  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))

  descriptions <- list(
    heredoc("
      Package: leftovers
      Version: 1.0.0
    "),
    heredoc("
      Package: leftovers
      Version: 2.0.0
    ")
  )

  renv_tests_scope_repos_custom(descriptions)
  init()
  record("leftovers@1.0.0", enrich = FALSE)

  # make every parallel download fail, so that each version of leftovers is
  # retrieved on its own afterwards
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_download_parallel",
    replacement = function(urls, destfiles, ...) {
      ok <- rep(FALSE, length(urls))
      names(ok) <- names(urls)
      ok
    }
  )

  # make the recorded version fail to install, so that the retry installs
  # the latest one
  install <- get("renv_graph_install", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_install",
    replacement = function(descriptions) {
      if (identical(descriptions$leftovers$Version, "1.0.0"))
        renv_scope_options(install.opts = list(leftovers = "--libs-only"))
      install(descriptions)
    }
  )

  # the retry has to retrieve leftovers 2.0.0, rather than install the
  # archive that the first pass retrieved for leftovers 1.0.0
  restore(retry = TRUE)
  expect_equal(renv_package_version("leftovers"), "2.0.0")

  # and so the cache holds leftovers 2.0.0 under that version
  cached <- renv_cache_list(packages = "leftovers")
  expect_length(cached, 1L)
  expect_equal(basename(dirname(dirname(cached))), "2.0.0")
  expect_equal(renv_description_read(cached)$Version, "2.0.0")
})

test_that("restore installs lockfile versions despite project DESCRIPTION constraints", {

  renv_tests_scope("bread")
  init(bare = TRUE)

  # snapshot a lockfile pinning an old version of 'bread'
  install("bread@0.1.0")
  snapshot()
  remove("bread")

  # the project now asks for a newer version than the lockfile records;
  # restore() should still install what the lockfile says
  desc <- c(
    "Type: Project",
    "Package: myproject",
    "Imports: bread (>= 1.0.0)"
  )
  writeLines(desc, con = "DESCRIPTION")

  restore()
  expect_equal(renv_package_version("bread"), "0.1.0")

})

test_that("restore() prefers lockfile records over a dependency's Remotes", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")

  # use a separate cache, since the git version of 'bread' installed here would
  # otherwise shadow the one from the test repositories in later tests
  project <- renv_tests_scope(isolated = TRUE)
  init()

  remotes <- renv_tests_git_remotes_unpinned()

  # the lockfile pins 'bread' to 0.5.0, while 'bagel' asks for it without a
  # ref; when 'bagel' is resolved first, its Remotes must not win
  # https://github.com/rstudio/renv/issues/2395
  bagel <- list(
    Package    = "bagel",
    Version    = "1.0.0",
    Source     = "git",
    RemoteType = "git",
    RemoteUrl  = remotes$bagel$url,
    RemoteRef  = "HEAD",
    RemoteSha  = remotes$bagel$sha
  )

  bread <- list(
    Package    = "bread",
    Version    = "0.5.0",
    Source     = "git",
    RemoteType = "git",
    RemoteUrl  = remotes$bread$url,
    RemoteRef  = "HEAD",
    RemoteSha  = remotes$bread$shas$old
  )

  records <- list(bagel = bagel, bread = bread)

  # resolve 'bagel' first explicitly, rather than relying on the order that
  # restore() happens to use
  descriptions <- renv_graph_init(c("bagel", "bread"), records = records, project = project)
  expect_equal(descriptions$bread$RemoteSha, remotes$bread$shas$old)

  lockfile <- renv_lockfile_init(project = project)
  lockfile$Packages <- records
  renv_lockfile_write(lockfile, file = "renv.lock")

  restore(prompt = FALSE)

  desc <- renv_description_read(package = "bread")
  expect_equal(desc$Version, "0.5.0")
  expect_equal(desc$RemoteSha, remotes$bread$shas$old)

})

test_that("restore() keeps a lockfile record that another package's requirements reject", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")

  # use a separate cache, since the git version of 'bread' installed here would
  # otherwise shadow the one from the test repositories in later tests
  project <- renv_tests_scope(isolated = TRUE)
  init()

  remotes <- renv_tests_git_remotes_unpinned(depends = "bread (>= 1.0.0)")

  # the lockfile pins 'bread' to 0.5.0, even though 'bagel' requires a newer
  # version. restore() must still install the recorded 'bread', and report
  # that 'bagel' can't be installed, rather than install the latest 'bread'
  # from the repositories under the lockfile's git metadata
  bagel <- list(
    Package    = "bagel",
    Version    = "1.0.0",
    Source     = "git",
    RemoteType = "git",
    RemoteUrl  = remotes$bagel$url,
    RemoteRef  = "HEAD",
    RemoteSha  = remotes$bagel$sha
  )

  bread <- list(
    Package    = "bread",
    Version    = "0.5.0",
    Source     = "git",
    RemoteType = "git",
    RemoteUrl  = remotes$bread$url,
    RemoteRef  = "HEAD",
    RemoteSha  = remotes$bread$shas$old
  )

  records <- list(bagel = bagel, bread = bread)

  # a git package can't be upgraded by swapping in a repository version
  descriptions <- renv_graph_init(c("bagel", "bread"), records = records, project = project)
  expect_equal(descriptions$bread$Version, "0.5.0")

  # retrieve 'bagel' first, so that its requirements are known by the time
  # 'bread' is retrieved
  graph_install <- get("renv_graph_install", envir = asNamespace("renv"))
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_graph_install",
    replacement = function(descriptions) {
      graph_install(descriptions[c("bagel", "bread")])
    }
  )

  lockfile <- renv_lockfile_init(project = project)
  lockfile$Packages <- records
  renv_lockfile_write(lockfile, file = "renv.lock")

  # keep 'bread' installed when 'bagel' fails
  renv_scope_options(renv.config.install.transactional = FALSE)
  expect_error(restore(prompt = FALSE, retry = FALSE))

  desc <- renv_description_read(package = "bread")
  expect_equal(desc$Version, "0.5.0")
  expect_equal(desc$RemoteSha, remotes$bread$shas$old)

})

test_that("a lockfile record upgraded by the graph is retrieved at the new version", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")

  project <- renv_tests_scope()
  remotes <- renv_tests_git_remotes_unpinned(depends = "bread (>= 1.0.0)")

  # the lockfile records an old 'bread' from the repositories, but 'bagel'
  # requires a newer version, so the graph upgrades it to the latest
  bagel <- list(
    Package    = "bagel",
    Version    = "1.0.0",
    Source     = "git",
    RemoteType = "git",
    RemoteUrl  = remotes$bagel$url,
    RemoteRef  = "HEAD",
    RemoteSha  = remotes$bagel$sha
  )

  bread <- list(
    Package    = "bread",
    Version    = "0.1.0",
    Source     = "Repository",
    Repository = "CRAN"
  )

  records <- list(bagel = bagel, bread = bread)
  descriptions <- renv_graph_init(c("bagel", "bread"), records = records, project = project)
  expect_equal(descriptions$bread$Version, "1.0.0")

  # a fallback retrieval must then fetch that version, not the lockfile's
  record <- attr(descriptions$bread, "record", exact = TRUE)
  expect_equal(record$Version, "1.0.0")

})

# https://github.com/rstudio/renv/issues/2520
test_that("a lockfile record upgraded by the graph gets the new version's dependencies", {

  project <- renv_tests_scope()

  # the lockfile records broth 1.0.0, but stew requires a newer version,
  # and that version depends on stock, which the lockfile doesn't record
  descriptions <- list(
    heredoc("
      Package: stock
      Version: 1.0.0
    "),
    heredoc("
      Package: broth
      Version: 1.0.0
    "),
    heredoc("
      Package: broth
      Version: 2.0.0
      Imports: stock
    "),
    heredoc("
      Package: stew
      Version: 1.0.0
      Imports: broth (>= 2.0.0)
    ")
  )

  renv_tests_scope_repos_custom(descriptions)

  records <- list(
    broth = list(
      Package    = "broth",
      Version    = "1.0.0",
      Source     = "Repository",
      Repository = "CRAN"
    ),
    stew = list(
      Package    = "stew",
      Version    = "1.0.0",
      Source     = "Repository",
      Repository = "CRAN"
    )
  )

  resolved <- renv_graph_init(c("broth", "stew"), records = records, project = project)
  expect_equal(resolved$broth$Version, "2.0.0")
  expect_equal(resolved$broth$Imports, "stock")
  expect_equal(resolved$stock$Version, "1.0.0")

})

test_that("restore() orders a URL record that doesn't list its dependencies", {

  skip_on_cran()
  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  init()

  # crouton is only available from a URL. it depends on toast, which depends
  # on bread, so crouton has to wait for more than one round of installs
  root <- renv_scope_tempfile("renv-url-")
  ensure_directory(root)
  renv_file_copy(renv_tests_path("packages/toast"), file.path(root, "crouton"))

  descpath <- file.path(root, "crouton/DESCRIPTION")
  desc <- renv_description_read(descpath)
  desc$Package <- "crouton"
  desc$Depends <- "toast"
  renv_dcf_write(desc, file = descpath)

  archive <- file.path(root, "crouton_1.0.0.tar.gz")
  local({
    renv_scope_wd(root)
    tar(archive, files = "crouton", compression = "gzip")
  })

  fmt <- if (renv_platform_windows()) "file:///%s" else "file://%s"
  url <- sprintf(fmt, renv_path_normalize(archive))

  # a record without dependency fields, as older versions of renv wrote
  crouton <- list(
    Package    = "crouton",
    Version    = "1.0.0",
    Source     = "URL",
    RemoteType = "url",
    RemoteUrl  = url
  )

  record(c("toast", "bread"))
  record(list(crouton = crouton))

  # without a retry, so that the first attempt has to succeed
  restore(retry = FALSE)

  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_installed("toast"))
  expect_true(renv_package_installed("crouton"))

  dcf <- renv_description_read(renv_package_find("crouton"))
  expect_equal(dcf$RemoteType, "url")
  expect_equal(dcf$RemoteUrl, url)

  # once crouton is in the cache, its dependencies are read from there, and
  # the URL is no longer needed
  remove(c("crouton", "toast", "bread"))
  unlink(archive)
  unlink(renv_paths_source("url"), recursive = TRUE)

  restore(packages = "crouton", retry = FALSE)

  expect_true(renv_package_installed("crouton"))
  expect_true(renv_package_installed("toast"))

})
