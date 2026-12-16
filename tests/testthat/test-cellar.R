
test_that("renv can find packages located in the cellar", {
  skip_on_cran()
  renv_tests_scope()

  # copy some packages into the cellar. these are packages that other tests
  # install from the test repository, so use a cellar of our own
  cellar <- renv_scope_tempfile("renv-cellar-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)

  repopath <- renv_tests_repopath()
  packages <- list.files(
    path = file.path(repopath, "src/contrib"),
    pattern = ".tar.gz$",
    full.names = TRUE
  )

  file.copy(packages, to = cellar)

  # turn off repositories
  renv_scope_options(repos = character())

  # check for latest available package
  latest <- renv_available_packages_latest("bread", type = "source")
  expect_equal(
    latest[c("Package", "Version")],
    list(Package = "bread", Version = "1.0.0")
  )

  # check that we can install it
  install("bread")

})

# https://github.com/rstudio/renv/issues/2313
test_that("dependencies are resolved for packages installed from the cellar", {
  skip_on_cran()
  renv_tests_scope()

  # build a package that lives only in the cellar (not in the test
  # repositories), with a dependency on a package that does live in the
  # repositories; the cellar record must still expose that dependency
  cellar <- renv_paths_cellar()
  ensure_directory(cellar)

  pkgdir <- renv_scope_tempfile("renv-cellar-pkg-")
  ensure_directory(file.path(pkgdir, "cellarpkg"))
  writeLines(
    c(
      "Package: cellarpkg",
      "Version: 1.0.0",
      "Title: A Cellar Package",
      "Description: Test.",
      "Imports: bread",
      "License: MIT"
    ),
    file.path(pkgdir, "cellarpkg", "DESCRIPTION")
  )

  renv_scope_wd(pkgdir)
  tar(
    tarfile     = file.path(cellar, "cellarpkg_1.0.0.tar.gz"),
    files       = "cellarpkg",
    compression = "gzip"
  )

  descriptions <- renv_graph_init("cellarpkg")

  # cellarpkg should be resolved from the cellar ...
  source <- renv_record_source(descriptions[["cellarpkg"]], normalize = TRUE)
  expect_equal(source, "cellar")

  # ... and its dependency must still be discovered (#2313)
  expect_true("bread" %in% names(descriptions))

})

test_that("cellar packages using other tar compressions are found", {
  skip_on_cran()
  renv_tests_scope()

  cellar <- renv_paths_cellar()
  ensure_directory(cellar)

  pkgdir <- renv_scope_tempfile("renv-cellar-pkg-")
  ensure_directory(file.path(pkgdir, "xzpkg"))
  writeLines(
    c(
      "Package: xzpkg",
      "Version: 1.0.0",
      "Title: A Cellar Package",
      "Description: Test.",
      "License: MIT"
    ),
    file.path(pkgdir, "xzpkg", "DESCRIPTION")
  )

  renv_scope_wd(pkgdir)

  # a binary built for some other build of R must be ignored
  tar(
    tarfile     = file.path(cellar, "xzpkg_1.0.0_R_other-build.tar.xz"),
    files       = "xzpkg",
    compression = "xz"
  )

  record <- list(Package = "xzpkg", Version = "1.0.0")
  expect_error(renv_retrieve_cellar_find(record), "not available locally")

  # ... whatever its compression, and the cellar listing must not advertise it
  tar(
    tarfile     = file.path(cellar, "xzpkg_1.0.0_R_other-build.tar.gz"),
    files       = "xzpkg",
    compression = "gzip"
  )

  expect_error(renv_retrieve_cellar_find(record), "not available locally")
  listing <- renv_available_packages_cellar("source")
  expect_false("xzpkg" %in% listing$Package)

  # an archive without a build designation is accepted whatever its compression
  path <- file.path(cellar, "xzpkg_1.0.0.tar.xz")
  tar(tarfile = path, files = "xzpkg", compression = "xz")

  found <- renv_retrieve_cellar_find(record)
  expect_equal(unname(found), path)
  expect_equal(names(found), "source")

})

test_that("cellar binaries built for this build of R are advertised", {
  skip_on_cran()
  renv_tests_scope()

  cellar <- renv_paths_cellar()
  ensure_directory(cellar)

  # pretend this build of R writes a known build designation
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_pkgtype_build",
    replacement = function(type = NULL) "test-build"
  )

  pkgdir <- renv_scope_tempfile("renv-cellar-pkg-")
  ensure_directory(file.path(pkgdir, "buildpkg"))
  writeLines(
    c(
      "Package: buildpkg",
      "Version: 1.0.0",
      "Title: A Cellar Package",
      "Description: Test.",
      "License: MIT"
    ),
    file.path(pkgdir, "buildpkg", "DESCRIPTION")
  )

  renv_scope_wd(pkgdir)
  path <- file.path(cellar, "buildpkg_1.0.0_R_test-build.tar.gz")
  tar(tarfile = path, files = "buildpkg", compression = "gzip")

  # the lookup accepts the archive ...
  record <- list(Package = "buildpkg", Version = "1.0.0")
  found <- renv_retrieve_cellar_find(record)
  expect_equal(unname(found), path)

  # ... the listing advertises it under its real file name ...
  renv_scope_options(repos = character())
  listing <- renv_available_packages_cellar("source")
  expect_true(basename(path) %in% listing$File)

  # ... and the parallel download path resolves to that file, copying it
  # under the record's name with the archive's extension
  latest <- renv_available_packages_latest("buildpkg", type = "source")
  url <- renv_graph_url_cellar(latest)
  expect_equal(basename(url$url), basename(path))
  expect_equal(basename(url$destfile), "buildpkg_1.0.0.tar.gz")
  expect_true(file.exists(renv_url_local_path(url$url)))

})

test_that("cellar binaries for other platforms are ignored", {
  skip_on_cran()
  renv_tests_scope()

  cellar <- renv_paths_cellar()
  ensure_directory(cellar)

  pkgdir <- renv_scope_tempfile("renv-cellar-pkg-")
  ensure_directory(file.path(pkgdir, "zippkg"))
  writeLines(
    c(
      "Package: zippkg",
      "Version: 1.0.0",
      "Title: A Cellar Package",
      "Description: Test.",
      "License: MIT"
    ),
    file.path(pkgdir, "zippkg", "DESCRIPTION")
  )

  # a legacy binary for some other platform sits next to the sources
  foreign <- if (renv_platform_windows()) ".tgz" else ".zip"
  file.create(file.path(cellar, paste0("zippkg_1.0.0", foreign)))

  renv_scope_wd(pkgdir)
  path <- file.path(cellar, "zippkg_1.0.0.tar.gz")
  tar(tarfile = path, files = "zippkg", compression = "gzip")

  # the source tarball must be chosen
  record <- list(Package = "zippkg", Version = "1.0.0")
  found <- renv_retrieve_cellar_find(record)
  expect_equal(unname(found), path)
  expect_equal(names(found), "source")

})

test_that("the project cellar takes precedence over the global cellar", {
  skip_on_cran()
  project <- renv_tests_scope()

  global <- renv_paths_cellar()
  local <- renv_paths_renv("cellar", project = project)
  ensure_directory(global)
  ensure_directory(local)

  pkgdir <- renv_scope_tempfile("renv-cellar-pkg-")
  ensure_directory(file.path(pkgdir, "precpkg"))
  writeLines(
    c(
      "Package: precpkg",
      "Version: 1.0.0",
      "Title: A Cellar Package",
      "Description: Test.",
      "License: MIT"
    ),
    file.path(pkgdir, "precpkg", "DESCRIPTION")
  )

  # the same archive lives in both cellars
  local({
    renv_scope_wd(pkgdir)
    for (dir in c(global, local)) {
      tar(
        tarfile     = file.path(dir, "precpkg_1.0.0.tar.gz"),
        files       = "precpkg",
        compression = "gzip"
      )
    }
  })

  record <- list(Package = "precpkg", Version = "1.0.0")
  found <- renv_retrieve_cellar_find(record, project = project)
  expect_equal(unname(found), file.path(local, "precpkg_1.0.0.tar.gz"))

  # the name-driven listing must agree with the lookup
  renv_scope_options(repos = character())
  latest <- renv_available_packages_latest("precpkg", type = "source")
  expect_equal(renv_url_local_path(attr(latest, "url")), local)

})

# https://github.com/rstudio/renv/issues/2513
test_that("the requested version is installed when the cellar has a newer one", {

  skip_on_cran()
  renv_tests_scope("skeleton")

  cellar <- renv_scope_tempfile("renv-cellar-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)
  renv_scope_options(renv.config.cache.enabled = FALSE)

  file.copy(renv_tests_path("local/skeleton/skeleton_1.0.0.tar.gz"), cellar)
  file.copy(renv_tests_path("local/skeleton/skeleton_1.0.1.tar.gz"), cellar)

  install("skeleton@1.0.0")
  expect_equal(renv_package_version("skeleton"), "1.0.0")

  # the same holds for a version recorded in a lockfile
  lockfile <- snapshot(lockfile = NULL)
  expect_equal(renv_lockfile_records(lockfile)$skeleton$Version, "1.0.0")

  remove("skeleton")
  restore(lockfile = lockfile)
  expect_equal(renv_package_version("skeleton"), "1.0.0")

  # a version that is not in the cellar is an error, not another version
  remove("skeleton")
  expect_error(install("skeleton@1.0.2"))
  expect_false(renv_package_installed("skeleton"))

  # a record pinned to a commit is matched by that commit, not by its version
  record <- list(
    Package   = "skeleton",
    Version   = "1.0.0",
    Source    = "Repository",
    RemoteSha = "1.0.0"
  )
  expect_equal(renv_graph_description_repository(record)$Source, "Cellar")

  record$RemoteSha <- "0123abc"
  expect_error(renv_graph_description_repository(record))

})

# https://github.com/rstudio/renv/issues/2513
test_that("binary packages in the cellar are found by install()", {

  skip_on_cran()
  skip_if(identical(.Platform$pkgType, "source"), "binary packages are not used on this platform")
  renv_tests_scope()

  cellar <- renv_scope_tempfile("renv-cellar-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)
  renv_scope_options(renv.config.cache.enabled = FALSE, pkgType = "both")

  # the cellar holds the newest version only as a binary. building one
  # installs the package first; have that go to a temporary library
  local({
    renv_scope_wd(cellar)
    library <- renv_scope_tempfile("renv-library-")
    ensure_directory(library)
    srcpath <- renv_tests_path("local/skeleton/skeleton_1.0.1.tar.gz")
    args <- c("CMD", "INSTALL", "--build", "-l", renv_shell_path(library), renv_shell_path(srcpath))
    renv_system_exec(R(), args)
  })

  install("skeleton")
  expect_equal(renv_package_version("skeleton"), "1.0.1")

  # an older version, as a source archive, changes nothing
  file.copy(renv_tests_path("local/skeleton/skeleton_1.0.0.tar.gz"), cellar)

  remove("skeleton")
  install("skeleton")
  expect_equal(renv_package_version("skeleton"), "1.0.1")

  install("skeleton@1.0.0")
  expect_equal(renv_package_version("skeleton"), "1.0.0")

  install("skeleton@1.0.1")
  expect_equal(renv_package_version("skeleton"), "1.0.1")

  # update() installs the binary it finds
  install("skeleton@1.0.0")
  update()
  expect_equal(renv_package_version("skeleton"), "1.0.1")

  # a newer source archive is passed over when source checks are turned off.
  # only file names are read here, so a copy under another name will do
  file.copy(
    renv_tests_path("local/skeleton/skeleton_1.0.1.tar.gz"),
    file.path(cellar, "skeleton_1.0.2.tar.gz")
  )

  renv_scope_options(install.packages.check.source = "yes")
  expect_equal(renv_graph_description_cellar_find("skeleton")$Version, "1.0.2")

  renv_scope_options(install.packages.check.source = "no")
  expect_equal(renv_graph_description_cellar_find("skeleton")$Version, "1.0.1")

})

# https://github.com/rstudio/renv/issues/2525
test_that("update() uses the same binary preference as install() in the cellar", {

  skip_on_cran()
  skip_if(identical(.Platform$pkgType, "source"), "binary packages are not used on this platform")
  renv_tests_scope()

  cellar <- renv_scope_tempfile("renv-cellar-2525-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)
  renv_scope_options(
    repos = character(),
    renv.config.cache.enabled = FALSE,
    pkgType = "both",
    install.packages.check.source = "no"
  )

  local({
    renv_scope_wd(cellar)
    library <- renv_scope_tempfile("renv-library-2525-")
    ensure_directory(library)
    srcpath <- renv_tests_path("local/skeleton/skeleton_1.0.0.tar.gz")
    args <- c("CMD", "INSTALL", "--build", "-l", renv_shell_path(library), renv_shell_path(srcpath))
    renv_system_exec(R(), args)
  })
  file.copy(renv_tests_path("local/skeleton/skeleton_1.0.1.tar.gz"), cellar)

  install("skeleton")
  expect_equal(renv_package_version("skeleton"), "1.0.0")

  expect_true(update("skeleton", check = TRUE))

  renv_scope_options(install.packages.check.source = "yes")
  update("skeleton")
  expect_equal(renv_package_version("skeleton"), "1.0.1")

})

test_that("update() reads dependencies from the selected cellar archive", {

  skip_on_cran()
  renv_tests_scope(isolated = TRUE)
  cellar <- renv_scope_tempfile("renv-cellar-2661-", tmpdir = getwd())
  ensure_directory(cellar)
  renv_scope_envvars(
    RENV_PATHS_CELLAR = cellar,
    RENV_PATHS_SOURCE = renv_scope_tempfile("renv-source-2661-"),
    RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-2661-")
  )
  renv_scope_options(renv.config.cache.enabled = TRUE)
  renv_tests_scope_repos_custom(c(
    "Package: cellarmetadata\nVersion: 2.0.0\nImports: repoimport",
    "Package: repoimport\nVersion: 1.0.0"
  ))

  # Cache a different build of the version we're about to update to.
  install("cellarmetadata@2.0.0")
  expect_true(renv_package_installed("repoimport"))
  cached <- list(
    Package = "cellarmetadata",
    Version = "2.0.0",
    Source = "Cellar",
    Hash = renv_hash_description(file.path(renv_libpaths_active(), "cellarmetadata"))
  )
  renv::remove(c("cellarmetadata", "repoimport"))

  other <- renv_scope_tempfile("renv-other-2661-", fileext = ".tar.gz")
  local({
    sources <- renv_scope_tempfile("renv-cellar-sources-2661-")
    ensure_directory(sources)
    renv_scope_wd(sources)
    ensure_directory("cellarmetadata")

    for (version in c("1.0.0", "2.0.0")) {
      # A repacked source can retain its old RemoteSubdir, even when
      # that name now identifies an unrelated example inside the package.
      if (version == "2.0.0") {
        example <- file.path("cellarmetadata", "inst", "examples", "upstream", "pkg")
        ensure_directory(example)
        writeLines(c("Package: example", "Version: 0.1.0"), file.path(example, "DESCRIPTION"))
      }

      writeLines(
        c(
          "Package: cellarmetadata",
          paste("Version:", version),
          if (version == "2.0.0") "Imports: cellarimport",
          if (version == "2.0.0") "RemoteSubdir: upstream/pkg"
        ),
        file.path("cellarmetadata", "DESCRIPTION")
      )
      archive <- sprintf("cellarmetadata_%s.tar.gz", version)
      tar(file.path(cellar, archive), "cellarmetadata", compression = "gzip")
    }

    writeLines(
      c("Package: cellarmetadata", "Version: 2.0.0", "Title: Other build", "Imports: repoimport"),
      file.path("cellarmetadata", "DESCRIPTION")
    )
    tar(other, "cellarmetadata", compression = "gzip")

    # The update also discovers a repacked dependency only in the cellar.
    example <- file.path("cellarimport", "inst", "examples", "upstream", "pkg")
    ensure_directory(example)
    writeLines(c("Package: example", "Version: 0.1.0"), file.path(example, "DESCRIPTION"))
    writeLines(
      c("Package: cellarimport", "Version: 1.0.0", "RemoteSubdir: upstream/pkg"),
      file.path("cellarimport", "DESCRIPTION")
    )
    tar(file.path(cellar, "cellarimport_1.0.0.tar.gz"), "cellarimport", compression = "gzip")
  })

  # An exact cache hit should use the dependencies of that build.
  lock <- renv_lockfile_init(getwd())
  lock$Packages <- list(
    cellarmetadata = cached,
    repoimport = list(Package = "repoimport", Version = "1.0.0", Source = "Repository")
  )
  restore(lockfile = lock, packages = "cellarmetadata", prompt = FALSE)
  expect_true(renv_package_installed("repoimport"))
  expect_identical(renv_description_read(package = "cellarmetadata")$Imports, "repoimport")
  renv::remove(c("cellarmetadata", "repoimport"))

  records <- install("cellarmetadata@1.0.0")
  expect_identical(records$cellarmetadata$Source, "Cellar")
  expect_false(renv_package_installed("cellarimport"))

  # The update carries the exact archive, even with a competing repository.
  selected <- renv_update_find_cellar_impl(records$cellarmetadata)
  expect_true(renv_record_tagged(selected))
  expect_identical(renv_graph_description(selected)$Imports, "cellarimport")

  # A cellar set after startup can be relative to the working directory.
  renv_scope_envvars(RENV_PATHS_CELLAR = basename(cellar))
  relative <- renv_update_find_cellar_impl(records$cellarmetadata)
  expect_identical(renv_graph_description(relative)$Imports, "cellarimport")

  # Simulate a second project publishing a different build of 2.0.0
  # after our download has finished but before installation starts.
  shared <- renv_retrieve_path(selected, type = "source", name = selected$File)
  prepare <- renv_graph_install_unpack_and_prepare
  replaced <- FALSE
  local_mocked_bindings(
    renv_graph_install_unpack_and_prepare = function(record, ...) {
      if (identical(record$Package, "cellarmetadata")) {
        ensure_parent_directory(shared)
        renv_file_copy(other, shared, overwrite = TRUE)
        replaced <<- TRUE
      }
      prepare(record, ...)
    }
  )

  updated <- update("cellarmetadata")
  expect_true(replaced)
  expect_false(renv_package_installed("example"))
  expect_identical(attr(updated$cellarmetadata, "type"), "source")
  expect_identical(renv_description_read(shared)$Title, "Other build")
  expect_false(renv_package_installed("repoimport"))
  expect_identical(renv_package_version("cellarmetadata"), "2.0.0")
  expect_identical(renv_description_read(package = "cellarmetadata")$Imports, "cellarimport")
  expect_true(renv_package_installed("cellarimport"))

  # Repacking a dependency with RemoteSubdir should keep its provenance.
  snap <- snapshot(type = "all", lockfile = NULL)
  expect_identical(snap$Packages$cellarimport$Source, "Cellar")

  # The returned record should remain usable after private staging ends.
  renv::remove("cellarmetadata")
  archive <- retrieve(updated["cellarmetadata"])
  expect_identical(renv_description_read(archive[["cellarmetadata"]])$Imports, "cellarimport")

  # Only the private download path is transient. An explicit replacement
  # must still be recorded as supplied.
  explicit <- updated["cellarmetadata"]
  explicit$cellarmetadata$Path <- other
  saved <- record(explicit, lockfile = lock)
  expect_identical(saved$Packages$cellarmetadata$Path, other)
  for (method in c("install", "restore")) {
    if (method == "install")
      install(explicit)
    else
      restore(lockfile = saved, packages = "cellarmetadata", prompt = FALSE)
    expect_true(renv_package_installed("repoimport"))
    expect_identical(renv_description_read(package = "cellarmetadata")$Title, "Other build")
    renv::remove(c("cellarmetadata", "repoimport"))
  }
  explicit$cellarmetadata$Path <- paste0(other, ".missing")
  expect_error(install(explicit), "does not exist")

  renv_lockfile_write(renv_lockfile_init(getwd()), "renv.lock")
  record(updated["cellarmetadata"], lockfile = "renv.lock")
  saved <- renv_lockfile_read("renv.lock")
  expect_null(saved$Packages$cellarmetadata$Path)
  expect_true(file.remove(updated$cellarmetadata$Path))
  sibling <- file.path(cellar, "sibling")
  writeLines("keep", sibling)
  if (renv_platform_unix()) {
    Sys.chmod(sibling, "0600")
    renv_scope_envvars(RENV_CACHE_MODE = "0755")
  }
  archive <- retrieve(lockfile = "renv.lock")
  expect_identical(renv_description_read(archive[["cellarmetadata"]])$Imports, "cellarimport")
  if (renv_platform_unix())
    expect_equal(as.integer(file.info(sibling)$mode), as.integer(as.octmode("0600")))

})

test_that("selective restore retains the imports of an installed or cached cellar build", {

  skip_on_cran()
  project <- renv_tests_scope(isolated = TRUE)
  renv_tests_scope_repos_custom("Package: cellarimport\nVersion: 1.0.0")
  cellar <- renv_scope_tempfile("renv-cellar-2661-")
  ensure_directory(cellar)
  renv_scope_envvars(
    RENV_PATHS_CELLAR = cellar,
    RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-2661-")
  )
  renv_scope_options(renv.config.cache.enabled = TRUE)

  archive <- function(imports = NULL) {
    renv_scope_tempdir()
    ensure_directory("cellarmetadata")
    desc <- c("Package: cellarmetadata", "Version: 1.0.0", imports)
    writeLines(desc, file.path("cellarmetadata", "DESCRIPTION"))
    path <- file.path(cellar, "cellarmetadata_1.0.0.tar.gz")
    tar(path, "cellarmetadata", compression = "gzip")
  }

  archive("Imports: cellarimport")
  install("cellarmetadata@1.0.0")
  lock <- snapshot(type = "all", lockfile = NULL, project = project)
  archive()

  for (packages in list("cellarimport", c("cellarmetadata", "cellarimport"))) {
    renv::remove(packages)
    restore(lockfile = lock, packages = "cellarmetadata", prompt = FALSE)
    expect_true(renv_package_installed("cellarimport"))
    expect_identical(renv_description_read(package = "cellarmetadata")$Imports, "cellarimport")
  }

})

test_that("a failed parallel transfer retries the selected cellar source", {

  skip_on_cran()
  skip_if(identical(.Platform$pkgType, "source"), "requires binary packages")
  renv_tests_scope(isolated = TRUE)
  renv_tests_scope_repos_custom("Package: cellarimport\nVersion: 1.0.0")
  cellar <- renv_scope_tempfile("renv-cellar-2661-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)
  renv_scope_options(renv.config.cache.enabled = FALSE, pkgType = "both")

  local({
    renv_scope_tempdir()
    ensure_directory(c("cellarmetadata", "lib"))
    path <- file.path("cellarmetadata", "DESCRIPTION")
    writeLines(c("Package: cellarmetadata", "Version: 1.0.0"), path)
    tar("cellarmetadata_1.0.0.tar.gz", "cellarmetadata", compression = "gzip")

    # Only the source of the newer version has an import.
    writeLines(c("Package: cellarmetadata", "Version: 2.0.0"), path)
    renv_system_exec(R(), c("CMD", "INSTALL", "--build", "-l", "lib", "cellarmetadata"))
    cat("Imports: cellarimport\nRemoteSha: cafef00d\n", file = path, append = TRUE)
    tar("cellarmetadata_2.0.0.tar.gz", "cellarmetadata", compression = "gzip")
    file.copy(list.files(pattern = "^cellarmetadata_"), cellar)
  })

  # A preliminary lookup for a missing package can prefer the binary.
  # The explicit source request still wins once rebuild() calls install().
  rebuild("cellarmetadata", type = "source")
  expect_identical(renv_description_read(package = "cellarmetadata")$Imports, "cellarimport")
  renv::remove(c("cellarmetadata", "cellarimport"))

  install("cellarmetadata@1.0.0")
  local_mocked_bindings(
    renv_download_parallel = function(urls, ...) named(rep(NA_character_, length(urls)), names(urls))
  )
  updated <- update("cellarmetadata", type = "source", rebuild = TRUE)
  expect_identical(attr(updated$cellarmetadata, "type"), "source")
  expect_identical(renv_description_read(package = "cellarmetadata")$Imports, "cellarimport")
  expect_true(renv_package_installed("cellarimport"))

  renv::remove("cellarmetadata")
  archive <- retrieve(updated["cellarmetadata"])
  expect_identical(renv_description_read(archive[["cellarmetadata"]])$Imports, "cellarimport")

  # The stored filename still selects the source after the private file
  # disappears, even though it was repacked from a particular commit.
  renv_lockfile_write(renv_lockfile_init(getwd()), "renv.lock")
  record(updated["cellarmetadata"], lockfile = "renv.lock")
  expect_true(file.remove(updated$cellarmetadata$Path))
  renv_scope_options(repos = character())
  archive <- retrieve(lockfile = "renv.lock")
  expect_identical(renv_description_read(archive[["cellarmetadata"]])$Imports, "cellarimport")

})

test_that("explicit binary installs and updates skip source-only cellar packages", {

  skip_on_cran()
  skip_if(identical(.Platform$pkgType, "source"), "binary packages are not used on this platform")
  renv_tests_scope()

  cellar <- renv_scope_tempfile("renv-cellar-2525-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)
  renv_scope_options(
    repos = character(),
    renv.config.cache.enabled = FALSE,
    renv.config.ppm.enabled = FALSE
  )

  file.copy(renv_tests_path("local/skeleton/skeleton_1.0.0.tar.gz"), cellar)
  file.copy(renv_tests_path("local/skeleton/skeleton_1.0.1.tar.gz"), cellar)
  install("skeleton@1.0.0", type = "source")

  expect_true(update("skeleton", type = "binary", check = TRUE))

  update("skeleton", type = "binary")
  expect_equal(renv_package_version("skeleton"), "1.0.0")

  expect_error(install("skeleton@1.0.1", type = "binary", rebuild = TRUE))
  expect_equal(renv_package_version("skeleton"), "1.0.0")

  install("skeleton@1.0.1", type = "source")
  expect_equal(renv_package_version("skeleton"), "1.0.1")

})

test_that("an explicit binary cellar listing identifies tarballs by contents", {

  skip_on_cran()
  renv_tests_scope()

  cellar <- renv_scope_tempfile("renv-cellar-2525-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)
  renv_scope_options(repos = character())
  renv_scope_binding(the, "install_pkg_type", "binary")

  # Use a binary type that shares its archive extension with source packages.
  platform <- .Platform
  platform$pkgType <- "linux.binary"
  renv_scope_binding(baseenv(), ".Platform", platform)

  library <- renv_scope_tempfile("renv-library-2525-")
  ensure_directory(library)
  srcpath <- renv_tests_path("local/skeleton/skeleton_1.0.0.tar.gz")
  args <- c("CMD", "INSTALL", "-l", renv_shell_path(library), renv_shell_path(srcpath))
  renv_system_exec(R(), args)

  renv_scope_wd(library)
  binary <- file.path(cellar, "skeleton_1.0.0.tar.gz")
  tar(tarfile = binary, files = "skeleton", compression = "gzip")
  expect_equal(renv_package_type(binary), "binary")

  file.copy(renv_tests_path("local/skeleton/skeleton_1.0.1.tar.gz"), cellar)
  listing <- renv_available_packages_cellar("binary")
  expect_equal(listing$File, basename(binary))

})

test_that("an unreadable archive doesn't hide the binaries in the cellar", {

  skip_on_cran()
  skip_on_os("windows")
  renv_tests_scope()

  cellar <- renv_scope_tempfile("renv-cellar-2525-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)

  # Use a binary type that shares its archive extension with source packages.
  platform <- .Platform
  platform$pkgType <- "linux.binary"
  renv_scope_binding(baseenv(), ".Platform", platform)

  # the 'Meta' directory is what marks an archive as a binary package
  root <- renv_scope_tempfile("renv-binary-2525-")
  ensure_directory(file.path(root, "skeleton/Meta"))
  writeLines("Package: skeleton", con = file.path(root, "skeleton/DESCRIPTION"))
  saveRDS(list(), file = file.path(root, "skeleton/Meta/package.rds"))

  renv_scope_wd(root)
  binary <- file.path(cellar, "skeleton_1.0.0.tar.gz")
  tar(tarfile = binary, files = "skeleton", compression = "gzip")
  expect_equal(renv_package_type(binary), "binary")

  dangling <- file.path(cellar, "dangling_1.0.0.tar.gz")
  file.symlink(file.path(cellar, "missing.tar.gz"), dangling)
  expect_error(renv_package_type(dangling, quiet = TRUE))

  listing <- renv_available_packages_cellar("binary")
  expect_equal(listing$File, basename(binary))

})

test_that("binary requests can use cellar sources on source-only platforms", {

  skip_on_cran()
  renv_tests_scope()

  platform <- .Platform
  platform$pkgType <- "source"
  renv_scope_binding(baseenv(), ".Platform", platform)

  # a source-only build of R on macOS rejects type = "binary" outright;
  # this is about the builds that accept it (#2546)
  local_mocked_bindings(renv_platform_macos = function() FALSE)

  cellar <- renv_scope_tempfile("renv-cellar-2525-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)
  renv_scope_options(
    repos = character(),
    renv.config.cache.enabled = FALSE,
    renv.config.ppm.enabled = FALSE
  )

  file.copy(renv_tests_path("local/skeleton/skeleton_1.0.0.tar.gz"), cellar)
  file.copy(renv_tests_path("local/skeleton/skeleton_1.0.1.tar.gz"), cellar)

  # A request for a binary still picked a source archive here.
  selected <- renv_graph_description_cellar_find("skeleton", type = "binary")
  selected$Cacheable <- FALSE
  selected$NeedsCompilation <- "yes"
  expect_identical(renv_install_preflight_binaries_type(selected), "compiled")

  install("skeleton", type = "binary")
  expect_equal(renv_package_version("skeleton"), "1.0.1")

  install("skeleton@1.0.0", type = "binary", rebuild = TRUE)
  expect_equal(renv_package_version("skeleton"), "1.0.0")

  update("skeleton", type = "binary")
  expect_equal(renv_package_version("skeleton"), "1.0.1")

})

# https://github.com/rstudio/renv/issues/2584
test_that("restoring a repository record from the cellar is not reported as a repair", {

  skip_on_cran()
  renv_tests_scope()

  # the repository has moved on to a newer version ...
  renv_tests_scope_repos_custom(heredoc('
    Package: skeleton
    Version: 1.0.1
  '))

  # ... and the cellar has the version that the lockfile records
  cellar <- renv_scope_tempfile("renv-cellar-2584-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)
  renv_scope_options(renv.config.cache.enabled = FALSE)

  file.copy(renv_tests_path("local/skeleton/skeleton_1.0.0.tar.gz"), cellar)

  lockfile <- renv_lockfile_init(project = getwd())
  renv_lockfile_records(lockfile) <- list(
    skeleton = list(
      Package    = "skeleton",
      Version    = "1.0.0",
      Source     = "Repository",
      Repository = "CRAN"
    )
  )

  renv_scope_options(renv.verbose = TRUE, renv.caution.verbose = TRUE)
  output <- capture.output(restore(lockfile = lockfile, prompt = FALSE))

  expect_equal(renv_package_version("skeleton"), "1.0.0")
  expect_false(any(grepl("dependency tree was repaired", output, fixed = TRUE)))

  # an archive of that version need not be the commit a record is pinned to
  capture.output(remove("skeleton"))
  lockfile$R$Repositories <- list()
  renv_scope_options(repos = character())
  renv_lockfile_records(lockfile)$skeleton$RemoteSha <-
    "0123456789abcdef0123456789abcdef01234567"

  output <- capture.output(restore(lockfile = lockfile, prompt = FALSE))

  expect_equal(renv_package_version("skeleton"), "1.0.0")
  expect_true(any(grepl("dependency tree was repaired", output, fixed = TRUE)))

  # nor does it stand in for a package recorded from elsewhere, which a
  # retry with the latest versions can replace with one from the cellar
  installed <- list(Package = "skeleton", Version = "1.0.0", Source = "Cellar")
  github <- list(
    Package        = "skeleton",
    Version        = "1.0.0",
    Source         = "GitHub",
    RemoteType     = "github",
    RemoteUsername = "kevinushey",
    RemoteRepo     = "skeleton",
    RemoteRef      = "main"
  )
  expect_false(renv_restore_cellar_satisfies(github, installed))
  expect_false(renv_restore_cellar_satisfies(NULL, installed))

})

# https://github.com/rstudio/renv/issues/2596
test_that("a repository record restored from the cellar is restored only once", {

  skip_on_cran()
  renv_tests_scope()

  # this archive doesn't say which repository it's from, as with any
  # archive that 'R CMD build' produces
  cellar <- renv_scope_tempfile("renv-cellar-2596-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)

  archive <- renv_tests_path("local/skeleton/skeleton_1.0.0.tar.gz")
  expect_null(renv_description_read(archive)$Repository)
  file.copy(archive, cellar)

  # the cache holds what is installed here, for this test alone
  cache <- renv_scope_tempfile("renv-cache-2596-")
  renv_scope_envvars(RENV_PATHS_CACHE = cache)
  renv_scope_options(renv.config.cache.enabled = TRUE)

  lockfile <- renv_lockfile_init(project = getwd())
  renv_lockfile_records(lockfile) <- list(
    skeleton = list(
      Package    = "skeleton",
      Version    = "1.0.0",
      Source     = "Repository",
      Repository = "CRAN"
    )
  )

  records <- restore(lockfile = lockfile, prompt = FALSE)
  expect_named(records, "skeleton")

  # the installed copy is known only as a package from the cellar ...
  library <- snapshot(lockfile = NULL, type = "all")
  expect_equal(renv_lockfile_records(library)$skeleton$Source, "Cellar")

  # ... which restore() and status() accept for the lockfile's record
  records <- restore(lockfile = lockfile, prompt = FALSE)
  expect_length(records, 0L)
  expect_true(renv_status_check_synchronized(lockfile, library))

  # the same holds for a copy that the cache already had
  expect_length(renv_cache_list(packages = "skeleton"), 1L)
  remove("skeleton")
  records <- restore(lockfile = lockfile, prompt = FALSE)
  expect_named(records, "skeleton")

  records <- restore(lockfile = lockfile, prompt = FALSE)
  expect_length(records, 0L)

  # a lockfile that records the package from the cellar is unaffected
  renv_lockfile_records(lockfile)$skeleton <- list(
    Package = "skeleton",
    Version = "1.0.0",
    Source  = "Cellar"
  )

  records <- restore(lockfile = lockfile, prompt = FALSE)
  expect_length(records, 0L)

  # another version in the library is still out of sync
  renv_lockfile_records(lockfile)$skeleton <- list(
    Package    = "skeleton",
    Version    = "1.0.1",
    Source     = "Repository",
    Repository = "CRAN"
  )

  expect_false(renv_status_check_synchronized(lockfile, library))

})

# https://github.com/rstudio/renv/issues/2666
test_that("the cellar does not compete with a repository for the newest version", {

  skip_on_cran()
  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-2666-"))
  init(bare = TRUE)

  # only the cellar has mustard
  descriptions <- list(
    heredoc("
      Package: hotdog
      Version: 1.0.0
      Imports: ketchup (>= 2.0.0)
    "),
    heredoc("
      Package: ketchup
      Version: 1.0.0
    "),
    heredoc("
      Package: relish
      Version: 1.0.0
    ")
  )

  renv_tests_scope_repos_custom(descriptions)

  cellar <- renv_scope_tempfile("renv-cellar-2666-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)

  # the cellar's ketchup needs a package that the repository's doesn't
  parked <- list(
    ketchup = heredoc("
      Package: ketchup
      Version: 2.0.0
      Imports: relish
    "),
    mustard = heredoc("
      Package: mustard
      Version: 1.0.0
    ")
  )

  sources <- renv_scope_tempfile("renv-cellar-sources-2666-")

  for (package in names(parked)) {

    ensure_directory(file.path(sources, package))
    writeLines(parked[[package]], con = file.path(sources, package, "DESCRIPTION"))

    local({
      renv_scope_wd(sources)
      version <- renv_description_read(package)$Version
      archive <- sprintf("%s_%s.tar.gz", package, version)
      tar(file.path(cellar, archive), package, compression = "gzip")
    })

  }

  # a request without a version is for the repository's version ...
  latest <- renv_available_packages_latest("ketchup")
  expect_equal(latest$Version, "1.0.0")
  expect_equal(latest$Source, "Repository")

  records <- install("ketchup")
  expect_equal(renv_package_version("ketchup"), "1.0.0")
  expect_equal(records$ketchup$Source, "Repository")
  expect_false(renv_package_installed("relish"))

  # ... which is also the newest version as far as update() is concerned
  expect_true(update(check = TRUE))

  # a package that no repository has still comes from the cellar
  latest <- renv_available_packages_latest("mustard")
  expect_equal(latest$Version, "1.0.0")
  expect_equal(latest$Source, "Cellar")

  records <- install("mustard")
  expect_equal(records$mustard$Source, "Cellar")

  # sysreqs() looks at the version that would be installed
  expect_equal(renv_sysreqs_version("ketchup"), "1.0.0")
  expect_equal(renv_sysreqs_version("mustard"), "1.0.0")

  # a source archive there does not answer a request for binaries
  if (!identical(.Platform$pkgType, "source")) {
    local({
      renv_scope_options(pkgType = "binary")
      expect_null(renv_available_packages_latest_cellar("mustard"))
    })
  }

  # as does a version that no repository has, when it is asked for
  records <- install("ketchup@2.0.0")
  expect_equal(renv_package_version("ketchup"), "2.0.0")
  expect_equal(records$ketchup$Source, "Cellar")
  expect_true(renv_package_installed("relish"))

  # and a version that a requirement needs, which no repository has
  remove("ketchup")
  destdir <- renv_scope_tempfile("renv-destdir-2666-")
  ensure_directory(destdir)
  paths <- retrieve("hotdog", destdir = destdir)
  expect_equal(basename(paths[["ketchup"]]), "ketchup_2.0.0.tar.gz")

  install("hotdog")
  expect_equal(renv_package_version("ketchup"), "2.0.0")

  # for a strict record, that version still names the recorded repository
  record <- list(
    Package    = "ketchup",
    Version    = "1.0.0",
    Source     = "Repository",
    Repository = getOption("repos")[["CRAN"]]
  )

  requirements <- data_frame(Require = ">=", Version = "2.0.0")

  local({
    renv_scope_restore(project = getwd(), strict = TRUE)
    latest <- renv_restore_strict_latest("ketchup", record, requirements)
    expect_equal(latest$Version, "2.0.0")
    expect_equal(latest$Source, "Cellar")
    expect_equal(
      renv_restore_strict_repository(latest),
      renv_restore_strict_repository(record)
    )
  })

})

# https://github.com/rstudio/renv/issues/2666
test_that("a binary in the cellar is used for a version a repository has as source", {

  skip_on_cran()
  skip_if(identical(.Platform$pkgType, "source"), "binary packages are not used on this platform")
  renv_tests_scope()

  renv_tests_scope_repos_custom(heredoc("
    Package: skeleton
    Version: 1.0.1
  "))

  cellar <- renv_scope_tempfile("renv-cellar-2666-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)
  renv_scope_options(renv.config.cache.enabled = FALSE, pkgType = "both")

  # building a binary installs the package first; have that go to a
  # temporary library
  local({
    renv_scope_wd(cellar)
    library <- renv_scope_tempfile("renv-library-2666-")
    ensure_directory(library)
    srcpath <- renv_tests_path("local/skeleton/skeleton_1.0.1.tar.gz")
    args <- c("CMD", "INSTALL", "--build", "-l", renv_shell_path(library), renv_shell_path(srcpath))
    renv_system_exec(R(), args)
  })

  binary <- list.files(cellar)
  expect_length(binary, 1L)

  desc <- list(Package = "skeleton", Version = "1.0.1", Source = "Repository")
  info <- renv_graph_url_repository(desc)
  expect_equal(info$pkgtype, "binary")
  expect_equal(basename(info$url), binary)

  # a binary named for the version does not stand in for a commit
  pinned <- c(desc, list(RemoteSha = "0123abc"))
  info <- renv_graph_url_repository(pinned)
  expect_equal(info$pkgtype, "source")
  expect_equal(basename(info$url), "skeleton_1.0.1.tar.gz")

  # a request for source packages is for the repository's
  renv_scope_options(pkgType = "source")
  info <- renv_graph_url_repository(desc)
  expect_equal(info$pkgtype, "source")
  expect_equal(basename(info$url), "skeleton_1.0.1.tar.gz")

})
