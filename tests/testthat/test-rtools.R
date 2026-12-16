
test_that("the required Rtools series is inferred from the R version", {

  expect_equal(renv_rtools_required("3.6.3"), "3.5")
  expect_equal(renv_rtools_required("4.0.5"), "4.0")
  expect_equal(renv_rtools_required("4.1.3"), "4.0")
  expect_equal(renv_rtools_required("4.2.1"), "4.2")
  expect_equal(renv_rtools_required("4.5.1"), "4.5")

  # the newest series serves newer releases of R until the next appears
  expect_equal(renv_rtools_required("4.6.0"), "4.5")
  series <- c(renv_rtools_series(), "4.6")
  expect_equal(renv_rtools_required("4.6.0", series), "4.6")
  expect_equal(renv_rtools_required("4.5.1", series), "4.5")

  # a series newer than R is never appropriate, so a list missing the older
  # series falls back to the known ones
  expect_equal(renv_rtools_required("4.1.3", c("4.2", "4.3")), "4.0")
  expect_equal(renv_rtools_required("4.3.2", c("4.4", "4.5")), "4.3")

})

test_that("Rtools installations are discovered and matched to R", {

  # pretend the system drive is a temporary directory, so that the default
  # installation locations can be populated
  drive <- renv_scope_tempfile("renv-drive-")
  ensure_directory(file.path(drive, c("rtools45", "rtools46")))
  renv_scope_envvars(SYSTEMDRIVE = drive)

  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_rtools_registry",
    replacement = function() NULL
  )

  # every series in a default location is found
  specs <- renv_rtools_list()
  specs <- filter(specs, function(spec) startsWith(spec$root, drive))
  expect_setequal(map_chr(specs, `[[`, "version"), c("4.5", "4.6"))

  # ignore any Rtools installations actually present on this machine
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_rtools_list",
    replacement = function() specs
  )

  # the newest compatible series is preferred
  expect_equal(renv_rtools_find(rversion = "4.5.1", arch = "x86_64")$version, "4.5")
  expect_equal(renv_rtools_find(rversion = "4.6.0", arch = "x86_64")$version, "4.6")
  expect_null(renv_rtools_find(rversion = "4.2.1", arch = "x86_64"))

})

test_that("the Rtools for Windows on ARM is discovered and matched to R", {

  # the toolchain for Windows on ARM is installed beside the one for x86_64,
  # in a directory of its own
  drive <- renv_scope_tempfile("renv-drive-")
  x86_64 <- file.path(drive, "rtools45")
  aarch64 <- file.path(drive, "rtools45-aarch64")
  ensure_directory(file.path(x86_64, "x86_64-w64-mingw32.static.posix"))
  ensure_directory(file.path(aarch64, "aarch64-w64-mingw32.static.posix"))

  renv_scope_envvars(SYSTEMDRIVE = drive)

  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_rtools_registry",
    replacement = function() NULL
  )

  specs <- renv_rtools_list()
  specs <- filter(specs, function(spec) startsWith(spec$root, drive))
  expect_setequal(map_chr(specs, `[[`, "root"), c(x86_64, aarch64))
  expect_equal(unique(map_chr(specs, `[[`, "version")), "4.5")

  # ignore any Rtools installations actually present on this machine
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_rtools_list",
    replacement = function() specs
  )

  # each build of R uses only the toolchain made for it
  expect_equal(renv_rtools_find(rversion = "4.5.1", arch = "aarch64")$root, aarch64)
  expect_equal(renv_rtools_find(rversion = "4.5.1", arch = "x86_64")$root, x86_64)

  specs <- filter(specs, function(spec) spec$root == x86_64)
  expect_null(renv_rtools_find(rversion = "4.5.1", arch = "aarch64"))

  # an incomplete installation for Windows on ARM is not taken for an
  # installation for x86_64
  incomplete <- file.path(drive, "rtools44-aarch64")
  ensure_directory(incomplete)
  expect_equal(renv_rtools_arch(incomplete), "aarch64")

})

test_that("Rtools is discovered from the installer's environment variables", {

  # nothing is in the default locations, and the directories chosen say
  # nothing about what was installed into them
  drive <- renv_scope_tempfile("renv-drive-")
  x86_64 <- file.path(drive, "tools", "x86_64")
  aarch64 <- file.path(drive, "tools", "arm")
  ensure_directory(file.path(x86_64, "x86_64-w64-mingw32.static.posix"))
  ensure_directory(file.path(aarch64, "aarch64-w64-mingw32.static.posix"))

  # the variable of an older series can be left behind in a session started
  # before a newer one was installed in its place
  renv_scope_envvars(
    SYSTEMDRIVE           = drive,
    RTOOLS45_HOME         = x86_64,
    RTOOLS46_HOME         = x86_64,
    RTOOLS45_AARCH64_HOME = aarch64
  )

  # the registry describes only the installation made most recently
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_rtools_registry",
    replacement = function() list(root = x86_64, version = "4.6.7000")
  )

  specs <- renv_rtools_list()
  specs <- filter(specs, function(spec) startsWith(spec$root, drive))
  expect_setequal(map_chr(specs, `[[`, "root"), c(x86_64, aarch64))

  # ignore any Rtools installations actually present on this machine
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_rtools_list",
    replacement = function() specs
  )

  # the series comes from the name of the variable
  spec <- renv_rtools_find(rversion = "4.5.1", arch = "aarch64")
  expect_equal(spec$root, aarch64)
  expect_equal(spec$version, "4.5")

  # the registry's version is preferred for the installation it describes
  spec <- renv_rtools_find(rversion = "4.6.0", arch = "x86_64")
  expect_equal(spec$root, x86_64)
  expect_equal(spec$version, "4.6.7000")

})

test_that("the registry gives the version of an Rtools in a directory of another name", {

  drive <- renv_scope_tempfile("renv-drive-")
  root <- file.path(drive, "toolchain")
  ensure_directory(root)

  renv_scope_envvars(SYSTEMDRIVE = drive)

  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_rtools_registry",
    replacement = function() list(root = root, version = "4.5.6768")
  )

  expect_equal(renv_rtools_version(root), "4.5.6768")
  expect_null(renv_rtools_version(file.path(drive, "elsewhere")))

  specs <- renv_rtools_list()
  specs <- filter(specs, function(spec) startsWith(spec$root, drive))
  expect_equal(map_chr(specs, `[[`, "root"), root)
  expect_true(renv_rtools_compatible(specs[[1L]], rversion = "4.5.1"))

})

test_that("an Rtools of unknown version can still be put on the PATH", {

  root <- renv_scope_tempfile("renv-toolchain-")
  ensure_directory(file.path(root, "usr/bin"))

  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_rtools_registry",
    replacement = function() NULL
  )

  expect_null(renv_rtools_version(root))

  # it is set up as the series this version of R needs
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_rtools_required",
    replacement = function(...) "4.0"
  )

  vars <- renv_rtools_envvars(root)
  bin <- normalizePath(file.path(root, "usr/bin"), mustWork = FALSE)
  expect_true(startsWith(vars$PATH, bin))
  expect_equal(vars$BINPREF, "/mingw$(WIN)/bin/")

})

test_that("the Rtools installed on a Windows CI runner is found", {

  skip_on_cran()
  skip_if(!renv_platform_windows())
  skip_if_local()

  spec <- renv_rtools_find()
  expect_false(is.null(spec))
  expect_true(file.exists(file.path(spec$root, "usr/bin/make.exe")))

})

test_that("Rtools compatibility follows the series' supported R versions", {

  spec <- function(version) list(version = version)

  expect_true(renv_rtools_compatible(spec("4.2"), rversion = "4.2.1"))
  expect_false(renv_rtools_compatible(spec("4.2"), rversion = "4.3.0"))
  expect_true(renv_rtools_compatible(spec("4.4"), rversion = "4.4.2"))
  expect_false(renv_rtools_compatible(spec("4.4"), rversion = "4.5.0"))
  expect_true(renv_rtools_compatible(spec("4.5"), rversion = "4.6.0"))
  expect_false(renv_rtools_compatible(spec("4.6"), rversion = "4.5.1"))
  expect_true(renv_rtools_compatible(spec("4.6"), rversion = "4.7.0"))
  expect_false(renv_rtools_compatible(spec(NULL), rversion = "4.5.1"))

})

test_that("the available Rtools series can be read from the CRAN index page", {

  html <- c(
    '<a href="rtools45/rtools.html">RTools 4.5</a>',
    '<a href="rtools44/rtools.html">RTools 4.4</a>',
    '<a href="rtools42/rtools.html">RTools 4.2</a>',
    '<a href="https://cran-archive.r-project.org/bin/windows/Rtools/rtools40.html">RTools 4.0</a>',
    '<a href="https://cran-archive.r-project.org/bin/windows/Rtools/history.html">old versions</a>'
  )

  expect_equal(renv_rtools_series_parse(html), c("4.0", "4.2", "4.4", "4.5"))
  expect_equal(renv_rtools_series_parse(character()), character())

})

test_that("the Rtools installer URL is read from the series page", {

  expect_equal(
    renv_rtools_page_url("4.0"),
    "https://cran-archive.r-project.org/bin/windows/Rtools/rtools40.html"
  )

  expect_equal(
    renv_rtools_page_url("4.5"),
    "https://cran.r-project.org/bin/windows/Rtools/rtools45/rtools.html"
  )

  html <- c(
    '<p><a href="files/rtools45-6768-6492.exe">Rtools45 installer</a></p>',
    '<p><a href="files/rtools45-aarch64-6768-6492.exe">Rtools45 aarch64 installer</a></p>'
  )

  expect_equal(
    renv_rtools_installer_url_parse(html, "4.5", arch = "x86_64"),
    "files/rtools45-6768-6492.exe"
  )

  expect_equal(
    renv_rtools_installer_url_parse(html, "4.5", arch = "aarch64"),
    "files/rtools45-aarch64-6768-6492.exe"
  )

  expect_null(renv_rtools_installer_url_parse(html, "4.5", arch = "i386"))

  # installers for other series are ignored
  expect_null(renv_rtools_installer_url_parse(html, "4.4", arch = "x86_64"))

  html <- c(
    '<a href="rtools40-x86_64.exe">rtools40-x86_64.exe</a>',
    '<a href="rtools40-i686.exe">rtools40-i686.exe</a>'
  )

  expect_equal(
    renv_rtools_installer_url_parse(html, "4.0", arch = "x86_64"),
    "rtools40-x86_64.exe"
  )

  expect_equal(
    renv_rtools_installer_url_parse(html, "4.0", arch = "i386"),
    "rtools40-i686.exe"
  )

})

test_that("the exit status of the Rtools installer is reported", {

  skip_on_cran()
  skip_if(!renv_platform_windows())

  # stands in for an installer which fails: 'where' rejects the installer's
  # arguments, and exits with a non-zero status
  where <- file.path(Sys.getenv("SystemRoot"), "System32", "where.exe")
  skip_if(!file.exists(where))

  status <- renv_equip_windows_rtools_run(where)
  expect_equal(status, 2L)

})
