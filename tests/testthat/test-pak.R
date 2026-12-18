
test_that("renv::install() works in projects using pak", {

  skip_on_cran()  
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope()
  
  # try installing an older version of 'breakfast'
  quietly(install("breakfast@0.1.0"))
  expect_true(renv_package_installed("breakfast"))
  expect_equal(renv_package_version("breakfast"), "0.1.0")

})

test_that("install() installs the packages a project uses with pak", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope(c("bread", "oatmeal"))

  quietly(install())
  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_installed("oatmeal"))

})

test_that("install() leaves installed packages as they are with pak", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope("breakfast")

  # a newer version of 'breakfast' is available, but install() only
  # installs what is missing; update() is what updates packages
  quietly(install("breakfast@0.1.0"))
  quietly(install())
  expect_equal(renv_package_version("breakfast"), "0.1.0")

})

test_that("install(exclude = ...) leaves out packages a project uses with pak", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope(c("bread", "oatmeal"))

  quietly(install(exclude = "oatmeal"))
  expect_true(renv_package_installed("bread"))
  expect_false(renv_package_installed("oatmeal"))

})

test_that("install() without packages asks pak for what the project needs", {

  skip_if_not_installed("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope("oatmeal")

  called <- list()
  local_mocked_bindings(renv_pak_init = function(...) invisible(NULL))
  local_mocked_bindings(
    .package = "pak",
    local_install_dev_deps = function(upgrade, ...) {
      called <<- list(fn = "local_install_dev_deps", upgrade = upgrade)
      invisible(NULL)
    },
    pkg_install = function(pkg, upgrade, ...) {
      called <<- list(fn = "pkg_install", pkg = pkg, upgrade = upgrade)
      invisible(data.frame(package = character()))
    }
  )

  # the packages the project uses are requested as they are: not
  # reinstalled, and not upgraded
  quietly(install())
  expect_equal(called$fn, "pkg_install")
  expect_equal(unname(called$pkg), "oatmeal")
  expect_false(called$upgrade)

  # a package named in the Remotes field of the project's DESCRIPTION file
  # is requested from there, whether the project uses it in that file
  # ('bread') or elsewhere ('oatmeal')
  writeLines(
    c("Imports: bread", "Remotes: bread@0.1.0, oatmeal@1.0.0"),
    con = file.path(project, "DESCRIPTION")
  )
  quietly(install())
  expect_setequal(called$pkg, c("oatmeal@1.0.0", "bread@0.1.0"))

  # an excluded package is left out
  quietly(install(exclude = "bread"))
  expect_equal(unname(called$pkg), "oatmeal@1.0.0")

  # pak reads the DESCRIPTION file of a package project itself, and is
  # asked not to upgrade the dependencies which are installed (#2579)
  writeLines(
    c("Type: Package", "Package: example", "Imports: bread"),
    con = file.path(project, "DESCRIPTION")
  )
  quietly(install())
  expect_equal(called$fn, "local_install_dev_deps")
  expect_false(called$upgrade)

  # unless some of its dependencies are to be left out
  quietly(install(exclude = "oatmeal"))
  expect_equal(called$fn, "pkg_install")
  expect_equal(unname(called$pkg), "bread")

})

test_that("install() with pak keeps a package project's installed dependencies (#2579)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope()

  quietly(install("bread@0.1.0"))
  expect_equal(renv_package_version("bread"), "0.1.0")

  writeLines(
    c("Type: Package", "Package: example", "Version: 0.1.0", "Imports: bread, oatmeal"),
    con = file.path(project, "DESCRIPTION")
  )

  # the missing dependency is installed, the installed one is left alone,
  # and pak's result is not printed
  result <- withVisible(quietly(install()))
  expect_false(result$visible)
  expect_true(renv_package_installed("oatmeal"))
  expect_equal(renv_package_version("bread"), "0.1.0")

  # update() is what upgrades the installed dependencies
  quietly(update())
  expect_equal(renv_package_version("bread"), "1.0.0")

})

test_that("install(include = ...) installs requested packages with pak (#2281)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope()

  # install(include = ...) with no positional packages should install the
  # named packages rather than fall through to renv_pak_update().
  quietly(install(include = "breakfast"))
  expect_true(renv_package_installed("breakfast"))

})

test_that("install(include = ...) filters positional packages with pak (#2281)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope()

  # 'bread' and 'oatmeal' are leaf packages with no shared dependencies;
  # include should filter the positional list down to just 'bread', matching
  # the behavior of the non-pak install path
  quietly(install(c("bread", "oatmeal"), include = "bread"))
  expect_true(renv_package_installed("bread"))
  expect_false(renv_package_installed("oatmeal"))

})

test_that("install(exclude = ...) filters positional packages with pak (#2281)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope()

  # exclude should drop the named packages from the positional list,
  # matching the behavior of the non-pak install path
  quietly(install(c("bread", "oatmeal"), exclude = "oatmeal"))
  expect_true(renv_package_installed("bread"))
  expect_false(renv_package_installed("oatmeal"))

})

test_that("install() with an explicit scope filtered to empty is a no-op with pak (#2281)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(
    renv.config.pak.enabled = TRUE,
    renv.verbose = TRUE
  )
  project <- renv_tests_scope()

  # when the caller provides an explicit scope and filtering empties it,
  # we should report "no packages" and return — not fall through to the
  # project-wide pak update path
  output <- capture.output(install("bread", exclude = "bread"))
  expect_match(paste(output, collapse = "\n"), "no packages to install", fixed = TRUE)
  expect_false(renv_package_installed("bread"))

})

test_that("install() forces reinstall of explicit requests, not deps (#2329)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope("bread")

  args <- NULL
  local_mocked_bindings(renv_pak_init = function(...) invisible(NULL))
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, upgrade, ...) {
      args <<- list(pkg = pkg, upgrade = upgrade)
      invisible(data.frame(package = character()))
    }
  )

  quietly(install("bread"))

  # the explicitly-requested package is forced to (re)install, so it is
  # installed even when already current; upgrade = FALSE leaves pak's
  # transitively-resolved dependencies (e.g. recommended packages) alone
  expect_equal(unname(args$pkg), "bread?reinstall")
  expect_false(args$upgrade)

})

test_that("install() appends reinstall to specs that already carry a query", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope("bread")

  args <- NULL
  local_mocked_bindings(renv_pak_init = function(...) invisible(NULL))
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) {
      args <<- pkg
      invisible(data.frame(package = character()))
    }
  )

  # a spec that already has a '?query' must extend it with '&', not a second
  # '?', so pkgdepends parses both parameters
  quietly(install("bread?nocache"))
  expect_equal(unname(args), "bread?nocache&reinstall")

})

test_that("use() preserves the requested remote with pak (#2341)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope()

  args <- NULL
  local_mocked_bindings(renv_pak_init = function(...) invisible(NULL))
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) {
      args <<- pkg
      invisible(data.frame(package = character()))
    }
  )

  # use() resolves its arguments into records before delegating to install();
  # the requested version has to survive that round-trip
  library <- renv_scope_tempfile("renv-library-")
  quietly(use("bread@0.1.0", library = library, sandbox = FALSE, attach = FALSE))

  expect_equal(unname(args), "bread@0.1.0?reinstall")

})

test_that("install() filters records by package name with pak (#2341)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope()

  args <- NULL
  local_mocked_bindings(renv_pak_init = function(...) invisible(NULL))
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) {
      args <<- pkg
      invisible(data.frame(package = character()))
    }
  )

  # when records are supplied (as rebuild() and repair() do), include / exclude
  # still match on the package name rather than the generated remote spec
  records <- list(
    bread   = list(Package = "bread",   Version = "0.1.0", Source = "Repository"),
    oatmeal = list(Package = "oatmeal", Version = "1.0.0", Source = "Repository")
  )

  quietly(install(records, exclude = "oatmeal"))
  expect_equal(unname(args), "bread@0.1.0?reinstall")

})

test_that("install() translates renv's gitlab remote syntax for pak (#2180)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope()

  args <- NULL
  local_mocked_bindings(renv_pak_init = function(...) invisible(NULL))
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) {
      args <<- pkg
      invisible(data.frame(package = character()))
    }
  )

  # pak (pkgdepends) doesn't understand 'gitlab@host::', and expects
  # sub-directories to be separated with '/-/'
  quietly(install("gitlab@gitlab.example.de::bioinf/rlib/testpackage"))
  expect_equal(unname(args), "gitlab::https://gitlab.example.de/bioinf/rlib/testpackage?reinstall")

  quietly(install("gitlab::group/repo:subdir@main"))
  expect_equal(unname(args), "gitlab::https://gitlab.com/group/repo/-/subdir@main?reinstall")

})

test_that("install() only rewrites the ':' before a sub-directory for pak (#2638)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope()

  args <- NULL
  local_mocked_bindings(renv_pak_init = function(...) invisible(NULL))
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) {
      args <<- pkg
      invisible(data.frame(package = character()))
    }
  )

  # pak separates a repository from a sub-directory with '/' (#2011)
  specs <- c(
    "user/repo:subdir",
    "user/repo:path/to/subdir@main",
    "pkg=github::user/repo:subdir#12"
  )

  quietly(install(specs))

  expected <- c(
    "user/repo/subdir?reinstall",
    "user/repo/path/to/subdir@main?reinstall",
    "pkg=github::user/repo/subdir#12?reinstall"
  )

  expect_equal(unname(args), expected)

  # 'include' and 'exclude' name a package by the spec as it was requested
  quietly(install(include = "user/repo:subdir"))
  expect_equal(unname(args), "user/repo/subdir?reinstall")

  quietly(install(specs, exclude = "user/repo:subdir"))
  expect_equal(unname(args), expected[-1L])

  # any other ':' is part of the spec
  specs <- c(
    "url::https://example.org:8443/src/contrib/pkg_1.0.tar.gz",
    "url::https://user:token@example.org/pkg_1.0.tar.gz",
    "git::https://git.example.org:8443/user/repo.git",
    "local::C:\\Users\\me\\pkg_1.0.tar.gz",
    "./path/to/pkg:1.0"
  )

  quietly(install(specs))
  expect_equal(unname(args), paste0(specs, "?reinstall"))

  # as it is in the specs renv formats from records
  records <- list(

    bread = list(
      Package    = "bread",
      Version    = "1.0.0",
      Source     = "URL",
      RemoteType = "url",
      RemoteUrl  = "http://localhost:8080/src/contrib/bread_1.0.0.tar.gz"
    ),

    toast = list(
      Package    = "toast",
      Version    = "1.0.0",
      Source     = "Git",
      RemoteType = "git",
      RemoteUrl  = "https://git.example.org:8443/user/toast.git",
      RemoteRef  = "main"
    ),

    oatmeal = list(
      Package        = "oatmeal",
      Version        = "1.0.0",
      Source         = "GitLab",
      RemoteType     = "gitlab",
      RemoteHost     = "gitlab.example.org:8443",
      RemoteUsername = "group",
      RemoteRepo     = "oatmeal",
      RemoteRef      = "main"
    )

  )

  quietly(install(records))

  expected <- c(
    "bread=url::http://localhost:8080/src/contrib/bread_1.0.0.tar.gz?reinstall",
    "toast=git::https://git.example.org:8443/user/toast.git@main?reinstall",
    "gitlab::https://gitlab.example.org:8443/group/oatmeal@main?reinstall"
  )

  expect_equal(unname(args), expected)

})

test_that("restore() translates gitlab remotes for pak (#2180)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope()

  args <- NULL
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) {
      args <<- pkg
      invisible(data.frame(package = character()))
    }
  )

  lockfile <- list(
    Packages = list(
      testpackage = list(
        Package        = "testpackage",
        Version        = "0.1.0",
        Source         = "GitLab",
        RemoteType     = "gitlab",
        RemoteHost     = "gitlab.example.de",
        RemoteUsername = "bioinf",
        RemoteRepo     = "rlib/testpackage",
        RemoteSubdir   = "",
        RemoteRef      = "main",
        RemoteSha      = "babda05db8146b37a552c77651e2cd084a05ce98"
      )
    )
  )

  renv_pak_restore(lockfile)

  expected <- "testpackage=gitlab::https://gitlab.example.de/bioinf/rlib/testpackage@babda05db8146b37a552c77651e2cd084a05ce98"
  expect_equal(unname(args), expected)

})

test_that("restore() describes a package pak installed as the lockfile does (#2566)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_scope_options(renv.config.cache.enabled = FALSE)
  renv_tests_scope()

  # as recorded after pak::pkg_install("kevinushey/skeleton")
  record <- list(
    Package        = "skeleton",
    Version        = "1.0.1",
    Source         = "GitHub",
    RemoteType     = "github",
    RemoteHost     = "api.github.com",
    RemoteUsername = "kevinushey",
    RemoteRepo     = "skeleton",
    RemotePkgRef   = "kevinushey/skeleton",
    RemoteSha      = "62dd94955465c543469ec168b52e08d9e19124b2"
  )

  # pak describes what it installs by the remote it was given
  path <- file.path(renv_libpaths_active(), "skeleton")
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) {

      installed <- record
      installed$Source <- NULL
      installed$RemotePkgRef <- unname(pkg)
      installed$RemoteRef <- record$RemoteSha

      ensure_directory(path)
      renv_dcf_write(installed, file = file.path(path, "DESCRIPTION"))
      invisible(data.frame(package = "skeleton", type = "github"))

    }
  )

  renv_pak_restore(list(Packages = list(skeleton = record)))

  installed <- renv_snapshot_description(path = path)
  expect_equal(installed$RemoteSha, record$RemoteSha)
  expect_equal(installed$RemotePkgRef, record$RemotePkgRef)
  expect_null(renv_lockfile_diff_record(installed, record))

  # the same goes for a package asked for by its record, as repair() does
  local_mocked_bindings(renv_pak_init = function(...) invisible(NULL))
  quietly(install(list(record)))

  installed <- renv_snapshot_description(path = path)
  expect_null(renv_lockfile_diff_record(installed, record))

})

test_that("restore() installs a package from the cellar with pak (#2635)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope()

  # 'skeleton' is not in the test repositories
  cellar <- renv_scope_tempfile("renv-cellar-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)
  file.copy(renv_tests_path("local/skeleton/skeleton_1.0.0.tar.gz"), cellar)

  # other tests install this version of 'skeleton'
  cache <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cache)

  record <- list(Package = "skeleton", Version = "1.0.0", Source = "Cellar")
  lockfile <- renv_lockfile_init(project = project)
  lockfile$Packages <- list(
    skeleton = record,
    bread    = list(Package = "bread", Version = "1.0.0", Source = "Repository")
  )

  quietly(restore(lockfile = lockfile))
  expect_equal(renv_package_version("skeleton"), "1.0.0")
  expect_equal(renv_package_version("bread"), "1.0.0")

  # pak describes the package by the path of its archive, which the lockfile
  # doesn't record
  path <- file.path(renv_libpaths_active(), "skeleton")
  installed <- renv_snapshot_description(path = path)
  expect_null(renv_lockfile_diff_record(installed, record))

  # as when renv installs it, the package is then restored from the cache
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(...) stop("pak was asked to install a package")
  )

  remove("skeleton")
  quietly(restore(lockfile = lockfile))
  expect_equal(renv_package_version("skeleton"), "1.0.0")

})

test_that("restore() keeps the remote fields of a package from the cellar with pak (#2635)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_scope_options(renv.config.cache.enabled = FALSE)
  renv_tests_scope()

  cellar <- renv_scope_tempfile("renv-cellar-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)
  file.copy(renv_tests_path("local/skeleton/skeleton_1.0.0.tar.gz"), cellar)

  # as recorded for a package renv installed from the cellar, when the
  # package's DESCRIPTION file has a 'Remotes' field
  record <- list(
    Package    = "skeleton",
    Version    = "1.0.0",
    Source     = "Cellar",
    RemoteType = "cellar",
    Remotes    = "kevinushey/renv"
  )

  # pak describes what it installs by the remote it was given
  path <- file.path(renv_libpaths_active(), "skeleton")
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) {

      installed <- record
      installed$Source <- NULL
      installed$RemoteType <- "local"
      installed$RemotePkgRef <- unname(pkg)

      ensure_directory(path)
      renv_dcf_write(installed, file = file.path(path, "DESCRIPTION"))
      invisible(data.frame(package = "skeleton", type = "local"))

    }
  )

  renv_pak_restore(list(Packages = list(skeleton = record)))

  installed <- renv_snapshot_description(path = path)
  expect_null(renv_lockfile_diff_record(installed, record))
  expect_equal(installed$RemoteType, "cellar")
  expect_equal(installed$Remotes, record$Remotes)
  expect_null(installed$RemotePkgRef)

})

test_that("restore() with pak ignores packages which aren't in the lockfile (#2635)", {

  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_scope_options(renv.config.cache.enabled = FALSE)
  project <- renv_tests_scope()

  args <- NULL
  local_mocked_bindings(renv_pak_init = function(...) invisible(NULL))
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) {
      args <<- pkg
      invisible(data.frame(package = character()))
    }
  )

  lockfile <- renv_lockfile_init(project = project)
  lockfile$Packages <- list(
    bread = list(Package = "bread", Version = "1.0.0", Source = "Repository")
  )

  quietly(restore(lockfile = lockfile, packages = c("bread", "braed")))
  expect_equal(unname(args), "bread@1.0.0")

  args <- NULL
  quietly(restore(lockfile = lockfile, packages = "braed"))
  expect_null(args)

})

test_that("install() does not upgrade transitively-pulled recommended packages (#2329)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope()

  # 'toast' depends on 'bread'; installing 'toast' must not upgrade an
  # already-installed, dependency-satisfying 'bread'.
  quietly(install("bread@0.1.0"))
  expect_equal(renv_package_version("bread"), "0.1.0")

  quietly(install("toast"))
  expect_true(renv_package_installed("toast"))
  expect_equal(renv_package_version("bread"), "0.1.0")

})

test_that("renv::update() works in projects using pak", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope()

  # try installing an older version of 'breakfast'
  quietly(install("breakfast@0.1.0"))
  expect_true(renv_package_installed("breakfast"))
  expect_equal(renv_package_version("breakfast"), "0.1.0")

  # try using 'update()' to update all installed packages
  quietly(update())
  expect_true(renv_package_installed("breakfast"))
  expect_equal(renv_package_version("breakfast"), "1.0.0")

  # the updated package is cached (#1846)
  cache <- renv_cache_list(packages = "breakfast")
  expect_true("1.0.0" %in% renv_cache_path_components(cache)$Version)

})

# https://github.com/rstudio/renv/issues/1692
test_that("update() with pak ignores a DESCRIPTION without a Package field (#1692)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope()
  quietly(install("bread"))

  called <- character()
  local_mocked_bindings(renv_pak_init = function(...) invisible(NULL))
  local_mocked_bindings(
    .package = "pak",
    local_install_dev_deps = function(...) {
      called <<- c(called, "local_install_dev_deps")
      invisible(NULL)
    },
    pkg_install = function(...) {
      called <<- c(called, "pkg_install")
      invisible(NULL)
    }
  )

  # explicit dependencies: pak can't treat the project as a package without
  # a 'Package' field, so the installed packages are updated instead
  writeLines("Imports: bread", con = file.path(project, "DESCRIPTION"))
  quietly(update())
  expect_equal(called, "pkg_install")

  # with a 'Package' field, pak can install the development dependencies
  called <- character()
  writeLines(c("Package: example", "Imports: bread"), con = file.path(project, "DESCRIPTION"))
  quietly(update())
  expect_equal(called, "local_install_dev_deps")

})

test_that("update(exclude = ...) leaves excluded packages as they are with pak (#2595)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  project <- renv_tests_scope()

  # 'toast' depends on 'bread'
  quietly(install(c("bread@0.1.0", "oatmeal@0.1.0", "toast@0.1.0")))
  renv_scope_options(renv.config.pak.enabled = TRUE)

  # excluding the only package asked for leaves nothing to update
  quietly(update("oatmeal", exclude = "oatmeal"))
  expect_equal(renv_package_version("oatmeal"), "0.1.0")
  expect_equal(renv_package_version("toast"), "0.1.0")

  # an excluded package is not updated on behalf of a package that uses it
  quietly(update(exclude = c("bread", "oatmeal")))
  expect_equal(renv_package_version("toast"), "1.0.0")
  expect_equal(renv_package_version("bread"), "0.1.0")
  expect_equal(renv_package_version("oatmeal"), "0.1.0")

  quietly(update())
  expect_equal(renv_package_version("bread"), "1.0.0")
  expect_equal(renv_package_version("oatmeal"), "1.0.0")

})

test_that("update(exclude = ...) updates the installed packages of a package project with pak (#2595)", {

  skip_if_not_installed("pak")
  project <- renv_tests_scope()
  quietly(install(c("bread", "oatmeal")))
  renv_scope_options(renv.config.pak.enabled = TRUE)

  called <- list()
  local_mocked_bindings(renv_pak_init = function(...) invisible(NULL))
  local_mocked_bindings(
    .package = "pak",
    local_install_dev_deps = function(...) {
      called <<- list(fn = "local_install_dev_deps")
      invisible(NULL)
    },
    pkg_install = function(pkg, ...) {
      called <<- list(fn = "pkg_install", pkg = pkg)
      invisible(NULL)
    }
  )

  # pak can't be asked to leave out some of a package's dependencies
  desc <- c("Package: example", "Imports: bread, oatmeal")
  writeLines(desc, con = file.path(project, "DESCRIPTION"))
  quietly(update(exclude = "oatmeal"))
  expect_equal(called$fn, "pkg_install")
  expect_equal(unname(called$pkg), "bread")

})

test_that("update() with pak leaves packages from the cellar as they are (#2635)", {

  skip_on_cran()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  project <- renv_tests_scope()

  cellar <- renv_scope_tempfile("renv-cellar-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)
  file.copy(renv_tests_path("local/skeleton/skeleton_1.0.0.tar.gz"), cellar)

  quietly(install(c("bread@0.1.0", "skeleton@1.0.0")))
  renv_scope_options(renv.config.pak.enabled = TRUE)

  args <- NULL
  local_mocked_bindings(renv_pak_init = function(...) invisible(NULL))
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) {
      args <<- pkg
      invisible(NULL)
    }
  )

  # pak has no remote to update such a package from
  quietly(update())
  expect_equal(unname(args), "bread")

  # nor a package whose source isn't known
  unlink(file.path(cellar, "skeleton_1.0.0.tar.gz"))
  record <- renv_snapshot_description(package = "skeleton")
  expect_equal(record$Source, "unknown")

  args <- NULL
  quietly(update())
  expect_equal(unname(args), "bread")

})

test_that("update(check = TRUE) reports updates without installing them with pak (#2586)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope()

  quietly(install("breakfast@0.1.0"))
  expect_equal(renv_package_version("breakfast"), "0.1.0")

  updates <- quietly(update(check = TRUE))
  expect_s3_class(updates, "renv_updates")
  expect_equal(updates$new$breakfast$Version, "1.0.0")
  expect_equal(renv_package_version("breakfast"), "0.1.0")

})

test_that("install(lock = TRUE) updates the lockfile with pak (#2586)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope()
  init()

  # 'breakfast' depends on 'oatmeal' and 'toast', and 'toast' on 'bread'
  quietly(install("breakfast@0.1.0", lock = TRUE))
  actual <- renv_lockfile_records(renv_lockfile_load(project = project))

  # the lockfile describes those packages as a snapshot would
  writeLines("library(breakfast)", con = "dependencies.R")
  expected <- renv_lockfile_records(snapshot(lockfile = NULL))

  packages <- c("bread", "breakfast", "oatmeal", "toast")
  expect_equal(actual$breakfast$Version, "0.1.0")
  expect_mapequal(actual[packages], expected[packages])

})

test_that("update(lock = TRUE) updates the lockfile with pak (#2586)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope()
  init()

  quietly(install("breakfast@0.1.0", lock = TRUE))
  quietly(update(lock = TRUE))
  expect_equal(renv_package_version("breakfast"), "1.0.0")

  records <- renv_lockfile_records(renv_lockfile_load(project = project))
  expect_equal(records$breakfast$Version, "1.0.0")

})

# https://github.com/rstudio/renv/issues/2282
test_that("renv::init() routes through pak when pak.enabled = TRUE", {

  renv_tests_scope("bread")
  renv_scope_options(renv.config.pak.enabled = TRUE)

  pak_install_packages <- NULL
  local_mocked_bindings(
    renv_pak_init = function(...) invisible(NULL),
    renv_pak_install = function(packages, ...) {
      pak_install_packages <<- packages
      invisible(NULL)
    }
  )

  quietly(init())

  expect_true("bread" %in% pak_install_packages)

})

test_that("hydrate() preserves its return contract when pak handles install", {

  renv_tests_scope("bread")
  renv_scope_options(renv.config.pak.enabled = TRUE)

  local_mocked_bindings(
    renv_pak_init = function(...) invisible(NULL),
    # simulate a pak install: return a data.frame, as pak::pkg_install() does
    renv_pak_install = function(...) data.frame(package = "bread")
  )

  result <- quietly(hydrate(prompt = FALSE, report = FALSE))

  # 'missing' should be NULL on success, not the raw pak install result
  expect_null(result$missing)

})

test_that("hydrate() propagates pak install errors", {

  renv_tests_scope("bread")
  renv_scope_options(renv.config.pak.enabled = TRUE)

  local_mocked_bindings(
    renv_pak_init = function(...) invisible(NULL),
    renv_pak_install = function(...) stop("pak failed")
  )

  expect_error(quietly(hydrate(prompt = FALSE, report = FALSE)), "pak failed")

})

test_that("restore(clean = TRUE) removes unused packages with pak enabled", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope("oatmeal")
  init()

  renv_scope_options(renv.config.auto.snapshot = FALSE)
  install("bread")
  expect_true(renv_package_installed("bread"))

  quietly(restore(clean = TRUE))
  expect_false(renv_package_installed("bread"))
  expect_true(renv_package_installed("oatmeal"))

})

test_that("restore(library = <lib>, clean = TRUE) removes packages from that library with pak enabled", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  renv_tests_scope("egg")
  init()

  renv_scope_options(renv.config.auto.snapshot = FALSE)
  install("phone")

  other <- renv_scope_tempfile("renv-library-")
  ensure_directory(other)
  install(c("egg", "phone"), library = other)

  renv_scope_options(renv.config.pak.enabled = TRUE)
  quietly(restore(library = other, clean = TRUE))
  expect_false(renv_package_installed("phone", lib.loc = other))
  expect_true(renv_package_installed("egg", lib.loc = other))
  expect_true(renv_package_installed("phone", lib.loc = renv_paths_library()))

})

test_that("restore(clean = TRUE) aborts when prompt is declined on pak path", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope("oatmeal")
  init()

  renv_scope_options(renv.config.auto.snapshot = FALSE)
  install("bread")
  expect_true(renv_package_installed("bread"))

  local_mocked_bindings(proceed = function(...) FALSE)
  expect_error(quietly(restore(clean = TRUE, prompt = TRUE)))
  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_installed("oatmeal"))

})

test_that("restore(clean = TRUE) honors `exclude` on pak path", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope("oatmeal")
  init()

  renv_scope_options(renv.config.auto.snapshot = FALSE)
  install("bread")
  expect_true(renv_package_installed("bread"))

  quietly(restore(clean = TRUE, exclude = "bread"))
  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_installed("oatmeal"))

})

test_that("restore(clean = TRUE) honors `packages` on pak path", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope("oatmeal")
  init()

  renv_scope_options(renv.config.auto.snapshot = FALSE)
  install("bread")
  expect_true(renv_package_installed("bread"))

  # cleanup is scoped to the named packages; bread is unused but not named,
  # so it should survive.
  quietly(restore(clean = TRUE, packages = "oatmeal"))
  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_installed("oatmeal"))

})

test_that("renv_pak_record() returns the version of pak recorded in the lockfile", {

  lockfile <- list(
    Packages = list(
      pak = list(
        Package    = "pak",
        Version    = "99.99.99",
        Source     = "Repository",
        Repository = "CRAN"
      )
    )
  )

  record <- renv_pak_record(lockfile)
  expect_equal(record$Version, "99.99.99")

})

test_that("renv_pak_record() ignores records for incompatible versions of pak", {

  # too old for renv's pak integration
  lockfile <- list(Packages = list(pak = list(Package = "pak", Version = "0.1.0")))
  expect_null(quietly(renv_pak_record(lockfile)))

  # no record at all
  lockfile <- list(Packages = list())
  expect_null(renv_pak_record(lockfile))

  # record with a missing or invalid version
  lockfile <- list(Packages = list(pak = list(Package = "pak")))
  expect_null(renv_pak_record(lockfile))

})

test_that("renv_pak_record() reads the project lockfile when none is provided", {

  project <- renv_tests_scope()

  # no lockfile on disk
  expect_null(renv_pak_record(project = project))

  lockfile <- list(
    Packages = list(
      pak = list(
        Package    = "pak",
        Version    = "99.99.99",
        Source     = "Repository",
        Repository = "CRAN"
      )
    )
  )
  quietly(renv_lockfile_write(lockfile, file = file.path(project, "renv.lock")))

  record <- renv_pak_record(project = project)
  expect_equal(record$Version, "99.99.99")

})

test_that("renv_pak_init() installs the version of pak recorded in the lockfile (#2169)", {

  args <- NULL
  local_mocked_bindings(
    install               = function(packages, ...) { args <<- packages; invisible(NULL) },
    renv_namespace_load   = function(...) invisible(NULL),
    renv_namespace_unload = function(...) invisible(NULL)
  )

  record <- list(
    Package    = "pak",
    Version    = "99.99.99",
    Source     = "Repository",
    Repository = "CRAN"
  )

  lockfile <- list(Packages = list(pak = record))
  renv_pak_init(lockfile = lockfile)

  expect_equal(args, list(pak = record))

})

test_that("renv_pak_init() skips installation when the recorded version of pak is installed", {

  skip_if_not_installed("pak", as.character(the$pak_minver))

  local_mocked_bindings(
    install            = function(...) stop("unexpected call to install()"),
    renv_pak_init_impl = function(...) stop("unexpected call to renv_pak_init_impl()")
  )

  record <- renv_snapshot_description(package = "pak")
  lockfile <- list(Packages = list(pak = record))

  expect_no_error(renv_pak_init(lockfile = lockfile))

})

test_that("renv_pak_init() falls back to the latest pak if the recorded version cannot be installed", {

  fallback <- FALSE
  local_mocked_bindings(
    install               = function(...) stop("simulated installation failure"),
    renv_pak_available    = function(...) FALSE,
    renv_pak_stream       = function() "stable",
    renv_pak_init_impl    = function(...) fallback <<- TRUE,
    renv_namespace_load   = function(...) invisible(NULL),
    renv_namespace_unload = function(...) invisible(NULL)
  )

  lockfile <- list(Packages = list(pak = list(Package = "pak", Version = "99.99.99")))
  quietly(renv_pak_init(lockfile = lockfile))

  expect_true(fallback)

})

test_that("renv_pak_init() keeps the installed pak if the recorded version cannot be installed", {

  local_mocked_bindings(
    install               = function(...) stop("simulated installation failure"),
    renv_pak_available    = function() TRUE,
    renv_pak_init_impl    = function(...) stop("unexpected call to renv_pak_init_impl()"),
    renv_namespace_load   = function(...) invisible(NULL),
    renv_namespace_unload = function(...) invisible(NULL)
  )

  lockfile <- list(Packages = list(pak = list(Package = "pak", Version = "99.99.99")))
  expect_no_error(quietly(renv_pak_init(lockfile = lockfile)))

})

test_that("renv_pak_init() only replaces an installed pak when given a lockfile", {

  project <- renv_tests_scope()

  lockfile <- list(
    Packages = list(
      pak = list(
        Package    = "pak",
        Version    = "99.99.99",
        Source     = "Repository",
        Repository = "CRAN"
      )
    )
  )
  quietly(renv_lockfile_write(lockfile, file = file.path(project, "renv.lock")))

  available <- TRUE
  args <- NULL
  local_mocked_bindings(
    install               = function(packages, ...) { args <<- list(packages = packages, ...); invisible(NULL) },
    renv_pak_available    = function() available,
    renv_namespace_load   = function(...) invisible(NULL),
    renv_namespace_unload = function(...) invisible(NULL)
  )

  # without a lockfile to restore, an installed pak is left alone, even if
  # the project lockfile records some other version ...
  renv_pak_init(project = project)
  expect_null(args)

  # ... but the recorded version is used if pak needs to be installed
  available <- FALSE
  renv_pak_init(project = project)
  expect_equal(args$packages$pak$Version, "99.99.99")

  # the operation which needs pak prompts for itself
  expect_false(args$prompt)

  # pak is installed for the project being operated on, which needn't be
  # the active project
  expect_equal(args$project, project)

  args <- NULL
  renv_pak_init(lockfile = lockfile, project = project)
  expect_equal(args$project, project)

})

test_that("restore() installs the version of pak recorded in the lockfile (#2169)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")
  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope("bread")
  init()

  # record a (fake) version of pak in the lockfile
  path <- file.path(project, "renv.lock")
  lockfile <- renv_lockfile_read(path)
  lockfile$Packages$pak <- list(
    Package    = "pak",
    Version    = "99.99.99",
    Source     = "Repository",
    Repository = "CRAN"
  )
  quietly(renv_lockfile_write(lockfile, file = path))

  # capture the record renv uses when bootstrapping pak; leave the
  # currently-loaded version of pak in place for the restore itself
  args <- NULL
  local_mocked_bindings(
    install               = function(packages, ...) { args <<- packages; invisible(NULL) },
    renv_namespace_unload = function(...) invisible(NULL)
  )

  quietly(restore())

  expect_equal(args$pak$Package, "pak")
  expect_equal(args$pak$Version, "99.99.99")

})

test_that("pak from r-lib's repositories is recorded with its stream's URL (#2576)", {

  # a repository in use named 'r-lib' would be recorded by that name
  renv_tests_scope_repos()

  # as renv describes the pak it installs on macOS arm64
  contents <- heredoc("
    Package: pak
    Version: 0.11.2
    RemoteType: standard
    RemotePkgRef: pak
    RemoteRef: pak
    RemoteRepos: https://r-lib.github.io/p/pak/stable/mac.binary.sonoma-arm64/darwin23/aarch64
    RemoteReposName: r-lib
    RemotePkgPlatform: aarch64-apple-darwin23
    RemoteSha: 0.11.2
  ")

  descfile <- renv_scope_tempfile("renv-description-")
  writeLines(contents, con = descfile)
  record <- renv_snapshot_description(descfile)

  expect_equal(record$Source, "Repository")
  expect_equal(record$Repository, "https://r-lib.github.io/p/pak/stable")

})

test_that("a record for pak from r-lib names the repository for this platform (#2576)", {

  skip_if(
    renv_platform_macos() && identical(.Platform$pkgType, "source"),
    "r-lib has no builds of pak for this platform"
  )

  # a lockfile written by an older version of renv names the repository for
  # the platform it was written on
  other <- if (renv_platform_windows())
    "source/linux-gnu/x86_64"
  else
    "win.binary/mingw32/x86_64"

  recorded <- list(
    stable = "https://r-lib.github.io/p/pak/stable",
    devel  = "https://r-lib.github.io/p/pak/devel",
    older  = paste("https://r-lib.github.io/p/pak/stable", other, sep = "/"),
    other  = "https://example.org/p/pak/stable",
    named  = "CRAN",
    none   = NULL
  )

  platform <- paste(.Platform$pkgType, R.version$os, R.version$arch, sep = "/")
  expected <- list(
    stable = paste("https://r-lib.github.io/p/pak/stable", platform, sep = "/"),
    devel  = paste("https://r-lib.github.io/p/pak/devel", platform, sep = "/"),
    older  = paste("https://r-lib.github.io/p/pak/stable", platform, sep = "/"),
    other  = "https://example.org/p/pak/stable",
    named  = "CRAN",
    none   = NULL
  )

  actual <- lapply(recorded, function(repository) {
    record <- list(Package = "pak", Version = "0.11.2", Source = "Repository")
    record[["Repository"]] <- repository
    renv_pak_record_repository(record)[["Repository"]]
  })

  expect_equal(actual, expected)

})

test_that("pak comes from the repositories in use where r-lib has no repository (#2576)", {

  # as with R built from source on macOS
  local_mocked_bindings(renv_pak_repos_platform = function(url) NULL)
  renv_scope_options(repos = c(CRAN = "https://cloud.r-project.org"))

  # renv doesn't look for a stream of pak there
  repos <- renv_pak_repos(stop("unexpected search for a stream of pak"))
  expect_equal(repos, c(CRAN = "https://cloud.r-project.org"))

  # and a record for pak from r-lib names no repository
  record <- list(
    Package    = "pak",
    Version    = "0.11.2",
    Source     = "Repository",
    Repository = "https://r-lib.github.io/p/pak/stable"
  )

  expected <- list(Package = "pak", Version = "0.11.2", Source = "Repository")
  expect_equal(renv_pak_record_repository(record), expected)

})

# stand-ins for r-lib's repositories of pak in one stream: the repository at
# the stream's own URL (where r-lib has pak for Linux x86_64), the one for
# another platform, and the one for this platform. the title of each pak
# names the repository it came from. returns the URL which stands in for
# 'https://r-lib.github.io/p/pak'
renv_tests_pak_repos <- function(scope = parent.frame()) {

  root <- renv_scope_tempfile("renv-pak-repos-", scope = scope)
  platform <- file.path(.Platform$pkgType, R.version$os, R.version$arch)

  repos <- c(
    stream   = "stable",
    other    = "stable/other/os/arch",
    platform = file.path("stable", platform)
  )

  sources <- renv_scope_tempfile("renv-pak-sources-")
  ensure_directory(file.path(sources, "pak"))
  renv_scope_wd(sources)

  for (name in names(repos)) {

    contrib <- file.path(root, repos[[name]], "src/contrib")
    ensure_directory(contrib)

    contents <- c("Package: pak", "Version: 0.11.2", paste("Title:", name))
    writeLines(contents, con = "pak/DESCRIPTION")
    tar(file.path(contrib, "pak_0.11.2.tar.gz"), "pak", compression = "gzip")
    tools::write_PACKAGES(contrib, type = "source")

  }

  fmt <- if (renv_platform_windows()) "file:///%s" else "file://%s"
  sprintf(fmt, renv_path_normalize(root))

}

test_that("a recorded pak is installed from r-lib's repository for this platform (#2576)", {

  skip_on_cran()
  skip_if(
    renv_platform_macos() && identical(.Platform$pkgType, "source"),
    "r-lib has no builds of pak for this platform"
  )

  renv_tests_scope()

  # pak is downloaded anew each time it's asked for below
  renv_scope_options(renv.config.cache.enabled = FALSE)
  sources <- renv_scope_tempfile("renv-sources-")
  renv_scope_envvars(RENV_PATHS_SOURCE = sources)

  # the project's repository has a newer pak, so the recorded version is
  # also looked for once the latest version is found not to be it
  descriptions <- list(
    heredoc("
      Package: pak
      Version: 0.12.0
      Title: configured
    ")
  )
  renv_tests_scope_repos_custom(descriptions)
  init()

  url <- renv_tests_pak_repos()
  platform <- paste(url, "stable", .Platform$pkgType, R.version$os, R.version$arch, sep = "/")

  # restore() checks whether the lockfile's records have binaries before it
  # resolves them; keep the records it checks
  checked <- NULL
  local_mocked_bindings(
    renv_pak_repos_stream = function(stream) paste(url, stream, sep = "/"),
    renv_install_preflight_binaries = function(records, project) {
      checked <<- records
      TRUE
    }
  )

  # as recorded by this version of renv, and by an older version of renv on
  # another platform
  recorded <- paste(url, c("stable", "stable/other/os/arch"), sep = "/")
  installed <- file.path(renv_libpaths_active(), "pak")

  for (repository in recorded) {

    record <- list(
      Package    = "pak",
      Version    = "0.11.2",
      Source     = "Repository",
      Repository = repository
    )

    lockfile <- renv_lockfile_read("renv.lock")
    lockfile$Packages$pak <- record
    renv_lockfile_write(lockfile, file = "renv.lock")

    restore()
    expect_equal(renv_description_read(installed)$Title, "platform")
    expect_equal(unname(checked[["pak"]][["Repository"]]), platform)

    # as when renv installs pak for its own use, and rebuilds or repairs it
    remove("pak")
    unlink(sources, recursive = TRUE)
    install(packages = list(pak = record))
    expect_equal(renv_description_read(installed)$Title, "platform")

    remove("pak")
    destdir <- renv_scope_tempfile("renv-destdir-")
    paths <- retrieve(lockfile = "renv.lock", destdir = destdir)
    expect_equal(renv_description_read(paths[["pak"]])$Title, "platform")

  }

})

test_that("crandb doesn't stand in for a pak stream without a usable pak", {

  renv_tests_scope()
  renv_scope_options(renv.config.crandb.enabled = TRUE)

  # none of the pak streams provide pak
  archive <- renv_tests_archive_repo()
  local_mocked_bindings(renv_pak_repos = function(stream) archive$url)

  # crandb knows the version of pak on CRAN, which isn't what a stream holds
  local_mocked_bindings(
    renv_available_packages_latest_crandb = function(package, ...) {
      list(
        Package    = package,
        Version    = "9.9.9",
        Source     = "Repository",
        Repository = "CRAN"
      )
    }
  )

  expect_error(renv_pak_stream(), "not available")

})

# https://github.com/rstudio/renv/issues/1846
test_that("restore() installs packages from the cache with pak (#1846)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  # fill the cache using renv's own installer, then empty the library
  renv_tests_scope("breakfast")
  init()
  library <- renv_paths_library()
  unlink(list.files(library, full.names = TRUE))

  # every package is in the cache, so nothing is left for pak to install
  renv_scope_options(renv.config.pak.enabled = TRUE)
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(...) stop("unexpected call to pkg_install()")
  )

  quietly(restore())
  packages <- list.files(library, full.names = TRUE)
  expect_setequal(basename(packages), c("bread", "breakfast", "oatmeal", "toast"))
  expect_true(all(renv_file_type(packages) == "symlink"))

})

test_that("restore() asks before installing from the cache with pak (#1846)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  renv_tests_scope("bread")
  init()
  library <- renv_paths_library()
  unlink(list.files(library, full.names = TRUE))

  renv_scope_options(renv.config.pak.enabled = TRUE)
  local_mocked_bindings(proceed = function(...) FALSE)
  expect_error(quietly(restore(prompt = TRUE)))
  expect_length(list.files(library), 0L)

})

test_that("restore() doesn't copy a package from the cache twice with pak (#1846)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  # without symlinks, packages are copied from the cache into the library
  renv_scope_options(renv.config.cache.symlinks = FALSE)
  renv_tests_scope("bread")
  init()
  bread <- file.path(renv_paths_library(), "bread")
  expect_equal(renv_file_type(bread), "directory")

  renv_scope_options(renv.config.pak.enabled = TRUE)
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(...) stop("unexpected call to pkg_install()")
  )

  # the copy in the library is the package in the cache already
  local_mocked_bindings(
    renv_install_package_cache = function(...) stop("unexpected copy from the cache")
  )
  expect_no_error(quietly(restore()))

})

test_that("restore() leaves packages missing from the cache to pak (#1846)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  # 'toast' depends on 'bread'; keep only 'bread' in the cache
  renv_tests_scope("toast")
  init()
  library <- renv_paths_library()
  unlink(list.files(library, full.names = TRUE))
  unlink(renv_cache_list(packages = "toast"), recursive = TRUE)

  renv_scope_options(renv.config.pak.enabled = TRUE)
  requested <- NULL
  install <- pak$pkg_install
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) {
      requested <<- pkg
      install(pkg, ...)
    }
  )

  quietly(restore())
  expect_equal(unname(requested), "toast@1.0.0")

  # the package pak installed is in the cache now, too
  expect_length(renv_cache_list(packages = "toast"), 1L)
  packages <- file.path(library, c("bread", "toast"))
  expect_true(all(renv_file_type(packages) == "symlink"))

})

test_that("install() caches the packages installed by pak (#1846)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope()
  init()

  # install 'bread' while the cache is disabled
  renv_scope_options(renv.config.cache.enabled = FALSE)
  quietly(install("bread"))
  renv_scope_options(renv.config.cache.enabled = TRUE)

  # 'breakfast' depends on 'oatmeal' and 'toast', and 'toast' on 'bread'
  quietly(install("breakfast"))

  # the packages pak installed are cached; 'bread', which it left alone, isn't
  cached <- c("breakfast", "oatmeal", "toast")
  expect_setequal(basename(renv_cache_list()), cached)

  library <- renv_paths_library()
  expect_true(all(renv_file_type(file.path(library, cached)) == "symlink"))
  expect_equal(renv_file_type(file.path(library, "bread")), "directory")

})

test_that("install() doesn't cache packages pak installs from a local path (#1846)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope()
  init()

  source <- renv_scope_tempfile("renv-pakcachelocal-")
  ensure_directory(file.path(source, "R"))

  description <- heredoc('
    Package: pakcachelocal
    Version: 1.0.0
    Title: A Local Package
    Description: A local package.
    License: MIT
  ')

  writeLines(description, con = file.path(source, "DESCRIPTION"))
  writeLines("export(value)", con = file.path(source, "NAMESPACE"))

  # its sources change, but its version doesn't
  for (value in 1:2) {
    code <- sprintf("value <- function() %i", value)
    writeLines(code, con = file.path(source, "R/value.R"))
    quietly(install(source))
  }

  path <- file.path(renv_paths_library(), "pakcachelocal")
  expect_equal(renv_file_type(path), "directory")
  expect_length(renv_cache_list(packages = "pakcachelocal"), 0L)

})

test_that("update() caches the dependencies pak installs for a package (#1846)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope()
  init()

  # pak reports on the project itself as well, which it doesn't install
  desc <- c("Package: example", "Version: 1.0.0", "Imports: toast")
  writeLines(desc, con = file.path(project, "DESCRIPTION"))
  quietly(update())
  expect_setequal(basename(renv_cache_list()), c("bread", "toast"))

})

test_that("restore() installs the dependencies of a cached package with pak (#1846)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  renv_tests_scope("toast")
  init()
  library <- renv_paths_library()
  unlink(list.files(library, full.names = TRUE))

  renv_scope_options(renv.config.pak.enabled = TRUE)
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(...) stop("unexpected call to pkg_install()")
  )

  # 'toast' depends on 'bread', which pak would have installed along with it
  quietly(restore(packages = "toast"))
  expect_setequal(list.files(library), c("bread", "toast"))

  # excluding a package that another package needs is ignored
  unlink(list.files(library, full.names = TRUE))
  quietly(restore(exclude = "bread"))
  expect_setequal(list.files(library), c("bread", "toast"))

  # renv and pak aren't restored by pak, even when asked for
  unlink(list.files(library, full.names = TRUE))
  quietly(restore(packages = c("renv", "pak", "bread")))
  expect_equal(list.files(library), "bread")

  # a dependency which is installed, but wasn't asked for, is left alone
  unlink(list.files(library, full.names = TRUE))
  local({
    renv_scope_options(
      renv.config.pak.enabled    = FALSE,
      renv.config.cache.enabled  = FALSE,
      renv.config.auto.snapshot  = FALSE
    )
    quietly(install("bread@0.1.0"))
  })

  quietly(restore(exclude = "bread"))
  expect_setequal(list.files(library), c("bread", "toast"))
  expect_equal(renv_package_version("bread"), "0.1.0")

})

# replace the library's packages with phone 0.1.0, installed by renv itself
# and kept out of the cache
renv_tests_pak_install_old_phone <- function(library) {

  unlink(list.files(library, full.names = TRUE), recursive = TRUE)

  renv_scope_options(
    renv.config.pak.enabled    = FALSE,
    renv.config.cache.enabled  = FALSE,
    renv.config.auto.snapshot  = FALSE
  )

  quietly(install("phone@0.1.0"))

}

test_that("restore() updates a dependency too old for a cached package with pak (#2580)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  # 'kevin' depends on 'phone (>= 1.0.0)'
  renv_tests_scope("kevin")
  init()
  library <- renv_paths_library()

  renv_scope_options(renv.config.pak.enabled = TRUE)
  requested <- NULL
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) {
      requested <<- pkg
      data.frame(package = character(), type = character())
    }
  )

  # the lockfile's 'phone' is in the cache
  renv_tests_pak_install_old_phone(library)
  quietly(restore(packages = "kevin"))
  expect_null(requested)
  expect_equal(renv_package_version("phone"), "1.0.0")

  renv_tests_pak_install_old_phone(library)
  quietly(restore(exclude = "phone"))
  expect_null(requested)
  expect_equal(renv_package_version("phone"), "1.0.0")

  # the lockfile's 'phone' isn't in the cache, so pak installs it
  renv_tests_pak_install_old_phone(library)
  unlink(renv_cache_list(packages = "phone"), recursive = TRUE)
  quietly(restore(packages = "kevin"))
  expect_equal(unname(requested), "phone@1.0.0")

  # the lockfile doesn't record 'phone', so pak has to resolve it for 'kevin'
  path <- file.path(getwd(), "renv.lock")
  lockfile <- renv_lockfile_read(path)
  lockfile$Packages$phone <- NULL
  quietly(renv_lockfile_write(lockfile, file = path))

  requested <- NULL
  quietly(restore(packages = "kevin"))
  expect_equal(unname(requested), "kevin@1.0.0")

})

test_that("a transactional restore() puts back packages replaced from the cache if pak fails (#2659)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  # the lockfile records 'bread' 1.0.0 and 'egg', which are in the cache, and
  # 'oatmeal', which isn't; the library has only 'bread' 0.1.0
  renv_tests_scope(c("bread", "egg", "oatmeal"))
  init()
  library <- renv_paths_library()
  unlink(list.files(library, full.names = TRUE))
  unlink(renv_cache_list(packages = "oatmeal"), recursive = TRUE)
  local({
    renv_scope_options(
      renv.config.pak.enabled    = FALSE,
      renv.config.cache.enabled  = FALSE,
      renv.config.auto.snapshot  = FALSE
    )
    quietly(install("bread@0.1.0"))
  })

  renv_scope_options(renv.config.pak.enabled = TRUE)
  local_mocked_bindings(proceed = function(...) TRUE)
  cache <- renv_cache_list(packages = "bread")

  # pak fails, or the user declines pak's prompt, after 'bread' and 'egg' were
  # linked
  for (failure in c("simulated pak failure", "Aborted.")) {

    local_mocked_bindings(
      .package = "pak",
      pkg_install = function(...) stop(failure, call. = FALSE)
    )

    expect_error(
      quietly(restore(transactional = TRUE, prompt = TRUE)),
      failure,
      fixed = TRUE
    )

    expect_equal(list.files(library), "bread")
    expect_length(list.files(library, "^[.]renv-backup-", all.files = TRUE), 0L)
    expect_equal(renv_file_type(file.path(library, "bread")), "directory")
    expect_equal(renv_package_version("bread"), "0.1.0")
    expect_true(file.exists(file.path(cache, "DESCRIPTION")))

  }

  # once pak succeeds, 'bread' 0.1.0 is dropped
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(...) data.frame(package = character(), type = character())
  )

  quietly(restore(transactional = TRUE, prompt = FALSE))
  expect_equal(list.files(library), c("bread", "egg"))
  expect_length(list.files(library, "^[.]renv-backup-", all.files = TRUE), 0L)
  expect_equal(renv_package_version("bread"), "1.0.0")

  # without a transaction, the packages from the cache stay
  unlink(file.path(library, "bread"))
  local({
    renv_scope_options(
      renv.config.pak.enabled    = FALSE,
      renv.config.cache.enabled  = FALSE,
      renv.config.auto.snapshot  = FALSE
    )
    quietly(install("bread@0.1.0"))
  })

  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(...) stop("simulated pak failure", call. = FALSE)
  )

  expect_error(quietly(restore(transactional = FALSE, prompt = FALSE)))
  expect_equal(list.files(library), c("bread", "egg"))
  expect_equal(renv_package_version("bread"), "1.0.0")

})

test_that("a transactional restore() keeps the packages from the cache once pak has changed the library (#2695)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  # 'kevin' depends on 'phone (>= 1.0.0)'
  renv_tests_scope(c("kevin", "bread"))
  init()
  library <- renv_paths_library()

  # keep a copy of 'kevin' as installed, for the stand-in for pak below
  installed <- renv_scope_tempfile("renv-installed-")
  ensure_directory(installed)
  renv_file_copy(file.path(library, "kevin"), file.path(installed, "kevin"))

  # the lockfile's 'phone' and 'bread' are in the cache, and its 'kevin' is
  # not; the library has older versions of all three
  renv_tests_pak_install_old_phone(library)
  unlink(renv_cache_list(packages = "kevin"), recursive = TRUE)
  local({
    renv_scope_options(
      renv.config.pak.enabled    = FALSE,
      renv.config.cache.enabled  = FALSE,
      renv.config.auto.snapshot  = FALSE
    )
    quietly(install("bread@0.1.0"))
  })

  target <- file.path(library, "kevin")
  renv_file_copy(file.path(installed, "kevin"), target)
  descpath <- file.path(target, "DESCRIPTION")
  contents <- readLines(descpath)
  writeLines(sub("^Version: .*", "Version: 0.1", contents), descpath)
  expect_equal(renv_package_version("kevin"), "0.1")

  # pak installs each package as soon as it is ready: 'kevin' is upgraded
  # before another package fails to build
  renv_scope_options(renv.config.pak.enabled = TRUE)
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(...) {
      renv_file_copy(file.path(installed, "kevin"), target, overwrite = TRUE)
      stop("simulated build failure", call. = FALSE)
    }
  )

  renv_scope_options(renv.caution.verbose = TRUE)
  output <- capture.output(
    expect_error(
      restore(transactional = TRUE, prompt = FALSE),
      "simulated build failure",
      fixed = TRUE
    )
  )

  # 'kevin' needs the 'phone' that was installed from the cache, so the
  # packages from the cache all stay
  expect_match(output, "installed from the cache were kept", fixed = TRUE, all = FALSE)
  expect_equal(renv_package_version("kevin"), "1.0.0")
  expect_equal(renv_package_version("phone"), "1.0.0")
  expect_equal(renv_package_version("bread"), "1.0.0")
  expect_length(list.files(library, "^[.]renv-backup-", all.files = TRUE), 0L)

})

test_that("restore() leaves a package to pak when the lockfile doesn't record a dependency (#1846)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  renv_tests_scope("toast")
  init()
  library <- renv_paths_library()
  unlink(list.files(library, full.names = TRUE))

  # drop 'bread', which 'toast' depends on, from the lockfile
  path <- file.path(getwd(), "renv.lock")
  lockfile <- renv_lockfile_read(path)
  lockfile$Packages$bread <- NULL
  quietly(renv_lockfile_write(lockfile, file = path))

  renv_scope_options(renv.config.pak.enabled = TRUE)
  requested <- NULL
  install <- pak$pkg_install
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) {
      requested <<- pkg
      install(pkg, ...)
    }
  )

  # 'toast' is in the cache, but pak has to resolve its dependencies
  quietly(restore())
  expect_equal(unname(requested), "toast@1.0.0")
  expect_true(all(c("bread", "toast") %in% list.files(library)))

})

test_that("restore() caches a package as pak installed it (#1846)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  renv_tests_scope("bread")
  init()
  library <- renv_paths_library()
  unlink(list.files(library, full.names = TRUE))
  unlink(renv_cache_list(), recursive = TRUE)

  # the lockfile has bread 1.0.0; have pak install another version, as it
  # can when a record's remote doesn't pin what the lockfile recorded
  renv_scope_options(renv.config.pak.enabled = TRUE)
  install <- pak$pkg_install
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) install("bread@0.1.0", ...)
  )

  quietly(restore())
  cache <- renv_cache_list(packages = "bread")
  expect_equal(renv_cache_path_components(cache)$Version, "0.1.0")

})

test_that("a rebuilt package replaces its cache entry with pak (#1846)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope("bread")
  init()

  # mark the cache entry, to tell it from a newly installed package
  bread <- file.path(renv_paths_library(), "bread")
  marker <- file.path(renv_cache_list(packages = "bread"), "marker")

  file.create(marker)
  quietly(install("bread", rebuild = TRUE))
  expect_false(file.exists(marker))
  expect_equal(renv_file_type(bread), "symlink")

  file.create(marker)
  unlink(bread)
  quietly(restore(rebuild = TRUE))
  expect_false(file.exists(marker))
  expect_equal(renv_file_type(bread), "symlink")

})

test_that("install() replaces a link to a missing cache entry with pak (#2607)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope()
  init()

  # 'toast' depends on 'bread'
  quietly(install("toast"))
  bread <- file.path(renv_paths_library(), "bread")
  unlink(renv_cache_list(packages = "bread"), recursive = TRUE)
  expect_true(renv_file_broken(bread))

  # asked for by name
  quietly(install("bread"))
  expect_true(renv_package_installed("bread"))
  expect_equal(renv_file_type(bread), "symlink")

  # as the dependency of the package asked for
  unlink(renv_cache_list(packages = "bread"), recursive = TRUE)
  expect_true(renv_file_broken(bread))
  quietly(install("toast"))
  expect_true(renv_package_installed("bread"))

})

test_that("restore() replaces a link to a missing cache entry with pak (#2607)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope("toast")
  init()

  # the cache has gone away, and every package in the library with it
  library <- renv_paths_library()
  packages <- file.path(library, c("bread", "toast"))
  unlink(renv_cache_list(), recursive = TRUE)
  expect_true(all(renv_file_broken(packages)))

  quietly(restore())
  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_installed("toast"))

})

test_that("repair() replaces a link to a missing cache entry with pak (#2607)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope("toast")
  init()

  unlink(renv_cache_list(packages = "bread"), recursive = TRUE)
  expect_false(renv_package_installed("bread"))

  quietly(repair())
  expect_true(renv_package_installed("bread"))

})

test_that("update() replaces a link to a missing cache entry with pak (#2607)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope("toast")
  init()

  # 'toast' is installed, and needs 'bread'
  unlink(renv_cache_list(packages = "bread"), recursive = TRUE)
  expect_false(renv_package_installed("bread"))

  quietly(update())
  expect_true(renv_package_installed("bread"))

})

test_that("install() replaces a link to a missing cache entry in a package project with pak (#2607)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  renv_scope_options(renv.config.pak.enabled = TRUE)
  project <- renv_tests_scope()

  # 'toast' depends on 'bread'
  desc <- heredoc('
    Type: Package
    Package: example
    Version: 1.0.0
    Imports: toast
  ')

  writeLines(desc, con = file.path(project, "DESCRIPTION"))
  init()

  quietly(install())
  bread <- file.path(renv_paths_library(), "bread")
  expect_equal(renv_file_type(bread), "symlink")

  unlink(renv_cache_list(packages = "bread"), recursive = TRUE)
  expect_true(renv_file_broken(bread))

  quietly(install())
  expect_true(renv_package_installed("bread"))

})

test_that("links to missing cache entries which pak doesn't replace are kept (#2607)", {

  skip_on_cran()
  skip_on_windows()
  skip_if_not_installed("pak")
  pak <- renv_namespace_load("pak")

  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  renv_scope_options(renv.config.pak.enabled = TRUE)
  renv_tests_scope(c("bread", "oatmeal"))
  init()

  library <- renv_paths_library()
  packages <- file.path(library, c("bread", "oatmeal"))
  targets <- Sys.readlink(packages)
  unlink(renv_cache_list(), recursive = TRUE)
  expect_true(all(renv_file_broken(packages)))

  # pak fails before it installs anything
  local({

    local_mocked_bindings(
      .package = "pak",
      pkg_install = function(...) stop("pak failed")
    )

    expect_error(quietly(install("bread")), "pak failed")

  })

  expect_equal(Sys.readlink(packages), targets)
  backups <- list.files(library, pattern = "^[.]renv-backup-", all.files = TRUE)
  expect_length(backups, 0L)

  # pak installs 'bread', and has no reason to install 'oatmeal'
  quietly(install("bread"))
  expect_true(renv_package_installed("bread"))
  expect_equal(Sys.readlink(packages[[2L]]), targets[[2L]])

  backups <- list.files(library, pattern = "^[.]renv-backup-", all.files = TRUE)
  expect_length(backups, 0L)

})

test_that("links set aside for pak are put back if one can't be set aside (#2607)", {

  skip_on_windows()

  library <- renv_scope_tempfile("renv-library-")
  ensure_directory(library)

  links <- file.path(library, c("aaa", "bbb"))
  targets <- file.path(library, c("_aaa", "_bbb"))
  file.symlink(targets, links)
  expect_true(all(renv_file_broken(links)))

  backup <- renv_graph_install_backup
  local_mocked_bindings(
    renv_graph_install_backup = function(installdir, pkg) {
      if (pkg == "bbb")
        stop("couldn't set aside 'bbb'")
      backup(installdir, pkg)
    }
  )

  expect_error(local(renv_pak_scope_library(library)), "bbb")
  expect_equal(list.files(library, all.files = TRUE, no.. = TRUE), c("aaa", "bbb"))
  expect_equal(Sys.readlink(links), targets)

})

# an installed copy of pak, as far as snapshot() and status() can tell
renv_tests_pak_stub <- function(library = renv_libpaths_active()) {

  path <- file.path(library, "pak")
  ensure_directory(path)

  contents <- heredoc("
    Package: pak
    Version: 99.99.99
    Repository: CRAN
  ")

  writeLines(contents, con = file.path(path, "DESCRIPTION"))

}

test_that("snapshot() records pak when pak is enabled (#2168)", {

  renv_tests_scope("bread")
  init()
  renv_tests_pak_stub()

  renv_scope_options(renv.config.pak.enabled = FALSE)
  lockfile <- snapshot(lockfile = NULL)
  expect_null(renv_lockfile_records(lockfile)[["pak"]])

  renv_scope_options(renv.config.pak.enabled = TRUE)
  lockfile <- snapshot(lockfile = NULL)
  expect_equal(renv_lockfile_records(lockfile)[["pak"]]$Version, "99.99.99")

  # a project can opt out
  renv_scope_options(renv.settings = list(ignored.packages = "pak"))
  lockfile <- snapshot(lockfile = NULL)
  expect_null(renv_lockfile_records(lockfile)[["pak"]])

})

test_that("snapshot() doesn't ask for pak when pak is enabled but not installed (#2168)", {

  renv_tests_scope("bread")
  init()

  reported <- NULL
  local_mocked_bindings(
    renv_snapshot_report_missing = function(missing, type) reported <<- missing
  )

  renv_scope_options(renv.config.pak.enabled = TRUE)
  lockfile <- snapshot(lockfile = NULL)

  expect_length(reported, 0L)
  expect_named(renv_lockfile_records(lockfile), "bread")

})

test_that("status() expects pak to be installed once the lockfile records it (#2168)", {

  project <- renv_tests_scope("bread")
  init()
  renv_scope_options(renv.config.pak.enabled = TRUE)

  # pak is installed on demand, so a project which hasn't needed it yet
  # is still synchronized
  expect_true(quietly(status())$synchronized)

  # as is one where pak was installed to restore a lockfile without pak;
  # the next snapshot() records it
  # https://github.com/rstudio/renv/issues/2625
  renv_tests_pak_stub()
  expect_true(quietly(status())$synchronized)

  snapshot()
  lockfile <- renv_lockfile_load(project)
  expect_equal(renv_lockfile_records(lockfile)[["pak"]]$Version, "99.99.99")
  expect_true(quietly(status())$synchronized)

  # and a project whose lockfile records pak needs it to be installed
  unlink(file.path(renv_libpaths_active(), "pak"), recursive = TRUE)
  expect_false(quietly(status())$synchronized)

})

test_that("pak stays in the lockfile for a collaborator without pak enabled (#2625)", {

  project <- renv_tests_scope("bread")
  init()
  renv_tests_pak_stub()

  # one collaborator has pak enabled, and so records it
  renv_scope_options(renv.config.pak.enabled = TRUE)
  snapshot()
  recorded <- renv_lockfile_load(project)
  expect_equal(renv_lockfile_records(recorded)[["pak"]]$Version, "99.99.99")

  # another doesn't, and has the recorded pak installed after restore()
  renv_scope_options(renv.config.pak.enabled = FALSE)
  expect_true(quietly(status())$synchronized)

  snapshot()
  expect_equal(renv_lockfile_load(project), recorded)

  # without pak installed, the project is out of sync for them as well:
  # pak is a package the project uses, to be installed with restore()
  unlink(file.path(renv_libpaths_active(), "pak"), recursive = TRUE)
  expect_snapshot(. <- status())
  expect_false(quietly(status())$synchronized)

  # only the restore preview should have work to do for pak
  expect_false("pak" %in% actions("snapshot")$Package)
  preview <- actions("restore")
  expect_equal(preview$Action[preview$Package == "pak"], "install")

  # taking a snapshot before restore() must not discard the pinned version
  snapshot(prompt = FALSE)
  expect_equal(renv_lockfile_load(project), recorded)
  expect_false(quietly(status())$synchronized)

  # a project can still opt out
  renv_tests_pak_stub()
  renv_scope_options(renv.settings = list(ignored.packages = "pak"))
  expect_true(quietly(status())$synchronized)
  lockfile <- snapshot(lockfile = NULL)
  expect_null(renv_lockfile_records(lockfile)[["pak"]])
  snapshot(prompt = FALSE)
  expect_null(renv_lockfile_records(renv_lockfile_load(project))[["pak"]])

})

test_that("snapshot previews leave a missing versionless pak record alone", {

  project <- renv_tests_scope("bread")
  init()
  renv_scope_options(renv.config.pak.enabled = FALSE)
  lockfile <- renv_lockfile_load(project)
  lockfile$Packages$pak <- list(Package = "pak", Source = "Repository", Repository = "CRAN")
  renv_lockfile_write(lockfile, file = renv_lockfile_path(project))

  expect_false("pak" %in% actions("snapshot")$Package)

  renv_tests_pak_stub()
  preview <- actions("snapshot")
  expect_identical(preview$Action[preview$Package == "pak"], "crossgrade")
  expect_true(is.na(preview[["Lockfile Version"]][preview$Package == "pak"]))

})

test_that("snapshot() keeps the pak recorded in the lockfile it updates (#2625)", {

  renv_tests_scope("bread")
  init()
  renv_tests_pak_stub()

  renv_scope_options(renv.config.pak.enabled = TRUE)
  snapshot(lockfile = "other.lock")

  # the project's own lockfile doesn't record pak; this one does
  renv_scope_options(renv.config.pak.enabled = FALSE)
  expect_true(quietly(status(lockfile = "other.lock"))$synchronized)

  snapshot(lockfile = "other.lock")
  lockfile <- renv_lockfile_read("other.lock")
  expect_equal(renv_lockfile_records(lockfile)[["pak"]]$Version, "99.99.99")

  created <- snapshot(lockfile = NULL)
  expect_null(renv_lockfile_records(created)[["pak"]])

  unlink(file.path(renv_libpaths_active(), "pak"), recursive = TRUE)
  # force a rewrite rather than returning early with an empty diff
  install("bread@0.1.0")
  snapshot(lockfile = "other.lock", prompt = FALSE)
  rewritten <- renv_lockfile_read("other.lock")
  expect_equal(rewritten$Packages$bread$Version, "0.1.0")
  expect_equal(rewritten$Packages$pak, lockfile$Packages$pak)

  file.copy("other.lock", "selected.lock")
  snapshot(lockfile = "selected.lock", packages = "bread", prompt = FALSE)
  expect_null(renv_lockfile_records(renv_lockfile_read("selected.lock"))[["pak"]])

  snapshot(lockfile = "other.lock", exclude = "pak", prompt = FALSE)
  expect_null(renv_lockfile_records(renv_lockfile_read("other.lock"))[["pak"]])

})

test_that("clean() keeps the pak recorded in the lockfile (#2625)", {

  renv_tests_scope("bread")
  init()
  renv_tests_pak_stub()

  renv_scope_options(renv.config.pak.enabled = TRUE)
  snapshot()

  renv_scope_options(renv.config.pak.enabled = FALSE)
  clean(actions = "unused.packages", prompt = FALSE)
  expect_true(renv_package_installed("pak"))
  expect_true(quietly(status())$synchronized)

  # a pak which the project ignores is no different from any other package
  renv_scope_options(renv.settings = list(ignored.packages = "pak"))
  clean(actions = "unused.packages", prompt = FALSE)
  expect_false(renv_package_installed("pak"))

})

test_that("restore(clean = TRUE) with pak keeps a pak the lockfile doesn't record (#2693)", {

  skip_on_cran()
  skip_if_not_installed("pak")
  renv_namespace_load("pak")

  renv_tests_scope("bread")
  init()
  install("oatmeal")

  renv_tests_pak_stub()
  renv_scope_options(renv.config.pak.enabled = TRUE)
  local_mocked_bindings(renv_pak_init = function(...) invisible(NULL))
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) stop("pak called for ", paste(pkg, collapse = ", "))
  )

  quietly(restore(clean = TRUE, prompt = FALSE))
  expect_true(renv_package_installed("pak"))
  expect_true(renv_package_installed("bread"))
  expect_false(renv_package_installed("oatmeal"))

})

test_that("restore(clean = TRUE) with pak leaves a library that isn't the project's alone unless it is given (#2698)", {

  skip_on_cran()
  skip_if_not_installed("pak")
  renv_namespace_load("pak")

  # the project is not loaded, so packages are restored into the first of
  # the session's library paths
  renv_tests_scope("bread")
  library <- renv_libpaths_active()

  install("bread")
  snapshot()
  install("oatmeal")

  renv_scope_options(renv.config.pak.enabled = TRUE)
  local_mocked_bindings(renv_pak_init = function(...) invisible(NULL))
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) stop("pak called for ", paste(pkg, collapse = ", "))
  )

  output <- local({
    renv_scope_options(renv.verbose = TRUE)
    capture.output(restore(clean = TRUE, prompt = FALSE))
  })
  expect_match(output, "not the project library", fixed = TRUE, all = FALSE)
  expect_false(any(grepl("already synchronized", output, fixed = TRUE)))
  expect_true(renv_package_installed("oatmeal", lib.loc = library))

  quietly(restore(library = library, clean = TRUE, prompt = FALSE))
  expect_false(renv_package_installed("oatmeal", lib.loc = library))
  expect_true(renv_package_installed("bread", lib.loc = library))

})

test_that("looking for a pak record doesn't report a lockfile that cannot be read (#2625)", {

  project <- renv_tests_scope("bread")
  init()

  contents <- heredoc('
    <<<<<<< HEAD
    {}
    =======
    {}
    >>>>>>> other
  ')

  writeLines(contents, con = "renv.lock")

  # snapshot() reads the lockfile itself, and reports the problem then
  renv_scope_options(renv.verbose = TRUE, renv.caution.verbose = TRUE)
  expect_error(renv_lockfile_read("renv.lock"), "merge conflict markers")

  output <- capture.output(recorded <- renv_pak_recorded("renv.lock", project))
  expect_false(recorded)
  expect_equal(output, character())

})

test_that("lockfile() keeps the pak recorded in the lockfile it writes (#2625)", {

  renv_tests_scope("bread")
  init()
  renv_tests_pak_stub()

  # the project's own lockfile doesn't record pak; 'other.lock' does
  renv_scope_options(renv.config.pak.enabled = TRUE)
  lockfile(to = "other.lock")

  renv_scope_options(renv.config.pak.enabled = FALSE)
  written <- lockfile(to = "other.lock")
  expect_equal(renv_lockfile_records(written)[["pak"]]$Version, "99.99.99")

  created <- lockfile()
  expect_null(renv_lockfile_records(created)[["pak"]])

  # and the other way around: a record in the project's lockfile says
  # nothing about another lockfile
  renv_scope_options(renv.config.pak.enabled = TRUE)
  snapshot()

  renv_scope_options(renv.config.pak.enabled = FALSE)
  created <- lockfile()
  expect_equal(renv_lockfile_records(created)[["pak"]]$Version, "99.99.99")

  written <- lockfile(to = "new.lock")
  expect_null(renv_lockfile_records(written)[["pak"]])

})

test_that("renv_pak_init() installs a recorded pak that's only loaded from another library (#2561)", {

  skip_if_not_installed("pak", as.character(the$pak_minver))

  # pak is loaded from the user library, which the test project doesn't use
  renv_namespace_load("pak")
  record <- renv_snapshot_description(package = "pak")

  project <- renv_tests_scope()
  expect_false(renv_package_installed("pak"))

  args <- NULL
  local_mocked_bindings(
    install               = function(packages, ...) { args <<- packages; invisible(NULL) },
    renv_namespace_load   = function(...) invisible(NULL),
    renv_namespace_unload = function(...) invisible(NULL)
  )

  lockfile <- list(Packages = list(pak = record))
  renv_pak_init(lockfile = lockfile, project = project)

  expect_equal(args, list(pak = record))

})

test_that("renv_pak_init() keeps a pak loaded from another library if the recorded one cannot be installed (#2561)", {

  skip_if_not_installed("pak", as.character(the$pak_minver))

  renv_namespace_load("pak")
  record <- renv_snapshot_description(package = "pak")

  project <- renv_tests_scope()
  expect_false(renv_package_installed("pak"))

  local_mocked_bindings(
    install            = function(...) stop("simulated installation failure"),
    renv_pak_init_impl = function(...) stop("unexpected call to renv_pak_init_impl()")
  )

  lockfile <- list(Packages = list(pak = record))
  expect_no_error(quietly(renv_pak_init(lockfile = lockfile, project = project)))
  expect_true(isNamespaceLoaded("pak"))

})

test_that("renv_pak_init() compares the installed pak with the whole lockfile record (#2561)", {

  project <- renv_tests_scope()
  renv_tests_pak_stub()

  args <- NULL
  local_mocked_bindings(
    install               = function(packages, ...) { args <<- packages; invisible(NULL) },
    renv_namespace_load   = function(...) invisible(NULL),
    renv_namespace_unload = function(...) invisible(NULL)
  )

  # the installed pak is what this record describes
  record <- list(
    Package    = "pak",
    Version    = "99.99.99",
    Source     = "Repository",
    Repository = "CRAN"
  )

  lockfile <- list(Packages = list(pak = record))
  renv_pak_init(lockfile = lockfile, project = project)
  expect_null(args)

  # the same version from another source is a different package
  record <- list(
    Package        = "pak",
    Version        = "99.99.99",
    Source         = "GitHub",
    RemoteType     = "github",
    RemoteHost     = "api.github.com",
    RemoteUsername = "r-lib",
    RemoteRepo     = "pak",
    RemoteRef      = "main",
    RemoteSha      = "0123456789abcdef0123456789abcdef01234567"
  )

  lockfile <- list(Packages = list(pak = record))
  renv_pak_init(lockfile = lockfile, project = project)
  expect_equal(args, list(pak = record))

})

test_that("status() reports a missing pak that the project itself uses (#2168)", {

  renv_tests_scope("bread")
  init()
  renv_scope_options(renv.config.pak.enabled = TRUE)

  writeLines("library(pak)", con = "script.R")
  expect_false(quietly(status())$synchronized)

})
