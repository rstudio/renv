
# R 3.6 appears to have trouble if we try to load and unload
# different versions of BiocManager in the same session, so
# we need to use this hack to ensure that promises in the S3
# methods table are forced at opportune times
if (getRversion() < "4.0") {

  setHook(
    packageEvent("BiocManager", "onLoad"),
    function(...) renv_patch_methods_table()
  )

  setHook(
    packageEvent("BiocManager", "onUnload"),
    function(...) renv_patch_methods_table()
  )

}

test_that("packages can be installed, restored from Bioconductor", {

  skip_slow()
  skip_on_os("windows")
  skip_if(getRversion() < "3.5.0")
  skip_if(R.version$nickname == "Unsuffered Consequences")
  skip_if_no_bioconductor()

  renv_tests_scope("Biobase")
  local({
    renv_tests_scope_system_cache()
    install("BiocManager")
  })

  local({
    renv_scope_options(repos = c(CRAN = "https://cran.r-project.org"))
    suppressMessages(
      BiocManager::install(
        pkgs   = "Biobase",
        quiet  = TRUE,
        update = FALSE,
        ask    = FALSE
      )
    )
  })

  expect_true(renv_package_installed("BiocManager"))
  expect_true(renv_package_installed("BiocVersion"))
  expect_true(renv_package_installed("Biobase"))

  snapshot(prompt = FALSE)

  lockfile <- snapshot(lockfile = NULL)
  expect_true("Bioconductor" %in% names(lockfile))

  BiocManager <- renv_scope_biocmanager()
  defer(unloadNamespace("BiocManager"))
  expect_equal(lockfile$Bioconductor$Version, format(BiocManager$version()))

  records <- renv_lockfile_records(lockfile)
  expect_true("BiocManager" %in% names(records))
  expect_true("BiocVersion" %in% names(records))
  expect_true("Biobase" %in% names(records))

  remove("Biobase")
  restore()
  expect_true(renv_package_installed("Biobase"))

})

test_that("install(<bioc>, rebuild = TRUE) works", {

  skip_on_cran()
  skip_on_os("windows")
  skip_if(getRversion() < "3.5.0")
  skip_if(R.version$nickname == "Unsuffered Consequences")
  skip_if_no_bioconductor()

  renv_tests_scope()
  defer(unloadNamespace("BiocManager"))

  local({
    renv_tests_scope_system_cache()
    install("bioc::Biobase", rebuild = TRUE)
  })

  expect_true(renv_package_installed("Biobase"))

})

test_that("bioconductor.version can be used to freeze version", {

  project <- renv_tests_scope()
  defer(unloadNamespace("BiocManager"))

  settings$bioconductor.version("3.14", project = project)
  expect_equal(renv_bioconductor_version(project = project), "3.14")

})

test_that("we can restore a lockfile using multiple Bioconductor releases", {

  skip_on_cran()
  skip_on_windows()
  skip_if(getRversion()[1, 1:2] != "4.1")
  skip_if_not_installed("BiocManager")

  project <- renv_tests_scope()
  defer(unloadNamespace("BiocManager"))

  path <- renv_tests_path("resources/bioconductor.lock")
  lockfile <- renv_lockfile_read(path)

  status <- restore(
    lockfile = lockfile,
    packages = c("limma", "BiocGenerics"),
    rebuild  = TRUE
  )

  expect_true(renv_package_version("limma") == "3.50.0")
  expect_true(renv_package_version("BiocGenerics") == "0.38.0")

})

test_that("activating a Bioconductor release replaces the one in use", {

  # Bioconductor's repositories are known by the names BiocManager gives
  # them, or by their URLs, here on a mirror and on P3M for Linux. other
  # repositories are kept, whether their names start with or contain 'BioC',
  # or their host mirrors Bioconductor too
  renv_scope_options(
    repos = c(
      CRAN             = "https://cran.example.org",
      BioCsoft         = "https://bioconductor.example.org/3.20/software",
      BioCcontainers   = "https://bioconductor.example.org/3.20/containers",
      mirror           = "https://mirror.example.org/packages/3.20/data/annotation",
      P3M              = "https://p3m.example.org/bioconductor/packages/3.20/__linux__/jammy/bioc",
      cranmirror       = "https://bioconductor.mirror.example.org/cran",
      BioChem          = "https://biochem.example.org/cran",
      "my-Bioc-mirror" = "https://my-bioc-mirror.example.org/cran"
    ),
    renv.bioconductor.repos = c(
      BioCsoft = "https://bioconductor.example.org/3.19/bioc"
    )
  )

  expected <- c(
    CRAN             = "https://cran.example.org",
    cranmirror       = "https://bioconductor.mirror.example.org/cran",
    BioChem          = "https://biochem.example.org/cran",
    "my-Bioc-mirror" = "https://my-bioc-mirror.example.org/cran",
    BioCsoft         = "https://bioconductor.example.org/3.19/bioc"
  )

  expect_equal(renv_scope_bioconductor_repos(), expected)

  # repositories given without names are kept too
  renv_scope_options(repos = "https://cran.example.org")
  expected <- c(
    "https://cran.example.org",
    BioCsoft = "https://bioconductor.example.org/3.19/bioc"
  )

  expect_equal(renv_scope_bioconductor_repos(), expected)

})

test_that("Bioconductor packages add BiocManager as a dependency", {

  skip_if_no_bioconductor()

  renv_tests_scope()
  defer(unloadNamespace("BiocManager"))

  init()

  local({
    renv_tests_scope_system_cache()
    install("bioc::BiocGenerics")
  })

  snapshot()
  writeLines("library(BiocGenerics)", "dependencies.R")

  lockfile <- snapshot()
  expect_contains(names(lockfile$Packages), "BiocManager")

  # And it goes away when we remove the dependency
  unlink("dependencies.R")
  lockfile <- snapshot()
  records <- renv_lockfile_records(lockfile)
  expect_length(records, 0L)

})

test_that("auto-bioc install happens silently", {

  # https://github.com/rstudio/renv/actions/runs/5326472190/jobs/9648557761#step:6:295
  skip_if(renv_platform_windows())
  skip_if_no_bioconductor()

  renv_tests_scope()
  renv_tests_scope_system_cache()
  defer(unloadNamespace("BiocManager"))

  install("bioc::BiocGenerics")
  expect_true(renv_package_installed("BiocManager"))

})

test_that("standard bioc remotes are standardized appropriately", {

  contents <- heredoc('
    Package: BiocVersion
    Version: 3.18.1
    Title: Set the appropriate version of Bioconductor packages
    Description: This package provides repository information for the appropriate version of Bioconductor.
    Authors@R: c( person("Martin", "Morgan", email = "martin.morgan@roswellpark.org", role = "aut"), person("Marcel",
                 "Ramos", email = "marcel.ramos@roswellpark.org", role = "ctb"), person("Bioconductor", "Package
                 Maintainer", email = "maintainer@bioconductor.org", role = c("ctb", "cre")))
    biocViews: Infrastructure
    Depends: R (>= 4.3.0)
    License: Artistic-2.0
    Encoding: UTF-8
    RoxygenNote: 6.0.1
    git_url: https://git.bioconductor.org/packages/BiocVersion
    git_branch: RELEASE_3_18
    git_last_commit: 70680b8
    git_last_commit_date: 2023-11-15
    Repository: Bioconductor 3.18
    Date/Publication: 2023-11-18
    NeedsCompilation: no
    Packaged: 2023-11-18 19:15:45 UTC; biocbuild
    Author: Martin Morgan [aut], Marcel Ramos [ctb], Bioconductor Package Maintainer [ctb, cre]
    Maintainer: Bioconductor Package Maintainer <maintainer@bioconductor.org>
    Built: R 4.3.2; ; 2023-11-20 12:36:26 UTC; unix
    RemoteType: standard
    RemotePkgRef: BiocVersion
    RemoteRef: BiocVersion
    RemoteRepos: https://bioconductor.org/packages/3.18/bioc
    RemotePkgPlatform: aarch64-apple-darwin20
    RemoteSha: 3.18.1
  ')

  descfile <- tempfile("biocversion-")
  writeLines(contents, con = descfile)

  actual <- renv_snapshot_description(path = descfile)
  expected <- list(
    Package      = "BiocVersion",
    Version      = "3.18.1",
    Source       = "Bioconductor",
    Repository   = "Bioconductor 3.18"
  )

  expect_identical(actual[names(expected)], expected)

})

# https://github.com/rstudio/renv/issues/1902
test_that("BiocManager is installed at the version recorded in the lockfile", {

  skip_if(getRversion() < "3.5.0")
  renv_tests_scope()

  args <- NULL
  local_mocked_bindings(
    install = function(packages, ...) { args <<- packages; invisible(NULL) }
  )

  library <- renv_scope_tempfile("renv-library-")
  record <- list(
    Package    = "BiocManager",
    Version    = "1.30.22",
    Source     = "Repository",
    Repository = "CRAN"
  )

  # without a lockfile, the latest version of BiocManager is requested, which
  # requires querying the active package repositories
  renv_bioconductor_init(library = library)
  expect_equal(args, "BiocManager")

  # with one, we install the recorded version, which can be found in the cache
  lockfile <- list(Packages = list(BiocManager = record))
  renv_bioconductor_init(library = library, lockfile = lockfile)
  expect_equal(args, list(BiocManager = record))

  # a lockfile which doesn't record BiocManager is no different
  lockfile <- list(Packages = list(bread = list(Package = "bread", Version = "1.0.0")))
  renv_bioconductor_init(library = library, lockfile = lockfile)
  expect_equal(args, "BiocManager")

})

# https://github.com/rstudio/renv/issues/1628
test_that("BiocManager is not installed with pak when pak is enabled", {

  skip_if(getRversion() < "3.5.0")
  renv_tests_scope()
  renv_scope_options(renv.config.pak.enabled = TRUE)

  enabled <- NULL
  local_mocked_bindings(
    install = function(packages, ...) { enabled <<- config$pak.enabled(); invisible(NULL) }
  )

  library <- renv_scope_tempfile("renv-library-")
  renv_bioconductor_init(library = library)
  expect_false(enabled)

})

test_that("a recorded package can be installed from the cache without repositories", {

  skip_on_cran()
  skip_on_windows()
  renv_tests_scope("bread")
  init()

  lockfile <- renv_lockfile_read("renv.lock")
  record <- lockfile$Packages$bread

  # with no reachable repositories, only the cache can supply the package
  renv_scope_options(repos = c(CRAN = "file:///nonexistent"))
  library <- renv_scope_tempfile("renv-library-")
  ensure_directory(library)
  quietly(install(list(bread = record), library = library, prompt = FALSE))
  expect_true(renv_package_installed("bread", lib.loc = library))

})

test_that("restore() initializes Bioconductor using the lockfile", {

  skip_if(getRversion() < "3.5.0")
  renv_tests_scope()

  lockfile <- list(
    R = list(Version = format(getRversion()), Repositories = list()),
    Bioconductor = list(Version = "3.18"),
    Packages = list(
      BiocManager = list(
        Package    = "BiocManager",
        Version    = "1.30.22",
        Source     = "Repository",
        Repository = "CRAN"
      )
    )
  )

  args <- NULL
  local_mocked_bindings(
    renv_bioconductor_init = function(library = NULL, lockfile = NULL) {
      args <<- lockfile
      stop("initialized")
    }
  )

  expect_error(restore(lockfile = lockfile, prompt = FALSE), "initialized")
  expect_equal(args$Packages$BiocManager$Version, "1.30.22")

})

test_that("load() initializes Bioconductor using the lockfile", {

  skip_if(getRversion() < "3.5.0")
  project <- renv_tests_scope()
  renv_scope_options(
    repos = getOption("repos"),
    renv.bioconductor.repos =c(BioCsoft = "https://bioconductor.org/packages/3.18/bioc"),
    renv.bioconductor.validate = FALSE
  )

  args <- NULL
  local_mocked_bindings(
    renv_bioconductor_init = function(library = NULL, lockfile = NULL) {
      args <<- lockfile
    }
  )

  lockfile <- list(
    Bioconductor = list(Version = "3.18"),
    Packages = list(BiocManager = list(Package = "BiocManager", Version = "1.30.22"))
  )

  renv_load_bioconductor(project, lockfile$Bioconductor, lockfile)
  expect_equal(args$Packages$BiocManager$Version, "1.30.22")

})

test_that("an unrecognized Bioconductor release is validated silently", {

  # renv only knows the pairings it has transcribed from Bioconductor's own
  # config, so an unfamiliar release must not produce a caution -- renv would
  # be guessing, and a false alarm is worse than saying nothing
  renv_scope_options(renv.caution.verbose = TRUE)

  expect_silent(renv_bioconductor_validate("99.9", prompt = FALSE))

})

test_that("a Bioconductor release built for another version of R is reported", {

  # the test below compares against Bioconductor 3.9, which was built for R 3.6
  skip_if(renv_version_eq(getRversion(), "3.6", n = 2L))
  renv_scope_options(renv.caution.verbose = TRUE)

  expect_output(
    renv_bioconductor_validate("3.9", prompt = FALSE),
    "not compatible"
  )

})

# use a repository standing in for Bioconductor, holding the packages described
# and the BiocManager and BiocVersion packages installed alongside them. the
# active repositories are left as they were, so Bioconductor isn't in use
renv_tests_scope_bioconductor_only <- function(descriptions, scope = parent.frame()) {

  repos <- getOption("repos")

  stubs <- list(
    "Package: BiocManager\nVersion: 1.30.26",
    "Package: BiocVersion\nVersion: 3.24.0\nRepository: Bioconductor 3.24"
  )

  renv_tests_scope_repos_custom(c(descriptions, stubs), scope = scope)
  bioc <- getOption("repos")[["CRAN"]]

  renv_scope_options(
    repos                     = repos,
    renv.bioconductor.repos   = c(BioCsoft = bioc),
    renv.bioconductor.version = "3.24",
    scope                     = scope
  )

}

# https://github.com/rstudio/renv/issues/2771
test_that("install() uses Bioconductor for a package that only it has", {

  skip_on_cran()
  renv_tests_scope("miso")
  init(bare = TRUE)

  renv_tests_scope_bioconductor_only(list(heredoc('
    Package: miso
    Version: 1.0.0
    biocViews: Software
    Repository: Bioconductor 3.24
  ')))

  repos <- getOption("repos")
  install("miso")

  expect_equal(renv_package_version("miso"), "1.0.0")
  expect_true(renv_package_installed("BiocManager"))
  expect_true(renv_package_installed("BiocVersion"))

  # Bioconductor was used for that install only
  expect_identical(getOption("repos"), repos)

  # and the lockfile records the package as one from Bioconductor
  snapshot()
  lockfile <- renv_lockfile_read("renv.lock")
  expect_equal(lockfile$Packages$miso$Source, "Bioconductor")
  expect_equal(lockfile$Bioconductor$Version, "3.24")

})

test_that("install() uses Bioconductor for a dependency that only it has", {

  skip_on_cran()
  renv_tests_scope()
  init(bare = TRUE)

  renv_tests_scope_bioconductor_only(list(heredoc('
    Package: koji
    Version: 1.0.0
    biocViews: Software
  ')))

  renv_tests_scope_repos_custom(list(heredoc('
    Package: amazake
    Version: 1.0.0
    Imports: koji
  ')))

  install("amazake")

  expect_true(renv_package_installed("amazake"))
  expect_true(renv_package_installed("koji"))
  expect_true(renv_package_installed("BiocVersion"))

  # a package excluded from the install is left out of it
  graph <- local(renv_graph_init("amazake", excluded = "BiocVersion", biocmanager = TRUE))
  expect_setequal(names(graph), c("amazake", "koji", "BiocManager"))

  # restore() asks for neither, as it installs only what the lockfile records
  graph <- local(renv_graph_init("amazake"))
  expect_setequal(names(graph), c("amazake", "koji"))

})

test_that("a package that the active repositories have comes from them", {

  skip_on_cran()
  renv_tests_scope()
  init(bare = TRUE)

  renv_tests_scope_bioconductor_only(list(heredoc('
    Package: mirin
    Version: 1.0.0
    biocViews: Software
  ')))

  renv_tests_scope_repos_custom(list(heredoc('
    Package: mirin
    Version: 0.9.0
  ')))

  repos <- getOption("repos")
  graph <- renv_graph_init("mirin")

  expect_named(graph, "mirin")
  expect_equal(graph$mirin$Version, "0.9.0")
  expect_identical(getOption("repos"), repos)

})

test_that("the cellar is asked for a package before Bioconductor", {

  skip_on_cran()
  renv_tests_scope()
  init(bare = TRUE)

  # the cellar has an older version of the package
  cellar <- renv_scope_tempfile("renv-cellar-2771-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)

  old <- renv_tests_scope_repos_custom(list(heredoc('
    Package: natto
    Version: 0.9.0
  ')))

  file.copy(file.path(old, "src/contrib/natto_0.9.0.tar.gz"), cellar)
  renv_tests_scope_repos()

  renv_tests_scope_bioconductor_only(list(heredoc('
    Package: natto
    Version: 1.0.0
    biocViews: Software
  ')))

  repos <- getOption("repos")
  install("natto")

  expect_equal(renv_package_version("natto"), "0.9.0")
  expect_false(renv_package_installed("BiocVersion"))
  expect_identical(getOption("repos"), repos)

})

test_that("Bioconductor is asked for a package before the CRAN archive", {

  skip_on_cran()
  renv_tests_scope()
  init(bare = TRUE)

  renv_tests_scope_bioconductor_only(list(heredoc('
    Package: today
    Version: 1.0.0
    biocViews: Software
  ')))

  # the active repository has only an archived version of the package
  tarball <- file.path(
    renv_tests_repopath(),
    "src/contrib/Archive/today/today_0.1.0.tar.gz"
  )

  archive <- renv_tests_archive_repo(
    package = "today",
    version = "0.1.0",
    tarball = tarball
  )

  renv_scope_options(
    repos = c(CRAN = archive$url),
    renv.config.crandb.enabled = FALSE,
    renv.install.allowArchivedPackages = TRUE
  )

  local({
    renv_scope_options(renv.settings.bioconductor.enabled = FALSE)
    graph <- renv_graph_init("today")
    expect_equal(graph$today$Version, "0.1.0")
  })

  graph <- renv_graph_init("today")
  expect_equal(graph$today$Version, "1.0.0")

})

test_that("Bioconductor is left alone when it doesn't have the package or is disabled", {

  skip_on_cran()
  renv_tests_scope()
  init(bare = TRUE)

  renv_tests_scope_bioconductor_only(list(heredoc('
    Package: tempeh
    Version: 1.0.0
    biocViews: Software
  ')))

  repos <- getOption("repos")
  graph <- renv_graph_init("tempe")
  expect_named(graph, "tempe")
  expect_identical(getOption("repos"), repos)

  # the catalog can't speak for repositories set by hand, and a lookup that
  # misses doesn't show that Bioconductor doesn't have the package: an index
  # may not have been read, or a type may have been left out
  error <- expect_error(install("tempe"))
  expect_false(grepl("Bioconductor", conditionMessage(error)))

  # nor for a request that names a version or a repository
  for (spec in c("tempeh@1.0.0", "CRAN::tempeh")) {
    graph <- renv_graph_init(spec)
    expect_named(graph, "tempeh")
    expect_identical(getOption("repos"), repos)
  }

  # nor is it asked when BiocManager would have to be installed from
  # repositories that don't list it, which the test repository doesn't,
  # even for a package that Bioconductor has
  local({

    calls <- 0L
    local_mocked_bindings(renv_bioconductor_init = function(...) {
      calls <<- calls + 1L
      stop("BiocManager is not available")
    })

    renv_scope_options(renv.bioconductor.repos = NULL)
    expect_error(install("limma"))
    expect_equal(calls, 0L)

  })

  settings$bioconductor.enabled(FALSE)
  error <- expect_error(install("tempeh"))
  expect_false(grepl("Bioconductor", conditionMessage(error)))
  expect_false(renv_package_installed("tempeh"))
  expect_false(renv_package_installed("BiocVersion"))

})

test_that("a package is reported as unavailable when Bioconductor can't be reached", {

  skip_on_cran()
  renv_tests_scope()
  init(bare = TRUE)

  renv_tests_scope_bioconductor_only(list())

  calls <- 0L
  local_mocked_bindings(renv_bioconductor_repos = function(...) {
    calls <<- calls + 1L
    stop("Bioconductor can't be reached")
  })

  # two packages that no repository has
  repos <- getOption("repos")
  expect_error(install(c("udon", "soba")), "'udon' is not available")
  expect_false(renv_package_installed("BiocVersion"))

  # Bioconductor was only asked once in that install
  expect_equal(calls, 1L)
  expect_identical(getOption("repos"), repos)

})

test_that("init() installs a package that only Bioconductor has", {

  skip_on_cran()
  renv_tests_scope("shoyu")

  renv_tests_scope_bioconductor_only(list(heredoc('
    Package: shoyu
    Version: 1.0.0
    biocViews: Software
    Repository: Bioconductor 3.24
  ')))

  init()

  expect_true(renv_package_installed("shoyu"))
  expect_true(renv_package_installed("BiocVersion"))

  lockfile <- renv_lockfile_read("renv.lock")
  expect_equal(lockfile$Packages$shoyu$Source, "Bioconductor")
  expect_equal(lockfile$Bioconductor$Version, "3.24")

})

test_that("the packages installed with one from Bioconductor are asked for once", {

  skip_on_cran()
  renv_tests_scope()
  init(bare = TRUE)

  renv_tests_scope_bioconductor_only(list(heredoc('
    Package: kombu
    Version: 1.0.0
  ')))

  # a record that the graph skips, as it's for another operating system
  altos <- if (renv_platform_unix()) "windows" else "unix"
  records <- list(
    BiocVersion = list(
      Package = "BiocVersion",
      Version = "3.24.0",
      Source  = "Repository",
      OS_type = altos
    )
  )

  graph <- renv_graph_init("kombu", records = records, biocmanager = TRUE)
  expect_setequal(names(graph), c("kombu", "BiocManager"))

})

test_that("BiocManager is installed without the packages it suggests", {

  skip_on_cran()
  renv_tests_scope()
  init(bare = TRUE)

  # Bioconductor, standing in, has the package and BiocVersion ...
  renv_tests_scope_repos_custom(list(
    "Package: dashi\nVersion: 1.0.0\nbiocViews: Software",
    "Package: BiocVersion\nVersion: 3.24.0"
  ))

  bioc <- getOption("repos")[["CRAN"]]

  # ... and the active repository has BiocManager, which suggests BiocVersion
  renv_tests_scope_repos_custom(list(heredoc('
    Package: BiocManager
    Version: 1.30.26
    Suggests: BiocVersion
  ')))

  renv_scope_options(renv.bioconductor.version = "3.24")
  # the stand-in isn't a release that the catalog of Bioconductor's packages
  # lists
  local_mocked_bindings(
    renv_bioconductor_repos_biocmanager = function(version) c(BioCsoft = bioc),
    renv_bioconductor_catalog_has = function(...) NA
  )

  # suggested packages are installed too, but BiocManager is installed without
  # BiocVersion, which only Bioconductor has
  settings$package.dependency.fields(c("Imports", "Depends", "LinkingTo", "Suggests"))

  install("dashi")

  expect_true(renv_package_installed("dashi"))
  expect_true(renv_package_installed("BiocManager"))
  expect_true(renv_package_installed("BiocVersion"))

})

test_that("the catalog of Bioconductor's packages tells which releases have a package", {

  renv_scope_options(renv.bioconductor.version = "3.20")
  expect_true(renv_bioconductor_catalog_has("limma"))
  expect_false(renv_bioconductor_catalog_has("limmma"))

  # a package that Bioconductor 3.20 left out
  expect_false(renv_bioconductor_catalog_has("AssessORFData"))
  renv_scope_options(renv.bioconductor.version = "3.19")
  expect_true(renv_bioconductor_catalog_has("AssessORFData"))
  renv_scope_options(renv.bioconductor.version = "3.24")
  expect_true(renv_bioconductor_catalog_has("AssessORFData"))

  # the catalog can't say for a release it doesn't list, nor for
  # repositories set by hand
  renv_scope_options(renv.bioconductor.version = "3.7")
  expect_identical(renv_bioconductor_catalog_has("limma"), NA)

  renv_scope_options(
    renv.bioconductor.version = "3.20",
    renv.bioconductor.repos   = c(BioCsoft = "https://bioconductor.example.org")
  )

  expect_identical(renv_bioconductor_catalog_has("limmma"), NA)

})

test_that("the catalog follows the project's release, then BiocVersion's", {

  skip_on_cran()
  renv_tests_scope()
  init(bare = TRUE)

  renv_tests_scope_repos_custom(list("Package: BiocVersion\nVersion: 3.20.0"))
  install("BiocVersion")
  renv_scope_options(renv.bioconductor.version = NULL)

  # AssessORFData is in 3.19 and 3.24, but not 3.20
  settings$bioconductor.version("3.19")
  expect_true(renv_bioconductor_catalog_has("AssessORFData"))

  settings$bioconductor.version(NULL)
  expect_false(renv_bioconductor_catalog_has("AssessORFData"))

  # a BiocVersion whose version can't be read leaves the release unknown
  library <- renv_scope_tempfile("renv-library-")
  ensure_directory(file.path(library, "BiocVersion"))
  writeLines(
    c("Package: BiocVersion", "Version: unknown"),
    file.path(library, "BiocVersion/DESCRIPTION")
  )

  renv_scope_libpaths(c(library, .libPaths()))
  expect_identical(renv_bioconductor_catalog_has("AssessORFData"), NA)

})

test_that("the catalog names the runs of releases that have each package", {

  releases <- c("3.1", "3.2", "3.3", "3.4")
  packages <- list(c("a", "b"), "a", c("a", "b"), "c")

  lines <- renv_bioconductor_catalog_ranges(releases, packages)
  expect_equal(lines, c("a 3.1-3.3", "b 3.1,3.3", "c 3.4"))

  # and those are read back as written
  catalog <- list(
    releases = c("3.1" = "4.0", "3.2" = "4.0", "3.3" = "4.1", "3.4" = "4.1"),
    devel    = c("3.5" = "4.2"),
    packages = lines
  )
  renv_scope_binding(the, "bioconductor_catalog", catalog)

  renv_scope_options(renv.bioconductor.version = "3.2")
  expect_true(renv_bioconductor_catalog_has("a"))
  expect_false(renv_bioconductor_catalog_has("b"))
  expect_false(renv_bioconductor_catalog_has("c"))

  renv_scope_options(renv.bioconductor.version = "3.3")
  expect_true(renv_bioconductor_catalog_has("b"))

  renv_scope_options(renv.bioconductor.version = "3.4")
  expect_true(renv_bioconductor_catalog_has("c"))
  expect_false(renv_bioconductor_catalog_has("a"))

  # the releases, and the one in development, name the version of R each is for
  expect_equal(renv_bioconductor_versions()[["3.3"]], "4.1")
  expect_equal(renv_bioconductor_versions()[["3.5"]], "4.2")

})

test_that("the release BiocManager uses is known for a version of R it's final for", {

  catalog <- renv_bioconductor_catalog()
  expect_equal(renv_bioconductor_catalog_default(catalog, "4.5.2"), "3.22")
  expect_equal(renv_bioconductor_catalog_default(catalog, "4.6.1"), "3.24")

  # more releases are to come for the version of R that the release in
  # development is for, and there are none in the catalog for R 3.4
  expect_null(renv_bioconductor_catalog_default(catalog, catalog$devel))
  expect_null(renv_bioconductor_catalog_default(catalog, "3.4.4"))

  # a release for the version of R that the release in development is for
  # isn't the last one for it
  catalog <- list(
    releases = c("3.22" = "4.5", "3.23" = "4.6"),
    devel    = c("3.24" = "4.6")
  )
  expect_null(renv_bioconductor_catalog_default(catalog, "4.6.1"))

  catalog$devel <- c("3.24" = "4.7")
  expect_equal(renv_bioconductor_catalog_default(catalog, "4.6.1"), "3.23")

})

test_that("a package that the catalog doesn't list isn't looked for in Bioconductor", {

  skip_on_cran()
  renv_tests_scope()
  init(bare = TRUE)

  # the active repository has BiocManager, so that it could be installed to
  # look in Bioconductor
  renv_tests_scope_repos_custom(list(heredoc('
    Package: BiocManager
    Version: 1.30.26
  ')))

  renv_scope_options(renv.bioconductor.version = "3.24")

  calls <- 0L
  local_mocked_bindings(renv_bioconductor_init = function(...) {
    calls <<- calls + 1L
    stop("BiocManager is not available")
  })

  # a name that no Bioconductor release has, such as a typo
  expect_error(install("limmma"), "Bioconductor 3.24 doesn't have it either")

  # a request naming a version or a repository isn't one Bioconductor would
  # have been asked about
  for (spec in c("limmma@1.0.0", "CRAN::limmma")) {
    error <- expect_error(install(spec))
    expect_false(grepl("Bioconductor", conditionMessage(error)))
  }
  expect_equal(calls, 0L)

  # a package that Bioconductor 3.24 has is looked for there
  expect_error(install("limma"))
  expect_equal(calls, 1L)

})

test_that("the catalog doesn't speak for Bioconductor that the project put in use", {

  skip_on_cran()
  renv_tests_scope()
  init(bare = TRUE)

  # Bioconductor's repositories, as load() sets them for the release that a
  # lockfile names, which may not be the release the catalog would take
  renv_tests_scope_repos_custom(list("Package: tempeh\nVersion: 1.0.0"))
  bioc <- getOption("repos")[["CRAN"]]
  renv_scope_options(
    repos                     = c(getOption("repos"), BioCsoft = bioc),
    renv.bioconductor.version = "3.24"
  )

  error <- expect_error(install("limmma"))
  expect_false(grepl("Bioconductor", conditionMessage(error)))

  # nor once a package that Bioconductor built has put the release the
  # catalog takes in use too; that only speaks for Bioconductor not in use
  # when the graph began
  record <- list(Package = "limmma", Source = "Repository")
  usage <- env(project = NULL, active = TRUE, used = TRUE)
  renv_scope_binding(the, "graph_bioconductor", usage)
  expect_null(renv_graph_bioconductor_lacks(record))

  usage$active <- FALSE
  expect_equal(renv_graph_bioconductor_lacks(record), "3.24")

})

test_that("a local copy of a Bioconductor package installs BiocManager and BiocVersion too", {

  skip_on_cran()
  renv_tests_scope()
  init(bare = TRUE)

  renv_tests_scope_bioconductor_only(list(heredoc('
    Package: koji
    Version: 1.0.0
    biocViews: Software
  ')))

  # a tarball of a package stamped by Bioconductor
  old <- renv_tests_scope_repos_custom(list(heredoc('
    Package: shiso
    Version: 1.0.0
    Imports: koji
    biocViews: Software
    Repository: Bioconductor 3.24
  ')))

  tarball <- file.path(old, "src/contrib/shiso_1.0.0.tar.gz")
  renv_tests_scope_repos()

  install(tarball)

  expect_true(renv_package_installed("shiso"))
  expect_true(renv_package_installed("koji"))
  expect_true(renv_package_installed("BiocManager"))
  expect_true(renv_package_installed("BiocVersion"))

  # restore() installs only what the lockfile records
  graph <- local(renv_graph_init(tarball))
  expect_setequal(names(graph), c("shiso", "koji"))

  # and a package the project ignores isn't added
  settings$ignored.packages("BiocVersion")
  graph <- local(renv_graph_init(tarball, biocmanager = TRUE))
  expect_setequal(names(graph), c("shiso", "koji", "BiocManager"))

})
