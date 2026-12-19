
test_that("snapshot is idempotent", {

  renv_tests_scope("oatmeal")

  init(bare = TRUE)
  install("oatmeal")
  snapshot()
  before <- renv_lockfile_read("renv.lock")
  snapshot()
  after <- renv_lockfile_read("renv.lock")
  expect_equal(before, after)

})

test_that("snapshot failures are reported", {

  skip_on_cran()

  # 'oatmeal' is linked into the library from the cache, so removing its
  # DESCRIPTION file breaks the cache entry; use a cache of our own, so
  # that later tests don't find the broken entry
  renv_scope_envvars(RENV_PATHS_ROOT = renv_scope_tempfile())
  renv_tests_scope("oatmeal")
  init()

  descpath <- system.file("DESCRIPTION", package = "oatmeal")
  unlink(descpath)
  expect_snapshot(snapshot())

})

test_that("broken symlinks are reported", {

  skip_on_cran()
  skip_on_os("windows")

  renv_scope_envvars(RENV_PATHS_ROOT = renv_scope_tempfile())
  renv_tests_scope("oatmeal")
  init()

  oatmeal <- renv_path_normalize(system.file(package = "oatmeal"))
  unlink(oatmeal, recursive = TRUE)
  expect_snapshot(snapshot())

})

test_that("multiple libraries can be used when snapshotting", {

  renv_scope_envvars(RENV_PATHS_ROOT = renv_scope_tempfile())
  renv_tests_scope()

  init()

  lib1 <- renv_scope_tempfile("renv-lib1-")
  lib2 <- renv_scope_tempfile("renv-lib2-")
  ensure_directory(c(lib1, lib2))

  oldlibpaths <- .libPaths()
  .libPaths(c(lib1, lib2))

  install("bread", library = lib1)
  breadloc <- find.package("bread")
  expect_true(renv_file_same(dirname(breadloc), lib1))

  install("toast", library = lib2)
  toastloc <- find.package("toast")
  expect_true(renv_file_same(dirname(toastloc), lib2))

  libs <- c(lib1, lib2)
  lockfile <- snapshot(lockfile = NULL, library = libs, type = "all")
  records <- renv_lockfile_records(lockfile)

  expect_length(records, 2L)
  expect_setequal(names(records), c("bread", "toast"))

  .libPaths(oldlibpaths)

})

test_that("implicit snapshots only include packages currently used", {

  renv_tests_scope("oatmeal")
  init()

  # install toast, but don't declare that we use it
  install("toast")
  lockfile <- snapshot(type = "implicit", lockfile = NULL)
  records <- renv_lockfile_records(lockfile)
  expect_length(records, 1L)
  expect_setequal(names(records), "oatmeal")

  # use toast
  writeLines("library(toast)", con = "toast.R")
  lockfile <- snapshot(type = "packrat", lockfile = NULL)
  records <- renv_lockfile_records(lockfile)
  expect_length(records, 3L)
  expect_setequal(names(records), c("oatmeal", "bread", "toast"))

})

test_that("explicit snapshots only capture packages in DESCRIPTION", {

  renv_tests_scope("breakfast")
  init()

  desc <- list(Type = "Project", Depends = "toast")

  write.dcf(desc, file = "DESCRIPTION")
  lockfile <- snapshot(type = "explicit", lockfile = NULL)
  records <- renv_lockfile_records(lockfile)
  expect_true(length(records) == 2L)
  expect_true(!is.null(records[["bread"]]))
  expect_true(!is.null(records[["toast"]]))

})

test_that("a custom snapshot filter can be used", {
  skip_on_cran()
  renv_tests_scope("breakfast")

  settings$snapshot.type("custom")
  filter <- function(project) c("bread", "toast")
  renv_scope_options(renv.snapshot.filter = filter)

  init()
  lockfile <- renv_lockfile_load(project = getwd())
  expect_setequal(names(renv_lockfile_records(lockfile)), c("bread", "toast"))

})

test_that("snapshotted packages from CRAN include the Repository field", {

  renv_tests_scope("bread")
  init()

  lockfile <- renv_lockfile_read("renv.lock")
  records <- renv_lockfile_records(lockfile)
  expect_true(records$bread$Repository == "CRAN")

})

test_that("snapshot failures due to bad library / packages are reported", {
  project <- renv_tests_scope("oatmeal")
  init()
  isolate()
  writeLines("invalid", con = system.file("DESCRIPTION", package = "oatmeal"))
  expect_error(snapshot())
})

test_that("snapshot ignores own package in package development scenarios", {

  renv_tests_scope()
  ensure_directory("bread")
  renv_scope_wd("bread")

  writeLines(c("Type: Package", "Package: bread"), con = "DESCRIPTION")

  ensure_directory("R")
  writeLines("function() { library(bread) }", con = "R/deps.R")

  lockfile <- snapshot(lockfile = NULL)
  records <- renv_lockfile_records(lockfile)
  expect_true(is.null(records[["bread"]]))

})

test_that("snapshot includes own package when include-self is set", {

  renv_tests_scope()
  ensure_directory("bread")
  renv_scope_wd("bread")

  writeLines(
    c(
      "Type: Package",
      "Package: bread",
      "Config/renv/snapshot/include-self: TRUE"
    ),
    con = "DESCRIPTION"
  )

  # the package should be discovered as a dependency of itself
  deps <- dependencies()
  expect_true("bread" %in% deps$Package)

  # and so included in the lockfile after snapshot
  install("bread")
  lockfile <- snapshot(lockfile = NULL)
  records <- renv_lockfile_records(lockfile)
  expect_false(is.null(records[["bread"]]))

  # the R option takes precedence over the DESCRIPTION field
  renv_scope_options(renv.snapshot.ignore.self = TRUE)
  lockfile <- snapshot(lockfile = NULL)
  records <- renv_lockfile_records(lockfile)
  expect_true(is.null(records[["bread"]]))

})

test_that("snapshot ignores own package in golem projects", {

  renv_tests_scope()
  ensure_directory("bread")
  renv_scope_wd("bread")

  writeLines(c("Type: Package", "Package: bread"), con = "DESCRIPTION")

  # a golem application, deployed with the app.R that golem generates
  # https://github.com/rstudio/renv/issues/2444
  ensure_directory("inst")
  writeLines("default: {}", con = "inst/golem-config.yml")
  writeLines("bread::run_app()", con = "app.R")

  install("bread")

  lockfile <- snapshot(lockfile = NULL)
  records <- renv_lockfile_records(lockfile)
  expect_true(is.null(records[["bread"]]))

  # rsconnect snapshots the packages it discovers in the bundle
  deps <- dependencies()
  lockfile <- snapshot(packages = deps$Package, lockfile = NULL)
  records <- renv_lockfile_records(lockfile)
  expect_true(is.null(records[["bread"]]))

})

test_that("snapshot warns about unsatisfied dependencies", {

  skip_on_cran()

  renv_tests_scope("toast")
  init(settings = list(use.cache = FALSE))

  descpath <- system.file("DESCRIPTION", package = "toast")
  toast <- renv_description_read(descpath)
  toast$Depends <- "bread (> 1.0.0)"
  renv_dcf_write(toast, file = descpath)

  expect_snapshot(snapshot(), error = TRUE)

})

test_that("snapshot warns about unsatisfied project DESCRIPTION constraints", {

  skip_on_cran()

  renv_tests_scope("bread")
  init(settings = list(use.cache = FALSE))

  desc <- c(
    "Type: Project",
    "Package: myproject",
    "Imports: bread (>= 2.0.0)"
  )
  writeLines(desc, con = "DESCRIPTION")

  expect_snapshot(snapshot(), error = TRUE)

})

test_that("snapshot ignores constraints on Suggests in the project DESCRIPTION", {

  renv_tests_scope("bread")
  init(settings = list(use.cache = FALSE))

  desc <- c(
    "Type: Project",
    "Package: myproject",
    "Suggests: bread (>= 2.0.0)"
  )
  writeLines(desc, con = "DESCRIPTION")

  lockfile <- snapshot(lockfile = NULL)
  expect_equal(renv_lockfile_records(lockfile)$bread$Version, "1.0.0")

})

test_that("snapshot records packages discovered in cellar", {

  renv_tests_scope("skeleton")
  renv_scope_envvars(
    RENV_PATHS_CACHE = renv_scope_tempfile(),
    RENV_PATHS_LOCAL = renv_tests_path("local")
  )

  init(bare = TRUE)

  record <- list(Package = "skeleton", Version = "1.0.1")
  records <- install(list(record))

  # validate the record in the lockfile
  lockfile <- snapshot(lockfile = NULL)
  records <- renv_lockfile_records(lockfile)
  skeleton <- records[["skeleton"]]

  expect_equal(skeleton$Package, "skeleton")
  expect_equal(skeleton$Version, "1.0.1")
  expect_equal(skeleton$Source, "Cellar")

})

test_that("source validation names the unknown-source packages", {

  lockfile <- list(
    Packages = list(
      alpha = list(Package = "alpha", Version = "1.0", Source = "unknown"),
      beta  = list(Package = "beta",  Version = "2.0", Source = "Repository", Repository = "CRAN"),
      gamma = list(Package = "gamma", Version = "3.0", Source = "unknown")
    )
  )

  problem <- renv_snapshot_validate_sources(NULL, lockfile, NULL)
  expect_match(problem, "alpha")
  expect_match(problem, "gamma")
  expect_no_match(problem, "beta")

  # an all-known lockfile reports no problem
  ok <- list(Packages = list(beta = lockfile$Packages$beta))
  expect_identical(renv_snapshot_validate_sources(NULL, ok, NULL), character())

})

test_that("snapshot prefers RemoteType to biocViews", {

  desc <- list(
    Package = "test",
    Version = "1.0",
    RemoteType = "github",
    biocViews = "Biology"
  )

  descfile <- renv_scope_tempfile()
  renv_dcf_write(desc, file = descfile)
  record <- renv_snapshot_description(descfile)
  expect_identical(record$Source, "GitHub")

})

test_that("a CRAN package with biocViews is recorded as a Repository package", {

  # some CRAN packages declare 'biocViews'; the CRAN 'Repository' stamp should
  # take precedence over the biocViews heuristic
  # https://github.com/rstudio/renv/issues/2128
  desc <- list(
    Package = "test",
    Version = "1.0",
    biocViews = "Biology",
    Repository = "CRAN"
  )

  descfile <- renv_scope_tempfile()
  renv_dcf_write(desc, file = descfile)
  record <- renv_snapshot_description(descfile)
  expect_identical(record$Source, "Repository")
  expect_identical(record$Repository, "CRAN")

})

test_that("biocViews packages from a CRAN-like repository are not Bioconductor", {

  # Posit Package Manager can serve Bioconductor packages from a CRAN-like
  # "R repository"; such a package may still carry Bioconductor git provenance,
  # but should be restored from the repository it was obtained from
  # https://github.com/rstudio/renv/issues/2128
  renv_scope_options(repos = c(MYREPO = "https://ppm.example.org/cran/latest"))

  desc <- list(
    Package    = "test",
    Version    = "1.0",
    biocViews  = "Biology",
    Repository = "MYREPO",
    git_url    = "https://git.bioconductor.org/packages/test"
  )

  descfile <- renv_scope_tempfile()
  renv_dcf_write(desc, file = descfile)
  record <- renv_snapshot_description(descfile)
  expect_identical(record$Source, "Repository")
  expect_identical(record$Repository, "MYREPO")

})

test_that("a Bioconductor package served from PPM as 'RSPM' is not Bioconductor", {

  # Posit Package Manager stamps 'Repository: RSPM' on packages served from a
  # CRAN-like "R repository", regardless of that repository's configured name
  # (here 'CRAN'); the stamp matches neither the repo name nor its URL, so older
  # renv versions fell back to treating it as Bioconductor. it must instead be
  # restored from the repository it was obtained from.
  # https://github.com/rstudio/renv/issues/2128
  renv_scope_options(repos = c(CRAN = "https://packagemanager.posit.co/cran/latest"))

  desc <- list(
    Package    = "metaRNASeq",
    Version    = "1.0.8",
    biocViews  = "HighThroughputSequencing, RNAseq, DifferentialExpression",
    Repository = "RSPM"
  )

  descfile <- renv_scope_tempfile()
  renv_dcf_write(desc, file = descfile)
  record <- renv_snapshot_description(descfile)
  expect_identical(record$Source, "Repository")
  expect_identical(record$Repository, "RSPM")

})

test_that("genuine Bioconductor packages are still recorded as Bioconductor", {

  desc <- list(
    Package    = "test",
    Version    = "1.0",
    biocViews  = "Infrastructure",
    Repository = "Bioconductor 3.18",
    git_url    = "https://git.bioconductor.org/packages/test"
  )

  descfile <- renv_scope_tempfile()
  renv_dcf_write(desc, file = descfile)
  record <- renv_snapshot_description(descfile)
  expect_identical(record$Source, "Bioconductor")

})

test_that("a bioconductor.org binary with no Repository stamp is Bioconductor", {

  # bioconductor.org binaries arrive with no 'Repository' field at all; their
  # only Bioconductor signal is git provenance (a 'git_url' on the Bioconductor
  # git server). that must still be recognized.
  # https://github.com/rstudio/renv/issues/2128
  desc <- list(
    Package    = "BiocGenerics",
    Version    = "0.40.0",
    biocViews  = "Infrastructure",
    git_url    = "https://git.bioconductor.org/packages/BiocGenerics",
    git_branch = "RELEASE_3_14"
  )

  descfile <- renv_scope_tempfile()
  renv_dcf_write(desc, file = descfile)
  record <- renv_snapshot_description(descfile)
  expect_identical(record$Source, "Bioconductor")

})

test_that("a biocViews package with no Repository or provenance is Bioconductor", {

  # very old or source-installed Bioconductor packages may carry neither a
  # 'Repository' stamp nor any git provenance; with no signal of where the copy
  # was obtained, renv trusts 'biocViews'.
  # https://github.com/rstudio/renv/issues/2128
  desc <- list(
    Package   = "BiocGenerics",
    Version   = "0.6.0",
    biocViews = "Infrastructure"
  )

  descfile <- renv_scope_tempfile()
  renv_dcf_write(desc, file = descfile)
  record <- renv_snapshot_description(descfile)
  expect_identical(record$Source, "Bioconductor")

})

test_that("a Bioconductor binary served via r-universe is still Bioconductor", {

  # Bioconductor now ships Windows/macOS binaries through r-universe; those
  # carry 'biocViews' but stamp 'Repository' with the r-universe URL rather than
  # 'Bioconductor <version>'. the 'bioc' in that URL must still mark the package
  # as Bioconductor.
  # https://github.com/rstudio/renv/issues/2128
  desc <- list(
    Package    = "BiocGenerics",
    Version    = "0.58.1",
    biocViews  = "Infrastructure",
    Repository = "https://bioc-release.r-universe.dev"
  )

  descfile <- renv_scope_tempfile()
  renv_dcf_write(desc, file = descfile)
  record <- renv_snapshot_description(descfile)
  expect_identical(record$Source, "Bioconductor")

})

test_that("a custom-named PPM Bioconductor repository is still Bioconductor", {

  # Posit Package Manager Bioconductor repositories may use a custom name, but
  # normally include 'Bioconductor' in the stamped 'Repository' field
  desc <- list(
    Package    = "test",
    Version    = "1.0",
    biocViews  = "Infrastructure",
    Repository = "my-mirror Bioconductor 3.18"
  )

  descfile <- renv_scope_tempfile()
  renv_dcf_write(desc, file = descfile)
  record <- renv_snapshot_description(descfile)
  expect_identical(record$Source, "Bioconductor")

})

test_that("bioconductor.enabled = FALSE disables Bioconductor inference", {

  renv_tests_scope()
  settings$bioconductor.enabled(FALSE, persist = FALSE)

  # a package that would otherwise be inferred as Bioconductor is instead
  # recorded against the repository it declares
  # https://github.com/rstudio/renv/issues/2128
  desc <- list(
    Package    = "test",
    Version    = "1.0",
    biocViews  = "Infrastructure",
    Repository = "Bioconductor 3.18",
    git_url    = "https://git.bioconductor.org/packages/test"
  )

  descfile <- renv_scope_tempfile()
  renv_dcf_write(desc, file = descfile)
  record <- renv_snapshot_description(descfile)
  expect_identical(record$Source, "Repository")

  # and no Bioconductor entry is written into the lockfile
  lockfile <- renv_lockfile_init(project = getwd())
  lockfile$Packages <- list(test = record)
  bioc <- renv_lockfile_fini_bioconductor(lockfile, project = getwd())
  expect_null(bioc)

})

test_that("parse errors cause snapshot to abort", {

  renv_tests_scope()

  # write invalid code to an R file
  writeLines("parse error", con = "parse-error.R")

  # init should succeed even with parse errors
  init(bare = TRUE)

  # snapshots should fail when configured to do so
  renv_scope_options(renv.config.dependency.errors = "fatal")
  expect_error(snapshot())

})

test_that("records for packages available on other OSes are preserved", {
  skip_on_os("windows")
  renv_tests_scope("unixonly")

  init()

  # fake a windows-only record
  lockfile <- renv_lockfile_read("renv.lock")
  lockfile$Packages$windowsonly <- lockfile$Packages$unixonly
  lockfile$Packages$windowsonly$Package <- "windowsonly"
  lockfile$Packages$windowsonly$Hash <- NULL
  lockfile$Packages$windowsonly$OS_type <- "windows"
  renv_lockfile_write(lockfile, "renv.lock")

  # call snapshot to update lockfile
  snapshot()

  # ensure that 'windowsonly' is still preserved
  lockfile <- renv_lockfile_read("renv.lock")
  expect_true(!is.null(lockfile$Packages$windowsonly))

})

test_that(".renvignore works during snapshot without an explicit root", {

  renv_tests_scope()

  # install bread
  install("bread")

  # create sub-directory that should be ignored
  dir.create("ignored")
  writeLines("library(bread)", con = "ignored/script.R")

  lockfile <- snapshot(project = ".", lockfile = NULL)
  expect_false(is.null(lockfile$Packages$bread))

  writeLines("*", con = "ignored/.renvignore")

  lockfile <- snapshot(project = ".", lockfile = NULL)
  expect_true(is.null(lockfile$Packages$bread))

})

test_that("snapshot(packages = ...) captures package dependencies", {

  renv_tests_scope("breakfast")

  # init to install required packages
  init()

  # remove old lockfile
  unlink("renv.lock")

  # create lockfile
  snapshot(packages = "breakfast")

  # check for expected records
  lockfile <- renv_lockfile_load(project = getwd())
  records <- renv_lockfile_records(lockfile)

  expect_true(!is.null(records$breakfast))
  expect_true(!is.null(records$bread))
  expect_true(!is.null(records$toast))
  expect_true(!is.null(records$oatmeal))

})

test_that("snapshot() accepts relative library paths", {

  renv_tests_scope("breakfast")

  # initialize project
  init()

  # remove lockfile
  unlink("renv.lock")

  # form relative path to library
  library <- substring(.libPaths()[1], nchar(getwd()) + 2)

  # try to snapshot with relative library path
  snapshot(library = library)

  # test that snapshot succeeded
  expect_true(file.exists("renv.lock"))

})

test_that("snapshot(update = TRUE) preserves old records", {

  skip_on_cran()
  skip_if_no_github_auth()

  renv_tests_scope("breakfast")
  init()

  # remove breakfast, then try to snapshot again
  old <- renv_lockfile_read("renv.lock")
  remove("breakfast")
  snapshot(update = TRUE)
  new <- renv_lockfile_read("renv.lock")

  expect_identical(names(old$Packages), names(new$Packages))

  # try installing a package
  old <- renv_lockfile_read("renv.lock")
  writeLines("library(phone)", con = "phone.R")
  install("phone")
  snapshot(update = TRUE)
  new <- renv_lockfile_read("renv.lock")

  # check that we have our old record names
  expect_true(all(old$Packages %in% new$Packages))

  # now try removing 'breakfast'
  snapshot(update = FALSE)
  new <- renv_lockfile_read("renv.lock")
  expect_false("breakfast" %in% names(new$Packages))

})

test_that("renv reports missing packages in explicit snapshots", {

  renv_tests_scope()
  init()

  writeLines("Depends: breakfast", con = "DESCRIPTION")
  expect_snapshot(snapshot(type = "explicit"))

})

test_that("a project using explicit snapshots is marked in sync appropriately", {

  skip_on_cran()
  renv_tests_scope()
  renv_scope_options(renv.config.snapshot.type = "explicit")

  init()

  writeLines("Depends: breakfast", con = "DESCRIPTION")
  expect_false(status()$synchronized)

  install("breakfast")
  expect_false(status()$synchronized)

  snapshot()
  expect_true(status()$synchronized)

})

test_that("snapshot() warns when required package is not installed", {

  skip_on_cran()

  renv_tests_scope("breakfast")
  init()

  remove("breakfast")
  expect_snapshot(snapshot())

  install("breakfast")
  remove("toast")
  expect_snapshot(snapshot(), error = TRUE)

})

test_that("packages installed from CRAN using pak are handled", {
  skip_on_cran()
  skip_if_not_installed("pak")

  renv_tests_scope()
  library <- renv_paths_library()
  ensure_directory(library)
  pak <- renv_namespace_load("pak")
  quietly(pak$pkg_install("toast"))
  record <- renv_snapshot_description(package = "toast")

  expected <- c("Package", "Version", "Source", "Repository")
  expect_contains(names(record), expected)

  expect_identical(record$Source, "Repository")
  expect_identical(record$Repository, "CRAN")
})


test_that("packages installed from Bioconductor using pak are handled", {

  skip("pak doesn't like file:// repositories?")

  skip_on_cran()
  skip_if_not_installed("pak")
  skip_if(devel())

  renv_tests_scope()
  library <- renv_paths_library()
  ensure_directory(library)
  pak <- renv_namespace_load("pak")
  suppressMessages(pak$pkg_install("bioc::Biobase"))

  record <- renv_snapshot_description(package = "Biobase")
  expect_identical(record$Source, "Bioconductor")
})

test_that("snapshot always reports on R version changes", {
  renv_scope_options(renv.verbose = TRUE)

  R4.1 <- list(R = list(Version = 4.1))
  R4.2 <- list(R = list(Version = 4.2))

  # a lockfile can record its R version as an empty array (#2730)
  Rempty <- list(R = list(Version = list()))

  expect_snapshot({
    renv_snapshot_report_actions(list(), R4.1, R4.2)
    renv_snapshot_report_actions(list(), Rempty, R4.2)
  })
})

test_that("snapshot() reports an R version that is not a version number", {

  # https://github.com/rstudio/renv/issues/2696
  skip_on_cran()
  project <- renv_tests_scope("bread")
  init()

  renv_scope_options(renv.verbose = TRUE)
  current <- format(getRversion())

  # the first snapshot after the setting changes records the new value
  settings$r.version("devel")
  output <- capture.output(snapshot())
  expect_true(any(grepl(sprintf("[%s -> devel]", current), output, fixed = TRUE)))
  expect_identical(renv_lockfile_load(project)$R$Version, "devel")

  # later snapshots change a lockfile that records it
  writeLines("library(egg)", con = "deps.R")
  install("egg")
  output <- capture.output(snapshot())
  expect_false(any(grepl("version of R recorded", output, fixed = TRUE)))
  expect_false(is.null(renv_lockfile_load(project)$Packages$egg))

  # and so does the snapshot that goes back to a version number
  settings$r.version(NULL)
  output <- capture.output(snapshot())
  expect_true(any(grepl(sprintf("[devel -> %s]", current), output, fixed = TRUE)))
  expect_identical(renv_lockfile_load(project)$R$Version, current)

})

test_that("user can choose to install missing packages", {

  skip_on_cran()

  # use a temporary cache to guarantee packages are fully installed
  # regardless of order other tests are run in
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-tempcache-"))

  renv_tests_scope("egg")
  renv_scope_options(renv.menu.choice = 2)
  expect_snapshot(snapshot())

})

test_that("exclude handles uninstalled packages", {
  project <- renv_tests_scope("bread")
  init()
  snapshot(exclude = "bread")
  lockfile <- renv_lockfile_load(project)
  expect_null(lockfile$Packages$bread)
})

test_that("snapshot doesn't include development dependencies", {

  renv_tests_scope()
  writeLines(c("Imports: egg", "Suggests: bread"), "DESCRIPTION")

  inst <- install()
  expect_named(inst, c("bread", "egg"), ignore.order = TRUE)

  snap <- snapshot()
  expect_named(snap$Packages, "egg")

})

test_that("automatic snapshot works as expected", {

  renv_scope_binding(the, "auto_snapshot_forced", TRUE)
  defer(the$library_info <- NULL)

  project <- renv_tests_scope("oatmeal")
  init()
  expect_silent(renv_snapshot_task())

  # bread isn't used so snapshot shouldn't change
  install("bread")
  expect_silent(renv_snapshot_task())

  writeLines("library(egg)", "dependencies.R")
  install("egg")
  expect_snapshot(renv_snapshot_task())

})

# test_that("we can infer github remotes from packages installed from sources", {
#   skip_on_cran()
#
#   desc <- heredoc("
#     Package: renv
#     Version: 0.1.0-9000
#     BugReports: https://github.com/rstudio/renv/issues
#   ")
#
#   descfile <- renv_scope_tempfile("description-")
#   writeLines(desc, con = descfile)
#
#   remote <- local({
#     renv_scope_options(renv.verbose = FALSE)
#     renv_snapshot_description(path = descfile)
#   })
#
#   expect_equal(remote$RemoteType, "github")
#
#   expect_snapshot(. <- renv_snapshot_description(path = descfile))
#
# })

test_that("we report if dependency discover during snapshot() is slow", {

  renv_tests_scope()
  init()

  renv_scope_options(renv.dependencies.elapsed_time_threshold = -1)
  expect_snapshot(. <- snapshot())

})

test_that("failures in automatic snapshots disable automatic snapshots", {

  renv_scope_binding(the, "auto_snapshot_forced", TRUE)
  defer(the$library_info <- NULL)

  project <- renv_tests_scope("bread")
  init()

  count <- 0L
  renv_scope_trace(renv:::renv_snapshot_auto, function() {
    count <<- count + 1L
    stop("simulated failure in snapshot task")
  })

  the$library_info <- list()
  expect_false(the$auto_snapshot_failed)
  expect_snapshot(renv_snapshot_task())
  expect_true(the$auto_snapshot_failed)

  the$library_info <- list()
  expect_silent(renv_snapshot_task())
  expect_equal(count, 1L)

})

# https://github.com/rstudio/renv/issues/1607
test_that("snapshot() reports missing packages even if renv.verbose is FALSE", {
  project <- renv_tests_scope()
  init()

  renv_scope_options(renv.verbose = FALSE)
  writeLines("library(bread)", con = "deps.R")
  expect_snapshot(. <- snapshot(force = TRUE))
})

test_that("packages installed from r-universe preserve remote metadata", {

  text <- heredoc("
    Package: skeleton
    Type: Package
    Version: 1.1.0
    Remotes: kevinushey/skeleton
    Repository: https://kevinushey.r-universe.dev
    RemoteUrl: https://github.com/kevinushey/skeleton
    RemoteSha: e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a
  ")

  path <- renv_scope_tempfile()
  writeLines(text, con = path)

  record <- renv_snapshot_description(path = path)
  expect_identical(record[["RemoteSha"]], "e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a")

})

test_that("standard remotes preserve RemoteSha if it's a hash", {

  text <- heredoc("
    Package: skeleton
    Type: Package
    Version: 1.1.0
    Remotes: kevinushey/skeleton
    Repository: https://kevinushey.r-universe.dev
    RemoteType: standard
    RemoteUrl: https://github.com/kevinushey/skeleton
    RemoteSha: e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a
  ")

  path <- renv_scope_tempfile()
  writeLines(text, con = path)

  record <- renv_snapshot_description(path = path)
  expect_identical(record[["RemoteSha"]], "e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a")

})

test_that("standard remotes drop RemoteSha if it's a version", {

  text <- heredoc("
    Package: skeleton
    Type: Package
    Version: 1.1.0
    Remotes: kevinushey/skeleton
    Repository: https://kevinushey.r-universe.dev
    RemoteType: standard
    RemoteSha: 1.1.0
  ")

  path <- renv_scope_tempfile()
  writeLines(text, con = path)

  record <- renv_snapshot_description(path = path)
  expect_null(record[["RemoteSha"]])

})

test_that("a package's hash can be re-generated from lockfile", {

  project <- renv_tests_scope("breakfast")
  init()

  lockfile <- snapshot(lockfile = NULL)
  records <- renv_lockfile_records(lockfile)

  enumerate(records, function(package, record) {
    path <- system.file("DESCRIPTION", package = package)
    actual <- renv_hash_description(path)
    expected <- renv_hash_record(record)
    expect_equal(actual, expected)
  })

})

test_that("lockfiles are stable (v1)", {

  skip_on_cran()

  renv_scope_options(renv.lockfile.version = 1L)
  renv_scope_envvars(RENV_PATHS_ROOT = tempfile())

  project <- renv_tests_scope("breakfast")
  init()

  expect_snapshot(. <- writeLines(readLines("renv.lock")))

})

test_that("lockfiles are stable (v2)", {

  skip_on_cran()

  renv_scope_options(renv.lockfile.version = 2L)
  renv_scope_envvars(RENV_PATHS_ROOT = tempfile())

  project <- renv_tests_scope("breakfast")
  init()

  expect_snapshot(. <- writeLines(readLines("renv.lock")))

})

# # https://github.com/rstudio/renv/issues/2073
test_that("empty .ipynb files are handled gracefully", {

  skip_on_cran()
  project <- renv_tests_scope("bread")
  init()

  writeLines("", con = "example.ipynb")
  snapshot()

})

test_that("invalid lockfiles don't prevent calls to snapshot", {

  skip_on_cran()
  project <- renv_tests_scope("bread")
  init()

  writeLines("whoops!", con = "renv.lock")
  suppressWarnings(snapshot())
  expect_true(TRUE)

  # nor does a lockfile that is read, but without the fields expected
  writeLines('{"R": "4.5.0", "Packages": {}}', con = "renv.lock")
  suppressWarnings(snapshot())
  lockfile <- renv_lockfile_load(project)
  expect_false(is.null(lockfile$Packages$bread))

})

test_that("merge conflicts in renv.lock are reported only by calls that read it (#2710)", {

  skip_on_cran()
  renv_tests_scope("bread")
  init()
  snapshot(lockfile = "other.lock")

  contents <- heredoc('
    <<<<<<< HEAD
    {}
    =======
    {}
    >>>>>>> other
  ')

  writeLines(contents, con = "renv.lock")
  renv_scope_options(renv.verbose = TRUE, renv.caution.verbose = TRUE)

  output <- capture.output(restore(lockfile = "other.lock"))
  expect_length(grep("merge conflict markers", output), 0L)

  output <- capture.output(suppressWarnings(snapshot()))
  expect_length(grep("merge conflict markers", output), 1L)

})

test_that("package records with erroneous CRAN RemoteRepos are handled", {

  skip_on_cran()

  contents <- heredoc('
    Package: example
    Version: 1.0.0
    RemoteType: standard
    RemotePkgRef: example
    RemoteRef: example
    RemoteRepos: https://packagemanager.posit.co/cran/2025-03-03
    RemoteReposName: CRAN
    RemotePkgPlatform: aarch64-apple-darwin20
    RemoteSha: 1.0.0
  ')

  descfile <- renv_scope_tempfile("renv-description-")
  writeLines(contents, con = descfile)
  record <- renv_snapshot_description(descfile)

  expect_equal(record$Source,     "Repository")
  expect_equal(record$Repository, "https://packagemanager.posit.co/cran/2025-03-03")

})

test_that("snapshot.dev setting works and snapshot() uses it as default", {

  renv_tests_scope()
  init()

  # Create a project that would have dev dependencies
  writeLines("PackageUseDevtools: Yes", con = "project.Rproj")

  project <- getwd()

  # Verify default setting is FALSE
  expect_false(settings$snapshot.dev())

    # Test that the setting can be set and retrieved
  settings$snapshot.dev(TRUE)
  expect_true(settings$snapshot.dev())

  settings$snapshot.dev(FALSE)
  expect_false(settings$snapshot.dev())

  # Test that dependencies discovered with dev=FALSE don't include devtools
  deps1 <- renv_snapshot_dependencies(project, dev = FALSE)
  expect_false("devtools" %in% deps1)

  # Test that dependencies discovered with dev=TRUE do include devtools
  deps2 <- renv_snapshot_dependencies(project, dev = TRUE)
  expect_true("devtools" %in% deps2)

})

test_that("snapshot(description) creates a record from a list", {

  desc <- list(
    Package    = "example",
    Version    = "1.0.0",
    Repository = "CRAN"
  )

  record <- snapshot(description = desc)
  expect_true(is.list(record))
  expect_equal(record$Package, "example")
  expect_equal(record$Version, "1.0.0")
  expect_equal(record$Source, "Repository")

})

test_that("snapshot(description) creates a record from a path", {

  skip_on_cran()

  descpath <- system.file("DESCRIPTION", package = "utils")
  record <- snapshot(description = descpath)
  expect_true(is.list(record))
  expect_equal(record$Package, "utils")

})

test_that("a package known only to crandb is not attributed to the repositories", {

  renv_tests_scope()
  renv_scope_options(renv.config.crandb.enabled = TRUE)

  # crandb isn't restricted to the repositories in use, so it can't tell us
  # that a package with no recorded source was installed from one of them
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

  dcf <- list(Package = "nonexistent.package", Version = "1.0.0")
  expect_identical(renv_snapshot_description_source(dcf), list(Source = "unknown"))

})

test_that("crandb is not used to check the release of Bioconductor packages", {

  project <- renv_tests_scope()
  renv_scope_options(renv.config.crandb.enabled = TRUE, renv.verbose = FALSE)

  # the check compares each package against what the Bioconductor repositories
  # provide; a CRAN version of the same name says nothing about that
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

  local_mocked_bindings(
    renv_bioconductor_enabled = function(...) TRUE,
    renv_bioconductor_repos   = function(...) getOption("repos")
  )

  lockfile <- list(
    Bioconductor = list(Version = "3.20"),
    Packages = list(
      BiocManager = list(
        Package = "BiocManager",
        Version = "1.30.0",
        Source  = "Repository"
      ),
      nonexistent.package = list(
        Package = "nonexistent.package",
        Version = "9.9.0",
        Source  = "Bioconductor"
      )
    )
  )

  problems <- renv_snapshot_validate_bioconductor(project, lockfile, NULL)
  expect_match(problems, "nonexistent.package", fixed = TRUE)

})

test_that("snapshot does not require the Suggests of installed packages", {

  renv_tests_scope("breakfast")
  init()

  # breakfast suggests egg, which the project does not use
  fields <- c("Imports", "Depends", "LinkingTo", "Suggests")
  settings$package.dependency.fields(fields)

  lockfile <- snapshot()
  expect_false("egg" %in% names(renv_lockfile_records(lockfile)))

})

test_that("snapshot ignores constraints on the Suggests of installed packages", {

  renv_tests_scope(c("breakfast", "egg"))
  init(settings = list(use.cache = FALSE))

  descpath <- system.file("DESCRIPTION", package = "breakfast")
  breakfast <- renv_description_read(descpath)
  breakfast$Suggests <- "egg (>= 2.0.0)"
  renv_dcf_write(breakfast, file = descpath)

  fields <- c("Imports", "Depends", "LinkingTo", "Suggests")
  settings$package.dependency.fields(fields)

  lockfile <- snapshot()
  expect_true("egg" %in% names(renv_lockfile_records(lockfile)))

})
