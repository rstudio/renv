
# https://github.com/rstudio/renv/issues/2658
test_that("install() follows the dependencies of the version it keeps", {

  skip_on_cran()
  project <- renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  repo <- renv_tests_scope_repos_custom(list(
    "Package: sesame\nVersion: 1.0.0",
    "Package: tahini\nVersion: 1.0.0",
    "Package: tahini\nVersion: 2.0.0",
    "Package: hummus\nVersion: 1.0.0\nImports: sesame, tahini",
    "Package: hummus\nVersion: 2.0.0\nImports: cumin",
    "Package: cumin\nVersion: 1.0.0\nImports: tahini (>= 2.0.0)",
    "Package: baba\nVersion: 1.0.0\nImports: hummus",
    "Package: baba\nVersion: 2.0.0\nImports: hummus (>= 2.0.0)"
  ))

  install(c("hummus@1.0.0", "tahini@1.0.0"))

  # Even the index entry for the installed version disagrees with the
  # installed DESCRIPTION about what it imports.
  index <- file.path(repo, "src/contrib/PACKAGES.rds")
  db <- readRDS(index)
  row <- db[, "Package"] == "hummus" & db[, "Version"] == "1.0.0"
  db[row, "Imports"] <- "cumin"
  saveRDS(db, index)

  # Only the installed hummus mentions sesame. Reinstalling it shows
  # that we traversed those imports.
  remove("sesame")
  expect_false(renv_package_installed("sesame"))
  install("baba@1.0.0")
  expect_true(renv_package_installed("sesame"))
  expect_equal(renv_package_version("hummus"), "1.0.0")
  expect_equal(renv_package_version("tahini"), "1.0.0")
  expect_false(renv_package_installed("cumin"))

  # The newer baba really does need the newer hummus. Its dependencies
  # replace the old ones, and in turn require the newer tahini.
  graph <- renv_graph_init("baba", project = project, reuse = TRUE)
  expect_setequal(names(graph), c("baba", "hummus", "cumin", "tahini"))
  expect_equal(graph$hummus$Version, "2.0.0")
  expect_equal(graph$tahini$Version, "2.0.0")

  install("baba")
  expect_equal(renv_package_version("hummus"), "2.0.0")
  expect_equal(renv_package_version("tahini"), "2.0.0")
  expect_true(renv_package_installed("cumin"))

})

test_that("an uncached import of a retained dependency is installed before its user", {

  skip_on_cran()
  project <- renv_tests_scope(isolated = TRUE)
  renv_scope_options(renv.config.install.jobs = 1L)
  init(bare = TRUE)
  settings$use.cache(FALSE)
  renv_tests_scope_repos_custom(list("Package: sesame\nVersion: 1.0.0"))

  # The source install of baba loads hummus, which itself loads sesame.
  packages <- c(hummus = "sesame", baba = "hummus")
  for (package in names(packages)) {
    path <- file.path(project, package)
    ensure_directory(path)
    dep <- packages[[package]]
    desc <- list(Package = package, Version = "1.0.0", Imports = dep)
    renv_dcf_write(desc, file = file.path(path, "DESCRIPTION"))
    writeLines(sprintf("import(%s)", dep), file.path(path, "NAMESPACE"))
  }

  install(file.path(project, "hummus"))
  remove("sesame")
  records <- install(file.path(project, "baba"))
  expect_identical(names(records), c("sesame", "baba"))

})

test_that("install() repairs dependencies of an automatically discovered package", {

  skip_on_cran()
  renv_tests_scope("sauce", isolated = TRUE)
  init(bare = TRUE)
  settings$use.cache(FALSE)
  renv_tests_scope_repos_custom(list(
    "Package: herb\nVersion: 1.0.0",
    "Package: sauce\nVersion: 1.0.0\nImports: herb",
    "Package: sauce\nVersion: 2.0.0"
  ))
  install("sauce@1.0.0")
  remove("herb")
  local({
    local_mocked_bindings(renv_graph_install_prepare = function(...) stop("cannot prepare herb"))
    expect_error(install(transactional = TRUE), "cannot prepare herb")
  })
  install()
  expect_true(renv_package_installed("herb"))
  expect_equal(renv_package_version("sauce"), "1.0.0")

})

test_that("only the native installer reuses installed dependency descriptions", {

  project <- renv_tests_scope()
  renv_tests_scope_repos_custom(list(
    "Package: dish\nVersion: 1.0.0\nImports: sauce",
    "Package: sauce\nVersion: 2.0.0"
  ))
  path <- file.path(renv_libpaths_active(), "sauce")
  ensure_directory(path)
  file <- file.path(path, "DESCRIPTION")
  writeLines(c("Package: sauce", "Version: 1.0.0"), file)
  expect_equal(renv_graph_init("dish", project = project)$sauce$Version, "2.0.0")
  expect_equal(renv_graph_init("dish", project = project, reuse = TRUE)$sauce$Version, "1.0.0")

  # A copy cannot satisfy a requirement just because it matches itself.
  renv_tests_scope_repos_custom(list(
    "Package: sauce\nVersion: 1.0.0",
    "Package: pie\nVersion: 1.0.0\nImports: sauce (>= 2.0.0)"
  ))
  expect_error(install("pie"), "'pie' requires 'sauce >= 2.0.0'", fixed = TRUE)
  expect_false(renv_package_installed("pie"))

  # A broken DESCRIPTION cannot supply a usable candidate.
  writeLines("Package: sauce", file)
  expect_equal(renv_graph_init("pie", project = project, reuse = TRUE)$sauce$Version, "1.0.0")

})

# https://github.com/rstudio/renv/issues/2700
test_that("a project requirement no repository satisfies doesn't stop install() or update()", {

  skip_on_cran()
  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile("renv-cache-"))
  renv_scope_options(renv.index.enabled = FALSE)
  init(bare = TRUE)

  renv_tests_scope_repos_custom(list(
    "Package: xpkg\nVersion: 1.0.0",
    "Package: ypkg\nVersion: 1.0.0\nImports: xpkg",
    "Package: pita\nVersion: 1.0.0\nImports: xpkg",
    "Package: pita\nVersion: 2.0.0\nImports: xpkg"
  ))
  install(c("xpkg", "pita@1.0.0"))
  writeLines(c("Type: Project", "Imports: xpkg (>= 2.0.0), pita"), "DESCRIPTION")

  # R never checks the project's own requirements, so the installed copy
  # is kept, as no repository has a better one
  local({
    renv_scope_options(renv.verbose = TRUE, renv.caution.verbose = TRUE)
    output <- capture.output(install("ypkg"))
    message <- "'DESCRIPTION' requires 'xpkg >= 2.0.0', but version 1.0.0 is installed"
    expect_true(any(grepl(message, output, fixed = TRUE)))
  })
  expect_true(renv_package_installed("ypkg"))
  expect_equal(renv_package_version("xpkg"), "1.0.0")

  update(prompt = FALSE)
  expect_equal(renv_package_version("pita"), "2.0.0")
  expect_equal(renv_package_version("xpkg"), "1.0.0")

})
