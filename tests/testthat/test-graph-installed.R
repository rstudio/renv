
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

  install("baba@1.0.0")
  expect_equal(renv_package_version("hummus"), "1.0.0")
  expect_equal(renv_package_version("tahini"), "1.0.0")
  expect_false(renv_package_installed("cumin"))

  # The newer baba really does need the newer hummus. Its dependencies
  # replace the old ones, and in turn require the newer tahini.
  graph <- renv_graph_init("baba", project = project)
  expect_setequal(names(graph), c("baba", "hummus", "cumin", "tahini"))
  expect_equal(graph$hummus$Version, "2.0.0")
  expect_equal(graph$tahini$Version, "2.0.0")

  install("baba")
  expect_equal(renv_package_version("hummus"), "2.0.0")
  expect_equal(renv_package_version("tahini"), "2.0.0")
  expect_true(renv_package_installed("cumin"))

})
