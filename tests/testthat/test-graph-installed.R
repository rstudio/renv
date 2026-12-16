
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
  graph <- renv_graph_init("baba", project = project)
  expect_setequal(names(graph), c("baba", "hummus", "cumin", "tahini"))
  expect_equal(graph$hummus$Version, "2.0.0")
  expect_equal(graph$tahini$Version, "2.0.0")

  install("baba")
  expect_equal(renv_package_version("hummus"), "2.0.0")
  expect_equal(renv_package_version("tahini"), "2.0.0")
  expect_true(renv_package_installed("cumin"))

})

test_that("an upgrade drops the old version's requirements and Remotes", {

  project <- renv_tests_scope()
  renv_tests_scope_repos_custom(list(
    "Package: spice\nVersion: 1.0.0",
    "Package: spice\nVersion: 2.0.0",
    "Package: sauce\nVersion: 2.0.0\nImports: spice",
    "Package: dish\nVersion: 1.0.0\nImports: sauce (>= 2.0.0)"
  ))

  # Only the installed sauce needs the newer spice. That requirement
  # mustn't override the version the caller requested.
  sauce <- file.path(renv_libpaths_active(), "sauce")
  ensure_directory(sauce)
  desc <- list(Package = "sauce", Version = "1.0.0", Imports = "spice (>= 2.0.0)")
  renv_dcf_write(desc, file = file.path(sauce, "DESCRIPTION"))
  records <- list(spice = renv_remotes_resolve("spice@1.0.0"))
  graph <- renv_graph_init(c("dish", "spice"), records, project)
  expect_equal(graph$sauce$Version, "2.0.0")
  expect_equal(graph$spice$Version, "1.0.0")

  # A remote supplied by the old sauce mustn't replace the repository
  # spice after sauce is upgraded, either.
  path <- file.path(project, "spice")
  ensure_directory(path)
  renv_dcf_write(list(Package = "spice", Version = "1.0.0"), file = file.path(path, "DESCRIPTION"))
  desc$Remotes <- path
  desc$Imports <- "spice"
  renv_dcf_write(desc, file = file.path(sauce, "DESCRIPTION"))
  graph <- renv_graph_init("dish", project = project)
  expect_equal(graph$spice$Version, "2.0.0")
  expect_null(graph$spice$RemoteUrl)

})

test_that("a later remote can replace an installed dependency and its imports", {

  project <- renv_tests_scope()
  sauce <- file.path(renv_libpaths_active(), "sauce")
  remote <- file.path(project, "sauce")
  garnish <- file.path(project, "garnish")
  ensure_directory(c(sauce, remote, garnish))
  desc <- list(Package = "sauce", Version = "1.0.0", Imports = "herb")
  renv_dcf_write(desc, file = file.path(sauce, "DESCRIPTION"))
  desc <- list(Package = "sauce", Version = "2.0.0")
  renv_dcf_write(desc, file = file.path(remote, "DESCRIPTION"))
  desc <- list(Package = "garnish", Version = "1.0.0", Remotes = remote)
  renv_dcf_write(desc, file = file.path(garnish, "DESCRIPTION"))

  renv_tests_scope_repos_custom(list(
    "Package: herb\nVersion: 1.0.0",
    "Package: dish\nVersion: 1.0.0\nImports: sauce (>= 2.0.0), garnish"
  ))

  records <- list(garnish = renv_remotes_resolve(garnish))
  graph <- renv_graph_init("dish", records, project)
  expect_equal(graph$sauce$Version, "2.0.0")
  expect_setequal(names(graph), c("dish", "sauce", "garnish"))

  # The replacement also supplies a source previously seen only via
  # garnish. Visiting it earlier must still apply the selected upgrade.
  spice <- file.path(renv_libpaths_active(), "spice")
  source <- file.path(project, "spice")
  ensure_directory(c(spice, source))
  desc <- list(Package = "spice", Version = "1.0.0")
  renv_dcf_write(desc, file = file.path(spice, "DESCRIPTION"))
  desc$Version <- "2.0.0"
  renv_dcf_write(desc, file = file.path(source, "DESCRIPTION"))
  desc <- list(Package = "sauce", Version = "2.0.0", Remotes = source)
  renv_dcf_write(desc, file = file.path(remote, "DESCRIPTION"))
  desc <- list(Package = "garnish", Version = "1.0.0", Remotes = paste(remote, source, sep = ", "))
  renv_dcf_write(desc, file = file.path(garnish, "DESCRIPTION"))
  for (deps in c("spice (>= 2.0.0), garnish", "garnish, spice (>= 2.0.0)")) {
    renv_tests_scope_repos_custom(list(
      "Package: herb\nVersion: 1.0.0",
      paste0("Package: dish\nVersion: 1.0.0\nImports: sauce (>= 2.0.0), ", deps)
    ))
    graph <- renv_graph_init("dish", records, project)
    expect_equal(graph$spice$Version, "2.0.0")
  }

})

test_that("a versioned remote is checked against requirements in either order", {

  project <- renv_tests_scope()
  renv_tests_scope_repos_custom(list(
    "Package: spice\nVersion: 1.0.0",
    "Package: spice\nVersion: 2.0.0"
  ))

  dish <- file.path(project, "dish")
  ensure_directory(dish)
  desc <- list(
    Package = "dish",
    Version = "1.0.0",
    Imports = "spice (>= 2.0.0)",
    Remotes = "spice@1.0.0"
  )
  renv_dcf_write(desc, file = file.path(dish, "DESCRIPTION"))
  # A repository request remains one even if the cellar supplies the
  # old version. Try both source locations and both traversal orders.
  repo <- getOption("repos")
  cellar <- renv_tests_scope_repos_custom(list("Package: spice\nVersion: 1.0.0"))
  renv_scope_envvars(RENV_PATHS_CELLAR = file.path(cellar, "src/contrib"))
  renv_tests_scope_repos_custom(list("Package: spice\nVersion: 2.0.0"))
  for (repos in list(repo, getOption("repos"))) {
    renv_scope_options(repos = repos)
    for (roots in list(c(dish, "spice"), c("spice", dish))) {
      graph <- renv_graph_init(roots, project = project)
      expect_equal(graph$spice$Version, "2.0.0")
    }
  }

})

test_that("an upgrade can strengthen the requirement on another upgrade", {

  project <- renv_tests_scope()
  repo <- renv_tests_scope_repos_custom(list("Package: spice\nVersion: 3.0.0"))
  renv_scope_envvars(RENV_PATHS_CELLAR = file.path(repo, "src/contrib"))
  renv_tests_scope_repos_custom(list(
    "Package: spice\nVersion: 2.0.0",
    "Package: sauce\nVersion: 2.0.0\nImports: spice (>= 3.0.0)",
    "Package: dish\nVersion: 1.0.0\nImports: sauce (>= 2.0.0), spice (>= 2.0.0)"
  ))

  for (package in c("sauce", "spice")) {
    path <- file.path(renv_libpaths_active(), package)
    ensure_directory(path)
    desc <- list(Package = package, Version = "1.0.0")
    renv_dcf_write(desc, file = file.path(path, "DESCRIPTION"))
  }

  graph <- renv_graph_init("dish", project = project)
  expect_equal(graph$sauce$Version, "2.0.0")
  expect_equal(graph$spice$Version, "3.0.0")

})

test_that("a broken installed description on a discarded path does not prevent upgrades", {

  project <- renv_tests_scope()
  renv_tests_scope_repos_custom(list(
    "Package: herb\nVersion: 1.0.0",
    "Package: sauce\nVersion: 2.0.0",
    "Package: dish\nVersion: 1.0.0\nImports: sauce (>= 2.0.0)"
  ))

  sauce <- file.path(renv_libpaths_active(), "sauce")
  herb <- file.path(renv_libpaths_active(), "herb")
  ensure_directory(c(sauce, herb))
  desc <- list(Package = "sauce", Version = "1.0.0", Imports = "herb")
  renv_dcf_write(desc, file = file.path(sauce, "DESCRIPTION"))
  file.create(file.path(herb, "DESCRIPTION"))
  graph <- renv_graph_init("dish", project = project)
  expect_setequal(names(graph), c("dish", "sauce"))

  # Missing versions aren't usable, either.
  writeLines("Package: sauce", file.path(sauce, "DESCRIPTION"))
  graph <- renv_graph_init("dish", project = project)
  expect_equal(graph$sauce$Version, "2.0.0")
  renv_dcf_write(desc, file = file.path(sauce, "DESCRIPTION"))
  writeLines("Imports: herb", "DESCRIPTION")
  local({
    renv_scope_options(renv.config.install.remotes = FALSE)
    graph <- renv_graph_init("dish", renv_project_remotes(project), project)
    expect_setequal(names(graph), c("dish", "sauce"))
  })

  graph <- renv_graph_init("dish", project = project)
  expect_setequal(names(graph), c("dish", "sauce"))
  expect_equal(graph$sauce$Version, "2.0.0")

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

test_that("install() follows installed versions of automatically discovered roots", {

  skip_on_cran()
  renv_tests_scope("sauce", isolated = TRUE)
  init(bare = TRUE)
  settings$use.cache(FALSE)
  renv_tests_scope_repos_custom(list(
    "Package: sauce\nVersion: 1.0.0",
    "Package: sauce\nVersion: 2.0.0\nImports: dish",
    "Package: dish\nVersion: 1.0.0\nImports: sauce"
  ))

  install("sauce@1.0.0")
  for (spec in c("sauce=sauce@2.0.0", "sauce@2.0.0")) {
    writeLines(paste("Remotes:", spec), "DESCRIPTION")
    install("dish")
    expect_equal(renv_package_version("sauce"), "1.0.0")
    remove("dish")
  }
  writeLines("Imports: dish (== 1.0.0)", "DESCRIPTION")
  install()
  expect_equal(renv_package_version("dish"), "1.0.0")
  expect_equal(renv_package_version("sauce"), "1.0.0")

  # With only a retained root, a failed import has no other packages
  # to roll back. The repair must still report the failure.
  remove("dish")
  renv_tests_scope_repos_custom(list("Package: dish\nVersion: 1.0.0"))
  path <- file.path(renv_libpaths_active(), "sauce", "DESCRIPTION")
  desc <- as.list(renv_description_read(path))
  desc$Imports <- "dish"
  renv_dcf_write(desc, file = path)
  writeLines("Imports: sauce", "DESCRIPTION")
  local_mocked_bindings(renv_graph_install_prepare = function(...) stop("cannot prepare dish"))
  expect_error(install(transactional = TRUE), "cannot prepare dish")

})

test_that("a dependency's remote is followed only if its version is needed", {

  project <- renv_tests_scope()
  renv_tests_scope_repos_custom(list(
    "Package: cumin\nVersion: 1.0.0",
    "Package: dish\nVersion: 1.0.0\nImports: sauce",
    "Package: pie\nVersion: 1.0.0\nImports: sauce, spice (>= 2.0.0)"
  ))

  sauce <- file.path(renv_libpaths_active(), "sauce")
  spice <- file.path(renv_libpaths_active(), "spice")
  remote <- file.path(project, "spice")
  ensure_directory(c(sauce, spice, remote))
  desc <- list(Package = "sauce", Version = "1.0.0", Imports = "spice", Remotes = remote)
  renv_dcf_write(desc, file = file.path(sauce, "DESCRIPTION"))
  desc <- list(Package = "spice", Version = "1.0.0")
  renv_dcf_write(desc, file = file.path(spice, "DESCRIPTION"))
  desc <- list(Package = "spice", Version = "2.0.0", Imports = "cumin")
  renv_dcf_write(desc, file = file.path(remote, "DESCRIPTION"))

  graph <- renv_graph_init("dish", project = project)
  expect_equal(graph$spice$Version, "1.0.0")
  expect_false("cumin" %in% names(graph))

  graph <- renv_graph_init("pie", project = project)
  expect_equal(graph$spice$RemoteUrl, remote)
  expect_equal(graph$spice$Version, "2.0.0")
  expect_true("cumin" %in% names(graph))

})

test_that("a compatible upgrade survives a change in its own Suggests", {

  project <- renv_tests_scope()
  repo <- renv_tests_scope_repos_custom(list("Package: spice\nVersion: 3.0.0"))
  renv_scope_envvars(RENV_PATHS_CELLAR = file.path(repo, "src/contrib"))
  renv_tests_scope_repos_custom(list(
    "Package: spice\nVersion: 1.0.0\nSuggests: garnish",
    "Package: spice\nVersion: 2.0.0\nSuggests: garnish",
    "Package: garnish\nVersion: 1.0.0\nImports: spice (>= 3.0.0)"
  ))

  # With spice 3 the stronger constraint from garnish disappears, but
  # returning to spice 2 would bring that same constraint back.
  renv_scope_binding(the, "install_dependency_fields", "Suggests")
  reads <- 0L
  local_mocked_bindings(renv_graph_description_github = function(record) {
    reads <<- reads + 1L
    list(Package = "dish", Version = "1.0.0", Imports = "spice (>= 2.0.0)")
  })
  records <- list(
    spice = renv_remotes_resolve("spice@1.0.0"),
    dish  = list(Package = "dish", Source = "GitHub", RemoteSha = "abc123")
  )
  graph <- renv_graph_init(c("spice", "dish"), records, project)
  expect_equal(graph$spice$Version, "3.0.0")
  expect_false("garnish" %in% names(graph))
  expect_equal(reads, 1L)

  # Reconsidering spice 2 introduces a conflict or a missing dependency.
  # Pepper can still return to the requested version independently.
  writeLines("Remotes: missing=owner/missing", "DESCRIPTION")
  resolve <- renv_remotes_resolve
  local_mocked_bindings(renv_remotes_resolve = function(spec, ...) {
    if (identical(spec, "missing=owner/missing")) stop("unavailable remote")
    resolve(spec, ...)
  })
  records$pepper <- renv_remotes_resolve("pepper@1.0.0")
  extras <- c("Suggests: garnish", "Imports: herb (>= 2.0.0)", "Imports: missing")
  for (extra in extras) {
    renv_tests_scope_repos_custom(list(
      "Package: spice\nVersion: 1.0.0\nSuggests: garnish",
      paste0("Package: spice\nVersion: 2.0.0\n", extra),
      "Package: garnish\nVersion: 1.0.0\nImports: spice (>= 3.0.0), pepper (>= 2.0.0)",
      "Package: pepper\nVersion: 1.0.0",
      "Package: pepper\nVersion: 2.0.0",
      "Package: herb\nVersion: 1.0.0",
      "Package: side\nVersion: 1.0.0\nImports: herb (>= 2.0.0)"
    ))
    roots <- c("spice", "dish", "pepper", if (extra == "Suggests: garnish") "side")
    graph <- renv_graph_init(roots, records, project)
    expect_equal(graph$spice$Version, "3.0.0")
    expect_equal(graph$pepper$Version, "1.0.0")
    expect_false("garnish" %in% names(graph))
  }

})

test_that("an upgrade can remove the only requirement on its own version", {

  project <- renv_tests_scope()
  renv_scope_binding(the, "install_dependency_fields", "Suggests")
  path <- file.path(renv_libpaths_active(), "sauce")
  ensure_directory(path)
  renv_dcf_write(list(Package = "sauce", Version = "1.0.0"), file = file.path(path, "DESCRIPTION"))

  # The sauce upgrade may follow from spice 2, or from an independent root.
  for (dependent in c(TRUE, FALSE)) {
    imports <- "\nImports: sauce (>= 2.0.0)"
    renv_tests_scope_repos_custom(list(
      "Package: spice\nVersion: 1.0.0\nSuggests: garnish",
      paste0("Package: spice\nVersion: 2.0.0", if (dependent) imports else ""),
      "Package: garnish\nVersion: 1.0.0\nImports: spice (>= 2.0.0)",
      "Package: sauce\nVersion: 2.0.0",
      paste0("Package: dish\nVersion: 1.0.0", if (dependent) "" else imports)
    ))
    records <- list(spice = renv_remotes_resolve("spice@1.0.0"))
    graph <- renv_graph_init(c("spice", "dish"), records, project)
    expect_equal(graph$spice$Version, "2.0.0")
    expect_equal(graph$sauce$Version, "2.0.0")
    expect_false("garnish" %in% names(graph))
  }

})

test_that("a required upgrade tries the requested source before other repositories", {

  project <- renv_tests_scope()
  renv_tests_scope_repos_custom(list(
    "Package: spice\nVersion: 2.0.0",
    "Package: sauce\nVersion: 2.0.0"
  ))
  first <- getOption("repos")[["CRAN"]]
  renv_tests_scope_repos_custom(list("Package: spice\nVersion: 3.0.0"))
  second <- getOption("repos")[["CRAN"]]
  renv_scope_options(repos = c(FIRST = first, SECOND = second))

  dish <- file.path(project, "dish")
  sauce <- file.path(renv_libpaths_active(), "sauce")
  spice <- file.path(renv_libpaths_active(), "spice")
  ensure_directory(c(dish, sauce, spice))
  desc <- list(Package = "spice", Version = "1.0.0")
  renv_dcf_write(desc, file = file.path(spice, "DESCRIPTION"))
  desc <- list(Package = "sauce", Version = "1.0.0", Imports = "spice (>= 3.0.0)")
  renv_dcf_write(desc, file = file.path(sauce, "DESCRIPTION"))

  # Only the installed sauce wants spice 3. Both the named repository
  # and the versioned remote supply the version the new sauce can use.
  for (spec in c("FIRST::spice", "spice@2.0.0")) {
    desc <- list(
      Package = "dish",
      Version = "1.0.0",
      Imports = "sauce (>= 2.0.0), spice (>= 2.0.0)",
      Remotes = spec
    )
    renv_dcf_write(desc, file = file.path(dish, "DESCRIPTION"))
    graph <- renv_graph_init(dish, project = project)
    expect_equal(graph$spice$Version, "2.0.0")
  }

})

test_that("a failed lazy project remote is reported only if still needed", {

  project <- renv_tests_scope()
  renv_tests_scope_repos_custom(list(
    "Package: dish\nVersion: 1.0.0\nImports: sauce (>= 2.0.0)",
    "Package: sauce\nVersion: 2.0.0"
  ))
  sauce <- file.path(renv_libpaths_active(), "sauce")
  ensure_directory(sauce)
  desc <- list(Package = "sauce", Version = "1.0.0", Imports = "herb")
  renv_dcf_write(desc, file = file.path(sauce, "DESCRIPTION"))
  writeLines("Remotes: herb=owner/herb", "DESCRIPTION")
  resolve <- renv_remotes_resolve
  local_mocked_bindings(renv_remotes_resolve = function(spec, ...) {
    if (identical(spec, "herb=owner/herb")) stop("unavailable herb")
    resolve(spec, ...)
  })
  graph <- renv_graph_init("dish", project = project)
  expect_setequal(names(graph), c("dish", "sauce"))
  expect_error(renv_graph_init("herb", project = project), "unavailable herb")

  # Clean restore may schedule herb for removal before the graph drops it.
  local({
    renv_scope_restore(project = project, packages = c("dish", "herb"))
    graph <- renv_graph_init("dish", project = project)
    expect_setequal(names(graph), c("dish", "sauce"))
  })

  herb <- file.path(renv_libpaths_active(), "herb")
  ensure_directory(herb)
  writeLines(c("Package: herb", "Version: 1.0.0"), file.path(herb, "DESCRIPTION"))
  renv_tests_scope_repos_custom(list(
    "Package: dish\nVersion: 1.0.0\nImports: sauce",
    "Package: pie\nVersion: 1.0.0\nImports: herb (>= 2.0.0)"
  ))
  graph <- renv_graph_init("dish", project = project)
  expect_equal(graph$herb$Version, "1.0.0")
  expect_error(renv_graph_init("pie", project = project), "unavailable herb")

  mint <- file.path(project, "mint")
  ensure_directory(mint)
  writeLines(c("Package: mint", "Version: 2.0.0"), file.path(mint, "DESCRIPTION"))
  writeLines(paste0("Remotes: herb=", mint), "DESCRIPTION")
  expect_error(renv_graph_init("pie", project = project), "herb.*mint")

})

test_that("rebuilding the graph reuses a resolved remote specification", {

  project <- renv_tests_scope()
  renv_tests_scope_repos_custom(list("Package: sauce\nVersion: 2.0.0"))
  sauce <- file.path(renv_libpaths_active(), "sauce")
  dish <- file.path(project, "dish")
  ensure_directory(c(sauce, dish))
  desc <- list(Package = "sauce", Version = "1.0.0")
  renv_dcf_write(desc, file = file.path(sauce, "DESCRIPTION"))
  desc <- list(
    Package = "dish",
    Version = "1.0.0",
    Imports = "sauce (>= 2.0.0), spice",
    Remotes = "owner/spice"
  )
  renv_dcf_write(desc, file = file.path(dish, "DESCRIPTION"))
  calls <- 0L
  resolve <- renv_remotes_resolve
  local_mocked_bindings(
    renv_remotes_resolve = function(spec, ...) {
      if (!identical(spec, "owner/spice"))
        return(resolve(spec, ...))
      calls <<- calls + 1L
      if (calls > 1L) stop("remote unavailable")
      list(Package = "spice", Version = "1.0.0", Source = "GitHub", RemoteSha = "abc123")
    },
    renv_graph_description_github = function(record) record
  )
  graph <- renv_graph_init(dish, project = project)
  expect_equal(graph$spice$RemoteSha, "abc123")
  expect_equal(calls, 1L)

})

test_that("the installer applies the upgrade that broke a Suggests cycle", {

  skip_on_cran()
  renv_tests_scope("spice", isolated = TRUE)
  init(bare = TRUE)
  settings$use.cache(FALSE)
  renv_tests_scope_repos_custom(list(
    "Package: sesame\nVersion: 1.0.0",
    "Package: cumin\nVersion: 1.0.0",
    "Package: spice\nVersion: 1.0.0\nImports: sesame\nSuggests: garnish",
    "Package: spice\nVersion: 2.0.0\nImports: cumin",
    "Package: garnish\nVersion: 1.0.0\nImports: spice (>= 2.0.0)"
  ))

  install("spice@1.0.0")
  remove("sesame")
  install(dependencies = c("Suggests", "Config/Needs/protein"))
  expect_equal(renv_package_version("spice"), "2.0.0")
  expect_true(renv_package_installed("cumin"))
  expect_false(renv_package_installed("garnish"))
  expect_false(renv_package_installed("sesame"))

})

test_that("a partial clean restore resolves dependencies after scheduled removals", {

  skip_on_cran()
  project <- renv_tests_scope(isolated = TRUE)
  init(bare = TRUE)
  settings$use.cache(FALSE)
  renv_tests_scope_repos_custom(list("Package: sauce\nVersion: 1.0.0"))
  install("sauce")
  renv_tests_scope_repos_custom(list(
    "Package: herb\nVersion: 1.0.0",
    "Package: sauce\nVersion: 2.0.0\nImports: herb",
    "Package: dish\nVersion: 1.0.0\nImports: sauce"
  ))
  lockfile <- renv_lockfile_init(project)
  lockfile$Packages$dish <- renv_remotes_resolve("dish@1.0.0")
  renv_lockfile_write(lockfile, "renv.lock")

  restore(packages = "dish", clean = TRUE, retry = FALSE, prompt = FALSE)
  expect_equal(renv_package_version("dish"), "1.0.0")
  expect_equal(renv_package_version("sauce"), "2.0.0")
  expect_true(renv_package_installed("herb"))

})

test_that("sequential retrieval installs the selected upgrade in the first library", {

  skip_on_cran()
  project <- renv_tests_scope(isolated = TRUE)
  init(bare = TRUE)
  settings$use.cache(FALSE)
  renv_tests_scope_repos_custom(list("Package: spice\nVersion: 2.0.0"))
  first <- getOption("repos")[["CRAN"]]
  renv_tests_scope_repos_custom(list(
    "Package: spice\nVersion: 1.0.0",
    "Package: spice\nVersion: 3.0.0",
    "Package: sauce\nVersion: 1.0.0\nImports: spice",
    "Package: dish\nVersion: 1.0.0\nImports: sauce, spice (>= 2.0.0)"
  ))
  second <- getOption("repos")[["CRAN"]]
  renv_scope_options(repos = c(FIRST = first, SECOND = second))
  later <- file.path(project, "later")
  sauce <- file.path(renv_libpaths_active(), "sauce")
  ensure_directory(later)
  install("sauce")
  remove("spice")
  install("spice@2.0.0", library = later)
  urls <- renv_graph_urls
  local_mocked_bindings(renv_graph_urls = function(descriptions) {
    info <- urls(descriptions)
    info$spice <- NULL
    info
  })

  # First install spice from scratch, then replace an older copy in
  # the project library with and without a matching copy later on.
  file <- file.path(sauce, "DESCRIPTION")
  desc <- as.list(renv_description_read(file))
  desc$Remotes <- "FIRST::spice"
  renv_dcf_write(desc, file = file)
  install("dish")
  expect_equal(renv_package_version("spice"), "2.0.0")
  for (spec in c("FIRST::spice", "spice@2.0.0")) {
    install("spice@1.0.0")
    desc$Remotes <- spec
    renv_dcf_write(desc, file = file)
    install("dish")
    expect_equal(renv_package_version("spice"), "2.0.0")
    renv_scope_libpaths(c(renv_libpaths_all(), later))
  }

})

test_that("restore follows the compatible installed copy of an excluded package", {

  skip_on_cran()
  project <- renv_tests_scope(isolated = TRUE)
  init(bare = TRUE)
  settings$use.cache(FALSE)
  renv_tests_scope_repos_custom(list(
    "Package: spice\nVersion: 1.0.0",
    "Package: spice\nVersion: 2.0.0\nImports: herb",
    "Package: spice\nVersion: 3.0.0",
    "Package: cumin\nVersion: 1.0.0",
    "Package: herb\nVersion: 1.0.0",
    "Package: dish\nVersion: 1.0.0\nImports: spice (== 2.0.0)"
  ))
  install("spice@2.0.0")
  lockfile <- renv_lockfile_init(project)
  lockfile$Packages$dish <- renv_remotes_resolve("dish@1.0.0")
  lockfile$Packages$spice <- renv_remotes_resolve("spice@1.0.0")
  # Only the lockfile copy depends on cumin.
  lockfile$Packages$spice$Depends <- list(cumin = "*")
  renv_lockfile_write(lockfile, "renv.lock")
  for (pkgs in list(NULL, "dish")) {
    remove("herb")
    restore(packages = pkgs, exclude = "spice", prompt = FALSE, retry = FALSE)
    expect_equal(renv_package_version("spice"), "2.0.0")
    expect_true(renv_package_installed("herb"))
    expect_false(renv_package_installed("cumin"))
    remove("dish")
  }

})

test_that("a successful remote lookup replaces an earlier failure", {

  project <- renv_tests_scope()
  renv_tests_scope_repos_custom(list(
    "Package: dish\nVersion: 1.0.0\nImports: herb",
    "Package: pie\nVersion: 1.0.0\nImports: herb",
    "Package: herb\nVersion: 1.0.0\nImports: spice",
    "Package: spice\nVersion: 1.0.0"
  ))
  writeLines("Remotes: herb=owner/herb", "DESCRIPTION")
  resolve <- renv_remotes_resolve
  first <- TRUE
  local_mocked_bindings(renv_remotes_resolve = function(spec, ...) {
    if (!identical(spec, "herb=owner/herb"))
      return(resolve(spec, ...))
    if (first) {
      first <<- FALSE
      stop("unavailable herb")
    }
    resolve("herb")
  })
  graph <- renv_graph_init(c("dish", "pie"), project = project)
  expect_setequal(names(graph), c("dish", "pie", "herb", "spice"))

})

test_that("loading a retained dependency does not need its build dependencies", {

  dish <- list(Imports = "sauce", LinkingTo = "pepper")
  sauce <- list(Imports = "herb", LinkingTo = "dish")
  graph <- renv_graph_adjacency(
    list(dish = dish, herb = list(), pepper = list()),
    external = list(sauce = sauce)
  )
  expect_equal(graph$indegree[["dish"]], 2L)
  expect_equal(graph$indegree[["herb"]], 0L)

  graph <- renv_graph_adjacency(
    list(dish = list(LinkingTo = "sauce")),
    external = list(sauce = list(Imports = "dish"))
  )
  expect_equal(graph$indegree[["dish"]], 0L)

})

test_that("a selected replacement can change source at the same version", {

  project <- renv_tests_scope()
  renv_scope_restore(project = project, packages = "dish")
  renv_scope_binding(the, "install_dependency_fields", "Suggests")
  renv_tests_scope_repos_custom(list(
    "Package: dish\nVersion: 1.0.0\nImports: spice",
    "Package: garnish\nVersion: 1.0.0\nImports: spice (>= 2.0.0)"
  ))
  spice <- file.path(renv_libpaths_active(), "spice")
  local <- file.path(project, "spice")
  ensure_directory(c(spice, local))
  desc <- list(Package = "spice", Version = "1.0.0")
  renv_dcf_write(desc, file = file.path(local, "DESCRIPTION"))
  desc$Suggests <- "garnish"
  renv_dcf_write(desc, file = file.path(spice, "DESCRIPTION"))
  writeLines(paste("Remotes:", local), "DESCRIPTION")

  graph <- renv_graph_init(c("dish", "spice"), project = project)
  expect_null(graph$garnish)
  expect_equal(graph$spice$RemoteUrl, local)
  expect_true(renv_graph_needs_update("spice", graph$spice, renv_graph_requirements(graph)))

})

test_that("a failed clean restore keeps a still-required package", {

  skip_on_cran()
  project <- renv_tests_scope(isolated = TRUE)
  init(bare = TRUE)
  settings$use.cache(FALSE)
  renv_scope_options(renv.config.install.transactional = TRUE)
  renv_tests_scope_repos_custom(list(
    "Package: dish\nVersion: 1.0.0\nImports: sauce",
    "Package: sauce\nVersion: 1.0.0\nImports: herb",
    "Package: herb\nVersion: 1.0.0"
  ))
  install("dish")
  lockfile <- snapshot(type = "all", lockfile = NULL)
  lockfile$Packages$herb <- NULL
  lockfile$Packages$sauce$Imports <- NULL
  renv_lockfile_write(lockfile, "renv.lock")

  local_mocked_bindings(renv_graph_install_prepare = function(...) stop("cannot prepare herb"))
  expect_error(
    restore(packages = "dish", exclude = "sauce", clean = TRUE, prompt = FALSE, retry = FALSE),
    "failed to install .herb."
  )
  expect_equal(renv_package_version("herb"), "1.0.0")

})

test_that("compatible requests can be restored together after an upgrade", {

  project <- renv_tests_scope()
  renv_tests_scope_repos_custom(list(
    "Package: spice\nVersion: 1.0.0\nImports: herb (== 1.0.0)",
    "Package: spice\nVersion: 2.0.0\nImports: herb (>= 2.0.0)",
    "Package: pepper\nVersion: 1.0.0\nImports: herb (== 1.0.0)",
    "Package: pepper\nVersion: 2.0.0\nImports: herb (>= 2.0.0)",
    "Package: herb\nVersion: 1.0.0",
    "Package: herb\nVersion: 2.0.0",
    "Package: sauce\nVersion: 2.0.0",
    "Package: dish\nVersion: 1.0.0\nImports: sauce (>= 2.0.0)"
  ))
  sauce <- file.path(renv_libpaths_active(), "sauce")
  ensure_directory(sauce)
  desc <- list(Package = "sauce", Version = "1.0.0", Imports = "spice (>= 2.0.0), pepper (>= 2.0.0)")
  renv_dcf_write(desc, file = file.path(sauce, "DESCRIPTION"))
  packages <- c("spice", "pepper", "herb")
  records <- lapply(paste0(packages, "@1.0.0"), renv_remotes_resolve)
  names(records) <- packages
  graph <- renv_graph_init(c("dish", packages), records, project)
  for (package in packages)
    expect_equal(graph[[package]]$Version, "1.0.0")

})
