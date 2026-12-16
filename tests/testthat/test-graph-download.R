test_that("graph install publishes only readable downloaded archives", {
  renv_tests_scope(isolated = TRUE)
  renv_scope_options(
    renv.config.cache.enabled = FALSE,
    renv.config.install.jobs = 1L,
    renv.config.install.transactional = FALSE
  )

  descriptions <- renv_graph_init(c("bread", "egg"))
  downloads <- renv_graph_urls(descriptions)
  broken <- renv_scope_tempfile("renv-broken-", fileext = ".zip")
  writeLines("incomplete transfer", broken)
  prefix <- if (renv_platform_windows()) "file:///" else "file://"
  original <- renv_url_local_path(downloads$egg$url)
  downloads$egg$url <- paste0(prefix, utils::URLencode(normalizePath(broken, winslash = "/")))
  downloads$egg$destfile <- sub("\\.tar\\.gz$", ".zip", downloads$egg$destfile)

  # a usable copy in the cache should survive a failed transfer
  target <- downloads$egg$destfile
  ensure_parent_directory(target)
  expect_true(file.copy(original, target))

  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_graph_urls",
    replacement = function(descriptions) downloads
  )
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_download_parallel_method",
    replacement = function() {
      renv_download_parallel_supported_libcurl() %||% "sequential"
    }
  )

  fallback <- character()
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_retrieve_impl_one",
    replacement = function(package) {
      fallback <<- c(fallback, package)
      # returning without an install record must also discard the failed download
      NULL
    }
  )

  records <- renv_graph_install(descriptions)
  expect_equal(fallback, "egg")
  expect_equal(attr(records, "failed"), "egg")
  expect_equal(attr(records, "reasons")[["egg"]], "failed to download")
  expect_equal(names(records), "bread")
  expect_true(file.exists(downloads$bread$destfile))
  expect_identical(unname(tools::md5sum(target)), unname(tools::md5sum(original)))
  expect_true(renv_download_check_archive(target))
  expect_false(file.exists(renv_retrieve_path_retype(downloads$egg$destfile, "binary")))
  expect_length(list.files(dirname(downloads$egg$destfile), pattern = "^renv-staging-"), 0L)
})

test_that("restore retries blocked dependents at their locked versions after a bad download", {
  skip_on_cran()
  skip_if(getRversion() < "4.0")

  project <- renv_tests_scope("toast", isolated = TRUE)
  renv_scope_options(
    renv.config.cache.enabled = FALSE,
    renv.config.install.jobs = 1L,
    renv.config.install.transactional = TRUE,
    renv.index.enabled = FALSE
  )

  # leave the index intact but break the archive for the locked version
  repo <- renv_tests_scope_repos_custom(c(
    "Package: bread\nVersion: 0.1.0",
    "Package: bread\nVersion: 1.0.0",
    "Package: toast\nVersion: 0.1.0\nImports: bread",
    "Package: toast\nVersion: 1.0.0\nImports: bread"
  ))
  writeLines("broken", file.path(repo, "src/contrib/bread_0.1.0.tar.gz"))

  record <- function(package) {
    list(Package = package, Version = "0.1.0", Source = "Repository", Repository = "CRAN")
  }
  lockfile <- renv_lockfile_init(project)
  lockfile$Packages <- list(bread = record("bread"), toast = record("toast"))

  # force the replacement through sequential retrieval too. the failed
  # retrieval of the locked version must not suppress this new attempt
  urls <- renv_graph_urls
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_graph_urls",
    replacement = function(descriptions) {
      plan <- urls(descriptions)
      if (identical(descriptions$bread$Version, "1.0.0"))
        plan$bread <- NULL
      plan
    }
  )

  # only bread needs a newer version. neither the parallel downloader nor
  # its sequential fallback should publish the unreadable archive
  restore(lockfile = lockfile, prompt = FALSE, retry = TRUE)
  expect_equal(renv_package_version("bread"), "1.0.0")
  expect_equal(renv_package_version("toast"), "0.1.0")
  for (tree in c(renv_paths_source(), renv_paths_binary()))
    expect_length(list.files(tree, pattern = "bread_0.1.0", recursive = TRUE), 0L)
})

test_that("a failed fallback corrects streamed progress and blocks dependents", {
  skip_on_cran()
  skip_if(getRversion() < "4.0")

  renv_tests_scope(isolated = TRUE)
  renv_scope_options(renv.config.cache.enabled = FALSE)

  # breakfast depends on toast which depends on bread. simulate a successful
  # transfer of an unreadable bread archive, then a failed fallback
  descriptions <- renv_graph_init("breakfast")
  renv_scope_envvars(TESTTHAT = NULL, CI = "true")
  renv_scope_options(renv.verbose = TRUE)
  download <- renv_download_parallel
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_download_parallel",
    replacement = function(urls, destfiles, types, callback, ...) {
      callback(destfiles[["bread"]], "200", 7, 1, "0", "")
      result <- download(urls, destfiles, types, ...)
      result[["bread"]] <- NA_character_
      result
    }
  )
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_retrieve_impl_one",
    replacement = function(package) stop("archive unavailable")
  )

  output <- capture.output(records <- renv_graph_install(descriptions))
  expect_true(any(grepl(boo("bread"), output, fixed = TRUE)))
  expect_setequal(attr(records, "failed"), c("bread", "toast", "breakfast"))
  expect_setequal(attr(records, "blocked"), c("toast", "breakfast"))
})

test_that("a repository fallback keeps the selected version and repository", {
  skip_on_cran()
  renv_tests_scope(isolated = TRUE)
  renv_scope_options(renv.config.cache.enabled = FALSE)
  first <- renv_tests_scope_repos_custom("Package: bread\nVersion: 1.0.0")
  firsturl <- unname(getOption("repos"))
  second <- renv_tests_scope_repos_custom("Package: bread\nVersion: 2.0.0")
  secondurl <- unname(getOption("repos"))
  renv_scope_options(repos = c(FIRST = firsturl, SECOND = secondurl))

  # the request pins a repository but leaves the version to the graph
  request <- list(Package = "bread", Source = "Repository", Repository = "FIRST")
  descriptions <- renv_graph_init("bread", records = list(bread = request))
  expect_equal(descriptions$bread$Version, "1.0.0")

  # the parallel transfer fails. a new lookup for the latest version
  # across all repositories would now return 2.0.0
  writeLines("broken", file.path(first, "broken.tar.gz"))
  plan <- renv_graph_urls(descriptions)
  plan$bread$url <- file.path(firsturl, "broken.tar.gz")
  renv_scope_binding(asNamespace("renv"), "renv_graph_urls", function(descriptions) plan)

  records <- renv_graph_install(descriptions)
  expect_equal(records$bread$Version, "1.0.0")
  desc <- renv_description_read(package = "bread")
  expect_equal(desc$Version, "1.0.0")
  expect_equal(desc$RemoteRepos, firsturl)
  expect_equal(desc$RemoteReposName, "FIRST")

  # even a version-specific URL can return an unexpected package version
  cached <- records$bread$Path
  before <- tools::md5sum(cached)
  remove("bread")
  file.copy(
    file.path(second, "src/contrib/bread_2.0.0.tar.gz"),
    file.path(first, "src/contrib/bread_1.0.0.tar.gz"),
    overwrite = TRUE
  )
  records <- renv_graph_install(descriptions)
  expect_equal(attr(records, "failed"), "bread")
  expect_false(renv_package_installed("bread"))
  expect_identical(tools::md5sum(cached), before)
  expect_equal(renv_description_read(cached)$Version, "1.0.0")
})

test_that("an installed cache hit needs only its runtime dependencies", {
  descriptions <- list(
    breakfast = list(Package = "breakfast", Imports = "toast"),
    bread = list(Package = "bread")
  )

  # bread failed to download. breakfast can still be built if only the
  # cached toast needed bread's headers when it was built
  cached <- list(toast = list(Package = "toast", LinkingTo = "bread"))
  graph <- renv_graph_adjacency(descriptions, external = cached)
  expect_equal(graph$indegree[["breakfast"]], 0L)
  cached$toast$Imports <- "bread"
  graph <- renv_graph_adjacency(descriptions, external = cached)
  expect_equal(graph$indegree[["breakfast"]], 1L)

  # needing only toast's headers does not require loading toast
  descriptions$breakfast <- list(Package = "breakfast", LinkingTo = "toast")
  graph <- renv_graph_adjacency(descriptions, external = cached)
  expect_equal(graph$indegree[["breakfast"]], 0L)
  descriptions$toast <- cached$toast
  graph <- renv_graph_adjacency(descriptions)
  expect_equal(graph$indegree[["breakfast"]], 1L)
})

test_that("URL fallback cannot replace a locked version with another version", {
  skip_on_cran()
  renv_tests_scope(isolated = TRUE)
  renv_scope_options(renv.config.cache.enabled = FALSE)
  repo <- renv_tests_scope_repos_custom("Package: bread\nVersion: 2.0.0")
  url <- file.path(unname(getOption("repos")), "src/contrib/bread_2.0.0.tar.gz")
  record <- list(Package = "bread", Version = "1.0.0", Source = "URL", RemoteUrl = url)
  descriptions <- list(bread = record)
  plan <- renv_graph_urls(descriptions)
  writeLines("broken", file.path(repo, "broken.tar.gz"))
  plan$bread$url <- file.path(unname(getOption("repos")), "broken.tar.gz")
  renv_scope_binding(asNamespace("renv"), "renv_graph_urls", function(descriptions) plan)

  records <- renv_graph_install(descriptions)
  expect_equal(attr(records, "failed"), "bread")
  expect_false(renv_package_installed("bread"))
  expect_false(file.exists(plan$bread$destfile))
})

test_that("a binary installs without its unavailable build-only headers", {
  skip_on_cran()
  skip_if(getRversion() < "4.0")
  skip_if(identical(.Platform$pkgType, "source"))
  renv_tests_scope(isolated = TRUE)
  renv_scope_binding(the, "install_pkg_type", "binary")
  renv_scope_options(
    pkgType = .Platform$pkgType,
    renv.config.cache.enabled = FALSE,
    renv.config.install.transactional = FALSE
  )

  descriptions <- renv_graph_init(c("bread", "egg"))
  descriptions$egg$LinkingTo <- "bread"
  plan <- renv_graph_urls(descriptions)
  plan$bread <- NULL
  renv_scope_binding(asNamespace("renv"), "renv_graph_urls", function(descriptions) plan)
  renv_scope_binding(asNamespace("renv"), "renv_retrieve_impl_one", function(package) {
    stop("headers unavailable")
  })

  records <- renv_graph_install(descriptions)
  expect_equal(names(records), "egg")
  expect_equal(attr(records, "failed"), "bread")
})

test_that("installation keeps the version resolved from a later archive", {
  skip_on_cran()
  renv_tests_scope(isolated = TRUE)
  repo <- renv_tests_scope_repos_custom(c(
    "Package: bread\nVersion: 1.0.0\nImports: stats",
    "Package: bread\nVersion: 2.0.0\nImports: utils",
    "Package: bread\nVersion: 3.0.0"
  ))

  # FIRST lists a live 3.0.0 and serves 2.0.0 for 1.0.0. only SECOND
  # actually serves 1.0.0, so use it for resolution and installation
  contrib <- file.path(repo, "src/contrib")
  first <- renv_tests_archive_repo("bread", "1.0.0", file.path(contrib, "bread_2.0.0.tar.gz"))
  second <- renv_tests_archive_repo("bread", "1.0.0", file.path(contrib, "bread_1.0.0.tar.gz"))
  live <- file.path(first$path, "src/contrib")
  file.copy(file.path(contrib, "bread_3.0.0.tar.gz"), live)
  tools::write_PACKAGES(live, type = "source")
  tools::write_PACKAGES(file.path(second$path, "src/contrib"), type = "source")
  renv_scope_options(
    repos = c(FIRST = first$url, SECOND = second$url),
    renv.config.cache.enabled = FALSE,
    renv.config.crandb.enabled = FALSE,
    pkgType = "source"
  )

  record <- list(Package = "bread", Version = "1.0.0", Source = "Repository")
  descriptions <- renv_graph_init("bread", records = list(bread = record))
  expect_equal(descriptions$bread$Imports, "stats")
  cached <- renv_retrieve_path(record)
  expect_equal(renv_description_read(cached)$Version, "1.0.0")

  # simulate HTTP repositories reporting the same Content-Length. the
  # validated copy from SECOND must not count as a transfer from FIRST
  local_mocked_bindings(
    renv_download_local = function(...) FALSE,
    renv_download_size = function(...) file.size(cached),
    renv_download_impl = function(url, destfile, ...) {
      if (file.copy(renv_url_local_path(url), destfile)) 0L else 1L
    }
  )
  records <- renv_graph_install(descriptions)
  expect_equal(records$bread$Version, "1.0.0")
  expect_equal(renv_package_version("bread"), "1.0.0")
  expect_equal(renv_description_read(cached)$Version, "1.0.0")
  expect_equal(renv_description_read(package = "bread")$RemoteReposName, "SECOND")
})

test_that("a rejected archive cannot be reselected at installation", {
  skip_on_cran()
  renv_tests_scope(isolated = TRUE)
  tarball <- file.path(renv_tests_repopath(), "src/contrib/bread_1.0.0.tar.gz")
  archive <- renv_tests_archive_repo("bread", "0.1.0", tarball)
  repos <- c(ARCHIVED = archive$url)
  renv_scope_options(
    repos = repos,
    renv.config.cache.enabled = FALSE,
    renv.config.crandb.enabled = FALSE,
    renv.install.allowArchivedPackages = TRUE,
    pkgType = "source"
  )
  latest <- renv_available_packages_latest_archive("bread", type = "source", repos = repos)
  local_mocked_bindings(
    renv_available_packages_entry = function(...) stop("no live entry"),
    renv_available_packages_latest = function(...) latest
  )
  record <- list(Package = "bread", Version = "0.1.0", Source = "Repository")
  descriptions <- renv_graph_init("bread", records = list(bread = record))
  cached <- renv_retrieve_path(record)
  expect_false(file.exists(cached))

  records <- renv_graph_install(descriptions)
  expect_equal(attr(records, "failed"), "bread")
  expect_false(renv_package_installed("bread"))
  expect_false(file.exists(cached))

  # without an archive index the same record goes straight to sequential
  # retrieval. a mislabeled archive shouldn't replace an existing good copy
  local_mocked_bindings(renv_available_packages_latest = function(...) stop("not indexed"))
  good <- file.path(renv_tests_repopath(), "src/contrib/Archive/bread/bread_0.1.0.tar.gz")
  expect_true(file.copy(good, cached, overwrite = TRUE))
  records <- renv_graph_install(descriptions)
  expect_equal(attr(records, "failed"), "bread")
  expect_equal(renv_description_read(cached)$Version, "0.1.0")
})

test_that("binary-only retries do not build a source package", {
  skip_on_cran()
  skip_if(identical(.Platform$pkgType, "source"))
  renv_tests_scope(isolated = TRUE)
  repo <- renv_tests_scope_repos_custom("Package: bread\nVersion: 1.0.0")
  bincontrib <- paste0(repo, contrib.url("", type = "binary"))
  ensure_directory(bincontrib)
  files <- list.files(
    paste0(renv_tests_repopath(), contrib.url("", type = "binary")),
    pattern = "^(PACKAGES|bread_)",
    full.names = TRUE
  )
  expect_true(all(file.copy(files, bincontrib)))
  binary <- grep("^bread_", basename(files), value = TRUE)
  expect_length(binary, 1L)
  writeLines("broken", file.path(bincontrib, binary))
  renv_scope_options(
    renv.config.cache.enabled = FALSE,
    install.packages.check.source = "yes"
  )

  request <- list(Package = "bread", Source = "Repository")
  for (type in list("binary", "both", NULL)) local({
    renv_scope_binding(the, "install_pkg_type", type)
    renv_scope_options(pkgType = type %||% "both")
    descriptions <- renv_graph_init("bread", records = list(bread = request))
    expect_equal(renv_graph_urls(descriptions)$bread$pkgtype, "binary")
    records <- renv_graph_install(descriptions)
    if (identical(type, "binary")) {
      expect_equal(attr(records, "failed"), "bread")
      expect_false(renv_package_installed("bread"))
    } else {
      expect_equal(names(records), "bread")
      expect_equal(renv_package_version("bread"), "1.0.0")
      remove("bread")
    }
  })
})
