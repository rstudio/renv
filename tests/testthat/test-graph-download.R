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

test_that("a failed download blocks dependents through an installed package", {
  skip_on_cran()
  skip_if(getRversion() < "4.0")

  renv_tests_scope(isolated = TRUE)
  renv_scope_options(renv.config.cache.enabled = FALSE)
  install("toast")
  remove("bread")

  # breakfast needs toast, which is already installed but can't load
  # without bread. simulate a successful transfer of an unreadable archive
  descriptions <- renv_graph_init("breakfast")
  renv_scope_restore(
    project  = getwd(),
    library  = renv_libpaths_active(),
    packages = "breakfast"
  )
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
  expect_setequal(attr(records, "failed"), c("bread", "breakfast"))
  expect_equal(attr(records, "blocked"), "breakfast")
})

test_that("installed packages do not propagate build-only dependencies", {
  skip_on_cran()
  renv_tests_scope(isolated = TRUE)
  renv_scope_options(renv.config.cache.enabled = FALSE)

  # toast depends on bread. an installed bread which used toast's headers
  # to build does not need toast to load
  install("bread")
  path <- file.path(renv_libpaths_active(), "bread", "DESCRIPTION")
  cat("LinkingTo: toast\n", file = path, append = TRUE)

  install("toast")
  expect_true(renv_package_installed("toast"))
})

test_that("an unreadable earlier copy of an installed package is skipped", {
  skip_on_cran()
  renv_tests_scope(isolated = TRUE)
  renv_scope_options(renv.config.cache.enabled = FALSE)
  install("egg")

  library <- renv_scope_tempfile("renv-broken-library-")
  ensure_directory(file.path(library, "egg"))
  writeLines("invalid", file.path(library, "egg", "DESCRIPTION"))
  renv_scope_libpaths(c(library, .libPaths()))
  renv_scope_restore(project = getwd(), library = library, packages = "bread")

  records <- renv_graph_install(renv_graph_init(c("bread", "egg")))
  expect_identical(names(records), "bread")
})
