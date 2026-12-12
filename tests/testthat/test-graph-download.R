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
  downloads$egg$url <- paste0(prefix, utils::URLencode(normalizePath(broken, winslash = "/")))
  downloads$egg$destfile <- sub("\\.tar\\.gz$", ".zip", downloads$egg$destfile)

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
      stop("archive unavailable")
    }
  )

  records <- renv_graph_install(descriptions)
  expect_equal(fallback, "egg")
  expect_equal(names(records), "bread")
  expect_true(file.exists(downloads$bread$destfile))
  expect_false(file.exists(downloads$egg$destfile))
  expect_false(file.exists(renv_retrieve_path_retype(downloads$egg$destfile, "binary")))
  expect_length(list.files(dirname(downloads$egg$destfile), pattern = "^renv-staging-"), 0L)
})
