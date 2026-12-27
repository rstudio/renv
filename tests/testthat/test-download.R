
test_that("we avoid downloading files twice", {
  skip_on_cran()

  if (!renv_download_method() %in% c("curl", "wget"))
    skip("required downloader not available")

  url <- "https://cloud.r-project.org/src/contrib/Archive/sourcetools/sourcetools_0.1.0.tar.gz"
  destfile <- renv_scope_tempfile("renv-download-", fileext = ".tar.gz")

  # download once and check file metadata
  download(url, destfile, quiet = TRUE)
  before <- renv_file_info(destfile)$mtime

  # download again and check the file info hasn't changed
  download(url, destfile, quiet = TRUE)
  after <- renv_file_info(destfile)$mtime

  # check that they're the same.
  expect_identical(before, after)

})

test_that("an up-to-date copy of a file at an alternate path is used as-is", {

  url <- "https://example.com/file.txt"
  destfile <- renv_scope_tempfile("renv-download-", fileext = ".txt")
  alternate <- renv_scope_tempfile("renv-download-", fileext = ".txt")
  writeLines("an earlier download", con = alternate)

  # the size the server reports for the file, and what it then sends
  size <- file.size(alternate)
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_download_size",
    replacement = function(url, type = NULL, headers = NULL) size
  )

  downloads <- 0L
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_download_impl",
    replacement = function(url, destfile, ...) {
      downloads <<- downloads + 1L
      writeLines("a newer, longer download", con = destfile)
      0L
    }
  )

  # a copy matching the server's is returned, with nothing downloaded
  path <- download(url, destfile, quiet = TRUE, alternates = alternate)
  expect_equal(path, alternate)
  expect_equal(downloads, 0L)
  expect_false(file.exists(destfile))

  # a stale copy is left alone, and the file downloaded to 'destfile'
  size <- size + 1
  path <- download(url, destfile, quiet = TRUE, alternates = alternate)
  expect_equal(path, destfile)
  expect_equal(downloads, 1L)
  expect_equal(readLines(destfile), "a newer, longer download")
  expect_equal(readLines(alternate), "an earlier download")

  # the stand-in for the parallel downloaders uses such a copy as well,
  # leaving the file where its caller will look for it
  unlink(destfile)
  size <- file.size(alternate)
  ok <- renv_download_parallel_sequential(
    urls       = c(file = url),
    destfiles  = destfile,
    types      = "unknown",
    alternates = list(alternate)
  )

  expect_true(ok[["file"]])
  expect_equal(downloads, 1L)
  expect_equal(readLines(destfile), "an earlier download")

  # if that copy can't be put there, the download is reported as failed
  missing <- file.path(tempdir(), "no-such-directory", "file.txt")
  ok <- renv_download_parallel_sequential(
    urls       = c(file = url),
    destfiles  = missing,
    types      = "unknown",
    alternates = list(alternate)
  )

  expect_false(ok[["file"]])
  expect_equal(downloads, 1L)

})

test_that("we can successfully tweak the user agent string", {

  utils <- asNamespace("utils")

  ok <-
    is.function(utils$makeUserAgent) &&
    identical(formals(utils$makeUserAgent), pairlist(format = TRUE))

  if (!ok)
    return(NULL)

  headers <- c("Key" = "Value")

  before <- utils$makeUserAgent
  expect_true(renv_download_default_agent_scope_impl(headers = headers))
  after <- utils$makeUserAgent

  expect_identical(
    paste0(before(format = TRUE), "Key: Value\r\n"),
    after(format = TRUE)
  )

  expect_identical(before(format = FALSE), after(format = FALSE))

})

test_that("renv_download_default_agent_scope_impl resets itself", {

  before <- asNamespace("utils")$makeUserAgent
  local(renv_download_default_agent_scope_impl(c("Key" = "Value")))
  expect_equal(asNamespace("utils")$makeUserAgent, before)

})


test_that("we can successfully download files with different downloaders", {
  skip_on_cran()
  skip_on_os("windows")

  # download a small sample file
  url <- "https://cloud.r-project.org/src/base/THANKS"
  destfile <- renv_scope_tempfile("r-thanks-")
  method <- renv_download_method()
  download.file(url, destfile = destfile, quiet = TRUE, method = method)
  thanks <- readLines(destfile)

  if (nzchar(Sys.which("curl"))) local({
    renv_scope_envvars(RENV_DOWNLOAD_FILE_METHOD = "curl")
    destfile <- renv_scope_tempfile("r-curl-thanks-")
    download(url, destfile, quiet = TRUE)
    expect_equal(readLines(destfile), thanks)
  })

  if (renv_platform_windows()) local({
    renv_scope_envvars(RENV_DOWNLOAD_FILE_METHOD = "wininet")
    destfile <- renv_scope_tempfile("r-wininet-thanks-")
    download(url, destfile, quiet = TRUE)
    expect_equal(readLines(destfile), thanks)
  })

  if (capabilities("libcurl") %||% FALSE) local({
    renv_scope_envvars(RENV_DOWNLOAD_FILE_METHOD = "libcurl")
    destfile <- renv_scope_tempfile("r-libcurl-thanks-")
    download(url, destfile, quiet = TRUE)
    expect_equal(readLines(destfile), thanks)
  })

  # TODO: fails on winbuilder
  # if (nzchar(Sys.which("wget"))) local({
  #   renv_scope_envvars(RENV_DOWNLOAD_FILE_METHOD = "wget")
  #   destfile <- renv_scope_tempfile("r-wget-thanks-")
  #   download(url, destfile, quiet = TRUE)
  #   expect_equal(readLines(destfile), thanks)
  # })

})

test_that("downloads work with file URIs", {

  renv_tests_scope()

  repos <- getOption("repos")[["CRAN"]]
  url <- file.path(repos, "src/contrib/PACKAGES")

  destfile <- renv_scope_tempfile("packages-")
  download(url, destfile = destfile)

  expect_true(file.exists(!!destfile))

})

test_that("downloads work with UNC paths on Windows", {
  skip_on_cran()
  skip_if_not(renv_platform_windows())

  renv_tests_scope()

  # get path to repos PACKAGES file
  repos <- getOption("repos")[["CRAN"]]
  base <- sub("^file:/*", "", repos)
  url <- file.path(base, "src/contrib/PACKAGES")
  norm <- renv_path_normalize(url)

  # create server-style path to localhost
  unc <- sub("^([a-zA-Z]):", "//localhost/\\1$", norm)
  expect_true(file.exists(unc))

  destfile <- renv_scope_tempfile("packages-")

  urls <- c(unc, paste0("file:", unc))
  for (url in urls) {
    download(unc, destfile)
    expect_true(file.exists(destfile))
    unlink(destfile)
  }

})

test_that("we can check that a URL is available", {
  skip_on_cran()
  skip_if_not_installed("webfakes")

  app <- webfakes::new_app_process(webfakes::httpbin_app())

  url <- paste0(app$url(), "/bytes/100")
  expect_true(renv_download_available(url))

  # also test the different methods
  expect_true(renv_download_available_headers(url))
  expect_true(renv_download_available_range(url))
  expect_true(renv_download_available_fallback(url))
})

# https://github.com/rstudio/renv/issues/2455
test_that("a download error says whether the server could be reached", {
  skip_on_cran()
  skip_if_not_installed("webfakes")
  skip_if_not(nzchar(Sys.which("curl")))

  renv_scope_envvars(RENV_DOWNLOAD_METHOD = "curl")
  app <- webfakes::new_app_process(webfakes::httpbin_app())
  destfile <- renv_scope_tempfile("renv-download-")

  # the server answers, with an error
  url <- paste0(app$url(), "/status/404")
  error <- catch(download(url, destfile = destfile, quiet = TRUE))
  expect_s3_class(error, "error")
  expect_false(renv_download_error_unreachable(error))

  # nothing is listening at this address once the server has stopped
  app$stop()
  error <- catch(download(url, destfile = destfile, quiet = TRUE))
  expect_s3_class(error, "error")
  expect_true(renv_download_error_unreachable(error))

})

test_that("download failures are reported if destfile not writable", {
  skip_on_cran()
  skip_on_os("windows")

  tdir <- tempfile("renv-forbidden-")
  dir.create(tdir, mode = "0000")
  expect_true(file.exists(tdir))

  tfile <- tempfile("renv-download-", tmpdir = tdir)
  expect_error(
    download(url = "https://cran.r-project.org/", destfile = tfile, quiet = TRUE)
  )

  Sys.chmod(tdir, mode = "0755")
  download(url = "https://cran.r-project.org/", destfile = tfile, quiet = TRUE)
  expect_true(file.exists(tfile))

  unlink(tdir, recursive = TRUE)

})

test_that("renv_curl_version returns a valid numeric_version", {
  skip_if_not(nzchar(Sys.which("curl")))

  version <- renv_curl_version()
  expect_s3_class(version, "numeric_version")
  expect_true(version > "0.0.0")
})

test_that("renv_download_parallel_method respects renv_download_method", {

  # when download method is curl, and curl reports each transfer's exit code
  local({
    renv_scope_envvars(RENV_DOWNLOAD_METHOD = "curl")
    renv_scope_binding(
      envir       = asNamespace("renv"),
      symbol      = "renv_curl_version",
      replacement = function() numeric_version("7.75.0")
    )
    expect_equal(renv_download_parallel_method(), "curl")
  })

  # curl 7.66.0 to 7.74.0 can download in parallel, but can't report that
  # https://github.com/rstudio/renv/issues/2752
  local({
    renv_scope_envvars(RENV_DOWNLOAD_METHOD = "curl")
    renv_scope_binding(
      envir       = asNamespace("renv"),
      symbol      = "renv_curl_version",
      replacement = function() numeric_version("7.74.0")
    )
    expect_equal(renv_download_parallel_method(), "sequential")
  })

  # when download method is libcurl
  local({
    renv_scope_envvars(RENV_DOWNLOAD_METHOD = "libcurl")
    expected <- if (getRversion() >= "4.5.0") "libcurl" else "sequential"
    expect_equal(renv_download_parallel_method(), expected)
  })

  # when download method is something else, always sequential
  local({
    renv_scope_envvars(RENV_DOWNLOAD_METHOD = "wininet")
    expect_equal(renv_download_parallel_method(), "sequential")
  })

})

test_that("renv_download_curl_config_text generates valid config", {

  text <- renv_download_curl_config_text(
    url      = "https://example.com/pkg.tar.gz",
    destfile = "/tmp/pkg.tar.gz",
    type     = NULL,
    headers  = c("X-Custom" = "value")
  )

  expect_true(any(grepl("location", text)))
  expect_true(any(grepl("fail", text)))
  expect_true(any(grepl("silent", text)))
  expect_true(any(grepl("url", text)))
  expect_true(any(grepl("output", text)))
  expect_true(any(grepl("X-Custom: value", text)))

  # HEAD request adds extra flags
  head_text <- renv_download_curl_config_text(
    url      = "https://example.com/pkg.tar.gz",
    destfile = "/tmp/pkg.tar.gz",
    type     = NULL,
    headers  = NULL,
    request  = "HEAD"
  )

  expect_true(any(grepl("head", head_text)))
  expect_true(any(grepl("include", head_text)))

})

test_that("renv_download_parallel works with curl backend", {

  skip_on_cran()
  skip_if_not_installed("webfakes")
  skip_if_not(nzchar(Sys.which("curl")))

  skip_if(is.null(renv_download_parallel_supported_curl()), "curl can't download in parallel")

  app <- webfakes::new_app_process(webfakes::httpbin_app())

  urls <- paste0(app$url(), "/bytes/", c(100, 200, 300))
  names(urls) <- c("a", "b", "c")
  destfiles <- vapply(names(urls), function(nm) {
    tempfile(paste0("renv-parallel-curl-", nm, "-"))
  }, character(1L))
  types <- rep("unknown", 3L)

  finished <- character()
  callback <- function(destfile, ...) {
    finished <<- c(finished, destfile)
  }

  renv_scope_envvars(RENV_DOWNLOAD_METHOD = "curl")
  ok <- renv_download_parallel(urls, destfiles, types, callback = callback)

  expect_true(all(ok))
  expect_equal(names(ok), names(urls))
  for (i in seq_along(destfiles)) {
    expect_true(file.exists(destfiles[[i]]))
    expect_equal(file.size(destfiles[[i]]), c(100, 200, 300)[[i]])
  }

  # each download was reported, by the helper process which ran the command
  expect_setequal(basename(finished), basename(destfiles))

  unlink(destfiles)

})

test_that("renv_download_parallel downloads in this session when its helper isn't recognized", {

  skip_on_cran()
  skip_if(getRversion() < "4.0")
  skip_if_not_installed("webfakes")
  skip_if_not(nzchar(Sys.which("curl")))

  skip_if(is.null(renv_download_parallel_supported_curl()), "curl can't download in parallel")

  app <- webfakes::new_app_process(webfakes::httpbin_app())

  urls <- paste0(app$url(), "/bytes/", c(100, 200, 300))
  names(urls) <- c("a", "b", "c")
  destfiles <- vapply(names(urls), function(nm) {
    tempfile(paste0("renv-parallel-fallback-", nm, "-"))
  }, character(1L))
  types <- rep("unknown", 3L)

  # as when something other than the helper process answers the port
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_socket_hello",
    replacement = function(...) NULL
  )

  finished <- character()
  callback <- function(destfile, ...) {
    finished <<- c(finished, destfile)
  }

  renv_scope_envvars(RENV_DOWNLOAD_METHOD = "curl")
  ok <- renv_download_parallel(urls, destfiles, types, callback = callback)

  expect_true(all(ok))
  expect_equal(unname(file.size(destfiles)), c(100, 200, 300))

  # each download was reported, by the command this session ran itself
  expect_setequal(basename(finished), basename(destfiles))
  expect_length(finished, 3L)

  unlink(destfiles)

})

test_that("renv_download_parallel works with libcurl backend", {

  skip_on_cran()
  skip_if_not_installed("webfakes")
  skip_if_not(getRversion() >= "4.5.0", "R >= 4.5.0 required for vectorized libcurl")
  skip_if_not(capabilities("libcurl"), "libcurl not available")

  app <- webfakes::new_app_process(webfakes::httpbin_app())

  urls <- paste0(app$url(), "/bytes/", c(50, 150))
  names(urls) <- c("x", "y")
  destfiles <- vapply(names(urls), function(nm) {
    tempfile(paste0("renv-parallel-libcurl-", nm, "-"))
  }, character(1L))
  types <- rep("unknown", 2L)

  renv_scope_envvars(RENV_DOWNLOAD_METHOD = "libcurl")
  ok <- renv_download_parallel(urls, destfiles, types)

  expect_true(all(ok))
  expect_equal(names(ok), names(urls))
  for (i in seq_along(destfiles)) {
    expect_true(file.exists(destfiles[[i]]))
    expect_equal(file.size(destfiles[[i]]), c(50, 150)[[i]])
  }

  unlink(destfiles)

})

test_that("renv_download_parallel_sequential works as fallback", {
  skip_on_cran()
  skip_if_not_installed("webfakes")

  app <- webfakes::new_app_process(webfakes::httpbin_app())

  urls <- paste0(app$url(), "/bytes/", c(80, 160))
  names(urls) <- c("p", "q")
  destfiles <- vapply(names(urls), function(nm) {
    tempfile(paste0("renv-parallel-seq-", nm, "-"))
  }, character(1L))
  types <- rep("unknown", 2L)

  ok <- renv_download_parallel_sequential(urls, destfiles, types)

  expect_true(all(ok))
  expect_equal(names(ok), names(urls))
  for (df in destfiles)
    expect_true(file.exists(df))

  unlink(destfiles)

})

test_that("renv_download_parallel reports failure for bad URLs", {
  skip_on_cran()
  skip_if_not_installed("webfakes")

  app <- webfakes::new_app_process(webfakes::httpbin_app())

  urls <- c(
    good = paste0(app$url(), "/bytes/100"),
    bad  = paste0(app$url(), "/status/404")
  )
  destfiles <- vapply(names(urls), function(nm) {
    tempfile(paste0("renv-parallel-fail-", nm, "-"))
  }, character(1L))
  types <- rep("unknown", 2L)

  ok <- renv_download_parallel_sequential(urls, destfiles, types)

  expect_true(ok[["good"]])
  expect_false(ok[["bad"]])

  unlink(destfiles)

})

# https://github.com/rstudio/renv/issues/2662
test_that("parallel downloads fail for a file named as an archive that isn't one", {
  skip_on_cran()
  skip_if_not_installed("webfakes")

  renv_scope_tempdir()
  dir.create("good")
  writeLines(c("Package: good", "Version: 1.0.0"), con = "good/DESCRIPTION")
  tar("good_1.0.0.tar.gz", files = "good", compression = "gzip", tar = "internal")
  writeBin(charToRaw("abcdef"), con = "bad_1.0.0.tar.gz")

  app <- webfakes::new_app()
  app$use(webfakes::mw_static(root = getwd()))
  server <- webfakes::new_app_process(app)

  urls <- c(
    good = server$url("/good_1.0.0.tar.gz"),
    bad  = server$url("/bad_1.0.0.tar.gz")
  )
  types <- rep("repository", 2L)

  backends <- list()
  if (!is.null(renv_download_parallel_supported_curl()))
    backends$curl <- renv_download_parallel_curl
  if (!is.null(renv_download_parallel_supported_libcurl()) && capabilities("libcurl"))
    backends$libcurl <- renv_download_parallel_libcurl

  skip_if(length(backends) == 0L, "no parallel download backend available")

  for (sniff in c(TRUE, FALSE)) {

    # when the start of a file can't be read here, as for an archive that R
    # can't decompress, tar decides
    if (!sniff) {
      renv_scope_binding(
        envir       = asNamespace("renv"),
        symbol      = "renv_archive_type_sniff",
        replacement = function(archive) NULL
      )
    }

    for (backend in backends) {

      destdir <- renv_scope_tempfile("renv-parallel-archive-")
      destfiles <- file.path(destdir, basename(urls))
      ok <- backend(urls, destfiles, types)

      # the other download in the batch still succeeds, and the file that
      # isn't an archive is removed, for the package to be retrieved again
      expect_equal(ok, c(good = TRUE, bad = FALSE))
      expect_equal(file.exists(destfiles), c(TRUE, FALSE))

    }

  }

})

# https://github.com/rstudio/renv/issues/2701
test_that("parallel downloads fail for a transfer that was cut short", {
  skip_on_cran()
  skip_if_not_installed("webfakes")

  # the archive must be large enough that its first half starts like a
  # complete archive
  renv_scope_tempdir()
  dir.create("pkg")
  writeLines(c("Package: pkg", "Version: 1.0.0"), con = "pkg/DESCRIPTION")
  writeBin(as.raw(sample.int(256L, 20000L, replace = TRUE) - 1L), con = "pkg/data")
  tar("pkg_1.0.0.tar.gz", files = "pkg", compression = "gzip", tar = "internal")

  # this server sends half of the archive, then closes the connection
  app <- webfakes::new_app()
  app$locals$archive <- renv_path_normalize("pkg_1.0.0.tar.gz")
  app$get("/pkg_1.0.0.tar.gz", function(req, res) {
    archive <- req$app$locals$archive
    bytes <- readBin(archive, what = "raw", n = file.size(archive))
    res$set_header("Content-Length", length(bytes))
    res$send(bytes[seq_len(length(bytes) %/% 2L)])
  })
  cut <- webfakes::new_app_process(app)

  # and this one sends all of it, but only once the other transfer has failed
  app <- webfakes::new_app()
  app$use(function(req, res) {
    Sys.sleep(1)
    "next"
  })
  app$use(webfakes::mw_static(root = getwd()))
  slow <- webfakes::new_app_process(app)

  urls <- c(
    good = slow$url("/pkg_1.0.0.tar.gz"),
    cut  = cut$url("/pkg_1.0.0.tar.gz")
  )
  types <- rep("repository", 2L)

  backends <- list()
  if (!is.null(renv_download_parallel_supported_curl()))
    backends$curl <- renv_download_parallel_curl
  if (!is.null(renv_download_parallel_supported_libcurl()) && capabilities("libcurl"))
    backends$libcurl <- renv_download_parallel_libcurl

  skip_if(length(backends) == 0L, "no parallel download backend available")

  for (helper in c(TRUE, FALSE)) {

    # as when something other than curl's helper process answers the port,
    # so that curl is run in this session
    if (!helper) {
      backends$libcurl <- NULL
      renv_scope_binding(
        envir       = asNamespace("renv"),
        symbol      = "renv_socket_hello",
        replacement = function(...) NULL
      )
    }

    for (backend in backends) {

      destdir <- renv_scope_tempfile("renv-parallel-cut-")
      destfiles <- file.path(destdir, names(urls), basename(urls))
      ok <- backend(urls, destfiles, types)

      # the part of the archive that arrived is removed, for the package to
      # be retrieved again. the failure doesn't stop the other transfer
      expect_equal(ok, c(good = TRUE, cut = FALSE))
      expect_equal(file.size(destfiles), c(file.size("pkg_1.0.0.tar.gz"), NA))

      # likewise when it's the only transfer
      ok <- backend(urls["cut"], destfiles[2L], types[2L])
      expect_equal(ok, c(cut = FALSE))
      expect_false(file.exists(destfiles[[2L]]))

    }

  }

})

test_that("a parallel transfer that fails before data arrives leaves an earlier download", {
  skip_on_cran()
  skip_if_not_installed("webfakes")

  skip_if(is.null(renv_download_parallel_supported_curl()), "curl can't download in parallel")

  renv_scope_tempdir()
  dir.create("pkg")
  writeLines(c("Package: pkg", "Version: 1.0.0"), con = "pkg/DESCRIPTION")
  tar("pkg_1.0.0.tar.gz", files = "pkg", compression = "gzip", tar = "internal")

  # nothing answers at this address once the server has stopped
  server <- webfakes::new_app_process(webfakes::new_app())
  url <- server$url("/pkg_1.0.0.tar.gz")
  server$stop()

  destfile <- file.path(renv_scope_tempfile("renv-parallel-earlier-"), "pkg_1.0.0.tar.gz")
  ensure_parent_directory(destfile)
  file.copy("pkg_1.0.0.tar.gz", destfile)

  # curl creates its file only once data arrives, so the earlier download is
  # still whole, and is judged as before
  ok <- renv_download_parallel_curl(c(pkg = url), destfile, "repository")
  expect_equal(ok, c(pkg = TRUE))
  expect_equal(file.size(destfile), file.size("pkg_1.0.0.tar.gz"))

})

test_that("credentials from the environment go only to the public and configured hosts", {

  renv_scope_envvars(
    GITHUB_PAT     = "github-token",
    GITHUB_TOKEN   = NULL,
    GH_TOKEN       = NULL,
    GITLAB_PAT     = "gitlab-token",
    BITBUCKET_USER = "user",
    BITBUCKET_PASS = "pass"
  )

  renv_scope_options(renv.gitcreds.enabled = FALSE)
  defer(the$download_auth_reported <- NULL)

  # the notices for hosts that receive nothing are tested below
  sink(nullfile())
  defer(sink(NULL))

  github <- c(Authorization = "token github-token")
  gitlab <- c(Authorization = "Bearer gitlab-token")
  bitbucket <- c(Authorization = paste("Basic", renv_base64_encode("user:pass")))

  # the public hosts
  expect_equal(renv_download_auth("https://api.github.com/repos/u/r", "github"), github)
  expect_equal(renv_download_auth("https://gitlab.com/api/v4/projects/u%2Fr", "gitlab"), gitlab)
  expect_equal(renv_download_auth("https://api.bitbucket.org/2.0/repositories/u/r", "bitbucket"), bitbucket)
  expect_equal(renv_download_auth("https://bitbucket.org/u/r/get/main.tar.gz", "bitbucket"), bitbucket)

  # a host named only by a remote or a record
  expect_equal(renv_download_auth("https://github.example.com/api/v3/repos/u/r", "github"), character())
  expect_equal(renv_download_auth("https://gitlab.example.com/api/v4/projects/u%2Fr", "gitlab"), character())
  expect_equal(renv_download_auth("https://bitbucket.example.com/repositories/u/r", "bitbucket"), character())

  # a public host, but for another service or without TLS
  expect_equal(renv_download_auth("https://gitlab.com/api/v4/projects/u%2Fr", "github"), character())
  expect_equal(renv_download_auth("http://api.github.com/repos/u/r", "github"), character())
  expect_equal(renv_download_auth("http://gitlab.com/api/v4/projects/u%2Fr", "gitlab"), character())

  # URLs written to look like a public host
  urls <- c(
    "https://api.github.com@example.com/repos/u/r",
    "https://api.github.com.example.com/repos/u/r",
    "https://api.github.com:8443/repos/u/r",
    "https://api.github.com?@example.com/repos/u/r",
    "https://api.github.com#@example.com/repos/u/r",
    "https://api.github.com\\@example.com/repos/u/r",
    "https://example.com/https://api.github.com/repos/u/r"
  )

  for (url in urls)
    expect_equal(renv_download_auth(url, "github"), character(), info = url)

  # the configured host, alongside the public one
  renv_scope_options(
    renv.config.github.host    = "github.example.com/api/v3",
    renv.config.gitlab.host    = "http://gitlab.example.com:8080",
    renv.config.bitbucket.host = "https://Bitbucket.Example.com/rest"
  )

  expect_equal(renv_download_auth("https://github.example.com/api/v3/repos/u/r", "github"), github)
  expect_equal(renv_download_auth("https://api.github.com/repos/u/r", "github"), github)
  expect_equal(renv_download_auth("http://gitlab.example.com:8080/api/v4/projects/u%2Fr", "gitlab"), gitlab)
  expect_equal(renv_download_auth("https://bitbucket.example.com/u/r/get/main.tar.gz", "bitbucket"), bitbucket)

  # the configured host with another scheme or port, or for another service
  expect_equal(renv_download_auth("http://github.example.com/api/v3/repos/u/r", "github"), character())
  expect_equal(renv_download_auth("https://gitlab.example.com:8080/api/v4/projects/u%2Fr", "gitlab"), character())
  expect_equal(renv_download_auth("http://gitlab.example.com/api/v4/projects/u%2Fr", "gitlab"), character())
  expect_equal(renv_download_auth("https://github.example.com/api/v4/projects/u%2Fr", "gitlab"), character())

  # a public host written in another case
  expect_equal(renv_download_auth("https://GitLab.com/api/v4/projects/u%2Fr", "gitlab"), gitlab)
  expect_equal(renv_download_auth("https://GitLab.com.example.com/api/v4/projects/u%2Fr", "gitlab"), character())

  # a host given as a named value
  renv_scope_options(renv.config.github.host = c(work = "https://github.example.com/api/v3"))
  expect_equal(renv_download_auth("https://github.example.com/api/v3/repos/u/r", "github"), github)

  # a host given by its IPv6 address
  renv_scope_options(renv.config.gitlab.host = "https://[fd00::1]:8443")

  expect_equal(renv_download_auth("https://[fd00::1]:8443/api/v4/projects/u%2Fr", "gitlab"), gitlab)
  expect_equal(renv_download_auth("https://[fd00::1]:9443/api/v4/projects/u%2Fr", "gitlab"), character())
  expect_equal(renv_download_auth("https://[fd00::1]/api/v4/projects/u%2Fr", "gitlab"), character())
  expect_equal(renv_download_auth("https://[fd00::2]:8443/api/v4/projects/u%2Fr", "gitlab"), character())

})

test_that("credentials that were not sent to a host are reported once", {

  renv_scope_envvars(
    GITHUB_PAT   = "github-token",
    GITHUB_TOKEN = NULL,
    GH_TOKEN     = NULL,
    GITLAB_PAT   = NULL
  )

  # the requests made while resolving a remote are quiet
  renv_scope_options(renv.gitcreds.enabled = FALSE, renv.verbose = FALSE)
  defer(the$download_auth_reported <- NULL)

  url <- "https://github.example.com/api/v3/repos/u/r"
  output <- capture.output(invisible(renv_download_auth(url, "github")))
  expect_match(output, "https://github.example.com", fixed = TRUE, all = FALSE)
  expect_match(output, "'github.host'", fixed = TRUE, all = FALSE)

  # the same host again, as when a download first asks for its size
  output <- capture.output(invisible(renv_download_auth(url, "github")))
  expect_equal(output, character())

  # nothing to report when there were no credentials to send
  url <- "https://gitlab.example.com/api/v4/projects/u%2Fr"
  output <- capture.output(invisible(renv_download_auth(url, "gitlab")))
  expect_equal(output, character())

  # nor when the request carries a header of the user's own
  local({

    renv_scope_options(renv.download.headers = function(url) {
      if (startsWith(url, "https://github.other.example.com/"))
        c(Authorization = "token custom-token")
    })

    url <- "https://github.other.example.com/api/v3/repos/u/r"
    output <- capture.output(auth <- renv_download_auth(url, "github"))
    expect_equal(auth, character())
    expect_equal(output, character())

    # a host that only begins the same way is still reported
    url <- "https://github.other.example.com.example.org/api/v3/repos/u/r"
    output <- capture.output(invisible(renv_download_auth(url, "github")))
    expect_match(output, "GitHub credentials were not sent", fixed = TRUE, all = FALSE)

  })

  # a URL holding a login is not shown, nor kept
  url <- "https://user:secret@github.example.com/api/v3/repos/u/r"
  output <- capture.output(invisible(renv_download_auth(url, "github")))
  expect_match(output, "GitHub credentials were not sent", fixed = TRUE, all = FALSE)
  expect_false(any(grepl("secret", output, fixed = TRUE)))
  expect_false(any(grepl("secret", the$download_auth_reported, fixed = TRUE)))

})

test_that("a download sends credentials to a host only once it is configured", {
  skip_on_cran()
  skip_if_not_installed("webfakes")

  app <- webfakes::new_app()
  app$get("/api/v4/headers", function(req, res) {
    res$send(paste(tolower(names(req$headers)), collapse = "\n"))
  })

  server <- webfakes::local_app_process(app)
  url <- server$url("/api/v4/headers")

  renv_scope_envvars(GITLAB_PAT = "gitlab-token")
  defer(the$download_auth_reported <- NULL)

  before <- renv_scope_tempfile("renv-headers-")
  output <- capture.output(
    download(url, destfile = before, type = "gitlab", quiet = TRUE)
  )

  expect_match(output, "GitLab credentials were not sent", fixed = TRUE, all = FALSE)
  expect_true("host" %in% readLines(before, warn = FALSE))
  expect_false("authorization" %in% readLines(before, warn = FALSE))

  renv_scope_options(renv.config.gitlab.host = server$url("/"))

  after <- renv_scope_tempfile("renv-headers-")
  download(url, destfile = after, type = "gitlab", quiet = TRUE)
  expect_true("authorization" %in% readLines(after, warn = FALSE))

})

test_that("a batch of downloads sends credentials only to its configured hosts", {
  skip_on_cran()
  skip_if_not_installed("webfakes")

  headers <- function(req, res) {
    res$send(paste(tolower(names(req$headers)), collapse = "\n"))
  }

  app <- webfakes::new_app()
  app$get("/api/v4/headers", headers)
  configured <- webfakes::local_app_process(app)

  app <- webfakes::new_app()
  app$get("/api/v4/headers", headers)
  other <- webfakes::local_app_process(app)

  renv_scope_envvars(GITLAB_PAT = "gitlab-token")
  renv_scope_options(renv.config.gitlab.host = configured$url("/"))
  defer(the$download_auth_reported <- NULL)

  urls <- c(
    configured = configured$url("/api/v4/headers"),
    other      = other$url("/api/v4/headers")
  )

  methods <- c(
    if (!is.null(renv_download_parallel_supported_curl())) "curl",
    if (!is.null(renv_download_parallel_supported_libcurl())) "libcurl"
  )

  for (method in methods) {

    destfiles <- c(
      renv_scope_tempfile("renv-headers-configured-"),
      renv_scope_tempfile("renv-headers-other-")
    )

    # each request in the batch carries its own headers
    output <- capture.output(
      switch(
        method,
        curl    = renv_download_parallel_curl(urls, destfiles, c("gitlab", "gitlab")),
        libcurl = renv_download_parallel_libcurl(urls, destfiles, c("gitlab", "gitlab"))
      )
    )

    seen <- readLines(destfiles[[1L]], warn = FALSE)
    expect_true("authorization" %in% seen, info = method)

    seen <- readLines(destfiles[[2L]], warn = FALSE)
    expect_true("host" %in% seen, info = method)
    expect_false("authorization" %in% seen, info = method)

    # a header from 'renv.download.headers' reaches the other host
    local({

      renv_scope_options(renv.download.headers = function(url) {
        if (startsWith(url, other$url("/")))
          c(Authorization = "Bearer custom-token")
      })

      # so that a notice for this host would be printed again
      the$download_auth_reported <- NULL

      output <- capture.output(
        switch(
          method,
          curl    = renv_download_parallel_curl(urls, destfiles, c("gitlab", "gitlab")),
          libcurl = renv_download_parallel_libcurl(urls, destfiles, c("gitlab", "gitlab"))
        )
      )

      seen <- readLines(destfiles[[2L]], warn = FALSE)
      expect_true("authorization" %in% seen, info = method)
      expect_false(any(grepl("credentials were not sent", output)), info = method)

    })

  }

})

test_that("credentials are not forwarded when a host redirects to another", {
  skip_on_cran()
  skip_if_not_installed("webfakes")

  headers <- function(req, res) {
    res$send(paste(tolower(names(req$headers)), collapse = "\n"))
  }

  app <- webfakes::new_app()
  app$get("/landed", headers)
  elsewhere <- webfakes::local_app_process(app)

  # another host, as far as the downloader can tell
  location <- sub("127.0.0.1", "localhost", elsewhere$url("/landed"), fixed = TRUE)

  app <- webfakes::new_app()
  app$locals$location <- location
  app$get("/api/v4/headers", headers)
  app$get("/api/v4/redirect", function(req, res) {
    res$redirect(req$app$locals$location)
  })

  server <- webfakes::local_app_process(app)

  renv_scope_envvars(GITLAB_PAT = "gitlab-token")
  renv_scope_options(renv.config.gitlab.host = server$url("/"))

  # curl and libcurl leave 'Authorization' out of a request to another host
  # as of 7.58.0; other headers are sent wherever a redirect leads
  methods <- c(
    if (renv_curl_version() >= "7.58.0") "curl",
    if (isTRUE(capabilities("libcurl")) && libcurlVersion() >= "7.58.0") "libcurl"
  )

  for (method in methods) {

    renv_scope_envvars(RENV_DOWNLOAD_METHOD = method)

    direct <- renv_scope_tempfile("renv-headers-")
    download(server$url("/api/v4/headers"), destfile = direct, type = "gitlab", quiet = TRUE)
    expect_true("authorization" %in% readLines(direct, warn = FALSE), info = method)

    redirected <- renv_scope_tempfile("renv-headers-")
    download(server$url("/api/v4/redirect"), destfile = redirected, type = "gitlab", quiet = TRUE)

    seen <- readLines(redirected, warn = FALSE)
    expect_true("host" %in% seen, info = method)
    expect_false("authorization" %in% seen, info = method)
    expect_false("private-token" %in% seen, info = method)

  }

})

test_that("git credentials are looked up for the host that will receive them", {
  skip_if_not_installed("gitcreds")

  renv_scope_envvars(
    GITHUB_PAT   = "github-token",
    GITHUB_TOKEN = NULL,
    GH_TOKEN     = NULL
  )

  renv_scope_options(renv.gitcreds.enabled = TRUE)

  urls <- character()
  renv_scope_binding(
    envir = asNamespace("gitcreds"),
    symbol = "gitcreds_get",
    replacement = function(url, ...) {
      urls <<- c(urls, url)
      list(password = "stored-token")
    }
  )

  # the public API shares the credentials of github.com
  token <- renv_download_auth_github_gitcreds("https://api.github.com/repos/u/r")
  expect_equal(token, "stored-token")
  expect_equal(urls, "https://github.com/repos/u/r")

  # a host that only begins like the public API keeps its own name, and the
  # token in the environment is not used for it
  urls <- character()
  url <- "https://api.github.com.example.com/repos/u/r"
  expect_equal(renv_download_auth(url, "github"), c(Authorization = "token stored-token"))
  expect_equal(urls, url)

  # nothing being stored for such a host is the usual case, and leaves the
  # request to go ahead without credentials
  renv_scope_binding(
    envir = asNamespace("gitcreds"),
    symbol = "gitcreds_get",
    replacement = function(url, ...) stop("no credentials found")
  )

  defer(the$download_auth_reported <- NULL)
  expect_no_warning(
    output <- capture.output(auth <- renv_download_auth(url, "github"))
  )

  expect_equal(auth, character())
  expect_match(output, "GitHub credentials were not sent", fixed = TRUE, all = FALSE)

  # a login held in the URL is kept out of the debug log as well
  saved <- list(level = the$log_level, file = the$log_file, scopes = the$log_scopes)
  defer({
    the$log_level  <- saved$level
    the$log_file   <- saved$file
    the$log_scopes <- saved$scopes
  })

  logfile <- renv_scope_tempfile("renv-log-")
  renv_log_init(level = "debug", file = logfile, scopes = "download")

  url <- "https://user:secret@github.example.com/api/v3/repos/u/r"
  output <- capture.output(auth <- renv_download_auth(url, "github"))

  log <- readLines(logfile, warn = FALSE)
  expect_match(log, "requesting git credentials", fixed = TRUE, all = FALSE)
  expect_false(any(grepl("secret", c(log, output, the$download_auth_reported), fixed = TRUE)))

})
