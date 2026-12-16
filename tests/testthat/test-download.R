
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

test_that("parallel downloads reject unreadable archives", {
  backends <- list(sequential = renv_download_parallel_sequential)
  if (!is.null(renv_download_parallel_supported_curl()))
    backends$curl <- renv_download_parallel_curl
  if (!is.null(renv_download_parallel_supported_libcurl()) && capabilities("libcurl"))
    backends$libcurl <- renv_download_parallel_libcurl

  directory <- renv_scope_tempfile("renv-archives-")
  ensure_directory(directory)
  renv_scope_wd(directory)

  writeLines("archive member", "member.txt")
  utils::tar("complete.tar.gz", files = "member.txt", compression = "gzip", tar = "internal")
  ensure_directory("pkg/Meta")
  utils::tar("binary.tar.gz", files = "pkg", compression = "gzip", tar = "internal")
  writeLines("incomplete transfer", "broken.tar.gz")
  writeLines("incomplete transfer", "broken.zip")
  writeLines("metadata", "metadata.txt")

  files <- c("complete.tar.gz", "binary.tar.gz", "broken.tar.gz", "broken.zip", "metadata.txt")
  paths <- normalizePath(files, winslash = "/")
  urls <- paste0(if (renv_platform_windows()) "file:///" else "file://", utils::URLencode(paths))
  names(urls) <- c("complete", "binary", "tar", "zip", "metadata")
  types <- rep("unknown", length(urls))

  for (method in names(backends)) {
    backend <- backends[[method]]
    destfiles <- file.path(directory, method, files)
    expect_equal(
      backend(urls, destfiles, types),
      c(complete = TRUE, binary = TRUE, tar = FALSE, zip = FALSE, metadata = TRUE)
    )
    expect_equal(
      backend(urls, destfiles, types, archives = TRUE),
      c(complete = "source", binary = "binary", tar = NA, zip = NA, metadata = NA)
    )
  }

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

  # when download method is curl and version supports --parallel
  local({
    renv_scope_envvars(RENV_DOWNLOAD_METHOD = "curl")
    version <- catch(renv_curl_version())
    has_parallel <- !inherits(version, "error") && version >= "7.66.0"
    expected <- if (has_parallel) "curl" else "sequential"
    expect_equal(renv_download_parallel_method(), expected)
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

  version <- catch(renv_curl_version())
  skip_if(inherits(version, "error") || version < "7.66.0",
          "curl >= 7.66.0 required for --parallel")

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

  version <- catch(renv_curl_version())
  skip_if(inherits(version, "error") || version < "7.66.0",
          "curl >= 7.66.0 required for --parallel")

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

test_that("an unreadable local tar archive leaves a cached package intact", {
  directory <- renv_scope_tempfile("renv-local-")
  ensure_directory(directory)
  renv_scope_wd(directory)

  writeLines("archive member", "member.txt")
  utils::tar("package.tar", files = "member.txt", tar = "internal")
  writeLines("broken", "broken.tar")
  prefix <- if (renv_platform_windows()) "file:///" else "file://"
  url <- paste0(prefix, utils::URLencode(normalizePath("broken.tar", winslash = "/")))

  expect_error(download(url, "package.tar", quiet = TRUE), "archive cannot be read")
  expect_equal(renv_archive_list("package.tar"), "member.txt")
  expect_length(list.files(pattern = "^renv-staging-"), 0L)
})

test_that("curl rejects a failed transfer even when the archive is readable", {
  skip_if(is.null(renv_download_parallel_supported_curl()))

  directory <- renv_scope_tempfile("renv-archives-")
  ensure_directory(directory)
  renv_scope_wd(directory)
  writeLines("archive member", "member.txt")
  files <- c(ok = "ok.tar.gz", failed = "failed.tar.gz", unknown = "unknown.tar.gz")
  for (file in files)
    utils::tar(file, files = "member.txt", compression = "gzip", tar = "internal")

  # a transfer can fail even when curl wrote a readable file. older curl
  # versions do not report exit codes, so still check those files
  run <- function(command, callback) {
    if (is.null(callback))
      return()
    codes <- c("0", "18", "")
    for (i in seq_along(files))
      callback(
        destfile = files[[i]],
        code = "200",
        size = file.size(files[[i]]),
        time = 1,
        exitcode = codes[[i]],
        error = ""
      )
  }
  renv_scope_binding(asNamespace("renv"), "renv_download_parallel_curl_socket", run)
  renv_scope_binding(asNamespace("renv"), "renv_download_parallel_curl_pipe", run)
  urls <- paste0("https://example.org/", files)
  names(urls) <- names(files)
  types <- rep("unknown", length(files))
  result <- renv_download_parallel_curl(urls, files, types, archives = TRUE)
  expect_equal(result, c(ok = "source", failed = NA, unknown = "source"))
})
