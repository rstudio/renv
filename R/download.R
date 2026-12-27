
# download a file from 'url' to file 'destfile'. the 'type'
# argument tells us the remote type, which is used to motivate
# what form of authentication is appropriate; the 'quiet'
# argument is used to display / suppress output. use 'headers'
# (as a named character vector) to supply additional headers.
# 'alternates' names other paths the file may have been saved to by
# an earlier download; an up-to-date copy at any of them is used as-is.
# returns the path to the downloaded file
download <- function(url,
                     destfile,
                     preamble = NULL,
                     type = NULL,
                     quiet = FALSE,
                     headers = NULL,
                     alternates = NULL)
{
  # allow for user-defined overrides
  override <- getOption("renv.download.override")
  if (is.function(override)) {

    result <- catch(
      override(
        url      = url,
        destfile = destfile,
        quiet    = quiet,
        mode     = "wb",
        headers  = headers
      )
    )

    if (inherits(result, "error"))
      renv_download_error(result, "%s", conditionMessage(result))

    if (!file.exists(destfile))
      renv_download_error(url, "%s does not exist", renv_path_pretty(destfile))

    return(destfile)

  }

  if (quiet)
    renv_scope_options(renv.verbose = FALSE)

  # normalize separators (file URIs should normally use forward
  # slashes, even on Windows where the native separator is backslash)
  url      <- chartr("\\", "/", url)
  destfile <- chartr("\\", "/", destfile)

  # notify user we're about to try downloading, unless the download
  # status is being deferred -- in that case, the caller is responsible
  # for emitting the preamble alongside the deferred status
  preamble <- preamble %||% sprintf("- Downloading '%s' ... ", url)
  if (is.null(the$download_status))
    printf(preamble)

  # add custom headers as appropriate for the URL
  custom <- renv_download_custom_headers(url)
  headers[names(custom)] <- custom

  # handle local files by just copying the file
  if (renv_download_local(url, destfile, headers))
    return(destfile)

  # on Windows, try using our local curl binary if available
  renv_scope_downloader()

  # if the file already exists, compare its size with
  # the server's reported size for that file
  for (existing in c(destfile, alternates)) {
    info <- renv_file_info(existing)
    if (identical(info$isdir, FALSE)) {
      size <- renv_download_size(url, type, headers)
      if (info$size == size) {
        renv_download_status("OK [file is up to date]")
        return(existing)
      }
    }
  }

  # back up a pre-existing file if necessary
  callback <- renv_file_backup(destfile)
  defer(callback())

  # form path to temporary file. keep the destination's extension so that
  # the archive check below can recognize the download as an archive
  tempfile <- renv_scope_tempfile(tmpdir = dirname(destfile), fileext = fileext(destfile))

  # request the download
  before <- Sys.time()

  status <- renv_download_impl(
    url      = url,
    destfile = tempfile,
    type     = type,
    request  = "GET",
    headers  = headers
  )

  after <- Sys.time()

  # check for failure
  if (inherits(status, "condition"))
    renv_download_error(url, "%s", conditionMessage(status))

  if (status != 0L) {
    renv_download_error(
      url,
      "error code %i",
      status,
      method = renv_download_method(),
      status = status
    )
  }

  if (!file.exists(tempfile))
    renv_download_error(url, "%s", "unknown reason")

  # double-check archives are readable
  status <- renv_download_check_archive(tempfile)
  if (inherits(status, "error"))
    renv_download_error(url, "%s", "archive cannot be read")

  # everything looks ok: report success
  elapsed <- difftime(after, before, units = "auto")
  renv_download_report(elapsed, tempfile)

  # move the file to the requested location
  renv_file_move(tempfile, destfile)

  # one final sanity check
  if (!file.exists(destfile)) {
    fmt <- "could not move %s to %s"
    msg <- sprintf(fmt, renv_path_pretty(tempfile), renv_path_pretty(destfile))
    renv_download_error(url, msg)
  }

  # and return path to successfully retrieved file
  destfile
}

# NOTE: only 'GET' and 'HEAD' are supported
#
# each downloader should return 0 on success
renv_download_impl <- function(url, destfile, type = NULL, request = "GET", headers = NULL) {

  # normalize separators (file URIs should normally use forward
  # slashes, even on Windows where the native separator is backslash)
  url      <- chartr("\\", "/", url)
  destfile <- chartr("\\", "/", destfile)

  # check that the destination file is writable; report the containing
  # directory, since the destination file itself need not exist yet
  if (!renv_file_writable(destfile)) {
    fmt <- "destination directory %s is not writable; cannot proceed"
    stopf(fmt, renv_path_pretty(dirname(destfile)))
  }

  # select the appropriate downloader
  downloader <- switch(
    renv_download_method(),
    curl = renv_download_curl,
    wget = renv_download_wget,
    renv_download_default
  )

  # disable warnings in this scope; it is not safe to try and catch
  # warnings as R will try to clean up open sockets after emitting
  # warnings, and catching a warning would hence prevent that
  # https://bugs.r-project.org/show_bug.cgi?id=18634
  catch(
    withCallingHandlers(
      downloader(url, destfile, type, request, headers),
      warning = function(cnd) invokeRestart("muffleWarning")
    )
  )

}

renv_download_default_mode <- function(url, method) {

  mode <- "wb"

  fixup <-
    renv_platform_windows() &&
    identical(method, "wininet") &&
    substring(url, 1L, 5L) == "file:"

  if (fixup)
    mode <- "w+b"

  mode

}

renv_download_default <- function(url, destfile, type, request, headers) {

  # custom request types are not supported with the default downloader
  if (request != "GET")
    stopf("the default downloader does not support %s requests", request)

  # try and ensure headers are set for older versions of R
  auth <- renv_download_auth(url, type)
  headers[names(auth)] <- auth
  renv_download_default_agent_scope(headers)

  # on Windows, prefer 'wininet' as most users will have already configured
  # authentication etc. to work with this protocol
  methods <- c(
    Sys.getenv("RENV_DOWNLOAD_METHOD", unset = NA),
    Sys.getenv("RENV_DOWNLOAD_FILE_METHOD", unset = NA),
    if (renv_platform_windows()) "wininet" else "auto"
  )

  method <- Find(Negate(is.na), methods)

  # headers _must_ be NULL rather than zero-length character
  if (length(headers) == 0)
    headers <- NULL

  mode <- renv_download_default_mode(url, method)

  # handle absence of 'headers' argument in older versions of R
  args <- list(url      = url,
               destfile = destfile,
               method   = method,
               headers  = headers,
               mode     = mode,
               quiet    = TRUE)

  fmls <- formals(download.file)
  args <- keep(args, names(fmls))

  renv_download_trace_begin(url, method)
  if (renv_download_trace())
    str(args)

  do.call(download.file, args)

}

renv_download_default_agent_scope <- function(headers, scope = parent.frame()) {

  if (empty(headers))
    return(FALSE)

  if (getRversion() >= "3.6.0")
    return(FALSE)

  renv_download_default_agent_scope_impl(headers, scope)
}

renv_download_default_agent_scope_impl <- function(headers, scope = parent.frame()) {

  utils <- asNamespace("utils")
  makeUserAgent <- utils$makeUserAgent
  ok <-
    is.function(makeUserAgent) &&
    identical(formals(makeUserAgent), pairlist(format = TRUE))

  if (!ok)
    return(FALSE)

  agent <- makeUserAgent(FALSE)
  all <- c("User-Agent" = agent, headers)
  headertext <- paste0(names(all), ": ", all, "\r\n", collapse = "")

  renv_scope_binding(utils, "makeUserAgent", function(format = TRUE) {
    if (format) headertext else agent
  }, scope = scope)

  return(TRUE)

}

renv_download_curl_config_text <- function(url, destfile, type, headers, request = "GET") {

  fields <- c(
    "user-agent" = renv_http_useragent(),
    "url"        = url,
    "output"     = destfile
  )

  # set connect timeout
  timeout <- config$connect.timeout()
  if (is.numeric(timeout))
    fields[["connect-timeout"]] <- timeout

  # set number of retries
  retries <- config$connect.retry()
  if (is.numeric(retries))
    fields[["retry"]] <- retries

  # set up authentication headers
  auth <- renv_download_auth(url, type)
  if (length(auth)) {
    authtext <- paste(names(auth), auth, sep = ": ")
    names(authtext) <- rep.int("header", times = length(authtext))
    fields <- c(fields, authtext)
  }

  # add other custom headers
  if (length(headers)) {
    lines <- paste(names(headers), headers, sep = ": ")
    names(lines) <- rep.int("header", times = length(lines))
    fields <- c(fields, lines)
  }

  # join together
  keys <- names(fields)
  vals <- renv_json_quote(fields)
  text <- paste(keys, vals, sep = " = ")

  # remove duplicated authorization headers
  dupes <- startsWith(text, "header =") & duplicated(text)
  text <- text[!dupes]

  # add in stand-alone flags
  flags <- c("location", "fail", "silent", "show-error")
  if (request == "HEAD")
    flags <- c(flags, "head", "include")

  # put it all together
  c(flags, text)

}

renv_download_curl <- function(url, destfile, type, request, headers) {

  renv_download_trace_begin(url, "curl")

  text <- renv_download_curl_config_text(url, destfile, type, headers, request)
  configfile <- renv_scope_tempfile("renv-download-config-")
  writeLines(text, con = configfile)
  renv_download_trace_request(text)

  # generate the arguments to be passed to 'curl'
  args <- stack()

  # include anything provided explicitly in 'download.file.extra' here
  if (identical(getOption("download.file.method"), "curl")) {
    extra <- getOption("download.file.extra")
    if (length(extra))
      args$push(extra)
  }

  # https://github.com/rstudio/renv/issues/1739
  if (renv_platform_windows()) {
    enabled <- Sys.getenv("R_LIBCURL_SSL_REVOKE_BEST_EFFORT", unset = "TRUE")
    if (truthy(enabled))
      args$push("--ssl-revoke-best-effort")
  }

  # add in any user configuration files
  userconfig <- getOption(
    "renv.curl.config",
    renv_download_curl_config()
  )

  for (entry in userconfig)
    if (file.exists(entry))
      args$push("--config", renv_shell_path(entry))

  # add in our own config file (the actual request)
  args$push("--config", renv_shell_path(configfile))

  # perform the download
  curl <- renv_curl_exe()
  output <- suppressWarnings(
    system2(curl, args$data(), stdout = TRUE, stderr = TRUE)
  )

  renv_download_trace_result(output)

  # report non-zero status as warning
  status <- attr(output, "status", exact = TRUE) %||% 0L
  if (status != 0L)
    warning(output, call. = FALSE)

  status

}

renv_download_curl_config <- function() {

  rc <- if (renv_platform_windows()) "_curlrc" else ".curlrc"

  homes <- c(
    Sys.getenv("CURL_HOME"),
    Sys.getenv("HOME"),
    Sys.getenv("R_USER"),
    path.expand("~/")
  )

  # nocov start
  if (renv_platform_windows()) {
    extra <- c(
      Sys.getenv("APPDATA"),
      file.path(Sys.getenv("USERPROFILE"), "Application Data"),
      dirname(Sys.which("curl"))
    )
    homes <- c(homes, extra)
  }
  # nocov end

  homes <- Filter(nzchar, homes)

  for (home in homes) {
    path <- file.path(home, rc)
    if (file.exists(path))
      return(path)
  }

  NULL

}

# 'alternates' lists, for each download, other paths that the file may have
# been saved to by an earlier download; see download(). only the sequential
# backend looks for an earlier download, as the parallel ones always download
renv_download_parallel <- function(urls,
                                   destfiles,
                                   types,
                                   callback = NULL,
                                   alternates = NULL)
{

  # make sure we're using forward slashes uniformly
  urls <- chartr("\\", "/", urls)
  destfiles <- chartr("\\", "/", destfiles)

  # prefer curl when a callback is provided, since only the curl
  # backend supports streaming per-transfer progress via --write-out
  method <- renv_download_parallel_method()
  if (!is.null(callback) && method != "curl") {
    supported <- renv_download_parallel_supported_curl()
    if (!is.null(supported))
      method <- supported
  }

  switch(method,
    libcurl = renv_download_parallel_libcurl(urls, destfiles, types),
    curl    = renv_download_parallel_curl(urls, destfiles, types, callback = callback),
    renv_download_parallel_sequential(urls, destfiles, types, alternates)
  )

}

renv_download_parallel_method <- function() {

  method <- renv_download_method()

  supported <- case(
    method == "curl"    ~ renv_download_parallel_supported_curl(),
    method == "libcurl" ~ renv_download_parallel_supported_libcurl()
  )

  supported %||% "sequential"

}

# curl has '--parallel' since 7.66.0, but '--write-out' only gained the
# 'exitcode' and 'errormsg' variables that each transfer is reported with
# in 7.75.0. older versions print a warning in their place, and so a report
# that can't be read; see renv_download_parallel_curl()
renv_download_parallel_supported_curl <- function() {
  version <- catch(renv_curl_version())
  if (!inherits(version, "error") && version >= "7.75.0")
    return("curl")
}

renv_download_parallel_supported_libcurl <- function() {
  if (getRversion() >= "4.5.0")
    return("libcurl")
}

renv_download_parallel_curl <- function(urls, destfiles, types, callback = NULL) {

  n <- length(urls)

  # ensure parent directories exist
  for (destfile in destfiles)
    ensure_parent_directory(destfile)

  # %{stderr} routes --write-out output to stderr, which is unbuffered by
  # the C standard. without this, libc fully buffers stdout when connected
  # to a pipe, so curl --parallel holds all --write-out output until exit.
  # trailing sentinel ("renv-output-end") prevents strsplit dropping empty
  # fields like errormsg on success.
  fields <- c(
    "renv-output-begin",
    "%{filename_effective}",
    "%{http_code}",
    "%{size_download}",
    "%{time_total}",
    "%{exitcode}",
    "%{errormsg}",
    "renv-output-end"
  )
  writeout <- sprintf("write-out = \"%%{stderr}%s\\n\"", paste(fields, collapse = "\\t"))

  # per-URL config lines that must be repeated in each section (reset by next)
  perlines <- character()

  # https://github.com/rstudio/renv/issues/1739
  if (renv_platform_windows()) {
    enabled <- Sys.getenv("R_LIBCURL_SSL_REVOKE_BEST_EFFORT", unset = "TRUE")
    if (truthy(enabled))
      perlines <- c(perlines, "ssl-revoke-best-effort")
  }

  userconfig <- getOption("renv.curl.config", renv_download_curl_config())
  for (entry in userconfig)
    if (file.exists(entry))
      perlines <- c(perlines, sprintf("config = %s", renv_json_quote(entry)))

  # build a single combined config file with 'next' between URL sections;
  # this avoids the command-line length limit on Windows (cmd.exe: 8191 chars)
  all <- character()
  for (i in seq_len(n)) {

    if (i > 1L)
      all <- c(all, "next")

    section <- renv_download_curl_config_text(
      url      = urls[[i]],
      destfile = destfiles[[i]],
      type     = types[[i]],
      headers  = renv_download_custom_headers(urls[[i]])
    )

    all <- c(all, perlines, section, writeout)

  }

  configfile <- renv_scope_tempfile("renv-dl-config-")
  writeLines(all, con = configfile)

  # --parallel and --parallel-max are global (survive 'next')
  curl <- renv_curl_exe()
  maxjobs <- 16L

  # --parallel-immediate starts all connections at once instead of waiting
  # for the first to establish
  globalargs <- sprintf("--parallel --parallel-max %d --parallel-immediate", maxjobs)

  # download.file.extra is raw command-line format, so it can't go in the
  # config file; place it on the command line as a global option
  if (identical(getOption("download.file.method"), "curl")) {
    extra <- getOption("download.file.extra")
    if (length(extra))
      globalargs <- paste(globalargs, extra)
  }

  # stderr -> pipe (carries unbuffered --write-out), stdout -> /dev/null
  command <- sprintf(
    "%s %s --config %s 2>&1 >%s",
    renv_shell_path(curl), globalargs,
    renv_shell_path(configfile),
    nullfile()
  )

  results <- if (getRversion() >= "4.0") {
    renv_download_parallel_curl_socket(command, callback)
  } else {
    renv_download_parallel_curl_pipe(command, callback)
  }

  # curl creates the file once data arrives, so a transfer that failed before
  # then left alone what was there, such as an earlier download. only the file
  # can tell for those, as for a transfer that curl didn't report
  failed <- vapply(results[destfiles], function(result) {
    !is.null(result) && result$exitcode != "0" && result$size > 0
  }, logical(1L))

  renv_download_parallel_status(urls, destfiles, failed)

}

# run the curl command, passing each transfer to 'callback' as it completes.
# returns the exit code and size that curl reported for each transfer, by file
renv_download_parallel_curl_pipe <- function(command, callback) {

  conn <- renv_pipe_create(command)
  defer(close(conn))

  results <- list()

  while (TRUE) {

    # check for input
    line <- renv_pipe_readline(conn)
    if (length(line) == 0L)
      break

    # check for beginner marker
    if (!startsWith(line, "renv-output-begin\t"))
      next

    parts <- strsplit(line, "\t", fixed = TRUE)[[1L]]
    results[[parts[[2L]]]] <- list(
      exitcode = parts[[6L]],
      size     = as.numeric(parts[[4L]])
    )

    # invoke callback on our output
    if (!is.null(callback)) {
      callback(
        destfile = parts[[2L]],
        code     = parts[[3L]],
        size     = as.numeric(parts[[4L]]),
        time     = as.numeric(parts[[5L]]),
        exitcode = parts[[6L]],
        error    = parts[[7L]]
      )
    }

  }

  results

}

# as renv_download_parallel_curl_pipe(), with the command run by a helper
# process that sends each transfer to this one over a socket
renv_download_parallel_curl_socket <- function(command, callback) {

  server <- renv_socket_server()
  defer(close(server$socket))

  # on Windows, pipe() invokes cmd.exe /c <command>; wrap the whole
  # command in an extra pair of quotes so inner quotes are preserved.
  # only for the child: renv_pipe_create() does the same for the fallback
  piped <- command
  if (renv_platform_windows())
    piped <- paste0("\"", command, "\"")

  # build a self-contained R script that runs the curl command,
  # reads completion events from the pipe, and sends each one
  # to the parent over a persistent socket connection. the command isn't
  # run unless the parent answers, as the parent then runs it itself
  code <- expr({

    connect <- !!renv_socket_client
    socket <- connect(
      port    = !!server$port,
      token   = !!server$token,
      reply   = !!server$reply,
      hello   = list(type = "hello"),
      timeout = 60
    )

    conn <- pipe(!!piped, open = !!renv_pipe_mode())
    readline <- !!renv_pipe_readline

    on.exit(close(conn), add = TRUE)

    tryCatch({

      while (TRUE) {

        line <- readline(conn)
        if (length(line) == 0L)
          break

        if (!startsWith(line, "renv-output-begin\t"))
          next

        parts <- strsplit(line, "\t", fixed = TRUE)[[1L]]
        result <- list(
          type     = "result",
          destfile = parts[[2L]],
          code     = parts[[3L]],
          size     = as.numeric(parts[[4L]]),
          time     = as.numeric(parts[[5L]]),
          exitcode = parts[[6L]],
          error    = parts[[7L]]
        )

        serialize(result, socket)

      }

      serialize(list(type = "done"), socket)

    }, error = function(e) NULL)

    close(socket)

  })

  script <- tempfile("renv-dl-curl-", fileext = ".R")
  writeLines(deparse(code), con = script)

  system2(
    command = R(),
    args    = c("--vanilla", "-s", "-f", renv_shell_path(script)),
    stdout  = FALSE,
    stderr  = FALSE,
    wait    = FALSE
  )

  # accept the single child connection; short timeout to detect launch failure
  conn <- tryCatch(
    renv_socket_accept(server$socket, open = "r+b", timeout = 30),
    error = function(e) NULL
  )

  # child failed to start; fall back to blocking pipe method
  if (is.null(conn))
    return(renv_download_parallel_curl_pipe(command, callback))

  defer(close(conn))

  # likewise if something other than the child connected, or the child has
  # gone. the child runs nothing unless it's welcomed, so the command still
  # runs only once
  hello <- renv_socket_hello(conn, server)
  if (is.null(hello) || !renv_socket_welcome(conn, server))
    return(renv_download_parallel_curl_pipe(command, callback))

  results <- list()

  # receive results until the child sends "done" or the connection closes
  repeat {

    ready <- socketSelect(list(conn), write = FALSE, timeout = 60)
    if (!ready)
      next

    data <- tryCatch(unserialize(conn), error = function(e) NULL)

    if (is.null(data) || identical(data$type, "done"))
      break

    results[[data$destfile]] <- list(
      exitcode = data$exitcode,
      size     = data$size
    )

    if (!is.null(callback)) {
      callback(
        destfile = data$destfile,
        code     = data$code,
        size     = data$size,
        time     = data$time,
        exitcode = data$exitcode,
        error    = data$error
      )
    }

  }

  results

}

renv_download_parallel_libcurl <- function(urls, destfiles, types) {

  n <- length(urls)

  # ensure parent directories exist
  for (destfile in destfiles)
    ensure_parent_directory(destfile)

  # group URLs by their auth headers so we can pass uniform headers
  # to each download.file() call
  authkeys <- character(n)
  authvals <- vector("list", n)
  for (i in seq_len(n)) {
    auth <- renv_download_auth(urls[[i]], types[[i]])
    custom <- renv_download_custom_headers(urls[[i]])
    headers <- c(auth, custom)
    authvals[[i]] <- headers
    authkeys[[i]] <- paste(sort(paste(names(headers), headers, sep = "=")), collapse = "\n")
  }

  groups <- split(seq_len(n), authkeys)
  failed <- logical(n)

  for (group in groups) {

    gurls <- urls[group]
    gdest <- destfiles[group]
    headers <- authvals[[group[[1L]]]]

    # headers must be NULL rather than zero-length
    if (length(headers) == 0L)
      headers <- NULL

    # R warns about each transfer that fails as it happens. muffle those
    # warnings without unwinding, so that the other transfers can finish
    status <- tryCatch(
      withCallingHandlers(
        download.file(
          url      = gurls,
          destfile = gdest,
          method   = "libcurl",
          mode     = "wb",
          headers  = headers,
          quiet    = TRUE
        ),
        warning = function(w) invokeRestart("muffleWarning")
      ),
      error = function(e) {
        dlog("parallel", "libcurl download failed: %s", conditionMessage(e))
        e
      }
    )

    # R signals an error when every transfer failed. otherwise, the
    # 'retvals' attribute marks the transfers that failed; it's set only
    # when there was more than one. R empties each file as its transfer
    # starts, so a failed transfer leaves nothing from before in its file
    failed[group] <- if (inherits(status, "error"))
      TRUE
    else
      as.logical(attr(status, "retvals") %||% FALSE)

  }

  renv_download_parallel_status(urls, destfiles, failed)

}

# report which of the files a parallel download produced are usable: a file
# must be nonempty and, if it is named as an archive, readable as one. a
# server can answer a request with something else, such as an error page.
# download() lists each archive, but that takes a tar process for each file;
# here, an archive is only listed when its start doesn't show what it is. an
# archive damaged further in instead fails when its package is installed.
#
# 'failed' marks the transfers that the downloader reported as failed. such a
# transfer can leave part of the file behind, which may start like a valid
# archive, e.g. when the server closed the connection early. that part is
# removed, as is a file that isn't an archive below
renv_download_parallel_status <- function(urls, destfiles, failed) {

  unlink(destfiles[failed])
  ok <- !failed & file.exists(destfiles) & (file.size(destfiles) > 0L)

  for (i in which(ok)) {

    destfile <- destfiles[[i]]
    if (!renv_archive_suspicious(destfile))
      next

    status <- renv_download_check_archive(destfile)
    if (!inherits(status, "error"))
      next

    # remove the file, so that a retry doesn't take it for an earlier
    # download that's still up to date; see download()
    unlink(destfile)
    ok[[i]] <- FALSE

  }

  names(ok) <- names(urls) %||% urls
  ok

}

renv_download_parallel_sequential <- function(urls, destfiles, types, alternates = NULL) {

  alternates <- alternates %||% vector("list", length(urls))

  ok <- as.logical(.mapply(
    renv_download_parallel_sequential_impl,
    list(urls, destfiles, types, alternates),
    NULL
  ))

  names(ok) <- names(urls) %||% urls
  ok

}

renv_download_parallel_sequential_impl <- function(url, destfile, type, alternates = NULL) {

  path <- catch(
    download(
      url        = url,
      destfile   = destfile,
      type       = type,
      quiet      = TRUE,
      alternates = alternates
    )
  )

  if (inherits(path, "error"))
    return(FALSE)

  # an up-to-date copy of the file at an alternate path stood in for the
  # download, but the file is expected at 'destfile'; copy it there
  if (!file.exists(destfile)) {
    copied <- suppressWarnings(file.copy(path, destfile))
    if (!copied)
      unlink(destfile)
  }

  file.exists(destfile)

}

# nocov start

renv_download_wget <- function(url, destfile, type, request, headers) {

  renv_download_trace_begin(url, "wget")

  configfile <- renv_scope_tempfile("renv-download-config-")

  fields <- c(
    "user-agent" = renv_http_useragent(),
    "quiet"      = "on"
  )

  auth <- renv_download_auth(url, type)
  if (length(auth)) {
    authtext <- paste(names(auth), auth, sep = ": ")
    names(authtext) <- "header"
    fields <- c(fields, authtext)
  }

  if (length(headers)) {
    lines <- paste(names(headers), headers, sep = ": ")
    names(lines) <- "header"
    fields <- c(fields, lines)
  }

  keys <- names(fields)
  vals <- unlist(fields)
  text <- paste(keys, vals, sep = " = ")

  writeLines(text, con = configfile)
  renv_download_trace_request(text)

  args <- stack()

  if (identical(getOption("download.file.method"), "wget")) {
    extra <- getOption("download.file.extra")
    if (length(extra))
      args$push(extra)
  }

  args$push("--config", renv_shell_path(configfile))

  # NOTE: '-O' does not write headers to file; we need to manually redirect
  # in that case. let system2() perform the redirection, as system() doesn't
  # use a shell on Windows and so would pass '>' and '2>&1' to wget verbatim
  if (request == "HEAD") {
    args$push("--server-response", "--spider", renv_shell_quote(url))
    status <- suppressWarnings(
      system2("wget", args$data(), stdout = destfile, stderr = destfile)
    )
    return(status)
  }

  args$push("-O", renv_shell_path(destfile))
  args$push(renv_shell_quote(url))

  output <- suppressWarnings(
    system2("wget", args$data(), stdout = TRUE, stderr = TRUE)
  )

  renv_download_trace_result(output)

  status <- attr(output, "status", exact = TRUE) %||% 0L
  if (status != 0L)
    warning(output, call. = FALSE)

  status

}

# nocov end

renv_download_auth_type <- function(url) {

  github_hosts <- c(
    "https://api.github.com/",
    "https://raw.githubusercontent.com/"
  )

  for (host in github_hosts)
    if (startsWith(url, host))
      return("github")

  gitlab_hosts <- c(
    "https://gitlab.com/"
  )

  for (host in gitlab_hosts)
    if (startsWith(url, host))
      return("gitlab")

  bitbucket_hosts <- c(
    "https://api.bitbucket.org/",
    "https://bitbucket.org/"
  )

  for (host in bitbucket_hosts)
    if (startsWith(url, host))
      return("bitbucket")

  "unknown"

}

renv_download_auth <- function(url, type) {

  type <- tolower(type %||% renv_download_auth_type(url))
  if (!type %in% c("bitbucket", "github", "gitlab"))
    return(character())

  # a remote or a lockfile record can name any host, so the credentials in
  # the environment go only to the hosts renv was configured to use
  if (!renv_download_auth_trusted(url, type))
    return(renv_download_auth_untrusted(url, type))

  switch(
    type,
    bitbucket = renv_download_auth_bitbucket(),
    github    = renv_download_auth_github(url),
    gitlab    = renv_download_auth_gitlab()
  )

}

renv_download_auth_trusted <- function(url, type) {

  # the public hosts; lowercased, as the configured hosts are below
  if (identical(renv_download_auth_type(tolower(url)), type))
    return(TRUE)

  host <- switch(
    type,
    bitbucket = config$bitbucket.host(),
    github    = config$github.host(),
    gitlab    = config$gitlab.host()
  )

  # compare without the path, since the host's API and the archives it
  # serves can live under different paths
  origin <- renv_download_auth_origin(url)
  !is.na(origin) && origin %in% renv_download_auth_origin(host)

}

renv_download_auth_origin <- function(url) {

  # accept only a plain 'scheme://host[:port]' followed by a path, so that a
  # URL which tools could read as naming two different hosts matches neither
  pattern <- "^(https?://(?:[a-z0-9._-]+|\\[[0-9a-f:.]+\\])(:[0-9]+)?)(/.*)?$"
  url <- tolower(renv_retrieve_origin(url))
  if (!grepl(pattern, url, perl = TRUE))
    return(NA_character_)

  sub(pattern, "\\1", url, perl = TRUE)

}

renv_download_auth_untrusted <- function(url, type) {

  # the request is authenticated by a header from 'renv.download.headers',
  # so the environment's credentials are not what this host is missing
  custom <- renv_download_custom_headers(url)
  if (any(tolower(names(custom)) %in% c("authorization", "private-token")))
    return(character())

  # git's credential store is keyed by host, so whatever it holds for this
  # host was stored for it. most such hosts have nothing stored, so a lookup
  # that fails is not worth a warning
  if (type == "github") {
    token <- suppressWarnings(renv_download_auth_github_gitcreds(url))
    if (!is.null(token))
      return(c("Authorization" = paste("token", token)))
  }

  withheld <- switch(
    type,
    bitbucket = renv_download_auth_bitbucket(),
    github    = renv_bootstrap_github_token(),
    gitlab    = renv_download_auth_gitlab()
  )

  if (length(withheld))
    renv_download_auth_untrusted_report(url, type)

  character()

}

renv_download_auth_untrusted_report <- function(url, type) {

  # a single download asks for credentials several times
  origin <- renv_download_auth_origin(url)
  key <- paste(type, origin)
  if (key %in% the$download_auth_reported)
    return(invisible())

  the$download_auth_reported <- c(the$download_auth_reported, key)

  label <- switch(
    type,
    bitbucket = "Bitbucket",
    github    = "GitHub",
    gitlab    = "GitLab"
  )

  # written directly, since the requests made while resolving a remote are
  # quiet, and one that fails for want of credentials should say why.
  # a URL whose host cannot be read is not shown, as it may hold a login
  if (is.na(origin)) {
    fmt <- "- %s credentials were not sent with a request, as its URL does not name a host renv can check."
    return(writeLines(sprintf(fmt, label)))
  }

  fmt <- "- %s credentials were not sent to '%s', as renv is not configured to use this host."
  sent <- sprintf(fmt, label, origin)

  fmt <- "- Set the '%s.host' option if this host should receive them; see `?renv::config`."
  advice <- sprintf(fmt, type)

  writeLines(c(sent, advice))

}

renv_download_auth_bitbucket <- function() {

  user <-
    Sys.getenv("BITBUCKET_USER", unset = NA) %NA%
    Sys.getenv("BITBUCKET_USERNAME", unset = NA)

  pass <-
    Sys.getenv("BITBUCKET_PASS", unset = NA) %NA%
    Sys.getenv("BITBUCKET_PASSWORD", unset = NA)

  if (is.na(user) || is.na(pass))
    return(character())

  userpass <- paste(user, pass, sep = ":")
  c("Authorization" = paste("Basic", renv_base64_encode(userpass)))

}

renv_download_auth_github <- function(url) {

  token <- renv_download_auth_github_token(url)
  if (is.null(token))
    return(character())

  c("Authorization" = paste("token", token))

}

renv_download_auth_github_token <- function(url) {

  # check for an existing token from environment variable
  token <- renv_bootstrap_github_token()
  if (length(token))
    return(token)

  # if gitcreds is available, try to use it
  token <- renv_download_auth_github_gitcreds(url)
  if (!is.null(token))
    return(token)

  # ask the user to set a GITHUB_PAT
  if (once()) {
    writeLines(c(
      "- GitHub authentication credentials are not available.",
      "- Please set GITHUB_PAT, or ensure the 'gitcreds' package is installed.",
      "- See https://usethis.r-lib.org/articles/git-credentials.html for more details."
    ))
  }

}

renv_download_auth_github_gitcreds <- function(url) {

  enabled <-
    getOption("renv.gitcreds.enabled", default = TRUE) &&
    requireNamespace("gitcreds", quietly = TRUE)

  if (!enabled)
    return(NULL)

  # ensure URL has protocol pre-pended
  url <- renv_retrieve_origin(url)

  # use 'github.com' for credentials instead of 'api.github.com'; match the
  # whole host, so that a host which only begins this way keeps its own name
  url <- sub("^https://api[.]github[.]com(/|$)", "https://github.com\\1", url)

  # request credentials for URL; only its host is logged, as a URL can
  # hold a login
  host <- renv_download_auth_origin(url) %NA% "<unrecognized host>"
  dlog("download", "requesting git credentials for '%s'", host)
  creds <- tryCatch(
    gitcreds::gitcreds_get(url),
    error = function(cnd) {
      warning(conditionMessage(cnd))
      NULL
    }
  )

  creds$password

}

renv_download_auth_gitlab <- function() {

  pat <- Sys.getenv("GITLAB_PAT", unset = NA)
  if (is.na(pat))
    return(character())

  # sent as 'Authorization' rather than 'Private-Token', since curl drops
  # only the former when a redirect leads to another host
  c("Authorization" = paste("Bearer", pat))

}

renv_download_headers <- function(url, type = NULL, headers = NULL) {

  # check for compatible download method
  method <- renv_download_method()
  if (!method %in% c("libcurl", "curl", "wget"))
    return(list())

  # perform the download
  file <- renv_scope_tempfile("renv-headers-")

  status <- renv_download_impl(
    url      = url,
    destfile = file,
    type     = type,
    request  = "HEAD",
    headers  = headers %||% renv_download_custom_headers(url)
  )

  # check for failure
  failed <-
    inherits(status, "error") ||
    !identical(status, 0L) ||
    !file.exists(file)

  if (failed) {
    unlink(file)
    return(list())
  }

  # read the downloaded headers
  contents <- read(file)

  # if redirects were required, each set of headers will
  # be reported separately, so just report the final set
  # of headers (ie: ignore redirects)
  splat <- strsplit(contents, "\n\n", fixed = TRUE)[[1]]
  text <- strsplit(splat[[length(splat)]], "\n", fixed = TRUE)[[1]]

  # keep only header lines; wget indents its header lines, which the
  # properties reader would otherwise treat as continuation lines
  lines <- grep(":", text, fixed = TRUE, value = TRUE)
  headers <- catch(renv_properties_read(text = trimws(lines)))
  names(headers) <- tolower(names(headers))
  if (inherits(headers, "error"))
    return(list())

  headers

}

renv_download_size <- function(url, type = NULL, headers = NULL) {

  memoize(
    key   = url,
    value = renv_download_size_impl(url, type, headers)
  )

}

renv_download_size_impl <- function(url, type = NULL, headers = NULL) {

  headers <- catch(renv_download_headers(url, type, headers))
  if (inherits(headers, "error"))
    return(-1L)

  size <- headers[["x-gitlab-size"]]
  if (!is.null(size))
    return(as.numeric(size))

  size <- headers[["content-length"]]
  if (!is.null(size))
    return(as.numeric(size))

  return(-1L)

}

# select an appropriate download file method. we prefer curl
# when available as it's the most user-customizable of all the
# download methods; when not available, we fall back to libcurl
# and wget (in that order). note that we don't want to use the
# internal or wininet downloaders as we cannot set custom headers
# with those methods. users can force a method with the
# RENV_DOWNLOAD_FILE_METHOD environment variable but we generally
# want to override a user-specified 'download.file.method'
renv_download_method <- function() {

  method <- Sys.getenv("RENV_DOWNLOAD_METHOD", unset = NA)
  if (!is.na(method))
    return(method)

  method <- Sys.getenv("RENV_DOWNLOAD_FILE_METHOD", unset = NA)
  if (!is.na(method))
    return(method)

  # prefer curl if available
  if (nzchar(Sys.which("curl")))
    return("curl")

  # if curl is not available, use libcurl if available
  libcurl <- capabilities("libcurl")
  if (length(libcurl) && libcurl)
    return("libcurl")

  # on windows, just use wininet here
  if (renv_platform_windows())
    return("wininet")

  # if neither curl nor libcurl is available, prefer wget
  if (nzchar(Sys.which("wget")))
    return("wget")

  # all else fails, use the internal downloader
  "internal"

}

renv_download_report <- function(elapsed, file) {

  if (!renv_verbose())
    return()

  info <- renv_file_info(file)
  size <- if (testing())
    "XXXX bytes"
  else
    structure(info$size, class = "object_size")

  message <- renv_report_ok_message(
    message = format(size, units = "auto"),
    elapsed = elapsed
  )

  renv_download_status(message)

}

renv_download_check_archive <- function(destfile) {

  # validate the file exists
  if (!file.exists(destfile))
    return(FALSE)

  # validate archive type
  type <- renv_archive_type(destfile)
  if (type == "unknown")
    return(FALSE)

  # try listing files in the archive
  tryCatch({renv_archive_list(destfile); TRUE}, error = identity)

}

renv_download_local <- function(url, destfile, headers) {

  # only ever used for downloads from file URIs and server URIs
  ok <-
    grepl("^file:", url) ||
    !grepl("^[a-zA-Z]+://", url)

  if (!ok)
    return(FALSE)

  methods <- list(
    renv_download_local_copy,
    renv_download_local_default
  )

  for (method in methods) {

    # perform the copy
    before <- Sys.time()
    status <- catch(method(url, destfile, headers))
    after  <- Sys.time()

    # check for success
    if (!identical(status, TRUE))
      next

    # report download summary
    elapsed <- difftime(after, before, units = "auto")
    renv_download_report(elapsed, destfile)

    return(TRUE)

  }

  FALSE

}

renv_url_local_path <- function(url) {

  # remove file prefix (to get path to local / server file)
  url <- case(
    startsWith(url, "file:///") ~ substring(url, 8L),
    startsWith(url, "file://")  ~ substring(url, 6L),
    startsWith(url, "file:")    ~ substring(url, 6L),
    TRUE                        ~ url
  )

  # fix up file URIs to local paths on Windows
  if (renv_platform_windows()) {
    badpath <- grepl("^/[a-zA-Z]:", url)
    if (badpath)
      url <- substring(url, 2L)
  }

  url

}

renv_download_local_copy <- function(url, destfile, headers) {

  # convert the file URI to a local path
  url <- renv_url_local_path(url)

  # attempt to copy
  ensure_parent_directory(destfile)
  status <- catchall(renv_file_copy(url, destfile, overwrite = TRUE))
  if (!identical(status, TRUE))
    return(FALSE)

  TRUE

}

renv_download_local_default <- function(url, destfile, headers) {

  status <- renv_download_impl(
    url      = url,
    destfile = destfile,
    headers  = headers
  )

  identical(status, 0L)

}

renv_download_custom_headers <- function(url) {
  renv_bootstrap_download_custom_headers(url)
}

renv_download_available <- function(url) {

  # normalize separators (file URIs should normally use forward
  # slashes, even on Windows where the native separator is backslash)
  url <- chartr("\\", "/", url)

  # on Windows, try using our local curl binary if available
  renv_scope_downloader()

  # if we're not using curl, then use fallback method
  method <- renv_download_method()
  if (!identical(method, "curl"))
    return(renv_download_available_fallback(url))

  # otherwise, try a couple candidate methods
  methods <- list(
    renv_download_available_headers,
    renv_download_available_range
  )

  for (method in methods) {
    result <- catch(method(url))
    if (identical(result, TRUE))
      return(TRUE)
  }

  FALSE

}

renv_download_available_headers <- function(url) {

  status <- catchall(
    renv_download_headers(
      url     = url,
      type    = NULL,
      headers = renv_download_custom_headers(url)
    )
  )

  if (inherits(status, "condition"))
    return(FALSE)

  is.list(status) && length(status)

}

renv_download_available_range <- function(url) {

  destfile <- renv_scope_tempfile("renv-download-")

  # instruct curl to request only first byte
  extra <- c(
    if (identical(getOption("download.file.method"), "curl"))
      getOption("download.file.extra"),
    "-r 0-0"
  )

  renv_scope_options(download.file.extra = paste(extra, collapse = " "))

  # perform the download
  status <- catchall(
    renv_download_curl(
      url      = url,
      destfile = destfile,
      type     = NULL,
      request  = "GET",
      headers  = renv_download_custom_headers(url)
    )
  )

  if (inherits(status, "condition"))
    return(FALSE)

  # check for success
  identical(status, 0L)

}

renv_download_available_fallback <- function(url) {

  destfile <- renv_scope_tempfile("renv-download-")

  # just try downloading the requested URL
  status <- catchall(
    renv_download_impl(
      url      = url,
      destfile = destfile,
      type     = NULL,
      request  = "GET",
      headers  = renv_download_custom_headers(url)
    )
  )

  if (inherits(status, "condition"))
    return(FALSE)

  identical(status, 0L)

}

# 'method' and 'status' are the download method and the exit code of the
# program it ran, when that is how the failure was reported
renv_download_error <- function(url, fmt, ..., method = NULL, status = NULL) {

  msg <- sprintf(fmt, ...)
  renv_download_status(sprintf("\tERROR [%s]", msg))

  error <- simpleError(sprintf("error downloading '%s' [%s]", url, msg))
  error$method <- method
  error$status <- status
  stop(error)

}

# did this download fail without the server having answered? only the exit
# codes of curl can tell us: the proxy (5) or the host (6) could not be
# resolved, the connection failed (7), or the request timed out (28).
#
# don't add codes that curl uses when the server answered with an error, e.g.
# for a file it does not have. that is 22, but the curl 8.7.1 included with
# macOS exits with 56 when such an answer arrives over HTTP/2
renv_download_error_unreachable <- function(error) {
  identical(error$method, "curl") && isTRUE(error$status %in% c(5L, 6L, 7L, 28L))
}

# report the status of a completed download attempt -- printed eagerly by
# default, but stashed in 'the$download_status' when a caller has requested
# that download output be deferred; see 'renv_retrieve_package' for motivation
renv_download_status <- function(text) {

  if (!renv_verbose())
    return(invisible())

  if (is.null(the$download_status))
    writef("%s", text)
  else
    the$download_status <- text

  invisible()

}

renv_download_trace <- function() {
  getOption("renv.download.trace", default = FALSE)
}

renv_download_trace_begin <- function(url, type) {

  if (!renv_download_trace())
    return()

  fmt <- "Downloading '%s' [%s]"
  msg <- sprintf(fmt, url, type)

  title <- header(msg, n = 78L)
  writef(c("", title, ""))

}

renv_download_trace_request <- function(text) {

  if (!renv_download_trace())
    return()

  title <- header("Request", n = 78L, prefix = "##")
  writef(c(title, text, ""))

}

renv_download_trace_result <- function(output) {

  if (!renv_download_trace())
    return()

  title <- header("Output", prefix = "##", n = 78L)
  text <- if (empty(output)) "[no output generated]" else output
  all <- c(title, text, "")
  writef(all)

  status <- attr(output, "status", exact = TRUE) %||% 0L
  title <- header("Status", prefix = "##", n = 78L)
  all <- c(title, status, "")
  writef(all)

}
