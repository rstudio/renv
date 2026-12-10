
# set once a download of the P3M database fails without its host having answered
the$p3m_database_unreachable <- FALSE

renv_p3m_enabled <- function(type = NULL) {
  type <- type %||% getOption("pkgType", default = "source")
  !identical(type, "source") && config$ppm.enabled()
}

renv_p3m_database_path <- function() {
  renv_paths_p3m("packages.rds")
}

renv_p3m_database_encode <- function(database) {
  database <- as.list(database)
  encoded <- lapply(database, renv_p3m_database_encode_impl)
  encoded[order(names(encoded))]
}

renv_p3m_database_encode_impl <- function(entry) {

  entry <- as.list(entry)
  keys <- names(entry)
  vals <- unlist(entry)

  splat <- strsplit(keys, " ", fixed = TRUE)

  encoded <- data_frame(
    Package          = map_chr(splat, `[[`, 1L),
    Version          = map_chr(splat, `[[`, 2L),
    Date             = as.integer(vals)
  )

  encoded <- encoded[order(encoded$Package, encoded$Version), ]
  rownames(encoded) <- NULL

  encoded$Package <- as.factor(encoded$Package)
  encoded$Version <- as.factor(encoded$Version)

  encoded

}

renv_p3m_database_decode <- function(encoded) {
  decoded <- lapply(encoded, renv_p3m_database_decode_impl)
  list2env(decoded, parent = emptyenv())
}

renv_p3m_database_decode_impl <- function(entry) {

  entry$Package <- as.character(entry$Package)
  entry$Version <- as.character(entry$Version)

  keys <- paste(entry$Package, entry$Version)
  vals <- as.list(entry$Date)
  names(vals) <- keys

  envir <- list2env(vals, parent = emptyenv())
  attr(envir, "keys") <- keys

  envir

}

renv_p3m_database_save <- function(database, path = NULL) {

  path <- path %||% renv_p3m_database_path()
  ensure_parent_directory(path)

  encoded <- renv_p3m_database_encode(database)

  conn <- xzfile(path)
  defer(close(conn))
  saveRDS(encoded, file = conn, version = 2L)

}

renv_p3m_database_load <- function(path = NULL) {

  filebacked(
    context  = "renv_p3m_database_load",
    path     = path %||% renv_p3m_database_path(),
    callback = renv_p3m_database_load_impl
  )

}

renv_p3m_database_load_impl <- function(path) {

  # read from database file if it exists
  if (file.exists(path)) {
    encoded <- readRDS(path)
    return(renv_p3m_database_decode(encoded))
  }

  # otherwise, initialize a new database
  new.env(parent = emptyenv())

}

renv_p3m_database_dates <- function(version, all = TRUE) {

  # release dates for old versions of R
  releases <- c(
    "3.2" = "2015-04-16",
    "3.3" = "2016-05-03",
    "3.4" = "2017-04-21",
    "3.5" = "2018-04-23",
    "3.6" = "2019-04-26",
    "4.0" = "2020-04-24",
    "4.1" = "2021-05-18",
    "4.2" = "2022-04-22",
    "4.3" = "2023-04-21",
    "4.4" = "2024-04-24",
    "4.5" = "2025-04-11",
    "4.6" = "2026-04-24",
    "4.7" = "2027-04-24",  # a guess
    "4.8" = "2028-04-24",  # a guess
    NULL
  )

  # find the start date
  index <- match(version, names(releases))
  if (is.na(index))
    stopf("no known release date for R %s", version)

  start <- as.Date(releases[[index]])
  if (!all)
    return(start)

  # form end date (ensure not in future)
  # we look 2 releases in the future as R builds binaries for
  # the previous releases of R as well
  end <- min(
    as.Date(releases[[index + 2L]]),
    as.Date(Sys.time(), tz = "UTC")
  )

  # generate list of dates
  seq(start, end, by = 1L)

}

renv_p3m_database_key <- function(platform, version) {
  sprintf("/bin/%s/contrib/%s", platform, version)
}

renv_p3m_database_update <- function(platform, version, dates = NULL) {

  # load database
  database <- renv_p3m_database_load()

  # get reference to entry in database (initialize if not yet created)
  suffix <- renv_p3m_database_key(platform, version)
  database[[suffix]] <- database[[suffix]] %||% new.env(parent = emptyenv())
  entry <- database[[suffix]]

  # rough release dates for R releases
  dates <- as.list(dates %||% renv_p3m_database_dates(version))

  for (date in dates) {

    # attempt to update our database entry for this date
    url <- renv_p3m_url(date, suffix)
    tryCatch(
      renv_p3m_database_update_impl(date, url, entry),
      error = warnify
    )

  }

  # save at end
  printf("[%s]: saving database ... ", date)
  renv_p3m_database_save(database)
  writef("DONE")

}

renv_p3m_database_update_impl <- function(date, url, entry) {

  printf("[%s]: updating package database ... ", date)

  # get date as number of days since epoch
  idate <- as.integer(date)

  # retrieve available packages
  errors <- new.env(parent = emptyenv())
  db <- renv_available_packages_query_impl(url, "binary", errors)
  if (is.null(db)) {
    writef("ERROR")
    return(FALSE)
  }

  # insert packages into database
  for (i in seq_len(nrow(db))) {

    # construct key for index
    name <- db[i, "Package"]
    vers <- db[i, "Version"]
    key <- paste(name, vers)

    # update database
    entry[[key]] <- max(entry[[key]] %||% 0L, idate)

  }

  writef("OK")
  TRUE

}

renv_p3m_url <- function(date, suffix) {
  default <- "https://packagemanager.posit.co/cran"
  root <- Sys.getenv("RENV_MRAN_URL", unset = default)
  snapshot <- file.path(root, date)
  paste(snapshot, suffix, sep = "")
}

renv_p3m_database_url <- function() {
  default <- "https://rstudio-buildtools.s3.amazonaws.com/renv/package-manager/packages.rds"
  Sys.getenv("RENV_MRAN_DATABASE_URL", unset = default)
}

renv_p3m_database_refresh <- function(explicit = TRUE) {

  if (explicit)
    return(renv_p3m_database_refresh_impl())

  # this is called ahead of each lookup in the database, and so many times
  # during an install. memoize what came of the first attempt rather than
  # whether one was needed: that stays true after a download, and a download
  # that fails can take minutes to do so (#2577)
  status <- dynamic(
    key   = list(),
    value = catch(renv_p3m_database_refresh_auto())
  )

  if (inherits(status, "error"))
    stop(status)

  invisible(status)

}

renv_p3m_database_refresh_auto <- function() {

  if (!renv_p3m_database_refresh_required())
    return(FALSE)

  if (the$p3m_database_unreachable)
    stopf("the P3M database could not be reached earlier in this R session")

  status <- catch(renv_p3m_database_refresh_impl())
  if (!inherits(status, "error"))
    return(TRUE)

  # an answer with an error costs little to ask for again in the next call;
  # only give up for the session if the host didn't answer
  if (!renv_download_error_unreachable(status))
    stop(status)

  # set this before warning, as the warning is an error with options(warn = 2)
  the$p3m_database_unreachable <- TRUE

  # a warning rather than output: this is said only once, and so must not be
  # lost when output is turned off
  fmt <- "'%s' could not be reached; renv will not try to download the P3M database again in this R session."
  parts <- c(
    sprintf(fmt, renv_p3m_database_url()),
    "Set options(renv.config.ppm.enabled = FALSE) to keep renv from looking for P3M binaries."
  )

  warning(paste(parts, collapse = "\n"), call. = FALSE)
  stop(status)

}

renv_p3m_database_refresh_required <- function() {

  # if the cache doesn't exist, we must refresh
  path <- renv_p3m_database_path()
  if (!file.exists(path))
    return(TRUE)

  # if we're using an older version of R, but we have newer package
  # versions available in the cache, we don't need to refresh
  db <- tryCatch(renv_p3m_database_load(), error = identity)
  if (!inherits(db, "error")) {
    keys <- names(db)
    versions <- unique(basename(keys))
    if (any(versions > getRversion()))
      return(FALSE)
  }

  # read the file mtime
  info <- renv_file_info(path)
  if (is.na(info$mtime))
    return(FALSE)

  # if it's older than a day, then we should update
  difftime(Sys.time(), info$mtime, units = "days") > 1

}

renv_p3m_database_refresh_impl <- function() {

  url  <- renv_p3m_database_url()
  path <- renv_p3m_database_path()

  if (nzchar(url) && nzchar(path)) {
    ensure_parent_directory(path)
    download(url = url, destfile = path, quiet = TRUE)
  }

}

renv_p3m_database_sync <- function(platform, version) {

  # read database
  database <- renv_p3m_database_load()

  # read entry for this platform + version combo
  key <- renv_p3m_database_key(platform, version)
  entry <- database[[key]]
  if (is.null(entry)) {
    database[[key]] <- new.env(parent = emptyenv())
    entry <- database[[key]]
  }

  # get the last known updated date
  last <- max(0L, as.integer(as.list(entry)))
  if (identical(last, 0L)) {
    date <- renv_p3m_database_dates(version, all = FALSE)
    last <- as.integer(date)
  }

  # get yesterday's date
  now <- as.integer(as.Date(Sys.time(), tz = "UTC")) - 1L

  # sync up to the last version's release date
  dates <- as.integer(renv_p3m_database_dates(version))
  now <- min(now, max(dates))

  # if we've already in sync, nothing to do
  if (last >= now)
    return(FALSE)

  # invoke update for missing dates
  writef("==> Synchronizing database (%s/%s)", platform, version)
  dates <- as.Date(seq(last + 1L, now, by = 1L), origin = "1970-01-01")
  renv_p3m_database_update(platform, version, dates)
  writef("Finished synchronizing database (%s/%s)", platform, version)

  # return TRUE to indicate update occurred
  return(TRUE)

}

renv_p3m_database_sync_all <- function() {

  tryCatch(
    renv_p3m_database_sync_all_impl(),
    interrupt = identity
  )

}

renv_p3m_database_sync_all_impl <- function() {

  # NOTE: this needs to be manually updated since the binary URL for
  # packages can change from version to version, especially on macOS.
  # the keys are looked up via contrib.url(), so they must match the
  # layout of https://cran.r-project.org/bin/macosx/ exactly -- p3m
  # serves other spellings too, but no R installation asks for them.

#  # R 3.2
#  renv_p3m_database_sync("windows", "3.2")
#  renv_p3m_database_sync("macosx/mavericks", "3.2")
#
#  # R 3.3
#  renv_p3m_database_sync("windows", "3.3")
#  renv_p3m_database_sync("macosx/mavericks", "3.3")
#
#  # R 3.4
#  renv_p3m_database_sync("windows", "3.4")
#  renv_p3m_database_sync("macosx/el-capitan", "3.4")
#
#  # R 3.5
#  renv_p3m_database_sync("windows", "3.5")
#  renv_p3m_database_sync("macosx/el-capitan", "3.5")
#
#  # R 3.6
#  renv_p3m_database_sync("windows", "3.6")
#  renv_p3m_database_sync("macosx/el-capitan", "3.6")
#
#  # R 4.0
#  renv_p3m_database_sync("windows", "4.0")
#  renv_p3m_database_sync("macosx", "4.0")

  # R 4.1
  renv_p3m_database_sync("windows", "4.1")
  renv_p3m_database_sync("macosx", "4.1")
  renv_p3m_database_sync("macosx/big-sur-arm64", "4.1")

  # R 4.2
  renv_p3m_database_sync("windows", "4.2")
  renv_p3m_database_sync("macosx", "4.2")
  renv_p3m_database_sync("macosx/big-sur-arm64", "4.2")

  # R 4.3
  renv_p3m_database_sync("windows", "4.3")
  renv_p3m_database_sync("macosx/big-sur-x86_64", "4.3")
  renv_p3m_database_sync("macosx/big-sur-arm64", "4.3")

  # R 4.4
  renv_p3m_database_sync("windows", "4.4")
  renv_p3m_database_sync("macosx/big-sur-x86_64", "4.4")
  renv_p3m_database_sync("macosx/big-sur-arm64", "4.4")

  # R 4.5
  renv_p3m_database_sync("windows", "4.5")
  renv_p3m_database_sync("macosx/big-sur-x86_64", "4.5")
  renv_p3m_database_sync("macosx/big-sur-arm64", "4.5")

  # R 4.6
  renv_p3m_database_sync("windows", "4.6")
  renv_p3m_database_sync("macosx/big-sur-x86_64", "4.6")
  renv_p3m_database_sync("macosx/sonoma-arm64", "4.6")

}
