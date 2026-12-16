the$rejected_packages <- new.env(parent = emptyenv())

# set once a request to crandb fails without crandb having answered
the$crandb_unreachable <- FALSE

# tools for querying information about packages available on CRAN.
# note that this does _not_ merge package entries from multiple repositories;
# rather, a list of databases is returned (one for each repository)
available_packages <- function(type,
                               repos = NULL,
                               limit = NULL,
                               quiet = FALSE)
{
  dynamic(

    key = list(
      type = type,
      repos = repos %||% getOption("repos")
    ),

    value = renv_available_packages_impl(
      type   = type,
      repos  = repos,
      limit  = limit,
      quiet  = quiet
    )

  )
}

renv_available_packages_impl <- function(type,
                                         repos = NULL,
                                         limit = NULL,
                                         quiet = FALSE)
{
  limit <- limit %||% Sys.getenv("R_AVAILABLE_PACKAGES_CACHE_CONTROL_MAX_AGE", "3600")
  repos <- renv_repos_normalize(repos %||% getOption("repos"))

  # invalidate cache if http_proxy or https_proxy environment variables change,
  # since those could effect (or even re-direct?) repository URLs
  envkeys <- c("http_proxy", "https_proxy", "HTTP_PROXY", "HTTPS_PROXY")
  envvals <- Sys.getenv(envkeys, unset = NA)

  # invalidate the cache if 'renv.download.headers' changes as well
  headers <- getOption("renv.download.headers")
  key <- list(repos = repos, type = type, headers = headers, envvals)

  # retrieve available packages
  if (length(repos)) index(
    scope = "available-packages",
    key   = key,
    value = renv_available_packages_query(type, repos, quiet),
    limit = as.integer(limit)
  )

}

renv_available_packages_query <- function(type, repos, quiet = FALSE) {

  if (quiet)
    renv_scope_options(renv.verbose = FALSE)

  fmt <- "- Querying repositories for available %s packages ... "
  printf(fmt, type)

  # exclude repositories which are known to not have packages available
  if (type == "binary") {
    ignored <- setdiff(grep("^BioC", names(repos), value = TRUE), "BioCsoft")
    repos <- repos[setdiff(names(repos), ignored)]
  }

  # request repositories
  urls <- contrib.url(repos, type)
  errors <- new.env(parent = emptyenv())
  dbs <- map(urls, renv_available_packages_query_impl, type = type, errors = errors)
  names(dbs) <- names(repos)

  # notify finished
  writef("Done!")

  # propagate errors
  errors <- as.list(errors)
  if (empty(errors))
    return(dbs)

  header <- "renv was unable to query available packages from the following repositories:"
  msgs <- enum_chr(errors, function(url, cnds) {
    msgs <- map_chr(cnds, conditionMessage)
    paste(c(header(url), msgs, ""), collapse = "\n")
  })

  bulletin(header, msgs)

  # signal that this is a partial result, so it isn't cached in the index --
  # failed repositories should be re-queried on the next call (#2350)
  renv_condition_signal("renv.index.skip", errors)

  filter(dbs, Negate(is.null))

}

renv_available_packages_query_impl_packages_rds <- function(url) {
  path <- file.path(url, "PACKAGES.rds")
  destfile <- renv_scope_tempfile("renv-packages-", fileext = ".rds")

  download(url = path, destfile = destfile, quiet = TRUE)
  suppressWarnings(readRDS(destfile))
}

renv_available_packages_query_impl_packages_gz <- function(url) {
  path <- file.path(url, "PACKAGES.gz")
  destfile <- renv_scope_tempfile("renv-packages-", fileext = ".gz")

  download(url = path, destfile = destfile, quiet = TRUE)
  suppressWarnings(read.dcf(destfile))
}

renv_available_packages_query_impl_packages <- function(url) {
  path <- file.path(url, "PACKAGES")
  destfile <- renv_scope_tempfile("renv-packages-")

  download(url = path, destfile = destfile, quiet = TRUE)
  suppressWarnings(read.dcf(destfile))
}

renv_available_packages_query_impl <- function(url, type, errors) {

  # define query_impl methods for the different PACKAGES
  methods <- list(
    renv_available_packages_query_impl_packages_rds,
    renv_available_packages_query_impl_packages_gz,
    renv_available_packages_query_impl_packages
  )

  stack <- stack()
  seize <- function(restart) {
    function(condition) {
      stack$push(condition)
      invokeRestart(restart)
    }
  }

  for (method in methods) {

    db <- withCallingHandlers(
      catch(method(url)),
      warning = seize(restart = "muffleWarning"),
      message = seize(restart = "muffleMessage")
    )

    if (inherits(db, "error")) {
      stack$push(db)
      next
    }

    return(renv_available_packages_success(db, url, type))

  }

  assign(url, stack$data(), envir = errors)
  NULL

}

renv_available_packages_success <- function(db, url, type) {

  # https://github.com/rstudio/renv/issues/1706
  if (empty(db))
    return(data.frame())

  # convert to data.frame
  db <- as_data_frame(db)
  if (nrow(db) == 0L)
    return(db)

  # build repository url
  repository <- rep.int(url, nrow(db))

  # update with path
  path <- db$Path
  if (length(path)) {
    set <- !is.na(path)
    repository[set] <- paste(url, path[set], sep = "/")
  }

  # set it
  db$Repository <- repository

  # add in necessary missing columns
  required <- c(
    "Package", "Version", "Priority",
    "Depends", "Imports", "LinkingTo", "Suggests", "Enhances", "Remotes",
    "License", "License_is_FOSS", "License_restricts_use",
    "OS_type", "Archs", "MD5sum",
    if (type %in% "source") "NeedsCompilation",
    "File", "Repository"
  )

  missing <- setdiff(required, names(db))
  db[missing] <- NA_character_
  db <- db[required]

  # filter as appropriate
  db <- renv_available_packages_filter(db)

  # remove row names
  row.names(db) <- NULL

  # ok
  db

}

renv_available_packages_entry <- function(package,
                                          type   = "source",
                                          repos  = NULL,
                                          filter = NULL,
                                          quiet  = FALSE,
                                          prefer = NULL)
{

  # if filter is a string, treat it as an explicit version requirement
  version <- NULL
  if (is.character(filter)) {
    version <- filter
    filter <- function(entries) {
      matches <- which(entries$Version == version)
      candidate <- head(matches, n = 1L)
      entries[candidate, ]
    }
  }

  # by default, provide a filter that selects the newest-available package
  filter <- filter %||% function(entries) {
    version <- numeric_version(entries$Version)
    ordered <- order(version, decreasing = TRUE)
    entries[ordered[[1]], ]
  }

  # if 'prefer' was supplied as a repository URL, include it
  repos <- repos %||% as.list(getOption("repos"))
  if (is.character(prefer)) {

    # ensure repositories are named
    nms <- names(prefer) %||% rep.int("", length(prefer))
    nms[!nzchar(nms)] <- prefer[!nzchar(nms)]
    names(prefer) <- nms

    # include any 'prefer' repositories that were supplied as URLs
    # normalize first, as these may already include a contrib url suffix
    isurl <- grep("^\\w+://", prefer)
    if (length(isurl))
      prefer[isurl] <- renv_repos_baseurl(prefer[isurl])
    repos <- c(prefer[isurl], repos)

  }

  # read available packages
  dbs <- available_packages(
    type  = type,
    repos = repos,
    quiet = quiet
  )

  # if a preferred repository is marked and available, prefer using that
  if (is.character(prefer)) {
    idx <- omit_if(match(names(prefer), names(dbs)), is.na)
    ord <- c(idx, setdiff(seq_along(dbs), idx))
    dbs <- dbs[ord]
  }

  # iterate through repositories, and find first matching
  for (i in seq_along(dbs)) {

    db <- dbs[[i]]
    matches <- which(db$Package == package)
    if (empty(matches))
      next

    entries <- db[matches, ]
    entry <- filter(entries)
    if (nrow(entry) == 0)
      next

    entry[["Type"]] <- type
    entry[["Name"]] <- names(dbs)[[i]] %||% ""
    return(entry)

  }

  # report package + version if both available
  pkgver <- if (length(version))
    paste(package, version)
  else
    package

  fmt <- "failed to find %s for '%s' in package repositories"
  stopf(fmt, type, pkgver)

}

renv_available_packages_record <- function(entry, type) {

  # check if this record was already tagged
  if (renv_record_tagged(entry))
    return(entry)

  # otherwise, construct it
  record <- entry

  if (identical(record$Name, "__renv_cellar__")) {
    record$Source     <- "Cellar"
    record$Repository <- NULL
    record$Name       <- NULL
  } else {
    record$Source     <- "Repository"
    record$Repository <- entry$Name
    record$Name       <- NULL
  }

  # form url
  url <- entry$Repository
  path <- entry$Path
  name <- entry$Name

  # if path was supplied, it should be used relative
  # to the repository URL
  if (length(path) && !is.na(path))
    url <- paste(url, path, sep = "/")

  renv_record_tag(
    record = record,
    type   = type,
    url    = url,
    name   = name
  )

}

renv_available_packages_latest_repos_impl <- function(package, type, repos) {

  # get available packages
  dbs <- available_packages(
    type  = type,
    repos = repos,
    quiet = TRUE
  )

  fields <- c(
    "Package", "Version",
    "OS_type", "NeedsCompilation",
    "Repository", "Path", "File"
  )

  entries <- bapply(dbs, function(db) {

    # extract entries for this package
    entries <- rows(db, db$Package == package)
    if (nrow(entries) == 0L)
      return(entries)

    # keep only compatible rows + the required fields
    cols(entries, intersect(fields, names(db)))

  }, index = "Name")

  if (is.null(entries))
    return(NULL)

  # sort based on version
  version <- numeric_version(entries$Version)
  ordered <- order(version, decreasing = TRUE)

  # extract newest entry
  entry <- as.list(entries[ordered[[1L]], ])

  # remove an NA file entry if necessary
  # https://github.com/rstudio/renv/issues/1045
  if (length(entry$File) && is.na(entry$File))
    entry$File <- NULL

  # return newest-available version
  renv_available_packages_record(entry, type)

}

renv_available_packages_latest <- function(package,
                                           type = NULL,
                                           repos = NULL,
                                           crandb = TRUE,
                                           p3m = TRUE)
{
  # the sources consulted for this lookup, in strict precedence order: the
  # first one to name a version wins, and the configured repositories always
  # get the first word.
  #
  # the repositories determine what can actually be installed, and
  # available_packages() already drops versions whose R requirement the current
  # session can't satisfy -- so the later sources exist to name a compatible
  # version when the repositories have none. those sources are not restricted
  # to the configured repositories, so when one names a newer version than the
  # repositories carry, that version generally isn't installable from them:
  # acting on it yields a failed download, an archive fallback that fails for
  # packages still live on CRAN (#1735), or a source build where the
  # repositories had a binary all along (#2345)
  #
  # the cellar comes second. it is a fallback, a place to park a package that
  # its own source cannot supply, so it is only asked for the newest version
  # of a package that no repository has. a version that is asked for is looked
  # up in it elsewhere, by that version: renv_retrieve_cellar_find() and
  # renv_graph_description_cellar_find()
  # https://github.com/rstudio/renv/issues/2666
  #
  # P3M comes next: when the repositories have no candidate, prefer a concrete
  # historical binary over the version hint from crandb or a source archive.
  # the repositories still get the first word, so P3M cannot override a version
  # selected by a configured repository (#1901)
  #
  # crandb differs from the other sources: it only names a version, without
  # saying where that version can be installed from, and it knows nothing of
  # the repositories being asked about. that is useful when looking for a
  # version to install, but not when asking whether those repositories provide
  # a package; callers asking the latter must pass 'crandb = FALSE'
  #
  # P3M is not one of the repositories being asked about either. callers that
  # may only use those repositories must pass 'p3m = FALSE'
  methods <- list(
    renv_available_packages_latest_repos,
    renv_available_packages_latest_cellar,
    if (p3m && renv_p3m_enabled(type))
      renv_available_packages_latest_p3m,
    if (crandb)
      renv_available_packages_latest_crandb,
    if (getOption("renv.install.allowArchivedPackages", default = FALSE))
      renv_available_packages_latest_archive
  )

  errors <- stack()

  for (method in methods) {

    if (is.null(method))
      next

    entry <- catch(method(package, type, repos))
    if (inherits(entry, "error")) {
      errors$push(entry)
      next
    }

    if (!is.null(entry))
      return(entry)

  }

  # nothing named a version; report whatever went wrong along the way
  map(errors$data(), warning)

  entry <- the$rejected_packages[[package]]
  if (!is.null(entry))
    stopf("package '%s' is not available\n- %s", package, entry$reason)

  stopf("package '%s' is not available", package)

}

renv_available_packages_latest_cellar <- function(package,
                                                  type = NULL,
                                                  repos = NULL)
{
  type <- type %||% getOption("pkgType")
  renv_graph_description_cellar_find(package, type = type)
}

renv_available_packages_latest_p3m <- function(package,
                                               type = NULL,
                                               repos = NULL)
{
  type <- type %||% getOption("pkgType", default = "source")
  if (identical(type, "source"))
    return(NULL)

  # ensure local p3m database is up-to-date
  renv_p3m_database_refresh(explicit = FALSE)

  # attempt to read it
  database <- catch(renv_p3m_database_load())
  if (inherits(database, "error"))
    return(database)

  # get entry for this version of R + platform
  suffix <- contrib.url("", type = "binary")
  entry <- database[[suffix]]
  if (is.null(entry))
    return(NULL)

  # find all available packages
  keys <- attr(entry, "keys")
  pattern <- paste0("^", package, " ")
  matching <- grep(pattern, keys, perl = TRUE, value = TRUE)
  if (empty(matching))
    return(NULL)

  # take the latest-available package
  entries <- unlist(mget(matching, envir = entry))
  sorted <- sort(entries, decreasing = TRUE)
  key <- names(sorted)[[1L]]
  idate <- sorted[[1L]]

  # split into package, version
  index <- regexpr(" ", key, fixed = TRUE)
  version <- substring(key, index + 1)

  # return an appropriate record
  record <- list(
    Package    = package,
    Version    = version,
    Source     = "Repository",
    Repository = "P3M"
  )

  # convert from integer to date
  date <- as.Date(idate, origin = "1970-01-01")

  # form url to binary package
  base <- renv_p3m_url(date, suffix)
  name <- renv_retrieve_name(record, type = "binary")
  url <- file.path(base, name)

  # tag record with url + type
  renv_record_tag(
    record = record,
    type   = "binary",
    url    = dirname(url),
    name   = "P3M"
  )
}

renv_available_packages_latest_archive_query <- function(repo) {

  # use a dynamic layer over the index, so that failed queries -- which are
  # not written to the index -- are still only attempted once per operation
  dynamic(
    key = list(repo = repo),
    value = renv_available_packages_latest_archive_query_index(repo)
  )

}

renv_available_packages_latest_archive_query_index <- function(repo) {

  index(
    scope = "available-packages-archive",
    key   = repo,
    value = tryCatch(
      renv_available_packages_latest_archive_query_impl(repo),
      error = function(e) {
        # the failure may be transient, so avoid caching it (#2350)
        renv_condition_signal("renv.index.skip")
        list()
      }
    )
  )

}

renv_available_packages_latest_archive_query_impl <- function(repo) {
  url <- file.path(repo, "src/contrib/Meta/archive.rds")
  destfile <- download(url, destfile = tempfile("archive-", fileext = ".rds"), quiet = TRUE)
  readRDS(destfile)
}

renv_available_packages_latest_archive <- function(package,
                                                   type = NULL,
                                                   repos = NULL)
{
  # a CRAN-style archive only ever holds source tarballs. honor binary-only
  # requests rather than silently building from source; "both" still permits
  # this source fallback
  type <- type %||% getOption("pkgType", default = "source")
  if (grepl("\\bbinary\\b", type))
    return(NULL)

  repos <- repos %||% getOption("repos")

  for (i in seq_along(repos)) {

    # extract pieces of interest. repositories may be unnamed or only partly
    # named, in which case the URL doubles as the name -- assigning NULL would
    # instead delete the Repository field that renv_retrieve_repos_archive()
    # uses to find this package again
    repo <- repos[[i]]
    name <- names(repos)[[i]] %||% ""
    if (!nzchar(name))
      name <- repo

    # check for potential packages in archive
    archive <- renv_available_packages_latest_archive_query(repo)
    entries <- archive[[package]]
    if (NROW(entries) == 0L)
      next

    # parse the package name + version from the row names
    parsed <- renv_package_filename_parse(row.names(entries))
    if (nrow(parsed) == 0L)
      next

    # put it into a data.frame
    version <- parsed$Version
    data <- data.frame(Package = parsed$Package, Version = version)

    # take the newest version
    ord <- order(numeric_version(version), decreasing = TRUE)
    entry <- as.list(data[ord[[1L]], ])
    entry$Source <- "Repository"
    entry$Repository <- name

    # resolve where this repository keeps its archived tarballs, so the record
    # carries a URL the download machinery can actually use. a repository whose
    # archive layout we can't determine is no use to us, so move on
    root <- catch(renv_retrieve_repos_archive_root(repo, entry))
    if (inherits(root, "error") || is.null(root))
      next

    return(renv_record_tag_archive(entry, type = "source", url = root, name = name))

  }

  NULL

}

# Query crandb API to find the newest version of a package
# that is compatible with the current version of R
renv_available_packages_latest_crandb <- function(package,
                                                  type = NULL,
                                                  repos = NULL)
{
  # check if crandb lookups are enabled
  if (!config$crandb.enabled())
    return(NULL)

  # query crandb for all versions of this package
  json <- renv_available_packages_crandb_query(package)
  if (is.null(json))
    return(NULL)

  # crandb also has records of packages which have been archived on CRAN;
  # installing those is opt-in, as it is for the repository archive lookup
  # in renv_available_packages_latest()
  archived <- identical(json$archived, TRUE)
  if (archived && !getOption("renv.install.allowArchivedPackages", default = FALSE))
    return(NULL)

  versions <- json$versions
  if (is.null(versions) || length(versions) == 0L)
    return(NULL)

  # get current R version
  rversion <- getRversion()

  # find versions compatible with this R version
  compatible <- Filter(function(v) {
    renv_available_packages_crandb_r_compatible(versions[[v]], rversion)
  }, names(versions))

  if (length(compatible) == 0L)
    return(NULL)

  # sort by version and take the newest; keep original version string (e.g. "1.6-5")
  # so archive tarball names match CRAN (Matrix_1.6-5.tar.gz not Matrix_1.6.5.tar.gz)
  ord <- order(numeric_version(compatible), decreasing = TRUE)
  newest <- compatible[ord[[1L]]]

  # use first repository name if available
  repos <- repos %||% getOption("repos")
  reponame <- names(repos)[[1L]] %||% "CRAN"

  list(
    Package    = package,
    Version    = newest,
    Source     = "Repository",
    Repository = reponame
  )

}

renv_available_packages_crandb_query <- function(package) {

  memoize(
    key   = package,
    value = renv_available_packages_crandb_query_impl(package),
    scope = "crandb-history"
  )

}

renv_available_packages_crandb_query_impl <- function(package) {

  url <- sprintf("https://crandb.r-pkg.org/%s/all", URLencode(package, reserved = TRUE))
  destfile <- tempfile("renv-crandb-", fileext = ".json")

  status <- catch(renv_available_packages_crandb_download(url, destfile))
  if (inherits(status, "error"))
    return(NULL)

  # a response we can't parse is a failure like any other; return NULL so
  # that it isn't memoized, and the next lookup tries again
  json <- catch(renv_json_read(destfile))
  if (inherits(json, "error"))
    return(NULL)

  json

}

# make every request to crandb through this function: on some networks each
# one hangs until it times out, so all of them have to stop after the first
# request that couldn't reach crandb (#2455)
renv_available_packages_crandb_download <- function(url, destfile) {

  if (the$crandb_unreachable)
    stopf("crandb could not be reached earlier in this R session")

  status <- catch(download(url, destfile = destfile, quiet = TRUE))
  if (!inherits(status, "error"))
    return(status)

  # crandb answers with an error for packages it has no record of, which
  # says nothing about the next package; only give up if it didn't answer
  if (!renv_download_error_unreachable(status))
    stop(status)

  # set this before warning, as the warning is an error with options(warn = 2)
  the$crandb_unreachable <- TRUE

  # a warning rather than output: this is said only once, and so must not be
  # lost when output is turned off
  parts <- c(
    "crandb.r-pkg.org could not be reached; renv will not query it again in this R session.",
    "Set options(renv.config.crandb.enabled = FALSE) to keep renv from querying it during install and restore."
  )

  warning(paste(parts, collapse = "\n"), call. = FALSE)
  stop(status)

}

renv_available_packages_crandb_r_compatible <- function(entry, rversion) {

  # if no Depends field, assume compatible
  depends <- entry$Depends
  if (is.null(depends))
    return(TRUE)

  # check for R dependency
  rdep <- depends$R
  if (is.null(rdep))
    return(TRUE)

  # parse the requirement (e.g., ">= 3.4", ">= 4.0.0")
  renv_version_requirement_satisfied(rversion, rdep)

}

renv_version_requirement_satisfied <- function(version, requirement) {

  # handle "*" or empty requirements
  if (is.null(requirement) || requirement %in% c("*", ""))
    return(TRUE)

  # parse operator and version from requirement like ">= 3.4"
  pattern <- "^\\s*([><=!]+)\\s*([0-9.]+)\\s*$"
  if (!grepl(pattern, requirement))
    return(TRUE)

  op <- sub(pattern, "\\1", requirement)
  reqver <- sub(pattern, "\\2", requirement)

  renv_version_satisfies(version, op, reqver)

}

renv_available_packages_latest_repos <- function(package,
                                                 type = NULL,
                                                 repos = NULL)
{
  type <- type %||% getOption("pkgType")
  repos <- repos %||% getOption("repos")

  # on platforms where only source packages are supported, `type = "both"` has
  # no meaningful distinction from source: base R rejects it outright, and
  # `contrib.url(repos, "binary")` simply collapses to the source URL. treating
  # it as "both" here would tag a source tarball as binary and cause the
  # installer to skip `R CMD INSTALL` (#2275).
  if (identical(.Platform$pkgType, "source") && identical(type, "both"))
    type <- "source"

  # detect requests for only source packages
  if (identical(type, "source"))
    return(renv_available_packages_latest_repos_impl(package, "source", repos))

  # detect requests for only binary packages
  if (grepl("\\bbinary\\b", type))
    return(renv_available_packages_latest_repos_impl(package, "binary", repos))

  # otherwise, check both source and binary repositories
  src <- renv_available_packages_latest_repos_impl(package, "source", repos)
  bin <- renv_available_packages_latest_repos_impl(package, "binary", repos)

  # choose an appropriate record
  if (is.null(src) && is.null(bin))
    stopf("package '%s' is not available", package)
  else if (is.null(src))
    renv_available_packages_record(bin, "binary")
  else if (is.null(bin))
    renv_available_packages_record(src, "source")
  else
    renv_available_packages_latest_select(src, bin)
}

renv_available_packages_latest_select <- function(src, bin) {

  # if the binary is at least as old as the source version,
  # then use the binary version
  if (renv_version_compare(bin$Version, src$Version) >= 0)
    return(renv_available_packages_record(bin, "binary"))

  # if the user has requested we skip source repositories,
  # use the binary anyway
  ipcs <- getOption("install.packages.check.source", default = "yes")
  if (!identical(ipcs, "yes"))
    return(renv_available_packages_record(bin, "binary"))

  # if the package requires compilation, check to see whether
  # the user has opted in to compiling packages from source
  nc <- identical(src$NeedsCompilation, "yes")
  if (nc) {

    # check user preference re: compilation from source
    ipcfs <- getOption(
      "install.packages.compile.from.source",
      default = Sys.getenv("R_COMPILE_AND_INSTALL_PACKAGES")
    )

    # if make is not available, then we can't build from source
    make <- Sys.getenv("MAKE", unset = "make")
    if (!nzchar(Sys.which(make)))
      ipcfs <- "never"

    # if we're on macOS and command line tools are not available,
    # then we can't build from sources
    if (renv_platform_macos() && !renv_xcode_available())
      ipcfs <- "never"

    if (identical(ipcfs, "never"))
      return(renv_available_packages_record(bin, "binary"))

  }

  # take the source version
  renv_available_packages_record(src, "source")

}

renv_available_packages_cellar <- function(type, project = NULL) {

  # look in the cellar
  project <- renv_project_resolve(project)
  roots <- renv_cellar_roots(project = project)

  # The file URIs below need absolute paths, even when RENV_PATHS_CELLAR
  # was set to a relative directory after startup.
  roots <- renv_path_normalize(roots[nzchar(roots)])

  # look for packages, one root at a time so that earlier roots take
  # precedence when the same package is found in several cellars
  all <- uapply(
    roots,
    list.files,
    all.files    = TRUE,
    full.names   = TRUE,
    recursive    = TRUE,
    include.dirs = FALSE
  )

  # keep only files which look like packages of the requested type,
  # dropping binaries produced for a different build of R
  parsed <- renv_package_filename_parse(all)
  parsed <- renv_package_filename_filter(parsed)
  keep <- parsed[parsed$Ext %in% renv_package_extensions(type), ]

  # Inspect archives with a shared extension on builds with a binary type.
  # Builds with a source-only package type also use source archives here.
  if (identical(type, "binary") && !identical(.Platform$pkgType, "source")) {
    shared <- which(keep$Ext %in% renv_package_extensions("source"))
    binary <- rep(TRUE, nrow(keep))
    binary[shared] <- renv_available_packages_cellar_binary(keep$Path[shared])
    keep <- keep[binary, ]
  }

  if (nrow(keep) == 0L)
    return(NULL)

  # set the Repository field
  prefix <- if (renv_platform_windows()) "file:///" else "file://"
  repository <- paste0(prefix, dirname(keep$Path))

  # advertise the real file name, since it may carry a build designation or
  # a compression the default archive name for this type would not guess
  data_frame(
    Package    = keep$Package,
    Version    = keep$Version,
    Repository = repository,
    File       = basename(keep$Path)
  )

}

# which of these archives hold binary packages? each archive has to be read
# to tell, and the cellar is listed many times in one operation (e.g. once
# for each package whose source snapshot() has to guess), so the answer is
# kept for the rest of that operation
renv_available_packages_cellar_binary <- function(paths) {
  dynamic(
    key   = list(paths = paths),
    value = map_lgl(paths, renv_available_packages_cellar_binary_impl)
  )
}

renv_available_packages_cellar_binary_impl <- function(path) {

  # an entry that can't be read (e.g. a dangling symlink) is left out of the
  # listing, so that it doesn't hide the other packages in the cellar
  type <- catch(renv_package_type(path, quiet = TRUE))
  identical(type, "binary")

}

renv_available_packages_filter <- function(db) {

  # sanity check
  if (is.null(db) || nrow(db) == 0L)
    return(db)

  # TODO: subarch? duplicates?
  # remove packages which won't work on this OS
  db <- renv_available_packages_filter_ostype(db)
  db <- renv_available_packages_filter_version(db)

  # return filtered database
  db

}

renv_available_packages_filter_ostype <- function(db) {
  ostype <- db$OS_type
  ok <- is.na(ostype) | ostype %in% .Platform$OS.type
  rows(db, ok)
}

renv_available_packages_filter_version <- function(db) {

  depends <- db$Depends

  # find the packages which express an R dependency
  splat <- strsplit(depends, "\\s*,\\s*", perl = TRUE)

  # remove the non-R dependencies
  table <- c("R ", "R\n", "R(")
  splat <- map(splat, function(requirements) {
    requirements[match(substr(requirements, 1L, 2L), table, 0L) != 0L]
  })

  # collect the unique R dependencies
  dependencies <- unique(unlist(splat))

  # convert this to a simpler form
  pattern <- "^R\\s*\\(([^\\d\\s+]+)\\s*([^\\)]+)\\)$"
  matches <- gsub(pattern, "\\1 \\2", dependencies, perl = TRUE)

  # split into operator and version
  idx <- regexpr(" ", matches, fixed = TRUE)
  ops <- substring(matches, 1L, idx - 1L)
  version <- numeric_version(substring(matches, idx + 1L))

  # bundle the calls for efficiency
  ok <- rep.int(NA, length(ops))
  names(ok) <- dependencies

  # iterate over the operations, and update our vector
  rversion <- getRversion()
  for (op in unique(ops)) {
    idx <- ops == op
    ok[idx] <- do.call(op, list(rversion, version[idx]))
  }

  # now, map the names back to their computed values, and check whether
  # all requirements were satisfied
  ok <- map_lgl(splat, function(requirements) {
    all(ok[requirements])
  })

  # record packages rejected due to R version incompatibility
  rejected <- which(!ok)
  if (length(rejected)) {
    packages <- db$Package[rejected]
    versions <- db$Version[rejected]
    rdeps <- map_chr(splat[rejected], paste, collapse = ", ")
    for (i in seq_along(packages)) {
      fmt <- "%s %s requires %s, but R %s is being used"
      the$rejected_packages[[packages[[i]]]] <- list(
        package = packages[[i]],
        reason  = sprintf(fmt, packages[[i]], versions[[i]], rdeps[[i]], rversion)
      )
    }
  }

  rows(db, ok)

}

# flattens available packages, keeping only the newest version
renv_available_packages_flatten <- function(dbs) {

  # stack the databases together
  stacked <- bind(dbs)

  # order by package + version (descending)
  vrank <- renv_version_rank(stacked$Version)
  index <- order(stacked$Package, vrank, decreasing = TRUE)
  ordered <- rows(stacked, index)

  # remove duplicates
  dupes <- duplicated(ordered$Package)
  filtered <- rows(ordered, !dupes)

  # ready to return
  filtered

}
