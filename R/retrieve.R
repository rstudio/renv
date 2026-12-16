
#' Retrieve packages
#'
#' Retrieve (download) one or more packages from external sources.
#' Using `renv::retrieve()` can be useful in CI / CD workflows, where
#' you might want to download all packages listed in a lockfile
#' before later invoking [renv::restore()]. Packages will be downloaded
#' to an internal path within `renv`'s local state directories -- see
#' [paths] for more details.
#'
#' If `destdir` is `NULL` and the requested package is already available
#' within the `renv` cache, `renv` will return the path to that package
#' directory in the cache.
#'
#' @inheritParams renv-params
#'
#' @param lockfile The path to an `renv` lockfile. When set, `renv`
#'   will retrieve the packages as defined within that lockfile.
#'   If `packages` is also non-`NULL`, then only those packages will
#'   be retrieved.
#'
#' @param destdir The directory where packages should be downloaded.
#'  When `NULL` (the default), the default internal storage locations
#'  (normally used by e.g. [renv::install()] or [renv::restore()]) will
#'  be used.
#'
#' @returns A named vector, mapping package names to the paths where
#'   those packages were downloaded.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' # retrieve package + versions as defined in the lockfile
#' # normally used as a pre-flight step to renv::restore()
#' renv::retrieve()
#'
#' # download one or more packages locally
#' renv::retrieve("rlang", destdir = ".")
#'
#' }
retrieve <- function(packages = NULL,
                     ...,
                     lockfile = NULL,
                     destdir  = NULL,
                     project  = NULL)
{
  renv_consent_check()
  renv_scope_error_handler()
  renv_dots_check(...)

  project <- renv_project_resolve(project)
  renv_project_lock(project = project)

  # set destdir if available
  if (!is.null(destdir)) {
    renv_scope_options(renv.config.cache.enabled = FALSE)
    renv_scope_binding(the, "destdir", destdir)
  }

  # figure out which records we want to retrieve
  if (is.null(packages) && is.null(lockfile)) {
    lockfile <- renv_lockfile_load(project = project)
    records <- renv_lockfile_records(lockfile)
    packages <- names(records)
  } else if (is.null(lockfile)) {
    records <- map(packages, renv_remotes_resolve, latest = TRUE)
    packages <- map_chr(records, `[[`, "Package")
    names(records) <- packages
  } else if (is.character(lockfile)) {
    lockfile <- renv_lockfile_read(lockfile)
    records <- renv_lockfile_records(lockfile)
    packages <- packages %||% names(records)
  }

  # overlay project remotes
  records <- overlay(renv_project_remotes(project), records)

  # perform the retrieval
  renv_scope_restore(
    project   = project,
    library   = library,
    packages  = packages,
    records   = records
  )

  result <- renv_retrieve_impl(packages)
  map_chr(result, `[[`, "Path")
}

renv_retrieve_impl <- function(packages) {

  # confirm that we have restore state set up
  state <- renv_restore_state()
  if (is.null(state))
    stopf("renv_restore_begin() must be called first")

  # normalize repositories (ensure @CRAN@ is resolved)
  options(repos = renv_repos_normalize())

  # transform repository URLs for PPM
  if (renv_ppm_enabled()) {
    repos <- getOption("repos")
    renv_scope_options(repos = renv_ppm_transform(repos))
  }

  # ensure HTTPUserAgent is set (required for PPM binaries)
  agent <- renv_http_useragent()
  if (!grepl("renv", agent)) {
    renv <- sprintf("renv (%s)", renv_metadata_version())
    agent <- paste(renv, agent, sep = "; ")
  }
  renv_scope_options(HTTPUserAgent = agent)

  before <- Sys.time()
  handler <- state$handler
  for (package in packages)
    handler(package, renv_retrieve_impl_one(package))
  after <- Sys.time()

  state <- renv_restore_state()
  count <- state$downloaded
  if (count) {
    elapsed <- difftime(after, before, units = "secs")
    writef("Successfully downloaded %s in %s.", nplural("package", count), renv_difftime_format(elapsed))
    writef("")
  }

  state$install$data()

}

renv_retrieve_impl_one <- function(package) {

  # skip packages with 'base' priority
  if (package %in% renv_packages_base())
    return()

  # if we've already attempted retrieval of this package, skip
  state <- renv_restore_state()
  if (!is.null(state$retrieved[[package]]))
    return()

  # insert a dummy value just to avoid infinite recursions
  # (this will get updated on a successful installation later)
  state$retrieved[[package]] <- NA

  # extract record for package
  records <- state$records
  record <- records[[package]] %||% renv_retrieve_resolve(package)

  # resolve lazy records
  if (is.function(record)) {
    state$records[[package]] <- resolve(record)
    record <- state$records[[package]]
  }

  # pak from r-lib is installed from the repository for this platform
  record <- renv_pak_record_repository(record)

  # normalize the record source
  source <- renv_record_source(record, normalize = TRUE)

  # don't install packages from incompatible OS
  if (renv_record_ostype_incompatible(record))
    return()

  # if this is a package from Bioconductor, activate those repositories now
  if (source %in% c("bioconductor")) {
    project <- renv_restore_state(key = "project")
    renv_scope_bioconductor(project = project)
  }

  # if this is a package from R-Forge, activate its repository
  if (source %in% c("repository")) {
    repository <- record$Repository %||% ""
    if (tolower(repository) %in% c("rforge", "r-forge")) {
      repos <- getOption("repos")
      if (!"R-Forge" %in% names(repos)) {
        repos[["R-Forge"]] <- "https://R-Forge.R-project.org"
        renv_scope_options(repos = repos)
      }
    }
  }

  # if the record doesn't declare the package version,
  # treat it as a request for the latest version on CRAN
  # TODO: should make this behavior configurable
  uselatest <-
    source %in% c("repository", "bioconductor") &&
    is.null(record$Version)

  # a strict record takes the latest version in the repository it names
  if (uselatest) {
    record <- withCallingHandlers(
      renv_restore_strict_latest(package, record),
      error = function(err) stopf("package '%s' is not available", package)
    )
  }

  # if the requested record is incompatible with the set
  # of requested package versions thus far, request the
  # latest version on the R package repositories
  #
  # when the caller resolved the dependency graph itself (recursive = FALSE),
  # its records already account for version requirements, and the ones
  # collected here cover only the packages retrieved so far; keep the record
  #
  # TODO: handle more explicit dependency requirements
  # TODO: report to the user if they have explicitly requested
  # installation of this package version despite it being incompatible
  compat <- NULL
  if (state$recursive)
    compat <- renv_retrieve_incompatible(package, record)

  if (NROW(compat)) {

    # get the latest available package version
    replacement <- renv_available_packages_latest(package)

    # if it's not compatible, then we might need to try again with
    # a source version (assuming type = "both")
    pkgtype <- getOption("pkgType")
    if (identical(pkgtype, "both")) {
      iscompat <- renv_retrieve_incompatible(package, replacement)
      if (NROW(iscompat)) {
        replacement <- renv_available_packages_latest(package, type = "source")
      }
    }

    # the cellar is asked when the repositories don't have what is needed,
    # and a version that satisfies these requirements is such a thing
    if (NROW(renv_retrieve_incompatible(package, replacement))) {
      cellar <- renv_available_packages_latest_cellar(package)
      if (!is.null(cellar) && !NROW(renv_retrieve_incompatible(package, cellar)))
        replacement <- cellar
    }

    # report if we couldn't find a compatible package
    renv_retrieve_incompatible_report(package, record, replacement, compat)
    record <- replacement

  }

  rebuild <- renv_restore_rebuild_required(record)
  if (!rebuild) {

    # if we have an installed package matching the requested record, finish early
    path <- renv_restore_find(package, record)
    if (file.exists(path)) {
      install <- !dirname(path) %in% renv_libpaths_all()
      return(renv_retrieve_successful(record, path, install = install))
    }

    # if the requested record already exists in the cache,
    # we'll use that package for install
    cacheable <-
      renv_cache_config_enabled(project = state$project) &&
      renv_record_cacheable(record)

    if (cacheable) {

      # try to find the record in the cache
      path <- renv_cache_find(record)
      if (nzchar(path) && renv_cache_package_validate(path))
        return(renv_retrieve_successful(record, path))

    }

  }

  # if this is a URL source, then it should already have a local path
  path <- renv_retrieve_declared(record)
  if (!is.null(path))
    return(renv_retrieve_successful(record, path))

  # try some early shortcut methods
  shortcuts <- if (rebuild) c(
    renv_retrieve_cellar
  ) else c(
    renv_retrieve_explicit,
    renv_retrieve_cellar,
    if (!renv_tests_running() && config$install.shortcuts())
      renv_retrieve_libpaths
  )

  for (shortcut in shortcuts) {
    retrieved <- catch(shortcut(record))
    if (identical(retrieved, TRUE))
      return(TRUE)
  }

  state$downloaded <- state$downloaded + 1L
  if (state$downloaded == 1L)
    writef(header("Downloading packages"))

  # time to retrieve -- delegate based on previously-determined source
  switch(source,
         bioconductor = renv_retrieve_bioconductor(record),
         bitbucket    = renv_retrieve_bitbucket(record),
         git          = renv_retrieve_git(record),
         github       = renv_retrieve_github(record),
         gitlab       = renv_retrieve_gitlab(record),
         local        = renv_retrieve_local(record),
         repository   = renv_retrieve_repos(record),
         url          = renv_retrieve_url(record),
         renv_retrieve_unknown_source(record)
  )

}

# the local path which 'record' declares as its source, in its 'Path' or
# 'Source' field; NULL if it declares none
renv_retrieve_declared <- function(record) {

  fields <- c("Path", "Source")
  for (field in fields) {

    # check for a valid field
    path <- record[[field]]
    if (is.null(path))
      next

    # check whether it looks like an explicit source
    isurl <-
      is.character(path) &&
      nzchar(path) &&
      grepl(paste0("[/\\\\]|", renv_package_ext_pattern()), path, perl = TRUE)

    if (!isurl)
      next

    # error if the field is declared but doesn't exist
    if (!file.exists(path)) {
      fmt <- "record for package '%s' declares local source '%s', but that file does not exist"
      stopf(fmt, record$Package, path)
    }

    # otherwise, success
    return(renv_path_normalize(path, mustWork = TRUE))

  }

  NULL

}

renv_retrieve_name <- function(record, type = "source", ext = NULL) {
  package <- record$Package
  version <- record$RemoteSha %||% record$Version
  ext <- ext %||% renv_package_ext(type)
  sprintf("%s_%s%s", package, version, ext)
}

# the archive extension for a local copy of 'name', the file a repository
# advertises for a package (the 'File' field of its PACKAGES index, or the
# name of a cellar or local archive). r-universe appends query parameters to
# the 'Path' entries of its index, so tolerate them here too. anything that
# does not end in a recognized archive extension (including an unknown name)
# gets the extension assumed for packages of this type on this build of R
renv_retrieve_ext <- function(name, type = "source") {

  if (is.null(name))
    return(renv_package_ext(type))

  name <- sub("[?#].*$", "", name)
  ext <- regmatches(name, regexpr(renv_package_ext_pattern(), name, perl = TRUE))
  if (length(ext) == 1L && nzchar(ext))
    return(ext)

  renv_package_ext(type)

}

# the local path for a package archive. the file is named after the record
# (its package and version, or the commit it was built from, when known) so
# that e.g. r-universe builds of one version from different commits do not
# share a file. only its extension follows 'name', the file the repository
# advertises, so that e.g. a '.tar.xz' custom binary is not stored under a
# '.tgz' name (#2423)
renv_retrieve_path <- function(record, type = "source", name = NULL) {

  # extract relevant record information
  package <- record$Package
  ext <- renv_retrieve_ext(name, type)
  name <- renv_retrieve_name(record, type, ext)

  # if we have a destdir override, use this
  if (!is.null(the$destdir))
    return(file.path(the$destdir, name))

  # form path for package to be downloaded. 'type' is the type of package
  # that was asked for, which isn't always the type a repository serves;
  # see renv_retrieve_path_staged()
  source <- renv_record_source(record)
  if (type == "source")
    renv_paths_source(source, package, name)
  else if (type == "binary")
    renv_paths_binary(source, package, name)
  else
    stopf("unrecognized type '%s'", type)
}

# is an archive destined for 'path' one whose package type can only be told
# from its contents? source packages are always '.tar.gz' files, but so are
# the binaries built for platforms with no binary package type of their own:
# P3M, for one, serves its Linux binaries from the URLs, and under the names,
# that the sources for those packages would otherwise have.
#
# such an archive is downloaded to a private file and, once its contents are
# known, published under the tree for the type of package it contains. that
# way a binary never shares a path with the sources for its version, nor with
# a binary built for another platform or version of R. and an archive at one
# of those paths is only ever replaced whole, never moved or written to, as
# other processes sharing the paths may be using it (#2427)
renv_retrieve_path_staged <- function(path) {
  length(renv_retrieve_path_candidates(path)) > 1L
}

# the paths at which an archive destined for 'path' might be published: one
# under each tree if its type can only be told from its contents, and 'path'
# alone otherwise
renv_retrieve_path_candidates <- function(path) {

  ambiguous <- fileext(path) %in% renv_package_extensions("source")
  if (!ambiguous)
    return(path)

  candidates <- c(
    renv_retrieve_path_retype(path, "source"),
    renv_retrieve_path_retype(path, "binary")
  )

  unique(candidates)

}

# the path the archive at 'path' has under the tree for packages of this
# type, or 'path' itself if it isn't in either tree (e.g. it is being
# downloaded to a directory of the user's choosing)
renv_retrieve_path_retype <- function(path, type) {

  # archives are laid out as <tree>/<source>/<package>/<file>;
  # see renv_retrieve_path()
  file    <- basename(path)
  package <- basename(dirname(path))
  source  <- basename(dirname(dirname(path)))
  tree    <- dirname(dirname(dirname(path)))

  known <-
    renv_path_same(tree, renv_paths_source()) ||
    renv_path_same(tree, renv_paths_binary())

  if (!known)
    return(path)

  switch(
    type,
    source = renv_paths_source(source, package, file),
    binary = renv_paths_binary(source, package, file),
    stopf("unrecognized type '%s'", type)
  )

}

# a private file alongside 'path', for an archive to be downloaded to
renv_retrieve_path_staging <- function(path) {
  tempfile("renv-staging-", tmpdir = dirname(path), fileext = fileext(path))
}

# publish the archive that was downloaded to the private file 'file', in
# place of 'path', under the tree for the type of package it contains.
# returns the path to the archive. 'type' is the type of that package, if
# known
renv_retrieve_path_publish <- function(file, path, type = NULL) {

  type <- type %||% renv_package_type(file, quiet = TRUE)
  target <- renv_retrieve_path_retype(path, type)

  status <- catch(renv_retrieve_path_publish_impl(file, target))
  if (!inherits(status, "error"))
    return(target)

  # the archive couldn't be saved for later (the tree for its type might not
  # be writable, say), but it can still be used now. keep it for this session
  # only, rather than under a tree where it'd pass for another type of package
  private <- tempfile("renv-archive-")
  ensure_directory(private)

  target <- file.path(private, basename(path))
  renv_file_move(file, target)
  target

}

renv_retrieve_path_publish_impl <- function(file, target) {

  ensure_parent_directory(target)

  # rename() replaces an existing file atomically, so that another process
  # reading 'target' sees a whole archive throughout
  if (renv_file_rename(file, target))
    return(target)

  # a file can't be renamed across filesystems, which 'file' and 'target'
  # may be on; copy it next to 'target', and rename the copy into place
  copy <- renv_retrieve_path_staging(target)
  defer(unlink(copy))

  ok <-
    suppressWarnings(file.copy(file, copy)) &&
    renv_file_rename(copy, target)

  if (!ok)
    stopf("could not save archive to %s", renv_path_pretty(target))

  unlink(file)
  target

}

# a size match cannot tell which of several repositories supplied a
# cached archive. fetch a fresh copy before crediting one of them
renv_retrieve_download_candidates <- function(path, expected) {
  if (!is.null(expected)) {
    source <- renv_record_source(expected, normalize = TRUE)
    if (source %in% c("repository", "bioconductor")) {
      repos <- renv_retrieve_repos_archive_repos(expected)
      if (length(unique(renv_repos_baseurl(repos))) > 1L)
        return(character())
    }
  }
  renv_retrieve_path_candidates(path)
}

# download the package archive at 'url' to 'path' -- or, if its type can
# only be told from its contents, to the path for whichever type of package
# it turns out to contain. returns the path to the archive, which is that of
# an earlier download if one is still up to date. '...' is passed on to
# download()
renv_retrieve_download <- function(url, path, ..., expected = NULL) {

  if (is.null(expected$Version) && !renv_retrieve_path_staged(path))
    return(download(url, destfile = path, ...))

  staging <- renv_retrieve_path_staging(path)
  defer(unlink(staging))

  candidates <- renv_retrieve_download_candidates(path, expected)
  file <- download(url, destfile = staging, alternates = candidates, ...)

  # a fallback must supply the package the graph describes. check before
  # replacing any existing download with the retrieved file
  if (!is.null(expected$Version))
    renv_retrieve_validate(file, expected)

  if (file %in% candidates)
    return(file)

  renv_retrieve_path_publish(file, path)

}

renv_retrieve_validate <- function(file, expected) {
  desc <- renv_description_read(file, subdir = expected$RemoteSubdir)
  if (!identical(desc$Package, expected$Package) || !identical(desc$Version, expected$Version)) {
    fmt <- "expected %s %s, but retrieved %s %s"
    stopf(fmt, expected$Package, expected$Version, desc$Package, desc$Version)
  }
}

renv_retrieve_bioconductor <- function(record) {

  # try to read the bioconductor version from the record
  version <- renv_retrieve_bioconductor_version(record)

  # activate Bioconductor repositories in this context
  project <- renv_restore_state(key = "project")
  renv_scope_bioconductor(project = project, version = version)

  # retrieve record using updated repositories
  renv_retrieve_repos(record)

}

renv_retrieve_bioconductor_version <- function(record) {

  # read git branch
  branch <- record[["git_branch"]]
  if (is.null(branch))
    return(NULL)

  # try and parse version
  parts <- strsplit(branch, "_", fixed = TRUE)[[1L]]
  ok <-
    length(parts) == 3L &&
    tolower(parts[[1L]]) == "release"

  if (!ok)
    return(NULL)

  # we have a version; use it
  paste(tail(parts, n = -1L), collapse = ".")

}

renv_retrieve_bioconductor_git <- function(record) {

  # NOTE: This path will later be used during the install step, so we don't
  # want to clean it up afterwards -- unless the checkout failed, as that
  # could leave a (potentially large) partial clone behind
  path <- tempfile("renv-git-")
  status <- catch(renv_retrieve_bioconductor_git_impl(record, path))
  if (inherits(status, "error")) {
    unlink(path, recursive = TRUE, force = TRUE)
    stop(status)
  }

  renv_retrieve_successful(record, path)

}

renv_retrieve_bioconductor_git_impl <- function(record, path) {

  renv_git_preflight()

  package <- record$Package
  url     <- record[["git_url"]]
  sha     <- record[["git_last_commit"]]

  # the url is passed to the shell, so be strict about what we accept.
  # a leading '-' would also have git read it as an option, and the
  # '<transport>::<address>' form can have git run arbitrary helpers
  ok <-
    grepl("^[[:alnum:]/][[:alnum:] @:/._~+-]*$", url) &&
    !grepl("::", url, fixed = TRUE)

  if (!ok)
    stopf("record for package '%s' has invalid git url '%s'", package, url)

  if (!grepl("^[[:xdigit:]]{7,40}$", sha))
    stopf("record for package '%s' has invalid git commit '%s'", package, sha)

  printf("- Cloning '%s' ... ", url)

  before <- Sys.time()

  # only the last attempt reports errors from git, so that a failed
  # shallow fetch isn't reported when the full fetch then succeeds
  attempts <- renv_retrieve_bioconductor_git_fetchargs(record)
  for (i in seq_along(attempts)) {
    silent <- i < length(attempts)
    status <- renv_retrieve_bioconductor_git_checkout(record, path, attempts[[i]], silent)
    if (status == 0L)
      break
  }

  after <- Sys.time()

  if (status != 0L) {
    fmt <- "error checking out commit '%s' of '%s' from '%s' [status code %i]"
    stopf(fmt, sha, package, url, status)
  }

  # the commit is recorded as an abbreviated hash, so make sure
  # that it resolved to the package version that was requested
  descpath <- file.path(path, "DESCRIPTION")
  desc <- renv_description_read(descpath)

  version <- record$Version
  if (!is.null(version) && !identical(desc$Version, version)) {
    fmt <- "commit '%s' of '%s' provides version %s, not the requested version %s"
    stopf(fmt, sha, package, desc$Version, version)
  }

  # stamp the package with its git provenance, as the Bioconductor build
  # system does, so that later snapshots can still find this commit
  fields <- grep("^git_", names(record), value = TRUE)
  renv_dcf_write(overlay(desc, record[fields]), file = descpath)

  fmt <- "OK [cloned repository in %s]"
  elapsed <- difftime(after, before, units = "auto")
  writef(fmt, renv_difftime_format(elapsed))

  TRUE

}

renv_retrieve_bioconductor_git_fetchargs <- function(record) {

  # the Bioconductor git server doesn't allow commits to be fetched directly,
  # so we need to fetch history and then resolve the commit locally. fetching
  # everything always works, but is slow for packages with a long history.
  # tags aren't needed, and one named like the (abbreviated) commit would
  # otherwise be what git resolves that name to
  full <- "--no-tags origin"

  # so prefer fetching only the recorded branch, as of the recorded commit date.
  # the full fetch remains as a fallback, since the branch may no longer exist
  # (Bioconductor renamed 'master' to 'devel') and the date may not be usable
  branch <- record[["git_branch"]] %||% ""
  date <- catch(as.Date(record[["git_last_commit_date"]] %||% ""))

  # NOTE: a leading '-' would have git read the branch as an option
  ok <-
    grepl("^[[:alnum:]][[:alnum:]._/-]*$", branch) &&
    inherits(date, "Date") &&
    !is.na(date)

  if (!ok)
    return(list(full))

  # the date is recorded without a time zone, so allow for a day of slack
  since <- format(date - 1L, "%Y-%m-%d")
  shallow <- sprintf('--no-tags --shallow-since=%s origin "%s"', since, branch)
  list(shallow, full)

}

renv_retrieve_bioconductor_git_checkout <- function(record, path, fetchargs, silent) {

  # start from a clean slate, in case an earlier attempt failed part-way
  # NOTE: git marks its object files read-only, hence 'force'
  unlink(path, recursive = TRUE, force = TRUE)
  ensure_directory(path)

  # be quiet if requested
  quiet <- getOption("renv.git.quiet", default = TRUE)
  quiet <- if (quiet) "--quiet" else ""

  template <- heredoc('
    git init ${QUIET}
    git remote add origin "${ORIGIN}"
    git fetch ${QUIET} ${FETCHARGS}
    git reset ${QUIET} --hard "${SHA}"
  ')

  data <- list(
    ORIGIN    = record[["git_url"]],
    SHA       = record[["git_last_commit"]],
    FETCHARGS = fetchargs,
    QUIET     = quiet
  )

  commands <- renv_template_replace(template, data)
  command <- gsub("\n", " && ", commands, fixed = TRUE)

  # group the commands, so that 'ignore.stderr' applies to all
  # of them rather than only the last one
  command <- if (renv_platform_windows())
    paste(comspec(), "/C", command)
  else
    sprintf("(%s)", command)

  renv_scope_wd(path)
  renv_scope_auth(record)
  renv_scope_git_auth()
  system(command, ignore.stderr = silent)

}

renv_retrieve_bitbucket <- function(record) {

  # query repositories endpoint to find download URL
  host <- record$RemoteHost %||% config$bitbucket.host()
  origin <- renv_retrieve_origin(host)
  username <- record$RemoteUsername
  repo <- record$RemoteRepo

  # scope authentication
  renv_scope_auth(repo)

  fmt <- "%s/repositories/%s/%s"
  url <- sprintf(fmt, origin, username, repo)

  destfile <- renv_scope_tempfile("renv-bitbucket-")
  download(url, destfile = destfile, quiet = TRUE)
  json <- renv_json_read(destfile)

  # now build URL to tarball
  base <- json$links$html$href
  ref <- record$RemoteSha %||% record$RemoteRef

  fmt <- "%s/get/%s.tar.gz"
  url <- sprintf(fmt, base, ref)

  path <- renv_retrieve_path(record)

  renv_retrieve_package(record, url, path)

}

renv_retrieve_github <- function(record) {

  host <- record$RemoteHost %||% config$github.host()
  origin <- renv_retrieve_origin(host)
  username <- record$RemoteUsername
  repo <- record$RemoteRepo
  ref <- record$RemoteSha %||% record$RemoteRef

  if (is.null(ref)) {
    fmt <- "GitHub record for package '%s' has no recorded 'RemoteSha' / 'RemoteRef'"
    stopf(fmt, record$Package)
  }

  fmt <- "%s/repos/%s/%s/tarball/%s"
  url <- with(record, sprintf(fmt, origin, username, repo, ref))
  path <- renv_retrieve_path(record)
  renv_retrieve_package(record, url, path)

}

renv_retrieve_gitlab <- function(record) {

  host <- record$RemoteHost %||% config$gitlab.host()
  origin <- renv_retrieve_origin(host)

  user <- record$RemoteUsername
  repo <- record$RemoteRepo
  id <- URLencode(paste(user, repo, sep = "/"), reserved = TRUE)

  fmt <- "%s/api/v4/projects/%s/repository/archive.tar.gz"
  url <- sprintf(fmt, origin, id)
  path <- renv_retrieve_path(record)

  sha <- record$RemoteSha %||% record$RemoteRef
  if (!is.null(sha))
    url <- paste(url, paste("sha", sha, sep = "="), sep = "?")

  renv_retrieve_package(record, url, path)

}

renv_retrieve_git <- function(record) {

  # NOTE: This path will later be used during the install step, so we don't
  # want to clean it up afterwards; clones made during an install or restore
  # are instead removed once that operation completes
  path <- renv_git_clone(record)
  record <- renv_git_record_pin(record, path)
  renv_retrieve_successful(record, path)

}

renv_retrieve_git_impl <- function(record, path) {

  renv_git_preflight()
  renv_git_record_validate(record)

  package <- record$Package
  url     <- record$RemoteUrl
  ref     <- record$RemoteRef %||% ""
  sha     <- record$RemoteSha %||% ""

  # be quiet if requested
  quiet <- getOption("renv.git.quiet", default = TRUE)

  data <- list(
    ORIGIN  = url,
    REF     = renv_git_rev(record),
    SHA     = sha,
    HISTORY = renv_git_ref_history(record),
    QUIET   = if (quiet) "--quiet" else ""
  )

  init <- heredoc('
    git init ${QUIET}
    git remote add origin ${ORIGIN}
  ')

  fetch <- heredoc('
    git fetch ${QUIET} --depth=1 origin ${REF}
    git reset ${QUIET} --hard FETCH_HEAD
  ')

  # some servers refuse to serve a commit by its sha unless a ref points at it
  # (e.g. once the recorded branch has moved on); in that case, fetch the
  # history of the recorded ref instead, and check out the commit from there.
  # the failure to fetch by sha is expected then, so its output is held back
  # (unless git's output was requested), and shown only if the fallback fails
  # as well, since it might then explain why (e.g. an authentication failure)
  fallback <- nzchar(sha) && !identical(sha, ref)
  errfile <- if (fallback && quiet) renv_scope_tempfile("renv-git-stderr-")

  printf("- Cloning '%s' ... ", url)

  before <- Sys.time()

  status <- renv_retrieve_git_exec(record, path, init, data)
  if (status == 0L) {

    status <- renv_retrieve_git_exec(record, path, fetch, data, errfile = errfile)
    if (status != 0L && fallback) {
      status <- withCallingHandlers(
        renv_retrieve_git_history(record, path, data),
        error = function(cnd) renv_retrieve_git_stderr(errfile)
      )
    }

  }

  after <- Sys.time()

  if (status != 0L) {
    renv_retrieve_git_stderr(errfile)
    fmt <- "error cloning '%s' from '%s' [status code %i]"
    stopf(fmt, package, url, status)
  }

  fmt <- "OK [cloned repository in %s]"
  elapsed <- difftime(after, before, units = "auto")
  writef(fmt, renv_difftime_format(elapsed))

  TRUE

}

renv_retrieve_git_history <- function(record, path, data) {

  # the commit is most likely a recent one, so fetch the recent history of the
  # ref first, and deepen it (by growing amounts) only while the commit isn't
  # found, so that a commit some way back doesn't require the whole history.
  # tags aren't needed, and could make these fetches much larger
  fetch <- 'git fetch ${QUIET} --no-tags ${DEPTH} origin ${HISTORY}'
  reset <- 'git reset ${QUIET} --hard ${SHA}'

  depths <- c("--depth=100", "--deepen=1000", "--deepen=10000", "--unshallow")
  for (depth in depths) {

    data$DEPTH <- depth
    status <- renv_retrieve_git_exec(record, path, fetch, data)
    if (status != 0L)
      return(status)

    if (renv_git_commit_exists(path, data$SHA))
      return(renv_retrieve_git_exec(record, path, reset, data))

    # stop if the ref's whole history has already been fetched
    if (!file.exists(file.path(path, ".git/shallow")))
      break

  }

  # e.g. the branch was force-pushed, and the commit is no longer part of it
  fmt <- "commit '%s' was not found in the history of '%s' from '%s'"
  stopf(fmt, data$SHA, data$HISTORY, data$ORIGIN)

}

# run git commands within a clone; if 'errfile' is given, their stderr is
# written to that file rather than shown
renv_retrieve_git_exec <- function(record, path, template, data, errfile = NULL) {

  # these come from the record, and could contain characters that the shell
  # would interpret; the others are options of our own, which may be empty
  fields <- intersect(c("ORIGIN", "REF", "SHA", "HISTORY"), names(data))
  data[fields] <- lapply(data[fields], renv_shell_quote)

  commands <- renv_template_replace(template, data)
  command <- gsub("\n", " && ", commands, fixed = TRUE)

  # group the commands, so that the redirection applies to all of them, not
  # just the last; both the unix shells and cmd.exe accept this form
  if (!is.null(errfile))
    command <- sprintf("(%s) 2>%s", command, renv_shell_path(errfile))

  if (renv_platform_windows())
    command <- paste(comspec(), "/C", command)

  ensure_directory(path)
  renv_scope_wd(path)
  renv_scope_auth(record)
  renv_scope_git_auth()
  system(command)

}

# show the git output held back by an earlier, failed attempt
renv_retrieve_git_stderr <- function(errfile) {

  if (is.null(errfile) || !file.exists(errfile))
    return(invisible(FALSE))

  output <- readLines(errfile, warn = FALSE)
  output <- output[nzchar(trimws(output))]
  if (empty(output))
    return(invisible(FALSE))

  writef("")
  writef("- The commit could not be fetched directly; git reported:")
  writef(paste(" ", output))
  writef("")

  invisible(TRUE)

}


renv_retrieve_cellar_find <- function(record, project = NULL) {

  project <- renv_project_resolve(project)

  # packages installed with 'remotes::install_local()' will
  # have a RemoteUrl entry that we can use
  url <- record$RemoteUrl %||% ""
  if (file.exists(url)) {
    path <- renv_path_normalize(url, mustWork = TRUE)
    type <- renv_package_type(path, quiet = TRUE)
    return(named(path, type))
  }

  # otherwise, look in the cellar, both within a sub-directory named after
  # the package and at the top level; earlier roots take precedence, so list
  # each directory separately rather than letting list.files() sort them
  package <- record$Package
  version <- record$RemoteSha %||% record$Version

  roots <- renv_cellar_roots(project)
  dirs <- as.character(rbind(file.path(roots, package), roots))
  paths <- uapply(dirs, list.files, full.names = TRUE)
  parsed <- renv_package_filename_parse(paths)
  parsed <- renv_package_filename_filter(parsed)
  parsed <- parsed[parsed$Package == package & parsed$Version == version, ]

  # require binaries on builds with a binary type when explicitly requested.
  # earlier directories still win among candidates of the same type
  types <- map_chr(parsed$Path, renv_package_type, quiet = TRUE)
  strict <- !identical(.Platform$pkgType, "source") &&
    grepl("\\bbinary\\b", the$install_pkg_type %||% "")
  candidates <- if (strict)
    which(types == "binary")
  else
    order(types != "binary")

  if (length(candidates)) {
    idx <- candidates[[1L]]
    return(named(parsed$Path[[idx]], types[[idx]]))
  }

  fmt <- "%s [%s] is not available locally"
  stopf(fmt, record$Package, record$Version)

}

renv_retrieve_cellar_report <- function(record) {

  source <- renv_record_source(record)
  if (source == "cellar")
    return(record)

  fmt <- "- Package %s [%s] will be installed from the cellar."
  with(record, writef(fmt, Package, Version))

  record

}

renv_retrieve_cellar <- function(record) {
  source <- renv_retrieve_cellar_find(record)
  record <- renv_retrieve_cellar_report(record)
  renv_retrieve_successful(record, source)
}

renv_retrieve_libpaths <- function(record) {

  libpaths <- c(renv_libpaths_user(), renv_libpaths_site())
  for (libpath in libpaths)
    if (renv_retrieve_libpaths_impl(record, libpath))
      return(TRUE)

}

renv_retrieve_libpaths_impl <- function(record, libpath) {

  # form path to installed package's DESCRIPTION
  path <- file.path(libpath, record$Package)
  if (!file.exists(path))
    return(FALSE)

  # read DESCRIPTION
  desc <- renv_description_read(path = path)

  # check if it's compatible with the requested record
  fields <- c("Package", "Version", grep("^Remote", names(record), value = TRUE))
  compatible <- identical(record[fields], desc[fields])
  if (!compatible)
    return(FALSE)

  # check that it was built for a compatible version of R
  version <- catch(renv_description_built_version(desc))
  if (inherits(version, "error") || is.na(version))
    return(FALSE)

  ok <- catch(renv_version_compare(version, getRversion(), 2L) == 0)
  if (!isTRUE(ok))
    return(FALSE)

  # check that this package has a known source
  source <- renv_snapshot_description_source(desc)
  if (identical(source$Source, "unknown"))
    return(FALSE)

  # OK: copy this package as-is
  renv_retrieve_successful(record, path)

}

renv_retrieve_explicit <- function(record) {

  # try parsing as a local remote
  source <- record$Path %||% record$RemoteUrl %||% ""
  if (nzchar(source)) {
    resolved <- catch(renv_remotes_resolve_path(source))
    if (inherits(resolved, "error"))
      return(FALSE)
  }

  # treat as 'local' source but extract path
  normalized <- renv_path_normalize(source, mustWork = TRUE)
  resolved$Source <- "Local"
  renv_retrieve_successful(resolved, normalized)

}

renv_retrieve_repos <- function(record) {

  tagged <- renv_record_tagged(record)
  archived <- renv_record_archived(record)

  # non-archive records can use their resolved URL directly. archive records
  # also try that URL first below, but retain the remaining retrieval methods
  # for repository failover
  if (tagged && !archived)
    return(renv_retrieve_repos_impl(record))

  # figure out what package sources are okay to use here
  pkgtype <- getOption("pkgType", default = "source")

  # install(type = "binary") rules out a source fallback, even when
  # the graph has pinned a version for a previously unversioned request
  binaryonly <- !identical(.Platform$pkgType, "source") &&
    grepl("\\bbinary\\b", the$install_pkg_type %||% "")

  srcok <-
    pkgtype %in% c("both", "source") ||
    (!binaryonly && getOption("install.packages.check.source", default = "yes") %in% "yes")

  binok <-
    pkgtype %in% c("both", "binary") ||
    grepl("binary", pkgtype, fixed = TRUE)

  # a strict record is only retrieved from the repository it names. the
  # repository methods below look only there; P3M and the git hosts a
  # package's sources could be fetched from are other places
  # https://github.com/rstudio/renv/issues/2551
  strict <- renv_restore_strict_repository(record)

  # r-universe stamps a package with the commit it was built from (currently
  # inferred from the presence of these fields). once the repositories no
  # longer have the recorded version, the package is retrieved from that
  # commit. P3M and the archive have a package by its version only, which
  # need not be the same code, and r-universe keeps no archive
  # https://github.com/rstudio/renv/issues/2582
  unifields <- c("RemoteUrl", "RemoteSha")
  commit <- is.null(strict) && all(unifields %in% names(record))

  # collect list of 'methods' for retrieval
  methods <- stack(mode = "list")

  # preserve an explicitly-resolved archive URL even when it did not come from
  # the current repos option. source policy still applies, and a failed direct
  # attempt falls through to the other repositories below
  if (archived && srcok)
    methods$push(renv_retrieve_repos_impl)

  # add binary package methods
  if (binok) {

    # prefer repository binaries if available
    methods$push(renv_retrieve_repos_binary)

    # also try fallback binary locations (for Nexus)
    methods$push(renv_retrieve_repos_binary_fallback)

    # if p3m is enabled, check those binaries as well
    if (renv_p3m_enabled() && is.null(strict) && !commit)
      methods$push(renv_retrieve_repos_p3m)

  }

  # next, try to retrieve from sources
  if (srcok) {

    # retrieve from source repositories
    methods$push(renv_retrieve_repos_source)

    # also try fallback source locations (for Nexus)
    methods$push(renv_retrieve_repos_source_fallback)

    # if this is a package from r-universe, try restoring from github
    if (commit)
      methods$push(renv_retrieve_git)
    else
      methods$push(renv_retrieve_repos_archive)

    # Bioconductor doesn't archive superseded package versions -- for the
    # devel branch in particular -- so as a last resort, try the git commit
    # the package was built from
    # https://github.com/rstudio/renv/issues/2370
    biocfields <- c("git_url", "git_last_commit")
    if (is.null(strict) && all(biocfields %in% names(record)))
      methods$push(renv_retrieve_bioconductor_git)

  }

  # capture errors for reporting
  errors <- stack()

  for (method in methods$data()) {

    status <- catch(
      withCallingHandlers(
        method(record),
        renv.retrieve.error = function(error) {
          errors$push(error$data)
        }
      )
    )

    if (inherits(status, "error")) {

      # errors signaled during retrieval have already been collected above
      signaled <- identical(attr(status, "signaled", exact = TRUE), TRUE)
      if (!signaled)
        errors$push(status)

      next

    }

    if (identical(status, TRUE))
      return(TRUE)

    if (!is.logical(status)) {
      fmt <- "internal error: unexpected status code '%s'"
      warningf(fmt, stringify(status))
    }

  }

  # if we couldn't download the package, replay any deferred download
  # output, and report the errors we saw
  for (error in errors$data()) {
    output <- attr(error, "output", exact = TRUE)
    if (length(output) && nzchar(output))
      cat(output, file = stdout())
  }

  local({
    renv_scope_options(warn = 1L)
    for (error in errors$data())
      warning(error)
  })

  remote <- renv_record_format_remote(record, compact = TRUE)
  stopf("failed to retrieve package '%s'", remote)

}

renv_retrieve_url_resolve <- function(record) {

  # https://github.com/rstudio/renv/issues/2060
  pkgref <- record$RemotePkgRef
  if (!is.null(pkgref)) {
    remote <- renv_remotes_parse(pkgref)
    if (identical(remote$type, "url"))
      return(remote$url)
  }

  record$RemoteUrl

}

renv_retrieve_url <- function(record) {
  url <- renv_retrieve_url_resolve(record)
  expected <- renv_restore_state("descriptions")[[record$Package]]
  if (!is.null(expected$Version)) {
    path <- renv_graph_url_url(record)$destfile
    ensure_parent_directory(path)
    file <- renv_retrieve_download(url, path, expected = expected)
    return(renv_retrieve_successful(record, file))
  }

  resolved <- renv_remotes_resolve_url(url, quiet = FALSE)
  renv_retrieve_successful(record, resolved$Path)
}

renv_retrieve_repos_archive_name <- function(record, type = "source") {

  file <- record$File
  if (length(file) && !is.na(file))
    return(file)

  ext <- renv_package_ext(type)
  paste0(record$Package, "_", record$Version, ext)

}

# the date of the P3M snapshot providing a binary for this record on the
# current platform, or NULL if no such binary is known
renv_retrieve_repos_p3m_date <- function(record) {

  # TODO: support Linux
  if (renv_platform_linux())
    return(NULL)

  # ensure local database is up-to-date
  renv_p3m_database_refresh(explicit = FALSE)

  # check that we have an available database
  path <- renv_p3m_database_path()
  if (!file.exists(path))
    return(NULL)

  # attempt to read it
  database <- catch(renv_p3m_database_load())
  if (inherits(database, "error")) {
    warning(database)
    return(NULL)
  }

  # get entry for this version of R + platform
  suffix <- contrib.url("", type = "binary")
  entry <- database[[suffix]]
  if (is.null(entry))
    return(NULL)

  # check for known entry for this package + version
  key <- paste(record$Package, record$Version)
  idate <- entry[[key]]
  if (is.null(idate))
    return(NULL)

  # convert from integer to date
  as.Date(idate, origin = "1970-01-01")

}

renv_retrieve_repos_p3m <- function(record) {

  date <- renv_retrieve_repos_p3m_date(record)
  if (is.null(date))
    return(FALSE)

  # form url to binary package
  suffix <- contrib.url("", type = "binary")
  base <- renv_p3m_url(date, suffix)
  name <- renv_retrieve_name(record, type = "binary")
  url <- file.path(base, name)

  # form path to saved file
  path <- renv_retrieve_path(record, "binary")

  # tag record with repository name
  record <- overlay(record, list(
    Source = "Repository",
    Repository = "P3M"
  ))

  record <- renv_record_tag(record, "binary", base, "P3M")
  renv_retrieve_package(record, url, path, defer = TRUE)

}

renv_retrieve_repos_binary <- function(record) {
  renv_retrieve_repos_impl(record, "binary", defer = TRUE)
}

renv_retrieve_repos_binary_fallback <- function(record) {

  repos <- renv_restore_strict_repository(record) %||% getOption("repos")
  for (i in seq_along(repos)) {
    repo <- repos[[i]]
    if (renv_nexus_enabled(repo)) {
      repourl <- contrib.url(repo, type = "binary")
      candidate <- renv_record_tag(record, "binary", repo, renv_repos_names(repos[i]))
      status <- catch(renv_retrieve_repos_impl(candidate, "binary", repo = repourl, defer = TRUE))
      if (!inherits(status, "error"))
        return(status)
    }
  }

  FALSE

}

renv_retrieve_repos_source <- function(record) {
  renv_retrieve_repos_impl(record, "source", defer = TRUE)
}

renv_retrieve_repos_source_fallback <- function(record, repo) {

  repos <- renv_restore_strict_repository(record) %||% getOption("repos")
  for (i in seq_along(repos)) {
    repo <- repos[[i]]
    if (renv_nexus_enabled(repo)) {
      repourl <- contrib.url(repo, type = "source")
      candidate <- renv_record_tag(record, "source", repo, renv_repos_names(repos[i]))
      status <- catch(renv_retrieve_repos_impl(candidate, "source", repo = repourl, defer = TRUE))
      if (!inherits(status, "error"))
        return(status)
    }
  }

  FALSE

}

# the repositories whose archives may have this record, in the order to try
renv_retrieve_repos_archive_repos <- function(record) {

  # a strict record's archive is the one in the repository it names
  strict <- renv_restore_strict_repository(record)
  if (!is.null(strict))
    return(strict)

  # otherwise, the recorded repository is tried first
  repos <- getOption("repos")
  repository <- record[["Repository"]]
  if (!is.character(repository))
    return(repos)

  if (grepl("://", repository, fixed = TRUE))
    return(c(repository, repos))

  # 'repos' may have no names at all
  matches <- names(repos) %in% repository
  if (!any(matches))
    return(repos)

  c(repos[matches], repos[!matches])

}

renv_retrieve_repos_archive <- function(record) {

  repos <- renv_retrieve_repos_archive_repos(record)

  for (i in seq_along(repos)) {

    repo <- repos[[i]]

    # try to determine path to package in archive
    root <- renv_retrieve_repos_archive_root(repo, record)
    if (is.null(root))
      next

    # attempt download; report errors via condition handler,
    # unless they were already signaled during retrieval
    name <- renv_retrieve_repos_archive_name(record, type = "source")
    candidate <- renv_record_tag(record, "source", repo, renv_repos_names(repos[i]))
    status <- catch(renv_retrieve_repos_impl(candidate, "source", name, root, defer = TRUE))

    signal <-
      inherits(status, "error") &&
      !identical(attr(status, "signaled", exact = TRUE), TRUE)

    if (signal) {
      attr(status, "record") <- record
      renv_condition_signal("renv.retrieve.error", status)
    }

    # exit now if we had success
    if (identical(status, TRUE))
      return(TRUE)

  }

  return(FALSE)

}

renv_retrieve_repos_archive_root <- function(url, record) {

  # allow users to provide a custom archive path for a record,
  # in case they're using a repository that happens to archive
  # packages with a different format than regular CRAN network
  # https://github.com/rstudio/renv/issues/602
  override <- getOption("renv.retrieve.repos.archive.path")
  if (is.function(override)) {
    result <- override(url, record)
    if (!is.null(result))
      return(result)
  }

  # retrieve the appropriate formatter for this repository url
  formatter <- memoize(
    key   = url,
    value = renv_retrieve_repos_archive_formatter(url)
  )

  # use it
  formatter(url, record)

}

renv_retrieve_repos_archive_formatter <- function(url) {

  # list of known formatters
  formatters <- list(

    # default CRAN format
    cran = function(repo, record) {
      with(record, file.path(repo, "src/contrib/Archive", Package))
    },

    # format used by older releases of Artifactory
    # https://github.com/rstudio/renv/issues/602
    # https://github.com/rstudio/renv/issues/1996
    artifactory = function(repo, record) {
      with(record, file.path(repo, "src/contrib/Archive", Package, Version))
    },

    # format used by Nexus
    # https://github.com/rstudio/renv/issues/595
    nexus = function(repo, record) {
      with(record, file.path(repo, "src/contrib"))
    }

  )

  # check for an override
  override <- getOption("renv.repos.formatters")
  if (!is.null(override)) {
    formatter <- formatters[[override[[url]] %||% ""]]
    if (!is.null(formatter))
      return(formatter)
  }

  # build URL to PACKAGES file in src/contrib
  pkgurl <- file.path(url, "src/contrib/PACKAGES")
  headers <- renv_download_headers(pkgurl)

  # use the headers to infer the repository type
  if ("x-artifactory-id" %in% names(headers)) {
    formatters[["cran"]]
  } else if (grepl("Nexus", headers[["server"]] %||% "")) {
    formatters[["nexus"]]
  } else {
    formatters[["cran"]]
  }

}

# NOTE: If 'repo' is provided, it should be the path to the appropriate 'arm'
# of a repository, which is normally generated from the repository URL via
# 'contrib.url()'.
renv_retrieve_repos_impl <- function(record,
                                     type = NULL,
                                     name = NULL,
                                     repo = NULL,
                                     defer = FALSE)
{
  package <- record$Package
  version <- record$Version

  type <- type %||% attr(record, "type", exact = TRUE)
  name <- name %||% renv_retrieve_repos_archive_name(record, type)
  repo <- repo %||% attr(record, "url", exact = TRUE)

  # if we weren't provided a repository for this package, try to find it
  if (is.null(repo)) {

    # a strict record is only looked for in the repository it names
    repos <- renv_restore_strict_repository(record)

    entry <- catch(
      renv_available_packages_entry(
        package = package,
        type    = type,
        filter  = version,
        repos   = repos,
        prefer  = if (is.null(repos)) record[["Repository"]]
      )
    )

    if (inherits(entry, "error")) {
      attr(entry, "record") <- record
      renv_condition_signal("renv.retrieve.error", entry)
      return(FALSE)
    }

    # remember which repository actually supplied this version
    repo <- entry$Repository
    record <- renv_record_tag(record, type, repo, entry$Name)

    # add in the path if available
    path <- entry$Path
    if (length(path) && !is.na(path))
      repo <- file.path(repo, path)

    # update the tarball name if it was declared
    file <- entry$File
    if (length(file) && !is.na(file))
      name <- file

  }

  url <- file.path(repo, name)
  path <- renv_retrieve_path(record, type, name = name)

  renv_retrieve_package(record, url, path, defer = defer)

}


renv_retrieve_package <- function(record, url, path, defer = FALSE) {

  ensure_parent_directory(path)
  type <- renv_record_source(record)

  # for retrieval methods with fallback candidates available, defer download
  # output, so that failed attempts can be reported quietly when a later
  # candidate succeeds -- the status is emitted on success, or attached to
  # the error otherwise: https://github.com/rstudio/renv/issues/1727
  defer <- defer && !renv_download_trace()

  # while deferring, the download status message is stashed in
  # 'the$download_status', rather than printed to the console; the deferred
  # cleanup here is a backstop for non-local exits (e.g. interrupts)
  if (defer) {
    the$download_status <- ""
    defer(the$download_status <- NULL)
  }

  preamble <- renv_retrieve_package_preamble(record, url)

  status <- local({
    renv_scope_auth(record)
    expected <- renv_restore_state("descriptions")[[record$Package]]
    catch(renv_retrieve_download(url, path, preamble = preamble, type = type, expected = expected))
  })

  # collect the deferred download status, clearing it eagerly so that
  # downloads made while retrieving dependencies are not also deferred
  output <- NULL
  if (defer) {
    text <- the$download_status
    the$download_status <- NULL
    if (nzchar(text))
      output <- paste0(preamble, text, "\n")
  }

  # report error for logging upstream
  if (inherits(status, "error")) {
    attr(status, "record") <- record
    attr(status, "output") <- output
    attr(status, "signaled") <- TRUE
    renv_condition_signal("renv.retrieve.error", status)
  }

  # handle FALSE returns (shouldn't normally happen?)
  if (identical(status, FALSE)) {
    fmt <- "an unknown error occurred installing '%s' (%s)"
    msg <- sprintf(fmt, record$Package, renv_record_format_remote(record))
    status <- simpleError(msg)
    attr(status, "output") <- output
  }

  # handle errors
  if (inherits(status, "error"))
    stop(status)

  # emit deferred output for the successful download
  if (defer)
    cat(output, file = stdout())

  # the archive isn't necessarily at 'path': it is saved by the type of
  # package it contains, when that was only known once it was downloaded
  if (is.character(status))
    path <- status

  # handle success
  renv_retrieve_successful(record, path)

}

renv_retrieve_package_preamble <- function(record, url) {

  package <- record[["Package"]]
  version <- record[["Version"]]

  source <- record[["Repository"]] %||% record[["Source"]]
  if (identical(source, "Repository"))
    source <- record[["RemoteReposName"]]

  parts <- c(package, version, if (length(source)) c("from", source))
  body <- paste(parts, collapse = " ")

  fmt <- "- Downloading %s ... "
  msg <- sprintf(fmt, body)

  format(msg, width = the$install_step_width)

}

renv_retrieve_successful_subdir <- function(record, path) {

  # if it's a file, assume RemoteSubdir needs to be honored
  info <- file.info(path, extra_cols = FALSE)
  if (identical(info$isdir, FALSE))
    return(record$RemoteSubdir)

  # otherwise, respect RemoteSubdir only if it seems to
  # point at a valid DESCRPITION file
  if (!is.null(record$RemoteSubdir)) {
    parts <- c(path, record$RemoteSubdir, "DESCRIPTION")
    descpath <- paste(parts, collapse = "/")
    if (file.exists(descpath))
      return(record$RemoteSubdir)
  }

}

renv_retrieve_successful <- function(record, path, install = TRUE) {

  # if we downloaded an archive, adjust its permissions here
  mode <- Sys.getenv("RENV_CACHE_MODE", unset = NA)
  if (!is.na(mode)) {
    info <- file.info(path, extra_cols = FALSE)
    if (identical(info$isdir, FALSE)) {
      parent <- dirname(path)
      renv_system_exec(
        command = "chmod",
        args    = c("-Rf", renv_shell_quote(mode), renv_shell_path(parent)),
        action  = "chmoding cached package",
        quiet   = TRUE,
        success = NULL
      )
    }
  }

  # the handling of 'subdir' here is a little awkward, as this function
  # can receive:
  #
  # - archives, whose package might live within a sub-directory;
  # - folders, whose package might live within a sub-directory;
  # - cache paths, for which the subdir is no longer relevant
  #
  # this warrants a proper cleanup, but for now we we use a hack
  subdir <- renv_retrieve_successful_subdir(record, path)

  # augment record with information from DESCRIPTION file
  desc <- renv_description_read(path, subdir = subdir)

  # the package we retrieved should be the one the record asked for; if not,
  # the download (or the repository that served it) handed us the wrong file,
  # so say so before we carry on with what we actually got
  # https://github.com/rstudio/renv/issues/2322
  expected <- record$Package
  actual <- desc$Package
  mismatch <-
    !is.null(expected) && !is.null(actual) &&
    !identical(expected, actual)

  if (mismatch) {
    fmt <- "the package retrieved to %s is '%s', but '%s' was requested"
    warningf(fmt, renv_path_pretty(path), actual, expected)
  }

  # update the record's package name, version
  package <- record$Package <- actual
  record$Version <- desc$Version

  # add in path information to record (used later during install)
  record$Path <- path

  # add information on the retrieved record
  state <- renv_restore_state()
  state$retrieved[[package]] <- record

  # record this package's requirements
  requirements <- state$requirements

  # figure out the dependency fields to use -- if the user explicitly requested
  # this package be installed, but also provided a 'dependencies' argument in
  # the call to 'install()', then we want to install those as well.
  #
  # however, those packages need to be installed at a lower priority, since it's
  # common for there to be circular-ish dependency relationships, where one
  # package A imports package B, but package B suggests package A in turn.
  fields <- if (package %in% state$packages) the$install_dependency_fields else "strong"
  deps <- renv_dependencies_discover_description(path, subdir = subdir, fields = fields)
  if (length(deps$Source))
    deps$Source <- record$Package

  # set up package requirements for 'strong' dependencies
  rowapply(deps, function(dep) {
    package <- dep[["Package"]]
    requirements[[package]] <- requirements[[package]] %||% stack()
    requirements[[package]]$push(dep)
  })

  # read and handle remotes declared by this package; when the caller resolved
  # the dependency graph itself, its records already reflect these
  remotes <- desc$Remotes
  if (state$recursive && length(remotes) && config$install.remotes())
    renv_retrieve_remotes(remotes)

  # split into strong + weak dependencies
  strong     <- deps$Type %in% c("Depends", "Imports", "LinkingTo")
  strongdeps <- rows(deps, strong)
  weakdeps   <- rows(deps, !strong)

  # recursively install strong dependencies first
  if (state$recursive && nrow(strongdeps)) local({

    # make sure bioconductor repositories are active before install if necessary
    if (renv_bioconductor_enabled() && renv_description_bioconductor(desc)) {
      repos <- renv_bioconductor_repos()
      renv_scope_options(repos = repos)
    }

    # now recurse
    renv_retrieve_successful_recurse(strongdeps)

  })

  # mark package as requiring install if needed
  if (install && !state$install$contains(package))
    state$install$insert(package, record)

  # now recursively retrieve weak dependencies
  if (state$recursive && nrow(weakdeps)) local({

    # make sure bioconductor repositories are active before install if necessary
    if (renv_bioconductor_enabled() && renv_description_bioconductor(desc)) {
      repos <- renv_bioconductor_repos()
      renv_scope_options(repos = repos)
    }

    # now recursive
    renv_retrieve_successful_recurse(weakdeps)

  })

  TRUE

}

renv_retrieve_successful_recurse <- function(deps) {
  remotes <- setdiff(unique(deps$Package), renv_packages_base())
  for (remote in remotes)
    renv_retrieve_successful_recurse_impl(remote)
}

renv_retrieve_successful_recurse_impl_check <- function(remote) {

  # only done for package names
  if (!grepl(renv_regexps_package_name(), remote))
    return(FALSE)

  # check whether this package has been retrieved yet
  state <- renv_restore_state()
  record <- state$retrieved[[remote]]
  if (is.null(record) || identical(record, NA))
    return(FALSE)

  # check the current requirements for this package
  incompat <- renv_retrieve_incompatible(remote, record)
  if (NROW(incompat) == 0L)
    return(FALSE)

  # we have an incompatible record; ensure it gets retrieved
  state$retrieved[[remote]] <- NULL
  TRUE

}

renv_retrieve_successful_recurse_impl <- function(remote) {

  # if remote is a plain package name that we've already retrieved,
  # we may need to retrieve it again if the version of that package
  # required is greater than the previously-obtained version
  #
  # TODO: implement a proper solver so we can stop doing these hacks...
  # if this is a 'plain' package remote, retrieve it
  force <- renv_retrieve_successful_recurse_impl_check(remote)

  dynamic(
    key   = list(remote = remote),
    value = renv_retrieve_successful_recurse_impl_one(remote),
    force = force
  )

}

renv_retrieve_successful_recurse_impl_one <- function(remote) {

  # ignore base packages
  base <- renv_packages_base()
  if (remote %in% base)
    return(list())

  # if this is a 'plain' package remote, retrieve it
  if (grepl(renv_regexps_package_name(), remote)) {
    renv_retrieve_impl_one(remote)
    return(list())
  }

  # otherwise, handle custom remotes
  record <- renv_retrieve_remotes_impl(remote)
  if (length(record)) {
    renv_retrieve_impl_one(record$Package)
    return(list())
  }

  list()

}

renv_retrieve_local <- function(record) {

  # try to find a matching local package
  status <- catch(renv_retrieve_cellar(record))
  if (!inherits(status, "error"))
    return(status)

  # failed; try to retrieve from an R package repository
  record$Source <- "Repository"
  renv_retrieve_repos(record)

}

renv_retrieve_unknown_source <- function(record) {
  renv_retrieve_local(record)
}

# TODO: what should we do if we detect incompatible remotes?
# e.g. if pkg A requests 'r-lib/rlang@0.3' but pkg B requests
# 'r-lib/rlang@0.2'.
renv_retrieve_remotes <- function(remotes) {
  remotes <- strsplit(remotes, "\\s*,\\s*")[[1L]]
  for (remote in remotes)
    renv_retrieve_remotes_impl(remote)
}

renv_retrieve_remotes_impl <- function(remote) {

  dynamic(
    key   = list(remote = remote),
    value = renv_retrieve_remotes_impl_one(remote)
  )

}

renv_retrieve_remotes_impl_one <- function(remote) {

  # TODO: allow customization of behavior when remote parsing fails?
  resolved <- catch(renv_remotes_resolve(remote))
  if (inherits(resolved, "error")) {
    warningf("failed to resolve remote '%s'; skipping", remote)
    return(invisible(NULL))
  }

  # get the current package record
  state <- renv_restore_state()
  package <- resolved$Package
  record <- state$records[[package]]

  # if we already have a package record, and it's not a 'plain'
  # repository record, skip
  skip <-
    !is.null(record) &&
    !identical(record, list(Package = package, Source = "Repository"))

  if (skip) {
    dlog("retrieve", "skipping remote '%s'; it's already been declared", remote)
    dlog("retrieve", "using existing remote '%s'", stringify(record))
    return(invisible(NULL))
  }

  # update the requested record
  dlog("retrieve", "using remote '%s'", remote)
  state$records[[package]] <- resolved

  # mark the record as needing retrieval
  state$retrieved[[package]] <- NULL

  # return new record
  invisible(resolved)

}

renv_retrieve_resolve <- function(package) {
  tryCatch(
    renv_snapshot_description(package = package),
    error = function(e) {
      renv_retrieve_missing_record(package)
    }
  )
}

renv_retrieve_missing_record <- function(package) {

  # TODO: allow users to configure the action to take here, e.g.
  #
  #   1. retrieve latest from R repositories (the default),
  #   2. request a package + version to be retrieved,
  #   3. hard error
  #
  record <- renv_available_packages_latest(package)
  if (!is.null(record))
    return(record)

  fmt <- heredoc("
    renv was unable to find a compatible version of package '%1$s'.

    The latest-available version %1$s is '%2$s', but that version
    does not appear to be compatible with this version of R.

    You may need to manually re-install a different version of '%1$s'.
  ")

  entry <- renv_available_packages_entry(package, type = "source")
  version <- entry$Version %||% "<unknown>"

  writef(fmt, package, version)

  stopf("failed to find a compatible version of the '%s' package", package)

}

# check to see if this requested record is incompatible
# with the set of required dependencies recorded thus far
# during the package retrieval process
renv_retrieve_incompatible <- function(package, record) {

  state <- renv_restore_state()
  record <- renv_record_validate(package, record)

  # check and see if the installed version satisfies all requirements
  requirements <- state$requirements[[package]]
  if (is.null(requirements))
    return(NULL)

  data <- bind(requirements$data())
  explicit <- data[nzchar(data$Require) & nzchar(data$Version), ]
  if (nrow(explicit) == 0)
    return(NULL)

  # drop 'Dev' column
  explicit$Dev <- NULL

  # retrieve record version
  version <- record$Version
  if (is.null(version))
    return(NULL)

  # keep whatever wasn't compatible
  explicit[renv_graph_unsatisfied(version, explicit), ]

}

renv_retrieve_incompatible_report <- function(package, record, replacement, compat) {

  fmt <- "%s (requires %s %s %s)"
  values <- with(compat, sprintf(fmt, Source, Package, Require, Version))

  fmt <- "Package '%s %s' does not satisfy the following constraints:"
  preamble <- with(record, sprintf(fmt, Package, Version))

  # say so if the replacement doesn't satisfy the constraints either,
  # so the user isn't surprised when installation or loading fails later
  fmt <- if (NROW(renv_retrieve_incompatible(package, replacement)))
    "renv will try to install '%s %s' instead, but it does not satisfy these constraints either."
  else
    "renv will try to install '%s %s' instead."

  postamble <- with(replacement, sprintf(fmt, Package, Version))

  if (!renv_tests_running()) {
    bulletin(
      preamble = preamble,
      values = values,
      postamble = postamble
    )
  }

}

renv_retrieve_origin <- function(host) {

  # NOTE: some host URLs may come with a protocol already formed;
  # if we find a protocol, use it as-is
  if (grepl("://", host, fixed = TRUE))
    return(host)

  # otherwise, prepend protocol (assume https)
  paste("https", host, sep = "://")

}
