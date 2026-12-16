
# the minimum-required version of 'pak' for renv integration
the$pak_minver <- numeric_version("0.9.0")

renv_pak_init <- function(stream = NULL,
                          force = FALSE,
                          lockfile = NULL,
                          project = NULL)
{
  # if the lockfile records a compatible version of pak, install and use that
  # version, rather than the latest version from the pak repositories.
  #
  # restore() provides the lockfile it's restoring, and so gets the version
  # of pak recorded there, as with any other package. otherwise, the project
  # lockfile is only consulted when pak needs to be installed anyway, so that
  # a version of pak installed since (e.g. via install() or update()) isn't
  # replaced before the lockfile is next updated
  # https://github.com/rstudio/renv/issues/2169
  required <- force || !renv_pak_available()
  pinned <- !is.null(lockfile)

  record <- if (is.null(stream) && (pinned || required))
    renv_pak_record(lockfile, project)

  if (!is.null(record))
    renv_pak_init_record(record, force, project)
  else if (required)
    renv_pak_init_impl(stream %||% renv_pak_stream(), project)

  renv_namespace_load("pak")

}

# the lockfile record for pak, if any; used so that renv can install the
# version of pak recorded in the lockfile when initializing pak for use with
# a project. reads the project lockfile if one wasn't explicitly provided.
renv_pak_record <- function(lockfile = NULL, project = NULL) {

  if (is.null(lockfile)) {

    project <- renv_project_resolve(project)
    path <- renv_lockfile_path(project)
    if (!file.exists(path))
      return(NULL)

    lockfile <- catch(renv_lockfile_read(path))
    if (inherits(lockfile, "error"))
      return(NULL)

    lockfile <- renv_lockfile_override(lockfile)

  }

  record <- renv_lockfile_records(lockfile)[["pak"]]
  if (is.null(record))
    return(NULL)

  version <- catch(numeric_version(record[["Version"]]))
  if (inherits(version, "error") || length(version) == 0L)
    return(NULL)

  # ignore records for versions of pak too old for renv integration
  if (version < the$pak_minver) {
    fmt <- "- The lockfile records pak %s, but renv requires pak (>= %s); ignoring."
    caution(fmt, format(version), format(the$pak_minver))
    return(NULL)
  }

  record

}

# when pak is enabled, the version of pak in use is part of the project's
# state, since restore() installs the version recorded in the lockfile. renv
# installs pak itself the first time it's needed, so pak is only recorded
# once the project has it
# https://github.com/rstudio/renv/issues/2168
#
# 'pak.enabled' is set per user, so it cannot be what removes pak from a
# lockfile: collaborators with different settings would add and remove the
# record in turn. a lockfile which records pak keeps it, whoever writes it
# https://github.com/rstudio/renv/issues/2625
renv_pak_dependency <- function(libpaths, lockfile, project) {

  if (!renv_package_installed("pak", lib.loc = libpaths))
    return(NULL)

  if (config$pak.enabled() || renv_pak_recorded(lockfile, project))
    "pak"

}

# does the lockfile at this path, or else the project's lockfile, record pak?
# a record of a pak the project ignores doesn't count, as for status()
renv_pak_recorded <- function(lockfile, project) {

  if ("pak" %in% renv_project_ignored_packages(project))
    return(FALSE)

  path <- lockfile %||% renv_paths_lockfile(project = project)
  if (!file.exists(path))
    return(FALSE)

  # snapshot() reports a lockfile that cannot be read
  lockfile <- catch(quietly(renv_lockfile_read(path)))
  if (inherits(lockfile, "error"))
    return(FALSE)

  "pak" %in% names(renv_lockfile_records(lockfile))

}

# is pak installed, in the active library paths, as 'record' describes it?
# the comparison is the one restore() and status() make for other packages,
# so that they agree on whether pak needs to be installed. a pak namespace
# loaded from some other library doesn't count: it isn't in the library
# being restored
# https://github.com/rstudio/renv/issues/2561
renv_pak_record_installed <- function(record) {

  path <- renv_package_find("pak", lib.loc = renv_libpaths_all())
  if (!nzchar(path))
    return(FALSE)

  installed <- catch(renv_snapshot_description(path = path))
  if (inherits(installed, "error"))
    return(FALSE)

  is.null(renv_lockfile_diff_record(installed, record))

}

renv_pak_init_record <- function(record, force = FALSE, project = NULL) {

  if (!force && renv_pak_record_installed(record))
    return(invisible(NULL))

  # if another version of pak is already loaded, try to unload it, so that
  # the version we're about to install can be loaded in its place. it may
  # have been loaded from a library which isn't on the library paths, so
  # remember where it came from
  origin <- if (isNamespaceLoaded("pak"))
    dirname(renv_namespace_path("pak"))

  if (!is.null(origin))
    catch(renv_namespace_unload("pak"))

  renv_scope_options(renv.config.pak.enabled = FALSE)

  # pak is being installed so that it can carry out an operation which will
  # itself ask the user (if they wanted to be asked) before touching the
  # project library, so don't ask about pak separately. that operation's
  # project is the one pak should be installed for, which needn't be the
  # active project
  library <- renv_libpaths_active()
  status <- catch(
    install(
      packages = list(pak = record),
      library  = library,
      prompt   = FALSE,
      project  = project
    )
  )

  # if we couldn't install the requested version of pak, fall back to the
  # version of pak that's already installed, if any; otherwise, to installing
  # the latest available version
  if (inherits(status, "error")) {
    fmt <- "- Failed to install pak %s as recorded in the lockfile (%s)."
    caution(fmt, record[["Version"]], conditionMessage(status))

    # without a pak in the library paths, the pak that was loaded is the
    # installed one, if it's one renv can use
    if (!force && !renv_pak_available() && renv_pak_available(origin))
      loadNamespace("pak", lib.loc = origin)

    if (force || !renv_pak_available()) {
      caution("- Falling back to the latest available version of pak.")
      renv_pak_init_impl(renv_pak_stream(), project)
    } else {
      caution("- Falling back to the installed version of pak.")
    }
  }

  invisible(NULL)

}

renv_pak_stream <- function() {

  # check if stable is new enough
  streams <- c("stable", "rc", "devel")
  for (stream in streams) {
    repos <- renv_pak_repos(stream)
    latest <- renv_available_packages_latest(
      "pak",
      repos  = repos,
      crandb = FALSE
    )
    version <- numeric_version(latest$Version)
    if (version >= the$pak_minver)
      return(stream)
  }

  fmt <- "internal error: pak (>= %s) is not available"
  stopf(fmt, format(the$pak_minver))

}

renv_pak_available <- function(lib.loc = NULL) {
  tryCatch(
    packageVersion("pak", lib.loc = lib.loc) >= the$pak_minver,
    error = function(e) FALSE
  )
}

renv_pak_repos <- function(stream) {

  # 'stream' may be a call to renv_pak_stream(), which queries repositories.
  # pass it on unevaluated, as it isn't needed where r-lib has no repository
  renv_pak_repos_platform(renv_pak_repos_stream(stream)) %||% getOption("repos")

}

# r-lib publishes pak in one repository per stream and platform, under the
# stream's URL. a lockfile records the stream's URL, which names the same
# version of pak on every platform; the URL of the repository for one
# platform would install pak built for that platform everywhere
# https://github.com/rstudio/renv/issues/2576
renv_pak_repos_stream <- function(stream) {
  paste("https://r-lib.github.io/p/pak", stream, sep = "/")
}

# the repository of pak for this platform under a stream's URL, or NULL if
# r-lib has no build of pak which renv can use here
renv_pak_repos_platform <- function(url) {

  # on macOS, we can only use pak binaries with CRAN R
  if (renv_platform_macos() && .Platform$pkgType == "source")
    return(NULL)

  paste(url, .Platform$pkgType, version$os, version$arch, sep = "/")

}

# the URL of the stream which 'url', one of r-lib's repositories of pak,
# belongs to; NULL for any other repository
renv_pak_repos_portable <- function(url) {

  prefix <- renv_pak_repos_stream("")
  matches <- is.character(url) && length(url) == 1L && startsWith(url, prefix)
  if (!isTRUE(matches))
    return(NULL)

  path <- substring(url, nchar(prefix) + 1L)
  stream <- strsplit(path, "/", fixed = TRUE)[[1L]][1L]
  if (!is.na(stream) && nzchar(stream))
    renv_pak_repos_stream(stream)

}

# 'record', as it is to be installed on this platform. a record for pak from
# r-lib names its stream's URL or, if written by an older version of renv,
# the repository for the platform it was written on. either way, it's
# installed from the repository for this platform; without one, the record
# names no repository, and pak comes from the repositories in use
renv_pak_record_repository <- function(record) {

  url <- renv_pak_repos_portable(record[["Repository"]])
  if (!is.null(url))
    record[["Repository"]] <- renv_pak_repos_platform(url)

  record

}

renv_pak_init_impl <- function(stream, project = NULL) {

  renv_scope_options(
    renv.config.pak.enabled = FALSE,
    renv.config.ppm.enabled = FALSE,
    repos = c("r-lib" = renv_pak_repos(stream))
  )

  # as in renv_pak_init_record(), the operation which needs pak will prompt
  library <- renv_libpaths_active()
  install("pak", library = library, prompt = FALSE, project = project)
  loadNamespace("pak", lib.loc = library)

}

# pak installs a package by moving it into the library, and first moves
# aside whatever file.exists() finds there. it finds nothing for a link to a
# cache entry which no longer exists, and the move onto that link then fails.
# set such links aside while pak runs, as renv does when it installs a package
# itself; the ones pak didn't replace are put back afterwards
# https://github.com/rstudio/renv/issues/2607
#
# this can go once the oldest version of pak renv supports has a fix for
# https://github.com/r-lib/pkgdepends/issues/493
renv_pak_scope_library <- function(library, scope = parent.frame()) {

  # only the entries file.exists() can't see are in pak's way. on Windows,
  # that leaves out a junction whose target is gone, which pak replaces
  paths <- list.files(library, full.names = TRUE)
  hidden <- paths[!file.exists(paths)]
  broken <- basename(hidden[renv_file_broken(hidden)])

  # registered first, so that the links already set aside are put back
  # if setting one aside fails
  callbacks <- list()
  defer(for (callback in callbacks) callback(), scope = scope)

  for (package in broken)
    callbacks[[package]] <- renv_graph_install_backup(library, package)

}

renv_pak_update <- function(project, library, prompt, exclude = NULL) {
  
  pak <- renv_namespace_load("pak")

  # if this project is a package, use its DESCRIPTION file when determining
  # which packages to update. pak can't do that for other projects: it only
  # treats a directory as a package if its DESCRIPTION has a 'Package' field,
  # and a DESCRIPTION used just to declare explicit dependencies needs none.
  # nor can pak be asked to leave some of a package's dependencies out
  # https://github.com/rstudio/renv/issues/1692
  if (renv_project_type(project) == "package" && empty(exclude))
    return(renv_pak_install_dev_deps(project, library, prompt, upgrade = TRUE))

  # read description files for all installed packages
  # TODO: do we want to also update packages in other library paths,
  # or just packages installed in the project library?
  records <- renv_snapshot_libpaths(library[[1L]], project = project)

  # pak can't update a package from the cellar, or one whose source isn't
  # known: there is no remote to ask it for, and asking for the package by
  # name fails the whole update when the repositories don't have it. leave
  # those packages as they are, like the ones the caller excluded
  # https://github.com/rstudio/renv/issues/2635
  sources <- map_chr(records, renv_record_source, normalize = TRUE)
  exclude <- c(exclude, names(records)[sources %in% c("cellar", "unknown")])

  records <- records[setdiff(names(records), exclude)]
  remotes <- map_chr(records, renv_record_format_remote, versioned = FALSE, pak = TRUE)
  if (length(remotes) == 0L) {
    caution("- There are no packages to update.")
    return(invisible(NULL))
  }
  
  renv_pak_scope_library(library[[1L]])

  # update those packages. pak installs the latest version of each package
  # it is asked for, and with 'upgrade = TRUE' of their dependencies as well,
  # which would update an excluded package that another package uses
  result <- pak$pkg_install(
    pkg = unname(remotes),
    lib = library[[1L]],
    upgrade = empty(exclude),
    ask = prompt
  )

  renv_pak_cache_synchronize(result, project = project)
  invisible(result)

}

# translate a user-provided remote spec into one which pak understands;
# specs which are already pak-compatible are returned as-is
renv_pak_remote <- function(spec) {

  remote <- catch(renv_remotes_parse(spec))
  if (inherits(remote, "error"))
    return(spec)

  if (!identical(remote$type, "gitlab"))
    return(spec)

  # we have no way of expressing a merge request with pkgdepends' syntax;
  # pass the spec through unchanged, so pak can report the problem itself
  if (!is.null(remote$pull))
    return(spec)

  record <- list(
    Package        = remote$package,
    RemoteHost     = remote$host,
    RemoteUsername = remote$user,
    RemoteRepo     = remote$repo,
    RemoteSubdir   = remote$subdir,
    RemoteRef      = remote$ref
  )

  renv_record_format_remote_pak_gitlab(record, versioned = FALSE)

}

# pak separates a repository from a sub-directory within it with '/', where
# renv writes 'user/repo:subdir'. only that ':' is replaced. any other is
# part of the spec, like the port in a URL or the drive in a Windows path;
# so is one in a spec pak reads as a local path, which is one whose first
# component isn't a GitHub user name ('./path/to/pkg:1.0')
# https://github.com/rstudio/renv/issues/2011
# https://github.com/rstudio/renv/issues/2638
renv_pak_remote_subdir <- function(specs) {

  pattern <- paste0(
    "^",
    "(",
      "(?:[^=:/]+=)?",                              # optional package name
      "(?:github::)?",                              # optional type
      "[[:alnum:]][^/#@:]*",                        # a username
      "[/][^@#:]+",                                 # a repository
    ")",
    ":"                                             # sub-directory separator
  )

  sub(pattern, "\\1/", specs, perl = TRUE)

}

renv_pak_install_dev_deps <- function(project, library, prompt, upgrade) {

  pak <- renv_namespace_load("pak")

  renv_pak_scope_library(library[[1L]])
  result <- pak$local_install_dev_deps(
    root    = project,
    lib     = library[[1L]],
    upgrade = upgrade,
    ask     = prompt
  )

  renv_pak_cache_synchronize(result, project = project)
  invisible(result)

}

# the packages install() installs when it is given none: those the project
# uses and does not have, as without pak. each is named by package, and is
# either the package's name or, when the project's DESCRIPTION file lists
# the package in Remotes, the record for that remote
renv_pak_install_dependencies <- function(project, library, exclude) {

  packages <- renv_snapshot_dependencies(project, dev = TRUE)

  ignored <- c(
    "renv",
    renv_packages_base(),
    renv_project_ignored_packages(project),
    exclude
  )

  packages <- setdiff(packages, ignored)

  # pak installs the latest version of a package it is asked for by name,
  # even with 'upgrade = FALSE', so only ask for the packages that are missing
  installed <- map_lgl(packages, renv_package_installed, lib.loc = library)
  packages <- packages[!installed]
  if (empty(packages))
    return(list())

  remotes <- renv_description_remotes(file.path(project, "DESCRIPTION"))

  requests <- lapply(packages, function(package) {

    # a remote which names its package is resolved lazily
    remote <- remotes[[package]] %||% package
    if (is.function(remote))
      remote <- remote()

    remote

  })

  names(requests) <- packages
  requests

}

renv_pak_install <- function(packages,
                             library,
                             type,
                             rebuild,
                             prompt,
                             project,
                             include = NULL,
                             exclude = NULL,
                             update  = FALSE)
{
  pak <- renv_namespace_load("pak")

  # transform repositories
  if (renv_ppm_enabled()) {
    repos <- getOption("repos")
    renv_scope_options(repos = renv_ppm_transform(repos))
  }

  # make sure pak::pkg_install() still works even if we're
  # running in renv with devtools::load_all()
  name <- Sys.getenv("_R_CHECK_PACKAGE_NAME_", unset = NA)
  if (identical(name, "renv"))
    renv_scope_envvars("_R_CHECK_PACKAGE_NAME_" = NULL)

  # packages the caller asked for are reinstalled. when none are asked for,
  # install() installs the packages the project uses, as it does without pak,
  # and those are only installed when missing
  requested <- length(packages) > 0L || length(include) > 0L
  if (!requested) {

    # update() with no packages updates the packages which are installed
    if (update)
      return(renv_pak_update(project, library, prompt, exclude))

    # pak reads the version requirements and remotes of a package project
    # from its DESCRIPTION file itself, but can't be asked to leave some
    # of its dependencies out
    if (renv_project_type(project) == "package" && empty(exclude))
      return(renv_pak_install_dev_deps(project, library, prompt, upgrade = FALSE))

    packages <- renv_pak_install_dependencies(project, library, exclude)

  }

  # convert the requested packages into pak-compatible remote specifications.
  # some callers (e.g. renv::use(), rebuild(), repair()) hand us a named list
  # of already-resolved records; using those names alone would discard the
  # record's version pin and remote source
  # https://github.com/rstudio/renv/issues/2341
  #
  # user-provided specs using renv's GitLab remote syntax (e.g.
  # 'gitlab@host::group/project') aren't understood by pak, so translate
  # those into pkgdepends' own syntax as well
  # https://github.com/rstudio/renv/issues/2180
  specs <- map_chr(packages, function(package) {
    if (is.list(package))
      renv_record_format_remote(package, pak = TRUE)
    else
      renv_pak_remote(as.character(package))
  })

  # keep those records by package name, for renv_pak_augment()
  records <- Filter(is.list, as.list(packages))
  names(records) <- map_chr(records, function(record) record[["Package"]] %||% "")

  # associate each spec with its package name where we know it, so include /
  # exclude filter by package name rather than by remote specification
  nms <- names(packages) %||% rep.int("", length(specs))
  names(specs) <- ifelse(nzchar(nms), nms, specs)

  # apply include / exclude consistently with the non-pak install path,
  # so the semantics of these arguments don't depend on the installer.
  # if no packages were specified positionally but include was, treat it
  # as the request set (e.g. install(include = ...))
  # https://github.com/rstudio/renv/issues/2281
  if (length(specs) == 0L && length(include)) {
    specs <- as.character(include)
    names(specs) <- specs
  }

  if (length(exclude))
    specs <- specs[!names(specs) %in% exclude]

  if (length(include))
    specs <- specs[names(specs) %in% include]

  if (length(specs) == 0L) {
    writef("- There are no packages to install.")
    return(invisible(list()))
  }

  # translated once the packages are filtered, so that 'include' and
  # 'exclude' can name a package by the spec it was requested with
  packages <- renv_pak_remote_subdir(unname(specs))

  # build parameters. explicitly-requested packages always get 'reinstall',
  # so they are installed even when already current -- matching renv's non-pak
  # installer, which always (re)installs explicitly-requested packages. with
  # 'upgrade = FALSE', pak then leaves transitive dependencies (including
  # recommended packages like 'cluster') at their installed version unless a
  # dependency constraint requires otherwise. https://github.com/rstudio/renv/issues/2329
  packages <- map_chr(packages, function(package) {

    params <- c(
      if (identical(type, "source")) "source",
      if (requested) "reinstall"
    )

    if (empty(params))
      return(package)

    # pak (pkgdepends) reads everything after the first '?' as an '&'-separated
    # query; append with '&' if the spec already carries a query, '?' otherwise
    sep <- if (grepl("?", package, fixed = TRUE)) "&" else "?"
    paste(package, paste(params, collapse = "&"), sep = sep)

  })

  renv_pak_scope_library(library[[1L]])
  result <- pak$pkg_install(
    pkg     = packages,
    lib     = library[[1L]],
    ask     = prompt,
    upgrade = FALSE
  )

  # as when renv installs a package itself, a package which was to be
  # rebuilt replaces its cache entry
  renv_scope_restore(
    project  = project,
    library  = library[[1L]],
    packages = result$package[result$direct %in% TRUE],
    rebuild  = rebuild
  )

  renv_pak_augment(result, records)
  renv_pak_cache_synchronize(result, project = project)
  invisible(result)

}

renv_pak_restore <- function(lockfile,
                             packages = NULL,
                             exclude = NULL,
                             rebuild = FALSE,
                             prompt = FALSE,
                             project = NULL)
{
  pak <- renv_namespace_load("pak")

  # transform repositories
  if (renv_ppm_enabled()) {
    repos <- getOption("repos")
    renv_scope_options(repos = renv_ppm_transform(repos))
  }

  # make sure pak::pkg_install() still works even if we're
  # running in renv with devtools::load_all()
  name <- Sys.getenv("_R_CHECK_PACKAGE_NAME_", unset = NA)
  if (identical(name, "renv"))
    renv_scope_envvars("_R_CHECK_PACKAGE_NAME_" = NULL)

  # get records to install
  # 'exclude' applies to the packages asked for: an excluded package is
  # still restored when another package depends on it
  ignored <- c("pak", "renv")
  records <- renv_lockfile_records(lockfile)
  records <- records[setdiff(names(records), ignored)]
  packages <- setdiff(packages %||% names(records), c(exclude, ignored))

  # there is nothing to ask pak for when the lockfile doesn't record a
  # package; it may have been named for 'clean = TRUE' to remove
  # https://github.com/rstudio/renv/issues/2635
  packages <- intersect(packages, names(records))

  # a package which is to be rebuilt isn't installed from the cache, and
  # replaces its cache entry once pak has installed it
  renv_scope_restore(
    project  = project,
    library  = renv_libpaths_active(),
    records  = records,
    packages = packages,
    rebuild  = rebuild
  )

  # install what we can from the cache, and leave the rest to pak
  # https://github.com/rstudio/renv/issues/1846
  restored <- renv_pak_restore_cache(records, packages, prompt, project)
  requests <- records[restored$pak]
  records <- records[c(restored$cached, restored$pak)]

  # convert into specs compatible with pak, and install
  remotes <- map_chr(requests, renv_record_format_remote, pak = TRUE)

  # TODO: We previously tried converting version-ed remotes into "plain" remotes
  # if the package version happened to be current, but then 'pak' would choose
  # not to install the package if a newer version was available. Hence, we need
  # to preserve the exact remote we wish to install here.

  # let pak see the staged packages, and install into the same library
  staging <- restored$staging
  result <- NULL
  if (length(remotes)) {
    renv_pak_scope_library(renv_libpaths_active())
    result <- local({
      if (!is.null(staging))
        renv_pak_scope_staging(staging)
      pak$pkg_install(pkg = remotes, ask = prompt)
    })
  }

  # pak can leave auxiliary directories (e.g. _cache) in the staging library
  if (!is.null(staging)) {
    installed <- renv_pak_installed(result)
    packages <- union(restored$pending, installed)
    links <- restored$links[setdiff(names(restored$links), installed)]
    renv_pak_restore_publish(packages, staging, renv_pak_restore_library(), links)
  }

  if (length(remotes)) {
    if (!is.null(staging))
      renv_pak_restore_library()
    renv_pak_augment(result, requests)
    renv_pak_cache_synchronize(result, requests, project)
  }

  # return installed records
  records

}

# Restoring .libPaths() drops directories that disappeared while pak ran.
renv_pak_restore_library <- function() {
  library <- renv_restore_state("library")
  if (!dir.exists(library) || !renv_path_same(library, renv_libpaths_active()))
    stopf("restore library %s is no longer active", renv_path_pretty(library))
  library
}

# .libPaths() can expand wildcards in the configured staging root.
renv_pak_scope_staging <- function(staging, scope = parent.frame()) {
  renv_scope_libpaths(c(staging, renv_libpaths_all()), scope = scope)
  if (!renv_path_same(renv_libpaths_active(), staging))
    stopf("could not activate staging library %s", renv_path_pretty(staging))
}

# unlink() on older R expands wildcards in the parent directory.
renv_pak_discard <- function(path) {
  renv_scope_wd(dirname(path))
  name <- basename(path)
  if (unlink(name, recursive = TRUE) == 0L)
    return(invisible(NULL))

  # A private copy can retain a read-only cache mode. Forced removal
  # can alter link targets, so only retry for unshared files.
  if (renv_platform_unix()) {
    args <- c(renv_shell_path(name), "-type", "l", "-o", "-type", "f", "-links", "+1")
    links <- catchall(system2("find", args, stdout = TRUE, stderr = FALSE))
    if (identical(links, character()))
      catchall(renv_file_remove(name))
  }
  if (renv_file_exists(name))
    warningf("could not remove pak staging files in %s", renv_path_pretty(path))
}

# file.info() follows links. Compare the entry's own inode on Unix.
renv_pak_inode <- function(path) {
  args <- c("-di", renv_shell_path(path))
  info <- catchall(system2("ls", args, stdout = TRUE, stderr = FALSE))
  if (is.character(info) && length(info) == 1L && is.null(attr(info, "status")))
    return(sub("[[:space:]].*$", "", trimws(info)))
  NULL
}

# A physical link preserves the inode and fails if the name already
# exists. Passing the parent prevents following a rival directory or
# link. Both entries have the same basename.
renv_pak_restore_link <- function(source, target) {
  args <- c("-P", "--", renv_shell_path(source), renv_shell_path(dirname(target)))
  status <- catchall(system2("ln", args, stdout = FALSE, stderr = FALSE))
  identical(status, 0L)
}

renv_pak_restore_entry <- function(source, target) {
  if (renv_file_exists(target))
    return(FALSE)
  if (renv_platform_unix() && nzchar(Sys.readlink(source)))
    return(basename(source) == basename(target) && renv_pak_restore_link(source, target))
  # Record the rename itself. The destination can disappear afterwards.
  isTRUE(catchall(file.rename(source, target)))
}

# Linux can deny a physical link to another user's symlink. If such a
# link raced with rollback, recreate it without replacing any newer entry.
renv_pak_restore_recover <- function(source, target) {
  if (renv_pak_restore_entry(source, target))
    return(TRUE)
  if (!renv_platform_unix())
    return(FALSE)
  link <- Sys.readlink(source)
  if (is.na(link) || !nzchar(link))
    return(FALSE)
  args <- if (basename(link) == basename(target))
    c("-s", "--", shQuote(link), renv_shell_path(dirname(target)))
  else
    c("-sT", "--", shQuote(link), renv_shell_path(target))
  status <- catchall(system2("ln", args, stdout = FALSE, stderr = FALSE))
  identical(status, 0L)
}

# Prepare all entries on the destination filesystem before touching the
# live packages. Publication and rollback can then use checked renames.
renv_pak_restore_publish <- function(packages, staging, library, links) {

  sources <- file.path(staging, packages)
  available <- file.exists(file.path(sources, "DESCRIPTION"))
  if (!all(available))
    stopf("missing staged package '%s' during pak restore", packages[!available][[1L]])

  private <- tempfile(".renv-publish-", tmpdir = library)
  if (renv_platform_windows() && any(nchar(file.path(private, packages, "DESCRIPTION")) >= 260L)) {
    # Start with a short name on the destination volume. A successful
    # directory rename lets us use a shorter staging root on that volume.
    for (i in 1:100) {
      path <- file.path(library, paste0(".p", i))
      if (!dir.create(path, showWarnings = FALSE))
        next
      short <- tempfile(".", tmpdir = dirname(staging))
      use <- nchar(short) < nchar(path) && renv_file_rename(path, short)
      private <- if (use) short else path
      break
    }
  }
  ensure_directory(private)
  keep <- FALSE
  defer(if (!keep) renv_pak_discard(private))
  ensure_directory(file.path(private, ".old"))
  ensure_directory(file.path(private, ".undo"))

  # Moving a read-only directory across parents can require writing
  # its ".." entry. Keep such copies and backups beside the destination.
  prepared <- file.path(private, packages)
  backups <- file.path(private, ".old", packages)
  names(prepared) <- names(backups) <- packages
  if (renv_platform_unix()) {
    readonly <- function(paths) {
      renv_file_type(paths) == "directory" & file.access(paths, 2L) != 0L
    }
    incoming <- readonly(sources)
    existing <- readonly(file.path(library, packages))
    prepared[incoming] <- paste(private, "new", packages[incoming], sep = "-")
    backups[existing] <- paste(private, "old", packages[existing], sep = "-")
    defer({
      if (!keep)
        for (path in c(prepared[incoming], backups[existing]))
          renv_pak_discard(path)
    })
  }

  # Windows cannot identify a junction independently of its target.
  # Use a private copy until commit, then link it to the cache.
  copies <- if (renv_platform_windows()) names(links)
  # No longer than DESCRIPTION, including the leading dot.
  marker <- paste0(".", substr(md5(tempfile()), 1L, 10L))
  for (source in sources) {
    package <- basename(source)
    path <- prepared[[package]]
    cache <- links[[package]]
    if (package %in% copies) {
      source <- cache
    } else if (renv_file_rename(source, path)) {
      next
    } else if (!is.null(cache) && basename(path) == package) {
      renv_file_link(renv_path_normalize(cache, mustWork = TRUE), path)
      next
    }

    copied <- catchall(renv_file_copy_dir_impl(source, path))
    if (inherits(copied, "condition"))
      stop(conditionMessage(copied), call. = FALSE)
    failed <- is.logical(copied) && !isTRUE(all(copied))
    if (failed || !file.exists(file.path(path, "DESCRIPTION")))
      stopf("could not prepare staged package '%s'", package)
  }

  # Check availability of physical links before moving any originals,
  # including a link that may have to be restored during rollback.
  if (renv_platform_unix()) {
    paths <- c(prepared, file.path(library, packages))
    symlinks <- paths[renv_file_type(paths) == "symlink"]
    for (link in symlinks) {
      probe <- file.path(private, ".probe", basename(link))
      ensure_parent_directory(probe)
      if (!renv_pak_restore_link(link, probe) || !file.remove(probe))
        stopf("could not prepare cache links in %s", renv_path_pretty(library))
    }
  }

  scope <- environment()
  committed <- FALSE
  publish <- function(package) {

    path <- prepared[[package]]
    backup <- backups[[package]]
    candidate <- if (dirname(path) == library) path else file.path(private, ".undo", package)
    target <- file.path(library, package)
    original <- renv_file_exists(target)
    moved <- FALSE

    # Mark ordinary copies, using the inode for links and read-only
    # directories. A repair can also change DESCRIPTION in place.
    linked <- renv_platform_unix() && nzchar(Sys.readlink(path))
    marked <- !linked && file.create(file.path(path, marker), showWarnings = FALSE)
    if (!marked) {
      if (!renv_platform_unix())
        stopf("could not mark staged package '%s'", package)

      # Physical publication keeps a symlink's inode alive. For a
      # read-only directory, retain its DESCRIPTION inode as well, so
      # a separate copy cannot reuse the same identity during rollback.
      if (!linked) {
        desc <- file.path(path, "DESCRIPTION")
        hold <- tempfile(".renv-hold-", tmpdir = private)
        if (isTRUE(catchall(file.link(desc, hold)))) {
          defer(file.remove(hold), scope = scope)
        } else {
          connection <- file(desc, open = "rb")
          defer(close(connection), scope = scope)
        }
      }
      identify <- function(path) {
        renv_pak_inode(if (linked) path else file.path(path, "DESCRIPTION"))
      }
      inode <- identify(path)
      if (is.null(inode))
        stopf("could not identify staged package '%s'", package)
    }

    checksum <- function(path) unname(tools::md5sum(file.path(path, "DESCRIPTION")))
    if (!linked)
      hash <- checksum(path)

    owned <- function(path, release = FALSE) {
      if (!renv_file_exists(path))
        return(FALSE)
      tag <- file.path(path, marker)
      if (marked && !file.exists(tag))
        return(FALSE)
      if (!marked && !identical(inode, identify(path)))
        return(FALSE)
      same <- linked || identical(hash, checksum(path))
      if (marked && (release || !same))
        file.remove(tag)
      same
    }

    finish <- function() {

      # A Windows junction is optional. Prepare it privately first,
      # keeping the complete copy if the cache is no longer available.
      if (committed) {
        tag <- file.path(target, marker)
        if (!marked || !file.exists(tag))
          return(TRUE)
        if (!package %in% copies)
          return(file.remove(tag))
        ready <- catchall(renv_file_junction(links[[package]], path))
        if (!isTRUE(ready) || !file.exists(file.path(path, "DESCRIPTION")))
          return(file.remove(tag))
      }

      # Leave concurrent changes alone. Recheck after claiming the
      # entry in case another session replaced it during the rename.
      if (moved) {
        if (!owned(target))
          return(committed)
        if (!renv_file_rename(target, candidate))
          return(FALSE)
        if (!owned(candidate, release = TRUE))
          return(renv_pak_restore_recover(candidate, target) && committed)
        if (committed) {
          installed <- renv_pak_restore_entry(path, target)
          return(installed || renv_pak_restore_entry(candidate, target))
        }
      }

      committed || !original || renv_pak_restore_recover(backup, target)

    }

    if (original && !renv_file_rename(target, backup))
      stopf("could not back up %s", renv_path_pretty(target))
    defer({
      if (!isTRUE(catchall(finish()))) {
        keep <<- TRUE
        action <- if (committed) "finalize" else "roll back"
        fmt <- "could not %s '%s', recovery files retained in %s"
        location <- if (dirname(backup) == library) backup else private
        warningf(fmt, action, package, renv_path_pretty(location))
      }
    }, scope = scope)
    moved <- renv_pak_restore_entry(path, target)
    if (!moved || !renv_file_exists(target))
      stopf("could not install %s", renv_path_pretty(target))

  }

  suspendInterrupts({
    for (package in packages)
      publish(package)
    committed <- TRUE
  })

}

# did pak install what 'record' describes? 'installed' describes the package
# now in the library
renv_pak_matches <- function(record, installed) {
  sha <- record$RemoteSha
  identical(record$Version, installed$Version) &&
    (is.null(sha) || identical(sha, installed$RemoteSha))
}

# pak describes a package it installs by the remote it was given, which names
# the recorded commit rather than what was first asked for (e.g. a branch).
# describe such packages as their 'records' do, as renv does for the packages
# it installs itself; otherwise the library would differ from the lockfile it
# was just restored from, and a later update would stay on that commit.
# 'result' is the value returned by pak
# https://github.com/rstudio/renv/issues/2566
#
# likewise, pak describes a package from the cellar by the path of its
# archive, which the package's record doesn't have
# https://github.com/rstudio/renv/issues/2635
renv_pak_augment <- function(result, records) {

  library <- renv_libpaths_active()

  # skip the packages pak found in the library and left alone; those may be
  # links into the cache, whose entries are shared with other projects
  packages <- result$package[!result$type %in% "installed"]
  cellar <- renv_pak_cellar(result, records)

  for (package in intersect(packages, names(records))) {

    record <- records[[package]]
    pinned <- !is.null(record$RemoteSha) && !renv_record_cranlike(record)
    if (!pinned && !package %in% cellar)
      next

    # read the DESCRIPTION file itself: a snapshot of the package would leave
    # its hash cached, from fields which are about to change
    path <- file.path(library, package)
    installed <- renv_description_read(path)
    if (!renv_pak_matches(record, installed))
      next

    # replace pak's remote fields outright; renv_package_augment() would keep
    # those the record doesn't have, like the 'RemoteRef' pak sets to the commit
    remotes <- record[grep("^Remote", names(record))]
    renv_package_augment_description(path, remotes)
    renv_package_augment_metadata(path, remotes)

  }

  invisible(NULL)

}

# install those of 'packages' which are available in the cache, using the
# lockfile's 'records'. returns the names of the packages installed from the
# cache ('cached'), and of those left for pak to install ('pak')
renv_pak_restore_cache <- function(records, packages, prompt, project) {

  library <- renv_libpaths_active()

  caches <- list()
  pending <- character()
  remaining <- character()

  queue <- packages
  while (length(queue)) {

    package <- queue[[1L]]
    queue <- queue[-1L]
    if (package %in% c(names(caches), remaining))
      next

    cache <- renv_graph_install_cache_find(records[[package]], project)
    if (is.null(cache)) {
      remaining <- c(remaining, package)
      next
    }

    # pak isn't asked for a cached package, so it won't install the
    # dependencies which aren't among 'packages'. as pak would, install those
    # which are missing or don't meet the package's version requirements, and
    # leave the other installed ones alone
    # https://github.com/rstudio/renv/issues/2580
    desc <- renv_description_read(cache)
    deps <- renv_graph_deps(desc)
    deps <- setdiff(deps, c(packages, "renv", "pak"))

    requirements <- renv_graph_requirements(list(desc))
    usable <- map_lgl(
      deps,
      renv_pak_dependency_usable,
      requirements = requirements
    )

    needed <- deps[!usable]
    queue <- c(queue, intersect(needed, names(records)))

    # only pak can find a dependency the lockfile doesn't record, and it needs
    # the package's own remotes and version requirements to do so; leave the
    # package to pak as well
    if (!all(needed %in% names(records))) {
      remaining <- c(remaining, package)
      next
    }

    caches[[package]] <- cache

    # the library may have this cache entry already, as a link to it or
    # (without symlinks) as a copy, which shouldn't be made again each time
    # the project is restored
    target <- file.path(library, package)
    current <-
      file.exists(file.path(target, "DESCRIPTION")) &&
      identical(renv_hash_description(target), renv_hash_description(cache))

    if (!current)
      pending <- c(pending, package)

  }

  restored <- list(cached = names(caches), pak = remaining)
  if (empty(pending))
    return(restored)

  # pak asks about the packages it installs; ask about these ones here
  if (prompt || renv_verbose()) {
    preamble <- "The following package(s) will be installed from the cache:"
    renv_pretty_print_records(preamble, records[pending])
    cancel_if(prompt && !proceed())
  }

  linkable <- renv_cache_linkable(project = project, library = library)
  linker <- if (linkable) renv_file_link else renv_file_copy

  # keep provisional installations private, so a failed restore never has
  # to remove a package another session may have replaced in the meantime
  if (config$install.transactional()) {
    staging <- renv_install_staged_library_path()
    defer(renv_pak_discard(staging), scope = parent.frame())
    renv_pak_scope_staging(staging)
    restored$staging <- staging
    restored$pending <- pending
    if (linkable)
      restored$links <- caches[pending]
  }

  for (package in pending)
    renv_install_package_cache(records[[package]], caches[[package]], linker)

  restored

}

# the packages pak installed from an archive renv found for it, in the cellar
# or at the path a record declares (see renv_record_format_remote_pak_cellar()):
# those pak installed from a local path, for a record whose remote isn't one.
# 'result' is the value returned by pak, if any; 'records' has the records
# pak was asked to install
renv_pak_cellar <- function(result, records) {

  packages <- result$package[result$type %in% "local"]
  packages <- intersect(packages, names(records))

  local <- map_lgl(records[packages], function(record) {
    source <- renv_record_source(record, normalize = TRUE)
    source %in% c("local", "url") || !is.null(record[["RemotePkgRef"]])
  })

  packages[!local]

}

# the packages pak installed, as opposed to those it found in the library and
# left alone ('installed'), and the '<package>-deps' entry it reports for a
# package project ('deps'). 'result' is the value returned by pak, if any
renv_pak_installed <- function(result) {
  result$package[!result$type %in% c("installed", "deps")]
}

# is 'package' installed, at a version satisfying the 'requirements' (from
# renv_graph_requirements()) of the package which depends on it?
renv_pak_dependency_usable <- function(package, requirements) {

  path <- renv_package_find(package, lib.loc = renv_libpaths_all())
  if (!nzchar(path))
    return(FALSE)

  version <- renv_description_read(path)[["Version"]]
  renv_graph_compatible(version, requirements[[package]])

}

# move the packages pak has just installed into the cache, as renv does
# for the packages it installs itself. 'result' is the value returned by pak;
# 'records' has the lockfile records pak was asked to install, if any
renv_pak_cache_synchronize <- function(result, records = NULL, project = NULL) {

  if (!renv_cache_config_enabled(project = project))
    return(invisible(NULL))

  library <- renv_libpaths_active()
  linkable <- renv_cache_linkable(project = project, library = library)

  # skip the packages pak found in the library and left alone ('installed'),
  # and the '<package>-deps' entry it reports for a package project ('deps').
  # as with renv's own installer, packages installed from a local directory
  # or archive ('local') aren't cached, as their sources can change without
  # their version changing -- other than those a record asks for from the
  # cellar, which pak would otherwise install again on each restore
  skip <- c("installed", "deps", "local")
  cellar <- renv_pak_cellar(result, records)
  packages <- result$package[!result$type %in% skip | result$package %in% cellar]

  for (package in packages) {

    path <- file.path(library, package)

    # a package goes under the hash in its lockfile record, which is where
    # the next restore looks for it -- but only if pak installed what the
    # record describes, or other projects would get the wrong package
    installed <- renv_snapshot_description(path = path)
    record <- records[[package]]
    if (!renv_pak_matches(record, installed))
      record <- installed

    renv_cache_synchronize(record, linkable = linkable)

  }

  invisible(NULL)

}

renv_pak_restore_clean <- function(lockfile,
                                   libpaths,
                                   library,
                                   project,
                                   packages,
                                   exclude,
                                   prompt)
{
  current <- snapshot(
    project  = project,
    library  = libpaths,
    lockfile = NULL,
    type     = "all"
  )

  diff <- renv_lockfile_diff_packages(current, lockfile)
  removes <- diff[diff == "remove"]
  if (!length(removes))
    return(invisible(NULL))

  # only remove packages from the target library
  removable <- renv_restore_removable(names(removes), libpaths, library)
  removes <- removes[names(removes) %in% removable]

  # don't remove ignored packages
  ignored <- renv_project_ignored_packages(project = project)
  removes <- removes[renv_vector_diff(names(removes), ignored)]

  # restrict to user-requested packages. unlike the main restore() path we
  # don't expand `packages` via renv_graph_init() here, since the install
  # graph's transitive deps come from the lockfile and so won't appear in
  # the remove diff anyway.
  selected <- if (is.null(packages))
    setdiff(names(removes), exclude)
  else
    setdiff(packages, exclude)
  removes <- removes[intersect(names(removes), selected)]

  if (!length(removes))
    return(invisible(NULL))

  # report planned removals and confirm before mutating the library
  if (prompt || renv_verbose()) {
    renv_restore_report_actions(removes, current, lockfile)
    cancel_if(prompt && !proceed())
  }

  enumerate(removes, function(package, action) {
    renv_restore_remove(library, package, current)
  })

  invisible(removes)
}
