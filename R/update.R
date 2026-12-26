
the$update_errors <- new.env(parent = emptyenv())

renv_update_find_repos <- function(records) {

  results <- lapply(records, function(record) {
    catch(renv_update_find_repos_impl(record))
  })

  failed <- map_lgl(results, inherits, "error")
  if (any(failed))
    renv_update_errors_set("repos", results[failed])

  results[!failed]

}

renv_update_find_repos_impl <- function(record) {

  # retrieve latest-available package
  package <- record$Package
  latest <- catch(renv_available_packages_latest(package))
  if (inherits(latest, "error"))
    return(NULL)

  # validate our versions
  if (empty(latest$Version) || empty(record$Version))
    return(NULL)

  # compare the versions; return NULL if the 'latest' version
  # is older
  compare <- renv_version_compare(latest$Version, record$Version)
  if (compare != 1L)
    return(NULL)

  latest

}

# check each record for updates, in parallel if possible; errors are collected,
# to be reported under the given key
renv_update_find_parallel <- function(records, key, callback) {

  names(records) <- map_chr(records, `[[`, "Package")
  results <- renv_parallel_exec(records, function(record) {
    catch(callback(record))
  })

  failed <- map_lgl(results, inherits, "error")
  if (any(failed))
    renv_update_errors_set(key, results[failed])

  results[!failed]

}

renv_update_find_git <- function(records) {

  renv_scope_git_clones()
  results <- renv_update_find_parallel(records, "git", renv_update_find_git_impl)

  # the checks may have run in forked processes, whose clones this process
  # doesn't know about; adopt them, so that installing an update can re-use
  # its clone, and so that the clones are removed along with the others
  map(results, function(result) {
    if (!is.null(result))
      renv_git_clone_adopt(result$record, result$path)
    result$record
  })

}

renv_update_find_git_impl <- function(record) {

  # no sha is found if the ref couldn't be found on the remote; that's expected
  # when the ref is itself a commit, which has no updates, but otherwise means
  # the ref no longer exists (e.g. a deleted branch)
  sha <- record$RemoteSha %||% ""
  ref <- renv_git_ref(record)
  shas <- renv_remotes_resolve_git_sha_ref(record)
  if (empty(shas)) {

    if (renv_git_ref_is_commit(ref, sha))
      return(NULL)

    fmt <- "ref '%s' was not found in git repository '%s'"
    stopf(fmt, ref, record$RemoteUrl)

  }

  # for an annotated tag, remotes records the sha of the tag itself, rather
  # than that of the commit it points at, so accept either
  if (sha %in% shas)
    return(NULL)

  # Keep the Git source, but let the new commit supply its own
  # dependencies, including any it dropped since the last snapshot.
  current <- record[renv_record_names(record)]
  current$RemoteSha <- shas[[1L]]

  # the clone is handed back to the caller, so that it can be re-used to
  # install the update; it's removed here if there's no update to install,
  # or if it couldn't be read, since a forked caller can't do so. a clone
  # made by an earlier check in this process (or by its caller) is shared
  # through the clone cache, which removes it when the operation completes
  clone <- the$git_clones$keys[[renv_git_clone_key(current)]]
  cached <- !is.null(clone) && dir.exists(clone)
  path <- renv_remotes_resolve_git_clone(current)
  result <- catch({
    desc <- renv_description_read(path, subdir = current$RemoteSubdir)
    current$Version <- desc$Version
    current$Package <- desc$Package

    # without a recorded commit, we can't tell whether the installed package
    # is out of date, so only report an update if a newer version is available
    compare <- renv_version_compare(current$Version, record$Version)
    if (nzchar(sha)) compare >= 0L else compare > 0L
  })

  if (inherits(result, "error") || !result) {
    if (!cached)
      unlink(path, recursive = TRUE, force = TRUE)
    if (inherits(result, "error"))
      stop(result)
    return(NULL)
  }

  list(record = current, path = path)

}

renv_update_find_github <- function(records) {
  renv_update_find_parallel(records, "github", renv_update_find_github_impl)
}

renv_update_find_github_impl <- function(record) {

  # construct and parse record entry
  host   <- record$RemoteHost %||% config$github.host()
  user   <- record$RemoteUsername
  repo   <- record$RemoteRepo
  subdir <- record$RemoteSubdir
  ref    <- record$RemoteRef

  # check for changed sha
  sha <- renv_remotes_resolve_github_sha_ref(host, user, repo, ref)
  if (sha == record$RemoteSha)
    return(NULL)

  url <- record$RemoteUrl %||% {
    origin <- fsub("api.github.com", "github.com", renv_retrieve_origin(host))
    parts <- c(origin, user, repo)
    paste(parts, collapse = "/")
  }

  # get updated record
  desc <- renv_remotes_resolve_github_description(url, host, user, repo, subdir, sha)
  current <- list(
    Package        = desc$Package,
    Version        = desc$Version,
    Source         = "GitHub",
    RemoteUsername = user,
    RemoteRepo     = repo,
    RemoteSubdir   = subdir,
    RemoteRef      = ref,
    RemoteSha      = sha,
    RemoteHost     = host
  )

  # check that the version has actually updated
  updated <-
    current$RemoteSha != record$RemoteSha &&
    numeric_version(current$Version) >= numeric_version(record$Version)

  if (updated)
    return(current)

}


renv_update_find_cellar <- function(records) {
  lapply(records, renv_update_find_cellar_impl)
}

renv_update_find_cellar_impl <- function(record) {

  if (empty(record$Version))
    return(NULL)

  # honor the same package type and source preferences as install()
  latest <- renv_graph_description_cellar_find(record$Package)
  if (is.null(latest) || !renv_version_gt(latest$Version, record$Version))
    return(NULL)

  # only the cellar is searched, so that a package kept there is never
  # replaced by a package of the same name from a package repository
  list(Package = record$Package, Version = latest$Version, Source = "Cellar")

}

renv_update_find_remote <- function(records, type) {

  update <- switch(type,
    "gitlab" = renv_remotes_resolve_gitlab,
    "bitbucket" = renv_remotes_resolve_bitbucket,
    stopf("Unsupported type %s", type)
  )

  renv_update_find_parallel(records, type, function(record) {
    renv_update_find_remote_impl(record, update)
  })

}

renv_update_find_remote_impl <- function(record, update) {

  remote <- list(
    host = record$RemoteHost,
    user = record$RemoteUsername,
    repo = record$RemoteRepo,
    subdir = record$RemoteSubdir,
    ref = record$RemoteRef
  )
  current <- update(remote)

  # check that the version has actually updated
  updated <-
    current$RemoteSha != record$RemoteSha &&
    numeric_version(current$Version) >= numeric_version(record$Version)

  if (updated)
    return(current)

}


renv_update_find <- function(records) {

  # group on the normalized source, since the same source can be spelled in
  # different ways; e.g. packages installed by renv from git have Source 'git',
  # whereas those installed by remotes (via 'git2r' or 'xgit') have Source 'Git'
  sources <- map_chr(records, renv_record_source, normalize = TRUE)
  grouped <- split(records, sources)

  # retrieve updates
  results <- enumerate(grouped, function(source, records) {
    case(
      source == "bioconductor" ~ renv_update_find_repos(records),
      source == "repository"   ~ renv_update_find_repos(records),
      source == "cellar"       ~ renv_update_find_cellar(records),
      source == "github"       ~ renv_update_find_github(records),
      source == "git"          ~ renv_update_find_git(records),
      source == "gitlab"       ~ renv_update_find_remote(records, "gitlab"),
      source == "bitbucket"    ~ renv_update_find_remote(records, "bitbucket")
    )
  })

  # remove groupings
  ungrouped <- unlist(results, recursive = FALSE, use.names = FALSE)
  if (empty(ungrouped))
    return(list())

  # keep non-null results
  updates <- Filter(Negate(is.null), ungrouped)
  if (empty(updates))
    return(list())

  names(updates) <- extract_chr(updates, "Package")
  renv_records_sort(updates)

}



#' Update packages
#'
#' @description
#' Update packages which are currently out-of-date. Currently supports CRAN,
#' Bioconductor, other CRAN-like repositories, the package cellar, GitHub,
#' GitLab, Git, and BitBucket.
#'
#' Updates will only be checked from the same source -- for example,
#' if a package was installed from GitHub, but a newer version is
#' available on CRAN, that updated version will not be seen.
#'
#' In a project shared between platforms, a newly-released version of a
#' package may be available as a binary on one platform before another. Use
#' the `update.filter` project setting (see [settings]) to only update a
#' package once binaries of its new version are available for each of those
#' platforms.
#'
#' If an update needs a newer version of an installed package, and renv keeps
#' the installed version because it has no newer one to install, `update()`
#' stops before installing anything.
#' `update(check = TRUE)` still lists such an update. To install the other
#' updates, use `exclude` to leave out that update and any update that needs
#' it.
#'
#' @inherit renv-params
#'
#' @param packages A character vector of \R packages to update. When `NULL`
#'   (the default), all packages (apart from any listed in the `ignored.packages`
#'   project setting) will be updated.
#'
#' @param check Boolean; check for package updates without actually
#'   installing available updates? This is useful when you'd like to determine
#'   what updates are available, without actually installing those updates.
#'
#' @param exclude A set of packages to explicitly exclude from updating.
#'   Use `renv::update(exclude = <...>)` to update all packages except for
#'   a specific set of excluded packages.
#'
#' @param lock Boolean; update the `renv.lock` lockfile after the successful
#'   installation of the requested packages?
#'
#' @param all Boolean; should `renv` check all library paths for out-of-date
#'   packages? When `FALSE` (the default), only the project library will be
#'   checked for out-of-date packages.
#'
#' @return A named list of package records which were installed by renv.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' # update the 'dplyr' package
#' renv::update("dplyr")
#'
#' }
update <- function(packages = NULL,
                   ...,
                   exclude = NULL,
                   library = NULL,
                   type    = NULL,
                   rebuild = FALSE,
                   check   = FALSE,
                   prompt  = interactive(),
                   lock    = FALSE,
                   all     = FALSE,
                   project = NULL)
{
  renv_consent_check()
  renv_scope_error_handler()
  renv_dots_check(...)
  renv_install_preamble(type = type)

  project <- renv_project_resolve(project)
  renv_project_lock(project = project)
  renv_scope_verbose_if(prompt)

  # resolve library path
  library <- renv_libpaths_resolve(library)
  renv_scope_libpaths(library)

  # check for explicitly-provided type -- we handle this specially for PPM
  if (!is.null(type)) {
    renv_scope_binding(the, "install_pkg_type", type)
    renv_scope_options(pkgType = type)
  }

  # resolve exclusions
  exclude <- c(exclude, settings$ignored.packages(project = project))

  # if users have requested the use of pak, delegate there. checking for
  # updates installs nothing, so that is left to the code below
  pak <- config$pak.enabled() && !recursing()
  if (pak && !check) {

    renv_pak_init(project = project)
    result <- renv_pak_install(
      packages = packages,
      exclude  = exclude,
      update   = TRUE,
      library  = library,
      rebuild  = rebuild,
      type     = type,
      prompt   = prompt,
      project  = project
    )

    if (lock) {
      renv_update_lock(
        packages = renv_pak_installed(result),
        libpaths = library,
        exclude  = exclude,
        project  = project
      )
    }

    return(invisible(result))

  }

  # Use the same repositories for checking updates and installing them.
  repos <- config$repos.override()
  if (length(repos))
    renv_scope_options(repos = repos)

  # get package records
  renv_scope_binding(the, "snapshot_hash", FALSE)
  libpaths <- if (all) library else library[[1L]]
  records <- renv_snapshot_libpaths(libpaths = libpaths, project = project)
  packages <- packages %||% names(records)

  # apply exclusions
  packages <- setdiff(packages, exclude)

  # check if the user has requested update for packages not installed
  missing <- renv_vector_diff(packages, names(records))
  if (!empty(missing)) {

    if (prompt || renv_verbose()) {
      bulletin(
        "The following package(s) are not currently installed:",
        missing,
        "The latest available versions of these packages will be installed instead."
      )
    }

    cancel_if(prompt && !proceed())

  }

  # select records
  selected <- c(
    records[renv_vector_intersect(packages, names(records))],
    named(lapply(missing, renv_available_packages_latest), missing)
  )

  # check for usage of cran, bioc
  repo <- FALSE
  bioc <- FALSE

  for (record in selected) {

    source <- renv_record_source(record, normalize = TRUE)

    if (source %in% c("repository")) {
      repo <- TRUE
      next
    }

    if (source %in% c("bioconductor")) {
      repo <- bioc <- TRUE
      next
    }

  }

  # activate bioc repositories if needed
  if (bioc)
    renv_scope_bioconductor(project = project)

  # ensure database of available packages is current, including those
  # for the other platforms whose binaries this project waits for
  binaries <- NULL
  if (repo) {

    for (type in renv_package_pkgtypes())
      available_packages(type = type)

    # the updates that pak installs aren't held back, so checking for them
    # holds nothing back either
    if (!pak)
      binaries <- renv_update_binaries_types(project)

  }

  printf("- Checking for updated packages ... ")

  # remove records that appear to be from an R package repository,
  # but are not actually available in the current repositories
  selected <- filter(selected, function(record) {

    source <- renv_record_source(record, normalize = TRUE)
    if (!source %in% c("bioconductor", "cran", "repository"))
      return(TRUE)

    # check for available package
    package <- record$Package
    entry <- catch(renv_available_packages_latest(package))
    !inherits(entry, "error")

  })

  # share clones of git remotes between the update checks and the install
  renv_scope_git_clones()

  updates <- renv_update_find(selected)
  writef("Done!")

  renv_update_errors_emit()

  # hold back the updates whose binaries are not yet available for each
  # of the platforms this project waits for
  held <- renv_update_binaries_held(updates, binaries)
  renv_update_binaries_report(held, selected, updates)
  updates <- updates[setdiff(names(updates), names(held))]

  if (empty(updates)) {
    fmt <- if (empty(held))
      "- All packages appear to be up-to-date."
    else
      "- No other updates are available."
    writef(fmt)
    return(invisible(TRUE))
  }

  # perform a diff (for reporting to user)
  old <- selected[names(updates)]
  new <- updates
  diff <- renv_lockfile_diff_packages(old, new)

  # if we're only checking for updates, just report and exit
  if (check) {

    fmt <- case(
      length(diff) == 1 ~ "- %i package has updates available.",
      length(diff) != 1 ~ "- %i packages have updates available."
    )

    preamble <- sprintf(fmt, length(diff))
    renv_updates_report(preamble, diff, old, new)
    return(invisible(renv_updates_create(diff, old, new)))

  }

  if (prompt || renv_verbose()) {
    renv_restore_report_actions(diff, old, new)
    cancel_if(prompt && !proceed())
  }

  # A dependency discovered during resolution may require an update we
  # didn't see above. Check the version actually selected, including for
  # repository dependencies of updates from other sources (#2658).
  validate <- function(descriptions, requirements) {
    renv_update_binaries_validate(
      descriptions = descriptions,
      requirements = requirements,
      installed    = records,
      checked      = binaries,
      project      = project
    )
  }

  # the packages left out stay out of the install too, such as BiocVersion,
  # which comes with an update that Bioconductor built
  records <- renv_install_packages(
    packages = updates,
    libpaths = library,
    project  = project,
    rebuild  = rebuild,
    prompt   = FALSE,
    lock     = FALSE,
    exclude  = exclude,
    validate = validate
  )

  if (lock) {
    renv_update_lock(
      packages = names(records),
      libpaths = library,
      exclude  = exclude,
      project  = project
    )
  }

  invisible(records)

}

renv_update_lock <- function(packages, libpaths, exclude, project) {

  if (empty(packages))
    return(invisible(NULL))

  # avoid next automatic snapshot even if no recorded packages changed
  renv_snapshot_auto_suppress_next()

  # only lock updated packages that are project dependencies (according to the
  # project's snapshot settings) or already recorded in the lockfile (#1876)
  lockpath <- renv_lockfile_path(project)
  existing <- if (file.exists(lockpath))
    names(renv_lockfile_records(renv_lockfile_read(lockpath)))

  deps <- renv_snapshot_dependencies(
    project = project,
    dev     = settings$snapshot.dev(project = project)
  )

  if (!"pak" %in% deps)
    deps <- union(deps, renv_pak_dependency(libpaths, NULL, project))

  deps <- names(renv_package_dependencies(
    packages = deps,
    libpaths = libpaths,
    project  = project
  ))

  recorded <- union(deps, existing)
  packages <- intersect(packages, recorded)

  renv_install_lock(
    packages = packages,
    libpaths = libpaths,
    exclude  = exclude,
    project  = project
  )

}

# Resolution can activate repositories, such as Bioconductor's for a Git
# update that declares biocViews, so the binaries to wait for are only
# known now (#2687). That goes for the updates found above as well: they
# were checked against the types known then ('checked'), and a repository
# activated since can have binaries of them (#2697).
# The types known then are kept: a type kept because its repository was
# unreachable isn't seen as unreachable again, as the failed index query
# is memoized for the rest of this call.
renv_update_binaries_validate <- function(descriptions,
                                          requirements,
                                          installed,
                                          checked,
                                          project)
{
  found <- renv_update_binaries_types(project)
  always <- union(checked$always, found$always)
  built <- setdiff(union(checked$built, found$built), always)
  types <- list(always = always, built = built)

  if (empty(unlist(types)))
    return(descriptions)

  for (package in names(descriptions)) {
    desc <- descriptions[[package]]
    reqs <- requirements[[package]]
    descriptions[[package]] <- renv_update_binaries_check(desc, reqs, installed, types)
  }

  descriptions

}

renv_update_binaries_check <- function(desc, reqs, installed, types) {

  source <- renv_record_source(desc, normalize = TRUE)
  if (!source %in% c("repository", "bioconductor"))
    return(desc)

  # A named repository request may have no version. Keep the selected
  # version on sequential retrieval, even when no binary check is needed.
  record <- attr(desc, "record", exact = TRUE)
  if (!is.null(record) && is.null(record$Version))
    attr(desc, "record")$Version <- desc$Version

  # New dependencies have no installed version to keep. A package that
  # disappeared since we checked for updates is a different matter.
  package <- desc$Package
  path <- renv_package_find(package, lib.loc = renv_libpaths_all())
  if (!nzchar(path)) {
    if (!is.null(installed[[package]]))
      stopf("package '%s' is no longer installed", package)
    return(desc)
  }

  version <- renv_description_read(path)$Version
  if (!renv_version_gt(desc$Version, version))
    return(desc)

  # When repositories tie on version, use the planned download's
  # repository for both the binary check and any sequential retry.
  urls <- renv_graph_urls(named(list(desc), package))
  repo <- urls[[package]]$repourl
  if (!is.null(repo))
    attr(desc, "record")$Repository <- repo

  missing <- renv_update_binaries_missing(desc, types)
  if (empty(missing))
    return(desc)

  # Report the requirement that made the installed version unsuitable.
  fmt <- "'update.filter' is holding back '%s %s' (waiting for %s)"
  reason <- sprintf(fmt, package, desc$Version, paste(missing, collapse = ", "))
  reqs <- renv_graph_requirements_active(reqs, desc)
  unsatisfied <- which(renv_graph_unsatisfied(version, reqs))
  if (length(unsatisfied)) {
    i <- unsatisfied[[1L]]
    required <- paste(package, reqs$Require[[i]], reqs$Version[[i]])
    stopf("'%s' requires '%s', but %s", reqs$RequiredBy[[i]], required, reason)
  }

  stop(reason)

}

# find the updates to hold back until binaries of each of the given types
# (from the 'update.filter' project setting) are available. returns what
# each such update is waiting for
renv_update_binaries_held <- function(updates, types) {

  if (empty(unlist(types)) || empty(updates))
    return(list())

  # installing an update also updates the packages it requires, when the
  # installed ones are too old for it. so the updates of every installed
  # package are looked at, whether or not they were asked for: in each
  # library path, and including those the project ignores, as installation
  # does (#2699)
  installed <- renv_snapshot_libpaths(libpaths = renv_libpaths_all())
  others <- installed[setdiff(names(installed), names(updates))]
  others <- lapply(others, renv_update_binaries_candidate)
  candidates <- c(updates, Filter(Negate(is.null), others))

  # only package repositories say which binaries they have
  sources <- map_chr(candidates, renv_record_source, normalize = TRUE)
  repository <- candidates[sources %in% c("repository", "bioconductor")]
  held <- lapply(repository, renv_update_binaries_missing, types = types)
  held <- held[lengths(held) > 0L]
  if (empty(held))
    return(list())

  # an update that requires a held-back update has to wait with it, whatever
  # its source; this can cascade
  requirements <- lapply(candidates, renv_update_binaries_requirements)
  repeat {

    rest <- requirements[setdiff(names(candidates), names(held))]
    blocked <- lapply(rest, renv_update_binaries_blocked, old = installed, held = names(held))
    blocked <- blocked[lengths(blocked) > 0L]
    if (empty(blocked))
      break

    held <- c(held, blocked)

  }

  held[intersect(names(updates), names(held))]

}

# the update the repositories have for an installed package, if any
renv_update_binaries_candidate <- function(record) {

  source <- renv_record_source(record, normalize = TRUE)
  if (!source %in% c("repository", "bioconductor"))
    return(NULL)

  latest <- catch(renv_update_find_repos_impl(record))
  if (inherits(latest, "error"))
    return(NULL)

  latest

}

# the index entry for the sources of this version of a package, which says
# what the version requires. empty when the repositories don't have it
renv_update_binaries_entry <- function(record) {

  entry <- catch(
    renv_available_packages_entry(
      package = record$Package,
      type    = "source",
      filter  = record$Version,
      prefer  = attr(record, "record", exact = TRUE)[["Repository"]],
      quiet   = TRUE
    )
  )

  if (inherits(entry, "error"))
    return(list())

  entry

}

# the binary types, of those given, that this update is not available as.
# 'types' is as returned by renv_update_binaries_types()
renv_update_binaries_missing <- function(record, types) {

  # without the sources of this version, assume a binary is needed
  # everywhere, which errs towards holding the update back
  entry <- renv_update_binaries_entry(record)

  # a package without compiled code can be installed from source anywhere
  if (identical(entry[["NeedsCompilation"]], "no"))
    return(character())

  # a repository only has binaries of its own packages: Bioconductor's have
  # none of the packages in a project's other repositories. so when no
  # repository has a binary of any version of this package, the repository
  # it comes from doesn't build that type, and no binary is coming
  # https://github.com/rstudio/renv/issues/2697
  built <- filter(types$built, renv_update_binaries_built, package = record$Package)
  types <- c(types$always, built)

  # no binary is coming for an operating system the package doesn't support
  ostype <- entry[["OS_type"]] %||% record[["OS_type"]] %||% NA_character_
  if (!is.na(ostype)) {
    windows <- map_lgl(types, renv_pkgtype_windows)
    types <- types[windows == identical(ostype, "windows")]
  }

  available <- map_lgl(
    types,
    renv_update_binaries_available,
    package = record$Package,
    version = record$Version
  )

  types[!available]

}

# the strong requirements of an update: as the index of its repository lists
# them, or for an update from another source, such as a Git repository, as
# the DESCRIPTION of its new version declares them
renv_update_binaries_requirements <- function(record) {

  source <- renv_record_source(record, normalize = TRUE)
  desc <- if (source %in% c("repository", "bioconductor"))
    renv_update_binaries_entry(record)
  else
    catch(renv_graph_description(record))

  if (inherits(desc, "error"))
    return(NULL)

  fields <- unlist(desc[c("Depends", "Imports", "LinkingTo")])
  field <- paste(fields[!is.na(fields)], collapse = ", ")
  renv_description_parse_field(field)

}

# the requirements of an update, on packages whose updates are held back,
# that the installed versions of those packages don't satisfy
renv_update_binaries_blocked <- function(requirements, old, held) {

  if (is.null(requirements))
    return(character())

  reasons <- character()
  for (i in which(requirements$Package %in% held)) {

    package <- requirements$Package[[i]]
    op <- requirements$Require[[i]]
    required <- requirements$Version[[i]]
    if (renv_version_satisfies(old[[package]]$Version, op, required))
      next

    reason <- sprintf("requires %s (%s %s)", package, op, required)
    reasons <- c(reasons, reason)

  }

  reasons

}

# the binary types named by the 'update.filter' project setting: the types
# that every update waits for ('always'), and those that an update only
# waits for when a repository has binaries of its package ('built'); see
# renv_update_binaries_missing()
renv_update_binaries_types <- function(project) {

  types <- settings$update.filter(project = project)

  explicit <- setdiff(types, "binary")
  for (type in explicit)
    renv_update_binaries_index(type, quiet = FALSE)

  if (!"binary" %in% types)
    return(list(always = explicit, built = character()))

  # "binary" stands for the types CRAN builds for this version of R. those
  # are only a guess for other repositories, and CRAN itself has no macOS
  # binaries for R-devel, so a type that no repository has is not waited for
  guessed <- setdiff(renv_pkgtype_cran(), explicit)
  exists <- map_lgl(guessed, renv_update_binaries_exists)

  # a repository that could not be reached may have any binary, so every
  # update waits for the types its index would list
  list(
    always = c(explicit, guessed[is.na(exists)]),
    built  = guessed[exists %in% TRUE]
  )

}

# does any repository have binaries of this type? NA when a repository
# could not be reached, as it may have them
renv_update_binaries_exists <- function(type) {

  unreachable <- FALSE
  dbs <- withCallingHandlers(
    renv_update_binaries_index(type),
    renv.index.skip = function(cnd) {
      errors <- unlist(cnd$data, recursive = FALSE)
      unreachable <<- any(map_lgl(errors, renv_download_error_unreachable))
    }
  )

  if (unreachable)
    return(NA)

  any(map_int(dbs, NROW) > 0L)

}

# the packages of a binary type in the repositories. the indexes for other
# platforms are not found beneath the URL of a Posit Package Manager
# repository of Linux binaries, only beneath its platform-neutral form
renv_update_binaries_index <- function(type, quiet = TRUE) {

  repos <- renv_repos_normalize()
  repos[] <- renv_ppm_normalize(repos)

  # a repository need not have binaries for every platform, so one without
  # an index for this type is not a failure worth reporting
  renv_scope_caution(FALSE)
  available_packages(type = type, repos = repos, quiet = quiet)

}

# does any repository have a binary of this type, of any version of 'package'?
renv_update_binaries_built <- function(type, package) {

  dbs <- renv_update_binaries_index(type)
  for (db in dbs) {
    if (package %in% db$Package)
      return(TRUE)
  }

  FALSE

}

renv_update_binaries_available <- function(type, package, version) {

  dbs <- renv_update_binaries_index(type)
  for (db in dbs) {
    if (version %in% db$Version[db$Package == package])
      return(TRUE)
  }

  FALSE

}

renv_update_binaries_report <- function(held, old, new) {

  if (empty(held))
    return(invisible())

  values <- enum_chr(held, function(package, reasons) {
    fmt <- "%s [%s -> %s]: %s"
    lhs <- old[[package]]$Version
    rhs <- new[[package]]$Version
    sprintf(fmt, package, lhs, rhs, paste(reasons, collapse = ", "))
  })

  code <- renv_update_binaries_install(old[names(held)], new[names(held)])

  bulletin(
    "The following package(s) have updates that are waiting for binaries:",
    values,
    c(
      "These updates are held back by the 'update.filter' project setting.",
      sprintf("Use `%s` to install them anyway.", code)
    )
  )

}

# the call that installs these updates. install() without packages only
# installs what the project is missing, and a package named without a version
# need not get the version reported here, so both are given. the records of
# the updates don't say which came from Bioconductor, where install() only
# looks when told to; the records of the installed packages do. an update
# from a Git repository is named by its remote, at the new commit
renv_update_binaries_install <- function(old, new) {

  remotes <- map_chr(names(new), function(package) {
    source <- renv_record_source(old[[package]], normalize = TRUE)
    if (source %in% c("git", "github", "gitlab", "bitbucket"))
      return(renv_update_binaries_remote(old[[package]], new[[package]]$RemoteSha))
    prefix <- if (source == "bioconductor") "bioc::" else ""
    paste0(prefix, package, "@", new[[package]]$Version)
  })

  sprintf("renv::install(%s)", stringify(unname(remotes)))

}

# the remote that installs the given commit of a package from the Git
# repository it was installed from. the installed record is used, as the
# record of a GitHub update has no 'RemoteType' to say which host it is on
renv_update_binaries_remote <- function(record, sha) {

  # a recorded pkgref needn't name a commit
  record$RemotePkgRef <- NULL
  record$RemoteSha <- sha

  renv_record_format_remote(record)

}

renv_update_errors_set <- function(key, errors) {
  assign(key, errors, envir = the$update_errors)
}

renv_update_errors_clear <- function() {
  rm(
    list = ls(envir = the$update_errors, all.names = TRUE),
    envir = the$update_errors
  )
}

renv_update_errors_emit <- function() {

  # clear errors when we're done
  defer(renv_update_errors_clear())

  # if we have any errors, start by emitting a single newline
  all <- ls(envir = the$update_errors, all.names = TRUE)
  if (!empty(all))
    writef()

  # then emit errors for each class
  renv_update_errors_emit_repos()
  renv_update_errors_emit_remote("github", "GitHub")
  renv_update_errors_emit_remote("git", "Git")
  renv_update_errors_emit_remote("gitlab", "GitLab")
  renv_update_errors_emit_remote("bitbucket", "BitBucket")

}

renv_update_errors_emit_impl <- function(key, preamble, postamble) {

  errors <- the$update_errors[[key]]
  if (empty(errors))
    return()

  messages <- enumerate(errors, function(package, error) {
    errmsg <- paste(conditionMessage(error), collapse = "; ")
    sprintf("%s: %s", format(package), errmsg)
  })

  bulletin(
    preamble = preamble,
    values = messages,
    postamble = postamble
  )

}

renv_update_errors_emit_repos <- function() {

  renv_update_errors_emit_impl(
    key       = "repos",
    preamble  = "One or more errors occurred while finding updates for the following packages:",
    postamble = "Ensure that these packages are available from your active package repositories."
  )

}

renv_update_errors_emit_remote <- function(key, label) {

  renv_update_errors_emit_impl(
    key       = key,
    preamble  = sprintf("One or more errors occurred while finding updates for the following %s packages:", label),
    postamble = sprintf("Ensure that these packages were installed from an accessible %s remote.", label)
  )

}

