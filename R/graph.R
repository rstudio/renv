
renv_graph_init <- function(remotes,
                            records = list(),
                            project = NULL,
                            excluded = NULL,
                            reuse = FALSE,
                            biocmanager = FALSE,
                            scope = parent.frame())
{

  # set up the repository environment (repos, PPM transform, user agent) before
  # resolving descriptions; otherwise resolution queries the un-transformed
  # repositories and may pin packages to a binary PPM URL even when the user
  # requested type = "source" (#2303)
  renv_graph_scope_setup(scope = scope)
  resolution <- env(scope = scope, downloads = new.env(parent = emptyenv()))
  renv_scope_binding(the, "graph_resolution", resolution)

  # a selected remote may bring R-Forge into use after other packages
  # were described. resolve once more with it available from the start,
  # discarding earlier version choices and their Remotes together
  # https://github.com/rstudio/renv/issues/2769
  repos <- getOption("repos")
  resolve <- function() {
    renv_graph_init_impl(
      remotes,
      records,
      project,
      excluded,
      reuse,
      biocmanager,
      scope
    )
  }

  withRestarts(resolve(), renv_graph_rforge = function() {
    repos[["R-Forge"]] <- getOption("repos")[["R-Forge"]]
    renv_scope_options(repos = repos, scope = scope)
    resolve()
  })

}

renv_graph_init_impl <- function(remotes,
                                 records,
                                 project,
                                 excluded,
                                 reuse,
                                 biocmanager,
                                 scope)
{

  # create an environment to track resolved descriptions (avoids cycles/dupes)
  project <- project %||% renv_project_resolve()
  envir <- new.env(parent = emptyenv())

  # Remotes supply sources for dependencies, but don't select packages for
  # installation. Keep these records separate from the resolved graph.
  sources <- new.env(parent = emptyenv())

  # when the user passes dependencies = TRUE/FALSE, install() sets
  # the$install_dependency_fields; apply extended fields (e.g. Suggests)
  # only to the top-level remotes, not to transitive dependencies.
  # when NULL, read from project settings so that e.g. Suggests is
  # respected when configured in settings$package.dependency.fields
  fields <- the$install_dependency_fields %||% {
    renv_dependencies_fields(project = project)
  }

  # pre-seed with project-level Remotes; these act as fallback records
  # so that packages specified via the project DESCRIPTION Remotes field
  # are resolved from the correct source (e.g. GitHub) even when the
  # caller doesn't explicitly include them in 'records'. this includes
  # Remotes for packages that are only indirect dependencies
  pinned <- exact <- character()
  if (!is.null(project) && config$install.remotes()) {
    projrecords <- renv_project_remotes(project)
    projremotes <- attr(projrecords, "remotes")
    pinned <- names(projremotes) %||% character()
    exact <- attr(projrecords, "exact") %||% character()
    indirect <- setdiff(names(projremotes), names(projrecords))
    projrecords <- c(projrecords, projremotes[indirect])
    for (name in names(projrecords))
      if (is.null(records[[name]]))
        records[[name]] <- projrecords[[name]]
  }

  # a dependency's Remotes shouldn't replace a pinned package, nor one with
  # an exact version requirement in the project
  fixed <- union(pinned, exact)

  # install() can discover roots from project code. Only explicitly
  # requested packages must be installed even if already present.
  state <- renv_restore_state()

  # a package requested by name alone, which none of the active repositories
  # list, may be one that only Bioconductor has. if so, the lookup of that
  # package uses Bioconductor for the rest of the caller's install
  # https://github.com/rstudio/renv/issues/2771
  bioproject <- renv_restore_state(key = "project") %||% project
  usage <- env(
    project = bioproject,
    scope   = scope,
    active  = any(grepl("^BioC", names(getOption("repos")))),
    used    = FALSE,
    failed  = FALSE
  )
  renv_scope_binding(the, "graph_bioconductor", usage)

  # phase 1: resolve top-level remotes with extended dependency fields;
  # BFS ensures explicit user requests take priority over implicit lookups
  queue <- list()
  for (remote in remotes) {
    deps <- renv_graph_resolve(
      remote   = remote,
      envir    = envir,
      sources  = sources,
      records  = records,
      fields   = fields,
      reuse    = reuse && !is.null(state) && !remote %in% state$packages,
      pinned   = fixed,
      excluded = excluded
    )
    queue <- c(queue, as.list(deps))
  }

  # if any resolved description indicates Bioconductor is needed (via Source
  # or Bioconductor provenance), activate Bioconductor repos for the rest of
  # resolution -- unless Bioconductor is disabled for this project
  resolved <- as.list(envir)
  roots <- names(resolved)
  bioc <- renv_bioconductor_enabled(project = bioproject) && any(map_lgl(resolved, function(desc) {
    source <- renv_record_source(desc, normalize = TRUE)
    identical(source, "bioconductor") || renv_description_bioconductor(desc)
  }))

  if (bioc) {
    renv_scope_bioconductor(project = bioproject, scope = scope)
    usage$used <- TRUE
  }

  # an upgrade in phase 3 brings in the dependencies and the version
  # requirements of the new version, so phases 2 and 3 are repeated until
  # nothing more is upgraded. each package is upgraded at most once
  upgraded <- character()

  repeat {

    # phase 2: resolve transitive dependencies with default fields
    idx <- 1L
    while (idx <= length(queue)) {
      remote <- queue[[idx]]
      idx <- idx + 1L
      deps <- renv_graph_resolve(
        remote   = remote,
        envir    = envir,
        sources  = sources,
        records  = records,
        pinned   = fixed,
        reuse    = reuse,
        excluded = excluded
      )
      queue <- c(queue, as.list(deps))
    }

    # Bioconductor is in use, so install BiocManager and BiocVersion too, as
    # install() does for a 'bioc::' request, unless left out or ignored by the
    # project. restore() installs only what the lockfile records, and so
    # doesn't ask for them
    ignored <- renv_project_ignored_packages(project = bioproject)
    companions <- setdiff(c("BiocManager", "BiocVersion"), c(excluded, ignored))
    if (biocmanager && usage$used && !all(companions %in% roots)) {
      roots <- union(roots, companions)
      queue <- as.list(setdiff(companions, ls(envir, all.names = TRUE)))
      next
    }

    # An upgrade can drop dependencies. Only those still reachable from
    # the original requests contribute requirements or get installed. Keep
    # the others in 'envir' in case a later upgrade needs them again.
    descriptions <- as.list(envir)
    if (reuse && length(upgraded)) {
      direct <- lapply(descriptions[roots], renv_graph_deps, fields, excluded)
      deps <- renv_graph_deps_expand(unique(unlist(direct)), descriptions)
      descriptions <- keep(descriptions, c(roots, deps))
    }

    # phase 3: check version requirements; if a resolved package
    # doesn't satisfy constraints from other packages in the graph,
    # try to upgrade it to the latest available version
    requirements <- renv_graph_requirements(descriptions, project = project)

    queue <- list()
    count <- length(upgraded)

    for (package in intersect(ls(envir = requirements), names(descriptions))) {

      # read the description from the graph, as resolving a package upgraded
      # earlier in this pass can replace other packages through its Remotes
      desc <- envir[[package]]
      version <- desc$Version
      if (is.null(version))
        next

      # the project's own constraints shouldn't override a version pinned by
      # the caller -- a lockfile record during restore(), an explicit
      # 'pkg@version' request, or a Remotes entry; those are only reported
      # below. record the decision on the description so that later checks
      # (e.g. renv_graph_needs_update()) apply the same filter.
      #
      # a package upgraded here wasn't pinned by where it came from, and
      # isn't by where its new version comes from either, e.g. the cellar
      ispinned <- if (package %in% upgraded)
        renv_graph_pinned_record(package, records, pinned)
      else
        renv_graph_pinned(package, records, desc, pinned)

      if (ispinned) {
        attr(desc, "pinned") <- TRUE
        descriptions[[package]] <- desc
        assign(package, desc, envir = envir)
      }

      reqs <- renv_graph_requirements_active(requirements[[package]], desc)
      if (renv_graph_compatible(version, reqs))
        next

      if (package %in% upgraded)
        next

      # only a repository package can be upgraded by swapping in the latest
      # repository version; for other sources, the unsatisfied requirement is
      # reported below instead
      source <- renv_record_source(desc, normalize = TRUE)
      if (!source %in% c("repository", "bioconductor"))
        next

      # a strict record is upgraded within the repository it names. the latest
      # version there may be older than the one recorded, and is then only
      # worth taking if it satisfies the requirements
      latest <- catch(renv_restore_strict_latest(package, desc, reqs))
      if (inherits(latest, "error"))
        next

      newer <- renv_version_gt(latest$Version, version)
      if (!newer && !renv_graph_compatible(latest$Version, reqs))
        next

      # the package now comes from the repositories at the latest version, so
      # resolve it again from that record: the dependencies of that version
      # can differ from those of the version it replaces, and a fallback
      # retrieval must use that record rather than the caller's
      # https://github.com/rstudio/renv/issues/2520
      rm(list = package, envir = envir)
      deps <- renv_graph_resolve(
        remote   = latest,
        envir    = envir,
        sources  = sources,
        records  = records,
        fields   = attr(desc, "dependency_fields", exact = TRUE),
        pinned   = fixed,
        excluded = excluded
      )

      queue <- c(queue, as.list(deps))
      upgraded <- c(upgraded, package)

    }

    if (length(upgraded) == count)
      break

  }

  # warn only about fallback descriptions still in use after retries
  for (desc in descriptions) {
    message <- attr(desc, "resolution_warning", exact = TRUE)
    if (!is.null(message))
      warning(message, call. = FALSE)
  }

  # warn about any remaining unsatisfied version requirements
  renv_graph_requirements_check(descriptions, requirements)

  descriptions

}

renv_graph_resolve <- function(remote,
                               envir,
                               sources,
                               records = NULL,
                               fields = NULL,
                               override = FALSE,
                               reuse = FALSE,
                               pinned = character(),
                               excluded = NULL)
{
  # a package's Remotes shouldn't replace a record pinned by the caller, e.g.
  # a lockfile record during restore(), a project-level Remotes entry, or an
  # exact version requirement in the project. check the spec before resolving
  # it, since resolution can mean an API call or a clone
  # https://github.com/rstudio/renv/issues/2395
  if (override) {
    package <- renv_graph_remote_package(remote, records)
    if (!is.null(package) && renv_graph_pinned_record(package, records, pinned))
      return(character())
  }

  # use a dependency's Remotes when this package is actually requested,
  # unless the caller has pinned it to another record
  record <- if (is.character(remote)) {
    record <- records[[remote]]
    if (!renv_graph_pinned_record(remote, records, pinned))
      record <- sources[[remote]] %||% record
    record
  }
  record <- record %||% renv_remotes_resolve(remote)

  # resolve lazy records (functions that produce the actual record)
  if (is.function(record))
    record <- record()

  # pak from r-lib is installed from the repository for this platform
  record <- renv_pak_record_repository(record)

  # skip base packages (utils, methods, etc.) -- they can't be installed
  package <- record$Package
  if (package %in% renv_packages_base())
    return(character())

  # the spec might not name the package (e.g. a repository named differently
  # from the package it contains), so check the resolved record as well
  if (override && renv_graph_pinned_record(package, records, pinned))
    return(character())

  # skip packages built for a different operating system, e.g. a Windows-only
  # package recorded in a lockfile being restored on Linux (#2380)
  if (renv_record_ostype_incompatible(record))
    return(character())

  if (override) {

    # Record the source without traversing its dependencies. In particular,
    # an unused Suggests remote must not enter the graph (#2415). Retain the
    # first source, as we do for already-resolved non-repository packages.
    if (!is.null(sources[[package]]))
      return(character())
    sources[[package]] <- record

    # A later Remotes entry can still replace a repository package already
    # selected by another root. Preserve that package's dependency fields
    # so explicitly requested Suggests are also read from its replacement.
    if (!exists(package, envir = envir, inherits = FALSE))
      return(character())
    fields <- attr(envir[[package]], "dependency_fields", exact = TRUE)

  }

  # skip if already resolved; because we use BFS, top-level remotes
  # are always resolved before transitive dependencies, so the first
  # resolution for a given package name wins.
  #
  # when override is TRUE (called from Remotes processing), allow
  # replacing default repository records with the Remotes-specified
  # source -- e.g. a GitHub remote should win over a CRAN record
  if (exists(package, envir = envir, inherits = FALSE)) {

    if (!override)
      return(character())

    existing <- get(package, envir = envir, inherits = FALSE)
    if (is.null(existing))
      return(character())

    source <- renv_record_source(existing, normalize = TRUE)
    if (!identical(source, "repository"))
      return(character())

  }

  # reserve the slot to prevent re-processing via dependency cycles
  assign(package, NULL, envir = envir)

  # For an unpinned dependency, start with the copy we would keep. If
  # another package needs a newer version, phase 3 will resolve it again
  # from the repositories, with that version's own dependencies (#2658).
  reuse <-
    reuse &&
    is.null(sources[[package]]) &&
    !renv_graph_pinned_record(package, records, pinned) &&
    renv_record_source(record, normalize = TRUE) %in% c("repository", "bioconductor")

  desc <- if (reuse) renv_graph_description_library(record)

  if (is.null(desc))
    desc <- catch(renv_graph_description(record, cache = TRUE))

  if (inherits(desc, "error")) {

    # say so when the catalog of Bioconductor's packages says it doesn't have
    # the package either, as for a typo
    # https://github.com/rstudio/renv/issues/2771
    message <- conditionMessage(desc)
    release <- renv_graph_bioconductor_lacks(record)
    if (!is.null(release))
      message <- sprintf("%s; Bioconductor %s doesn't have it either", message, release)

    desc <- structure(list(),
      resolution_failed = TRUE,
      resolution_error = message
    )

  }

  # merge record fields (Source, Remote* fields) into description
  for (field in names(record))
    if (is.null(desc[[field]]))
      desc[[field]] <- record[[field]]

  # supplement with the installed package's DESCRIPTION for non-standard
  # dependency fields (e.g. Config/Needs/protein); PACKAGES metadata and
  # archived DESCRIPTIONs only carry the standard fields, and those are
  # already authoritative from the resolution above -- so only the extra
  # fields need supplementing, never Depends / Imports / LinkingTo.
  #
  # only read a package that is actually installed: passing an explicit
  # lib.loc disables renv_package_find()'s loaded-namespace fallback (so a
  # load_all() checkout or other non-installed source can't leak its fields),
  # and avoids renv_description_read() resolving an empty path to the working
  # directory and reading the project's own DESCRIPTION into this record.
  extra <- setdiff(fields, c("Depends", "Imports", "LinkingTo", "Suggests", "Enhances"))
  if (length(extra)) {
    pkgpath <- renv_package_find(package, lib.loc = renv_libpaths_all())
    if (nzchar(pkgpath)) {
      installed <- catch(renv_description_read(pkgpath))
      if (!inherits(installed, "error")) {
        for (field in extra)
          if (is.null(desc[[field]]) && !is.null(installed[[field]]))
            desc[[field]] <- installed[[field]]
      }
    }
  }

  # remember the record this package was resolved from, so that it can be
  # retrieved from the same record; the caller's record can differ, e.g. when
  # a dependency's Remotes replaced it or the project's Remotes supplied it
  attr(desc, "record") <- record
  attr(desc, "dependency_fields") <- fields

  # store the resolved description
  assign(package, desc, envir = envir)

  # return dependencies for the caller to enqueue
  deps <- renv_graph_deps(desc, fields = fields, excluded = excluded)

  # Register Remotes as sources for later dependency lookups, including
  # indirect dependencies. Only packages already selected for installation
  # are resolved here, to replace their default repository sources.
  if (config$install.remotes()) {
    remotes <- paste(exclude(desc[["Remotes"]], NA), collapse = ", ")
    specs <- strsplit(remotes, "\\s*,\\s*")[[1L]]
    for (spec in specs) {
      rdeps <- catch(renv_graph_resolve(
        remote   = spec,
        envir    = envir,
        sources  = sources,
        records  = records,
        override = TRUE,
        pinned   = pinned,
        excluded = excluded
      ))
      if (!inherits(rdeps, "error"))
        deps <- c(deps, rdeps)
    }
  }

  deps

}

renv_graph_description <- function(record, cache = FALSE) {

  source <- renv_record_source(record, normalize = TRUE)

  case(
    source == "repository"   ~ renv_graph_description_repository(record, cache),
    source == "bioconductor" ~ renv_graph_description_bioconductor(record, cache),
    source == "github"       ~ renv_graph_description_github(record),
    source == "gitlab"       ~ renv_graph_description_gitlab(record),
    source == "bitbucket"    ~ renv_graph_description_bitbucket(record),
    source == "git"          ~ renv_graph_description_git(record),
    source == "local"        ~ renv_graph_description_local(record),
    source == "url"          ~ renv_graph_description_url(record, cache),
    TRUE                     ~ renv_graph_description_repository(record, cache)
  )

}

renv_graph_description_repository <- function(record, cache = FALSE) {

  package <- record$Package
  version <- record$Version

  # respect explicitly-requested package type (e.g. install(..., type = "binary"))
  # so that graph resolution finds versions available for the requested type;
  # without this, we always search source packages and may resolve a version
  # that only exists as source when the user asked for binaries
  type <- the$install_pkg_type %||% "source"

  # try available packages entry (returns full fields including Imports, Depends);
  # we need these fields for dependency graph resolution.
  # a strict record is only looked for in the repository it names, here and
  # in the repository lookups below
  repos <- renv_restore_strict_repository(record)
  prefer <- if (is.null(repos)) record[["Repository"]]

  # a package's Remotes may also request R-Forge during resolution
  # https://github.com/rstudio/renv/issues/2769
  if (!is.null(prefer)) {
    scope <- the$graph_resolution$scope %||% environment()
    if (isTRUE(renv_scope_rforge(record, scope))) {
      restart <- findRestart("renv_graph_rforge")
      if (!is.null(restart))
        invokeRestart(restart)
    }
  }

  # a repository may list a package only as a binary. when binaries may be
  # installed, look for one before asking the cellar. the repository named in
  # the request is looked in for each type before another repository is used
  # https://github.com/rstudio/renv/issues/2716
  lookups <- type
  if (is.null(the$install_pkg_type))
    lookups <- union(type, renv_graph_url_repository_types())

  entry <- renv_graph_description_repository_entry(package, version, repos, prefer, lookups)
  if (!is.null(entry)) {

    if (is.null(version))
      entry <- renv_graph_description_repository_latest(entry, repos, prefer)

    desc <- as.list(entry)
    attr(desc, "provenance") <- renv_graph_provenance(entry$Repository, entry$Name)
    return(desc)

  }

  # no repository lists the package, or the version of it that is requested,
  # so ask the cellar: for that version, or for the newest version it has
  # when none is requested. the lookup of the latest version, below, asks the
  # cellar for a package of 'type' only, and so can miss a binary there.
  # a record pinned to a commit is matched by that commit and not by its
  # version, as in renv_retrieve_cellar_find()
  # https://github.com/rstudio/renv/issues/2513
  pinned <- record$RemoteSha %||% version
  cellar <- renv_graph_description_cellar_find(package, pinned)
  if (!is.null(cellar))
    return(as.list(renv_graph_description_cellar(cellar)))

  # neither the repositories nor the cellar have the package. one requested
  # by name alone may be a package that only Bioconductor has; Bioconductor
  # is asked before the fallbacks below, which could supply an old version
  # of it from the CRAN archive. once Bioconductor is in use, the package is
  # described from its repositories like any other
  # https://github.com/rstudio/renv/issues/2771
  if (renv_graph_bioconductor_use(record, lookups))
    return(renv_graph_description_repository(record, cache))

  # try cellar and archive fallback via renv_available_packages_latest;
  # neither is found by renv_available_packages_entry.
  # NOTE: renv_available_packages_latest only returns limited fields
  # (Package, Version, etc.) -- no Depends/Imports/LinkingTo, so these
  # records are supplemented from their package DESCRIPTION below
  #
  # for a strict record, crandb and P3M are left out as well: each names a
  # version without knowing whether the recorded repository has it
  # https://github.com/rstudio/renv/issues/2548
  #
  # without a version, look for packages of the type the download lookup
  # looks for (renv_graph_url_repository()), so that P3M is asked here too.
  # otherwise a package that only P3M has is downloaded without having been
  # described, and installed without its dependencies
  # https://github.com/rstudio/renv/issues/2769
  latest <- catch(
    renv_available_packages_latest(
      package = package,
      type    = if (is.null(version)) the$install_pkg_type else type,
      repos   = repos,
      crandb  = is.null(repos),
      p3m     = is.null(repos)
    )
  )

  if (!inherits(latest, "error")) {
    if (is.null(version) || identical(latest$Version, version)) {

      if (identical(renv_record_source(latest, normalize = TRUE), "cellar"))
        return(as.list(renv_graph_description_cellar(latest)))

      if (renv_record_archived(latest))
        return(as.list(renv_graph_description_archive_enrich(latest)))

      # what's left names a version without saying what that version depends
      # on: crandb and P3M only know of versions. describe it as a version
      # the repositories don't list, keeping the record's own fields. the
      # record is used as it is when nothing describes that version
      record$Version <- latest$Version
      desc <- catch(
        renv_graph_description_repository_version(
          record = record,
          latest = latest,
          type   = type,
          repos  = repos,
          cache  = cache
        )
      )

      if (inherits(desc, "error"))
        return(as.list(latest))

      for (field in names(desc))
        if (is.null(latest[[field]]))
          latest[[field]] <- desc[[field]]

      attr(latest, "provenance") <- attr(desc, "provenance", exact = TRUE)
      attr(latest, "download") <- attr(desc, "download", exact = TRUE)
      return(as.list(latest))

    }
  }

  renv_graph_description_repository_version(
    record = record,
    latest = latest,
    type   = type,
    repos  = repos,
    cache  = cache
  )

}

# the repository entry for a package, or for the version of it requested,
# taken from the first of the package types in 'lookups' that lists it. when
# 'prefer' names a repository, an entry from that repository is preferred to
# one of an earlier type from another repository
renv_graph_description_repository_entry <- function(package,
                                                    version,
                                                    repos,
                                                    prefer,
                                                    lookups)
{
  entry <- NULL
  for (lookup in lookups) {

    found <- catch(
      renv_available_packages_entry(
        package = package,
        type    = lookup,
        filter  = version,
        repos   = repos,
        prefer  = prefer
      )
    )

    if (inherits(found, "error"))
      next

    if (is.null(prefer) || identical(found$Name, prefer))
      return(found)

    entry <- entry %||% found

  }

  entry
}

# 'entry' describes a package for a request without a version, and is the
# newest version in the first repository that has the package. what such a
# request installs is the package renv_available_packages_latest_repos()
# selects: update() compares against it, and renv_graph_url_repository()
# downloads it. that package is described instead when its version differs:
#
# - another repository has a newer version
#   https://github.com/rstudio/renv/issues/2614
#
# - a binary older than the newest source is selected, as only binaries are
#   wanted or the source cannot be built. it need not depend on the same
#   packages as the source
#   https://github.com/rstudio/renv/issues/2608
#
# 'prefer' is the repository named in the request, if any ("REPO::package").
# when 'entry' is from that repository, the package selected from that
# repository's packages alone is described
# https://github.com/rstudio/renv/issues/2718
renv_graph_description_repository_latest <- function(entry, repos, prefer) {

  package <- entry$Package

  latest <- catch(
    renv_available_packages_latest_repos(
      package = package,
      type    = the$install_pkg_type,
      repos   = repos
    )
  )

  if (inherits(latest, "error") || is.null(latest))
    return(entry)

  if (identical(latest$Version, entry$Version))
    return(entry)

  type <- attr(latest, "type", exact = TRUE)

  if (!is.null(prefer) && identical(entry$Name, prefer)) {

    named <- renv_graph_provenance(entry$Repository, entry$Name)
    chosen <- catch(
      renv_available_packages_latest_repos(
        package = package,
        type    = the$install_pkg_type,
        repos   = named
      )
    )

    if (!inherits(chosen, "error") && !is.null(chosen)) {

      if (identical(chosen$Version, entry$Version))
        return(entry)

      described <- catch(
        renv_available_packages_entry(
          package = package,
          type    = attr(chosen, "type", exact = TRUE),
          repos   = named,
          filter  = chosen$Version
        )
      )

      if (!inherits(described, "error"))
        return(described)

    }

  }

  selected <- catch(
    renv_available_packages_entry(
      package = package,
      type    = type,
      repos   = repos,
      filter  = latest$Version
    )
  )

  if (inherits(selected, "error"))
    return(entry)

  selected

}

# describe a version of a package that the repositories' PACKAGES metadata
# doesn't list. 'latest' is the result of the lookup of the latest version,
# and 'repos' the repository a strict record is restricted to, if any
renv_graph_description_repository_version <- function(record,
                                                      latest,
                                                      type,
                                                      repos,
                                                      cache)
{
  package <- record$Package
  version <- record$Version

  # the lookups that follow each need a request of their own. a package that
  # will be installed from the cache needs none of them: the cached copy has
  # the dependencies of what gets installed. this is only for callers that
  # go on to install the record; record() reports what the repository says
  # https://github.com/rstudio/renv/issues/2457
  if (cache && !is.null(version)) {
    cached <- catch(renv_graph_description_cache(record))
    if (!inherits(cached, "error"))
      return(cached)
  }

  # r-universe stamps packages with the git commit they were built from
  # ('RemoteUrl' + 'RemoteSha'), and that commit is what the package is
  # retrieved from when the version is no longer available from the
  # repository, so read the DESCRIPTION from there. this is exact, and so
  # is preferred over the version-based lookups that follow
  # https://github.com/rstudio/renv/issues/2370
  unifields <- c("RemoteUrl", "RemoteSha")
  if (!is.null(version) && all(unifields %in% names(record))) {
    remote <- catch(renv_graph_description_remote(record))
    if (!inherits(remote, "error"))
      return(as.list(remote))
  }

  # the requested version wasn't found in configured repos; try crandb for the
  # specific version's dependency fields. this must come before any fallback
  # that reuses the latest entry's fields with an overridden version, since
  # dependency constraints can change between versions (e.g. #2278). crandb
  # records whose dependencies it has mangled are rejected here (#2432).
  #
  # this lookup is made unless the user has explicitly turned crandb off --
  # unlike crandb version selection, which has to be turned on -- as crandb
  # may not be reachable from their network (#2450)
  if (!is.null(version) && config$crandb.enabled(default = TRUE)) {
    crandb <- catch(renv_graph_description_crandb(package, version))
    if (!inherits(crandb, "error"))
      return(as.list(crandb))
  }

  # crandb couldn't help -- e.g. we're offline, using an internal mirror that
  # can't reach crandb.r-pkg.org, or the package isn't from CRAN. download the
  # archived source tarball for the requested version and read its DESCRIPTION
  # directly. this is authoritative and works wherever the package itself is
  # reachable, and the tarball is reused by the later retrieve step (#2315)
  if (!is.null(version)) {
    archive <- catch(renv_graph_description_archive(record))
    if (!inherits(archive, "error"))
      return(as.list(archive))
  }

  # Bioconductor doesn't archive superseded package versions, but it does
  # record the git commit each package was built from; use its DESCRIPTION
  # https://github.com/rstudio/renv/issues/2370
  biocfields <- c("git_url", "git_last_commit")
  if (!is.null(version) && all(biocfields %in% names(record))) {
    bioc <- catch(renv_graph_description_bioconductor_git(record))
    if (!inherits(bioc, "error"))
      return(as.list(bioc))
  }

  # P3M may have a binary even when neither crandb nor a source archive
  # describes this version. read it only when we intend to install it
  # https://github.com/rstudio/renv/issues/2769
  if (cache && !is.null(version) && "binary" %in% renv_graph_url_repository_types()) {
    binary <- catch(renv_graph_description_binary(record))
    if (!inherits(binary, "error") && !is.null(binary))
      return(binary)
  }

  # last-resort fallback when crandb is unreachable or lacks the version: use
  # the latest entry's full fields with the requested version substituted. this
  # may report stale dependency constraints if they changed between versions,
  # so warn that the resolved dependencies may be inaccurate.
  #
  # the entry of a strict record comes from the repository it names. an entry
  # from another repository would carry that repository's URL
  # https://github.com/rstudio/renv/issues/2550
  if (!is.null(version) && !inherits(latest, "error")) {

    full <- catch(
      renv_available_packages_entry(
        package = package,
        type    = type,
        repos   = repos
      )
    )

    if (!inherits(full, "error")) {
      fmt <- "could not resolve dependencies for %s %s; using dependencies from the latest version (%s) instead"
      desc <- as.list(full)
      message <- sprintf(fmt, package, version, full$Version)
      if (is.null(the$graph_resolution))
        warning(message, call. = FALSE)
      else
        attr(desc, "resolution_warning") <- message
      desc$Version <- version

      # 'File' names the archive of the latest version, not the requested one
      desc$File <- NULL

      return(desc)
    }
  }

  # all lookups failed; signal an error so the caller can warn. the latest
  # entry is not used here: it has a version other than the one requested
  stopf("package '%s' is not available", package)

}

# the entry for a package in the cellar: the requested version, or the newest
# one when no version is requested. a binary is preferred to a source archive
# of the same version, as in renv_retrieve_cellar_find(). 'type' is the type
# of package wanted, when it is other than the type being installed
renv_graph_description_cellar_find <- function(package,
                                               version = NULL,
                                               type = NULL)
{
  # use one cellar listing for an explicit binary or source request
  type <- type %||% the$install_pkg_type %||% ""
  types <- renv_package_pkgtypes()
  if (grepl("\\bbinary\\b", type))
    types <- "binary"
  else if (identical(type, "source"))
    types <- "source"

  found <- list()

  for (type in types) {

    # this is called for each package being resolved, so list the cellar only
    # once per operation. the listing is NULL when the cellar has nothing of
    # this type, and dynamic() only remembers a NULL that is wrapped
    db <- dynamic(
      key   = list(type = type),
      value = list(renv_available_packages_cellar(type))
    )[[1L]]

    if (is.null(db))
      next

    # versions are read from file names, which need not hold a valid version
    parsed <- numeric_version(db$Version, strict = FALSE)
    keep <- db$Package == package & !is.na(parsed)
    if (!is.null(version))
      keep <- keep & db$Version == version

    if (!any(keep))
      next

    # order() is stable, so that earlier cellars win among equal versions
    matches <- which(keep)
    newest <- matches[[order(parsed[matches], decreasing = TRUE)[[1L]]]]
    entry <- as.list(rows(db, newest))
    entry$Name <- "__renv_cellar__"
    found[[type]] <- renv_available_packages_record(entry, type)

  }

  src <- found[["source"]]
  bin <- found[["binary"]]
  if (is.null(src) || is.null(bin))
    return(bin %||% src)

  # choose between the two as is done for a repository
  renv_available_packages_latest_select(src, bin)

}

renv_graph_description_cache <- function(record) {

  # use the cache entry that renv_graph_install() would install, if any
  project <- renv_restore_state(key = "project") %||% renv_project_resolve()
  path <- renv_graph_install_cache_find(record, project)
  if (is.null(path))
    stopf("package '%s' is not available from the cache", record$Package)

  renv_graph_description_installed(path, record)

}

renv_graph_description_library <- function(record) {

  path <- renv_package_find(record$Package, lib.loc = renv_libpaths_all())
  if (!nzchar(path))
    return(NULL)

  desc <- catch(renv_graph_description_installed(path, record))
  if (inherits(desc, "error") || !identical(desc$Package, record$Package))
    return(NULL)
  if (!renv_version_valid(desc$Version))
    return(NULL)
  if (!is.null(record$Version) && !identical(record$Version, desc$Version))
    return(NULL)

  attr(desc, "installed") <- TRUE
  desc

}

renv_graph_description_installed <- function(path, record) {

  # an installed DESCRIPTION also says how that copy was built and installed
  # ('Built', 'RemoteType', ...). leave those fields out, so that what's left
  # is what the package's sources declare, and the remote fields are those of
  # the record being resolved
  desc <- as.list(renv_description_read(path))
  pattern <- "^(?:Built$|Github|Remote(?!s$))"
  desc <- desc[grep(pattern, names(desc), perl = TRUE, invert = TRUE)]

  # the repository the installed copy came from only stands in for one that the
  # record doesn't name; it's still needed then, as it's what tells a CRAN
  # package that declares 'biocViews' from a Bioconductor package
  desc[["Repository"]] <- record[["Repository"]] %||% desc[["Repository"]]

  desc

}

renv_graph_description_cellar <- function(record) {

  # cellar metadata from available_packages only carries Package / Version,
  # so locate the package archive in the cellar and read its DESCRIPTION to
  # recover the dependency fields (Depends, Imports, LinkingTo) required for
  # graph resolution. without this, packages installed from the cellar have
  # their dependencies silently dropped (#2313)
  url <- attr(record, "url", exact = TRUE)
  if (is.null(url))
    return(record)

  type <- attr(record, "type", exact = TRUE) %||% "source"
  name <- renv_retrieve_repos_archive_name(as.list(record), type)

  # the url points to the cellar directory; convert the file URI to a
  # local path and form the path to the package archive
  path <- file.path(renv_url_local_path(url), name)
  if (!file.exists(path))
    return(record)

  desc <- catch(renv_description_read(path))
  if (inherits(desc, "error"))
    return(record)

  # merge dependency (and any other) fields from the DESCRIPTION into the
  # resolved record, keeping the record's Source and cellar tags so the
  # package continues to be installed from the cellar
  for (field in names(desc))
    if (is.null(record[[field]]))
      record[[field]] <- desc[[field]]

  record

}

renv_graph_description_binary <- function(record) {

  resolution <- the$graph_resolution
  if (is.null(resolution))
    return(NULL)

  info <- renv_graph_url_repository(record)
  if (!identical(info$pkgtype, "binary"))
    return(NULL)

  # keep the build we describe until installation finishes. a concurrent
  # install may replace the shared file with another build of this version
  path <- resolution$downloads[[info$url]]
  if (is.null(path) || !file.exists(path)) {
    ext <- fileext(info$destfile)
    path <- renv_scope_tempfile("renv-binary-", fileext = ext, scope = resolution$scope)
    path <- download(info$url, path, type = info$type, quiet = TRUE)
    resolution$downloads[[info$url]] <- path
  }
  info$destfile <- path

  # only reuse the download if the package and its version match the request
  desc <- renv_graph_description_url_archive(record, info$destfile)
  if (!is.null(desc))
    attr(desc, "download") <- info

  desc

}

renv_graph_downloaded_binary <- function(desc) {
  info <- attr(desc, "download", exact = TRUE)
  if (!is.null(info) && file.exists(info$destfile))
    info
}

renv_graph_description_archive_enrich <- function(record) {

  # archive indexes only name package versions; read the package DESCRIPTION
  # before graph traversal so strong dependencies are not silently omitted.
  # Keep the resolved record's repository fields and archive tag so download
  # and provenance handling continue to use the archive path.
  # Deliberately let retrieval / DESCRIPTION errors propagate. Returning the
  # minimal archive-index record would allow installation to continue without
  # the package's strong dependencies, which is the bug this enrichment fixes.
  desc <- renv_graph_description_archive(record)
  for (field in names(desc))
    if (is.null(record[[field]]))
      record[[field]] <- desc[[field]]

  attr(record, "provenance") <- attr(desc, "provenance", exact = TRUE)
  record

}

renv_graph_description_archive <- function(record) {

  # resolve the source tarball name for this specific package + version
  name <- renv_retrieve_repos_archive_name(record, type = "source")

  # look where retrieval will look for the archive
  repos <- renv_retrieve_repos_archive_repos(record)

  # download to the shared sources path, under the name the later retrieve of
  # this same record will look for, so it reuses the tarball rather than
  # downloading it a second time. a repository may serve a binary from its
  # archive, so download it as retrieval does, to be saved by what it contains
  destfile <- renv_retrieve_path(record, type = "source", name = name)
  ensure_parent_directory(destfile)

  for (i in seq_along(repos)) {

    repo <- repos[[i]]
    root <- renv_retrieve_repos_archive_root(repo, record)
    if (is.null(root))
      next

    url <- file.path(root, name)
    path <- catch(renv_retrieve_download(url, destfile, type = "source", quiet = TRUE))
    if (inherits(path, "error"))
      next

    desc <- catch(renv_description_read(path))
    if (inherits(desc, "error"))
      next

    # the 'Repository' field of the DESCRIPTION says what the package was
    # built for, e.g. "CRAN", not where it was found
    desc <- as.list(desc)
    attr(desc, "provenance") <- renv_graph_provenance(repo, names(repos)[i])
    return(desc)

  }

  stopf("could not read archived DESCRIPTION for package '%s'", record$Package)

}

renv_graph_description_bioconductor <- function(record, cache = FALSE) {

  # activate Bioconductor repositories in this context
  version <- record[["git_branch"]]
  if (!is.null(version)) {
    parts <- strsplit(version, "_", fixed = TRUE)[[1L]]
    ok <- length(parts) == 3L && tolower(parts[[1L]]) == "release"
    if (!ok) version <- NULL else version <- paste(parts[2:3], collapse = ".")
  }

  project <- renv_restore_state(key = "project") %||% renv_project_resolve()
  renv_scope_bioconductor(project = project, version = version)

  renv_graph_description_repository(record, cache)

}

renv_graph_description_bioconductor_git <- function(record) {

  path <- renv_scope_tempfile("renv-git-")

  local({
    renv_scope_options(renv.verbose = FALSE)
    renv_retrieve_bioconductor_git_impl(record, path)
  })

  renv_description_read(path)

}

# use Bioconductor for the rest of the install resolved by renv_graph_init()
# when it has a package that a request by name alone asks for, and that none
# of the active repositories list. returns whether Bioconductor is now in use
# https://github.com/rstudio/renv/issues/2771
renv_graph_bioconductor_use <- function(record, types) {

  # only while resolving a graph, until Bioconductor is in use or unreachable
  usage <- the$graph_bioconductor
  if (is.null(usage) || usage$used || usage$failed)
    return(FALSE)

  if (!renv_graph_bioconductor_plain(record))
    return(FALSE)

  # Bioconductor already in use doesn't have the package either
  project <- usage$project
  active <- any(grepl("^BioC", names(getOption("repos"))))
  if (active || !renv_bioconductor_enabled(project = project))
    return(FALSE)

  # a package that the catalog of Bioconductor's packages renv bundles says
  # Bioconductor doesn't have, such as a typo, isn't looked for there
  package <- record$Package
  if (identical(renv_bioconductor_catalog_has(package, project = project), FALSE))
    return(FALSE)

  # look in the repositories Bioconductor would be used with. working those
  # out needs BiocManager, which is installed from the active repositories
  # when the active library doesn't have it; if they don't list it either,
  # Bioconductor isn't asked, as the install of BiocManager would fail after
  # looking for it in Bioconductor in turn
  if (!renv_graph_bioconductor_ready(types))
    return(FALSE)

  # when Bioconductor can't be reached, the package is reported as
  # unavailable, as it was before Bioconductor was asked for it
  repos <- catch(renv_scope_bioconductor_repos(project = project))
  if (inherits(repos, "error")) {
    usage$failed <- TRUE
    fmt <- "could not look for package '%s' in Bioconductor: %s"
    dlog("bioconductor", fmt, package, conditionMessage(repos))
    return(FALSE)
  }

  # it's Bioconductor's when found in a repository that isn't active already
  entry <- renv_graph_description_repository_entry(package, NULL, repos, NULL, types)
  if (is.null(entry) || entry$Name %in% names(getOption("repos")))
    return(FALSE)

  renv_scope_options(repos = repos, scope = usage$scope)
  usage$used <- TRUE

  writef("- Using Bioconductor for package '%s'.", package)
  TRUE

}

# the Bioconductor release that the catalog of its packages says doesn't have
# a package asked for by name, as for a typo, or NULL. a lookup that misses
# can't say so: an index may not have been read, or a type may have been left
# out. the release is named, as the project's repositories may hold another
renv_graph_bioconductor_lacks <- function(record) {

  # the catalog takes the release that this graph would put in use; one the
  # project had in use already, such as the release that load() takes from a
  # lockfile, may be another
  usage <- the$graph_bioconductor
  if (is.null(usage) || usage$active)
    return(NULL)

  project <- usage$project
  if (!renv_bioconductor_enabled(project = project))
    return(NULL)

  if (!renv_graph_bioconductor_plain(record))
    return(NULL)

  has <- renv_bioconductor_catalog_has(record$Package, project = project)
  if (identical(has, FALSE))
    renv_bioconductor_catalog_release(project, renv_bioconductor_catalog())

}

# a request naming a version or a repository, such as a lockfile record,
# isn't asking for whatever package has that name
renv_graph_bioconductor_plain <- function(record) {

  source <- renv_record_source(record, normalize = TRUE)

  identical(source, "repository") &&
    is.null(record$Version) &&
    is.null(record$Repository)

}

# can renv_bioconductor_repos() work out the Bioconductor repositories without
# installing BiocManager from repositories that don't have it? mirrors the
# checks made there and in renv_bioconductor_init()
renv_graph_bioconductor_ready <- function(types) {

  if (!is.null(getOption("renv.bioconductor.repos")))
    return(TRUE)

  if (renv_package_installed("BiocManager", lib.loc = renv_libpaths_active()))
    return(TRUE)

  entry <- renv_graph_description_repository_entry("BiocManager", NULL, NULL, NULL, types)
  !is.null(entry)

}

renv_graph_description_remote <- function(record) {

  package <- record$Package
  url     <- record[["RemoteUrl"]]
  sha     <- record[["RemoteSha"]]
  subdir  <- record[["RemoteSubdir"]]

  # for GitHub, the DESCRIPTION can be fetched directly through the API;
  # otherwise (or if that fails), fetch the commit from git
  pattern <- "^https?://github[.]com/([^/]+)/([^/]+?)(?:[.]git)?/?$"
  desc <- if (grepl(pattern, url, perl = TRUE)) {
    user <- sub(pattern, "\\1", url, perl = TRUE)
    repo <- sub(pattern, "\\2", url, perl = TRUE)
    host <- "api.github.com"
    catch(renv_remotes_resolve_github_description(url, host, user, repo, subdir, sha))
  }

  if (is.null(desc) || inherits(desc, "error"))
    desc <- renv_remotes_resolve_git_description(record)

  # make sure the commit provides the version that was requested
  version <- record$Version
  if (!identical(desc$Version, version)) {
    fmt <- "commit '%s' of '%s' provides version %s, not the requested version %s"
    stopf(fmt, sha, package, desc$Version, version)
  }

  desc

}

renv_graph_description_crandb <- function(package, version) {

  # if the history couldn't be retrieved, crandb is most likely unreachable,
  # so don't spend another request (and possibly timeout) on the same host
  history <- renv_available_packages_crandb_query(package)
  if (is.null(history))
    stopf("could not retrieve crandb history for package '%s'", package)

  versions <- if (is.list(history)) history[["versions"]]
  json <- if (is.list(versions)) versions[[version]]

  if (!is.list(json)) {
    url <- sprintf("https://crandb.r-pkg.org/%s/%s", package, version)
    destfile <- renv_scope_tempfile("renv-crandb-")
    renv_available_packages_crandb_download(url, destfile)
    json <- renv_json_read(file = destfile)
  }

  # convert to DESCRIPTION-like list
  desc <- list(
    Package = json[["Package"]] %||% package,
    Version = json[["Version"]] %||% version
  )

  # convert structured dependency fields to DESCRIPTION-format strings
  fields <- c("Depends", "Imports", "LinkingTo", "Suggests", "Enhances")
  for (field in fields) {
    value <- json[[field]]
    if (!is.null(value))
      desc[[field]] <- renv_graph_description_crandb_convert(value)
  }

  desc

}

renv_graph_description_crandb_convert <- function(value) {

  # HACK: this check works around a defect in crandb. crandb stores each
  # dependency field as a JSON object keyed by package name, and its JSON
  # serializer renames duplicated keys with make.unique(); a package listed
  # twice in a field (e.g. 'utils' in partykit 1.3-0) is served as 'utils'
  # and 'utils.1'. that is indistinguishable from a dependency on a real
  # package called 'utils.1', so rather than guess, reject these records and
  # let callers fall back to a source with the original DESCRIPTION (#2432)
  keys <- names(value)
  base <- sub("[.][0-9]+$", "", keys)
  ambiguous <- keys[base != keys & base %in% keys]
  if (length(ambiguous)) {
    fmt <- "crandb dependency names are ambiguous: %s"
    stopf(fmt, paste(shQuote(ambiguous), collapse = ", "))
  }

  parts <- enum_chr(value, function(name, version) {
    sprintf("%s (%s)", name, version)
  })

  fixed <- gsub(" (*)", "", parts, fixed = TRUE)
  paste(fixed, collapse = ", ")

}

renv_graph_description_git <- function(record) {
  desc <- renv_remotes_resolve_git_description(record)
  as.list(desc)
}

renv_graph_description_github <- function(record) {

  host   <- record$RemoteHost %||% config$github.host()
  user   <- record$RemoteUsername
  repo   <- record$RemoteRepo
  subdir <- record$RemoteSubdir
  sha    <- record$RemoteSha

  origin <- fsub("api.github.com", "github.com", renv_retrieve_origin(host))
  url <- paste(c(origin, user, repo), collapse = "/")

  desc <- renv_remotes_resolve_github_description(url, host, user, repo, subdir, sha)
  as.list(desc)

}

renv_graph_description_gitlab <- function(record) {

  host   <- record$RemoteHost %||% config$gitlab.host()
  user   <- record$RemoteUsername
  repo   <- record$RemoteRepo
  subdir <- record$RemoteSubdir
  ref    <- record$RemoteRef

  parts <- c(if (nzchar(subdir %||% "")) subdir, "DESCRIPTION")
  descpath <- URLencode(paste(parts, collapse = "/"), reserved = TRUE)

  # scope authentication
  renv_scope_auth(repo)

  # retrieve DESCRIPTION file
  fmt <- "%s/api/v4/projects/%s/repository/files/%s/raw?ref=%s"
  origin <- renv_retrieve_origin(host)
  id <- URLencode(paste(user, repo, sep = "/"), reserved = TRUE)
  url <- sprintf(fmt, origin, id, descpath, ref)

  destfile <- renv_scope_tempfile("renv-description-")
  download(url, destfile = destfile, type = "gitlab", quiet = TRUE)
  desc <- renv_dcf_read(destfile)
  as.list(desc)

}

renv_graph_description_bitbucket <- function(record) {

  host   <- record$RemoteHost %||% config$bitbucket.host()
  user   <- record$RemoteUsername
  repo   <- record$RemoteRepo
  subdir <- record$RemoteSubdir
  ref    <- record$RemoteRef

  # scope authentication
  renv_scope_auth(repo)

  # get DESCRIPTION file
  parts <- c(if (nzchar(subdir %||% "")) subdir, "DESCRIPTION")
  descpath <- paste(parts, collapse = "/")
  fmt <- "%s/repositories/%s/%s/src/%s/%s"
  origin <- renv_retrieve_origin(host)
  url <- sprintf(fmt, origin, user, repo, ref, descpath)

  destfile <- renv_scope_tempfile("renv-description-")
  download(url, destfile = destfile, type = "bitbucket", quiet = TRUE)
  desc <- renv_dcf_read(destfile)
  as.list(desc)

}

renv_graph_description_local <- function(record) {

  # try reading DESCRIPTION from the local path;
  # renv_description_read handles directories, archives, and files
  path <- record$Path %||% record$RemoteUrl
  if (!is.null(path) && file.exists(path)) {
    desc <- catch(renv_description_read(path))
    if (!inherits(desc, "error"))
      return(as.list(desc))
  }

  as.list(record)

}

renv_graph_description_url <- function(record, cache = FALSE) {

  # a record resolved from a URL carries only the package's name and version;
  # its dependency fields are in the archive downloaded while resolving it
  desc <- renv_graph_description_url_archive(record, record$Path)
  if (!is.null(desc))
    return(desc)

  # a lockfile record that lists dependencies is used as it is
  strong <- c("Depends", "Imports", "LinkingTo")
  if (any(strong %in% names(record)))
    return(as.list(record))

  # a record that lists none may only be missing them: lockfiles written by
  # older versions of renv have no dependency fields. the package would then
  # be installed before its dependencies, so read its DESCRIPTION: from the
  # cache when the package is there, or else from its archive, which has to
  # be downloaded to install the package anyway (#2533)
  if (cache) {
    cached <- catch(renv_graph_description_cache(record))
    if (!inherits(cached, "error"))
      return(cached)
  }

  url <- renv_retrieve_url_resolve(record)
  if (is.null(url))
    return(as.list(record))

  resolved <- catch(renv_remotes_resolve_url(url, quiet = TRUE))
  if (inherits(resolved, "error"))
    return(as.list(record))

  desc <- renv_graph_description_url_archive(record, resolved$Path)
  desc %||% as.list(record)

}

# the description of a URL record, read from the archive at 'path';
# NULL if there is no archive there for the record's package and version
renv_graph_description_url_archive <- function(record, path) {

  if (is.null(path) || !file.exists(path))
    return(NULL)

  desc <- catch(renv_description_read(path))
  if (inherits(desc, "error"))
    return(NULL)

  # archives are stored by URL, so the one at this path can have been replaced
  # by another version since the record was written
  same <-
    identical(desc$Package, record$Package) &&
    identical(desc$Version, record$Version)

  if (!same)
    return(NULL)

  # an archive can have remote fields of its own; those from r-universe say
  # where the package was built from. leave them out, so that the remote
  # fields are those of the record, and the package is retrieved from its URL
  desc <- as.list(desc)
  pattern <- "^(?:Github|Remote(?!s$))"
  desc[grep(pattern, names(desc), perl = TRUE, invert = TRUE)]

}

# add the dependencies of the packages in 'deps' that are described in
# 'external', recursively. 'external' describes packages left out of the
# install graph (e.g. linked from the cache): they are put in the library
# without waiting for their own dependencies, so the packages depending on
# them have to wait instead. this restores the edges lost by leaving them out
renv_graph_deps_expand <- function(deps, external) {

  if (length(external) == 0L)
    return(deps)

  seen <- character()
  queue <- intersect(deps, names(external))
  while (length(queue) > 0L) {
    package <- queue[[1L]]
    queue <- queue[-1L]
    if (package %in% seen)
      next
    seen <- c(seen, package)
    more <- renv_graph_deps(external[[package]])
    deps <- union(deps, more)
    queue <- c(queue, setdiff(intersect(more, names(external)), seen))
  }

  deps

}

renv_graph_deps <- function(desc, fields = NULL, excluded = NULL) {

  # a package can't be installed without its strong dependencies, so these
  # are returned whatever fields were selected, as with dependencies =
  # "Suggests" (#2519), and can't be left out on request (#1872).
  #
  # the selected fields are read first, in the order given: packages are
  # resolved in the order returned, and the first Remotes entry seen for a
  # package is the one used
  strong <- c("Depends", "Imports", "LinkingTo")

  deps <- required <- character()
  for (field in union(fields, strong)) {
    value <- renv_description_parse_field(desc[[field]])
    deps <- c(deps, value$Package)
    if (field %in% strong)
      required <- c(required, value$Package)
  }

  deps <- setdiff(deps, setdiff(excluded, required))

  # exclude base packages (R, utils, methods, etc.)
  setdiff(deps, renv_packages_base())

}

renv_graph_requirements <- function(descriptions, project = NULL) {

  requirements <- new.env(parent = emptyenv())

  fields <- c("Depends", "Imports", "LinkingTo")
  for (desc in descriptions) {
    for (field in fields) {
      parsed <- renv_description_parse_field(desc[[field]])
      if (is.null(parsed))
        next
      explicit <- parsed[nzchar(parsed$Require) & nzchar(parsed$Version), ]
      if (nrow(explicit) == 0L)
        next
      explicit$RequiredBy <- desc$Package
      explicit$Project <- FALSE
      for (i in seq_len(nrow(explicit))) {
        pkg <- explicit$Package[[i]]
        requirements[[pkg]] <- c(requirements[[pkg]], list(explicit[i, ]))
      }
    }
  }

  # include constraints declared by the project itself
  explicit <- renv_project_requirements(project)
  if (NROW(explicit)) {
    explicit$RequiredBy <- explicit$Source
    explicit$Source <- NULL
    explicit$Project <- TRUE
    for (i in seq_len(nrow(explicit))) {
      pkg <- explicit$Package[[i]]
      requirements[[pkg]] <- c(requirements[[pkg]], list(explicit[i, ]))
    }
  }

  # bind each package's requirement rows into a single data frame
  enumerate(as.list(requirements), function(pkg, rows) {
    requirements[[pkg]] <- bind(rows)
  })

  requirements

}

# is this package's version pinned, such that the project's own constraints
# shouldn't upgrade it? lazy records (from the project DESCRIPTION) resolve
# on demand, and so don't count as pins by themselves
renv_graph_pinned <- function(package, records, desc, pinned = character()) {

  if (renv_graph_pinned_record(package, records, pinned))
    return(TRUE)

  # packages from a non-repository source (e.g. a Remotes entry) can't be
  # upgraded by swapping in the latest repository version
  source <- renv_record_source(desc, normalize = TRUE)
  !source %in% c("repository", "bioconductor")

}

# did the caller pin this package to a particular record?
renv_graph_pinned_record <- function(package, records, pinned = character()) {

  # packages the project pins, e.g. via its Remotes field
  if (package %in% pinned)
    return(TRUE)

  # explicit records from the caller, e.g. lockfile records or 'pkg@version'
  record <- records[[package]]
  if (is.null(record) || is.function(record))
    return(FALSE)

  # a strict record without a version, as in a retried restore, is still
  # pinned to the repository it names
  !is.null(record$Version) || !is.null(renv_restore_strict_repository(record))

}

# the package a remote spec refers to, when that can be told without resolving
# the spec: a 'pkg=' prefix or a repository spec names the package directly.
# a git repository (or the sub-directory within it) is normally named after
# the package it contains, but not always, so that guess is only trusted when
# the caller's record for the guessed package comes from a repository of the
# same name. NULL when it can't be told
renv_graph_remote_package <- function(remote, records = NULL) {

  if (!is.character(remote))
    return(NULL)

  parsed <- catch(renv_remotes_parse(remote))
  if (inherits(parsed, "error"))
    return(NULL)

  if (!is.null(parsed$package))
    return(parsed$package)

  path <- parsed$subdir %||% parsed$repo
  if (is.null(path))
    return(NULL)

  guess <- renv_graph_repository_name(path)
  record <- records[[guess]]
  if (is.null(record) || is.function(record))
    return(NULL)

  repo <- record$RemoteSubdir %||% record$RemoteRepo %||% record$RemoteUrl
  if (!is.null(repo) && identical(renv_graph_repository_name(repo), guess))
    guess

}

# the name of a git repository (or of a sub-directory within it) given its
# path or URL, e.g. 'bread' for 'git@gitlab.com:baker/bread.git'
renv_graph_repository_name <- function(path) {
  sub("\\.git$", "", basename(path))
}

# the requirements that actually constrain a package: project-level
# constraints are dropped for pinned packages (see renv_graph_pinned())
renv_graph_requirements_active <- function(requirements, desc) {

  if (is.null(requirements) || !isTRUE(attr(desc, "pinned", exact = TRUE)))
    return(requirements)

  requirements[!requirements$Project, ]

}

# which rows of 'requirements' does 'version' fail to satisfy?
renv_graph_unsatisfied <- function(version, requirements) {

  if (is.null(requirements) || nrow(requirements) == 0L)
    return(logical())

  !map_lgl(seq_len(nrow(requirements)), function(i) {
    renv_version_satisfies(version, requirements$Require[[i]], requirements$Version[[i]])
  })

}

renv_graph_compatible <- function(version, requirements) {
  !any(renv_graph_unsatisfied(version, requirements))
}

renv_graph_requirements_check <- function(descriptions, requirements) {

  if (!renv_verbose())
    return(invisible())

  messages <- character()
  for (package in ls(envir = requirements)) {

    reqs <- requirements[[package]]

    desc <- descriptions[[package]]
    version <- desc$Version
    if (is.null(version))
      next

    # a copy kept from the library isn't installed again
    selected <- if (isTRUE(attr(desc, "installed", exact = TRUE)))
      sprintf("version %s is installed", version)
    else
      sprintf("'%s %s' will be installed", package, version)

    # find which requirements are unsatisfied
    for (i in which(renv_graph_unsatisfied(version, reqs))) {
      fmt <- "'%s' requires '%s %s %s', but %s"
      msg <- sprintf(fmt,
        reqs$RequiredBy[[i]],
        package, reqs$Require[[i]], reqs$Version[[i]],
        selected
      )
      messages <- c(messages, msg)
    }

  }

  if (empty(messages))
    return()

  bulletin(
    "The following issues were discovered while preparing for installation:",
    messages,
    "Installation of these packages may not succeed."
  )

}

# Tree printing ----

renv_graph_print <- function(records, roots, fields) {

  if (!renv_verbose())
    return(invisible())

  # keep only roots that exist in the records
  roots <- csort(intersect(roots, names(records)))
  if (empty(roots))
    return(invisible())

  # print a virtual root with top-level packages as children
  writef(".")
  renv_graph_print_impl(roots, records, fields, prefix = "")

  invisible()

}

renv_graph_print_impl <- function(children, records, fields, prefix) {

  n <- length(children)
  for (i in seq_len(n)) {

    child <- children[[i]]
    record <- records[[child]]
    label <- renv_record_format_short(record)
    last <- i == n

    connector <- if (last) "\u2514\u2500 " else "\u251c\u2500 "
    writef("%s%s%s %s", prefix, connector, child, label)

    extension <- if (last) "   " else "\u2502  "
    subdeps <- renv_graph_print_children(record, records, fields)
    renv_graph_print_impl(subdeps, records, fields, paste0(prefix, extension))

  }

}

renv_graph_print_children <- function(record, records, fields) {

  deps <- character()
  for (field in fields) {
    value <- record[[field]]
    if (is.null(value))
      next
    # extract package names, stripping version constraints
    pkgs <- sub("\\s*\\(.*", "", unlist(value))
    deps <- c(deps, pkgs)
  }

  # keep only packages present in the lockfile, sorted
  csort(intersect(unique(deps), names(records)))

}

# compute the root packages in a set of records: packages that are
# not dependencies of any other package in the set
renv_graph_roots <- function(records, fields) {

  deps <- character()
  for (record in records)
    deps <- c(deps, renv_graph_print_children(record, records, fields))

  roots <- setdiff(names(records), unique(deps))

  # if every package is a dep of something else (unlikely), fall back to all
  if (empty(roots))
    roots <- names(records)

  csort(roots)

}

renv_graph_needs_update <- function(pkg, record, requirements) {

  # When no suitable replacement was found, the installed copy still
  # matches itself. Do not accept it on that basis alone when a package
  # requires a newer version, as R would then fail to load that package.
  # R never checks the project's own requirements, so those are only
  # reported by renv_graph_requirements_check() (#2700).
  if (isTRUE(attr(record, "installed", exact = TRUE))) {
    reqs <- renv_graph_requirements_active(requirements[[pkg]], record)
    if (!is.null(reqs))
      reqs <- reqs[!reqs$Project, ]
    failed <- which(renv_graph_unsatisfied(record$Version, reqs))
    if (length(failed)) {
      req <- reqs[failed[[1L]], ]
      fmt <- "'%s' requires '%s %s %s', but version %s is installed"
      stopf(fmt, req$RequiredBy, pkg, req$Require, req$Version, record$Version)
    }
    return(FALSE)
  }

  # check whether the resolved version is already installed
  path <- renv_restore_find(pkg, record)
  if (nzchar(path))
    return(FALSE)

  # for transitive dependencies that are already installed in an active
  # library path, check whether the installed version satisfies dependency
  # requirements; this avoids upgrading dependencies during install() when
  # the existing library version is already compatible.
  # explicitly-requested packages (in state$packages) always get installed,
  # so skip this check for those.
  state <- renv_restore_state()
  if (!(pkg %in% state$packages)) {
    installed <- renv_package_libpath_version(pkg)
    if (!is.null(installed)) {
      reqs <- renv_graph_requirements_active(requirements[[pkg]], record)
      if (renv_graph_compatible(installed, reqs))
        return(FALSE)
    }
  }

  TRUE

}

renv_graph_build_deps <- function(desc, external) {

  deps <- renv_graph_deps(desc)
  if (is.null(desc$LinkingTo) || !length(external))
    return(renv_graph_deps_expand(deps, external))

  # A LinkingTo dependency supplies headers without loading its imports.
  desc$LinkingTo <- NULL
  union(deps, renv_graph_deps_expand(renv_graph_deps(desc), external))

}

renv_graph_adjacency <- function(descriptions, external = NULL) {

  packages <- names(descriptions)
  n <- length(packages)

  # build adjacency: for each package, its deps within the set; a dependency
  # outside the set (e.g. linked from the cache) is followed when 'external'
  # describes it, since loading it still needs its own dependencies from the set
  adj <- lapply(descriptions, function(desc) {
    deps <- renv_graph_build_deps(desc, external)
    intersect(deps, packages)
  })
  names(adj) <- packages

  # compute in-degree (number of deps within the set)
  indegree <- integer(n)
  names(indegree) <- packages
  for (pkg in packages)
    indegree[pkg] <- length(adj[[pkg]])

  # build reverse adjacency: for each package, who depends on it
  revadj <- vector("list", n)
  names(revadj) <- packages
  for (pkg in packages)
    revadj[pkg] <- list(character())

  for (pkg in packages)
    for (dep in adj[[pkg]])
      revadj[[dep]] <- c(revadj[[dep]], pkg)

  list(
    packages = packages,
    adj      = adj,
    indegree = indegree,
    revadj   = revadj
  )

}

# find the packages still waiting on a failed dependency, directly or indirectly
renv_graph_blocked <- function(revadj, failed, waiting) {
  blocked <- character()
  pending <- failed
  while (length(pending)) {
    pending <- intersect(unlist(revadj[pending], use.names = FALSE), waiting)
    pending <- setdiff(pending, blocked)
    blocked <- c(blocked, pending)
  }
  blocked
}

renv_graph_sort <- function(descriptions) {

  packages <- names(descriptions)
  if (length(packages) == 0L)
    return(descriptions)

  g <- renv_graph_adjacency(descriptions)
  indegree <- g$indegree

  # Kahn's algorithm
  queue <- g$packages[indegree == 0L]
  result <- character()

  while (length(queue) > 0L) {
    current <- queue[[1L]]
    queue <- queue[-1L]
    result <- c(result, current)

    for (dependent in g$revadj[[current]]) {
      indegree[[dependent]] <- indegree[[dependent]] - 1L
      if (indegree[[dependent]] == 0L)
        queue <- c(queue, dependent)
    }
  }

  # handle cycles: append any remaining packages
  remaining <- setdiff(g$packages, result)
  if (length(remaining) > 0L) {
    warningf("dependency cycle detected among: %s", paste(remaining, collapse = ", "))
    result <- c(result, remaining)
  }

  descriptions[result]

}

renv_graph_waves <- function(descriptions, external = NULL) {

  packages <- names(descriptions)
  if (length(packages) == 0L)
    return(list())

  g <- renv_graph_adjacency(descriptions, external = external)
  indegree <- g$indegree

  # iterative peeling: each iteration collects all packages with in-degree 0
  waves <- list()
  remaining <- g$packages

  while (length(remaining) > 0L) {

    # find all packages with no unresolved dependencies
    ready <- remaining[indegree[remaining] == 0L]

    # handle cycles: if nothing is ready, dump remaining into final wave
    if (length(ready) == 0L) {
      warningf("dependency cycle detected among: %s", paste(remaining, collapse = ", "))
      waves <- c(waves, list(remaining))
      break
    }

    waves <- c(waves, list(ready))
    remaining <- setdiff(remaining, ready)

    # decrement in-degree for dependents
    for (pkg in ready)
      for (dependent in g$revadj[[pkg]])
        indegree[[dependent]] <- indegree[[dependent]] - 1L

  }

  waves

}

renv_graph_urls <- function(descriptions) {

  result <- vector("list", length(descriptions))
  names(result) <- names(descriptions)

  for (i in seq_along(descriptions)) {

    desc <- descriptions[[i]]
    package <- desc$Package
    source <- renv_record_source(desc, normalize = TRUE)

    # resolve download URL; on error the package falls through
    # to sequential retrieval which handles its own error reporting
    result[[package]] <- tryCatch(
      switch(source,
        repository   = renv_graph_url_repository(desc),
        bioconductor = renv_graph_url_bioconductor(desc),
        github       = renv_graph_url_github(desc),
        gitlab       = renv_graph_url_gitlab(desc),
        url          = renv_graph_url_url(desc),
        local        = renv_graph_url_local(desc),
        cellar       = renv_graph_url_cellar(desc),
        NULL
      ),
      error = function(cnd) NULL
    )

  }

  result

}

renv_graph_url_bioconductor <- function(desc) {

  project <- renv_restore_state(key = "project") %||% renv_project_resolve()
  renv_scope_bioconductor(project = project)
  renv_graph_url_repository(desc)

}

renv_graph_url_repository <- function(desc) {

  # preflight and update.filter must see the same build as installation,
  # even if another repository was activated after we read the binary
  info <- renv_graph_downloaded_binary(desc)
  if (!is.null(info))
    return(info)

  package <- desc$Package
  version <- desc$Version

  # a package requested without a version has one only once it's described.
  # the lookup below can still find a version of one that couldn't be (e.g.
  # one only P3M names), but has no version to name its download after, so
  # leave it to sequential retrieval, as for a package with no URL
  # https://github.com/rstudio/renv/issues/2758
  if (is.null(version))
    return(NULL)

  # use renv_available_packages_latest to select the best record;
  # this handles binary vs source selection (including P3M),
  # NeedsCompilation checks, and toolchain availability
  #
  # include custom repository URL (if any) so packages only
  # available on non-standard repositories can be found.
  #
  # a strict record is only looked for in the repository it names. P3M and
  # crandb are not that repository, so neither is asked
  # https://github.com/rstudio/renv/issues/2551
  pinned <- renv_restore_strict_repository(desc)
  repository <- desc[["Repository"]]
  repos <- pinned %||% if (is.character(repository) && grepl("://", repository, fixed = TRUE)) {
    baseurl <- renv_repos_baseurl(repository)
    current <- getOption("repos")
    matches <- any(renv_repos_matches(baseurl, current))
    when(matches, current, c(baseurl, current))
  }

  # r-universe stamps a package with the commit it was built from (currently
  # inferred from the presence of these fields). when the repositories don't
  # have the recorded version, sequential retrieval gets the package from
  # that commit (renv_retrieve_repos()). P3M and the archive have a package
  # by its version only, which need not be the same code
  # https://github.com/rstudio/renv/issues/2582
  unifields <- c("RemoteUrl", "RemoteSha")
  commit <- is.null(pinned) && all(unifields %in% names(desc))

  record <- catch(
    renv_available_packages_latest(
      package = package,
      repos   = repos,
      crandb  = is.null(pinned),
      p3m     = is.null(pinned) && !commit
    )
  )

  if (inherits(record, "error"))
    return(NULL)

  # when several repositories have this version, it is taken from the first
  # one listed, which need not be the one the package was described from.
  # versions named elsewhere (crandb, P3M, the cellar) are left alone
  # https://github.com/rstudio/renv/issues/2684
  provenance <- if (is.null(pinned)) attr(desc, "provenance", exact = TRUE)
  selected <- renv_repos_baseurl(attr(record, "url", exact = TRUE) %||% "")
  tied <-
    !is.null(provenance) &&
    identical(record$Version, version) &&
    renv_repos_matches(selected, repos %||% getOption("repos")) &&
    !renv_repos_matches(selected, provenance)

  if (tied) {
    record <- renv_graph_url_repository_described(desc, record, provenance)
    if (is.null(record))
      return(NULL)
  }

  # the repositories may only have this version as source, and the cellar a
  # binary of it. the binary is used, so that the version need not be built.
  # a record pinned to a commit is matched by that commit and not by its
  # version, as in renv_retrieve_cellar_find()
  source <- identical(attr(record, "type", exact = TRUE), "source")
  binaries <- "binary" %in% renv_graph_url_repository_types()
  if (source && binaries && identical(record$Version, version)) {
    key <- desc[["RemoteSha"]] %||% version
    cellar <- renv_graph_description_cellar_find(package, key, type = "binary")
    info <- if (!is.null(cellar)) renv_graph_url_repository_record(desc, cellar)
    if (!is.null(info)) {
      # the binary is this repository's version, and is recorded as such
      # rather than by the cellar's path on this machine
      # https://github.com/rstudio/renv/issues/2717
      info$repourl  <- attr(record, "url", exact = TRUE)
      info$reponame <- attr(record, "name", exact = TRUE)
      return(info)
    }
  }

  # if the latest version matches, use it directly
  if (identical(record$Version, version))
    return(renv_graph_url_repository_record(desc, record))

  # the latest version doesn't match; try a version-filtered lookup.
  #
  # normally we reuse the type selected for the latest record, but records
  # from crandb carry no type tag -- and because crandb isn't restricted to
  # the configured repositories, it can report a version those repositories
  # don't have (e.g. when they're pinned to a dated snapshot), so it's these
  # untagged records that tend to land here. assuming source for them would
  # build from source even when a binary of the requested version is
  # available, so honor the requested package type instead (#2345)
  tagtype <- attr(record, "type", exact = TRUE)
  types <- if (is.null(tagtype))
    renv_graph_url_repository_types()
  else
    tagtype

  # a strict record's version is only looked for in the repository it names
  # https://github.com/rstudio/renv/issues/2550
  for (type in types) {

    entry <- catch(renv_available_packages_entry(
      package = package,
      type    = type,
      repos   = pinned,
      filter  = version,
      prefer  = if (is.null(pinned)) desc[["Repository"]]
    ))

    if (!inherits(entry, "error")) {
      tagged <- renv_available_packages_record(entry, type)
      return(renv_graph_url_repository_record(desc, tagged))
    }

  }

  # no repository lists the version as that type. the repository it was
  # described from, or the one a strict record names, may still list it as
  # another type that may be installed
  # https://github.com/rstudio/renv/issues/2705
  # https://github.com/rstudio/renv/issues/2759
  origin <- pinned %||% provenance
  if (!is.null(origin)) {
    types <- renv_graph_url_repository_types()
    described <- renv_graph_url_repository_provenance(desc, origin, types)
    if (!is.null(described))
      return(renv_graph_url_repository_record(desc, described))
  }

  # the requested version is not in current available packages; fall back to
  # sequential retrieval for a record pinned to a commit
  if (commit)
    return(NULL)

  # P3M may still have a binary for it, from the snapshot taken when it was
  # current; prefer that over building the archived sources, as sequential
  # retrieval does (renv_retrieve_repos())
  info <- renv_graph_url_repository_p3m(desc)
  if (!is.null(info))
    return(info)

  # otherwise, try the CRAN-style archive (source only)
  baseurl <- renv_repos_baseurl(attr(record, "url", exact = TRUE))
  root <- renv_retrieve_repos_archive_root(baseurl, as.list(desc))

  if (!is.null(root)) {
    repourl <- attr(record, "url", exact = TRUE)
    reponame <- attr(record, "name", exact = TRUE)
    name <- renv_retrieve_repos_archive_name(as.list(desc), "source")
    url <- file.path(root, name)
    destfile <- renv_retrieve_path(as.list(desc), type = "source", name = name)
    return(list(
      url      = url,
      destfile = destfile,
      type     = "repository",
      pkgtype  = "source",
      repourl  = repourl,
      reponame = reponame
    ))
  }

  # couldn't resolve; fall back to sequential retrieval
  NULL

}

# the P3M binary for this record on the current platform, if P3M is in use
# and its database knows of one
renv_graph_url_repository_p3m <- function(desc) {

  if (!renv_p3m_enabled(the$install_pkg_type))
    return(NULL)

  # a strict record is only retrieved from the repository it names
  if (!is.null(renv_restore_strict_repository(desc)))
    return(NULL)

  # a failure to refresh or read the P3M database shouldn't abort
  # resolution; the archive remains available
  record <- as.list(desc)
  date <- catch(renv_retrieve_repos_p3m_date(record))
  if (inherits(date, "error") || is.null(date))
    return(NULL)

  suffix <- contrib.url("", type = "binary")
  base <- renv_p3m_url(date, suffix)
  name <- renv_retrieve_name(record, type = "binary")

  list(
    url      = file.path(base, name),
    destfile = renv_retrieve_path(record, type = "binary"),
    type     = "repository",
    pkgtype  = "binary",
    repourl  = base,
    reponame = "P3M"
  )

}

# the repository a package was described from: the URL of the repository
# whose index listed it, or whose archive served the tarball it was read
# from, named by that repository's name. a description has it as its
# 'provenance' attribute; descriptions from elsewhere (crandb, the cache, the
# cellar, a git commit) have none
renv_graph_provenance <- function(url, name) {
  provenance <- renv_repos_baseurl(url)
  names(provenance) <- if (is.character(name) && nzchar(name)) name else provenance
  provenance
}

# 'record' is another repository's package of the version described. it is
# used when it declares the same dependencies, as e.g. a P3M binary of a CRAN
# package does. otherwise, the package of that version in the repository it
# was described from is used, of a type that may be installed, when it
# declares those dependencies. NULL when there is none, e.g. the package was
# described from that repository's archive: retrieval then gets it from
# there, or fails
renv_graph_url_repository_described <- function(desc, record, provenance) {

  # the record doesn't have the dependencies its package declares. the first
  # repository listed with the version has them, as it is the one selected
  type <- attr(record, "type", exact = TRUE) %||% "source"
  selected <- catch(renv_available_packages_entry(
    package = desc$Package,
    type    = type,
    filter  = desc$Version
  ))

  if (!inherits(selected, "error") && renv_graph_dependencies_equal(selected, desc))
    return(record)

  types <- unique(c(type, desc$Type %||% "source"))
  renv_graph_url_repository_provenance(desc, provenance, types)

}

# the package of the version described in the repository it was described
# from, of the first of 'types' that may be installed and that declares the
# dependencies described; NULL when that repository doesn't list one
renv_graph_url_repository_provenance <- function(desc, provenance, types) {

  for (type in intersect(types, renv_graph_url_repository_types())) {

    entry <- catch(renv_available_packages_entry(
      package = desc$Package,
      type    = type,
      repos   = provenance,
      filter  = desc$Version
    ))

    if (!inherits(entry, "error") && renv_graph_dependencies_equal(entry, desc))
      return(renv_available_packages_record(entry, type))

  }

  NULL

}

# whether two packages declare the same strong dependencies, in any order
renv_graph_dependencies_equal <- function(lhs, rhs) {

  for (field in c("Depends", "Imports", "LinkingTo")) {
    lhskey <- renv_graph_dependencies_key(lhs[[field]])
    rhskey <- renv_graph_dependencies_key(rhs[[field]])
    if (!identical(lhskey, rhskey))
      return(FALSE)
  }

  TRUE

}

renv_graph_dependencies_key <- function(field) {

  if (is.character(field))
    field <- gsub("[[:space:]]+", "", field)

  parsed <- renv_description_parse_field(field)
  if (is.null(parsed))
    return(character())

  sort(unique(paste(parsed$Package, parsed$Require, parsed$Version)))

}

# the package types to search, in preference order, when the record we're
# resolving carries no type tag of its own
renv_graph_url_repository_types <- function() {

  type <- the$install_pkg_type %||% getOption("pkgType", default = "source")

  # on platforms where only source packages are supported, "both" collapses
  # to source; see renv_available_packages_latest_repos() (#2275)
  if (identical(.Platform$pkgType, "source") && identical(type, "both"))
    type <- "source"

  if (identical(type, "source"))
    return("source")

  if (grepl("\\bbinary\\b", type))
    return("binary")

  c("binary", "source")

}

renv_graph_url_repository_record <- function(desc, record) {

  type <- attr(record, "type", exact = TRUE) %||% "source"
  repo <- attr(record, "url", exact = TRUE)
  reponame <- attr(record, "name", exact = TRUE)

  # an untagged record carries no repository URL. file.path(NULL, name) would
  # quietly yield character(0), and a zero-length url aborts the whole parallel
  # download batch when it's unpacked with vapply(). returning NULL instead
  # routes just this package to the sequential retrieve path
  if (is.null(repo))
    return(NULL)

  # the local copy takes its extension from the file the repository
  # advertises, so that e.g. a '.tar.xz' custom binary is not stored under a
  # '.tgz' name (#2423)
  name <- renv_retrieve_repos_archive_name(record, type)
  url <- file.path(repo, name)
  destfile <- renv_retrieve_path(as.list(desc), type = type, name = name)

  # archive enrichment already downloaded and validated this tarball while
  # reading its DESCRIPTION. route it through sequential retrieval, whose
  # normal existing-file check reuses it, instead of downloading it again in
  # the parallel batch. the tarball was saved by the type of package it
  # contains, so it need not be at the path for the type we asked for
  if (renv_record_archived(desc)) {
    candidates <- renv_retrieve_path_candidates(destfile)
    if (any(file.exists(candidates)))
      return(NULL)
  }

  # carry repository metadata so install can tag the record
  # for renv_package_augment (RemoteRepos, RemoteReposName)
  list(
    url      = url,
    destfile = destfile,
    type     = "repository",
    pkgtype  = type,
    repourl  = repo,
    reponame = reponame
  )

}

renv_graph_url_github <- function(desc) {

  host   <- desc$RemoteHost %||% config$github.host()
  origin <- renv_retrieve_origin(host)
  user   <- desc$RemoteUsername
  repo   <- desc$RemoteRepo
  ref    <- desc$RemoteSha %||% desc$RemoteRef

  if (is.null(ref) || is.null(user) || is.null(repo))
    return(NULL)

  url <- sprintf("%s/repos/%s/%s/tarball/%s", origin, user, repo, ref)
  destfile <- renv_retrieve_path(as.list(desc))

  list(url = url, destfile = destfile, type = "github")

}

renv_graph_url_gitlab <- function(desc) {

  host   <- desc$RemoteHost %||% config$gitlab.host()
  origin <- renv_retrieve_origin(host)
  user   <- desc$RemoteUsername
  repo   <- desc$RemoteRepo
  sha    <- desc$RemoteSha %||% desc$RemoteRef

  if (is.null(user) || is.null(repo))
    return(NULL)

  id <- URLencode(paste(user, repo, sep = "/"), reserved = TRUE)
  url <- sprintf("%s/api/v4/projects/%s/repository/archive.tar.gz", origin, id)
  if (!is.null(sha))
    url <- paste(url, paste("sha", sha, sep = "="), sep = "?")

  destfile <- renv_retrieve_path(as.list(desc))

  list(url = url, destfile = destfile, type = "gitlab")

}

renv_graph_url_url <- function(desc) {

  # Preserve the direct URL if a legacy package reference cannot be parsed.
  url <- tryCatch(
    renv_retrieve_url_resolve(desc),
    error = function(cnd) desc$RemoteUrl
  )

  if (is.null(url))
    return(NULL)

  hash <- md5(url)
  ext <- fileext(url, default = ".tar.gz")
  destfile <- renv_paths_source("url", paste0(hash, ext))

  list(url = url, destfile = destfile, type = "url")

}

renv_graph_url_local <- function(desc) {

  # check Path and Source fields for a local file path
  for (field in c("Path", "Source")) {
    path <- desc[[field]]
    if (is.null(path) || !nzchar(path))
      next
    if (!grepl(paste0("[/\\\\]|", renv_package_ext_pattern()), path, perl = TRUE))
      next
    if (!file.exists(path))
      next

    path <- renv_path_normalize(path, mustWork = TRUE)
    destfile <- renv_retrieve_path(as.list(desc), name = basename(path))

    # use a file URI so the parallel downloaders can handle it uniformly
    url <- paste0("file://", path)
    return(list(url = url, destfile = destfile, type = "local"))
  }

  NULL

}

renv_graph_url_cellar <- function(desc) {

  # cellar records from renv_available_packages_latest carry the
  # file URI in their "url" attribute (set by renv_record_tag)
  url <- attr(desc, "url", exact = TRUE)
  type <- attr(desc, "type", exact = TRUE) %||% "source"

  if (is.null(url))
    return(NULL)

  # the url points to the cellar directory; construct the tarball name
  name <- renv_retrieve_repos_archive_name(as.list(desc), type)
  href <- file.path(url, name)

  destfile <- renv_retrieve_path(as.list(desc), type = type, name = name)

  list(
    url       = href,
    destfile  = destfile,
    type      = "cellar",
    cellarurl = url
  )

}

renv_graph_scope_setup <- function(scope = parent.frame()) {

  # prepare the repository environment (repos, PPM, user agent) used when
  # querying package repositories during both resolution and retrieval;
  # this setup is also done inside renv_retrieve_impl --
  # we replicate it here so parallel / forked processes inherit these options
  repos <- renv_repos_normalize()
  if (renv_ppm_enabled())
    repos <- renv_ppm_transform(repos)

  agent <- renv_http_useragent()
  if (!grepl("renv", agent))
    agent <- paste(sprintf("renv (%s)", renv_metadata_version()), agent, sep = "; ")

  renv_scope_options(repos = repos, HTTPUserAgent = agent, scope = scope)

  # whether a package is built from source, or an older binary of it is
  # installed, depends on whether there is a toolchain. on Windows, have
  # resolution see the one that the installation will use
  renv_scope_rtools(scope = scope)

}


# the record that sequential retrieval gets a package from, for a package
# the graph described. a repository package is retrieved at the version
# described, which a request without a version would otherwise look up
# again. a package described from a repository is retrieved only from the
# repository its download was planned from, when that is one of the
# repositories, and then from the one it was described from: another
# repository's package of the same version can have other dependencies, and
# retrieval fails rather than install it. renv_graph_url_repository() only
# plans a download from another repository whose package declares the
# dependencies described. a strict record keeps the repository it is
# restricted to, and a record naming the commit its package was built from
# (r-universe, Bioconductor) can still be retrieved from that commit
# https://github.com/rstudio/renv/issues/2684
renv_graph_install_record <- function(desc, info = NULL) {

  record <- attr(desc, "record", exact = TRUE)
  if (is.null(record))
    return(NULL)

  source <- renv_record_source(record, normalize = TRUE)
  if (!source %in% c("repository", "bioconductor"))
    return(record)

  record$Version <- record$Version %||% desc$Version

  # retrieval looks for the commit in the record, as in renv_retrieve_repos()
  provenance <- attr(desc, "provenance", exact = TRUE)
  commit <-
    all(c("RemoteUrl", "RemoteSha") %in% names(record)) ||
    all(c("git_url", "git_last_commit") %in% names(record))
  if (is.null(provenance) || commit || !is.null(renv_restore_strict_repository(record)))
    return(record)

  strict <- provenance
  planned <- renv_repos_baseurl(info$repourl %||% "")
  if (renv_repos_matches(planned, getOption("repos")) && !renv_repos_matches(planned, provenance))
    strict <- c(renv_graph_provenance(planned, info$reponame), provenance)

  attr(record, "strict") <- strict
  record

}

renv_graph_install <- function(descriptions) {

  packages <- names(descriptions)
  if (length(packages) == 0L)
    return(invisible(list()))

  project <- renv_restore_state(key = "project") %||% renv_project_resolve()
  library <- renv_libpaths_active()

  # set up restore state if not already provided by the caller
  state <- the$restore_state %||% renv_scope_restore(
    project   = project,
    library   = library,
    records   = descriptions,
    packages  = packages,
    recursive = FALSE
  )

  renv_graph_scope_setup()

  # prepare install environment (inherited by subprocesses)
  rlibs <- paste(renv_libpaths_all(), collapse = .Platform$path.sep)
  renv_scope_envvars(R_LIBS = rlibs, R_LIBS_USER = "NULL", R_LIBS_SITE = "NULL")

  tar <- Sys.getenv("R_INSTALL_TAR", unset = renv_tar_exe(default = "internal"))
  renv_scope_envvars(R_INSTALL_TAR = tar)

  if (renv_platform_macos())
    renv_xcode_check()

  renv_scope_install()

  # set up staged install if configured
  staged <- renv_config_install_staged()
  installdir <- library

  if (staged) {
    templib <- renv_install_staged_library_path()
    defer(unlink(templib, recursive = TRUE))
    renv_scope_libpaths(c(templib, renv_libpaths_all()))
    installdir <- templib
  }

  # determine cache settings
  linkable <- renv_cache_linkable(project = project, library = library)
  linker <- if (linkable) renv_file_link else renv_file_copy

  # staging directory for unpacked packages; scoped to this function
  # so temp files from renv_package_unpack survive until install completes
  staging <- renv_scope_tempfile("renv-graph-staging-")
  ensure_directory(staging)

  # track results, failures, and error messages
  all <- list()
  failed <- stack("character")
  blocked <- character()
  errors <- stack()
  verbose <- config$install.verbose()
  timer <- timer()

  # packages are installed at least one at a time; with fewer jobs than that,
  # we'd wait forever for a worker to become available
  jobs <- max(1L, config$install.jobs())

  progress <- spinner("", 0L)
  defer(progress$restore())

  # ── Phase 1: Download all packages up front ──────────────────────

  # filter out packages that are already correctly installed;
  # safe to do up front since nothing has been installed yet
  requirements <- renv_graph_requirements(descriptions, project = project)
  remaining <- Filter(function(pkg) {
    renv_graph_needs_update(pkg, descriptions[[pkg]], requirements)
  }, packages)

  # check cache: packages with a valid cache entry can be installed
  # directly (just a link/copy), skipping download entirely;
  # defer the actual install until the "Installing packages" phase
  # so the output appears under that header
  cachehits <- list()
  for (pkg in remaining) {
    desc <- descriptions[[pkg]]
    path <- renv_graph_install_cache_find(desc, project)
    if (!is.null(path))
      cachehits[[pkg]] <- list(record = desc, cache = path)
  }
  remaining <- setdiff(remaining, names(cachehits))

  # download all remaining packages in one parallel batch
  count <- 0L
  downloaded <- list()

  # the paths that archives downloaded to private files are destined for,
  # by package; see renv_retrieve_path_staged()
  destinations <- list()

  if (length(remaining) > 0L) {

    writef(header("Downloading packages"))

    # a binary read for its DESCRIPTION has already been downloaded
    ready <- lapply(descriptions[remaining], renv_graph_downloaded_binary)
    ready <- Filter(Negate(is.null), ready)
    pending <- setdiff(remaining, names(ready))
    urlinfo <- renv_graph_urls(descriptions[pending])

    downloadable <- Filter(Negate(is.null), urlinfo)
    fallbacks <- setdiff(pending, names(downloadable))

    timer$tick()
    streamed <- character()

    if (length(downloadable)) {

      # the type of package in an archive can't always be told before it's
      # downloaded. download such archives to private files, to be published
      # once we've seen what they contain. an earlier download of one could
      # be under either tree, for downloaders that look for one
      alternates <- vector("list", length(downloadable))
      names(alternates) <- names(downloadable)

      for (pkg in names(downloadable)) {
        destfile <- downloadable[[pkg]]$destfile
        if (renv_retrieve_path_staged(destfile)) {
          destinations[[pkg]] <- destfile
          alternates[[pkg]] <- renv_retrieve_path_candidates(destfile)
          downloadable[[pkg]]$destfile <- renv_retrieve_path_staging(destfile)
        }
      }

      # clean up those left unpublished, e.g. by a failed download
      unpublished <- map_chr(downloadable[names(destinations)], `[[`, "destfile")
      defer(unlink(unpublished))

      urls      <- vapply(downloadable, `[[`, character(1L), "url")
      destfiles <- vapply(downloadable, `[[`, character(1L), "destfile")
      types     <- vapply(downloadable, `[[`, character(1L), "type")

      # normalize to forward slashes so lookup keys match curl's %{filename_effective}
      # output on all platforms (renv_download_parallel does the same normalization)
      destfiles <- chartr("\\", "/", destfiles)

      ensure_parent_directory(destfiles)

      # build destfile -> package lookup for the callback
      lookup <- names(destfiles)
      names(lookup) <- destfiles

      # stream per-package progress as each download completes;
      # disabled in testing mode to keep output order deterministic
      showprogress <- !testing() && !ci()
      awaiting <- names(downloadable)

      # define a callback to be invoked upon completion of each download
      callback <- function(destfile, code, size, time, exitcode, error) {

        pkg <- lookup[[destfile]]
        if (is.null(pkg))
          return()

        if (showprogress) progress$clear()
        if (showprogress) progress$tick()

        desc <- descriptions[[pkg]]
        pkgver <- paste(desc$Package, desc$Version)

        # a file that doesn't start like the archive it's named as, such as
        # an error page, is checked once all downloads are done, and the
        # package is reported below. curl < 7.76 calls back before it has
        # closed the file, so a small archive can land here as well
        # https://github.com/rstudio/renv/issues/2706
        if (exitcode != "0") {
          writef("%s %s", boo(), format(pkgver, width = the$install_step_width))
          streamed <<- c(streamed, pkg)
        } else if (!renv_archive_suspicious(destfile)) {
          elapsed <- as.difftime(time, units = "secs")
          status <- sprintf("%s in %s", renv_pretty_bytes(size), renv_difftime_format_short(elapsed))
          writef("%s %s [%s]", yay(), format(pkgver, width = the$install_step_width), status)
          streamed <<- c(streamed, pkg)
        }

        awaiting <<- setdiff(awaiting, pkg)

        if (showprogress && length(awaiting) > 0L)
          progress$update(awaiting)

        flush(stdout())

      }

      # notify that we're about to download some packages
      if (showprogress) {
        progress$reset("Downloading", length(awaiting))
        if (length(awaiting))
          progress$update(awaiting)
      }

      # perform the actual download
      ok <- renv_download_parallel(
        urls       = urls,
        destfiles  = destfiles,
        types      = types,
        callback   = if (!testing()) callback,
        alternates = alternates
      )

      # clear up and determine what packages need 'fallback' downloads
      if (showprogress)
        progress$clear()
      for (pkg in names(downloadable)) {
        if (!isTRUE(ok[[pkg]]))
          fallbacks <- c(fallbacks, pkg)
      }

    }

    # make legacy retrieval use the records chosen by the graph, so each
    # package comes from the same source as its metadata
    restore <- renv_restore_state()
    for (pkg in packages) {
      resolved <- renv_graph_install_record(descriptions[[pkg]], urlinfo[[pkg]])
      if (!is.null(resolved))
        restore$records[[pkg]] <- resolved
    }

    # sequential fallback for unsupported sources or failed parallel downloads;
    # remember why each retrieval failed, so the reason can be reported
    # https://github.com/rstudio/renv/issues/2340
    downloaderrors <- list()
    for (pkg in fallbacks) {

      # sequential retrieval publishes the archive itself
      destinations[[pkg]] <- NULL

      # a package resolved from its URL has, as its Path, the archive it was
      # resolved from. the failed parallel download was saved to that same
      # path, so the archive there is gone or can't be used; download the
      # package from its URL again rather than look for that archive
      path <- restore$records[[pkg]]$Path
      parallel <- downloadable[[pkg]]$destfile
      if (is.character(path) && is.character(parallel) && renv_path_same(path, parallel))
        restore$records[[pkg]]$Path <- NULL

      # a retry of restore() installs other versions of the packages that
      # failed, with the restore state of the pass before it. forget what
      # that pass retrieved for this package: retrieval would otherwise be
      # skipped, and the archive of the version that failed installed
      # https://github.com/rstudio/renv/issues/2692
      restore$retrieved[[pkg]] <- NULL
      restore$install$remove(pkg)

      status <- catch({
        renv_scope_options(renv.verbose = FALSE)
        renv_retrieve_impl_one(pkg)
      })

      if (inherits(status, "error")) {
        downloaderrors[[pkg]] <- conditionMessage(status)
        downloadable[[pkg]] <- NULL
        next
      }

      rec <- renv_restore_state()$install$data()[[pkg]]
      if (is.null(rec))
        next

      info <- list(
        url      = "",
        destfile = rec$Path,
        type     = renv_record_source(rec, normalize = TRUE)
      )

      # name the repository the package was described from, which lists this
      # version. without it, the package is installed without Remote fields,
      # and snapshot() names the first repository that lists the version
      # https://github.com/rstudio/renv/issues/2729
      provenance <- attr(descriptions[[pkg]], "provenance", exact = TRUE)
      if (length(provenance) && file.exists(rec$Path)) {
        info$pkgtype  <- renv_package_type(rec$Path, quiet = TRUE)
        info$repourl  <- provenance[[1L]]
        info$reponame <- names(provenance)[[1L]]
      }

      downloadable[[pkg]] <- info

    }

    # build downloaded records and report any packages not already streamed
    downloadable <- c(downloadable, ready)
    for (package in sort(remaining)) {

      info <- downloadable[[package]]
      hasfile <- !is.null(info) && file.exists(info$destfile)

      if (!hasfile) {
        if (!(package %in% streamed)) {
          desc <- descriptions[[package]]
          pkgver <- paste(desc$Package, desc$Version)
          writef("%s %s", boo(), format(pkgver, width = the$install_step_width))
        }
        message <- downloaderrors[[package]] %||% "failed to download"
        errors$push(list(package = package, message = message))
        failed$push(package)
        next
      }

      desc <- descriptions[[package]]
      record <- as.list(desc)
      record$Path <- info$destfile

      # tag repository records so renv_package_augment can write
      # RemoteRepos / RemoteReposName into the installed DESCRIPTION
      if (!is.null(info$repourl))
        record <- renv_record_tag(record, info$pkgtype, info$repourl, info$reponame)

      # tag cellar records with their file URI
      if (!is.null(info$cellarurl))
        record <- renv_record_tag(record, info$type, info$cellarurl, "__renv_cellar__")

      # print progress for packages not already reported by the callback
      if (!(package %in% streamed)) {
        pkgver <- paste(record$Package, record$Version)
        writef("%s %s", yay(), format(pkgver, width = the$install_step_width))
      }

      downloaded[[package]] <- record

    }

    count <- length(downloaded)

  }

  if (count > 0L) {
    fmt <- "Successfully downloaded %s in %s.\n"
    elapsed <- timer$tick()
    writef(fmt, nplural("package", count), renv_difftime_format(elapsed))
  }

  writef(header("Installing packages"))
  timer$tick()

  # block dependents before linking from the cache or dropping failed
  # downloads from the install graph
  # https://github.com/rstudio/renv/issues/2682
  if (!failed$empty()) {
    pending <- c(remaining, names(cachehits))
    graph <- renv_graph_adjacency(descriptions[pending])
    waiting <- setdiff(pending, failed$data())
    blocked <- renv_graph_blocked(graph$revadj, failed$data(), waiting)
    for (pkg in blocked) failed$push(pkg)
    cachehits[blocked] <- NULL
  }

  # install packages from the cache
  for (pkg in names(cachehits)) {
    entry <- cachehits[[pkg]]
    renv_install_package_cache(entry$record, entry$cache, linker)
    all[[pkg]] <- entry$record
  }

  # ── Phase 2: Classify and install all packages ───────────────
  # Both binary and source packages participate in the same
  # dependency-ordered installation.  The only difference is the
  # install method: binaries are copied / extracted by workers;
  # source packages are built via R CMD INSTALL.

  entries <- list()

  # publish successful downloads even for packages blocked until a retry
  for (package in names(downloaded)) {

    record <- downloaded[[package]]
    type <- renv_graph_install_classify(record)

    # an archive downloaded to a private file can be published, now that we
    # know the type of package it contains. should that fail outright, the
    # archive is still installed from the private file
    path <- destinations[[package]]
    if (!is.null(path)) {
      published <- catch(renv_retrieve_path_publish(record$Path, path, type))
      if (!inherits(published, "error"))
        record$Path <- published
    }

    entries[[package]] <- list(record = record, type = type)

  }

  showstatus <- !testing() && !verbose && !ci()

  installnames <- setdiff(names(entries), failed$data())
  installdescs <- descriptions[intersect(installnames, names(descriptions))]

  # another process sharing the cache (e.g. a concurrent restore) may have
  # cached a package since we checked the cache up front; so, just before
  # committing to a build, check the cache again and install from there if
  # we can, rather than building the same package a second time
  cached <- function(pkg) {

    record <- descriptions[[pkg]]
    cache <- renv_graph_install_cache_find(record, project)
    if (is.null(cache))
      return(FALSE)

    # if installing from the cache fails for any reason, just build the
    # package as we were going to anyway
    if (showstatus) progress$clear()
    status <- catch(renv_install_package_cache(record, cache, linker))
    if (inherits(status, "error"))
      return(FALSE)

    all[[pkg]] <<- record
    TRUE

  }

  # shared closure for processing one completed package;
  # callbacks accumulates per-package backup-restore functions
  callbacks <- list()

  handle <- function(pkg, result) {
    # restore any previous installation if this one failed, including when
    # finalization throws
    on.exit(callbacks[[pkg]](), add = TRUE)

    # a finished package is progress: keep our locks from being taken over
    renv_lock_refresh()

    entry <- entries[[pkg]]
    installpath <- file.path(installdir, pkg)
    isbinary <- identical(entry$type, "binary")
    message <- if (isbinary) "installed binary" else "built from source"

    if (result$success && file.exists(installpath)) {
      renv_install_step_ok(message, entry$record, elapsed = result$elapsed)

      # remove a package that failed finalization, so that the callback
      # restores the previous installation rather than discarding it
      tryCatch({

        # a binary worker reports a failed load test alongside a successful
        # install, so that it surfaces like any other finalization error
        if (!is.null(result$error))
          stop(result$error)

        renv_graph_install_finalize(
          entry$record,
          entry$prepared,
          installdir,
          project,
          linkable,
          test = !isTRUE(result$tested)
        )

      }, error = function(err) {
        unlink(installpath, recursive = TRUE)
        stop(err)
      })

      all[[pkg]] <<- entry$record
    } else {
      unlink(installpath, recursive = TRUE)
      renv_install_step_error(entry$record)
      if (verbose) writeLines(result$output)
      reason <- renv_graph_install_reason(result)
      errors$push(list(package = pkg, message = reason, output = result$output))
      failed$push(pkg)
    }
  }

  # Loading a retained or cached package still needs its runtime imports.
  # Headers are only needed when the package itself is being built.
  retained <- map_lgl(descriptions, function(desc) isTRUE(attr(desc, "installed", exact = TRUE)))
  external <- descriptions[union(names(cachehits), packages[retained])]
  for (pkg in names(external))
    external[[pkg]]$LinkingTo <- NULL

  if (getRversion() >= "4.0") {

    # ready-queue event loop (live Kahn's algorithm)
    graph <- renv_graph_adjacency(installdescs, external = external)
    indegree <- graph$indegree
    revadj <- graph$revadj

    ready <- sort(names(indegree)[indegree == 0L])

    server <- renv_socket_server()
    defer(close(server$socket))
    active <- list()

    # whether a worker has reached 'server', and whether 'server' has already
    # replaced one on another port because none had
    reached <- FALSE
    moved <- FALSE

    # worker scripts and data live in one directory, removed once installation
    # completes: on Windows, an exiting worker still holds its script open for
    # a moment after sending its result, so deleting it right away would wait
    workdir <- tempfile("renv-install-workers-")
    ensure_directory(workdir)
    defer(renv_graph_install_workdir_remove(workdir))

    # the first finalization error (e.g. a binary failing its load test),
    # re-signaled once outstanding workers have finished
    aborted <- NULL

    # binary packages are installed by a pool of up to 'jobs' persistent
    # workers, each handling one package at a time: starting an R process
    # per package would cost more than installing most binaries
    pool <- list()
    poolid <- 0L

    # clean up every outstanding worker if the event loop exits early
    # (e.g. on interrupt)
    defer({
      for (worker in active)
        if (is.null(worker$worker))
          renv_graph_install_worker_cleanup(worker)
      for (worker in pool)
        renv_graph_install_pool_close(worker)
    })

    if (showstatus)
      progress$reset("Installing", length(installnames))

    timeout <- renv_graph_install_timeout()

    # once 'pkg' is installed, its dependents are one step closer to ready
    release <- function(pkg) {
      for (dependent in revadj[[pkg]]) {
        indegree[[dependent]] <<- indegree[[dependent]] - 1L
        if (indegree[[dependent]] == 0L)
          ready <<- c(ready, dependent)
      }
    }

    # record the result for 'pkg', then unblock its dependents. if finalization
    # fails, stop launching packages, but let outstanding workers finish so
    # they don't modify the library after we've returned, and so their
    # previous installations are restored.
    #
    # the error is re-signaled rather than recorded as a failed install, so
    # that finalization errors (e.g. a binary failing its load test) keep
    # surfacing as errors from install() and restore() rather than entering
    # restore()'s retry flow; the trade-off is that the error is reported
    # only once in-flight workers have finished
    complete <- function(pkg, result) {

      if (showstatus) {
        progress$clear()
        progress$tick()
      }

      status <- catch(handle(pkg, result))
      if (inherits(status, "error")) {
        aborted <<- aborted %||% status
        ready <<- character()
      }

      # decrement dependents' indegree and enqueue newly ready
      # (on failure: dependents keep indegree > 0, never enqueued)
      if (result$success && is.null(aborted))
        release(pkg)

    }

    repeat {

      # this loop wakes every few seconds while packages are installed, so a
      # single long build doesn't leave our locks looking abandoned
      renv_lock_refresh()

      # fill worker slots from the ready queue. source builds and binary
      # installs have separate pools of 'jobs' slots, so that ready binaries
      # aren't held up behind long-running builds
      i <- 1L
      while (i <= length(ready)) {
        pkg <- ready[[i]]
        entry <- entries[[pkg]]

        types <- map_chr(names(active), function(name) entries[[name]]$type)
        free <- sum(types == entry$type) < jobs

        # install from the cache if the package was cached since we last
        # looked. this needs no worker slot, so a package is looked up when
        # it becomes ready; it's looked up once more when it gets a slot,
        # just before it would be built, but not each time around while it
        # waits, as the lookups for a long queue of packages add up (#2585)
        if ((free || !isTRUE(entry$waiting)) && cached(pkg)) {
          ready <- ready[-i]
          if (showstatus) progress$tick()
          release(pkg)
          next
        }

        # wait for a slot before preparing this package, as that work would
        # otherwise be repeated each time we came back to it
        if (!free) {
          if (!isTRUE(entry$waiting)) {
            entry$waiting <- TRUE
            entries[[pkg]] <- entry
          }
          i <- i + 1L
          next
        }

        # unpack (if needed) and prepare
        prepared <- catch(renv_graph_install_unpack_and_prepare(
          entry$record, entry$type, staging, installdir
        ))
        if (inherits(prepared, "error")) {
          ready <- ready[-i]
          msg <- conditionMessage(prepared)
          if (showstatus) progress$clear()
          writef("- Failed to prepare '%s': %s", pkg, msg)
          errors$push(list(package = pkg, message = msg))
          failed$push(pkg)
          if (showstatus) progress$tick()
          next
        }

        entry$prepared <- prepared
        entries[[pkg]] <- entry

        callbacks[[pkg]] <- renv_graph_install_backup(installdir, pkg)

        ready <- ready[-i]

        if (identical(entry$type, "binary")) {

          # hand the package to an idle binary worker, or start one if the
          # pool has room; a new worker gets its request once it connects
          idle <- Filter(function(worker) is.null(worker$package), pool)
          worker <- if (length(idle) > 0L) {
            idle[[1L]]
          } else {
            poolid <- poolid + 1L
            id <- as.character(poolid)
            renv_graph_install_pool_launch(id, server, workdir)
          }

          worker$package <- pkg
          worker$request <- renv_graph_install_binary_request(prepared)
          if (!is.null(worker$conn))
            worker <- renv_graph_install_pool_send(worker)
          pool[[worker$id]] <- worker

          active[[pkg]] <- list(package = pkg, start = Sys.time(), worker = worker$id)
          next

        }

        active[[pkg]] <- renv_graph_install_launch_socket(prepared, server, workdir)

      }

      if (length(active) == 0L && length(ready) == 0L)
        break

      if (showstatus)
        progress$update(names(active))

      # fail any package that has exceeded the install timeout. the limit is
      # per package, so a slow build only fails itself, and the rest of the
      # install carries on
      now <- Sys.time()
      for (pkg in names(active)) {

        elapsed <- difftime(now, active[[pkg]]$start, units = "auto")
        if (as.double(elapsed, units = "secs") <= timeout)
          next

        if (showstatus) {
          progress$clear()
          progress$tick()
        }

        # stop a build before recording the failure, as that puts any
        # previous installation back: a build that was still running would
        # carry on writing to the library, and R CMD INSTALL removes the
        # package's directory when it fails (#2581)
        id <- active[[pkg]]$worker
        if (is.null(id))
          renv_graph_install_worker_stop(active[[pkg]])
        else
          renv_graph_install_worker_kill(pool[[id]])

        fmt <- paste(
          "package installation timed out after %s;",
          "see the 'install.timeout' setting in ?renv::config to adjust this limit"
        )
        handle(pkg, list(
          success = FALSE,
          output  = sprintf(fmt, renv_difftime_format(elapsed)),
          elapsed = elapsed
        ))

        if (is.null(id)) {
          renv_graph_install_worker_cleanup(active[[pkg]])
        } else {
          renv_graph_install_pool_close(pool[[id]])
          pool[[id]] <- NULL
        }

        active[[pkg]] <- NULL

      }

      # if every worker has been retired, go back and fill the freed slots
      # (or finish, if nothing is left to install)
      if (length(active) == 0L)
        next

      # collect connected worker sockets: one per source package being
      # built, and one per binary worker
      conns <- list()
      for (pkg in names(active))
        if (!is.null(active[[pkg]]$conn))
          conns[[pkg]] <- active[[pkg]]$conn

      poolconns <- list()
      for (id in names(pool))
        if (!is.null(pool[[id]]$conn))
          poolconns[[id]] <- pool[[id]]$conn

      # wait for activity on server socket (new connections) or
      # worker sockets (results / EOF); server is always first
      wait <- min(5, timeout)
      sockets <- c(list(server$socket), conns, poolconns)
      flags <- socketSelect(sockets, write = FALSE, timeout = wait)

      if (!any(flags)) {

        # how long each worker that hasn't connected has had to do so
        now <- Sys.time()
        waits <- numeric()
        for (pkg in names(active)) {
          id <- active[[pkg]]$worker
          worker <- if (is.null(id)) active[[pkg]] else pool[[id]]
          if (is.null(worker$conn))
            waits[[pkg]] <- as.double(difftime(now, worker$launched, units = "secs"))
        }

        # if no worker has ever reached this server, another program may be
        # answering its port: listen on another port, and start those workers
        # again. the ones started before never hear from us, so they do
        # nothing (see renv_socket_client()); that includes a worker which
        # was only slow to start, so being wrong about the port costs little.
        # only once: two such ports in a row is far less likely than workers
        # which are slow to start, and those gain nothing from starting again
        if (!reached && !moved && any(waits > 10)) {

          moved <- TRUE
          dlog("graph", "no worker has connected on port %i; trying another", server$port)

          replacement <- renv_socket_server()
          close(server$socket)
          server <- replacement

          for (pkg in names(waits)) {
            id <- active[[pkg]]$worker
            if (is.null(id)) {
              old <- active[[pkg]]
              unlink(old$script)
              prepared <- entries[[pkg]]$prepared
              new <- renv_graph_install_launch_socket(prepared, server, workdir)
              new$start <- old$start
              active[[pkg]] <- new
            } else {
              old <- pool[[id]]
              unlink(old$script)
              new <- renv_graph_install_pool_launch(id, server, workdir)
              new$package <- old$package
              new$request <- old$request
              pool[[id]] <- new
            }
          }

          next

        }

        # fail the packages whose workers never connected (startup timeout)
        for (pkg in names(waits)) {
          id <- active[[pkg]]$worker
          elapsed <- waits[[pkg]]
          if (elapsed > 60) {
            if (showstatus) {
              progress$clear()
              progress$tick()
            }
            handle(pkg, list(
              success = FALSE,
              output  = "worker failed to start",
              elapsed = as.difftime(elapsed, units = "secs")
            ))
            if (is.null(id)) {
              renv_graph_install_worker_cleanup(active[[pkg]])
            } else {
              renv_graph_install_pool_close(pool[[id]])
              pool[[id]] <- NULL
            }
            active[[pkg]] <- NULL
            if (showstatus && length(active) > 0L)
              progress$update(names(active))
          }
        }
        next
      }

      # handle new worker connections (server socket is first): a source
      # worker announces its package; a binary worker announces its id, and
      # receives any request assigned to it while it was starting. errors
      # here are transient -- the startup timeout (60s) handles workers
      # that genuinely fail to connect.
      #
      # workers do nothing until they are welcomed, so take every connection
      # that is waiting rather than one each time around
      pending <- flags[[1L]]
      while (pending) {

        conn <- tryCatch(
          socketAccept(
            server$socket,
            open     = "r+b",
            blocking = TRUE,
            timeout  = 30
          ),
          error = identity
        )

        if (!inherits(conn, "error")) {

          hello <- renv_socket_hello(conn, server)
          package <- if (is.list(hello)) hello$package
          id <- if (is.list(hello)) hello$worker

          if (is.character(package) && package %in% names(active)) {
            renv_socket_welcome(conn, server)
            reached <- TRUE
            active[[package]]$conn <- conn
            active[[package]]$pid <- hello$pid
          } else if (is.character(id) && id %in% names(pool)) {
            renv_socket_welcome(conn, server)
            reached <- TRUE
            worker <- pool[[id]]
            worker$conn <- conn
            worker$pid <- hello$pid
            if (!is.null(worker$request))
              worker <- renv_graph_install_pool_send(worker)
            pool[[worker$id]] <- worker
          } else {
            close(conn)
          }

        }

        pending <- socketSelect(list(server$socket), write = FALSE, timeout = 0)

      }

      # handle source worker results (the flags following the server's
      # correspond to conns)
      wflags <- flags[seq_along(conns) + 1L]
      for (pkg in names(conns)[wflags]) {

        if (is.null(active[[pkg]]))
          next

        data <- tryCatch(
          unserialize(active[[pkg]]$conn),
          error = identity
        )

        elapsed <- difftime(
          time1 = Sys.time(),
          time2 = active[[pkg]]$start,
          units = "auto"
        )

        result <- renv_graph_install_parse_result(data, elapsed)

        renv_graph_install_worker_cleanup(active[[pkg]])
        active[[pkg]] <- NULL
        complete(pkg, result)

        if (showstatus && length(active) > 0L)
          progress$update(names(active))

      }

      # handle binary worker results; a worker that exited (EOF) takes its
      # package with it and leaves the pool, to be replaced on demand
      pflags <- flags[seq_along(poolconns) + 1L + length(conns)]
      for (id in names(poolconns)[pflags]) {

        worker <- pool[[id]]
        pkg <- worker$package
        data <- tryCatch(unserialize(worker$conn), error = function(e) NULL)

        if (is.null(data)) {
          renv_graph_install_pool_close(worker)
          pool[[id]] <- NULL
        } else {
          worker$package <- NULL
          pool[[id]] <- worker
        }

        if (is.null(pkg))
          next

        elapsed <- difftime(
          time1 = Sys.time(),
          time2 = active[[pkg]]$start,
          units = "auto"
        )

        # the worker is responsible for load-testing the packages it installs
        result <- renv_graph_install_parse_result(data, elapsed)
        result$tested <- TRUE

        active[[pkg]] <- NULL
        complete(pkg, result)

        if (showstatus && length(active) > 0L)
          progress$update(names(active))

      }

    }

    # the pool is no longer needed once every binary has been handled
    for (worker in pool)
      renv_graph_install_pool_close(worker)
    pool <- list()

    # report installs that failed while workers were draining before
    # re-signaling, as the finalization error would otherwise hide them
    if (!is.null(aborted)) {
      renv_graph_install_errors(errors$data(), failed$data(), descriptions, external)
      stop(aborted)
    }

    # mark packages stuck due to failed dependencies
    stuck <- names(indegree)[indegree > 0L]
    stuck <- setdiff(stuck, failed$data())

    # of those, the packages downstream of a failed package were never
    # attempted, so remember them separately from the packages which failed
    # themselves. packages stuck for another reason (a dependency cycle)
    # aren't waiting on a failure, so they are not blocked (#2452)
    blocked <- c(blocked, renv_graph_blocked(revadj, failed$data(), stuck))

    for (pkg in stuck) failed$push(pkg)

  } else {

    # R < 4.0 fallback: wave-based, pipe-based collection
    waves <- renv_graph_waves(installdescs, external = external)

    remaining <- installnames

    if (showstatus && length(remaining) > 0L) {
      progress$reset("Installing", length(remaining))
      progress$update(remaining)
    }

    for (wave in waves) {

      wave <- setdiff(wave, failed$data())
      if (length(wave) == 0L)
        next

      wave <- sort(wave)

      # install packages cached since we last looked, before anything else
      for (pkg in wave) {
        if (cached(pkg)) {
          if (showstatus) progress$tick()
          remaining <- setdiff(remaining, pkg)
          if (showstatus && length(remaining) > 0L)
            progress$update(remaining)
        }
      }

      wave <- intersect(wave, remaining)

      # install binary packages in this wave synchronously first
      for (pkg in wave) {
        entry <- entries[[pkg]]
        if (!identical(entry$type, "binary"))
          next

        prepared <- catch(renv_graph_install_unpack_and_prepare(
          entry$record, "binary", staging, installdir
        ))
        if (inherits(prepared, "error")) {
          msg <- conditionMessage(prepared)
          if (showstatus) progress$clear()
          writef("- Failed to prepare '%s': %s", pkg, msg)
          errors$push(list(package = pkg, message = msg))
          failed$push(pkg)
          if (showstatus) progress$tick()
          remaining <- setdiff(remaining, pkg)
          if (showstatus && length(remaining) > 0L)
            progress$update(remaining)
          next
        }

        entry$prepared <- prepared
        entries[[pkg]] <- entry

        callbacks[[pkg]] <- renv_graph_install_backup(installdir, pkg)

        t0 <- Sys.time()
        result <- catch(renv_graph_install_binary(prepared))
        t1 <- Sys.time()
        elapsed <- difftime(t1, t0, units = "auto")

        if (showstatus) {
          progress$clear()
          progress$tick()
        }

        success <- !inherits(result, "error")
        output <- if (success) character() else conditionMessage(result)
        handle(pkg, list(success = success, output = output, elapsed = elapsed))
        remaining <- setdiff(remaining, pkg)
        if (showstatus && length(remaining) > 0L)
          progress$update(remaining)
      }

      # install source packages in this wave via worker processes
      sourcepkgs <- Filter(function(pkg) {
        entry <- entries[[pkg]]
        identical(entry$type, "source") && !(pkg %in% failed$data())
      }, wave)

      while (length(sourcepkgs) > 0L) {

        batch <- head(sourcepkgs, jobs)
        sourcepkgs <- tail(sourcepkgs, -length(batch))

        workers <- list()

        for (pkg in batch) {

          entry <- entries[[pkg]]
          prepared <- catch(renv_graph_install_unpack_and_prepare(
            entry$record, "source", staging, installdir
          ))
          if (inherits(prepared, "error")) {
            msg <- conditionMessage(prepared)
            if (showstatus) progress$clear()
            writef("- Failed to prepare '%s': %s", pkg, msg)
            errors$push(list(package = pkg, message = msg))
            failed$push(pkg)
            if (showstatus) progress$tick()
            remaining <- setdiff(remaining, pkg)
            if (showstatus && length(remaining) > 0L)
              progress$update(remaining)
            next
          }

          entry$prepared <- prepared
          entries[[pkg]] <- entry

          callbacks[[pkg]] <- renv_graph_install_backup(installdir, pkg)
          workers[[pkg]] <- renv_graph_install_launch(prepared)

        }

        for (pkg in names(workers)) {
          result <- renv_graph_install_collect(workers[[pkg]])
          if (showstatus) {
            progress$clear()
            progress$tick()
          }
          handle(pkg, result)
          remaining <- setdiff(remaining, pkg)
          if (showstatus && length(remaining) > 0L)
            progress$update(remaining)
        }

      }

    }

  }

  # migrate staged packages into real library;
  # if transactional and there were failures, skip migration entirely
  # (the staging directory is cleaned up by defer, leaving the real
  # library unchanged for a clean rollback)
  trash <- NULL
  transactional <- config$install.transactional()
  rolledback <- staged && transactional && !failed$empty()
  if (staged && length(all) > 0L && !rolledback) {

    stagepaths <- file.path(templib, names(all))
    stagepaths <- stagepaths[file.exists(stagepaths)]
    targets <- file.path(library, basename(stagepaths))

    # move old installations into a single trash directory so they
    # can be cleaned up in one pass after reporting success, rather
    # than running a recursive unlink per package during migration
    trash <- tempfile("renv-trash-", tmpdir = library)
    dir.create(trash)

    for (target in targets) {
      if (renv_file_exists(target)) {
        ok <- file.rename(target, file.path(trash, basename(target)))
        if (!ok) unlink(target, recursive = TRUE)
      } else if (renv_file_broken(target)) {
        renv_file_remove(target)
      }
    }

    names(targets) <- stagepaths
    enumerate(targets, renv_file_move)

    # clear filebacked cache entries
    descpaths <- file.path(targets, "DESCRIPTION")
    renv_filebacked_clear("renv_description_read", descpaths)
    renv_filebacked_clear("renv_hash_description", descpaths)
  }

  # packages discarded by a transactional rollback never reached the library;
  # don't report them as installed, but tell the caller what was discarded;
  # see renv_graph_install_failed() (#2380)
  n <- length(all)
  if (rolledback && n > 0L) {
    writef("Rolled back installation of %s due to errors.", nplural("package", n))
    all <- structure(list(), rolledback = names(all))
  } else if (n > 0L) {
    fmt <- "Successfully installed %s in %s."
    elapsed <- timer$tick()
    writef(fmt, nplural("package", n), renv_difftime_format(elapsed))
  }

  # clean up old installations after reporting success
  if (!is.null(trash))
    unlink(trash, recursive = TRUE)

  # also report which packages failed, so callers can retry them differently
  # from packages that were merely rolled back; this includes dependencies
  # outside the requested set, e.g. excluded packages
  if (!failed$empty())
    attr(all, "failed") <- failed$data()

  # of those, the 'blocked' packages were never attempted, as one of their
  # dependencies failed; callers can retry them as originally requested (#2452)
  if (length(blocked))
    attr(all, "blocked") <- blocked

  # and why each package failed, so callers can say so in their own errors
  reasons <- renv_graph_install_reasons(errors$data(), failed$data(), descriptions, external)
  if (length(reasons))
    attr(all, "reasons") <- reasons

  # report errors
  renv_graph_install_errors(errors$data(), failed$data(), descriptions, external)

  # retain installed binaries for this session, without overwriting
  # another install's build of the same version in shared storage
  for (pkg in names(all)) {
    info <- attr(all[[pkg]], "download", exact = TRUE)
    if (is.null(info))
      next
    attr(all[[pkg]], "download") <- NULL
    if (identical(all[[pkg]]$Path, info$destfile)) {
      path <- tempfile("renv-binary-", fileext = fileext(info$destfile))
      moved <- catch(renv_file_move(info$destfile, path))
      all[[pkg]]$Path <- if (isTRUE(moved)) path
    }
  }

  invisible(all)

}

# find a valid cache entry for 'record', or NULL if the package can't be
# installed from the cache -- because the cache is disabled, the record isn't
# cacheable, the package was requested to be rebuilt, or no valid entry exists
renv_graph_install_cache_find <- function(record, project) {

  # a build cached after inspection may differ from the binary whose
  # dependencies and compilation requirements we checked
  if (!is.null(renv_graph_downloaded_binary(record)))
    return(NULL)

  cacheable <-
    renv_cache_config_enabled(project = project) &&
    renv_record_cacheable(record) &&
    !renv_restore_rebuild_required(record)

  if (!cacheable)
    return(NULL)

  path <- renv_cache_find(record)
  if (!renv_cache_package_validate(path))
    return(NULL)

  # CRAN and R-Forge can have builds of one version with different
  # dependencies. the cached build must agree with the selected one
  origin <- attr(record, "provenance", exact = TRUE)
  if (!is.null(origin) && "R-Forge" %in% names(getOption("repos"))) {
    compatible <- catch(renv_graph_dependencies_equal(record, renv_description_read(path)))
    if (!isTRUE(compatible))
      return(NULL)
  }

  path

}

# determine which of the requested 'packages' failed to install, given the
# result of renv_graph_install(). packages discarded by a transactional
# rollback didn't fail themselves; when only such packages are missing, the
# rollback was caused by something outside the requested set (for example, a
# dependency discovered during resolution), so report those failures instead
renv_graph_install_failed <- function(records, packages) {

  rolledback <- attr(records, "rolledback", exact = TRUE)
  failed <- setdiff(packages, c(names(records), rolledback))
  if (length(rolledback) && length(failed) == 0L)
    failed <- attr(records, "failed", exact = TRUE)

  failed

}

# describe, on one line, why the install that gave 'result' failed; the
# worker's whole output is reported by renv_graph_install_errors()
renv_graph_install_reason <- function(result) {

  if (result$success)
    return("install succeeded, but the package is not in the library")

  # R CMD INSTALL says what went wrong on lines starting with 'ERROR:'; a
  # worker that failed some other way (e.g. by exiting) has only one line
  output <- result$output
  reason <- sub("^ERROR:\\s*", "", grep("^ERROR:", output, value = TRUE))
  if (length(reason) == 0L && length(output) == 1L)
    reason <- output

  if (length(reason))
    return(paste("install failed:", paste(reason, collapse = "; ")))

  status <- attr(output, "status", exact = TRUE)
  if (is.null(status))
    return("install failed")

  sprintf("install failed [exit status %s]", format(status))

}

# the reason each failed package wasn't installed, as a list named by package
renv_graph_install_reasons <- function(errors, failed, descriptions, external = NULL) {

  # packages that failed directly
  reasons <- lapply(errors, `[[`, "message")
  names(reasons) <- map_chr(errors, `[[`, "package")

  # find packages skipped due to failed dependencies (not in errors themselves);
  # a package may have been waiting on a dependency it only reaches through
  # the packages in 'external', as in renv_graph_adjacency()
  skipped <- setdiff(failed, names(reasons))
  for (pkg in skipped) {
    deps <- renv_graph_build_deps(descriptions[[pkg]], external)
    deps_failed <- intersect(deps, failed)
    reasons[[pkg]] <- sprintf("dependency failed (%s)", paste(deps_failed, collapse = ", "))
  }

  reasons

}

renv_graph_install_errors <- function(errors, failed, descriptions, external = NULL) {

  if (length(errors) == 0L && length(failed) == 0L)
    return(invisible())

  reasons <- renv_graph_install_reasons(errors, failed, descriptions, external)
  messages <- sprintf("[%s]: %s", names(reasons), as.character(reasons))

  writef("")
  bulletin(
    "The following package(s) were not installed successfully:",
    messages,
    "You may need to manually download and install these packages."
  )

  # show worker diagnostics for failed installs
  for (item in errors) {

    output <- item$output
    if (is.null(output) || length(output) == 0L)
      next

    writef(header(item$package))
    writef(output)
    writef("")

  }

  invisible()

}

renv_graph_install_classify <- function(record) {

  # always inspect the archive or directory directly. The type attr
  # on a repository record reflects the `type` argument passed to
  # `available.packages()`, not the real contents of the downloaded
  # file -- which is wrong for Posit Package Manager "binary"
  # repositories, which serve binary packages at source-style URLs.
  renv_package_type(record$Path, quiet = TRUE)

}

renv_graph_install_needs_unpack <- function(record, type) {

  # RemoteSubdir means the package lives in a subdirectory of the
  # archive; we must extract to reach it
  subdir <- record$RemoteSubdir %||% ""
  if (nzchar(subdir))
    return(TRUE)

  # R CMD INSTALL handles tarballs of any compression itself (it unpacks
  # them with the internal tar), but .zip archives must be unpacked first
  archtype <- renv_archive_type(record$Path)
  if (!identical(archtype, "tar"))
    return(TRUE)

  # install.build requires an unpacked directory for R CMD build;
  # only relevant for source packages (binaries are already built)
  identical(type, "source") && identical(config$install.build(), TRUE)

}

renv_graph_install_unpack_and_prepare <- function(record, type, staging, library) {

  package <- record$Package
  path <- record$Path
  isarchive <- identical(renv_file_info(path)$isdir, FALSE)

  # binary archives are extracted, and any RemoteSubdir resolved, as part of
  # installation itself; see renv_graph_install_binary_worker()
  if (identical(type, "binary"))
    return(renv_graph_install_prepare(record, path, library, type, isarchive))

  # R CMD INSTALL handles source archives natively, so we only need to
  # unpack up front when the package is nested (RemoteSubdir), is a zip
  # archive, or needs pre-building
  if (isarchive && !renv_graph_install_needs_unpack(record, type)) {
    return(renv_graph_install_prepare(record, path, library, type, isarchive = TRUE))
  }

  # unpack archive or adjust path for RemoteSubdir
  subdir <- record$RemoteSubdir %||% ""
  if (isarchive) {
    # renv_package_unpack creates a temp dir scoped to this function's
    # caller (parent.frame()); move the result into the staging directory
    # so it persists after this function returns
    unpacked <- renv_package_unpack(package, path, subdir = subdir)
    dest <- file.path(staging, package)
    renv_file_move(unpacked, dest)
    path <- dest
  } else if (nzchar(subdir)) {
    path <- paste(c(path, subdir), collapse = "/")
  }

  # check whether we should pre-build
  path <- renv_install_package_impl_prebuild(record, path, quiet = TRUE)
  path <- renv_path_normalize(path, mustWork = TRUE)

  renv_graph_install_prepare(record, path, library, type, isarchive = FALSE)

}

renv_graph_install_prepare <- function(record, path, library, type, isarchive) {

  package <- record$Package

  if (identical(type, "binary")) {

    # binary directory: copy into library
    # binary archive: let the worker extract and move it into the library
    list(
      type    = "binary",
      method  = if (isarchive) "extract" else "copy",
      archive = if (isarchive) renv_archive_type(path),
      subdir  = record$RemoteSubdir %||% "",
      path    = path,
      library = library,
      package = package
    )

  } else {

    # R CMD INSTALL handles both archives and directories
    args <- c(
      "--vanilla",
      "CMD", "INSTALL", "--preclean", "--no-multiarch",
      if (config$install.keep.source()) "--with-keep.source" else "--without-keep.source",
      r_cmd_install_option(package, "configure.args", TRUE),
      r_cmd_install_option(package, "configure.vars", TRUE),
      r_cmd_install_option(package, c("install.opts", "INSTALL_opts"), FALSE),
      "-l", renv_shell_path(library),
      renv_shell_path(path)
    )

    command <- paste(renv_shell_path(R()), paste(args, collapse = " "))

    list(
      type    = "source",
      method  = "install",
      command = command,
      path    = path,
      library = library,
      package = package
    )

  }

}

renv_graph_install_launch <- function(prepared) {

  command <- paste(prepared$command, "2>&1")

  list(
    connection = renv_pipe_create(command),
    package    = prepared$package,
    start      = Sys.time()
  )

}

renv_graph_install_collect <- function(worker) {

  conn <- worker$connection

  # this blocks until the process exits (EOF on pipe);
  # if the pipe breaks, the exit status from close() is the real signal
  lines <- tryCatch(renv_pipe_readlines(conn), error = identity)
  if (inherits(lines, "error"))
    lines <- character()

  # close() on a pipe returns the process status: 0 on success,
  # non-zero on failure (encoding is platform-specific)
  status <- close(conn) %||% 0L
  elapsed <- difftime(Sys.time(), worker$start, units = "auto")

  list(
    success = identical(status, 0L),
    output  = lines,
    elapsed = elapsed
  )

}

# launch a worker process that builds a single source package
renv_graph_install_launch_socket <- function(prepared, server, workdir = tempdir()) {

  # merge stderr into stdout, as R CMD INSTALL writes its diagnostics
  # (including the reason an install failed) to stderr
  command <- paste(prepared$command, "2>&1")

  # on Windows, system() runs commands directly, so use cmd.exe for
  # redirection (see renv_pipe_create() for the extra pair of quotes)
  if (renv_platform_windows())
    command <- paste0("cmd.exe /c \"", command, "\"")

  # given a timeout, R runs the command in a process group of its own, and
  # passes the signals it receives on to that group; that is what lets a
  # build which has timed out be stopped as a whole (see
  # renv_graph_install_worker_stop()). the limit itself is enforced by the
  # parent, so this one only has to be too long to matter. Windows needs
  # none of this: there, R's child processes end along with R
  limit <- 0L
  if (renv_platform_unix() && is.finite(renv_graph_install_timeout()))
    limit <- 30L * 86400L

  install <- expr(
    suppressWarnings(system(!!command, intern = TRUE, timeout = !!limit))
  )

  package <- prepared$package

  # build a self-contained R script that:
  # 1. connects to the parent immediately and sends the package name (hello)
  # 2. installs the package, once the parent has answered
  # 3. sends the result on the same connection
  #
  # the persistent connection lets the parent detect worker death via
  # socketSelect() + EOF, without needing PID files or polling; the pid is
  # included so the parent can terminate a worker that has timed out
  code <- expr({

    main <- function() {

      # connect to the socket server created by the parent, and notify it
      # of the package we're installing
      connect <- !!renv_socket_client
      conn <- connect(
        port    = !!server$port,
        token   = !!server$token,
        reply   = !!server$reply,
        hello   = list(package = !!package, pid = Sys.getpid()),
        timeout = 60
      )
      on.exit(close(conn), add = TRUE)

      # install the package and send the result back;
      # on success 'output' is a character vector with a "status"
      # attribute; on error it's a condition object
      output <- tryCatch(
        !!install,
        error = identity
      )

      serialize(output, conn)

    }

    main()

  })

  script <- tempfile("renv-install-", tmpdir = workdir, fileext = ".R")
  writeLines(deparse(code), con = script)

  system2(
    command = R(),
    args    = c("--vanilla", "-s", "-f", renv_shell_path(script)),
    stdout  = FALSE,
    stderr  = FALSE,
    wait    = FALSE
  )

  now <- Sys.time()
  list(
    package  = package,
    start    = now,
    launched = now,
    conn     = NULL,
    script   = script
  )

}

# launch a persistent binary worker: it connects to the parent, announces
# its id (and pid, so the parent can terminate it on timeout), then installs
# (and load-tests) packages as requests arrive, until it is sent NULL or the
# parent goes away
renv_graph_install_pool_launch <- function(id, server, workdir) {

  # a binary whose dependencies are still being built can keep its worker
  # waiting for as long as those builds take, which is unbounded by default,
  # so the worker should only give up when the parent goes away (its socket
  # then closes). R documents that socket timeouts of up to 31 days are
  # portable, so use that rather than a timeout tied to the install
  timeout <- 30L * 86400L

  # the worker uses only base R and utils, including when updating renv or
  # running a development / embedded copy of renv, so the functions it
  # needs are embedded in the script
  code <- expr({

    main <- function() {

      connect <- !!renv_socket_client
      conn <- connect(
        port    = !!server$port,
        token   = !!server$token,
        reply   = !!server$reply,
        hello   = list(worker = !!id, pid = Sys.getpid()),
        timeout = !!timeout
      )
      on.exit(close(conn), add = TRUE)

      install <- !!renv_graph_install_binary_worker
      test <- !!renv_install_test_impl

      repeat {

        # NULL (or a closed connection) means the parent is done with us
        request <- tryCatch(unserialize(conn), error = function(e) NULL)
        if (is.null(request))
          break

        result <- tryCatch({
          install(request$prepared, request$copy, request$tar)
          if (!is.null(request$test))
            test(request$prepared$package, request$test)
          character()
        }, error = identity)

        serialize(result, conn)

      }

    }

    main()

  })

  script <- tempfile("renv-worker-", tmpdir = workdir, fileext = ".R")
  writeLines(deparse(code), con = script)

  system2(
    command = R(),
    args    = c("--vanilla", "-s", "-f", renv_shell_path(script)),
    stdout  = FALSE,
    stderr  = FALSE,
    wait    = FALSE
  )

  list(
    id       = id,
    conn     = NULL,
    package  = NULL,
    request  = NULL,
    script   = script,
    launched = Sys.time()
  )

}

# everything a binary worker needs to install, and load-test, 'prepared'
renv_graph_install_binary_request <- function(prepared) {
  list(
    prepared = prepared,
    copy     = config$copy.method(),
    tar      = renv_tar_exe(default = "internal"),
    test     = renv_install_test_spec(prepared$package)
  )
}

# send the worker its pending request. a write to a worker that has exited
# fails here, and the package is then failed when its connection reports EOF
renv_graph_install_pool_send <- function(worker) {

  status <- catch(serialize(worker$request, worker$conn))
  if (inherits(status, "error")) {
    dlog("graph", "failed to send request to binary worker %s: %s",
         worker$id, conditionMessage(status))
  }

  worker$request <- NULL
  worker

}

renv_graph_install_pool_close <- function(worker) {

  if (!is.null(worker$conn)) {

    # ask a live worker to exit; one that has already gone just fails here
    catch(serialize(NULL, worker$conn))

    tryCatch(
      close(worker$conn),
      error = function(e) {
        dlog("graph", "failed to close binary worker %s: %s",
             worker$id, conditionMessage(e))
      }
    )

  }

  # best effort: on Windows, an exiting worker may still hold its script
  # open, in which case it's removed along with the worker directory
  invisible(unlink(worker$script) == 0L)

}

renv_graph_install_worker_cleanup <- function(worker) {

  if (!is.null(worker$conn))
    tryCatch(
      close(worker$conn),
      error = function(e) {
        dlog("graph", "failed to close worker connection for '%s': %s",
             worker$package, conditionMessage(e))
      }
    )

  # best effort: on Windows, an exiting worker may still hold its script
  # open, in which case it's removed along with the worker directory
  invisible(unlink(worker$script) == 0L)

}

# each package may take at most this long (in seconds) to install; by
# default there is no limit, since large packages can legitimately take
# hours to build from source, and workers that die are detected through
# their socket closing rather than by a timeout (#2437)
renv_graph_install_timeout <- function() {

  timeout <- config$install.timeout() %||% Inf
  if (!is.finite(timeout) || timeout <= 0)
    timeout <- Inf

  timeout

}

# stop a source worker that has exceeded the install timeout, and wait for
# its build to end. the worker is interrupted, then terminated; it passes
# either signal on to the build (see renv_graph_install_launch_socket()), and
# an interrupted R CMD INSTALL removes what it had installed so far.
#
# the worker's connection tells us when the build has ended: it becomes
# readable once the worker reports, and the build's own processes inherit
# it, so it doesn't close while any of them is running.
#
# best effort: a worker that never connected has no known pid, and a build
# that ignores both signals is left running
renv_graph_install_worker_stop <- function(worker, grace = 10) {

  pid <- worker$pid
  if (is.null(pid))
    return(invisible(FALSE))

  for (signal in c(tools::SIGINT, tools::SIGTERM)) {

    status <- catch(renv_process_kill(pid, signal))
    if (inherits(status, "error")) {
      dlog("graph", "failed to signal worker process %s: %s",
           pid, conditionMessage(status))
      return(invisible(FALSE))
    }

    if (socketSelect(list(worker$conn), write = FALSE, timeout = grace))
      return(invisible(TRUE))

  }

  invisible(FALSE)

}

# terminate a binary worker that has exceeded the install timeout. this ends
# the worker's R process; a program it was running (tar, or a copy) is left
# to finish, and only ever writes to the worker's scratch directory. best
# effort: a worker that never connected has no known pid, and one that has
# already exited is just gone
renv_graph_install_worker_kill <- function(worker) {

  pid <- worker$pid
  if (is.null(pid))
    return(invisible(FALSE))

  status <- catch(renv_process_kill(pid))
  if (inherits(status, "error")) {
    dlog("graph", "failed to terminate worker process %s: %s",
         pid, conditionMessage(status))
    return(invisible(FALSE))
  }

  invisible(TRUE)

}

renv_graph_install_workdir_remove <- function(workdir) {

  if (unlink(workdir, recursive = TRUE) == 0L)
    return(invisible(TRUE))
  else if (!renv_platform_windows())
    return(invisible(FALSE))

  # On Windows, R can still have its input script open after sending the
  # result. Retry briefly while workers finish exiting, but don't wait
  # indefinitely for a failed or unresponsive worker.
  for (attempt in 1:100) {
    Sys.sleep(0.05)
    if (unlink(workdir, recursive = TRUE) == 0L)
      return(invisible(TRUE))
  }

  invisible(FALSE)

}

renv_graph_install_parse_result <- function(data, elapsed) {

  # NULL means the worker died before sending a result
  if (is.null(data)) {
    return(list(
      success = FALSE,
      output  = "worker process exited unexpectedly",
      elapsed = elapsed
    ))
  }

  # a binary worker reports a failed load test separately from a failed
  # install: the package is in place, but can't be finalized
  if (inherits(data, "renv_install_test_error")) {
    return(list(
      success = TRUE,
      output  = character(),
      elapsed = elapsed,
      error   = data
    ))
  }

  # an error object means extraction / copying or system() itself failed
  if (inherits(data, "error")) {
    return(list(
      success = FALSE,
      output  = conditionMessage(data),
      elapsed = elapsed
    ))
  }

  # otherwise, data is the character vector from system(intern = TRUE);
  # the exit code lives in attr(data, "status")
  status <- as.integer(attr(data, "status") %||% 0L)

  list(
    success = identical(status, 0L),
    output  = data,
    elapsed = elapsed
  )

}

renv_graph_install_backup <- function(installdir, pkg) {
  installpath <- file.path(installdir, pkg)
  callback <- renv_file_backup(installpath)
  if (renv_file_broken(installpath))
    renv_file_remove(installpath)
  callback
}

renv_graph_install_binary <- function(prepared) {
  copy <- config$copy.method()
  tar <- renv_tar_exe(default = "internal")
  renv_graph_install_binary_worker(prepared, copy, tar)
}

# This function is embedded in worker scripts: keep it self-contained, with
# no references to the renv namespace or parent process state. It mirrors
# renv_package_unpack() and renv_file_copy_dir() using only base R.
renv_graph_install_binary_worker <- function(prepared, copy, tar) {

  path <- prepared$path
  package <- prepared$package
  subdir <- prepared$subdir
  target <- file.path(prepared$library, package)

  # work within the library so that the final rename stays on one
  # filesystem; the temporary directory may be a small tmpfs.
  #
  # this adds the scratch directory to every extracted path, which matters on
  # Windows, where R's internal unzip and untar can't write paths longer than
  # MAX_PATH. staged installs (the default) keep the library path short, so a
  # shorter scratch location is deliberately not provided: a library path long
  # enough to hit the limit here is close to hitting it when loading packages
  scratch <- tempfile(".renv-install-", tmpdir = prepared$library)
  dir.create(scratch)
  on.exit(unlink(scratch, recursive = TRUE), add = TRUE)

  if (identical(prepared$method, "extract")) {

    unpackdir <- file.path(scratch, "unpack")
    dir.create(unpackdir)

    status <- if (identical(prepared$archive, "zip")) {
      # unzip() warns rather than errors when extraction fails
      status <- tryCatch(utils::unzip(path, exdir = unpackdir), condition = identity)
      if (inherits(status, "condition"))
        conditionMessage(status)
    } else if (identical(prepared$archive, "tar")) {
      # the internal tar warns about global PAX headers
      status <- suppressWarnings(utils::untar(path, exdir = unpackdir, tar = tar))
      if (!identical(status, 0L))
        paste("exit status", status)
    } else {
      "unsupported archive type"
    }

    if (is.character(status)) {
      fmt <- "failed to decompress '%s' [%s]"
      stop(sprintf(fmt, basename(path), status), call. = FALSE)
    }

    # locate the package's DESCRIPTION file: at the expected location, within
    # the RemoteSubdir, or as the shallowest one; otherwise accept an archive
    # re-packed so that the package is at the top level
    files <- list.files(
      unpackdir,
      pattern = "^DESCRIPTION$",
      recursive = TRUE,
      all.files = TRUE
    )

    # a DESCRIPTION at the archive root has no package directory to move
    files <- grep("/DESCRIPTION$", files, value = TRUE)

    expected <- file.path(package, "DESCRIPTION")
    matches <- if (!nzchar(subdir) && expected %in% files) {
      expected
    } else if (nzchar(subdir)) {
      pattern <- sprintf("(?:^|/)\\Q%s\\E/DESCRIPTION$", subdir)
      grep(pattern, files, perl = TRUE, value = TRUE)
    } else {
      files[nchar(files) == min(c(nchar(files), Inf))]
    }

    if (length(matches) != 1L)
      matches <- grep("^[^/]+/DESCRIPTION$", files, value = TRUE)

    if (length(matches) != 1L) {
      fmt <- "couldn't find DESCRIPTION file for package '%s' in archive '%s'"
      stop(sprintf(fmt, package, path), call. = FALSE)
    }

    source <- file.path(unpackdir, dirname(matches))

  } else {

    # copy the package directory into the scratch directory with the
    # configured copy method, treating warnings as failures
    if (nzchar(subdir))
      path <- file.path(path, subdir)

    source <- file.path(scratch, package)
    method <- if (is.function(copy)) "custom" else tolower(copy)
    if (!method %in% c("custom", "r", "cp", "rsync", "robocopy"))
      method <- if (.Platform$OS.type == "windows") "robocopy" else "cp"

    if (identical(method, "custom")) {

      status <- tryCatch(copy(path, source), warning = identity, error = identity)
      if (inherits(status, "condition"))
        stop(conditionMessage(status), call. = FALSE)

    } else if (identical(method, "r")) {

      # R copies the directory to a sub-directory of the requested folder
      status <- tryCatch(
        file.copy(path, scratch, recursive = TRUE, copy.mode = TRUE, copy.date = TRUE),
        warning = identity
      )

      if (inherits(status, "condition"))
        stop(conditionMessage(status), call. = FALSE)
      else if (!all(status))
        stop(sprintf("failed to copy '%s' to '%s'", path, scratch), call. = FALSE)

      source <- file.path(scratch, basename(path))

    } else {

      from <- path.expand(path)
      to <- path.expand(source)
      args <- switch(
        method,
        cp = c("-PR", shQuote(sub("/*$", "/", from)), shQuote(to)),
        rsync = c(
          if (Sys.info()[["sysname"]] == "Darwin") "-aAX" else "-a",
          shQuote(sub("/*$", "/", from)),
          shQuote(to)
        ),
        robocopy = c("/E", "/Z", "/R:5", "/W:10", shQuote(from), shQuote(to))
      )

      output <- suppressWarnings(system2(method, args, stdout = TRUE, stderr = TRUE))
      status <- attr(output, "status")
      success <- if (identical(method, "robocopy")) 0:7 else 0L
      if (!is.null(status) && !status %in% success) {
        header <- sprintf("error copying directory [error code %i]", status)
        stop(paste(c(header, output), collapse = "\n"), call. = FALSE)
      }

    }

  }

  # a copy method may return without producing the package directory
  if (!dir.exists(source)) {
    fmt <- "failed to move package to '%s' [no package directory at '%s']"
    stop(sprintf(fmt, target, source), call. = FALSE)
  }

  # move the package into place; on Windows, file.rename() can fail
  # transiently while antivirus software scans the new files (#2156), so
  # retry there; elsewhere, failures are permanent
  status <- tryCatch(file.rename(source, target), condition = identity)
  retries <- if (.Platform$OS.type == "windows") 60L else 0L
  for (attempt in seq_len(retries)) {
    if (identical(status, TRUE))
      break
    Sys.sleep(1)
    status <- tryCatch(file.rename(source, target), condition = identity)
  }

  if (!identical(status, TRUE)) {
    reason <- if (inherits(status, "condition"))
      conditionMessage(status)
    else
      "unknown error"
    stop(sprintf("failed to move package to '%s' [%s]", target, reason), call. = FALSE)
  }

  invisible(target)

}

renv_graph_install_finalize <- function(record,
                                        prepared,
                                        library,
                                        project,
                                        linkable,
                                        test = TRUE)
{

  package <- record$Package
  installpath <- file.path(library, package)

  # test loading; R CMD INSTALL already tests source packages, and binary
  # workers test what they install, so this is only needed for binaries
  # installed in-process
  if (test && identical(prepared$type, "binary"))
    renv_install_test(package)

  # augment package metadata
  renv_package_augment(installpath, record)

  # synchronize with cache
  if (renv_cache_config_enabled(project = project))
    renv_cache_synchronize(record, linkable = linkable)

}
