
# an explicitly-requested package type in a call to 'install()'
the$install_pkg_type <- NULL

# an explicitly-requested dependencies field in a call to 'install()'
the$install_dependency_fields <- NULL

# the formatted width of installation steps printed to the console
the$install_step_width <- 40L

#' Install packages
#'
#' @description
#' Install one or more \R packages, from a variety of remote sources.
#' `install()` uses the same machinery as [restore()] (i.e. it uses cached
#' packages where possible) but it does not respect the lockfile, instead
#' installing the latest versions available from CRAN.
#'
#' See `vignette("package-install")` for more details.
#'
#' # Missing dependencies
#'
#' If R-Forge isn't in `getOption("repos")`, a request such as
#' `install("R-Forge::mypkg")` can find the package only after renv has
#' finished resolving dependencies. To include R-Forge during resolution,
#' supply it in `repos` for the call.
#'
#' ```
#' repos <- c(getOption("repos"), "R-Forge" = "https://R-Forge.R-project.org")
#' renv::install("R-Forge::mypkg", repos = repos)
#' ```
#'
#' If repositories provide different builds under the same package name
#' and version, a cached build can have different dependencies. To install
#' a specific source archive, pass its path to `install()` with `rebuild = TRUE`.
#'
#' If no repository lists the requested version of a package and renv
#' can't read its `DESCRIPTION` while planning the installation, a later
#' download may still succeed. The binary may then install without the
#' dependencies it needs to load. To have renv read the dependencies from
#' the package itself, download the archive and pass its path to `install()`.
#'
#' # `Remotes`
#'
#' `install()` (called without arguments) will respect the `Remotes` field
#' of the `DESCRIPTION` file (if present). This allows you to specify places
#' to install a package other than the latest version from CRAN.
#' See <https://remotes.r-lib.org/articles/dependencies.html> for details.
#'
#' Remotes can optionally be prefixed with a package name and `=`, to
#' explicitly associate a package name with a remote specification. For
#' example:
#'
#' ```
#' Remotes: mypkg=user/repo
#' ```
#'
#' This is most useful when the package name cannot be inferred from the
#' remote (e.g. when the repository name differs from the package name).
#'
#' # Bioconductor
#'
#' Packages from Bioconductor can be installed by using the `bioc::` prefix.
#' For example,
#'
#' ```
#' renv::install("bioc::Biobase")
#' ```
#'
#' will install the latest-available version of Biobase from Bioconductor.
#'
#' A package requested by name alone, such as `"Biobase"`, or needed by
#' another package, is also installed from Bioconductor when neither the
#' active repositories nor the cellar provide it but Bioconductor does.
#' Bioconductor is then used for the rest of that installation, as it would
#' be for `"bioc::Biobase"`. Set the `bioconductor.enabled` project setting
#' to `FALSE` to turn this off; see [settings] for details.
#'
#' renv includes a list of the packages in each Bioconductor release, from
#' 3.8 to the newest release when renv was built, and uses it to tell that
#' Bioconductor doesn't have a package without installing BiocManager. The
#' list is used when the Bioconductor release can be told without
#' BiocManager: from the `bioconductor.version` project setting, an installed
#' BiocVersion package, or the version of R, when that version of R will have
#' no more Bioconductor releases.
#'
#' renv depends on BiocManager for the installation of packages from
#' Bioconductor. If BiocManager is not available, renv will attempt to
#' automatically install it before fulfilling the installation request.
#'
#' @inherit renv-params
#'
#' @param include Packages which should be installed. `include` can
#'   occasionally be useful when you'd like to call `renv::install()` with
#'   no arguments, but restrict package installation to only some subset
#'   of dependencies in the project.
#'
#' @param exclude Packages which should not be installed. `exclude` is useful
#'   when using `renv::install()` to install all dependencies in a project,
#'   except for a specific set of packages. An excluded package is also left
#'   out when it is an optional dependency of a package being installed, e.g.
#'   a package in `Suggests` that the `dependencies` argument would otherwise
#'   install. A package which is required by a package being installed (in
#'   its `Depends`, `Imports` or `LinkingTo`) is installed even when it is
#'   excluded.
#'
#' @param verbose Boolean; report output from `R CMD build` and `R CMD INSTALL`
#'   during installation? When `NULL` (the default), the value of `config$install.verbose()`
#'   will be used. When `FALSE`, installation output will be emitted only if
#'   a package fails to install.
#'
#' @param transactional Whether or not to use a 'transactional' package
#'   installation. See **Transactional Restore** in [renv::restore()] for
#'   more details. When `NULL` (the default), the value of the
#'   `install.transactional` [`config`] option will be used.
#'
#' @param lock Boolean; update the `renv.lock` lockfile after the successful
#'   installation of the requested packages?
#'
#' @return A named list of package records which were installed by renv.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' # install the latest version of 'digest'
#' renv::install("digest")
#'
#' # install an old version of 'digest' (using archives)
#' renv::install("digest@@0.6.18")
#'
#' # install 'digest' from GitHub (latest dev. version)
#' renv::install("eddelbuettel/digest")
#'
#' # install a package from GitHub, using specific commit
#' renv::install("eddelbuettel/digest@@df55b00bff33e945246eff2586717452e635032f")
#'
#' # install a package from Bioconductor
#' # (note: requires the BiocManager package)
#' renv::install("bioc::Biobase")
#'
#' # install a package from a subdirectory of a GitHub repo
#' renv::install("username/repo:subdir")
#'
#' # install a package, specifying path explicitly
#' renv::install("~/path/to/package")
#'
#' # install packages as declared in the project DESCRIPTION file
#' renv::install()
#'
#' }
install <- function(packages = NULL,
                    ...,
                    include       = NULL,
                    exclude       = NULL,
                    library       = NULL,
                    type          = NULL,
                    rebuild       = FALSE,
                    repos         = NULL,
                    prompt        = interactive(),
                    dependencies  = NULL,
                    verbose       = NULL,
                    transactional = NULL,
                    lock          = FALSE,
                    project       = NULL)
{
  renv_consent_check()
  renv_scope_error_handler()
  renv_install_preamble(type = type)

  # allow user to provide additional package names as part of '...'
  if (!missing(...)) {
    dots <- list(...)
    names(dots) <- names(dots) %||% rep.int("", length(dots))
    packages <- c(packages, dots[!nzchar(names(dots))])
  }

  project <- renv_project_resolve(project)
  renv_project_lock(project = project)
  renv_scope_verbose_if(prompt)

  # handle 'dependencies'; only override the binding when the user explicitly
  # passes a value, so that renv_dependencies_discover_description_fields()
  # can still add Suggests for the project DESCRIPTION by default
  if (!is.null(dependencies)) {
    fields <- renv_dependencies_fields(dependencies, project = project)
    renv_scope_binding(the, "install_dependency_fields", fields)
  }

  # handle 'verbose'
  verbose <- verbose %||% config$install.verbose()
  renv_scope_options(renv.config.install.verbose = verbose)

  # handle 'transactional'
  transactional <- transactional %||% config$install.transactional()
  renv_scope_options(renv.config.install.transactional = transactional)

  # set up library paths
  libpaths <- renv_libpaths_resolve(library)
  renv_scope_libpaths(libpaths)

  # check for explicitly-provided type -- we handle this specially for PPM
  if (!is.null(type)) {
    renv_scope_binding(the, "install_pkg_type", type)
    renv_scope_options(pkgType = type)
  }

  # override repositories if requested
  repos <- repos %||% config$repos.override()
  if (length(repos))
    renv_scope_options(repos = repos)

  # if users have requested the use of pak, delegate there
  if (config$pak.enabled() && !recursing()) {

    renv_pak_init(project = project)
    result <- renv_pak_install(
      packages = packages,
      include  = include,
      exclude  = exclude,
      library  = libpaths,
      type     = type,
      rebuild  = rebuild,
      prompt   = prompt,
      project  = project
    )

    if (lock) {
      renv_install_lock(
        packages = renv_pak_installed(result),
        libpaths = libpaths,
        exclude  = exclude,
        project  = project
      )
    }

    return(invisible(result))

  }

  renv_install_packages(
    packages = packages,
    libpaths = libpaths,
    project  = project,
    rebuild  = rebuild,
    prompt   = prompt,
    lock     = lock,
    include  = include,
    exclude  = exclude
  )

}

# The native installer shared by install() and update(). Only update()
# restricts which versions of dependencies may be installed.
renv_install_packages <- function(packages,
                                  libpaths,
                                  project,
                                  rebuild,
                                  prompt,
                                  lock,
                                  include = NULL,
                                  exclude = NULL,
                                  validate = NULL)
{
  # share clones of git remotes across the steps of this install
  renv_scope_git_clones()

  # resolve remotes from explicitly-requested packages
  remotes <- if (length(packages)) {
    remotes <- map(packages, renv_remotes_resolve)
    names(remotes) <- map_chr(remotes, `[[`, "Package")
    remotes
  }

  # figure out which packages we should install
  packages <- names(remotes) %||% renv_snapshot_dependencies(project, dev = TRUE)

  # apply ignored.packages setting when auto-discovering
  if (is.null(remotes)) {
    ignored <- renv_project_ignored_packages(project)
    packages <- setdiff(packages, ignored)
  }

  # apply exclude parameter
  if (length(exclude))
    packages <- setdiff(packages, exclude)

  # apply include parameter
  if (length(include))
    packages <- intersect(packages, include)

  if (empty(packages)) {
    writef("- There are no packages to install.")
    return(invisible(list()))
  }

  # add bioconductor packages if necessary; scope bioconductor repos
  # so they're available for transitive dependency resolution in graph_init
  if (renv_bioconductor_enabled(project = project) && renv_bioconductor_required(remotes)) {
    renv_scope_bioconductor(project = project)
    bioc <- c("BiocManager", "BiocVersion")
    packages <- unique(c(packages, bioc))
  }

  # don't update renv unless it was explicitly requested
  if (!"renv" %in% names(remotes))
    packages <- setdiff(packages, "renv")

  # start building a list of records; they should be resolved this priority:
  #
  # 1. explicit requests from the user
  # 2. remotes declarations from the DESCRIPTION file
  # 3. existing version in library, if any
  # 4. fallback to package repositories
  #
  # we overlay 1 and 2 here, and then do 3 and 4 dynamically if required
  # during the retrieve + install stages
  records <- overlay(renv_project_remotes(project), remotes)

  # run install preflight checks
  if (!renv_install_preflight(project, libpaths, records))
    cancel_if(prompt && !proceed())

  # we're now ready to start installation; the dependency graph resolves
  # dependencies below, so legacy retrieval must not crawl them again
  renv_scope_restore(
    project   = project,
    library   = renv_libpaths_active(),
    packages  = names(remotes),
    records   = records,
    rebuild   = rebuild,
    recursive = FALSE
  )

  # build the dependency graph, including transitive dependencies
  descriptions <- renv_graph_init(
    packages,
    records     = records,
    project     = project,
    reuse       = TRUE,
    excluded    = exclude,
    biocmanager = TRUE
  )
  if (empty(descriptions)) {
    writef("- There are no packages to install.")
    return(invisible(list()))
  }

  # filter out packages that are already correctly installed so
  # the report only lists packages that will actually be installed;
  # renv_graph_install performs the same filtering internally
  library <- renv_libpaths_active()
  requirements <- renv_graph_requirements(descriptions, project = project)
  needed <- Filter(function(pkg) {
    renv_graph_needs_update(pkg, descriptions[[pkg]], requirements)
  }, names(descriptions))

  if (!is.null(validate))
    descriptions[needed] <- validate(descriptions[needed], requirements)

  if (empty(needed)) {
    writef("- All packages are already installed.")
    return(invisible(list()))
  }

  # report which of the resolved packages will be built from source; this
  # has to wait until dependencies are resolved, as compiled dependencies
  # of the requested packages are just as likely to need a toolchain
  if (!renv_install_preflight_binaries(descriptions[needed], project))
    cancel_if(prompt && !proceed())

  if (prompt || renv_verbose()) {
    renv_install_report(descriptions[needed], library = library)
    cancel_if(prompt && !proceed())
  }

  # check for system requirements using pre-fetched descriptions
  if (config$sysreqs.check(default = renv_platform_linux())) {
    sysreqs <- map(descriptions, function(desc) desc[["SystemRequirements"]] %||% "")
    renv_sysreqs_check(sysreqs, prompt = prompt)
  }

  # download and install packages in dependency-wave order
  records <- renv_graph_install(descriptions)

  # if any requested packages failed to install, signal an error
  # (this preserves the old behavior where install("nonexistent") errors);
  # check only the packages that needed installing, rather than whether
  # some version is installed, as a failed or rolled-back install leaves
  # the old version in place (#2384). packages whose resolution failed
  # (e.g. incompatible R version) are always checked
  requested <- names(remotes) %||% packages
  expected <- Filter(function(pkg) {
    pkg %in% needed || isTRUE(attr(descriptions[[pkg]], "resolution_failed"))
  }, intersect(requested, names(descriptions)))

  # A retained root may still need a missing dependency repaired, even
  # when there was no root to install or roll back.
  failures <- attr(records, "failed", exact = TRUE)
  if (length(failures)) {
    retained <- setdiff(requested, needed)
    required <- renv_graph_deps_expand(retained, descriptions)
    expected <- union(expected, intersect(required, failures))
  }

  failed <- renv_graph_install_failed(records, expected)
  if (length(failed)) {
    recorded <- attr(records, "reasons", exact = TRUE)
    reasons <- vapply(failed, function(pkg) {
      attr(descriptions[[pkg]], "resolution_error") %||% recorded[[pkg]] %||% ""
    }, character(1L))
    lines <- ifelse(
      nzchar(reasons),
      sprintf("- %s: %s", failed, reasons),
      sprintf("- %s", failed)
    )
    message <- paste(c("package installation failed", lines), collapse = "\n")
    stop(simpleError(message, sys.call(sys.parent())))
  }

  # check loaded packages and inform user if out-of-sync
  renv_install_postamble(names(records))

  # update lockfile if requested
  if (lock) {
    renv_install_lock(
      packages = names(records),
      libpaths = libpaths,
      exclude  = exclude,
      project  = project
    )
  }

  invisible(records)
}

# update the project lockfile with the records of the given packages, which
# were just installed, and of the packages they depend on
renv_install_lock <- function(packages, libpaths, exclude, project) {

  if (empty(packages))
    return(invisible(NULL))

  # avoid next automatic snapshot
  renv_snapshot_auto_suppress_next()

  # re-compute the records, to ensure they're normalized in the same
  # way as they might be in snapshot()
  # https://github.com/rstudio/renv/issues/1828
  updates <- renv_lockfile_create(
    project  = project,
    libpaths = libpaths,
    packages = packages,
    exclude  = exclude,
    prompt   = FALSE,
    force    = TRUE
  )

  # overlay these records onto the existing lockfile
  lockfile <- renv_lockfile_load(project = project)
  lockfile <- renv_lockfile_modify(lockfile, renv_lockfile_records(updates))
  renv_lockfile_save(lockfile, project = project)

  invisible(NULL)

}

renv_install_impl <- function(records) {

  staged <- renv_config_install_staged()

  writef(header("Installing packages"))

  if (staged)
    renv_install_staged(records)
  else
    renv_install_default(records)

  invisible(TRUE)

}

renv_install_staged <- function(records) {

  # get current libpaths
  libpaths <- renv_libpaths_all()

  # set up a dummy library path for installation
  templib <- renv_install_staged_library_path()
  defer(unlink(templib, recursive = TRUE))
  renv_scope_libpaths(c(templib, libpaths))

  # perform the install
  renv_install_default(records)

  # migrate packages into true library
  library <- nth(libpaths, 1L)
  sources <- list.files(templib, full.names = TRUE)
  targets <- file.path(library, basename(sources))
  names(targets) <- sources
  enumerate(targets, renv_file_move, overwrite = TRUE)

  # clear filebacked cache entries
  descpaths <- file.path(targets, "DESCRIPTION")
  renv_filebacked_clear("renv_description_read", descpaths)
  renv_filebacked_clear("renv_hash_description", descpaths)

  invisible(targets)

}

renv_install_staged_library_path_impl <- function() {

  # get current library path
  libpath <- renv_libpaths_active()

  # retrieve current project, library path
  stagedlib <- local({

    # allow user configuration of staged library location
    override <- Sys.getenv("RENV_PATHS_LIBRARY_STAGING", unset = NA)
    if (!is.na(override))
      return(override)

    # keep staging with the project library, even when it is relocated;
    # use its root to avoid the longer R version and platform suffixes
    project <- renv_project_get(default = NULL)
    if (!is.null(project) && renv_path_same(libpath, renv_paths_library(project = project)))
      return(file.path(renv_paths_library_root(project), ".renv-staging"))

    # otherwise, stage within the actual destination library
    file.path(libpath, ".renv")

  })

  # attempt to create it
  ok <- catch(ensure_directory(stagedlib))
  if (inherits(ok, "error"))
    return(tempfile("renv-staging-"))

  # resolve a unique staging directory in this path
  # we want to keep paths short just in case; it's easy to blow up the
  # path length limit (hence we don't use tempfile below)
  for (i in 1:100) {
    path <- file.path(stagedlib, i)
    if (dir.create(path, showWarnings = FALSE))
      return(path)
  }

  # all else fails, use tempfile
  tempfile("renv-staging-")

}

# NOTE: on Windows, installing packages into very long paths
# can fail, as R's internal unzip utility does not handle
# long Windows paths well. in addition, an renv project's
# library path tends to be long, exasperating the issue.
# for that reason, we try to use a shorter staging directory
#
# part of the challenge here is that the R temporary directory
# and R library path might reside on different mounts, and so
# we may want to try and avoid installing on one mount and then
# copying to another mount (as that could be slow).
#
# staging within the library root also keeps temporary installs out of
# the project directory when the library has been moved elsewhere, e.g.
# to avoid a network share or a directory managed by OneDrive
renv_install_staged_library_path <- function() {

  # compute path
  path <- renv_install_staged_library_path_impl()

  # create library directory
  ensure_directory(path)

  # try to make sure it has the same permissions as the library itself
  if (!renv_platform_windows()) {
    libpath <- renv_libpaths_active()
    umask <- Sys.umask("0")
    defer(Sys.umask(umask))
    info <- renv_file_info(libpath)
    Sys.chmod(path, info$mode)
  }

  # return the created path
  return(path)

}

renv_install_default <- function(records) {
  state <- renv_restore_state()
  handler <- state$handler

  for (record in records) {
    package <- record$Package
    handler(package, renv_install_package(record))
  }
}

renv_install_package <- function(record) {

  # get active project (if any)
  state <- renv_restore_state()
  project <- state$project

  # figure out whether we can use the cache during install
  # use library path recorded in restore state as staged installs will have
  # mutated the library path, placing a staging library at the front
  library <- renv_restore_state("library")
  linkable <- renv_cache_linkable(project = project, library = library)
  linker <- if (linkable) renv_file_link else renv_file_copy

  cacheable <-
    renv_cache_config_enabled(project = project) &&
    renv_record_cacheable(record) &&
    !renv_restore_rebuild_required(record)

  if (cacheable) {

    # check for cache entry and install if there
    path <- renv_cache_find(record)
    if (renv_cache_package_validate(path))
      return(renv_install_package_cache(record, path, linker))

  }

  # install the package
  before <- Sys.time()
  withCallingHandlers(
    renv_install_package_impl(record),
    error = function(e) renv_install_step_error(record)
  )
  after <- Sys.time()

  path <- record$Path
  type <- renv_package_type(path, quiet = TRUE)
  feedback <- renv_install_package_feedback(path, type)


  # link into cache
  if (renv_cache_config_enabled(project = project)) {
    cached <- renv_cache_synchronize(record, linkable = linkable)
    if (cached)
      feedback <- paste(feedback, "and cached")
  }

  elapsed <- difftime(after, before, units = "auto")
  renv_install_step_ok(feedback, record, elapsed = elapsed)

  invisible()

}

renv_install_package_feedback <- function(path, type) {

  if (identical(type, "source"))
    return("built from source")

  if (renv_file_type(path, symlinks = FALSE) == "directory")
    return("copied local binary")

  "installed binary"

}

renv_install_package_cache <- function(record, cache, linker) {

  if (renv_install_package_cache_skip(record, cache))
    return(TRUE)

  library <- renv_libpaths_active()
  target <- file.path(library, record[["Package"]])

  # back up the previous installation if needed
  callback <- renv_file_backup(target)
  defer(callback())

  before <- Sys.time()
  linker(cache, target)
  after <- Sys.time()

  type <- case(
    identical(linker, renv_file_copy) ~ "copied from cache",
    identical(linker, renv_file_link) ~ "linked from cache"
  )

  elapsed <- difftime(after, before, units = "auto")
  renv_install_step_ok(type, record, elapsed = elapsed)

  return(TRUE)

}

renv_install_package_cache_skip <- function(record, cache) {

  # don't skip if installation was explicitly requested
  if (record$Package %in% renv_restore_state("packages"))
    return(FALSE)

  # check for matching cache + target paths
  library <- renv_restore_state("library") %||% renv_libpaths_active()
  target <- file.path(library, record$Package)

  renv_file_same(cache, target)

}

renv_install_package_impl_prebuild <- function(record, path, quiet) {

  # check whether user wants us to build before install
  if (!identical(config$install.build(), TRUE))
    return(path)

  # if this package already appears to be built, nothing to do
  if (renv_package_built(path))
    return(path)

  # if this is an archive, we'll need to unpack it first
  info <- renv_file_info(path)
  if (identical(info$isdir, FALSE)) {

    # find the package directory
    files <- renv_archive_list(path)
    descpath <- grep("(?:^|/)DESCRIPTION$", files, value = TRUE)
    pkgpath <- dirname(descpath)[nchar(descpath) == min(nchar(descpath))]

    # extract to temporary directory
    exdir <- tempfile("renv-build-")
    ensure_directory(exdir)
    renv_archive_decompress(path, exdir = exdir)

    # update path to package
    path <- file.path(exdir, pkgpath)

    # and ensure we build in this directory
    renv_scope_wd(path)

  }

  # if this package depends on a VignetteBuilder that is not installed,
  # then we can't proceed
  descpath <- file.path(path, "DESCRIPTION")
  desc <- renv_description_read(descpath)
  builder <- desc[["VignetteBuilder"]]
  if (!is.null(builder) && !renv_package_installed(builder)) {
    fmt <- "Skipping package build: vignette builder '%s' is not installed"
    writef(fmt, builder)
    return(path)
  }

  before <- Sys.time()
  package <- record$Package
  newpath <- r_cmd_build(package, path)
  after <- Sys.time()

  newpath

}

renv_install_package_impl <- function(record, quiet = TRUE) {

  package <- record$Package

  # get path for package
  path <- record$Path

  # check if it's an archive (versus an unpacked directory)
  info <- renv_file_info(path)
  isarchive <- identical(info$isdir, FALSE)

  subdir <- record$RemoteSubdir %||% ""
  if (isarchive) {
    # re-pack archives if they appear to have their package
    # sources contained as part of a sub-directory
    path <- renv_package_unpack(package, path, subdir = subdir)
  } else if (nzchar(subdir)) {
    # for directories, we may need to use subdir to find the package path
    components <- c(path, subdir)
    path <- paste(components, collapse = "/")
  }

  # check whether we should build before install
  path <- renv_install_package_impl_prebuild(record, path, quiet)

  # run user-defined hooks before, after install
  options <- renv_install_package_options(package)
  before <- options$before.install %||% identity
  after  <- options$after.install %||% identity

  # handlers run with interrupts suspended, and 'after' is the user's code,
  # not cleanup that is known to finish: it has to stay interruptible
  before(package)
  defer(allowInterrupts(after(package)))

  # backup an existing installation of the package if it exists
  library <- renv_libpaths_active()
  destination <- file.path(library, package)
  callback <- renv_file_backup(destination)
  defer(callback())

  # normalize paths
  path <- renv_path_normalize(path, mustWork = TRUE)

  # get library path
  library <- renv_libpaths_active()

  # if a package already exists at that path, back it up first
  # this avoids problems with older versions of R attempting to
  # overwrite a pre-existing symlink
  #
  # https://github.com/rstudio/renv/issues/611
  installpath <- file.path(library, package)
  callback <- renv_file_backup(installpath)
  defer(callback())

  # if this failed for some reason, just remove it
  if (renv_file_broken(installpath))
    renv_file_remove(installpath)

  # if this is the path to an unpacked binary archive,
  # we can just copy the folder over
  isdir <- renv_file_type(path, symlinks = FALSE) == "directory"
  isbin <- renv_package_type(path, quiet = TRUE) == "binary"
  copyable <- isdir && isbin

  # shortcut via copying a binary directory if possible,
  # otherwise, install the package
  if (copyable)
    renv_file_copy(path, installpath, overwrite = TRUE)
  else
    r_cmd_install(package, path)

  # if we just installed a binary package, check that it can be loaded
  # (source packages are checked by default on install)
  withCallingHandlers(
    if (isbin) renv_install_test(package),
    error = function(err) unlink(installpath, recursive = TRUE)
  )

  # augment package metadata after install
  renv_package_augment(installpath, record)

  # return the path to the package
  invisible(installpath)

}

renv_install_test <- function(package) {

  spec <- renv_install_test_spec(package)
  if (is.null(spec))
    return(TRUE)

  renv_install_test_impl(package, spec)

  # return TRUE to indicate successful validation
  TRUE

}

# describe how to load-test 'package' in a separate process, or NULL if it
# shouldn't be tested; binary workers receive this alongside their requests
renv_install_test_spec <- function(package) {

  # add escape hatch, just in case
  # (test binaries by default on Linux, but not Windows or macOS)
  enabled <- Sys.getenv("RENV_INSTALL_TEST_LOAD", unset = renv_platform_linux())
  if (!truthy(enabled))
    return(NULL)

  # check whether we should skip installation testing
  opts <- r_cmd_install_option(package, c("install.opts", "INSTALL_opts"), FALSE)
  if (is.character(opts)) {
    flags <- unlist(strsplit(opts, "\\s+", perl = TRUE))
    if ("--no-test-load" %in% flags)
      return(NULL)
  }

  # use the current library paths in the launched process, hide user
  # .Renviron files, and make sure R_TESTS is unset, just in case
  # https://github.com/wch/r-source/blob/1c0a2dc8ce6c05f68e1959ffbe6318a309277df3/src/library/tools/R/check.R#L273-L276
  # https://github.com/wch/r-source/blob/1c0a2dc8ce6c05f68e1959ffbe6318a309277df3/src/library/tools/R/install.R#L76-L79
  envvars <- c(
    R_LIBS         = paste(renv_libpaths_all(), collapse = .Platform$path.sep),
    R_LIBS_USER    = "NULL",
    R_LIBS_SITE    = "NULL",
    R_ENVIRON_USER = "NULL",
    R_TESTS        = NA_character_
  )

  list(R = R(), libpaths = .libPaths(), envvars = envvars)

}

# This function is embedded in binary worker scripts: keep it self-contained,
# with no references to the renv namespace. It checks that 'package' can be
# loaded by a separate R process, as described by 'spec' (an NA environment
# variable is unset). A failure is signaled with class 'renv_install_test_error'
# so that callers can tell it apart from a failed install.
renv_install_test_impl <- function(package, spec) {

  # apply the environment, restoring it afterwards when run in-process
  envvars <- spec$envvars
  previous <- Sys.getenv(names(envvars), unset = NA, names = TRUE)
  on.exit({
    Sys.unsetenv(names(previous)[is.na(previous)])
    if (any(!is.na(previous)))
      do.call(Sys.setenv, as.list(previous[!is.na(previous)]))
  }, add = TRUE)
  Sys.unsetenv(names(envvars)[is.na(envvars)])
  if (any(!is.na(envvars)))
    do.call(Sys.setenv, as.list(envvars[!is.na(envvars)]))

  # we use 'loadNamespace()' rather than 'library()' because some packages might
  # intentionally throw an error in their .onAttach() hooks
  # https://github.com/rstudio/renv/issues/1611
  code <- c(
    sprintf(".libPaths(%s)", paste(deparse(spec$libpaths), collapse = " ")),
    "options(warn = 1L)",
    sprintf("loadNamespace(%s)", deparse(package))
  )

  script <- tempfile("renv-install-test-", fileext = ".R")
  on.exit(unlink(script), add = TRUE)
  writeLines(code, con = script)

  output <- suppressWarnings(system2(
    command = spec$R,
    args    = c("--vanilla", "-s", "-f", shQuote(script)),
    stdout  = TRUE,
    stderr  = TRUE
  ))

  status <- attr(output, "status")
  if (is.null(status) || identical(status, 0L))
    return(invisible(TRUE))

  pattern <- paste0(
    "^\\s*([^[:space:]:/]+\\.so(?:\\.[0-9]+)*): ",
    "cannot open shared object file: No such file or directory\\s*$"
  )
  missing <- grep(pattern, output, perl = TRUE, value = TRUE)
  if (length(missing)) {
    libraries <- unique(sub(pattern, "\\1", missing, perl = TRUE))
    hint <- sprintf("Install the system library providing '%s', then try again.", libraries)
    output <- c(output, "", hint)
  }

  fmt <- "error testing if '%s' can be loaded [error code %i]"
  message <- paste(c(sprintf(fmt, package, status), output), collapse = "\n")
  stop(structure(
    class = c("renv_install_test_error", "error", "condition"),
    list(message = message, call = NULL)
  ))

}

renv_install_package_options <- function(package) {
  options <- getOption("renv.install.package.options")
  options[[package]]
}

# checks run before install() or update() do any work
renv_install_preamble <- function(type = NULL) {

  # builds of R on macOS without binary package support (e.g. Homebrew R)
  # can't install binaries; fail the way install.packages() does (#1945)
  srconly <- renv_platform_macos() && identical(.Platform$pkgType, "source")
  if (srconly && identical(type, "binary"))
    stopf("type 'binary' is not supported by this build of R. Use type = 'source'.")

  invisible(TRUE)

}

renv_install_postamble <- function(packages) {

  # restarting R wouldn't help after use(), which warns about the loaded
  # packages it couldn't replace by itself; see renv_use_check_loaded()
  if (the$use_active)
    return(TRUE)

  # only diagnose packages currently loaded
  packages <- renv_vector_intersect(packages, loadedNamespaces())

  installed <- map_chr(packages, renv_package_version)
  loaded <- map_chr(packages, renv_namespace_version)

  bulletin(
    c("", "The following loaded package(s) have been updated:"),
    packages[installed != loaded],
    "Restart your R session to use the new versions."
  )

  TRUE

}

renv_install_preflight_unknown_source <- function(records) {
  renv_check_unknown_source(records)
}

renv_install_preflight_permissions <- function(library) {

  # try creating and deleting a directory in the library folder
  file <- renv_scope_tempfile(".renv-write-test-", tmpdir = library)
  dir.create(file, recursive = TRUE, showWarnings = FALSE)

  # check if we created the directory successfully
  info <- renv_file_info(file)
  if (identical(info$isdir, TRUE))
    return(TRUE)

  # nocov start
  if (renv_verbose()) {

    # construct header for message
    preamble <- "renv appears to be unable to access the requested library path:"

    # construct footer for message
    info <- as.list(Sys.info())
    fmt <- "Check that the '%s' user has read / write access to this directory."
    postamble <- sprintf(fmt, info$effective_user %||% info$user)

    # print it
    bulletin(
      preamble = preamble,
      values = library,
      postamble = postamble
    )

  }
  # nocov end

  FALSE

}

renv_install_preflight <- function(project, libpaths, records) {

  library <- nth(libpaths, 1L)
  records <- filter(records, Negate(is.function))

  all(
    renv_install_preflight_unknown_source(records),
    renv_install_preflight_permissions(library)
  )

}

# report the packages which will be compiled from source because no binary
# is available for the requested version. on Windows without Rtools, such
# installs are going to fail, so this doubles as a toolchain check there.
#
# 'records' should be the packages actually being installed (after dependency
# resolution), and the restore state should be scoped so that the same cache
# and rebuild policy as the installer applies
renv_install_preflight_binaries <- function(records, project) {

  binaries <- "binary" %in% renv_graph_url_repository_types()
  rtools <- !renv_platform_windows() || renv_rtools_available()

  # when binaries aren't in use, every package is built from source by
  # choice (or by necessity, on Linux), so there's nothing to report
  # unless those builds are going to fail
  if (!binaries && rtools)
    return(TRUE)

  renv_install_preflight_binaries_impl(records, project, rtools = rtools)

}

renv_install_preflight_binaries_impl <- function(records,
                                                 project = NULL,
                                                 rtools = TRUE,
                                                 version = getRversion())
{
  # packages whose resolution failed have no description to classify; the
  # failure is reported after the install, with the other failures
  records <- filter(records, function(record) {
    !isTRUE(attr(record, "resolution_failed", exact = TRUE))
  })

  types <- map_chr(records, renv_install_preflight_binaries_type, project = project)

  compiled <- renv_install_preflight_binaries_format(records[types == "compiled"])
  unknown  <- renv_install_preflight_binaries_format(records[types == "unknown"])

  # with a toolchain, only packages known to need compiling are worth noting
  if (rtools) {
    fmt <- "The following %s will be compiled from source, as no binaries are available:"
    bulletin(sprintf(fmt, nplural("package", length(compiled))), compiled)
    return(TRUE)
  }

  # without one, any package which might need compiling is going to fail;
  # packages whose descriptions don't say (as is common for packages not yet
  # built, e.g. from GitHub) are reported separately, as the install may
  # well succeed for those
  if (empty(compiled) && empty(unknown))
    return(TRUE)

  fmt <- "The following %s will need to be compiled from source, as no binaries are available:"
  bulletin(sprintf(fmt, nplural("package", length(compiled))), compiled)

  fmt <- "The following %s will be built from source, and may need to be compiled:"
  bulletin(sprintf(fmt, nplural("package", length(unknown))), unknown)

  fmt <- "Compiling packages requires Rtools %s, which was not found."
  caution(fmt, renv_rtools_required(version))
  caution("Call renv::equip() to install it, or download it from https://cran.r-project.org/bin/windows/Rtools/.")
  caution()

  FALSE

}

renv_install_preflight_binaries_format <- function(records) {

  values <- map_chr(records, function(record) {
    sprintf("%s [%s]", record$Package, record$Version %||% "*")
  })

  sort(unname(values))

}

# how will this record be installed? one of:
#
#   "none"     -- no build is needed (binary, cache, or not checked),
#   "source"   -- built from source, without compiled code,
#   "compiled" -- built from source, with compiled code,
#   "unknown"  -- built from source; unknown whether it has compiled code
#
renv_install_preflight_binaries_type <- function(record, project = NULL) {

  # an already-built copy in the cache is reused as-is, unless the installer
  # is going to ignore it (cache disabled, or a rebuild was requested)
  if (!is.null(renv_graph_install_cache_find(record, project)))
    return("none")

  package <- record$Package
  version <- record$Version
  source <- renv_record_source(record, normalize = TRUE)

  # Bioconductor repositories are only added to the repos option later
  # during the install, so we can't yet tell whether a binary is available
  if (source == "bioconductor")
    return("none")

  # packages from the cellar may be available as binaries
  if (source %in% c("cellar", "local")) {
    path <- catch(renv_retrieve_cellar_find(record))
    if (!inherits(path, "error") && identical(names(path), "binary"))
      return("none")
  }

  if (source == "repository") {

    # ask the resolver how it would retrieve this record, so that the
    # repositories, P3M, strict mode and the archive are weighed exactly as
    # the installer will. a record it can't resolve is retrieved sequentially,
    # where a binary might yet be found; assume a source build for those, as
    # that errs towards reporting
    info <- catch(renv_graph_url_repository(record))
    if (!inherits(info, "error") && identical(info$pkgtype, "binary"))
      return("none")

  }

  # a source build is needed. a resolved description already says whether
  # compiling is needed; otherwise, that can only be read from the current
  # release of the package in the source repositories
  needs <- record[["NeedsCompilation"]]
  if (is.null(needs)) {
    entry <- catch(renv_available_packages_entry(package, type = "source"))
    if (inherits(entry, "error"))
      return("unknown")
    needs <- entry[["NeedsCompilation"]]
  }

  case(
    identical(needs, "yes") ~ "compiled",
    identical(needs, "no")  ~ "source",
    ~ "unknown"
  )

}

renv_install_report <- function(records, library) {
  renv_pretty_print_records(
    "The following package(s) will be installed:",
    records,
    sprintf("These packages will be installed into %s.", renv_path_pretty(library))
  )
}

renv_install_step_ok <- function(message, record, elapsed = NULL) {

  pkgver <- paste(record[["Package"]], record[["Version"]])
  if (!is.null(elapsed) && !testing() && elapsed >= 0.5)
    message <- sprintf("%s in %s", message, renv_difftime_format_short(elapsed))

  writef("%s %s [%s]", yay(), format(pkgver, width = the$install_step_width), message)

}

renv_install_step_error <- function(record) {
  pkgver <- paste(record[["Package"]], record[["Version"]])
  writef("%s %s", boo(), format(pkgver, width = the$install_step_width))
}
