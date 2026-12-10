
renv_package_find <- function(package, lib.loc = NULL) {
  map_chr(package, renv_package_find_impl, lib.loc = lib.loc)
}

renv_package_find_impl <- function(package, lib.loc = NULL, compat = FALSE) {

  # if we've been given the path to an existing package, use it as-is
  if (grepl("/", package) && file.exists(file.path(package, "DESCRIPTION")))
    return(renv_path_normalize(package, mustWork = TRUE))

  # if we're trying to be compatible with find.package(), then
  # check loaded namespaces before library paths if appropriate
  if (compat) {

    if (is.null(lib.loc) && isNamespaceLoaded(package)) {
      path <- renv_namespace_path(package)
      if (file.exists(path))
        return(path)
    }

  }

  # check library paths
  for (libpath in (lib.loc %||% .libPaths())) {
    pkgpath <- file.path(libpath, package)
    descpath <- file.path(pkgpath, "DESCRIPTION")
    if (file.exists(descpath))
      return(pkgpath)
  }

  # check for loaded namespaces
  if (!compat) {

    if (is.null(lib.loc) && isNamespaceLoaded(package)) {
      path <- renv_namespace_path(package)
      if (file.exists(path))
        return(path)
    }

  }

  # failed to find package
  ""
}

renv_package_installed <- function(package, lib.loc = NULL) {
  paths <- renv_package_find(package, lib.loc = lib.loc %||% renv_libpaths_all())
  nzchar(paths)
}

renv_package_available <- function(package) {
  package %in% loadedNamespaces() || renv_package_installed(package)
}

renv_package_version <- function(package) {
  renv_package_description_field(package, "Version")
}

# returns the version of `package` if it is installed in one of the
# active library paths, otherwise NULL. unlike renv_package_version(),
# this does not fall back to loadedNamespaces() -- a package loaded from
# a path no longer on .libPaths() (e.g. loaded by the user .Rprofile
# before renv activated, https://github.com/rstudio/renv/issues/2300)
# must not be treated as installed for purposes of skipping installation.
renv_package_libpath_version <- function(package) {

  libpaths <- renv_libpaths_all()

  # fast path: if the namespace is loaded from one of the active library
  # paths, trust the loaded version and skip the DESCRIPTION read
  if (isNamespaceLoaded(package)) {
    nspath <- renv_namespace_path(package)
    if (dirname(nspath) %in% libpaths)
      return(renv_namespace_version(package))
  }

  # otherwise, look for the package in the active library paths.
  # passing a non-NULL lib.loc disables the namespace fallback inside
  # renv_package_find_impl()
  pkgpath <- renv_package_find(package, lib.loc = libpaths)
  if (!nzchar(pkgpath))
    return(NULL)

  renv_description_read(pkgpath)[["Version"]]

}

renv_package_description_field <- function(package, field) {

  path <- renv_package_find(package)
  if (!nzchar(path))
    return(NULL)

  desc <- renv_description_read(path)
  desc[[field]]

}

renv_package_type <- function(path, quiet = FALSE, default = "source") {

  info <- renv_file_info(path)
  if (is.na(info$isdir))
    stopf("no package at path '%s'", renv_path_aliased(path))

  # for directories, check for Meta
  if (info$isdir) {
    hasmeta <- file.exists(file.path(path, "Meta"))
    type <- if (hasmeta) "binary" else "source"
    return(type)
  }

  # otherwise, guess based on contents of package
  methods <- list(
    tar = function(path) untar(tarfile = path, list = TRUE),
    zip = function(path) unzip(zipfile = path, list = TRUE)$Name
  )

  # guess appropriate method when possible
  type <- renv_archive_type(path)
  if (type %in% c("tar", "zip"))
    methods <- methods[type]

  for (method in methods) {

    # suppress warnings to avoid issues with e.g.
    # 'skipping pax global extended headers' when
    # using internal tar
    files <- catch(suppressWarnings(method(path)))
    if (inherits(files, "error"))
      next

    hasmeta <- any(grepl("^[^/]+/Meta/?$", files))
    type <- if (hasmeta) "binary" else "source"
    return(type)

  }

  if (!quiet) {
    fmt <- "failed to determine type of package '%s'; assuming source"
    warningf(fmt, renv_path_aliased(path))
  }

  default

}

# the archive extensions R recognizes for packages. with 'type', only the
# extensions a package of that type might use on this build of R
renv_package_extensions <- function(type = NULL) {

  tarballs <- c(".tar.gz", ".tar.bz2", ".tar.xz", ".tar.zst", ".tar.zstd")
  if (is.null(type))
    return(c(tarballs, ".tgz", ".zip"))

  type <- match.arg(type, c("binary", "source"))
  if (type == "source")
    return(".tar.gz")

  # Windows binaries are always .zip files, even for custom binary types;
  # see renv_pkgtype_windows()
  if (renv_pkgtype_windows(.Platform$pkgType))
    return(".zip")

  # other custom binary types may use any tar compression; the legacy macOS
  # types have a single fixed extension. R builds with no binary type of
  # their own (e.g. Linux) receive binaries at source-style URLs
  switch(
    renv_pkgtype_class(.Platform$pkgType),
    other.binary = tarballs,
    renv_package_ext(type)
  )

}

# a regular expression matching any recognized package archive extension
renv_package_ext_pattern <- function() {
  "(?:\\.tar\\.(?:gz|bz2|xz|zstd?)|\\.tgz|\\.zip)$"
}

# the archive extension to assume when constructing the file name of a
# package of the requested type for this build of R
renv_package_ext <- function(type) {

  # always use '.tar.gz' for source packages
  type <- match.arg(type, c("binary", "source"))
  if (type == "source")
    return(".tar.gz")

  # R builds without a binary type of their own still receive binaries from
  # e.g. Posit Package Manager, which serves them as source-style tarballs
  if (identical(.Platform$pkgType, "source"))
    return(".tar.gz")

  renv_pkgtype_ext(.Platform$pkgType)

}

# parse package archive file names of the form
#
#   <Package>_<Version>[_R_<build>]<ext>
#
# into their components. the optional build designation is written by
# 'R CMD INSTALL --build' for custom binary types; see renv_pkgtype_build().
# entries which don't look like package archives are dropped
renv_package_filename_parse <- function(paths) {

  base <- basename(paths)
  pattern <- paste0(
    "^([[:alpha:]][[:alnum:].]*)",  # package name
    "_([^_]+?)",                    # version
    "(?:_R_(.+?))?",                # optional build designation
    renv_package_ext_pattern()
  )

  matches <- regmatches(base, regexec(pattern, base, perl = TRUE))
  ok <- lengths(matches) == 4L

  parts <- matrix(as.character(unlist(matches[ok])), ncol = 4L, byrow = TRUE)
  build <- parts[, 4L]
  build[!nzchar(build)] <- NA_character_

  data_frame(
    Package = parts[, 2L],
    Version = parts[, 3L],
    Build   = build,
    Ext     = fileext(base[ok]),
    Path    = paths[ok]
  )

}

# drop the archives in a parsed listing which this build of R cannot use:
# binaries built for a different build of R, and the legacy '.zip' / '.tgz'
# binaries of other platforms. undesignated tarballs are kept whatever their
# compression, since they may be sources
renv_package_filename_filter <- function(parsed) {

  build <- renv_pkgtype_build(.Platform$pkgType)
  parsed <- parsed[is.na(parsed$Build) | parsed$Build %in% build, ]

  legacy <- setdiff(c(".zip", ".tgz"), renv_package_extensions("binary"))
  parsed[!parsed$Ext %in% legacy, ]

}

renv_package_pkgtypes <- function() {

  # only use binaries if the user has specifically requested it
  # and binaries are available for this installation of R
  # (users may want to install from sources explicitly to take
  # advantage of custom local compiler configurations)
  binaries <-
    !identical(.Platform$pkgType, "source") &&
    !identical(getOption("pkgType"), "source")

  if (binaries) c("binary", "source") else "source"

}

renv_package_augment_standard <- function(path, record) {

  # use the installed package's DESCRIPTION as the canonical base
  descpath <- file.path(path, "DESCRIPTION")
  desc <- renv_description_read(descpath)

  # NOTE: we use '^Remote(?!s$)' to match remote metadata fields
  # (RemoteType, RemoteRef, RemoteSha, etc.) but not the 'Remotes'
  # field, which lists dependency remotes for the package
  pattern <- "^Remote(?!s$)"

  # if the record has Remote fields (e.g. from a GitHub resolve or repair),
  # overlay them onto the DESCRIPTION -- these take precedence since the
  # caller is explicitly providing updated remote metadata
  existing <- record[grep(pattern, names(record), perl = TRUE)]
  if (length(existing)) {
    existing$RemoteType <- existing$RemoteType %||% renv_record_source(record)
    return(overlay(desc, existing))
  }

  # if the DESCRIPTION already has Remote fields, use as-is (e.g. r-universe)
  if (any(grepl(pattern, names(desc), perl = TRUE)))
    return(desc)

  # check whether we tagged a url + type for building standard remotes
  url  <- attr(record, "url", exact = TRUE)
  type <- attr(record, "type", exact = TRUE)
  name <- attr(record, "name", exact = TRUE)
  if (is.null(url) || is.null(type))
    return(desc)

  source <- renv_record_source(record, normalize = TRUE)
  if (identical(source, "cellar"))
    return(renv_package_augment_cellar(desc, record))

  if (!identical(source, "repository"))
    return(desc)

  # figure out base of repository URL
  repos <- renv_repos_baseurl(url)

  # figure out the platform
  platform <- if (identical(type, "binary")) R.version$platform else "source"

  # build pak-compatible standard remote reference
  remotes <- list(
    RemoteType        = "standard",
    RemoteRef         = desc$Package,
    RemotePkgRef      = desc$Package,
    RemoteRepos       = repos,
    RemoteReposName   = name,
    RemotePkgPlatform = platform,
    RemoteSha         = desc$Version
  )

  # if the repository value and name are identical, then exclude the name
  if (identical(repos, name))
    remotes$RemoteReposName <- NULL

  overlay(desc, remotes)

}

# a package installed from the cellar stands in for the copy that the
# repository named by its record would have provided. an archive built
# locally doesn't name that repository, and without it snapshot() describes
# the installed package as a cellar package, which restore() then takes to
# differ from the lockfile on every call
# https://github.com/rstudio/renv/issues/2596
renv_package_augment_cellar <- function(desc, record) {

  repository <- record[["Repository"]]
  if (is.null(repository) || !is.null(desc[["Repository"]]))
    return(desc)

  remotes <- list(
    RemoteType      = "standard",
    RemoteRef       = desc$Package,
    RemotePkgRef    = desc$Package,
    RemoteReposName = unname(repository),
    RemoteSha       = desc$Version
  )

  overlay(desc, remotes)

}

renv_package_augment <- function(installpath, record) {

  # figure out if we should write this as a 'standard' remote
  record <- renv_package_augment_standard(installpath, record)

  # check for remotes fields
  remotes <- record[grep("^Remote", names(record))]
  if (empty(remotes))
    return(FALSE)

  # for backwards compatibility with older versions of Packrat,
  # we write out 'Github*' fields as well
  if (identical(tolower(remotes$RemoteType), "github")) {

    map <- list(
      "GithubHost"     = "RemoteHost",
      "GithubRepo"     = "RemoteRepo",
      "GithubUsername" = "RemoteUsername",
      "GithubRef"      = "RemoteRef",
      "GithubSHA1"     = "RemoteSha",
      "GithubSubdir"   = "RemoteSubdir"
    )

    enumerate(map, function(old, new) {
      remotes[[old]] <<- remotes[[old]] %||% remotes[[new]]
    })

  }

  # ensure RemoteType field is written out
  remotes$RemoteType <- remotes$RemoteType %||% renv_record_source(record)
  remotes <- remotes[c("RemoteType", renv_vector_diff(names(remotes), "RemoteType"))]

  # update package items
  renv_package_augment_description(installpath, remotes)
  renv_package_augment_metadata(installpath, remotes)

}

renv_package_augment_impl <- function(data, remotes) {
  remotes <- remotes[map_lgl(remotes, Negate(is.null))]
  nonremotes <- grep("^(?:Remote|Github)", names(data), invert = TRUE)
  remotes[["Remotes"]] <- data[["Remotes"]] %||% remotes[["Remotes"]]
  c(data[nonremotes], remotes)
}

renv_package_augment_description <- function(path, remotes) {

  descpath <- file.path(path, "DESCRIPTION")

  before <- renv_description_read(descpath)
  after <- renv_package_augment_impl(before, remotes)
  if (identical(before, after))
    return(FALSE)

  renv_dcf_write(after, file = descpath)

}

renv_package_augment_metadata <- function(path, remotes) {

  metapath <- file.path(path, "Meta/package.rds")
  if (!file.exists(metapath))
    return(FALSE)

  meta <- readRDS(metapath)
  before <- as.list(meta$DESCRIPTION)
  after <- renv_package_augment_impl(before, remotes)
  if (identical(before, after))
    return(FALSE)

  meta$DESCRIPTION <- map_chr(after, identity)
  saveRDS(meta, file = metapath, version = 2L)

}

# find recursive dependencies of a package. note that this routine
# doesn't farm out to CRAN; it relies on the package and its dependencies
# all being installed locally. returns a named vector mapping package names
# to the path where they were discovered, or an empty string if those packages
# are not installed
renv_package_dependencies <- function(packages,
                                      libpaths = NULL,
                                      fields = NULL,
                                      callback = NULL,
                                      project = NULL)
{
  visited <- new.env(parent = emptyenv())
  ignored <- renv_project_ignored_packages(project = project)
  packages <- renv_vector_diff(packages, ignored)
  libpaths <- libpaths %||% renv_libpaths_all()
  fields <- fields %||% settings$package.dependency.fields(project = project)
  callback <- callback %||% function(package, location, project) location
  project <- renv_project_resolve(project)

  for (package in packages)
    renv_package_dependencies_impl(package, visited, libpaths, fields, callback, project)

  as.list(visited)
}

renv_package_dependencies_impl <- function(package,
                                           visited,
                                           libpaths,
                                           fields = NULL,
                                           callback = NULL,
                                           project = NULL)
{
  # skip the 'R' package
  if (package == "R")
    return()

  # if we've already visited this package, bail
  if (!is.null(visited[[package]]))
    return()

  # default to unknown path for visited packages
  visited[[package]] <- ""

  # find the package -- note that we perform a permissive lookup here
  # because we want to capture potentially invalid / broken package installs
  # (that is, the 'package' we find might be an incomplete or broken package
  # installation at this point)
  location <- find(libpaths, function(libpath) {
    candidate <- file.path(libpath, package)
    if (renv_file_exists(candidate))
      return(candidate)
  })

  if (is.null(location))
    return(callback(package, "", project))

  # we know the path, so set it now
  visited[[package]] <- callback(package, location, project)

  # find its dependencies from the DESCRIPTION file
  deps <- renv_dependencies_discover_description(location, fields = "strong")
  subpackages <- deps$Package
  for (subpackage in subpackages)
    renv_package_dependencies_impl(subpackage, visited, libpaths, fields, callback, project)
}

renv_package_hook <- function(package, hook) {
  if (package %in% loadedNamespaces())
    hook()
  else
    setHook(packageEvent(package, "onLoad"), hook)
}

renv_package_shlib <- function(package) {

  pkgpath <- renv_package_find(package)

  pkgname <- basename(package)
  if (pkgname == "data.table")
    pkgname <- "datatable"

  libname <- paste0(pkgname, .Platform$dynlib.ext)
  file.path(pkgpath, "libs", libname)

}

renv_package_built <- function(path) {

  info <- renv_file_info(path)

  # list files in package
  isarchive <- identical(info$isdir, FALSE)
  files <- if (isarchive)
    renv_archive_list(path)
  else
    list.files(path, full.names = TRUE, recursive = TRUE)

  # for a source package, the canonical way to determine if it has already
  # been built is the presence of a 'Packaged:' field in the DESCRIPTION file
  # ('Built:' for binary packages) but we want to avoid the overhead of
  # unpacking the package if at all possible
  pattern <- "/(?:MD5$|INDEX/|Meta/package\\.rds$)"
  matches <- grep(pattern, files)
  if (length(matches) != 0L)
    return(TRUE)

  # if the above failed, then we'll use the contents of the DESCRIPTION file
  descpaths <- grep("/DESCRIPTION$", files, value = TRUE)
  if (length(descpaths) == 0L)
    return(FALSE)

  n <- nchar(descpaths)
  descpath <- descpaths[n == min(n)]
  contents <- if (isarchive)
    renv_archive_read(path, descpath)
  else
    readLines(descpath, warn = FALSE)

  # check for signs it was built
  pattern <- "^(?:Packaged|Built):"
  matches <- grep(pattern, contents)
  if (length(matches) != 0L)
    return(TRUE)

  # does not appear to be a source package
  FALSE

}

renv_package_unpack <- function(package, path, subdir = "", force = FALSE) {

  # if this isn't an archive, nothing to do
  info <- renv_file_info(path)
  if (identical(info$isdir, TRUE))
    return(path)

  # find DESCRIPTION files in the archive
  descpaths <- renv_archive_find(path, "(?:^|/)DESCRIPTION$")

  # try to resolve the path to the DESCRIPTION file in the archive
  descpath <- if (nzchar(subdir)) {
    pattern <- sprintf("(?:^|/)\\Q%s\\E/DESCRIPTION$", subdir)
    grep(pattern, descpaths, perl = TRUE, value = TRUE)
  } else {
    n <- nchar(descpaths)
    descpaths[n == min(n)]
  }

  # if this failed, check for a top-level DESCRIPTION file
  # this is done in case the archive has been already been re-packed, so that a
  # package originally located within a sub-directory is now at the top level
  if (!force && length(descpath) != 1L) {
    descpath <- grep("^[^/]+/DESCRIPTION$", descpaths, perl = TRUE, value = TRUE)
    if (length(descpath))
      return(path)
  }

  # if this still failed, error
  if (length(descpath) != 1L) {
    fmt <- "internal error: couldn't find DESCRIPTION file for package '%s' in archive '%s'"
    stopf(fmt, package, path)
  }

  # create extraction directory
  old <- renv_scope_tempfile("renv-package-old-")
  new <- renv_scope_tempfile("renv-package-new-", scope = parent.frame())
  ensure_directory(c(old, new))

  # decompress archive to dir
  renv_archive_decompress(path, exdir = old)

  # rename (without sub-directory)
  oldpath <- file.path(old, dirname(descpath))
  newpath <- file.path(new, package)

  # https://github.com/rstudio/renv/issues/2156
  status <- tryCatch(file.rename(oldpath, newpath), condition = identity)
  if (identical(status, TRUE))
    return(newpath)

  fmt <- "file.rename() failed while unpacking package %s; retrying..."
  dlog("package", fmt, package)

  for (i in 1:60) {
    Sys.sleep(1)
    status <- tryCatch(file.rename(oldpath, newpath), condition = identity)
    if (identical(status, TRUE))
      return(newpath)
  }

  stop(status)

}

renv_package_libsdir <- function(package, arch = NULL) {
  package <- renv_package_find(package)
  arch <- arch %||% if (nzchar(.Platform$r_arch)) .Platform$r_arch
  paste(c(package, "libs", arch), collapse = "/")
}
