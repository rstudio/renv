
renv_records_select <- function(records, actions, action) {
  records <- renv_lockfile_records(records)
  matching <- actions[actions %in% action]
  keep(records, names(matching))
}

renv_records_sort <- function(records) {
  records[csort(names(records))]
}

renv_records_override <- function(records) {
  enumerate(records, renv_options_override, scope = "renv.records")
}

renv_record_names <- function(record, fields = NULL) {
  fields <- fields %||% c("Package", "Version", "Source")
  remotes <- grep("^Remote", names(record), value = TRUE)
  nms <- c(fields, setdiff(remotes, "Remotes"))
  renv_vector_intersect(nms, names(record))
}

renv_record_cacheable <- function(record) {

  # check if the record has been marked as cacheable
  cacheable <- record$Cacheable %||% TRUE
  if (identical(cacheable, FALSE))
    return(FALSE)

  # check for unknown source
  source <- renv_record_source(record)
  if (source == "unknown")
    return(FALSE)

  # record is ok
  TRUE

}

renv_record_source <- function(record, normalize = FALSE) {

  # retrieve / infer package source from record
  source <- renv_record_source_impl(record)

  # if this appears to be a file path, then keep it as-is
  if (grepl("[/\\]", source))
    return(source)

  # otherwise, try to normalize it
  source <- tolower(source)
  if (normalize)
    source <- renv_record_source_normalize(record, source)

  source

}

renv_record_source_impl <- function(record) {

  # if the record has a recorded source, use it
  source <- record$Source
  if (!is.null(source))
    return(source)

  # otherwise, if it has a Repository field, infer 'repository' source
  repository <- record$Repository
  if (!is.null(repository))
    return("repository")

  # otherwise, we don't know
  "unknown"

}

renv_record_source_normalize <- function(record, source) {

  # normalize different types of git remotes
  if (source %in% c("git2r", "xgit"))
    source <- "git"

  # handle old lockfiles where 'source' was explicitly set as CRAN
  if (source %in% c("cran"))
    source <- "repository"

  # check for ad-hoc requests to install from bioc
  if (identical(source, "repository")) {
    repos <- record$Repository %||% ""
    if (tolower(repos) %in% c("bioc", "bioconductor"))
      source <- "bioconductor"
  }

  # all done; return normalized source
  source

}

# is this record for a package built for a different operating system?
# e.g. a Windows-only package recorded in a lockfile restored on Linux
renv_record_ostype_incompatible <- function(record) {

  ostype <- tolower(record[["OS_type"]] %||% "")
  if (!nzchar(ostype))
    return(FALSE)

  altos <- if (renv_platform_unix()) "windows" else "unix"
  identical(ostype, altos)

}

renv_record_validate <- function(package, record) {

  # check for a record -- minimally, a list with a package name
  if (is.list(record) && is.character(record$Package))
    return(record)

  # if we're running tests, or in CI, then report
  if (renv_tests_running() || renv_envvar_exists("CI")) {
    fmt <- "! Internal error: unexpected record for package '%s'"
    writef(fmt, package)
    print(record)
  }

  # return record as-is
  record

}

renv_record_format_remote <- function(record,
                                      compact = FALSE,
                                      versioned = TRUE,
                                      pak = FALSE)
{
  source <- renv_record_source(record, normalize = TRUE)

  # pak records a pkgref for git remotes as they were requested, which may not
  # pin the commit that was installed, so format these from the record instead
  if (pak && identical(source, "git"))
    return(renv_record_format_remote_pak_git(record, versioned = versioned))

  # pak records a pkgref as the package was requested (e.g. 'user/repo'),
  # which needn't pin the commit that was installed. when pak is asked for
  # that commit, format the remote from the record's other fields instead
  # https://github.com/rstudio/renv/issues/2566
  pkgref <- record$RemotePkgRef
  pinned <-
    pak && versioned && !is.null(pkgref) &&
    source %in% c("github", "gitlab") &&
    !is.null(record[["RemoteSha"]])

  # otherwise, if we have a pkgref, we can use that directly
  if (!is.null(pkgref) && !pinned)
    return(pkgref)

  # extract some of the commonly used fields up-front
  package <- record[["Package"]]
  version <- record[["Version"]]

  # handle repository remotes
  if (source %in% c("cran", "repository", "standard")) {
    parts <- c(package, if (versioned) version)
    remote <- paste(parts, collapse = "@")
    return(remote)
  }

  # handle bioconductor remotes
  if (source %in% "bioconductor") {
    parts <- c(package, if (versioned) version)
    suffix <- paste(parts, collapse = "@")
    remote <- paste("bioc", suffix, sep = "::")
    return(remote)
  }

  # handle svn remotes
  if (source %in% "svn") {
    url <- record[["RemoteUrl"]]
    remote <- sprintf("%s::%s", source, url)
    return(remote)
  }

  # handle local, url remotes
  if (source %in% c("local", "url")) {
    url <- record[["RemoteUrl"]] %||% sub("[^:]+::", "", record[["RemotePkgRef"]])
    remote <- sprintf("%s=%s::%s", package, source, url)
    return(remote)
  }

  # handle other remotes; assumed to be a github-like remote, or a git remote
  # with the same sub-directory and ref syntax
  host   <- record[["RemoteHost"]]
  user   <- record[["RemoteUsername"]]
  repo   <- record[["RemoteRepo"]]
  type   <- record[["RemoteType"]]
  ref    <- record[["RemoteRef"]]
  sha    <- record[["RemoteSha"]]
  subdir <- record[["RemoteSubdir"]]
  subdirsep <- if (pak) "/" else ":"

  # older git records have an empty ref, and no commit, for the default branch
  if (!nzchar(ref %||% ""))
    ref <- NULL

  if (!nzchar(sha %||% ""))
    sha <- NULL

  # a record needn't name a remote at all, as for a package from the cellar;
  # pak would be asked for it as the GitHub repository 'NULL/NULL'
  # https://github.com/rstudio/renv/issues/2635
  if (pak && (is.null(user) || is.null(repo)))
    return(renv_record_format_remote_pak_cellar(record, versioned = versioned))

  # renv's 'gitlab@host::' syntax isn't understood by pak (pkgdepends), and its
  # sub-directory syntax differs as well, so format those remotes separately
  # https://github.com/rstudio/renv/issues/2180
  if (pak && (identical(source, "gitlab") || identical(type, "gitlab")))
    return(renv_record_format_remote_pak_gitlab(record, versioned = versioned))

  # skip type and host if they're defaults. a remote without a host uses the
  # configured one, so the public host is kept when another is configured;
  # that setting isn't given to pak. a record written by pak has the GitHub
  # host pak was configured with, which pak (pkgdepends) has no syntax to be
  # given back
  if (identical(type, "github")) {
    default <- identical(host, "api.github.com") &&
      (pak || identical(host, config$github.host()))
    if (pinned || is.null(host) || default) {
      type <- NULL
      host <- NULL
    }
  }

  # omit gitlab host as well for default host
  if (identical(type, "gitlab")) {
    if (identical(host, "gitlab.com") && identical(host, config$gitlab.host())) {
      host <- NULL
    }
  }

  # skip 'boring' refs for compact display
  if (compact) {
    if (length(ref) && ref %in% c("HEAD", "main", "master")) {
      ref <- NULL
      sha <- NULL
    }
  }

  # start building the remote specification
  stk <- stack(mode = "character")

  if (identical(source, "git")) {

    stk$push("git::", record[["RemoteUrl"]])

  } else {

    if (!identical(package, repo))
      stk$push(package, "=")

    if (!is.null(type)) {
      stk$push(type)
      if (!is.null(host) && nzchar(host))
        stk$push("@", host)
      stk$push("::")
    }

    stk$push(user, "/", repo)

  }

  if (!is.null(subdir) && nzchar(subdir))
    stk$push(subdirsep, subdir)

  if (versioned) {

    if (pak) {
      stk$push("@", sha %||% ref %||% "HEAD")
    } else if (length(sha)) {
      stk$push("@", if (compact) substring(sha, 1L, 8L) else sha)
    } else if (length(ref)) {
      stk$push("@", ref)
    }

  } else {

    if (length(ref))
      stk$push("@", ref)

  }

  remote <- paste(stk$data(), collapse = "")
  return(remote)
}

# format a GitLab record using pkgdepends' own remote syntax, as used by pak:
#
#   [<package>=]gitlab::[<protocol>://<host>/]<group>/<project>[/-/<subdir>][@<ref>]
#
renv_record_format_remote_pak_gitlab <- function(record, versioned = TRUE) {

  package <- record[["Package"]]
  host    <- record[["RemoteHost"]] %||% config$gitlab.host()
  user    <- record[["RemoteUsername"]]
  repo    <- record[["RemoteRepo"]]
  ref     <- record[["RemoteRef"]]
  sha     <- record[["RemoteSha"]]
  subdir  <- record[["RemoteSubdir"]]

  # pak records the host without its protocol, which the repository's URL has
  url <- record[["RemoteUrl"]] %||% ""
  if (startsWith(url, paste0("http://", host, "/")))
    host <- paste0("http://", host)

  stk <- stack(mode = "character")

  # pkgdepends infers the package name from the last path component, which is
  # wrong whenever a sub-directory is involved, so be explicit when we can
  if (!is.null(package) && !identical(package, repo))
    stk$push(package, "=")

  # note that the host has to be spelled as a URL; pkgdepends would otherwise
  # parse it as the leading component of the project path
  stk$push("gitlab::", renv_retrieve_origin(host), "/")

  stk$push(user, "/", repo)

  # pkgdepends uses GitLab's own '/-/<path>' syntax for sub-directories
  if (!is.null(subdir) && nzchar(subdir))
    stk$push("/-/", subdir)

  if (versioned)
    stk$push("@", sha %||% ref %||% "HEAD")
  else if (length(ref))
    stk$push("@", ref)

  paste(stk$data(), collapse = "")

}

# format, for pak, a record which names no remote. renv installs such a
# package from the path its record declares, if any; otherwise from the cellar
# or, failing that, from the repositories in use (see renv_retrieve_local()).
# so pak is asked for one of
#
#   <package>=local::<path>
#   <package>[@<version>]
#
# the cellar isn't searched for the latest version of a package
renv_record_format_remote_pak_cellar <- function(record, versioned = TRUE) {

  package <- record[["Package"]]
  if (is.null(package))
    stopf("cannot ask pak for a package whose record has no package name")

  if (!versioned)
    return(package)

  path <- renv_retrieve_declared(record) %||% catch(renv_retrieve_cellar_find(record))
  if (!inherits(path, "error"))
    return(sprintf("%s=local::%s", package, path))

  paste(c(package, record[["Version"]]), collapse = "@")

}

# format a git record using pkgdepends' own remote syntax, as used by pak:
#
#   [<package>=]git::<url>[@<commitish>]
#
renv_record_format_remote_pak_git <- function(record, versioned = TRUE) {

  package <- record[["Package"]]
  url     <- record[["RemoteUrl"]]
  subdir  <- record[["RemoteSubdir"]] %||% ""
  ref     <- record[["RemoteRef"]] %||% ""
  sha     <- record[["RemoteSha"]] %||% ""

  # pkgdepends has no syntax for a package within a sub-directory of a git
  # repository, and would otherwise install from the repository's root
  if (nzchar(subdir)) {
    fmt <- "cannot install '%s' with pak: pak does not support packages within a sub-directory of a git repository"
    stopf(fmt, package %||% url)
  }

  # pkgdepends uses the default branch when no ref is given, and has no
  # syntax for pull request refspecs (e.g. 'pull/1/head:pull/1')
  if (identical(ref, "HEAD") || grepl(":", ref, fixed = TRUE))
    ref <- ""

  commitish <- if (versioned && nzchar(sha)) sha else ref

  stk <- stack(mode = "character")

  if (!is.null(package))
    stk$push(package, "=")

  stk$push("git::", url)

  if (nzchar(commitish))
    stk$push("@", commitish)

  paste(stk$data(), collapse = "")

}

renv_record_format_short <- function(record, versioned = FALSE) {

  if (is.null(record))
    return(renv_record_placeholder())

  remotes <- c("RemoteUsername", "RemoteRepo")
  if (all(remotes %in% names(record))) {
    remote <- renv_record_format_remote(record, compact = TRUE)
    if (versioned)
      remote <- sprintf("%s  [%s]", record$Version %||% "<NA>", remote)
    return(remote)
  }

  record$Version %||% renv_record_placeholder()

}

renv_record_format_pair <- function(lhs, rhs, separator = "->") {

  placeholder <- renv_record_placeholder()

  # check for install / remove
  if (is.null(lhs) || is.null(rhs)) {
    lhs <- renv_record_format_short(lhs)
    rhs <- renv_record_format_short(rhs)
    return(sprintf("[%s %s %s]", lhs, separator, rhs))
  }

  map <- list(
    Source         = "src",
    Repository     = "repo",
    Version        = "ver",
    RemoteHost     = "host",
    RemoteUsername = "user",
    RemoteRepo     = "repo",
    RemoteRef      = "ref",
    RemoteSha      = "sha",
    RemoteSubdir   = "subdir"
  )

  fields <- names(map)

  # check to see which fields have changed between the two
  diff <- map_lgl(fields, function(field) {
    !identical(lhs[[field]], rhs[[field]])
  })

  changed <- names(which(diff))

  if (empty(changed)) {
    fmt <- "[%s: unchanged]"
    lhsf <- renv_record_format_short(lhs)
    return(sprintf(fmt, lhsf))
  }

  # check for CRAN packages; in such cases, we typically want to ignore
  # the Remote fields which might've been added by 'pak' or other tools
  isrepo <-
    nzchar(lhs$Version %||% "") &&
    nzchar(rhs$Version %||% "") &&
    nzchar(lhs$Repository %||% "") &&
    nzchar(rhs$Repository %||% "") &&
    identical(lhs$Repository, rhs$Repository)

  if (isrepo) {
    fmt <- "[%s %s %s]"
    lhsf <- renv_record_format_short(lhs)
    rhsf <- renv_record_format_short(rhs)
    return(sprintf(fmt, lhsf, separator, rhsf))
  }

  # check for only sha changed
  usesha <-
    setequal(changed, "RemoteSha") ||
    setequal(changed, c("RemoteSha", "Version"))

  if (usesha) {

    user <- lhs$RemoteUsername %||% placeholder
    repo <- lhs$RemoteRepo %||% placeholder
    spec <- paste(user, repo, sep = "/")

    ref <- lhs$RemoteRef %||% placeholder
    if (!ref %in% c("main", "master", "*"))
      spec <- paste(spec, ref, sep = "@")

    fmt <- "[%s: %s %s %s]"
    lsha <- substring(lhs$RemoteSha %||% placeholder, 1L, 8L)
    rsha <- substring(rhs$RemoteSha %||% placeholder, 1L, 8L)

    return(sprintf(fmt, spec, lsha, separator, rsha))

  }

  # check for only source change
  if (setequal(changed, "Source")) {
    fmt <- "[%s: %s %s %s]"
    ver <- lhs$Version %||% placeholder
    lhsf <- lhs$Source %||% placeholder
    rhsf <- rhs$Source %||% placeholder
    return(sprintf(fmt, ver, lhsf, separator, rhsf))
  }

  # check only version changed
  if (setequal(changed, "Version")) {
    fmt <- "[%s %s %s]"
    lhsf <- lhs$Version %||% placeholder
    rhsf <- rhs$Version %||% placeholder
    return(sprintf(fmt, lhsf, separator, rhsf))
  }

  # if the source has changed, highlight that
  if ("Source" %in% changed) {
    fmt <- "[%s %s %s]"
    lhsf <- renv_record_format_short(lhs)
    rhsf <- renv_record_format_short(rhs)
    return(sprintf(fmt, lhsf, separator, rhsf))
  }

  # otherwise, report each diff individually
  diffs <- map_chr(changed, function(field) {

    lhsf <- lhs[[field]] %||% placeholder
    rhsf <- rhs[[field]] %||% placeholder

    if (field == "RemoteSha") {
      lhsf <- substring(lhsf, 1L, 8L)
      rhsf <- substring(rhsf, 1L, 8L)
    }

    fmt <- "%s: %s %s %s"
    sprintf(fmt, map[[field]], lhsf, separator, rhsf)
  })

  sprintf("[%s]", paste(diffs, collapse = "; "))

}

renv_records_equal <- function(lhs, rhs) {

  lhs <- reject(lhs, is.null)
  rhs <- reject(rhs, is.null)

  nm <- setdiff(union(names(lhs), names(rhs)), "Hash")
  identical(keep(lhs, nm), keep(rhs, nm))

}

renv_records_resolve <- function(records, latest = FALSE) {

  enumerate(records, function(package, record) {

    # check for already-resolved records
    if (is.null(record) || is.list(record))
      return(record)

    # check for version-only specifications and
    # prepend the package name in such a case
    pattern <- "^(?:[[:digit:]]+[.-]){1,}[[:digit:]]+$"
    if (grepl(pattern, record))
      record <- paste(package, record, sep = "@")

    # resolve the record
    renv_remotes_resolve(record, latest)

  })

}
