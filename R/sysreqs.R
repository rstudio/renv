
the$sysreqs <- NULL

#' R System Requirements
#'
#' Compute the system requirements (system libraries; operating system packages)
#' required by a set of \R packages.
#'
#' This function relies on the database of package system requirements
#' maintained by Posit at <https://github.com/rstudio/r-system-requirements>,
#' as well as the "meta-CRAN" service at <https://crandb.r-pkg.org>. This
#' service primarily exists to map the (free-form) `SystemRequirements` field
#' used by \R packages to the system packages made available by a particular
#' operating system.
#'
#' As an example, the `curl` R package depends on the `libcurl` system library,
#' and declares this with a `SystemRequirements` field of the form:
#'
#' - libcurl (>= 7.62): libcurl-devel (rpm) or libcurl4-openssl-dev (deb)
#'
#' This dependency can be satisfied with the following command line invocations
#' on different systems:
#'
#' - Debian: `sudo apt install libcurl4-openssl-dev`
#' - Redhat: `sudo dnf install libcurl-devel`
#'
#' and so `sysreqs("curl")` would help provide the name of the package
#' whose installation would satisfy the `libcurl` dependency.
#'
#'
#' # Package versions
#'
#' System requirements belong to a specific *version* of a package, not to
#' the package in general. Each version of a package declares its own
#' `SystemRequirements`, and its own \R package dependencies, and both can
#' change from one release to the next. For example, `ragg 1.3.0` declares:
#'
#' - freetype2, libpng, libtiff, libjpeg
#'
#' whereas `ragg 1.5.2` declares:
#'
#' - freetype2, libpng, libtiff, libjpeg, libwebp, libwebpmux
#'
#' This means that the system packages reported by `sysreqs()` are only
#' accurate for the package versions that were used to compute them. The same
#' call can give different results in different projects, or in the same
#' project after its packages have been updated.
#'
#' For each package, including those found as recursive dependencies,
#' `sysreqs()` uses the first of the following versions which is available:
#'
#' 1. The version recorded in the project lockfile,
#' 2. The version installed in the active library paths,
#' 3. The latest version available from the active package repositories.
#'
#' These correspond to the `"lockfile"`, `"library"`, and `"crandb"` sources;
#' see the `source` argument for more details. Each package is resolved
#' independently, so the versions used need not come from the same source.
#'
#' If you are using `sysreqs()` to prepare a system for [renv::restore()], make
#' sure the lockfile is up-to-date, so that `sysreqs()` reports on the same
#' package versions that `restore()` will later install.
#'
#'
#' @inheritParams renv-params
#'
#' @param packages A vector of \R package names. When `NULL`
#'   (the default), the packages recorded in the project lockfile are used,
#'   together with the project's package dependencies as reported via
#'   [renv::dependencies()].
#'
#' @param source The sources to consult when resolving package records for
#'   system requirement lookup. For each package, the sources are tried in
#'   order, and the first source able to provide a record for that package
#'   is used:
#'
#'   - `"lockfile"`: use the record in the project lockfile,
#'   - `"library"`: use the `DESCRIPTION` of the installed package,
#'   - `"crandb"`: query <https://crandb.r-pkg.org> for the package.
#'
#'   The default consults all three, in the order listed above. Note that
#'   lockfiles produced by older versions of `renv` may not include the
#'   `SystemRequirements` field in their records; such records are used only
#'   to infer the package version. When the package version is known, an
#'   installed copy of the package is only used if its version matches, and
#'   crandb is queried for that specific version. Otherwise, crandb is queried
#'   for the latest version available from the active package repositories.
#'   crandb only has records of CRAN releases; when it has no record of the
#'   requested version, the latest CRAN release is used as a last resort.
#'
#'   When none of the sources can provide a record for a package, `sysreqs()`
#'   gives a warning naming the package. Its system requirements are not part
#'   of the result and, when `recursive = TRUE`, nor are those of any
#'   dependencies that are reached only through that package.
#'
#' @param recursive Boolean; should the system requirements of the recursive
#'   dependencies of `packages` be included as well? Only the dependencies
#'   required to install a package (`Depends`, `Imports`, and `LinkingTo`) are
#'   considered. Note that the dependencies of a package are determined from
#'   the version of that package being used; see **Package versions** for
#'   more details.
#'
#' @param local Boolean; superseded by `source`. `local = TRUE` is
#'   equivalent to `source = "library"`; that is, only locally-installed
#'   copies of packages are used when resolving system requirements.
#'
#' @param check Boolean; should `renv` also check whether the requires system
#'   packages appear to be installed on the current system? Ignored when
#'   `distro` is supplied.
#'
#' @param report Boolean; should `renv` also report the commands which could be
#'   used to install all of the requisite package dependencies?
#'
#' @param collapse Boolean; when reporting which packages need to be installed,
#'   should the report be collapsed into a single installation command? When
#'   `FALSE` (the default), a separate installation line is printed for each
#'   required system package.
#'
#' @param distro The name of the Linux distribution for which system requirements
#'   should be checked -- typical values are "ubuntu", "debian", and "redhat".
#'   These should match the distribution names used by the R system requirements
#'   database, though the `ID` used in a system's `/etc/os-release` file (for
#'   example, "rocky" or "sles") is accepted as well. A version suffix can be
#'   included; for example, "ubuntu:24.04". Without one, only the rules that
#'   apply to every version of the distribution are used, so system packages
#'   needed only on some versions are not reported.
#'
#' @examples
#'
#' \dontrun{
#'
#' # report the required system packages for this system
#' sysreqs()
#'
#' # report the required system packages for a specific OS
#' sysreqs(distro = "ubuntu:24.04")
#'
#' # report the system packages required by a package, using
#' # the latest version available from the package repositories
#' sysreqs("ragg", source = "crandb", distro = "ubuntu:24.04")
#'
#' }
#'
#' @export
sysreqs <- function(packages = NULL,
                    ...,
                    source    = NULL,
                    recursive = TRUE,
                    local     = FALSE,
                    check     = NULL,
                    report    = TRUE,
                    distro    = NULL,
                    collapse  = FALSE,
                    project   = NULL)
{
  # allow user to provide additional package names as part of '...'
  if (!missing(...)) {
    dots <- list(...)
    names(dots) <- names(dots) %||% rep.int("", length(dots))
    packages <- c(packages, dots[!nzchar(names(dots))])
  }

  project <- renv_project_resolve(project)

  # resolve sources -- 'local' is a legacy alias for 'source = "library"'
  source <- source %||% (if (local) "library" else c("lockfile", "library", "crandb"))
  source <- unique(match.arg(source, c("lockfile", "library", "crandb"), several.ok = TRUE))

  # read records from the project lockfile, if any
  lockfile <- NULL
  if ("lockfile" %in% source) {

    path <- renv_lockfile_path(project)
    if (file.exists(path))
      lockfile <- renv_lockfile_records(renv_lockfile_read(path))
    else if (identical(source, "lockfile"))
      abort(c(
        "This project does not contain a lockfile.",
        i = "Have you called `snapshot()` yet?"
      ))

  }

  # resolve packages
  packages <- packages %||% {
    if (local) {
      snapshot <- renv_lockfile_create(project, dev = TRUE)
      names(renv_lockfile_records(snapshot))
    } else {
      deps <- dependencies(project, dev = TRUE)
      sort(unique(c(deps$Package, names(lockfile))))
    }
  }

  # remove 'base' packages
  packages <- setdiff(packages, renv_packages_base())

  # resolve check
  check <- check %||% is.null(distro)

  # resolve distro
  distro <- distro %||% the$distro
  if (!identical(distro, the$distro)) {
    parts   <- strsplit(distro, ":", fixed = TRUE)[[1L]]
    distro  <- renv_platform_distro(parts[[1L]])
    version <- if (length(parts) >= 2L) parts[[2L]]
    renv_scope_binding(the, "os", "linux")
    renv_scope_binding(the, "distro", distro)
    renv_scope_binding(the, "platform", list(VERSION_ID = version))
  }

  # compute package records
  records <- renv_sysreqs_records(packages, source, lockfile, recursive)
  renv_sysreqs_records_check(records, lockfile)

  # extract and resolve the system requirements
  sysreqs <- map(records, `[[`, "SystemRequirements")
  sysdeps <- map(sysreqs, renv_sysreqs_resolve)

  # check the package status if possible
  if (check)
    renv_sysreqs_check(sysreqs, prompt = FALSE)

  # report installation commands if requested
  if (report)
    renv_sysreqs_report(sysdeps, distro, collapse)

  # return result
  invisible(sysdeps)

}

renv_sysreqs_report <- function(sysdeps, distro, collapse) {

  # report pre-install commands, if any; these are reported even when no
  # system packages are required, as some requirements (e.g. Rust) are
  # installed by a pre-install command alone
  preinstall <- unique(unlist(map(sysdeps, `[[`, "pre_install")))
  preinstall <- renv_sysreqs_sudo_shell(preinstall)
  if (length(preinstall)) {
    if (interactive()) {
      preamble <- "System pre-requisites can be installed with:"
      bulletin(preamble, preinstall)
    } else {
      writeLines(preinstall)
    }
  }

  # collect all system packages
  syspkgs <- map(sysdeps, `[[`, "packages")
  allpkgs <- sort(unique(unlist(syspkgs)))
  if (empty(allpkgs))
    return(invisible())

  # generate installation commands
  installer <- renv_sysreqs_installer(distro)
  body <- if (collapse) paste(allpkgs, collapse = " ") else allpkgs
  message <- renv_sysreqs_sudo(paste(installer, body))

  if (interactive()) {
    preamble <- "The requisite system packages can be installed with:"
    bulletin(preamble, message)
  } else {
    writeLines(message)
  }

}

renv_sysreqs_root <- function() {
  identical(Sys.info()[["effective_user"]], "root")
}

# Prefix commands with 'sudo', unless we're already running as root (as in
# many containers, where 'sudo' is often not installed). This is for commands
# renv puts together itself, which run a single program; the snippets from the
# system requirements database go through renv_sysreqs_sudo_shell() instead.
renv_sysreqs_sudo <- function(commands) {

  if (empty(commands) || renv_sysreqs_root())
    return(commands)

  paste("sudo", commands)

}

# As renv_sysreqs_sudo(), but for the shell snippets in the system requirements
# database. Snippets which chain or redirect are wrapped, so the whole snippet
# is elevated rather than just its first part.
renv_sysreqs_sudo_shell <- function(commands) {

  if (empty(commands) || renv_sysreqs_root())
    return(commands)

  # rustup installs into the home directory of the user running it, so with
  # 'sudo' it would install Rust for root rather than for the user building
  # packages; the test of the database's pre-install commands lists the rest
  user <- grepl("https://sh.rustup.rs", commands, fixed = TRUE)

  # these commands are for a POSIX shell, even when they're reported on
  # Windows (e.g. for another distro), where shQuote() quotes for cmd.exe
  compound <- !user & grepl("[|&;<>]", commands)
  if (any(compound)) {
    quoted <- map_chr(commands[compound], shQuote, type = "sh")
    commands[compound] <- paste("sh -c", quoted)
  }

  commands[!user] <- paste("sudo", commands[!user])
  commands

}

renv_sysreqs_records <- function(packages, sources, lockfile, recursive) {

  records <- list()
  queue <- as.character(packages)
  tick <- renv_progress_create(length(queue))

  while (length(queue)) {

    package <- queue[[1L]]
    queue <- queue[-1L]
    tick(length(records) + length(queue) + 1L)

    # keep an entry even for packages which could not be resolved
    record <- renv_sysreqs_lookup(package, sources, lockfile)
    records[package] <- list(record)

    # dependencies are taken from the record just resolved, since they
    # can differ between versions of a package
    if (recursive) {
      deps <- renv_graph_deps(record)
      queue <- union(queue, setdiff(deps, names(records)))
    }

  }

  records

}

# A package that no source could describe has the same entry in the result
# as one which declares no system requirements, so say which ones those are.
renv_sysreqs_records_check <- function(records, lockfile) {

  unresolved <- names(records)[map_lgl(records, is.null)]
  if (empty(unresolved))
    return(invisible())

  # the lockfile can know a package's version without describing it;
  # see renv_sysreqs_record_authoritative()
  labels <- map_chr(unresolved, function(package) {
    version <- lockfile[[package]][["Version"]]
    if (is.null(version))
      package
    else
      sprintf("%s [%s]", package, version)
  })

  # R cuts a warning off at the 'warning.length' option (1000 bytes by
  # default), which would hide the packages at the end of a long list;
  # 8170 is the most that R allows
  renv_scope_options(warning.length = 8170L)

  fmt <- "could not determine the system requirements of the following packages: %s"
  warningf(fmt, paste(labels, collapse = ", "))

}

renv_sysreqs_lookup <- function(package, sources, lockfile) {

  version <- NULL
  fallback <- NULL

  for (source in sources) {

    if (source == "lockfile") {

      record <- lockfile[[package]]
      if (is.null(record))
        next

      # older lockfiles don't preserve SystemRequirements in their records,
      # so use those records only as a version hint for the other sources
      if (renv_sysreqs_record_authoritative(record))
        return(record)

      version <- version %||% record[["Version"]]

    } else if (source == "library") {

      record <- catch(renv_snapshot_description(package = package))
      if (inherits(record, "error"))
        next

      # when the package version is known, only use the installed copy if the
      # versions match; keep mismatched copies as a last-resort fallback
      if (is.null(version) || identical(record[["Version"]], version))
        return(record)

      fallback <- fallback %||% record

    } else if (source == "crandb") {

      record <- renv_sysreqs_crandb(package, version)
      if (is.null(record))
        next

      # crandb provides the latest CRAN release when it has no record of the
      # requested version; as with a mismatched installed copy, only use
      # that as a last resort
      if (is.null(version) || identical(record[["Version"]], version))
        return(record)

      fallback <- fallback %||% record

    }

  }

  fallback

}

renv_sysreqs_record_authoritative <- function(record) {

  # records with an explicit SystemRequirements field are always authoritative
  if (!is.null(record[["SystemRequirements"]]))
    return(TRUE)

  # v2 lockfile records preserve all DESCRIPTION fields, so the absence of
  # SystemRequirements implies the package doesn't declare any; detect such
  # records via the presence of fields the v1 format doesn't preserve
  v1fields <- c("Package", "Version", "Source", "Repository", "OS_type", "Requirements", "Hash")
  extra <- setdiff(names(record), v1fields)
  extra <- grep("^(?:Remote|git)", extra, perl = TRUE, invert = TRUE, value = TRUE)

  length(extra) > 0L

}

renv_sysreqs_version <- function(package) {

  # Linux installs packages as type 'source', so ignore binary repositories.
  # a package that no repository has is installed from the cellar
  entry <- catch(
    renv_available_packages_latest_repos(package, type = "source") %||%
      renv_available_packages_latest_cellar(package, type = "source")
  )
  if (inherits(entry, "error"))
    return(NULL)

  entry[["Version"]]

}

renv_sysreqs_crandb <- function(package, version = NULL) {

  # ask crandb about all of the versions of this package at once, so that a
  # version it has no record of can be told apart from a failed request.
  # report a failure as a warning, and return NULL so that the caller can
  # try another source and carry on with the remaining packages
  json <- renv_available_packages_crandb_query(package)
  versions <- json[["versions"]]
  if (empty(versions)) {
    warningf("could not retrieve the record for package '%s' from crandb", package)
    return(NULL)
  }

  # without a known version, use what the repositories would provide
  version <- version %||% renv_sysreqs_version(package)

  # crandb only has records of CRAN releases, so it might not have that
  # version (e.g. a development version from r-universe or GitHub); if so, or
  # if the repositories don't provide the package, use the latest CRAN release
  if (is.null(version) || is.null(versions[[version]]))
    version <- json[["latest"]] %||% names(versions)[[length(versions)]]

  record <- versions[[version]]

  fields <- c("Depends", "Imports", "LinkingTo")
  converted <- catch(renv_sysreqs_crandb_convert(record, fields))
  if (!inherits(converted, "error"))
    return(converted)

  # HACK: crandb mangles repeated dependency names, so it can't report this
  # record's dependencies faithfully (see renv_graph_description_crandb_convert(),
  # #2432). its system requirements are still usable, so resolve just the
  # dependencies the same way installation would
  query <- list(Package = package, Version = version, Source = "Repository")
  desc <- catch(renv_graph_description_repository(query))
  if (inherits(desc, "error")) {
    fmt <- "could not determine the dependencies of package '%s' %s"
    warningf(fmt, package, version)
    desc <- list()
  }

  for (field in fields)
    record[[field]] <- desc[[field]]

  record

}

renv_sysreqs_crandb_convert <- function(record, fields) {

  # crandb provides dependencies as objects mapping packages to constraints
  for (field in fields) {
    value <- record[[field]]
    if (!is.null(value))
      record[[field]] <- renv_graph_description_crandb_convert(value)
  }

  record

}

renv_sysreqs_resolve <- function(sysreqs, rules = renv_sysreqs_rules()) {

  matches <- map(sysreqs, renv_sysreqs_match, rules)
  matches <- unlist(matches, recursive = FALSE)
  if (empty(matches))
    return(NULL)

  # a single SystemRequirements field can match multiple rules,
  # so merge the fields from each matching rule
  merged <- list()
  for (field in c("packages", "pre_install", "post_install")) {
    values <- unlist(map(matches, `[[`, field), recursive = FALSE, use.names = FALSE)
    merged[[field]] <- unique(values)
  }

  merged

}

renv_sysreqs_rules <- function() {
  the$sysreqs <- the$sysreqs %||% renv_sysreqs_rules_impl()
}

renv_sysreqs_rules_impl <- function() {
  rules <- system.file("sysreqs/sysreqs.json", package = "renv")
  renv_json_read(rules)
}

renv_sysreqs_match <- function(sysreq, rules = renv_sysreqs_rules()) {
  matches <- map(rules, renv_sysreqs_match_impl, sysreq)
  reject(matches, is.null)
}

renv_sysreqs_match_impl <- function(rule, sysreq) {

  # check for a match in the declared system requirements
  pattern <- paste(rule$patterns, collapse = "|")
  matches <- grepl(pattern, sysreq, ignore.case = TRUE, perl = TRUE)

  # if we got a match, pull out the dependent packages
  if (matches) {
    for (dependency in rule$dependencies) {
      for (constraint in dependency$constraints) {
        if (renv_sysreqs_satisfies(constraint)) {
          return(dependency)
        }
      }
    }
  }

}

renv_sysreqs_satisfies <- function(constraint) {

  if (constraint$os == the$os) {
    if (constraint$distribution == the$distro) {

      # a constraint without versions holds for every version, so also when
      # the version isn't known: 'sysreqs(distro = "ubuntu")', or a system
      # whose /etc/os-release has no VERSION_ID (#2197). one that lists
      # versions is often a special case for older releases (e.g. adding a
      # PPA), so it holds only for a known version; pkgdepends does the same
      if (is.null(constraint$versions))
        return(TRUE)

      if (!is.null(the$platform$VERSION_ID)) {
        for (version in constraint$versions) {
          if (startsWith(the$platform$VERSION_ID, version)) {
            return(TRUE)
          }
        }
      }
    }
  }

  FALSE

}

renv_sysreqs_aliases <- function(type, syspkgs) {
  case(
    type == "deb" ~ renv_sysreqs_aliases_deb(syspkgs),
    type == "rpm" ~ renv_sysreqs_aliases_rpm(syspkgs)
  )
}

renv_sysreqs_aliases_deb <- function(pkgs) {

  # https://www.debian.org/doc/debian-policy/ch-relationships.html#s-virtual
  #
  # > A virtual package is one which appears in the Provides control field of
  # > another package. The effect is as if the package(s) which provide a
  # > particular virtual package name had been listed by name everywhere the
  # > virtual package name appears. (See also Virtual packages)
  #
  # read the package database, look which packages 'provide' others,
  # and then reverse that map to map virtual packages to the concrete
  # package which provides them
  #
  command <- "dpkg-query -W -f '${Package}=${Provides}\n'"
  output <- system(command, intern = TRUE)
  result <- renv_properties_read(text = output, delimiter = "=")

  # keep only packages which provide other packages
  aliases <- result[nzchar(result)]

  # a package might provide multiple other packages, so split those
  splat <- lapply(aliases, function(alias) {
    parts <- strsplit(alias, ",\\s*", perl = TRUE)[[1L]]
    names(renv_properties_read(text = parts, delimiter = " "))
  })

  # reverse the map, so that we can map virtual packages to the
  # concrete packages which they refer to
  envir <- new.env(parent = emptyenv())
  enumerate(splat, function(package, virtuals) {
    for (virtual in virtuals) {
      envir[[virtual]] <<- c(envir[[virtual]], package)
    }
  })

  # convert to intermediate list
  result <- as.list(envir, all.names = TRUE)

  # return as named character vector
  convert(result, type = "character")

}

renv_sysreqs_aliases_rpm <- function(pkgs) {

  # return early if no packages provided
  if (empty(pkgs))
    return(character())

  # for each package, check if there's another package that 'provides' it
  fmt <- "rpm --query --whatprovides %s --queryformat '%%{Name}\n'"
  args <- paste(renv_shell_quote(pkgs), collapse = " ")
  command <- sprintf(fmt, args)
  result <- suppressWarnings(system(command, intern = TRUE))

  # return as named vector, mapping virtual packages to 'real' packages
  matches <- grep("no package provides", result, fixed = TRUE, invert = TRUE)
  aliases <- result[matches]
  names(aliases) <- pkgs[matches]

  convert(aliases, type = "character")

}

renv_sysreqs_type <- function() {

  # try to infer package type from the known distro
  distro <- the$distro
  if (!is.null(distro)) {

    deb <- c("debian", "ubuntu")
    rpm <- c(
      "centos", "fedora", "opensuse", "opensuse-leap",
      "opensuse-tumbleweed", "redhat", "rocky", "rockylinux",
      "sle", "sles"
    )

    type <- case(
      distro %in% deb ~ "deb",
      distro %in% rpm ~ "rpm"
    )

    if (!is.null(type))
      return(type)

  }

  # fall back to checking which tools are available
  case(
    nzchar(Sys.which("dpkg-query")) ~ "deb",
    nzchar(Sys.which("rpm"))        ~ "rpm"
  )

}

renv_sysreqs_check <- function(sysreqs, prompt) {

  # check the tool used for package queries
  type <- renv_sysreqs_type()
  if (is.null(type))
    return(NULL)

  # figure out which system packages are required
  sysdeps <- map(sysreqs, renv_sysreqs_resolve)
  syspkgs <- map(sysdeps, `[[`, "packages")

  # collect list of all packages discovered
  allsyspkgs <- sort(unique(unlist(syspkgs, use.names = FALSE)))

  # some packages might be virtual packages, and won't be reported as installed
  # when queried. try to resolve those to the actual underlying packages.
  # some examples follows:
  #
  #   Fedora 41:     zlib-devel       => zlib-ng-compat-devel
  #   Ubuntu 24.04:  libfreetype6-dev => libfreetype-dev
  #
  aliases <- renv_sysreqs_aliases(type, allsyspkgs)
  resolvedpkgs <- alias(allsyspkgs, aliases)

  # list all currently-installed packages
  installedpkgs <- case(
    type == "deb" ~ system("dpkg-query -W -f '${Package}\n'", intern = TRUE),
    type == "rpm" ~ system("rpm --query --all --queryformat='%{Name}\n'", intern = TRUE)
  )

  # check for matches
  misspkgs <- setdiff(resolvedpkgs, installedpkgs)
  if (empty(misspkgs))
    return(TRUE)

  # notify the user
  preamble <- "The following required system packages are not installed:"
  postamble <- "The R packages depending on these system packages may fail to install."
  parts <- map(misspkgs, function(misspkg) {
    needs <- map_lgl(syspkgs, function(syspkg) misspkg %in% syspkg)
    list(misspkg, names(syspkgs)[needs])
  })

  lhs <- extract_chr(parts, 1L)
  rhs <- map_chr(extract(parts, 2L), paste, collapse = ", ")
  messages <- sprintf("%s  [required by %s]", format(lhs), rhs)
  bulletin(preamble, messages, postamble)

  installer <- case(
    nzchar(Sys.which("apt"))    ~ "apt install",
    nzchar(Sys.which("dnf"))    ~ "dnf install",
    nzchar(Sys.which("pacman")) ~ "pacman -S",
    nzchar(Sys.which("yum"))    ~ "yum install",
    nzchar(Sys.which("zypper")) ~ "zypper install",
  )

  preamble <- "An administrator can install these packages with:"
  command <- renv_sysreqs_sudo(paste(installer, paste(misspkgs, collapse = " ")))
  bulletin(preamble, command)

  cancel_if(prompt && !proceed())

}

renv_sysreqs_installer <- function(distro) {

  installer <- getOption("renv.sysreqs.installer", default = NULL)
  if (!is.null(installer))
    return(installer)

  # apk doesn't prompt, and rejects '-y'
  case(
    distro == "alpine"     ~ "apk add",
    distro == "centos"     ~ "yum install -y",
    distro == "debian"     ~ "apt install -y",
    distro == "fedora"     ~ "dnf install -y",
    distro == "opensuse"   ~ "zypper install -y",
    distro == "redhat"     ~ "dnf install -y",
    distro == "rockylinux" ~ "dnf install -y",
    distro == "sle"        ~ "zypper install -y",
    distro == "ubuntu"     ~ "apt install -y",
    ~ "<install>"
  )
}

renv_sysreqs_update <- function() {

  # save path to sysreqs folder
  dest <- renv_path_normalize("inst/sysreqs/sysreqs.json")

  # move to temporary directory
  renv_scope_tempdir()

  # clone the system requirements repository
  args <- c("clone", "--depth", "1", "https://github.com/rstudio/r-system-requirements")
  renv_system_exec("git", args, action = "cloing rstudio/r-system-requirements")

  # read all of the rules from the requirements repository
  files <- list.files(
    path = "r-system-requirements/rules",
    pattern = "[.]json$",
    full.names = TRUE
  )

  contents <- map(files, renv_json_read)

  # give names without extensions for these files
  names <- basename(files)
  idx <- map_int(gregexpr(".", names, fixed = TRUE), tail, n = 1L)
  names(contents) <- substr(names, 1L, idx - 1L)

  # write to sysreqs.json
  renv_json_write(contents, file = dest)

}

# the installed versions of a set of system packages, as a named list.
# packages which are not installed are omitted
renv_sysreqs_versions <- function(type, packages) {

  if (empty(packages))
    return(list())

  # dpkg knows about packages which were removed but not purged (the
  # 'config-files' state), and reports their versions, so ask for the status
  # too. rpm only knows about installed packages
  if (type == "deb") {
    command <- "dpkg-query"
    args <- c("-W", "-f", shQuote("${Package} ${Version} ${db:Status-Status}\\n"))
  } else if (type == "rpm") {
    command <- "rpm"
    args <- c("-q", "--qf", shQuote("%{NAME} %{VERSION}-%{RELEASE} installed\\n"))
  } else {
    return(list())
  }

  # both tools report on the packages they do know about even when
  # some are missing, so ignore the resulting non-zero exit status
  output <- suppressWarnings(
    system2(
      command = command,
      args    = c(args, shQuote(packages)),
      stdout  = TRUE,
      stderr  = FALSE
    )
  )

  renv_sysreqs_versions_parse(output, packages)

}

# parse '<package> <version> <status>' lines as emitted above
renv_sysreqs_versions_parse <- function(output, packages) {

  parts <- strsplit(as.character(output), " ", fixed = TRUE)
  parts <- filter(parts, function(part) {
    length(part) == 3L &&
      part[[1L]] %in% packages &&
      identical(part[[3L]], "installed")
  })

  versions <- extract_chr(parts, 2L)
  names(versions) <- extract_chr(parts, 1L)
  as.list(versions[order(names(versions))])

}
