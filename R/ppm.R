
renv_ppm_parse <- function(url) {

  pattern <- paste0(
    "^",                                 # start of url
    "(?<root>",                          # start of root of url
      "(?<scheme>[^:]+)://",             # scheme
      "(?<authority>[^/]+)",             # authority
    ")/",                                # end of root of url
    "(?<repos>[^/]+)/",                  # repository name
    "(?:",                               # begin optional binary parts
      "(?<binary>__[^_]+__)/",           # binary prefix
      "(?<platform>[^/]+)/",             # platform for binaries
    ")?",                                # end optional binary parts
    "(?<snapshot>[^/]+)",                # snapshot
    "$"
  )

  matches <- gregexpr(pattern, url, perl = TRUE)[[1]]
  starts <- attr(matches, "capture.start")
  ends <- starts + attr(matches, "capture.length") - 1
  strings <- substring(url, starts, ends)
  names(strings) <- attr(matches, "capture.names")

  if (length(strings) == 0L || !any(nzchar(strings)))
    return(NULL)

  as.list(c(url = url, strings))

}

renv_ppm_normalize <- function(url) {
  url <- sub("/__[^_]+__/[^/]+/", "/", url)
  sub("/bin/linux/[^/]+/[^/]+/?$", "", url)
}

# the source repository to record in place of a binary repository, where
# renv_ppm_transform() could turn it back into a binary repository; nothing
# else would, so any other binary repository is left as it is (#2605)
renv_ppm_source <- function(url) {

  srcurl <- renv_ppm_normalize(url)

  # renv_ppm_transform_impl() accepts only '<repository>/<snapshot>', and
  # the root of an r-universe
  path <- sub("^[^:]+://[^/]*", "", srcurl)
  accepted <- grepl("^/[^/]+/[^/]+", path) | renv_ppm_runiverse(srcurl)
  srcurl[!accepted] <- url[!accepted]

  srcurl

}

# is this the repository of an r-universe? each universe serves its Linux
# binaries from '<universe>/bin/linux/<distribution>-<architecture>/<R version>',
# along with the sources of the packages it has no binaries of for that
# platform. see https://docs.r-universe.dev/install/binaries.html
renv_ppm_runiverse <- function(url) {
  grepl("^https?://[^/]+[.]r-universe[.]dev/*$", url)
}

renv_ppm_runiverse_binurl <- function(url, platform) {
  version <- renv_version_maj_min(getRversion())
  subdir <- sprintf("bin/linux/%s-%s/%s", platform, R.version$arch, version)
  paste(sub("/+$", "", url), subdir, sep = "/")
}

# the repositories to use on this platform in place of those in a lockfile,
# which can name binary repositories for the platform it was written on
renv_ppm_retarget <- function(repos) {

  repos <- convert(repos, "character")
  srcurls <- renv_ppm_normalize(repos)
  binurls <- renv_ppm_transform(srcurls)

  # on Linux, the source repository is of no use in place of a binary
  # repository unless its host turns out to be a Package Manager instance
  if (identical(renv_ppm_os(), "__linux__")) {
    unchanged <- binurls == srcurls
    binurls[unchanged] <- repos[unchanged]
  }

  binurls

}

# the repositories of a lockfile, in place of the repositories that
# renv_ppm_retarget() gives for them on this platform. a lockfile is written
# from the session's repositories, and the source repository used in place
# of a binary repository doesn't say which binary repository that was (#2627)
renv_ppm_unretarget <- function(repos, locked) {

  # on Linux, a repository is only replaced by one that renv_ppm_source()
  # gives the same source repository for, and working out which one can mean
  # asking the repository's host
  if (identical(renv_ppm_os(), "__linux__"))
    return(repos)

  locked <- convert(locked, "character")
  retargeted <- renv_ppm_retarget(locked)

  index <- match(names(repos), names(locked))
  loaded <- !is.na(index) & repos == retargeted[index]
  repos[loaded] <- locked[index[loaded]]

  repos

}

renv_ppm_is_manylinux <- function(url) {
  grepl("/__linux__/manylinux_\\d+_\\d+/", url)
}

renv_ppm_transform <- function(repos = getOption("repos")) {
  map_chr(repos, function(url) {
    tryCatch(
      renv_ppm_transform_impl(url),
      error = function(e) url
    )
  })
}

renv_ppm_transform_impl <- function(url) {

  # if this function is being called as part of `install(..., type = "source')`
  # then we want to transform binary URLs to source URLs here
  if (identical(the$install_pkg_type, "source"))
    return(renv_ppm_normalize(url))

  # repository URL transformation is only necessary on Linux
  os <- renv_ppm_os()
  if (!identical(os, "__linux__"))
    return(url)

  # check for a known platform
  platform <- renv_ppm_platform()
  if (is.null(platform))
    return(url)

  # don't transform non-https URLs
  if (!grepl("^https?://", url))
    return(url)

  # manylinux URLs are already in the desired format
  if (renv_ppm_is_manylinux(url))
    return(url)

  # as are bin/linux URLs: <repo>/<snapshot>/bin/linux/<platform>/<R version>
  if (grepl("/bin/linux/[^/]+/[^/]+/?$", url))
    return(url)

  # if this already appears to be a binary URL, then avoid
  # transforming it
  if (grepl("/__[^_]+__/", url))
    return(url)

  # try to parse the repository URL
  parts <- catch(renv_url_parse(url))
  if (inherits(parts, "error"))
    return(url)

  # check if this is an 'ignored' URL; that is, a repository which we
  # know is not a PPM URL
  mirrors <- renv_cran_mirrors()
  ignored <- c(
    getOption("renv.ppm.ignoredUrls", default = character()),
    settings$ppm.ignored.urls(),
    mirrors
  )

  if (sub("/+$", "", url) %in% sub("/+$", "", ignored))
    return(url)

  # an r-universe answers for any platform, with sources where it has no
  # binaries, so there is nothing to ask it first
  if (renv_ppm_runiverse(url))
    return(renv_ppm_runiverse_binurl(url, platform))

  # only attempt to transform URLs that are formatted like PPM urls:
  #
  #   https://ppm.company.org/cran/checkpoint/id
  #
  # in particular, there should be at least two trailing
  # alphanumeric path components
  pattern <- "/[^/]+/[^/]+"
  if (!grepl(pattern, parts$path))
    return(url)

  # if this is a 'known' PPM instance, then skip the query step
  known <- c(
    dirname(dirname(config$ppm.url())),
    getOption("renv.ppm.repos", default = NULL)
  )

  if (any(startsWith(url, known))) {
    parts <- c(dirname(url), "__linux__", platform, basename(url))
    binurl <- paste(parts, collapse = "/")
    return(binurl)
  }

  # try to query the status endpoint -- if this fails,
  # assume the repository is not a ppm URL
  base <- dirname(dirname(url))
  status <- catch(renv_ppm_status(base))
  if (inherits(status, "error"))
    return(url)

  # iterate through distros and check for a match
  for (distro in status$distros) {

    ok <-
      identical(distro$binaryURL, platform) &&
      identical(distro$binaries, TRUE)

    if (ok) {
      parts <- c(dirname(url), "__linux__", platform, basename(url))
      binurl <- paste(parts, collapse = "/")
      return(binurl)
    }

  }

  # no match; return url as-is
  url

}

renv_ppm_status <- function(base) {
  memoize(
    key   = base,
    value = catch(renv_ppm_status_impl(base))
  )
}

renv_ppm_status_impl <- function(base) {

  # use a shorter delay to avoid hanging a session
  renv_scope_options(
    renv.config.connect.timeout = 10L,
    renv.config.connect.retry   = 1L
  )

  # attempt the download
  endpoint <- file.path(base, "__api__/status")
  destfile <- renv_scope_tempfile("renv-ppm-status-", fileext = ".json")
  quietly(download(endpoint, destfile))

  # read the downloaded JSON
  renv_json_read(destfile)

}

renv_ppm_platform <- function(file = "/etc/os-release") {

  platform <- Sys.getenv("RENV_PPM_PLATFORM", unset = NA)
  if (!is.na(platform))
    return(platform)

  platform <- Sys.getenv("RENV_RSPM_PLATFORM", unset = NA)
  if (!is.na(platform))
    return(platform)

  if (renv_platform_windows())
    return("windows")

  if (renv_platform_macos())
    return("macos")

  platform <- renv_ppm_platform_impl(file)
  if (is.null(platform))
    return(NULL)

  # https://github.com/rstudio/renv/issues/2227
  if (startsWith(platform, "opensuse15"))
    return("opensuse156")

  platform

}

renv_ppm_platform_impl <- function(file = "/etc/os-release") {

  if (file.exists(file)) {

    properties <- renv_properties_read(
      path      = file,
      delimiter = "=",
      dequote   = TRUE
    )

    id <- properties$ID %||% ""

    # handle distros based on Ubuntu
    if ("UBUNTU_CODENAME" %in% names(properties)) {
      id <- "ubuntu"
      properties$VERSION_CODENAME <- properties$UBUNTU_CODENAME
    }

    case(
      identical(id, "ubuntu")    ~ renv_ppm_platform_ubuntu(properties),
      identical(id, "centos")    ~ renv_ppm_platform_el(properties),
      identical(id, "rhel")      ~ renv_ppm_platform_el(properties),
      identical(id, "rocky")     ~ renv_ppm_platform_el(properties),
      identical(id, "almalinux") ~ renv_ppm_platform_el(properties),
      grepl("suse\\b", id)       ~ renv_ppm_platform_suse(properties),
      identical(id, "sles")      ~ renv_ppm_platform_sles(properties),
      identical(id, "debian")    ~ renv_ppm_platform_debian(properties),
      identical(id, "amzn")      ~ renv_ppm_platform_amzn(properties)
    )

  }

}

renv_ppm_platform_ubuntu <- function(properties) {

  codename <- properties$VERSION_CODENAME
  if (is.null(codename))
    return(NULL)

  codename

}

# Enterprise Linux distributions all share the same PPM binaries, published
# under a 'centos' prefix for releases before 9 and 'rhel' from 9 onwards.
renv_ppm_platform_el <- function(properties) {

  # VERSION_ID may be absent or empty on some minimal images
  id <- properties$VERSION_ID
  if (is.null(id) || !nzchar(id))
    return(NULL)

  # take just the major version; VERSION_ID may include a minor part (e.g. 9.2)
  version <- strsplit(id, ".", fixed = TRUE)[[1L]][[1L]]

  major <- suppressWarnings(as.integer(version))
  if (is.na(major))
    return(NULL)

  name <- if (major < 9L) "centos" else "rhel"
  paste0(name, version)

}

renv_ppm_platform_suse <- function(properties) {

  id <- properties$VERSION_ID
  if (is.null(id))
    return(NULL)

  parts <- strsplit(id, ".", fixed = TRUE)[[1L]]
  paste0("opensuse", parts[[1L]], parts[[2L]])

}

renv_ppm_platform_sles <- function(properties) {

  id <- properties$VERSION_ID
  if (is.null(id))
    return(NULL)

  parts <- strsplit(id, ".", fixed = TRUE)[[1L]]
  paste0("opensuse", parts[[1L]], parts[[2L]])

}

renv_ppm_platform_debian <- function(properties) {

  codename <- properties$VERSION_CODENAME
  if (is.null(codename))
    return(NULL)

  codename

}

renv_ppm_platform_amzn <- function(properties) {

  id <- properties$VERSION_ID
  if (is.null(id))
    return(NULL)

  if (numeric_version(id) == "2")
    return("centos7")

  return(NULL)

}

renv_ppm_os <- function() {

  os <- Sys.getenv("RENV_PPM_OS", unset = NA)
  if (!is.na(os))
    return(os)

  os <- Sys.getenv("RENV_RSPM_OS", unset = NA)
  if (!is.na(os))
    return(os)

  if (renv_platform_windows())
    "__windows__"
  else if (renv_platform_macos())
    "__macos__"
  else if (renv_platform_linux())
    "__linux__"

}


renv_ppm_enabled <- function() {

  # allow environment variable override
  enabled <- Sys.getenv("RENV_PPM_ENABLED", unset = NA)
  if (!is.na(enabled))
    return(truthy(enabled, default = TRUE))

  # support older options as well
  enabled <- Sys.getenv("RENV_RSPM_ENABLED", unset = NA)
  if (!is.na(enabled))
    return(truthy(enabled, default = TRUE))

  # check for project setting
  enabled <- settings$ppm.enabled()
  if (!is.null(enabled))
    return(enabled)

  # otherwise, use configuration option
  config$ppm.enabled()

}
