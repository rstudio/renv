
# whether Bioconductor integration is enabled for this project; when disabled,
# renv will not infer a Bioconductor source, activate Bioconductor repositories,
# or write a Bioconductor entry into the lockfile
# https://github.com/rstudio/renv/issues/2128
renv_bioconductor_enabled <- function(project = NULL) {
  settings$bioconductor.enabled(project = project)
}

# determine whether a package's DESCRIPTION indicates it should be retrieved
# from Bioconductor -- that is, from the "auxiliary" Bioconductor repositories
# rather than from the user's regular (CRAN-like) repositories.
#
# this is deliberately a question about where the package was *obtained*, not
# about where it originated. a genuine Bioconductor package can also be served
# from a CRAN-like repository (e.g. a Posit Package Manager "R repository" that
# mixes CRAN and Bioconductor packages); when it is, renv should restore it from
# that repository, so we must answer FALSE.
#
# the result governs both directions of the same decision:
#   - on snapshot/restore, whether the package's Source is "Bioconductor"
#   - on install, whether to activate the Bioconductor repositories before
#     resolving its dependencies (see renv_retrieve_*, renv_graph_*)
# both want the same answer because both turn on the same fact: was this copy
# obtained from Bioconductor? if not, the repository it came from supplies its
# Bioconductor dependencies too, so the Bioconductor repositories must stay out
# of the way.
# https://github.com/rstudio/renv/issues/2128
renv_description_bioconductor <- function(dcf) {

  # 'biocViews' is necessary but not sufficient: some CRAN packages declare it
  # too, so on its own it cannot prove the package came from Bioconductor
  if (!nzchar(dcf[["biocViews"]] %||% ""))
    return(FALSE)

  # the 'Repository' field records where the package was obtained, and when
  # present it is decisive. the definitive Bioconductor stamp is 'Bioconductor
  # <version>': bioconductor.org uses it, and Posit Package Manager Bioconductor
  # repositories include 'Bioconductor' in the stamp too (possibly alongside a
  # custom repository name).
  repository <- dcf[["Repository"]] %||% ""
  if (grepl("Bioconductor", repository, ignore.case = TRUE))
    return(TRUE)

  # Bioconductor also ships binaries via r-universe, where the 'Repository'
  # stamp is a 'https://bioc-*.r-universe.dev' URL that carries no
  # 'Bioconductor' in it. accept that specific shape -- but nothing broader: a
  # bare 'bioc' could appear in an unrelated repository name, and a
  # non-Bioconductor r-universe is not Bioconductor, so both signals are
  # required.
  if (grepl("bioc", repository, ignore.case = TRUE) &&
      grepl("r-universe[.]dev", repository, ignore.case = TRUE))
    return(TRUE)

  # any other non-empty 'Repository' value (CRAN, RSPM, a custom repo name, a
  # non-Bioconductor r-universe, ...) means the package was obtained from there,
  # so it is not Bioconductor and should be restored from that repository. this
  # is what separates a genuine Bioconductor install from a Bioconductor package
  # re-served by a CRAN-like repository: Posit Package Manager stamps
  # 'Repository: RSPM' on the latter even though it still carries Bioconductor
  # git provenance.
  # https://github.com/rstudio/renv/issues/2128
  if (nzchar(repository))
    return(FALSE)

  # no 'Repository' stamp at all: nothing records where this copy was obtained,
  # so trust 'biocViews'. this is how bioconductor.org binaries arrive (they
  # carry only Bioconductor git provenance, e.g. a 'git_url' on the Bioconductor
  # git server), and it also covers very old or source-installed Bioconductor
  # packages that were never stamped with any provenance fields at all. this is
  # renv's long-standing behaviour, and it is only reached when 'Repository' is
  # absent, so it cannot misclassify an RSPM-served package -- that carries a
  # 'Repository' stamp and was rejected above. (a non-Bioconductor package that
  # declares 'biocViews' and is installed with no 'Repository' stamp -- e.g. via
  # 'R CMD INSTALL' of a source tarball -- would be treated as Bioconductor
  # here, but such installs are rare; the common ones, GitHub and local, declare
  # a 'RemoteType' and are classified before this function is consulted.)
  TRUE

}

# Maps each release of Bioconductor to the version of R it is built for, as
# the catalog of its packages records them: renv_bioconductor_catalog_update()
# copies them from 'r_ver_for_bioc_ver' in https://bioconductor.org/config.yaml.
# That's a one-to-one mapping, so a release never pairs with more than one
# version of R -- note that the extra 'future' row reported by
# BiocManager::.version_map() is BiocManager extrapolating from the newest
# release, not something Bioconductor publishes.
#
# Only those pairings are known. renv_bioconductor_validate() says nothing
# about a release it doesn't recognize, and staying silent about a release we
# haven't heard of is much cheaper than cautioning someone about a mismatch we
# only guessed at.
renv_bioconductor_versions <- function() {
  catalog <- renv_bioconductor_catalog()
  as.list(c(catalog$releases, catalog$devel))
}

renv_bioconductor_validate <- function(version, prompt = interactive()) {

  # check for the requested Bioconductor version in our internal version map;
  # if it doesn't exist, then just assume compatibility
  #
  # we previously used BiocManager for this, but because it makes web requests,
  # this can be prohibitively slow for certain users
  #
  # https://github.com/rstudio/renv/issues/2091
  biocversions <- renv_bioconductor_versions()
  rversion <- biocversions[[version]]
  if (is.null(rversion))
    return(TRUE)

  # check that the version of R in use matches what Bioconductor requires
  ok <- renv_version_eq(rversion, getRversion(), n = 2L)
  if (ok)
    return(TRUE)

  fmt <- lines(
    "You are using Bioconductor %1$s, which is not compatible with R %2$s.",
    "Use 'renv::init(bioconductor = TRUE)' to re-initialize this project with the appropriate Bioconductor release.",
    if (renv_package_installed("BiocVersion"))
      "Please uninstall the 'BiocVersion' package first, with `remove.packages(\"BiocVersion\")`."
  )

  caution(fmt, version, getRversion())

  if (prompt) {
    writef("")
    response <- ask("Would you still like to use this version of Bioconductor?")
    cancel_if(!response)
  }

  TRUE

}

renv_bioconductor_init <- function(library = NULL, lockfile = NULL) {
  renv_scope_options(renv.verbose = FALSE)

  library <- library %||% renv_libpaths_active()
  if (renv_package_installed("BiocManager", lib.loc = library))
    return(TRUE)

  # if the lockfile records a version of BiocManager, install that one rather
  # than the latest: finding the latest version requires querying the active
  # repositories, even when the recorded version is available in the cache
  # https://github.com/rstudio/renv/issues/1902
  record <- lockfile$Packages[["BiocManager"]]
  packages <- if (is.null(record)) "BiocManager" else list(BiocManager = record)

  # don't use pak here: this can run while a project is being loaded, before
  # RENV_PROJECT is set, and pak's subprocess only skips the project profile
  # when it is. the subprocess would then load the project too, and try to
  # install BiocManager with a pak subprocess of its own
  # https://github.com/rstudio/renv/issues/1628
  renv_scope_options(renv.config.pak.enabled = FALSE)

  # install only what BiocManager needs, from the regular repositories: it
  # suggests BiocVersion, which only Bioconductor has, and looking for that
  # there would install BiocManager again
  # https://github.com/rstudio/renv/issues/2771
  ensure_directory(library)
  install(packages, library = library, prompt = FALSE, dependencies = "strong")

  TRUE

}

renv_bioconductor_version <- function(project, refresh = FALSE) {

  # check and see if we have an override via option
  version <- getOption("renv.bioconductor.version")
  if (!is.null(version))
    return(version)

  # check and see if the project has been configured to use a specific
  # Bioconductor release
  if (!refresh) {
    version <- settings$bioconductor.version(project = project)
    if (length(version))
      return(version)
  }

  # if BiocVersion is installed, use it
  if (renv_package_available("BiocVersion"))
    return(format(packageVersion("BiocVersion")[1, 1:2]))

  # make sure BiocManager is available
  renv_bioconductor_init()

  # otherwise, ask BiocManager
  if (renv_package_available("BiocManager")) {
    BiocManager <- renv_scope_biocmanager()
    format(BiocManager$version())
  }

}

# does Bioconductor support the version of R currently running?
#
# BiocManager maps each version of R to one or more Bioconductor releases, each
# with a status ('release', 'devel', 'out-of-date', or 'future'). when R is
# newer than any usable Bioconductor release -- for example, on R-devel before
# Bioconductor has caught up -- the only entry for that version of R is a
# 'future' release, which has no installable packages yet.
renv_bioconductor_supported <- function() {

  if (!renv_package_available("BiocManager"))
    return(FALSE)

  # read BiocManager's R-to-Bioconductor version map
  map <- catch({
    BiocManager <- renv_scope_biocmanager()
    BiocManager$.version_map()
  })

  ok <-
    !inherits(map, "error") &&
    is.data.frame(map) &&
    all(c("R", "BiocStatus") %in% names(map))

  if (!ok)
    return(FALSE)

  # require an entry for the running version of R whose Bioconductor release has
  # a usable status (anything other than 'future', which has no packages yet)
  rversion <- paste(getRversion()[1L, 1L:2L])
  matches <- as.character(map$R) == rversion & as.character(map$BiocStatus) != "future"
  any(matches)

}

# Returns the union of the inferred Bioconductor repositories, together with the
# current value of the 'repos' R option. The Bioconductor repositories are
# placed first in the repository list.
renv_bioconductor_repos <- function(project = NULL, version = NULL) {

  # allow bioconductor repos override
  repos <- getOption("renv.bioconductor.repos")
  if (!is.null(repos))
    return(repos)

  # make sure BiocManager is available
  renv_bioconductor_init()

  # read Bioconductor version (normally set during restore)
  version <- version %||% renv_bioconductor_version(project = project)

  # get current repositories
  repos <- getOption("repos")

  # read Bioconductor repositories
  biocrepos <- renv_bioconductor_repos_biocmanager(version)

  # overlay new repos on old repos (this helps preserve ordering)
  # https://github.com/rstudio/renv/issues/2128
  repos[names(biocrepos)] <- biocrepos
  repos

}

# which of 'repos' are Bioconductor's, as BiocManager adds them? they have
# the names it gives them (see BiocManager:::.repositories_bioc()), or URLs
# that end as Bioconductor lays them out: the release, then the repository
# ('3.20/bioc', '3.20/data/annotation'), on bioconductor.org, a mirror or P3M,
# however the repository is named. other names that start with or contain
# 'BioC' ('BioChem', 'my-Bioc-mirror') don't tell, nor does the host, as a host
# that mirrors Bioconductor may serve CRAN too
renv_bioconductor_repos_which <- function(repos) {

  names <- names(repos) %||% character(length(repos))
  urls <- renv_ppm_normalize(as.character(repos))

  known <- "^BioC(soft|ann|exp|workflows|books|containers)$"
  layout <- "/[0-9]+[.][0-9]+/(bioc|data/annotation|data/experiment|workflows|books)/?$"

  grepl(known, names) | grepl(layout, urls)

}

renv_bioconductor_repos_biocmanager <- function(version) {

  BiocManager <- renv_scope_biocmanager()
  version <- version %||% BiocManager$version()

  tryCatch(
    BiocManager$.repositories(site_repository = character(), version = version),
    error = function(e) {
      BiocManager$repositories(version = version)
    }
  )

}

renv_bioconductor_required <- function(records) {

  for (record in records)
    if (identical(record$Source, "Bioconductor"))
      return(TRUE)

  FALSE

}

# does the Bioconductor release that would be used have a package? this is
# answered from the catalog of each release's packages that renv bundles, so
# that a name Bioconductor doesn't have, such as a typo, is turned away without
# installing BiocManager or downloading Bioconductor's indexes. TRUE or FALSE,
# or NA when the catalog can't say
# https://github.com/rstudio/renv/issues/2771
renv_bioconductor_catalog_has <- function(package, project = NULL) {

  # repositories set by hand may have any package
  if (!is.null(getOption("renv.bioconductor.repos")))
    return(NA)

  catalog <- renv_bioconductor_catalog()
  if (empty(catalog$releases))
    return(NA)

  release <- renv_bioconductor_catalog_release(project, catalog)
  if (is.null(release) || !release %in% names(catalog$releases))
    return(NA)

  # e.g. 'limma 3.8-3.24', or 'graph 3.8-3.12,3.15-3.24'
  prefix <- paste0(package, " ")
  line <- catalog$packages[startsWith(catalog$packages, prefix)]
  if (empty(line))
    return(FALSE)

  ranges <- strsplit(substring(line[[1L]], nchar(prefix) + 1L), ",", fixed = TRUE)[[1L]]
  release <- numeric_version(release)
  for (range in ranges) {
    bounds <- numeric_version(strsplit(range, "-", fixed = TRUE)[[1L]])
    if (release >= bounds[[1L]] && release <= bounds[[length(bounds)]])
      return(TRUE)
  }

  FALSE

}

# the catalog written by renv_bioconductor_catalog_update(): the version of R
# each release is for, that of the release in development, and a line for each
# package naming the releases that have it
renv_bioconductor_catalog <- function() {

  the$bioconductor_catalog <- the$bioconductor_catalog %||% {

    path <- system.file("bioconductor/packages.txt", package = "renv")
    lines <- if (nzchar(path)) readLines(path, warn = FALSE)
    lines <- lines[nzchar(lines) & !startsWith(lines, "#")]

    # package names start with a letter, and releases with a digit
    isrelease <- grepl("^[0-9]", lines)
    fields <- strsplit(lines[isrelease], " ", fixed = TRUE)
    releases <- map_chr(fields, `[[`, 2L)
    names(releases) <- map_chr(fields, `[[`, 1L)
    devel <- lengths(fields) > 2L

    list(
      releases = releases[!devel],
      devel    = releases[devel],
      packages = lines[!isrelease]
    )

  }

}

# the release that renv_bioconductor_version() would use, where it can be told
# without BiocManager, or NULL
renv_bioconductor_catalog_release <- function(project, catalog) {

  version <- getOption("renv.bioconductor.version")
  if (is.null(version))
    version <- settings$bioconductor.version(project = project)

  # a release named as 'release' or 'devel' isn't one the catalog lists
  if (length(version)) {
    version <- catch(format(numeric_version(version)[1L, 1:2]))
    if (inherits(version, "error"))
      return(NULL)
    return(version)
  }

  # a BiocVersion whose version can't be read leaves the release unknown
  if (renv_package_available("BiocVersion")) {
    version <- catch(format(packageVersion("BiocVersion")[1L, 1:2]))
    if (inherits(version, "error"))
      return(NULL)
    return(version)
  }

  renv_bioconductor_catalog_default(catalog, getRversion())

}

# the release that BiocManager uses with a version of R, which is the newest
# one for it. that's known once no more releases will be made for that version
# of R: when the release in development is for a newer one
renv_bioconductor_catalog_default <- function(catalog, rversion) {

  rversion <- numeric_version(rversion)[1L, 1:2]
  if (rversion >= numeric_version(catalog$devel))
    return(NULL)

  releases <- names(catalog$releases)[catalog$releases == format(rversion)]
  if (length(releases))
    releases[[length(releases)]]

}

# writes the catalog that renv_bioconductor_catalog() reads. run it from a
# checkout of renv, as with renv_sysreqs_update(), once a Bioconductor release
# is out, so that a release of renv knows of it
renv_bioconductor_catalog_update <- function(from = "3.8") {

  dest <- file.path(getwd(), "inst/bioconductor/packages.txt")

  # the releases, and the version of R each is for
  config <- renv_yaml_load(readLines("https://bioconductor.org/config.yaml", warn = FALSE))
  rversions <- unlist(config$r_ver_for_bioc_ver)
  devel <- config$devel_version

  versions <- numeric_version(names(rversions))
  keep <- versions >= from & versions <= config$release_version
  releases <- names(rversions)[keep][order(versions[keep])]

  # the packages in each release, and the releases that have each package
  packages <- map(releases, renv_bioconductor_catalog_update_packages)
  lines <- renv_bioconductor_catalog_ranges(releases, packages)

  header <- c(
    "# The packages in each Bioconductor release, which renv reads to tell that",
    "# Bioconductor doesn't have a package without asking it. Written by",
    "# renv:::renv_bioconductor_catalog_update(); not edited by hand.",
    "#",
    "# A line for each release gives the version of R it's for. The last one,",
    "# marked 'devel', is in development, and its packages aren't listed. A line",
    "# for each package gives the releases that have it.",
    ""
  )

  ensure_parent_directory(dest)
  writeLines(
    c(
      header,
      paste(releases, rversions[releases]),
      paste(devel, rversions[[devel]], "devel"),
      "",
      lines
    ),
    con = dest
  )

}

# the packages in a Bioconductor release, from each of its repositories
# a line for each package in 'packages', the packages in each of 'releases',
# naming the runs of consecutive releases that have it: 'limma 3.8-3.24', or
# 'graph 3.8-3.12,3.15-3.24'
renv_bioconductor_catalog_ranges <- function(releases, packages) {

  all <- sort(unique(unlist(packages)), method = "radix")
  present <- vapply(packages, function(names) all %in% names, logical(length(all)))
  present <- matrix(present, nrow = length(all))

  lines <- character(length(all))
  for (i in seq_along(all)) {
    index <- which(present[i, ])
    runs <- split(index, cumsum(c(1L, diff(index) != 1L)))
    ranges <- map_chr(runs, function(run) paste(unique(releases[range(run)]), collapse = "-"))
    lines[[i]] <- paste(all[[i]], paste(ranges, collapse = ","))
  }

  lines

}

renv_bioconductor_catalog_update_packages <- function(release) {

  # each release has these repositories, and the books from 3.12 on. a
  # repository that can't be read, or lists no packages, stops the update
  # rather than leave its packages out of the catalog
  repos <- c("bioc", "data/annotation", "data/experiment", "workflows")
  if (numeric_version(release) >= "3.12")
    repos <- c(repos, "books")

  packages <- character()
  for (repo in repos) {

    url <- sprintf("https://bioconductor.org/packages/%s/%s/src/contrib/PACKAGES", release, repo)
    fields <- grep("^Package:", readLines(url, warn = FALSE), value = TRUE)
    if (empty(fields))
      stopf("no packages were found in '%s'", url)

    packages <- c(packages, trimws(sub("^Package:", "", fields)))

  }

  sort(unique(packages), method = "radix")

}
