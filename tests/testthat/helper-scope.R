
renv_tests_scope <- function(packages = character(),
                             project  = NULL,
                             isolated = FALSE,
                             libpaths = FALSE,
                             scope    = parent.frame())
{
  # use private repositories in this scope
  renv_tests_scope_repos(scope = scope)

  # disable network-backed crandb lookups; test fixture packages
  # (e.g. "breakfast") collide with real CRAN package names
  renv_tests_scope_crandb(enabled = FALSE, scope = scope)

  # use sandbox in this scope, to guard against packages like 'bread'
  # being installed into the system library
  renv_scope_sandbox(scope = scope)

  # most tests will call init() which changes `R_LIBS_USER`;
  # this ensures we reset to the original value when the test is done
  renv_scope_envvars(R_LIBS_USER = NULL, scope = scope)

  # also ensure we 'exit' the current project after completion
  renv_scope_envvars(RENV_PROJECT = "", scope = scope)

  # if we're trying to be isolated from other test infrastructure
  if (isolated) {
    root <- tempfile("renv-root-")
    ensure_directory(root)
    renv_scope_envvars(RENV_PATHS_ROOT = root, scope = scope)
  }

  # move to own test directory
  project <- project %||% renv_scope_tempfile("renv-test-", scope = scope)
  ensure_directory(project)
  renv_scope_wd(project, scope = scope)

  # scope project here so that it's unset after load, just in case
  defer(renv_project_clear(), scope = scope)

  # create empty renv directory
  dir.create("renv")

  # create file with dependencies
  code <- sprintf("library(%s)", packages)
  writeLines(code, "dependencies.R")

  # use a temporary user directory so that package-type projects
  # don't write into the persistent user library directory
  userdir <- renv_scope_tempfile("renv-userdir-", scope = scope)
  renv_scope_options(renv.userdir.override = userdir, scope = scope)

  # use temporary library
  library <- renv_scope_tempfile("renv-library-", scope = scope)
  ensure_directory(library)
  renv_scope_libpaths(c(library, if (libpaths) .libPaths()), scope = scope)

  # return path to project directory
  invisible(renv_path_normalize(project))
}

renv_tests_scope_repos <- function(scope = parent.frame()) {

  # get path to on-disk repository
  repopath <- renv_tests_repopath()

  # update our repos option
  fmt <- if (renv_platform_windows()) "file:///%s" else "file://%s"
  repos <- c(CRAN = sprintf(fmt, repopath))

  renv_scope_options(
    pkgType = "source",
    repos   = repos,
    scope   = scope
  )

}

# use a repository holding only the packages described, each one given as
# the text of its DESCRIPTION file, in place of the test repository
renv_tests_scope_repos_custom <- function(descriptions, scope = parent.frame()) {

  repopath <- renv_scope_tempfile("renv-repos-", scope = scope)
  contrib <- file.path(repopath, "src/contrib")
  ensure_directory(contrib)

  sources <- renv_scope_tempfile("renv-sources-", scope = scope)
  ensure_directory(sources)
  renv_scope_wd(sources)

  for (description in descriptions) {
    desc <- renv_dcf_read(text = description)
    ensure_directory(desc$Package)
    writeLines(description, con = file.path(desc$Package, "DESCRIPTION"))
    tarball <- sprintf("%s/%s_%s.tar.gz", contrib, desc$Package, desc$Version)
    tar(tarball, desc$Package, compression = "gzip")
  }

  tools::write_PACKAGES(contrib, type = "source", latestOnly = FALSE)

  fmt <- if (renv_platform_windows()) "file:///%s" else "file://%s"
  repos <- c(CRAN = sprintf(fmt, renv_path_normalize(repopath)))
  renv_scope_options(repos = repos, scope = scope)

  invisible(repopath)

}

renv_tests_scope_crandb <- function(enabled = FALSE, scope = parent.frame()) {

  if (enabled)
    return(invisible())

  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_description_crandb",
    replacement = function(package, version) {
      stop("crandb disabled in renv_tests_scope")
    },
    scope       = scope
  )

}

# use the package cache of the user running the tests, so that packages
# which are slow to build are only built once. only the cache is shared;
# packages are still downloaded to the root set up for the tests
renv_tests_scope_system_cache <- function(scope = parent.frame()) {
  skip_on_cran()
  renv_scope_options(repos = c(CRAN = "https://cloud.r-project.org"), scope = scope)

  # a cache that's been configured explicitly is already the one to use
  default <- file.path(renv_paths_root_default_impl(), "cache")
  cache <- renv_paths_override("cache") %||% default
  renv_scope_envvars(RENV_PATHS_CACHE = cache, scope = scope)
}

# start a local web server for 'app', stopped when the calling test ends
renv_tests_scope_server <- function(app, scope = parent.frame()) {

  server <- webfakes::new_app_process(app)
  defer(server$stop(), scope = scope)

  # the server's R session is given three seconds to start, which a busy
  # Windows machine can exceed; a start that failed can be tried again
  for (attempt in 1:3) {
    started <- tryCatch(server$start(), error = identity)
    if (!inherits(started, "error"))
      return(server)
  }

  stop(started)

}

renv_scope_local <- function() {
  path <- renv_tests_path("local")
  renv_scope_envvars(RENV_PATHS_LOCAL = path, scope = parent.frame())
}

renv_tests_dependencies <- function(packages) {
  code <- sprintf("library(%s)", packages)
  cat(code, file = "dependencies.R", sep = "\n", append = TRUE)
}
