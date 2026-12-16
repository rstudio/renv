
#' Find R package dependencies in a project
#'
#' @description
#' `dependencies()` will scan files within your project, looking for \R files
#' and the packages used within those \R files. This is done primarily by
#' parsing the code and looking for calls of the form `library(package)`,
#' `require(package)`, `requireNamespace("package")`, and `package::method()`.
#' renv also supports package loading with
#' [box](https://cran.r-project.org/package=box) (`box::use(...)`) and
#' [pacman](https://cran.r-project.org/package=pacman) (`pacman::p_load(...)`),
#' as well as dependency checks of the form `rlang::check_installed("package")`
#' and `rlang::is_installed("package")`.
#'
#' For \R package projects, `renv` will also detect dependencies expressed
#' in the `DESCRIPTION` file. For projects using Python, \R dependencies within
#' the \R code chunks of your project's `.ipynb` files will also be used.
#'
#' Note that the \code{\link[rmarkdown:rmarkdown-package]{rmarkdown}} package is
#' required in order to scan dependencies in R Markdown files.
#'
#' # Missing dependencies
#'
#' `dependencies()` uses static analysis to determine which packages are used
#' by your project. This means that it inspects, but doesn't run, the \R code
#' in your project. Static analysis generally works well, but is not
#' 100% reliable in detecting the packages required by your project. For
#' example, `renv` is unable to detect this kind of usage:
#'
#' ```{r eval=FALSE}
#' for (package in c("dplyr", "ggplot2")) {
#'   library(package, character.only = TRUE)
#' }
#' ```
#'
#' It also can't generally tell if one of the packages you use, uses one of
#' its suggested packages. For example, the `tidyr::separate_wider_delim()`
#' function requires the `stringr` package, but `stringr` is only suggested,
#' not required, by `tidyr`.
#'
#' In some cases, renv can infer these indirect dependencies. For example,
#' `dplyr` loads `dbplyr` when you call `tbl()` or `copy_to()` on a database
#' connection. By default, renv infers `dbplyr` if your project uses `dplyr`
#' and `DBI` or a database backend such as `RSQLite`, and calls `tbl()` or
#' `copy_to()`. The call and the connection can be in different files.
#' renv also recognizes some indirect calls, such as
#' `lapply(connections, dplyr::tbl, "cars")`. If the call is hidden inside
#' a wrapper or the function is chosen dynamically, you may need to declare
#' `dbplyr` explicitly.
#'
#' If the inference relies on a development dependency or a call in your
#' user profile, the inferred package is also a development dependency.
#' You can override the rules with the `renv.dependencies.implied` \R option
#' or disable them with `options(renv.dependencies.implied = list())`.
#'
#' A package inferred this way doesn't come from any one file, so it has `NA`
#' in the `Source` column. If one of your files uses the package directly
#' (for example, with `library(dbplyr)`), it's reported with that file as its
#' `Source` instead, like any other dependency.
#'
#' If you find that renv's dependency discovery misses one or more packages
#' that you actually use in your project, one escape hatch is to include a file
#' called `_dependencies.R` that includes straightforward library calls:
#'
#' ```
#' library(dplyr)
#' library(ggplot2)
#' library(stringr)
#' ```
#'
#' # Ignoring files
#'
#' By default, renv will read your project's `.gitignore`s (if present) to
#' determine whether certain files or folders should be included when traversing
#' directories. If preferred, you can also create a `.renvignore` file (with
#' entries of the same format as a standard `.gitignore` file) to tell renv
#' which files to ignore within a directory. If both `.renvignore` and
#' `.gitignore` exist within a folder, the `.renvignore` will be used in lieu of
#' the `.gitignore`.
#'
#' See <https://git-scm.com/docs/gitignore> for documentation on the
#' `.gitignore` format. Some simple examples here:
#'
#' ```
#' # ignore all R Markdown files
#' *.Rmd
#'
#' # ignore all data folders
#' data/
#'
#' # ignore only data folders from the root of the project
#' /data/
#' ```
#'
#' Using ignore files is important if your project contains a large number
#' of files; for example, if you have a `data/` directory containing many
#' text files.
#'
#'
#' ## Profile-specific Ignore Rules
#'
#' Profile-specific sections are also supported in `.renvignore` files.
#' These sections are marked with a comment header of the form `#| <code>`,
#' where `<code>` is \R code that indicates if this section of the `.renvignore`
#' should apply. The `profile` variable is set to the same value as the current
#' profile, or `"default"` if the default profile (no profile) is selected.
#' See `vignette("profiles", package = "renv")` for more information on profiles.
#'
#' ```
#' # ignore all directories by default
#' */
#'
#' #| profile == "default"
#' !default
#'
#' #| profile == "extra"
#' !extra
#' ```
#'
#' Note that the first section in a `.renvignore` file implicitly applies to
#' all profiles.
#'
#'
#' # Following files
#'
#' Each file is scanned on its own: renv doesn't look into the files that a
#' file reads with `source()`, or imports as a
#' [box](https://cran.r-project.org/package=box) module. That makes no
#' difference when a whole project is scanned, since those files are normally
#' part of the project and so are scanned as well. It does when only some files
#' are scanned; for example, to find the packages needed to render one
#' document. In that case, use `follow = TRUE` to also scan:
#'
#' * files read with `source()`, when the path is written as a string, or
#'   is built from strings with `here::here()`;
#'
#' * modules imported with `box::use()`, as in `box::use(./module)` and
#'   `box::use(path/to/module)`;
#'
#' and, in turn, the files that those files read.
#'
#' Because your code isn't run, renv can't know which directory a relative path
#' will be read from, and so it looks in the places such files are normally
#' found. A path given to `source()` is looked for in the directory of the file
#' that uses it, and then in the project root. A box module is looked for in
#' the box search path (the `R_BOX_PATH` environment variable, or the
#' `box.path` option), then in the directory of the file that imports it, and
#' then in the project root; a module whose name starts with `./` or `../` is
#' only looked for relative to the file that imports it. A file that can't be
#' found is reported as a problem; see **Errors** below.
#'
#' A file found this way is scanned even if a `.renvignore` file would
#' otherwise exclude it. The exception is a file in one of the directories
#' that renv never scans (`packrat`, `renv`, `revdep` and `vendor`), such as
#' the `renv/activate.R` script that a project's `.Rprofile` reads: those
#' files aren't your project's code, and the packages they use aren't
#' dependencies of your project.
#'
#'
#' # Errors
#'
#' renv's attempts to enumerate package dependencies in your project can fail
#' -- most commonly, because of failures when attempting to parse your \R code.
#' You can use the `errors` argument to suppress these problems, but a
#' more robust solution is tell renv not to look at the problematic code.
#' As well as using `.renvignore`, as described above, you can also suppress errors
#' discovered within individual `.Rmd` chunks by including `renv.ignore=TRUE`
#' in the chunk header. For example:
#'
#'     ```{r chunk-label, renv.ignore=TRUE}
#'     # code in this chunk will be ignored by renv
#'     ```
#'
#' Similarly, if you'd like renv to parse a chunk that is otherwise ignored
#' (e.g. because it has `eval=FALSE` as a chunk header), you can set:
#'
#'     ```{r chunk-label, eval=FALSE, renv.ignore=FALSE}
#'     # code in this chunk will _not_ be ignored
#'     ```
#'
#' # Development dependencies
#'
#' renv has some support for distinguishing between development and run-time
#' dependencies. For example, your Shiny app might rely on
#' [ggplot2](https://ggplot2.tidyverse.org) (a run-time dependency) but while
#' you use [usethis](https://usethis.r-lib.org) during development, your app
#' doesn't need it to run (i.e. it's only a development dependency).
#'
#' You can record development dependencies by listing them in the `Suggests`
#' field of your project's `DESCRIPTION` file. Development dependencies will be installed by
#' [renv::install()] (when called without arguments) but will not be tracked in
#' the project snapshot. If you need greater control, you can also try project
#' profiles as discussed in `vignette("profiles")`.
#'
#' @inheritParams renv-params
#'
#' @param path The path to a `.R`, `.Rmd`, `.qmd`, `DESCRIPTION`, a directory
#'   containing such files, or an R function. The default uses all files
#'   found within the current working directory and its children.
#'
#' @param root The root directory to be used for dependency discovery.
#'   Defaults to the active project directory. You may need to set this
#'   explicitly to ensure that your project's `.renvignore`s (if any) are
#'   properly handled.
#'
#' @param quiet Boolean; be quiet while checking for dependencies?
#'   Setting `quiet = TRUE` is equivalent to setting `progress = FALSE`
#'   and `errors = "ignored"`, and overrides those options when not `NULL`.
#'
#' @param progress Boolean; report progress output while enumerating
#'   dependencies?
#'
#' @param errors How should errors that occur during dependency enumeration be
#'   handled?
#'
#'   * `"reported"` (the default): errors are reported to the user, but
#'      otherwise ignored.
#'   * `"fatal"`: errors are fatal and stop execution.
#'   *  `"ignored"`: errors are ignored and not reported to the user.
#'
#' @param dev Boolean; include development dependencies? These packages are
#'   typically required when developing the project, but not when running it
#'   (i.e. you want them installed when humans are working on the project but
#'   not when computers are deploying it).
#'
#'   Development dependencies include packages listed in the `Suggests` field
#'   of a `DESCRIPTION` found in the project root, and roxygen2 or devtools if
#'   their use is implied by other project metadata. They also include packages
#'   used in `~/.Rprofile` if `config$user.profile()` is `TRUE`.
#'
#' @param follow Boolean; also scan the files that the scanned files read with
#'   `source()` or import with `box::use()`? See **Following files** for more
#'   details.
#'
#' @return An \R `data.frame` of discovered dependencies, mapping package
#'   names to the files in which they were discovered. Note that the
#'   `Package` field might name a package remote, rather than just a plain
#'   package name.
#'
#' @export
#'
#' @examples
#' \dontrun{
#'
#' # find R package dependencies in the current directory
#' renv::dependencies()
#'
#' }
dependencies <- function(
  path = getwd(),
  root = NULL,
  ...,
  quiet = NULL,
  progress = TRUE,
  errors = c("reported", "fatal", "ignored"),
  dev = FALSE,
  follow = FALSE)
{
  renv_scope_error_handler()

  # special case: if 'path' is a function, parse its body for dependencies
  if (is.function(path))
    return(renv_dependencies_discover_r(expr = body(path)))

  renv_dependencies_impl(
    path     = path,
    root     = root,
    quiet    = quiet,
    progress = progress,
    errors   = errors,
    dev      = dev,
    follow   = follow,
    ...
  )
}

renv_dependencies_impl <- function(
  path = getwd(),
  ...,
  root = NULL,
  field = NULL,
  quiet = NULL,
  progress = FALSE,
  errors = c("reported", "fatal", "ignored"),
  dev = FALSE,
  follow = FALSE)
{
  renv_dots_check(...)

  path <- renv_path_normalize(path, mustWork = TRUE)
  root <- root %||% renv_dependencies_root(path)

  # handle 'quiet' parameter
  if (quiet %||% FALSE) {
    progress <- FALSE
    errors <- "ignored"
  }

  # ignore errors when testing, unless explicitly asked for
  if (renv_tests_running() && missing(errors))
    errors <- "ignored"

  # resolve errors
  errors <- match.arg(errors)

  # the path to the user .Rprofile is used when discovering dependencies,
  # so resolve that eagerly now
  renv_scope_binding(
    envir       = the$paths,
    symbol      = "r_profile_user",
    replacement = Sys.getenv("R_PROFILE_USER", unset = path.expand("~/.Rprofile"))
  )

  before <- Sys.time()
  renv_dependencies_scope(root = root)
  files <- renv_dependencies_find(path, root)
  deps <- renv_dependencies_discover(files, progress, errors, follow)
  after <- Sys.time()
  elapsed <- difftime(after, before, units = "secs")

  renv_condition_signal("renv.dependencies.elapsed_time", elapsed)
  renv_dependencies_report(errors)

  # augment with packages that are only required indirectly
  deps <- renv_dependencies_infer_implied(deps)

  if (empty(deps) || nrow(deps) == 0L) {
    result <- renv_dependencies_list_empty()
    return(take(result, field))
  }

  # drop other NAs, just in case -- this really is an issue in the underlying
  # dependency computation code somewhere, but we still want to insulate users
  # from unexpected errors
  #
  # https://github.com/rstudio/renv/issues/2110
  keep <- !is.na(deps$Package) & deps$Dev %in% c(dev, FALSE)
  take(rows(deps, keep), field)
}

renv_dependencies_root <- function(path = getwd()) {

  path <- renv_path_normalize(path, mustWork = TRUE)

  project <- renv_project_get(default = NULL)
  if (!is.null(project) && all(renv_path_within(path, project)))
    return(project)

  roots <- uapply(path, renv_dependencies_root_impl)
  if (empty(roots))
    return(NULL)

  uniroot <- unique(roots)
  if (length(uniroot) > 1)
    return(NULL)

  uniroot

}

renv_dependencies_root_impl <- function(path) {

  renv_file_find(path, function(parent) {
    anchors <- c("DESCRIPTION", ".git", ".Rproj.user", "renv.lock", "renv")
    for (anchor in anchors)
      if (file.exists(file.path(parent, anchor)))
        return(parent)
  })

}

renv_dependencies_callback <- function(path) {

  cbname <- list(
    ".lintr"        = function(path) renv_dependencies_discover_lintr(path),
    ".Rprofile"     = function(path) renv_dependencies_discover_r(path),
    "DESCRIPTION"   = function(path) renv_dependencies_discover_description(path),
    "NAMESPACE"     = function(path) renv_dependencies_discover_namespace(path),
    "_bookdown.yml" = function(path) renv_dependencies_discover_bookdown(path),
    "_pkgdown.yml"  = function(path) renv_dependencies_discover_pkgdown(path),
    "_quarto.yml"   = function(path) renv_dependencies_discover_quarto(path),
    "_server.yml"   = function(path) renv_dependencies_discover_plumber_server(path),
    "_server.yaml"  = function(path) renv_dependencies_discover_plumber_server(path),
    "renv.lock"     = function(path) renv_dependencies_discover_renv_lock(path),
    "rsconnect"     = function(path) renv_dependencies_discover_rsconnect(path)
  )

  cbext <- list(
    ".rproj"       = function(path) renv_dependencies_discover_rproj(path),
    ".r"           = function(path) renv_dependencies_discover_r(path),
    ".qmd"         = function(path) renv_dependencies_discover_multimode(path, "qmd"),
    ".rmd"         = function(path) renv_dependencies_discover_multimode(path, "rmd"),
    ".rmarkdown"   = function(path) renv_dependencies_discover_multimode(path, "rmd"),
    ".rnw"         = function(path) renv_dependencies_discover_multimode(path, "rnw"),
    ".ipynb"       = function(path) renv_dependencies_discover_ipynb(path)
  )

  name <- basename(path)
  ext  <- tolower(fileext(path))

  callback <- cbname[[name]] %||% cbext[[ext]]
  if (!is.null(callback))
    return(callback)

  # for files without an extension, check if those might be executable by R
  if (!nzchar(ext)) {
    shebang <- renv_file_shebang(path)
    if (grepl("\\b(?:R|r|Rscript)\\b", shebang))
      return(function(path) renv_dependencies_discover_r(path))
  }

}

renv_dependencies_find_extra <- function(root) {

  # if we don't have a root, we don't have a project
  if (is.null(root))
    return(NULL)

  # only run for root-level dependency checks
  project <- renv_project_resolve()
  if (!renv_path_same(root, project))
    return(NULL)

  # only run if we have a custom profile
  profile <- renv_profile_get()
  if (is.null(profile))
    return(NULL)

  # look for dependencies in the associated 'renv' folder
  path <- renv_paths_renv(project = project)
  renv_dependencies_find_impl(path, root, 0L)

}

renv_dependencies_find <- function(path = getwd(), root = getwd()) {
  files <- lapply(path, renv_dependencies_find_impl, root = root, depth = 0)
  extra <- renv_dependencies_find_extra(root)

  if (config$user.profile()) {
    profile <- the$paths$r_profile_user
    if (file.exists(profile)) {
      extra <- c(extra, profile)
    }
  }

  unlist(c(files, extra), recursive = TRUE, use.names = FALSE)
}

renv_dependencies_find_impl <- function(path, root, depth) {

  # check file type
  info <- renv_file_info(path)

  # the file might have been removed after listing -- if so, just ignore it
  if (is.na(info$isdir))
    return(NULL)

  # if this is a directory, recurse
  if (info$isdir)
    return(renv_dependencies_find_dir(path, root, depth))

  path
}

renv_dependencies_find_dir <- function(path, root, depth) {

  # check if this path should be ignored
  excluded <- renv_renvignore_exec(path, root, path)
  if (excluded)
    return(character())

  # check if we've already scanned this directory
  # (necessary to guard against recursive symlinks)
  if (!renv_platform_windows()) {
    norm <- renv_path_normalize(path)
    state <- renv_dependencies_state()
    if (visited(norm, state$scanned))
      return(character())
  }

  # list children
  children <- renv_dependencies_find_dir_children(path, root, depth)

  # notify about number of children
  renv_condition_signal("renv.dependencies.count", list(path = path, count = length(children)))

  # find recursive dependencies
  depth <- depth + 1
  paths <- map(children, renv_dependencies_find_impl, root = root, depth = depth)

  # explicitly include rsconnect folder
  # (so we can infer a dependency on rsconnect when appropriate)
  rsconnect <- file.path(path, "rsconnect")
  if (file.exists(rsconnect))
    paths <- c(rsconnect, paths)

  paths

}

# the directories that are never scanned, wherever they are below the root.
# they hold the files of renv and of other tools, like the autoloader that a
# project's .Rprofile reads, and not the project's code: the packages those
# files use aren't the project's dependencies
renv_dependencies_ignored <- function() {
  c("packrat", "renv", "revdep", "vendor")
}

# return the set of files / subdirectories within a directory that should be
# crawled for dependencies
renv_dependencies_find_dir_children <- function(path, root, depth) {

  # list files in the folder
  children <- renv_file_list(path, full.names = TRUE)

  # skip if this contains too many files
  # https://github.com/rstudio/renv/issues/1186
  count <- length(children)
  if (count >= config$dependencies.limit()) {
    relpath <- renv_path_relative(path, dirname(root))
    renv_dependencies_find_dir_children_overload(relpath, count)
  }

  # remove files which are broken symlinks
  children <- children[file.exists(children)]

  # remove hard-coded ignores
  # (only keep DESCRIPTION files at the top level)
  ignored <- c(renv_dependencies_ignored(), if (depth) c("DESCRIPTION", "NAMESPACE"))
  children <- children[!basename(children) %in% ignored]

  # compute exclusions
  excluded <- renv_renvignore_exec(path, root, children)

  # keep only non-excluded children
  children[!excluded]

}

renv_dependencies_find_dir_children_overload <- function(path, count) {

  # check for missing state (e.g. if internal method called directly)
  state <- renv_dependencies_state()
  if (is.null(state))
    return()

  fmt <- "directory contains %s; consider ignoring this directory"
  msg <- sprintf(fmt, nplural("file", count))
  error <- simpleError(message = msg)

  path <- path %||% state$path
  problem <- list(file = path, error = error)
  state$problems$push(problem)

}

renv_dependencies_discover <- function(paths, progress, errors, follow = FALSE) {

  if (!renv_dependencies_discover_preflight(paths, errors))
    return(invisible(list()))

  # short path if we're not showing progress
  if (identical(progress, FALSE)) {
    deps <- lapply(paths, renv_dependencies_discover_impl)
    if (follow)
      deps <- c(deps, renv_dependencies_discover_follow(paths))
    return(bind(deps))
  }

  # otherwise, run with progress reporting

  # nocov start
  printf("Finding R package dependencies ... ")
  callback <- renv_progress_callback(renv_dependencies_discover_impl, length(paths))
  deps <- lapply(paths, callback)
  if (follow)
    deps <- c(deps, renv_dependencies_discover_follow(paths))
  writef("Done!")

  bind(deps)
  # nocov end

}

# scan the files that the files in 'paths' read, and the files those read
renv_dependencies_discover_follow <- function(paths) {

  state <- renv_dependencies_state()
  deps <- stack()

  # a file that was listed but not scanned, as its name doesn't say that it
  # holds R code, still needs to be scanned if another file reads it
  scanned <- map_lgl(paths, function(path) !is.null(renv_dependencies_callback(path)))
  paths <- paths[scanned]

  repeat {

    references <- state$unfollowed$data()
    state$unfollowed$clear()

    targets <- unique(uapply(references, renv_dependencies_reference_resolve))
    targets <- setdiff(targets, paths)
    if (empty(targets))
      break

    # a file that is read as R code holds R code, whatever its name
    paths <- c(paths, targets)
    for (target in targets) {
      callback <- renv_dependencies_callback(target) %||% renv_dependencies_discover_r
      deps$push(renv_dependencies_discover_impl(target, callback))
    }

  }

  deps$data()

}

# find the file that a scanned file reads; a file that can't be found is
# reported as a problem in the scanned file
renv_dependencies_reference_resolve <- function(reference) {

  root <- renv_dependencies_state("root")
  beside <- dirname(reference$file)
  target <- reference$target

  candidates <- switch(
    reference$type,
    box    = renv_dependencies_reference_resolve_box(target, beside, root),
    here   = file.path(root, target),
    source = if (renv_path_absolute(target))
      target
    else
      file.path(c(beside, root), target)
  )

  found <- candidates[utils::file_test("-f", candidates)]
  if (length(found)) {
    found <- renv_path_normalize(found[[1L]])
    return(if (!renv_dependencies_reference_ignored(found, root)) found)
  }

  fmt <- if (reference$type == "box")
    "could not find the module '%s' imported with box::use()"
  else
    "could not find the file '%s' read with source()"

  error <- simpleError(sprintf(fmt, target))
  renv_dependencies_error_push(reference$file, error)
  NULL

}

# a file in a directory that is never scanned isn't scanned because another
# file reads it, either; see renv_dependencies_ignored()
#
# https://github.com/rstudio/renv/issues/2633
renv_dependencies_reference_ignored <- function(path, root) {

  if (is.null(root))
    return(FALSE)

  # a directory above the root says nothing about the file: a project can
  # live in a directory named 'renv'
  root <- renv_path_normalize(root)
  if (!renv_path_within(path, root))
    return(FALSE)

  relative <- renv_path_relative(path, root)
  parts <- strsplit(dirname(relative), "/", fixed = TRUE)[[1L]]
  any(parts %in% renv_dependencies_ignored())

}

# the files that could hold a box module, in the order box looks for them; see
# the "Search path" section of ?box::use
renv_dependencies_reference_resolve_box <- function(target, beside, root) {

  # an import starting with './' or '../' is only looked for beside the
  # importing file. the root isn't part of box's search path: it stands in
  # for a search path that is set while the project's code runs
  dirs <- beside
  if (!grepl("^[.]{1,2}(/|$)", target)) {
    path <- Sys.getenv("R_BOX_PATH")
    path <- if (nzchar(path))
      strsplit(path, .Platform$path.sep, fixed = TRUE)[[1L]]
    else
      getOption("box.path")
    dirs <- c(path, beside, root)
  }

  suffixes <- c(".r", ".R", "/__init__.r", "/__init__.R")
  bases <- rep(file.path(dirs, target), each = length(suffixes))
  paste0(bases, suffixes)

}

renv_dependencies_discover_impl <- function(path, callback = renv_dependencies_callback(path)) {

  if (is.null(callback)) {
    return(NULL)
  }

  # The user profile is scanned for development dependencies. The same
  # file can be ordinary project code in a later scan.
  profile <- identical(path, the$paths$r_profile_user)
  context <- if (profile) "dependencies-profile" else "dependencies"
  status <- catch(filebacked(context, path, renv_dependencies_discover_cached, callback))
  if (inherits(status, "error")) {
    renv_dependencies_error_push(path, status)
    return(NULL)
  }

  # report the problems recorded when this file was scanned. the cached scan
  # hands these back rather than leaving them in the state, so they're pushed
  # exactly once here whether this was a cache hit or a fresh scan; otherwise,
  # a quiet scan (e.g. the synchronization check on load) would populate the
  # cache and later scans would never report them
  #
  # https://github.com/rstudio/renv/issues/2430
  state <- renv_dependencies_state()
  if (!is.null(state)) {
    do.call(state$problems$push, status$problems)
    for (reference in status$references)
      state$unfollowed$push(c(reference, file = path))

    # A box import and a call through its alias can be in different files.
    if (length(status$dbplyr))
      state$dbplyr_files[[path]] <- status$dbplyr
  }

  status$dependencies

}

renv_dependencies_discover_cached <- function(path, callback) {

  # record how many problems were already reported, so we can
  # pick out the ones added while scanning this file
  state <- renv_dependencies_state()
  before <- if (is.null(state)) 0L else length(state$problems$data())

  # collect the files that this file reads, so that they're cached with it;
  # the binding is scoped so that a failed scan leaves nothing behind
  references <- stack()
  if (!is.null(state))
    renv_scope_binding(state, "references", references)

  # record the file being scanned, so that a problem found in any part of
  # it, and not only in a piece of R code parsed from it, names the file
  if (!is.null(state))
    renv_scope_binding(state, "path", path)

  # A file can contain a bare tbl() call and no package references at all.
  # Cache that call separately so it still counts on later scans.
  bare <- env()
  if (!is.null(state))
    renv_scope_binding(state, "dbplyr", list(bare = bare))

  dependencies <- callback(path)
  dbplyr <- state$dbplyr
  dbplyr$bare <- if (length(bare)) ls(bare, all.names = TRUE, sorted = FALSE)

  # move the newly-recorded problems out of the state and into the cached
  # value; the caller is responsible for pushing them back
  problems <- list()
  if (!is.null(state)) {
    all <- state$problems$data()
    problems <- tail(all, n = length(all) - before)
    for (i in seq_along(problems))
      state$problems$pop()
  }

  list(
    dependencies = dependencies,
    problems     = problems,
    references   = references$data(),
    dbplyr       = dbplyr
  )

}

# record a file that the code being scanned reads, to be scanned as well by
# dependencies(follow = TRUE). 'type' says how 'target' is turned into a path;
# see renv_dependencies_reference_resolve()
renv_dependencies_reference_push <- function(type, target) {
  references <- renv_dependencies_state("references")
  if (!is.null(references))
    references$push(list(type = type, target = target))
}

renv_dependencies_discover_preflight <- function(paths, errors) {

  if (identical(errors, "ignored"))
    return(TRUE)

  if (length(paths) < config$dependencies.limit())
    return(TRUE)

  ignore <- renv_renvignore_exists()

  lines <- c(
    if (ignore) {
      "A large number of files (%i in total) have been discovered using current .renvignore specifications."
    } else {
      "A large number of files (%i in total) have been discovered."
    },
    "It may take renv a long time to scan these files for dependencies.",
    if (ignore) {
      "Consider modifying .renvignore to ignore irrelevant files."
    } else {
      "Consider using .renvignore to ignore irrelevant files."
    },
    "See `?renv::dependencies` for more information.",
    "Set `options(renv.config.dependencies.limit = Inf)` to disable this warning.",
    ""
  )
  writef(lines, length(paths))

  if (identical(errors, "reported"))
    return(TRUE)

  cancel_if(interactive() && !proceed())

  TRUE

}

renv_dependencies_discover_renv_lock <- function(path) {
  renv_dependencies_list(path, "renv")
}

renv_dependencies_project <- function(project = NULL) {

  # most callers don't pass in project so we need to get it from global state
  project %||%
    renv_dependencies_state(key = "root") %||%
    renv_restore_state(key = "root") %||%
    renv_project_resolve()

}

renv_dependencies_discover_description_fields <- function(path, project = NULL) {

  project <- renv_dependencies_project(project)

  # by default, respect fields defined in settings
  fields <- settings$package.dependency.fields(project = project)

  # if this appears to be the DESCRIPTION associated with the active project,
  # and an explicit set of dependencies was provided in install, then use those
  if (renv_path_same(file.path(project, "DESCRIPTION"), path)) {
    default <- the$install_dependency_fields %||% c(fields, "Suggests")
    profile <- sprintf("Config/renv/profiles/%s/dependencies", renv_profile_get())
    fields <- c(default, profile)
  }

  fields

}

renv_dependencies_discover_description <- function(path,
                                                   fields = NULL,
                                                   subdir = NULL,
                                                   project = NULL)
{
  dcf <- catch(renv_description_read(path = path, subdir = subdir))
  if (inherits(dcf, "error"))
    return(renv_dependencies_error(path, error = dcf))

  # resolve the dependency fields to be used
  fields <- fields %||% renv_dependencies_discover_description_fields(path, project)

  # make sure dependency fields are expanded
  fields <- renv_dependencies_fields(fields)

  data <- map(
    fields,
    renv_dependencies_discover_description_impl,
    dcf  = dcf,
    path = path
  )

  names(data) <- fields

  # if this is a bioconductor package, add their implicit dependencies
  # guard against packages which have an empty biocViews field
  # https://github.com/rstudio/renv/issues/2149
  if (nzchar(dcf[["biocViews"]] %||% "")) {
    data[[length(data) + 1L]] <- renv_dependencies_list(
      source = path,
      packages = c("BiocManager", "BiocVersion")
    )
    names(data)[[length(data)]] <- "Bioconductor"
  }

  # if this is the DESCRIPTION for the active project, and the package has
  # requested that it be included in the lockfile, then treat the package
  # itself as a dependency of the project as well
  # https://github.com/rstudio/renv/issues/2285
  include <- dcf[["Config/renv/snapshot/include-self"]]
  if (truthy(include, default = FALSE)) {
    root <- renv_dependencies_project(project)
    if (renv_path_same(file.path(root, "DESCRIPTION"), path)) {
      data[[length(data) + 1L]] <- renv_dependencies_list(
        source   = path,
        packages = dcf[["Package"]]
      )
      names(data)[[length(data)]] <- "Self"
    }
  }

  bind(data, index = "Type")
}

renv_dependencies_discover_namespace <- function(path) {

  tryCatch(
    renv_dependencies_discover_namespace_impl(path),
    error = warnify
  )

}

renv_dependencies_discover_namespace_impl <- function(path) {

  # parseNamespaceFile() expects to be called on an installed package,
  # so we have to pretend our best here
  library <- dirname(dirname(path))
  package <- basename(dirname(path))
  info <- parseNamespaceFile(
    package     = package,
    package.lib = library,
    mustExist   = TRUE
  )

  # read package names from imports
  packages <- map_chr(info$imports, `[[`, 1L)

  renv_dependencies_list(
    source   = path,
    packages = sort(unique(packages))
  )

}

renv_dependencies_discover_description_impl <- function(dcf, field, path) {

  # read field
  contents <- dcf[[field]]
  if (!is.character(contents))
    return(list())

  # split on commas
  parts <- strsplit(dcf[[field]], "\\s*,\\s*")[[1]]

  # drop any empty fields
  x <- parts[nzchar(parts)]

  # match to split on remote, version
  pattern <- paste0(
    "([^,\\([:space:]]+)",                    # remote name
    "(?:\\s*\\(([!><=]+)\\s*([0-9.-]+)\\))?"  # optional version specification
  )

  m <- regexec(pattern, x)
  matches <- regmatches(x, m)
  if (empty(matches))
    return(list())

  # drop R (https://github.com/rstudio/renv/issues/1806)
  matches <- filter(matches, function(match) {
    !identical(match[[2L]], "R")
  })

  if (empty(matches))
    return(list())

  # create dependency list
  renv_dependencies_list(
    path,
    extract_chr(matches, 2L),
    extract_chr(matches, 3L),
    extract_chr(matches, 4L),
    dev = field == "Suggests"
  )

}

renv_dependencies_discover_bookdown <- function(path) {
  # TODO: other dependencies to parse from bookdown?
  renv_dependencies_list(path, "bookdown")
}

renv_dependencies_discover_pkgdown <- function(path) {
  # TODO: other dependencies to parse from pkgdown?
  renv_dependencies_list(path, "pkgdown")
}

renv_dependencies_discover_quarto <- function(path) {
  # TODO: other dependencies to parse from quarto?
  #
  # NOTE: we previously inferred a dependency on the R 'quarto' package here,
  # but quarto is normally invoked directly (rather than via the package) and
  # so such a dependency is not strictly necessary.
  #
  # https://github.com/rstudio/renv/issues/995
  renv_dependencies_list_empty()
}

renv_dependencies_discover_plumber_server <- function(path) {
  # require yaml package for parsing YAML
  if (!renv_dependencies_require("yaml", basename(path)))
    return(renv_dependencies_list_empty())

  # read and parse yaml file
  contents <- catch(yaml::read_yaml(path))
  if (inherits(contents, "error"))
    return(renv_dependencies_error(path, error = contents))

  # check if engine field exists and has a value
  engine <- contents$engine
  if (!pstring(engine) || !nzchar(engine))
    return(renv_dependencies_list_empty())

  # return the engine as a dependency
  renv_dependencies_list(path, engine)
}

renv_dependencies_discover_rsconnect <- function(path) {
  renv_dependencies_list(path, "rsconnect", dev = TRUE)
}

renv_dependencies_discover_multimode <- function(path, mode) {

  # TODO: find in-line R code?
  deps <- stack()

  if (mode %in% c("rmd", "qmd"))
    deps$push(renv_dependencies_discover_rmd_yaml_header(path, mode))

  deps$push(renv_dependencies_discover_chunks(path, mode))

  bind(Filter(NROW, deps$data()))

}

renv_dependencies_discover_rmd_yaml_header <- function(path, mode) {

  deps <- stack(mode = "character")

  # R Markdown documents always depend on rmarkdown
  if (identical(mode, "rmd"))
    deps$push("rmarkdown")

  # try and read the document's YAML header
  contents <- renv_file_read(path)
  pattern <- "(?:^|\n)\\s*---\\s*(?:$|\n)"
  matches <- gregexpr(pattern, contents, perl = TRUE)[[1L]]

  # check that we have something that looks like a YAML header
  ok <- length(matches) > 1L && matches[[1L]] == 1L
  if (!ok)
    return(renv_dependencies_list(path, packages = deps$data()))

  # require yaml package for parsing YAML header
  name <- case(
    mode == "rmd" ~ "R Markdown",
    mode == "qmd" ~ "Quarto Markdown"
  )

  # validate that we actually have the yaml package available
  if (!renv_dependencies_require("yaml", name)) {
    packages <- deps$data()
    return(renv_dependencies_list(path, packages))
  }

  # extract YAML text
  yamltext <- substring(contents, matches[[1L]] + 4L, matches[[2L]] - 1L)
  yaml <- catch(renv_yaml_load(yamltext))
  if (inherits(yaml, "error"))
    return(renv_dependencies_error(path, error = yaml, packages = "rmarkdown"))

  # https://github.com/rstudio/renv/issues/2117
  if (!is.list(yaml)) {
    msg <- "document contains an unexpected or malformed YAML header"
    return(renv_dependencies_error(path, error = msg, packages = "rmarkdown"))
  }

  # check for Shiny runtime
  runtime <- yaml[["runtime"]] %||% ""
  if (pstring(runtime) && grepl("shiny", runtime, fixed = TRUE))
    deps$push("shiny")

  server <- yaml[["server"]] %||% ""
  if (identical(server, "shiny"))
    deps$push("shiny")

  if (is.list(server) && identical(server[["type"]], "shiny"))
    deps$push("shiny")

  pattern <- renv_regexps_package_name()

  # check recursively for package usages of the form 'package::method'
  recurse(yaml, function(node) {
    # look for keys of the form 'package::method'
    values <- c(names(node), if (pstring(node)) node)
    for (value in values) {
      call <- tryCatch(parse(text = value)[[1]], error = function(err) NULL)
      if (renv_call_matches(call, names = c("::", ":::"), nargs = 2L)) {
        package <- as.character(call[[2L]])
        if (!is.na(package) && nzchar(package))
          deps$push(package)
      }
    }

  })

  # check for dependency on bslib
  output <- yaml[["output"]]
  html <- if (is.list(output)) output[["html_document"]]
  theme <- if (is.list(html)) html[["theme"]]
  if (is.list(theme))
    deps$push("bslib")

  # check for knitr opts_chunk dev in the YAML header
  # e.g. knitr: opts_chunk: dev: "ragg_png" => ragg dependency
  knitr <- yaml[["knitr"]]
  if (is.list(knitr)) {
    opts_chunk <- knitr[["opts_chunk"]]
    if (is.list(opts_chunk)) {
      dev <- opts_chunk[["dev"]]
      for (d in dev)
        if (is.character(d) && grepl("^ragg_", d))
          deps$push("ragg")
    }
  }

  # check for parameterized documents
  status <- catch(renv_dependencies_discover_rmd_yaml_header_params(yaml, deps))
  if (inherits(status, "error"))
    renv_dependencies_error_push(path, status)

  # get list of dependencies
  packages <- deps$data()
  renv_dependencies_list(path, packages)

}

renv_dependencies_discover_rmd_yaml_header_params <- function(yaml, deps) {

  # check for declared params
  params <- yaml[["params"]]
  if (!is.list(params))
    return()

  # infer dependency on shiny
  deps$push("shiny")

  # iterate through params, parsing dependencies from R code
  for (param in params) {

    # check for r types
    type <- attr(param, "type", exact = TRUE)
    if (!identical(type, "r"))
      next

    # attempt to parse dependencies
    rdeps <- catch(renv_dependencies_discover_r(text = param))
    if (inherits(rdeps, "error"))
      next

    # add each dependency
    for (package in sort(unique(rdeps$Package)))
      deps$push(package)

  }

}

renv_dependencies_discover_chunks_ignore <- function(chunk) {

  # if renv.ignore is set, respect it
  ignore <- chunk$params[["renv.ignore"]]
  if (!is.null(ignore))
    return(truthy(ignore))

  # skip non-R chunks
  engine <- chunk$params[["engine"]]
  ok <- is.character(engine) && tolower(engine) %in% c("r", "rscript")
  if (!ok)
    return(TRUE)

  # skip un-evaluated chunks
  if (!truthy(chunk$params[["eval"]], default = TRUE))
    return(TRUE)

  # skip learnr exercises
  if (truthy(chunk$params[["exercise"]], default = FALSE))
    return(TRUE)

  # skip chunks whose labels end in '-display'
  label <- chunk$params[["label"]]
  if (is.character(label) &&
      length(label) == 1L &&
      grepl("-display$", label))
  {
    return(TRUE)
  }

  # ok, don't ignore this chunk
  FALSE

}

renv_dependencies_discover_chunks <- function(path, mode) {

  # figure out the appropriate begin, end patterns
  type <- tolower(file_ext(path))
  if (type %in% c("rmd", "qmd", "rmarkdown"))
    type <- "md"

  allpatterns <- renv_knitr_patterns()
  patterns <- allpatterns[[type]]
  if (is.null(patterns)) {
    condition <- simpleCondition("not a recognized multi-mode R document")
    return(renv_dependencies_error(path, error = condition))
  }

  # parse the chunks within
  # NOTE: we need to proceed line-by-line since the chunk end pattern might
  # end chunks not started by the chunk begin pattern (sad face)
  encoding <- if (type == "md") "UTF-8" else "unknown"
  contents <- readLines(path, warn = FALSE, encoding = encoding)
  ranges <- renv_dependencies_discover_chunks_ranges(path, contents, patterns)

  # extract chunk code from the used ranges
  chunks <- .mapply(function(lhs, rhs) {

    # parse params in header
    header <- contents[[lhs]]
    params <- renv_knitr_options_header(header, type)

    # extract chunk contents (preserve newlines for nicer error reporting)
    range <- seq.int(lhs + 1, length.out = rhs - lhs - 1)
    code <- rep.int("", length(contents))
    code[range] <- contents[range]

    # also parse chunk options
    params <- overlay(params, renv_knitr_options_chunk(code))

    # return list of outputs
    list(params = params, code = code)

  }, ranges, NULL)

  # iterate over chunks, and attempt to parse dependencies from each
  cdeps <- bapply(chunks, function(chunk) {

    # check whether this chunk should be ignored
    if (renv_dependencies_discover_chunks_ignore(chunk))
      return(character())

    # remove reused chunk placeholders
    pattern <- "<<[^>]+>>"
    code <- gsub(pattern, "", chunk$code)

    # okay, now we can discover deps
    deps <- catch(renv_dependencies_discover_r(path = path, text = code))
    if (inherits(deps, "error"))
      return(renv_dependencies_error(path, error = deps))

    deps

  })

  # check for dependencies in inline chunks as well
  ideps <- renv_dependencies_discover_chunks_inline(path, contents, patterns, ranges)

  # if this is a .qmd, infer dependencies implied by the bound engine
  qdeps <- NULL
  if (mode %in% "qmd")
    qdeps <- renv_dependencies_discover_chunks_quarto(path, contents, chunks)

  # paste them all together
  deps <- bind(list(cdeps, ideps, qdeps))
  if (is.null(deps))
    return(deps)

  deps$Source <- path
  deps

}

renv_dependencies_discover_chunks_quarto <- function(path, contents, chunks) {

  # collect the engines used by each chunk
  engines <- map_chr(chunks, function(chunk) {
    engine <- chunk$params[["engine"]]
    if (pstring(engine)) tolower(engine) else ""
  })

  # only the knitr engine implies R package dependencies
  if (!renv_dependencies_discover_chunks_quarto_knitr(contents, engines))
    return(NULL)

  # Quarto's knitr engine renders documents via rmarkdown
  packages <- "rmarkdown"

  # knitr evaluates Python chunks via reticulate
  if ("python" %in% engines)
    packages <- c(packages, "reticulate")

  renv_dependencies_list(path, packages)

}

# https://quarto.org/docs/computations/execution-options.html#engine-binding
renv_dependencies_discover_chunks_quarto_knitr <- function(contents, engines) {

  header <- renv_dependencies_discover_chunks_quarto_header(contents)

  # a top-level 'knitr:' field binds the document to knitr, even when
  # 'engine:' says otherwise (Quarto checks engines in order, knitr first)
  if (any(grepl("^knitr\\s*:", header)))
    return(TRUE)

  # otherwise, an explicit 'engine:' declaration wins
  line <- grep("^engine\\s*:", header, value = TRUE)
  if (length(line)) {
    engine <- sub("^engine\\s*:", "", line[[1L]])
    engine <- sub("#.*$", "", engine)  # drop a trailing YAML comment
    engine <- tolower(gsub("[\"'[:space:]]", "", engine))
    if (nzchar(engine))
      return(identical(engine, "knitr"))
  }

  # a top-level 'jupyter:' field binds the document to jupyter
  if (any(grepl("^jupyter\\s*:", header)))
    return(FALSE)

  # with no explicit binding, any R chunk binds the document to knitr
  "r" %in% engines

}

renv_dependencies_discover_chunks_quarto_header <- function(contents) {

  # the YAML header (if any) must begin on the first line
  fences <- grep("^\\s*---\\s*$", contents)
  if (length(fences) < 2L || fences[[1L]] != 1L)
    return(character())

  contents[seq.int(2L, length.out = fences[[2L]] - 2L)]

}

renv_dependencies_discover_chunks_inline <- function(path, contents, patterns, ranges) {

  # inline code within a comment is not used
  comment <- patterns$inline.comment
  if (!is.null(comment))
    contents[grepl(comment, contents)] <- ""

  # inline code is only recognized in the text between chunks; search each
  # stretch of text separately, as inline code cannot span a chunk
  chunks <- unlist(.mapply(seq.int, list(ranges$lhs, ranges$rhs), NULL))
  prose <- !seq_along(contents) %in% chunks
  regions <- split(contents[prose], cumsum(!prose)[prose])
  text <- map_chr(regions, paste, collapse = "\n")

  pattern <- patterns$inline.code
  matches <- regmatches(text, gregexpr(pattern, text, perl = TRUE))
  code <- sub(pattern, "\\1", unlist(matches, use.names = FALSE), perl = TRUE)

  # handle each piece of code on its own, so that one which cannot be
  # handled does not hide the dependencies of the others
  bapply(code, function(text) {

    deps <- catch(renv_dependencies_discover_r(path = path, text = text))
    if (inherits(deps, "error"))
      return(renv_dependencies_error(path, error = deps))

    deps

  })

}

renv_dependencies_discover_chunks_ranges <- function(path, contents, patterns) {

  output <- list()

  chunk <- FALSE
  start <- 1; end <- 1
  for (i in seq_along(contents)) {

    line <- contents[[i]]

    if (chunk == FALSE && grepl(patterns$chunk.begin, line)) {
      chunk <- TRUE
      start <- i
      next
    }

    if (chunk == TRUE && grepl(patterns$chunk.begin, line)) {
      end <- i
      output[[length(output) + 1]] <- list(lhs = start, rhs = end)
      start <- i
      next
    }

    if (chunk == TRUE && grepl(patterns$chunk.end, line)) {
      chunk <- FALSE
      end <- i
      output[[length(output) + 1]] <- list(lhs = start, rhs = end)
      next
    }

  }

  if (chunk) {
    message <- sprintf("chunk starting on line %i is not closed", start)
    error <- simpleError(message)
    renv_dependencies_error(path, error = error)
  }

  bind(output)

}

renv_dependencies_discover_ipynb <- function(path) {

  json <- catch(renv_json_read(path))
  if (inherits(json, "error")) {
    info <- renv_file_info(path)
    if (!is.na(info$size) && info$size > 1)
      renv_dependencies_error(path, error = json)
  }

  if (!identical(json$metadata$kernelspec$language, "R"))
    return()

  deps <- stack()
  if (identical(json$metadata$kernelspec$name, "ir"))
    deps$push(renv_dependencies_list(path, "IRkernel"))

  for (cell in json$cells) {
    if (cell$cell_type != "code")
      next

    code <- paste0(cell$source, collapse = "")
    deps$push(renv_dependencies_discover_r(path, text = code))
  }

  bind(deps$data())

}

renv_dependencies_discover_rproj <- function(path) {

  props <- renv_properties_read(path)

  deps <- stack()
  if (identical(props$PackageUseDevtools, "Yes")) {
    deps$push("devtools")
    deps$push("roxygen2")
  }

  renv_dependencies_list(path, deps$data(), dev = TRUE)

}

renv_dependencies_discover_lintr <- function(path) {
  renv_dependencies_list(path, "lintr", dev = TRUE)
}

renv_dependencies_discover_r <- function(path  = NULL,
                                         text  = NULL,
                                         expr  = NULL,
                                         envir = NULL,
                                         dev   = NULL)
{
  expr <- case(
    is.function(expr)  ~ body(expr),
    is.language(expr)  ~ expr,
    is.character(expr) ~ catch(renv_parse_text(expr)),
    is.character(text) ~ catch(renv_parse_text(text)),
    is.character(path) ~ catch(renv_parse_file(path)),
    ~ stop("internal error")
  )

  if (inherits(expr, "error"))
    return(renv_dependencies_error(path, error = expr))

  # resolve dev
  dev <- dev %||% path == the$paths$r_profile_user

  envir <- envir %||% new.env(parent = emptyenv())
  dispatch <- renv_dependencies_discover_r_dispatch()
  bare <- renv_dependencies_state("dbplyr")$bare
  callback <- function(node) {
    renv_dependencies_discover_r_node(node, envir, dispatch, bare)
  }

  renv_dependencies_recurse(expr, callback)
  packages <- ls(envir = envir, all.names = TRUE)

  # also try to detect knitr::spin() dependencies -- this needs to
  # happen outside of the regular dependency discovery machinery
  # as it will rely on checking comments in the document
  #
  # https://github.com/rstudio/renv/issues/2023
  if (is.character(text) || is.character(path)) {
    text <- text %||% readLines(path, n = 1L, warn = FALSE)
    # Match bytes so comments in other encodings do not cause warnings.
    pattern <- "^\\s*#'\\s*[-]{3}\\s*$"
    if (length(text) && grepl(pattern, text[[1L]], perl = TRUE, useBytes = TRUE))
      packages <- union(c("knitr", "rmarkdown"), packages)
  }

  renv_dependencies_list(path, packages, dev = dev)
}

# the name of the function invoked by a call: 'foo' for 'foo()',
# 'pkg::foo()', and 'x$foo()'; NULL if there's no such name
renv_dependencies_discover_r_head <- function(node) {

  if (!is.call(node))
    return(NULL)

  head <- node[[1L]]
  if (is.symbol(head))
    return(as.character(head))

  if (is.call(head) && length(head) == 3L) {
    op <- head[[1L]]
    ok <- is.symbol(op) && (op == "::" || op == ":::" || op == "$")
    # the member can be the empty symbol, as in `$`(x, )(), which can't be
    # bound to a variable without erroring when it is next evaluated
    if (ok && (is.symbol(head[[3L]]) || pstring(head[[3L]]))) {
      name <- as.character(head[[3L]])
      if (!is.na(name) && nzchar(name))
        return(name)
    }
  }

  NULL

}

# returns the (possibly normalized) node, which is what gets recursed into
renv_dependencies_discover_r_node <- function(node, envir, dispatch, bare = NULL) {

  name <- renv_dependencies_discover_r_head(node)
  if (is.null(name))
    return(invisible(node))

  # rewrite magrittr pipes as regular calls, then dispatch on the new call
  if (name == "%>%" || name == "%T>%" || name == "%<>%") {
    node <- renv_call_normalize(node)
    name <- renv_dependencies_discover_r_head(node)
    if (is.null(name))
      return(invisible(node))
  }

  # A later box import may identify a bare call as a renamed tbl() or
  # copy_to(). Keep each distinct name once, including calls in pipes.
  if (!is.null(bare) && is.symbol(node[[1L]]))
    bare[[name]] <- TRUE

  for (method in dispatch[[name]])
    method(node, envir)

  invisible(node)

}

# maps function names to the discovery methods that handle calls to them, so
# that each call is only checked by the methods that could match it. a method
# must be registered for every function name it can match.
renv_dependencies_discover_r_dispatch <- function() {

  # the database can be configured, so rebuild if it has changed
  db <- renv_dependencies_database()
  cache <- the$dependencies_dispatch
  if (!is.null(cache) && identical(cache$db, db))
    return(cache$table)

  testthat <- c(
    "$",
    "R6Class",
    names(renv_dependencies_discover_r_testthat_implied()),
    renv_dependencies_discover_r_testthat_runners()
  )

  # unnamed rules in a customized database can't match any call
  database <- unlist(lapply(db, names))
  database <- database[nzchar(database)]

  callbacks <- c("do.call", "apply", "lapply", "sapply", "vapply", "mapply", "tapply", "Map")
  entries <- list(
    list(renv_dependencies_discover_r_methods,           c("setClass", "setGeneric")),
    list(renv_dependencies_discover_r_xfun,              c("pkg_attach", "pkg_attach2")),
    list(renv_dependencies_discover_r_library_require,   c("library", "require")),
    list(renv_dependencies_discover_r_require_namespace, c("requireNamespace", "loadNamespace")),
    list(renv_dependencies_discover_r_rlang,             c("check_installed", "is_installed")),
    list(renv_dependencies_discover_r_colon,             c("::", ":::")),
    list(renv_dependencies_discover_r_citation,          "citation"),
    list(renv_dependencies_discover_r_system_file,       "system.file"),
    list(renv_dependencies_discover_r_data,              "data"),
    list(renv_dependencies_discover_r_pacman,            "p_load"),
    list(renv_dependencies_discover_r_modules,           c("import", "module")),
    list(renv_dependencies_discover_r_import,            c("from", "here", "into")),
    list(renv_dependencies_discover_r_use,               "use"),
    list(renv_dependencies_discover_r_source,            "source"),
    list(renv_dependencies_discover_r_targets,           "tar_option_set"),
    list(renv_dependencies_discover_r_glue,              "glue"),
    list(renv_dependencies_discover_r_dbplyr,            c("tbl", "copy_to")),
    list(renv_dependencies_discover_r_callback,          callbacks),
    list(renv_dependencies_discover_r_ggplot2,           "ggsave"),
    list(renv_dependencies_discover_r_parsnip,           "set_engine"),
    list(renv_dependencies_discover_r_testthat,          testthat),
    list(renv_dependencies_discover_r_knitr,             "set"),
    list(renv_dependencies_discover_r_database,          database)
  )

  table <- new.env(parent = emptyenv())
  for (entry in entries)
    for (name in unique(entry[[2L]]))
      table[[name]] <- c(table[[name]], entry[[1L]])

  the$dependencies_dispatch <- list(db = db, table = table)
  table

}

# record packages named by the code being scanned; an empty name, as in
# library(""), can't be bound in 'envir', and the error would lose every
# dependency in the file
renv_dependencies_discover_r_add <- function(envir, packages) {
  for (package in packages)
    if (!is.na(package) && nzchar(package))
      envir[[package]] <- TRUE
}

renv_dependencies_discover_r_methods <- function(node, envir) {

  node <- renv_call_expect(node, "methods", c("setClass", "setGeneric"))
  if (is.null(node))
    return(FALSE)

  envir[["methods"]] <- TRUE
  TRUE

}

renv_dependencies_discover_r_xfun <- function(node, envir) {

  node <- renv_call_expect(node, "xfun", c("pkg_attach", "pkg_attach2"))
  if (is.null(node))
    return(FALSE)

  # attempt to match the call
  prototype <- function(..., install = FALSE, message = TRUE) {}
  matched <- catch(match.call(prototype, node, expand.dots = FALSE))
  if (inherits(matched, "error"))
    return(FALSE)

  # extract character vectors from `...`
  strings <- stack()
  recurse(matched[["..."]], function(node) {
    if (is.character(node))
      strings$push(node)
  })

  # mark packages as known
  packages <- strings$data()
  if (empty(packages))
    return(FALSE)

  renv_dependencies_discover_r_add(envir, packages)

  TRUE
}

renv_dependencies_discover_r_library_require <- function(node, envir) {

  node <- renv_call_expect(node, "base", c("library", "require"))
  if (is.null(node))
    return(FALSE)

  # attempt to match the call
  matched <- catch(match.call(base::library, node))
  if (inherits(matched, "error"))
    return(FALSE)

  # if the 'package' argument is a character vector of length one, we're done
  if (is.character(matched$package) &&
      length(matched$package) == 1)
  {
    renv_dependencies_discover_r_add(envir, matched$package)
    return(TRUE)
  }

  # if it's a symbol, double check character.only argument
  if (is.symbol(matched$package) &&
      identical(matched$character.only %||% FALSE, FALSE))
  {
    renv_dependencies_discover_r_add(envir, as.character(matched$package))
    return(TRUE)
  }

  FALSE

}

renv_dependencies_discover_r_require_namespace <- function(node, envir) {

  node <- renv_call_expect(node, "base", c("requireNamespace", "loadNamespace"))
  if (is.null(node))
    return(FALSE)

  f <- get(as.character(node[[1]]), envir = .BaseNamespaceEnv, inherits = FALSE)
  matched <- catch(match.call(f, node))
  if (inherits(matched, "error"))
    return(FALSE)

  package <- matched$package
  if (is.character(package) && length(package) == 1) {
    renv_dependencies_discover_r_add(envir, package)
    return(TRUE)
  }

  FALSE


}

renv_dependencies_discover_r_rlang <- function(node, envir) {

  node <- renv_call_expect(node, "rlang", c("check_installed", "is_installed"))
  if (is.null(node))
    return(FALSE)

  matched <- catch(match.call(function(pkg, ...) NULL, node))
  if (inherits(matched, "error"))
    return(FALSE)

  # packages might be provided as a vector, e.g. c("a", "b")
  pkg <- matched$pkg
  parts <- list(pkg)
  if (renv_call_matches(pkg, "c"))
    parts <- as.list(pkg[-1L])

  for (part in parts) {

    if (!is.character(part) || length(part) != 1L)
      next

    # entries can include version requirements, e.g. "pkg (>= 1.0.0)"
    package <- sub("\\s*\\(.*", "", part)
    renv_dependencies_discover_r_add(envir, package)

  }

  TRUE

}

renv_dependencies_discover_r_colon <- function(node, envir) {

  ok <- renv_call_matches(node, names = c("::", ":::"), nargs = 2L)
  if (!ok)
    return(FALSE)

  package <- node[[2L]]
  if (is.symbol(package))
    package <- as.character(package)

  if (!is.character(package) || length(package) != 1L)
    return(FALSE)

  renv_dependencies_discover_r_add(envir, package)
  TRUE

}

renv_dependencies_discover_r_citation <- function(node, envir) {

  node <- renv_call_expect(node, "utils", "citation")
  if (is.null(node))
    return(FALSE)

  matched <- catch(match.call(utils::citation, node))
  if (inherits(matched, "error"))
    return(FALSE)

  package <- matched[["package"]]
  if (!is.character(package) || length(package) != 1L)
    return(FALSE)

  renv_dependencies_discover_r_add(envir, package)
  TRUE

}

renv_dependencies_discover_r_system_file <- function(node, envir) {

  node <- renv_call_expect(node, "base", "system.file")
  if (is.null(node))
    return(FALSE)

  matched <- catch(match.call(base::system.file, node))
  if (inherits(matched, "error"))
    return(FALSE)

  package <- matched[["package"]]
  if (!is.character(package) || length(package) != 1L)
    return(FALSE)

  renv_dependencies_discover_r_add(envir, package)
  TRUE

}

renv_dependencies_discover_r_data <- function(node, envir) {

  node <- renv_call_expect(node, "utils", "data")
  if (is.null(node))
    return(FALSE)

  matched <- catch(match.call(utils::data, node))
  if (inherits(matched, "error"))
    return(FALSE)

  package <- matched[["package"]]
  if (!is.character(package) || length(package) != 1L)
    return(FALSE)

  renv_dependencies_discover_r_add(envir, package)
  TRUE

}

renv_dependencies_discover_r_pacman <- function(node, envir) {

  node <- renv_call_expect(node, "pacman", "p_load")
  if (is.null(node) || length(node) < 2)
    return(FALSE)

  # check for character.only
  chonly <- node[["character.only"]] %||% FALSE

  # consider all unnamed arguments
  parts <- as.list(node[-1L])

  # consider packages passed to 'char' parameter
  char <- node[["char"]]

  # detect vector of packages passed as vector
  if (renv_call_matches(char, "c"))
    parts <- c(parts, as.list(char[-1L]))

  # detect plain old package name
  if (is.character(char))
    parts <- c(parts, as.list(char))

  # ensure names
  names(parts) <- names(parts) %||% rep.int("", length(parts))
  unnamed <- parts[!nzchar(names(parts))]

  # extract symbols / characters
  for (arg in unnamed) {

    # skip symbols if necessary
    if (chonly && is.symbol(arg))
      next

    # check for character or symbol
    ok <-
      length(arg) == 1 &&
      is.character(arg) ||
      is.symbol(arg)

    if (!ok)
      next

    # add it
    renv_dependencies_discover_r_add(envir, as.character(arg))

  }

  TRUE

}

renv_dependencies_discover_r_modules <- function(node, envir) {

  # check for an explicit call to 'modules::import()'
  if (identical(node[[1L]], quote(modules::import))) {
    renv_dependencies_discover_r_modules_impl(node, envir)
  }

  # check for 'import' usages with a module block
  node <- renv_call_expect(node, "modules", "module")
  if (length(node) >= 2L &&
      identical(node[[1L]], quote(module)) &&
      is.call(node[[2L]]) &&
      identical(node[[2L]][[1L]], as.symbol("{")))
  {
    renv_dependencies_recurse(node[[2L]], function(node) {
      renv_dependencies_discover_r_modules_impl(node, envir)
    })
  }

}

renv_dependencies_discover_r_modules_impl <- function(node, envir) {

  node <- renv_call_expect(node, "modules", c("import"))
  if (is.null(node))
    return(FALSE)

  # attempt to match the call
  prototype <- function(from, ..., attach = TRUE, where = parent.frame()) {}
  matched <- catch(match.call(prototype, node, expand.dots = FALSE))
  if (inherits(matched, "error"))
    return(FALSE)

  # `from` names the package with a string or a symbol; anything else, such
  # as a call, can't be read without evaluating it
  package <- matched[["from"]]
  if (is.symbol(package))
    package <- as.character(package)

  if (!is.character(package) || length(package) != 1L)
    return(FALSE)

  renv_dependencies_discover_r_add(envir, package)
  TRUE

}

renv_dependencies_discover_r_import <- function(node, envir) {

  # require that usages are colon-prefixed
  colon <- renv_call_matches(node[[1L]], names = c("::", ":::"), nargs = 2L)
  if (!colon)
    return(FALSE)

  node <- renv_call_expect(node, "import", c("from", "here", "into"))
  if (is.null(node))
    return(FALSE)

  # attempt to match the call
  name <- as.character(node[[1L]])
  matched <- if (name == "from") {
    catch(match.call(function(.from, ...) {}, node, expand.dots = FALSE))
  } else {
    catch(match.call(function(..., .from) {}, node, expand.dots = FALSE))
  }

  if (inherits(matched, "error"))
    return(FALSE)

  # the '.from' argument is the package name
  # either a character vector of length one or a symbol
  from <- matched$.from
  if (is.symbol(from)) {
    co <- node[[".character_only"]]
    if (!identical(co, TRUE))
      from <- as.character(from)
  }

  ok <- is.character(from) && length(from) == 1L
  if (!ok)
    return(FALSE)

  # '.from' can also be an R script; if it appears to be a path, then ignore it
  # this is unfortunately problematic for some packages like 'treesitter.r'
  #
  # https://github.com/rstudio/renv/issues/1743
  # https://github.com/rstudio/renv/issues/2212
  if (grepl("\\.[rR]$", from, perl = TRUE))
    return(FALSE)

  renv_dependencies_discover_r_add(envir, from)
  TRUE

}

renv_dependencies_discover_r_use <- function(node, envir) {

  # There are multiple possible packages providing a function called 'use'.
  # renv will currently assume that any invocation of 'use' without a
  # package prefix is one that belongs to 'base'.
  if (is.call(node) && identical(node[[1L]], as.symbol("use")))
    return(renv_dependencies_discover_r_use_base(node, envir))

  # `base::use()`
  m <- renv_call_expect(node, "base", "use")
  if (length(m))
    return(renv_dependencies_discover_r_use_base(m, envir))

  # `renv::use()`
  m <- renv_call_expect(node, "renv", "use")
  if (length(m)) {
    pkgs <- setdiff(names(m), names(formals(use)))
    renv_dependencies_discover_r_add(envir, pkgs)
    return(TRUE)
  }

  # `box::use()`
  m <- renv_call_expect(node, "box", "use")
  if (length(m)) {
    for (i in seq.int(2L, length.out = length(m) - 1L))
      renv_dependencies_discover_r_use_box(m[[i]], envir, names(m)[[i]])
    return(TRUE)
  }

  # no implementation matched
  FALSE

}

renv_dependencies_discover_r_use_base <- function(node, envir) {

  # attempt to match the call
  matched <- tryCatch(
    match.call(function(package, include.only) {}, node),
    error = identity
  )

  if (inherits(matched, "error"))
    return(FALSE)

  # check for a character argument
  package <- matched[["package"]]
  if (!is.character(package))
    return(FALSE)

  # add to dependency set
  renv_dependencies_discover_r_add(envir, package)
  TRUE

}

renv_dependencies_discover_r_use_box <- function(node, envir, alias = NULL) {

  # if the call uses /, it's the path to a module, not a package
  if (renv_call_matches(node, "/")) {
    module <- renv_dependencies_discover_r_use_box_module(node)
    if (!is.null(module))
      renv_dependencies_reference_push("box", module)
    return(FALSE)
  }

  # if the node is just a symbol, then it's the name of a package
  # otherwise, if it's a call to `[`, the first argument is the package name
  name <- if (is.symbol(node) && !identical(node, quote(expr = ))) {
    as.character(node)
  } else if (
    renv_call_matches(node, "[") &&
      length(node) > 1L &&
      is.symbol(node[[2L]])) {
    as.character(node[[2L]])
  }

  if (is.null(name))
    return(FALSE)

  # the names `.` and `..` don't refer to packages: they're the modules in the
  # importing file's directory and in its parent, as in `box::use(mod = .)`
  if (name == "." || name == "..") {
    renv_dependencies_reference_push("box", name)
    return(FALSE)
  }

  if (name == "dplyr") {
    if (length(alias) && nzchar(alias))
      renv_dependencies_dbplyr_add("aliases", alias)

    # box::use(dplyr[db_tbl = tbl]) binds the function as db_tbl().
    if (is.call(node)) {
      for (i in which(nzchar(names(node)))) {
        if (identical(node[[i]], quote(tbl)) || identical(node[[i]], quote(copy_to)))
          renv_dependencies_dbplyr_add("renamed", names(node)[[i]])
      }
    }
  }

  renv_dependencies_discover_r_add(envir, name)
  TRUE

}

# the path of a box module as written in the import, such as 'a/b' for
# `a/b[f]`; NULL if the import isn't made of names
renv_dependencies_discover_r_use_box_module <- function(node) {

  # an attach list, as in `a/b[f]`, belongs to the last part of the path
  if (renv_call_matches(node, "[") && length(node) > 1L)
    return(renv_dependencies_discover_r_use_box_module(node[[2L]]))

  if (renv_call_matches(node, "/", nargs = 2L)) {
    lhs <- renv_dependencies_discover_r_use_box_module(node[[2L]])
    rhs <- renv_dependencies_discover_r_use_box_module(node[[3L]])
    if (is.null(lhs) || is.null(rhs))
      return(NULL)
    return(paste(lhs, rhs, sep = "/"))
  }

  if (is.symbol(node) && !identical(node, quote(expr = )))
    as.character(node)

}

renv_dependencies_discover_r_source <- function(node, envir) {

  node <- renv_call_expect(node, "base", "source")
  if (is.null(node))
    return(FALSE)

  matched <- catch(match.call(function(file, ...) NULL, node))
  if (inherits(matched, "error"))
    return(FALSE)

  renv_dependencies_discover_r_source_file(matched[["file"]])

}

# 'file' is the argument given to source(): only a path written out as a
# string can be followed, or one built from strings with here::here()
renv_dependencies_discover_r_source_file <- function(file) {

  type <- "source"

  here <- if (is.call(file))
    renv_call_expect(file, "here", "here")

  if (!is.null(here)) {
    type <- "here"
    parts <- as.list(here)[-1L]
    file <- if (length(parts) && all(map_lgl(parts, is.character)))
      paste(unlist(parts), collapse = "/")
  }

  if (!is.character(file) || length(file) != 1L)
    return(FALSE)

  # a script read from a URL isn't a file that can be scanned
  if (grepl("^[[:alpha:]][[:alnum:]+.-]*://", file))
    return(FALSE)

  renv_dependencies_reference_push(type, file)
  TRUE

}

renv_dependencies_discover_r_targets <- function(node, envir) {

  node <- renv_call_expect(node, "targets", "tar_option_set")
  if (is.null(node))
    return(FALSE)

  envir[["targets"]] <- TRUE

  # an empty argument, as in `tar_option_set(packages = )`, can't be assigned
  # to a variable and then read back
  if (identical(node$packages, quote(expr = )))
    return(TRUE)

  # read the names from the parsed call, rather than evaluating it, so that
  # an element we can't resolve (a variable, a function call) only loses
  # that element and not the whole list
  packages <- renv_dependencies_eval_unqualify(node$packages, "c")
  packages <- renv_dependencies_discover_r_targets_packages(packages)
  for (package in packages)
    envir[[package]] <- TRUE

  TRUE

}

renv_dependencies_discover_r_targets_packages <- function(node) {

  if (is.character(node))
    return(node[!is.na(node) & nzchar(node)])

  if (!renv_call_matches(node, "c"))
    return(character())

  args <- as.list(node)[-1L]
  packages <- map(args, renv_dependencies_discover_r_targets_packages)
  unlist(packages, use.names = FALSE)

}

renv_dependencies_discover_r_glue <- function(node, envir) {

  node <- renv_call_expect(node, "glue", "glue")
  if (is.null(node))
    return(FALSE)

  # the code within a string can only be found when the delimiters are known
  open    <- node$.open    %||% "{"
  close   <- node$.close   %||% "}"
  comment <- node$.comment %||% "#"

  known <-
    pstring(open) && nzchar(open) &&
    pstring(close) && nzchar(close) &&
    pstring(comment)

  if (!known)
    return(TRUE)

  # analyze all unnamed strings in the call
  args <- as.list(node)[-1L]
  nm <- names(args) %||% rep.int("", length(args))
  strings <- args[!nzchar(nm) & map_lgl(args, is.character)]

  # start iterating through the strings, looking for code chunks
  for (string in strings)
    renv_dependencies_discover_r_glue_impl(string, open, close, comment, envir)

  TRUE

}

renv_dependencies_discover_r_ggplot2 <- function(node, envir) {

  node <- renv_call_expect(node, "ggplot2", "ggsave")
  if (is.null(node))
    return(FALSE)

  # check for attempts to save to '.svg', and assume svglite is
  # required in this scenario.
  matched <- catch(match.call(function(filename, ...) {}, node))
  if (inherits(matched, "error"))
    return(FALSE)

  filename <- matched$filename
  if (!is.character(filename))
    return(FALSE)

  if (!endsWith(filename, ".svg"))
    return(FALSE)

  envir[["svglite"]] <- TRUE
  TRUE

}

renv_dependencies_discover_r_testthat <- function(node, envir) {

  # check for construction of JunitReporter
  if (identical(node, quote(JunitReporter$new))) {
    envir[["xml2"]] <- TRUE
    return(TRUE)
  }

  # check for an R6 class inheriting from a JunitReporter
  class <- renv_call_expect(node, "R6", "R6Class")
  if (!is.null(class) && identical(class$inherit, quote(JunitReporter))) {
    envir[["xml2"]] <- TRUE
    return(TRUE)
  }

  # check for usages of testthat functions requiring optional packages
  implied <- renv_dependencies_discover_r_testthat_implied()
  call <- renv_call_expect(node, "testthat", names(implied))
  if (!is.null(call)) {
    packages <- implied[[as.character(call[[1L]])]]
    for (package in packages)
      envir[[package]] <- TRUE
    return(TRUE)
  }

  # check for calls to various test runners, which accept a reporter
  runners <- renv_dependencies_discover_r_testthat_runners()
  node <- renv_call_expect(node, "testthat", runners)
  if (is.null(node))
    return(FALSE)

  candidates <- list(
    "Junit",
    "junit",
    quote(JunitReporter),
    quote(testthat::JunitReporter)
  )

  reporter <- node$reporter
  if (!is.null(reporter)) {
    for (candidate in candidates) {
      if (identical(candidate, reporter)) {
        envir[["xml2"]] <- TRUE
        return(TRUE)
      }
    }
  }

  FALSE

}

renv_dependencies_discover_r_testthat_implied <- function() {
  list(
    expect_known_hash = "digest",
    expect_s7_class   = "S7",
    expect_vector     = "vctrs",
    run_cpp_tests     = "xml2",
    skip_if_offline   = "curl",
    snapshot_review   = c("shiny", "diffviewer")
  )
}

renv_dependencies_discover_r_testthat_runners <- function() {
  c("test_package", "test_dir", "test_file", "test_check", "test_local")
}

renv_dependencies_discover_r_knitr <- function(node, envir) {

  matched <- is.call(node) && (
    identical(node[[1L]], quote(knitr::opts_chunk$set)) ||
    identical(node[[1L]], quote(opts_chunk$set))
  )

  if (!matched)
    return(FALSE)

  args <- as.list(node)
  dev <- args[["dev"]]
  if (is.character(dev) && nzchar(dev) && grepl("^ragg_", dev)) {
    envir[["ragg"]] <- TRUE
    return(TRUE)
  }

  FALSE

}

# this follows the states of glue's own parser: quotes and comments only
# exist within an expression, and hide any delimiters they contain
renv_dependencies_discover_r_glue_impl <- function(string, open, close, comment, envir) {

  ropen    <- charToRaw(open)
  rclose   <- charToRaw(close)
  rcomment <- charToRaw(comment)

  # constants
  rbackslash <- charToRaw("\\")
  rnewline   <- charToRaw("\n")
  rquotes    <- charToRaw("'\"`")

  # iterate through characters in string
  raw <- charToRaw(string)
  i <- 0L
  n <- length(raw)

  # the quote that opened the string we're in (if any),
  # and whether we're in a comment
  quote <- NULL
  commented <- FALSE

  # nesting level of open delimiters, and index of the outermost one
  count <- 0L
  index <- 0L

  while (i < n) {

    # ensure we always advance index
    i <- i + 1L

    # outside of an expression, only the delimiters are special
    if (count == 0L) {

      if (renv_dependencies_discover_r_glue_match(raw, i, ropen)) {

        # check for duplicate (escape)
        j <- i + length(ropen)
        if (renv_dependencies_discover_r_glue_match(raw, j, ropen)) {
          i <- j + length(ropen) - 1L
          next
        }

        index <- i
        count <- 1L
        i <- j - 1L
        next

      }

      # check for duplicate (escape)
      j <- i + length(rclose)
      escaped <-
        renv_dependencies_discover_r_glue_match(raw, i, rclose) &&
        renv_dependencies_discover_r_glue_match(raw, j, rclose)

      if (escaped)
        i <- j + length(rclose) - 1L

      next

    }

    # skip over strings, minding escaped characters
    if (!is.null(quote)) {

      if (raw[[i]] == rbackslash)
        i <- i + 1L
      else if (raw[[i]] == quote)
        quote <- NULL

      next

    }

    # skip over comments
    if (commented) {
      commented <- raw[[i]] != rnewline
      next
    }

    # check for nested open delimiter; there is no nesting
    # when the same delimiter both opens and closes an expression
    nested <-
      !identical(ropen, rclose) &&
      renv_dependencies_discover_r_glue_match(raw, i, ropen)

    if (nested) {
      count <- count + 1L
      i <- i + length(ropen) - 1L
      next
    }

    # check for close delimiter
    if (renv_dependencies_discover_r_glue_match(raw, i, rclose)) {

      count <- count - 1L

      # parse dependencies within the code once the expression is closed
      lhs <- index + length(ropen)
      rhs <- i - 1L
      if (count == 0L && lhs <= rhs) {
        code <- rawToChar(raw[lhs:rhs])
        renv_dependencies_discover_r(text = code, envir = envir)
      }

      i <- i + length(rclose) - 1L
      next

    }

    # check for comments
    if (renv_dependencies_discover_r_glue_match(raw, i, rcomment)) {
      commented <- TRUE
      next
    }

    # check for quotes
    if (raw[[i]] %in% rquotes)
      quote <- raw[[i]]

  }

}

renv_dependencies_discover_r_glue_match <- function(raw, i, delimiter) {
  j <- i + length(delimiter) - 1L
  i <= j && j <= length(raw) && identical(raw[i:j], delimiter)
}

renv_dependencies_discover_r_parsnip <- function(node, envir) {

  node <- renv_call_expect(node, "parsnip", "set_engine")
  if (is.null(node))
    return(FALSE)

  matched <- catch(match.call(function(object, engine, ...) {}, node))
  if (inherits(matched, "error"))
    return(FALSE)

  engine <- matched$engine
  if (!is.character(engine) || length(engine) != 1L)
    return(FALSE)

  map <- getOption("renv.parsnip.engines", default = list(
    glm    = "stats",
    glmnet = "glmnet",
    keras  = "keras",
    kknn   = "kknn",
    nnet   = "nnet",
    rpart  = "rpart",
    spark  = "sparklyr",
    stan   = "rstanarm"
  ))

  packages <- if (is.function(map))
    tryCatch(map(engine), error = function(e) NULL)
  else
    map[[engine]]

  if (is.null(packages))
    return(FALSE)

  renv_dependencies_discover_r_add(envir, packages)

  # TODO: a number of model routines appear to depend on dials;
  # should we just assume it's required by default? or should
  # users normally be using tidymodels instead of parsnip directly?
  TRUE

}

renv_dependencies_discover_r_database <- function(node, envir) {

  found <- FALSE

  matched <- function(requirements) {
    renv_dependencies_discover_r_add(envir, requirements)
    found <<- TRUE
  }

  db <- renv_dependencies_database()
  enumerate(db, function(package, dependencies) {
    enumerate(dependencies, function(method, requirements) {

      if (is.call(node)) {
        expect <- renv_call_expect(node, package, method)
        if (!is.null(expect))
          return(matched(requirements))
      }

      if (is.symbol(node)) {
        value <- as.character(node)
        if (identical(value, method))
          return(matched(requirements))
      }

    })
  })

  found

}

renv_dependencies_database <- function() {
  the$dependencies_database <- the$dependencies_database %||% {
    db <- getOption("renv.dependencies.database", default = list())
    db$ggplot2$geom_hex <- "hexbin"
    db$testthat$JunitReporter <- "xml2"
    db
  }
}

# dplyr loads dbplyr when these generics dispatch on a DBI connection.
# The connection and the call can be in different files, so check for the
# other packages once the whole project has been scanned.
renv_dependencies_discover_r_dbplyr <- function(node, envir) {

  # The dispatcher has already matched tbl() or copy_to(). A box alias
  # from box::use(dp = dplyr) applies to dp$tbl() but not dp::tbl().
  head <- node[[1L]]
  package <- "dplyr"
  if (is.call(head)) {
    if (!is.symbol(head[[2L]]) && !pstring(head[[2L]]))
      return(FALSE)
    package <- as.character(head[[2L]])
    if (head[[1L]] != "$" && !identical(package, "dplyr"))
      return(FALSE)
  }

  renv_dependencies_dbplyr_add("calls", package)

}

# Match literal callbacks passed to the base functions in the dispatch
# table. Read only their formal arguments, without running project code.
renv_dependencies_discover_r_callback <- function(node, envir) {

  name <- renv_dependencies_discover_r_head(node)
  head <- renv_dependencies_eval_unqualify(node[[1L]], name)
  if (!is.symbol(head))
    return(FALSE)

  matched <- catch(match.call(baseenv()[[name]], node))
  if (inherits(matched, "error"))
    return(FALSE)

  field <- switch(name, do.call = "what", Map = "f", "FUN")
  what <- matched[[field]]
  if (pstring(what)) {
    what <- catch(as.symbol(what))
    if (!is.symbol(what))
      return(FALSE)
  }

  target <- as.call(list(what))
  name <- renv_dependencies_discover_r_head(target)
  if (is.null(name))
    return(FALSE)

  if (name %in% c("tbl", "copy_to"))
    return(renv_dependencies_discover_r_dbplyr(target, envir))

  # A bare target can also be a renamed box import.
  bare <- renv_dependencies_state("dbplyr")$bare
  if (!is.null(bare) && is.symbol(what))
    bare[[name]] <- TRUE

}

renv_dependencies_dbplyr_add <- function(field, name) {
  state <- renv_dependencies_state()
  if (!is.null(state))
    state$dbplyr[[field]] <- union(state$dbplyr[[field]], name)
}

renv_dependencies_dbplyr_used <- function(files) {
  calls <- uapply(files, `[[`, "calls")
  if (any(calls %in% c("dplyr", uapply(files, `[[`, "aliases"))))
    return(TRUE)

  renamed <- uapply(files, `[[`, "renamed")
  length(renamed) && any(uapply(files, `[[`, "bare") %in% renamed)
}

# rules describing packages that are required only indirectly, and so cannot
# be discovered by static analysis of user code. each entry maps an implied
# package to the set of packages whose joint presence implies it: every
# package in 'all' must be used, plus at least one of the packages in 'any'
# (when 'any' is non-empty).
renv_dependencies_implied <- function() {

  rules <- getOption("renv.dependencies.implied")
  if (!is.null(rules))
    return(rules)

  # Using dplyr and a DBI backend for unrelated tasks doesn't need dbplyr.
  files <- as.list(renv_dependencies_state("dbplyr_files"), all.names = TRUE)
  if (!renv_dependencies_dbplyr_used(files))
    return(list())

  # A call or an import in the user profile only counts for development.
  runtime <- files[names(files) != the$paths$r_profile_user]
  list(
    dbplyr = list(
      dev = !renv_dependencies_dbplyr_used(runtime),
      all = "dplyr",
      any = c(
        "DBI", "RSQLite", "RPostgres", "RPostgreSQL", "RMariaDB",
        "RMySQL", "odbc", "bigrquery", "duckdb", "RJDBC"
      )
    )
  )

}

# given the set of dependencies discovered via static analysis, augment it
# with any packages that are implied by the combination of packages in use.
# see renv_dependencies_implied() for the rule format.
renv_dependencies_infer_implied <- function(deps) {

  if (empty(deps) || nrow(deps) == 0L)
    return(deps)

  rules <- renv_dependencies_implied()
  if (empty(rules))
    return(deps)

  packages <- unique(deps$Package)
  runtime <- unique(deps$Package[!deps$Dev])

  matches <- function(rule, packages) {
    all(rule$all %in% packages) &&
      (!length(rule$any) || any(rule$any %in% packages))
  }

  implied <- logical()
  for (package in unique(names(rules))) {

    # keep the source and development status of explicit dependencies
    if (package %in% packages)
      next

    rule <- rules[[package]]
    if (!matches(rule, packages))
      next

    # Can the rule be satisfied without any development dependencies?
    implied[[package]] <- isTRUE(rule$dev) || !matches(rule, runtime)

  }

  if (empty(implied))
    return(deps)

  extra <- renv_dependencies_list(
    source = NA_character_,
    packages = names(implied),
    dev = unname(implied)
  )
  bind(list(deps, extra))

}

renv_dependencies_list <- function(source,
                                   packages,
                                   require = "",
                                   version = "",
                                   dev = FALSE)
{
  if (empty(packages))
    return(renv_dependencies_list_empty())

  source <- source %||% rep.int(NA_character_, length(packages))

  data_frame(
    Source  = as.character(source),
    Package = as.character(packages),
    Require = require,
    Version = version,
    Dev     = dev
  )

}

renv_dependencies_list_empty <- function() {

  data_frame(
    Source  = character(),
    Package = character(),
    Require = character(),
    Version = character(),
    Dev     = logical()
  )

}

renv_dependencies_require <- function(package, type = NULL) {

  if (requireNamespace(package, quietly = TRUE))
    return(TRUE)

  if (once()) {

    fmt <- lines(
      "The '%1$s' package is required to parse dependencies within %2$s",
      "Consider installing it with `install.packages(\"%1$s\")`."
    )

    within <- if (is.null(type)) "this project" else paste(type, "files")
    warningf(fmt, package, within)

  }

  return(FALSE)

}

the$dependencies_state <- NULL

renv_dependencies_state <- function(key = NULL) {
  state <- the$dependencies_state
  if (is.null(key)) state else state[[key]]
}

renv_dependencies_scope <- function(root = NULL, scope = parent.frame()) {
  state <- env(root = root, scanned = env(), problems = stack(), unfollowed = stack())
  state$dbplyr_files <- env()
  the$dependencies_state <- state
  defer(the$dependencies_state <- NULL, scope = scope)
}

renv_dependencies_error_push <- function(path = NULL, error = NULL) {

  state <- renv_dependencies_state()
  if (is.null(state))
    return()

  # renv_dependencies_report() groups problems by file
  path <- path %||% state$path %||% "<unknown>"
  problem <- list(file = path, error = error)
  state$problems$push(problem)

}

renv_dependencies_error <- function(path, error = NULL, packages = NULL) {

  # if no error, return early
  if (is.null(error))
    return(renv_dependencies_list(path, packages))

  # coerce character message errors
  if (is.character(error))
    error <- simpleError(error)

  # push the error report
  renv_dependencies_error_push(path, error)

  # return dependency list
  renv_dependencies_list(path, packages)

}

renv_dependencies_report <- function(errors) {

  if (identical(errors, "ignored"))
    return(FALSE)

  state <- renv_dependencies_state()
  if (is.null(state))
    return(FALSE)

  problems <- state$problems$data()
  if (empty(problems))
    return(TRUE)

  # bind into list
  bound <- bapply(problems, function(problem) {
    fields <- c(renv_path_aliased(problem$file), problem$line, problem$column)
    header <- paste(fields, collapse = ":")
    message <- conditionMessage(problem$error)
    c(file = problem$file, header = header, message = message)
  })

  # split based on header (group errors from same file)
  splat <- split(bound, bound$file)

  # emit messages
  lines <- enumerate(splat, function(file, problem) {
    messages <- paste("Error", problem$message, sep = ": ", collapse = "\n\n")
    paste(c(header(file), messages, ""), collapse = "\n")
  })

  bulletin(
    "WARNING: One or more problems were discovered while enumerating dependencies.",
    c("", lines),
    "Please see `?renv::dependencies` for more information.",
    bullets = FALSE
  )

  if (identical(errors, "fatal")) {
    fmt <- "one or more problems were encountered while enumerating dependencies"
    stopf(fmt)
  }

  renv_condition_signal("renv.dependencies.problems", problems)
  TRUE

}

renv_dependencies_eval <- function(expr) {

  # create environment with small subset of "safe" symbols, that
  # are commonly used for chunk expressions
  syms <- c(
    "list", "c", "T", "F",
    "{", "(", "[", "[[",
    "$", "@",
    ":",
    "+", "-", "*", "/",
    "<", ">", "<=", ">=", "==", "!=",
    "!",
    "&", "&&", "|", "||"
  )

  vals <- mget(syms, envir = baseenv())
  envir <- list2env(vals, parent = emptyenv())

  expr <- renv_dependencies_eval_unqualify(expr, syms)

  # evaluate in that environment
  eval(expr, envir = envir)

}

renv_dependencies_eval_unqualify <- function(expr, syms) {

  if (renv_call_matches(expr, names = c("::", ":::"), nargs = 2L)) {
    pkg <- expr[[2L]]
    name <- expr[[3L]]
    ok <-
      (is.symbol(pkg) || is.character(pkg)) &&
      (is.symbol(name) || is.character(name)) &&
      identical(as.character(pkg), "base") &&
      as.character(name) %in% syms
    if (ok)
      return(as.symbol(name))
  }

  if (is.call(expr))
    for (i in seq_along(expr))
      if (is.call(expr[[i]]))
        expr[[i]] <- renv_dependencies_eval_unqualify(expr[[i]], syms)

  expr

}

# used when the compiled extensions are unavailable; as with those, if the
# callback returns a call, that call is recursed into in place of the original
renv_dependencies_recurse <- function(object, callback) {
  renv_dependencies_recurse_impl(object, callback)
}

# kept apart from renv_dependencies_recurse(), which the compiled extensions
# replace when loaded, so that tests can reach this on every platform
renv_dependencies_recurse_impl <- function(object, callback) {

  if (is.call(object)) {
    result <- callback(object)
    if (is.call(result))
      object <- result
  }

  if (!is.recursive(object))
    return(invisible(NULL))

  # `[[` on a call walks its arguments from the first, so indexing the call
  # itself takes time quadratic in the number of arguments. 'for (child in
  # object)' is not an option either: it fails on an empty argument ('x[1, ]')
  children <- as.list(object)

  # pairlists hold function formals, whose defaults can use packages
  for (i in seq_along(children))
    if (is.call(children[[i]]) || is.pairlist(children[[i]]))
      renv_dependencies_recurse_impl(children[[i]], callback)

}

renv_dependencies_fields <- function(fields = NULL, project = NULL) {

  fields <- fields %||% settings$package.dependency.fields(project = project)

  expanded <- map(fields, function(field) {

    case(

      identical(field, FALSE)
        ~ NULL,

      identical(field, "strong") || is.na(field)
        ~ c("Depends", "Imports", "LinkingTo"),

      identical(field, "most") || identical(field, TRUE)
        ~ c("Depends", "Imports", "LinkingTo", "Suggests"),

      identical(field, "all")
        ~ c("Depends", "Imports", "LinkingTo", "Suggests", "Enhances"),

      field

    )

  })

  unique(unlist(expanded, recursive = FALSE, use.names = FALSE))

}
