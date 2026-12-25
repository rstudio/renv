
#' User-level settings
#'
#' Configure different behaviors of renv.
#'
#' For a given configuration option:
#'
#' 1. If an \R option of the form `renv.config.<name>` is available,
#'    then that option's value will be used;
#'
#' 2. If an environment variable of the form `RENV_CONFIG_<NAME>` is available,
#'   then that option's value will be used;
#'
#' 3. Otherwise, the default for that particular configuration value is used.
#'
#' Any periods (`.`)s in the option name are transformed into underscores (`_`)
#' in the environment variable name, and vice versa. For example, the
#' configuration option `auto.snapshot` could be configured as:
#'
#' - `options(renv.config.auto.snapshot = <...>)`
#' - `Sys.setenv(RENV_CONFIG_AUTO_SNAPSHOT = <...>)`
#'
#' Note that if both the \R option and the environment variable are defined, the
#' \R option will be used instead. Environment variables can be more useful when
#' you want a particular configuration to be automatically inherited by child
#' processes; if that behavior is not desired, then the R option may be
#' preferred.
#'
#' If you want to set and persist these options across multiple projects, it is
#' recommended that you set them in a a startup `.Renviron` file; e.g. in your
#' own `~/.Renviron`, or in the R installation's `etc/Rprofile.site` file. See
#' [Startup] for more details.
#'
#' Configuration options can also be set within the project `.Rprofile`, but
#' be aware the options should be set before `source("renv/activate.R")` is
#' called.
#'
#' @eval renv_roxygen_config_section()
#'
#' @section Copy methods:
#'
#' If you find that renv is unable to copy some directories in your
#' environment, you may want to try setting the `copy.method` option. By
#' default, renv will try to choose a system tool that is likely to succeed in
#' copying files on your system -- `robocopy` on Windows, and `cp` on Unix.
#' renv will also instruct these tools to preserve timestamps and attributes
#' when copying files. However, you can select a different method as
#' appropriate.
#'
#' The following methods are supported:
#'
#' \tabular{ll}{
#' `auto`     \tab Use `robocopy` on Windows, and `cp` on Unix-alikes. \cr
#' `R`        \tab Use \R's built-in `file.copy()` function. \cr
#' `cp`       \tab Use `cp` to copy files. \cr
#' `robocopy` \tab Use `robocopy` to copy files. (Only available on Windows.) \cr
#' `rsync`    \tab Use `rsync` to copy files. \cr
#' }
#'
#' You can also provide a custom copy method if required; e.g.
#'
#' ```
#' options(renv.config.copy.method = function(src, dst) {
#'   # copy a file from 'src' to 'dst'
#' })
#' ```
#'
#' On \R >= 4.0, binary packages are installed by separate \R processes, which
#' may also call a custom copy method. Such functions should therefore not
#' rely on objects defined in the global environment.
#'
#' Note that renv will always first attempt to copy a directory first to a
#' temporary path within the target folder, and then rename that temporary path
#' to the final target destination. This helps avoid issues where a failed
#' attempt to copy a directory could leave a half-copied directory behind
#' in the final location.
#'
#' @section Locks:
#'
#' When renv updates state that is shared between \R sessions, such as the
#' package cache, it holds a lock so that other sessions wait until it's done.
#' A session that wants a lock treats it as abandoned once the lock is older
#' than the `renv.lock.timeout` option (60 seconds by default), or 60 times
#' that if the session holding it is still running on the same machine.
#'
#' Most of these locks are held only briefly. Two are held for longer:
#'
#' - The lock a session holds while it queries package repositories. Other
#'   sessions that want the same answer wait for it, so that sessions started
#'   together don't each make the same queries. If this lock is taken over
#'   while it is still in use, the only cost is that the queries are made
#'   twice.
#'
#' - The lock taken when the `locking.enabled` configuration option is set,
#'   which is held for as long as a function such as `renv::restore()` runs.
#'   While renv installs packages, it keeps marking the locks it holds as in
#'   use, so they aren't treated as abandoned. It doesn't do that during other
#'   work, such as downloading packages or taking a snapshot, or while pak
#'   installs packages (the `pak.enabled` configuration option). If that work
#'   takes long enough, another session can take over the lock while it is
#'   still in use: after an hour if it is on the same machine, and after a
#'   minute if it is on another machine sharing the project. A session that
#'   takes a lock from a process still running on the same machine prints a
#'   message saying so. If this could happen in your setup, raise the
#'   `renv.lock.timeout` option.
#'
#' @section Project-local settings:
#'
#' For settings that should persist alongside a particular project, the
#' various settings available in [settings] can be used.
#'
#' @examples
#'
#' # disable automatic snapshots
#' options(renv.config.auto.snapshot = FALSE)
#'
#' # disable with environment variable
#' Sys.setenv(RENV_CONFIG_AUTO_SNAPSHOT = FALSE)
#'
#' @rdname config
#' @name config
NULL

renv_config_get <- function(name,
                            scope   = "config",
                            type    = "*",
                            default = NULL,
                            args    = NULL)
{
  # check for R option of associated name
  optname <- tolower(name)
  optkey <- paste("renv", scope, optname, sep = ".")
  optval <- getOption(optkey)
  if (!is.null(optval))
    return(renv_config_validate(name, optval, type, default, args))

  # check for environment variable
  envname <- chartr(".", "_", toupper(name))
  envkey <- paste("RENV", toupper(scope), envname, sep = "_")
  envval <- Sys.getenv(envkey, unset = NA)
  if (!is.na(envval) && nzchar(envval)) {
    decoded <- renv_config_decode_envvar(envkey, envval)
    return(renv_config_validate(name, decoded, type, default, args))
  }

  # return default if nothing found
  default

}

renv_config_decode_envvar <- function(envname, envval) {

  map <- env(
    "NULL" = NULL,
    "NA"   = NA,
    "NaN"  = NaN,
    "true" = TRUE,
    "True" = TRUE,
    "TRUE" = TRUE,
    "false" = FALSE,
    "False" = FALSE,
    "FALSE" = FALSE
  )

  if (exists(envval, envir = map, inherits = FALSE))
    return(get(envval, envir = map, inherits = FALSE))

  libvars <- c("RENV_CONFIG_EXTERNAL_LIBRARIES", "RENV_CONFIG_HYDRATE_LIBPATHS")
  if (envname %in% libvars) {
    decoded <- renv_config_decode_libpaths(envval)
    return(decoded)
  }

  # handle repos override with KEY=VAL;KEY2=VAL2 format
  if (identical(envname, "RENV_CONFIG_REPOS_OVERRIDE")) {
    decoded <- renv_config_decode_keyval(envval)
    return(decoded)
  }

  strsplit(envval, "\\s*,\\s*", perl = TRUE)[[1L]]

}

renv_config_decode_libpaths <- function(envval) {

  # drop whitespace around delimiters
  envval <- gsub("\\s*([:;,])\\s*", "\\1", envval, perl = TRUE)

  # get the location of potential split delimiters
  pattern <- "[:;,]"
  indices <- gregexpr(pattern, envval, perl = TRUE)[[1L]]
  if (identical(c(indices), -1L))
    return(envval)

  # drop delimiters that are a distance of 2 from previous
  # https://github.com/rstudio/renv/issues/2069
  diffs <- diff(c(0L, indices))
  indices <- indices[diffs != 2L]

  # split at the discovered indices
  starts <- c(1L, indices + 1L)
  ends <- c(indices - 1L, nchar(envval))
  substring(envval, starts, ends)

}

renv_config_decode_keyval <- function(envval) {

  # split on ';' if present
  parts <- strsplit(envval, ";", fixed = TRUE)[[1L]]

  # split into named repositories if present
  idx <- regexpr("=", parts, fixed = TRUE)
  keys <- substring(parts, 1L, idx - 1L)
  vals <- substring(parts, idx + 1L)
  names(vals) <- keys

  # if we have a single unnamed repository, call it CRAN
  if (length(vals) == 1L && identical(keys, ""))
    names(vals) <- "CRAN"

  vals

}

renv_config_validate <- function(name, value, type, default, args) {

  # no validation required for type = '*'
  if (identical(type, "*"))
    return(value %||% default)

  # if 'value' is a function, invoke it with args
  if (is.function(value)) {
    value <- catch(do.call(value, args))
    if (inherits(value, "error")) {
      warning(value, call. = FALSE)
      return(default)
    }
  }

  # a NULL value leaves the option unset, as setting the R option to NULL
  # does; callers rely on getting either a valid value or the default (#2628)
  if (is.null(value))
    return(default)

  # parse the type string
  pattern <- paste0(
    "^",          # start of specifier
    "([^[(]+)",   # type name
    "[[(]",       # opening bracket
    "([^])]+)",   # length specifier
    "[])]",       # closing bracket
    "$"           # end of specifier
  )

  m <- regexec(pattern, type)
  matches <- regmatches(type, m)
  fields <- matches[[1L]]

  # extract declared mode, size
  mode <- fields[[2L]]
  size <- fields[[3L]]

  # validate the requested size for this option
  if (!renv_config_validate_size(value, size)) {
    fmt <- "value for option '%s' does not satisfy constraint '%s'"
    warningf(fmt, name, type)
  }

  # otherwise, validate that this is a valid option
  if (identical(storage.mode(value), mode))
    return(value)

  # try converting
  converted <- catchall(convert(value, mode))
  if (any(is.na(converted)) || inherits(converted, "condition")) {
    fmt <- "'%s' does not satisfy constraint '%s' for config '%s'; using default '%s' instead"
    warningf(fmt, stringify(value), type, name, stringify(default))
    return(default)
  }

  # ok, validated + converted option
  converted

}

renv_config_validate_size <- function(value, size) {

  case(
    size == "*" ~ TRUE,
    size == "+" ~ length(value) > 0,
    size == "?" ~ length(value) %in% c(0, 1),
    TRUE        ~ as.numeric(size) == length(value)
  )

}

renv_config_install_staged <- function(default = TRUE) {

  values <- c(
    config$install.staged(default = NULL),
    config$install.transactional(default = NULL),
    default
  )

  values[[1L]]

}
