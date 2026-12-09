
the$index <- new.env(parent = emptyenv())

index <- function(scope, key = NULL, value = NULL, limit = 3600L) {

  enabled <- renv_index_enabled(scope, key)
  if (!enabled)
    return(value)

  # resolve the root directory
  root <- renv_paths_index(scope)

  # make sure the directory we're indexing exists
  memoize(
    key   = root,
    value = ensure_directory(root, umask = "0")
  )

  # make sure the directory is readable / writable
  # otherwise, attempts to lock will fail
  # https://github.com/rstudio/renv/issues/1171
  if (!renv_index_writable(root))
    return(value)

  # resolve other variables
  key <- if (!is.null(key)) renv_index_encode(key)
  now <- as.integer(Sys.time())

  # check for an index entry, and return it if it exists
  # (with no key, this is the index itself)
  item <- renv_index_read(root, scope, key, now, limit)
  if (inherits(item, "error"))
    return(value)

  if (is.null(key) || !is.null(item))
    return(item)

  # one session at a time computes the value for a key, so that sessions
  # which miss together compute it once between them: the others wait here,
  # and then find the first one's value in the index. this lock is held for
  # as long as the computation takes, but nothing breaks if another session
  # takes it over meanwhile; the value is only computed twice
  lockfile <- file.path(root, paste(key, "lock", sep = "."))
  renv_scope_lock(lockfile)

  item <- renv_index_read(root, scope, key, now, limit)
  if (inherits(item, "error"))
    return(value)

  if (!is.null(item))
    return(item)

  # otherwise, compute the value; computations can signal 'renv.index.skip'
  # to indicate a partial result which shouldn't be cached (#2350)
  #
  # the index lock is not held here: computing a value can take as long as
  # a repository takes to respond, and sessions reading or computing other
  # entries shouldn't have to wait for that
  skip <- FALSE
  withCallingHandlers(
    force(value),
    renv.index.skip = function(cnd) skip <<- TRUE
  )

  if (skip)
    return(value)

  # otherwise, update the index
  renv_index_set(root, scope, key, value, now, limit)

}

# read the entry for 'key' from the index, or the index itself if 'key' is
# NULL; an error object if the index couldn't be loaded
renv_index_read <- function(root, scope, key, now, limit) {

  lockfile <- file.path(root, "index.lock")
  renv_scope_lock(lockfile)

  index <- tryCatch(renv_index_load(root, scope), error = identity)
  if (inherits(index, "error") || is.null(key))
    return(index)

  renv_index_get(root, scope, index, key, now, limit)

}

renv_index_load <- function(root, scope) {

  filebacked(
    context  = "renv_index_load",
    path     = file.path(root, "index.json"),
    callback = renv_index_load_impl
  )

}

renv_index_load_impl <- function(path) {

  json <- tryCatch(
    withCallingHandlers(
      renv_json_read(path),
      warning = function(w) invokeRestart("muffleWarning")
    ),
    error = identity
  )

  if (inherits(json, "error")) {
    unlink(path)
    return(list())
  }

  json

}

renv_index_get <- function(root, scope, index, key, now, limit) {

  # check for index entry
  entry <- index[[key]]
  if (is.null(entry))
    return(NULL)

  # see if it's expired
  if (renv_index_expired(entry, now, limit))
    return(NULL)

  # check for in-memory cached value; it stands for the data file it was
  # read from, and another session may have replaced the entry since (#2491)
  cached <- the$index[[scope]][[key]]
  if (identical(cached$data, entry$data))
    return(cached$value)

  # otherwise, try to read from disk
  data <- file.path(root, entry$data)
  if (!file.exists(data))
    return(NULL)

  # read data from disk
  value <- readRDS(data)

  # add to in-memory cache
  the$index[[scope]] <-
    the$index[[scope]] %||%
    new.env(parent = emptyenv())

  the$index[[scope]][[key]] <- list(data = entry$data, value = value)

  # return value
  value

}

renv_index_set <- function(root, scope, key, value, now, limit) {

  # force promises
  force(value)

  # files being written here should be shared
  renv_scope_umask("0")

  # write data into index; its name is unique, so this needs no lock
  data <- tempfile("data-", tmpdir = root, fileext = ".rds")
  ensure_parent_directory(data)
  saveRDS(value, file = data, version = 2L)

  # the index may have been updated while the value was being computed, so
  # read it again rather than writing back what was read earlier. it is read
  # from the file itself: the cached copy is trusted for as long as the file's
  # size and time are unchanged, and another session's update can leave both
  # as they were
  lockfile <- file.path(root, "index.lock")
  renv_scope_lock(lockfile)

  path <- file.path(root, "index.json")
  index <- renv_index_load_impl(path)

  # clean up stale entries
  index <- renv_index_clean(root, scope, index, now, limit)

  # add index entry, in place of one another session added in the meantime
  superseded <- index[[key]]$data
  index[[key]] <- list(time = now, data = basename(data))

  # write to tempfile and then copy to minimize risk of collisions
  tempfile <- tempfile(".index-", tmpdir = dirname(path), fileext = ".json")
  renv_json_write(index, file = tempfile)
  renamed <- file.rename(tempfile, path)

  # the entry replaced above is in the index until the rename has worked,
  # so its data has to be there until then too
  if (renamed)
    unlink(file.path(root, superseded))

  # the copy of the index this session cached when it looked for the entry is
  # trusted on the same terms, and the write above can also leave the file's
  # size and time as they were
  renv_filebacked_clear("renv_index_load", path)

  # return value
  value

}

renv_index_encode <- function(key) {
  key <- stringify(key)
  memoize(key, renv_hash_text(key))
}

renv_index_clean <- function(root, scope, index, now, limit) {

  # figure out what cache entries have expired
  ok <- enum_lgl(
    index,
    renv_index_clean_impl,
    root  = root,
    scope = scope,
    index = index,
    now   = now,
    limit = limit
  )

  # return the existing cache entries
  index[ok]

}

renv_index_clean_impl <- function(key, entry, root, scope, index, now, limit) {

  # check if cache entry has expired
  expired <- renv_index_expired(entry, now, limit)
  if (!expired)
    return(TRUE)

  # remove from in-memory cache
  cache <- the$index[[scope]]
  cache[[key]] <- NULL

  # remove from disk
  unlink(file.path(root, entry$data), force = TRUE)

  FALSE

}

renv_index_expired <- function(entry, now, limit) {
  now - entry$time >= limit
}

renv_index_enabled <- function(scope, key) {
  getOption("renv.index.enabled", default = TRUE)
}

renv_index_writable <- function(root) {
  memoize(
    key   = root,
    value = unname(file.access(root, 7L) == 0L)
  )
}

