
scope <- renv_id_generate()

counter <- (function() {

  .count <- 0L

  list(
    increment = function() .count <<- .count + 1L,
    get = function() .count,
    reset = function() .count <<- 0L
  )

})()

test_that("an index value is computed only once", {

  counter$reset()
  key <- renv_id_generate()

  index(
    scope = scope,
    key   = key,
    value = counter$increment()
  )

  expect_equal(counter$get(), 1L)

  index(
    scope = scope,
    key   = key,
    value = counter$increment()
  )

  expect_equal(counter$get(), 1L)

})

test_that("a timeout of 0 forces index to be re-computed", {

  counter$reset()
  key <- renv_id_generate()

  index(
    scope = scope,
    key   = key,
    value = counter$increment()
  )

  expect_equal(counter$get(), 1L)

  index(
    scope = scope,
    key   = key,
    value = counter$increment(),
    limit = 0L
  )

  expect_equal(counter$get(), 2L)

})

test_that("other processes can use the index", {

  path <- renv_scope_tempfile("renv-index-")
  ensure_directory(path)
  renv_scope_envvars(RENV_PATHS_INDEX = path)

  key <- renv_id_generate()

  index(
    scope = scope,
    key   = key,
    value = TRUE
  )

  script <- renv_test_code({
    indexed <- renv:::index(scope, key, value)
    writeLines(as.character(indexed))
  }, list(scope = scope, key = key, value = FALSE))

  output <- local({
    renv_system_exec(
      command = R(),
      args    = c("--vanilla", "-s", "-f", shQuote(script)),
      action  = "testing renv index",
      quiet   = FALSE
    )
  })

  expect_equal(output, "TRUE")

})

test_that("a corrupt index is cleared and remade", {

  counter$reset()
  key <- renv_id_generate()

  index(
    scope = scope,
    key   = key,
    value = counter$increment()
  )

  path <- renv_paths_index(scope, "index.json")
  expect_true(file.exists(path))
  expect_equal(counter$get(), 1L)

  writeLines("BARF!", con = path)
  contents <- readLines(path)
  expect_true(identical(contents, "BARF!"))

  index(
    scope = scope,
    key   = key,
    value = counter$increment()
  )

  contents <- readLines(path)
  expect_false(identical(contents, "BARF!"))
  expect_equal(counter$get(), 2L)

})

test_that("the available packages index is updated and cleaned", {

  scope <- "available-packages"

  path <- renv_scope_tempfile("renv-index-")
  ensure_directory(path)
  renv_scope_envvars(RENV_PATHS_INDEX = path)

  renv_tests_scope()

  # request available packages
  db <- available_packages(type = "source")

  # check that an index entry was created
  idx <- index(scope)
  expect_length(idx, 1L)

  # check that we have two files in the index path
  root <- renv_paths_index(scope)
  files <- list.files(root)
  expect_length(files, 2L)

})

test_that("values signaling 'renv.index.skip' are not indexed", {

  counter$reset()
  key <- renv_id_generate()

  value <- index(
    scope = scope,
    key   = key,
    value = {
      counter$increment()
      renv_condition_signal("renv.index.skip")
      "partial"
    }
  )

  # the value is still returned as-is
  expect_equal(value, "partial")
  expect_equal(counter$get(), 1L)

  # but it wasn't cached, so the next call re-computes
  index(
    scope = scope,
    key   = key,
    value = counter$increment()
  )

  expect_equal(counter$get(), 2L)

})

test_that("the index lock is not held while a value is computed", {

  key <- renv_id_generate()
  lockfile <- renv_paths_index(scope, "index.lock")

  locked <- NA
  index(
    scope = scope,
    key   = key,
    value = locked <- file.exists(lockfile)
  )

  expect_false(locked)

})

# report file times as a filesystem with coarse timestamps would, so that
# versions of a file written close together can't be told apart by time
renv_test_coarse_file_times <- function(scope = parent.frame()) {

  info <- get("renv_file_info", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_file_info",
    replacement = function(paths, extra_cols = FALSE) {
      result <- info(paths, extra_cols = extra_cols)
      hours <- floor(as.numeric(result$mtime) / 3600)
      result$mtime <- as.POSIXct(hours * 3600, origin = "1970-01-01")
      result
    },
    scope       = scope
  )

}

test_that("an index changed by another session is read again before it is updated", {

  path <- renv_scope_tempfile("renv-index-")
  ensure_directory(path)
  renv_scope_envvars(RENV_PATHS_INDEX = path)
  renv_test_coarse_file_times()

  # index a value, and look it up, so that this session has the index cached
  key <- renv_id_generate()
  index(scope = scope, key = key, value = "ours")
  index(scope = scope, key = key, value = "unused")

  # another session replaces that entry; the index file keeps its size, and
  # (as reported here) its time
  root <- renv_paths_index(scope)
  json <- file.path(root, "index.json")
  id <- renv_index_encode(key)

  entries <- renv_json_read(json)
  old <- entries[[id]]$data
  new <- sub("^data-", "peer-", old)
  saveRDS("theirs", file = file.path(root, new))
  unlink(file.path(root, old))

  size <- file.size(json)
  entries[[id]]$data <- new
  renv_json_write(entries, file = json)
  expect_equal(file.size(json), size)

  # indexing another value keeps that session's entry
  index(scope = scope, key = renv_id_generate(), value = "other")

  entries <- renv_json_read(json)
  expect_equal(entries[[id]]$data, new)

})

test_that("a session waiting on another's computation uses its result", {

  path <- renv_scope_tempfile("renv-index-")
  ensure_directory(path)
  renv_scope_envvars(RENV_PATHS_INDEX = path)

  counter$reset()
  key <- renv_id_generate()

  # stand in for a session that holds the lock on this key when we ask for
  # it, and has indexed the value by the time we're given it
  acquire <- get("renv_lock_acquire", envir = asNamespace("renv"))
  waited <- FALSE
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_lock_acquire",
    replacement = function(path) {
      if (!waited && basename(path) != "index.lock") {
        waited <<- TRUE
        index(scope = scope, key = key, value = "theirs")
      }
      acquire(path)
    }
  )

  value <- index(
    scope = scope,
    key   = key,
    value = counter$increment()
  )

  expect_true(waited)
  expect_equal(value, "theirs")
  expect_equal(counter$get(), 0L)

})

test_that("an entry indexed while its value was being computed is replaced", {

  path <- renv_scope_tempfile("renv-index-")
  ensure_directory(path)
  renv_scope_envvars(RENV_PATHS_INDEX = path)

  key <- renv_id_generate()

  # the two versions of the index written below can't be told apart by time
  renv_test_coarse_file_times()

  # the inner call stands in for another session indexing the same key
  index(
    scope = scope,
    key   = key,
    value = {
      index(scope = scope, key = key, value = "theirs")
      "ours"
    }
  )

  expect_equal(index(scope = scope, key = key, value = "unused"), "ours")

  files <- list.files(renv_paths_index(scope), pattern = "^data-")
  expect_length(files, 1L)

})

test_that("an entry replaced by another session is read again", {

  path <- renv_scope_tempfile("renv-index-")
  ensure_directory(path)
  renv_scope_envvars(RENV_PATHS_INDEX = path)

  # index a value, and look it up, so that this session holds it in memory
  key <- renv_id_generate()
  index(scope = scope, key = key, value = "ours")
  expect_equal(index(scope = scope, key = key, value = "unused"), "ours")

  # another session replaces that entry; its data file has a longer name,
  # so the index file changes size and is seen to have changed
  root <- renv_paths_index(scope)
  json <- file.path(root, "index.json")
  id <- renv_index_encode(key)

  entries <- renv_json_read(json)
  old <- entries[[id]]$data
  new <- paste("peer", old, sep = "-")
  saveRDS("theirs", file = file.path(root, new))
  unlink(file.path(root, old))

  entries[[id]]$data <- new
  renv_json_write(entries, file = json)

  expect_equal(index(scope = scope, key = key, value = "unused"), "theirs")

})
