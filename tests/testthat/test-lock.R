
test_that("locks can be acquired, released", {

  skip_on_cran()

  renv_scope_options(renv.config.locking.enabled = TRUE)
  path <- renv_lock_path(renv_scope_tempfile())

  renv_lock_acquire(path)
  expect_true(file.exists(path))

  renv_lock_release(path)
  expect_false(file.exists(path))

})

test_that("scoped locks are released appropriately", {

  skip_on_cran()

  renv_scope_options(renv.config.locking.enabled = TRUE)
  path <- renv_lock_path(renv_scope_tempfile())

  local({
    renv_scope_lock(path)
    expect_true(file.exists(path))
  })

  expect_false(file.exists(path))

})

test_that("we can recursively acquire locks", {

  skip_on_cran()

  renv_scope_options(renv.config.locking.enabled = TRUE)
  path <- renv_lock_path(renv_scope_tempfile())

  local({

    renv_scope_lock(path)
    expect_true(file.exists(path))

    local({
      renv_scope_lock(path)
      expect_true(file.exists(path))
    })

    expect_true(file.exists(path))

  })

  expect_false(file.exists(path))

})

test_that("other processes cannot lock our owned locks", {

  skip_on_cran()

  skip_if(
    is.null(formals(system2)[["timeout"]]),
    "system2() lacks the timeout argument"
  )

  renv_scope_options(renv.config.locking.enabled = TRUE)
  path <- renv_lock_path(renv_scope_tempfile())

  renv_lock_acquire(path)

  script <- renv_test_code(
    {
      preamble
      print(renv:::renv_lock_acquire(path))
    },
    list(preamble = renv_tests_child_preamble(), path = path)
  )

  args <- c("--vanilla", "-s", "-f", shQuote(script))
  output <- suppressWarnings(
    system2(R(), args, stdout = FALSE, stderr = FALSE, timeout = 5L)
  )

  expect_equal(output, 124L)

})

test_that("lock acquisition backs off, and remains interruptible", {

  skip_on_cran()

  skip_if(
    is.null(formals(system2)[["timeout"]]),
    "system2() lacks the timeout argument"
  )

  # a lock held by this process, which the child will never manage to acquire.
  # it has an owner record, as every lock a session meets in practice does;
  # checking the owner is where the limit used to be lost (#2486)
  path <- renv_lock_path(renv_scope_tempfile())
  dir.create(path)
  renv_lock_owner_write(path)

  result <- renv_scope_tempfile(fileext = ".rds")
  limit <- 2
  script <- renv_test_code(
    {
      preamble
      options(renv.config.locking.enabled = TRUE)
      options(renv.lock.timeout = 1e6)
      timing <- system.time(
        tryCatch({
          setTimeLimit(elapsed = limit, transient = TRUE)
          renv:::renv_lock_acquire(path)
        }, error = function(cnd) NULL)
      )
      setTimeLimit()
      saveRDS(timing, result)
    },
    list(
      preamble = renv_tests_child_preamble(),
      path     = path,
      limit    = limit,
      result   = result
    )
  )

  args <- c("--vanilla", "-s", "-f", shQuote(script))
  status <- suppressWarnings(
    system2(R(), args, stdout = FALSE, stderr = FALSE, timeout = 10L)
  )

  expect_equal(status, 0L)
  expect_true(file.exists(result))
  if (!file.exists(result))
    return()

  timing <- readRDS(result)

  # the loop has to sleep between attempts, so it should use almost no CPU, and
  # it has to let setTimeLimit()'s condition through rather than treating it as
  # one more reason to retry. previously it did neither. (#2358)
  cpu <- timing[["user.self"]] + timing[["sys.self"]]
  expect_lt(cpu, limit / 4)
  expect_lt(timing[["elapsed"]], limit * 5)

})

test_that("an unremovable lock fails rather than hanging", {

  skip_on_cran()
  skip_on_os("windows")

  skip_if(
    is.null(formals(system2)[["timeout"]]),
    "system2() lacks the timeout argument"
  )

  # root ignores the directory permissions we rely on here
  skip_if(
    identical(Sys.info()[["effective_user"]], "root"),
    "running as root"
  )

  renv_scope_options(renv.config.locking.enabled = TRUE)

  parent <- renv_scope_tempfile("renv-lock-parent-")
  ensure_directory(parent)

  # leave a stale lock in a read-only parent, so it cannot be removed
  path <- file.path(parent, "lock")
  dir.create(path)
  Sys.chmod(parent, mode = "0555")
  defer(Sys.chmod(parent, mode = "0755"))

  result <- renv_scope_tempfile(fileext = ".rds")
  script <- renv_test_code(
    {
      preamble
      options(renv.config.locking.enabled = TRUE)
      options(renv.lock.timeout = -1L)
      cnd <- tryCatch(
        renv:::renv_lock_acquire(path),
        renv_error_lock_unwritable = function(cnd) cnd
      )
      saveRDS(cnd, result)
    },
    list(preamble = renv_tests_child_preamble(), path = path, result = result)
  )

  args <- c("--vanilla", "-s", "-f", shQuote(script))
  status <- suppressWarnings(
    system2(R(), args, stdout = FALSE, stderr = FALSE, timeout = 15L)
  )

  expect_equal(status, 0L)
  expect_true(file.exists(result))
  if (!file.exists(result))
    return()

  cnd <- readRDS(result)
  expect_s3_class(cnd, "renv_error_lock_unwritable")
  expect_length(cnd$meta$body, 2L)
  expect_true(file.exists(path))

})

test_that("transient writability failures are retried", {

  skip_on_cran()

  path <- renv_lock_path(renv_scope_tempfile())
  attempts <- 0L
  probes <- 0L

  local_mocked_bindings(
    renv_lock_acquire_impl = function(path) {
      attempts <<- attempts + 1L
      if (attempts <= 9L)
        return(list(acquired = FALSE, reason = "transient", blocked = FALSE))
      dir.create(path)
      list(acquired = TRUE, reason = NULL, blocked = FALSE)
    },
    renv_lock_writable = function(path) {
      probes <<- probes + 1L
      FALSE
    }
  )

  expect_true(renv_lock_acquire(path))
  expect_equal(probes, 1L)
  renv_lock_release(path)

})

test_that("a file at the lock path fails rather than hanging", {

  skip_on_cran()

  path <- renv_lock_path(renv_scope_tempfile("renv-lock-"))
  file.create(path)

  expect_error(renv_lock_acquire(path), class = "renv_error_lock_unwritable")

})

test_that("locks are released on process exit", {

  skip_on_cran()

  renv_scope_options(renv.config.locking.enabled = TRUE)
  path <- renv_lock_path(renv_scope_tempfile())

  code <- expr({
    renv_lock_acquire(!!path)
    stopifnot(file.exists(!!path))
  })

  args <- c("--vanilla", "-s", "-e", shQuote(stringify(code)))
  status <- suppressWarnings(
    system2(R(), args, stdout = FALSE, stderr = FALSE, timeout = 5L)
  )

  expect_equal(status, 1L)
  expect_false(file.exists(path))

})


test_that("old locks are considered 'orphaned'", {

  skip_on_cran()

  renv_scope_options(renv.config.locking.enabled = TRUE)

  path <- renv_lock_path(renv_scope_tempfile())

  renv_scope_options(renv.lock.timeout = -1L)
  renv_lock_acquire(path)

  expect_true(renv_lock_orphaned(path))
  expect_true(file.exists(path))

  script <- renv_test_code({
    options(renv.config.locking.enabled = TRUE)
    options(renv.lock.timeout = -1L)
    stopifnot(renv:::renv_lock_acquire(path))
    stopifnot(file.exists(path))
  }, list(path = path))

  output <- renv_system_exec(
    command = R(),
    args    = c("--vanilla", "-s", "-f", shQuote(script)),
    action  = "checking for orphaned locks",
  )

  expect_false(file.exists(path))

})

# create a stale lock at a new path, with no owner record
renv_test_orphaned_lock <- function(scope = parent.frame()) {
  path <- renv_lock_path(renv_scope_tempfile("renv-lock-", scope = scope))
  dir.create(path)
  Sys.setFileTime(path, Sys.time() - 3600)
  path
}

# https://github.com/rstudio/renv/issues/2482
test_that("an orphaned lock is checked again before it is removed", {

  skip_on_cran()

  renv_scope_options(renv.lock.timeout = 60L)
  path <- renv_test_orphaned_lock()
  marker <- file.path(path, "marker")

  # just after we find the lock orphaned, another session removes it and
  # takes the lock itself
  calls <- 0L
  orphaned <- get("renv_lock_orphaned", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_lock_orphaned",
    replacement = function(path) {
      result <- orphaned(path)
      calls <<- calls + 1L
      if (calls == 1L) {
        unlink(path, recursive = TRUE)
        dir.create(path)
        file.create(marker)
      }
      result
    }
  )

  status <- renv_lock_acquire_impl(path)
  expect_false(status$acquired)
  expect_false(status$blocked)
  expect_true(file.exists(marker))

})

test_that("an orphaned lock is left alone while another session reclaims it", {

  skip_on_cran()

  renv_scope_options(renv.lock.timeout = 60L)
  path <- renv_test_orphaned_lock()

  # another session holds the guard
  guard <- paste(path, "reclaim", sep = ".")
  dir.create(guard)

  status <- renv_lock_acquire_impl(path)
  expect_false(status$acquired)
  expect_false(status$blocked)
  expect_true(dir.exists(guard))

  # that session exited without releasing the guard; the stale guard is
  # removed, and the next attempt takes the lock
  Sys.setFileTime(guard, Sys.time() - 3600)

  status <- renv_lock_acquire_impl(path)
  expect_false(status$acquired)
  expect_false(status$blocked)

  status <- renv_lock_acquire_impl(path)
  expect_true(status$acquired)
  expect_false(dir.exists(guard))

})

# create a lock of the given age (in seconds), owned by process 'pid' on this host
renv_test_owned_lock <- function(pid, age, scope = parent.frame()) {

  path <- renv_lock_path(renv_scope_tempfile(scope = scope))
  dir.create(path)

  contents <- c(
    sprintf("Host: %s", renv_platform_nodename()),
    sprintf("Pid: %i", pid)
  )

  writeLines(contents, con = file.path(path, "owner"))
  Sys.setFileTime(path, Sys.time() - age)
  path

}

test_that("a lock held by a running process is given longer, but not forever", {

  skip_on_cran()

  renv_scope_options(renv.lock.timeout = 60L)

  # stand in for another running process
  pid <- Sys.getpid() + 1L
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_process_exists",
    replacement = function(pid) TRUE
  )

  # older than the timeout, but its owner is running
  path <- renv_test_owned_lock(pid, age = 600)
  expect_false(renv_lock_orphaned(path))

  # old enough that the process with the owner's id needn't be the owner (#2479)
  path <- renv_test_owned_lock(pid, age = 2 * 3600)
  expect_true(renv_lock_orphaned(path))

})

# run R code for the given number of seconds; R checks its time limits as it
# evaluates code
renv_test_spin <- function(seconds) {
  start <- Sys.time()
  while (difftime(Sys.time(), start, units = "secs") < seconds)
    NULL
}

# https://github.com/rstudio/renv/issues/2486
test_that("a time limit that passes while a lock's owner is checked isn't lost", {

  skip_on_cran()
  skip_if(getRversion() < "3.5.0", "suspendInterrupts() is not available")

  renv_scope_options(renv.lock.timeout = 60L)
  path <- renv_test_owned_lock(Sys.getpid() + 1L, age = 0)
  defer(setTimeLimit())

  # R's JIT compiler discards an error raised while it compiles a function, so
  # a limit that passes just then is lost whatever renv does
  jit <- compiler::enableJIT(0L)
  defer(compiler::enableJIT(jit))

  # the limit passes while the owner record is read
  local({

    renv_scope_binding(
      envir       = asNamespace("renv"),
      symbol      = "renv_properties_read",
      replacement = function(...) {
        setTimeLimit(elapsed = 0.1)
        renv_test_spin(0.3)
        list()
      }
    )

    expect_error({
      renv_lock_orphaned(path)
      renv_test_spin(0.3)
    })

  })

  # and while the process that owns the lock is looked up
  local({

    renv_scope_binding(
      envir       = asNamespace("renv"),
      symbol      = "renv_process_exists",
      replacement = function(pid) {
        setTimeLimit(elapsed = 0.1)
        renv_test_spin(0.3)
        TRUE
      }
    )

    expect_error({
      renv_lock_orphaned(path)
      renv_test_spin(0.3)
    })

  })

})

# https://github.com/rstudio/renv/issues/2492
test_that("a session can mark the locks it holds as still in use", {

  skip_on_cran()

  path <- renv_lock_path(renv_scope_tempfile("renv-lock-"))
  renv_lock_acquire(path)
  defer(renv_lock_release(path))

  Sys.setFileTime(path, Sys.time() - 7200)
  renv_lock_refresh()

  age <- difftime(Sys.time(), file.mtime(path), units = "secs")
  expect_lt(as.numeric(age), 60)

  # another session decides that our lock was abandoned, and takes it; that
  # lock isn't ours to keep alive
  contents <- c(
    sprintf("Host: %s", renv_platform_nodename()),
    sprintf("Pid: %i", Sys.getpid() + 1L)
  )
  writeLines(contents, con = file.path(path, "owner"))

  Sys.setFileTime(path, Sys.time() - 7200)
  renv_lock_refresh()

  age <- difftime(Sys.time(), file.mtime(path), units = "secs")
  expect_gt(as.numeric(age), 3600)

})

# https://github.com/rstudio/renv/issues/2492
test_that("installing packages keeps this session's locks from being taken over", {

  skip_on_cran()

  renv_tests_scope()

  path <- renv_lock_path(renv_scope_tempfile("renv-lock-"))
  renv_lock_acquire(path)
  defer(renv_lock_release(path))

  # rebuild, so that the package is installed by a worker whatever the cache has
  Sys.setFileTime(path, Sys.time() - 7200)
  install("bread", rebuild = TRUE)

  age <- difftime(Sys.time(), file.mtime(path), units = "secs")
  expect_lt(as.numeric(age), 60)

})

# https://github.com/rstudio/renv/issues/2492
test_that("a session that takes a lock from a running process says so", {

  skip_on_cran()

  renv_scope_options(renv.lock.timeout = 60L)

  # the message is needed most where renv's other output is turned off
  renv_scope_options(renv.verbose = FALSE)
  renv_scope_caution(FALSE)

  # stand in for another running process
  pid <- Sys.getpid() + 1L
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_process_exists",
    replacement = function(pid) TRUE
  )

  path <- renv_test_owned_lock(pid, age = 2 * 3600)
  output <- capture.output(invisible(renv_lock_acquire(path)), type = "message")
  renv_lock_release(path)

  expect_match(output, basename(path), fixed = TRUE)
  expect_match(output, sprintf("from process %i, which is still running.", pid), fixed = TRUE)

  # a lock that was left behind is taken without comment
  path <- renv_test_orphaned_lock()
  output <- capture.output(invisible(renv_lock_acquire(path)), type = "message")
  renv_lock_release(path)

  expect_length(output, 0L)

  # as is one whose owner record was only partly written
  path <- renv_test_orphaned_lock()
  writeLines(sprintf("Host: %s", renv_platform_nodename()), con = file.path(path, "owner"))
  Sys.setFileTime(path, Sys.time() - 3600)

  output <- capture.output(invisible(renv_lock_acquire(path)), type = "message")
  renv_lock_release(path)

  expect_length(output, 0L)

})

test_that("a session waiting for a lock says who took it", {

  skip_on_cran()

  # the message is needed most where renv's other output is turned off
  renv_scope_options(renv.verbose = FALSE)
  renv_scope_caution(FALSE)

  pid <- Sys.getpid() + 1L
  path <- renv_test_owned_lock(pid, age = 0)

  output <- capture.output(renv_lock_acquire_waiting(path), type = "message")
  expect_match(output, basename(path), fixed = TRUE)
  expect_match(output, sprintf("taken by process %i.", pid), fixed = TRUE)

  # a lock taken on another machine names that machine
  owner <- c("Host: elsewhere", sprintf("Pid: %i", pid))
  writeLines(owner, con = file.path(path, "owner"))

  output <- capture.output(renv_lock_acquire_waiting(path), type = "message")
  expected <- sprintf("taken by process %i on elsewhere.", pid)
  expect_match(output, expected, fixed = TRUE)

  # and a lock without an owner record is still reported
  unlink(file.path(path, "owner"))

  output <- capture.output(renv_lock_acquire_waiting(path), type = "message")
  expect_match(output, basename(path), fixed = TRUE)
  expect_no_match(output, "taken by")

})

test_that("releasing a lock that another session took over leaves it alone", {

  skip_on_cran()

  path <- renv_lock_path(renv_scope_tempfile("renv-lock-"))
  renv_lock_acquire(path)

  # another session decides that our lock was abandoned, and takes it
  unlink(path, recursive = TRUE)
  dir.create(path)

  contents <- c(
    sprintf("Host: %s", renv_platform_nodename()),
    sprintf("Pid: %i", Sys.getpid() + 1L)
  )
  writeLines(contents, con = file.path(path, "owner"))

  renv_lock_release(path)
  expect_true(dir.exists(path))

  # and we no longer count it as ours
  expect_null(the$lock_registry[[path]])

})

test_that("a lock can be written to by whoever can write to its directory", {

  skip_on_cran()
  skip_on_os("windows")

  # another user of a shared directory can only remove a lock left there
  # if they can remove the owner record inside it
  shared <- renv_scope_tempfile("renv-shared-")
  dir.create(shared)
  Sys.chmod(shared, mode = "0777", use_umask = FALSE)

  path <- renv_lock_path(file.path(shared, "lock"))
  renv_lock_acquire(path)
  expect_equal(format(file.mode(path)), "777")
  renv_lock_release(path)

  # and a lock in a directory that isn't shared stays private
  private <- renv_scope_tempfile("renv-private-")
  dir.create(private)
  Sys.chmod(private, mode = "0700", use_umask = FALSE)

  path <- renv_lock_path(file.path(private, "lock"))
  renv_lock_acquire(path)
  expect_equal(format(file.mode(path)), "700")
  renv_lock_release(path)

})

test_that("a lock's owner can be read by whoever can read its directory", {

  skip_on_cran()
  skip_on_os("windows")

  # with this umask, a file is created readable only by its owner; another
  # user couldn't then tell that the lock's owner is still running
  renv_scope_umask("077")

  shared <- renv_scope_tempfile("renv-shared-")
  dir.create(shared)
  Sys.chmod(shared, mode = "0777", use_umask = FALSE)

  path <- renv_lock_path(file.path(shared, "lock"))
  renv_lock_acquire(path)
  expect_equal(format(file.mode(file.path(path, "owner"))), "644")
  renv_lock_release(path)

  # and the owner of a lock in a directory that isn't shared stays private
  private <- renv_scope_tempfile("renv-private-")
  dir.create(private)
  Sys.chmod(private, mode = "0700", use_umask = FALSE)

  path <- renv_lock_path(file.path(private, "lock"))
  renv_lock_acquire(path)
  expect_equal(format(file.mode(file.path(path, "owner"))), "600")
  renv_lock_release(path)

})

test_that("a lock recording this process as its owner falls back to the timeout", {

  skip_on_cran()

  renv_scope_options(renv.lock.timeout = 60L)

  # as when a container is restarted, and R is given the process id it had
  path <- renv_test_owned_lock(Sys.getpid(), age = 30)
  expect_false(renv_lock_orphaned(path))

  path <- renv_test_owned_lock(Sys.getpid(), age = 600)
  expect_true(renv_lock_orphaned(path))

})

test_that("a lock owned by a dead process falls back to the timeout", {

  skip_on_cran()

  renv_scope_options(renv.lock.timeout = 60L)

  path <- renv_lock_path(renv_scope_tempfile())
  dir.create(path)

  # find a pid that isn't currently in use
  deadpid <- 2147483646L
  while (renv_process_exists(deadpid))
    deadpid <- deadpid - 1L

  contents <- c(
    sprintf("Host: %s", renv_platform_nodename()),
    sprintf("Pid: %i", deadpid)
  )
  writeLines(contents, con = file.path(path, "owner"))

  # a dead owner does not make a fresh lock orphaned (we can't distinguish a
  # dead pid from one we lack permission to inspect), but a stale one is
  expect_false(renv_lock_orphaned(path))

  Sys.setFileTime(path, Sys.time() - 3600)
  expect_true(renv_lock_orphaned(path))

})

test_that("a lock owned by another host falls back to the timeout", {

  skip_on_cran()

  renv_scope_options(renv.lock.timeout = 60L)

  path <- renv_lock_path(renv_scope_tempfile())
  dir.create(path)

  contents <- c(
    "Host: some-other-host-that-is-not-us",
    sprintf("Pid: %i", Sys.getpid())
  )
  writeLines(contents, con = file.path(path, "owner"))

  # a fresh lock on another host is not orphaned ...
  expect_false(renv_lock_orphaned(path))

  # ... but a stale one is
  Sys.setFileTime(path, Sys.time() - 3600)
  expect_true(renv_lock_orphaned(path))

})

test_that("multiple renv processes successfully acquire, release locks", {

  skip_on_cran()
  skip_if(getRversion() < "4.0.0")
  skip_on_os("windows")
  skip_on_ci()

  renv_scope_options(renv.config.locking.enabled = TRUE)

  # initialize server
  server <- tryCatch(renv_socket_server(), error = skip)
  defer(close(server$socket))

  # initialize state
  n <- 100
  start <- tempfile("renv-start-")
  lockfile <- renv_lock_path(tempfile("renv-lock-"))

  # initialize shared file
  shared <- renv_scope_tempfile("renv-file-")
  writeLines("0", con = shared)

  # generate runner script
  script <- renv_test_code(

    code = {

      renv:::summon()

      # wait for start file
      wait_until(file.exists, start)

      # helper function
      increment <- function() {
        renv_lock_acquire(lockfile)
        stopifnot(file.exists(lockfile))
        number <- as.integer(readLines(shared))
        writeLines(as.character(number + 1L), con = shared)
        renv_lock_release(lockfile)
        number
      }

      # update shared file with lock acquired
      number <- catch(increment())
      if (inherits(number, "error"))
        number <- -1L

      # notify parent
      conn <- renv_socket_connect(port = port, open = "wb")
      defer(close(conn))
      serialize(number, connection = conn)

      # we're done
      invisible()

    },

    data = list(
      start = start,
      lockfile = lockfile,
      shared = shared,
      port = server$port
    )

  )

  # create start file
  file.create(start)

  # create a bunch of processes that try to update the shared file
  for (i in 1:n) {
    system2(
      command = R(),
      args = c("--vanilla", "-s", "-f", renv_shell_path(script)),
      wait = FALSE
    )
  }

  # wait for all the processes to communicate
  responses <- stack()
  for (i in 1:n) local({
    conn <- renv_socket_accept(server$socket, open = "rb", timeout = 60)
    defer(close(conn))
    responses$push(unserialize(conn))
  })

  # check that the count is correct
  contents <- readLines(shared)
  expect_equal(contents, as.character(n))

  # check that each process saw a unique value
  numbers <- unlist(responses$data())
  expect_equal(sort(numbers), 0:(n - 1))

})
