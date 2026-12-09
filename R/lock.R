
the$lock_registry <- new.env(parent = emptyenv())

renv_lock_acquire <- function(path) {

  # normalize path
  path <- renv_lock_path(path)
  dlog("lock", "%s [acquiring lock]", renv_path_pretty(path))

  # if we already have this lock, increment our counter
  count <- the$lock_registry[[path]] %||% 0L
  if (count > 0L) {
    the$lock_registry[[path]] <- count + 1L
    return(TRUE)
  }

  # make sure parent directory exists
  ensure_parent_directory(path)

  # suppress warnings in this scope
  renv_scope_options(warn = -1L)

  # loop until we acquire the lock
  #
  # note that contention is reported by the return value rather than by a
  # signalled condition, so the retry has to be driven by that return value.
  # wrapping this in tryCatch() would also swallow the error signalled by
  # setTimeLimit(), leaving callers with no way to bound the wait.
  # https://github.com/rstudio/renv/issues/2358
  attempts <- 0L
  hopeless <- 0L
  repeat {

    status <- renv_lock_acquire_impl(path)
    if (status$acquired)
      break

    # ordinary contention and a lock path we simply cannot write to are
    # reported identically -- dir.create() just returns FALSE -- so check once
    # a second whether retrying could succeed, and give up once several
    # checks in a row say it couldn't
    attempts <- attempts + 1L
    if (attempts %% 5L == 0L) {
      stuck <- status$blocked || !renv_lock_writable(path)
      hopeless <- if (stuck) hopeless + 1L else 0L
      if (hopeless >= 3L)
        renv_lock_acquire_abort(path, status$reason)
    }

    # most locks are held for milliseconds, so after five seconds say what
    # we're waiting for: a lock left by a session that was killed can be
    # waited on for as long as an hour
    if (attempts == 25L)
      renv_lock_acquire_waiting(path)

    Sys.sleep(0.2)

  }

  # mark this path as locked by us
  the$lock_registry[[path]] <- 1L

  # TRUE to mark successful lock
  dlog("lock", "%s [lock acquired]", renv_path_pretty(path))
  TRUE

}

# check whether we could create a lock at 'path' at all. used to tell ordinary
# contention -- someone else holds the lock, so waiting is the right thing --
# apart from a lock path we have no hope of writing to, where waiting is a hang.
renv_lock_writable <- function(path) {

  # the probe name is unique to this process, so (unlike the lock itself) a
  # failure to create it can never be blamed on another process
  probe <- sprintf("%s.probe-%i", path, Sys.getpid())

  unlink(probe, recursive = TRUE, force = TRUE)
  created <- dir.create(probe, mode = "0755", showWarnings = FALSE)
  unlink(probe, recursive = TRUE, force = TRUE)

  created

}

# written straight to stderr, not with writef() or caution(): renv turns both
# off in places where it takes a lock (when a project is loaded quietly, or
# while it checks at startup whether the project is synchronized), and a
# session would then give no sign of why it has stopped.
#
# the process named took the lock, and needn't hold it still: the lock might
# have been left behind by a session that was killed
renv_lock_acquire_waiting <- function(path) {

  owner <- renv_lock_owner_read(path)
  local <- identical(owner$host, renv_platform_nodename())

  taker <- if (is.null(owner))
    ""
  else if (local)
    sprintf(", taken by process %i", owner$pid)
  else
    sprintf(", taken by process %i on %s", owner$pid, owner$host)

  fmt <- "- Waiting for the lock at %s%s."
  writeLines(sprintf(fmt, renv_path_pretty(path), taker), con = stderr())

}

renv_lock_acquire_abort <- function(path, reason) {

  message <- sprintf("renv failed to acquire the lock at %s", renv_path_pretty(path))

  body <- c(
    if (length(reason)) paste("-", reason),
    "- renv requires write access to this path to synchronize concurrent sessions."
  )

  abort(message, body = body, class = "renv_error_lock_unwritable")

}

# https://rcrowley.org/2010/01/06/things-unix-can-do-atomically.html
renv_lock_acquire_impl <- function(path) {

  # check for an orphaned lock, and try to remove it
  removed <- renv_lock_orphaned(path) && renv_lock_reclaim(path)

  # attempt to create the lock, retaining the warning describing why we
  # couldn't -- it's normally the only thing that explains a failure which
  # isn't just ordinary contention
  reason <- NULL
  created <- withCallingHandlers(
    dir.create(path, mode = "0755"),
    warning = function(cnd) {
      reason <<- conditionMessage(cnd)
      invokeRestart("muffleWarning")
    }
  )

  # if we created the lock, record its owner so that other processes can
  # tell whether the lock is still held by a live process on this machine
  if (created) {
    renv_lock_share(path)
    renv_lock_owner_write(path)
  }

  # a stale lock we could not remove, or a non-directory entry at the lock
  # path, cannot be resolved by retrying even when the parent is writable
  info <- renv_file_info(path)
  blocked <- !created &&
    renv_file_exists(path) &&
    (removed || !identical(info$isdir, TRUE))

  list(acquired = created, reason = reason, blocked = blocked)

}

# remove the orphaned lock at 'path', returning TRUE if we tried to. two
# sessions can both find a lock orphaned; if one removes it and creates its
# own before the other acts, the other would remove that live lock (#2482).
# so a lock is only removed while holding a second lock (a guard), and only
# if it is still orphaned then
renv_lock_reclaim <- function(path) {

  # a guard is held only for a moment, so an old one was left behind by a
  # session that exited while holding it; remove it, so that the next
  # attempt can take it
  guard <- paste(path, "reclaim", sep = ".")
  if (!dir.create(guard, mode = "0755", showWarnings = FALSE)) {
    if (renv_lock_orphaned(guard))
      unlink(guard, recursive = TRUE, force = TRUE)
    return(FALSE)
  }

  defer(unlink(guard, recursive = TRUE, force = TRUE))

  # look at the owner before the last check, not after it: the less that
  # happens between that check and the removal, the less chance that the
  # lock removed is one that was released and taken again in between
  owner <- renv_lock_owner_read(path)
  running <- renv_lock_owner_running(owner)

  if (!renv_lock_orphaned(path))
    return(FALSE)

  dlog("lock", "%s: removing orphaned lock", path)
  unlink(path, recursive = TRUE, force = TRUE)

  if (running)
    renv_lock_reclaim_report(path, owner)

  TRUE

}

# say so when the lock just removed was taken by a process that is still
# running: it might be using the lock still, and nothing else tells either
# session that the lock has changed hands (#2492). written straight to
# stderr, for the reason given at renv_lock_acquire_waiting()
renv_lock_reclaim_report <- function(path, owner) {
  fmt <- "- Taking over the lock at %s from process %i, which is still running."
  writeLines(sprintf(fmt, renv_path_pretty(path), owner$pid), con = stderr())
}

# let whoever can write to the directory a lock is in write to the lock too.
# a lock left by a session that was killed is removed by the next session to
# want it, which might run as another user (a shared cache or index): they can
# only remove the lock once they've removed the owner record inside it, and
# for that they need write access to the lock itself.
#
# this is done before the owner record is written, so that a session killed in
# between leaves an empty lock, which needs no such access to remove
renv_lock_share <- function(path) {

  # on Windows, a directory inherits its parent's permissions already
  if (renv_platform_windows())
    return(FALSE)

  mode <- file.mode(dirname(path))
  Sys.chmod(path, mode = mode, use_umask = FALSE)

}

# record the host + process that owns a lock, so that renv_lock_orphaned()
# can check whether the owning process is still alive rather than relying
# solely on the lock's timestamp
renv_lock_owner_write <- function(path) {

  contents <- c(
    sprintf("Host: %s", renv_platform_nodename()),
    sprintf("Pid: %i", Sys.getpid())
  )

  owner <- file.path(path, "owner")
  catchall(writeLines(contents, con = owner))

  # whoever can read the lock has to be able to read this record: a session
  # that can't would take the lock for abandoned while its owner is still
  # running. the umask alone decides that otherwise (077 hides it from
  # every other user)
  mode <- file.mode(path) & as.octmode("644")
  catchall(Sys.chmod(owner, mode = mode, use_umask = FALSE))

}

# catch() for the checks made on each attempt to take a lock. a caller can
# bound its wait with setTimeLimit(), and the error R signals for that must
# not be raised in here: it has no class of its own, so it would be taken for
# a failure of 'expr', and R drops a limit once it has signalled it, so
# nothing would bound the wait from then on (#2486). R checks time limits
# where it checks for interrupts, so it signals the error just after this
# instead
renv_lock_catch <- function(expr) {
  suspendInterrupts(catch(expr))
}

renv_lock_owner_read <- function(path) {

  owner <- file.path(path, "owner")
  if (!file.exists(owner))
    return(NULL)

  props <- renv_lock_catch(renv_properties_read(owner))
  if (inherits(props, "error"))
    return(NULL)

  host <- props[["Host"]]
  pid <- suppressWarnings(as.integer(props[["Pid"]]))
  if (is.null(host) || length(pid) != 1L || is.na(pid))
    return(NULL)

  list(host = host, pid = pid)

}

renv_lock_release <- function(path) {

  # normalize path
  path <- renv_lock_path(path)

  # decrement our lock count
  count <- the$lock_registry[[path]] <- the$lock_registry[[path]] - 1L

  # remove the lock if we have no more locks
  if (count == 0L) {
    dlog("lock", "%s [lock released]", renv_path_pretty(path))
    renv_lock_release_impl(path)
  }

}

renv_lock_release_impl <- function(path) {
  renv_lock_remove(path)
  remaining <- intersect(path, ls(envir = the$lock_registry, all.names = TRUE))
  rm(list = remaining, envir = the$lock_registry)
}

# remove locks this process took, unless they've changed hands: a lock held
# for longer than its timeout can be taken over by another session, and
# removing the path then would remove that session's lock
renv_lock_remove <- function(paths) {

  for (path in paths) {
    if (renv_lock_mine(path))
      unlink(path, recursive = TRUE, force = TRUE)
  }

}

# whether a lock this process took is still its own. a lock with no owner
# record counts: the record is only written on a best-effort basis
renv_lock_mine <- function(path) {

  owner <- renv_lock_owner_read(path)
  is.null(owner) || (
    identical(owner$host, renv_platform_nodename()) &&
    identical(owner$pid, Sys.getpid())
  )

}

# mark the locks this process holds as still in use, by updating their times.
# a lock's age is what tells other sessions that it was abandoned (see
# renv_lock_orphaned()), and it is otherwise measured from when the lock was
# taken. so work that can hold a lock for a long time calls this as it goes,
# and only a holder that has stopped making progress loses its lock (#2492)
renv_lock_refresh <- function() {

  locks <- ls(envir = the$lock_registry, all.names = TRUE)
  for (lock in locks) {
    if (renv_lock_mine(lock))
      Sys.setFileTime(lock, Sys.time())
  }

}

renv_lock_orphaned <- function(path) {

  timeout <- getOption("renv.lock.timeout", default = 60L)
  if (timeout <= 0L)
    return(TRUE)

  info <- renv_file_info(path)
  if (is.na(info$isdir))
    return(FALSE)

  # a lock whose owner is still running on this host is given much longer, so
  # that a slow holder doesn't have its lock taken between one call to
  # renv_lock_refresh() and the next. it isn't given forever: process ids are
  # reused, so a running process with the owner's id needn't be the owner
  # (#2479).
  owner <- renv_lock_owner_read(path)
  if (renv_lock_owner_running(owner))
    timeout <- timeout * 60

  diff <- difftime(Sys.time(), info$mtime, units = "secs")
  diff >= timeout

}

# whether a lock's owner record names another process that is running on this
# machine. this process doesn't count: had it taken the lock, it wouldn't be
# waiting for it, so its id in the record is one that was reused.
#
# NOTE: only a *positive* liveness result is trusted. renv_process_exists() can
# report FALSE for a live process we don't have permission to inspect (for
# example, another user's process on a shared machine), so a lock is never
# treated as orphaned sooner because its owner looks dead.
renv_lock_owner_running <- function(owner) {

  if (is.null(owner) || !identical(owner$host, renv_platform_nodename()))
    return(FALSE)

  if (owner$pid == Sys.getpid())
    return(FALSE)

  alive <- renv_lock_catch(renv_process_exists(owner$pid))
  isTRUE(alive)

}

renv_lock_unload <- function() {
  locks <- ls(envir = the$lock_registry, all.names = TRUE)
  renv_lock_remove(locks)
}

renv_lock_path <- function(path) {

  file.path(
    renv_path_normalize(dirname(path), mustWork = TRUE),
    basename(path)
  )

}
