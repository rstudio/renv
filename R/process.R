
# NOTE: We use 'psnice()' here as R also supports using that
# for process detection on Windows; on all platforms R returns
# NA if you request information about a non-existent process
renv_process_exists <- function(pid) {
  !is.na(psnice(pid))
}

renv_process_kill <- function(pid, signal = 15L) {
  pskill(pid, signal)
}

# The helpers below tell a process apart from a later one given the same
# process id. They run while renv waits for a lock, so they don't catch errors
# broadly: the error setTimeLimit() signals to bound that wait has to reach
# the caller (see renv_lock_acquire()). Anything else that goes wrong makes
# the answer unknown (NA).

# on Linux, what /proc numbers processes against: the kernel's boot id and
# this process's pid namespace. NA if /proc doesn't show this process's own
# view, as when a pid namespace was created without remounting /proc
renv_process_proc_context <- function() {

  if (!renv_platform_linux())
    return(NA_character_)

  self <- Sys.readlink("/proc/self")
  if (!identical(self, as.character(Sys.getpid())))
    return(NA_character_)

  boot <- renv_process_proc_read("/proc/sys/kernel/random/boot_id")
  namespace <- Sys.readlink("/proc/self/ns/pid")
  if (length(boot) != 1L || !nzchar(boot) || !nzchar(namespace))
    return(NA_character_)

  paste(boot, namespace)

}

# on Linux, when the process 'pid' started, in clock ticks since boot; NA if
# that can't be read
renv_process_proc_starttime <- function(pid) {
  path <- sprintf("/proc/%i/stat", as.integer(pid))
  renv_process_stat_starttime(renv_process_proc_read(path))
}

# the start time recorded in a line of /proc/<pid>/stat, in clock ticks since
# boot; NA if the line isn't in that form
renv_process_stat_starttime <- function(stat) {

  if (length(stat) != 1L)
    return(NA_real_)

  # the start time is the 22nd field. the fields are counted from the start
  # of the line, but the second (the command name, in parentheses) can contain
  # spaces, so they're split after it, which makes the 22nd field the 20th.
  # the command name can also hold bytes that aren't valid in this locale, so
  # work with bytes
  rest <- sub(".*\\) ", "", stat, useBytes = TRUE)
  fields <- strsplit(rest, " ", fixed = TRUE, useBytes = TRUE)[[1L]]
  suppressWarnings(as.numeric(fields[20L]))

}

# read a file from /proc; empty if it's missing, which includes the process
# having exited before or while we read it
renv_process_proc_read <- function(path) {

  if (!file.exists(path))
    return(character())

  renv_process_try(readLines(path, warn = FALSE), character())

}

# on Windows and macOS, when the process 'pid' started, in seconds since the
# epoch by this machine's clock; NA if that can't be determined (no such
# process, one we can't inspect, or a tool that's missing or can't be run)
renv_process_started <- function(pid) {

  started <- if (renv_platform_windows())
    renv_process_started_windows(pid)
  else
    renv_process_started_unix(pid)

  if (length(started) != 1L)
    return(NA_real_)

  as.numeric(started)

}

renv_process_started_windows <- function(pid) {

  powershell <- Sys.which("powershell.exe")
  if (!nzchar(powershell))
    return(NA_real_)

  # format with the invariant culture, so the date reads the same whatever
  # the system's regional settings
  script <- sprintf(
    "(Get-Process -Id %i -ErrorAction Stop).StartTime.ToUniversalTime().ToString('yyyy-MM-dd HH:mm:ss.fff', [Globalization.CultureInfo]::InvariantCulture)",
    as.integer(pid)
  )

  args <- c("-NoProfile", "-NonInteractive", "-Command", shQuote(script))
  output <- renv_process_output(powershell, args)
  if (length(output) != 1L)
    return(NA_real_)

  started <- as.POSIXct(output, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC")
  as.numeric(started)

}

renv_process_started_unix <- function(pid) {

  ps <- Sys.which("ps")
  if (!nzchar(ps))
    return(NA_real_)

  # read the clock before ps runs, so a delay between the two can only make
  # the start time we compute earlier, which errs towards keeping the lock
  now <- as.numeric(Sys.time())

  args <- c("-o", "etime=", "-p", as.integer(pid))
  etime <- renv_process_output(ps, args)

  now - renv_process_etime_seconds(etime)

}

# the non-empty lines a command writes to stdout; empty if it can't be run
renv_process_output <- function(command, args) {

  output <- renv_process_try(
    suppressWarnings(
      system2(command, args, stdout = TRUE, stderr = FALSE)
    ),
    character()
  )

  output <- trimws(output)
  output[nzchar(output)]

}

# parse the elapsed time reported by 'ps -o etime=', as [[dd-]hh:]mm:ss;
# NA if it isn't in that form
renv_process_etime_seconds <- function(etime) {

  etime <- trimws(etime[nzchar(trimws(etime))])
  if (length(etime) != 1L)
    return(NA_real_)

  pattern <- "^(?:(\\d+)-)?(?:(\\d+):)?(\\d+):(\\d+)$"
  if (!grepl(pattern, etime, perl = TRUE))
    return(NA_real_)

  parts <- regmatches(etime, regexec(pattern, etime, perl = TRUE))[[1L]][-1L]
  parts <- as.numeric(parts)
  parts[is.na(parts)] <- 0

  sum(parts * c(86400, 3600, 60, 1))

}

# evaluate 'expr', returning 'otherwise' if it signals an error -- except the
# error setTimeLimit() signals, which is passed on
renv_process_try <- function(expr, otherwise) {
  tryCatch(expr, error = function(cnd) {
    if (renv_process_time_limit(cnd))
      stop(cnd)
    otherwise
  })
}

# whether 'cnd' is the error setTimeLimit() signals once a limit is reached
renv_process_time_limit <- function(cnd) {

  limits <- c(
    "reached elapsed time limit",
    "reached CPU time limit",
    "reached session elapsed time limit",
    "reached session CPU time limit"
  )

  messages <- vapply(limits, gettext, character(1L), domain = "R")
  conditionMessage(cnd) %in% messages

}
