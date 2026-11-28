
# NOTE: We use 'psnice()' here as R also supports using that
# for process detection on Windows; on all platforms R returns
# NA if you request information about a non-existent process
renv_process_exists <- function(pid) {
  !is.na(psnice(pid))
}

renv_process_kill <- function(pid, signal = 15L) {
  pskill(pid, signal)
}

# when the process 'pid' started, in seconds since the epoch by this machine's
# clock; NA if that can't be determined (no such process, one we can't
# inspect, or a missing tool). these don't catch errors broadly: they run
# while acquiring a lock, and the error setTimeLimit() signals to bound that
# wait has to reach the caller (see renv_lock_acquire())
renv_process_started <- function(pid) {

  started <- if (renv_platform_windows())
    renv_process_started_windows(pid)
  else if (renv_platform_linux())
    renv_process_started_linux(pid)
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

  output <- suppressWarnings(
    system2(
      command = powershell,
      args    = c("-NoProfile", "-NonInteractive", "-Command", shQuote(script)),
      stdout  = TRUE,
      stderr  = FALSE
    )
  )

  output <- trimws(output[nzchar(trimws(output))])
  if (length(output) != 1L)
    return(NA_real_)

  started <- as.POSIXct(output, format = "%Y-%m-%d %H:%M:%OS", tz = "UTC")
  as.numeric(started)

}

renv_process_started_linux <- function(pid) {

  hz <- renv_process_clock_ticks()
  if (is.na(hz))
    return(NA_real_)

  stat <- renv_process_proc_read(sprintf("/proc/%i/stat", as.integer(pid)))
  ticks <- renv_process_stat_starttime(stat)

  proc <- renv_process_proc_read("/proc/stat")
  btime <- grep("^btime ", proc, value = TRUE, useBytes = TRUE)
  btime <- suppressWarnings(as.numeric(sub("^btime ", "", btime, useBytes = TRUE)))
  if (length(btime) != 1L)
    return(NA_real_)

  btime + ticks / hz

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

  tryCatch(
    readLines(path, warn = FALSE),
    error = function(cnd) {
      if (renv_process_time_limit(cnd))
        stop(cnd)
      character()
    }
  )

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

# the pid namespace of this process, on Linux; NA elsewhere, or if unknown
renv_process_namespace <- function() {

  if (!renv_platform_linux())
    return(NA_character_)

  namespace <- Sys.readlink("/proc/self/ns/pid")
  if (!nzchar(namespace))
    return(NA_character_)

  namespace

}

# the rate of the clock ticks reported in /proc, from 'getconf CLK_TCK'
renv_process_clock_ticks <- function() {

  the$process_clock_ticks <- the$process_clock_ticks %||% {

    getconf <- Sys.which("getconf")
    output <- if (nzchar(getconf))
      suppressWarnings(system2(getconf, "CLK_TCK", stdout = TRUE, stderr = FALSE))

    hz <- suppressWarnings(as.numeric(output))
    if (length(hz) == 1L && !is.na(hz) && hz > 0)
      hz
    else
      NA_real_

  }

}

renv_process_started_unix <- function(pid) {

  ps <- Sys.which("ps")
  if (!nzchar(ps))
    return(NA_real_)

  # read the clock before ps runs, so a delay between the two can only make
  # the start time we compute earlier, which errs towards keeping the lock
  now <- as.numeric(Sys.time())

  etime <- suppressWarnings(
    system2(
      command = ps,
      args    = c("-o", "etime=", "-p", as.integer(pid)),
      stdout  = TRUE,
      stderr  = FALSE
    )
  )

  now - renv_process_etime_seconds(etime)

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
