
# NOTE: We use 'psnice()' here as R also supports using that
# for process detection on Windows; on all platforms R returns
# NA if you request information about a non-existent process
renv_process_exists <- function(pid) {
  !is.na(psnice(pid))
}

renv_process_kill <- function(pid, signal = 15L) {
  pskill(pid, signal)
}

# when the process 'pid' started, in seconds since the epoch; NA if that
# can't be determined (no such process, or one we can't inspect)
renv_process_started <- function(pid) {

  started <- catch(suppressWarnings(renv_process_started_impl(pid)))
  if (inherits(started, "error") || length(started) != 1L)
    return(NA_real_)

  as.numeric(started)

}

renv_process_started_impl <- function(pid) {

  if (renv_platform_windows())
    renv_process_started_windows(pid)
  else if (renv_platform_linux())
    renv_process_started_linux(pid)
  else
    renv_process_started_unix(pid)

}

renv_process_started_windows <- function(pid) {

  script <- sprintf(
    "(Get-Process -Id %i -ErrorAction Stop).StartTime.ToUniversalTime().ToString('yyyy-MM-dd HH:mm:ss')",
    as.integer(pid)
  )

  output <- system2(
    command = "powershell.exe",
    args    = c("-NoProfile", "-NonInteractive", "-Command", shQuote(script)),
    stdout  = TRUE,
    stderr  = FALSE
  )

  output <- output[nzchar(trimws(output))]
  as.POSIXct(output, format = "%Y-%m-%d %H:%M:%S", tz = "UTC")

}

renv_process_started_linux <- function(pid) {

  # the 22nd field of /proc/<pid>/stat is the process's start time, in clock
  # ticks since boot. the fields are counted from the start of the line, but
  # the second (the command name, in parentheses) can contain spaces, so they
  # are split after it, where the 22nd field is the 20th
  stat <- readLines(sprintf("/proc/%i/stat", as.integer(pid)), warn = FALSE)
  fields <- strsplit(sub(".*\\) ", "", stat), " ", fixed = TRUE)[[1L]]
  ticks <- as.numeric(fields[[20L]])

  proc <- readLines("/proc/stat", warn = FALSE)
  btime <- as.numeric(sub("^btime ", "", grep("^btime ", proc, value = TRUE)))

  # the kernel reports these ticks in USER_HZ, which is 100
  btime + ticks / 100

}

renv_process_started_unix <- function(pid) {

  etime <- system2(
    command = "ps",
    args    = c("-o", "etime=", "-p", as.integer(pid)),
    stdout  = TRUE,
    stderr  = FALSE
  )

  elapsed <- renv_process_etime_seconds(etime)
  as.numeric(Sys.time()) - elapsed

}

# parse the elapsed time reported by 'ps -o etime=', as [[dd-]hh:]mm:ss
renv_process_etime_seconds <- function(etime) {

  etime <- trimws(etime[nzchar(trimws(etime))])
  if (length(etime) != 1L)
    stop("unexpected output from ps")

  days <- 0
  if (grepl("-", etime, fixed = TRUE)) {
    days <- as.numeric(sub("-.*", "", etime))
    etime <- sub(".*-", "", etime)
  }

  parts <- rev(as.numeric(strsplit(etime, ":", fixed = TRUE)[[1L]]))
  seconds <- sum(parts * c(1, 60, 3600)[seq_along(parts)])

  days * 86400 + seconds

}
