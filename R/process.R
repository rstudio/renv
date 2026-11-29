
# NOTE: We use 'psnice()' here as R also supports using that
# for process detection on Windows; on all platforms R returns
# NA if you request information about a non-existent process
renv_process_exists <- function(pid) {
  !is.na(psnice(pid))
}

renv_process_kill <- function(pid, signal = 15L) {
  pskill(pid, signal)
}

# the kernel's id for the current boot of this machine, on Linux; NULL
# elsewhere, or if it can't be read. process ids and start times are only
# comparable within one boot
renv_process_boot <- function() {
  renv_process_proc("/proc/sys/kernel/random/boot_id")
}

# when the process 'pid' started, in clock ticks since boot, on Linux; NULL
# elsewhere, or if it can't be read (as for a process that has exited)
renv_process_started <- function(pid) {

  stat <- renv_process_proc(sprintf("/proc/%i/stat", pid))
  if (is.null(stat))
    return(NULL)

  renv_process_stat_started(stat)

}

# the start time in the contents of /proc/<pid>/stat; NULL if they aren't in
# the expected form
renv_process_stat_started <- function(stat) {

  # the start time is the 22nd field. the 2nd, the command name in
  # parentheses, can hold spaces, parentheses, and bytes that aren't valid in
  # this locale; so drop everything up to the end of it and count from there
  rest <- sub(".*\\) ", "", stat, useBytes = TRUE)
  fields <- strsplit(rest, " ", fixed = TRUE, useBytes = TRUE)[[1L]]

  started <- fields[20L]
  if (is.na(started) || !grepl("^[0-9]+$", started))
    return(NULL)

  started

}

# the one line a file under /proc holds; NULL if this isn't Linux, or the
# file is missing or can't be read
renv_process_proc <- function(path) {

  if (!renv_platform_linux() || !file.exists(path))
    return(NULL)

  contents <- catch(readLines(path, warn = FALSE))
  if (inherits(contents, "error") || length(contents) != 1L)
    return(NULL)

  contents

}
