
the$distro   <- NULL
the$os       <- NULL
the$platform <- NULL
the$prefix   <- NULL
the$sysinfo  <- NULL

renv_platform_init <- function() {

  the$sysinfo <- as.list(Sys.info())

  the$platform <- if (file.exists("/etc/os-release")) {
    renv_properties_read(
      path      = "/etc/os-release",
      delimiter = "=",
      dequote   = TRUE,
      trim      = TRUE
    )
  }

  the$os <- tolower(the$sysinfo$sysname)

  if (the$os == "linux")
    the$distro <- renv_platform_distro(the$platform$ID)

}

# Map the ID field of /etc/os-release to the name that the distribution has in
# the r-system-requirements rules. pkgdepends, which uses the same rules, maps
# these IDs in the same way.
renv_platform_distro <- function(id) {

  aliases <- c(

    # AlmaLinux enables the CRB and EPEL repositories in the same way as
    # Rocky Linux, while the 'redhat' rules use RHEL's subscription-manager
    "almalinux"           = "rockylinux",

    "opensuse-leap"       = "opensuse",
    "opensuse-tumbleweed" = "opensuse",
    "rhel"                = "redhat",
    "rocky"               = "rockylinux",
    "sles"                = "sle"

  )

  alias(id, aliases)

}

renv_platform_unix <- function() {
  .Platform$OS.type == "unix"
}

renv_platform_windows <- function() {
  .Platform$OS.type == "windows"
}

renv_platform_positron <- function() {
  Sys.getenv("POSITRON") == "1"
}

renv_platform_macos <- function() {
  the$sysinfo[["sysname"]] == "Darwin"
}

renv_platform_linux <- function() {
  the$sysinfo[["sysname"]] == "Linux"
}

renv_platform_solaris <- function() {
  the$sysinfo[["sysname"]] == "SunOS"
}

renv_platform_nodename <- function() {
  the$sysinfo[["nodename"]] %||% Sys.info()[["nodename"]]
}

renv_platform_wsl <- function() {

  pv <- "/proc/version"
  if (!file.exists(pv))
    return(FALSE)

  renv_scope_options(warn = -1L)
  contents <- catch(readLines(pv, warn = FALSE))
  if (inherits(contents, "error"))
    return(FALSE)

  any(grepl("(?:Microsoft|WSL)", contents, ignore.case = TRUE))

}

renv_platform_prefix <- function() {
  (the$prefix <- the$prefix %||% renv_bootstrap_platform_prefix())
}

renv_platform_machine <- function() {
  the$sysinfo[["machine"]]
}
