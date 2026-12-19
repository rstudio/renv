
test_that("system requirements are reported", {

  skip_on_cran()

  renv_scope_binding(the, "os", "linux")

  local({
    renv_scope_binding(the, "distro", "ubuntu")
    renv_scope_binding(the, "platform", list(VERSION_ID = "24.04"))
    sysdep <- renv_sysreqs_resolve("zlib")
    expect_equal(sysdep$packages, list("zlib1g-dev"))
  })

  local({
    renv_scope_binding(the, "distro", "redhat")
    renv_scope_binding(the, "platform", list(VERSION_ID = "9"))
    sysdep <- renv_sysreqs_resolve("zlib")
    expect_equal(sysdep$packages, list("zlib-devel"))
  })

})

test_that("all matching rules are reported for multi-library requirements", {

  skip_on_cran()

  renv_scope_binding(the, "os", "linux")
  renv_scope_binding(the, "distro", "ubuntu")
  renv_scope_binding(the, "platform", list(VERSION_ID = "24.04"))

  # e.g. from the 'ragg' package -- https://github.com/rstudio/renv/issues/2352
  sysreq <- "freetype2, libpng, libtiff, libjpeg, libwebp,\nlibwebpmux"
  sysdep <- renv_sysreqs_resolve(sysreq)

  expect_equal(
    sysdep$packages,
    list("libfreetype6-dev", "libjpeg-dev", "libpng-dev", "libtiff-dev", "libwebp-dev")
  )

})

test_that("version constraints are respected", {

  skip_on_cran()

  renv_tests_scope()
  renv_scope_binding(the, "os", "linux")

  local({
    renv_scope_binding(the, "distro", "rockylinux")
    renv_scope_binding(the, "platform", list(VERSION_ID = "8"))
    sysdep <- renv_sysreqs_resolve("libgit2")
    expect_equal(sysdep$packages, list("libgit2_1.7-devel"))
  })

  local({
    renv_scope_binding(the, "distro", "rockylinux")
    renv_scope_binding(the, "platform", list(VERSION_ID = "9"))
    sysdep <- renv_sysreqs_resolve("libgit2")
    expect_equal(sysdep$packages, list("libgit2-devel"))
  })

})

# https://github.com/rstudio/renv/issues/2740
test_that("without a version, only rules for every version are used", {

  skip_on_cran()

  project <- renv_tests_scope()

  local({
    renv_scope_binding(the, "os", "linux")
    renv_scope_binding(the, "distro", "ubuntu")
    renv_scope_binding(the, "platform", list())

    sysdep <- renv_sysreqs_resolve("zlib")
    expect_equal(sysdep$packages, list("zlib1g-dev"))

    # the first rule for gdal is for Ubuntu 14.04 and 16.04, and adds a PPA
    sysdep <- renv_sysreqs_resolve("gdal")
    expect_equal(sysdep$packages, list("libgdal-dev", "gdal-bin"))
    expect_null(sysdep$pre_install)

    # libgit2 has rules for Ubuntu only for the versions they name
    expect_null(renv_sysreqs_resolve("libgit2"))
  })

  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_sysreqs_root",
    replacement = function() FALSE
  )

  lockfile <- list(
    R = list(Version = "4.5.0", Repositories = list(CRAN = "https://cloud.r-project.org")),
    Packages = list(
      morning = list(
        Package = "morning",
        Version = "1.0.0",
        Source = "Repository",
        Repository = "CRAN",
        SystemRequirements = "libxml2"
      )
    )
  )

  renv_json_write(lockfile, file = "renv.lock")

  expected <- c(
    "debian" = "sudo apt install -y libxml2-dev",
    "redhat" = "sudo dnf install -y libxml2-devel",
    "rocky"  = "sudo dnf install -y libxml2-devel",
    "ubuntu" = "sudo apt install -y libxml2-dev"
  )

  actual <- map_chr(names(expected), function(distro) {
    output <- capture.output(
      sysreqs(
        "morning",
        source    = "lockfile",
        recursive = FALSE,
        distro    = distro,
        project   = project
      )
    )
    paste(output, collapse = "\n")
  })

  expect_equal(actual, expected)

})

# https://github.com/rstudio/renv/issues/2714
test_that("distributions are matched by their os-release ID", {

  skip_on_cran()

  project <- renv_tests_scope()

  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_sysreqs_root",
    replacement = function() FALSE
  )

  lockfile <- list(
    R = list(Version = "4.5.0", Repositories = list(CRAN = "https://cloud.r-project.org")),
    Packages = list(
      morning = list(
        Package = "morning",
        Version = "1.0.0",
        Source = "Repository",
        Repository = "CRAN",
        SystemRequirements = "libxml2"
      ),
      evening = list(
        Package = "evening",
        Version = "1.0.0",
        Source = "Repository",
        Repository = "CRAN",
        SystemRequirements = "Abseil"
      )
    )
  )

  renv_json_write(lockfile, file = "renv.lock")

  # the ID and VERSION_ID fields of each system's /etc/os-release
  expected <- c(
    "almalinux:9.5"                = "sudo dnf install -y libxml2-devel",
    "opensuse-leap:15.6"           = "sudo zypper install -y libxml2-devel",
    "opensuse-tumbleweed:20241210" = "sudo zypper install -y libxml2-devel",
    "rhel:9.5"                     = "sudo dnf install -y libxml2-devel",
    "rocky:9.5"                    = "sudo dnf install -y libxml2-devel",
    "sles:15.6"                    = "sudo zypper install -y libxml2-devel"
  )

  actual <- map_chr(names(expected), function(distro) {
    output <- capture.output(
      sysreqs(
        "morning",
        source    = "lockfile",
        recursive = FALSE,
        distro    = distro,
        project   = project
      )
    )
    paste(output, collapse = "\n")
  })

  expect_equal(actual, expected)

  # AlmaLinux uses the rules for Rocky Linux, which enable EPEL from the
  # distribution's own repositories, rather than those for RHEL
  output <- capture.output(
    sysreqs(
      "evening",
      source    = "lockfile",
      recursive = FALSE,
      distro    = "almalinux:9.5",
      project   = project
    )
  )

  expect_equal(output, c(
    "sudo dnf install -y epel-release",
    "sudo dnf install -y abseil-cpp-devel"
  ))

})

# https://github.com/rstudio/renv/issues/2753
test_that("the package type is known for each os-release ID", {

  expected <- c(
    "almalinux"           = "rpm",
    "centos"              = "rpm",
    "debian"              = "deb",
    "fedora"              = "rpm",
    "opensuse-leap"       = "rpm",
    "opensuse-tumbleweed" = "rpm",
    "rhel"                = "rpm",
    "rocky"               = "rpm",
    "sles"                = "rpm",
    "ubuntu"              = "deb"
  )

  actual <- map_chr(names(expected), function(id) {
    renv_scope_binding(the, "distro", renv_platform_distro(id))
    renv_sysreqs_type()
  })

  expect_equal(actual, expected)

})

test_that("sysreqs() resolves packages from the project lockfile", {

  skip_on_cran()

  project <- renv_tests_scope()

  lockfile <- list(
    R = list(Version = "4.5.0", Repositories = list(CRAN = "https://cloud.r-project.org")),
    Packages = list(
      morning = list(
        Package = "morning",
        Version = "1.0.0",
        Source = "Repository",
        Repository = "CRAN",
        Title = "A Test Package",
        SystemRequirements = "libcurl (>= 7.62)"
      ),
      evening = list(
        Package = "evening",
        Version = "1.0.0",
        Source = "Repository",
        Repository = "CRAN",
        Title = "A Test Package",
        SystemRequirements = "freetype2, libpng"
      ),
      night = list(
        Package = "night",
        Version = "1.0.0",
        Source = "Repository",
        Repository = "CRAN",
        Title = "A Test Package"
      )
    )
  )

  renv_json_write(lockfile, file = "renv.lock")

  # a package used in the project, but not yet recorded in the lockfile
  writeLines("library(toast)", con = "script.R")

  # stub crandb lookup so we don't touch the network
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_sysreqs_crandb",
    replacement = function(package, version = NULL) {
      list(Package = package, Version = version, SystemRequirements = "zlib")
    }
  )

  # lockfile packages and project dependencies are used by default
  sysdeps <- sysreqs(project = project, distro = "ubuntu:24.04", report = FALSE)
  expect_true(all(c("morning", "evening", "night", "toast") %in% names(sysdeps)))
  expect_equal(sysdeps$morning$packages, list("libcurl4-openssl-dev"))
  expect_equal(sysdeps$evening$packages, list("libfreetype6-dev", "libpng-dev"))
  expect_null(sysdeps$night)
  expect_equal(sysdeps$toast$packages, list("zlib1g-dev"))

  # explicitly-requested packages are resolved from the lockfile as well
  sysdeps <- sysreqs(packages = "evening", project = project, distro = "ubuntu:24.04", report = FALSE)
  expect_equal(names(sysdeps), "evening")
  expect_equal(sysdeps$evening$packages, list("libfreetype6-dev", "libpng-dev"))

})

test_that("legacy lockfile records are not treated as authoritative", {

  v1 <- list(
    Package = "curl",
    Version = "7.0.0",
    Source = "Repository",
    Repository = "CRAN",
    Requirements = list("R"),
    Hash = "0123456789abcdef"
  )
  expect_false(renv_sysreqs_record_authoritative(v1))

  v2 <- c(v1, list(Title = "A Modern and Flexible Web Client for R"))
  expect_true(renv_sysreqs_record_authoritative(v2))

  v1sys <- c(v1, list(SystemRequirements = "libcurl"))
  expect_true(renv_sysreqs_record_authoritative(v1sys))

})

test_that("sysreqs lookup falls back across sources", {

  # the library source resolves installed packages
  record <- renv_sysreqs_lookup("utils", sources = "library", lockfile = NULL)
  expect_equal(record$Package, "utils")

  # unresolvable packages return NULL
  expect_null(renv_sysreqs_lookup("no.such.package", sources = "library", lockfile = NULL))

})

test_that("lockfile version hints constrain library lookups", {

  lockfile <- list(
    utils = list(
      Package = "utils",
      Version = "0.1.0",
      Source = "Repository",
      Repository = "CRAN",
      Hash = "0123456789abcdef"
    )
  )

  # an installed copy with a mismatched version is only used as a last resort
  record <- renv_sysreqs_lookup("utils", sources = c("lockfile", "library"), lockfile = lockfile)
  expect_equal(record$Package, "utils")
  expect_false(identical(record$Version, "0.1.0"))

  # an installed copy with a matching version is used directly
  lockfile$utils$Version <- as.character(packageVersion("utils"))
  record <- renv_sysreqs_lookup("utils", sources = c("lockfile", "library"), lockfile = lockfile)
  expect_equal(record$Version, lockfile$utils$Version)

})

test_that("sysreqs() includes recursive dependencies", {

  skip_on_cran()

  project <- renv_tests_scope()

  lockfile <- list(
    R = list(Version = "4.5.0", Repositories = list(CRAN = "https://cloud.r-project.org")),
    Packages = list(
      morning = list(
        Package = "morning",
        Version = "1.0.0",
        Source = "Repository",
        Repository = "CRAN",
        Title = "A Test Package",
        Imports = list("evening (>= 1.0.0)", "utils")
      ),
      evening = list(
        Package = "evening",
        Version = "1.0.0",
        Source = "Repository",
        Repository = "CRAN",
        Title = "A Test Package",
        LinkingTo = list("night"),
        SystemRequirements = "freetype2, libpng"
      ),
      night = list(
        Package = "night",
        Version = "1.0.0",
        Source = "Repository",
        Repository = "CRAN",
        Title = "A Test Package",
        SystemRequirements = "libcurl (>= 7.62)"
      )
    )
  )

  renv_json_write(lockfile, file = "renv.lock")

  sysdeps <- sysreqs(
    packages = "morning",
    source   = "lockfile",
    report   = FALSE,
    distro   = "ubuntu:24.04",
    project  = project
  )

  expect_equal(names(sysdeps), c("morning", "evening", "night"))
  expect_null(sysdeps$morning)
  expect_equal(sysdeps$evening$packages, list("libfreetype6-dev", "libpng-dev"))
  expect_equal(sysdeps$night$packages, list("libcurl4-openssl-dev"))

  sysdeps <- sysreqs(
    packages  = "morning",
    source    = "lockfile",
    recursive = FALSE,
    report    = FALSE,
    distro    = "ubuntu:24.04",
    project   = project
  )

  expect_equal(names(sysdeps), "morning")

})

test_that("recursive dependencies are specific to the package version", {

  lockfile <- list(
    morning = list(Package = "morning", Version = "1.0.0", Title = "A Test Package", Imports = "evening"),
    evening = list(Package = "evening", Version = "1.0.0", Title = "A Test Package"),
    night   = list(Package = "night", Version = "1.0.0", Title = "A Test Package")
  )

  records <- renv_sysreqs_records("morning", "lockfile", lockfile, recursive = TRUE)
  expect_equal(names(records), c("morning", "evening"))

  # a different version of the same package can have different dependencies
  lockfile$morning$Version <- "2.0.0"
  lockfile$morning$Imports <- "night"

  records <- renv_sysreqs_records("morning", "lockfile", lockfile, recursive = TRUE)
  expect_equal(names(records), c("morning", "night"))

})

test_that("recursive resolution tolerates cycles and unresolved packages", {

  lockfile <- list(
    morning = list(Package = "morning", Version = "1.0.0", Title = "A Test Package", Imports = "evening, missing"),
    evening = list(Package = "evening", Version = "1.0.0", Title = "A Test Package", Imports = "morning")
  )

  records <- renv_sysreqs_records("morning", "lockfile", lockfile, recursive = TRUE)
  expect_equal(names(records), c("morning", "evening", "missing"))
  expect_null(records$missing)

})

# https://github.com/rstudio/renv/issues/2456
test_that("sysreqs() warns about packages that no source can describe", {

  skip_on_cran()

  project <- renv_tests_scope()

  lockfile <- list(
    R = list(Version = "4.5.0", Repositories = list(CRAN = "https://cloud.r-project.org")),
    Packages = list(
      # a complete record, for a package with no system requirements
      night = list(
        Package = "night",
        Version = "1.0.0",
        Source = "Repository",
        Repository = "CRAN",
        Title = "A Test Package",
        Imports = "no.such.package"
      ),
      # a record as written by older versions of renv, which only gives
      # the version of the package
      legacy.package = list(
        Package = "legacy.package",
        Version = "0.3.0",
        Source = "Repository",
        Repository = "CRAN",
        Hash = "0123456789abcdef"
      )
    )
  )

  renv_json_write(lockfile, file = "renv.lock")

  expect_warning(
    sysdeps <- sysreqs(
      packages = c("night", "legacy.package"),
      source   = c("lockfile", "library"),
      report   = FALSE,
      distro   = "ubuntu:24.04",
      project  = project
    ),
    "the following packages: legacy.package [0.3.0], no.such.package",
    fixed = TRUE
  )

  expect_equal(names(sysdeps), c("night", "legacy.package", "no.such.package"))

  # a package whose record is complete isn't reported
  expect_no_warning(
    sysreqs(
      packages  = "night",
      source    = c("lockfile", "library"),
      recursive = FALSE,
      report    = FALSE,
      distro    = "ubuntu:24.04",
      project   = project
    )
  )

  # R cuts a warning off at the 'warning.length' option when it's the one to
  # print it, which testthat's own handlers prevent here; so check that the
  # limit is raised while the warning is signaled
  limit <- NULL
  withCallingHandlers(
    sysreqs(
      packages = sprintf("no.such.package.%03i", 1:100),
      source   = c("lockfile", "library"),
      report   = FALSE,
      distro   = "ubuntu:24.04",
      project  = project
    ),
    warning = function(cnd) {
      limit <<- getOption("warning.length")
      invokeRestart("muffleWarning")
    }
  )

  expect_equal(limit, 8170L)

})

test_that("crandb lookups use the version available from the repositories", {

  renv_tests_scope()

  expect_equal(renv_sysreqs_version("bread"), "1.0.0")
  expect_null(renv_sysreqs_version("no.such.package"))

  # stub crandb query so we don't touch the network
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_available_packages_crandb_query",
    replacement = function(package) {
      versions <- named(c("0.1.0", "1.0.0", "2.0.0"))
      records <- lapply(versions, function(version) list(Package = package, Version = version))
      list(versions = records, latest = "2.0.0")
    }
  )

  record <- renv_sysreqs_lookup("bread", sources = "crandb", lockfile = NULL)
  expect_equal(record$Version, "1.0.0")

  # a version recorded in the lockfile takes precedence
  lockfile <- list(
    bread = list(
      Package = "bread",
      Version = "0.1.0",
      Source = "Repository",
      Repository = "CRAN",
      Hash = "0123456789abcdef"
    )
  )

  record <- renv_sysreqs_lookup("bread", sources = c("lockfile", "crandb"), lockfile = lockfile)
  expect_equal(record$Version, "0.1.0")

})

test_that("crandb lookups fall back to the latest CRAN release", {

  renv_tests_scope()

  # crandb has no record of the versions asked for below, as with a
  # development version from some other repository
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_available_packages_crandb_query",
    replacement = function(package) {
      versions <- named(c("0.5.0", "0.9.0"))
      records <- lapply(versions, function(version) list(Package = package, Version = version))
      list(versions = records, latest = "0.9.0")
    }
  )

  # the version of 'bread' which the repositories provide
  expect_no_warning(
    record <- renv_sysreqs_lookup("bread", sources = "crandb", lockfile = NULL)
  )

  expect_equal(record$Version, "0.9.0")

  # a version recorded in the lockfile, for a package that isn't installed
  lockfile <- list(
    bread = list(
      Package = "bread",
      Version = "1.5.0.9000",
      Source = "Repository",
      Repository = "CRAN",
      Hash = "0123456789abcdef"
    ),
    utils = list(
      Package = "utils",
      Version = "0.1.0",
      Source = "Repository",
      Repository = "CRAN",
      Hash = "0123456789abcdef"
    )
  )

  sources <- c("lockfile", "library", "crandb")
  record <- renv_sysreqs_lookup("bread", sources = sources, lockfile = lockfile)
  expect_equal(record$Version, "0.9.0")

  # that's a last resort, like an installed copy with a mismatched version,
  # so whichever of those sources was listed first is the one that's used
  record <- renv_sysreqs_lookup("utils", sources = sources, lockfile = lockfile)
  expect_equal(record$Version, as.character(packageVersion("utils")))

  record <- renv_sysreqs_lookup("utils", sources = rev(sources), lockfile = lockfile)
  expect_equal(record$Version, "0.9.0")

})

# https://github.com/rstudio/renv/issues/2432
test_that("crandb dependencies renamed by make.unique() are resolved elsewhere", {

  renv_tests_scope()

  # crandb serves a field listing 'toast' twice with the duplicate renamed
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_available_packages_crandb_query",
    replacement = function(package) {
      record <- list(
        Package = package,
        Version = "1.0.0",
        Depends = list(oatmeal = "*", toast = ">= 1.0.0", toast.1 = "*"),
        SystemRequirements = "zlib"
      )
      list(versions = list("1.0.0" = record), latest = "1.0.0")
    }
  )

  # the system requirements still come from crandb, but the dependencies
  # come from the repository
  expect_no_warning(
    record <- renv_sysreqs_lookup("breakfast", sources = "crandb", lockfile = NULL)
  )

  expect_equal(record$SystemRequirements, "zlib")
  expect_equal(record$Depends, "oatmeal, toast (>= 1.0.0)")

  # when nothing else can provide the dependencies, drop them rather than
  # guess which of the names are real
  expect_warning(
    record <- renv_sysreqs_lookup("no.such.package", sources = "crandb", lockfile = NULL),
    "could not determine the dependencies"
  )

  expect_equal(record$SystemRequirements, "zlib")
  expect_null(record$Depends)

})

test_that("a failed crandb lookup doesn't provide a record", {

  renv_tests_scope()

  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_available_packages_crandb_query",
    replacement = function(package) NULL
  )

  # with no other source to consult, the package is left unresolved
  expect_warning(
    record <- renv_sysreqs_lookup("no.such.package", sources = "crandb", lockfile = NULL)
  )

  expect_null(record)

  # an installed copy with a mismatched version is still used as a last resort
  lockfile <- list(
    utils = list(
      Package = "utils",
      Version = "0.1.0",
      Source = "Repository",
      Repository = "CRAN",
      Hash = "0123456789abcdef"
    )
  )

  expect_warning(
    record <- renv_sysreqs_lookup(
      package  = "utils",
      sources  = c("lockfile", "library", "crandb"),
      lockfile = lockfile
    )
  )

  expect_equal(record$Package, "utils")
  expect_false(identical(record$Version, "0.1.0"))

})

test_that("dependencies reported by crandb are converted", {

  json <- '{
    "versions": {
      "1.0.0": {
        "Package": "morning",
        "Version": "1.0.0",
        "Depends": {"R": ">= 3.5.0"},
        "Imports": {"evening": ">= 1.0.0", "night": "*"},
        "SystemRequirements": "libcurl"
      }
    },
    "latest": "1.0.0"
  }'

  # stub crandb query so we don't touch the network
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_available_packages_crandb_query",
    replacement = function(package) renv_json_read(text = json)
  )

  record <- renv_sysreqs_crandb("morning", "1.0.0")
  expect_equal(record$Imports, "evening (>= 1.0.0), night")
  expect_equal(record$SystemRequirements, "libcurl")
  expect_equal(renv_graph_deps(record), c("evening", "night"))

})

test_that("system requirements are reported as expected", {

  skip_on_cran()
  skip_if(!renv_platform_linux())
  skip_if(!nzchar(Sys.which("dpkg-query")))

  # check a package that is unlikely to be installed
  status <- system("dpkg-query -W blender 2> /dev/null")
  skip_if(status == 0L)

  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_sysreqs_root",
    replacement = function() FALSE
  )

  sysreqs <- list("<unknown>" = "blender")
  expect_snapshot(
    . <- renv_sysreqs_check(sysreqs, FALSE),
    transform = function(x) gsub("sudo \\S+ \\S+", "sudo <install>", x)
  )

})

test_that("system requirements for alternate distributions are reported", {

  skip_on_cran()
  skip_if(!renv_platform_linux())

  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_sysreqs_root",
    replacement = function() FALSE
  )

  # the requirements of these packages' dependencies change over time
  packages <- c("magick", "tesseract")
  expect_snapshot(
    . <- sysreqs(packages, source = "crandb", recursive = FALSE, distro = "redhat:8"),
    transform = function(x) gsub("\\[\\d+/\\d+\\] ", "", x)
  )

})

# https://github.com/rstudio/renv/issues/2124
test_that("system commands are elevated with sudo unless running as root", {

  commands <- c(
    "dnf install -y epel-release",
    "subscription-manager repos --enable codeready-builder-for-rhel-8-$(arch)-rpms",
    "rpm -q epel-release || yum install -y epel-release",
    "curl -sSf 'https://example.org/setup.sh' | sh"
  )

  local({

    renv_scope_binding(
      envir       = asNamespace("renv"),
      symbol      = "renv_sysreqs_root",
      replacement = function() FALSE
    )

    # command substitution is expanded by the calling shell, so it is left alone;
    # commands that chain or pipe are wrapped so that all of them are elevated
    expect_equal(
      renv_sysreqs_sudo_shell(commands),
      c(
        "sudo dnf install -y epel-release",
        "sudo subscription-manager repos --enable codeready-builder-for-rhel-8-$(arch)-rpms",
        "sudo sh -c 'rpm -q epel-release || yum install -y epel-release'",
        "sudo sh -c \"curl -sSf 'https://example.org/setup.sh' | sh\""
      )
    )

    expect_equal(renv_sysreqs_sudo_shell(character()), character())
    expect_equal(renv_sysreqs_sudo("dnf install -y zlib-devel"), "sudo dnf install -y zlib-devel")
    expect_equal(renv_sysreqs_sudo(character()), character())

  })

  local({

    renv_scope_binding(
      envir       = asNamespace("renv"),
      symbol      = "renv_sysreqs_root",
      replacement = function() TRUE
    )

    expect_equal(renv_sysreqs_sudo_shell(commands), commands)
    expect_equal(renv_sysreqs_sudo_shell(character()), character())
    expect_equal(renv_sysreqs_sudo("dnf install -y zlib-devel"), "dnf install -y zlib-devel")
    expect_equal(renv_sysreqs_sudo(character()), character())

  })

})

# https://github.com/rstudio/renv/issues/2632
test_that("the rustup installer is not elevated with sudo", {

  renv_scope_binding(the, "os", "linux")
  renv_scope_binding(the, "distro", "ubuntu")
  renv_scope_binding(the, "platform", list(VERSION_ID = "24.04"))

  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_sysreqs_root",
    replacement = function() FALSE
  )

  sysreqs <- list(gifski = "Cargo (Rust's package manager), rustc", zlib = "zlib")
  sysdeps <- map(sysreqs, renv_sysreqs_resolve)

  output <- capture.output(renv_sysreqs_report(sysdeps, "ubuntu", TRUE))
  expect_equal(unname(output), c(
    "curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- --no-modify-path -y",
    "sudo apt install -y zlib1g-dev"
  ))

})

# https://github.com/rstudio/renv/issues/2632
test_that("the install command for an unknown distribution is not wrapped", {

  renv_scope_options(renv.sysreqs.installer = NULL)

  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_sysreqs_root",
    replacement = function() FALSE
  )

  sysdeps <- list(list(packages = c("libxml2-devel", "libcurl-devel")))

  output <- capture.output(renv_sysreqs_report(sysdeps, "gentoo", TRUE))
  expect_equal(unname(output), "sudo <install> libcurl-devel libxml2-devel")

})

# https://github.com/rstudio/renv/issues/2715
test_that("the install command for Alpine doesn't pass '-y' to apk", {

  renv_scope_options(renv.sysreqs.installer = NULL)

  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_sysreqs_root",
    replacement = function() FALSE
  )

  sysdeps <- list(list(packages = c("libxml2-dev", "curl-dev")))

  output <- capture.output(renv_sysreqs_report(sysdeps, "alpine", TRUE))
  expect_equal(unname(output), "sudo apk add curl-dev libxml2-dev")

})

test_that("pre-install commands are reported when no system packages are required", {

  renv_scope_binding(the, "os", "linux")
  renv_scope_binding(the, "distro", "ubuntu")
  renv_scope_binding(the, "platform", list(VERSION_ID = "24.04"))

  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_sysreqs_root",
    replacement = function() FALSE
  )

  # the rule for Rust has a pre-install command, and no system packages
  sysreqs <- list(gifski = "Cargo (Rust's package manager), rustc")
  sysdeps <- map(sysreqs, renv_sysreqs_resolve)
  expect_length(unlist(map(sysdeps, `[[`, "packages")), 0L)

  output <- capture.output(renv_sysreqs_report(sysdeps, "ubuntu", TRUE))
  expect_equal(
    unname(output),
    "curl --proto '=https' --tlsv1.2 -sSf https://sh.rustup.rs | sh -s -- --no-modify-path -y"
  )

  # nothing is reported when there is nothing to run
  sysdeps <- list(R6 = NULL)
  expect_equal(capture.output(renv_sysreqs_report(sysdeps, "ubuntu", TRUE)), character())

})

test_that("every distribution in the rules database has an installer", {

  renv_scope_options(renv.sysreqs.installer = NULL)

  dependencies <- unlist(map(renv_sysreqs_rules(), `[[`, "dependencies"), recursive = FALSE)
  constraints <- unlist(map(dependencies, `[[`, "constraints"), recursive = FALSE)
  distros <- unique(unlist(map(constraints, `[[`, "distribution")))
  expect_true("centos" %in% distros)

  installers <- map_chr(distros, renv_sysreqs_installer)
  expect_equal(distros[installers == "<install>"], character())
  expect_equal(renv_sysreqs_installer("centos"), "yum install -y")

})

# a new kind of pre-install command in an updated rules database shows up here,
# so that whether it should run as root gets decided rather than assumed
test_that("the pre-install commands in the rules database are elevated as expected", {

  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_sysreqs_root",
    replacement = function() FALSE
  )

  dependencies <- unlist(map(renv_sysreqs_rules(), `[[`, "dependencies"), recursive = FALSE)
  commands <- unique(unlist(map(dependencies, `[[`, "pre_install")))
  commands <- sort(commands, method = "radix")

  # the default transform turns the backslashes of quoted commands into slashes
  expect_snapshot(writeLines(renv_sysreqs_sudo_shell(commands)), transform = identity)

})

test_that("pre-install and install commands are reported consistently", {

  sysdeps <- list(
    list(
      packages    = c("zeromq-devel", "libfoo-devel"),
      pre_install = list(list(command = "dnf install -y epel-release"))
    )
  )

  local({

    renv_scope_binding(
      envir       = asNamespace("renv"),
      symbol      = "renv_sysreqs_root",
      replacement = function() FALSE
    )

    output <- capture.output(renv_sysreqs_report(sysdeps, "rockylinux", TRUE))
    expect_equal(unname(output), c(
      "sudo dnf install -y epel-release",
      "sudo dnf install -y libfoo-devel zeromq-devel"
    ))

  })

  local({

    renv_scope_binding(
      envir       = asNamespace("renv"),
      symbol      = "renv_sysreqs_root",
      replacement = function() TRUE
    )

    output <- capture.output(renv_sysreqs_report(sysdeps, "rockylinux", TRUE))
    expect_equal(unname(output), c(
      "dnf install -y epel-release",
      "dnf install -y libfoo-devel zeromq-devel"
    ))

  })

})
