
test_that("we can transform binary URLs into source URLs", {
  skip_on_cran()
  skip_on_os("windows")

  url <- "https://packagemanager.rstudio.com/cran/__linux__/centos7/latest"

  actual <- renv_ppm_normalize(url)
  expected <- "https://packagemanager.rstudio.com/cran/latest"
  expect_identical(actual, expected)

})

test_that("repository URLs are properly transformed for different platforms", {
  skip_on_cran()
  skip_on_os("windows")

  renv_scope_envvars(RENV_RSPM_OS = "__linux__", RENV_RSPM_PLATFORM = "bionic")

  # treat the repository as a known PPM instance, so that the transform is
  # resolved locally rather than via a (flaky) network query to the server
  renv_scope_options(renv.ppm.repos = "https://cluster.rstudiopm.com")

  repos <- c(RSPM = "https://cluster.rstudiopm.com/cran/latest")
  expected <- c(RSPM = "https://cluster.rstudiopm.com/cran/__linux__/bionic/latest")
  actual <- renv_ppm_transform(repos)
  expect_identical(expected, actual)

})

test_that("a binary-specific URL is transformed before writing a lockfile", {
  skip_on_cran()

  renv_tests_scope()
  renv_scope_options(repos = c(RSPM = "https://cluster.rstudiopm.com/cran/__os__/platform/latest"))
  lockfile <- snapshot(lockfile = NULL)
  actual <- convert(lockfile$R$Repositories, "character")
  expected <- c(RSPM = "https://cluster.rstudiopm.com/cran/latest")
  expect_identical(actual, expected)

})

test_that("RSPM bits are preserved when writing lockfile", {
  skip_on_cran()

  renv_tests_scope()
  renv_scope_options(repos = c(RSPM = "https://cluster.rstudiopm.com/curated/__linux__/bionic/12"))
  lockfile <- snapshot(lockfile = NULL)
  actual <- convert(lockfile$R$Repositories, "character")
  expected <- c(RSPM = "https://cluster.rstudiopm.com/curated/12")
  expect_identical(actual, expected)

})

test_that("renv correctly detects RHEL < 9 as CentOS for RSPM", {
  skip_on_cran()
  skip_on_os("windows")

  release <- heredoc('
    NAME="Red Hat Enterprise Linux Server"
    VERSION="7.9 (Maipo)"
    ID="rhel"
    ID_LIKE="fedora"
    VARIANT="Server"
    VARIANT_ID="server"
    VERSION_ID="7.9"
    PRETTY_NAME="Red Hat Enterprise Linux Server 7.9 (Maipo)"
    ANSI_COLOR="0;31"
    CPE_NAME="cpe:/o:redhat:enterprise_linux:7.9:GA:server"
    HOME_URL="https://www.redhat.com/"
    BUG_REPORT_URL="https://bugzilla.redhat.com/"
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_equal(platform, "centos7")

})

test_that("renv correctly detects RHEL9 for PPM", {
  skip_on_cran()
  skip_on_os("windows")

  release <- heredoc('
    NAME="Red Hat Enterprise Linux"
    VERSION="9.0 (Plow)"
    ID="rhel"
    ID_LIKE="fedora"
    VERSION_ID="9.0"
    PLATFORM_ID="platform:el9"
    PRETTY_NAME="Red Hat Enterprise Linux 9.0 (Plow)"
    ANSI_COLOR="0;31"
    LOGO="fedora-logo-icon"
    CPE_NAME="cpe:/o:redhat:enterprise_linux:9::baseos"
    HOME_URL="https://www.redhat.com/"
    DOCUMENTATION_URL="https://access.redhat.com/documentation/red_hat_enterprise_linux/9/"
    BUG_REPORT_URL="https://bugzilla.redhat.com/"

    REDHAT_BUGZILLA_PRODUCT="Red Hat Enterprise Linux 9"
    REDHAT_BUGZILLA_PRODUCT_VERSION=9.0
    REDHAT_SUPPORT_PRODUCT="Red Hat Enterprise Linux"
    REDHAT_SUPPORT_PRODUCT_VERSION="9.0"
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_equal(platform, "rhel9")

})

test_that("renv correctly detects CentOS Linux 7 for PPM", {
  skip_on_cran()
  skip_on_os("windows")

  release <- heredoc('
    NAME="CentOS Linux"
    VERSION="7 (Core)"
    ID="centos"
    ID_LIKE="rhel fedora"
    VERSION_ID="7"
    PRETTY_NAME="CentOS Linux 7 (Core)"
    ANSI_COLOR="0;31"
    CPE_NAME="cpe:/o:centos:centos:7"
    HOME_URL="https://www.centos.org/"
    BUG_REPORT_URL="https://bugs.centos.org/"
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_equal(platform, "centos7")

})

test_that("renv correctly detects CentOS Stream 9 as rhel9 for PPM", {
  skip_on_cran()
  skip_on_os("windows")

  # https://github.com/rstudio/renv/issues/2354
  release <- heredoc('
    NAME="CentOS Stream"
    VERSION="9"
    ID="centos"
    ID_LIKE="rhel fedora"
    VERSION_ID="9"
    PLATFORM_ID="platform:el9"
    PRETTY_NAME="CentOS Stream 9"
    ANSI_COLOR="0;31"
    LOGO="fedora-logo-icon"
    CPE_NAME="cpe:/o:centos:centos:9"
    HOME_URL="https://centos.org/"
    BUG_REPORT_URL="https://issues.redhat.com/"
    REDHAT_SUPPORT_PRODUCT="Red Hat Enterprise Linux 9"
    REDHAT_SUPPORT_PRODUCT_VERSION="CentOS Stream"
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_equal(platform, "rhel9")

})

test_that("renv correctly detects CentOS Stream 10 as rhel10 for PPM", {
  skip_on_cran()
  skip_on_os("windows")

  release <- heredoc('
    NAME="CentOS Stream"
    VERSION="10 (Coughlan)"
    ID="centos"
    ID_LIKE="rhel fedora"
    VERSION_ID="10"
    PLATFORM_ID="platform:el10"
    PRETTY_NAME="CentOS Stream 10 (Coughlan)"
    ANSI_COLOR="0;31"
    LOGO="fedora-logo-icon"
    CPE_NAME="cpe:/o:centos:centos:10"
    HOME_URL="https://centos.org/"
    BUG_REPORT_URL="https://issues.redhat.com/"
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_equal(platform, "rhel10")

})

test_that("an empty VERSION_ID on an EL distribution is not an error", {
  skip_on_cran()
  skip_on_os("windows")

  release <- heredoc('
    NAME="Rocky Linux"
    ID="rocky"
    ID_LIKE="rhel centos fedora"
    VERSION_ID=""
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_null(platform)

})

test_that("renv correctly detects Rocky Linux 8 as centos8 for PPM", {
  skip_on_cran()
  skip_on_os("windows")

  release <- heredoc('
    NAME="Rocky Linux"
    VERSION="8.8 (Green Obsidian)"
    ID="rocky"
    ID_LIKE="rhel centos fedora"
    VERSION_ID="8.8"
    PLATFORM_ID="platform:el8"
    PRETTY_NAME="Rocky Linux 8.8 (Green Obsidian)"
    ANSI_COLOR="0;32"
    LOGO="fedora-logo-icon"
    CPE_NAME="cpe:/o:rocky:rocky:8:GA"
    HOME_URL="https://rockylinux.org/"
    BUG_REPORT_URL="https://bugs.rockylinux.org/"
    SUPPORT_END="2029-05-31"
    ROCKY_SUPPORT_PRODUCT="Rocky-Linux-8"
    ROCKY_SUPPORT_PRODUCT_VERSION="8.8"
    REDHAT_SUPPORT_PRODUCT="Rocky Linux"
    REDHAT_SUPPORT_PRODUCT_VERSION="8.8"
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_equal(platform, "centos8")

})

test_that("renv correctly detects Rocky Linux 9 as rhel9 for PPM", {
  skip_on_cran()
  skip_on_os("windows")

  release <- heredoc('
    NAME="Rocky Linux"
    VERSION="9.2 (Blue Onyx)"
    ID="rocky"
    ID_LIKE="rhel centos fedora"
    VERSION_ID="9.2"
    PLATFORM_ID="platform:el9"
    PRETTY_NAME="Rocky Linux 9.2 (Blue Onyx)"
    ANSI_COLOR="0;32"
    LOGO="fedora-logo-icon"
    CPE_NAME="cpe:/o:rocky:rocky:9::baseos"
    HOME_URL="https://rockylinux.org/"
    BUG_REPORT_URL="https://bugs.rockylinux.org/"
    SUPPORT_END="2032-05-31"
    ROCKY_SUPPORT_PRODUCT="Rocky-Linux-9"
    ROCKY_SUPPORT_PRODUCT_VERSION="9.2"
    REDHAT_SUPPORT_PRODUCT="Rocky Linux"
    REDHAT_SUPPORT_PRODUCT_VERSION="9.2"
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_equal(platform, "rhel9")

})

test_that("renv correctly detects Rocky Linux 10 as rhel10 for PPM", {
  skip_on_cran()
  skip_on_os("windows")

  release <- heredoc('
    NAME="Rocky Linux"
    VERSION="10.0 (Red Quartz)"
    ID="rocky"
    ID_LIKE="rhel centos fedora"
    VERSION_ID="10.0"
    PLATFORM_ID="platform:el10"
    PRETTY_NAME="Rocky Linux 10.0 (Red Quartz)"
    ANSI_COLOR="0;32"
    LOGO="fedora-logo-icon"
    CPE_NAME="cpe:/o:rocky:rocky:10::baseos"
    HOME_URL="https://rockylinux.org/"
    VENDOR_NAME="Rocky Linux"
    BUG_REPORT_URL="https://bugs.rockylinux.org/"
    SUPPORT_END="2035-05-31"
    ROCKY_SUPPORT_PRODUCT="Rocky-Linux-10"
    ROCKY_SUPPORT_PRODUCT_VERSION="10.0"
    REDHAT_SUPPORT_PRODUCT="Rocky Linux"
    REDHAT_SUPPORT_PRODUCT_VERSION="10.0"
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_equal(platform, "rhel10")

})

test_that("renv correctly detects AlmaLinux 9 as rhel9 for PPM", {
  skip_on_cran()
  skip_on_os("windows")

  release <- heredoc('
    NAME="AlmaLinux"
    VERSION="9.2 (Turquoise Kodkod)"
    ID="almalinux"
    ID_LIKE="rhel centos fedora"
    VERSION_ID="9.2"
    PLATFORM_ID="platform:el9"
    PRETTY_NAME="AlmaLinux 9.2 (Turquoise Kodkod)"
    ANSI_COLOR="0;34"
    LOGO="fedora-logo-icon"
    CPE_NAME="cpe:/o:almalinux:almalinux:9::baseos"
    HOME_URL="https://almalinux.org/"
    DOCUMENTATION_URL="https://wiki.almalinux.org/"
    BUG_REPORT_URL="https://bugs.almalinux.org/"

    ALMALINUX_MANTISBT_PROJECT="AlmaLinux-9"
    ALMALINUX_MANTISBT_PROJECT_VERSION="9.2"
    REDHAT_SUPPORT_PRODUCT="AlmaLinux"
    REDHAT_SUPPORT_PRODUCT_VERSION="9.2"
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_equal(platform, "rhel9")

})

test_that("renv correctly detects AlmaLinux 10 as rhel10 for PPM", {
  skip_on_cran()
  skip_on_os("windows")

  # https://github.com/rstudio/renv/issues/2373
  release <- heredoc('
    NAME="AlmaLinux"
    VERSION="10.2 (Purple Lion)"
    ID="almalinux"
    ID_LIKE="rhel centos fedora"
    VERSION_ID="10.2"
    PLATFORM_ID="platform:el10"
    PRETTY_NAME="AlmaLinux 10.2 (Purple Lion)"
    ANSI_COLOR="0;34"
    LOGO="fedora-logo-icon"
    CPE_NAME="cpe:/o:almalinux:almalinux:10::baseos"
    HOME_URL="https://almalinux.org/"
    DOCUMENTATION_URL="https://wiki.almalinux.org/"
    BUG_REPORT_URL="https://bugs.almalinux.org/"

    ALMALINUX_MANTISBT_PROJECT="AlmaLinux-10"
    ALMALINUX_MANTISBT_PROJECT_VERSION="10.2"
    REDHAT_SUPPORT_PRODUCT="AlmaLinux"
    REDHAT_SUPPORT_PRODUCT_VERSION="10.2"
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_equal(platform, "rhel10")

})

test_that("renv correctly detects OpenSUSE for PPM", {
  skip_on_cran()
  skip_on_os("windows")

  release <- heredoc('
    NAME="openSUSE Leap"
    VERSION="15.4"
    ID="opensuse-leap"
    ID_LIKE="suse opensuse"
    VERSION_ID="15.4"
    PRETTY_NAME="openSUSE Leap 15.4"
    ANSI_COLOR="0;32"
    CPE_NAME="cpe:/o:opensuse:leap:15.4"
    BUG_REPORT_URL="https://bugs.opensuse.org"
    HOME_URL="https://www.opensuse.org/"
    DOCUMENTATION_URL="https://en.opensuse.org/Portal:Leap"
    LOGO="distributor-logo-Leap"
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_equal(platform, "opensuse154")

})

test_that("renv correctly detects SLES as OpenSUSE for PPM", {
  skip_on_cran()
  skip_on_os("windows")

  # `docker run -it registry.suse.com/suse/sle15:15.5`
  release <- heredoc('
    NAME="SLES"
    VERSION="15-SP5"
    VERSION_ID="15.5"
    PRETTY_NAME="SUSE Linux Enterprise Server 15 SP5"
    ID="sles"
    ID_LIKE="suse"
    ANSI_COLOR="0;32"
    CPE_NAME="cpe:/o:suse:sles:15:sp5"
    DOCUMENTATION_URL="https://documentation.suse.com/"
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_equal(platform, "opensuse155")

})

test_that("renv correctly detects Debian for PPM", {
  skip_on_cran()
  skip_on_os("windows")

  release <- heredoc('
    PRETTY_NAME="Debian GNU/Linux 11 (bullseye)"
    NAME="Debian GNU/Linux"
    VERSION_ID="11"
    VERSION="11 (bullseye)"
    VERSION_CODENAME=bullseye
    ID=debian
    HOME_URL="https://www.debian.org/"
    SUPPORT_URL="https://www.debian.org/support"
    BUG_REPORT_URL="https://bugs.debian.org/"
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_equal(platform, "bullseye")

})

test_that("renv correctly detects Ubuntu for PPM", {
  skip_on_cran()
  skip_on_os("windows")

  release <- heredoc('
    NAME="Ubuntu"
    VERSION="20.04.6 LTS (Focal Fossa)"
    ID=ubuntu
    ID_LIKE=debian
    PRETTY_NAME="Ubuntu 20.04.6 LTS"
    VERSION_ID="20.04"
    HOME_URL="https://www.ubuntu.com/"
    SUPPORT_URL="https://help.ubuntu.com/"
    BUG_REPORT_URL="https://bugs.launchpad.net/ubuntu/"
    PRIVACY_POLICY_URL="https://www.ubuntu.com/legal/terms-and-policies/privacy-policy"
    VERSION_CODENAME=focal
    UBUNTU_CODENAME=focal
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_equal(platform, "focal")

})

test_that("renv correctly detects Amazon Linux 2 as centos7 for PPM", {
  skip_on_cran()
  skip_on_os("windows")

  release <- heredoc('
    NAME="Amazon Linux"
    VERSION="2"
    ID="amzn"
    ID_LIKE="centos rhel fedora"
    VERSION_ID="2"
    PRETTY_NAME="Amazon Linux 2"
    ANSI_COLOR="0;33"
    CPE_NAME="cpe:2.3:o:amazon:amazon_linux:2"
    HOME_URL="https://amazonlinux.com/"
    SUPPORT_END="2025-06-30"
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_equal(platform, "centos7")

})

test_that("renv detects no supported PPM platform for Amazon Linux 2023", {
  skip_on_cran()
  skip_on_os("windows")

  release <- heredoc('
    NAME="Amazon Linux"
    VERSION="2023"
    ID="amzn"
    ID_LIKE="fedora"
    VERSION_ID="2023"
    PLATFORM_ID="platform:al2023"
    PRETTY_NAME="Amazon Linux 2023"
    ANSI_COLOR="0;33"
    CPE_NAME="cpe:2.3:o:amazon:amazon_linux:2023"
    HOME_URL="https://aws.amazon.com/linux/"
    BUG_REPORT_URL="https://github.com/amazonlinux/amazon-linux-2023"
    SUPPORT_END="2028-03-01"
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  platform <- renv_ppm_platform_impl(file = file)
  expect_null(platform)

})

test_that("renv_ppm_platform() returns NULL for unrecognized distributions", {
  skip_on_cran()
  skip_on_os(c("windows", "mac"))

  renv_scope_envvars(RENV_PPM_PLATFORM = NULL, RENV_RSPM_PLATFORM = NULL)

  release <- heredoc('
    NAME="Alpine Linux"
    ID=alpine
    VERSION_ID=3.20.0
    PRETTY_NAME="Alpine Linux v3.20"
    HOME_URL="https://alpinelinux.org/"
    BUG_REPORT_URL="https://gitlab.alpinelinux.org/alpine/aports/-/issues"
  ')

  file <- renv_scope_tempfile()
  writeLines(release, con = file)

  expect_null(renv_ppm_platform(file = file))

})

test_that("URLs like http://foo/bar aren't queried", {
  skip_on_cran()
  skip_on_os("windows")

  # pretend to be Ubuntu
  renv_scope_envvars(
    RENV_PPM_OS = "__linux__",
    RENV_PPM_PLATFORM = "ubuntu"
  )

  # emit a condition that we can catch on
  renv_scope_trace(renv:::renv_ppm_status, quote(
    renv_condition_signal("bail")
  ))

  # should exit early
  status <- expect_no_condition(renv_ppm_transform_impl("http://foo/bar"), class = "bail")
  expect_equal(status, "http://foo/bar")

  # should emit a condition now
  expect_condition(renv_ppm_transform_impl("http://foo/bar/baz"), class = "bail")

})

test_that("renv_ppm_transform() uses source URLs when appropriate", {
  skip_on_cran()
  skip_on_os("windows")

  # pretend to be Ubuntu
  renv_scope_envvars(
    RENV_PPM_OS = "__linux__",
    RENV_PPM_PLATFORM = "jammy"
  )

  binurl <- "https://packagemanager.rstudio.com/cran/__linux__/jammy/latest"
  srcurl <- "https://packagemanager.rstudio.com/cran/latest"

  # prefer source URLs
  renv_scope_binding(the, "install_pkg_type", "source")
  expect_equal(unname(renv_ppm_transform(binurl)), srcurl)
  expect_equal(unname(renv_ppm_transform(srcurl)), srcurl)

  # prefer binary URLs
  renv_scope_binding(the, "install_pkg_type", "binary")
  expect_equal(unname(renv_ppm_transform(binurl)), binurl)
  expect_equal(unname(renv_ppm_transform(srcurl)), binurl)

})

test_that("renv_ppm_is_manylinux detects manylinux URLs", {
  skip_on_cran()

  expect_true(renv_ppm_is_manylinux("https://p3m.dev/cran/__linux__/manylinux_2_28/latest"))
  expect_true(renv_ppm_is_manylinux("https://packagemanager.posit.co/cran/__linux__/manylinux_2_28/2024-01-01"))
  expect_false(renv_ppm_is_manylinux("https://p3m.dev/cran/__linux__/jammy/latest"))
  expect_false(renv_ppm_is_manylinux("https://p3m.dev/cran/latest"))
})

test_that("manylinux URLs are preserved by renv_ppm_transform", {
  skip_on_cran()
  skip_on_os("windows")

  renv_scope_envvars(
    RENV_PPM_OS = "__linux__",
    RENV_PPM_PLATFORM = "jammy"
  )

  manylinux_url <- "https://p3m.dev/cran/__linux__/manylinux_2_28/latest"
  expect_equal(unname(renv_ppm_transform(manylinux_url)), manylinux_url)
})

test_that("manylinux URLs are normalized when installing source packages", {
  skip_on_cran()
  skip_on_os("windows")

  renv_scope_envvars(
    RENV_PPM_OS = "__linux__",
    RENV_PPM_PLATFORM = "jammy"
  )

  # When installing source packages, manylinux URLs should be normalized
  renv_scope_binding(the, "install_pkg_type", "source")

  manylinux_url <- "https://p3m.dev/cran/__linux__/manylinux_2_28/latest"
  source_url <- "https://p3m.dev/cran/latest"
  expect_equal(unname(renv_ppm_transform(manylinux_url)), source_url)
})

# https://github.com/rstudio/renv/issues/2188
test_that("bin/linux repository URLs are not rewritten as __linux__ URLs", {
  skip_on_cran()
  skip_on_os("windows")

  renv_scope_envvars(
    RENV_PPM_OS = "__linux__",
    RENV_PPM_PLATFORM = "noble"
  )

  renv_scope_binding(the, "install_pkg_type", "binary")

  urls <- c(
    "https://packagemanager.posit.co/cran/latest/bin/linux/noble-x86_64/4.5",
    "https://packagemanager.posit.co/cran/2025-01-01/bin/linux/noble-aarch64/4.4"
  )

  for (url in urls)
    expect_equal(unname(renv_ppm_transform(url)), url)

})

test_that("bin/linux repository URLs are normalized to source URLs", {
  skip_on_cran()
  skip_on_os("windows")

  expect_equal(
    renv_ppm_normalize("https://packagemanager.posit.co/cran/latest/bin/linux/noble-x86_64/4.5"),
    "https://packagemanager.posit.co/cran/latest"
  )

  expect_equal(
    renv_ppm_normalize("https://packagemanager.posit.co/cran/2025-01-01/bin/linux/noble-aarch64/4.4/"),
    "https://packagemanager.posit.co/cran/2025-01-01"
  )

  # URLs without a binary component are left alone
  expect_equal(
    renv_ppm_normalize("https://packagemanager.posit.co/cran/latest"),
    "https://packagemanager.posit.co/cran/latest"
  )

  renv_scope_envvars(
    RENV_PPM_OS = "__linux__",
    RENV_PPM_PLATFORM = "noble"
  )

  renv_scope_binding(the, "install_pkg_type", "source")

  binurl <- "https://packagemanager.posit.co/cran/latest/bin/linux/noble-x86_64/4.5"
  srcurl <- "https://packagemanager.posit.co/cran/latest"
  expect_equal(unname(renv_ppm_transform(binurl)), srcurl)

})

test_that("bin/linux repository URLs are written to the lockfile as source URLs", {
  skip_on_cran()

  renv_tests_scope()
  renv_scope_options(repos = c(CRAN = "https://packagemanager.posit.co/cran/latest/bin/linux/noble-x86_64/4.5"))
  lockfile <- snapshot(lockfile = NULL)
  actual <- convert(lockfile$R$Repositories, "character")
  expected <- c(CRAN = "https://packagemanager.posit.co/cran/latest")
  expect_identical(actual, expected)

})

test_that("bin/linux repository URLs in a lockfile are loaded for this platform", {
  skip_on_cran()
  skip_on_os("windows")

  renv_scope_envvars(
    RENV_PPM_OS = "__linux__",
    RENV_PPM_PLATFORM = "noble"
  )

  # recorded on another distribution, with another version of R
  renv_scope_options(repos = NULL)
  renv_load_r_repos(list(CRAN = "https://packagemanager.posit.co/cran/latest/bin/linux/jammy-aarch64/4.4"))

  expected <- c(CRAN = "https://packagemanager.posit.co/cran/__linux__/noble/latest")
  expect_equal(getOption("repos"), expected)

})

# https://github.com/rstudio/renv/issues/2605
test_that("r-universe repositories give the binaries for this platform on Linux", {
  skip_on_cran()
  skip_on_os("windows")

  srcurl <- "https://ropensci.r-universe.dev"
  version <- renv_version_maj_min(getRversion())
  binurl <- sprintf("%s/bin/linux/noble-%s/%s", srcurl, R.version$arch, version)

  # as recorded on another distribution, with another version of R
  oldurl <- "https://ropensci.r-universe.dev/bin/linux/jammy-x86_64/4.4/"

  renv_scope_envvars(RENV_PPM_OS = "__linux__", RENV_PPM_PLATFORM = "noble")
  renv_scope_binding(the, "install_pkg_type", "binary")

  expect_equal(unname(renv_ppm_transform(srcurl)), binurl)
  expect_equal(unname(renv_ppm_transform(paste0(srcurl, "/"))), binurl)
  expect_equal(unname(renv_ppm_transform(binurl)), binurl)

  # only the root of a universe is a repository
  url <- "https://ropensci.r-universe.dev/builds"
  expect_equal(unname(renv_ppm_transform(url)), url)

  for (url in c(srcurl, oldurl)) {

    renv_scope_options(repos = NULL)
    renv_load_r_repos(list(ropensci = url))
    expect_equal(getOption("repos"), c(ropensci = binurl), info = url)

    record <- list(Package = "skeleton", Version = "1.0.0", Repository = url)
    actual <- renv_restore_normalize_impl(record)
    expect_equal(unname(actual$Repository), binurl, info = url)

  }

  # the sources are in the universe itself
  renv_scope_binding(the, "install_pkg_type", "source")
  expect_equal(unname(renv_ppm_transform(binurl)), srcurl)
  renv_scope_binding(the, "install_pkg_type", "binary")

  # a universe can be left as it is, as other repositories can
  local({
    renv_scope_options(renv.ppm.ignoredUrls = srcurl)
    expect_equal(unname(renv_ppm_transform(srcurl)), srcurl)
  })

  # Linux binaries are of no use elsewhere
  renv_scope_envvars(RENV_PPM_OS = "__macos__")
  expect_equal(unname(renv_ppm_transform(srcurl)), srcurl)

  renv_scope_options(repos = NULL)
  renv_load_r_repos(list(ropensci = oldurl))
  expect_equal(getOption("repos"), c(ropensci = srcurl))

})

test_that("r-universe binary repositories are written to the lockfile as source URLs", {
  skip_on_cran()

  renv_tests_scope()
  renv_scope_options(repos = c(ropensci = "https://ropensci.r-universe.dev/bin/linux/noble-x86_64/4.5/"))
  lockfile <- snapshot(lockfile = NULL)
  actual <- convert(lockfile$R$Repositories, "character")
  expected <- c(ropensci = "https://ropensci.r-universe.dev")
  expect_identical(actual, expected)

})

# https://github.com/rstudio/renv/issues/2615
test_that("the repositories of a lockfile are written back the same on every platform", {
  skip_on_cran()

  srcurls <- c(
    ropensci = "https://ropensci.r-universe.dev",
    CRAN     = "https://packagemanager.posit.co/cran/latest"
  )

  # the binary repositories of this platform, were it Ubuntu 24.04
  version <- renv_version_maj_min(getRversion())
  fmt <- "https://ropensci.r-universe.dev/bin/linux/noble-%s/%s"
  binurls <- c(
    ropensci = sprintf(fmt, R.version$arch, version),
    CRAN     = "https://packagemanager.posit.co/cran/__linux__/noble/latest"
  )

  # the same repositories, as lockfiles written on another distribution with
  # another version of R can name them
  lockfiles <- list(
    srcurls,
    c(
      ropensci = "https://ropensci.r-universe.dev/bin/linux/jammy-x86_64/4.4",
      CRAN     = "https://packagemanager.posit.co/cran/__linux__/jammy/latest"
    ),
    c(
      ropensci = "https://ropensci.r-universe.dev/bin/linux/jammy-x86_64/4.4/",
      CRAN     = "https://packagemanager.posit.co/cran/latest/bin/linux/jammy-x86_64/4.4"
    )
  )

  renv_tests_scope()
  renv_scope_envvars(RENV_PPM_PLATFORM = "noble")

  for (os in c("__linux__", "__macos__", "__windows__")) {

    renv_scope_envvars(RENV_PPM_OS = os)
    loaded <- if (os == "__linux__") binurls else srcurls

    for (repos in lockfiles) {

      info <- paste(os, repos[["CRAN"]])

      renv_load_r_repos(as.list(repos))
      expect_equal(getOption("repos"), loaded, info = info)

      lockfile <- snapshot(lockfile = NULL)
      actual <- convert(lockfile$R$Repositories, "character")
      expect_identical(actual, srcurls, info = info)

    }

  }

})

# https://github.com/rstudio/renv/issues/2615
test_that("a package from an r-universe is installed as a binary on Linux", {
  skip_slow()
  skip_if_not(renv_platform_linux(), "Linux binaries are only used on Linux")
  skip_if(is.null(renv_ppm_platform()), "unknown Linux distribution")

  # ask for the universe's sources to learn whether it can be reached, so
  # that a change in where it keeps its Linux binaries fails, not skips
  universe <- c(RSTUDIO = "https://rstudio.r-universe.dev")
  skip_if_unavailable(file.path(universe, "src/contrib/PACKAGES"))

  # rstudioapi has no compiled code and needs no other package. a universe
  # builds packages with compiled code for one distribution only, but serves
  # binaries of the others under the name of any distribution
  renv_tests_scope("rstudioapi", isolated = TRUE)
  renv_scope_options(renv.verbose = TRUE)

  # as when a project whose lockfile names the universe is loaded
  renv_load_r_repos(as.list(universe))
  expect_match(getOption("repos")[["RSTUDIO"]], "/bin/linux/", fixed = TRUE)

  output <- capture.output(install("rstudioapi"))
  expect_match(output, "installed binary", fixed = TRUE, all = FALSE)

  lockfile <- snapshot(lockfile = NULL)
  expect_identical(convert(lockfile$R$Repositories, "character"), universe)
  expect_false(is.null(lockfile$Packages$rstudioapi))
  expect_no_match(unlist(lockfile$Packages$rstudioapi), "/bin/linux/", fixed = TRUE)

})

test_that("bin/linux repository URLs that cannot be recreated are recorded, and used on Linux", {
  skip_on_cran()
  skip_on_os("windows")

  # nothing gives this URL back once it has been cut down to its host
  url <- "https://packages.example.org/bin/linux/noble-x86_64/4.5"
  expect_equal(renv_ppm_source(url), url)

  repos <- c(linux = url, CRAN = "https://cloud.r-project.org")

  renv_tests_scope()
  renv_scope_options(repos = repos)
  lockfile <- snapshot(lockfile = NULL)
  expect_identical(convert(lockfile$R$Repositories, "character"), repos)

  renv_scope_envvars(RENV_PPM_OS = "__linux__", RENV_PPM_PLATFORM = "noble")

  renv_scope_options(repos = NULL)
  renv_load_r_repos(as.list(repos))
  expect_equal(getOption("repos"), repos)

  record <- list(Package = "skeleton", Version = "1.0.0", Repository = url)
  actual <- renv_restore_normalize_impl(record)
  expect_equal(unname(actual$Repository), url)

  # its Linux binaries are of no use elsewhere
  renv_scope_envvars(RENV_PPM_OS = "__macos__")
  repos[["linux"]] <- "https://packages.example.org"

  renv_load_r_repos(list(linux = url, CRAN = "https://cloud.r-project.org"))
  expect_equal(getOption("repos"), repos)

  actual <- renv_restore_normalize_impl(record)
  expect_equal(unname(actual$Repository), repos[["linux"]])

})

# https://github.com/rstudio/renv/issues/2627
test_that("bin/linux repository URLs that cannot be recreated are written back on every platform", {
  skip_on_cran()

  # both are cut down to the same host where Linux binaries are of no use
  repos <- c(
    noble = "https://packages.example.org/bin/linux/noble-x86_64/4.5",
    jammy = "https://packages.example.org/bin/linux/jammy-x86_64/4.5",
    CRAN  = "https://cloud.r-project.org"
  )

  renv_tests_scope()
  renv_scope_envvars(RENV_PPM_PLATFORM = "noble")

  renv_scope_options(repos = repos)
  snapshot()

  # the project is then loaded and snapshotted on each platform in turn
  for (os in c("__macos__", "__windows__", "__linux__")) {

    renv_scope_envvars(RENV_PPM_OS = os)

    lockfile <- renv_lockfile_load(getwd())
    renv_load_r_repos(lockfile$R$Repositories)
    snapshot()

    lockfile <- renv_lockfile_load(getwd())
    actual <- convert(lockfile$R$Repositories, "character")
    expect_identical(actual, repos, info = os)

  }

  # only a repository still as it was loaded stands for the lockfile's
  renv_scope_envvars(RENV_PPM_OS = "__macos__")
  renv_load_r_repos(lockfile$R$Repositories)

  changed <- c(
    noble = "https://packages.example.org",
    jammy = "https://packages.example.org/jammy",
    other = "https://packages.example.org"
  )

  options(repos = changed)
  lockfile <- snapshot(lockfile = NULL)
  actual <- convert(lockfile$R$Repositories, "character")
  expect_identical(actual, replace(changed, "noble", repos[["noble"]]))

  # and only for the project whose lockfile it is
  project <- renv_scope_tempfile("renv-project-")
  dir.create(project)

  lockfile <- snapshot(project = project, lockfile = NULL)
  expect_identical(convert(lockfile$R$Repositories, "character"), changed)

  # a repository the session no longer uses isn't asked which binaries it has
  requests <- 0L
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_ppm_status",
    replacement = function(base) {
      requests <<- requests + 1L
      simpleError("no response")
    }
  )

  renv_scope_envvars(RENV_PPM_OS = "__linux__")
  options(repos = c(CRAN = "https://old.example.org/cran/latest"))
  snapshot()

  options(repos = c(CRAN = "https://new.example.org/cran/latest"))
  snapshot()
  expect_equal(requests, 0L)

})

test_that("binary repository URLs are kept on Linux when no other can be found", {
  skip_on_cran()
  skip_on_os("windows")

  renv_scope_envvars(
    RENV_PPM_OS = "__linux__",
    RENV_PPM_PLATFORM = "noble"
  )

  # the host is not a known Package Manager instance, and doesn't answer
  # when asked which binaries it has
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_ppm_status",
    replacement = function(base) simpleError("no response")
  )

  repos <- c(
    A = "https://ppm.example.org/cran/__linux__/noble/latest",
    B = "https://ppm.example.org/cran/latest/bin/linux/noble-x86_64/4.5",
    C = "https://ppm.example.org/cran/latest"
  )

  renv_scope_options(repos = NULL)
  renv_load_r_repos(as.list(repos))
  expect_equal(getOption("repos"), repos)

  # a host known to be a Package Manager instance is still asked for the
  # binaries of this platform, whichever platform the lockfile names
  renv_scope_options(renv.ppm.repos = "https://ppm.example.org")

  expected <- c(
    A = "https://ppm.example.org/cran/__linux__/noble/latest",
    B = "https://ppm.example.org/cran/__linux__/noble/latest",
    C = "https://ppm.example.org/cran/__linux__/noble/latest"
  )

  renv_load_r_repos(as.list(repos))
  expect_equal(getOption("repos"), expected)

})

test_that("restore() uses the source repository for a lockfile's bin/linux URL", {
  skip_on_cran()

  renv_tests_scope("bread")
  init()

  # on Linux, the binary repository would be used as it is (#2605)
  renv_scope_envvars(RENV_PPM_OS = "__macos__")

  # the lockfile names a binary repository that isn't available here;
  # the test repository plays the part of its source repository
  repo <- getOption("repos")[["CRAN"]]
  lockfile <- renv_lockfile_read("renv.lock")
  lockfile$R$Repositories <- list(CRAN = file.path(repo, "bin/linux/noble-x86_64/4.5"))
  renv_lockfile_write(lockfile, "renv.lock")

  seen <- NULL
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_scope_git_clones",
    replacement = function(...) seen <<- getOption("repos")
  )

  restore()
  expect_equal(seen, c(CRAN = repo))

})

test_that("packages found in a bin/linux repository are downloaded from it", {
  skip_on_cran()

  renv_tests_scope()

  # as on Posit Package Manager, the binary repository lives within the
  # source repository, and both provide the package at 'src/contrib'
  srcrepo <- renv_scope_tempfile("renv-repos-")
  binrepo <- file.path(srcrepo, "bin/linux/noble-x86_64/4.5")
  ensure_directory(c(srcrepo, binrepo))

  testrepo <- file.path(renv_tests_repopath(), "src")
  file.copy(testrepo, srcrepo, recursive = TRUE)
  file.copy(testrepo, binrepo, recursive = TRUE)

  fmt <- if (renv_platform_windows()) "file:///%s" else "file://%s"
  srcurl <- sprintf(fmt, renv_path_normalize(srcrepo))
  binurl <- file.path(srcurl, "bin/linux/noble-x86_64/4.5")
  renv_scope_options(repos = c(CRAN = binurl))

  desc <- renv_graph_description_repository(list(Package = "bread"))
  info <- renv_graph_url_repository(desc)
  expect_equal(info$repourl, contrib.url(binurl, type = "source"))

})
