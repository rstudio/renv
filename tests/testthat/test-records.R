
test_that("renv_records_select() handles missing packages gracefully", {

  # simulate what happens during printing of records during install
  lhs <- list()
  rhs <- list(skeleton = list(Package = "skeleton"))

  actions <- c(skeleton = "install")
  action <- "install"

  expect_identical(renv_records_select(lhs, actions, action), lhs)
  expect_identical(renv_records_select(rhs, actions, action), rhs)

})

test_that("we can format records in various ways", {

  old <- list(
    Package    = "skeleton",
    Version    = "1.0.0",
    Source     = "Repository",
    Repository = "CRAN"
  )

  new <- list(
    Package        = "skeleton",
    Version        = "1.0.0",
    Source         = "github",
    RemoteUsername = "kevinushey",
    RemoteRepo     = "skeleton"
  )

  expect_equal(renv_record_format_short(old), "1.0.0")
  expect_equal(renv_record_format_short(new), "kevinushey/skeleton")

  expect_equal(
    renv_record_format_pair(old, new),
    "[1.0.0 -> kevinushey/skeleton]"
  )

  expect_equal(
    renv_record_format_pair(new, new),
    "[kevinushey/skeleton: unchanged]"
  )

  record <- list(
    Package        = "skeleton",
    Version        = "1.0.0",
    Source         = "github",
    RemoteUsername = "kevinushey",
    RemoteRepo     = "skeleton",
    RemoteRef      = "feature/branch"
  )

  expect_equal(
    renv_record_format_short(record),
    "kevinushey/skeleton@feature/branch"
  )

  old <- list(
    Package        = "skeleton",
    Version        = "1.0.0",
    Source         = "GitHub",
    RemoteUsername = "kevinushey",
    RemoteRepo     = "skeleton"
  )

  new <- list(
    Package        = "skeleton",
    Version        = "1.0.0",
    Source         = "Gitlab",
    RemoteUsername = "kevinushey",
    RemoteRepo     = "skeleton"
  )

  expect_equal(
    renv_record_format_pair(old, new),
    "[1.0.0: GitHub -> Gitlab]"
  )

})

test_that("renv_record_format_short handles missing Version", {

  record <- list(Package = "thispackagedoesnotexist")
  expect_equal(renv_record_format_short(record), "*")

})

test_that("compatible records from pak are handled correctly", {

  lhs <- list(
    Package           = "anytime",
    Version           = "0.3.9",
    Source            = "Repository",
    Depends           = "R (>= 3.2.0)",
    Imports           = "Rcpp (>= 0.12.9)",
    LinkingTo         = c("Rcpp (>= 0.12.9)", "BH"),
    Repository        = "CRAN",
    RemoteType        = "standard",
    RemotePkgRef      = "anytime",
    RemoteRef         = "anytime",
    RemoteRepos       = "https://cran.rstudio.com",
    RemotePkgPlatform = "aarch64-apple-darwin20",
    RemoteSha         = "0.3.9",
    Hash              = "74a64813f17b492da9c6afda6b128e3d"
  )

  rhs <- list(
    Package           = "anytime",
    Version           = "0.3.9",
    Source            = "CRAN",
    Repository        = "CRAN",
    RemoteType        = "standard",
    RemotePkgRef      = "anytime",
    RemoteRef         = "anytime",
    RemoteRepos       = "https://cran.rstudio.com",
    RemotePkgPlatform = "aarch64-apple-darwin20",
    RemoteSha         = "0.3.9",
    Hash              = "74a64813f17b492da9c6afda6b128e3d",
    Requirements      = list()
  )

  change <- renv_lockfile_diff_record(lhs, rhs)
  expect_null(change)

})

test_that("records with NULL versions are treated as crossgrades", {

  # https://github.com/rstudio/renv/issues/2248
  before <- list(Package = "skeleton", Version = NULL)
  after  <- list(Package = "skeleton", Version = "1.0.0")
  expect_equal(renv_lockfile_diff_record(before, after), "crossgrade")

  before <- list(Package = "skeleton", Version = "1.0.0")
  after  <- list(Package = "skeleton", Version = NULL)
  expect_equal(renv_lockfile_diff_record(before, after), "crossgrade")

  before <- list(Package = "skeleton", Version = NULL)
  after  <- list(Package = "skeleton", Version = NULL)
  expect_equal(renv_lockfile_diff_record(before, after), "crossgrade")

})

test_that("'HEAD' refs compare equal to no ref (#2378)", {

  # version 1 lockfiles omit 'HEAD' refs, which git records now use
  # for the default branch
  before <- list(
    Package    = "skeleton",
    Version    = "1.0.0",
    Source     = "git",
    RemoteType = "git",
    RemoteUrl  = "https://github.com/kevinushey/skeleton.git",
    RemoteRef  = "HEAD",
    RemoteSha  = "e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a"
  )

  after <- before
  after$RemoteRef <- NULL
  expect_null(renv_lockfile_diff_record(before, after))

  after$RemoteRef <- "main"
  expect_equal(renv_lockfile_diff_record(before, after), "crossgrade")

})

test_that("records without a sha are satisfied by a pinned commit (#2378)", {

  # records written by older versions of renv have no sha; restoring one
  # pins the installed package to the commit that was installed, which
  # shouldn't then be reported as a change (in either direction)
  pinned <- list(
    Package    = "skeleton",
    Version    = "1.0.0",
    Source     = "git",
    RemoteType = "git",
    RemoteUrl  = "https://github.com/kevinushey/skeleton.git",
    RemoteRef  = "main",
    RemoteSha  = "e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a"
  )

  unpinned <- pinned
  unpinned$RemoteSha <- NULL
  expect_null(renv_lockfile_diff_record(unpinned, pinned))
  expect_null(renv_lockfile_diff_record(pinned, unpinned))

  # but other differences are still reported
  unpinned$RemoteRef <- "release"
  expect_equal(renv_lockfile_diff_record(unpinned, pinned), "crossgrade")

  # as are different commits
  moved <- pinned
  moved$RemoteSha <- "0123456789abcdef0123456789abcdef01234567"
  expect_equal(renv_lockfile_diff_record(pinned, moved), "crossgrade")

})

test_that("pak's cran remotes are considered cranlike", {

  record <- list(
    Package           = "rlang",
    Version           = "1.0.0",
    RemoteType        = "standard",
    RemotePkgRef      = "rlang",
    RemoteRef         = "rlang",
    RemoteRepos       = "https://cloud.R-project.org",
    RemotePkgPlatform = "aarch64-apple-darwin20",
    RemoteSha         = "1.1.3"
  )

  actual <- renv_record_normalize(record)
  expected <- list(Package = "rlang", Version = "1.0.0")
  expect_identical(!!actual, !!expected)

})

test_that("we format github remotes appropriately", {

  record <- list(
    Package        = "skeleton",
    Version        = "1.1.0",
    RemoteType     = "github",
    RemoteUsername = "kevinushey",
    RemoteRepo     = "skeleton",
    RemoteRef      = "main",
    RemoteSha      = "e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a",
    RemoteSubdir   = "subdir"
  )

  remote <- renv_record_format_remote(record, compact = FALSE)
  expect_equal(remote, "kevinushey/skeleton:subdir@e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a")

  remote <- renv_record_format_remote(record, compact = TRUE)
  expect_equal(remote, "kevinushey/skeleton:subdir")

  remote <- renv_record_format_remote(record, pak = TRUE)
  expect_equal(remote, "kevinushey/skeleton/subdir@e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a")

})

test_that("remote hosts are included when formatting", {

  record <- list(
    Package        = "skeleton",
    Version        = "1.1.0",
    RemoteType     = "github",
    RemoteHost     = "github.example.com",
    RemoteUsername = "kevinushey",
    RemoteRepo     = "skeleton",
    RemoteRef      = "main",
    RemoteSha      = "e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a"
  )

  remote <- renv_record_format_remote(record, compact = FALSE)
  expect_equal(remote, "github@github.example.com::kevinushey/skeleton@e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a")

  remote <- renv_record_format_remote(record, compact = TRUE)
  expect_equal(remote, "github@github.example.com::kevinushey/skeleton")

  remote <- renv_record_format_remote(record, pak = TRUE)
  expect_equal(remote, "github@github.example.com::kevinushey/skeleton@e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a")

})

test_that("the public host is kept when another host is the default (#2741)", {

  sha <- "e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a"

  github <- list(
    Package        = "skeleton",
    Version        = "1.1.0",
    RemoteType     = "github",
    RemoteHost     = "api.github.com",
    RemoteUsername = "kevinushey",
    RemoteRepo     = "skeleton",
    RemoteRef      = "main",
    RemoteSha      = sha
  )

  gitlab <- github
  gitlab$RemoteType <- "gitlab"
  gitlab$RemoteHost <- "gitlab.com"

  # the public hosts are the defaults, and so are left out
  remote <- renv_record_format_remote(github)
  expect_equal(remote, paste0("kevinushey/skeleton@", sha))

  remote <- renv_record_format_remote(gitlab)
  expect_equal(remote, paste0("gitlab::kevinushey/skeleton@", sha))

  # a remote without a host would use the configured one instead
  renv_scope_options(
    renv.config.github.host = "github.example.com",
    renv.config.gitlab.host = "gitlab.example.com"
  )

  remote <- renv_record_format_remote(github)
  expect_equal(remote, paste0("github@api.github.com::kevinushey/skeleton@", sha))
  expect_equal(renv_remotes_parse(remote)$host, "api.github.com")

  remote <- renv_record_format_remote(gitlab)
  expect_equal(remote, paste0("gitlab@gitlab.com::kevinushey/skeleton@", sha))
  expect_equal(renv_remotes_parse(remote)$host, "gitlab.com")

  remote <- renv_record_format_remote(github, compact = TRUE)
  expect_equal(remote, "github@api.github.com::kevinushey/skeleton")

  # renv's configured host doesn't apply to pak
  remote <- renv_record_format_remote(github, pak = TRUE)
  expect_equal(remote, paste0("kevinushey/skeleton@", sha))

})

test_that("pak is asked for the recorded commit, whatever its pkgref (#2566)", {

  # as recorded after pak::pkg_install("kevinushey/skeleton")
  record <- list(
    Package        = "skeleton",
    Version        = "1.0.1",
    Source         = "GitHub",
    RemoteType     = "github",
    RemoteHost     = "api.github.com",
    RemoteUsername = "kevinushey",
    RemoteRepo     = "skeleton",
    RemotePkgRef   = "kevinushey/skeleton",
    RemoteRef      = "HEAD",
    RemoteSha      = "62dd94955465c543469ec168b52e08d9e19124b2"
  )

  remote <- renv_record_format_remote(record, pak = TRUE)
  expect_equal(remote, "kevinushey/skeleton@62dd94955465c543469ec168b52e08d9e19124b2")

  # the pkgref is what was asked for, so it's kept when updating the package,
  # and for display
  remote <- renv_record_format_remote(record, pak = TRUE, versioned = FALSE)
  expect_equal(remote, "kevinushey/skeleton")

  remote <- renv_record_format_remote(record)
  expect_equal(remote, "kevinushey/skeleton")

  # pak records the API host it was configured with, which it can't be given;
  # that host is only left out for a record pak wrote
  record$RemoteHost <- "github.example.com/api/v3"
  remote <- renv_record_format_remote(record, pak = TRUE)
  expect_equal(remote, "kevinushey/skeleton@62dd94955465c543469ec168b52e08d9e19124b2")

  record$RemotePkgRef <- NULL
  remote <- renv_record_format_remote(record, pak = TRUE)
  expect_equal(remote, "github@github.example.com/api/v3::kevinushey/skeleton@62dd94955465c543469ec168b52e08d9e19124b2")

  # as recorded after pak::pkg_install("gitlab::https://gitlab.example.de/bioinf/testpackage")
  record <- list(
    Package        = "testpackage",
    Version        = "0.1.0",
    Source         = "GitLab",
    RemoteType     = "gitlab",
    RemoteHost     = "gitlab.example.de",
    RemoteUsername = "bioinf",
    RemoteRepo     = "testpackage",
    RemoteUrl      = "https://gitlab.example.de/bioinf/testpackage.git",
    RemotePkgRef   = "gitlab::https://gitlab.example.de/bioinf/testpackage",
    RemoteSha      = "babda05db8146b37a552c77651e2cd084a05ce98"
  )

  remote <- renv_record_format_remote(record, pak = TRUE)
  expect_equal(remote, "gitlab::https://gitlab.example.de/bioinf/testpackage@babda05db8146b37a552c77651e2cd084a05ce98")

  # the host is recorded without the protocol the pkgref named
  record$RemoteUrl <- "http://gitlab.example.de/bioinf/testpackage.git"
  record$RemotePkgRef <- "gitlab::http://gitlab.example.de/bioinf/testpackage"
  remote <- renv_record_format_remote(record, pak = TRUE)
  expect_equal(remote, "gitlab::http://gitlab.example.de/bioinf/testpackage@babda05db8146b37a552c77651e2cd084a05ce98")

  # a URL remote is only described by its pkgref
  record <- list(
    Package      = "skeleton",
    Version      = "1.0.1",
    Source       = "URL",
    RemoteType   = "url",
    RemoteUrl    = "https://github.com/kevinushey/skeleton",
    RemotePkgRef = "skeleton=url::https://example.com/skeleton_1.0.1.tar.gz",
    RemoteSha    = "62dd94955465c543469ec168b52e08d9e19124b2"
  )

  remote <- renv_record_format_remote(record, pak = TRUE)
  expect_equal(remote, record$RemotePkgRef)

})

test_that("gitlab remotes are formatted using pkgdepends syntax for pak (#2180)", {

  record <- list(
    Package        = "testpackage",
    Version        = "0.1.0",
    Source         = "GitLab",
    RemoteType     = "gitlab",
    RemoteHost     = "gitlab.example.de",
    RemoteUsername = "bioinf",
    RemoteRepo     = "rlib/testpackage",
    RemoteSubdir   = "",
    RemoteRef      = "main",
    RemoteSha      = "babda05db8146b37a552c77651e2cd084a05ce98"
  )

  # renv's own 'gitlab@host::' syntax is retained for display
  remote <- renv_record_format_remote(record)
  expect_equal(remote, "testpackage=gitlab@gitlab.example.de::bioinf/rlib/testpackage@babda05db8146b37a552c77651e2cd084a05ce98")

  # ... but pak requires the host to be spelled as a URL
  remote <- renv_record_format_remote(record, pak = TRUE)
  expect_equal(remote, "testpackage=gitlab::https://gitlab.example.de/bioinf/rlib/testpackage@babda05db8146b37a552c77651e2cd084a05ce98")

  # the default host is included as well, so that a sub-directory can never
  # be mistaken for the project name
  record$RemoteHost <- NULL
  record$RemoteUsername <- "group"
  record$RemoteRepo <- "repo"
  record$RemoteSubdir <- "testpackage"

  remote <- renv_record_format_remote(record, pak = TRUE)
  expect_equal(remote, "testpackage=gitlab::https://gitlab.com/group/repo/-/testpackage@babda05db8146b37a552c77651e2cd084a05ce98")

  # unversioned remotes use the ref, if any
  remote <- renv_record_format_remote(record, pak = TRUE, versioned = FALSE)
  expect_equal(remote, "testpackage=gitlab::https://gitlab.com/group/repo/-/testpackage@main")

})

test_that("git remotes are formatted using pkgdepends syntax for pak (#2378)", {

  record <- list(
    Package    = "skeleton",
    Version    = "1.1.0",
    Source     = "git",
    RemoteType = "git",
    RemoteUrl  = "https://github.com/kevinushey/skeleton.git",
    RemoteRef  = "main",
    RemoteSha  = "e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a"
  )

  # renv's own syntax is retained for display, with the recorded commit
  remote <- renv_record_format_remote(record)
  expect_equal(remote, "git::https://github.com/kevinushey/skeleton.git@e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a")

  remote <- renv_record_format_remote(record, compact = TRUE)
  expect_equal(remote, "git::https://github.com/kevinushey/skeleton.git")

  # pak installs the recorded commit
  remote <- renv_record_format_remote(record, pak = TRUE)
  expect_equal(remote, "skeleton=git::https://github.com/kevinushey/skeleton.git@e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a")

  # unversioned remotes use the ref, if any
  remote <- renv_record_format_remote(record, pak = TRUE, versioned = FALSE)
  expect_equal(remote, "skeleton=git::https://github.com/kevinushey/skeleton.git@main")

  # pkgdepends uses the default branch without a ref, and can't express a
  # pull request refspec
  for (ref in c("HEAD", "pull/1/head:pull/1")) {
    record$RemoteRef <- ref
    remote <- renv_record_format_remote(record, pak = TRUE, versioned = FALSE)
    expect_equal(remote, "skeleton=git::https://github.com/kevinushey/skeleton.git")
  }

  # pak records the remote as requested, which doesn't pin the commit it
  # installed; that pkgref is kept for display, but pak is given the commit
  record$RemotePkgRef <- "git::https://github.com/kevinushey/skeleton.git"
  remote <- renv_record_format_remote(record)
  expect_equal(remote, record$RemotePkgRef)

  remote <- renv_record_format_remote(record, pak = TRUE)
  expect_equal(remote, "skeleton=git::https://github.com/kevinushey/skeleton.git@e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a")

  # pkgdepends can't install a package from a sub-directory of a git repository
  record$RemoteSubdir <- "pkg"
  expect_error(renv_record_format_remote(record, pak = TRUE), "sub-directory")

  # ... but renv can (#2741)
  record$RemotePkgRef <- NULL
  remote <- renv_record_format_remote(record)
  expect_equal(remote, "git::https://github.com/kevinushey/skeleton.git:pkg@e4aafb92b86ba7eba3b7036d9d96fdfb6c32761a")

  parsed <- renv_remotes_parse(remote)
  expect_equal(parsed$url, "https://github.com/kevinushey/skeleton.git")
  expect_equal(parsed$subdir, "pkg")
  expect_equal(parsed$ref, record$RemoteSha)

  # as recorded before renv recorded the commit; the ref is used instead
  record$RemoteRef <- "release"
  record$RemoteSha <- NULL
  remote <- renv_record_format_remote(record)
  expect_equal(remote, "git::https://github.com/kevinushey/skeleton.git:pkg@release")

  parsed <- renv_remotes_parse(remote)
  expect_equal(parsed$subdir, "pkg")
  expect_equal(parsed$ref, "release")

  # ... and the default branch was recorded as an empty ref
  record$RemoteRef <- ""
  remote <- renv_record_format_remote(record)
  expect_equal(remote, "git::https://github.com/kevinushey/skeleton.git:pkg")
  expect_equal(renv_remotes_parse(remote)$subdir, "pkg")

})

test_that("records which name no remote are formatted for pak (#2635)", {

  renv_tests_scope()

  cellar <- renv_scope_tempfile("renv-cellar-")
  ensure_directory(cellar)
  renv_scope_envvars(RENV_PATHS_CELLAR = cellar)
  file.copy(renv_tests_path("local/skeleton/skeleton_1.0.0.tar.gz"), cellar)
  archive <- file.path(cellar, "skeleton_1.0.0.tar.gz")

  # as renv does, pak installs such a package from the cellar ...
  for (source in c("Cellar", "unknown")) {
    record <- list(Package = "skeleton", Version = "1.0.0", Source = source)
    remote <- renv_record_format_remote(record, pak = TRUE)
    expect_equal(remote, paste0("skeleton=local::", archive))
  }

  # ... or, when the cellar doesn't have it, from the repositories
  record <- list(Package = "skeleton", Version = "1.0.2", Source = "Cellar")
  remote <- renv_record_format_remote(record, pak = TRUE)
  expect_equal(remote, "skeleton@1.0.2")

  # the latest version of a package is the one the repositories have
  remote <- renv_record_format_remote(record, pak = TRUE, versioned = FALSE)
  expect_equal(remote, "skeleton")

  # a record can declare the path to its archive, which comes before the cellar
  other <- renv_scope_tempfile("renv-archives-")
  ensure_directory(other)
  file.copy(archive, other)
  declared <- renv_path_normalize(file.path(other, "skeleton_1.0.0.tar.gz"))

  record <- list(Package = "skeleton", Version = "1.0.0", Source = declared)
  remote <- renv_record_format_remote(record, pak = TRUE)
  expect_equal(remote, paste0("skeleton=local::", declared))

  unlink(declared)
  expect_error(renv_record_format_remote(record, pak = TRUE), "does not exist")

  # without a package name, there is nothing to ask pak for
  expect_error(renv_record_format_remote(NULL, pak = TRUE), "package name")

})
test_that("renv_record_source infers 'repository' from Repository field", {

  # a record with Source explicitly set uses that
  record <- list(Package = "skeleton", Version = "1.0.0", Source = "GitHub")
  expect_equal(renv_record_source(record), "github")

  # a record with no Source but a Repository field infers 'repository'
  record <- list(Package = "skeleton", Version = "1.0.0", Repository = "CRAN")
  expect_equal(renv_record_source(record), "repository")

  # a record with neither Source nor Repository falls back to 'unknown'
  record <- list(Package = "skeleton", Version = "1.0.0")
  expect_equal(renv_record_source(record), "unknown")

})
