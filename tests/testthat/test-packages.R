
test_that("remote field updates are written to both DESCRIPTION, packages.rds", {

  url <- renv_tests_path("local/skeleton/skeleton_1.0.1.tar.gz")

  record <- list(
    Package    = "skeleton",
    Version    = "1.0.1",
    Source     = "local",
    RemoteUrl  = url
  )

  renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_LOCAL = NULL)
  install(packages = list(record))

  pkgpath <- renv_package_find("skeleton")

  descpath <- file.path(pkgpath, "DESCRIPTION")
  desc <- renv_description_read(descpath)

  metapath <- file.path(pkgpath, "Meta/package.rds")
  meta <- as.list(readRDS(metapath)$DESCRIPTION)

  expect_true(desc$RemoteType == "local")
  expect_true(meta$RemoteType == "local")

  expect_true(desc$RemoteUrl == url)
  expect_true(meta$RemoteUrl == url)

})

test_that("package archive file names are parsed into their components", {

  paths <- c(
    "/cellar/bread_1.0.0.tar.gz",
    "toast_2.1-3.tgz",
    "oatmeal_0.9.zip",
    "base64enc_0.1-6_R_macos-arm64.tar.xz",
    "pkg_1.0_R_x86_64-pc-linux-gnu.tar.gz",
    "data.table_1.14.8_R_windows-clang-aarch64.tar.zstd",
    "README.md",
    "notes.tar.xz"
  )

  parsed <- renv_package_filename_parse(paths)

  expect_equal(
    parsed$Package,
    c("bread", "toast", "oatmeal", "base64enc", "pkg", "data.table")
  )

  expect_equal(
    parsed$Version,
    c("1.0.0", "2.1-3", "0.9", "0.1-6", "1.0", "1.14.8")
  )

  expect_equal(
    parsed$Build,
    c(NA, NA, NA, "macos-arm64", "x86_64-pc-linux-gnu", "windows-clang-aarch64")
  )

  expect_equal(
    parsed$Ext,
    c(".tar.gz", ".tgz", ".zip", ".tar.xz", ".tar.gz", ".tar.zstd")
  )

  expect_equal(parsed$Path, paths[1:6])

  empty <- renv_package_filename_parse(character())
  expect_equal(nrow(empty), 0L)

})

test_that("the package extension pattern matches every known extension", {

  exts <- renv_package_extensions()
  files <- paste0("pkg_1.0", exts)
  expect_true(all(grepl(renv_package_ext_pattern(), files, perl = TRUE)))
  expect_false(grepl(renv_package_ext_pattern(), "pkg_1.0.tar", perl = TRUE))
  expect_false(grepl(renv_package_ext_pattern(), "pkg_1.0.rds", perl = TRUE))

  expect_equal(renv_package_extensions("source"), ".tar.gz")
  expect_true(renv_package_ext("binary") %in% renv_package_extensions("binary"))

})

test_that("package types are read from tarballs without running tar", {

  renv_scope_tempdir()

  dir.create("pkg/Meta", recursive = TRUE)
  writeLines("Package: pkg", "pkg/DESCRIPTION")
  saveRDS(list(), "pkg/Meta/package.rds")
  tar("binary.tar.gz", files = "pkg", compression = "gzip", tar = "internal")

  unlink("pkg/Meta", recursive = TRUE)
  tar("source.tar.gz", files = "pkg", compression = "gzip", tar = "internal")

  # with this tar, untar() can't list the binary, which would then be taken
  # for a source package
  renv_scope_envvars(TAR = "renv-no-such-tar")
  expect_equal(renv_package_type("binary.tar.gz"), "binary")

  # and this one reports a Meta directory in any archive
  skip_on_os("windows")
  writeLines(c("#!/bin/sh", "echo pkg/Meta/"), "tar")
  Sys.chmod("tar", "0755")
  renv_scope_envvars(TAR = file.path(getwd(), "tar"))
  expect_equal(renv_package_type("source.tar.gz"), "source")

})

test_that("package types are reported for damaged tarballs without warnings", {

  skip_if_tar_lacks("xz")
  renv_scope_tempdir()

  # the archive is cut short within a large file, before Meta
  dir.create("pkg/Meta", recursive = TRUE)
  writeLines("Package: pkg", "pkg/DESCRIPTION")
  writeBin(serialize(runif(1E5), NULL), "pkg/AAAA.bin")
  saveRDS(list(), "pkg/Meta/package.rds")
  tar("binary.tar.xz", files = "pkg", compression = "xz", tar = "internal")

  bytes <- readBin("binary.tar.xz", what = "raw", n = file.size("binary.tar.xz"))
  writeBin(bytes[seq_len(length(bytes) %/% 2L)], "truncated.tar.xz")

  expect_no_warning(renv_package_type("truncated.tar.xz", quiet = TRUE))

})

test_that("package types are read with tar when tarball headers don't settle them", {

  renv_scope_tempdir()

  dir.create("pkg/Meta", recursive = TRUE)
  writeLines("Package: pkg", "pkg/DESCRIPTION")
  saveRDS(list(), "pkg/Meta/package.rds")
  tar("binary.tar.gz", files = "pkg", compression = "gzip", tar = "internal")

  # pkg/DESCRIPTION is the archive's first entry, and pkg/Meta/ its second
  pattern <- "^[^/]+/Meta/?$"
  expect_null(renv_archive_tar_contains("binary.tar.gz", pattern, limit = 1L))
  expect_true(renv_archive_tar_contains("binary.tar.gz", pattern, limit = 2L))

  # when the headers read don't include Meta, the archive is listed instead
  contains <- renv_archive_tar_contains
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_archive_tar_contains",
    replacement = function(archive, pattern, limit) {
      contains(archive, pattern, limit = 1L)
    }
  )

  expect_equal(renv_package_type("binary.tar.gz"), "binary")

})
