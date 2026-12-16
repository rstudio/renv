
test_that("renv reports errors when decompressing invalid archives", {

  badtar <- renv_scope_tempfile(fileext = ".tar")
  writeLines("oh no", con = badtar)
  expect_error(renv_archive_decompress(badtar, verbose = TRUE))

  badzip <- renv_scope_tempfile(fileext = ".zip")
  writeLines("oh no", con = badzip)
  expect_error(renv_archive_decompress(badzip))

})

test_that("we can successfully compress / decompress some sample files", {

  renv_scope_tempdir()

  for (letter in letters)
    writeLines(letter, con = letter)

  tarfile <- renv_scope_tempfile(fileext = ".tar.gz")
  tar(tarfile, files = ".")

  actual <- list.files()
  expected <- setdiff(basename(renv_archive_list(tarfile)), ".")
  expect_setequal(actual, expected)

  exdir <- renv_scope_tempfile()
  renv_archive_decompress(tarfile, exdir = exdir)
  expect_setequal(list.files(exdir), list.files())

  zipper <- Sys.getenv("R_ZIPCMD", unset = "zip")
  if (nzchar(Sys.which(zipper))) {

    zipfile <- renv_scope_tempfile(fileext = ".zip")
    zip(zipfile, files = ".", extras = "-q")

    actual <- list.files()
    expected <- basename(renv_archive_list(zipfile))
    expect_setequal(actual, expected)

    exdir <- renv_scope_tempfile()
    renv_archive_decompress(zipfile, exdir = exdir)
    expect_setequal(list.files(exdir), list.files())

  }

})

test_that("we can decompress an archive with a tilde path", {
  skip_on_cran()
  skip_on_windows()

  renv_tests_scope()
  renv_scope_envvars(HOME = getwd())
  renv_scope_envvars(tar = Sys.which("tar"))

  # check that we actually set home correctly?
  if (!identical(path.expand("~"), getwd()))
    skip("couldn't override home path")

  # NOTE: in older versions of R, only paths to directory were accepted,
  # so we run out test by attempting to tar up a directory rather than file
  dir.create("subdir")
  writeLines("hello", con = "subdir/a.txt")
  writeLines("goodbye", con = "subdir/b.txt")
  tar("files.tar.gz", files = "subdir", compression = "gzip")
  unlink("subdir", recursive = TRUE)

  # double check the files we have in the archive
  # (renv_archive_list might report the folder itself so test files individually)
  files <- renv_archive_list("files.tar.gz")
  expect_true("subdir/a.txt" %in% files)
  expect_true("subdir/b.txt" %in% files)
  expect_false(file.exists("subdir/a.txt"))
  expect_false(file.exists("subdir/b.txt"))

  archive <- "~/files.tar.gz"
  if (!file.exists(archive))
    skip("archive does not exist in home directory")

  renv_archive_decompress(
    archive = archive,
    exdir   = getwd()
  )

  expect_true(file.exists("subdir/a.txt"))
  expect_true(file.exists("subdir/b.txt"))

})

test_that("tarballs using other compressions are recognized and handled", {

  skip_if_tar_lacks(c("bzip2", "xz"))

  renv_scope_tempdir()
  for (letter in letters)
    writeLines(letter, con = letter)

  for (compression in c("bzip2", "xz")) {

    ext <- paste0(".tar.", switch(compression, bzip2 = "bz2", xz = "xz"))
    tarfile <- renv_scope_tempfile(fileext = ext)
    tar(tarfile, files = ".", compression = compression)

    expect_equal(renv_archive_type(tarfile), "tar")

    expected <- setdiff(basename(renv_archive_list(tarfile)), ".")
    expect_setequal(list.files(), expected)

    expect_equal(renv_archive_read(tarfile, "./a"), "a")

    exdir <- renv_scope_tempfile()
    renv_archive_decompress(tarfile, exdir = exdir)
    expect_setequal(list.files(exdir), list.files())

  }

  expect_equal(renv_archive_type("pkg_1.0.tar.zst"), "tar")
  expect_equal(renv_archive_type("pkg_1.0.tar.zstd"), "tar")
  expect_equal(renv_archive_type("pkg_1.0.zip"), "zip")
  expect_equal(renv_archive_type("pkg_1.0.rds"), "unknown")

})

test_that("corrupt tarballs are rejected with either tar", {
  skip_on_cran()
  skip_if_not_installed("webfakes")

  renv_scope_tempdir()
  writeLines("oh no", con = "pkg_1.0.tar.gz")

  # serve the same contents over HTTP, as local file copies aren't validated
  app <- webfakes::new_app()
  app$get("/pkg_1.0.tar.gz", function(req, res) {
    res$set_type("application/gzip")$send("oh no\n")
  })
  server <- webfakes::new_app_process(app)
  url <- paste0(server$url(), "/pkg_1.0.tar.gz")

  # R's internal tar reports the error itself; an external tar only warns
  # via system(), so renv has to check its exit status
  tars <- c("internal", Sys.which("tar"))
  for (tar in tars[nzchar(tars)]) {

    renv_scope_envvars(TAR = tar)
    expect_error(renv_archive_list("pkg_1.0.tar.gz"))

    destfile <- renv_scope_tempfile("renv-download-", fileext = ".tar.gz")
    expect_error(download(url, destfile = destfile, quiet = TRUE), "archive cannot be read")
    expect_false(file.exists(destfile))

  }

})

test_that("archive type is detected from contents, not just extension", {

  skip_if_tar_lacks(c("bzip2", "xz"))

  renv_scope_tempdir()
  dir.create("pkg")
  writeLines(c("Package: pkg", "Version: 1.0"), con = "pkg/DESCRIPTION")

  tar("pkg.tgz", files = "pkg", compression = "gzip", tar = "internal")
  tar("pkg.tar", files = "pkg", compression = "none", tar = "internal")
  tar("pkg.tbz", files = "pkg", compression = "bzip2", tar = "internal")
  tar("pkg.txz", files = "pkg", compression = "xz", tar = "internal")

  # tarballs served under extensions renv doesn't recognize
  for (tarball in c("pkg.tgz", "pkg.tar", "pkg.tbz", "pkg.txz")) {
    file.copy(tarball, "pkg.bin", overwrite = TRUE)
    expect_equal(renv_archive_type("pkg.bin"), "tar")
    expect_true("pkg/DESCRIPTION" %in% renv_archive_list("pkg.bin"))
  }

  # a gzip tarball saved under a .zip extension
  file.copy("pkg.tgz", "pkg.zip", overwrite = TRUE)
  expect_equal(renv_archive_type("pkg.zip"), "tar")
  expect_equal(renv_description_read("pkg.zip")$Package, "pkg")

  # a zip archive saved under a tarball extension, and under an unknown one
  zipper <- Sys.getenv("R_ZIPCMD", unset = "zip")
  if (nzchar(Sys.which(zipper))) {

    zip("pkg_1.0.zip", files = "pkg", extras = "-q")
    file.copy("pkg_1.0.zip", "pkg_1.0.tar.xz", overwrite = TRUE)
    file.copy("pkg_1.0.zip", "pkg_1.0.bin", overwrite = TRUE)

    for (archive in c("pkg_1.0.zip", "pkg_1.0.tar.xz", "pkg_1.0.bin")) {
      expect_equal(renv_archive_type(archive), "zip")
      expect_equal(renv_description_read(archive)$Package, "pkg")
      exdir <- renv_scope_tempfile()
      renv_archive_decompress(archive, exdir = exdir)
      expect_true(file.exists(file.path(exdir, "pkg/DESCRIPTION")))
    }

  }

  # unrecognized contents fall back to the extension
  writeLines("not an archive", con = "text.tar.gz")
  expect_equal(renv_archive_type("text.tar.gz"), "tar")
  writeLines("not an archive", con = "text.txt")
  expect_equal(renv_archive_type("text.txt"), "unknown")

  # directories and nonexistent paths use the extension alone
  expect_equal(renv_archive_type("pkg"), "unknown")
  expect_equal(renv_archive_type("missing.tar.gz"), "tar")

})

test_that("a tarball whose first entry starts with 'PK' is not taken for a zip", {

  renv_scope_tempdir()
  dir.create("PKtest")
  writeLines(c("Package: PKtest", "Version: 1.0"), con = "PKtest/DESCRIPTION")

  tar("PKtest_1.0.tar.gz", files = "PKtest", compression = "gzip", tar = "internal")
  tar("PKtest_1.0.tar", files = "PKtest", compression = "none", tar = "internal")

  for (archive in c("PKtest_1.0.tar.gz", "PKtest_1.0.tar")) {

    expect_equal(renv_archive_type(archive), "tar")
    expect_true("PKtest/DESCRIPTION" %in% renv_archive_list(archive))
    expect_equal(renv_description_read(archive)$Package, "PKtest")

    exdir <- renv_scope_tempfile()
    renv_archive_decompress(archive, exdir = exdir)
    expect_true(file.exists(file.path(exdir, "PKtest/DESCRIPTION")))

  }

  # 'PK' without the rest of a zip signature falls back to the extension
  writeLines("PKtest is not an archive", con = "text.tar.gz")
  expect_equal(renv_archive_type("text.tar.gz"), "tar")
  writeLines("PKtest is not an archive", con = "text.txt")
  expect_equal(renv_archive_type("text.txt"), "unknown")

  # an empty zip archive holds only its end of central directory record
  writeBin(c(charToRaw("PK"), as.raw(c(0x05, 0x06)), raw(18L)), con = "empty.bin")
  expect_equal(renv_archive_type("empty.bin"), "zip")

})

test_that("compressed files which aren't tarballs aren't treated as archives", {

  renv_scope_tempdir()

  # R's internal tar errors when asked to list a non-tarball, while system
  # tar only warns, so use the internal tar to catch the regression on every
  # platform (#2428)
  renv_scope_envvars(TAR = "internal")

  # PACKAGES.gz and .rds files are gzip / bzip2 / xz streams, but not tarballs
  saveRDS(list(a = 1), "packages.rds")
  saveRDS(list(a = 1), "PACKAGES.rds", compress = "xz")
  saveRDS(list(a = 1), "database.rds", compress = "bzip2")
  con <- gzfile("PACKAGES.gz", open = "w")
  writeLines(c("Package: pkg", "Version: 1.0"), con)
  close(con)

  for (file in c("packages.rds", "PACKAGES.rds", "database.rds", "PACKAGES.gz")) {
    expect_equal(renv_archive_type(file), "unknown")
    expect_false(renv_download_check_archive(file))
  }

  # a compressed non-tarball still falls back to its extension
  file.copy("PACKAGES.gz", "pkg.tar.gz")
  expect_equal(renv_archive_type("pkg.tar.gz"), "tar")

  # downloads of such files aren't rejected as unreadable archives
  url <- paste0("file:", renv_path_normalize("packages.rds"))
  destfile <- renv_scope_tempfile("renv-download-", fileext = ".rds")
  download(url, destfile = destfile, quiet = TRUE)
  expect_equal(readRDS(destfile), list(a = 1))

})

test_that("zstd tarballs are detected from their contents", {

  renv_scope_tempdir()
  dir.create("pkg")
  writeLines(c("Package: pkg", "Version: 1.0"), con = "pkg/DESCRIPTION")

  # tar() only writes zstd when R (>= 4.5) was built with zstd support
  status <- catch(tar("pkg.tar.zst", files = "pkg", compression = "zstd", tar = "internal"))
  skip_if(inherits(status, "error"), "R was built without zstd support")
  expect_true(renv_archive_tar_contains("pkg.tar.zst", "^pkg/DESCRIPTION$"))

  # R's internal tar reads zstd whenever gzfile() does
  renv_scope_envvars(TAR = "internal")

  file.copy("pkg.tar.zst", "pkg.bin")
  expect_equal(renv_archive_type("pkg.bin"), "tar")
  expect_true("pkg/DESCRIPTION" %in% renv_archive_list("pkg.bin"))

  # a zstd-compressed non-tarball isn't an archive
  saveRDS(list(a = 1), "database.rds", compress = "zstd")
  expect_equal(renv_archive_type("database.rds"), "unknown")
  expect_false(renv_download_check_archive("database.rds"))

})

test_that("tarball entries are found by reading the archive's headers", {

  renv_scope_tempdir()

  # Meta comes after a long name and a file filling several blocks
  long <- file.path("pkg", strrep("A", 120L))
  dir.create(long, recursive = TRUE)
  writeLines("Package: pkg", "pkg/DESCRIPTION")
  writeLines(strrep("x", 2000L), "pkg/LICENSE")
  writeLines("data", file.path(long, "file"))
  suppressWarnings(tar("source.tar.gz", files = "pkg", compression = "gzip", tar = "internal"))
  suppressWarnings(tar("source.tar", files = "pkg", compression = "none", tar = "internal"))

  dir.create("pkg/Meta")
  saveRDS(list(), "pkg/Meta/package.rds")
  suppressWarnings(tar("binary.tar.gz", files = "pkg", compression = "gzip", tar = "internal"))
  suppressWarnings(tar("binary.tar", files = "pkg", compression = "none", tar = "internal"))

  pattern <- "^[^/]+/Meta/?$"
  expect_true(renv_archive_tar_contains("binary.tar.gz", pattern))
  expect_true(renv_archive_tar_contains("binary.tar", pattern))
  expect_false(renv_archive_tar_contains("source.tar.gz", pattern))

  # bzip2 and xz are read too; for zstd, see the test of zstd tarballs
  for (compression in c("bzip2", "xz")) {
    tarfile <- paste0("binary.tar.", compression)
    suppressWarnings(tar(tarfile, files = "pkg", compression = compression, tar = "internal"))
    expect_true(renv_archive_tar_contains(tarfile, pattern))
  }

  # a compressed file that isn't a tarball can't be read this way
  con <- gzfile("text.gz", open = "wb")
  writeLines("oh no", con = con)
  close(con)
  expect_null(renv_archive_tar_contains("text.gz", pattern))

  # nor can a tarball with a header that doesn't match its checksum
  bytes <- readBin("binary.tar", what = "raw", n = file.size("binary.tar"))
  bytes[[1L]] <- as.raw(bitwXor(as.integer(bytes[[1L]]), 1L))
  writeBin(bytes, "corrupt.tar")
  expect_null(renv_archive_tar_contains("corrupt.tar", pattern))

  # or one which ends in the middle of an entry
  bytes <- readBin("binary.tar", what = "raw", n = file.size("binary.tar"))
  writeBin(bytes[1:5000], "truncated.tar")
  expect_null(renv_archive_tar_contains("truncated.tar", pattern))

  # or after its last entry, without the blocks of zeroes that end an archive
  expect_false(renv_archive_tar_contains("source.tar", pattern))
  bytes <- readBin("source.tar", what = "raw", n = file.size("source.tar"))
  end <- 512L * ceiling(max(which(bytes != 0L)) / 512L)
  writeBin(bytes[1:end], "truncated.tar")
  expect_null(renv_archive_tar_contains("truncated.tar", pattern))

  # or one with more entries before a match than are read
  expect_null(renv_archive_tar_contains("binary.tar.gz", pattern, limit = 3L))

})

test_that("tarball entries are found in pax archives made by system tar", {

  skip_on_cran()
  tar <- Sys.which("tar")
  skip_if(!nzchar(tar), "tar is not available")

  renv_scope_tempdir()

  long <- file.path("pkg", strrep("A", 120L))
  dir.create(long, recursive = TRUE)
  writeLines("data", file.path(long, "file"))
  writeLines("Package: pkg", "pkg/DESCRIPTION")

  status <- system2(tar, c("--format=pax", "-czf", "source.tar.gz", "pkg"))
  skip_if(status != 0L, "tar can't write pax archives")

  dir.create("pkg/Meta")
  saveRDS(list(), "pkg/Meta/package.rds")
  system2(tar, c("--format=pax", "-czf", "binary.tar.gz", "pkg"))

  pattern <- "^[^/]+/Meta/?$"
  expect_true(renv_archive_tar_contains("binary.tar.gz", pattern))
  expect_false(renv_archive_tar_contains("source.tar.gz", pattern))

})

test_that("tarball entries are found by names too long for their headers", {

  # the paths below are longer than Windows allows
  skip_on_windows()
  renv_scope_tempdir()

  # too long for a ustar header's prefix field, so each path is given by an
  # entry of its own, before the entry it names
  package <- strrep("a", 156L)
  dir.create(file.path(package, "Meta"), recursive = TRUE)
  writeLines("Package: pkg", file.path(package, "DESCRIPTION"))
  saveRDS(list(), file.path(package, "Meta/package.rds"))

  pattern <- "^[^/]+/Meta/?$"
  suppressWarnings(tar("gnu.tar.gz", files = package, compression = "gzip", tar = "internal"))
  expect_true(renv_archive_tar_contains("gnu.tar.gz", pattern))
  expect_equal(renv_package_type("gnu.tar.gz"), "binary")

  tar <- Sys.which("tar")
  skip_if(!nzchar(tar), "tar is not available")
  status <- system2(tar, c("--format=pax", "-czf", "pax.tar.gz", package))
  skip_if(status != 0L, "tar can't write pax archives")
  expect_true(renv_archive_tar_contains("pax.tar.gz", pattern))

})
