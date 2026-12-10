
test_that("snapshotting broken DESCRIPTION files is an error", {

  # a package with no recorded source is looked for in the repositories
  renv_tests_scope_repos()

  # empty file
  file <- renv_scope_tempfile()
  file.create(file)
  expect_error(renv_snapshot_description(file))

  # missing Version field
  fields <- c(Type = "Package", Package = "test")
  renv_dcf_write(fields, file = file)
  expect_error(renv_snapshot_description(file))

})

test_that("we read DESCRIPTION files correctly", {

  contents <- heredoc("
    Package: example
    Description: This is a description.
      Indented fields might have colons: that's fine.
    Depends: apple
    URL: https://posit.co
  ")

  descfile <- renv_scope_tempfile()
  writeLines(contents, con = descfile)
  actual <- renv_description_read(path = descfile)

  expected <- list(
    Package = "example",
    Description = paste(
      "This is a description.",
      "Indented fields might have colons: that's fine."
    ),
    Depends = "apple",
    URL = "https://posit.co"
  )

  expect_equal(actual, expected)

})

test_that("a subdir is ignored when the archive has the package at the top level", {

  renv_scope_tempdir()
  dir.create("example")
  writeLines(c("Package: example", "Version: 1.0.0"), con = "example/DESCRIPTION")
  tar("example.tar.gz", files = "example", compression = "gzip", tar = "internal")

  # a repository archive of a package built from a sub-directory of a git
  # repository doesn't contain that sub-directory, so the DESCRIPTION file
  # should still be found (https://github.com/rstudio/renv/issues/1703)
  desc <- renv_description_read("example.tar.gz", subdir = "pkg")
  expect_equal(desc$Package, "example")

  # but a bogus archive should still be an error
  writeLines("hello", con = "example/DESCRIPTION.txt")
  unlink("example/DESCRIPTION")
  tar("bogus.tar.gz", files = "example", compression = "gzip", tar = "internal")
  expect_error(renv_description_read("bogus.tar.gz", subdir = "pkg"))

})

test_that("reading a not-installed package errors rather than falling back to cwd", {

  # ensure we have a project DESCRIPTION in the working directory, so that
  # the old fallback behavior would have silently read it
  renv_tests_scope()
  writeLines("Package: project", con = "DESCRIPTION")

  # requesting a package that isn't installed should error, not return the
  # working-directory DESCRIPTION (https://github.com/rstudio/renv/issues/2327)
  expect_error(renv_description_read(package = "this.package.does.not.exist"))

})

test_that("we can read a DESCRIPTION file with empty lines", {

  contents <- heredoc("
    Package: example

    Description: Oops! There's a blank line!
  ")

  descfile <- renv_scope_tempfile()
  writeLines(contents, con = descfile)
  actual <- renv_description_read(path = descfile)

  expected <- list(
    Package = "example",
    Description = "Oops! There's a blank line!"
  )

  expect_equal(actual, expected)

})

test_that("version constraints are parsed from dependency fields", {

  field <- "bread (>= 1.0.0), toast (!= 0.1.0), oatmeal"
  parsed <- renv_description_parse_field(field)

  expect_equal(parsed$Package, c("bread", "toast", "oatmeal"))
  expect_equal(parsed$Require, c(">=", "!=", ""))
  expect_equal(parsed$Version, c("1.0.0", "0.1.0", ""))

})
