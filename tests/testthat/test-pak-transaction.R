test_that("transactional restore rolls back cache changes on pak errors (#2659)", {

  skip_if_not_installed("pak")
  renv_namespace_load("pak")
  project <- renv_tests_scope()
  renv_scope_options(
    renv.config.pak.enabled = TRUE,
    renv.config.cache.symlinks = FALSE
  )

  record <- function(package, version) {
    list(Package = package, Version = version, Source = "Repository")
  }

  write_package <- function(root, package, version) {
    path <- file.path(root, package)
    ensure_directory(path)
    writeLines(
      c(paste("Package:", package), paste("Version:", version)),
      file.path(path, "DESCRIPTION")
    )
    path
  }

  create_library <- function() {
    library <- renv_scope_tempfile("renv-transactional-library-", scope = parent.frame())
    write_package(library, "bread", "1.0.0")
    library
  }

  version <- function(library, package = "bread") {
    path <- file.path(library, package, "DESCRIPTION")
    unname(read.dcf(path, fields = "Version")[1L, 1L])
  }

  packages <- function(library) list.files(library, all.files = TRUE, no.. = TRUE)

  cache <- renv_scope_tempfile("renv-tempcache-")
  cached <- list(
    bread = write_package(cache, "bread", "2.0.0"),
    biscuit = write_package(cache, "biscuit", "1.0.0")
  )

  lockfile <- renv_lockfile_init(project = project)
  lockfile$Packages <- list(
    bread = record("bread", "2.0.0"),
    biscuit = record("biscuit", "1.0.0"),
    toast = record("toast", "1.0.0")
  )

  local_mocked_bindings(
    proceed = function(...) TRUE,
    renv_pak_init = function(...) invisible(NULL),
    renv_graph_install_cache_find = function(record, project) cached[[record$Package]]
  )
  fail <- TRUE
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ask) {
      if (ask)
        stop("Aborted.", call. = FALSE)
      if (fail)
        stop("mock pak failure", call. = FALSE)
      data.frame(package = character(), type = character())
    }
  )

  library <- create_library()
  expect_error(
    quietly(restore(lockfile = lockfile, library = library,
                    transactional = TRUE, prompt = FALSE)),
    "mock pak failure"
  )
  expect_equal(version(library), "1.0.0")
  expect_setequal(packages(library), "bread")

  library <- create_library()
  write_package(library, "toast", "0.9.0")
  expect_error(
    quietly(restore(lockfile = lockfile, library = library,
                    transactional = TRUE, prompt = TRUE)),
    "Aborted."
  )
  expect_equal(version(library), "1.0.0")
  expect_equal(version(library, "toast"), "0.9.0")
  expect_setequal(packages(library), c("bread", "toast"))

  library <- create_library()
  expect_error(
    quietly(restore(lockfile = lockfile, library = library,
                    transactional = FALSE, prompt = FALSE)),
    "mock pak failure"
  )
  expect_equal(version(library), "2.0.0")
  expect_setequal(packages(library), c("bread", "biscuit"))

  library <- create_library()
  expect_no_error(
    quietly(restore(lockfile = lockfile, library = library,
                    transactional = TRUE, packages = names(cached), prompt = FALSE))
  )
  expect_equal(version(library), "2.0.0")
  expect_setequal(packages(library), c("bread", "biscuit"))

  # The original installation must remain recoverable if rollback fails.
  check_conflict <- function(message, current) {
    expect_warning(
      expect_error(
        restore(lockfile = lockfile, library = library, transactional = TRUE, prompt = FALSE),
        "mock pak failure"
      ),
      message
    )
    backup <- grep("^[.]renv-backup-", packages(library), value = TRUE)
    expect_length(backup, 1L)
    expect_setequal(packages(library), c("bread", backup))
    expect_equal(version(library), current)
    expect_equal(version(library, backup), "1.0.0")
  }

  library <- create_library()
  local({
    remove <- renv_file_remove
    local_mocked_bindings(renv_file_remove = function(path) {
      if (basename(path) != "bread")
        remove(path)
    })
    check_conflict("could not remove .*bread.* during pak rollback", "2.0.0")
  })

  # Another session replaces bread while pak is running.
  library <- create_library()
  local({
    local_mocked_bindings(
      .package = "pak",
      pkg_install = function(pkg, ask) {
        expect_true(file.rename(file.path(library, "bread"), file.path(library, "other")))
        write_package(library, "bread", "3.0.0")
        unlink(file.path(library, "other"), recursive = TRUE)
        stop("mock pak failure")
      }
    )
    check_conflict("bread.*changed during pak restore", "3.0.0")
  })

  if (renv_platform_unix()) local({
    renv_scope_options(renv.config.cache.symlinks = TRUE, renv.cache.linkable = TRUE)
    library <- renv_paths_library()
    ensure_directory(library)
    original <- write_package(file.path(cache, "old"), "bread", "1.0.0")
    expect_true(file.symlink(original, file.path(library, "bread")))
    local_mocked_bindings(
      .package = "pak",
      pkg_install = function(pkg, ask) {
        links <- Sys.readlink(file.path(library, names(cached)))
        expect_equal(links, unname(unlist(cached)))
        stop("mock pak failure")
      }
    )
    expect_error(
      quietly(restore(lockfile = lockfile, library = library,
                      transactional = TRUE, prompt = FALSE)),
      "mock pak failure"
    )
    expect_setequal(packages(library), "bread")
    expect_equal(Sys.readlink(file.path(library, "bread")), original)
    expect_equal(version(library), "1.0.0")
    expect_equal(version(cache), "2.0.0")
    expect_equal(version(cache, "biscuit"), "1.0.0")
  })

  fail <- FALSE
  library <- create_library()
  expect_no_error(
    quietly(restore(lockfile = lockfile, library = library,
                    transactional = TRUE, prompt = FALSE))
  )
  expect_equal(version(library), "2.0.0")
  expect_setequal(packages(library), c("bread", "biscuit"))

})
