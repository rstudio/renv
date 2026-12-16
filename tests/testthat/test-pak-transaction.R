test_that("transactional restore rolls back cache changes on pak errors (#2659)", {

  skip_if_not_installed("pak")
  renv_namespace_load("pak")
  project <- renv_tests_scope()
  staging <- renv_scope_tempfile("renv-custom-staging-")
  renv_scope_envvars(RENV_PATHS_LIBRARY_STAGING = staging)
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
      expect_true(renv_path_same(dirname(renv_libpaths_active()), staging))
      ensure_directory(file.path(renv_libpaths_active(), "_cache"))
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

  # A failed second cache install must leave both originals intact.
  library <- create_library()
  write_package(library, "biscuit", "0.5.0")
  local({
    copy <- renv_file_copy
    local_mocked_bindings(renv_file_copy = function(source, target, ...) {
      if (basename(target) == "biscuit")
        stop("mock cache failure")
      copy(source, target, ...)
    })
    expect_error(
      quietly(restore(lockfile = lockfile, library = library,
                      transactional = TRUE, prompt = FALSE)),
      "mock cache failure"
    )
  })
  expect_equal(version(library), "1.0.0")
  expect_equal(version(library, "biscuit"), "0.5.0")
  expect_setequal(packages(library), c("bread", "biscuit"))

  # A failed second publication must also restore the first package.
  local({
    move <- renv_file_move
    local_mocked_bindings(renv_file_move = function(source, target, ...) {
      if (dirname(dirname(source)) == staging && basename(target) == "biscuit")
        stop("mock publication failure")
      move(source, target, ...)
    })
    expect_error(
      quietly(restore(lockfile = lockfile, library = library,
                      transactional = TRUE, packages = names(cached), prompt = FALSE)),
      "mock publication failure"
    )
  })
  expect_equal(version(library), "1.0.0")
  expect_equal(version(library, "biscuit"), "0.5.0")
  expect_setequal(packages(library), c("bread", "biscuit"))
  expect_length(packages(staging), 0L)

  # A concurrent installation must survive even if the cache copy fails.
  library <- create_library()
  local({
    local_mocked_bindings(renv_file_copy_dir_impl = function(source, target) {
      write_package(library, "bread", "3.0.0")
      stop("copy interrupted")
    })
    expect_error(
      quietly(restore(lockfile = lockfile, library = library,
                      transactional = TRUE, prompt = FALSE)),
      "copy interrupted"
    )
  })
  expect_equal(version(library), "3.0.0")
  expect_setequal(packages(library), "bread")

  if (renv_platform_unix()) local({
    renv_scope_options(renv.config.cache.symlinks = TRUE, renv.cache.linkable = TRUE)
    library <- renv_paths_library()
    ensure_directory(library)
    original <- write_package(file.path(cache, "old"), "bread", "1.0.0")
    target <- file.path(library, "bread")
    expect_true(file.symlink(original, target))
    replace <- FALSE
    local_mocked_bindings(
      .package = "pak",
      pkg_install = function(pkg, ask) {
        links <- Sys.readlink(file.path(renv_libpaths_active(), names(cached)))
        expect_equal(links, unname(unlist(cached)))
        expect_equal(Sys.readlink(target), original)
        if (replace) {
          unlink(target)
          expect_true(file.symlink(cached$bread, target))
        }
        stop("mock pak failure")
      }
    )
    for (replace in c(FALSE, TRUE)) {
      expect_error(
        quietly(restore(lockfile = lockfile, library = library,
                        transactional = TRUE, prompt = FALSE)),
        "mock pak failure"
      )
      expect_setequal(packages(library), "bread")
      expect_equal(Sys.readlink(target), if (replace) cached$bread else original)
      expect_equal(version(cache), "2.0.0")
      expect_equal(version(cache, "biscuit"), "1.0.0")
    }
  })

  # A staged link can lose its target while pak runs.
  if (renv_platform_unix()) local({
    renv_scope_options(renv.config.cache.symlinks = TRUE, renv.cache.linkable = TRUE)
    library <- create_library()
    removed <- file.path(cache, "away")
    local_mocked_bindings(
      .package = "pak",
      pkg_install = function(pkg, ask) {
        expect_true(file.rename(cached$biscuit, removed))
        data.frame(package = character(), type = character())
      }
    )
    expect_error(
      quietly(restore(lockfile = lockfile, library = library,
                      transactional = TRUE, prompt = FALSE)),
      "missing staged package 'biscuit'"
    )
    expect_true(file.rename(removed, cached$biscuit))
    expect_setequal(packages(library), "bread")
    expect_equal(version(library), "1.0.0")
    expect_length(packages(staging), 0L)
  })

  if (renv_platform_unix()) local({
    root <- renv_scope_tempfile("renv-transactional-")
    library <- file.path(root, "lib?")
    sibling <- file.path(root, "lib1")
    write_package(library, "bread", "1.0.0")
    local_mocked_bindings(
      .package = "pak",
      pkg_install = function(pkg, ask) {
        write_package(sibling, "bread", "3.0.0")
        stop("mock pak failure")
      }
    )
    expect_error(
      quietly(restore(lockfile = lockfile, library = library,
                      transactional = TRUE, prompt = FALSE)),
      "mock pak failure"
    )
    expect_setequal(packages(library), "bread")
    expect_equal(version(library), "1.0.0")
    expect_equal(version(sibling), "3.0.0")
  })

  # Simulate a filesystem where the directory metadata alone cannot
  # distinguish a staged package from an existing installation.
  fail <- FALSE
  library <- create_library()
  same <- renv_file_same
  local_mocked_bindings(renv_file_same = function(source, target) {
    if (dirname(dirname(source)) == staging && dirname(target) == library && dir.exists(target))
      return(TRUE)
    same(source, target)
  })
  expect_no_error(
    quietly(restore(lockfile = lockfile, library = library,
                    transactional = TRUE, prompt = FALSE))
  )
  expect_equal(version(library), "2.0.0")
  expect_setequal(packages(library), c("bread", "biscuit"))

})
