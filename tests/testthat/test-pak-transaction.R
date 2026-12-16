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

  restore_library <- function(library, packages = NULL, transactional = TRUE, prompt = FALSE) {
    restore(
      lockfile = lockfile,
      library = library,
      transactional = transactional,
      packages = packages,
      prompt = prompt
    )
  }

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
  expect_error(quietly(restore_library(library)), "mock pak failure")
  expect_equal(version(library), "1.0.0")
  expect_setequal(packages(library), "bread")

  library <- create_library()
  write_package(library, "toast", "0.9.0")
  expect_error(
    quietly(restore_library(library, prompt = TRUE)),
    "Aborted."
  )
  expect_equal(version(library), "1.0.0")
  expect_equal(version(library, "toast"), "0.9.0")
  expect_setequal(packages(library), c("bread", "toast"))

  library <- create_library()
  expect_error(
    quietly(restore_library(library, transactional = FALSE)),
    "mock pak failure"
  )
  expect_equal(version(library), "2.0.0")
  expect_setequal(packages(library), c("bread", "biscuit"))

  library <- create_library()
  expect_no_error(quietly(restore_library(library, names(cached))))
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
    expect_error(quietly(restore_library(library)), "mock cache failure")
  })
  expect_equal(version(library), "1.0.0")
  expect_equal(version(library, "biscuit"), "0.5.0")
  expect_setequal(packages(library), c("bread", "biscuit"))

  # A failed second publication must also restore the first package.
  local({
    rename <- renv_pak_restore_entry
    local_mocked_bindings(renv_pak_restore_entry = function(source, target) {
      if (target == file.path(library, "biscuit") && basename(dirname(source)) != ".old") {
        expect_equal(version(library), "2.0.0")
        return(FALSE)
      }
      rename(source, target)
    })
    expect_error(
      quietly(restore_library(library, names(cached))),
      "could not install .*biscuit"
    )
  })
  expect_equal(version(library), "1.0.0")
  expect_equal(version(library, "biscuit"), "0.5.0")
  expect_setequal(packages(library), c("bread", "biscuit"))
  expect_length(packages(staging), 0L)

  # A failed cross-volume copy must precede any live changes.
  local({
    rename <- renv_file_rename
    copy <- renv_file_copy_dir_impl
    local_mocked_bindings(
      renv_file_rename = function(source, target) {
        if (dirname(dirname(source)) == staging)
          return(FALSE)
        rename(source, target)
      },
      renv_file_copy_dir_impl = function(source, target) {
        if (dirname(dirname(source)) != staging)
          return(copy(source, target))
        ensure_directory(target)
        file.copy(file.path(source, "DESCRIPTION"), target)
        warning("mock cross-volume failure")
        invisible(NULL)
      }
    )
    expect_error(
      quietly(restore_library(library, names(cached))),
      "mock cross-volume failure"
    )
    expect_equal(version(library), "1.0.0")
    expect_equal(version(library, "biscuit"), "0.5.0")
    expect_setequal(packages(library), c("bread", "biscuit"))
  })

  if (renv_platform_unix()) local({
    root <- renv_scope_tempfile("renv-staging-")
    renv_scope_envvars(RENV_PATHS_LIBRARY_STAGING = file.path(root, "stage[1]"))
    sibling <- file.path(root, "stage1", "1")
    write_package(sibling, "bread", "3.0.0")
    expect_error(quietly(restore_library(library)), "could not activate staging library|mock pak failure")
    expect_equal(version(sibling), "3.0.0")
    expect_setequal(packages(sibling), "bread")
  })

  # Losing the original library must not redirect publication into the next.
  local({
    first <- create_library()
    second <- create_library()
    moved <- renv_scope_tempfile("renv-moved-library-")
    local_mocked_bindings(
      .package = "pak",
      pkg_install = function(...) {
        expect_true(file.rename(first, moved))
        data.frame(package = character(), type = character())
      }
    )
    expect_error(
      quietly(restore_library(c(first, second))),
      "no longer active"
    )
    expect_setequal(packages(second), "bread")
    expect_equal(version(second), "1.0.0")
  })

  if (renv_platform_unix()) local({
    # neither a new link nor recovery of the old one can replace a rival
    old <- file.path(cache, "older", "bread")
    newer <- file.path(cache, "newer", "bread")
    target <- file.path(cache, "occupied", "bread")
    for (path in c(old, newer, target))
      ensure_parent_directory(path)
    expect_true(file.symlink(cached$bread, old))
    expect_true(file.symlink(cached$bread, newer))
    expect_true(file.symlink(cached$biscuit, target))
    # simulate a rival arriving immediately after the existence check
    local_mocked_bindings(renv_file_exists = function(path) FALSE)
    expect_false(renv_pak_restore_entry(newer, target))
    expect_false(renv_pak_restore_entry(old, target))
    expect_equal(Sys.readlink(target), cached$biscuit)
    expect_true(file.remove(target))
    expect_true(dir.create(target))
    expect_false(renv_pak_restore_entry(newer, target))
    expect_false(renv_pak_restore_recover(newer, target))
    expect_length(packages(target), 0L)
  })

  # A successful commit must respect a concurrent removal.
  local({
    rename <- renv_pak_restore_entry
    local_mocked_bindings(renv_pak_restore_entry = function(source, target) {
      if (target == file.path(library, "biscuit") && basename(dirname(source)) != ".old")
        unlink(file.path(library, "bread"), recursive = TRUE)
      rename(source, target)
    })
    quietly(restore_library(library, names(cached)))
    expect_setequal(packages(library), "biscuit")
  })

  # With links enabled an untouched first installation is rolled back too.
  local({
    renv_scope_options(renv.config.cache.symlinks = TRUE, renv.cache.linkable = TRUE)
    library <- create_library()
    entry <- renv_pak_restore_entry
    local_mocked_bindings(renv_pak_restore_entry = function(source, target) {
      if (target == file.path(library, "biscuit"))
        return(FALSE)
      entry(source, target)
    })
    if (renv_platform_unix()) {
      link <- renv_pak_restore_link
      action <- "deny"
      local_mocked_bindings(renv_pak_restore_link = function(source, target) {
        if (dirname(source) == library) {
          if (action == "deny")
            return(FALSE)
          if (action == "replace") {
            unlink(source)
            write_package(library, "bread", "3.0.0")
          }
        }
        link(source, target)
      })
      # A staged link may succeed while an original link cannot be restored.
      old <- file.path(cache, "old-bread")
      target <- file.path(library, "bread")
      expect_true(file.rename(target, old))
      expect_true(file.symlink(old, target))
      expect_error(
        quietly(restore_library(library, names(cached))),
        "could not prepare cache links"
      )
      expect_equal(Sys.readlink(target), old)
      expect_equal(version(library), "1.0.0")
      action <- "allow"
    }
    expect_error(
      quietly(restore_library(library, names(cached))),
      "could not install .*biscuit"
    )
    expect_equal(version(library), "1.0.0")
    expect_setequal(packages(library), "bread")

    if (renv_platform_unix()) {
      action <- "replace"
      expect_error(
        quietly(restore_library(library, names(cached))),
        "could not prepare cache links"
      )
      expect_equal(version(library), "3.0.0")
    }
  })

  # A copy can preserve a read-only cache mode. Both that copy and a
  # previous installation need to be movable without changing their mode.
  if (renv_platform_unix()) local({
    library <- create_library()
    target <- file.path(library, "bread")
    paths <- c(cached$bread, target)
    defer(Sys.chmod(paths, "0755"))
    expect_true(all(Sys.chmod(paths, "0555")))
    mode <- file.info(paths)$mode
    renv_scope_options(renv.config.copy.method = "cp")

    expect_error(quietly(restore_library(library)), "mock pak failure")
    expect_length(packages(staging), 0L)

    local({
      entry <- renv_pak_restore_entry
      local_mocked_bindings(renv_pak_restore_entry = function(source, target) {
        if (target == file.path(library, "biscuit"))
          return(FALSE)
        entry(source, target)
      })
      expect_error(
        quietly(restore_library(library, names(cached))),
        "could not install .*biscuit"
      )
    })
    expect_equal(version(library), "1.0.0")
    expect_equal(file.info(paths)$mode, mode)
    expect_equal(packages(library), "bread")
    expect_length(packages(staging), 0L)

    expect_no_error(quietly(restore_library(library, "bread")))
    expect_equal(version(library), "2.0.0")
    expect_equal(file.info(paths)$mode, mode)
    expect_equal(packages(library), "bread")
    expect_length(packages(staging), 0L)
  })

  if (renv_platform_unix()) local({
    # A read-only tree containing a link must not expose its target to
    # forced removal, even if the tree itself cannot be discarded.
    root <- renv_scope_tempfile("renv-readonly-")
    shared <- file.path(root, "shared")
    stage <- file.path(root, "stage")
    paths <- c(shared, stage)
    ensure_directory(shared)
    ensure_directory(stage)
    expect_true(file.symlink(shared, file.path(stage, "link")))
    defer(Sys.chmod(paths, "0755"))
    expect_true(all(Sys.chmod(paths, "0555")))
    mode <- file.info(shared)$mode
    if (file.access(stage, 2L) != 0L)
      expect_warning(renv_pak_discard(stage), "could not remove")
    expect_equal(file.info(shared)$mode, mode)
  })

  # A separate copy or link to the same cache entry belongs to another session.
  changes <- c("copy", "repair", "remove", "link")
  if (renv_platform_unix())
    changes <- c(changes, "race", "reuse")
  for (change in changes) local({
    linked <- change %in% c("link", "race")
    renv_scope_options(renv.config.cache.symlinks = linked, renv.cache.linkable = linked)
    library <- create_library()
    bread <- file.path(library, "bread")
    if (change == "reuse") {
      # Simulate reuse of the old directory inode by an identical copy.
      defer(Sys.chmod(c(cached$bread, bread), "0755"))
      expect_true(Sys.chmod(cached$bread, "0555"))
      renv_scope_options(renv.config.copy.method = "cp")
      inode <- renv_pak_inode
      local_mocked_bindings(renv_pak_inode = function(path) {
        if (dir.exists(path)) "100" else inode(path)
      })
    }
    entry <- renv_pak_restore_entry
    local_mocked_bindings(renv_pak_restore_entry = function(source, target) {
      if (target == file.path(library, "biscuit"))
        return(FALSE)
      ok <- entry(source, target)
      if (target == bread && basename(dirname(source)) != ".undo") {
        if (change == "repair") {
          renv_package_augment_description(bread, list(RemoteType = "github"))
        } else if (change != "race") {
          renv_file_remove(bread)
          if (change %in% c("copy", "reuse"))
            renv_file_copy(cached$bread, bread)
          if (change == "link")
            renv_file_link(cached$bread, bread)
        }
      }
      ok
    })
    if (change == "race") {
      # A different user's symlink may be renamed but not hard-linked.
      rename <- renv_file_rename
      link <- renv_pak_restore_link
      local_mocked_bindings(
        renv_file_rename = function(source, target) {
          if (source == bread && basename(dirname(target)) == ".undo") {
            replacement <- file.path(library, "replacement")
            expect_true(file.symlink(cached$bread, replacement))
            expect_true(file.rename(replacement, bread))
          }
          rename(source, target)
        },
        renv_pak_restore_link = function(source, target) {
          basename(dirname(source)) != ".undo" && link(source, target)
        }
      )
    }
    expect_warning(
      expect_error(
        restore_library(library, names(cached)),
        if (change == "remove") "could not install .*bread" else "could not install .*biscuit"
      ),
      "could not roll back 'bread'.*recovery files"
    )
    if (change == "remove")
      expect_false(renv_file_exists(bread))
    else
      expect_equal(version(library), "2.0.0")
    if (change == "repair") {
      expect_equal(renv_description_read(bread)$RemoteType, "github")
      expect_equal(packages(bread), "DESCRIPTION")
    }
    if (linked && renv_platform_unix())
      expect_equal(Sys.readlink(bread), cached$bread)
    recovery <- grep("^[.]renv-publish-", packages(library), value = TRUE)
    expect_length(recovery, 1L)
    expect_equal(version(file.path(library, recovery, ".old")), "1.0.0")
  })

  # Exercise the Windows path budget with a short staging root and a
  # destination at which only the final package paths fit.
  local({
    root <- renv_scope_tempfile("renv-paths-")
    stage <- file.path(root, "s", "1")
    library <- file.path(root, strrep("l", max(1L, 237L - nchar(root))))
    write_package(library, "bread", "1.0.0")
    entry <- renv_pak_restore_entry
    local_mocked_bindings(
      renv_platform_windows = function() TRUE,
      renv_pak_restore_entry = function(source, target) {
        if (dirname(target) == library && basename(dirname(source)) != ".old") {
          expect_lt(nchar(file.path(source, "DESCRIPTION")), 260L)
          expect_true(all(nchar(file.path(target, packages(source))) < 260L))
          if (fail && basename(target) == "biscuit")
            return(FALSE)
        }
        entry(source, target)
      }
    )
    for (fail in c(TRUE, FALSE)) {
      write_package(stage, "bread", "2.0.0")
      write_package(stage, "biscuit", "1.0.0")
      publish <- function() renv_pak_restore_publish(names(cached), stage, library, NULL)
      if (fail) {
        expect_error(publish(), "could not install .*biscuit")
        expect_equal(version(library), "1.0.0")
        expect_equal(packages(library), "bread")
      } else {
        expect_no_error(publish())
        expect_equal(version(library), "2.0.0")
        expect_setequal(packages(library), names(cached))
      }
    }
  })

  # Simulate Windows junction finalization on every platform. A failure
  # should leave the complete copy alone, without attempting a second copy.
  local({
    local_mocked_bindings(
      renv_platform_windows = function() TRUE,
      renv_file_copy_dir_impl = function(source, target) {
        copies <<- copies + 1L
        write_package(dirname(target), "bread", "2.0.0")
        copies == 1L && file.create(file.path(target, "complete"))
      },
      renv_file_junction = function(source, target) {
        if (action == "missing")
          stop("cache unavailable")
        if (action == "failed")
          return(FALSE)
        unlink(file.path(library, "bread"), recursive = TRUE)
        if (action == "replaced")
          write_package(library, "bread", "3.0.0")
        write_package(dirname(target), "bread", "2.0.0")
        TRUE
      }
    )
    for (action in c("missing", "failed", "removed", "replaced")) {
      library <- create_library()
      copies <- 0L
      expect_no_error(renv_pak_restore_publish("bread", cache, library, cached["bread"]))
      expect_equal(copies, 1L)
      if (action == "removed") {
        expect_length(packages(library), 0L)
      } else if (action == "replaced") {
        expect_equal(version(library), "3.0.0")
      } else {
        expect_setequal(packages(file.path(library, "bread")), c("DESCRIPTION", "complete"))
      }
    }
  })

  # A concurrent installation must survive even if the cache copy fails.
  library <- create_library()
  local({
    local_mocked_bindings(renv_file_copy_dir_impl = function(source, target) {
      write_package(library, "bread", "3.0.0")
      stop("copy interrupted")
    })
    expect_error(quietly(restore_library(library)), "copy interrupted")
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
      expect_error(quietly(restore_library(library)), "mock pak failure")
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
    expect_error(quietly(restore_library(library)), "missing staged package 'biscuit'")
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
    expect_error(quietly(restore_library(library)), "mock pak failure")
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
  expect_no_error(quietly(restore_library(library)))
  expect_equal(version(library), "2.0.0")
  expect_setequal(packages(library), c("bread", "biscuit"))

})
