
test_that("cache_list reports distinct package versions from the configured caches", {
  roots <- c(renv_scope_tempfile(), renv_scope_tempfile())
  renv_scope_binding(the, "prefix", NULL)
  renv_scope_envvars(
    RENV_PATHS_CACHE = paste(roots, collapse = ";"),
    RENV_PATHS_PREFIX = "test-prefix",
    RENV_PATHS_VERSION = "R-current"
  )

  empty <- data_frame(
    Package  = character(),
    Version  = character(),
    Platform = character()
  )
  expect_identical(cache_list(), empty)
  expect_identical(cache_list(all = TRUE), empty)

  paths <- renv_paths_cache()
  other <- file.path(dirname(dirname(paths[[2L]])), "R-older", R.version$platform)
  entries <- c(
    file.path(paths, "bread/2.0/hash1/bread"),
    file.path(paths[[1L]], "bread/2.0/hash2/bread"),
    file.path(paths[[1L]], "bread/2.1/hash7/bread"),
    file.path(paths[[2L]], "bread/2.2/hash8/bread"),
    file.path(other, "bread/1.0/hash3/bread"),
    file.path(roots[[1L]], renv_cache_version(), "R-older",
              R.version$platform, "bread/0.9/hash5/bread")
  )
  for (entry in entries) {
    ensure_directory(entry)
    writeLines("Package: bread", file.path(entry, "DESCRIPTION"))
  }

  partial <- file.path(paths[[1L]], "toast/1.0/hash4/toast")
  ensure_directory(partial)

  current <- cache_list()
  expect_identical(current$Package, rep("bread", 3L))
  expect_setequal(current$Version, c("2.0", "2.1", "2.2"))
  version <- renv_bootstrap_platform_prefix_default()
  expect_identical(
    unique(current$Platform),
    paste("test-prefix", version, R.version$platform, sep = "/")
  )

  # An explicit prefix doesn't hide the entries cached without it.
  expected <- c(
    paste("bread", c("2.0", "2.1", "2.2"), paste0("test-prefix/", version)),
    "bread 1.0 test-prefix/R-older",
    "bread 0.9 R-older"
  )
  inventory <- cache_list(all = TRUE)
  expect_setequal(
    do.call(paste, inventory),
    paste(expected, R.version$platform, sep = "/")
  )

  # A prefix already used in this session should not leak into a new one.
  renv_scope_envvars(RENV_PATHS_PREFIX = "other-prefix")
  entry <- file.path(
    roots[[1L]],
    renv_cache_version(),
    "other-prefix",
    renv_bootstrap_platform_prefix_default(),
    R.version$platform,
    "toast/1.0/hash6/toast"
  )
  ensure_directory(entry)
  writeLines("Package: toast", file.path(entry, "DESCRIPTION"))
  expected <- data_frame(
    Package  = "toast",
    Version  = "1.0",
    Platform = paste("other-prefix", version, R.version$platform, sep = "/")
  )
  expect_identical(cache_list(), expected)
  inventory <- cache_list(all = TRUE)
  expect_identical(nrow(inventory), 6L)
  expect_identical(inventory[inventory$Package == "toast", ], expected)
})

test_that("cache_list includes unprefixed entries when the prefix is automatic", {
  root <- renv_scope_tempfile()
  renv_scope_binding(the, "prefix", NULL)
  renv_scope_envvars(
    RENV_PATHS_CACHE = root,
    RENV_PATHS_PREFIX = NULL,
    RENV_PATHS_PREFIX_AUTO = "TRUE",
    RENV_PATHS_VERSION = "R-current"
  )
  local_mocked_bindings(renv_bootstrap_platform_prefix_auto = function() "test-os")

  entries <- c(
    renv_paths_cache("bread/2.0/hash1/bread"),
    file.path(root, renv_cache_version(), "test-os/R-older",
              "other-platform", "toast/2.0/hash3/toast"),
    file.path(root, renv_cache_version(), "R-older",
              R.version$platform, "bread/1.0/hash2/bread")
  )
  for (entry in entries) {
    ensure_directory(entry)
    writeLines(paste("Package:", basename(entry)), file.path(entry, "DESCRIPTION"))
  }

  expected <- data_frame(
    Package  = "bread",
    Version  = "2.0",
    Platform = paste(
      "test-os",
      renv_bootstrap_platform_prefix_default(),
      R.version$platform,
      sep = "/"
    )
  )
  expect_identical(cache_list(), expected)
  inventory <- cache_list(all = TRUE)
  expect_setequal(
    paste(inventory$Package, inventory$Version),
    c("bread 1.0", "bread 2.0", "toast 2.0")
  )
})

test_that("cache_list(all = TRUE) lists every layout whatever the prefix mode", {
  root <- renv_scope_tempfile()
  renv_scope_binding(the, "prefix", NULL)
  renv_scope_envvars(
    RENV_PATHS_CACHE = root,
    RENV_PATHS_PREFIX = NULL,
    RENV_PATHS_VERSION = NULL
  )

  # platform, version and hash of each entry
  entries <- c(
    "test-os/R-4.6/test-platform 1.0 hash1",
    "test-os/R-4.6/test-platform 1.0 hash2",
    "test-os/R-4.5/test-platform 0.9 hash3",
    "R-4.3/test-platform 0.8 hash4",
    "R-4.3/test-platform 1.0 hash5",
    "linux-ubuntu-noble/R-4.6/x86_64-pc-linux-gnu 0.7 hash6",
    "team/linux/R-4.5/test-platform 0.6 hash7"
  )

  for (entry in strsplit(entries, " ", fixed = TRUE)) {
    path <- file.path(
      root,
      renv_cache_version(),
      entry[[1L]],
      "bread",
      entry[[2L]],
      entry[[3L]],
      "bread"
    )
    ensure_directory(path)
    writeLines(
      c("Package: bread", paste("Version:", entry[[2L]])),
      file.path(path, "DESCRIPTION")
    )
  }

  expected <- sort(c(
    "bread 1.0 test-os/R-4.6/test-platform",
    "bread 0.9 test-os/R-4.5/test-platform",
    "bread 0.8 R-4.3/test-platform",
    "bread 1.0 R-4.3/test-platform",
    "bread 0.7 linux-ubuntu-noble/R-4.6/x86_64-pc-linux-gnu",
    "bread 0.6 team/linux/R-4.5/test-platform"
  ))

  modes <- list(
    list(RENV_PATHS_PREFIX_AUTO = "TRUE"),
    list(RENV_PATHS_PREFIX_AUTO = "FALSE"),
    list(RENV_PATHS_PREFIX = "test-os"),
    list(RENV_PATHS_PREFIX = "team/linux")
  )

  for (mode in modes) {
    renv_scope_envvars(list = mode)
    inventory <- cache_list(all = TRUE)
    expect_named(inventory, c("Package", "Version", "Platform"))
    expect_identical(sort(do.call(paste, inventory)), expected)
  }

  # The running session's platform is listed once, however its prefix is
  # spelled.
  renv_scope_envvars(RENV_PATHS_PREFIX = ".")
  path <- file.path(
    root,
    renv_cache_version(),
    renv_bootstrap_platform_prefix(),
    "toast/1.0/hash8/toast"
  )
  ensure_directory(path)
  writeLines("Package: toast", file.path(path, "DESCRIPTION"))
  inventory <- cache_list(all = TRUE)
  expect_identical(sum(inventory$Package == "toast"), 1L)
})

test_that("issues within the cache are reported", {
  skip_on_cran()

  # use a temporary cache for this test as we're going
  # to mutate and invalidate it
  tempcache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(tempcache)
  renv_scope_envvars(RENV_PATHS_CACHE = tempcache)

  # initialize project
  renv_tests_scope("breakfast")
  init()

  # find packages in the cache
  cache <- renv_cache_list()

  # diagnostics for missing DESCRIPTION
  bread <- renv_cache_list(packages = "bread")
  descpath <- file.path(bread, "DESCRIPTION")
  unlink(descpath)
  if (length(descpath) > 1L) {
    writeLines(descpath)
    stop("unexpected descpath")
  }


  # diagnostics for bad hash
  breakfast <- renv_cache_list(packages = "breakfast")
  descpath <- file.path(breakfast, "DESCRIPTION")
  if (length(descpath) > 1L) {
    writeLines(descpath)
    stop("unexpected descpath")
  }

  desc <- renv_description_read(descpath)
  desc$Version <- "2.0.0"
  renv_dcf_write(desc, file = descpath)

  # Neither the missing nor the inconsistent DESCRIPTION can be listed.
  inventory <- cache_list()
  expect_false(any(inventory$Package %in% c("bread", "breakfast")))

  # check problems explicitly
  problems <- renv_cache_diagnose(verbose = FALSE)
  expect_true(nrow(problems) == 2)

})

test_that("use.cache project setting is honored", {
  skip_on_os("windows")

  renv_tests_scope("breakfast")

  init()

  packages <- list.files(renv_paths_library(), full.names = TRUE)
  types <- renv_file_type(packages)
  expect_true(all(types == "symlink"))

  settings$use.cache(FALSE)

  packages <- list.files(renv_paths_library(), full.names = TRUE)
  types <- renv_file_type(packages)
  expect_true(all(types == "directory"))

  settings$use.cache(TRUE)

  packages <- list.files(renv_paths_library(), full.names = TRUE)
  types <- renv_file_type(packages)
  expect_true(all(types == "symlink"))

})

test_that("package installation does not fail with non-writable cache", {
  skip_on_os("windows")

  renv_tests_scope()

  cache <- renv_scope_tempfile("renv-cache-")
  dir.create(cache, mode = "0555")
  renv_scope_envvars(RENV_PATHS_CACHE = cache)

  init()
  records <- install("bread")
  expect_true(records$bread$Package == "bread")

  location <- find.package("bread")
  type <- renv_file_type(location)
  expect_false(type == "symlink")

})

test_that("the cache is used even if RENV_PATHS_LIBRARY is non-canonical", {
  skip_on_os("windows")

  libpath <- renv_scope_tempfile("renv-library")
  ensure_directory(libpath)
  renv_scope_envvars(RENV_PATHS_LIBRARY = file.path(libpath, "."))

  renv_tests_scope("bread")
  init()
  remove("bread")
  restore()

  bread <- system.file(package = "bread")
  expect_true(renv_file_type(bread) == "symlink")

})

test_that("malformed folders in the cache are ignored", {
  skip_on_cran()
  renv_tests_scope()

  cachepath <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cachepath)

  badpath <- renv_paths_cache("a-b/c-d/e-f/g-h/i-j")
  dir.create(dirname(badpath), recursive = TRUE)
  file.create(badpath)

  paths <- list.files(renv_paths_cache(), recursive = TRUE)
  expect_length(paths, 1)

  paths <- renv_cache_list()
  expect_length(paths, 0)

})

test_that("corrupt Meta/package.rds is detected", {
  skip_on_cran()
  renv_tests_scope()

  cachepath <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cachepath)

  init()
  install("bread")

  path <- renv_cache_find(list(Package = "bread", Version = "1.0.0"))
  expect_true(nzchar(path) && file.exists(path))

  metapath <- file.path(path, "Meta/package.rds")
  expect_true(file.exists(metapath))

  writeLines("whoops!", con = file.path(path, "Meta/package.rds"))

  diagnostics <- renv_cache_diagnose(verbose = FALSE)

  expect_true(is.data.frame(diagnostics))
  expect_true(nrow(diagnostics) == 1)
  expect_true(diagnostics$Package == "bread")
  expect_true(diagnostics$Version == "1.0.0")

})

test_that("invalid Built field is detected", {

  skip_on_cran()
  renv_tests_scope()

  cachepath <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cachepath)

  init()
  install("bread")

  path <- renv_cache_find(list(Package = "bread", Version = "1.0.0"))
  expect_true(nzchar(path) && file.exists(path))

  descpath <- file.path(path, "DESCRIPTION")
  contents <- readLines(descpath)

  old <- paste("R", getRversion())
  new <- paste("R 1.0.0")
  replaced <- gsub(old, new, contents)
  writeLines(replaced, con = descpath)

  diagnostics <- renv_cache_diagnose(verbose = FALSE)

  expect_true(is.data.frame(diagnostics))
  expect_true(nrow(diagnostics) == 1)
  expect_true(diagnostics$Package == "bread")
  expect_true(diagnostics$Version == "1.0.0")

})

test_that("a cache entry containing the wrong package is detected", {

  skip_on_cran()
  renv_tests_scope()

  cachepath <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cachepath)

  init()
  install("bread")

  path <- renv_cache_find(list(Package = "bread", Version = "1.0.0"))
  expect_true(nzchar(path) && file.exists(path))

  # rewrite the DESCRIPTION so the slot claims to hold a different package,
  # simulating a corrupted cache entry (e.g. from a concurrent write race)
  descpath <- file.path(path, "DESCRIPTION")
  desc <- renv_description_read(descpath)
  desc$Package <- "toast"
  renv_dcf_write(desc, file = descpath)

  diagnostics <- renv_cache_diagnose(verbose = FALSE)

  expect_true(is.data.frame(diagnostics))
  expect_true(nrow(diagnostics) == 1)
  expect_true(diagnostics$Package == "bread")
  expect_true(diagnostics$Version == "1.0.0")

})

test_that("a cache entry containing the wrong package is not installed", {

  skip_on_cran()
  renv_tests_scope()

  cachepath <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cachepath)

  init()
  install("bread")

  path <- renv_cache_find(list(Package = "bread", Version = "1.0.0"))
  expect_true(renv_cache_package_validate(path))

  # corrupt the slot so it holds a different package
  descpath <- file.path(path, "DESCRIPTION")
  desc <- renv_description_read(descpath)
  desc$Package <- "toast"
  renv_dcf_write(desc, file = descpath)

  expect_warning(valid <- renv_cache_package_validate(path))
  expect_false(valid)

  inventory <- cache_list()
  expect_false(any(inventory$Package %in% c("bread", "toast")))

  # A valid copy in a different slot should still be listed exactly once.
  duplicate <- file.path(dirname(dirname(path)), "another-hash", "bread")
  ensure_directory(duplicate)
  desc$Package <- "bread"
  renv_dcf_write(desc, file = file.path(duplicate, "DESCRIPTION"))
  inventory <- cache_list(all = TRUE)
  expect_identical(inventory$Version[inventory$Package == "bread"], "1.0.0")

})

test_that("packages moved into a cache on another filesystem appear atomically", {

  skip_on_cran()
  skip_on_os("windows")
  renv_tests_scope()

  cachepath <- renv_scope_tempfile("renv-cache-")
  ensure_directory(cachepath)
  cachepath <- renv_path_normalize(cachepath)
  renv_scope_envvars(RENV_PATHS_CACHE = cachepath)

  # simulate a cache living on a different filesystem than the library:
  # renames into the cache fail unless the source already lives in the cache
  rename <- get("renv_file_rename", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_file_rename",
    replacement = function(source, target) {
      intocache <- renv_path_within(target, cachepath)
      fromcache <- renv_path_within(source, cachepath)
      if (intocache && !fromcache)
        return(FALSE)
      rename(source, target)
    }
  )

  # record where copies into the cache are written, and whether the final
  # cache path was already visible, or the cache lock held, while the copy
  # was in progress
  copies <- new.env(parent = emptyenv())
  impl <- get("renv_file_copy_dir_impl", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_file_copy_dir_impl",
    replacement = function(source, target) {
      if (renv_path_within(target, cachepath)) {
        final <- file.path(dirname(target), basename(source))
        copies[[renv_path_normalize(final)]] <- list(
          tempdir = basename(target),
          visible = file.exists(final),
          locked  = file.exists(file.path(dirname(target), ".cache.lock"))
        )
      }
      impl(source, target)
    }
  )

  init()
  install("bread")

  record <- renv_snapshot_description(package = "bread")
  cache <- renv_cache_find(record)
  libpath <- file.path(renv_paths_library(), "bread")

  # the package was copied into the cache (not renamed) ...
  copy <- copies[[renv_path_normalize(cache)]]
  expect_false(is.null(copy))

  # ... via a temporary sibling, and the final path only appeared afterwards
  expect_match(copy$tempdir, "^\\.renv-copy-")
  expect_false(copy$visible)

  # ... and other sessions weren't kept waiting on the cache lock meanwhile
  expect_false(copy$locked)

  # the cache entry is complete, and the library links to it
  expect_true(renv_cache_package_validate(cache))
  expect_true(file.exists(file.path(cache, "Meta", "package.rds")))
  expect_equal(renv_file_type(libpath), "symlink")
  expect_true(renv_file_same(cache, libpath))

  # no temporary directories were left behind in the cache
  leftovers <- list.files(dirname(cache), pattern = "^\\.renv-", all.files = TRUE)
  expect_length(leftovers, 0L)

})

test_that("a package copied into the cache stays in the library", {

  skip_on_cran()
  renv_tests_scope()

  cachepath <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cachepath)
  renv_scope_options(renv.config.cache.symlinks = FALSE)

  init()
  install("bread")

  record <- renv_snapshot_description(package = "bread")
  cache <- renv_cache_find(record)
  libpath <- file.path(renv_paths_library(), "bread")

  expect_true(renv_cache_package_validate(cache))
  expect_equal(renv_file_type(libpath), "directory")
  expect_true(file.exists(file.path(libpath, "DESCRIPTION")))

  leftovers <- list.files(dirname(cache), pattern = "^\\.renv-", all.files = TRUE)
  expect_length(leftovers, 0L)

})

test_that("a package already in the cache isn't copied there again", {

  skip_on_cran()
  renv_tests_scope()

  cachepath <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cachepath)
  renv_scope_options(renv.config.cache.symlinks = FALSE)

  init()
  install("bread")

  record <- renv_snapshot_description(package = "bread")
  cache <- renv_cache_find(record)
  file.create(file.path(cache, "sentinel"))

  # another session that installed the same package finds it cached already
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_file_copy_dir_impl",
    replacement = function(source, target) {
      stop("unexpected copy into the cache")
    }
  )

  expect_true(renv_cache_synchronize(record, linkable = FALSE))
  expect_true(file.exists(file.path(cache, "sentinel")))

})

test_that("packages can be cached when the cache really is on another filesystem", {

  skip_on_cran()
  skip_if_not(renv_platform_linux(), "requires a Linux tmpfs mount")

  # use /dev/shm (normally a tmpfs mount) as a cache on a separate filesystem
  shm <- "/dev/shm"
  skip_if_not(dir.exists(shm) && file.access(shm, mode = 2L) == 0L, "/dev/shm is not writable")

  device <- function(path) {
    out <- catchall(system2("stat", c("-c", "%d", renv_shell_path(path)), stdout = TRUE))
    if (inherits(out, "condition")) NA_character_ else out
  }

  renv_tests_scope()
  skip_if(is.na(device(shm)) || identical(device(shm), device(tempdir())), "/dev/shm is not a separate filesystem")

  cachepath <- renv_scope_tempfile("renv-cache-", tmpdir = shm)
  renv_scope_envvars(RENV_PATHS_CACHE = cachepath)

  init()
  install("bread")

  record <- renv_snapshot_description(package = "bread")
  cache <- renv_cache_find(record)
  libpath <- file.path(renv_paths_library(), "bread")

  expect_true(renv_path_within(cache, shm))
  expect_true(renv_cache_package_validate(cache))
  expect_true(file.exists(file.path(cache, "Meta", "package.rds")))
  expect_equal(renv_file_type(libpath), "symlink")
  expect_true(renv_file_same(cache, libpath))

})

test_that("synchronizing a duplicate build reuses the existing cache entry", {

  skip_on_cran()
  skip_on_os("windows")
  renv_tests_scope()

  cachepath <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cachepath)

  init()
  install("bread")

  record <- renv_snapshot_description(package = "bread")
  cache <- renv_cache_find(record)
  libpath <- file.path(renv_paths_library(), "bread")

  # simulate a build of 'bread' that finished after another process had
  # already cached it and linked its own library to that entry
  unlink(libpath)
  renv_file_copy(cache, libpath)
  file.create(file.path(cache, "sentinel"))

  expect_true(renv_cache_synchronize(record, linkable = TRUE))

  # the existing entry was kept, and the library now links to it
  expect_true(file.exists(file.path(cache, "sentinel")))
  expect_true(renv_file_same(cache, libpath))

  # no backup copies were left behind in the library
  leftovers <- list.files(dirname(libpath), pattern = "^\\.renv-backup-", all.files = TRUE)
  expect_length(leftovers, 0L)

})

test_that("a library copy survives a failed link to an existing cache entry", {

  skip_on_cran()
  skip_on_os("windows")
  renv_tests_scope()

  cachepath <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cachepath)

  init()
  install("bread")

  record <- renv_snapshot_description(package = "bread")
  cache <- renv_cache_find(record)
  libpath <- file.path(renv_paths_library(), "bread")

  # as above, simulate a duplicate build that finished after another
  # process had already populated the cache entry
  unlink(libpath)
  renv_file_copy(cache, libpath)
  file.create(file.path(libpath, "my-own-build"))

  # make it impossible to replace the library copy with a link
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_file_link",
    replacement = function(source, target, overwrite = FALSE) {
      stop("simulated failure creating link")
    }
  )

  expect_error(renv_cache_synchronize(record, linkable = TRUE))

  # the library still has its own (working) copy of the package
  expect_equal(renv_file_type(libpath), "directory")
  expect_true(file.exists(file.path(libpath, "my-own-build")))
  expect_true(file.exists(file.path(libpath, "DESCRIPTION")))

})

test_that("ACLs set on packages in project library are reset", {

  skip_on_cran()
  skip_if(!renv_platform_linux())

  # use a custom tracer to set ACLs on a package after it's been installed
  # but before cache sync runs (which may reset them); we trace
  # renv_graph_install_finalize with an entry tracer so that ACLs are
  # modified before renv_cache_synchronize is called inside it
  renv_scope_trace(
    what = renv:::renv_graph_install_finalize,
    tracer = quote({
      installpath <- file.path(library, record$Package)
      system(paste("setfacl -m g::-", renv_shell_path(installpath)))
    })
  )

  # use a custom cache
  cachedir <- renv_scope_tempfile("renv-cache-")
  ensure_directory(cachedir)
  renv_scope_envvars(RENV_PATHS_CACHE = cachedir)

  # initialize project with bread; don't try to reset ACLs
  local({

    renv_scope_envvars(RENV_CACHE_ACLS = "FALSE")
    renv_tests_scope("bread")
    init()

    # check that the ACLs were not reset
    pkgpath <- find.package("bread")
    mode <- file.mode(pkgpath)
    expect_false(file.mode(!!pkgpath) == file.mode(!!dirname(pkgpath)))
  })

  # try again, but reset ACLs this time
  local({

    renv_scope_envvars(RENV_CACHE_ACLS = "TRUE")
    renv_tests_scope("toast")
    init()

    # check that the ACLs were reset this time
    pkgpath <- find.package("toast")
    mode <- file.mode(pkgpath)
    expect_true(file.mode(!!pkgpath) == file.mode(!!dirname(pkgpath)))

  })

})

# test_that("multiple cache directories are used", {
#   skip_on_cran()
#   skip_on_os("windows") # setting folder permissions is a bit more complex on windows
#
#   chmod <- function(path, mode = c("read", "read+write")) {
#     mode <- match.arg(mode)
#     path <- normalizePath(path)
#     stopifnot(file.exists(path))
#     # '5' (read and execute) is the minimum permission that will work.
#     # With '4' (read only) things like dir() don't work anymore.
#     numbers <- if (mode == "read") "555" else "777"
#     system(sprintf("chmod %s %s", numbers, path))
#   }
#
#   # use multiple temporary caches for this test
#   tempcache1 <- tempfile("renv-tempcache-")
#   ensure_directory(tempcache1)
#   tempcache2 <- tempfile("renv-tempcache-")
#   ensure_directory(tempcache2)
#
#   defer({
#     unlink(tempcache1, recursive = TRUE)
#     unlink(tempcache2, recursive = TRUE)
#   })
#
#   # add both packages to the cache
#   renv_scope_envvars(RENV_PATHS_CACHE = paste(tempcache1, tempcache2, sep = ";"))
#
#   # initialize project
#   renv_tests_scope()
#   init()
#
#   # there should be two paths in the cache
#   expect_length(paths$cache(), 2L)
#
#   # install bread to first cache path
#   install("bread")
#
#   # test that there is one package (bread) and it is installed in the first cache
#   cache <- renv_cache_list()
#   expect_length(cache, 1L)
#   expect_true(startsWith(cache[basename(cache) == "bread"], tempcache1))
#
#   # make the first cache read only
#   chmod(paths$cache()[1L], "read")
#
#   # install oatmeal to second cache path
#   install("oatmeal")
#
#   # test that there are 2 packages and the latest package (oatmeal) is installed in the second cache
#   cache <- renv_cache_list()
#   expect_length(cache, 2L)
#   expect_true(startsWith(cache[basename(cache) == "oatmeal"], tempcache2))
#
#   # make the first cache read+write again, should now install into the first cache again
#   chmod(paths$cache()[1L], "read+write")
#
#   install("toast")
#
#   # test that there are 3 packages and the latest package (toast) is installed in the first cache
#   cache <- renv_cache_list()
#   expect_length(cache, 3L)
#   expect_true(startsWith(cache[basename(cache) == "toast"], tempcache1))
#
# })
