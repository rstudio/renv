
test_that("renv_graph_init resolves a package with no dependencies", {

  renv_tests_scope()

  descriptions <- renv_graph_init("bread")
  expect_true("bread" %in% names(descriptions))
  expect_equal(descriptions[["bread"]]$Package, "bread")
  expect_equal(length(descriptions), 1L)

})

test_that("renv_graph_init resolves transitive dependencies", {

  renv_tests_scope()

  descriptions <- renv_graph_init("breakfast")
  packages <- names(descriptions)

  # breakfast depends on oatmeal and toast; toast depends on bread
  expect_true("breakfast" %in% packages)
  expect_true("oatmeal" %in% packages)
  expect_true("toast" %in% packages)
  expect_true("bread" %in% packages)

  # suggests (egg) should not be included
  expect_false("egg" %in% packages)

})

test_that("renv_graph_sort produces a valid topological order", {

  renv_tests_scope()

  descriptions <- renv_graph_init("breakfast")
  sorted <- renv_graph_sort(descriptions)
  order <- names(sorted)

  # leaves must come before their dependents
  expect_true(which(order == "bread") < which(order == "toast"))
  expect_true(which(order == "oatmeal") < which(order == "breakfast"))
  expect_true(which(order == "toast") < which(order == "breakfast"))

})

test_that("renv_graph_sort handles packages with no dependencies", {

  renv_tests_scope()

  descriptions <- renv_graph_init("bread")
  sorted <- renv_graph_sort(descriptions)
  expect_equal(names(sorted), "bread")

})

test_that("renv_graph_init handles multiple roots", {

  renv_tests_scope()

  descriptions <- renv_graph_init(c("bread", "egg"))

  expect_equal(sort(names(descriptions)), c("bread", "egg"))

})

test_that("renv_graph_init deduplicates shared dependencies", {

  renv_tests_scope()

  # breakfast and brunch both depend on oatmeal and toast
  descriptions <- renv_graph_init(c("breakfast", "brunch"))
  packages <- names(descriptions)

  # shared deps should appear only once (no duplicates by construction)
  expect_equal(length(packages), length(unique(packages)))

  # both roots and shared deps should be present
  expect_true("breakfast" %in% packages)
  expect_true("brunch" %in% packages)
  expect_true("oatmeal" %in% packages)
  expect_true("toast" %in% packages)
  expect_true("bread" %in% packages)

})

test_that("renv_graph_waves computes correct wave structure", {

  renv_tests_scope()

  descriptions <- renv_graph_init("breakfast")
  waves <- renv_graph_waves(descriptions)

  # should have multiple waves
  expect_true(length(waves) >= 2L)

  # all packages should appear exactly once across waves
  all_pkgs <- unlist(waves)
  expect_equal(sort(all_pkgs), sort(names(descriptions)))
  expect_equal(length(all_pkgs), length(unique(all_pkgs)))

  # leaves (bread, oatmeal) must be in an earlier wave than their dependents
  wave_of <- function(pkg) {
    for (i in seq_along(waves))
      if (pkg %in% waves[[i]])
        return(i)
  }

  expect_true(wave_of("bread") < wave_of("toast"))
  expect_true(wave_of("toast") < wave_of("breakfast"))
  expect_true(wave_of("oatmeal") < wave_of("breakfast"))

})

test_that("renv_graph_waves returns single wave for leaf package", {

  renv_tests_scope()

  descriptions <- renv_graph_init("bread")
  waves <- renv_graph_waves(descriptions)

  expect_equal(length(waves), 1L)
  expect_equal(waves[[1L]], "bread")

})

test_that("renv_graph_waves groups independent packages in same wave", {

  renv_tests_scope()

  # bread and egg have no dependencies on each other
  descriptions <- renv_graph_init(c("bread", "egg"))
  waves <- renv_graph_waves(descriptions)

  # both should be in wave 1 (no deps within the set)
  expect_equal(length(waves), 1L)
  expect_equal(sort(waves[[1L]]), sort(c("bread", "egg")))

})

test_that("renv_graph_waves waits for dependencies of packages outside the graph", {

  # gridExtra -> gtable -> rlang, where gtable is linked from the cache: gridExtra
  # can only be loaded once rlang is installed
  descriptions <- list(
    gridExtra = list(Package = "gridExtra", Imports = "gtable"),
    rlang     = list(Package = "rlang")
  )
  external <- list(gtable = list(Package = "gtable", Imports = "rlang, cli"))

  waves <- renv_graph_waves(descriptions)
  expect_equal(waves, list(c("gridExtra", "rlang")))

  waves <- renv_graph_waves(descriptions, external = external)
  expect_equal(waves, list("rlang", "gridExtra"))

  g <- renv_graph_adjacency(descriptions, external = external)
  expect_equal(g$adj$gridExtra, "rlang")
  expect_equal(g$indegree[["gridExtra"]], 1L)

  # gridExtra -> gtable -> lifecycle -> rlang, where gtable and lifecycle are
  # both outside the graph
  external <- list(
    gtable    = list(Package = "gtable", Imports = "lifecycle, cli"),
    lifecycle = list(Package = "lifecycle", Imports = "rlang")
  )

  waves <- renv_graph_waves(descriptions, external = external)
  expect_equal(waves, list("rlang", "gridExtra"))

})

test_that("renv_graph_install installs packages end to end", {

  renv_tests_scope()

  descriptions <- renv_graph_init("breakfast")
  records <- renv_graph_install(descriptions)

  # all packages should be installed
  expect_true("breakfast" %in% names(records))
  expect_true("oatmeal" %in% names(records))
  expect_true("toast" %in% names(records))
  expect_true("bread" %in% names(records))

  # packages should actually be loadable
  library <- renv_libpaths_active()
  for (pkg in names(records))
    expect_true(renv_package_installed(pkg, lib.loc = library), info = pkg)

})

test_that("renv_graph_install installs a single leaf package", {

  renv_tests_scope()

  descriptions <- renv_graph_init("bread")
  records <- renv_graph_install(descriptions)

  expect_equal(names(records), "bread")
  expect_true(renv_package_installed("bread"))

})

test_that("renv_graph_install uses a cache entry that appeared after its up-front check", {

  skip_on_cran()
  renv_tests_scope()

  # build 'bread' once, so we have a cache entry to copy from later
  oldcache <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = oldcache)

  init()
  install("bread")
  entry <- renv_cache_path(file.path(renv_paths_library(), "bread"))
  expect_true(renv_cache_package_validate(entry))
  remove("bread")

  # now install into a fresh, empty cache ...
  newcache <- renv_scope_tempfile("renv-cache-")
  ensure_directory(newcache)
  renv_scope_envvars(RENV_PATHS_CACHE = newcache)
  target <- renv_cache_path(entry)
  expect_true(nzchar(target))
  expect_false(file.exists(target))

  # ... which another process populates after the up-front cache check (so
  # 'bread' is downloaded), but before 'bread' is built: simulate this by
  # copying the entry over as the downloaded packages are classified
  classify <- get("renv_graph_install_classify", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_install_classify",
    replacement = function(record) {
      if (identical(record$Package, "bread") && !file.exists(target))
        renv_file_copy(entry, target)
      classify(record)
    }
  )

  # keep track of which packages are actually prepared for a build
  built <- character()
  prepare <- get("renv_graph_install_unpack_and_prepare", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_install_unpack_and_prepare",
    replacement = function(record, ...) {
      built <<- c(built, record$Package)
      prepare(record, ...)
    }
  )

  install("bread")

  # 'bread' was installed from the new cache entry rather than built again
  expect_true(renv_package_installed("bread"))
  expect_false("bread" %in% built)

  libpath <- file.path(renv_paths_library(), "bread")
  if (renv_cache_linkable(project = getwd(), library = renv_paths_library()))
    expect_true(renv_file_same(target, libpath))

})

test_that("renv_graph_install installs cached packages while workers are busy", {

  skip_on_cran()
  skip_if(getRversion() < "4.0")
  renv_tests_scope()
  renv_scope_options(renv.config.install.jobs = 1L)

  # build 'oatmeal' once, so we have a cache entry to copy from later
  oldcache <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = oldcache)

  init()
  install("oatmeal")
  entry <- renv_cache_path(file.path(renv_paths_library(), "oatmeal"))
  expect_true(renv_cache_package_validate(entry))
  remove("oatmeal")

  # now install into a fresh, empty cache ...
  newcache <- renv_scope_tempfile("renv-cache-")
  ensure_directory(newcache)
  renv_scope_envvars(RENV_PATHS_CACHE = newcache)
  target <- renv_cache_path(entry)
  expect_false(file.exists(target))

  # ... which another process populates while 'bread' occupies the only
  # worker slot: 'oatmeal' is then installed from the cache right away,
  # rather than waiting for that slot to free up
  events <- character()
  launch <- get("renv_graph_install_launch_socket", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_install_launch_socket",
    replacement = function(prepared, ...) {
      events <<- c(events, paste("launch", prepared$package))
      renv_file_copy(entry, target)
      launch(prepared, ...)
    }
  )

  cache <- get("renv_install_package_cache", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_install_package_cache",
    replacement = function(record, ...) {
      events <<- c(events, paste("cache", record$Package))
      cache(record, ...)
    }
  )

  finalize <- get("renv_graph_install_finalize", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_install_finalize",
    replacement = function(record, ...) {
      events <<- c(events, paste("finalize", record$Package))
      finalize(record, ...)
    }
  )

  install(c("bread", "oatmeal"))
  expect_equal(events, c("launch bread", "cache oatmeal", "finalize bread"))

})

test_that("renv_graph_install moves to another port when no worker reaches it", {

  skip_on_cran()
  skip_if(getRversion() < "4.0")
  renv_tests_scope()
  renv_scope_options(renv.config.cache.enabled = FALSE)

  # a listener which answers a port but isn't the install's server, as a
  # program listening on that port at 127.0.0.1 alone would be
  decoy <- tryCatch(renv_socket_server(), error = skip)
  defer(close(decoy$socket))

  # start the first worker with that port
  servers <- list()
  launch <- get("renv_graph_install_launch_socket", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_install_launch_socket",
    replacement = function(prepared, server, ...) {
      servers[[length(servers) + 1L]] <<- server
      if (length(servers) == 1L)
        server$port <- decoy$port
      launch(prepared, server, ...)
    }
  )

  install("bread")
  expect_true(renv_package_installed("bread"))

  # the install's server was replaced by one on another port
  expect_length(servers, 2L)
  expect_false(servers[[1L]]$port == servers[[2L]]$port)

  # the first worker announced itself to the listener it reached, and has
  # done nothing since
  conn <- renv_socket_accept(decoy$socket, open = "r+b", timeout = 5)
  defer(close(conn))

  hello <- renv_socket_hello(conn, servers[[1L]])
  expect_identical(hello$package, "bread")
  expect_false(socketSelect(list(conn), write = FALSE, timeout = 1))

})

test_that("renv_graph_install prepares a package once while it waits for a worker", {

  skip_on_cran()
  renv_tests_scope()
  renv_scope_options(renv.config.install.jobs = 1L)

  # use an empty cache, so that every package needs to be built
  cache <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cache)

  prepared <- character()
  prepare <- get("renv_graph_install_unpack_and_prepare", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_install_unpack_and_prepare",
    replacement = function(record, ...) {
      prepared <<- c(prepared, record$Package)
      prepare(record, ...)
    }
  )

  # these packages don't depend on each other, so they're all ready to be
  # built from the start, but only one of them can be built at a time
  packages <- c("bread", "egg", "oatmeal")
  descriptions <- renv_graph_init(packages)
  renv_graph_install(descriptions)

  expect_equal(sort(prepared), packages)

})

test_that("renv_graph_install doesn't search the cache each time around for a waiting package", {

  skip_on_cran()
  skip_if(getRversion() < "4.0")
  renv_tests_scope()
  renv_scope_options(renv.config.install.jobs = 1L)

  # use an empty cache, so that every package needs to be built
  cache <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cache)

  # these packages don't depend on each other, so they're all ready to be
  # built from the start, but only one of them can be built at a time
  packages <- c("bread", "egg", "oatmeal")
  descriptions <- renv_graph_init(packages)

  lookups <- character()
  find <- get("renv_graph_install_cache_find", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_install_cache_find",
    replacement = function(record, ...) {
      lookups <<- c(lookups, record$Package)
      find(record, ...)
    }
  )

  renv_graph_install(descriptions)

  # each package is looked up before anything is downloaded, and again when
  # it's ready to be built; 'egg' and 'oatmeal' then wait for the worker, and
  # are looked up once more when they get it (#2585)
  counts <- table(lookups)
  expect_equal(counts[["bread"]], 2L)
  expect_equal(counts[["egg"]], 3L)
  expect_equal(counts[["oatmeal"]], 3L)

})

test_that("renv_graph_install uses a cache entry that appeared while a package waited for a worker", {

  skip_on_cran()
  skip_if(getRversion() < "4.0")
  renv_tests_scope()
  renv_scope_options(renv.config.install.jobs = 1L)

  # build 'oatmeal' once, so we have a cache entry to copy from later
  oldcache <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = oldcache)

  init()
  install("oatmeal")
  entry <- renv_cache_path(file.path(renv_paths_library(), "oatmeal"))
  expect_true(renv_cache_package_validate(entry))
  remove("oatmeal")

  # now install into a fresh, empty cache ...
  newcache <- renv_scope_tempfile("renv-cache-")
  ensure_directory(newcache)
  renv_scope_envvars(RENV_PATHS_CACHE = newcache)
  target <- renv_cache_path(entry)
  expect_false(file.exists(target))

  # ... which another process populates once 'oatmeal' is waiting for the
  # only worker slot, which 'bread' occupies: 'oatmeal' is then installed
  # from the cache when that slot frees up, rather than built
  events <- character()
  launch <- get("renv_graph_install_launch_socket", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_install_launch_socket",
    replacement = function(prepared, ...) {
      events <<- c(events, paste("launch", prepared$package))
      launch(prepared, ...)
    }
  )

  finalize <- get("renv_graph_install_finalize", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_install_finalize",
    replacement = function(record, ...) {
      events <<- c(events, paste("finalize", record$Package))
      renv_file_copy(entry, target)
      finalize(record, ...)
    }
  )

  cache <- get("renv_install_package_cache", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_install_package_cache",
    replacement = function(record, ...) {
      events <<- c(events, paste("cache", record$Package))
      cache(record, ...)
    }
  )

  install(c("bread", "oatmeal"))
  expect_equal(events, c("launch bread", "finalize bread", "cache oatmeal"))

})

test_that("renv_graph_install removes its backups when packages wait for a worker", {

  skip_on_cran()
  renv_tests_scope()

  renv_scope_options(
    renv.config.install.jobs   = 1L,
    renv.config.install.staged = FALSE
  )

  # use an empty cache, so that every package needs to be built
  cache <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cache)

  init()
  packages <- c("bread", "egg", "oatmeal")
  install(packages)

  # without a staged install, the existing installation of each package is
  # moved aside while the new one is built, and removed afterwards
  install(packages, rebuild = TRUE)

  backups <- list.files(
    path      = renv_paths_library(),
    pattern   = "^[.]renv-backup-",
    all.files = TRUE
  )

  expect_length(backups, 0L)

  for (package in packages)
    expect_true(renv_package_installed(package), info = package)

})

test_that("renv_graph_install installs packages when install.jobs isn't positive", {

  skip_on_cran()
  renv_tests_scope()
  renv_scope_options(renv.config.install.jobs = 0L)

  # use an empty cache, so that 'bread' needs to be built
  cache <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cache)

  # with no jobs, the installer would wait forever for a worker to become
  # available; fail in that case, rather than hanging
  setTimeLimit(elapsed = 300)
  defer(setTimeLimit())

  descriptions <- renv_graph_init("bread")
  renv_graph_install(descriptions)

  expect_true(renv_package_installed("bread"))

})

test_that("renv_graph_urls resolves repository package URLs", {

  renv_tests_scope()

  descriptions <- renv_graph_init("bread")
  urls <- renv_graph_urls(descriptions)

  expect_true("bread" %in% names(urls))

  info <- urls[["bread"]]
  expect_true(is.list(info))
  expect_true(nzchar(info$url))
  expect_true(nzchar(info$destfile))
  expect_true(grepl("bread", info$url))

})

test_that("renv_graph_urls returns NULL for unsupported sources", {

  desc <- list(Package = "fakepkg", Version = "1.0", Source = "bitbucket")
  descriptions <- list(fakepkg = desc)

  urls <- renv_graph_urls(descriptions)
  expect_null(urls[["fakepkg"]])

})

test_that("renv_graph_url_github constructs correct URL", {

  desc <- list(
    Package        = "mypkg",
    Version        = "1.0.0",
    Source         = "GitHub",
    RemoteUsername = "owner",
    RemoteRepo     = "repo",
    RemoteSha      = "abc123"
  )

  info <- renv_graph_url_github(desc)
  expect_true(is.list(info))
  expect_true(grepl("owner/repo/tarball/abc123", info$url))
  expect_equal(info$type, "github")

})

test_that("renv_graph_url_github returns NULL when fields are missing", {

  desc <- list(Package = "mypkg", Version = "1.0.0", Source = "GitHub")
  expect_null(renv_graph_url_github(desc))

})

test_that("renv_graph_url_gitlab constructs correct URL", {

  desc <- list(
    Package        = "mypkg",
    Version        = "1.0.0",
    Source         = "GitLab",
    RemoteUsername = "user",
    RemoteRepo     = "repo",
    RemoteSha      = "def456"
  )

  info <- renv_graph_url_gitlab(desc)
  expect_true(is.list(info))
  expect_true(grepl("projects/user%2Frepo/repository/archive", info$url))
  expect_true(grepl("sha=def456", info$url))
  expect_equal(info$type, "gitlab")

})

test_that("renv_graph_url_url resolves RemoteUrl", {

  desc <- list(
    Package   = "mypkg",
    Version   = "1.0.0",
    Source    = "url",
    RemoteUrl = "https://example.com/mypkg_1.0.0.tar.gz"
  )

  info <- renv_graph_url_url(desc)
  expect_true(is.list(info))
  expect_equal(info$url, "https://example.com/mypkg_1.0.0.tar.gz")
  expect_equal(info$type, "url")
  expect_true(nzchar(info$destfile))

})

test_that("renv_graph_url_local converts file path to file URI", {

  src <- renv_scope_tempfile("renv-local-pkg-", fileext = ".tar.gz")
  file.create(src)

  desc <- list(
    Package = "mypkg",
    Version = "1.0.0",
    Source  = "local",
    Path    = src
  )

  info <- renv_graph_url_local(desc)
  expect_true(is.list(info))
  expect_true(startsWith(info$url, "file://"))
  expect_equal(info$type, "local")

})

test_that("renv_graph_url_local returns NULL when path doesn't exist", {

  desc <- list(
    Package = "mypkg",
    Version = "1.0.0",
    Source  = "local",
    Path    = "/nonexistent/path/mypkg_1.0.0.tar.gz"
  )

  expect_null(renv_graph_url_local(desc))

})

test_that("renv_graph_url_repository resolves from test repo", {

  renv_tests_scope()

  desc <- list(Package = "bread", Version = "1.0.0", Source = "Repository")
  info <- renv_graph_url_repository(desc)

  expect_true(is.list(info))
  expect_true(grepl("bread", info$url))
  expect_equal(info$type, "repository")

})

test_that("renv_graph_url_repository_record rejects an untagged record", {

  record <- list(
    Package = "bread",
    Version = "1.0.0",
    Source = "Repository"
  )

  expect_null(renv_graph_url_repository_record(record, record))

})

test_that("renv_graph_url_repository prefers a binary for untagged records", {

  skip_if(identical(.Platform$pkgType, "source"),
          "binary packages not supported on this platform")

  renv_tests_scope()
  renv_scope_options(pkgType = .Platform$pkgType)

  # records from crandb carry no url or type attribute, and crandb isn't
  # restricted to the configured repositories -- so it can report a version
  # those repositories don't have. renv used to fall back to source in that
  # case, ignoring an available binary of the requested version (#2345)
  local_mocked_bindings(
    renv_available_packages_latest = function(package, ...) {
      list(Package = package, Version = "9.9.9", Source = "Repository")
    }
  )

  desc <- list(Package = "bread", Version = "1.0.0", Source = "Repository")
  info <- renv_graph_url_repository(desc)

  expect_equal(info$pkgtype, "binary")
  expect_true(endsWith(info$url, renv_package_ext("binary")))

})

test_that("renv_graph_url_repository honors a source request for untagged records", {

  renv_tests_scope()
  renv_scope_options(pkgType = "source")

  local_mocked_bindings(
    renv_available_packages_latest = function(package, ...) {
      list(Package = package, Version = "9.9.9", Source = "Repository")
    }
  )

  desc <- list(Package = "bread", Version = "1.0.0", Source = "Repository")
  info <- renv_graph_url_repository(desc)

  expect_equal(info$pkgtype, "source")
  expect_true(endsWith(info$url, ".tar.gz"))

})

# https://github.com/rstudio/renv/issues/2684
test_that("renv_graph_url_repository leaves an untagged record of the version described to retrieval", {

  renv_tests_scope()

  # the package was described from the repository's index, and crandb names
  # the same version, without a repository or package type to download from
  local_mocked_bindings(
    renv_available_packages_latest = function(package, ...) {
      list(Package = package, Version = "1.0.0", Source = "Repository")
    }
  )

  repourl <- contrib.url(getOption("repos")[[1L]], type = "source")
  desc <- list(
    Package    = "bread",
    Version    = "1.0.0",
    Source     = "Repository",
    Repository = repourl
  )

  attr(desc, "provenance") <- renv_graph_provenance(repourl, "CRAN")
  expect_null(renv_graph_url_repository(desc))

})

# https://github.com/rstudio/renv/issues/2684
test_that("renv_graph_url_repository takes another repository's package of a version with the same dependencies", {

  renv_tests_scope()

  renv_tests_scope_repos_custom(list(
    heredoc("
      Package: spice
      Version: 2.0.0
      Title: First
      Imports: mint
    ")
  ))
  first <- getOption("repos")[["CRAN"]]

  renv_tests_scope_repos_custom(list(
    heredoc("
      Package: spice
      Version: 2.0.0
      Title: Second
      Imports: mint
    ")
  ))
  second <- getOption("repos")[["CRAN"]]

  renv_scope_options(repos = c(FIRST = first, SECOND = second))

  record <- list(Package = "spice", Source = "Repository", Repository = "SECOND")
  desc <- renv_graph_description_repository(record)
  expect_identical(attr(desc, "provenance"), c(SECOND = second))

  # the package listed first is used, as e.g. a P3M binary of a CRAN package
  # is, as it has the same dependencies as the one described
  info <- renv_graph_url_repository(desc)
  expect_equal(info$reponame, "FIRST")

})

# https://github.com/rstudio/renv/issues/2684
test_that("an archived DESCRIPTION's provenance is the repository that served it", {

  renv_tests_scope()

  renv_tests_scope_repos_custom(list(
    heredoc("
      Package: basil
      Version: 1.0.0
    ")
  ))
  first <- getOption("repos")[["CRAN"]]

  # the second repository's package says it was built for the first one
  description <- sprintf(heredoc("
    Package: spice
    Version: 1.0.0
    Repository: %s
  "), first)
  secondpath <- renv_tests_scope_repos_custom(list(description))
  second <- getOption("repos")[["CRAN"]]

  contrib <- file.path(secondpath, "src/contrib")
  archive <- file.path(contrib, "Archive/spice")
  ensure_directory(archive)
  tarball <- "spice_1.0.0.tar.gz"
  file.rename(file.path(contrib, tarball), file.path(archive, tarball))

  # the first repository's archive, asked first, doesn't have the package
  renv_scope_options(repos = c(FIRST = first, SECOND = second))
  record <- list(Package = "spice", Version = "1.0.0", Source = "Repository")
  desc <- renv_graph_description_archive(record)

  expect_equal(desc$Repository, first)
  expect_identical(attr(desc, "provenance"), c(SECOND = second))

})

# https://github.com/rstudio/renv/issues/2684
test_that("a failed download is retried from the repository the package was described from", {

  provenance <- c(SECOND = "https://second.example.org")
  request <- list(Package = "spice", Source = "Repository")
  desc <- structure(
    list(Package = "spice", Version = "2.0.0", Source = "Repository"),
    record     = request,
    provenance = provenance
  )

  record <- renv_graph_install_record(desc)
  expect_equal(record$Version, "2.0.0")
  expect_identical(renv_restore_strict_repository(record), provenance)

  # the download may have been planned from another of the repositories,
  # whose package declares the dependencies described. it is retried there
  # first
  renv_scope_options(repos = c(FIRST = "https://first.example.org", provenance))
  info <- list(repourl = "https://first.example.org/src/contrib", reponame = "FIRST")
  record <- renv_graph_install_record(desc, info)
  expected <- c(FIRST = "https://first.example.org", provenance)
  expect_identical(renv_restore_strict_repository(record), expected)

  # but not from somewhere that isn't one of the repositories, e.g. P3M
  info <- list(repourl = "https://p3m.dev/cran/2024-01-15/src/contrib", reponame = "P3M")
  record <- renv_graph_install_record(desc, info)
  expect_identical(renv_restore_strict_repository(record), provenance)

  # a package described from elsewhere, e.g. crandb, can be retrieved from
  # any repository
  attr(desc, "provenance") <- NULL
  record <- renv_graph_install_record(desc)
  expect_equal(record$Version, "2.0.0")
  expect_null(attr(record, "strict"))

  # a package stamped with the commit it was built from is only restricted
  # when retrieval can't get it from that commit, as the record retrieved
  # doesn't name the commit
  attr(desc, "provenance") <- provenance
  desc$RemoteUrl <- "https://github.com/user/spice"
  desc$RemoteSha <- "8d3c4f2"
  record <- renv_graph_install_record(desc)
  expect_identical(renv_restore_strict_repository(record), provenance)

  request$RemoteUrl <- desc$RemoteUrl
  request$RemoteSha <- desc$RemoteSha
  attr(desc, "record") <- request
  record <- renv_graph_install_record(desc)
  expect_null(attr(record, "strict"))

  # as can a Bioconductor record naming the commit it was built from
  request <- list(
    Package         = "spice",
    Source          = "Bioconductor",
    git_url         = "https://git.bioconductor.org/packages/spice",
    git_last_commit = "8d3c4f2"
  )
  attr(desc, "record") <- request
  record <- renv_graph_install_record(desc)
  expect_null(attr(record, "strict"))

})

# https://github.com/rstudio/renv/issues/2684
test_that("a package described with other dependencies is only taken as a type that may be installed", {

  renv_scope_options(pkgType = "binary")

  # the repository listed first has a binary with other dependencies, and
  # the one the package was described from only has the source
  local_mocked_bindings(
    renv_graph_url_repository_types = function() "binary",
    renv_available_packages_entry = function(package, type, repos = NULL, filter = NULL, ...) {
      if (is.null(repos))
        return(data.frame(Package = package, Version = filter, Imports = "mint"))
      if (identical(type, "binary"))
        stop("no binary")
      data.frame(Package = package, Version = filter, Name = "SECOND", Repository = repos)
    }
  )

  provenance <- c(SECOND = "https://second.example.org")
  desc <- list(Package = "spice", Version = "2.0.0", Type = "source")
  record <- renv_record_tag(
    record = list(Package = "spice", Version = "2.0.0"),
    type   = "binary",
    url    = "https://first.example.org/bin/contrib",
    name   = "FIRST"
  )

  expect_null(renv_graph_url_repository_described(desc, record, provenance))

})

# https://github.com/rstudio/renv/issues/2684
test_that("a package described with other dependencies is only taken with the dependencies described", {

  # the repository the package was described from has a binary and a source
  # package of the version, which declare other dependencies
  local_mocked_bindings(
    renv_graph_url_repository_types = function() c("binary", "source"),
    renv_available_packages_entry = function(package, type, repos = NULL, filter = NULL, ...) {
      if (is.null(repos))
        return(data.frame(Package = package, Version = filter, Imports = "parsley"))
      imports <- if (identical(type, "binary")) "basil" else "mint"
      data.frame(
        Package    = package,
        Version    = filter,
        Imports    = imports,
        Name       = "SECOND",
        Repository = repos
      )
    }
  )

  provenance <- c(SECOND = "https://second.example.org")
  desc <- list(Package = "spice", Version = "2.0.0", Type = "source", Imports = "mint")
  record <- renv_record_tag(
    record = list(Package = "spice", Version = "2.0.0"),
    type   = "binary",
    url    = "https://first.example.org/bin/contrib",
    name   = "FIRST"
  )

  selected <- renv_graph_url_repository_described(desc, record, provenance)
  expect_equal(attr(selected, "type"), "source")
  expect_equal(selected$Imports, "mint")

})

test_that("renv_graph_dependencies_equal compares declarations in any order", {

  lhs <- list(Imports = "mint, basil (>= 1.0)", Depends = NA_character_)
  rhs <- list(Imports = "basil (>=1.0),\n    mint")
  expect_true(renv_graph_dependencies_equal(lhs, rhs))

  rhs <- list(Imports = "basil (>= 1.1), mint")
  expect_false(renv_graph_dependencies_equal(lhs, rhs))

  rhs <- list(Imports = "mint, basil (>= 1.0)", LinkingTo = "mint")
  expect_false(renv_graph_dependencies_equal(lhs, rhs))

})

# https://github.com/rstudio/renv/issues/2684
test_that("renv_graph_url_repository uses P3M's binary of a version described from an archive", {

  renv_tests_scope()

  # no repository lists the version, P3M has a binary of it, and the
  # repository's archive described it
  p3murl <- "https://p3m.dev/cran/2024-01-15/bin/macosx/big-sur-arm64/contrib/4.5"
  local_mocked_bindings(
    renv_available_packages_latest = function(package, ...) {
      record <- list(Package = package, Version = "1.0.0", Source = "Repository")
      renv_record_tag(record, type = "binary", url = p3murl, name = "P3M")
    },
    renv_available_packages_entry = function(...) stop("version not available")
  )

  desc <- list(Package = "bread", Version = "1.0.0", Source = "Repository", Imports = "toast")
  attr(desc, "provenance") <- renv_graph_provenance(getOption("repos")[[1L]], "CRAN")

  info <- renv_graph_url_repository(desc)
  expect_equal(info$reponame, "P3M")

})

# https://github.com/rstudio/renv/issues/2684
test_that("a version named by P3M keeps the provenance of what described it", {

  renv_tests_scope()

  provenance <- renv_graph_provenance(getOption("repos")[[1L]], "CRAN")
  local_mocked_bindings(
    renv_available_packages_entry = function(...) stop("version not available"),
    renv_available_packages_latest = function(package, ...) {
      record <- list(Package = package, Version = "1.0.0", Source = "Repository")
      renv_record_tag(record, type = "binary", url = "https://p3m.dev/cran/2024-01-15", name = "P3M")
    },
    renv_graph_description_repository_version = function(record, ...) {
      structure(
        list(Package = record$Package, Version = record$Version, Imports = "toast"),
        provenance = provenance
      )
    }
  )

  record <- list(Package = "bread", Source = "Repository")
  desc <- renv_graph_description_repository(record)

  expect_equal(desc$Imports, "toast")
  expect_identical(attr(desc, "provenance"), provenance)

})

test_that("renv_graph_url_repository prefers a P3M binary over the source archive", {

  renv_tests_scope()
  renv_scope_options(pkgType = "both")

  # the repositories only carry a newer version than the one requested
  repourl <- contrib.url(getOption("repos")[[1L]], type = "source")
  local_mocked_bindings(
    renv_available_packages_latest = function(package, ...) {
      record <- list(Package = package, Version = "9.9.9", Source = "Repository")
      renv_record_tag(record, type = "source", url = repourl, name = "CRAN")
    },
    renv_available_packages_entry = function(...) stop("version not available"),
    renv_p3m_enabled = function(type = NULL) TRUE,
    renv_retrieve_repos_p3m_date = function(record) as.Date("2024-01-15")
  )

  desc <- list(Package = "bread", Version = "1.0.0", Source = "Repository")
  info <- renv_graph_url_repository(desc)

  expect_equal(info$pkgtype, "binary")
  expect_equal(info$reponame, "P3M")
  expect_match(info$url, "2024-01-15", fixed = TRUE)
  expect_true(endsWith(info$url, renv_package_ext("binary")))

  # without a P3M binary, the source archive is used
  local_mocked_bindings(renv_retrieve_repos_p3m_date = function(record) NULL)
  info <- renv_graph_url_repository(desc)

  expect_equal(info$pkgtype, "source")
  expect_match(info$url, "Archive", fixed = TRUE)

  # source-only requests don't consult P3M
  local_mocked_bindings(
    renv_p3m_enabled = function(type = NULL) FALSE,
    renv_retrieve_repos_p3m_date = function(record) stop("should not be called")
  )
  info <- renv_graph_url_repository(desc)
  expect_equal(info$pkgtype, "source")

})

test_that("a record pinned to a commit isn't resolved to P3M or the archive", {

  renv_tests_scope()
  renv_scope_options(pkgType = "both")

  # the repositories only carry a newer version than the one requested
  repourl <- contrib.url(getOption("repos")[[1L]], type = "source")
  p3m <- NULL
  local_mocked_bindings(
    renv_available_packages_latest = function(package, ..., p3m) {
      p3m <<- p3m
      record <- list(Package = package, Version = "9.9.9", Source = "Repository")
      renv_record_tag(record, type = "source", url = repourl, name = "CRAN")
    },
    renv_available_packages_entry = function(...) stop("version not available"),
    renv_p3m_enabled = function(type = NULL) TRUE,
    renv_retrieve_repos_p3m_date = function(record) as.Date("2024-01-15")
  )

  # r-universe stamps the packages it builds with the commit they came from;
  # sequential retrieval gets such a package from that commit
  # https://github.com/rstudio/renv/issues/2582
  desc <- list(
    Package    = "bread",
    Version    = "1.0.0",
    Source     = "Repository",
    Repository = "https://example.r-universe.dev",
    RemoteUrl  = "https://github.com/example/bread",
    RemoteSha  = "0123456789abcdef0123456789abcdef01234567"
  )

  expect_null(renv_graph_url_repository(desc))
  expect_false(p3m)

  # the same version, recorded without a commit, is
  desc$RemoteUrl <- NULL
  desc$RemoteSha <- NULL
  info <- renv_graph_url_repository(desc)
  expect_equal(info$reponame, "P3M")
  expect_true(p3m)

})

test_that("P3M database failures fall through to the source archive", {

  renv_tests_scope()
  renv_scope_options(pkgType = "both")

  repourl <- contrib.url(getOption("repos")[[1L]], type = "source")
  local_mocked_bindings(
    renv_available_packages_latest = function(package, ...) {
      record <- list(Package = package, Version = "9.9.9", Source = "Repository")
      renv_record_tag(record, type = "source", url = repourl, name = "CRAN")
    },
    renv_available_packages_entry = function(...) stop("version not available"),
    renv_p3m_enabled = function(type = NULL) TRUE,
    renv_retrieve_repos_p3m_date = function(record) stop("could not download the P3M database")
  )

  desc <- list(Package = "bread", Version = "1.0.0", Source = "Repository")
  info <- renv_graph_url_repository(desc)

  expect_equal(info$pkgtype, "source")
  expect_match(info$url, "Archive", fixed = TRUE)

})

test_that("the type requested by install() governs whether P3M is consulted", {

  renv_tests_scope()
  renv_scope_options(pkgType = "both", renv.config.ppm.enabled = TRUE)

  repourl <- contrib.url(getOption("repos")[[1L]], type = "source")
  local_mocked_bindings(
    renv_available_packages_latest = function(package, ...) {
      record <- list(Package = package, Version = "9.9.9", Source = "Repository")
      renv_record_tag(record, type = "source", url = repourl, name = "CRAN")
    },
    renv_available_packages_entry = function(...) stop("version not available"),
    renv_retrieve_repos_p3m_date = function(record) as.Date("2024-01-15")
  )

  desc <- list(Package = "bread", Version = "1.0.0", Source = "Repository")
  info <- renv_graph_url_repository(desc)
  expect_equal(info$reponame, "P3M")

  renv_scope_binding(the, "install_pkg_type", "source")
  info <- renv_graph_url_repository(desc)
  expect_equal(info$pkgtype, "source")
  expect_match(info$url, "Archive", fixed = TRUE)

})

test_that("strict restores retrieve from the recorded repository, not P3M", {

  renv_tests_scope()
  renv_scope_options(pkgType = "both")

  repourl <- contrib.url(getOption("repos")[[1L]], type = "source")
  local_mocked_bindings(
    renv_available_packages_latest = function(package, ...) {
      record <- list(Package = package, Version = "9.9.9", Source = "Repository")
      renv_record_tag(record, type = "source", url = repourl, name = "CRAN")
    },
    renv_available_packages_entry = function(...) stop("version not available"),
    renv_p3m_enabled = function(type = NULL) TRUE,
    renv_retrieve_repos_p3m_date = function(record) as.Date("2024-01-15")
  )

  desc <- list(
    Package    = "bread",
    Version    = "1.0.0",
    Source     = "Repository",
    Repository = getOption("repos")[[1L]]
  )

  renv_scope_restore(project = getwd(), strict = TRUE)
  info <- renv_graph_url_repository(desc)
  expect_equal(info$pkgtype, "source")
  expect_match(info$url, "Archive", fixed = TRUE)

  # records naming a repository by name rather than URL aren't pinned to it
  desc$Repository <- "CRAN"
  info <- renv_graph_url_repository(desc)
  expect_equal(info$reponame, "P3M")

})

test_that("strict restores don't take the recorded version from P3M", {

  renv_tests_scope()

  # P3M has the recorded version as its newest, and no repository has it;
  # the test repository stands in for P3M
  p3murl <- contrib.url(getOption("repos")[[1L]], type = "source")
  renv_scope_options(pkgType = "both", repos = character())

  local_mocked_bindings(
    renv_p3m_enabled = function(type = NULL) TRUE,
    renv_available_packages_latest_p3m = function(package, type = NULL, repos = NULL) {
      record <- list(Package = package, Version = "1.0.0", Source = "Repository", Repository = "P3M")
      renv_record_tag(record, type = "source", url = p3murl, name = "P3M")
    }
  )

  desc <- list(
    Package    = "bread",
    Version    = "1.0.0",
    Source     = "Repository",
    Repository = "file:///nonexistent/repo"
  )

  info <- renv_graph_url_repository(desc)
  expect_equal(info$reponame, "P3M")

  # https://github.com/rstudio/renv/issues/2551
  renv_scope_restore(project = getwd(), strict = TRUE)
  expect_null(renv_graph_url_repository(desc))

})

test_that("strict restores take the repository from the record, not its description", {

  renv_tests_scope()
  renv_scope_binding(the, "install_pkg_type", "source")
  renv_scope_restore(project = getwd(), strict = TRUE)

  # the test repository has bread 1.0.0, and described it; the record
  # still names another repository
  record <- list(
    Package    = "bread",
    Version    = "1.0.0",
    Source     = "Repository",
    Repository = "file:///nonexistent/repo"
  )

  desc <- record
  desc$Repository <- "CRAN"
  attr(desc, "record") <- record
  expect_null(renv_graph_url_repository(desc))

  # a record that names its repository by name is not strict, whatever
  # URL its description carries
  record$Repository <- "CRAN"
  desc <- record
  desc$Repository <- "file:///nonexistent/repo/src/contrib"
  attr(desc, "record") <- record

  info <- renv_graph_url_repository(desc)
  expect_match(info$url, "bread_1.0.0.tar.gz", fixed = TRUE)

})

# https://github.com/rstudio/renv/issues/2759
test_that("strict restores download an older version as the binary that the recorded repository lists", {

  skip_on_cran()
  skip_if(identical(.Platform$pkgType, "source"))

  renv_tests_scope()
  project <- getwd()

  descriptions <- list(
    heredoc("
      Package: tart
      Version: 2.0.0
    ")
  )

  repopath <- renv_tests_scope_repos_custom(descriptions)

  # the repository has tart 1.0.0 in its archive, and as a binary
  sources <- renv_scope_tempfile("renv-sources-")
  ensure_directory(file.path(sources, "tart"))
  description <- heredoc("
    Package: tart
    Version: 1.0.0
  ")
  writeLines(description, con = file.path(sources, "tart/DESCRIPTION"))

  archive <- file.path(repopath, "src/contrib/Archive/tart")
  ensure_directory(archive)
  bincontrib <- paste0(repopath, contrib.url("", type = "binary"))
  ensure_directory(bincontrib)

  local({
    renv_scope_wd(sources)
    tar(file.path(archive, "tart_1.0.0.tar.gz"), "tart", compression = "gzip")

    renv_scope_wd(bincontrib)
    library <- renv_scope_tempfile("renv-library-")
    ensure_directory(library)
    package <- file.path(sources, "tart")
    args <- c("CMD", "INSTALL", "--build", "-l", renv_shell_path(library), renv_shell_path(package))
    renv_system_exec(R(), args)
  })

  type <- if (renv_platform_windows()) "win.binary" else "mac.binary"
  tools::write_PACKAGES(bincontrib, type = type)

  desc <- list(
    Package    = "tart",
    Version    = "1.0.0",
    Source     = "Repository",
    Repository = getOption("repos")[["CRAN"]]
  )

  renv_scope_options(pkgType = "both")
  renv_scope_restore(project = project, strict = TRUE)
  info <- renv_graph_url_repository(desc)
  expect_equal(info$pkgtype, "binary")

  # restore() plans the download from the package's description, which is
  # read from the binary index
  described <- renv_graph_description(desc)
  attr(described, "record") <- desc
  info <- renv_graph_url_repository(described)
  expect_equal(info$pkgtype, "binary")
  expect_match(info$url, "/bin/", fixed = TRUE)

})

test_that("strict restores upgrade a package within the recorded repository", {

  renv_tests_scope()
  renv_scope_binding(the, "install_pkg_type", "source")

  # a repository whose current toast is 0.0.1, with toast 0.1.0 archived
  repopath <- renv_scope_tempfile("renv-repos-")
  contrib <- file.path(repopath, "src/contrib")
  archive <- file.path(contrib, "Archive/toast")
  ensure_directory(archive)
  source <- file.path(renv_tests_repopath(), "src/contrib")
  expect_true(file.copy(file.path(source, "toast_0.0.1.tar.gz"), to = contrib))
  expect_true(file.copy(file.path(source, "Archive/toast/toast_0.1.0.tar.gz"), to = archive))
  tools::write_PACKAGES(contrib, type = "source")

  fmt <- if (renv_platform_windows()) "file:///%s" else "file://%s"
  repourl <- sprintf(fmt, renv_path_normalize(repopath))

  # breakfast requires toast (>= 1.0.0), so toast is upgraded to the latest
  # version. the test repository has toast 1.0.0; the recorded one has
  # nothing newer than the recorded version, which is kept
  records <- list(
    toast = list(
      Package    = "toast",
      Version    = "0.1.0",
      Source     = "Repository",
      Repository = repourl
    )
  )

  local({
    renv_scope_restore(project = getwd(), records = records, strict = TRUE)
    descriptions <- suppressWarnings(renv_graph_init("breakfast", records = records))
    expect_identical(descriptions$toast$Version, "0.1.0")
    info <- renv_graph_url_repository(descriptions$toast)
    expect_true(startsWith(info$url, repourl))
  })

  # without strict, toast comes from the test repository
  descriptions <- renv_graph_init("breakfast", records = records)
  expect_identical(descriptions$toast$Version, "1.0.0")

})

test_that("a strict record without a version is still pinned", {

  renv_tests_scope()

  # a retried restore keeps only the repository of a strict record
  records <- list(
    bread = list(
      Package    = "bread",
      Source     = "Repository",
      Repository = "https://example.com/repo"
    )
  )

  expect_false(renv_graph_pinned_record("bread", records))

  renv_scope_restore(project = getwd(), strict = TRUE)
  expect_true(renv_graph_pinned_record("bread", records))

})

test_that("the latest entry's File is not used for another version", {

  renv_tests_scope()

  # only the last fallback can describe the requested version
  full <- list(
    Package    = "bread",
    Version    = "2.0.0",
    File       = "bread_2.0.0.tar.xz",
    Repository = "https://example.com/src/contrib"
  )

  local_mocked_bindings(
    renv_available_packages_entry = function(package, type = "source", repos = NULL, filter = NULL, ...) {
      if (is.null(filter)) full else stop("version not available")
    },
    renv_available_packages_latest = function(package, ...) {
      list(Package = package, Version = "2.0.0", Source = "Repository", Repository = "CRAN")
    },
    renv_graph_description_archive = function(record) stop("no archive")
  )

  record <- list(Package = "bread", Version = "1.0.0", Source = "Repository")
  expect_warning(
    desc <- renv_graph_description_repository(record),
    "using dependencies from the latest version"
  )

  expect_identical(desc$Version, "1.0.0")
  expect_null(desc$File)
  expect_identical(renv_retrieve_repos_archive_name(desc, "source"), "bread_1.0.0.tar.gz")

})

test_that("strict restores don't take a version the recorded repository lacks from another", {

  renv_tests_scope()

  # a repository with only bread 0.0.1; the test repository has bread 1.0.0
  repopath <- renv_scope_tempfile("renv-repos-")
  contrib <- file.path(repopath, "src/contrib")
  ensure_directory(contrib)
  archive <- file.path(renv_tests_repopath(), "src/contrib/bread_0.0.1.tar.gz")
  expect_true(file.copy(archive, to = contrib))
  tools::write_PACKAGES(contrib, type = "source")

  fmt <- if (renv_platform_windows()) "file:///%s" else "file://%s"
  repourl <- sprintf(fmt, renv_path_normalize(repopath))

  desc <- list(
    Package    = "bread",
    Version    = "1.0.0",
    Source     = "Repository",
    Repository = repourl
  )

  # the only place left to look is the recorded repository's archive
  # https://github.com/rstudio/renv/issues/2550
  renv_scope_binding(the, "install_pkg_type", "source")
  local({
    renv_scope_restore(project = getwd(), strict = TRUE)
    info <- renv_graph_url_repository(desc)
    expect_true(startsWith(info$url, repourl))
  })

  # without strict, the test repository supplies it
  info <- renv_graph_url_repository(desc)
  expect_match(info$url, "bread_1.0.0.tar.gz", fixed = TRUE)
  expect_false(startsWith(info$url, repourl))

})

# https://github.com/rstudio/renv/issues/2583
test_that("the archive of a repository with a custom binary package type is found", {

  skip_if(getRversion() < "4.6.0", "custom binary package types require R 4.6.0")
  renv_tests_scope()

  platform <- .Platform
  platform$pkgType <- "linux.binary.ubuntu-jammy"
  renv_scope_binding(baseenv(), ".Platform", platform)
  renv_scope_options(pkgType = "binary", renv.config.ppm.enabled = FALSE)

  # a repository with bread 1.0.0 as a binary, and bread 0.0.1 in its archive
  repopath <- renv_scope_tempfile("renv-repos-")
  fmt <- if (renv_platform_windows()) "file:///%s" else "file://%s"
  repourl <- sprintf(fmt, renv_path_normalize(repopath))

  source <- file.path(renv_tests_repopath(), "src/contrib")
  contrib <- file.path(repopath, "src/contrib")
  archive <- file.path(contrib, "Archive/bread")
  ensure_directory(archive)
  expect_true(file.copy(file.path(source, "bread_1.0.0.tar.gz"), to = contrib))
  expect_true(file.copy(file.path(source, "bread_0.0.1.tar.gz"), to = archive))
  tools::write_PACKAGES(contrib, type = "source")

  binary <- paste0(repopath, contrib.url("", type = "binary"))
  ensure_directory(binary)
  indexes <- list.files(contrib, pattern = "^PACKAGES", full.names = TRUE)
  expect_true(all(file.copy(indexes, to = binary)))

  renv_scope_options(repos = c(CUSTOM = repourl))

  desc <- list(Package = "bread", Version = "0.0.1", Source = "Repository")
  info <- renv_graph_url_repository(desc)

  expected <- file.path(repourl, "src/contrib/Archive/bread/bread_0.0.1.tar.gz")
  expect_equal(info$url, expected)

})

# adjacency graph ----

test_that("renv_graph_adjacency computes correct structure for chain", {

  renv_tests_scope()

  descriptions <- renv_graph_init("breakfast")
  g <- renv_graph_adjacency(descriptions)

  # breakfast -> oatmeal, toast; toast -> bread; bread, oatmeal -> nothing
  expect_true(setequal(g$packages, c("breakfast", "oatmeal", "toast", "bread")))
  expect_true("toast" %in% g$adj[["breakfast"]])
  expect_true("oatmeal" %in% g$adj[["breakfast"]])
  expect_equal(g$adj[["bread"]], character())
  expect_equal(g$adj[["oatmeal"]], character())
  expect_equal(g$adj[["toast"]], "bread")

  # in-degree: bread=0, oatmeal=0, toast=1 (from breakfast), breakfast=0 wait no
  # in-degree counts deps *within the set* for each package
  expect_equal(g$indegree[["bread"]], 0L)
  expect_equal(g$indegree[["oatmeal"]], 0L)
  expect_equal(g$indegree[["toast"]], 1L)       # depends on bread
  expect_equal(g$indegree[["breakfast"]], 2L)    # depends on oatmeal + toast

  # reverse adjacency: bread is depended on by toast; toast by breakfast
  expect_true("toast" %in% g$revadj[["bread"]])
  expect_true("breakfast" %in% g$revadj[["toast"]])
  expect_true("breakfast" %in% g$revadj[["oatmeal"]])

})

test_that("renv_graph_adjacency handles independent packages", {

  renv_tests_scope()

  descriptions <- renv_graph_init(c("bread", "egg"))
  g <- renv_graph_adjacency(descriptions)

  # no edges between independent packages
  expect_equal(g$adj[["bread"]], character())
  expect_equal(g$adj[["egg"]], character())
  expect_equal(g$indegree[["bread"]], 0L)
  expect_equal(g$indegree[["egg"]], 0L)

})

test_that("renv_graph_adjacency handles empty input", {

  g <- renv_graph_adjacency(list())
  expect_equal(length(g$packages), 0L)
  expect_equal(length(g$adj), 0L)

})

# version requirements ----

test_that("renv_graph_requirements extracts version constraints", {

  renv_tests_scope()

  # breakfast depends on toast (>= 1.0.0)
  descriptions <- renv_graph_init("breakfast")
  requirements <- renv_graph_requirements(descriptions)

  # toast should have a requirement from breakfast
  reqs <- requirements[["toast"]]
  expect_true(is.data.frame(reqs))
  expect_true(nrow(reqs) >= 1L)
  expect_true("breakfast" %in% reqs$RequiredBy)

})

test_that("renv_graph_requirements includes project DESCRIPTION constraints", {

  project <- renv_tests_scope()

  desc <- c(
    "Type: Project",
    "Package: myproject",
    "Imports: bread (>= 1.0.0)"
  )
  writeLines(desc, con = "DESCRIPTION")

  descriptions <- renv_graph_init("toast", project = project)
  requirements <- renv_graph_requirements(descriptions, project = project)

  reqs <- requirements[["bread"]]
  expect_true(is.data.frame(reqs))
  expect_true("myproject" %in% reqs$RequiredBy)
  expect_equal(reqs$Require[reqs$RequiredBy == "myproject"], ">=")
  expect_equal(reqs$Version[reqs$RequiredBy == "myproject"], "1.0.0")

})

test_that("project DESCRIPTION constraints don't override Remotes entries", {

  project <- renv_tests_scope()

  # a local copy of 'bread', older than the version on the repository
  root <- renv_scope_tempfile("renv-remotes-")
  source <- file.path(root, "bread")
  renv_file_copy(renv_tests_path("packages/bread"), source)

  descpath <- file.path(source, "DESCRIPTION")
  bread <- renv_description_read(descpath)
  bread$Version <- "0.5.0"
  renv_dcf_write(bread, file = descpath)

  desc <- c(
    "Type: Project",
    "Package: myproject",
    "Imports: bread (>= 1.0.0)",
    sprintf("Remotes: local::%s", source)
  )
  writeLines(desc, con = "DESCRIPTION")

  # the Remotes entry wins; the constraint is only reported
  descriptions <- renv_graph_init("bread", project = project)
  expect_equal(descriptions$bread$Version, "0.5.0")

})

test_that("project DESCRIPTION constraints don't override versioned Remotes entries", {

  project <- renv_tests_scope()

  desc <- c(
    "Type: Project",
    "Package: myproject",
    "Imports: bread (>= 1.0.0)",
    "Remotes: bread@0.1.0"
  )
  writeLines(desc, con = "DESCRIPTION")

  descriptions <- renv_graph_init("bread", project = project)
  expect_equal(descriptions$bread$Version, "0.1.0")

})

test_that("renv_graph_compatible accepts satisfied constraints", {

  reqs <- data.frame(
    Package    = "toast",
    Require    = ">=",
    Version    = "1.0.0",
    RequiredBy = "breakfast",
    stringsAsFactors = FALSE
  )

  expect_true(renv_graph_compatible("1.0.0", reqs))
  expect_true(renv_graph_compatible("2.0.0", reqs))

})

test_that("renv_graph_compatible rejects unsatisfied constraints", {

  reqs <- data.frame(
    Package    = "toast",
    Require    = ">=",
    Version    = "2.0.0",
    RequiredBy = "breakfast",
    stringsAsFactors = FALSE
  )

  expect_false(renv_graph_compatible("1.0.0", reqs))
  expect_false(renv_graph_compatible("1.9.9", reqs))

})

test_that("renv_graph_compatible handles multiple constraints", {

  reqs <- data.frame(
    Package    = c("toast", "toast"),
    Require    = c(">=", ">="),
    Version    = c("1.0.0", "1.5.0"),
    RequiredBy = c("pkg1", "pkg2"),
    stringsAsFactors = FALSE
  )

  expect_true(renv_graph_compatible("1.5.0", reqs))
  expect_true(renv_graph_compatible("2.0.0", reqs))
  expect_false(renv_graph_compatible("1.2.0", reqs))

})

test_that("renv_graph_compatible returns TRUE for no requirements", {

  expect_true(renv_graph_compatible("1.0.0", NULL))
  expect_true(renv_graph_compatible("1.0.0", data.frame()))

})

test_that("renv_graph_compatible ignores malformed operators", {

  # a typo in a DESCRIPTION constraint shouldn't abort installation
  reqs <- data.frame(
    Package    = "toast",
    Require    = "=>",
    Version    = "2.0.0",
    RequiredBy = "breakfast",
    stringsAsFactors = FALSE
  )

  expect_true(renv_graph_compatible("1.0.0", reqs))

})

test_that("renv_graph_requirements_active drops project constraints for pinned packages", {

  reqs <- data.frame(
    Package    = c("bread", "bread"),
    Require    = c(">=", ">="),
    Version    = c("0.1.0", "1.0.0"),
    RequiredBy = c("toast", "myproject"),
    Project    = c(FALSE, TRUE),
    stringsAsFactors = FALSE
  )

  desc <- list(Package = "bread", Version = "0.1.0")
  expect_equal(nrow(renv_graph_requirements_active(reqs, desc)), 2L)

  attr(desc, "pinned") <- TRUE
  active <- renv_graph_requirements_active(reqs, desc)
  expect_equal(active$RequiredBy, "toast")

  expect_null(renv_graph_requirements_active(NULL, desc))

})

# needs update ----

test_that("renv_graph_needs_update preserves installed transitive deps", {

  renv_tests_scope()

  # install bread 1.0.0 into the test library
  descriptions <- renv_graph_init("bread")
  renv_graph_install(descriptions)
  expect_true(renv_package_installed("bread"))

  # set up restore state as though "breakfast" was explicitly requested;
  # bread is a transitive dependency, not explicitly requested
  renv_scope_restore(
    project  = getwd(),
    library  = renv_libpaths_active(),
    packages = "breakfast"
  )

  # simulate graph resolution having resolved bread to a newer version
  record <- list(Package = "bread", Version = "2.0.0", Source = "Repository")

  # requirements that bread 1.0.0 satisfies
  requirements <- new.env(parent = emptyenv())
  requirements[["bread"]] <- data.frame(
    Package    = "bread",
    Require    = ">=",
    Version    = "1.0.0",
    RequiredBy = "toast",
    stringsAsFactors = FALSE
  )

  # installed bread 1.0.0 satisfies >= 1.0.0, so no update needed
  expect_false(renv_graph_needs_update("bread", record, requirements))

})

test_that("renv_graph_needs_update upgrades when requirements not satisfied", {

  renv_tests_scope()

  # install bread 1.0.0
  descriptions <- renv_graph_init("bread")
  renv_graph_install(descriptions)

  renv_scope_restore(
    project  = getwd(),
    library  = renv_libpaths_active(),
    packages = "breakfast"
  )

  record <- list(Package = "bread", Version = "2.0.0", Source = "Repository")

  # requirements that bread 1.0.0 does NOT satisfy
  requirements <- new.env(parent = emptyenv())
  requirements[["bread"]] <- data.frame(
    Package    = "bread",
    Require    = ">=",
    Version    = "2.0.0",
    RequiredBy = "toast",
    stringsAsFactors = FALSE
  )

  # installed bread 1.0.0 doesn't satisfy >= 2.0.0, so update is needed
  expect_true(renv_graph_needs_update("bread", record, requirements))

})

test_that("renv_graph_needs_update ignores project constraints for pinned packages", {

  renv_tests_scope()

  # install bread 1.0.0
  descriptions <- renv_graph_init("bread")
  renv_graph_install(descriptions)

  renv_scope_restore(
    project  = getwd(),
    library  = renv_libpaths_active(),
    packages = "breakfast"
  )

  # the project asks for a newer bread than is installed, but bread
  # is pinned (e.g. via Remotes), so the project constraint is moot
  requirements <- new.env(parent = emptyenv())
  requirements[["bread"]] <- data.frame(
    Package    = "bread",
    Require    = ">=",
    Version    = "2.0.0",
    RequiredBy = "myproject",
    Project    = TRUE,
    stringsAsFactors = FALSE
  )

  # the graph resolved bread to a version that isn't installed yet
  record <- list(Package = "bread", Version = "2.0.0", Source = "Repository")
  expect_true(renv_graph_needs_update("bread", record, requirements))

  attr(record, "pinned") <- TRUE
  expect_false(renv_graph_needs_update("bread", record, requirements))

})

test_that("renv_graph_needs_update always updates explicitly-requested packages", {

  renv_tests_scope()

  # install bread 1.0.0
  descriptions <- renv_graph_init("bread")
  renv_graph_install(descriptions)

  # bread is explicitly requested this time
  renv_scope_restore(
    project  = getwd(),
    library  = renv_libpaths_active(),
    packages = "bread"
  )

  record <- list(Package = "bread", Version = "2.0.0", Source = "Repository")

  # requirements that bread 1.0.0 satisfies
  requirements <- new.env(parent = emptyenv())
  requirements[["bread"]] <- data.frame(
    Package    = "bread",
    Require    = ">=",
    Version    = "1.0.0",
    RequiredBy = "toast",
    stringsAsFactors = FALSE
  )

  # even though 1.0.0 satisfies requirements, bread was explicitly
  # requested so it should be updated
  expect_true(renv_graph_needs_update("bread", record, requirements))

})

test_that("renv_graph_needs_update returns TRUE when package not installed", {

  renv_tests_scope()

  renv_scope_restore(
    project  = getwd(),
    library  = renv_libpaths_active(),
    packages = "breakfast"
  )

  record <- list(Package = "bread", Version = "1.0.0", Source = "Repository")
  requirements <- new.env(parent = emptyenv())

  # bread is not installed, so it needs to be installed
  expect_true(renv_graph_needs_update("bread", record, requirements))

})

# install result parsing ----

test_that("renv_graph_install_parse_result handles NULL data", {

  elapsed <- as.difftime(1, units = "secs")
  result <- renv_graph_install_parse_result(NULL, elapsed)

  expect_false(result$success)
  expect_true(grepl("unexpectedly", result$output))
  expect_equal(result$elapsed, elapsed)

})

test_that("renv_graph_install_parse_result handles error object", {

  elapsed <- as.difftime(2, units = "secs")
  err <- simpleError("something went wrong")
  result <- renv_graph_install_parse_result(err, elapsed)

  expect_false(result$success)
  expect_equal(result$output, "something went wrong")
  expect_equal(result$elapsed, elapsed)

})

test_that("renv_graph_install_parse_result handles successful output", {

  elapsed <- as.difftime(3, units = "secs")
  output <- c("* installing *source* package 'bread' ...", "* DONE (bread)")
  attr(output, "status") <- 0L
  result <- renv_graph_install_parse_result(output, elapsed)

  expect_true(result$success)
  expect_equal(result$output, output)

})

test_that("renv_graph_install_parse_result handles failed output", {

  elapsed <- as.difftime(4, units = "secs")
  output <- c("ERROR: compilation failed")
  attr(output, "status") <- 1L
  result <- renv_graph_install_parse_result(output, elapsed)

  expect_false(result$success)
  expect_equal(result$output, output)

})

test_that("renv_graph_install_parse_result handles output with no status attr", {

  elapsed <- as.difftime(1, units = "secs")
  output <- c("some output")
  result <- renv_graph_install_parse_result(output, elapsed)

  # no status attribute means success (status 0)
  expect_true(result$success)

})

# install classification ----

test_that("renv_graph_install_classify inspects archive contents", {

  # the classifier must not trust the record's "type" attribute;
  # for PPM "binary" repositories, the attribute reflects the
  # requested type, not the real contents of the archive.
  path <- renv_tests_path("local/skeleton/skeleton_1.0.1.tar.gz")

  record <- list(Package = "skeleton", Path = path)
  expect_equal(renv_graph_install_classify(record), "source")

  # a misleading "binary" tag must not override the real type
  attr(record, "type") <- "binary"
  expect_equal(renv_graph_install_classify(record), "source")

})

# install needs unpack ----

test_that("renv_graph_install_needs_unpack returns TRUE for RemoteSubdir", {

  record <- list(
    Package      = "mypkg",
    Path         = "/tmp/mypkg.tar.gz",
    RemoteSubdir = "subdir"
  )
  expect_true(renv_graph_install_needs_unpack(record, "source"))

})

test_that("renv_graph_install_needs_unpack returns FALSE for simple tar.gz source", {

  archive <- renv_scope_tempfile("renv-test-", fileext = ".tar.gz")
  file.create(archive)

  record <- list(Package = "mypkg", Path = archive)
  renv_scope_options(renv.config.install.build = FALSE)
  expect_false(renv_graph_install_needs_unpack(record, "source"))

})

# install error reporting ----

test_that("renv_graph_install_errors reports direct failures", {

  renv_scope_options(renv.verbose = TRUE, renv.caution.verbose = TRUE)

  descriptions <- list(
    bread = list(Package = "bread", Version = "1.0.0")
  )

  errors <- list(
    list(package = "bread", message = "compilation failed")
  )

  output <- capture.output(
    renv_graph_install_errors(errors, "bread", descriptions)
  )

  output <- paste(output, collapse = "\n")
  expect_true(grepl("bread", output))
  expect_true(grepl("compilation failed", output))

})

test_that("renv_graph_install_errors reports dependency cascade failures", {

  renv_scope_options(renv.verbose = TRUE, renv.caution.verbose = TRUE)

  descriptions <- list(
    bread = list(Package = "bread", Version = "1.0.0"),
    toast = list(Package = "toast", Version = "1.0.0", Depends = "bread")
  )

  errors <- list(
    list(package = "bread", message = "compilation failed")
  )
  failed <- c("bread", "toast")

  output <- capture.output(
    renv_graph_install_errors(errors, failed, descriptions)
  )

  output <- paste(output, collapse = "\n")
  expect_true(grepl("bread", output))
  expect_true(grepl("toast", output))
  expect_true(grepl("dependency failed", output))

})

test_that("renv_graph_install_errors names dependencies reached through external packages", {

  renv_scope_options(renv.verbose = TRUE, renv.caution.verbose = TRUE)

  # gridExtra -> gtable -> rlang, where gtable was linked from the cache
  descriptions <- list(
    gridExtra = list(Package = "gridExtra", Imports = "gtable"),
    gtable    = list(Package = "gtable", Imports = "rlang"),
    rlang     = list(Package = "rlang")
  )

  errors <- list(
    list(package = "rlang", message = "install failed")
  )
  failed <- c("rlang", "gridExtra")
  external <- descriptions["gtable"]

  output <- capture.output(
    renv_graph_install_errors(errors, failed, descriptions, external = external)
  )

  expect_true(any(grepl("[gridExtra]: dependency failed (rlang)", output, fixed = TRUE)))

})

test_that("renv_graph_install_reason describes how an install failed", {

  # R CMD INSTALL reports its own errors
  output <- c(
    "* installing *source* package 'bread' ...",
    "ERROR: lazy loading failed for package 'bread'",
    "* removing '/library/bread'"
  )
  result <- list(success = FALSE, output = structure(output, status = 1L))
  expect_equal(
    renv_graph_install_reason(result),
    "install failed: lazy loading failed for package 'bread'"
  )

  # without one, all we know is how it exited
  result <- list(success = FALSE, output = structure(output[-2L], status = 137L))
  expect_equal(renv_graph_install_reason(result), "install failed [exit status 137]")

  # a worker which failed some other way describes the failure itself
  result <- renv_graph_install_parse_result(NULL, elapsed = 0)
  expect_equal(
    renv_graph_install_reason(result),
    "install failed: worker process exited unexpectedly"
  )

  # the install can also succeed without leaving a package behind
  result <- list(success = TRUE, output = "* DONE (bread)")
  expect_match(renv_graph_install_reason(result), "not in the library")

})

test_that("renv_graph_install_errors is silent with no errors", {

  output <- capture.output(
    renv_graph_install_errors(list(), character(), list())
  )
  expect_equal(length(output), 0L)

})

test_that("download failures report the underlying cause (#2340)", {

  skip_on_cran()
  skip_on_windows()
  skip_if(Sys.info()[["user"]] == "root")

  # use an isolated root, so the package is downloaded rather than
  # linked from the cache shared by other tests
  renv_tests_scope("bread", isolated = TRUE)
  init(bare = TRUE)

  # simulate an unwritable download destination, as might happen
  # with a shared renv root whose permissions are misconfigured
  destdir <- renv_paths_source("repository", "bread")
  ensure_directory(destdir)
  Sys.chmod(destdir, "0555")
  defer(Sys.chmod(destdir, "0755"))

  renv_scope_options(renv.verbose = TRUE, renv.caution.verbose = TRUE)
  output <- capture.output(status <- catch(install("bread")))
  output <- paste(output, collapse = "\n")
  expect_true(grepl("is not writable", output))
  expect_true(grepl(basename(destdir), output, fixed = TRUE))

})

test_that("sequential retrieval keeps the renv.download.headers option (#2637)", {

  renv_tests_scope(isolated = TRUE)
  init()

  # a repository that has egg only in its archive; the install graph leaves
  # such a package to sequential retrieval
  tarball <- file.path(
    renv_tests_repopath(),
    "src/contrib/Archive/egg/egg_0.1.0.tar.gz"
  )
  archive <- renv_tests_archive_repo(
    package = "egg",
    version = "0.1.0",
    tarball = tarball
  )

  headers <- function(url) character()
  renv_scope_options(
    repos = c(ARCHIVED = archive$url),
    renv.download.headers = headers
  )

  # record the header function in effect for each sequential retrieval
  seen <- list()
  retrieve <- renv_retrieve_impl_one
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_retrieve_impl_one",
    replacement = function(package) {
      seen[package] <<- list(getOption("renv.download.headers"))
      retrieve(package)
    }
  )

  install("egg@0.1.0")

  expect_identical(seen, list(egg = headers))
  expect_true(renv_package_installed("egg"))

})

# wave cycle detection ----

test_that("renv_graph_waves warns on dependency cycle", {

  # synthetic descriptions that form a cycle: A -> B -> A
  descriptions <- list(
    A = list(Package = "A", Version = "1.0.0", Depends = "B"),
    B = list(Package = "B", Version = "1.0.0", Depends = "A")
  )

  expect_warning(
    waves <- renv_graph_waves(descriptions),
    "dependency cycle"
  )

  # all packages should still appear
  all_pkgs <- unlist(waves)
  expect_true(setequal(all_pkgs, c("A", "B")))

})

test_that("renv_graph_waves handles empty input", {

  waves <- renv_graph_waves(list())
  expect_equal(waves, list())

})

# install pipeline integration tests ----

test_that("renv_graph_install installs multiple independent packages", {

  renv_tests_scope()

  # bread and egg have no dependency relationship
  descriptions <- renv_graph_init(c("bread", "egg"))
  records <- renv_graph_install(descriptions)

  expect_true(setequal(names(records), c("bread", "egg")))
  expect_true(renv_package_installed("bread"))
  expect_true(renv_package_installed("egg"))

})

test_that("renv_graph_install skips already-installed packages", {

  renv_tests_scope()

  # install bread first
  descriptions <- renv_graph_init("bread")
  renv_graph_install(descriptions)
  expect_true(renv_package_installed("bread"))

  # now install breakfast; bread should be skipped
  descriptions <- renv_graph_init("breakfast")
  records <- renv_graph_install(descriptions)

  # breakfast and its other deps should be installed
  expect_true(renv_package_installed("breakfast"))
  expect_true(renv_package_installed("toast"))
  expect_true(renv_package_installed("oatmeal"))

})

test_that("renv_graph_install returns empty list for empty input", {

  renv_tests_scope()

  records <- renv_graph_install(list())
  expect_equal(records, list())

})

test_that("renv_graph_install handles deeper dependency chain", {

  renv_tests_scope()

  # jamie -> kevin + phone; kevin -> phone
  # three levels: phone -> kevin -> jamie
  descriptions <- renv_graph_init("jamie")
  records <- renv_graph_install(descriptions)

  expect_true("jamie" %in% names(records))
  expect_true("kevin" %in% names(records))
  expect_true("phone" %in% names(records))

  for (pkg in names(records))
    expect_true(renv_package_installed(pkg), info = pkg)

})

test_that("renv_graph_install with install.jobs = 1 uses sequential mode", {

  renv_tests_scope()
  renv_scope_options(renv.config.install.jobs = 1L)

  descriptions <- renv_graph_init("breakfast")
  records <- renv_graph_install(descriptions)

  expect_true(setequal(
    names(records),
    c("bread", "oatmeal", "toast", "breakfast")
  ))

  for (pkg in names(records))
    expect_true(renv_package_installed(pkg), info = pkg)

})

test_that("renv_graph_install with staged install", {

  renv_tests_scope()

  renv_scope_options(
    renv.config.install.staged = TRUE,
    renv.config.install.transactional = FALSE
  )

  descriptions <- renv_graph_init("breakfast")
  records <- renv_graph_install(descriptions)

  # all packages should be in the real library after staging
  library <- renv_libpaths_active()
  for (pkg in names(records))
    expect_true(renv_package_installed(pkg, lib.loc = library), info = pkg)

})

test_that("renv_graph_install reports packages discarded by a transactional rollback", {

  renv_tests_scope()

  # use a fresh cache so that breakfast is actually built (and fails)
  # rather than being copied from the cache
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile())

  # breakfast fails to install after its dependencies have been built
  renv_scope_options(
    renv.verbose = TRUE,
    renv.config.install.transactional = TRUE,
    install.opts = list(breakfast = "--version")
  )

  descriptions <- renv_graph_init("breakfast")
  expect_output(
    records <- renv_graph_install(descriptions),
    "Rolled back installation of 3 packages"
  )

  # nothing was installed, but the rolled-back packages are reported
  # so callers can tell them apart from the packages which failed
  # https://github.com/rstudio/renv/issues/2380
  expect_length(records, 0L)
  expect_setequal(attr(records, "rolledback"), c("bread", "oatmeal", "toast"))
  expect_setequal(attr(records, "failed"), "breakfast")

  library <- renv_libpaths_active()
  for (pkg in names(descriptions))
    expect_false(renv_package_installed(pkg, lib.loc = library), info = pkg)

})

test_that("renv_graph_install reports packages blocked by a failed dependency", {

  # older versions of R attempt every package, so nothing is ever blocked
  skip_if(getRversion() < "4.0")

  renv_tests_scope()

  # use a fresh cache so that bread is actually built (and fails)
  # rather than being copied from the cache
  renv_scope_envvars(RENV_PATHS_CACHE = renv_scope_tempfile())

  # bread fails to install, so toast (which depends on it) is never attempted
  renv_scope_options(install.opts = list(bread = "--libs-only"))

  descriptions <- renv_graph_init("toast")
  records <- renv_graph_install(descriptions)

  # both packages are reported as failed, but only toast as blocked, so
  # callers can tell it apart from the package which failed itself
  # https://github.com/rstudio/renv/issues/2452
  expect_length(records, 0L)
  expect_setequal(attr(records, "failed"), c("bread", "toast"))
  expect_equal(attr(records, "blocked"), "toast")

})

test_that("renv_graph_install_failed reports the cause of a rollback", {

  # requested packages which failed, or are otherwise missing, are reported
  records <- list(A = list(Package = "A"))
  expect_equal(renv_graph_install_failed(records, c("A", "B")), "B")

  # rolled-back packages didn't fail themselves ...
  records <- structure(list(), rolledback = c("A", "B"), failed = "C")
  expect_equal(renv_graph_install_failed(records, c("A", "B", "C")), "C")

  # ... so when only they are missing, the packages which caused the
  # rollback are reported instead, even if they weren't requested
  expect_equal(renv_graph_install_failed(records, c("A", "B")), "C")

})

test_that("renv_graph_install respects dependency ordering", {

  renv_tests_scope(isolated = TRUE)

  # disable cache so all packages go through source install
  renv_scope_options(renv.config.cache.enabled = FALSE)

  # track the order packages are finalized via a tracer;
  # use a shared environment so the tracer (evaluated inside the
  # renv namespace) can write to it
  env <- new.env(parent = emptyenv())
  env$order <- character()

  renv_scope_trace(
    what = renv:::renv_graph_install_finalize,
    tracer = bquote({
      .env <- .(env)
      .env$order <- c(.env$order, record$Package)
    })
  )

  descriptions <- renv_graph_init("breakfast")
  records <- renv_graph_install(descriptions)

  # bread must be finalized before toast, toast before breakfast
  bread_idx <- match("bread", env$order)
  toast_idx <- match("toast", env$order)
  breakfast_idx <- match("breakfast", env$order)

  expect_true(!is.na(bread_idx))
  expect_true(!is.na(toast_idx))
  expect_true(!is.na(breakfast_idx))
  expect_true(bread_idx < toast_idx)
  expect_true(toast_idx < breakfast_idx)

})

test_that("binary packages respect dependency ordering", {

  skip_on_cran()
  skip_if(identical(.Platform$pkgType, "source"),
          "binary packages not supported on this platform")

  renv_tests_scope(isolated = TRUE)

  # use binary packages from the test repository
  renv_scope_options(pkgType = .Platform$pkgType)
  renv_scope_binding(the, "install_pkg_type", "binary")

  # disable cache so all packages go through binary install
  renv_scope_options(renv.config.cache.enabled = FALSE)

  # track the order packages are finalized via a tracer
  env <- new.env(parent = emptyenv())
  env$order <- character()

  renv_scope_trace(
    what = renv:::renv_graph_install_finalize,
    tracer = bquote({
      .env <- .(env)
      .env$order <- c(.env$order, record$Package)
    })
  )

  descriptions <- renv_graph_init("breakfast")
  records <- renv_graph_install(descriptions)

  # all packages should be installed and loadable
  for (pkg in names(records))
    expect_true(renv_package_installed(pkg), info = pkg)

  # bread must be finalized before toast, toast before breakfast
  bread_idx <- match("bread", env$order)
  toast_idx <- match("toast", env$order)
  breakfast_idx <- match("breakfast", env$order)

  expect_true(!is.na(bread_idx))
  expect_true(!is.na(toast_idx))
  expect_true(!is.na(breakfast_idx))
  expect_true(bread_idx < toast_idx)
  expect_true(toast_idx < breakfast_idx)

})

# graph sort edge cases ----

test_that("renv_graph_sort handles empty input", {

  sorted <- renv_graph_sort(list())
  expect_equal(length(sorted), 0L)

})

test_that("renv_graph_sort produces stable ordering for independent packages", {

  renv_tests_scope()

  descriptions <- renv_graph_init(c("bread", "egg", "oatmeal"))
  sorted <- renv_graph_sort(descriptions)

  # all three should appear; order among independent packages
  # is deterministic (alphabetical from the queue)
  expect_equal(length(sorted), 3L)
  expect_true(setequal(names(sorted), c("bread", "egg", "oatmeal")))

})

# graph deps ----

test_that("renv_graph_deps extracts dependencies from Depends/Imports/LinkingTo", {

  desc <- list(
    Package   = "mypkg",
    Depends   = "R (>= 3.5), bread, oatmeal",
    Imports   = "toast",
    LinkingTo = "egg"
  )

  deps <- renv_graph_deps(desc)

  # R should be excluded (base package)
  expect_false("R" %in% deps)
  expect_true(setequal(deps, c("bread", "oatmeal", "toast", "egg")))

})

test_that("renv_graph_deps respects custom fields argument", {

  desc <- list(
    Package  = "mypkg",
    Depends  = "bread",
    Imports  = "toast",
    Suggests = "egg"
  )

  # default fields don't include Suggests
  deps_default <- renv_graph_deps(desc)
  expect_false("egg" %in% deps_default)

  # custom fields can include Suggests
  deps_custom <- renv_graph_deps(desc, fields = c("Depends", "Imports", "Suggests"))
  expect_true("egg" %in% deps_custom)

})

test_that("renv_graph_deps handles list-valued dependency fields from v2 lockfiles", {

  # v2 lockfile records store dependency fields as lists (JSON arrays)
  # rather than comma-separated strings; renv_graph_deps should handle both
  desc <- list(
    Package   = "mypkg",
    Imports   = list("Rcpp", "data.table", "jsonlite"),
    LinkingTo = list("Rcpp", "BH")
  )

  deps <- renv_graph_deps(desc)
  expect_true(setequal(deps, c("Rcpp", "data.table", "jsonlite", "BH")))

})

test_that("renv_graph_deps returns empty for package with no deps", {

  desc <- list(Package = "mypkg", Version = "1.0.0")
  deps <- renv_graph_deps(desc)
  expect_equal(deps, character())

})

# graph URLs for multiple sources ----

test_that("renv_graph_urls resolves URLs for full dependency tree", {

  renv_tests_scope()

  descriptions <- renv_graph_init("breakfast")
  urls <- renv_graph_urls(descriptions)

  # every package should have a resolved URL (they're all from the test repo)
  for (pkg in names(descriptions)) {
    info <- urls[[pkg]]
    expect_true(is.list(info), info = pkg)
    expect_true(nzchar(info$url), info = pkg)
  }

})

test_that("renv_graph_urls gracefully handles mixed sources", {

  renv_tests_scope()

  descriptions <- list(
    bread = list(Package = "bread", Version = "1.0.0", Source = "Repository"),
    fake  = list(Package = "fake", Version = "1.0.0", Source = "unknown_source")
  )

  urls <- renv_graph_urls(descriptions)

  # bread should resolve; fake should be NULL
  expect_true(is.list(urls[["bread"]]))
  expect_null(urls[["fake"]])

})

test_that("renv_graph_urls prefers the archive URL in a pak reference", {

  renv_tests_scope()

  archive <- "https://example.invalid/bread_1.0.0.tar.gz"
  homepage <- "https://example.invalid/bread"
  record <- list(
    Package = "bread",
    Version = "1.0.0",
    Source = "URL",
    RemoteType = "url",
    RemotePkgRef = paste0("bread=url::", archive),
    RemoteUrl = homepage
  )

  plan <- renv_graph_urls(list(bread = record))$bread
  expect_identical(plan$url, archive)
  expect_identical(plan$type, "url")

  record$RemotePkgRef <- NULL
  expect_identical(renv_graph_urls(list(bread = record))$bread$url, homepage)

  record$RemotePkgRef <- "bread=github::r-lib/bread"
  expect_identical(renv_graph_urls(list(bread = record))$bread$url, homepage)

  record$RemotePkgRef <- "??"
  expect_identical(renv_graph_urls(list(bread = record))$bread$url, homepage)

})

# https://github.com/rstudio/renv/issues/2264
test_that("renv_graph_description_repository respects install_pkg_type", {

  renv_tests_scope()

  # track the type argument passed to renv_available_packages_entry
  env <- new.env(parent = emptyenv())
  env$types <- character()

  renv_scope_trace(
    what   = renv:::renv_available_packages_entry,
    tracer = bquote({
      .env <- .(env)
      .env$types <- c(.env$types, type)
    })
  )

  record <- list(Package = "bread", Source = "Repository")

  # default: install_pkg_type is NULL, should fall back to "source"
  renv_graph_description_repository(record)
  expect_true("source" %in% env$types)

  # when install_pkg_type is set, it should be forwarded
  env$types <- character()
  renv_scope_binding(the, "install_pkg_type", "binary")
  catch(renv_graph_description_repository(record))
  expect_true("binary" %in% env$types)
  expect_false("source" %in% env$types)

})

# https://github.com/rstudio/renv/issues/2303
test_that("renv_graph_init normalizes PPM URLs when installing from source", {

  skip_on_cran()

  renv_tests_scope()

  # pretend to be Ubuntu so PPM transformation kicks in
  renv_scope_envvars(
    RENV_PPM_OS = "__linux__",
    RENV_PPM_PLATFORM = "jammy"
  )

  # use a binary PPM URL as the active repository
  binurl <- "https://packagemanager.posit.co/cran/__linux__/jammy/latest"
  renv_scope_options(repos = c(CRAN = binurl))

  # simulate install(..., type = "source")
  renv_scope_binding(the, "install_pkg_type", "source")

  # capture the repositories seen during description resolution
  env <- new.env(parent = emptyenv())
  env$repos <- character()

  renv_scope_trace(
    what   = renv:::renv_available_packages_entry,
    tracer = bquote({
      .env <- .(env)
      .env$repos <- c(.env$repos, repos %||% getOption("repos"))
    })
  )

  # resolution will fail (the URL isn't reachable in tests); we only care
  # about the repositories that were queried during graph resolution
  catch(renv_graph_init("bread", project = tempfile()))

  # the binary segment should have been stripped before resolution, so a
  # source package is resolved rather than a binary one
  expect_true(length(env$repos) > 0L)
  expect_false(any(grepl("__linux__", env$repos)))

})

# https://github.com/rstudio/renv/issues/2278
test_that("repository graph prefers crandb over latest-with-overridden-version", {

  renv_tests_scope()

  # stub crandb lookup so we don't touch the network, and so we can verify
  # which path was taken: the stub returns a marker Depends field that
  # differs from anything in the test repository
  crandb_called <- FALSE
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_graph_description_crandb",
    replacement = function(package, version) {
      crandb_called <<- TRUE
      list(Package = package, Version = version, Depends = "crandb-marker")
    }
  )

  # ask for bread at a version that isn't in the test repository (which has
  # 1.0.0); step 1 (version-filtered entry) and step 2 (latest matching) will
  # both fail, so resolution must fall through to crandb
  record <- list(Package = "bread", Version = "0.1.0", Source = "Repository")
  desc <- renv_graph_description_repository(record)

  expect_true(crandb_called)
  expect_equal(desc$Version, "0.1.0")
  expect_equal(desc$Depends, "crandb-marker")

})

test_that("repository graph describes a version that crandb names", {

  renv_tests_scope()
  renv_scope_options(renv.config.crandb.enabled = TRUE)

  # the repository versions of 'today' need a newer R, so crandb gets to name
  # an older one. it only names the version: what the package depends on has
  # to be looked up, or its dependencies are left out of the graph
  local_mocked_bindings(
    renv_available_packages_latest_crandb = function(package, ...) {
      list(
        Package    = package,
        Version    = "0.1.0",
        Source     = "Repository",
        Repository = "CRAN"
      )
    }
  )

  # crandb can't describe the version in this scope, so the archive does
  for (version in list(NULL, "0.1.0")) {
    record <- list(Package = "today", Version = version, Source = "Repository")
    desc <- renv_graph_description_repository(record)
    expect_equal(desc$Version, "0.1.0")
    expect_equal(desc$Depends, "R (>= 1.0.0)")
  }

  # and crandb does when it can
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_graph_description_crandb",
    replacement = function(package, version) {
      list(Package = package, Version = version, Depends = "crandb-marker")
    }
  )

  record <- list(Package = "today", Source = "Repository")
  desc <- renv_graph_description_repository(record)
  expect_equal(desc$Version, "0.1.0")
  expect_equal(desc$Depends, "crandb-marker")

  # the description keeps what the record that named the version says
  expect_equal(desc$Repository, "CRAN")

})

test_that("repository graph describes a version that P3M names", {

  renv_tests_scope()

  # P3M names a binary of a version and where to get it, and no more
  p3m <- renv_record_tag(
    record = list(
      Package    = "today",
      Version    = "0.1.0",
      Source     = "Repository",
      Repository = "P3M"
    ),
    type = "binary",
    url  = "https://packagemanager.posit.co/cran/2020-01-01/bin/macosx/contrib/4.0",
    name = "P3M"
  )

  local_mocked_bindings(
    renv_available_packages_latest = function(package, ...) p3m
  )

  record <- list(Package = "today", Source = "Repository")
  desc <- renv_graph_description_repository(record)
  expect_equal(desc$Version, "0.1.0")
  expect_equal(desc$Depends, "R (>= 1.0.0)")
  expect_equal(desc$Repository, "P3M")
  expect_true(renv_record_tagged(desc))

  # a version that nothing describes is still used as P3M named it
  p3m$Version <- "9.9.9"
  desc <- renv_graph_description_repository(record)
  expect_equal(desc$Version, "9.9.9")
  expect_null(desc$Depends)
  expect_true(renv_record_tagged(desc))

})

# https://github.com/rstudio/renv/issues/2450
test_that("repository graph doesn't consult crandb when it is disabled", {

  renv_tests_scope()
  renv_scope_options(renv.config.crandb.enabled = FALSE)

  crandb_called <- FALSE
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_graph_description_crandb",
    replacement = function(package, version) {
      crandb_called <<- TRUE
      list(Package = package, Version = version, Depends = "crandb-marker")
    }
  )

  # 'today' is 1.0.0 in the repository with 'Depends: R (>= 99.99.99)', while
  # the archived 0.1.0 has 'Depends: R (>= 1.0.0)'. with crandb out of the
  # picture, the dependencies of 0.1.0 must be read from the archive.
  record <- list(Package = "today", Version = "0.1.0", Source = "Repository")
  desc <- renv_graph_description_repository(record)

  expect_false(crandb_called)
  expect_equal(desc$Version, "0.1.0")
  expect_equal(desc$Depends, "R (>= 1.0.0)")

})

# https://github.com/rstudio/renv/issues/2287
test_that("crandb graph lookups reuse the version history", {

  package <- "renv.test.crandb.graph.history"
  urls <- character()
  versions <- list(
    "1.0.0" = list(
      Depends = list(R = ">= 4.0"),
      Imports = list(cli = "*"),
      LinkingTo = list(cpp11 = "*"),
      Suggests = list(testthat = ">= 3.0"),
      Enhances = list(covr = "*")
    ),
    "1.0.1" = list(Imports = list(rlang = ">= 1.0"))
  )
  fallback <- list(Imports = list(glue = "*"))

  local_mocked_bindings(download = function(url, destfile, ...) {
    urls <<- c(urls, url)
    endpoint <- sub(".*/", "", url)
    response <- if (endpoint == "all") list(versions = versions) else versions[[endpoint]] %||% fallback
    renv_json_write(response, file = destfile)
    invisible(destfile)
  })

  expect_identical(
    renv_graph_description_crandb(package, "1.0.0"),
    list(
      Package = package,
      Version = "1.0.0",
      Depends = "R (>= 4.0)",
      Imports = "cli",
      LinkingTo = "cpp11",
      Suggests = "testthat (>= 3.0)",
      Enhances = "covr"
    )
  )
  expect_identical(
    renv_graph_description_crandb(package, "1.0.1"),
    list(Package = package, Version = "1.0.1", Imports = "rlang (>= 1.0)")
  )
  expect_identical(renv_available_packages_crandb_query(package)$versions, versions)
  expect_identical(
    renv_graph_description_crandb(package, "0.9.0"),
    list(Package = package, Version = "0.9.0", Imports = "glue")
  )
  expect_identical(
    urls,
    sprintf("https://crandb.r-pkg.org/%s/%s", package, c("all", "0.9.0"))
  )

})

test_that("crandb graph falls back for unusable history responses", {

  package <- "renv.test.crandb.graph.unusable"
  urls <- character()
  local_mocked_bindings(download = function(url, destfile, ...) {
    urls <<- c(urls, url)
    response <- if (endsWith(url, "/all")) list(versions = "unusable") else list(Imports = list(glue = "*"))
    renv_json_write(response, file = destfile)
    invisible(destfile)
  })

  expect_identical(
    renv_graph_description_crandb(package, "1.0.0"),
    list(Package = package, Version = "1.0.0", Imports = "glue")
  )
  expect_identical(
    urls,
    sprintf("https://crandb.r-pkg.org/%s/%s", package, c("all", "1.0.0"))
  )

})

test_that("crandb graph lookups make one request when crandb is unreachable", {

  package <- "renv.test.crandb.graph.unreachable"
  urls <- character()
  local_mocked_bindings(download = function(url, destfile, ...) {
    urls <<- c(urls, url)
    stop("Could not resolve host: crandb.r-pkg.org")
  })

  expect_error(renv_graph_description_crandb(package, "1.0.0"))
  expect_identical(urls, sprintf("https://crandb.r-pkg.org/%s/all", package))

})

# https://github.com/rstudio/renv/issues/2315
test_that("repository graph reads archived DESCRIPTION when crandb fails", {

  renv_tests_scope()

  # force crandb to fail, so resolution must fall through to the archive
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_graph_description_crandb",
    replacement = function(package, version) {
      stop("crandb unreachable")
    }
  )

  # 'today' is 1.0.0 in the repository with 'Depends: R (>= 99.99.99)', while
  # the archived 0.1.0 has 'Depends: R (>= 1.0.0)'. requesting 0.1.0 must use
  # the archived version's dependencies, not those of the latest version.
  record <- list(Package = "today", Version = "0.1.0", Source = "Repository")
  desc <- renv_graph_description_repository(record)

  expect_equal(desc$Version, "0.1.0")
  expect_equal(desc$Depends, "R (>= 1.0.0)")

})

# https://github.com/rstudio/renv/issues/2457
test_that("repository graph reads the dependencies of a cached package from the cache", {

  skip_on_cran()
  renv_tests_scope("toast")

  cache <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cache)

  # 'toast' 0.1.0 is only in the repository's archive, so the repository's
  # PACKAGES doesn't have its dependencies
  init()
  install("toast@0.1.0")
  snapshot()
  remove(c("bread", "toast"))

  archived <- character()
  archive <- get("renv_graph_description_archive", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_description_archive",
    replacement = function(record) {
      archived <<- c(archived, record$Package)
      archive(record)
    }
  )

  # both packages are in the cache, so nothing needs to be downloaded
  restore()
  expect_identical(archived, character())
  expect_identical(renv_package_version("toast"), "0.1.0")
  expect_true(renv_package_installed("bread"))

  # the cached copy describes the package as its sources do
  record <- list(Package = "toast", Version = "0.1.0", Source = "Repository")
  desc <- renv_graph_description_repository(record, cache = TRUE)
  expect_identical(archived, character())
  expect_identical(desc$Depends, "bread")
  expect_identical(desc$Title, "renv test package")
  expect_identical(desc$Repository, "CRAN")
  expect_false("Built" %in% names(desc))

  # a repository named by the record isn't replaced by the cached copy's
  named <- c(record, list(Repository = "Custom"))
  desc <- renv_graph_description_repository(named, cache = TRUE)
  expect_identical(archived, character())
  expect_identical(desc$Repository, "Custom")

  # a package that can't be installed from the cache isn't read from there
  renv_scope_options(renv.config.cache.enabled = FALSE)
  desc <- renv_graph_description_repository(record, cache = TRUE)
  expect_identical(archived, "toast")
  expect_identical(desc$Depends, "bread")

})

# https://github.com/rstudio/renv/issues/2432
test_that("crandb dependencies renamed by make.unique() are rejected", {

  # crandb serves 'Imports: utils, strucchange, utils' like this
  value <- list(utils = "*", strucchange = "*", utils.1 = "*")
  expect_error(renv_graph_description_crandb_convert(value), "utils.1")

  # names which merely end in a number are left alone
  value <- list(ISO6976.2016 = "*", TH.data = ">= 1.0")
  converted <- renv_graph_description_crandb_convert(value)
  expect_equal(converted, "ISO6976.2016, TH.data (>= 1.0)")

})

# https://github.com/rstudio/renv/issues/2432
test_that("repository graph reads archived DESCRIPTION when crandb mangles dependencies", {

  renv_tests_scope()

  # a crandb record for a version listing 'toast' twice, as crandb serves it
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_graph_description_crandb",
    replacement = function(package, version) {
      depends <- list(R = ">= 1.0.0", toast = "*", toast.1 = "*")
      depends <- renv_graph_description_crandb_convert(depends)
      list(Package = package, Version = version, Depends = depends)
    }
  )

  record <- list(Package = "today", Version = "0.1.0", Source = "Repository")
  desc <- renv_graph_description_repository(record)

  expect_equal(desc$Version, "0.1.0")
  expect_equal(desc$Depends, "R (>= 1.0.0)")

})

test_that("repository graph enriches a versionless archive record", {

  renv_tests_scope()

  tarball <- file.path(
    renv_tests_repopath(),
    "src/contrib/Archive/today/today_0.1.0.tar.gz"
  )
  archive <- renv_tests_archive_repo(
    package = "today",
    version = "0.1.0",
    tarball = tarball
  )

  renv_scope_options(
    repos = c(ARCHIVED = archive$url),
    renv.config.crandb.enabled = FALSE,
    renv.install.allowArchivedPackages = TRUE
  )

  latest <- renv_available_packages_latest_archive(
    package = "today",
    type = "source",
    repos = c(ARCHIVED = archive$url)
  )
  local_mocked_bindings(
    renv_available_packages_entry = function(...) {
      stop("package is not live in the repository")
    },
    renv_available_packages_latest = function(...) latest
  )

  # the repository index contains no live candidate, so the latest-version
  # lookup supplies the archive record. graph resolution must read the archived
  # DESCRIPTION before returning it or the package's dependencies disappear.
  record <- list(Package = "today", Source = "Repository")
  desc <- renv_graph_description_repository(record)

  expect_equal(desc$Version, "0.1.0")
  expect_equal(desc$Depends, "R (>= 1.0.0)")
  expect_true(renv_record_archived(desc))

  # DESCRIPTION enrichment downloaded the tarball already; do not send it
  # through the parallel downloader a second time
  expect_null(renv_graph_url_repository_record(desc, latest))

})

test_that("archive enrichment stores the tarball where retrieval looks for it", {

  renv_tests_scope()

  tarball <- file.path(
    renv_tests_repopath(),
    "src/contrib/Archive/today/today_0.1.0.tar.gz"
  )
  archive <- renv_tests_archive_repo(
    package = "today",
    version = "0.1.0",
    tarball = tarball
  )
  renv_scope_options(repos = c(ARCHIVED = archive$url))

  latest <- renv_available_packages_latest_archive(
    package = "today",
    type = "source",
    repos = c(ARCHIVED = archive$url)
  )

  # r-universe records carry the commit they were built from, which names the
  # local copy. enrichment must save the tarball under that same name, or the
  # planner's existing-file check misses it and downloads it again
  sha <- strrep("a", 40L)
  record <- latest
  record$RemoteSha <- sha
  desc <- renv_graph_description_archive_enrich(record)

  name <- renv_retrieve_repos_archive_name(desc, type = "source")
  destfile <- renv_retrieve_path(desc, type = "source", name = name)
  expect_equal(basename(destfile), sprintf("today_%s.tar.gz", sha))
  expect_true(file.exists(destfile))
  expect_null(renv_graph_url_repository_record(desc, latest))

})

test_that("archive enrichment files a binary where retrieval looks for it", {

  renv_tests_scope()

  # P3M serves binaries for archived versions too, from the archive's URLs
  # and under the names of the sources (#2427)
  pkgdir <- renv_scope_tempfile("renv-archived-pkg-")
  ensure_directory(file.path(pkgdir, "archivedpkg", "Meta"))
  file.create(file.path(pkgdir, "archivedpkg", "Meta", "package.rds"))
  writeLines(
    c("Package: archivedpkg", "Version: 0.1.0"),
    file.path(pkgdir, "archivedpkg", "DESCRIPTION")
  )

  tarball <- file.path(pkgdir, "archivedpkg_0.1.0.tar.gz")
  local({
    renv_scope_wd(pkgdir)
    tar(tarfile = tarball, files = "archivedpkg", compression = "gzip")
  })

  archive <- renv_tests_archive_repo(
    package = "archivedpkg",
    version = "0.1.0",
    tarball = tarball
  )
  renv_scope_options(repos = c(ARCHIVED = archive$url))

  latest <- renv_available_packages_latest_archive(
    package = "archivedpkg",
    type = "source",
    repos = c(ARCHIVED = archive$url)
  )

  desc <- renv_graph_description_archive_enrich(latest)
  expect_equal(desc$Version, "0.1.0")

  name <- renv_retrieve_repos_archive_name(desc, type = "source")
  source <- renv_retrieve_path(desc, type = "source", name = name)
  binary <- renv_retrieve_path(desc, type = "binary", name = name)
  expect_true(file.exists(binary))
  expect_false(file.exists(source))

  # the planner finds the archive there, as does a second enrichment, rather
  # than downloading it again to the path for a source package
  expect_null(renv_graph_url_repository_record(desc, latest))
  renv_graph_description_archive_enrich(latest)
  expect_false(file.exists(source))

})

test_that("archive enrichment rejects an unreadable DESCRIPTION", {

  renv_tests_scope()
  archive <- renv_tests_archive_repo(package = "gravy", version = "0.5.0")
  renv_scope_options(repos = c(ARCHIVED = archive$url))

  record <- renv_available_packages_latest_archive(
    package = "gravy",
    type = "source",
    repos = c(ARCHIVED = archive$url)
  )

  # Returning this minimal record would silently omit the package's strong
  # dependencies. Fail during graph construction when the advertised tarball
  # cannot supply an authoritative DESCRIPTION.
  expect_error(
    renv_graph_description_archive_enrich(record),
    "could not read archived DESCRIPTION"
  )

})

test_that("a URL record is only described by an archive of the same version", {

  renv_tests_scope()

  record <- list(
    Package = "toast",
    Version = "1.0.0",
    Source  = "URL",
    Path    = file.path(renv_tests_repopath(), "src/contrib/toast_1.0.0.tar.gz")
  )

  desc <- renv_graph_description_url(record)
  expect_equal(desc$Depends, "bread")

  # archives are stored by URL, so the path can now hold another version
  record$Version <- "0.9.0"
  desc <- renv_graph_description_url(record)
  expect_equal(desc, record)

})

# https://github.com/rstudio/renv/issues/2249
test_that("gitlab DESCRIPTION path handles empty RemoteSubdir", {

  # when subdir is empty or NULL, the encoded path should be just "DESCRIPTION"
  # (not "%2FDESCRIPTION" which results from pasting "" with "DESCRIPTION")
  for (subdir in list(NULL, "")) {
    parts <- c(if (nzchar(subdir %||% "")) subdir, "DESCRIPTION")
    descpath <- URLencode(paste(parts, collapse = "/"), reserved = TRUE)
    expect_equal(descpath, "DESCRIPTION")
  }

  # when subdir is non-empty, it should appear in the path
  parts <- c(if (nzchar("src" %||% "")) "src", "DESCRIPTION")
  descpath <- URLencode(paste(parts, collapse = "/"), reserved = TRUE)
  expect_equal(descpath, "src%2FDESCRIPTION")

})

# r-universe stamps packages with the git commit they were built from, and
# its repositories only serve the latest version of a package. so once the
# recorded version has been superseded, the DESCRIPTION for that version has
# to come from the recorded commit -- not from the latest version with the
# version number overridden, which can drop dependencies or add stricter
# version constraints that then force upgrades of other locked packages
# https://github.com/rstudio/renv/issues/2370
test_that("repository graph reads DESCRIPTION from GitHub for r-universe records", {

  # the repository named in the record is asked for its package index
  skip_on_cran()

  renv_tests_scope()

  args <- NULL
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_remotes_resolve_github_description",
    replacement = function(url, host, user, repo, subdir, sha) {
      args <<- list(host = host, user = user, repo = repo, subdir = subdir, sha = sha)
      list(Package = "bread", Version = "0.5.0", Depends = "github-marker")
    }
  )

  # the GitHub lookup suffices, so git shouldn't be used at all
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_remotes_resolve_git_description",
    replacement = function(record) {
      stop("git should not be used")
    }
  )

  # 'bread' 0.5.0 is not available from the test repository, nor its archive
  record <- list(
    Package    = "bread",
    Version    = "0.5.0",
    Source     = "Repository",
    Repository = "https://bioc.r-universe.dev",
    RemoteUrl  = "https://github.com/bioc/bread.git",
    RemoteSha  = "0123456789abcdef0123456789abcdef01234567"
  )

  expect_no_warning(desc <- renv_graph_description_repository(record))
  expect_equal(desc$Version, "0.5.0")
  expect_equal(desc$Depends, "github-marker")

  expect_equal(args$host, "api.github.com")
  expect_equal(args$user, "bioc")
  expect_equal(args$repo, "bread")
  expect_equal(args$sha, record$RemoteSha)

})

test_that("repository graph falls back to git when the GitHub lookup fails", {

  renv_tests_scope()

  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_remotes_resolve_github_description",
    replacement = function(url, host, user, repo, subdir, sha) {
      stop("GitHub unreachable")
    }
  )

  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_remotes_resolve_git_description",
    replacement = function(record) {
      list(Package = "bread", Version = "0.5.0", Depends = "git-marker")
    }
  )

  record <- list(
    Package   = "bread",
    Version   = "0.5.0",
    Source    = "Repository",
    RemoteUrl = "https://github.com/bioc/bread",
    RemoteSha = "0123456789abcdef0123456789abcdef01234567"
  )

  expect_no_warning(desc <- renv_graph_description_repository(record))
  expect_equal(desc$Version, "0.5.0")
  expect_equal(desc$Depends, "git-marker")

})

test_that("repository graph rejects a commit providing a different version", {

  renv_tests_scope()

  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_remotes_resolve_git_description",
    replacement = function(record) {
      list(Package = "bread", Version = "0.6.0", Depends = "git-marker")
    }
  )

  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_graph_description_crandb",
    replacement = function(package, version) {
      stop("crandb unreachable")
    }
  )

  # a non-GitHub remote, so only git is consulted
  record <- list(
    Package   = "bread",
    Version   = "0.5.0",
    Source    = "Repository",
    RemoteUrl = "https://git.example.com/bioc/bread",
    RemoteSha = "0123456789abcdef0123456789abcdef01234567"
  )

  # the commit's DESCRIPTION must not be used; with nothing else providing
  # the requested version, resolution ends at the (warning) last resort
  expect_warning(
    desc <- renv_graph_description_repository(record),
    "using dependencies from the latest version"
  )

  expect_equal(desc$Version, "0.5.0")
  expect_false(identical(desc$Depends, "git-marker"))

})

test_that("repository graph reads DESCRIPTION from a git commit for r-universe records", {

  skip_on_cran()
  skip_if(!nzchar(Sys.which("git")), "git is not installed")

  renv_tests_scope()

  # a git repository holding 'bread' 0.5.0 and then 1.0.0; the test package
  # repository provides only 1.0.0 (and archives 0.1.0), so 0.5.0 can only be
  # resolved from the recorded commit
  repo <- renv_tests_git_init()

  # GitHub allows any commit to be fetched directly; a local repository
  # needs to be told to allow it
  local({
    renv_scope_wd(repo)
    renv_system_exec("git", c("config", "uploadpack.allowAnySHA1InWant", "true"), action = "git config")
  })

  shas <- c(
    renv_tests_git_commit(repo, "0.5.0", depends = "egg"),
    renv_tests_git_commit(repo, "1.0.0", depends = "toast")
  )

  # nothing but the commit should be able to provide this version
  renv_scope_binding(
    envir = asNamespace("renv"),
    symbol = "renv_graph_description_crandb",
    replacement = function(package, version) {
      stop("crandb unreachable")
    }
  )

  record <- list(
    Package    = "bread",
    Version    = "0.5.0",
    Source     = "Repository",
    Repository = "https://bioc.r-universe.dev",
    RemoteUrl  = renv_path_normalize(repo),
    RemoteSha  = shas[[1L]]
  )

  expect_no_warning(desc <- renv_graph_description_repository(record))
  expect_equal(desc$Version, "0.5.0")
  expect_equal(desc$Depends, "egg")

})

# https://github.com/rstudio/renv/issues/2437
test_that("renv_graph_install applies the install timeout per package", {

  skip_on_cran()
  skip_on_os("windows")
  skip_if(getRversion() < "4.0")
  renv_tests_scope()

  # the limit covers starting the install worker as well as the build, so it
  # must leave 'oatmeal' room to build on a slow CI runner; it must also stay
  # well below the time 'bread' stalls for, below
  renv_scope_options(
    renv.verbose                = TRUE,
    renv.config.install.jobs    = 2L,
    renv.config.install.timeout = 10
  )

  # use an empty cache, so that every package needs to be built
  cache <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cache)

  # make 'bread' stall before its build starts; 'oatmeal' builds as usual
  prepare <- get("renv_graph_install_unpack_and_prepare", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_install_unpack_and_prepare",
    replacement = function(record, ...) {
      prepared <- prepare(record, ...)
      if (identical(record$Package, "bread"))
        prepared$command <- paste("sleep 30 &&", prepared$command)
      prepared
    }
  )

  # install non-transactionally, so that a failure does not roll back the
  # packages that did install
  init()
  output <- capture.output(
    status <- tryCatch(
      install(c("bread", "oatmeal"), transactional = FALSE),
      error = identity
    )
  )

  # only the slow package failed, and the reason names the setting to adjust
  expect_s3_class(status, "error")
  expect_match(conditionMessage(status), "package installation failed")
  expect_match(conditionMessage(status), "bread")
  expect_no_match(conditionMessage(status), "oatmeal")
  expect_match(
    paste(output, collapse = "\n"),
    "installation timed out after .* 'install.timeout'"
  )

  # the rest of the install carried on
  library <- renv_paths_library()
  expect_false(file.exists(file.path(library, "bread")))
  expect_true(file.exists(file.path(library, "oatmeal")))

})

# https://github.com/rstudio/renv/issues/2581
test_that("renv_graph_install ends a build that has timed out", {

  skip_on_cran()
  skip_on_os("windows")
  skip_if(getRversion() < "4.0")
  renv_tests_scope()

  # the limit covers starting the install worker as well as the build, so it
  # must leave the worker room to start on a slow CI runner; it must also
  # stay well below the time the newer 'bread' stalls for, below
  renv_scope_options(
    renv.config.install.staged  = FALSE,
    renv.config.install.timeout = 10
  )

  # use an empty cache, so that every package needs to be built
  cache <- renv_scope_tempfile("renv-cache-")
  renv_scope_envvars(RENV_PATHS_CACHE = cache)

  # make the newer 'bread' stall before its build starts, leaving the id of
  # the process that would go on to run the build
  pidfile <- renv_scope_tempfile("renv-pid-")
  prepare <- get("renv_graph_install_unpack_and_prepare", envir = asNamespace("renv"))
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_graph_install_unpack_and_prepare",
    replacement = function(record, ...) {
      prepared <- prepare(record, ...)
      if (identical(record$Version, "1.0.0")) {
        stall <- sprintf("echo $$ > %s && sleep 30 &&", renv_shell_path(pidfile))
        prepared$command <- paste(stall, prepared$command)
      }
      prepared
    }
  )

  init()
  install("bread@0.1.0")

  renv_scope_options(renv.verbose = TRUE)
  output <- capture.output(
    status <- tryCatch(install("bread"), error = identity)
  )

  expect_s3_class(status, "error")
  expect_match(
    paste(output, collapse = "\n"),
    "installation timed out after .* 'install.timeout'"
  )

  # nothing is left to change the library once install() has returned
  expect_true(file.exists(pidfile))
  pid <- as.integer(readLines(pidfile))
  expect_false(renv_process_exists(pid))

  # the previous version is back in place
  expect_equal(renv_package_version("bread"), "0.1.0")

})
