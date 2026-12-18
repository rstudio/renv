test_that("restore() rejects incompatible lockfile versions before installing cached packages (#2660)", {

  skip_on_cran()
  skip_if_not_installed("pak")

  cache <- renv_scope_tempfile("renv-tempcache-")
  ensure_directory(cache)
  renv_scope_envvars(RENV_PATHS_CACHE = cache)
  renv_scope_options(renv.config.cache.symlinks = FALSE)

  renv_tests_scope("kevin")
  quietly(init())
  library <- renv_paths_library()
  path <- file.path(getwd(), "renv.lock")
  valid <- renv_lockfile_read(path)
  expect_equal(valid$Packages$phone$Version, "1.0.0")

  quietly(install("jamie", prompt = FALSE))
  jamie <- renv_snapshot_description(file.path(library, "jamie"))
  unlink(list.files(library, full.names = TRUE), recursive = TRUE)
  quietly(install(c("phone@0.1.0", "bread"), prompt = FALSE))
  invalid <- valid
  invalid$Packages$phone <- renv_snapshot_description(file.path(library, "phone"))
  expect_equal(invalid$Packages$phone$Version, "0.1.0")
  expect_true(length(renv_cache_list(packages = "phone")) >= 2L)
  unlink(file.path(library, "phone"), recursive = TRUE)
  quietly(renv_lockfile_write(invalid, file = path))

  renv_scope_options(renv.config.pak.enabled = TRUE)
  local_mocked_bindings(
    .package = "pak",
    pkg_install = function(pkg, ...) stop("pak called for ", paste(pkg, collapse = ", "))
  )

  # validate the cache plan before removing an unrelated package
  expect_setequal(list.files(library), "bread")
  expect_error(
    quietly(restore(clean = TRUE, transactional = TRUE, prompt = FALSE)),
    "kevin.*phone.*1[.]0[.]0.*0[.]1[.]0"
  )
  expect_setequal(list.files(library), "bread")
  unlink(file.path(library, "bread"), recursive = TRUE)

  expect_error(quietly(restore(prompt = FALSE)), "kevin.*phone.*1[.]0[.]0.*0[.]1[.]0")
  expect_length(list.files(library), 0L)
  expect_error(
    quietly(restore(packages = "kevin", prompt = FALSE)),
    "kevin.*phone.*1[.]0[.]0.*0[.]1[.]0"
  )
  expect_length(list.files(library), 0L)

  # jamie's lower requirement is met, but kevin's is not
  shared <- invalid
  shared$Packages$jamie <- jamie
  expect_error(
    quietly(restore(lockfile = shared, packages = "jamie", prompt = FALSE)),
    "kevin.*phone.*1[.]0[.]0.*0[.]1[.]0"
  )
  expect_length(list.files(library), 0L)

  # a cache miss delegates phone to pak, but its version is still known
  expect_error(
    quietly(restore(rebuild = "phone", prompt = FALSE)),
    "kevin.*phone.*1[.]0[.]0.*0[.]1[.]0"
  )
  expect_length(list.files(library), 0L)

  # a pinned pak is initialized only after validation succeeds
  local({
    initialized <- NULL
    local_mocked_bindings(renv_pak_init_record = function(record, ...) {
      initialized <<- record$Version
    })
    pinned <- invalid
    pinned$Packages$pak <- list(Package = "pak", Version = "0.10.0", Source = "Repository")
    expect_error(
      quietly(restore(lockfile = pinned, prompt = FALSE)),
      "kevin.*phone.*1[.]0[.]0.*0[.]1[.]0"
    )
    expect_null(initialized)
    pinned$Packages$phone <- valid$Packages$phone
    quietly(restore(lockfile = pinned, prompt = FALSE))
    expect_equal(initialized, "0.10.0")
  })

  quietly(renv_lockfile_write(valid, file = path))
  quietly(restore(prompt = FALSE))
  expect_setequal(list.files(library), c("kevin", "phone"))
  expect_equal(renv_package_version("phone"), "1.0.0")

  # phone is already compatible and was not requested
  expect_no_error(quietly(restore(lockfile = invalid, packages = "kevin", prompt = FALSE)))
  expect_equal(renv_package_version("phone"), "1.0.0")

  # the dependent is current, so there are no pending cache installs
  expect_error(
    quietly(restore(lockfile = invalid, rebuild = "phone", prompt = FALSE)),
    "kevin.*phone.*1[.]0[.]0.*0[.]1[.]0"
  )
  expect_equal(renv_package_version("phone"), "1.0.0")

  # cleanup keeps the pak that initialization installed (#2693)
  local({
    local_mocked_bindings(renv_pak_init = function(...) {
      path <- file.path(library, "pak")
      ensure_directory(path)
      writeLines(c("Package: pak", "Version: 99.99.99", "Repository: CRAN"),
                 file.path(path, "DESCRIPTION"))
    })
    for (i in 1:2) {
      quietly(restore(clean = TRUE, prompt = FALSE))
      expect_setequal(list.files(library), c("kevin", "phone", "pak"))
    }
  })

  # a dependency about to be removed cannot satisfy a cached package
  missing <- valid
  missing$Packages$phone <- NULL
  local({
    local_mocked_bindings(renv_restore_remove = function(...) TRUE)
    # cleanup could not remove phone, so the installed version is usable
    expect_no_error(quietly(restore(lockfile = missing, clean = TRUE, prompt = FALSE)))
    expect_equal(renv_package_version("phone"), "1.0.0")
  })
  expect_error(
    quietly(restore(lockfile = missing, clean = TRUE, prompt = FALSE)),
    "pak called for kevin"
  )

  # a remote without a recorded version needs to be resolved by pak
  unlink(list.files(library, full.names = TRUE), recursive = TRUE)
  remote <- valid
  remote$Packages$phone <- list(
    Package = "phone",
    Source = "GitHub",
    RemoteType = "github",
    RemoteUsername = "test",
    RemoteRepo = "phone",
    RemoteRef = "main"
  )
  expect_error(
    quietly(restore(lockfile = remote, prompt = FALSE)),
    "pak called for test/phone@main"
  )

  # A branch name can look like a short commit ID. These requests, paths
  # and URLs must keep their cached dependent and let pak resolve only phone.
  remote$Packages$phone$Version <- "0.1.0"
  for (ref in c("main", "20240101")) {
    remote$Packages$phone$RemoteRef <- ref
    expect_error(
      quietly(restore(lockfile = remote, rebuild = "phone", prompt = FALSE)),
      paste0("pak called for test/phone@", ref, "$")
    )
  }
  for (source in c("local", "url")) {
    location <- remote
    location$Packages$phone <- list(
      Package = "phone",
      Source = source,
      Version = "0.1.0",
      RemoteUrl = if (source == "local") "./phone" else "https://example.org/phone.tar.gz"
    )
    expect_error(
      quietly(restore(lockfile = location, rebuild = "phone", prompt = FALSE)),
      paste0("pak called for phone=", source, "::")
    )
  }

  # Keep the cached chain jamie -> kevin -> phone. The Git subdirectory
  # from which kevin was built cannot be expressed in a pak request.
  local({
    chain <- remote
    chain$Packages$jamie <- jamie
    chain$Packages$kevin <- list(
      Package = "kevin",
      Version = valid$Packages$kevin$Version,
      Source = "Git",
      RemoteType = "git",
      RemoteUrl = "https://example.org/packages.git",
      RemoteSubdir = "kevin",
      RemoteRef = "main"
    )
    find <- renv_graph_install_cache_find
    local_mocked_bindings(renv_graph_install_cache_find = function(record, project) {
      if (record$Package == "kevin")
        record <- valid$Packages$kevin
      find(record, project)
    })
    expect_error(
      quietly(restore(lockfile = chain, rebuild = "phone", prompt = FALSE)),
      "pak called for test/phone@20240101$"
    )
  })

  # a recorded commit still fixes the version
  unlink(list.files(library, full.names = TRUE), recursive = TRUE)
  remote$Packages$phone$RemoteSha <- strrep("a", 40L)
  expect_error(
    quietly(restore(lockfile = remote, rebuild = "phone", prompt = FALSE)),
    "kevin.*phone.*1[.]0[.]0.*0[.]1[.]0"
  )
  expect_length(list.files(library), 0L)

})
