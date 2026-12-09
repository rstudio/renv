
renv_test_scope_python <- function(scope = parent.frame()) {
  renv_scope_envvars(
    PATH = Sys.getenv("PATH"),
    RENV_PYTHON = NULL,
    RETICULATE_PYTHON = NULL,
    RETICULATE_PYTHON_ENV = NULL,
    scope = scope
  )
}

test_that("we can activate Python with a project", {

  skip_on_os("windows")
  skip_on_cran()
  skip_if_no_python()
  renv_test_scope_python()

  renv_tests_scope("breakfast")
  use_python(python = sys_python(), type = "system")

  lockfile <- renv_lockfile_read("renv.lock")
  expect_true(!is.null(lockfile$Python))

})

test_that("we can activate Python with a virtualenv in a project", {

  skip_slow()
  skip_on_os("windows")
  skip_if_no_virtualenv()
  renv_test_scope_python()

  renv_tests_scope("breakfast")
  use_python(python = sys_python(), type = "virtualenv")

  lockfile <- renv_lockfile_read("renv.lock")
  expect_equal(lockfile$Python$Type, "virtualenv")

})

test_that("renv uses local virtual environment for names beginning with '.'", {

  skip_on_os("windows")
  skip_on_cran()
  skip_if_no_virtualenv()
  renv_test_scope_python()

  renv_tests_scope("breakfast")
  use_python(python = sys_python(), name = ".venv")

  expect_true(renv_file_exists(".venv"))

  lockfile <- renv_lockfile_read("renv.lock")
  expect_equal(lockfile$Python$Type, "virtualenv")
  expect_equal(lockfile$Python$Name, ".venv")

})

test_that("renv can bind to virtualenvs in WORKON_HOME", {

  skip_on_os("windows")
  skip_on_cran()
  skip_if_no_virtualenv()
  renv_test_scope_python()

  # work with temporary virtualenv home
  renv_scope_envvars(WORKON_HOME = tempdir())
  home <- renv_python_virtualenv_home()
  expect_true(renv_path_same(home, tempdir()))

  # construct environment name, path
  name <- "renv-test-environment"
  path <- file.path(home, name)

  # clean up when we're done
  defer(unlink(path, recursive = TRUE))

  # create a test project
  renv_tests_scope("breakfast")
  use_python(python = sys_python(), name = "renv-test-environment")

  expect_true(renv_file_exists(path))

  lockfile <- renv_lockfile_read("renv.lock")
  expect_equal(lockfile$Python$Type, "virtualenv")
  expect_equal(lockfile$Python$Name, "renv-test-environment")

})

# https://github.com/rstudio/renv/issues/2137
test_that("virtualenvs in WORKON_HOME are recorded by name, however it is spelled", {

  skip_on_os("windows")

  project <- renv_scope_tempfile("renv-project-")
  dir.create(project)

  root <- renv_scope_tempfile("renv-virtualenvs-")
  dir.create(file.path(root, "home", ".virtualenvs", "foo"), recursive = TRUE)
  dir.create(file.path(root, "work", "foo"), recursive = TRUE)

  # the default location is the unexpanded '~/.virtualenvs'
  local({
    renv_scope_envvars(HOME = file.path(root, "home"), WORKON_HOME = NULL)
    path <- renv_path_normalize(file.path(root, "home", ".virtualenvs", "foo"))
    expect_equal(renv_python_envname(project, path, "virtualenv"), "foo")
  })

  # a trailing slash does not make a different location
  local({
    renv_scope_envvars(WORKON_HOME = paste0(file.path(root, "work"), "/"))
    path <- renv_path_normalize(file.path(root, "work", "foo"))
    expect_equal(renv_python_envname(project, path, "virtualenv"), "foo")
  })

  # environments elsewhere are still recorded by path
  local({
    renv_scope_envvars(WORKON_HOME = file.path(root, "work"))
    path <- renv_path_normalize(file.path(root, "home", ".virtualenvs", "foo"))
    expect_equal(renv_python_envname(project, path, "virtualenv"), path)
  })

})

# https://github.com/rstudio/renv/issues/1933
test_that("the requirements file can be placed with RENV_PATHS_PIP_REQUIREMENTS", {

  project <- renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_PIP_REQUIREMENTS = "env/requirements.txt")
  writeLines("other==1.0", con = "requirements.txt")

  # snapshot writes the requested file, creating its directory
  renv_scope_options(renv.hooks.pip_freeze = function(python) "example==2.0")
  renv_python_virtualenv_snapshot(project, prompt = FALSE, python = "python")
  expect_equal(readLines("env/requirements.txt"), "example==2.0")
  expect_equal(readLines("requirements.txt"), "other==1.0")

  # restore reads it back
  restored <- NULL
  renv_scope_options(
    renv.hooks.pip_freeze = function(python) character(),
    renv.hooks.pip_install_requirements = function(requirements, python) {
      restored <<- requirements
    }
  )

  renv_python_virtualenv_restore(project, prompt = FALSE, python = "python")
  expect_equal(restored, "example==2.0")

})

test_that("use_python(FALSE) reports a requirements file placed elsewhere", {

  project <- renv_tests_scope()
  renv_scope_envvars(RENV_PATHS_PIP_REQUIREMENTS = "env/requirements.txt")

  lockfile <- renv_lockfile_init(project)
  lockfile$Python <- list(Version = "3.12", Type = "virtualenv")
  renv_lockfile_write(lockfile, file = "renv.lock")

  dir.create("env")
  writeLines("example==2.0", con = "env/requirements.txt")

  messages <- character()
  emitter <- function(text) messages <<- c(messages, text)
  renv_scope_options(renv.pretty.print.emitter = emitter)

  renv_python_deactivate(project)
  expect_match(messages, "env/requirements.txt", fixed = TRUE, all = FALSE)

})

test_that("installed Python packages are snapshotted / restored [virtualenv]", {

  skip_slow()
  skip_on_os("windows")
  skip_if_no_virtualenv()
  renv_test_scope_python()

  renv_tests_scope("breakfast")

  python <- sys_python()
  # initialize python
  python <- use_python(
    python,
    name = renv_scope_tempfile("python-virtualenv-"),
    type = "virtualenv"
  )

  # install python-dotenv
  expect_false(renv_python_module_available(python, "dotenv"))
  pip_install("python-dotenv", python = python)
  expect_true(renv_python_module_available(python, "dotenv"))

  # snapshot changes
  snapshot()

  # check requirements.txt for install
  expect_true(file.exists("requirements.txt"))
  reqs <- renv_properties_read("requirements.txt", delimiter = "==")
  expect_true("python-dotenv" %in% names(reqs))

  # uninstall python-dotenv
  expect_true(renv_python_module_available(python, "dotenv"))
  pip_uninstall("python-dotenv", python = python)
  expect_false(renv_python_module_available(python, "dotenv"))

  # try to restore
  restore()

  # check that we can load python-dotenv now
  expect_true(renv_python_module_available(python, "dotenv"))

})


test_that("installed Python packages are snapshotted / restored [conda]", {

  skip_if_local()
  skip_on_os("windows")
  skip_on_cran()
  skip_if_no_miniconda("3.6")
  renv_test_scope_python()

  renv_tests_scope("breakfast")

  # initialize python
  quietly(use_python(type = "conda"))
  python <- Sys.getenv("RETICULATE_PYTHON")

  # install numpy
  cmd <- paste(shQuote(python), "-m pip install --quiet numpy")
  system(cmd, ignore.stdout = TRUE, ignore.stderr = TRUE)

  # snapshot changes
  snapshot()

  # check requirements.txt for install
  expect_true(file.exists("environment.yml"))

  # uninstall numpy
  cmd <- paste(shQuote(python), "-m pip uninstall --quiet --yes numpy")
  system(cmd, ignore.stdout = TRUE, ignore.stderr = TRUE)

  # can no longer load numpy
  cmd <- paste(shQuote(python), "-c 'import numpy'")
  status <- system(cmd, ignore.stdout = TRUE, ignore.stderr = TRUE)
  expect_false(status == 0L)

  # try to restore
  restore()

  # check that we can load numpy now
  cmd <- paste(shQuote(python), "-c 'import numpy'")
  status <- system(cmd, ignore.stdout = TRUE, ignore.stderr = TRUE)
  expect_true(status == 0L)

})

test_that("python environment name is preserved after snapshot", {

  skip_if_local()
  skip_on_os("windows")
  skip_on_cran()
  skip_if_no_miniconda("3.6")
  renv_test_scope_python()

  # create and use local python environment
  renv_tests_scope()
  init()

  system2(python, c("-m", "venv", "virtualenv"))
  use_python(name = "./virtualenv")

  # check that the lockfile has been updated
  lockfile <- renv_lockfile_read("renv.lock")
  expect_equal(lockfile$Python$Name, "./virtualenv")

  # try to snapshot
  snapshot()

  # check that the virtual environment name was preserved
  lockfile <- renv_lockfile_read("renv.lock")
  expect_equal(lockfile$Python$Name, "./virtualenv")

})

test_that("renv_python_discover() respects PATH ordering", {

  skip_on_cran()
  skip_on_windows()
  renv_tests_scope()
  renv_test_scope_python()

  # create a bunch of python directories
  wd <- renv_path_normalize(getwd())
  pythons <- file.path(wd, c("1", "2", "3"), "python")
  for (python in pythons) {
    ensure_parent_directory(python)
    file.create(python)
    Sys.chmod(python, "0755")
  }

  # update the path
  path <- paste(dirname(pythons), collapse = .Platform$path.sep)
  discovered <- local({
    renv_scope_envvars(PATH = path)
    renv_python_discover()
  })

  # check that we looked at them in the right order
  expect_equal(tail(discovered, n = 3L), pythons)

})

test_that("renv uses symlinks for system python", {

  skip_on_cran()
  skip_on_windows()
  renv_tests_scope()
  renv_test_scope_python()
  skip_if(!file.exists("/usr/bin/python3"))

  use_python("/usr/bin/python3", type = "system")
  expect_false(Sys.which("python3") == "/usr/bin/python3")

})
