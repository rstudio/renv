
test_that("can select fields", {

  renv_tests_scope()
  expect_equal(renv_dependencies_impl(field = "Package"), character())

  writeLines("library(utils)", "deps.R")
  expect_equal(renv_dependencies_impl(field = "Package"), "utils")

})

test_that(".Rproj files requesting devtools is handled", {
  renv_tests_scope()
  writeLines("PackageUseDevtools: Yes", "project.Rproj")
  deps <- dependencies(dev = TRUE)
  packages <- deps$Package
  expect_setequal(packages, c("devtools", "roxygen2"))
})

test_that("usages of library, etc. are properly handled", {

  path <- renv_tests_path("resources/code.R")
  deps <- dependencies(path)
  pkgs <- deps$Package

  expect_equal(pkgs, tolower(pkgs))

  l <- pkgs[nchar(pkgs) == 1]
  expect_equal(sort(l), letters[seq_along(l)])

})

test_that("parse errors are okay in .Rmd documents", {
  deps <- dependencies("resources/chunk-errors.Rmd")
  pkgs <- deps$Package
  expect_setequal(pkgs, c("rmarkdown", "dplyr"))
})

test_that("inline chunks are parsed for dependencies", {
  deps <- dependencies("resources/inline-chunks.Rmd")
  pkgs <- deps$Package
  expect_setequal(pkgs, c("rmarkdown", "inline", "multiple", "separate"))
})

# https://github.com/rstudio/renv/issues/1856
test_that("a fenced code block is not mistaken for inline code", {

  lines <- c(
    "---",
    "title: test",
    "format: html",
    "---",
    "",
    "Shortcodes can be shown in a code block:",
    "",
    "```r ",
    "{{{< include _demo.R >}}}",
    "```",
    "",
    "Real inline code is still found: `r digest::digest(1)`."
  )

  path <- renv_scope_tempfile("renv-", fileext = ".qmd")
  writeLines(lines, path)

  deps <- dependencies(path, errors = "fatal")
  expect_true("digest" %in% deps$Package)

})

# https://github.com/rstudio/renv/issues/2468
test_that("inline code is not looked for within chunks", {

  document <- heredoc('
    An unfinished `r opener does not reach past the next chunk.

    ```{r, eval = FALSE}
    writeLines("Inline code looks like `r digest::digest(1)`.")
    ```

    ```{r}
    writeLines("Inline code looks like `r not valid`.")
    ```

    Real inline code is still found: `r glue::glue(\'\')`.
  ')

  path <- renv_scope_tempfile("renv-", fileext = ".Rmd")
  writeLines(document, path)

  deps <- dependencies(path, errors = "fatal")
  expect_setequal(deps$Package, c("glue", "rmarkdown"))
  expect_named(deps, c("Source", "Package", "Require", "Version", "Dev"))

})

# https://github.com/rstudio/renv/issues/2468
test_that("inline code in Sweave documents is written with \\Sexpr{}", {

  document <- heredoc('
    \\documentclass{article}
    \\begin{document}
    The digest is \\Sexpr{digest::digest(1)}; not `r glue::glue(\'\')`.
    % a comment: \\Sexpr{not valid}
    \\end{document}
  ')

  path <- renv_scope_tempfile("renv-", fileext = ".Rnw")
  writeLines(document, path)

  deps <- dependencies(path, errors = "fatal")
  expect_equal(deps$Package, "digest")

})

# https://github.com/rstudio/renv/issues/2468
test_that("inline code that fails to parse does not hide other inline code", {

  renv_scope_caution(FALSE)

  document <- heredoc('
    The digest is `r digest::digest(1)`.

    This one is broken: `r not valid`.

    And `r glue::glue(\'\')` comes after it.
  ')

  path <- renv_scope_tempfile("renv-", fileext = ".Rmd")
  writeLines(document, path)

  problems <- NULL
  deps <- withCallingHandlers(
    dependencies(path, errors = "reported"),
    renv.dependencies.problems = function(cnd) problems <<- cnd$data
  )

  expect_length(problems, 1L)
  expect_setequal(deps$Package, c("digest", "glue", "rmarkdown"))

})

test_that("usages of S4 tools are discovered", {
  file <- renv_test_code({setClass("ClassSet")})
  deps <- dependencies(file)
  expect_true(deps$Package == "methods")
})

test_that("the package name is validated when inferring dependencies", {
  file <- renv_test_code({SomePackage::setClass("ClassSet")})
  deps <- dependencies(file)
  expect_true("SomePackage" %in% deps$Package)
  expect_false("methods" %in% deps$Package)
})

test_that("empty chunks don't cause issues during dependency resolution", {
  deps <- dependencies("resources/empty-chunk.Rmd")
  pkgs <- deps$Package
  expect_setequal(pkgs, c("rmarkdown"))
})

test_that("pacman::p_load() usages are understood", {
  deps <- dependencies("resources/pacman.R")
  packages <- setdiff(deps$Package, "pacman")
  expect_setequal(packages, letters[1:length(packages)])
})

test_that("import:: usages are understood", {
  deps <- dependencies("resources/import.R")
  packages <- setdiff(deps$Package, "import")
  expect_setequal(packages, letters[1:length(packages)])
})

test_that("box::use() usages are handled", {
  deps <- dependencies(test_path("resources/box.R"))
  actual <- deps$Package
  expected <- c("A", "B", "C", "D", "box")
  expect_setequal(actual, expected)
})

test_that("targets::tar_option_set() dependencies are handled", {
  deps <- dependencies("resources/targets.R")
  expect_setequal(deps$Package, c("A", "B", "targets"))
})

test_that("tar_option_set() keeps the packages it can read without evaluation", {

  code <- heredoc('
    extra <- "Z"
    targets::tar_option_set(packages = c("A", extra, c("B", toupper("z"))))
    targets::tar_option_set(packages = c("C", "", NA_character_, use.names = FALSE, recursive = TRUE))
    targets::tar_option_set(packages = )
    library(D)
  ')

  script <- renv_scope_tempfile("renv-test-", fileext = ".R")
  writeLines(code, con = script)

  deps <- dependencies(script)
  expect_setequal(deps$Package, c("A", "B", "C", "D", "targets"))

})

test_that("renv warns when large number of files found in total", {

  renv_scope_options(renv.config.dependencies.limit = 5L)
  strip_dir <- function(x) gsub(basename(getwd()), "<project-dir>", x)

  renv_tests_scope()
  dir.create("a")
  dir.create("b")
  file.create(sprintf("a/%.3i.R", 1:3))
  file.create(sprintf("b/%.3i.R", 1:3))
  expect_snapshot(. <- dependencies())

})

# https://github.com/rstudio/renv/issues/1657
test_that("renv does not warn about large numbers of files when the limit is Inf", {

  renv_scope_options(renv.config.dependencies.limit = Inf)

  paths <- sprintf("%.4i.R", 1:1500)
  expect_silent(ok <- renv_dependencies_discover_preflight(paths, "reported"))
  expect_true(ok)

})

test_that("renv warns when large number of files found and .renvignore exists", {

  renv_scope_options(renv.config.dependencies.limit = 6L)

  renv_tests_scope()
  file.create(".renvignore")
  dir.create("a")
  dir.create("b")
  file.create(sprintf("a/%.3i.R", 1:3))
  file.create(sprintf("b/%.3i.R", 1:3))
  expect_snapshot(. <- dependencies())

})

test_that("renv does not report applying .renvignore without a scan root", {

  renv_tests_scope()
  renv_scope_options(renv.config.dependencies.limit = 6L)

  unlink("renv", recursive = TRUE)
  writeLines("*.R", ".renvignore")
  dir.create("a")
  dir.create("b")
  for (path in c(sprintf("a/%.3i.R", 1:3), sprintf("b/%.3i.R", 1:3)))
    writeLines("library(shouldbeignored)", path)

  expect_null(renv_dependencies_root())
  expect_snapshot(deps <- dependencies(errors = "reported"))
  expect_equal(unique(deps$Package), "shouldbeignored")

})

test_that("renv warns when large number of files found in one directory", {

  renv_scope_options(renv.config.dependencies.limit = 5L)

  renv_tests_scope()
  file.create(sprintf("%.3i.R", 1:10))
  expect_snapshot(. <- dependencies())

})


test_that("evil knitr chunks are handled", {
  deps <- dependencies("resources/evil.Rmd")
  packages <- deps$Package
  expect_setequal(packages, c("rmarkdown", "a", "b"))
})

test_that("renv_dependencies_requires warns once", {
  expect_warning(renv_dependencies_require("nosuchpackage", "test"))
  expect_false(renv_dependencies_require("nosuchpackage", "test"))
})

test_that("an rsconnect folder infers a dev dependency on rsconnect", {
  renv_tests_scope()
  dir.create("rsconnect")

  # rsconnect is treated as a dev dependency, so it is not picked up by
  # default
  deps <- dependencies()
  expect_false("rsconnect" %in% deps$Package)

  # but it is picked up when dev dependencies are requested
  deps <- dependencies(dev = TRUE)
  expect_true("rsconnect" %in% deps$Package)
  expect_true(deps$Dev[deps$Package == "rsconnect"])
})

test_that("dependencies can accept multiple files", {

  deps <- dependencies(
    path = c("packages/bread", "packages/breakfast"),
    root = getwd()
  )

  expect_setequal(deps$Package, c("oatmeal", "toast"))

})

test_that("Suggests are dev. deps for all projects", {

  renv_tests_scope()

  expected <- data.frame(
    Package = "bread",
    Dev = TRUE,
    stringsAsFactors = FALSE
  )

  writeLines(c("Type: Project", "Suggests: bread"), con = "DESCRIPTION")
  deps <- dependencies(dev = TRUE)
  expect_equal(deps[c("Package", "Dev")], expected)

  writeLines(c("Type: Package", "Suggests: bread"), con = "DESCRIPTION")
  deps <- dependencies(dev = TRUE)
  expect_equal(deps[c("Package", "Dev")], expected)

})

test_that("packages referenced by modules::import() are discovered", {
  deps <- dependencies("resources/modules.R")
  expect_setequal(deps$Package, c("A", "B", "C", "D", "G", "H", "modules"))
})

# https://github.com/rstudio/renv/issues/2007
test_that("module without parameter doesn't give an error", {
  deps <- dependencies("resources/modules-empty.R")
  expect_setequal(deps$Package, character())
})

test_that("dependencies specified in R Markdown site generators are found", {

  skip_if_not_installed("yaml")
  renv_tests_scope()

  writeLines(
    c("---", "site: blogdown:::blogdown_site", "---"),
    con = "index.Rmd")
  deps <- dependencies()
  expect_true("blogdown" %in% deps$Package)

  writeLines(
    c("---", "site: bookdown::bookdown_site", "---"),
    con = "index.Rmd")
  deps <- dependencies()
  expect_true("bookdown" %in% deps$Package)

})

test_that("Suggest dependencies are ignored by default", {
  renv_tests_scope("breakfast")
  install("breakfast")
  expect_false(renv_package_installed("egg"))
})

test_that("a call to geom_hex() implies a dependency on ggplot2", {

  path <- renv_tests_path("resources/geom-hex.R")
  deps <- dependencies(path)
  expect_true("hexbin" %in% deps$Package)

})

test_that("empty fields are handled in DESCRIPTION", {
  deps <- dependencies("resources/DESCRIPTION")
  expect_setequal(deps$Package, c("a", "b", "c"))
})

test_that("recursive symlinks are handled", {
  skip_on_os("windows")

  project <- renv_scope_tempfile()
  ensure_directory(project)

  renv_scope_wd(project)

  symlink <- file.path(project, "symlink")
  file.symlink(dirname(symlink), symlink)

  dependencies()

})

test_that("exercise chunks are ignored", {
  deps <- dependencies("resources/learnr-exercise.Rmd")
  expect_true("A" %in% deps$Package)
})

test_that("dependencies in R functions can be found", {
  deps <- dependencies(function() renv::init)
  expect_true("renv" %in% deps$Package)
})

test_that("dependencies in dotfiles are discovered", {
  renv_tests_scope()
  writeLines("library(A)", con = ".Rprofile")
  deps <- dependencies()
  expect_true(nrow(deps) == 1L)
  expect_true(basename(deps$Source) == ".Rprofile")
  expect_true(deps$Package == "A")
})

test_that("reused knitr chunks are handled", {
  deps <- dependencies("resources/knitr-reused-chunks.Rmd")
  expect_true(all(c("A", "B") %in% deps$Package))
})

test_that("empty / missing labels are handled", {
  deps <- dependencies("resources/empty-label.Rmd")
  expect_true(all(c("A", "B") %in% deps$Package))
})

test_that("only dependencies in a top-level DESCRIPTION file are used", {
  renv_tests_scope()

  dir.create("a")
  writeLines("Depends: toast", con = "DESCRIPTION")
  writeLines("Depends: oatmeal", con = "a/DESCRIPTION")

  deps <- dependencies()
  expect_true("toast" %in% deps$Package)
  expect_false("oatmeal" %in% deps$Package)

})

test_that("multiple output formats are handled", {
  deps <- dependencies("resources/multiple-output-formats.Rmd")
  expect_true("bookdown" %in% deps$Package)
})

test_that("glue::glue() package usages are found", {
  deps <- dependencies("resources/glue.R")
  expect_true(all(c("A", "B", "C", "D", "E", "F", "G") %in% deps$Package))
  expect_false(any(letters %in% deps$Package))
})

# https://github.com/rstudio/renv/issues/1891
test_that("glue::glue() escapes next to expressions are handled", {

  # written as strings, since R CMD check requires packages used via '::'
  # in test code to be declared in DESCRIPTION
  code <- heredoc('
    glue::glue("Hello {{{A::f()}}}")
    glue::glue("Hello {{.strong {B::f()}}}")
    glue::glue("{{ {C::f({D::g()})} }}")
  ')

  file <- renv_scope_tempfile("renv-test-", fileext = ".R")
  writeLines(code, con = file)

  deps <- dependencies(file, errors = "fatal")
  expect_setequal(deps$Package, c("glue", "A", "B", "C", "D"))

})

# https://github.com/rstudio/renv/issues/2471
test_that("glue::glue() strings are read the way glue reads them", {

  code <- heredoc('
    # a \'#\' in the literal text does not start a comment
    glue::glue("Item #{i}: {A::f()}")

    # quotes within an expression protect what they contain
    glue::glue("{paste0(\'#\', B::f())}")
    glue::glue("{paste(\'}\', C::f())}")

    # a comment within an expression hides a delimiter
    glue::glue("{D::f() # }\\n}")

    # there are no comments when .comment is empty
    glue::glue("{E::f() # }{F::f()}", .comment = "")

    # a backslash in the literal text does not escape a delimiter
    glue::glue("C:\\\\{G::f()}")

    # an empty expression is not code
    glue::glue("{} {H::f()}")

    # the same delimiter can open and close an expression
    glue::glue("|I::f()| and |J::f()|", .open = "|", .close = "|")
  ')

  file <- renv_scope_tempfile("renv-test-", fileext = ".R")
  writeLines(code, con = file)

  deps <- dependencies(file, errors = "fatal")
  expect_setequal(deps$Package, c("glue", LETTERS[1:10]))

})

# https://github.com/rstudio/renv/issues/2471
test_that("glue::glue() calls with unknown delimiters are skipped", {

  code <- heredoc('
    library(A)
    glue::glue("Hello <<B::f()>>", .open = open, .close = close)
    glue::glue("Hello <<C::f()>>", .open = strrep("<", 2), .close = ">>")
    glue::glue("Hello {D::f()}", .comment = marker)
    glue::glue("Hello {E::f()}", .open = "")
  ')

  file <- renv_scope_tempfile("renv-test-", fileext = ".R")
  writeLines(code, con = file)

  deps <- expect_no_warning(dependencies(file, errors = "fatal"))
  expect_setequal(deps$Package, c("glue", "A"))

})

# https://github.com/rstudio/renv/issues/2478
test_that("empty package names don't hide a file's other dependencies", {

  code <- heredoc('
    library(A)
    library("")
    require("")
    requireNamespace("")
    loadNamespace("")
    xfun::pkg_attach("")
    ""::f()
    citation("")
    system.file(package = "")
    data(x, package = "")
    pacman::p_load("")
    pacman::p_load(char = "")
    modules::import("")
    modules::import(paste0("B"))
    import::from("", f)
    use("")
    glue::glue("{library(\'\')}")
    library(NA_character_)
  ')

  script <- renv_scope_tempfile("renv-test-", fileext = ".R")
  writeLines(code, con = script)

  deps <- dependencies(script, errors = "fatal")
  expected <- c("A", "glue", "import", "modules", "pacman", "xfun")
  expect_setequal(deps$Package, expected)

})

test_that("set_engine() package usages are found", {
  deps <- dependencies("resources/parsnip.R")
  expect_setequal(deps$Package, c("glmnet"))
})

test_that("eval=F does not trip up dependencies", {
  deps <- dependencies("resources/eval.Rmd")
  expect_true("A" %in% deps$Package)
  expect_false("a" %in% deps$Package)
})

test_that("renv.ignore=FALSE, eval=TRUE is handled", {
  deps <- dependencies("resources/ignore.Rmd")
  expect_true("A" %in% deps$Package)
  expect_false("a" %in% deps$Package)
})

test_that("eval=<expr> is treated as truthy", {
  deps <- dependencies("resources/chunk-eval.Rmd", quiet = TRUE)
  expect_true("A" %in% deps$Package)
  expect_false("a" %in% deps$Package)
})

test_that("piped expressions can be parsed for dependencies", {
  deps <- dependencies(renv_tests_path("resources/magrittr.R"))
  expect_setequal(deps$Package, c("A", "B", "C"))
})

test_that("bslib dependencies are discovered", {
  deps <- dependencies("resources/bslib.Rmd")
  expect_true("bslib" %in% deps$Package)
})

test_that("utility script dependencies are discovered", {
  deps <- dependencies("resources/utility")
  expect_false(is.null(deps))
  expect_setequal(deps$Package, c("A", "B"))
})

test_that("we handle shiny_prerendered documents", {
  deps <- dependencies("resources/shiny-prerendered.Rmd")
  expect_true("shiny" %in% deps$Package)
})

test_that("we don't infer a dependency on rmarkdown for empty .qmd", {
  deps <- dependencies("resources/quarto-empty.qmd")
  expect_true(is.null(deps) || !"rmarkdown" %in% deps$Package)
})

test_that("we do infer dependency on rmarkdown for .qmd with R chunks", {
  deps <- dependencies("resources/quarto-r-chunks.qmd")
  expect_true("rmarkdown" %in% deps$Package)
  expect_false("reticulate" %in% deps$Package)
})

test_that("we infer reticulate for .qmd with R and Python chunks", {

  path <- renv_scope_tempfile(fileext = ".qmd")
  writeLines(con = path, c(
    "---",
    "title: Engine binding",
    "---",
    "",
    "```{r}",
    "library(A)",
    "```",
    "",
    "```{python}",
    "import os",
    "```"
  ))

  deps <- dependencies(path)
  expect_true(all(c("A", "rmarkdown", "reticulate") %in% deps$Package))

})

test_that("chunk engines in .qmd are matched case-insensitively", {

  path <- renv_scope_tempfile(fileext = ".qmd")
  writeLines(con = path, c(
    "```{R}",
    "library(A)",
    "```",
    "",
    "```{Python}",
    "import os",
    "```"
  ))

  deps <- dependencies(path)
  expect_true(all(c("A", "rmarkdown", "reticulate") %in% deps$Package))

})

test_that("an explicit knitr engine binds Python-only .qmd to knitr", {

  path <- renv_scope_tempfile(fileext = ".qmd")
  writeLines(con = path, c(
    "---",
    "engine: 'knitr'",
    "---",
    "",
    "```{python}",
    "import os",
    "```"
  ))

  deps <- dependencies(path)
  expect_true(all(c("rmarkdown", "reticulate") %in% deps$Package))

})

test_that("a trailing YAML comment on 'engine:' is ignored", {

  path <- renv_scope_tempfile(fileext = ".qmd")
  writeLines(con = path, c(
    "---",
    "engine: knitr  # force knitr",
    "---",
    "",
    "```{python}",
    "import os",
    "```"
  ))

  deps <- dependencies(path)
  expect_true(all(c("rmarkdown", "reticulate") %in% deps$Package))

})

test_that("knitr options in the YAML header bind a .qmd to knitr", {

  path <- renv_scope_tempfile(fileext = ".qmd")
  writeLines(con = path, c(
    "---",
    "engine: jupyter",
    "knitr:",
    "  opts_chunk:",
    "    echo: false",
    "---",
    "",
    "```{python}",
    "import os",
    "```"
  ))

  deps <- dependencies(path)
  expect_true(all(c("rmarkdown", "reticulate") %in% deps$Package))

})

test_that("an explicit jupyter engine does not imply rmarkdown", {

  path <- renv_scope_tempfile(fileext = ".qmd")
  writeLines(con = path, c(
    "---",
    "engine: jupyter",
    "---",
    "",
    "```{r}",
    "library(A)",
    "```",
    "",
    "```{python}",
    "import os",
    "```"
  ))

  deps <- dependencies(path)
  expect_true("A" %in% deps$Package)
  expect_false("rmarkdown" %in% deps$Package)
  expect_false("reticulate" %in% deps$Package)

})

test_that("jupyter options in the YAML header bind a .qmd to jupyter", {

  path <- renv_scope_tempfile(fileext = ".qmd")
  writeLines(con = path, c(
    "---",
    "jupyter: python3",
    "---",
    "",
    "```{r}",
    "library(A)",
    "```"
  ))

  deps <- dependencies(path)
  expect_true("A" %in% deps$Package)
  expect_false("rmarkdown" %in% deps$Package)

})

test_that("we parse package references from arbitrary yaml fields", {
  deps <- dependencies("resources/rmd-base-format.Rmd")
  expect_true("bookdown" %in% deps$Package)
  expect_true("rticles" %in% deps$Package)
})

test_that("empty package names in yaml fields are skipped", {

  skip_if_not_installed("yaml")

  document <- heredoc('
    ---
    output:
      \'""::html_document\': default
      bookdown::html_book: default
    other: \'""::f\'
    ---
  ')

  rmd <- renv_scope_tempfile("renv-test-", fileext = ".Rmd")
  writeLines(document, con = rmd)

  deps <- dependencies(rmd)
  expect_setequal(deps$Package, c("rmarkdown", "bookdown"))

})

test_that("we infer dependencies from plumber _server.yml engine field", {
  deps <- dependencies("resources/_server.yml")
  expect_true("plumber2" %in% deps$Package)
})

test_that("dependencies in parameterized documents are discovered", {
  deps <- dependencies(test_path("resources/params.Rmd"))
  expect_true(all(c("shiny", "A") %in% deps$Package))
  expect_false("B" %in% deps$Package)
})

test_that("we ignore chunks with '#| eval: false'", {
  deps <- dependencies("resources/yaml-chunks.Rmd")
  expect_false("a" %in% deps$Package)
  expect_true("A" %in% deps$Package)
})

test_that("dependencies in hidden folders are not scoured", {
  renv_tests_scope()

  dir.create(".hidden")
  writeLines("library(A)", con = ".hidden/deps.R")

  deps <- dependencies()
  expect_false("A" %in% deps$Package)

  writeLines("!.hidden", con = ".renvignore")
  deps <- dependencies()
  expect_true("A" %in% deps$Package)

})

test_that("dependencies() doesn't barf on files without read permission", {

  skip_on_cran()
  skip_on_windows()
  renv_tests_scope()

  dir.create("secrets")
  writeLines("library(dplyr)", con = "secrets/secrets.R")
  Sys.chmod("secrets/secrets.R", mode = "0000")

  expect_error(renv_file_read("secrets/secrets.R"))
  deps <- dependencies()
  expect_true(NROW(deps) == 0L)

})

test_that("dependencies() doesn't barf on malformed DESCRIPTION files", {

  skip_on_windows()
  renv_tests_scope()

  writeLines("Depends: A, B\n\nImports: C, D", con = "DESCRIPTION")
  deps <- dependencies()
  expect_setequal(deps$Package, c("A", "B", "C", "D"))

})

test_that("dependencies() handles inline YAML comments", {
  deps <- dependencies("resources/chunk-yaml.Rmd")
  expect_true("A" %in% deps$Package)
})

test_that("we can parse remotes from a DESCRIPTION file", {

  desc <- heredoc('
    Remotes: r-dbi/DBItest
  ')

  descfile <- renv_scope_tempfile()
  writeLines(desc, con = descfile)
  deps <- renv_dependencies_discover_description(descfile, fields = "Remotes")
  expect_equal(deps$Package, "r-dbi/DBItest")

})

test_that("dependencies ignore pseudo-code in YAML metadata", {
  path <- renv_scope_tempfile()
  writeLines(con = path, c(
    '---',
    'title: "RStudio::conf reflections"',
    '---',
    '',
    'Hello!'
  ))

  deps <- renv_dependencies_discover_rmd_yaml_header(path, "rmd")
  expect_equal(deps$Package, "rmarkdown")
})

test_that("~/.Rprofile included in dev dependencies when config$user.profile()", {
  path <- renv_scope_tempfile("renv-profile", fileext = ".R")
  writeLines("library(utils)", path)
  renv_scope_envvars(R_PROFILE_USER = normalizePath(path, winslash = "/"))
  renv_scope_options(renv.config.user.profile = TRUE)

  renv_tests_scope()
  deps <- renv_dependencies_impl(dev = TRUE)
  expect_equal(deps$Package, "utils")
  expect_equal(deps$Dev, TRUE)
})

test_that("captures dependencies from Jupyter notebooks", {

  path <- test_path("resources/notebook.ipynb")
  deps <- dependencies(path)
  expect_setequal(deps$Package, c("IRkernel", "MASS", "stats"))
  expect_equal(deps$Source, rep(renv_path_normalize(path), 3))

})

test_that("we tolerate calls when parsing dependencies", {

  document <- heredoc('
    ```{r, renv.ignore=TRUE || TRUE}
    library(A)
    ```

    ```{r, renv.ignore=FALSE && TRUE}
    library(B)
    ```
  ')

  file <- renv_scope_tempfile("renv-test-", fileext = ".Rmd")
  writeLines(document, con = file)

  deps <- dependencies(file)
  expect_false("A" %in% deps$Package)
  expect_true("B" %in% deps$Package)

})

test_that("unbalanced parentheses in chunk headers are handled", {

  renv_scope_envvars(RENV_TESTS_VALUE = NULL)

  document <- heredoc('
    ```{r x = 1) + Sys.setenv(RENV_TESTS_VALUE = "header"}
    library(A)
    ```

    ```{r}
    #| x = 1) + Sys.setenv(RENV_TESTS_VALUE = "comment"
    library(B)
    ```
  ')

  file <- renv_scope_tempfile("renv-test-", fileext = ".Rmd")
  writeLines(document, con = file)

  deps <- dependencies(file)
  expect_equal(Sys.getenv("RENV_TESTS_VALUE"), "")
  expect_true(all(c("A", "B") %in% deps$Package))

})

test_that("namespace-qualified calls resolve only to permitted base functions", {

  renv_scope_envvars(RENV_TESTS_VALUE = NULL)

  document <- heredoc('
    ```{r, eval = base::Sys.setenv(RENV_TESTS_VALUE = "option")}
    library(A)
    ```

    ```{r, eval = base::c(FALSE)}
    library(B)
    ```
  ')

  rmd <- renv_scope_tempfile("renv-test-", fileext = ".Rmd")
  writeLines(document, con = rmd)

  deps <- dependencies(rmd)
  expect_equal(Sys.getenv("RENV_TESTS_VALUE"), "")
  expect_true("A" %in% deps$Package)
  expect_false("B" %in% deps$Package)

  code <- heredoc('
    targets::tar_option_set(packages = base:::Sys.setenv(RENV_TESTS_VALUE = "targets"))
    targets::tar_option_set(packages = base::c("C", "D"))
    targets::tar_option_set(packages = "base"::c("E"))
    targets::tar_option_set(packages = base::"c"("F"))
  ')

  script <- renv_scope_tempfile("renv-test-", fileext = ".R")
  writeLines(code, con = script)

  deps <- dependencies(script)
  expect_equal(Sys.getenv("RENV_TESTS_VALUE"), "")
  expect_setequal(deps$Package, c("base", "C", "D", "E", "F", "targets"))

})

test_that("dependencies() notifies the user if directories contain lots of files", {

  skip_on_cran()

  project <- renv_tests_scope()
  init()

  # create data directory with 'lots' of files
  dir.create("data")
  setwd("data")
  files <- sprintf("%03i.R", 1:200)
  file.create(files)
  setwd("..")

  # try to collect snapshot dependencies
  renv_scope_options(renv.dependencies.elapsed_time_threshold = 0)
  expect_snapshot(. <- renv_snapshot_dependencies(project))

})

test_that("dependencies() can parse NAMESPACE files", {

  project <- renv_tests_scope()
  desc <- heredoc("
    Type: Package
    Package: test
    Version: 0.1.0
  ")
  writeLines(desc, con = "DESCRIPTION")

  namespace <- heredoc("
    import(utils)
    importFrom(tools, SIGQUIT)
    import(graphics, except = c(abline))
  ")
  writeLines(namespace, con = "NAMESPACE")

  deps <- dependencies()
  expect_setequal(deps$Package, c("graphics", "tools", "utils"))

})

test_that("dependencies() handles upper-case engine names", {

  document <- heredoc("
    ```{R}
    library(A)
    ```
  ")

  file <- renv_scope_tempfile(fileext = ".Rmd")
  writeLines(document, con = file)
  deps <- dependencies(file, quiet = TRUE)
  expect_true("A" %in% deps$Package)

})

test_that("dependencies() ignores R when specified in a DESCRIPTION file", {

  project <- renv_tests_scope()
  desc <- heredoc("
    Type: Package
    Package: test
    Version: 0.1.0
    Depends: R (>= 4.0.0)
  ")
  writeLines(desc, con = "DESCRIPTION")

  deps <- dependencies(quiet = TRUE)
  expect_false("R" %in% deps$Package)

})

test_that("dependencies() with different extensions", {

  project <- renv_tests_scope()

  writeLines("library(A)", con = "a.R")
  writeLines("```{r}\nlibrary(B)\n```", con = "a.Rmd")

  deps <- dependencies(quiet = TRUE)
  expect_true("A" %in% deps$Package)
  expect_true("B" %in% deps$Package)

})

test_that("dependencies() can infer an svglite dependency from ggsave", {

  document <- heredoc('
    library(ggplot2)
    ggsave(filename = "test.svg")
  ')

  file <- renv_scope_tempfile("renv-test-", fileext = ".R")
  writeLines(document, con = file)

  deps <- dependencies(file, quiet = TRUE)
  expect_contains(deps$Package, "svglite")

})

test_that("dependencies() infers dbplyr from dplyr used with a DBI backend", {

  # https://github.com/rstudio/renv/issues/2308
  document <- heredoc('
    library(dplyr, warn.conflicts = FALSE)
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    copy_to(con, mtcars)
    mtcars2 <- tbl(con, "mtcars")
  ')

  file <- renv_scope_tempfile("renv-test-", fileext = ".R")
  writeLines(document, con = file)

  deps <- dependencies(file, quiet = TRUE)
  expect_contains(deps$Package, "dbplyr")

})

# https://github.com/rstudio/renv/issues/2677
test_that("using dplyr on the result of a SQL query does not imply dbplyr", {

  renv_tests_scope()
  writeLines(heredoc('
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    rows <- DBI::dbGetQuery(con, "SELECT 1 AS a")
    dplyr::filter(rows, a == 1)
  '), con = "query.R")

  deps <- dependencies(quiet = TRUE)
  expect_setequal(deps$Package, c("DBI", "RSQLite", "dplyr"))
  expect_false("dbplyr" %in% dependencies(dev = TRUE, quiet = TRUE)$Package)

  writeLines("other::tbl(rows)", con = "other.R")
  expect_false("dbplyr" %in% dependencies(quiet = TRUE)$Package)
  expect_false("dbplyr" %in% dependencies(dev = TRUE, quiet = TRUE)$Package)

})

test_that("database calls through a box import of dplyr imply dbplyr", {

  renv_tests_scope()
  writeLines(c("box::use(dplyr)", "con <- DBI::dbConnect(driver)"), con = "db.R")
  writeLines("dplyr$tbl(con, 'cars')", con = "read.R")
  writeLines("dplyr$copy_to(con, cars)", con = "write.R")
  writeLines("other$tbl(con, 'cars')", con = "other.R")

  for (file in c("read.R", "write.R")) {
    deps <- dependencies(c("db.R", file), quiet = TRUE)
    expect_setequal(deps$Package, c("box", "DBI", "dplyr", "dbplyr"))
  }

  deps <- dependencies(c("db.R", "other.R"), dev = TRUE, quiet = TRUE)
  expect_false("dbplyr" %in% deps$Package)

})

test_that("only box aliases for dplyr qualify database calls", {

  renv_tests_scope("DBI")
  renv_scope_options(renv.config.filebacked.cache = TRUE)
  writeLines("box::use(dp = dplyr, x = other)", con = "imports.R")
  writeLines("dp$tbl(con, 'cars')", con = "read.R")
  writeLines("dp$copy_to(con, cars)", con = "write.R")
  writeLines(c("x$tbl(con, 'cars')", "dp::copy_to(con, cars)"), con = "other.R")

  for (file in c("read.R", "write.R", "other.R")) {
    deps <- dependencies(c(file, "imports.R", "dependencies.R"), dev = TRUE, quiet = TRUE)
    expect_identical("dbplyr" %in% deps$Package, file != "other.R")
  }

})

test_that("renamed box imports of database functions count only when called", {

  renv_tests_scope("DBI")
  renv_scope_options(renv.config.filebacked.cache = TRUE)
  writeLines("box::use(dplyr[read = tbl, write = copy_to])", con = "imports.R")
  writeLines("read(con, 'cars')", con = "read.R")
  writeLines("con %>% write(cars)", con = "write.R")
  writeLines("box::use(other[read = tbl], dplyr)", con = "other.R")

  for (file in c("read.R", "write.R")) {
    deps <- dependencies(c(file, "other.R", "dependencies.R"), dev = TRUE, quiet = TRUE)
    expect_false("dbplyr" %in% deps$Package)

    deps <- dependencies(c(file, "imports.R", "dependencies.R"), quiet = TRUE)
    expect_contains(deps$Package, "dbplyr")
  }

  writeLines("other::read(con, 'cars')", con = "qualified.R")
  deps <- dependencies(c("imports.R", "qualified.R", "dependencies.R"), dev = TRUE, quiet = TRUE)
  expect_false("dbplyr" %in% deps$Package)

})

test_that("quoted package and function names count for dbplyr inference", {

  renv_tests_scope("DBI")
  writeLines('"dplyr"::tbl(con, "cars")', con = "read.R")
  writeLines('dplyr::"copy_to"(con, cars)', con = "write.R")
  writeLines(c("library(dplyr)", '"other"::"tbl"(con, "cars")'), con = "other.R")

  for (file in c("read.R", "write.R", "other.R")) {
    deps <- dependencies(c(file, "dependencies.R"), dev = TRUE, quiet = TRUE)
    expect_identical("dbplyr" %in% deps$Package, file != "other.R")
  }

})

test_that("base callbacks with a known dplyr target can imply dbplyr", {

  renv_tests_scope(c("DBI", "dplyr"))
  check <- function(code) {
    file <- renv_scope_tempfile(fileext = ".R")
    writeLines(code, con = file)
    deps <- dependencies(c(file, "dependencies.R"), dev = TRUE, quiet = TRUE)
    "dbplyr" %in% deps$Package
  }

  expect_true(check('do.call(dplyr::tbl, list(con, "cars"))'))
  expect_true(check('base::do.call(list(con, cars), what = "copy_to")'))
  expect_true(check('base::"do.call"(dplyr::tbl, list(con, "cars"))'))
  expect_true(check('"base"::do.call(dplyr::tbl, list(con, "cars"))'))
  expect_true(check('lapply(connections, dplyr::tbl, "cars")'))
  expect_true(check('base::lapply(FUN = copy_to, X = connections, df = cars)'))
  expect_false(check('do.call(other::tbl, list(con, "cars"))'))
  expect_false(check('lapply(connections, other::tbl, "cars")'))
  expect_false(check('lapply(connections, fun, what = "tbl")'))
  expect_false(check('other::lapply(connections, dplyr::tbl, "cars")'))
  expect_false(check('lapply(connections, fun, "cars")'))

})

test_that("calls to tbl() and copy_to() count across files and cached scans", {

  renv_tests_scope()
  renv_scope_options(renv.config.filebacked.cache = TRUE)
  writeLines("library(DBI)", con = "db.R")
  writeLines("dplyr::tbl(con, 'cars')", con = "read.R")
  writeLines(c("library(dplyr)", "copy_to(con, cars)"), con = "write.R")
  writeLines("tbl(con, 'cars')", con = "bare.R")

  deps <- dependencies(c("db.R", "bare.R"), dev = TRUE, quiet = TRUE)
  expect_equal(deps$Package, "DBI")

  for (file in c("read.R", "write.R")) {
    # Cache the file containing the call before scanning the backend.
    deps <- dependencies(file, dev = TRUE, quiet = TRUE)
    expect_equal(deps$Package, "dplyr")

    deps <- dependencies(c(file, "db.R"), quiet = TRUE)
    expect_setequal(deps$Package, c("dplyr", "DBI", "dbplyr"))
    expect_identical(deps$Source[deps$Package == "dbplyr"], NA_character_)
  }

  writeLines("library(dbplyr)", con = "explicit.R")
  deps <- dependencies(quiet = TRUE)
  expect_equal(basename(deps$Source[deps$Package == "dbplyr"]), "explicit.R")

})

test_that("a suggested dplyr can only imply a development dependency", {

  renv_tests_scope()
  writeLines(c("Imports: DBI", "Suggests: dplyr"), con = "DESCRIPTION")
  expect_equal(dependencies(quiet = TRUE)$Package, "DBI")

  writeLines("tbl(con, 'cars')", con = "read.R")
  expect_equal(dependencies(quiet = TRUE)$Package, "DBI")
  deps <- dependencies(dev = TRUE, quiet = TRUE)
  expect_identical(deps$Dev[deps$Package == "dbplyr"], TRUE)

})

test_that("a database call in the user profile only implies dbplyr for development", {

  renv_tests_scope(c("DBI", "dplyr"))
  profile <- renv_scope_tempfile(fileext = ".R")
  writeLines("tbl(con, 'cars')", con = profile)
  renv_scope_envvars(R_PROFILE_USER = profile)
  renv_scope_options(renv.config.user.profile = TRUE)

  expect_false("dbplyr" %in% dependencies(quiet = TRUE)$Package)
  deps <- dependencies(dev = TRUE, quiet = TRUE)
  expect_identical(deps$Dev[deps$Package == "dbplyr"], TRUE)

  writeLines("copy_to(con, cars)", con = "write.R")
  deps <- dependencies(dev = TRUE, quiet = TRUE)
  expect_identical(deps$Dev[deps$Package == "dbplyr"], FALSE)

})

test_that("cached dependencies reflect the current user profile", {

  project <- renv_tests_scope()
  renv_scope_options(renv.config.filebacked.cache = TRUE)
  writeLines("library(DBI)", con = "db.R")
  writeLines("dplyr::tbl(con, 'cars')", con = "read.R")

  renv_scope_envvars(R_PROFILE_USER = file.path(project, "db.R"))
  expect_equal(dependencies(quiet = TRUE)$Package, "dplyr")

  renv_scope_envvars(R_PROFILE_USER = "")
  deps <- dependencies(quiet = TRUE)
  expect_setequal(deps$Package, c("DBI", "dplyr", "dbplyr"))

})

test_that("custom implied rules use runtime dependencies whenever sufficient", {

  renv_tests_scope()
  writeLines(c("Imports: dplyr, DBI", "Suggests: odbc"), con = "DESCRIPTION")
  renv_scope_options(renv.dependencies.implied = list(
    dbplyr = list(all = "dplyr", any = c("DBI", "odbc")),
    extra = list(all = "dplyr", any = "odbc")
  ))

  deps <- dependencies(quiet = TRUE)
  expect_setequal(deps$Package, c("dplyr", "DBI", "dbplyr"))
  deps <- dependencies(dev = TRUE, quiet = TRUE)
  expect_identical(deps$Dev[deps$Package == "dbplyr"], FALSE)
  expect_identical(deps$Dev[deps$Package == "extra"], TRUE)

})

test_that("dependencies() does not infer dbplyr from dplyr alone", {

  document <- heredoc('
    library(dplyr, warn.conflicts = FALSE)
    mtcars |> filter(mpg > 20)
  ')

  file <- renv_scope_tempfile("renv-test-", fileext = ".R")
  writeLines(document, con = file)

  deps <- dependencies(file, quiet = TRUE)
  expect_false("dbplyr" %in% deps$Package)

})

test_that("implied dependency inference can be disabled", {

  renv_scope_options(renv.dependencies.implied = list())

  document <- heredoc('
    library(dplyr, warn.conflicts = FALSE)
    con <- DBI::dbConnect(RSQLite::SQLite(), ":memory:")
    mtcars2 <- tbl(con, "mtcars")
  ')

  file <- renv_scope_tempfile("renv-test-", fileext = ".R")
  writeLines(document, con = file)

  deps <- dependencies(file, quiet = TRUE)
  expect_false("dbplyr" %in% deps$Package)

})

test_that("dependencies() can handle calls", {

  document <- heredoc('
    ```{r}
    #| eval = c(1, 2)
    ```
  ')

  file <- renv_scope_tempfile("renv-test-", fileext = ".Rmd")
  writeLines(document, con = file)

  expect_no_warning(
    dependencies(file, quiet = TRUE)
  )

})

test_that("dependencies() detects usages of Junit test reporters", {

  check <- function(document) {
    file <- renv_scope_tempfile("renv-test-", fileext = ".R")
    writeLines(document, con = file)
    deps <- dependencies(file, quiet = TRUE)
    expect_contains(deps$Package, "xml2")
  }

  check("JunitReporterMock <- R6::R6Class(\"JunitReporterMock\", inherit = JunitReporter)")
  check("JunitReporter$new()")
  check("testthat::test_dir(reporter = JunitReporter)")
  check("testthat::test_dir(reporter = \"junit\")")
  check("testthat::test_check(\"example\", reporter = \"junit\")")
  check("testthat::test_local(reporter = JunitReporter)")

})

test_that("dependencies() detects testthat functions with optional dependencies", {

  check <- function(document, packages) {
    file <- renv_scope_tempfile("renv-test-", fileext = ".R")
    writeLines(document, con = file)
    deps <- dependencies(file, quiet = TRUE)
    expect_contains(deps$Package, packages)
  }

  check("expect_known_hash(object, \"hash\")", "digest")
  check("testthat::expect_s7_class(object, class)", "S7")
  check("expect_vector(object)", "vctrs")
  check("testthat::run_cpp_tests(\"example\")", "xml2")
  check("skip_if_offline()", "curl")
  check("testthat::snapshot_review()", c("shiny", "diffviewer"))

})

test_that("dependencies() detects rlang::check_installed(), rlang::is_installed()", {

  check <- function(document, packages) {
    file <- renv_scope_tempfile("renv-test-", fileext = ".R")
    writeLines(document, con = file)
    deps <- dependencies(file, quiet = TRUE)
    expect_contains(deps$Package, packages)
  }

  check("rlang::check_installed(\"openxlsx\")", "openxlsx")
  check("check_installed(\"openxlsx\")", "openxlsx")
  check("rlang::check_installed(\"openxlsx (>= 4.0.0)\")", "openxlsx")
  check("rlang::check_installed(c(\"shiny\", \"diffviewer\"))", c("shiny", "diffviewer"))
  check("rlang::check_installed(pkg = \"openxlsx\", reason = \"for exports\")", "openxlsx")
  check("if (rlang::is_installed(\"openxlsx\")) NULL", "openxlsx")
  check("is_installed(c(\"shiny\", \"diffviewer\"))", c("shiny", "diffviewer"))

  # symbols and other non-string arguments are ignored
  file <- renv_scope_tempfile("renv-test-", fileext = ".R")
  writeLines("rlang::check_installed(package)", con = file)
  deps <- dependencies(file, quiet = TRUE)
  expect_contains(deps$Package, "rlang")
  expect_false("package" %in% deps$Package)

})

test_that("dependencies() detects usage of ragg device via opts_chunk", {

  # check R code with opts_chunk$set
  check_r <- function(document) {

    file <- renv_scope_tempfile("renv-test-", fileext = ".R")
    writeLines(document, con = file)

    deps <- dependencies(file, quiet = TRUE)
    expect_contains(deps$Package, "ragg")
  }

  check_r("opts_chunk$set(dev = \"ragg_png\")")
  check_r("knitr::opts_chunk$set(dev = \"ragg_png\")")
  check_r("opts_chunk$set(dev = \"ragg_pdf\")")

})

test_that("dependencies() detects ragg from knitr opts_chunk in YAML header", {

  file <- renv_scope_tempfile("renv-test-", fileext = ".Rmd")
  document <- heredoc('
    ---
    knitr:
      opts_chunk:
        dev: "ragg_png"
    ---
  ')
  writeLines(document, con = file)

  deps <- dependencies(file, quiet = TRUE)
  expect_contains(deps$Package, "ragg")

})

test_that("dependencies() does not detect ragg without ragg_ device", {

  file <- renv_scope_tempfile("renv-test-", fileext = ".Rmd")
  document <- heredoc('
    ---
    knitr:
      opts_chunk:
        dev: "png"
    ---
  ')
  writeLines(document, con = file)

  deps <- dependencies(file, quiet = TRUE)
  expect_false("ragg" %in% deps$Package)

})

test_that("dependencies() detects ragg in a vector of formats", {

  # YAML header with multi-device vector
  file <- renv_scope_tempfile("renv-test-", fileext = ".Rmd")
  document <- heredoc('
    ---
    knitr:
      opts_chunk:
        dev: [png, ragg_png]
    ---
  ')
  writeLines(document, con = file)

  deps <- dependencies(file, quiet = TRUE)
  expect_contains(deps$Package, "ragg")

})

test_that("dependencies() does not create 'object' in parent environment", {
  result <- dependencies("resources/code.R", quiet = TRUE)
  expect_false(exists("object", envir = environment(), inherits = FALSE))
})

test_that("R scripts that appear destined for knitr::spin() are detected", {
  result <- dependencies("resources/knitr-spin.R", quiet = TRUE)
  expect_contains(result$Package, c("knitr", "rmarkdown"))
})

test_that("R script header checks tolerate non-native encodings", {

  # https://github.com/rstudio/renv/issues/2362
  comment <- paste("#", intToUtf8(c(0x4e2d, 0x6587, 0x6d4b, 0x8bd5)))

  # musl's iconv() can't encode to GBK, so spell out the bytes.
  # https://github.com/rstudio/renv/issues/2434
  comments <- list(
    "UTF-8" = charToRaw(enc2utf8(comment)),
    "GBK"   = as.raw(c(0x23, 0x20, 0xd6, 0xd0, 0xce, 0xc4, 0xb2, 0xe2, 0xca, 0xd4))
  )

  for (bytes in comments) {
    file <- renv_scope_tempfile(fileext = ".R")
    writeBin(c(bytes, charToRaw("\nlibrary(dplyr)\n")), file)

    expect_no_warning(deps <- dependencies(file, quiet = TRUE))
    expect_equal(deps$Package, "dplyr")
  }

})

test_that("renv infers a dev. dependency on lintr", {
  project <- renv_tests_scope()
  file.create(".lintr")
  deps <- dependencies(quiet = TRUE, dev = TRUE)
  expect_contains(deps$Package, "lintr")
})

test_that("https://github.com/rstudio/renv/issues/2052", {

  renv_scope_tempdir()
  dir.create("subdir")
  writeLines("library(A)", con = "subdir/test.R")
  writeLines(c("*", "!/**/", "!*.*"), con = ".renvignore")
  deps <- dependencies(quiet = TRUE, root = getwd())
  expect_contains(deps$Package, "A")

})

test_that("https://github.com/rstudio/renv/issues/2047", {
  renv_tests_scope()
  writeLines("citation(\"breakfast\")", con = "_deps.R")
  init()
  expect_true(renv_package_installed("breakfast"))
})

test_that("https://github.com/rstudio/renv/issues/2110", {
  renv_tests_scope()
  writeLines("library()", con = "_deps.R")
  deps <- dependencies(quiet = TRUE, root = getwd())
  expect_equal(nrow(deps), 0L)
})

test_that("documents with empty YAML headers are handled", {
  path <- renv_tests_path("resources/empty-yaml-header.Rmd")
  result <- dependencies(path, quiet = TRUE)
  expect_equal(result$Package, "rmarkdown")
})

test_that("unexpected Sweave chunk options are handled", {
  path <- renv_tests_path("resources/result-equal-hide.Rnw")
  result <- dependencies(path, quiet = TRUE)
})

test_that("base::use() dependencies are handled", {
  path <- renv_tests_path("resources/use.R")
  result <- dependencies(path, quiet = TRUE)
  expect_contains(result$Package, c("A", "B", "C", "D"))
})

test_that("data() dependencies are handled", {
  path <- renv_tests_path("resources/data.R")
  result <- dependencies(path, quiet = TRUE)
  expect_contains(result$Package, "A")
})

test_that("system.file() dependencies are handled", {
  path <- renv_tests_path("resources/system-file.R")
  result <- dependencies(path, quiet = TRUE)
  expect_contains(result$Package, c("A", "B", "C"))
})

test_that("DESCRIPTION dependency constraints are parsed, including '!='", {

  renv_tests_scope()
  writeLines("Imports: bread (>= 1.0.0), toast (!= 0.1.0), oatmeal", con = "DESCRIPTION")

  deps <- renv_dependencies_discover_description("DESCRIPTION")
  deps <- deps[order(deps$Package), ]

  expect_equal(deps$Package, c("bread", "oatmeal", "toast"))
  expect_equal(deps$Require, c(">=", "", "!="))
  expect_equal(deps$Version, c("1.0.0", "", "0.1.0"))

})

test_that("discovery methods are dispatched on the called function's name", {

  name <- renv_dependencies_discover_r_head
  expect_equal(name(quote(library(foo))), "library")
  expect_equal(name(quote(base::library(foo))), "library")
  expect_equal(name(quote(base:::library(foo))), "library")
  expect_equal(name(quote(opts_chunk$set(dev = "png"))), "set")
  expect_equal(name(quote(JunitReporter$new)), "$")
  expect_null(name(quote(f()())))
  expect_null(name(quote(foo)))
  expect_null(name(quote(`$`(x, )())))

})

test_that("a call with a missing member name doesn't stop discovery", {

  file <- renv_scope_tempfile("renv-test-", fileext = ".R")
  writeLines(c("`$`(x, )()", "library(foo)"), con = file)
  deps <- dependencies(file, quiet = TRUE)
  expect_equal(deps$Package, "foo")

})

test_that("the dependencies database can be customized", {

  db <- list(foo = list(bar = "baz"))
  renv_scope_binding(the, "dependencies_database", db)

  file <- renv_scope_tempfile("renv-test-", fileext = ".R")
  writeLines(c("bar()", "foo::bar()"), con = file)
  deps <- dependencies(file, quiet = TRUE)
  expect_setequal(deps$Package, c("baz", "foo"))

})

test_that("unnamed rules in a customized database are ignored", {

  db <- list(foo = list("unused", bar = "baz"))
  renv_scope_binding(the, "dependencies_database", db)

  file <- renv_scope_tempfile("renv-test-", fileext = ".R")
  writeLines(c("bar()", "library(qux)"), con = file)
  deps <- dependencies(file, quiet = TRUE)
  expect_setequal(deps$Package, c("baz", "qux"))

})

test_that("dependencies in default arguments are discovered", {

  file <- renv_scope_tempfile("renv-test-", fileext = ".R")
  writeLines("f <- function(open = rlang::is_interactive()) NULL", con = file)
  deps <- dependencies(file, quiet = TRUE)
  expect_contains(deps$Package, "rlang")

})

test_that("recursion visits default arguments and calls returned by the callback", {

  # the compiled recursion evaluates the callback's body directly,
  # so the callback cannot use return()
  visited <- list()
  callback <- function(node) {
    visited[[length(visited) + 1L]] <<- node
    if (identical(node, quote(rewrite())))
      quote(replaced(inner()))
  }

  # the empty argument in 'x[, after()]' cannot be bound to a variable
  code <- quote({
    f <- function(x = pkg::fn(), y) NULL
    rewrite()
    x[, after()]
  })

  # the compiled recursion, where the extensions are loaded, and the R one
  for (impl in list(renv_dependencies_recurse, renv_dependencies_recurse_impl)) {

    visited <- list()
    impl(code, callback)

    seen <- function(call) any(map_lgl(visited, identical, call))
    expect_true(seen(quote(pkg::fn())))
    expect_true(seen(quote(inner())))
    expect_true(seen(quote(after())))

  }

})

test_that("the R recursion scans a call in time linear in its arguments", {

  # `[[` on a call walks its arguments from the first, so indexing each
  # argument of this call in turn takes tens of seconds
  n <- 50000L
  code <- as.call(c(as.symbol("c"), as.list(seq_len(n))))

  count <- 0L
  callback <- function(node) {
    count <<- count + 1L
  }

  time <- system.time(renv_dependencies_recurse_impl(code, callback))
  expect_equal(count, 1L)
  expect_lt(time[["elapsed"]], 5)

})

test_that("bslib is only implied by an html_document theme", {

  skip_if_not_installed("yaml")
  check <- function(header, expected) {
    file <- renv_scope_tempfile("renv-test-", fileext = ".Rmd")
    writeLines(c("---", header, "---"), con = file)
    deps <- dependencies(file, quiet = TRUE)
    expect_equal("bslib" %in% deps$Package, expected)
  }

  check(c("output:", "  html_document:", "    theme:", "      version: 5"), TRUE)
  check("output: html_document", FALSE)
  check(c("output:", "  html_document:", "    toc: true"), FALSE)
  check(c("output:", "  html_document:", "    theme: cerulean"), FALSE)

})

test_that("dependency errors are reported even when the file scan was cached", {

  renv_tests_scope()
  renv_scope_options(renv.config.filebacked.cache = TRUE)
  renv_scope_caution(FALSE)

  writeLines(c("library(A)", "foo("), con = "broken.R")

  # the initial (uncached) scan should report the parse error exactly once
  problems <- NULL
  withCallingHandlers(
    dependencies(errors = "reported"),
    renv.dependencies.problems = function(cnd) problems <<- cnd$data
  )

  expect_length(problems, 1L)
  expect_equal(basename(problems[[1L]]$file), "broken.R")

  # a later scan in the same session (now served from the per-file cache)
  # should report it again, still exactly once
  # https://github.com/rstudio/renv/issues/2430
  problems <- NULL
  withCallingHandlers(
    dependencies(errors = "reported"),
    renv.dependencies.problems = function(cnd) problems <<- cnd$data
  )

  expect_length(problems, 1L)
  expect_equal(basename(problems[[1L]]$file), "broken.R")

})

test_that("dependency errors are reported once when the file cache is disabled", {

  renv_tests_scope()
  renv_scope_options(renv.config.filebacked.cache = FALSE)
  renv_scope_caution(FALSE)

  writeLines(c("library(A)", "foo("), con = "broken.R")

  problems <- NULL
  withCallingHandlers(
    dependencies(errors = "reported"),
    renv.dependencies.problems = function(cnd) problems <<- cnd$data
  )

  expect_length(problems, 1L)
  expect_equal(basename(problems[[1L]]$file), "broken.R")

})

# https://github.com/rstudio/renv/issues/2472
test_that("an error while scanning a file is reported as a problem", {

  renv_tests_scope()
  renv_scope_caution(FALSE)

  writeLines("library(A)", con = "script.R")

  # stand in for a bug in the code that scans the file
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_dependencies_discover_r",
    replacement = function(...) stop("scan failed")
  )

  problems <- NULL
  deps <- withCallingHandlers(
    expect_no_warning(dependencies("script.R", errors = "reported")),
    renv.dependencies.problems = function(cnd) problems <<- cnd$data
  )

  expect_equal(nrow(deps), 0L)
  expect_length(problems, 1L)
  expect_equal(basename(problems[[1L]]$file), "script.R")
  expect_equal(conditionMessage(problems[[1L]]$error), "scan failed")

  expect_error(dependencies("script.R", errors = "fatal"))
  expect_no_warning(dependencies("script.R", errors = "ignored"))

})

# https://github.com/rstudio/renv/issues/2606
test_that("a problem in a document's YAML parameters names the document", {

  skip_if_not_installed("yaml")

  renv_tests_scope()
  renv_scope_caution(FALSE)

  unparseable <- heredoc('
    ---
    params:
      value: !r A::a(
    ---
  ')

  nested <- heredoc('
    ---
    params:
      value: !r glue::glue("{A::a(}")
    ---
  ')

  writeLines(unparseable, con = "unparseable.Rmd")
  writeLines(nested, con = "nested.Rmd")

  problems <- NULL
  withCallingHandlers(
    dependencies(progress = FALSE, errors = "reported"),
    renv.dependencies.problems = function(cnd) problems <<- cnd$data
  )

  files <- basename(map_chr(problems, `[[`, "file"))
  expect_setequal(files, c("unparseable.Rmd", "nested.Rmd"))

})

test_that("a problem in a chunk's options names the document", {

  skip_if_not_installed("yaml")

  renv_tests_scope()
  renv_scope_caution(FALSE)

  document <- heredoc('
    ```{r}
    #| eval: [
    library(A)
    ```
  ')

  writeLines(document, con = "document.Rmd")

  problems <- NULL
  withCallingHandlers(
    dependencies(progress = FALSE, errors = "reported"),
    renv.dependencies.problems = function(cnd) problems <<- cnd$data
  )

  expect_length(problems, 1L)
  expect_equal(basename(problems[[1L]]$file), "document.Rmd")

})

test_that("a problem recorded without a file is still reported", {

  renv_scope_caution(FALSE)
  renv_dependencies_scope()

  renv_dependencies_error_push(error = simpleError("scan failed"))

  problems <- NULL
  withCallingHandlers(
    renv_dependencies_report("reported"),
    renv.dependencies.problems = function(cnd) problems <<- cnd$data
  )

  expect_length(problems, 1L)
  expect_equal(problems[[1L]]$file, "<unknown>")

})

# https://github.com/rstudio/renv/issues/2320
test_that("dependencies(follow = TRUE) scans the files a document reads", {

  renv_tests_scope()
  dir.create("R")

  document <- heredoc('
    ```{r}
    box::use(R/module[get_hi])
    source("R/utils.R")
    get_hi()
    ```
  ')
  writeLines(document, con = "report.qmd")

  module <- heredoc('
    box::use(A[a], helper = ./helper)
  ')
  writeLines(module, con = "R/module.R")

  # this module and the one above import each other
  helper <- heredoc('
    box::use(B)
    box::use(../R/module)
  ')
  writeLines(helper, con = "R/helper.R")

  writeLines("library(C)", con = "R/utils.R")
  writeLines("library(D)", con = "R/unused.R")

  deps <- dependencies("report.qmd")
  expect_setequal(deps$Package, c("box", "rmarkdown"))

  deps <- dependencies("report.qmd", follow = TRUE)
  expect_setequal(deps$Package, c("A", "B", "C", "box", "rmarkdown"))

  sources <- unique(basename(deps$Source[deps$Package %in% c("A", "B", "C")]))
  expect_setequal(sources, c("module.R", "helper.R", "utils.R"))

})

# https://github.com/rstudio/renv/issues/2320
test_that("followed files are looked for beside the file and in the project", {

  renv_tests_scope()
  dir.create("R")
  dir.create("chapters")

  chapter <- heredoc('
    box::use(R/module)
    source("local.inc")
    source("R/utils.R")
    source(here::here("R", "here.R"))
  ')
  writeLines(chapter, con = "chapters/chapter.R")

  writeLines("library(A)", con = "R/module.R")
  writeLines("library(B)", con = "chapters/local.inc")
  writeLines("library(C)", con = "R/utils.R")
  writeLines("library(D)", con = "R/here.R")

  deps <- dependencies("chapters/chapter.R", follow = TRUE)
  expect_setequal(deps$Package, c("A", "B", "C", "D", "box", "here"))

  # 'local.inc' is listed when its directory is scanned, but only scanned
  # because the chapter reads it
  deps <- dependencies("chapters", follow = TRUE, quiet = TRUE)
  expect_setequal(deps$Package, c("A", "B", "C", "D", "box", "here"))

})

# https://github.com/rstudio/renv/issues/2320
test_that("followed box modules are looked for in the box search path", {

  renv_tests_scope()
  dir.create("modules/tools/plots", recursive = TRUE)

  writeLines("box::use(tools/plots, tools/tables)", con = "script.R")
  writeLines("library(A)", con = "modules/tools/plots/__init__.r")

  # '.' is the module in the importing file's directory
  writeLines(c("library(B)", "box::use(tools = .)"), con = "modules/tools/tables.R")
  writeLines("library(C)", con = "modules/tools/__init__.R")

  renv_scope_envvars(R_BOX_PATH = NULL)
  renv_scope_options(box.path = file.path(getwd(), "modules"))
  deps <- dependencies("script.R", follow = TRUE)
  expect_setequal(deps$Package, c("A", "B", "C", "box"))

  renv_scope_options(box.path = NULL)
  renv_scope_envvars(R_BOX_PATH = file.path(getwd(), "modules"))
  deps <- dependencies("script.R", follow = TRUE)
  expect_setequal(deps$Package, c("A", "B", "C", "box"))

})

# https://github.com/rstudio/renv/issues/2320
test_that("files that can't be followed are reported as problems", {

  renv_tests_scope()
  renv_scope_caution(FALSE)

  code <- heredoc('
    library(A)
    source("missing.R")
    box::use(./absent)
    source(path)
    source("https://example.com/script.R")
  ')
  writeLines(code, con = "script.R")

  problems <- NULL
  deps <- withCallingHandlers(
    dependencies("script.R", follow = TRUE, errors = "reported"),
    renv.dependencies.problems = function(cnd) problems <<- cnd$data
  )

  expect_setequal(deps$Package, c("A", "box"))
  expect_length(problems, 2L)
  expect_equal(unique(basename(map_chr(problems, `[[`, "file"))), "script.R")

  messages <- map_chr(problems, function(problem) conditionMessage(problem$error))
  expect_match(messages[[1L]], "missing.R", fixed = TRUE)
  expect_match(messages[[2L]], "absent", fixed = TRUE)

  expect_no_warning(dependencies("script.R", errors = "fatal"))

})

# https://github.com/rstudio/renv/issues/2633
test_that("files in directories that are never scanned aren't followed", {

  renv_tests_scope()
  dir.create("nested/renv", recursive = TRUE)

  writeLines('source("renv/activate.R")', con = ".Rprofile")
  writeLines("library(A)", con = "renv/activate.R")

  writeLines('source("renv/activate.R")', con = "nested/.Rprofile")
  writeLines("library(B)", con = "nested/renv/activate.R")

  script <- heredoc('
    library(C)
    source("R/utils.R")
    source("packrat/init.R")
    source("revdep/check.R")
    source("vendor/library.R")
  ')
  writeLines(script, con = "script.R")

  dir.create("R")
  writeLines("library(D)", con = "R/utils.R")

  dir.create("packrat")
  writeLines("library(F)", con = "packrat/init.R")

  dir.create("revdep")
  writeLines("library(G)", con = "revdep/check.R")

  dir.create("vendor")
  writeLines("library(H)", con = "vendor/library.R")

  expect_setequal(dependencies()$Package, c("C", "D"))

  problems <- NULL
  deps <- withCallingHandlers(
    dependencies(follow = TRUE, errors = "reported"),
    renv.dependencies.problems = function(cnd) problems <<- cnd$data
  )

  expect_setequal(deps$Package, c("C", "D"))
  expect_null(problems)

  # only a directory within the root counts, not one that holds it
  dir.create("renv/project")
  writeLines('source("utils.R")', con = "renv/project/script.R")
  writeLines("library(E)", con = "renv/project/utils.R")

  deps <- dependencies("renv/project/script.R", root = "renv/project", follow = TRUE)
  expect_setequal(deps$Package, "E")

})
