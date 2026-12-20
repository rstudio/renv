# Find R package dependencies in a project

`dependencies()` will scan files within your project, looking for R
files and the packages used within those R files. This is done primarily
by parsing the code and looking for calls of the form
[`library(package)`](https://rdrr.io/r/base/library.html),
[`require(package)`](https://rdrr.io/r/base/library.html),
[`requireNamespace("package")`](https://rdrr.io/r/base/ns-load.html),
and `package::method()`. renv also supports package loading with
[box](https://cran.r-project.org/package=box) (`box::use(...)`) and
[pacman](https://cran.r-project.org/package=pacman)
(`pacman::p_load(...)`), as well as dependency checks of the form
`rlang::check_installed("package")` and
`rlang::is_installed("package")`.

For R package projects, `renv` will also detect dependencies expressed
in the `DESCRIPTION` file. For projects using Python, R dependencies
within the R code chunks of your project's `.ipynb` files will also be
used.

Note that the
[`rmarkdown`](https://pkgs.rstudio.com/rmarkdown/reference/rmarkdown-package.html)
package is required in order to scan dependencies in R Markdown files.

## Usage

``` r
dependencies(
  path = getwd(),
  root = NULL,
  ...,
  quiet = NULL,
  progress = TRUE,
  errors = c("reported", "fatal", "ignored"),
  dev = FALSE,
  follow = FALSE
)
```

## Arguments

- path:

  The path to a `.R`, `.Rmd`, `.qmd`, `DESCRIPTION`, a directory
  containing such files, or an R function. The default uses all files
  found within the current working directory and its children.

- root:

  The root directory to be used for dependency discovery. Defaults to
  the active project directory. You may need to set this explicitly to
  ensure that your project's `.renvignore`s (if any) are properly
  handled.

- ...:

  Unused arguments, reserved for future expansion. If any arguments are
  matched to `...`, renv will signal an error.

- quiet:

  Boolean; be quiet while checking for dependencies? Setting
  `quiet = TRUE` is equivalent to setting `progress = FALSE` and
  `errors = "ignored"`, and overrides those options when not `NULL`.

- progress:

  Boolean; report progress output while enumerating dependencies?

- errors:

  How should errors that occur during dependency enumeration be handled?

  - `"reported"` (the default): errors are reported to the user, but
    otherwise ignored.

  - `"fatal"`: errors are fatal and stop execution.

  - `"ignored"`: errors are ignored and not reported to the user.

- dev:

  Boolean; include development dependencies? These packages are
  typically required when developing the project, but not when running
  it (i.e. you want them installed when humans are working on the
  project but not when computers are deploying it).

  Development dependencies include packages listed in the `Suggests`
  field of a `DESCRIPTION` found in the project root, and roxygen2 or
  devtools if their use is implied by other project metadata. They also
  include packages used in `~/.Rprofile` if `config$user.profile()` is
  `TRUE`.

- follow:

  Boolean; also scan the files that the scanned files read with
  [`source()`](https://rdrr.io/r/base/source.html) or import with
  `box::use()`? See **Following files** for more details.

## Value

An R `data.frame` of discovered dependencies, mapping package names to
the files in which they were discovered. Note that the `Package` field
might name a package remote, rather than just a plain package name.

## Missing dependencies

`dependencies()` uses static analysis to determine which packages are
used by your project. This means that it inspects, but doesn't run, the
R code in your project. Static analysis generally works well, but is not
100% reliable in detecting the packages required by your project. For
example, `renv` is unable to detect this kind of usage:

    for (package in c("dplyr", "ggplot2")) {
      library(package, character.only = TRUE)
    }

It also can't generally tell if one of the packages you use, uses one of
its suggested packages. For example, the `tidyr::separate_wider_delim()`
function requires the `stringr` package, but `stringr` is only
suggested, not required, by `tidyr`.

For a small number of common cases, renv infers these indirect
dependencies from the functions you call. For example, `dplyr` loads
`dbplyr` when you call `tbl()` or `copy_to()` on a database connection,
so renv treats a call to either function as a use of `dbplyr`. The same
goes for functions that call `dplyr::tbl()` for you:
`duckdb::tbl_file()`, `duckdb::tbl_function()`, `duckdb::tbl_query()`
and `arrow::to_duckdb()`. `arrow::to_duckdb()` also opens a `duckdb`
connection, so a call to it is a use of `duckdb` too. renv can't see a
call that is made indirectly, as in `lapply(connections, dplyr::tbl)`;
in that case, you'll need to declare `dbplyr` yourself.

These rules can be changed with the `renv.dependencies.database` R
option, which maps a package to some of its functions, and each function
to the packages a call to it implies. Your entries replace renv's, and
an entry set to `NULL` removes renv's rule. For example, to stop
inferring `dbplyr` from calls to `dplyr::tbl()` and `dplyr::copy_to()`:

    options(renv.dependencies.database = list(
      dplyr = list(tbl = NULL, copy_to = NULL)
    ))

You can also tell renv that a combination of packages implies another,
with the `renv.dependencies.implied` R option. For example, to infer
`dbplyr` whenever a project uses `dplyr` together with `DBI` or `odbc`:

    options(renv.dependencies.implied = list(
      dbplyr = list(all = "dplyr", any = c("DBI", "odbc"))
    ))

A package inferred from such a rule doesn't come from any one file, so
it has `NA` in the `Source` column, and it's a development dependency
when the rule is only met by counting development dependencies. If one
of your files uses the package directly (for example, with
[`library(dbplyr)`](https://dbplyr.tidyverse.org/)), it's reported with
that file as its `Source` instead, like any other dependency.

If you find that renv's dependency discovery misses one or more packages
that you actually use in your project, one escape hatch is to include a
file called `_dependencies.R` that includes straightforward library
calls:

    library(dplyr)
    library(ggplot2)
    library(stringr)

## Ignoring files

By default, renv will read your project's `.gitignore`s (if present) to
determine whether certain files or folders should be included when
traversing directories. If preferred, you can also create a
`.renvignore` file (with entries of the same format as a standard
`.gitignore` file) to tell renv which files to ignore within a
directory. If both `.renvignore` and `.gitignore` exist within a folder,
the `.renvignore` will be used in lieu of the `.gitignore`.

See <https://git-scm.com/docs/gitignore> for documentation on the
`.gitignore` format. Some simple examples here:

    # ignore all R Markdown files
    *.Rmd

    # ignore all data folders
    data/

    # ignore only data folders from the root of the project
    /data/

Using ignore files is important if your project contains a large number
of files; for example, if you have a `data/` directory containing many
text files.

### Profile-specific Ignore Rules

Profile-specific sections are also supported in `.renvignore` files.
These sections are marked with a comment header of the form `#| <code>`,
where `<code>` is R code that indicates if this section of the
`.renvignore` should apply. The `profile` variable is set to the same
value as the current profile, or `"default"` if the default profile (no
profile) is selected. See
[`vignette("profiles", package = "renv")`](https://rstudio.github.io/renv/dev/articles/profiles.md)
for more information on profiles.

    # ignore all directories by default
    */

    #| profile == "default"
    !default

    #| profile == "extra"
    !extra

Note that the first section in a `.renvignore` file implicitly applies
to all profiles.

## Following files

Each file is scanned on its own: renv doesn't look into the files that a
file reads with [`source()`](https://rdrr.io/r/base/source.html), or
imports as a [box](https://cran.r-project.org/package=box) module. That
makes no difference when a whole project is scanned, since those files
are normally part of the project and so are scanned as well. It does
when only some files are scanned; for example, to find the packages
needed to render one document. In that case, use `follow = TRUE` to also
scan:

- files read with [`source()`](https://rdrr.io/r/base/source.html), when
  the path is written as a string, or is built from strings with
  [`here::here()`](https://here.r-lib.org/reference/here.html);

- modules imported with `box::use()`, as in `box::use(./module)` and
  `box::use(path/to/module)`;

and, in turn, the files that those files read.

Because your code isn't run, renv can't know which directory a relative
path will be read from, and so it looks in the places such files are
normally found. A path given to
[`source()`](https://rdrr.io/r/base/source.html) is looked for in the
directory of the file that uses it, and then in the project root. A box
module is looked for in the box search path (the `R_BOX_PATH`
environment variable, or the `box.path` option), then in the directory
of the file that imports it, and then in the project root; a module
whose name starts with `./` or `../` is only looked for relative to the
file that imports it. A file that can't be found is reported as a
problem; see **Errors** below.

A file found this way is scanned even if a `.renvignore` file would
otherwise exclude it. The exception is a file in one of the directories
that renv never scans (`packrat`, `renv`, `revdep` and `vendor`), such
as the `renv/activate.R` script that a project's `.Rprofile` reads:
those files aren't your project's code, and the packages they use aren't
dependencies of your project. Only such directories below the project
root count; when there is no project root, the directory of the file
doing the reading stands in for it. Your user profile (`~/.Rprofile`, or
the file named by `R_PROFILE_USER`) isn't followed either, nor are the
files it reads: only `config$user.profile()` decides whether the
packages it uses are dependencies (see `dev`).

## Errors

renv's attempts to enumerate package dependencies in your project can
fail – most commonly, because of failures when attempting to parse your
R code. You can use the `errors` argument to suppress these problems,
but a more robust solution is tell renv not to look at the problematic
code. As well as using `.renvignore`, as described above, you can also
suppress errors discovered within individual `.Rmd` chunks by including
`renv.ignore=TRUE` in the chunk header. For example:

    ```{r chunk-label, renv.ignore=TRUE}
    # code in this chunk will be ignored by renv
    ```

Similarly, if you'd like renv to parse a chunk that is otherwise ignored
(e.g. because it has `eval=FALSE` as a chunk header), you can set:

    ```{r chunk-label, eval=FALSE, renv.ignore=FALSE}
    # code in this chunk will _not_ be ignored
    ```

## Development dependencies

renv has some support for distinguishing between development and
run-time dependencies. For example, your Shiny app might rely on
[ggplot2](https://ggplot2.tidyverse.org) (a run-time dependency) but
while you use [usethis](https://usethis.r-lib.org) during development,
your app doesn't need it to run (i.e. it's only a development
dependency).

You can record development dependencies by listing them in the
`Suggests` field of your project's `DESCRIPTION` file. Development
dependencies will be installed by
[`install()`](https://rstudio.github.io/renv/dev/reference/install.md)
(when called without arguments) but will not be tracked in the project
snapshot. If you need greater control, you can also try project profiles
as discussed in
[`vignette("profiles")`](https://rstudio.github.io/renv/dev/articles/profiles.md).

## Examples

``` r
if (FALSE) { # \dontrun{

# find R package dependencies in the current directory
renv::dependencies()

} # }
```
