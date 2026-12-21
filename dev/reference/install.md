# Install packages

Install one or more R packages, from a variety of remote sources.
`install()` uses the same machinery as
[`restore()`](https://rstudio.github.io/renv/dev/reference/restore.md)
(i.e. it uses cached packages where possible) but it does not respect
the lockfile, instead installing the latest versions available from
CRAN.

See
[`vignette("package-install")`](https://rstudio.github.io/renv/dev/articles/package-install.md)
for more details.

## Usage

``` r
install(
  packages = NULL,
  ...,
  include = NULL,
  exclude = NULL,
  library = NULL,
  type = NULL,
  rebuild = FALSE,
  repos = NULL,
  prompt = interactive(),
  dependencies = NULL,
  verbose = NULL,
  transactional = NULL,
  lock = FALSE,
  project = NULL
)
```

## Arguments

- packages:

  Either `NULL` (the default) to install all packages required by the
  project, or a character vector of packages to install. renv supports a
  subset of the remotes syntax used for package installation, e.g:

  - `pkg`: install latest version of `pkg` from CRAN.

  - `pkg@version`: install specified version of `pkg` from CRAN.

  - `username/repo`: install package from GitHub.

  - `username/repo@ref`: install from a specific git ref (branch, tag,
    or SHA).

  - `username/repo:subdir`: install from a subdirectory of a GitHub
    repo.

  - `bioc::pkg`: install `pkg` from Bioconductor.

  See <https://remotes.r-lib.org/articles/dependencies.html> and the
  examples below for more details.

  Note that renv deviates from the remotes spec in one important way:
  subdirectories are separated from the repository specification with a
  `:` rather than `/`. For example, to install from the `subdir`
  subdirectory of GitHub package `username/repo`, you would use:

      renv::install("username/repo:subdir")

- ...:

  Unused arguments, reserved for future expansion. If any arguments are
  matched to `...`, renv will signal an error.

- include:

  Packages which should be installed. `include` can occasionally be
  useful when you'd like to call `renv::install()` with no arguments,
  but restrict package installation to only some subset of dependencies
  in the project.

- exclude:

  Packages which should not be installed. `exclude` is useful when using
  `renv::install()` to install all dependencies in a project, except for
  a specific set of packages. An excluded package is also left out when
  it is an optional dependency of a package being installed, e.g. a
  package in `Suggests` that the `dependencies` argument would otherwise
  install. A package which is required by a package being installed (in
  its `Depends`, `Imports` or `LinkingTo`) is installed even when it is
  excluded.

- library:

  The R library to be used. When `NULL`, the active project library will
  be used instead.

- type:

  The type of package to install ("source" or "binary"). Defaults to the
  value of `getOption("pkgType")`.

- rebuild:

  Force packages to be rebuilt, thereby bypassing any installed versions
  of the package available in the cache? This can either be a boolean
  (indicating that all installed packages should be rebuilt), or a
  vector of package names indicating which packages should be rebuilt.

- repos:

  The repositories to use when restoring packages installed from CRAN or
  a CRAN-like repository. By default, the repositories recorded in the
  lockfile will be used, ensuring that (e.g.) CRAN packages are
  re-installed from the same CRAN mirror.

  Use `repos = getOption("repos")` to override with the repositories set
  in the current session, or see the `repos.override` option in
  [config](https://rstudio.github.io/renv/dev/reference/config.md) for
  an alternate way override.

- prompt:

  Boolean; prompt the user before taking any action? For backwards
  compatibility, `confirm` is accepted as an alias for `prompt`.

- dependencies:

  A vector of DESCRIPTION field names that should be used for package
  dependency resolution. When `NULL` (the default), the value of
  `renv::settings$package.dependency.fields` is used. The aliases
  "strong", "most", and "all" are also supported. See
  [`tools::package_dependencies()`](https://rdrr.io/r/tools/package_dependencies.html)
  for more details.

- verbose:

  Boolean; report output from `R CMD build` and `R CMD INSTALL` during
  installation? When `NULL` (the default), the value of
  `config$install.verbose()` will be used. When `FALSE`, installation
  output will be emitted only if a package fails to install.

- transactional:

  Whether or not to use a 'transactional' package installation. See
  **Transactional Restore** in
  [`restore()`](https://rstudio.github.io/renv/dev/reference/restore.md)
  for more details. When `NULL` (the default), the value of the
  `install.transactional`
  [`config`](https://rstudio.github.io/renv/dev/reference/config.md)
  option will be used.

- lock:

  Boolean; update the `renv.lock` lockfile after the successful
  installation of the requested packages?

- project:

  The project directory. If `NULL`, then the active project will be
  used. If no project is currently active, then the current working
  directory is used instead.

## Value

A named list of package records which were installed by renv.

## Missing dependencies

If renv can't determine a binary package's dependencies while planning
an installation, it may install the binary without the packages it
needs. To have renv read the dependencies from the archive, download it
and pass its path to `install()`.

For R-Forge, include the repository in `repos` so renv can find the
package while resolving dependencies.

    repos <- c(getOption("repos"), "R-Forge" = "https://R-Forge.R-project.org")
    renv::install("R-Forge::mypkg", repos = repos)

## `Remotes`

`install()` (called without arguments) will respect the `Remotes` field
of the `DESCRIPTION` file (if present). This allows you to specify
places to install a package other than the latest version from CRAN. See
<https://remotes.r-lib.org/articles/dependencies.html> for details.

Remotes can optionally be prefixed with a package name and `=`, to
explicitly associate a package name with a remote specification. For
example:

    Remotes: mypkg=user/repo

This is most useful when the package name cannot be inferred from the
remote (e.g. when the repository name differs from the package name).

## Bioconductor

Packages from Bioconductor can be installed by using the `bioc::`
prefix. For example,

    renv::install("bioc::Biobase")

will install the latest-available version of Biobase from Bioconductor.

A package requested by name alone, such as `"Biobase"`, or needed by
another package, is also installed from Bioconductor when neither the
active repositories nor the cellar provide it but Bioconductor does.
Bioconductor is then used for the rest of that installation, as it would
be for `"bioc::Biobase"`. Set the `bioconductor.enabled` project setting
to `FALSE` to turn this off; see
[settings](https://rstudio.github.io/renv/dev/reference/settings.md) for
details.

renv includes a list of the packages in each Bioconductor release, from
3.8 to the newest release when renv was built, and uses it to tell that
Bioconductor doesn't have a package without installing BiocManager. The
list is used when the Bioconductor release can be told without
BiocManager: from the `bioconductor.version` project setting, an
installed BiocVersion package, or the version of R, when that version of
R will have no more Bioconductor releases.

renv depends on BiocManager for the installation of packages from
Bioconductor. If BiocManager is not available, renv will attempt to
automatically install it before fulfilling the installation request.

## Examples

``` r
if (FALSE) { # \dontrun{

# install the latest version of 'digest'
renv::install("digest")

# install an old version of 'digest' (using archives)
renv::install("digest@0.6.18")

# install 'digest' from GitHub (latest dev. version)
renv::install("eddelbuettel/digest")

# install a package from GitHub, using specific commit
renv::install("eddelbuettel/digest@df55b00bff33e945246eff2586717452e635032f")

# install a package from Bioconductor
# (note: requires the BiocManager package)
renv::install("bioc::Biobase")

# install a package from a subdirectory of a GitHub repo
renv::install("username/repo:subdir")

# install a package, specifying path explicitly
renv::install("~/path/to/package")

# install packages as declared in the project DESCRIPTION file
renv::install()

} # }
```
