# Project settings

Define project-local settings that can be used to adjust the behavior of
renv with your particular project.

- Get the current value of a setting with (e.g.)
  `settings$snapshot.type()`

- Set current value of a setting with (e.g.)
  `settings$snapshot.type("explicit")`.

Settings are automatically persisted across project sessions by writing
to `renv/settings.json`. You can also edit this file by hand, but you'll
need to restart the session for those changes to take effect.

### `bioconductor.enabled`

Should renv use Bioconductor with this project? When enabled (the
default), renv will infer that packages tagged with a `biocViews` field
(and stamped with Bioconductor provenance) come from Bioconductor,
activate the Bioconductor repositories when required, and record the
Bioconductor release in the lockfile. Set this to `FALSE` for projects
that should be treated as repository-only – for example, when all
packages (including any that happen to carry a `biocViews` field) are
served from a single CRAN-like repository such as a Posit Package
Manager "R repository". When disabled, renv will never infer a
Bioconductor source, activate Bioconductor repositories, or write a
Bioconductor entry into the lockfile.

### `bioconductor.version`

The Bioconductor version to be used with this project. Use this if you'd
like to lock the version of Bioconductor used on a per-project basis.
When unset, renv will try to infer the appropriate Bioconductor release
using the BiocVersion package if installed; if not, renv uses
[`BiocManager::version()`](https://bioconductor.github.io/BiocManager/reference/version.html)
to infer the appropriate Bioconductor version.

### `external.libraries`

A vector of library paths, to be used in addition to the project's own
private library. This can be useful if you have a package available for
use in some system library, but for some reason renv is not able to
install that package (e.g. sources or binaries for that package are not
publicly available, or you have been unable to orchestrate the
pre-requisites for installing some packages from source on your
machine).

### `lockfile.sanitize`

Should renv sanitize repository URLs when writing the lockfile? When
`TRUE`, embedded credentials are stripped from URLs (e.g.
`https://user:token@host/path` becomes `https://host/path`) to prevent
accidental credential leakage. Set this to `FALSE` if your repository
URLs contain credentials required for
[restore](https://rstudio.github.io/renv/dev/reference/restore.md) to
function correctly.

### `ignored.packages`

A vector of packages, which should be ignored when attempting to
snapshot the project's private library. Note that if a package has
already been added to the lockfile, that entry in the lockfile will not
be ignored.

### `package.dependency.fields`

When installing a package with
[`install()`](https://rstudio.github.io/renv/dev/reference/install.md),
what `DESCRIPTION` fields should be used to determine that package's
dependencies? The default uses `c("Imports", "Depends", "LinkingTo")`,
but if you also want to install `Suggests` dependencies for a package,
you can set this to `c("Imports", "Depends", "LinkingTo", "Suggests")`.

### `ppm.enabled`

Enable [Posit Package Manager](https://packagemanager.posit.co/)
integration in this project? When `TRUE`, renv will attempt to transform
repository URLs used by PPM into binary URLs as appropriate for the
current Linux platform. Set this to `FALSE` if you'd like to continue
using source-only PPM URLs, or if you find that renv is improperly
transforming your repository URLs. You can still set and use PPM
repositories with this option disabled; it only controls whether renv
tries to transform source repository URLs into binary URLs on your
behalf. The same is done for [r-universe](https://r-universe.dev/)
repositories, which also provide binary packages for Linux.

### `ppm.ignored.urls`

When [Posit Package Manager](https://packagemanager.posit.co/)
integration is enabled, `renv` will attempt to transform source
repository URLs into binary repository URLs. This setting can be used if
you'd like to avoid this transformation with some subset of repository
URLs.

### `r.version`

The version of R to encode within the lockfile. This can be set as a
project-specific option if you'd like to allow multiple users to use the
same renv project with different versions of R. renv will still warn the
user if the major + minor version of R used in a project does not match
what is encoded in the lockfile.

### `snapshot.type`

The type of snapshot to perform by default. See
[snapshot](https://rstudio.github.io/renv/dev/reference/snapshot.md) for
more details.

### `snapshot.dev`

Whether to include development dependencies by default when calling
[`renv::snapshot()`](https://rstudio.github.io/renv/dev/reference/snapshot.md)
or
[`renv::status()`](https://rstudio.github.io/renv/dev/reference/status.md).
When `TRUE`, development dependencies (e.g., packages listed in
`Suggests` or development tools like `devtools`) will be included.
Defaults to `FALSE`.

### `update.filter`

Limits the updates that
[`update()`](https://rstudio.github.io/renv/dev/reference/update.md)
will install. Set this to `"binary"` in a project shared between
platforms, and a package is only updated once the project's package
repositories have a binary of its new version for Windows and for macOS,
whichever platform
[`update()`](https://rstudio.github.io/renv/dev/reference/update.md) is
run on, Linux included. The binaries checked are those that CRAN builds
for the version of R in use. A package only waits for a binary when one
of the project's package repositories has that binary for some version
of the package. So a package from a repository without binaries is not
held back, even when the project's other repositories (Bioconductor's,
for example) have binaries of their own packages.

To wait for other binaries, use binary package types in place of
`"binary"`. For example, with
`c("win.binary", "mac.binary.big-sur-arm64")`, a package is only updated
once binaries of its new version are available for Windows, and for
macOS on Apple silicon. Unlike with `"binary"`, a package waits for
these even when no repository has a binary of any version of it. Use
`.Platform$pkgType` to find the type used by a build of R; note that it
can change between releases of R.

A package is not held back when its new version has no compiled code, as
it can then be installed from source anywhere, or for a type whose
operating system the package does not support. An update that requires a
newer version of a held-back package than the one installed is held back
as well, even an update from another source, such as GitHub. Packages
that are held back are reported by
[`update()`](https://rstudio.github.io/renv/dev/reference/update.md),
and can still be updated by naming them in a call to
[`install()`](https://rstudio.github.io/renv/dev/reference/install.md).

Some of this is only known once
[`update()`](https://rstudio.github.io/renv/dev/reference/update.md) has
resolved the updates: the requirements of a package that an update adds,
the versions that the project's own `DESCRIPTION` file asks for, and the
binaries in a repository that an update activates, such as
Bioconductor's. When resolving selects a version that is held back,
[`update()`](https://rstudio.github.io/renv/dev/reference/update.md)
stops before installing any of the updates. To install the other updates
in the meantime, leave out the update that leads to that version with
`renv::update(exclude = <...>)`.

Only packages updated from package repositories wait for binaries, and
not packages that an update needs but that are not yet installed. It is
not used when pak is enabled. By default, no filter is set, and
[`update()`](https://rstudio.github.io/renv/dev/reference/update.md)
does not wait for binaries.

### `use.cache`

Enable the renv package cache with this project. When active, renv will
install packages into a global cache, and link packages from the cache
into your renv projects as appropriate. This can greatly save on disk
space and install time when for R packages which are used across
multiple projects in the same environment.

### `vcs.manage.ignores`

Should renv attempt to manage the version control system's ignore files
(e.g. `.gitignore`) within this project? Set this to `FALSE` if you'd
prefer to take control. Note that if this setting is enabled, you will
need to manually ensure internal data in the project's `renv/` folder is
explicitly ignored.

### `vcs.ignore.cellar`

Set whether packages within a project-local package cellar are excluded
from version control. See
[`vignette("package-sources", package = "renv")`](https://rstudio.github.io/renv/dev/articles/package-sources.md)
for more information.

### `vcs.ignore.library`

Set whether the renv project library is excluded from version control.

### `vcs.ignore.local`

Set whether renv project-specific local sources are excluded from
version control.

## Usage

``` r
settings
```

## Value

A named list of renv settings.

## Defaults

You can change the default values of these settings for newly-created
renv projects by setting R options for `renv.settings` or
`renv.settings.<name>`. For example:

    options(renv.settings = list(snapshot.type = "all"))
    options(renv.settings.snapshot.type = "all")

If both of the `renv.settings` and `renv.settings.<name>` options are
set for a particular key, the option associated with
`renv.settings.<name>` is used instead. We recommend setting these in an
appropriate startup profile, e.g. `~/.Rprofile` or similar.

## Examples

``` r

if (FALSE) { # \dontrun{

# view currently-ignored packaged
renv::settings$ignored.packages()

# ignore a set of packages
renv::settings$ignored.packages("devtools", persist = FALSE)

} # }
```
