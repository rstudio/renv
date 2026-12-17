# Package sources

``` r

library(renv)
```

## Package sources

renv uses an installed package’s `DESCRIPTION` file to infer its source.
For example, packages installed from the CRAN repositories typically
have the field:

``` sh
Repository: CRAN
```

set, and renv takes this as a signal that the package was retrieved from
CRAN.

### Inferring package sources

The following fields are checked, in order, when inferring a package’s
source:

1.  The `RemoteType` field; typically written for packages installed by
    the devtools, remotes and pak packages,

2.  The `Repository` field; for example, packages retrieved from CRAN
    will typically have the `Repository: CRAN` field,

3.  The `biocViews` field; typically present for packages installed from
    the Bioconductor repositories,

As a fallback, if renv is unable to determine a package’s source from
the `DESCRIPTION` file directly, but a package of the same name is
available in the active R repositories (as specified in
`getOption("repos")`), then the package will be treated as though it was
installed from an R package repository.

If all of the above methods fail, renv will finally check for a package
available from the *cellar*. The package cellar is typically used as an
escape hatch, for packages which do not have a well-defined remote
source, or for packages which might not be remotely accessible from your
machine.

### Unknown sources

If renv is unable to infer a package’s source, it will inform you during
[`renv::snapshot()`](https://rstudio.github.io/renv/dev/reference/snapshot.md)
– for example, if we attempted to snapshot a package called `skeleton`
with no known source:

``` r
> renv::snapshot()
The following package(s) were installed from an unknown source:

        skeleton

renv may be unable to restore these packages in the future.
Consider reinstalling these packages from a known source (e.g. CRAN).

Do you want to proceed? [y/N]:
```

While you can still create a lockfile with such packages,
[`restore()`](https://rstudio.github.io/renv/dev/reference/restore.md)
will likely fail unless you can ensure this package is installed through
some other mechanism.

### Custom R package repositories

Custom and local R package repositories are supported as well. The only
requirement is that these repositories are set as part of the `repos` R
option, and that these repositories are named. For example, you might
use:

``` r

repos <- c(CRAN = "https://cloud.r-project.org", WORK = "https://work.example.org")
options(repos = repos)
```

to tell renv to work with both the official CRAN package repository, as
well as a package repository you have hosted and set up in your work
environment.

#### Repository snapshots

If you use [Posit Package Manager](https://packagemanager.posit.co/),
you can use
[`renv::checkout()`](https://rstudio.github.io/renv/dev/reference/checkout.md)
to switch your project to a specific snapshot date. This installs the
versions of all packages that were available on that date:

``` r

# use packages as they were on 2024-01-15
renv::checkout(date = "2024-01-15")
```

You can also generate a lockfile from a snapshot date without installing
anything, by using `actions = "snapshot"`:

``` r

renv::checkout(date = "2024-01-15", actions = "snapshot")
```

See
[`?renv::checkout`](https://rstudio.github.io/renv/dev/reference/checkout.md)
for more details.

### Bioconductor

renv has been designed to work together as seamlessly as possible with
the [Bioconductor](https://bioconductor.org/) project. This vignette
outlines some of the extra steps that may be required when using renv
with packages obtained from Bioconductor.

### Initializing a project

To initialize renv in a project using Bioconductor, you can pass the
`bioconductor` argument to
[`renv::init()`](https://rstudio.github.io/renv/dev/reference/init.md):

``` r

# use the latest-available Bioconductor release
renv::init(bioconductor = TRUE)

# use a specific version of Bioconductor
renv::init(bioconductor = "3.20")
```

This will tell renv to activate the appropriate Bioconductor
repositories, and to use those repositories when attempting to restore
packages.

#### Bioconductor releases

Bioconductor prepares different versions of its package repositories,
for use with different versions of R. The version of Bioconductor used
within a particular renv project is stored both as a project setting,
and also within the project lockfile. This allows you to “lock” a
particular project to a particular Bioconductor release, even as new
Bioconductor releases are made available for newer versions of R.

To set the version of Bioconductor used in a project, you can use:

``` r

renv::settings$bioconductor.version("3.20")
```

If you later choose to upgrade R, you may need to upgrade the version of
Bioconductor used as well.

#### Bioconductor mirrors

renv does not hard-code the Bioconductor repository URLs. Instead, it
asks `BiocManager` for the repositories associated with the active
Bioconductor release, and `BiocManager` in turn honors the `BioC_mirror`
option (`getOption("BioC_mirror")`). This means a mirror – for example,
one provided by [Posit Package Manager](https://docs.posit.co/rspm/) –
is used automatically, provided it has been configured in the session.

There are two different options that influence the repositories renv
uses, and they operate at different levels:

- `BioC_mirror` sets the **base URL** of the mirror (for example,
  `options(BioC_mirror = "https://my.ppm.example/bioconductor")`). renv
  still asks `BiocManager` to expand this into the full set of
  repositories for the project’s Bioconductor release, so the version
  you have pinned with `bioconductor.version` continues to apply. This
  is the right option to reach for when you simply want to point renv at
  a different mirror.

- `renv.bioconductor.repos` sets the **fully-expanded, named repository
  vector** directly (for example,
  `options(renv.bioconductor.repos = c(BioCsoft = "...", BioCann = "..."))`).
  When this option is set, renv uses it verbatim and skips
  `BiocManager`, `BioC_mirror`, and its own release inference entirely –
  so you become responsible for ensuring those URLs (including the
  Bioconductor release encoded in them) are correct. Reach for this only
  when you need to fully override what renv would otherwise compute.

If you use a Bioconductor mirror and want that choice to be
reproducible, you have a couple of options:

- Set `BioC_mirror` (or, if you need a full override,
  `renv.bioconductor.repos`) in your project’s `.Rprofile`, so that it
  is configured whenever the project is loaded; or

- Use a CRAN-like repository that also serves Bioconductor packages –
  for example, a Posit Package Manager “R repository”. Because these
  repositories are part of the normal `repos` option, renv records them
  in the lockfile (under `R$Repositories`) and restores them
  automatically, with no extra configuration required.

#### Disabling Bioconductor

By default, renv treats a package tagged with a `biocViews` field (and
stamped with Bioconductor provenance) as coming from Bioconductor. Some
CRAN packages also declare `biocViews`, and a CRAN-like repository (such
as a Posit Package Manager “R repository”) might serve Bioconductor
packages alongside CRAN packages. In these cases renv uses the
`Repository` field to decide where a package was obtained, so such
packages are recorded as ordinary repository packages.

If you would like to opt a project out of Bioconductor entirely – so
that renv never infers a Bioconductor source, activates the Bioconductor
repositories, or records a Bioconductor release in the lockfile – you
can disable it with:

``` r

renv::settings$bioconductor.enabled(FALSE)
```

### The package cellar

In some cases, your project may depend on R packages which are not
available from any external source, or that external source may not be
accessible from the machine calling
[`renv::restore()`](https://rstudio.github.io/renv/dev/reference/restore.md).
To help accommodate these scenarios, renv allows you to prepare a
package “cellar”, to be used as an ad-hoc repository of packages during
restore. This allows you to provide package tarballs that can be used to
restore packages which cannot be retrieved from any other source.

The environment variable `RENV_PATHS_CELLAR` can be used to customize
the package cellar location. It should point to a directory containing
package binaries and sources, with a structure of the form:

- `${RENV_PATHS_CELLAR}/<package>_<version>.tar.gz`; or
- `${RENV_PATHS_CELLAR}/<package>/<package>_<version>.tar.gz`

Alternatively, you can also use a project-local cellar by placing your
packages within a folder located at `<project>/renv/cellar`. Note that
this folder does not exist by default; you must create it to opt-in.

- `<project>/renv/cellar/<package>_<version>.tar.gz`; or
- `<project>/renv/cellar/<package>/<package>_<version>.tar.gz`

As an example, if your project depended on a package `skeleton 1.0.0`,
you could place a tarball for this package in one of the following
locations:

- `${RENV_PATHS_CELLAR}/skeleton_1.0.0.tar.gz`
- `${RENV_PATHS_CELLAR}/skeleton/skeleton_1.0.0.tar.gz`
- `<project>/renv/cellar/skeleton_1.0.0.tar.gz`; or
- `<project>/renv/cellar/skeleton/skeleton_1.0.0.tar.gz`

Once this is done, renv will consult these directories during future
attempts to restore your packages.

You can install a package from the cellar like any other package,
i.e. `renv::install("skeleton")`.

The cellar is a fallback, and does not compete with your package
repositories for the newest version of a package. When a package is
requested without a version, as in `renv::install("skeleton")` or
[`renv::update()`](https://rstudio.github.io/renv/dev/reference/update.md),
renv looks in your package repositories, and consults the cellar only
when none of them has the package. To install a version that only the
cellar has, ask for that version, as in
`renv::install("skeleton@1.0.0")`. The cellar is also used for a version
that another package requires, such as `skeleton (>= 1.0.0)`, when your
package repositories do not have one. And when your package repositories
have a version only as a source package, a binary package of that same
version in the cellar is used instead.

Unless pak is enabled,
[`renv::update()`](https://rstudio.github.io/renv/dev/reference/update.md)
looks only in the cellar for a newer version of a package that was
installed from the cellar.

During restore, if a compatible package is located within the cellar,
that copy of the package will be preferred even if that package might
otherwise be accessible from its associated remote source. For example,
if `skeleton 1.0.0` was also available on CRAN,
[`renv::restore()`](https://rstudio.github.io/renv/dev/reference/restore.md)
would still use the tarball available in the cellar rather than the
version available from CRAN. A package in the cellar is expected to be
the same package as any other copy of that version (see the cache
section of
[`vignette("package-install")`](https://rstudio.github.io/renv/dev/articles/package-install.md)).
To park a modified build there, give it a version of its own.

If you want to see what paths renv is using for the cellar, you can use:

``` r

renv:::renv_paths_cellar()
```

See [`?paths`](https://rstudio.github.io/renv/dev/reference/paths.md)
for more details.

#### Explicit sources

You can also provide explicit source paths in the lockfile if desired.
This is most useful if you are building an renv lockfile “by hand”, or
need to tweak an existing lockfile to point at a separate package for
installation. For example, you could have a package record in
`renv.lock` of the form:

``` json
{
  "Package": "skeleton",
  "Version": "1.0.1",
  "Source": "/mnt/r/pkg/skeleton_1.0.1.tar.gz"
}
```

Packages should have the following extensions, depending on whether the
archive contains a binary copy of the package or the package sources:

| **Platform** | **Binary** | **Sources** |
|--------------|------------|-------------|
| Windows      | `.zip`     | `.tar.gz`   |
| macOS        | `.tgz`     | `.tar.gz`   |
| Linux        | `.tar.gz`  | `.tar.gz`   |

Note that on Linux, both binaries and sources should have the `.tar.gz`
extension, but R and renv will handle this as appropriate during
installation.

### ABI compatibility

ABI compatibility issues can arise if different packages were built
against different versions of a shared dependency. For example, one
package may have been built against Rcpp 1.0.6, and another package
might have been built against Rcpp 1.0.7. However, because only one
version of the Rcpp package can be loaded at a time within an R session,
mixing of these two packages might cause issues either on load or at
runtime depending on the version of Rcpp available.

It’s worth emphasizing that this is not Rcpp’s fault; a package built
against Rcpp 1.0.7 would reasonably expect newer APIs made available by
that version of the package would be available at runtime, and that
contract would be violated if an older version of Rcpp were installed in
the project library. The challenge for renv is that this build-time
dependency is not clearly communicated to renv; in general, it is not
possible to know what packages (and their versions) a particular package
was built against.

### Build-time dependencies

R packages might occasionally (and unintentionally) take a build-time
dependency on another R package – for example, a package with the code:

``` r

# please don't do this!
`%>%` <- magrittr::`%>%`
```

would take the version of `%>%` that was available from the version of
magrittr that was available at *build* time, not the one available at
*run* time. This could be problematic if, for example, an update to the
magrittr package changed in a way that made old definitions of `%>%`
incompatible with newer internal functions.

In general, it is a mistake for packages to take a build-time dependency
on exported objects from another package; rather, such objects should be
imported at runtime (using e.g. `importFrom()` in the package
`NAMESPACE` file).
