# Using renv with continuous integration

When building, deploying, or testing an renv-using project with
continuous integration (CI) systems (e.g. [GitHub
Actions](https://github.com/features/actions), [GitLab
CI](https://about.gitlab.com/solutions/continuous-integration/), and
others) you need some way to tell the CI system to use renv to restore
the same packages that you’re using locally.

The general idea is:

1.  Call
    [`renv::snapshot()`](https://rstudio.github.io/renv/dev/reference/snapshot.md)
    on your local machine to generate `renv.lock`.

2.  Call
    [`renv::restore()`](https://rstudio.github.io/renv/dev/reference/restore.md)
    on your CI service to restore the project library from `renv.lock`.

3.  Cache the project library and global renv cache on the CI service.

For package development, you can also [check against current
dependencies](#checking-an-r-package-against-current-dependencies).

## GitHub actions

Here, we describe two common approaches for integrating renv with a
[GitHub Actions](https://github.com/features/actions) workflow:

- Use the `r-lib/setup-renv` action.
- Use GitHub’s built-in cache action together with existing renv
  functionality;

### Using r-lib/actions/setup-renv

The r-lib organization offers some actions for R users, and among them a
[`setup-renv`](https://github.com/r-lib/actions/tree/v2-branch/setup-renv)
action is provided for projects using renv. To use this action, you can
add the following steps to your workflow:

``` yaml
steps:
- uses: actions/checkout@v5
- uses: r-lib/actions/setup-r@v2
- uses: r-lib/actions/setup-renv@v2
```

Using these steps will automatically perform the following actions:

- renv will be installed, via `install.packages("renv")`,
- renv will be configured to use the GitHub cache,
- If provided via a `with: profile:` key, that renv profile will be
  activated,
- The project will be restored via
  [`renv::restore()`](https://rstudio.github.io/renv/dev/reference/restore.md).

After this, any steps using R will use the active renv project by
default.

### Using the GitHub Actions Cache with renv

When using renv in your own custom GitHub action workflow, there are two
main requirements:

1.  Cache any packages installed by renv across runs,
2.  Use
    [`renv::restore()`](https://rstudio.github.io/renv/dev/reference/restore.md)
    to restore packages using this cache to speed up installation

As an example, these steps might look like:

``` yaml
env:
  RENV_PATHS_ROOT: ~/.cache/R/renv

steps:

- name: Cache packages
  uses: actions/cache@v4
  with:
    path: ${{ env.RENV_PATHS_ROOT }}
    key: ${{ runner.os }}-renv-${{ hashFiles('**/renv.lock') }}
    restore-keys: |
      ${{ runner.os }}-renv-

- name: Restore packages
  shell: Rscript {0}
  run: |
    if (!requireNamespace("renv", quietly = TRUE)) install.packages("renv")
    renv::restore()
```

See also the
[example](https://github.com/actions/cache/blob/main/examples.md#r---renv)
on GitHub actions.

## Checking an R package against current dependencies

Use a separate check job to test an R package against the current
versions of its dependencies. Keep the renv files in version control for
local development and for jobs that restore `renv.lock`.

Set `RENV_CONFIG_AUTOLOADER_ENABLED` to `"false"` for the check job. R
still reads the project’s `.Rprofile`, and renv skips activation. The
dependency step then installs the dependencies declared in `DESCRIPTION`
into the job’s R library.

``` yaml
jobs:
  package-check:
    runs-on: ubuntu-latest
    env:
      RENV_CONFIG_AUTOLOADER_ENABLED: "false"
    steps:
      - uses: actions/checkout@v6
      - uses: r-lib/actions/setup-r@v2
      - uses: r-lib/actions/setup-r-dependencies@v2
        with:
          extra-packages: any::rcmdcheck
          needs: check
      - uses: r-lib/actions/check-r-package@v2
```

The [r-lib package check
workflow](https://github.com/r-lib/actions/blob/v2-branch/examples/check-standard.yaml)
shows a larger matrix for testing multiple R versions and operating
systems.

## Generating a lockfile in CI

In some CI workflows, you may want to generate or update a lockfile
without installing packages – for example, to validate that dependencies
can be resolved, or to produce a lockfile artifact in a lightweight
container that doesn’t have compilation tools.

[`renv::plan()`](https://rstudio.github.io/renv/dev/reference/plan.md)
resolves the packages required by a project and writes a lockfile,
without installing anything:

``` r

# resolve all project dependencies and write renv.lock
renv::plan()

# or, resolve a specific set of packages
renv::plan(c("dplyr", "ggplot2"))
```

Because
[`renv::plan()`](https://rstudio.github.io/renv/dev/reference/plan.md)
works from repository metadata rather than installed packages, it can
run in environments where package installation would be impractical.

## Downloading packages in CI

In multi-stage CI pipelines, it can be useful to download packages in
one step and install them in a later step.
[`renv::retrieve()`](https://rstudio.github.io/renv/dev/reference/retrieve.md)
downloads the packages required by a project (or a lockfile) without
installing them:

``` r

# download all packages required by the lockfile
renv::retrieve()

# download specific packages
renv::retrieve(c("dplyr", "ggplot2"))
```

Downloaded packages are stored in renv’s local cache, so a subsequent
[`renv::restore()`](https://rstudio.github.io/renv/dev/reference/restore.md)
can install from the cache without re-downloading.

## GitLab CI

The following template can be used as a base when using renv with
[GitLab CI](https://about.gitlab.com/solutions/continuous-integration/):

``` yaml
variables:
  RENV_PATHS_ROOT: ${CI_PROJECT_DIR}/renv

cache:
  key: ${CI_PROJECT_NAME}
  paths:
    - ${RENV_PATHS_ROOT}

before_script:
  - < ... other pre-deploy steps ... >
  - Rscript -e "if (!requireNamespace('renv', quietly = TRUE)) install.packages('renv')"
  - Rscript -e "renv::restore()"
```

## Bitbucket Pipelines

Save the following as `bitbucket-pipelines.yml` in your repository root.
Choose a [versioned R
image](https://rocker-project.org/images/versioned/r-ver.html) that
matches the R version in `renv.lock`. Commit `renv.lock`, `.Rprofile`,
`renv/activate.R`, and `renv/settings.json` so R can load the project’s
version of renv and use its settings during restore. This example
assumes the `use.cache` project setting is enabled.

``` yaml
image: rocker/r-ver:4.6.1

pipelines:
  default:
    - step:
        name: Restore R packages
        caches:
          - renv
        script:
          - cd "$BITBUCKET_CLONE_DIR"
          - export RENV_PATHS_CACHE="$BITBUCKET_CLONE_DIR/renv/cache"
          - Rscript -e 'renv::restore()'

definitions:
  caches:
    renv:
      key:
        files:
          - renv.lock
      path: renv/cache
```

[Bitbucket
Pipelines](https://support.atlassian.com/bitbucket-cloud/docs/get-started-with-bitbucket-pipelines/)
uses `renv.lock` as the key for this [custom
cache](https://support.atlassian.com/bitbucket-cloud/docs/cache-dependencies/).
It excludes symlinks from caches, so this example caches installed
packages and lets
[`renv::restore()`](https://rstudio.github.io/renv/dev/reference/restore.md)
recreate the project library on each build.
