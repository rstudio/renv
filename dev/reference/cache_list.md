# List cached packages

List the package versions stored in the configured renv cache. Multiple
cache entries for the same package, version and platform are reported
once.

## Usage

``` r
cache_list(all = FALSE)
```

## Arguments

- all:

  Boolean. Include entries for other R versions and platforms under the
  configured cache roots? By default, only entries for the running
  version of R and platform are included.

## Value

A data frame with character columns `Package`, `Version` and `Platform`.
`Platform` names the directory holding the entry within the cache, such
as `macos/R-4.6/aarch64-apple-darwin20`.

## Details

The cache holds a directory for each version of R and platform, such as
`R-4.6/aarch64-apple-darwin20`, placed below a prefix directory when
`RENV_PATHS_PREFIX` is set or automatic prefixing is in use (see
[`paths()`](https://rstudio.github.io/renv/dev/reference/paths.md)).
With `all = TRUE`, every such directory is listed, with or without a
prefix, whatever the prefix settings of the running session. Below a
prefix of more than two directories, only the running version of R and
platform are listed. Entries made by versions of renv using an older
cache layout are not listed.

## See also

[`paths()`](https://rstudio.github.io/renv/dev/reference/paths.md) for
the cache locations.
