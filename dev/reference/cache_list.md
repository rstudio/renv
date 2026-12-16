# List cached packages

List the package versions stored in the configured renv cache. Multiple
cache entries for the same package and version are reported once.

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

A data frame with character columns `Package` and `Version`.

## Details

The inventory uses the current renv cache layout. With `all = TRUE`, an
explicit `RENV_PATHS_PREFIX` limits the search to that prefix. With
automatic prefixing, the search includes both the automatic prefix and
unprefixed entries from earlier R installations.

## See also

[`paths()`](https://rstudio.github.io/renv/dev/reference/paths.md) for
the cache locations.
