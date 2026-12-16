
renv_cellar_roots <- function(project = NULL) {
  c(
    renv_paths_renv("cellar", project = project),
    renv_paths_renv("local", project = project),
    renv_paths_cellar(),
    renv_paths_local()
  )
}

# update() records the filename of its selected build. Recover its cellar
# tags after a lockfile round trip, using only compatible archive listings.
renv_cellar_recorded <- function(record, project = NULL) {

  if (!identical(record$Source, "Cellar") || !identical(record$Cacheable, FALSE))
    return(NULL)
  if (is.null(record$File) || !is.null(record$RemoteSha))
    return(NULL)

  # An explicit replacement must supply its own dependencies and type.
  if (!is.null(record$Path)) {
    path <- renv_retrieve_declared(record)
    if (!is.null(path) && !dir.exists(path)) {
      selected <- list(
        Package = record$Package,
        Version = record$Version,
        Source = "Cellar",
        File = basename(path),
        Cacheable = FALSE
      )
      type <- renv_package_type(path, quiet = TRUE)
      prefix <- if (renv_platform_windows()) "file:///" else "file://"
      url <- paste0(prefix, dirname(path))
      return(renv_record_tag(selected, type, url, "__renv_cellar__"))
    }
  }

  if (renv_record_tagged(record))
    return(record)

  selected <- renv_graph_description_cellar_find(
    package = record$Package,
    version = record$Version,
    file    = record$File,
    project = project
  )
  if (!is.null(selected))
    selected$Cacheable <- FALSE

  selected

}
