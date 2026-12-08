
renv_regexps_escape <- function(text) {
  gsub("([][{}()+*^$|\\\\?.])", "\\\\\\1", text)
}

renv_regexps_package_name <- function() {
  paste0("^", .standard_regexps()$valid_package_name, "$")
}
