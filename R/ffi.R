
# The registered routines of renv's extension library. These are bound to
# NativeSymbolInfo objects by renv_ext_init() once the library has been
# loaded, so that .Call() doesn't need to resolve the routine by name on
# every call. They're only used via the `__ffi__` wrappers below, which are
# themselves only put into place once the library is loaded.
#
# Until then, each is bound to its routine's name rather than NULL: when the
# library isn't loaded (e.g. on Windows), 'R CMD check --as-cran' evaluates
# the first argument of each .Call() below, and reports anything that is
# neither a native symbol nor a string as a registration problem.
renv_ffi__enumerate <- "renv_ffi__enumerate"
renv_ffi__recurse <- "renv_ffi__recurse"
renv_ffi__renv_version_matrix <- "renv_ffi__renv_version_matrix"
renv_ffi__renv_call_expect <- "renv_ffi__renv_call_expect"
renv_ffi__renv_dependencies_recurse <- "renv_ffi__renv_dependencies_recurse"

`__ffi__enumerate` <- function(x, f, ..., FUN.VALUE = NULL) {

  f <- match.fun(f)
  
  .Call(
    renv_ffi__enumerate,
    x,
    FUN.VALUE,
    environment()
  )

}

`__ffi__recurse` <- function(object, callback, ...) {
  
  callback <- match.fun(callback)
  
  .Call(
    renv_ffi__recurse,
    object,
    callback,
    environment()
  )
  
}

`__ffi__renv_version_matrix` <- function(versions) {

  .Call(
    renv_ffi__renv_version_matrix,
    versions
  )

}

`__ffi__renv_call_expect` <- function(node, package, methods) {
  
  .Call(
    renv_ffi__renv_call_expect,
    node,
    as.character(package),
    as.character(methods)
  )
  
}

`__ffi__renv_dependencies_recurse` <- function(object, callback) {
  
  symbol <- as.symbol(names(formals(args(callback)))[[1L]])
  expr <- body(callback)
  envir <- new.env(parent = environment(callback))
  
  .Call(
    renv_ffi__renv_dependencies_recurse,
    object,
    symbol,
    expr,
    envir
  )
  
}

