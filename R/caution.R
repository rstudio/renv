
caution <- function(fmt = "", ..., con = stdout()) {
  if (is.null(fmt))
    return(invisible())

  # as with writef(), output that is turned off goes to the debug log
  enabled <- getOption("renv.caution.verbose", default = TRUE)
  if (!enabled)
    return(invisible(dlog("output", fmt, ...)))

  writeLines(sprintf(fmt, ...), con = con)

}

bulletin <- function(preamble = NULL,
                     values = NULL,
                     postamble = NULL,
                     ...,
                     bullets = TRUE,
                     emitter = NULL)
{
  if (empty(values))
    return(invisible())

  renv_dots_check(...)

  lines <- c(
    if (length(preamble)) paste(preamble, collapse = "\n"),
    if (bullets)
      paste("-", values, collapse = "\n")
    else
      paste(values, collapse = "\n"),
    if (length(postamble)) paste(postamble, collapse = "\n"),
    ""
  )

  text <- paste(lines, collapse = "\n")
  renv_caution_impl(text, emitter)
}

renv_caution_impl <- function(text, emitter = NULL) {

  # NOTE: Used by vetiver, so perhaps is part of the API.
  # We should think of a cleaner way of exposing this.
  # https://github.com/rstudio/renv/issues/1413
  emitter <- emitter %||% {
    getOption("renv.pretty.print.emitter", default = caution)
  }

  emitter(text)
  invisible(NULL)

}
