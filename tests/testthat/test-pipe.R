
renv_test_pipe_command <- function(scope = parent.frame()) {

  code <- heredoc('
    cat("one\\n")
    cat("\\n")
    cat("three\\n")
  ')

  script <- renv_scope_tempfile("renv-pipe-", fileext = ".R", scope = scope)
  writeLines(code, con = script)

  paste(renv_shell_path(R()), "--vanilla -s -f", renv_shell_path(script))

}

test_that("renv_pipe_readlines() reads the lines a command writes", {

  skip_on_cran()

  conn <- renv_pipe_create(renv_test_pipe_command())
  defer(close(conn))

  expect_identical(renv_pipe_readlines(conn), c("one", "", "three"))

})

test_that("renv_pipe_readline() reads one line at a time", {

  skip_on_cran()

  conn <- renv_pipe_create(renv_test_pipe_command())
  defer(close(conn))

  expect_identical(renv_pipe_readline(conn), "one")
  expect_identical(renv_pipe_readline(conn), "")
  expect_identical(renv_pipe_readline(conn), "three")
  expect_identical(renv_pipe_readline(conn), character())

})

test_that("a pipe opened in binary mode is read the same way", {

  skip_on_cran()

  # the mode used where readLines() can't be trusted with a pipe
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_pipe_mode",
    replacement = function() "rb"
  )

  command <- renv_test_pipe_command()

  conn <- renv_pipe_create(command)
  lines <- renv_pipe_readlines(conn)
  close(conn)

  expect_identical(lines, c("one", "", "three"))

  conn <- renv_pipe_create(command)
  defer(close(conn))

  expect_identical(renv_pipe_readline(conn), "one")
  expect_identical(renv_pipe_readline(conn), "")
  expect_identical(renv_pipe_readline(conn), "three")
  expect_identical(renv_pipe_readline(conn), character())

})

test_that("renv_pipe_readline() ends a line at an embedded nul", {

  # "a<nul>b", then "c"
  bytes <- as.raw(c(0x61, 0x00, 0x62, 0x0d, 0x0a, 0x63, 0x0a))
  conn <- rawConnection(bytes)
  defer(close(conn))

  expect_identical(renv_pipe_readline(conn), "a")
  expect_identical(renv_pipe_readline(conn), "c")
  expect_identical(renv_pipe_readline(conn), character())

})

test_that("a pipe is read correctly after a UTF-16LE file was open", {

  skip_on_cran()

  path <- renv_scope_tempfile("renv-pipe-")
  writeLines("x", con = path)

  # with R < 4.4 on Windows, readLines() gives "h" for most of these pipes:
  # each is given the memory the file connection before it has just freed,
  # and so reads wide characters as that connection did
  for (i in 1:10) {

    conn <- file(path, open = "r", encoding = "UTF-16LE")
    close(conn)

    conn <- renv_pipe_create("echo hello")
    lines <- renv_pipe_readlines(conn)
    close(conn)

    expect_identical(lines, "hello")

    conn <- file(path, open = "r", encoding = "UTF-16LE")
    close(conn)

    conn <- renv_pipe_create("echo hello")
    line <- renv_pipe_readline(conn)
    close(conn)

    expect_identical(line, "hello")

  }

})
