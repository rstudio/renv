
# open a pipe for reading the output of 'command'. read it with
# renv_pipe_readline() or renv_pipe_readlines(), not readLines();
# see renv_pipe_mode()
renv_pipe_create <- function(command, encoding = "native.enc") {

  # on Windows, pipe() invokes cmd.exe /c <command>; when the command
  # starts with a quoted path, cmd.exe strips the first and last quote
  # characters from the entire line, breaking inner quotes. wrapping the
  # whole command in an extra pair of quotes prevents this.
  if (renv_platform_windows())
    command <- paste0("\"", command, "\"")

  pipe(command, open = renv_pipe_mode(), encoding = encoding)

}

# the mode in which to open a pipe whose output is read as lines.
#
# before R 4.4, a pipe() on Windows reads characters with the code file()
# uses, which reads wide characters when a field is set that pipe() never
# initializes. depending on what that memory last held, readLines() then
# returns only the first character of each line, or nothing at all.
# readBin() doesn't read that way, but needs the pipe open in binary mode.
#
# later versions of R are left alone: there, readBin() polls the pipe
# without sleeping for as long as the command is silent
renv_pipe_mode <- function() {

  if (renv_platform_windows() && getRversion() < "4.4.0")
    return("rb")

  "r"

}

# read the next line from a pipe opened in the mode renv_pipe_mode() gives:
# the line without its terminator, or character() at the end of the output.
#
# this function is copied into the scripts run by child processes, so it can
# only use base R
renv_pipe_readline <- function(conn) {

  if (summary(conn)$text == "text")
    return(readLines(conn, n = 1L, warn = FALSE))

  # one byte at a time, as a larger read waits for all of it to arrive.
  # each byte is appended by index: c() would copy the line so far each time
  newline <- as.raw(0x0a)
  bytes <- raw()
  repeat {
    byte <- readBin(conn, what = "raw", n = 1L)
    if (length(byte) == 0L || byte == newline)
      break
    bytes[[length(bytes) + 1L]] <- byte
  }

  if (length(byte) == 0L && length(bytes) == 0L)
    return(character())

  # programs on Windows end their lines with a carriage return and a newline
  n <- length(bytes)
  if (n > 0L && bytes[[n]] == as.raw(0x0d))
    bytes <- bytes[-n]

  # readLines() ends a line at an embedded nul, where rawToChar() fails
  nul <- which(bytes == as.raw(0x00))
  if (length(nul))
    bytes <- bytes[seq_len(nul[[1L]] - 1L)]

  rawToChar(bytes)

}

# as renv_pipe_readline(), for all of the lines up to the end of the output
renv_pipe_readlines <- function(conn) {

  if (summary(conn)$text == "text")
    return(readLines(conn, warn = FALSE))

  chunks <- list()
  repeat {
    chunk <- readBin(conn, what = "raw", n = 65536L)
    if (length(chunk) == 0L)
      break
    chunks[[length(chunks) + 1L]] <- chunk
  }

  bytes <- rawConnection(as.raw(unlist(chunks)))
  defer(close(bytes))

  readLines(bytes, warn = FALSE)

}
