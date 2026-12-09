
# avoid R CMD check errors with older R
if (getRversion() < "4.0") {
  utils::globalVariables(c("serverSocket", "socketAccept", "socketTimeout"))
}

renv_socket_server <- function(min = 49152, max = 65535) {

  # create the socket server
  socket <- NULL
  for (i in 1:2000) {

    port <- sample(min:max, size = 1L)
    if (renv_socket_port_taken(port))
      next

    socket <- catch(serverSocket(port))
    if (inherits(socket, "error"))
      socket <- NULL
    else
      break

  }

  # if we still don't have a socket here, we failed
  if (is.null(socket))
    stop("error creating socket server: couldn't find open port")

  # return information about the server
  secrets <- renv_socket_secrets()
  list(
    socket = socket,
    port = port,
    pid = Sys.getpid(),
    token = secrets$token,
    reply = secrets$reply
  )

}

# check whether another process is listening on 'port' at 127.0.0.1.
#
# serverSocket() listens on every address. on macOS and Windows that succeeds
# even when another process is already listening on the port at 127.0.0.1
# alone, as local proxies and IDEs do; connections to 127.0.0.1 then go to
# that process, and our clients never reach us
renv_socket_port_taken <- function(port) {

  # Windows isn't checked: connecting to a port nobody listens on takes the
  # whole timeout there, for every server we start. a server whose port is
  # taken is instead replaced once no worker has reached it (see
  # renv_graph_install()), and a download falls back to reading from a pipe
  if (!renv_platform_macos())
    return(FALSE)

  client <- catch(
    suppressWarnings(
      renv_socket_connect(port, open = "wb", timeout = 1)
    )
  )
  if (inherits(client, "error"))
    return(FALSE)

  close(client)
  TRUE

}

# the strings a server and the processes it starts use to recognize each
# other: a client sends 'token', and waits to be sent 'reply'.
#
# each server gets its own, since a client sends its token to whatever
# answers its port: a token which went to another program is then of no use
# with the server that replaces this one, or with a later one. they're
# derived from one random string per session, as making that can require
# starting a program
renv_socket_secrets <- function() {

  the$socket_seed <- the$socket_seed %||% renv_socket_secret()
  the$socket_count <- (the$socket_count %||% 0L) + 1L

  list(
    token = renv_socket_secrets_derive("token"),
    reply = renv_socket_secrets_derive("reply")
  )

}

renv_socket_secrets_derive <- function(purpose) {
  text <- paste(purpose, the$socket_count, the$socket_seed)
  unname(renv_hash_text(text))
}

# 32 hexadecimal digits that another program can't predict. R's random
# number generator won't do: it may have been seeded by the user
renv_socket_secret <- function() {

  secret <- renv_socket_secret_system()
  if (!is.null(secret))
    return(secret)

  # failing that, something which at least differs between sessions. no
  # random number is drawn, as that would change the numbers the user's
  # session produces next
  text <- paste(as.numeric(Sys.time()), Sys.getpid(), tempfile())
  unname(renv_hash_text(text))

}

# as renv_socket_secret(), from the operating system's source of random
# numbers; NULL if it couldn't be read
renv_socket_secret_system <- function() {

  if (file.exists("/dev/urandom")) {
    bytes <- catch(renv_socket_secret_urandom())
    if (is.raw(bytes) && length(bytes) == 16L)
      return(paste(as.character(bytes), collapse = ""))
  }

  # elsewhere (on Windows), a random identifier made by the system. not
  # renv_id_generate(), which tries the 'uuid' package first: this runs just
  # before packages are installed, and Windows can't replace a package
  # whose DLL is loaded
  methods <- list(renv_id_generate_cscript, renv_id_generate_powershell)
  for (method in methods) {
    id <- catch(method())
    if (is.character(id) && length(id) == 1L) {
      secret <- tolower(gsub("[^[:xdigit:]]", "", id))
      if (nchar(secret) == 32L)
        return(secret)
    }
  }

  NULL

}

renv_socket_secret_urandom <- function() {

  # 'raw' as this is a device, which file() otherwise warns about
  conn <- file("/dev/urandom", open = "rb", raw = TRUE)
  defer(close(conn))

  readBin(conn, what = "raw", n = 16L)

}

# read what a client which has just connected says about itself: the object
# it sent as its greeting, or NULL if it isn't a process this server started.
# a port can be reached by anything on this machine or its network, so
# nothing else is read from a client until it has sent the server's token
renv_socket_hello <- function(conn, server, timeout = 5) {

  # a client of ours sends its token as soon as it connects
  if (!socketSelect(list(conn), write = FALSE, timeout = timeout))
    return(NULL)

  token <- charToRaw(server$token)
  bytes <- catch(readBin(conn, what = "raw", n = length(token)))
  if (!identical(bytes, token))
    return(NULL)

  hello <- catch(unserialize(conn))
  if (inherits(hello, "error"))
    return(NULL)

  hello

}

# tell a client that it has reached the server which started it. clients do
# no work until they hear this, see renv_socket_client(). a client which has
# gone away in the meantime is noticed when its connection is next read
renv_socket_welcome <- function(conn, server) {
  status <- catch(writeBin(charToRaw(server$reply), conn))
  !inherits(status, "error")
}

# connect to the server which started this process, and return the connection
# once that server has answered.
#
# the port may be answered by another program instead (one listening on it at
# 127.0.0.1 alone takes our connections away from a server listening on every
# address), and a process which carried on regardless would work unseen by
# the server, which goes on to start a replacement. so wait to be welcomed,
# and fail if that doesn't happen within 'patience' seconds. that is long
# because the server can be busy before it gets to us, e.g. building another
# package, and giving up on it fails a package; waiting on another program
# only leaves an idle process behind for a while.
#
# this function is copied into the scripts those processes run, so it can
# only use base R
renv_socket_client <- function(port, token, reply, hello, timeout, patience = 3600) {

  # 'patience' is the connection's timeout for now, so that a program which
  # sends part of an answer can't keep us for longer either
  conn <- socketConnection(
    host     = "127.0.0.1",
    port     = port,
    open     = "r+b",
    blocking = TRUE,
    timeout  = patience
  )

  writeBin(charToRaw(token), conn)
  serialize(hello, conn)

  expected <- charToRaw(reply)
  bytes <- raw()
  if (socketSelect(list(conn), write = FALSE, timeout = patience)) {
    bytes <- tryCatch(
      readBin(conn, what = "raw", n = length(expected)),
      error = function(e) raw()
    )
  }

  if (!identical(bytes, expected)) {
    close(conn)
    stop("the process which started this one did not answer on port ", port)
  }

  socketTimeout(conn, timeout)
  conn

}

renv_socket_connect <- function(port, open, timeout = getOption("timeout")) {

  socketConnection(
    host = "127.0.0.1",
    port = port,
    open = open,
    blocking = TRUE,
    encoding = "native.enc",
    timeout = timeout
  )

}

renv_socket_accept <- function(socket, open, timeout = getOption("timeout")) {

  # socketAccept() blocks indefinitely on many platforms regardless
  # of the timeout parameter; poll with socketSelect() first to
  # enforce the timeout reliably
  ready <- socketSelect(list(socket), write = FALSE, timeout = timeout)
  if (!ready)
    stop("socket accept timed out")

  socketAccept(
    socket = socket,
    open = open,
    blocking = TRUE,
    encoding = "native.enc",
    timeout = timeout
  )

}
