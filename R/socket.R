
# avoid R CMD check errors with older R
if (getRversion() < "4.0") {
  utils::globalVariables(c("serverSocket", "socketAccept"))
}

renv_socket_server <- function(min = 49152, max = 65535) {

  # create the socket server
  socket <- NULL
  for (i in 1:2000) {

    port <- sample(min:max, size = 1L)
    socket <- catch(serverSocket(port))
    if (inherits(socket, "error")) {
      socket <- NULL
      next
    }

    if (renv_socket_server_reachable(socket, port))
      break

    close(socket)
    socket <- NULL

  }

  # if we still don't have a socket here, we failed
  if (is.null(socket))
    stop("error creating socket server: couldn't find open port")

  # return information about the server
  list(
    socket = socket,
    port = port,
    pid = Sys.getpid()
  )

}

# check that a connection made to 'port' on this machine arrives at 'socket'.
#
# serverSocket() listens on every address, and asks to share the port. on
# macOS that succeeds even when another process is already listening on the
# port at 127.0.0.1 alone, as local proxies and IDEs do; connections to
# 127.0.0.1 then go to that process, and our clients never reach us
renv_socket_server_reachable <- function(socket, port) {

  client <- catch(suppressWarnings(renv_socket_connect(port, open = "wb", timeout = 5)))
  if (inherits(client, "error"))
    return(FALSE)

  defer(close(client))

  # the connection has already been made, so there's no need to wait long
  # to learn that it was made to someone else
  if (!socketSelect(list(socket), write = FALSE, timeout = 1))
    return(FALSE)

  conn <- socketAccept(socket, open = "rb", blocking = TRUE, timeout = 5)
  close(conn)

  TRUE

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
