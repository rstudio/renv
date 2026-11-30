
# avoid R CMD check errors with older R
if (getRversion() < "4.0") {
  utils::globalVariables(c("serverSocket", "socketAccept"))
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
  list(
    socket = socket,
    port = port,
    pid = Sys.getpid()
  )

}

# check whether another process is listening on 'port' at 127.0.0.1.
#
# serverSocket() listens on every address. on macOS and Windows that succeeds
# even when another process is already listening on the port at 127.0.0.1
# alone, as local proxies and IDEs do; connections to 127.0.0.1 then go to
# that process, and our clients never reach us
renv_socket_port_taken <- function(port) {

  # only macOS and Windows are known to let serverSocket() open such a port
  if (!renv_platform_macos() && !renv_platform_windows())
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
