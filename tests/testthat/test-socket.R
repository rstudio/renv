
# start an R process which connects to 'server' the way the processes renv
# starts do, and return the path of the file it writes what happened to
renv_tests_socket_client <- function(server, patience, scope = parent.frame()) {

  outfile <- renv_scope_tempfile("renv-client-", scope = scope)

  script <- renv_test_code({

    status <- tryCatch({
      conn <- connect(port, token, reply, hello = "hello", timeout = 10, patience = patience)
      serialize("working", conn)
      close(conn)
      "welcomed"
    }, error = conditionMessage)

    tempfile <- paste(outfile, "tmp", sep = ".")
    writeLines(status, con = tempfile)
    file.rename(tempfile, outfile)

  }, list(
    connect  = renv_socket_client,
    port     = server$port,
    token    = server$token,
    reply    = server$reply,
    patience = patience,
    outfile  = outfile
  ), scope = scope)

  system2(
    command = R(),
    args    = c("--vanilla", "-s", "-f", renv_shell_path(script)),
    stdout  = FALSE,
    stderr  = FALSE,
    wait    = FALSE
  )

  outfile

}

renv_tests_socket_client_status <- function(outfile) {

  for (i in 1:300) {
    if (file.exists(outfile))
      break
    Sys.sleep(0.1)
  }

  readLines(outfile)

}

# connect to 'server', send it 'token' and a greeting, and return what the
# server makes of that
renv_tests_socket_greet <- function(server, token) {

  client <- renv_socket_connect(server$port, open = "wb", timeout = 5)
  defer(close(client))

  conn <- renv_socket_accept(server$socket, open = "r+b", timeout = 5)
  defer(close(conn))

  writeBin(charToRaw(token), client)
  serialize("hello", client)

  renv_socket_hello(conn, server, timeout = 1)

}

test_that("a server's secrets are unpredictable strings of a fixed length", {

  skip_on_cran()

  # they come from the operating system, on every platform we test on
  secrets <- c(renv_socket_secret_system(), renv_socket_secret_system())
  expect_match(secrets, "^[0-9a-f]{32}$")
  expect_length(secrets, 2L)
  expect_false(secrets[[1L]] == secrets[[2L]])

  server <- tryCatch(renv_socket_server(), error = skip)
  defer(close(server$socket))

  expect_match(c(server$token, server$reply), "^[0-9a-f]{32}$")
  expect_false(server$token == server$reply)

  # each server has its own
  other <- tryCatch(renv_socket_server(), error = skip)
  defer(close(other$socket))

  expect_false(server$token == other$token)
  expect_false(server$reply == other$reply)

})

test_that("a secret made without the system leaves the session's random numbers alone", {

  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_socket_secret_system",
    replacement = function() NULL
  )

  before <- get0(".Random.seed", envir = globalenv())
  secrets <- c(renv_socket_secret(), renv_socket_secret())
  expect_identical(get0(".Random.seed", envir = globalenv()), before)

  expect_match(secrets, "^[0-9a-f]{32}$")
  expect_false(secrets[[1L]] == secrets[[2L]])

})

test_that("a client does nothing until the server which started it answers", {

  skip_on_cran()
  skip_if(getRversion() < "4.0")

  server <- tryCatch(renv_socket_server(), error = skip)
  defer(close(server$socket))

  outfile <- renv_tests_socket_client(server, patience = 30)
  conn <- renv_socket_accept(server$socket, open = "r+b", timeout = 30)
  defer(close(conn))

  expect_identical(renv_socket_hello(conn, server), "hello")
  expect_false(socketSelect(list(conn), write = FALSE, timeout = 1))

  expect_true(renv_socket_welcome(conn, server))
  expect_identical(unserialize(conn), "working")
  expect_equal(renv_tests_socket_client_status(outfile), "welcomed")

})

test_that("a client gives up when its port is answered by something else", {

  skip_on_cran()
  skip_if(getRversion() < "4.0")

  # a listener which never answers, as another program with the port would be
  server <- tryCatch(renv_socket_server(), error = skip)
  defer(close(server$socket))

  outfile <- renv_tests_socket_client(server, patience = 1)
  expect_match(renv_tests_socket_client_status(outfile), "did not answer")

})

test_that("a client gives up when the answer it gets is the wrong one", {

  skip_on_cran()
  skip_if(getRversion() < "4.0")

  server <- tryCatch(renv_socket_server(), error = skip)
  defer(close(server$socket))

  # the client expects another reply than the one this server sends
  other <- server
  other$reply <- chartr("0123456789abcdef", "123456789abcdef0", server$reply)

  outfile <- renv_tests_socket_client(other, patience = 30)
  conn <- renv_socket_accept(server$socket, open = "r+b", timeout = 30)
  defer(close(conn))

  expect_identical(renv_socket_hello(conn, server), "hello")
  expect_true(renv_socket_welcome(conn, server))

  # it's told at once, so it hasn't simply run out of patience
  elapsed <- system.time(status <- renv_tests_socket_client_status(outfile))
  expect_match(status, "did not answer")
  expect_lt(elapsed[["elapsed"]], 20)

})

test_that("a server only listens to clients which know its token", {

  skip_on_cran()
  skip_if(getRversion() < "4.0")

  server <- tryCatch(renv_socket_server(), error = skip)
  defer(close(server$socket))

  expect_identical(renv_tests_socket_greet(server, server$token), "hello")
  expect_null(renv_tests_socket_greet(server, server$reply))
  expect_null(renv_tests_socket_greet(server, ""))

})

# start an R process whose help server listens on a port at 127.0.0.1 alone,
# and return that port. the process exits when the calling test ends.
#
# the help server runs in another process because starting and stopping it in
# this one leaves later tests in this file waiting forever for connections
renv_tests_loopback_listener <- function(scope = parent.frame()) {

  portfile <- renv_scope_tempfile("renv-port-", scope = scope)

  script <- renv_test_code({

    port <- suppressMessages(tools::startDynamicHelp(TRUE))
    tempfile <- paste(portfile, "tmp", sep = ".")
    writeLines(as.character(port), con = tempfile)
    file.rename(tempfile, portfile)

    # the caller removes this file when it's done with us
    for (i in 1:600) {
      Sys.sleep(0.1)
      if (!file.exists(portfile))
        break
    }

  }, list(portfile = portfile), scope = scope)

  system2(
    command = R(),
    args    = c("--vanilla", "-s", "-f", renv_shell_path(script)),
    stdout  = FALSE,
    stderr  = FALSE,
    wait    = FALSE
  )

  for (i in 1:300) {
    if (file.exists(portfile))
      break
    Sys.sleep(0.1)
  }

  if (!file.exists(portfile))
    skip("couldn't start a listener on 127.0.0.1")

  port <- as.integer(readLines(portfile))
  if (is.na(port) || port <= 0L)
    skip("couldn't start a listener on 127.0.0.1")

  port

}

test_that("renv_socket_accept times out when no client connects", {

  skip_on_cran()

  server <- tryCatch(renv_socket_server(), error = skip)
  defer(close(server$socket))

  # a short timeout should produce an error, not block indefinitely
  expect_error(
    renv_socket_accept(server$socket, open = "rb", timeout = 1),
    "timed out"
  )

})

test_that("renv_socket_server passes over a port that is taken", {

  skip_on_cran()

  # report the first port tried as taken
  ports <- integer()
  renv_scope_binding(
    envir       = asNamespace("renv"),
    symbol      = "renv_socket_port_taken",
    replacement = function(port) {
      ports <<- c(ports, port)
      length(ports) == 1L
    }
  )

  server <- tryCatch(renv_socket_server(), error = skip)
  defer(close(server$socket))

  expect_gt(length(ports), 1L)
  expect_equal(server$port, ports[[length(ports)]])

})

test_that("renv_socket_port_taken finds a listener on 127.0.0.1", {

  skip_on_cran()
  skip_if_not(renv_platform_macos())

  port <- renv_tests_loopback_listener()
  expect_true(renv_socket_port_taken(port))

  # a port nobody is listening on
  other <- tryCatch(renv_socket_server(), error = skip)
  close(other$socket)

  expect_false(renv_socket_port_taken(other$port))

})

test_that("only macOS and Windows open a port whose connections go to another listener", {

  skip_on_cran()
  skip_if(renv_platform_macos() || renv_platform_windows())
  skip_if(getRversion() < "4.0")

  port <- renv_tests_loopback_listener()

  # renv_socket_port_taken() checks nothing here, which is sound only while
  # serverSocket() refuses such a port, or receives the connections made to it.
  # it checks nothing on Windows either, but for its cost: such a port is
  # opened there, so this doesn't hold
  socket <- catch(serverSocket(port))
  if (inherits(socket, "error")) {
    succeed()
  } else {
    defer(close(socket))
    client <- renv_socket_connect(port, open = "wb", timeout = 5)
    defer(close(client))
    expect_true(socketSelect(list(socket), write = FALSE, timeout = 5))
  }

})

test_that("persistent socket connections detect results and worker death", {

  skip_on_cran()

  server <- tryCatch(renv_socket_server(), error = skip)
  defer(close(server$socket))

  port <- server$port

  # launch two workers that follow the persistent connection protocol:
  # 1. connect, 2. send package name (hello), 3. send result, 4. close
  for (pkg in c("pkgA", "pkgB")) {
    script <- renv_test_code({
      conn <- socketConnection(
        host = "127.0.0.1", port = port,
        open = "wb", blocking = TRUE, timeout = 10
      )
      serialize(pkg, conn)
      serialize(list(package = pkg, status = 0L, output = "ok"), conn)
      close(conn)
    }, list(port = port, pkg = pkg))

    system2(
      command = R(),
      args    = c("--vanilla", "-s", "-f", renv_shell_path(script)),
      stdout  = FALSE,
      stderr  = FALSE,
      wait    = FALSE
    )
  }

  # launch a worker that connects and sends hello, then crashes (no result)
  script <- renv_test_code({
    conn <- socketConnection(
      host = "127.0.0.1", port = port,
      open = "wb", blocking = TRUE, timeout = 10
    )
    serialize("pkgC", conn)
    close(conn)
  }, list(port = port))

  system2(
    command = R(),
    args    = c("--vanilla", "-s", "-f", renv_shell_path(script)),
    stdout  = FALSE,
    stderr  = FALSE,
    wait    = FALSE
  )

  # accept all three hello connections via socketSelect on the server socket
  conns <- list()
  for (i in 1:3) {
    socketSelect(list(server$socket), write = FALSE, timeout = 10)
    conn <- socketAccept(server$socket, open = "rb", blocking = TRUE, timeout = 10)
    pkg <- unserialize(conn)
    conns[[pkg]] <- conn
  }

  expect_equal(sort(names(conns)), c("pkgA", "pkgB", "pkgC"))

  # now use socketSelect on all three worker connections to read results
  results <- list()
  remaining <- names(conns)

  while (length(remaining) > 0L) {
    active_conns <- conns[remaining]
    flags <- socketSelect(active_conns, write = FALSE, timeout = 10)
    for (i in which(flags)) {
      pkg <- remaining[i]
      data <- tryCatch(unserialize(conns[[pkg]]), error = function(e) NULL)
      close(conns[[pkg]])
      if (is.null(data)) {
        results[[pkg]] <- list(success = FALSE, output = "worker died")
      } else {
        results[[pkg]] <- list(
          success = identical(as.integer(data$status), 0L),
          output  = data$output
        )
      }
    }
    remaining <- setdiff(remaining, remaining[flags])
  }

  # pkgA and pkgB sent results
  expect_true(results$pkgA$success)
  expect_true(results$pkgB$success)

  # pkgC connected but sent no result (EOF detected)
  expect_false(results$pkgC$success)
  expect_equal(results$pkgC$output, "worker died")

})

test_that("we can communicate with a large number of child processes", {

  skip_on_cran()
  skip_on_ci()
  n <- 20L

  server <- tryCatch(renv_socket_server(), error = skip)
  defer(close(server$socket))

  port <- server$port
  script <- renv_test_code({
    renv:::summon()
    conn <- renv_socket_connect(port, open = "wb")
    defer(close(conn))
    serialize(Sys.getpid(), connection = conn)
  }, list(port = port))

  for (i in seq_len(n)) {
    system2(
      command = R(),
      args    = c("--vanilla", "-s", "-f", renv_shell_path(script)),
      stdout = FALSE,
      stderr = FALSE,
      wait   = FALSE
    )
  }

  stk <- stack()
  for (i in seq_len(n)) local({
    conn <- renv_socket_accept(server$socket, open = "rb", timeout = 10)
    defer(close(conn))
    stk$push(unserialize(conn))
  })

  expect_length(stk$data(), n)

})
