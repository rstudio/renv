
test_that("renv.auth is respected in various contexts", {

  # using local 'renv.auth.<package>'
  local({
    record <- list(Package = "dplyr")
    renv_scope_options(renv.auth.dplyr = list(GITHUB_PAT = "<pat>"))

    local({
      renv_scope_auth(record = record)
      expect_true(Sys.getenv("GITHUB_PAT") == "<pat>")
    })

    expect_false(Sys.getenv("GITHUB_PAT") == "<pat>")

  })

  # using global 'renv.auth'
  local({
    record <- list(Package = "tidyr")
    renv_scope_options(renv.auth = list(tidyr = list(GITHUB_PAT = "<pat>")))

    local({
      renv_scope_auth(record = record)
      expect_true(Sys.getenv("GITHUB_PAT") == "<pat>")
    })

    expect_false(Sys.getenv("GITHUB_PAT") == "<pat>")
  })

  # using an auth function
  local({

    record <- list(Package = "dplyr")
    renv_scope_options(renv.auth.dplyr = function(record) {
      list(GITHUB_PAT = "<pat>")
    })

    local({
      renv_scope_auth(record = record)
      expect_true(Sys.getenv("GITHUB_PAT") == "<pat>")
    })

    expect_false(Sys.getenv("GITHUB_PAT") == "<pat>")

  })

  # using an auth function
  local({

    record <- list(Package = "dplyr")
    renv_scope_options(renv.auth = function(package, record) {
      if (package == "dplyr")
        return(list(GITHUB_PAT = "<pat>"))
    })

    local({
      renv_scope_auth(record = record)
      expect_true(Sys.getenv("GITHUB_PAT") == "<pat>")
    })

    expect_false(Sys.getenv("GITHUB_PAT") == "<pat>")

  })

})


test_that("renv.auth can name the host that receives a package's credentials", {

  renv_scope_envvars(
    GITHUB_PAT              = "default-token",
    GITHUB_TOKEN            = NULL,
    GH_TOKEN                = NULL,
    RENV_CONFIG_GITHUB_HOST = NULL
  )

  renv_scope_options(
    renv.gitcreds.enabled = FALSE,
    renv.auth = list(
      bread = list(
        GITHUB_PAT              = "bread-token",
        RENV_CONFIG_GITHUB_HOST = "github.example.com/api/v3"
      )
    )
  )

  defer(the$download_auth_reported <- NULL)

  url <- "https://github.example.com/api/v3/repos/user/bread/tarball/abc123"

  # while the package is retrieved, its server is the configured one
  local({
    renv_scope_auth(list(Package = "bread"))
    expect_equal(renv_download_auth(url, "github"), c(Authorization = "token bread-token"))
  })

  # otherwise, the server receives nothing
  output <- capture.output(auth <- renv_download_auth(url, "github"))
  expect_equal(auth, character())
  expect_match(output, "https://github.example.com", fixed = TRUE, all = FALSE)

  # nor does another package's server
  local({
    renv_scope_auth(list(Package = "bread"))
    other <- "https://other.example.com/api/v3/repos/user/toast/tarball/abc123"
    output <- capture.output(auth <- renv_download_auth(other, "github"))
    expect_equal(auth, character())
  })

})
