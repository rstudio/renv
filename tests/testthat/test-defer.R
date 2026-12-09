
test_that("defer evaluates in appropriate environment", {

  foo <- function() {
    writeLines("+ foo")
    defer(writeLines("> foo"),               environment())
    defer(writeLines("> foo.parent"),        parent.frame(1))
    defer(writeLines("> foo.parent.parent"), parent.frame(2))
    writeLines("- foo")
  }

  bar <- function() {
    writeLines("+ bar")
    foo()
    writeLines("- bar")
  }

  baz <- function() {
    writeLines("+ baz")
    bar()
    writeLines("- baz")
  }

  output <- capture.output(baz())
  expected <- c(
    "+ baz",
    "+ bar",
    "+ foo",
    "- foo",
    "> foo",
    "- bar",
    "> foo.parent",
    "- baz",
    "> foo.parent.parent"
  )

  expect_identical(output, expected)

})

test_that("defer runs handles in LIFO order", {
  x <- double()
  local({
    defer(x <<- c(x, 1))
    defer(x <<- c(x, 2))
    defer(x <<- c(x, 3))
  })

  expect_equal(x, c(3, 2, 1))
})

test_that("defer captures arguments properly", {

  foo <- function(x) {
    defer(writeLines(x), scope = parent.frame())
  }

  bar <- function(y) {
    writeLines("+ bar")
    foo(y)
    writeLines("- bar")
  }

  output <- capture.output(bar("> foo"))
  expected <- c("+ bar", "- bar", "> foo")
  expect_identical(output, expected)

})

test_that("defer works with arbitrary expressions", {

  foo <- function(x) {
    defer({
      x + 1
      writeLines("> foo")
    }, scope = parent.frame())
  }

  bar <- function() {
    writeLines("+ bar")
    foo(1)
    writeLines("- bar")
  }

  output <- capture.output(bar())
  expected <- c("+ bar", "- bar", "> foo")
  expect_identical(output, expected)

})


test_that("renv_defer_execute can run handlers earlier", {
  x <- 1
  defer(rm(list = "x"))
  expect_true(exists("x", inherits = FALSE))
  renv_defer_execute(environment())
  expect_false(exists("x", inherits = FALSE))
})

test_that("defer() unregisters a scope once it exits", {

  before <- length(the$defer_registry)
  scoped <- function() {
    defer(NULL)
    defer(NULL)
    length(the$defer_registry)
  }

  expect_equal(scoped(), before + 1L)
  expect_equal(length(the$defer_registry), before)

})

test_that("handlers on other environments run once when executed", {

  x <- 0
  envir <- new.env(parent = emptyenv())
  defer(x <- x + 1, scope = envir)

  renv_defer_execute(envir)
  renv_defer_execute(envir)
  expect_equal(x, 1)

})

test_that("a scope that registers handlers when evaluated gets one entry", {

  x <- character()
  envir <- new.env(parent = emptyenv())
  scope <- function() {
    defer(x <<- c(x, "inner"), scope = envir)
    envir
  }

  before <- length(the$defer_registry)
  defer(x <- c(x, "outer"), scope = scope())
  expect_equal(length(the$defer_registry), before + 1L)

  renv_defer_execute(envir)
  expect_equal(x, c("outer", "inner"))
  expect_equal(length(the$defer_registry), before)

})

# https://github.com/rstudio/renv/issues/2497
test_that("a time limit that passes while a handler runs isn't lost", {

  skip_on_cran()
  skip_if(getRversion() < "3.5.0", "suspendInterrupts() is not available")

  defer(setTimeLimit())

  # R's JIT compiler discards an error raised while it compiles a function, so
  # a limit that passes just then is lost whatever renv does
  jit <- compiler::enableJIT(0L)
  defer(compiler::enableJIT(jit))

  finished <- FALSE
  scoped <- function() {
    defer({
      setTimeLimit(elapsed = 0.1)
      renv_test_spin(0.3)
      finished <<- TRUE
    })
  }

  expect_error({
    scoped()
    renv_test_spin(0.3)
  })

  expect_true(finished)

})

test_that("renv_scope_options inside catch does not leak", {

  wrapper <- function() {
    renv_scope_options(renv.test.option = "original")
    catch({
      renv_scope_options(renv.test.option = "modified")
      expect_equal(getOption("renv.test.option"), "modified")
    })
    getOption("renv.test.option")
  }

  expect_equal(wrapper(), "original")

})

test_that("assignments inside catch are visible to the caller", {

  wrapper <- function() {
    x <- 1
    catch({ x <- 42 })
    x
  }

  expect_equal(wrapper(), 42)

})

test_that("nested catch scopes correctly", {

  wrapper <- function() {
    renv_scope_options(renv.test.option = "outer")
    catch({
      renv_scope_options(renv.test.option = "middle")
      catch({
        renv_scope_options(renv.test.option = "inner")
        expect_equal(getOption("renv.test.option"), "inner")
      })
      expect_equal(getOption("renv.test.option"), "middle")
    })
    getOption("renv.test.option")
  }

  expect_equal(wrapper(), "outer")

})
