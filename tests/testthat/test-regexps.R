
test_that("renv_regexps_escape() makes a pattern matching the text literally", {

  text <- "a.b[c](d){e}+*?^$|\\f"
  pattern <- sprintf("^%s$", renv_regexps_escape(text))

  expect_true(grepl(pattern, text))
  expect_true(grepl(pattern, text, perl = TRUE))
  expect_false(grepl(renv_regexps_escape("a.b"), "aXb"))

})
