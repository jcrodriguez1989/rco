context("parse")

test_that("correctly parse and deparse text", {
  code <- paste(
    "i<-0",
    "for (j in 1:3) {",
    "  i <- i^i",
    "}",
    "i",
    sep = "\n"
  )
  parsed_data <- parse_text(code)
  deparsed_data <- deparse_data(parsed_data)
  expect_equal(code, deparsed_data)
})

test_that("keep new lines", {
  code <- paste(
    "",
    "",
    "i <- 0",
    "",
    "j <- 0",
    sep = "\n"
  )
  parsed_data <- parse_text(code)
  deparsed_data <- deparse_data(parsed_data)
  expect_equal(code, deparsed_data)
})

test_that("keep long character strings without truncation", {
  long_double <- paste0('"', strrep("a", 2001), '"')
  long_single <- paste0("'", strrep("b", 1500), "'")
  long_multiline <- paste0(
    '"', strrep("c", 600), "\n", strrep("d", 600), "\n", strrep("e", 600), '"'
  )
  code <- paste(
    paste0("x <- ", long_double),
    paste0("y <- ", long_single),
    paste0("z <- ", long_multiline),
    "w <- \"[2001 chars quoted with '\\\"']\"",
    sep = "\n"
  )
  parsed_data <- parse_text(code)
  deparsed_data <- deparse_data(parsed_data)
  expect_equal(deparsed_data, code)
})

test_that("optimize_text handles long character strings", {
  long_str <- paste0('"', strrep("a", 2001), '"')
  code <- paste(
    paste0("s <- ", long_str),
    "x <- 1 + 2",
    "print(s)",
    "print(x)",
    sep = "\n"
  )
  expect_warning(
    opt_code <- optimize_text(code),
    regexp = NA
  )
  expect_true(grepl(long_str, opt_code, fixed = TRUE))
  expect_false(grepl("chars quoted with", opt_code, fixed = TRUE))
})
