testthat::test_that("extraction functions work", {
  x <- c("12", "L12", "12B", "L12B")
  testthat::expect_equal(extract_prefixes(x), c(NA, "L", NA, "L"))
  testthat::expect_equal(extract_numcodes(x), c("12", "12", "12", "12"))
  testthat::expect_equal(extract_suffixes(x), c(NA, NA, "B", "B"))
})

testthat::test_that("pull_numcodes() takes one string", {
  testthat::expect_equal(pull_numcodes("1+2+L12C"), c(1L, 2L, 12L))
  testthat::expect_error(pull_numcodes(c("1+2", "4")), "single string")
})
