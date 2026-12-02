testthat::test_that("parse_codes() splits codes into their parts", {
  p <- parse_codes(c("12+L12", NA, "12B+L12B"))
  testthat::expect_equal(p$event, c(1, 1, 3, 3))
  testthat::expect_equal(p$prefix, c(NA, "L", NA, "L"))
  testthat::expect_equal(p$number, c("12", "12", "12", "12"))
  testthat::expect_equal(p$suffix, c(NA, NA, "B", "B"))
})

testthat::test_that("pull_numcodes() takes one string", {
  testthat::expect_equal(pull_numcodes("1+2+L12C"), c(1L, 2L, 12L))
  testthat::expect_error(pull_numcodes(c("1+2", "4")), "single string")
})
