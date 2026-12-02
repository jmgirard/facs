testthat::test_that("coding works", {
  testthat::expect_true(all(check_coding(
    c("U12A", "L12", "12B", "12", "U12A+L20B", "1+2+4")
  )))
  testthat::expect_false(check_coding("Q12A"))
  testthat::expect_false(check_coding("12P"))
  testthat::expect_false(check_coding(""))
  testthat::expect_false(check_coding("A"))
  testthat::expect_false(check_coding("AU12"))
  testthat::expect_false(check_coding("1++2"))
  testthat::expect_false(check_coding("1+3+"))

  testthat::expect_equal(
    validate_coding("L12B + R2C"),
    "R2C+L12B", 
    ignore_attr = TRUE
  )
})

testthat::test_that("the repeated-code error names each string", {
  cnd <- rlang::catch_cnd(coding(c("1+1", "2+4", "6+6")), classes = "error")
  testthat::expect_match(conditionMessage(cnd), '(1) "1+1"', fixed = TRUE)
  testthat::expect_match(conditionMessage(cnd), '(3) "6+6"', fixed = TRUE)
})

testthat::test_that("exclusive pairs are matched by code number", {
  # Letters no longer let a pair from facs_exclusives through
  refused <- c("5C+43", "L5+43", "R5+L43", "5+L7E", "51B+52", "L26+27C")
  for (r in refused) {
    testthat::expect_error(coding(r), "mutually-exclusive", info = r)
  }
  testthat::expect_true(all(is.na(suppressMessages(
    coding(refused, error = FALSE)
  ))))
})

testthat::test_that("exclusive pairs follow the letters in facs_exclusives", {
  # 5 is an alternative to 7 only at intensity E
  testthat::expect_no_error(coding("5+7D"))
  # 16 is an alternative to 28 unless 28 is in the upper lip only
  testthat::expect_error(coding("16+28"), "mutually-exclusive")
  testthat::expect_error(coding("16+B28"), "mutually-exclusive")
  testthat::expect_no_error(coding("16+25+T28"))
  # 22 is an alternative to 28 when the two share a lip
  for (r in c("22+28", "22+T28", "B22+28", "T22+T28", "B22+B28")) {
    testthat::expect_error(coding(r), "mutually-exclusive", info = r)
  }
  testthat::expect_no_error(coding(c("T22+B28", "B22+T28")))
})

testthat::test_that("neutral is not scored with an AU or AD, nor 0 or 74 for a side", {
  for (r in c("0+12", "0+19", "0+51", "L0", "R74", "A74")) {
    testthat::expect_error(coding(r), "neutral", info = r)
  }
  testthat::expect_true(all(is.na(suppressMessages(
    coding(c("0+12", "R74"), error = FALSE)
  ))))
  # Supplementary codes, such as 50 (speech) and 70 to 73, may go with 0
  testthat::expect_equal(
    as.character(coding(c("0", "74", "0+50", "0+70", "L73"))),
    c("0", "74", "0+50", "0+70", "L73")
  )
})

testthat::test_that("coding() warns about codes outside facs_codes and keeps them", {
  testthat::expect_warning(
    out <- coding(c("1+99", "41", "L41B")),
    "41, 99"
  )
  testthat::expect_equal(as.character(out), c("1+99", "41", "L41B"))
  testthat::expect_no_warning(coding(c("1+2", "L73", "0+50")))
})

testthat::test_that("events_to_bins() warns once about codes outside facs_codes", {
  ev <- data.frame(code = c("1", "99"), start = c(0, 0), stop = c(1, 1))
  warnings <- list()
  withCallingHandlers(
    events_to_bins(ev, width = 0.5),
    warning = function(w) {
      warnings[[length(warnings) + 1]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_length(warnings, 1)
  testthat::expect_equal(rlang::call_name(warnings[[1]]$call), "events_to_bins")
})

testthat::test_that("align_bins() warns once about codes outside facs_codes", {
  b <- events_to_bins(
    data.frame(code = "1", start = 0, stop = 1),
    width = 1
  )
  b$coding <- "1+99"
  warnings <- list()
  withCallingHandlers(
    align_bins(b, b),
    warning = function(w) {
      warnings[[length(warnings) + 1]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_length(warnings, 1)
  testthat::expect_equal(rlang::call_name(warnings[[1]]$call), "align_bins")
  b$coding <- "0+12"
  cnd <- rlang::catch_cnd(align_bins(b, b), classes = "error")
  testthat::expect_equal(rlang::call_name(cnd$call), "align_bins")
})

testthat::test_that("coding() compares code numbers, so 1 and 01 repeat", {
  testthat::expect_error(coding("1+01"), "repeated")
  testthat::expect_error(coding("0+00"), "repeated")
})

testthat::test_that("coding() drops AU and AD labels before code numbers", {
  testthat::expect_equal(
    as.character(coding(c("AU1+AU12B+AD19", "au 6 + au12", "AUL12C", NA))),
    c("1+12B+19", "6+12", "L12C", NA)
  )
  # A label without a number is still invalid
  testthat::expect_error(coding("AU"), "not valid")
  # check_coding() does no cleaning, so it still refuses labels
  testthat::expect_false(check_coding("AU12"))
})

testthat::test_that("coding() drops leading zeros from code numbers", {
  testthat::expect_equal(
    as.character(coding(c("AU06+AU12", "01+L02B", "00"))),
    c("6+12", "1+L2B", "0")
  )
})

testthat::test_that("coding() still refuses three-digit numbers", {
  testthat::expect_error(coding("001"), "not valid")
  testthat::expect_error(coding("L012"), "not valid")
})
