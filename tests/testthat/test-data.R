# test fig2002 prototypes ------------------------------------------------------
testthat::test_that("fig2002 disgust uses 25, not 15, with 9+16", {
  # Table 10-1 prints "9+16+15, 26"; the 15 is a misprint for 25
  codes <- as.character(
    prototypes$code[
      prototypes$source == "fig2002" & prototypes$emotion == "disgust"
    ]
  )
  testthat::expect_true("9+16+25" %in% codes)
  testthat::expect_true("9+16+25+26" %in% codes)
  testthat::expect_false(any(grepl("(^|\\+)15\\+16(\\+|$)", codes)))
})
