# test occurrence() and intensity() --------------------------------------------
brows <- c(1, 2, 4)
eyes <- c(5, 6, 7, 43, 45, 46, 61:66)
lower <- c(8:20, 22:39)
face <- c(brows, eyes, lower)

testthat::test_that("occurrence() marks codes present and absent", {
  s <- scheme(list(occurrence = c(1, 2, 12), intensity = 12, asymmetry = 12))
  x <- coding(c("1+2+L12C", "12", NA, "0"))
  out <- occurrence(x, s)
  testthat::expect_equal(colnames(out), c("O01", "O02", "O12"))
  testthat::expect_equal(unname(out[1, ]), c(1, 1, 1))
  testthat::expect_equal(unname(out[2, ]), c(0, 0, 1))
  testthat::expect_true(all(is.na(out[3, ])))
  testthat::expect_equal(unname(out[4, ]), c(0, 0, 0))
})

testthat::test_that("occurrence() gives NA for codes that 73 and 74 hide", {
  for (code in c("73", "74")) {
    out <- occurrence(coding(code), scheme_full)
    cols <- autopad(scheme_full$occurrence, prefix = "O")
    hidden <- scheme_full$occurrence %in% face
    testthat::expect_true(all(is.na(out[1, hidden])))
    testthat::expect_false(anyNA(out[1, !hidden]))
    testthat::expect_equal(out[1, paste0("O", code)], 1)
    testthat::expect_equal(sum(out[1, !hidden]), 1)
    testthat::expect_equal(out[1, "O51"], 0)
  }
})

testthat::test_that("occurrence() hides only the area of 70, 71, and 72", {
  areas <- list("70" = brows, "71" = eyes, "72" = lower)
  for (code in names(areas)) {
    out <- occurrence(coding(code), scheme_full)
    hidden <- scheme_full$occurrence %in% areas[[code]]
    testthat::expect_true(all(is.na(out[1, hidden])))
    testthat::expect_false(anyNA(out[1, !hidden]))
  }
})

testthat::test_that("occurrence() keeps coded codes inside a hidden area", {
  out <- occurrence(coding(c("R73+L12", "70+1")), scheme_full)
  testthat::expect_equal(out[1, "O12"], 1)
  testthat::expect_equal(out[1, "O73"], 1)
  testthat::expect_true(is.na(out[1, "O06"]))
  testthat::expect_equal(out[2, "O01"], 1)
  testthat::expect_true(is.na(out[2, "O02"]))
  testthat::expect_equal(out[2, "O06"], 0)
})

testthat::test_that("occurrence() treats one-sided codes like two-sided ones", {
  for (code in c("70", "71", "72", "73")) {
    testthat::expect_equal(
      occurrence(coding(paste0("L", code)), scheme_full),
      occurrence(coding(code), scheme_full)
    )
  }
})

testthat::test_that("intensity() gives NA for hidden codes", {
  s <- scheme(list(occurrence = c(1, 12), intensity = c(1, 12, 51),
    asymmetry = 12))
  out <- intensity(coding(c("73+L12C", "70", "12B")), s)
  testthat::expect_equal(unname(out[1, ]), c(NA, 3, 0))
  testthat::expect_equal(unname(out[2, ]), c(NA, 0, 0))
  testthat::expect_equal(unname(out[3, ]), c(0, 2, 0))
  out <- intensity(coding("73+L12C"), s, type = "character")
  testthat::expect_equal(unname(out[1, ]), c(NA, "C", "0"))
})

testthat::test_that("agree_description() leaves out a coder's hidden codes", {
  s <- scheme(list(occurrence = c(1, 12), intensity = 12, asymmetry = 12))
  a <- agree_description(
    coding(c("73", "1+12")),
    coding(c("12", "1+12")),
    coding(c("12", "1")),
    scheme = s
  )
  # In event 1, coder 1 is left out of codes 1 and 12, and coders 2 and 3
  # both mark 12 present
  testthat::expect_equal(unname(a$per_event[1]), 1)
})
