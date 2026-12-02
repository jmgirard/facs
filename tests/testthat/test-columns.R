# test columns_to_coding() -----------------------------------------------------
testthat::test_that("columns_to_coding() reverses the coding matrices", {
  x <- suppressMessages(suppressWarnings(
    coding(random_codings(2000, seed = 3), error = FALSE)
  ))
  s <- scheme_full
  out <- columns_to_coding(occurrence(x, s), intensity(x, s), asymmetry(x, s))
  # asymmetry() writes "S" for a code with no prefix, so an S prefix is lost
  expected <- gsub("(^|\\+)S(?=[0-9])", "\\1", as.character(x), perl = TRUE)
  # scheme_full has no intensity column for 45, 46, 63, 64, 68, 69, or 83, so
  # a letter on one of them is lost
  expected <- gsub(
    "(^|\\+)([A-Z]?(45|46|63|64|68|69|83))[A-E]", "\\1\\2", expected
  )
  testthat::expect_s3_class(out, "facs_coding")
  testthat::expect_equal(as.character(out), expected)
  # The character form of intensity() works too
  out_chr <- columns_to_coding(
    occurrence(x, s), intensity(x, s, type = "character"), asymmetry(x, s)
  )
  testthat::expect_equal(as.character(out_chr), expected)
})

testthat::test_that("columns_to_coding() reads code numbers from column names", {
  tab <- data.frame(AU01 = c(1, 0), AU12_c = c(1, 1), `25` = c(0, 1),
                    check.names = FALSE)
  testthat::expect_equal(
    as.character(columns_to_coding(tab)), c("1+12", "12+25")
  )
  m <- matrix(c(1, 0, 0, 1), 2, dimnames = list(NULL, c("O01", "O12")))
  testthat::expect_equal(as.character(columns_to_coding(m)), c("1", "12"))
  testthat::expect_equal(
    as.character(columns_to_coding(data.frame(AU1 = c(TRUE, FALSE)))),
    c("1", "0")
  )
})

testthat::test_that("columns_to_coding() takes presence from any argument", {
  int <- data.frame(AU06 = c(2, 0, NA), AU12 = c("C", "0", "A"))
  testthat::expect_equal(
    as.character(columns_to_coding(intensity = int)),
    c("6B+12C", "0", "12A")
  )
  asym <- data.frame(A12 = c("L", "S", NA))
  testthat::expect_equal(
    as.character(columns_to_coding(asymmetry = asym, fill = NA)),
    c("L12", "12", NA)
  )
  # Occurrence decides presence; intensity and asymmetry add letters
  occ <- data.frame(O12 = c(1, 1, 0))
  int <- data.frame(I12 = c(3, NA, 0))
  asym <- data.frame(A12 = c("R", NA, NA))
  testthat::expect_equal(
    as.character(columns_to_coding(occ, int, asym)),
    c("R12C", "12", "0")
  )
})

testthat::test_that("columns_to_coding() needs asymmetry for a one-sided visibility code", {
  x <- coding("L73+R12")
  s <- scheme_full
  testthat::expect_equal(
    columns_to_coding(occurrence(x, s), intensity(x, s), asymmetry(x, s)), x
  )
  testthat::expect_error(
    columns_to_coding(occurrence(x, s)), "not visible or unscorable"
  )
})

testthat::test_that("columns_to_coding() leaves NA cells out", {
  occ <- data.frame(O06 = c(NA, NA, 1), O12 = c(1, NA, NA), O70 = c(0, NA, 1))
  testthat::expect_equal(
    as.character(columns_to_coding(occ)), c("12", NA, "6+70")
  )
})

testthat::test_that("columns_to_coding() fills rows with no code", {
  occ <- data.frame(O01 = c(0, 1), O12 = c(0, 0))
  testthat::expect_equal(as.character(columns_to_coding(occ)), c("0", "1"))
  testthat::expect_equal(
    as.character(columns_to_coding(occ, fill = NA)), c(NA, "1")
  )
  testthat::expect_error(columns_to_coding(occ, fill = "1"), "fill")
})

testthat::test_that("columns_to_coding() refuses values it cannot read", {
  testthat::expect_error(columns_to_coding(), "at least one")
  testthat::expect_error(columns_to_coding(list(AU01 = 1)), "matrix or a data frame")
  testthat::expect_error(
    columns_to_coding(data.frame(AU01 = 1, frame = 2)), "frame"
  )
  testthat::expect_error(
    columns_to_coding(data.frame(AU01_c = 1, AU01_r = 1)), "AU01_c"
  )
  testthat::expect_error(columns_to_coding(data.frame(AU01 = 2)), "0 or 1")
  testthat::expect_error(
    columns_to_coding(intensity = data.frame(AU12 = 2.4)), "Round"
  )
  testthat::expect_error(
    columns_to_coding(intensity = data.frame(AU12 = 6)), "0 to 5"
  )
  testthat::expect_error(
    columns_to_coding(intensity = data.frame(AU12 = "F")), "A to E"
  )
  testthat::expect_error(
    columns_to_coding(asymmetry = data.frame(AU12 = "Q")), "prefix"
  )
  testthat::expect_error(
    columns_to_coding(data.frame(AU01 = 1), data.frame(AU01 = c(1, 2))),
    "same number of rows"
  )
})

testthat::test_that("columns_to_coding() refuses cells that contradict", {
  testthat::expect_error(
    columns_to_coding(data.frame(O12 = c(1, 0)), data.frame(I12 = c(2, 3))),
    "row 2"
  )
  testthat::expect_error(
    columns_to_coding(data.frame(O12 = 1), data.frame(I12 = 0)),
    "row 1"
  )
  testthat::expect_error(
    columns_to_coding(data.frame(O12 = 0), asymmetry = data.frame(A12 = "L")),
    "row 1"
  )
})

testthat::test_that("columns_to_coding() applies the coding() checks", {
  occ <- data.frame(AU26 = c(1, 1), AU27 = c(1, 0))
  testthat::expect_error(columns_to_coding(occ), "mutually-exclusive")
  out <- suppressMessages(columns_to_coding(occ, error = FALSE))
  testthat::expect_equal(as.character(out), c(NA, "26"))
  cnd <- rlang::catch_cnd(columns_to_coding(occ), classes = "error")
  testthat::expect_equal(rlang::call_name(cnd$call), "columns_to_coding")
})

testthat::test_that("columns_to_coding() errors name columns_to_coding()", {
  for (expr in list(
    quote(columns_to_coding(data.frame(frame = 1))),
    quote(columns_to_coding(data.frame(AU01 = 2))),
    quote(columns_to_coding(data.frame(O12 = 0), data.frame(I12 = 2)))
  )) {
    cnd <- rlang::catch_cnd(eval(expr), classes = "error")
    testthat::expect_equal(rlang::call_name(cnd$call), "columns_to_coding")
  }
})

testthat::test_that("columns_to_coding() reads columns that are all NA", {
  # read.csv() gives a logical column for an empty spreadsheet column
  int <- data.frame(AU06 = c(1, 2), AU12 = c(NA, NA))
  testthat::expect_equal(
    as.character(columns_to_coding(intensity = int)), c("6A", "6B")
  )
  occ <- data.frame(O06 = c(1, 0), O12 = c(1, 1))
  asym <- data.frame(A06 = c(NA, NA), A12 = c("L", NA))
  testthat::expect_equal(
    as.character(columns_to_coding(occ, asymmetry = asym)), c("6+L12", "12")
  )
})

testthat::test_that("columns_to_coding() reads all-NA columns of any type", {
  testthat::expect_equal(
    as.character(columns_to_coding(
      data.frame(AU12 = 1), asymmetry = data.frame(A12 = NA_real_)
    )),
    "12"
  )
})

testthat::test_that("columns_to_coding() checks code numbers and fill", {
  testthat::expect_error(
    columns_to_coding(data.frame(AU2147483648 = 1)), "0 to 99"
  )
  testthat::expect_error(columns_to_coding(data.frame(AU100 = 1)), "0 to 99")
  testthat::expect_error(
    columns_to_coding(data.frame(AU12 = 1), fill = NaN), "fill"
  )
})
