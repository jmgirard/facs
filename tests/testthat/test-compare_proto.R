# test uncoded = "warn" ---------------------------------------------------------
testthat::test_that("uncoded = 'warn' gives NA for prototypes with uncoded AUs", {
  s <- scheme(list(occurrence = c(1, 2, 4), intensity = numeric(),
                   asymmetry = numeric()))
  p <- data.frame(
    source = "test",
    emotion = c("inside", "outside"),
    config_num = 1L,
    code = c("1+2", "1+2+5")
  )
  testthat::expect_warning(
    out <- compare_to_prototypes(coding("1+2"), s, proto = p),
    "not your scheme"
  )
  testthat::expect_equal(out[[1]], c(inside_1 = 1, outside_1 = NA_real_))
})

testthat::test_that("uncoded = 'warn' scores in-scheme prototypes as usual", {
  s <- scheme(list(occurrence = c(1, 2, 4), intensity = numeric(),
                   asymmetry = numeric()))
  p <- data.frame(
    source = "test",
    emotion = c("inside", "outside"),
    config_num = 1L,
    code = c("1+4", "1+2+5")
  )
  out <- suppressWarnings(
    compare_to_prototypes(coding("1+2"), s, proto = p, output = "closest")
  )
  testthat::expect_equal(out[[1]], c(inside_1 = 0.5))
})
