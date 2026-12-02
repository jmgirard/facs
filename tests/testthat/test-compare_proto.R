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

# test proto ---------------------------------------------------------------------
testthat::test_that("compare_to_prototypes() scores a proto with only the needed columns", {
  p <- data.frame(emotion = "joy", config_num = 1:2, code = c("6+12", "12"))
  out <- compare_to_prototypes(coding("6+12"), scheme_full, proto = p)
  testthat::expect_equal(out[[1]], c(joy_1 = 1, joy_2 = 2 / 3))
  out <- compare_to_prototypes(coding("6+12"), scheme_full, proto = as.list(p))
  testthat::expect_equal(out[[1]], c(joy_1 = 1, joy_2 = 2 / 3))  # source is matched by its exact name
  out <- compare_to_prototypes(coding("6+12"), scheme_full,
    proto = transform(p, source_note = c("a", "b")))
  testthat::expect_equal(names(out[[1]]), c("joy_1", "joy_2"))
})

testthat::test_that("compare_to_prototypes() checks proto", {
  p <- data.frame(emotion = "joy", config_num = 1L, code = "6+12")
  x <- coding("6+12")
  for (col in c("code", "emotion", "config_num")) {
    testthat::expect_error(
      compare_to_prototypes(x, scheme_full, proto = p[setdiff(names(p), col)]),
      col
    )
  }
  testthat::expect_error(
    compare_to_prototypes(x, scheme_full, proto = "6+12"),
    "data frame"
  )
})

# test NA codings ----------------------------------------------------------------
testthat::test_that("an NA coding scores NA for every configuration", {
  p <- data.frame(emotion = "joy", config_num = 1:2, code = c("6+12", "12"))
  x <- coding(c("6+12", NA))
  out <- compare_to_prototypes(x, scheme_full, proto = p)
  testthat::expect_equal(out[[1]], c(joy_1 = 1, joy_2 = 2 / 3))
  testthat::expect_equal(out[[2]], c(joy_1 = NA_real_, joy_2 = NA_real_))
  for (o in c("closest", "exact")) {
    out <- compare_to_prototypes(x, scheme_full, proto = p, output = o)
    testthat::expect_equal(out[[1]], c(joy_1 = 1))
    testthat::expect_length(out[[2]], 0)
  }
  # With every configuration dropped, an NA coding gets no scores either
  s <- scheme(list(occurrence = 12, intensity = numeric(), asymmetry = numeric()))
  out <- suppressMessages(compare_to_prototypes(coding(c("12", NA)), s,
    proto = data.frame(emotion = "pride", config_num = 1L, code = "53+64"),
    uncoded = "omit"))
  testthat::expect_length(out[[1]], 0)
  testthat::expect_length(out[[2]], 0)
})
