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
  testthat::expect_equal(out$emotion, c("inside", "outside"))
  testthat::expect_equal(out$score, c(1, NA_real_))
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
  testthat::expect_equal(out$emotion, "inside")
  testthat::expect_equal(out$score, 0.5)
})

# test proto ---------------------------------------------------------------------
testthat::test_that("compare_to_prototypes() scores a proto with only the needed columns", {
  p <- data.frame(emotion = "joy", config_num = 1:2, code = c("6+12", "12"))
  expected <- data.frame(
    event = 1L, source = NA_character_, emotion = "joy", config_num = 1:2,
    score = c(1, 2 / 3), stringsAsFactors = FALSE
  )
  out <- compare_to_prototypes(coding("6+12"), scheme_full, proto = p)
  testthat::expect_identical(out, expected)
  out <- compare_to_prototypes(coding("6+12"), scheme_full, proto = as.list(p))
  testthat::expect_identical(out, expected)
  # source is matched by its exact name
  out <- compare_to_prototypes(coding("6+12"), scheme_full,
    proto = transform(p, source_note = c("a", "b")))
  testthat::expect_identical(out, expected)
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
  testthat::expect_equal(out$event, c(1L, 1L, 2L, 2L))
  testthat::expect_equal(out$config_num, c(1:2, 1:2))
  testthat::expect_equal(out$score, c(1, 2 / 3, NA, NA))
  for (o in c("closest", "exact")) {
    out <- compare_to_prototypes(x, scheme_full, proto = p, output = o)
    testthat::expect_equal(out$event, 1L)
    testthat::expect_equal(out$config_num, 1L)
    testthat::expect_equal(out$score, 1)
  }
  # With every configuration dropped, an NA coding gets no scores either
  s <- scheme(list(occurrence = 12, intensity = numeric(), asymmetry = numeric()))
  out <- suppressMessages(compare_to_prototypes(coding(c("12", NA)), s,
    proto = data.frame(emotion = "pride", config_num = 1L, code = "53+64"),
    uncoded = "omit"))
  testthat::expect_equal(nrow(out), 0)
  testthat::expect_named(out, c("event", "source", "emotion", "config_num",
    "score"))
})

# test the shape of the result ---------------------------------------------------
testthat::test_that("compare_to_prototypes() gives one row per coding and configuration", {
  p <- data.frame(
    source = c("a", "b", "b"),
    emotion = c("joy", "joy", "fear"),
    config_num = c(1L, 1L, 1L),
    code = c("6+12", "12", "1+2+4+5")
  )
  x <- c(coding("6+12"), "1+2+5")
  out <- compare_to_prototypes(x, scheme_full, proto = p)
  testthat::expect_identical(out, data.frame(
    event = rep(1:2, each = 3),
    source = rep(c("a", "b", "b"), 2),
    emotion = rep(c("joy", "joy", "fear"), 2),
    config_num = rep(1L, 6),
    score = c(1, 2 / 3, 0, 0, 0, 6 / 7),
    stringsAsFactors = FALSE
  ))
  out <- compare_to_prototypes(x, scheme_full, proto = p, output = "closest")
  testthat::expect_equal(out$event, 1:2)
  testthat::expect_equal(out$emotion, c("joy", "fear"))
  # Ties keep every tied configuration
  out <- compare_to_prototypes(coding("12"), scheme_full,
    proto = transform(p, code = c("12+25", "12+26", "1")), output = "closest")
  testthat::expect_equal(out$source, c("a", "b"))
})

testthat::test_that("compare_to_prototypes() needs proto's columns to be the same length", {
  p <- list(code = c("12", "6"), emotion = "joy", config_num = 1:2)
  testthat::expect_error(
    compare_to_prototypes(coding("12"), scheme_all_o, proto = p),
    "same length"
  )
})
