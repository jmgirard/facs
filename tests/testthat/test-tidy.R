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
  out <- occurrence(coding(c("R73+L12", "R70+L1")), scheme_full)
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
  out <- intensity(coding(c("R73+L12C", "70", "12B")), s)
  testthat::expect_equal(unname(out[1, ]), c(NA, 3, 0))
  testthat::expect_equal(unname(out[2, ]), c(NA, 0, 0))
  testthat::expect_equal(unname(out[3, ]), c(0, 2, 0))
  out <- intensity(coding("R73+L12C"), s, type = "character")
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

testthat::test_that("agree_description() lines up coders' bins by time", {
  s <- scheme(list(occurrence = c(1, 6, 12), intensity = 12, asymmetry = 12))
  # Coder 1 has bins 0 to 2, and coder 2 has bins 1 to 3
  b1 <- events_to_bins(
    data.frame(code = c("12", "6+12"), start = c(0, 1), stop = c(1, 3)),
    width = 1
  )
  b2 <- events_to_bins(
    data.frame(code = c("6+12", "1"), start = c(1, 3), stop = c(3, 4)),
    width = 1
  )
  a <- agree_description(b1, b2, scheme = s)
  by_hand <- agree_description(
    coding(c("12", "6+12", "6+12", NA)),
    coding(c(NA, "6+12", "6+12", "1")),
    scheme = s
  )
  testthat::expect_equal(
    names(a$per_event),
    c("[0, 1)", "[1, 2)", "[2, 3)", "[3, 4)")
  )
  testthat::expect_equal(unname(a$per_event), unname(by_hand$per_event))
  testthat::expect_equal(a$overall, 1)
  testthat::expect_equal(a$per_code, by_hand$per_code)
  # Before, the bins were compared by position: [0, 1) against [1, 2)
  testthat::expect_true(is.nan(a$per_event[[1]]))

  a <- agree_description(b1, b2, scheme = s, coder_names = c("ann", "bo"))
  testthat::expect_equal(names(a$per_pair), "ann_bo")
  a <- agree_description(b1, b2, scheme = s, event_names = paste0("B", 1:4))
  testthat::expect_equal(names(a$per_event), paste0("B", 1:4))
})

testthat::test_that("agree_description() names bins by ID and frame", {
  s <- scheme(list(occurrence = c(1, 2), intensity = numeric(),
    asymmetry = numeric()))
  f1 <- events_to_bins(
    data.frame(id = c("a", "b"), code = "1", start = c(3, 0), stop = c(3, 0)),
    time = "frames"
  )
  f2 <- events_to_bins(
    data.frame(id = "a", code = "1+2", start = 3, stop = 4),
    time = "frames"
  )
  a <- agree_description(f1, f2, scheme = s)
  testthat::expect_equal(
    names(a$per_event),
    c("a frame 3", "a frame 4", "b frame 0")
  )
})

testthat::test_that("agree_description() checks its input", {
  s <- scheme(list(occurrence = 1, intensity = numeric(),
    asymmetry = numeric()))
  testthat::expect_error(
    agree_description(coding(c("1", "1")), coding("1"), scheme = s),
    "same length"
  )
  b <- events_to_bins(data.frame(code = "1", start = 0, stop = 1), width = 1)
  testthat::expect_error(
    agree_description(b, coding("1"), scheme = s),
    "not both"
  )
})

testthat::test_that("intensity(type = \"character\") always gives characters", {
  s <- scheme(list(occurrence = 1, intensity = 12, asymmetry = numeric()))
  out <- intensity(coding("1"), s, type = "character")
  testthat::expect_type(out, "character")
  testthat::expect_equal(unname(out[1, ]), "0")
})

testthat::test_that("a code written with a leading zero counts in the matrices", {
  s <- scheme(list(occurrence = c(1, 2), intensity = 1, asymmetry = 1))
  x <- coding("L01B")
  testthat::expect_equal(unname(occurrence(x, s)[1, ]), c(1, 0))
  testthat::expect_equal(unname(intensity(x, s)[1, ]), 2)
  testthat::expect_equal(unname(asymmetry(x, s)[1, ]), "L")
})

# test tidy() ------------------------------------------------------------------

testthat::test_that("tidy() gives one row per code", {
  out <- tidy(coding(c("1+2+L12C", NA, "0")))
  testthat::expect_identical(out, data.frame(
    event = c(1L, 1L, 1L, 2L, 3L),
    number = c(1L, 2L, 12L, NA, 0L),
    prefix = c(NA, NA, "L", NA, NA),
    intensity = c(NA, NA, "C", NA, NA),
    stringsAsFactors = FALSE
  ))
})

testthat::test_that("tidy() of no codings has no rows", {
  out <- tidy(coding(character()))
  testthat::expect_named(out, c("event", "number", "prefix", "intensity"))
  testthat::expect_equal(nrow(out), 0)
  testthat::expect_type(out$number, "integer")
})
