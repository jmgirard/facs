# test that messages name the function the user called -------------------------
expect_call_name <- function(expr, name) {
  cnd <- rlang::catch_cnd(expr, classes = "error")
  testthat::expect_s3_class(cnd, "error")
  testthat::expect_equal(rlang::call_name(cnd$call), name)
}

testthat::test_that("events_to_bins() errors name events_to_bins()", {
  fr <- data.frame(code = c("12B", "12C"), start = c(1, 3), stop = c(3, 5))
  expect_call_name(events_to_bins(fr, time = "frames"), "events_to_bins")
  expect_call_name(events_to_bins(1, width = 1), "events_to_bins")
  expect_call_name(
    events_to_bins(data.frame(code = "1", start = 0), width = 1),
    "events_to_bins"
  )
  expect_call_name(
    events_to_bins(data.frame(code = NA_character_, start = 0, stop = 1), 1),
    "events_to_bins"
  )
  expect_call_name(
    events_to_bins(data.frame(code = "1", start = NA, stop = 1), width = 1),
    "events_to_bins"
  )
  expect_call_name(
    events_to_bins(data.frame(code = "1", start = 1, stop = 0), width = 1),
    "events_to_bins"
  )
  ev <- data.frame(code = "1", start = 0, stop = 1)
  ev$id <- list(1)
  expect_call_name(events_to_bins(ev, width = 1), "events_to_bins")
})

testthat::test_that("bins_to_events() and align_bins() errors name them", {
  expect_call_name(
    bins_to_events(data.frame(start = 0, stop = 1)),
    "bins_to_events"
  )
  expect_call_name(
    bins_to_events(data.frame(frame = 0.5, coding = "1"), time = "frames"),
    "bins_to_events"
  )
  b <- data.frame(coding = "1", start = 0, stop = 1)
  expect_call_name(
    align_bins(data.frame(coding = "1", start = NA, stop = 1), b),
    "align_bins"
  )
  b2 <- b
  b2$id <- list(1)
  expect_call_name(align_bins(b2, b2), "align_bins")
  f <- data.frame(frame = 1, coding = "1")
  expect_call_name(align_bins(transform(f, frame = 1.5), f), "align_bins")
  expect_call_name(
    align_bins(b, data.frame(coding = "1+1", start = 0, stop = 1)),
    "align_bins"
  )
  expect_call_name(
    bins_to_events(data.frame(coding = "1+1", start = 0, stop = 1)),
    "bins_to_events"
  )
  expect_call_name(bins_to_events(data.frame(), time = "bad"), "bins_to_events")
})

testthat::test_that("events_to_bins() names itself for bad codes and time", {
  expect_call_name(
    events_to_bins(data.frame(code = "1+1", start = 0, stop = 1), width = 1),
    "events_to_bins"
  )
  expect_call_name(events_to_bins(data.frame(), time = "bad"), "events_to_bins")
})

testthat::test_that("scheme() still accepts a list with its own class", {
  `[[.custom_scheme` <- function(x, i, ...) as.character(NextMethod())
  registerS3method("[[", "custom_scheme", `[[.custom_scheme`)
  s <- structure(
    list(occurrence = 1, intensity = 1, asymmetry = 1),
    class = "custom_scheme"
  )
  testthat::expect_s3_class(scheme(s), "facs_scheme")
})

testthat::test_that("coding() and scheme() messages name them", {
  expect_call_name(coding("12+12"), "coding")
  expect_call_name(coding("x"), "coding")
  expect_call_name(coding("5+43"), "coding")
  expect_call_name(scheme(list(occurrence = 1)), "scheme")
  expect_call_name(scheme(1), "scheme")
  expect_call_name(
    scheme(list(occurrence = "1", intensity = 1, asymmetry = 1)),
    "scheme"
  )
})

testthat::test_that("agree_timing() and agree_intensity() errors name themselves", {
  s <- scheme(list(occurrence = 12, intensity = 12, asymmetry = 12))
  ev <- data.frame(code = "12", start = 0, stop = 1)
  expect_call_name(
    agree_timing(ev, data.frame(code = "12", start = 1, stop = 0),
      scheme = s, tolerance = 1),
    "agree_timing"
  )
  expect_call_name(
    agree_timing(ev, data.frame(code = "abc", start = 0, stop = 1),
      scheme = s, tolerance = 1),
    "agree_timing"
  )
  expect_call_name(
    agree_intensity(coding(c("12A", "12B")), coding("12A"), scheme = s),
    "agree_intensity"
  )
  expect_call_name(
    agree_intensity(events_to_bins(ev, width = 1), coding("12A"), scheme = s),
    "agree_intensity"
  )
})

testthat::test_that("describe_codes() and its siblings' errors name them", {
  s <- scheme(list(occurrence = c(1, 12), intensity = c(1, 12),
    asymmetry = c(1, 12)))
  b <- data.frame(start = c(0, 0.5), stop = c(1, 1.5), coding = c("1", "12"))
  for (fn in c("describe_codes", "cooccur_codes", "describe_intensity",
    "describe_asymmetry")) {
    f <- function(...) do.call(fn, list(...))
    expect_call_name(f("12", s), fn)
    expect_call_name(f(coding("12"), list()), fn)
    expect_call_name(f(coding("12"), s, by_id = TRUE), fn)
    expect_call_name(f(b, s), fn)
    expect_call_name(f(b["coding"], s), fn)
    expect_call_name(f(data.frame(frame = 1.5, coding = "1"), s), fn)
    expect_call_name(f(data.frame(frame = 1, coding = "1+1"), s), fn)
  }
})
