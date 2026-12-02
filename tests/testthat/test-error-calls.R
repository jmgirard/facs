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
