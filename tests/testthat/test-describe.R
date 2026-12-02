# describe_codes() -------------------------------------------------------------
s_desc <- scheme(list(occurrence = c(1, 6, 12, 25), intensity = 12,
  asymmetry = 12))

testthat::test_that("describe_codes() counts codings, leaving out NA cells", {
  x <- coding(c("6+12C", "12", NA, "73", "1", "0"))
  d <- describe_codes(x, s_desc)
  # 25 is never present, so it has no row; the NA coding and 73 (which hides
  # 1, 6, and 12) are left out of n
  testthat::expect_equal(d$code, c(1L, 6L, 12L))
  testthat::expect_equal(d$n, c(4L, 4L, 4L))
  testthat::expect_equal(d$present, c(1L, 1L, 2L))
  testthat::expect_equal(d$rate, c(0.25, 0.25, 0.5))
  testthat::expect_equal(d$events, d$present)
  dur <- grep("^duration_", names(d), value = TRUE)
  testthat::expect_true(all(is.na(unlist(d[dur]))))
})

testthat::test_that("describe_codes() finds events and durations in bins", {
  b <- data.frame(
    start = c(0, 0.5, 1, 1.5, 2, 2.5, 4, 4.5),
    coding = c("12B", "12C", "12C", NA, "12", "6+12", "12", "0")
  )
  b$stop <- b$start + 0.5
  # Rows out of order are sorted by time first
  d <- describe_codes(b[c(8, 3, 1, 5, 2, 7, 4, 6), ], s_desc)
  testthat::expect_equal(d$code, c(6L, 12L))
  testthat::expect_equal(d$n, c(7L, 7L))
  testthat::expect_equal(d$present, c(1L, 6L))
  testthat::expect_equal(d$rate, c(1, 6) / 7)
  # 12 runs from 0 to 1.5 (12B to 12C is one event), is cut by the NA bin,
  # runs from 2 to 3, and is cut by the gap from 3 to 4
  testthat::expect_equal(d$events, c(1L, 3L))
  testthat::expect_equal(d$duration_total, c(0.5, 3))
  testthat::expect_equal(d$duration_mean, c(0.5, 1))
  testthat::expect_equal(d$duration_sd, c(NA, 0.5))
  testthat::expect_equal(d$duration_min, c(0.5, 0.5))
  testthat::expect_equal(d$duration_median, c(0.5, 1))
  testthat::expect_equal(d$duration_max, c(0.5, 1.5))
})

testthat::test_that("describe_codes() counts frames, breaking at a skipped frame", {
  b <- data.frame(frame = c(10, 11, 12, 14, 15),
    coding = c("1", "1B", "1", "1", "0"))
  d <- describe_codes(b, s_desc)
  testthat::expect_equal(d$code, 1L)
  testthat::expect_equal(d$n, 5L)
  testthat::expect_equal(d$present, 4L)
  testthat::expect_equal(d$events, 2L)
  testthat::expect_equal(d$duration_total, 4)
  testthat::expect_equal(d$duration_max, 3)
  testthat::expect_equal(d$duration_min, 1)
})

testthat::test_that("describe_codes() keeps IDs apart and splits them with by_id", {
  b <- data.frame(
    id = c("a", "a", "b", "b"),
    start = c(0, 1, 1, 2),
    stop = c(1, 2, 2, 3),
    coding = c("12", "6", "12", "0")
  )
  pooled <- describe_codes(b, s_desc)
  # a's 12 ends at 1 and b's starts at 1, but they are two events
  testthat::expect_equal(pooled$events, c(1L, 2L))
  per_id <- describe_codes(b, s_desc, by_id = TRUE)
  testthat::expect_equal(per_id$id, c("a", "a", "b", "b"))
  testthat::expect_equal(per_id$code, c(6L, 12L, 6L, 12L))
  testthat::expect_equal(per_id$present, c(1L, 1L, 0L, 1L))
  testthat::expect_equal(per_id$duration_total, c(1, 1, 0, 1))
  testthat::expect_true(is.na(per_id$duration_mean[3]))
  for (col in c("n", "present", "events", "duration_total")) {
    testthat::expect_equal(
      as.vector(tapply(per_id[[col]], per_id$code, sum)),
      pooled[[col]]
    )
  }
})

testthat::test_that("describe_codes() gives no rows when nothing is present", {
  d <- describe_codes(coding(c("0", NA)), s_desc)
  testthat::expect_equal(nrow(d), 0)
  testthat::expect_named(d, c("code", "n", "present", "rate", "events",
    "duration_total", "duration_mean", "duration_sd", "duration_min",
    "duration_median", "duration_max"))
  b <- data.frame(id = character(), frame = numeric(), coding = character())
  d <- describe_codes(b, s_desc, by_id = TRUE)
  testthat::expect_equal(nrow(d), 0)
  testthat::expect_equal(names(d)[1], "id")
})

testthat::test_that("describe_codes() refuses inputs it cannot read", {
  testthat::expect_error(describe_codes("12", s_desc), "created by")
  testthat::expect_error(describe_codes(coding("12"), list()), "scheme")
  testthat::expect_error(describe_codes(coding("12"), s_desc, by_id = NA),
    "by_id")
  testthat::expect_error(describe_codes(coding("12"), s_desc, by_id = TRUE),
    "id")
  b <- data.frame(start = c(0, 0.5), stop = c(1, 1.5), coding = c("1", "6"))
  testthat::expect_error(describe_codes(b, s_desc), "rows 1 and 2")
  testthat::expect_error(describe_codes(b, s_desc, by_id = TRUE), "id")
  testthat::expect_error(describe_codes(b["coding"], s_desc), "frame")
})

# cooccur_codes() --------------------------------------------------------------
testthat::test_that("cooccur_codes() counts pairs, leaving out NA cells", {
  x <- coding(c("6+12", "12", "6+12", "1", NA, "73", "70+6+12"))
  d <- cooccur_codes(x, s_desc)
  # Ordered pairs of the codes present at least once, in the scheme's order
  testthat::expect_equal(d$code1, c(1L, 1L, 6L, 6L, 12L, 12L))
  testthat::expect_equal(d$code2, c(6L, 12L, 1L, 12L, 1L, 6L))
  # The NA coding and 73 are left out of every pair; 70 hides 1 only
  testthat::expect_equal(d$n, c(4L, 4L, 4L, 5L, 4L, 5L))
  testthat::expect_equal(d$both, c(0L, 0L, 0L, 3L, 0L, 3L))
  testthat::expect_equal(d$rate, c(0, 0, 0, 3 / 5, 0, 3 / 5))
  # 6 is present in 3 events, all with 12; 12 in 4, three with 6; 1 is
  # observed in only two of 6's events
  testthat::expect_equal(d$conditional, c(0, 0, 0, 1, 0, 3 / 4))
})

testthat::test_that("cooccur_codes() counts bins and splits them with by_id", {
  b <- data.frame(
    id = c(1, 1, 2, 2),
    frame = c(1, 2, 1, 2),
    coding = c("6+12", "12", "6", "0")
  )
  pooled <- cooccur_codes(b, s_desc)
  testthat::expect_equal(pooled$n, c(4L, 4L))
  testthat::expect_equal(pooled$both, c(1L, 1L))
  testthat::expect_equal(pooled$conditional, c(1 / 2, 1 / 2))
  per_id <- cooccur_codes(b, s_desc, by_id = TRUE)
  testthat::expect_equal(per_id$id, c(1, 1, 2, 2))
  testthat::expect_equal(per_id$both, c(1L, 1L, 0L, 0L))
  # 12 is never present for ID 2, so P(6 | 12) is NA there
  testthat::expect_equal(per_id$conditional, c(1, 1 / 2, 0, NA))
})

testthat::test_that("cooccur_codes() gives no rows with fewer than two codes", {
  d <- cooccur_codes(coding(c("12", NA)), s_desc)
  testthat::expect_equal(nrow(d), 0)
  testthat::expect_named(d,
    c("code1", "code2", "n", "both", "rate", "conditional"))
  testthat::expect_type(d$code1, "integer")
})

testthat::test_that("describe_codes() and cooccur_codes() refuse a repeated code", {
  s <- scheme(list(occurrence = c(1, 1, 12), intensity = 12, asymmetry = 12))
  testthat::expect_error(describe_codes(coding("1+12"), s), "twice")
  testthat::expect_error(cooccur_codes(coding("1+12"), s), "twice")
})
