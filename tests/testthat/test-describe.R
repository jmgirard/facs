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

# describe_intensity() and describe_asymmetry() --------------------------------
s_lett <- scheme(list(occurrence = c(1, 12), intensity = c(1, 12),
  asymmetry = c(1, 12)))

testthat::test_that("describe_intensity() counts letters where the code is present", {
  x <- coding(c("12C", "L12B", "12", "1", NA, "73", "R12C", "6"))
  d <- describe_intensity(x, s_lett)
  # Every code gets A to E; an NA row only where the code went without a
  # letter
  testthat::expect_equal(d$code, c(rep(1L, 6), rep(12L, 6)))
  testthat::expect_equal(d$intensity, rep(c(LETTERS[1:5], NA), 2))
  testthat::expect_equal(d$present, c(rep(1L, 6), rep(4L, 6)))
  testthat::expect_equal(d$count, c(0, 0, 0, 0, 0, 1, 0, 1, 2, 0, 0, 1))
  testthat::expect_equal(d$share, d$count / d$present)
  d <- describe_intensity(coding(c("12B", "12A")), s_lett)
  testthat::expect_equal(d$intensity, LETTERS[1:5])
})

testthat::test_that("describe_asymmetry() counts prefixes, with no prefix as S", {
  x <- coding(c("12C", "L12B", "12", "1", "R12C", "S12"))
  d <- describe_asymmetry(x, s_lett)
  testthat::expect_equal(d$code, c(1L, 12L, 12L, 12L))
  testthat::expect_equal(d$prefix, c("S", "L", "R", "S"))
  testthat::expect_equal(d$count, c(1L, 1L, 1L, 3L))
  testthat::expect_equal(d$share, c(1, 1 / 5, 1 / 5, 3 / 5))
})

testthat::test_that("letter counts in bins sum to present and split by ID", {
  b <- data.frame(
    id = c("a", "a", "a", "b", "b"),
    frame = c(1, 2, 3, 1, 2),
    coding = c("12B", "L12C", "1", "12B", NA)
  )
  codes <- describe_codes(b, s_lett)
  int <- describe_intensity(b, s_lett)
  asy <- describe_asymmetry(b, s_lett)
  testthat::expect_equal(
    as.vector(tapply(int$count, int$code, sum)), codes$present
  )
  testthat::expect_equal(
    as.vector(tapply(asy$count, asy$code, sum)), codes$present
  )
  per_id <- describe_asymmetry(b, s_lett, by_id = TRUE)
  # b never has code 1 or the L prefix, but gets their rows
  testthat::expect_equal(per_id$id, c("a", "a", "a", "b", "b", "b"))
  testthat::expect_equal(per_id$prefix, c("S", "L", "S", "S", "L", "S"))
  testthat::expect_equal(per_id$count, c(1L, 1L, 1L, 0L, 0L, 1L))
  testthat::expect_equal(per_id$share, c(1, 0.5, 0.5, NA, 0, 1))
  pooled <- describe_asymmetry(b, s_lett)
  testthat::expect_equal(
    as.vector(tapply(per_id$count, paste(per_id$code, per_id$prefix), sum)),
    as.vector(tapply(pooled$count, paste(pooled$code, pooled$prefix), sum))
  )
})

testthat::test_that("letter summaries give no rows when no code is present", {
  d <- describe_intensity(coding(c("0", NA)), s_lett)
  testthat::expect_equal(nrow(d), 0)
  testthat::expect_named(d, c("code", "intensity", "present", "count",
    "share"))
  b <- data.frame(id = character(), frame = numeric(), coding = character())
  d <- describe_asymmetry(b, s_lett, by_id = TRUE)
  testthat::expect_named(d, c("id", "code", "prefix", "present", "count",
    "share"))
})

testthat::test_that("letter summaries refuse schemes they cannot read", {
  s_none <- scheme(list(occurrence = 12, intensity = numeric(),
    asymmetry = numeric()))
  testthat::expect_error(describe_intensity(coding("12"), s_none),
    "intensity")
  testthat::expect_error(describe_asymmetry(coding("12"), s_none),
    "asymmetry")
  s_twice <- scheme(list(occurrence = 12, intensity = c(12, 12),
    asymmetry = c(12, 12)))
  testthat::expect_error(describe_intensity(coding("12"), s_twice), "twice")
  testthat::expect_error(describe_asymmetry(coding("12"), s_twice), "twice")
  testthat::expect_error(
    describe_intensity(coding("12"), s_lett, by_id = TRUE), "id"
  )
})

testthat::test_that("the summaries refuse a scheme that holds NA", {
  s <- suppressWarnings(scheme(list(occurrence = c(12, NA),
    intensity = c(12, NA), asymmetry = c(12, NA))))
  for (f in list(describe_codes, cooccur_codes, describe_intensity,
    describe_asymmetry)) {
    testthat::expect_error(f(coding("12B"), s), "NA")
  }
})
