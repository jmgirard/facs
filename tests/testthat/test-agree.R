# agree_occurrence(match_intensity = TRUE) -------------------------------------

testthat::test_that("agree_occurrence() gives the Guide's ratio", {
  # Investigator's Guide, p. 18: 1+5+7+22 and 1+7+16 agree on 2 of 7 AUs
  s <- scheme(list(occurrence = c(1, 5, 7, 16, 22), intensity = c(5, 7),
    asymmetry = numeric()))
  a <- agree_occurrence(coding("1+5+7+22"), coding("1+7+16"), scheme = s)
  testthat::expect_equal(a$overall, 4 / 7)
  a <- agree_occurrence(coding("1+5+7B+22"), coding("1+7B+16"), scheme = s,
    match_intensity = TRUE)
  testthat::expect_equal(a$overall, 4 / 7)
})

testthat::test_that("match_intensity counts a different letter as a disagreement", {
  s <- scheme(list(occurrence = c(1, 12), intensity = 12, asymmetry = 12))
  c1 <- coding(c("1+12B", "12", "12C", "1B"))
  c2 <- coding(c("1+12C", "12C", "12C", "1C"))
  loose <- agree_occurrence(c1, c2, scheme = s)
  strict <- agree_occurrence(c1, c2, scheme = s, match_intensity = TRUE)
  testthat::expect_equal(unname(loose$per_event), c(1, 1, 1, 1))
  # Event 1 agrees on 1 of 2 codes each, so 2 x 1 / 4; event 2 has 12 with no
  # letter against 12C; code 1 is not in scheme$intensity, so 1B and 1C agree
  testthat::expect_equal(unname(strict$per_event), c(0.5, 0, 1, 1))
  testthat::expect_equal(strict$overall, 2.5 / 4)
  # Code 12 is scored by both coders in 4 events and agrees in 1
  testthat::expect_equal(unname(strict$per_code), c(1, 1 / 3))
  testthat::expect_equal(unname(strict$per_pair), strict$overall)
})

testthat::test_that("match_intensity works with three coders and hidden codes", {
  s <- scheme(list(occurrence = c(1, 12), intensity = 12, asymmetry = 12))
  c1 <- coding(c("12B", "73"))
  c2 <- coding(c("12B", "12A"))
  c3 <- coding(c("12C", "12A"))
  a <- agree_occurrence(c1, c2, c3, scheme = s, match_intensity = TRUE)
  # Event 1: of the 6 ordered pairs of coders that scored 12, the 2 between
  # coders 1 and 2 match; event 2 leaves coder 1 out, and 2 and 3 match
  testthat::expect_equal(unname(a$per_event), c(2 / 6, 1))
  testthat::expect_equal(unname(a$per_pair), c(1, 0, 0.5))
  testthat::expect_equal(unname(a$drop_one), c(0.5, 0, 1))
})

testthat::test_that("match_intensity must be TRUE or FALSE", {
  s <- scheme(list(occurrence = 12, intensity = 12, asymmetry = 12))
  testthat::expect_error(
    agree_occurrence(coding("12"), coding("12"), scheme = s,
      match_intensity = NA),
    "match_intensity"
  )
})

# agree_occurrence() per_code_stats -------------------------------------------

# Three coders and 8 events: coder 3 did not code event 3, coders 1 and 2 did
# not code event 4, and coder 2 hid every code in event 5 with 73. So event 4
# has one rating for each code. Expected values are from irrCAC 1.4 (Gwet)
# with categ.labels = 0:1.
occurrence_coders <- function() {
  list(
    coding(c("1+12", "6+12", "12", NA, "1", "6", "12", "1+6")),
    coding(c("1+12", "12", "12", NA, "73", "6", "1", "1+6+12")),
    coding(c("12", "6+12", NA, "6", "1", "1+6", "12", "6"))
  )
}
occurrence_scheme <- scheme(list(occurrence = c(1, 6, 12, 15),
  intensity = 12, asymmetry = numeric()))
occurrence_stats <- c("percent", "bennett_s", "scott_pi",
  "krippendorff_alpha", "gwet_ac")

testthat::test_that("per_code_stats has one row per marked code and statistic", {
  cc <- occurrence_coders()
  out <- agree_occurrence(cc[[1]], cc[[2]], cc[[3]],
    scheme = occurrence_scheme)$per_code_stats
  testthat::expect_s3_class(out, "data.frame")
  testthat::expect_named(out, c("code", "statistic", "estimate", "events"))
  # No coder marked 15, so it has no rows; event 4 has one rating per code
  testthat::expect_identical(out$code, rep(c(1L, 6L, 12L), each = 5))
  testthat::expect_identical(out$statistic, rep(occurrence_stats, 3))
  testthat::expect_identical(out$events, rep(7L, 15))
})

testthat::test_that("per_code_stats matches irrCAC", {
  cc <- occurrence_coders()
  out <- agree_occurrence(cc[[1]], cc[[2]], cc[[3]],
    scheme = occurrence_scheme)$per_code_stats
  est <- function(code) out$estimate[out$code == code]
  testthat::expect_equal(est(1)[[1]], 13 / 21)
  testthat::expect_equal(est(1)[-1], c(0.23810, 0.18730, 0.18182, 0.28291),
    tolerance = 1e-4)
  testthat::expect_equal(est(6)[[1]], 19 / 21)
  testthat::expect_equal(est(6)[-1], c(0.80952, 0.80819, 0.79545, 0.81084),
    tolerance = 1e-4)
  testthat::expect_equal(est(12)[[1]], 17 / 21)
  testthat::expect_equal(est(12)[-1], c(0.61905, 0.61905, 0.59091, 0.61905),
    tolerance = 1e-4)
})

testthat::test_that("per_code_stats with two coders matches hand-computed values", {
  s <- scheme(list(occurrence = 12, intensity = numeric(),
    asymmetry = numeric()))
  a <- agree_occurrence(coding(c("12", "12", "0", "0")),
    coding(c("12", "0", "0", "0")), scheme = s)
  # Present has pi = 3/8, so Scott's pi has p_e = 34/64 and Gwet's AC
  # p_e = 30/64; Krippendorff's alpha has p_a = 3/4 * 7/8 + 1/8 = 25/32
  testthat::expect_equal(a$per_code_stats$estimate,
    c(3 / 4, 1 / 2, 7 / 15, 8 / 15, 9 / 17))
  testthat::expect_identical(a$per_code_stats$events, rep(4L, 5))
})

testthat::test_that("per_code_stats compares occurrence whatever match_intensity", {
  s <- scheme(list(occurrence = c(1, 12), intensity = 12, asymmetry = 12))
  c1 <- coding(c("1+12B", "12", "12C", "1B"))
  c2 <- coding(c("1+12C", "12C", "12C", "1C"))
  loose <- agree_occurrence(c1, c2, scheme = s)
  strict <- agree_occurrence(c1, c2, scheme = s, match_intensity = TRUE)
  testthat::expect_identical(strict$per_code_stats, loose$per_code_stats)
  testthat::expect_equal(loose$per_code_stats$estimate[c(1, 6)], c(1, 1))
})

testthat::test_that("per_code_stats has zero rows when no coder marks a code", {
  s <- scheme(list(occurrence = 12, intensity = numeric(),
    asymmetry = numeric()))
  out <- agree_occurrence(coding(c("0", "0")), coding(c("0", NA)),
    scheme = s)$per_code_stats
  testthat::expect_identical(nrow(out), 0L)
  testthat::expect_named(out, c("code", "statistic", "estimate", "events"))
  testthat::expect_type(out$code, "integer")
  testthat::expect_type(out$events, "integer")
})

testthat::test_that("per_code_stats is NA for a code no two coders coded", {
  s <- scheme(list(occurrence = 12, intensity = numeric(),
    asymmetry = numeric()))
  out <- agree_occurrence(coding(c("12", NA)), coding(c(NA, "0")),
    scheme = s)$per_code_stats
  testthat::expect_true(all(is.na(out$estimate)))
  testthat::expect_identical(out$events, rep(0L, 5))
})

testthat::test_that("per_code_stats takes bins", {
  s <- scheme(list(occurrence = c(6, 12), intensity = numeric(),
    asymmetry = numeric()))
  b1 <- events_to_bins(
    data.frame(code = c("12", "6+12"), start = c(0, 1), stop = c(1, 3)),
    width = 1
  )
  b2 <- events_to_bins(
    data.frame(code = c("6+12", "6"), start = c(1, 3), stop = c(3, 4)),
    width = 1
  )
  by_hand <- agree_occurrence(
    coding(c("12", "6+12", "6+12", NA)),
    coding(c(NA, "6+12", "6+12", "6")),
    scheme = s
  )
  testthat::expect_identical(
    agree_occurrence(b1, b2, scheme = s)$per_code_stats,
    by_hand$per_code_stats
  )
})

testthat::test_that("per_code_stats is NaN when chance agreement is 1", {
  # Every rating is present, so Scott's pi and Krippendorff's alpha have
  # chance agreement 1, which rounding puts just below 1 for alpha
  s <- scheme(list(occurrence = 12, intensity = numeric(),
    asymmetry = numeric()))
  a <- agree_occurrence(coding(c("12", "12", "12")),
    coding(c("12", "12", "12")), coding(c("12", "12", NA)),
    coding(c(NA, "12", NA)), scheme = s)
  testthat::expect_true(all(is.nan(a$per_code_stats$estimate[3:4])))
  testthat::expect_equal(a$per_code_stats$estimate[c(1, 2, 5)], c(1, 1, 1))
})

testthat::test_that("agree_occurrence() keeps the earlier parts' positions", {
  s <- scheme(list(occurrence = 12, intensity = numeric(),
    asymmetry = numeric()))
  a <- agree_occurrence(coding(c("12", "0")), coding(c("12", "12")),
    scheme = s)
  testthat::expect_named(a, c("overall", "per_event", "per_code", "per_pair",
    "drop_one", "scheme", "per_code_stats"))
})

testthat::test_that("summary() takes a scheme that repeats a code", {
  s <- scheme(list(occurrence = c(12, 12), intensity = numeric(),
    asymmetry = numeric()))
  a <- agree_occurrence(coding("12"), coding("0"), scheme = s)
  testthat::expect_no_error(utils::capture.output(summary(a)))
})

testthat::test_that("summary() prints per_code_stats", {
  cc <- occurrence_coders()
  a <- agree_occurrence(cc[[1]], cc[[2]], cc[[3]], scheme = occurrence_scheme)
  printed <- utils::capture.output(summary(a))
  testthat::expect_true("# Per Code Statistics" %in% printed)
  testthat::expect_true(any(grepl("krippendorff_alpha", printed)))
})

# agree_intensity() ------------------------------------------------------------

# Code 12's letters for 8 events and 3 coders, where a coder who did not score
# 12 with a letter is missing: coder 1 left it out of event 5, coder 2 out of
# event 6, and coder 3 out of event 1 and scored it without a letter in
# event 7. Expected values are from irrCAC 1.4 (Gwet) with categ.labels = 1:5.
intensity_coders <- function() {
  list(
    coding(c("12B", "12C", "12A", "12D", "1", "12B", "6A+12E", "12C")),
    coding(c("12B", "12D", "12A", "12D", "12C", "1", "12C", "12B")),
    coding(c("1", "12C", "12B", "12E", "12C", "12B", "12", "12C"))
  )
}
intensity_scheme <- scheme(list(occurrence = c(1, 6, 12),
  intensity = c(6, 12, 15), asymmetry = numeric()))

testthat::test_that("agree_intensity() returns one row per code and statistic", {
  cc <- intensity_coders()
  out <- agree_intensity(cc[[1]], cc[[2]], cc[[3]], scheme = intensity_scheme)
  testthat::expect_s3_class(out, "data.frame")
  testthat::expect_named(out, c("code", "statistic", "estimate", "events"))
  stats <- c("exact", "within_one", "bennett_s", "scott_pi",
    "krippendorff_alpha", "gwet_ac")
  # 15 is scored by nobody, so it has no rows; 6 is scored by one coder
  testthat::expect_identical(out$code, rep(c(6L, 12L), each = 6))
  testthat::expect_identical(out$statistic, rep(stats, 2))
  testthat::expect_identical(out$events, rep(c(0L, 8L), each = 6))
  testthat::expect_true(all(is.na(out$estimate[1:6])))
})

testthat::test_that("agree_intensity() matches irrCAC", {
  cc <- intensity_coders()
  est <- function(weights) {
    out <- agree_intensity(cc[[1]], cc[[2]], cc[[3]],
      scheme = intensity_scheme, weights = weights)
    stats::setNames(out$estimate[out$code == 12], out$statistic[out$code == 12])
  }
  identity <- est("identity")
  testthat::expect_equal(identity[["exact"]], 13 / 24)
  testthat::expect_equal(identity[["within_one"]], 7 / 8)
  testthat::expect_equal(
    unname(identity[3:6]), c(0.42708, 0.37218, 0.36242, 0.43934),
    tolerance = 1e-4
  )
  linear <- est("linear")
  testthat::expect_equal(linear[1:2], identity[1:2])
  testthat::expect_equal(
    unname(linear[3:6]), c(0.63542, 0.50515, 0.53086, 0.67770),
    tolerance = 1e-4
  )
  quadratic <- est("quadratic")
  testthat::expect_equal(
    unname(quadratic[3:6]), c(0.79167, 0.64706, 0.69043, 0.83497),
    tolerance = 1e-4
  )
})

testthat::test_that("agree_intensity() uses a letter only one coder gave for chance agreement, as irrCAC does", {
  # Event 2 has a letter from coder 1 only, so it is not compared, but its E
  # counts in Scott's pi and Gwet's AC's estimate of how often each letter is
  # used. Expected values are from irrCAC 1.4 with categ.labels = 1:5.
  c1 <- coding(c("12A", "12E", "12C", "12B"))
  c2 <- coding(c("12B", "1", "12C", "1"))
  c3 <- coding(c("1", "1", "12D", "12B"))
  s <- scheme(list(occurrence = 12, intensity = 12, asymmetry = 12))
  out <- agree_intensity(c1, c2, c3, scheme = s)
  testthat::expect_identical(out$events[[1]], 3L)
  testthat::expect_equal(
    out$estimate,
    c(4 / 9, 1, 0.30556, 0.25581, 0.29412, 0.31697),
    tolerance = 1e-4
  )
  out <- agree_intensity(c1, c2, c3, scheme = s, weights = "quadratic")
  testthat::expect_equal(
    out$estimate[3:6], c(0.86111, 0.85803, 0.70000, 0.88431),
    tolerance = 1e-4
  )
})

testthat::test_that("agree_intensity() with two coders is the Guide's exact agreement", {
  s <- scheme(list(occurrence = 12, intensity = 12, asymmetry = 12))
  out <- agree_intensity(
    coding(c("12A", "12B", "12C", "12D", "1")),
    coding(c("12A", "12C", "12E", "12D", "12B")),
    scheme = s
  )
  # Events 1 to 4 have 12 from both coders; letters match in 1 and 4, are one
  # apart in 2, and two apart in 3
  testthat::expect_equal(out$estimate[out$statistic == "exact"], 0.5)
  testthat::expect_equal(out$estimate[out$statistic == "within_one"], 0.75)
  testthat::expect_equal(out$events[[1]], 4L)
})

testthat::test_that("agree_intensity() takes bins", {
  s <- scheme(list(occurrence = 12, intensity = 12, asymmetry = 12))
  b1 <- events_to_bins(data.frame(code = "12B", start = 0, stop = 2), width = 1)
  b2 <- events_to_bins(
    data.frame(code = c("12B", "12C"), start = c(1, 2), stop = c(2, 3)),
    width = 1
  )
  out <- agree_intensity(b1, b2, scheme = s)
  # Only bin [1, 2) has 12 from both coders
  testthat::expect_equal(out$events[[1]], 1L)
  testthat::expect_equal(out$estimate[out$statistic == "exact"], 1)
})

testthat::test_that("agree_intensity() checks its input", {
  s <- scheme(list(occurrence = 12, intensity = 12, asymmetry = 12))
  no_int <- scheme(list(occurrence = 12, intensity = numeric(),
    asymmetry = numeric()))
  testthat::expect_error(agree_intensity(coding("12A"), scheme = s),
    "two or more")
  testthat::expect_error(
    agree_intensity(coding("12A"), coding("12A"), scheme = no_int),
    "intensity"
  )
  testthat::expect_error(
    agree_intensity(coding("12A"), coding("12A"), scheme = s,
      weights = "cubic"),
    "weights"
  )
  testthat::expect_error(
    agree_intensity(coding(c("12A", "12A")), coding("12A"), scheme = s),
    "same length"
  )
})

# agree_timing() ---------------------------------------------------------------

timing_scheme <- scheme(list(occurrence = c(1, 2, 6, 12), intensity = 12,
  asymmetry = 12))

testthat::test_that("agree_timing() pairs overlapping events and counts misses", {
  a <- data.frame(
    code = c("12", "12B", "12", "6"),
    start = c(0, 5, 10, 0),
    stop = c(2, 6, 11, 1)
  )
  b <- data.frame(
    code = c("12C", "12", "12"),
    start = c(0.1, 5.5, 20),
    stop = c(2.4, 7, 21)
  )
  out <- agree_timing(a, b, scheme = timing_scheme, tolerance = c(0.1, 0.5, 1))
  testthat::expect_named(out, c("coder1", "coder2", "code", "tolerance",
    "events", "paired", "onset", "offset", "both"))
  testthat::expect_identical(out$code, rep(c(6L, 12L), each = 3))
  testthat::expect_equal(out$tolerance, rep(c(0.1, 0.5, 1), 2))
  testthat::expect_identical(unique(out$coder1), "C1")
  testthat::expect_identical(unique(out$coder2), "C2")
  # Code 6: one event that coder 2 missed
  testthat::expect_identical(out$events[1:3], rep(1L, 3))
  testthat::expect_identical(out$paired[1:3], rep(0L, 3))
  testthat::expect_equal(out$onset[1:3], rep(0, 3))
  # Code 12: two pairs (onsets 0.1 and 0.5 apart, offsets 0.4 and 1 apart)
  # and one miss for each coder, so 4 events
  testthat::expect_identical(out$events[4:6], rep(4L, 3))
  testthat::expect_identical(out$paired[4:6], rep(2L, 3))
  testthat::expect_equal(out$onset[4:6], c(1, 2, 2) / 4)
  testthat::expect_equal(out$offset[4:6], c(0, 1, 2) / 4)
  testthat::expect_equal(out$both[4:6], c(0, 1, 2) / 4)
})

testthat::test_that("agree_timing() pairs the events that overlap most", {
  a <- data.frame(code = "12", start = 0, stop = 10)
  b <- data.frame(code = c("12", "12"), start = c(0, 3), stop = c(2, 10))
  out <- agree_timing(a, b, scheme = timing_scheme, tolerance = 0)
  # [0, 10) overlaps [3, 10) by 7 and [0, 2) by 2
  testthat::expect_identical(out$events, 2L)
  testthat::expect_equal(c(out$onset, out$offset, out$both), c(0, 0.5, 0))
  # Events that only touch do not overlap
  out <- agree_timing(
    data.frame(code = "12", start = 0, stop = 1),
    data.frame(code = "12", start = 1, stop = 2),
    scheme = timing_scheme, tolerance = 1
  )
  testthat::expect_identical(out$paired, 0L)
  testthat::expect_identical(out$events, 2L)
})

testthat::test_that("agree_timing() reads frames, splits combinations, and keeps IDs apart", {
  a <- data.frame(id = c("x", "y"), code = c("1+12", "12"),
    start = c(10, 0), stop = c(20, 5))
  b <- data.frame(id = c("x", "x"), code = c("12", "1"),
    start = c(12, 21), stop = c(20, 30))
  out <- agree_timing(a, b, scheme = timing_scheme, tolerance = c(0, 2),
    time = "frames")
  # 1: frames 10-20 against 21-30 do not overlap; 12 in x pairs (onsets 2
  # apart, offsets equal), and 12 in y has no partner
  testthat::expect_identical(out$code, c(1L, 1L, 12L, 12L))
  testthat::expect_identical(out$paired, c(0L, 0L, 1L, 1L))
  testthat::expect_identical(out$events, c(2L, 2L, 2L, 2L))
  testthat::expect_equal(out$onset, c(0, 0, 0, 0.5))
  testthat::expect_equal(out$offset, c(0, 0, 0.5, 0.5))
  # Frames 10 to 20 and 20 to 25 share frame 20, so they overlap
  out <- agree_timing(
    data.frame(code = "12", start = 10, stop = 20),
    data.frame(code = "12", start = 20, stop = 25),
    scheme = timing_scheme, tolerance = 10, time = "frames"
  )
  testthat::expect_identical(out$paired, 1L)
  testthat::expect_equal(out$both, 1)
})

testthat::test_that("agree_timing() compares each pair of coders", {
  a <- data.frame(code = "12", start = 0, stop = 2)
  b <- data.frame(code = "12", start = 0.2, stop = 2)
  c3 <- data.frame(code = "6", start = 0, stop = 2)
  out <- agree_timing(a, b, c3, scheme = timing_scheme, tolerance = 0.5,
    coder_names = c("ann", "bo", "cy"))
  testthat::expect_identical(out$coder1, c("ann", "ann", "ann", "bo", "bo"))
  testthat::expect_identical(out$coder2, c("bo", "cy", "cy", "cy", "cy"))
  testthat::expect_identical(out$code, c(12L, 6L, 12L, 6L, 12L))
  testthat::expect_equal(out$both, c(1, 0, 0, 0, 0))
  testthat::expect_identical(out$events, c(1L, 1L, 1L, 1L, 1L))
})

testthat::test_that("agree_timing() leaves out codes outside the scheme", {
  out <- agree_timing(
    data.frame(code = "4", start = 0, stop = 1),
    data.frame(code = "4", start = 0, stop = 1),
    scheme = timing_scheme, tolerance = 0
  )
  testthat::expect_identical(nrow(out), 0L)
  testthat::expect_named(out, c("coder1", "coder2", "code", "tolerance",
    "events", "paired", "onset", "offset", "both"))
})

testthat::test_that("agree_timing() checks its input", {
  ev <- data.frame(code = "12", start = 0, stop = 1)
  testthat::expect_error(
    agree_timing(ev, scheme = timing_scheme, tolerance = 1), "two or more"
  )
  testthat::expect_error(
    agree_timing(ev, ev, scheme = timing_scheme, tolerance = -1), "tolerance"
  )
  testthat::expect_error(
    agree_timing(ev, ev, scheme = timing_scheme, tolerance = Inf), "tolerance"
  )
  testthat::expect_error(
    agree_timing(ev, ev, scheme = timing_scheme), "tolerance"
  )
  testthat::expect_error(
    agree_timing(ev, data.frame(code = c("12", "12"), start = c(0, 0.5),
      stop = c(1, 2)), scheme = timing_scheme, tolerance = 1),
    "overlap"
  )
  testthat::expect_error(
    agree_timing(ev, cbind(id = "a", ev), scheme = timing_scheme,
      tolerance = 1),
    "id"
  )
  testthat::expect_error(
    agree_timing(cbind(id = NA, ev), cbind(id = "a", ev),
      scheme = timing_scheme, tolerance = 1),
    "id"
  )
  testthat::expect_error(
    agree_timing(ev, ev, scheme = timing_scheme, tolerance = 1,
      coder_names = c("a", "a")),
    "coder_names"
  )
  testthat::expect_error(
    agree_timing(ev, 1, scheme = timing_scheme, tolerance = 1),
    "data frame"
  )
})

testthat::test_that("agree_timing() takes a coder with no events", {
  none <- data.frame(code = character(), start = numeric(), stop = numeric())
  ev <- data.frame(code = "12", start = 0, stop = 1)
  out <- agree_timing(none, ev, scheme = timing_scheme, tolerance = 1)
  testthat::expect_identical(out$events, 1L)
  testthat::expect_equal(out$both, 0)
})

testthat::test_that("agree_timing() pairs events within each of many IDs", {
  ev <- data.frame(id = seq_len(3000), code = "12", start = 0, stop = 1)
  out <- agree_timing(ev, ev, scheme = timing_scheme, tolerance = 0)
  testthat::expect_identical(out$paired, 3000L)
  testthat::expect_equal(out$both, 1)
})

testthat::test_that("agree_occurrence() matches calc_specific_agreement() by default", {
  s <- scheme(list(occurrence = c(1, 2, 6, 12), intensity = numeric(),
    asymmetry = numeric()))
  x <- list(
    coding(c("1+2", "6+12", "12", "0", "1")),
    coding(c("1", "6+12", "6", "0", "1+2")),
    coding(c("1+2", "12", "12", NA, "2"))
  )
  a <- do.call(agree_occurrence, c(x, list(scheme = s)))
  occ <- lapply(x, occurrence, scheme = s)
  by_code <- vapply(seq_len(4), function(k) {
    calc_specific_agreement(vapply(occ, function(m) m[, k], numeric(5)))
  }, numeric(1))
  testthat::expect_equal(unname(a$per_code), by_code)
})
