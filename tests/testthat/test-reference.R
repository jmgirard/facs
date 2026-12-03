# The vectorized code gives the same results as the code before it, kept in
# helper-reference.R
codings <- suppressMessages(suppressWarnings(
  coding(random_codings(3000), error = FALSE)
))
small <- scheme(list(
  occurrence = c(1, 12, 70), intensity = c(4, 12), asymmetry = c(1, 12)
))

testthat::test_that("coding() matches the reference", {
  r <- random_codings(3000)
  testthat::expect_identical(
    suppressMessages(suppressWarnings(coding(r, error = FALSE))),
    suppressMessages(suppressWarnings(ref_validate_coding(r, error = FALSE)))
  )
  testthat::expect_identical(
    coding(c(a = "2+1", b = NA)),
    ref_validate_coding(c(a = "2+1", b = NA))
  )
})

testthat::test_that("tidy() matches the reference", {
  testthat::expect_identical(tidy(codings), ref_tidy_long(codings))
  named <- coding(c(a = "1+2", b = NA))
  testthat::expect_identical(tidy(named), ref_tidy_long(named))
})

testthat::test_that("the matrices match the reference", {
  for (s in list(scheme_full, scheme_aus_oia, small)) {
    testthat::expect_identical(occurrence(codings, s), ref_occurrence(codings, s))
    testthat::expect_identical(intensity(codings, s), ref_intensity(codings, s))
    testthat::expect_identical(
      intensity(codings, s, type = "character"),
      ref_intensity(codings, s, type = "character")
    )
    testthat::expect_identical(asymmetry(codings, s), ref_asymmetry(codings, s))
  }
})

testthat::test_that("empty input matches the reference", {
  testthat::expect_identical(coding(character()), ref_validate_coding(character()))
  testthat::expect_identical(
    occurrence(coding(character()), scheme_full),
    ref_occurrence(coding(character()), scheme_full)
  )
})

testthat::test_that("agree_occurrence() matches the reference", {
  # The reference predates per_code_stats, which other tests check
  without_stats <- function(a) {
    a$per_code_stats <- NULL
    a
  }
  set.seed(2)
  pick <- function() codings[sample(length(codings), 400)]
  c1 <- pick()
  c2 <- pick()
  c3 <- pick()
  for (s in list(scheme_aus_o, small)) {
    testthat::expect_identical(
      without_stats(agree_occurrence(c1, c2, scheme = s)),
      without_stats(ref_agree_occurrence(c1, c2, scheme = s))
    )
    testthat::expect_identical(
      without_stats(agree_occurrence(c1, c2, c3, scheme = s)),
      without_stats(ref_agree_occurrence(c1, c2, c3, scheme = s))
    )
  }
  b1 <- events_to_bins(
    data.frame(code = c("1+2", "12", "70"), start = c(0, 1, 2), stop = c(1, 2, 3)),
    width = 0.5
  )
  b2 <- events_to_bins(
    data.frame(code = c("1", "12"), start = c(0.5, 1), stop = c(1, 2.5)),
    width = 0.5
  )
  testthat::expect_identical(
    without_stats(agree_occurrence(b1, b2, scheme = small)),
    without_stats(ref_agree_occurrence(b1, b2, scheme = small))
  )
})

testthat::test_that("compare_to_prototypes() matches the reference", {
  x <- codings[1:300]
  for (out in c("all", "exact", "closest")) {
    testthat::expect_identical(
      suppressWarnings(compare_to_prototypes(x, scheme_full, output = out)),
      ref_compare_long(
        suppressWarnings(ref_compare_to_prototypes(x, scheme_full, output = out)),
        prototypes
      )
    )
    testthat::expect_identical(
      suppressWarnings(compare_to_prototypes(x, scheme_aus_o, output = out)),
      ref_compare_long(
        suppressWarnings(ref_compare_to_prototypes(x, scheme_aus_o, output = out)),
        prototypes
      )
    )
    testthat::expect_identical(
      suppressMessages(compare_to_prototypes(
        x, small, uncoded = "omit", output = out
      )),
      ref_compare_long(suppressMessages(ref_compare_to_prototypes(
        x, small, uncoded = "omit", output = out
      )), prototypes)
    )
  }
  du <- prototypes[prototypes$source == "du2014", ]
  named <- coding(c(a = "6+12", b = NA))
  testthat::expect_identical(
    compare_to_prototypes(named, scheme_full, proto = du),
    ref_compare_long(
      ref_compare_to_prototypes(named, scheme_full, proto = du), du
    )
  )
  none <- suppressWarnings(
    scheme(list(occurrence = 99, intensity = numeric(), asymmetry = numeric()))
  )
  testthat::expect_identical(
    suppressMessages(suppressWarnings(
      compare_to_prototypes(named, none, proto = du, uncoded = "omit")
    )),
    ref_compare_long(suppressMessages(suppressWarnings(
      ref_compare_to_prototypes(named, none, proto = du, uncoded = "omit")
    )), du)
  )
})
