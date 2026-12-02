# agree_description(match_intensity = TRUE) ------------------------------------

testthat::test_that("agree_description() gives the Guide's ratio", {
  # Investigator's Guide, p. 18: 1+5+7+22 and 1+7+16 agree on 2 of 7 AUs
  s <- scheme(list(occurrence = c(1, 5, 7, 16, 22), intensity = c(5, 7),
    asymmetry = numeric()))
  a <- agree_description(coding("1+5+7+22"), coding("1+7+16"), scheme = s)
  testthat::expect_equal(a$overall, 4 / 7)
  a <- agree_description(coding("1+5+7B+22"), coding("1+7B+16"), scheme = s,
    match_intensity = TRUE)
  testthat::expect_equal(a$overall, 4 / 7)
})

testthat::test_that("match_intensity counts a different letter as a disagreement", {
  s <- scheme(list(occurrence = c(1, 12), intensity = 12, asymmetry = 12))
  c1 <- coding(c("1+12B", "12", "12C", "1B"))
  c2 <- coding(c("1+12C", "12C", "12C", "1C"))
  loose <- agree_description(c1, c2, scheme = s)
  strict <- agree_description(c1, c2, scheme = s, match_intensity = TRUE)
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
  a <- agree_description(c1, c2, c3, scheme = s, match_intensity = TRUE)
  # Event 1: of the 6 ordered pairs of coders that scored 12, the 2 between
  # coders 1 and 2 match; event 2 leaves coder 1 out, and 2 and 3 match
  testthat::expect_equal(unname(a$per_event), c(2 / 6, 1))
  testthat::expect_equal(unname(a$per_pair), c(1, 0, 0.5))
  testthat::expect_equal(unname(a$drop_one), c(0.5, 0, 1))
})

testthat::test_that("match_intensity must be TRUE or FALSE", {
  s <- scheme(list(occurrence = 12, intensity = 12, asymmetry = 12))
  testthat::expect_error(
    agree_description(coding("12"), coding("12"), scheme = s,
      match_intensity = NA),
    "match_intensity"
  )
})
