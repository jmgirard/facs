testthat::test_that("coding works", {
  testthat::expect_true(all(check_coding(
    c("U12A", "L12", "12B", "12", "U12A+L20B", "1+2+4")
  )))
  testthat::expect_false(check_coding("Q12A"))
  testthat::expect_false(check_coding("12P"))
  testthat::expect_false(check_coding(""))
  testthat::expect_false(check_coding("A"))
  testthat::expect_false(check_coding("AU12"))
  testthat::expect_false(check_coding("1++2"))
  testthat::expect_false(check_coding("1+3+"))

  testthat::expect_equal(
    validate_coding("L12B + R2C"),
    "R2C+L12B", 
    ignore_attr = TRUE
  )
})

testthat::test_that("the repeated-code error names each string", {
  cnd <- rlang::catch_cnd(coding(c("1+1", "2+4", "6+6")), classes = "error")
  testthat::expect_match(conditionMessage(cnd), '(1) "1+1"', fixed = TRUE)
  testthat::expect_match(conditionMessage(cnd), '(3) "6+6"', fixed = TRUE)
})

testthat::test_that("exclusive pairs are matched by code number", {
  # Letters no longer let a pair from facs_exclusives through
  refused <- c("5C+43", "L5+43", "R5+L43", "5+L7E", "51B+52", "L26+27C")
  for (r in refused) {
    testthat::expect_error(coding(r), "mutually-exclusive", info = r)
  }
  testthat::expect_true(all(is.na(suppressMessages(
    coding(refused, error = FALSE)
  ))))
})

testthat::test_that("exclusive pairs follow the letters in facs_exclusives", {
  # 5 is an alternative to 7 only at intensity E
  testthat::expect_no_error(coding("5+7D"))
  # 16 is an alternative to 28 unless 28 is in the upper lip only
  testthat::expect_error(coding("16+28"), "mutually-exclusive")
  testthat::expect_error(coding("16+B28"), "mutually-exclusive")
  testthat::expect_no_error(coding("16+25+T28"))
  # 22 is an alternative to 28 when the two share a lip
  for (r in c("22+28", "22+T28", "B22+28", "T22+T28", "B22+B28")) {
    testthat::expect_error(coding(r), "mutually-exclusive", info = r)
  }
  testthat::expect_no_error(coding(c("T22+B28", "B22+T28")))
})

testthat::test_that("neutral is not scored with an AU or AD, nor 0 or 74 for a side", {
  for (r in c("0+12", "0+19", "0+51", "L0", "R74", "A74")) {
    testthat::expect_error(coding(r), "neutral", info = r)
  }
  testthat::expect_true(all(is.na(suppressMessages(
    coding(c("0+12", "R74"), error = FALSE)
  ))))
  # Supplementary codes, such as 50 (speech) and 70 to 73, may go with 0
  testthat::expect_equal(
    as.character(coding(c("0", "74", "0+50", "0+70", "L73"))),
    c("0", "74", "0+50", "0+70", "L73")
  )
})

testthat::test_that("a visibility code is not scored with a code from its area", {
  bad <- c(
    "70+1", "71+5", "71+M61", "72+12", "72+T22", "73+12", "74+12",
    "L73+12", "L73+L12", "L73+U12", "R72+A12", "R72+H25", "70+L1"
  )
  for (r in bad) {
    testthat::expect_error(coding(r), "not visible or unscorable", info = r)
  }
  testthat::expect_error(
    coding(c("12", "1+70", "74+12")),
    '\\(2\\) "1\\+70", \\(3\\) "74\\+12"'
  )
  testthat::expect_message(
    out <- coding(c("70+1", "12"), error = FALSE),
    "not visible or unscorable"
  )
  testthat::expect_equal(as.character(out), c(NA, "12"))
  # Codes outside the area, and actions on the side that can be seen, are
  # allowed (Ekman, Friesen, & Hager, 2002, p. 331)
  ok <- c(
    "L73+R12", "R70+L1", "R71+L6", "70+6+12", "73+53", "73+21", "74+50",
    "0+70", "72+1+2"
  )
  testthat::expect_equal(
    as.character(coding(ok)),
    c("R12+L73", "L1+R70", "L6+R71", "6+12+70", "53+73", "21+73", "50+74",
      "0+70", "1+2+72")
  )
})

testthat::test_that("neutral and the visibility codes take no intensity letter", {
  testthat::expect_error(
    coding(c("0C", "74B", "L70B", "12")),
    '\\(1\\) "0C", \\(2\\) "74B", \\(3\\) "L70B"'
  )
  for (r in c("0A", "70E", "71B", "72C", "R73D", "74A")) {
    testthat::expect_error(coding(r), "intensity letter", info = r)
  }
  testthat::expect_message(
    out <- coding(c("0C", "12B"), error = FALSE),
    "intensity letter"
  )
  testthat::expect_equal(as.character(out), c(NA, "12B"))
})

testthat::test_that("coding() warns about letters on codes not scored for intensity", {
  testthat::expect_warning(
    out <- coding(c("45B", "M57C", "63A", "L46B+12")),
    "45, 46, M57, 63"
  )
  testthat::expect_equal(
    as.character(out), c("45B", "M57C", "63A", "12+L46B")
  )
  for (r in c("64B", "M68C", "69A", "M69B", "M83D")) {
    testthat::expect_warning(coding(r), "intensity", info = r)
  }
  # 59 and 60 are not in facs_codes, so they also get that warning
  testthat::expect_warning(
    testthat::expect_warning(coding("M59B+M60C"), "M59, M60"),
    "not part of the official FACS"
  )
  testthat::expect_no_warning(
    coding(c("57C", "61B", "M61B", "M55C", "51E", "L70", "0", "45", "M57"))
  )
})

testthat::test_that("coding() warns about codes outside facs_codes and keeps them", {
  testthat::expect_warning(
    out <- coding(c("1+99", "41", "L41B")),
    "41, 99"
  )
  testthat::expect_equal(as.character(out), c("1+99", "41", "L41B"))
  testthat::expect_no_warning(coding(c("1+2", "L73", "0+50")))
})

testthat::test_that("events_to_bins() warns once about codes outside facs_codes", {
  ev <- data.frame(code = c("1", "99"), start = c(0, 0), stop = c(1, 1))
  warnings <- list()
  withCallingHandlers(
    events_to_bins(ev, width = 0.5),
    warning = function(w) {
      warnings[[length(warnings) + 1]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_length(warnings, 1)
  testthat::expect_equal(rlang::call_name(warnings[[1]]$call), "events_to_bins")
})

testthat::test_that("align_bins() warns once about codes outside facs_codes", {
  b <- events_to_bins(
    data.frame(code = "1", start = 0, stop = 1),
    width = 1
  )
  b$coding <- "1+99"
  warnings <- list()
  withCallingHandlers(
    align_bins(b, b),
    warning = function(w) {
      warnings[[length(warnings) + 1]] <<- w
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_length(warnings, 1)
  testthat::expect_equal(rlang::call_name(warnings[[1]]$call), "align_bins")
  b$coding <- "0+12"
  cnd <- rlang::catch_cnd(align_bins(b, b), classes = "error")
  testthat::expect_equal(rlang::call_name(cnd$call), "align_bins")
})

testthat::test_that("coding() compares code numbers, so 1 and 01 repeat", {
  testthat::expect_error(coding("1+01"), "repeated")
  testthat::expect_error(coding("0+00"), "repeated")
})

testthat::test_that("coding() drops AU and AD labels before code numbers", {
  testthat::expect_equal(
    as.character(coding(c("AU1+AU12B+AD19", "au 6 + au12", "AUL12C", NA))),
    c("1+12B+19", "6+12", "L12C", NA)
  )
  # A label without a number is still invalid
  testthat::expect_error(coding("AU"), "not valid")
  # check_coding() does no cleaning, so it still refuses labels
  testthat::expect_false(check_coding("AU12"))
})

testthat::test_that("coding() drops leading zeros from code numbers", {
  testthat::expect_equal(
    as.character(coding(c("AU06+AU12", "01+L02B", "00"))),
    c("6+12", "1+L2B", "0")
  )
})

testthat::test_that("coding() still refuses three-digit numbers", {
  testthat::expect_error(coding("001"), "not valid")
  testthat::expect_error(coding("L012"), "not valid")
})

# facs_coding as a vctrs vector ------------------------------------------------

testthat::test_that("codings keep their class when combined and repeated", {
  x <- coding(c("1+2", "6+12", NA))
  testthat::expect_s3_class(c(x, x), "facs_coding")
  testthat::expect_s3_class(rep(x, 2), "facs_coding")
  testthat::expect_s3_class(unique(c(x, x)), "facs_coding")
  testthat::expect_s3_class(rev(x), "facs_coding")
  testthat::expect_s3_class(x[2:3], "facs_coding")
  testthat::expect_s3_class(x[[1]], "facs_coding")
  testthat::expect_s3_class(vctrs::vec_c(x, x), "facs_coding")
  testthat::expect_equal(length(unique(c(x, x))), 3)
})

testthat::test_that("plain strings combined with a coding are read with coding()", {
  x <- coding(c("1+2", NA))
  out <- c(x, "12 + au6")
  testthat::expect_s3_class(out, "facs_coding")
  testthat::expect_equal(as.character(out), c("1+2", NA, "6+12"))
  testthat::expect_s3_class(vctrs::vec_c("12", x), "facs_coding")
  x[2] <- "4"
  testthat::expect_s3_class(x, "facs_coding")
  testthat::expect_equal(as.character(x), c("1+2", "4"))
  testthat::expect_true(coding("6+12") == "12+6")
})

testthat::test_that("an invalid string combined with a coding is an error", {
  x <- coding(c("1+2", NA))
  testthat::expect_error(c(x, "12x"), '"12X"', fixed = TRUE)
  testthat::expect_error(x[1] <- "12+12", '"12+12"', fixed = TRUE)
  testthat::expect_error(x[[1]] <- "0+12", "neutral")
})

testthat::test_that("codings keep their class in data frame pipelines", {
  testthat::skip_if_not_installed("dplyr")
  x <- coding(c("1+2", "6+12", NA))
  d1 <- data.frame(id = 1:3, c = x)
  d2 <- data.frame(id = 4L, c = "12")
  testthat::expect_s3_class(dplyr::bind_rows(d1, d2)$c, "facs_coding")
  testthat::expect_s3_class(rbind(d1, d2)$c, "facs_coding")
  testthat::expect_s3_class(dplyr::if_else(is.na(x), "0", x), "facs_coding")
  testthat::expect_s3_class(dplyr::coalesce(x, "0"), "facs_coding")
  testthat::expect_s3_class(
    dplyr::case_when(is.na(x) ~ "0", .default = x),
    "facs_coding"
  )
  out <- dplyr::mutate(d1, c = dplyr::coalesce(c, "0"))
  testthat::expect_equal(as.character(out$c), c("1+2", "6+12", "0"))
  testthat::expect_error(dplyr::bind_rows(d1, data.frame(c = "1+1")), '"1+1"',
    fixed = TRUE)
})

testthat::test_that("functions accept codings that were combined", {
  s <- scheme(list(occurrence = c(1, 2, 12), intensity = 12, asymmetry = 12))
  x <- c(coding("1+2"), "12B")
  testthat::expect_equal(unname(occurrence(x, s)[2, ]), c(0, 0, 1))
  testthat::expect_equal(unname(intensity(x, s)[2, ]), 2)
  testthat::expect_equal(unname(asymmetry(x, s)[2, ]), "S")
  out <- compare_to_prototypes(x, scheme_all_o,
    proto = prototypes[prototypes$source == "du2014", ])
  testthat::expect_equal(unique(out$event), 1:2)
  testthat::skip_if_not_installed("dplyr")
  d <- dplyr::mutate(data.frame(c = x), c = dplyr::coalesce(c, "0"))
  d <- dplyr::filter(d, c != "0")
  testthat::expect_equal(unname(occurrence(d$c, s)[, "O12"]), c(0, 1))
})

testthat::test_that("lapply() over codings keeps their names", {
  x <- coding(c(a = "1+2", b = NA))
  testthat::expect_named(lapply(x, identity), c("a", "b"))
  testthat::expect_equal(sapply(x, as.character), c(a = "1+2", b = NA))
})

testthat::test_that("codings print with their strings", {
  x <- coding(c("1+2", NA))
  testthat::expect_output(print(x), "<facs_coding[2]>", fixed = TRUE)
  testthat::expect_output(print(x), "1+2", fixed = TRUE)
  testthat::expect_equal(vctrs::vec_ptype_abbr(x), "coding")
})

testthat::test_that("numbers combined with a coding are read as codes", {
  x <- coding("12")
  testthat::expect_equal(as.character(c(x, 4L)), c("12", "4"))
  x[1] <- NA_real_
  testthat::expect_true(is.na(x))
  testthat::expect_s3_class(x, "facs_coding")
})

testthat::test_that("c() on codings takes use.names and recursive", {
  x <- coding(c(a = "12"))
  testthat::expect_null(names(c(x, x, use.names = FALSE)))
  testthat::expect_s3_class(c(x, recursive = TRUE), "facs_coding")
})

testthat::test_that("comparing codings reads the other side with coding()", {
  x <- coding(c(a = "12", b = "6+12", c = NA))
  testthat::expect_equal(x == "12+6", c(a = FALSE, b = TRUE, c = NA))
  testthat::expect_equal(x == 12, c(a = TRUE, b = FALSE, c = NA))
  testthat::expect_equal(x == "missing", c(a = FALSE, b = FALSE, c = NA))
  testthat::expect_equal(x != "12", c(a = FALSE, b = TRUE, c = NA))
})
