# test fig2002 prototypes ------------------------------------------------------
testthat::test_that("fig2002 disgust uses 25, not 15, with 9+16", {
  # Table 10-1 prints "9+16+15, 26"; the 15 is a misprint for 25
  codes <- as.character(
    prototypes$code[
      prototypes$source == "fig2002" & prototypes$emotion == "disgust"
    ]
  )
  testthat::expect_true("9+16+25" %in% codes)
  testthat::expect_true("9+16+25+26" %in% codes)
  testthat::expect_false(any(grepl("(^|\\+)15\\+16(\\+|$)", codes)))
})

# test matsumoto2008 prototypes -------------------------------------------------
testthat::test_that("matsumoto2008 surprise is 1+2+5 with 25, 26, or both (#26)", {
  # Table 13.1 gives surprise as "1; 2; 5; 25 or 26"
  codes <- as.character(
    prototypes$code[
      prototypes$source == "matsumoto2008" & prototypes$emotion == "surprise"
    ]
  )
  testthat::expect_setequal(codes, c("1+2+5+25", "1+2+5+26", "1+2+5+25+26"))
})

testthat::test_that("no two prototypes repeat source, emotion, code, and special", {
  key <- as.data.frame(prototypes)[c("source", "emotion", "code", "special")]
  key$code <- as.character(key$code)
  testthat::expect_false(any(duplicated(key)))
})

# test exported data sets ------------------------------------------------------
testthat::test_that("the package exports the documented data sets only", {
  exported <- utils::data(package = "facs")$results[, "Item"]
  testthat::expect_setequal(
    exported,
    c(
      "facs_codes", "facs_exclusives", "facs_prefixes", "facs_suffixes",
      "prototypes", "scheme_full", "scheme_all_oi", "scheme_all_o",
      "scheme_aus_oia", "scheme_aus_oi", "scheme_aus_o"
    )
  )
})

testthat::test_that("the scheme variants hold the codes their names say", {
  all_codes <- facs_codes$number
  au_codes <- facs_codes$number[facs_codes$type == "AU"]
  none <- numeric()
  # 0 and 70 to 74 name no action, and the Manual does not rate the others
  no_int <- c(0, 45, 46, 63, 64, 68, 69, 70:74, 83)
  all_int <- setdiff(all_codes, no_int)
  au_int <- setdiff(au_codes, no_int)
  expect_scheme <- function(x, occ, int, asy) {
    testthat::expect_s3_class(x, "facs_scheme")
    testthat::expect_equal(as.numeric(x$occurrence), as.numeric(occ))
    testthat::expect_equal(as.numeric(x$intensity), as.numeric(int))
    testthat::expect_equal(as.numeric(x$asymmetry), as.numeric(asy))
  }
  expect_scheme(scheme_full, all_codes, all_int, all_codes)
  expect_scheme(scheme_all_oi, all_codes, all_int, none)
  expect_scheme(scheme_all_o, all_codes, none, none)
  expect_scheme(scheme_aus_oia, au_codes, au_int, au_codes)
  expect_scheme(scheme_aus_oi, au_codes, au_int, none)
  expect_scheme(scheme_aus_o, au_codes, none, none)
})

# test data references inside functions ----------------------------------------
testthat::test_that("functions refer to package data through the namespace", {
  # Lazy data is only on the search path when the package is attached, so a
  # bare reference fails in calls such as facs::check_coding() without
  # library(facs)
  data_sets <- utils::data(package = "facs")$results[, "Item"]
  ns <- asNamespace("facs")
  bare <- lapply(ls(ns, all.names = TRUE), function(name) {
    fn <- get(name, envir = ns)
    if (!is.function(fn)) return(character())
    found <- intersect(codetools::findGlobals(fn), data_sets)
    if (length(found) > 0) paste0(name, ": ", found) else character()
  })
  testthat::expect_equal(unlist(bare), character())
})

# test help pages --------------------------------------------------------------
help_db <- function() {
  # The source tree's man/ under devtools::test(), the installed help otherwise
  pkg_dir <- testthat::test_path("..", "..")
  if (dir.exists(file.path(pkg_dir, "man"))) {
    tools::Rd_db(dir = pkg_dir)
  } else {
    tools::Rd_db("facs")
  }
}

help_text <- function(topic, db = help_db()) {
  out <- utils::capture.output(
    tools::Rd2txt(
      db[[paste0(topic, ".Rd")]],
      options = list(underline_titles = FALSE)
    )
  )
  paste(out, collapse = " ")
}

testthat::test_that("facs_codes cites the 2002 Manual by its own title", {
  text <- gsub("\\s+", " ", help_text("facs_codes"))
  testthat::expect_match(
    text,
    paste(
      "Source: Ekman, P., Friesen, W. V., & Hager, J. C. (2002).",
      "Facial action coding system: The manual. Research Nexus."
    ),
    fixed = TRUE
  )
  testthat::expect_no_match(text, "measurement of facial movement", fixed = TRUE)
})

testthat::test_that("data help pages give each data set's true shape", {
  # Checks the "N rows and M columns" line on each page named for a data set
  db <- help_db()
  data_sets <- utils::data(package = "facs")$results[, "Item"]
  data_sets <- data_sets[paste0(data_sets, ".Rd") %in% names(db)]
  pattern <- "A data frame with ([0-9]+) rows and ([0-9]+) columns"
  checked <- 0
  for (name in data_sets) {
    text <- gsub("\\s+", " ", help_text(name, db))
    if (!grepl(pattern, text)) next
    stated <- as.numeric(regmatches(text, regexec(pattern, text))[[1]][-1])
    x <- get(name, envir = asNamespace("facs"))
    testthat::expect_equal(stated, dim(x), label = name)
    checked <- checked + 1
  }
  testthat::expect_gt(checked, 0)
})

testthat::test_that("facs_exclusives lists each pair once", {
  pairs <- apply(facs_exclusives, 1, function(r) paste(sort(r), collapse = "@"))
  testthat::expect_false(any(duplicated(pairs)))
  testthat::expect_equal(nrow(facs_exclusives), 46)
})
