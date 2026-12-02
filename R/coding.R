# coding -----------------------------------------------------------------------
new_coding <- function(x = character()) {
  stopifnot(is.character(x))
  out <- structure(x, class = "facs_coding")
  out
}

validate_coding <- function(x, error = TRUE, call = rlang::caller_env()) {
  # Remove all whitespace characters
  x <- gsub("\\s+", "", x)
  # Capitalize all letters
  x <- toupper(x)
  # Check for unallowed characters
  ccx <- check_coding(x)
  if (!all(ccx)) {
    msg <- paste0(
      "The following elements of `x` are not valid FACS codes: ",
      paste(paste0('(', which(!ccx), ') "', x[!ccx], '"'), collapse = ", ")
    )
    if (error) {
      cli::cli_abort(msg, call = call)
    } else {
      cli::cli_alert_danger(msg)
      x[!ccx] <- NA_character_
    }
  }
  # Split on plus signs
  x <- strsplit(x, split = "+", fixed = TRUE)
  # Check for duplicated codes
  cdx <- check_duplicates(x)
  if (!all(cdx)) {
    msg <- paste0(
      "The following elements of `x` contain repeated FACS codes: ",
      paste(
        paste0(
          '(', which(!cdx), ') "',
          vapply(x[!cdx], paste, character(1), collapse = "+"),
          '"'
        ),
        collapse = ", "
      )
    )
    if (error) {
      cli::cli_abort(msg, call = call)
    } else {
      cli::cli_alert_danger(msg)
      x[!cdx] <- NA_character_
    }
  }
  # Check for exclusive codes
  cex <- check_exclusives(x)
  if (!all(cex)) {
    msg <- paste0(
      "The following elements of `x` contain mutually-exclusive FACS codes: ",
      paste(
        paste0(
          '(', which(!cex), ') "',
          sapply(x[!cex], function(x) paste(x, collapse = "+")),
          '"'
        ),
        collapse = ", "
      ),
      ". Check `facs_exclusives` for the full list of exclusive codes."
    )
    if (error) {
      cli::cli_abort(msg, call = call)
    } else {
      cli::cli_alert_danger(msg)
      x[!cex] <- NA_character_
    }
  }
  # Sort by numeric components
  x <- lapply(x, sort_by_numeric)
  # Recombine into string
  x <- lapply(x, function(z) paste(z, collapse = "+"))
  x <- unlist(x)
  x[x == "NA"] <- NA_character_
  # Return
  new_coding(x)
}

#' Create a FACS coding object
#'
#' Cleans and checks FACS coding strings, such as `"1+2+L12C"`, and returns
#' them as a `facs_coding` object for use with [occurrence()], [intensity()],
#' [asymmetry()], [agree_description()], and [compare_to_prototypes()].
#'
#' Each string is cleaned by removing whitespace and capitalizing letters, so
#' `" 4 + 1b"` is read as `"4+1B"`. A string is invalid if [check_coding()]
#' rejects it, if it repeats a code number, or if it contains a pair of codes
#' listed in [facs_exclusives]. The codes in each valid string are sorted by
#' number.
#'
#' @param x A character vector of FACS coding strings, one per event. Codes
#'   are joined by `+`, and each code is a number with an optional prefix
#'   letter from [facs_prefixes] and an optional suffix letter from
#'   [facs_suffixes]. `NA` marks an event that was not coded.
#' @param error If `TRUE` (the default), an invalid string is an error. If
#'   `FALSE`, invalid strings are reported in a message and set to `NA`.
#' @return A character vector of class `facs_coding`, the same length as `x`.
#' @examples
#' coding(c("1+2+L12C", "12", NA, " 4 + 1b"))
#' coding(c("12", "12+12"), error = FALSE)
#' @export
coding <- function(x, error = TRUE) {
  validate_coding(x, error = error)
}

#' Check the form of FACS coding strings
#'
#' Checks whether each string has the form of a FACS coding: one or more
#' codes joined by `+`, where each code is a one- or two-digit number with an
#' optional prefix letter from [facs_prefixes] and an optional suffix letter
#' from [facs_suffixes]. The check does not remove whitespace or change case,
#' and does not check for repeated or mutually exclusive codes; [coding()]
#' does these. Neither function checks that a number is an official FACS code
#' (see [facs_codes]).
#'
#' @param x A character vector.
#' @return A logical vector the same length as `x`, `TRUE` where the string
#'   has the form of a FACS coding or is `NA`.
#' @examples
#' check_coding(c("1+2+L12C", "1 + 2", "12a", "AU12", NA))
#' @export
check_coding <- function(x) {
  pattern <- paste0(
    "^(?:[",
    paste(facs::facs_prefixes, collapse = ""),
    "]?\\d{1,2}[",
    paste(facs::facs_suffixes, collapse = ""),
    "]?)(?:\\+[",
    paste(facs::facs_prefixes, collapse = ""),
    "]?\\d{1,2}[",
    paste(facs::facs_suffixes, collapse = ""),
    "]?)*$"
  )
  grepl(pattern, x) | is.na(x)
}

check_duplicates <- function(x) {
  sapply(x, function(x) {
    # Remove all letters from the string
    x <- gsub("[A-Z]", "", x)
    # Check for duplicates
    length(x) == length(unique(x))
  })
}

check_exclusives <- function(x) {
  sapply(x, function(vec) {
    !any(apply(facs::facs_exclusives, MARGIN = 1, function(row) all(row %in% vec)))
  })
}

#' @method print facs_coding
#' @export
print.facs_coding <- function(x, ...) {
  print.default(unclass(x))
  cat("FACS Coding\n")
}

#' @method `[` facs_coding
#' @export
`[.facs_coding` <- function(x, i, ...) {
  result <- NextMethod("[")
  structure(result, class = class(x))
}

#' @method `[[` facs_coding
#' @export
`[[.facs_coding` <- function(x, i, ...) {
  result <- NextMethod("[[")
  structure(result, class = class(x))
}
