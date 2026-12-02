#' Split FACS codings into their codes
#'
#' Splits the codings in a `facs_coding` object into one data frame with one
#' row per code, so the parts of each code can be used directly, as in
#' counting how often each code was scored. `tidy()` is the generic from the
#' generics package, which facs re-exports.
#'
#' @param x An object created by [coding()].
#' @param ... Not used.
#' @return A data frame with one row per code, in the order of the codings
#'   and of the codes within each coding, and four columns: `event` (integer)
#'   is the position of the coding in `x`, `number` (integer) is the code
#'   number, `prefix` is the prefix letter (as in `"L"`) or `NA`, and
#'   `intensity` is the intensity letter from A to E or `NA`. An `NA` coding,
#'   for an event that was not coded, has one row with `NA` in all but
#'   `event`, so every event appears. Names on `x` are not kept.
#' @seealso [occurrence()] to turn codings into matrices, and
#'   [pull_numcodes()] to get the code numbers from a single string.
#' @examples
#' tidy(coding(c("1+2+L12C", NA)))
#' @method tidy facs_coding
#' @export
tidy.facs_coding <- function(x, ...) {
  p <- parse_codes(x)
  # An NA coding has no codes, so it gets one row of NA
  missing <- which(is.na(unname(x)))
  event <- c(p$event, missing)
  o <- order(event)
  blank <- rep(NA_character_, length(missing))
  structure(
    list(
      event = event[o],
      number = as.integer(c(p$value, blank))[o],
      prefix = c(p$prefix, blank)[o],
      intensity = c(p$suffix, blank)[o]
    ),
    class = "data.frame",
    row.names = c(NA_integer_, -length(event))
  )
}

# Splits codings into one element per code, all at once: `event` is the
# position of the coding in `x`, `number` the code number as written,
# `value` the code number as a number, and `prefix` and `suffix` the prefix
# and intensity letters or NA. NA codings have no codes.
parse_codes <- function(x) {
  x <- unname(as.character(x))
  keep <- which(!is.na(x))
  pieces <- strsplit(x[keep], "+", fixed = TRUE)
  code <- unlist(pieces, use.names = FALSE)
  pattern <- "^([A-Z]?)([0-9]{1,2})([A-Z]?)$"
  prefix <- sub(pattern, "\\1", code)
  number <- sub(pattern, "\\2", code)
  suffix <- sub(pattern, "\\3", code)
  prefix[prefix == ""] <- NA_character_
  suffix[suffix == ""] <- NA_character_
  list(
    event = rep(keep, lengths(pieces)),
    number = number,
    value = as.numeric(number),
    prefix = prefix,
    suffix = suffix
  )
}

extract_numcodes <- function(x) {
  find_matches(x, pattern = "\\d{1,2}")
}

find_matches <- function(x, pattern) {
  if (all(is.na(x))) return(NA_character_)
  matches <- regexpr(pattern, x, perl = TRUE)
  result <- rep(NA_character_, length(x))
  result[matches > 0] <- regmatches(x, matches)
  result
}

#' Turn FACS codings into matrices
#'
#' Turn a `facs_coding` object into a matrix with one row per coding and one
#' column per code in the scheme.
#'
#' * `occurrence()` has one column for each code in `scheme$occurrence`,
#'   named with an `O` and the code number (as in `O01`). A cell is 1 if the
#'   coding contains the code and 0 if not.
#' * `intensity()` has one column for each code in `scheme$intensity`, named
#'   with an `I`. A cell holds the code's intensity letter: as a number from
#'   1 (A) to 5 (E) when `type = "numerical"`, or as the letter when
#'   `type = "character"`. It is 0 (or `"0"`) if the coding does not contain
#'   the code and `NA` if the code was given without an intensity letter.
#' * `asymmetry()` has one column for each code in `scheme$asymmetry`, named
#'   with an `A`. A cell holds the code's prefix letter, `"S"` (symmetrical)
#'   if the code was given without one, or `NA` if the coding does not contain
#'   the code.
#'
#' A row is all `NA` where the coding is `NA`. A code that a coding holds but
#' the scheme's element does not list gets no column, without a message, so a
#' scheme that lists only some codes gives a matrix of just those codes. A
#' visibility code outside the scheme still hides codes, as described below.
#'
#' A coding that holds a visibility code says that part of the face could not
#' be seen or scored, so in `occurrence()` and `intensity()` the codes in that
#' part are `NA`. Each visibility code hides the codes listed with its area
#' on the FACS score sheet (Ekman, Friesen, & Hager, 2002, pp. 350, 513):
#'
#' * 70 (brows and forehead not visible) hides 1, 2, and 4.
#' * 71 (eyes not visible) hides 5, 6, 7, 43, 45, 46, and the eye positions 61
#'   to 66.
#' * 72 (lower face not visible) hides 8 to 20 and 22 to 39: the lower face
#'   AUs, the lip and jaw opening codes 25 to 27, and the mouth and nose codes
#'   8, 19, and 29 to 39.
#' * 73 (entire face not visible) and 74 (unscorable) hide all of these.
#'
#' A visibility code with a side prefix, as in `"L73"`, hides the same codes,
#' since an action could be present on the side that cannot be seen
#' (Ekman, Friesen, & Hager, 2002, p. 331). A code scored for the other side,
#' as in `"L73+R12"`, keeps its value; [coding()] refuses any other code from
#' the hidden area, as in `"73+12"` or `"L73+12"`. Head positions, code 21,
#' and the other supplementary codes are never hidden, and in `occurrence()`
#' the visibility codes' own columns are 1 or 0 like any other code.
#' `asymmetry()` is unchanged by visibility codes, since it already gives `NA`
#' for a code the coding does not contain.
#'
#' @param x An object created by [coding()].
#' @param scheme An object created by [scheme()], with at least one code in
#'   the element the function reads.
#' @param type For `intensity()`, either `"numerical"` (the default) or
#'   `"character"`.
#' @return A matrix with one row per element of `x`.
#' @seealso [columns_to_coding()] to turn these matrices, or other tables with
#'   one column per code, back into codings.
#' @references Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial
#'   action coding system: The manual. Research Nexus.
#' @examples
#' x <- coding(c("1+2+L12C", "12", NA))
#' s <- scheme(list(occurrence = c(1, 2, 12), intensity = 12, asymmetry = 12))
#' occurrence(x, s)
#' intensity(x, s)
#' intensity(x, s, type = "character")
#' asymmetry(x, s)
#'
#' # 70 hides the brow codes 1, 2, and 4, except on the side that can be seen
#' occurrence(coding(c("70", "R70+L1")), s)
#' @export
occurrence <- function(x, scheme) {
  # Validate input
  stopifnot(inherits(x, "facs_coding"))
  stopifnot(class(scheme) == "facs_scheme")
  stopifnot(length(scheme$occurrence) > 0)
  codes <- scheme$occurrence
  p <- parse_codes(x)
  present <- code_matrix(p, codes, length(x))
  out <- present + 0
  dimnames(out) <- list(seq_along(x), autopad(codes, prefix = "O"))
  out[is.na(x), ] <- NA
  out[hidden_matrix(p, codes, length(x)) & !present] <- NA
  out
}

#' @rdname occurrence
#' @export
intensity <- function(x, scheme, type = "numerical") {
  # Validate input
  stopifnot(inherits(x, "facs_coding"))
  stopifnot(class(scheme) == "facs_scheme")
  stopifnot(length(scheme$intensity) > 0)
  type <- match.arg(type, choices = c("numerical", "character"))
  codes <- scheme$intensity
  p <- parse_codes(x)
  value <- if (type == "numerical") {
    as.numeric(match(p$suffix, c("A", "B", "C", "D", "E")))
  } else {
    p$suffix
  }
  out <- code_matrix(p, codes, length(x), value = value,
                     absent = if (type == "numerical") 0 else "0")
  present <- code_matrix(p, codes, length(x))
  dimnames(out) <- list(seq_along(x), autopad(codes, prefix = "I"))
  out[is.na(x), ] <- NA
  out[hidden_matrix(p, codes, length(x)) & !present] <- NA
  out
}

#' @rdname occurrence
#' @export
asymmetry <- function(x, scheme) {
  # Validate input
  stopifnot(inherits(x, "facs_coding"))
  stopifnot(class(scheme) == "facs_scheme")
  stopifnot(length(scheme$asymmetry) > 0)
  codes <- scheme$asymmetry
  p <- parse_codes(x)
  value <- ifelse(is.na(p$prefix), "S", p$prefix)
  out <- code_matrix(p, codes, length(x), value = value,
                     absent = NA_character_)
  dimnames(out) <- list(seq_along(x), autopad(codes, prefix = "A"))
  out
}

# A matrix with one row per coding and one column per code in `codes`. A cell
# is `value` for that code in that coding (TRUE by default) where the coding
# holds the code, and `absent` where it does not.
code_matrix <- function(p, codes, n, value = TRUE, absent = FALSE) {
  value <- rep_len(value, length(p$event))
  out <- matrix(absent, nrow = n, ncol = length(codes))
  storage.mode(out) <- typeof(c(absent, value[0]))
  for (j in seq_along(codes)) {
    hit <- p$value == codes[[j]]
    out[p$event[hit], j] <- value[hit]
  }
  out
}

# TRUE where a visibility code in the coding hides the column's code, by the
# areas in `visibility_areas`
hidden_matrix <- function(p, codes, n) {
  out <- matrix(FALSE, nrow = n, ncol = length(codes))
  for (v in names(visibility_areas)) {
    events <- unique(p$event[p$value == as.numeric(v)])
    if (length(events) > 0) {
      out[events, codes %in% visibility_areas[[v]]] <- TRUE
    }
  }
  out
}

# The codes each visibility code hides, by the areas of the FACS score sheet:
# 70 the brows, 71 the eyes, 72 the lower face, and 73 and 74 all three
visibility_areas <- local({
  brows <- c(1, 2, 4)
  eyes <- c(5, 6, 7, 43, 45, 46, 61:66)
  lower <- c(8:20, 22:39)
  face <- c(brows, eyes, lower)
  list("70" = brows, "71" = eyes, "72" = lower, "73" = face, "74" = face)
})

#' Pull the code numbers from a FACS coding string
#'
#' @param x A single FACS coding string, such as `"1+2+L12C"`.
#' @return An integer vector of the code numbers in `x`, in the order given,
#'   without prefix or suffix letters.
#' @examples
#' pull_numcodes("1+2+L12C")
#' @export
pull_numcodes <- function(x) {
  if (!rlang::is_character(x, n = 1)) {
    cli::cli_abort("{.arg x} must be a single string.")
  }
  y <- strsplit(x, split = "+", fixed = TRUE)[[1]]
  numcodes <- extract_numcodes(y)
  as.integer(numcodes)
}
