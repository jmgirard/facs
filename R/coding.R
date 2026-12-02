# coding -----------------------------------------------------------------------
new_coding <- function(x = character()) {
  stopifnot(is.character(x))
  vctrs::new_vctr(x, class = "facs_coding")
}

validate_coding <- function(x, error = TRUE, warn = TRUE,
                            call = rlang::caller_env()) {
  # Remove all whitespace characters
  x <- gsub("\\s+", "", x)
  # Capitalize all letters
  x <- toupper(x)
  # Drop an AU or AD label before a code, as in "AU12" or "AUL12C"
  x <- gsub("(^|\\+)A[UD](?=[A-Z]?[0-9])", "\\1", x, perl = TRUE)
  # Drop a leading zero from a two-digit code number, as in "06" or "L01B"
  x <- gsub("(^|\\+)([A-Z]?)0(?=[0-9](?![0-9]))", "\\1\\2", x, perl = TRUE)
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
  # Check the rules for 0 (neutral) and 74 (unscorable)
  cnx <- check_neutral(x)
  if (!all(cnx)) {
    msg <- paste0(
      "The following elements of `x` score 0 (neutral) with an AU or AD, ",
      "or give 0 or 74 (unscorable) a prefix letter: ",
      paste(
        paste0(
          '(', which(!cnx), ') "',
          vapply(x[!cnx], paste, character(1), collapse = "+"),
          '"'
        ),
        collapse = ", "
      ),
      "."
    )
    if (error) {
      cli::cli_abort(msg, call = call)
    } else {
      cli::cli_alert_danger(msg)
      x[!cnx] <- NA_character_
    }
  }
  # Check that no visibility code is scored with a code from its area
  cvx <- check_visibility(x)
  if (!all(cvx)) {
    msg <- paste0(
      "The following elements of `x` score a visibility code (70 to 74) ",
      "with a code from the area it marks as not visible or unscorable: ",
      paste(
        paste0(
          '(', which(!cvx), ') "',
          vapply(x[!cvx], paste, character(1), collapse = "+"),
          '"'
        ),
        collapse = ", "
      ),
      "."
    )
    if (error) {
      cli::cli_abort(msg, call = call)
    } else {
      cli::cli_alert_danger(msg)
      x[!cvx] <- NA_character_
    }
  }
  # Check that 0 and the visibility codes have no intensity letter
  cix <- check_no_action_intensity(x)
  if (!all(cix)) {
    msg <- paste0(
      "The following elements of `x` give an intensity letter to 0 ",
      "(neutral) or a visibility code (70 to 74), which name no action: ",
      paste(
        paste0(
          '(', which(!cix), ') "',
          vapply(x[!cix], paste, character(1), collapse = "+"),
          '"'
        ),
        collapse = ", "
      ),
      "."
    )
    if (error) {
      cli::cli_abort(msg, call = call)
    } else {
      cli::cli_alert_danger(msg)
      x[!cix] <- NA_character_
    }
  }
  # Warn about unofficial codes and codes not scored for intensity
  if (warn) warn_codes(x, call = call)
  # Sort each coding's codes by number and recombine them into one string
  new_coding(combine_codes(x))
}

#' Create a FACS coding object
#'
#' Cleans and checks FACS coding strings, such as `"1+2+L12C"`, and returns
#' them as a `facs_coding` object for use with [occurrence()], [intensity()],
#' [asymmetry()], [agree_description()], and [compare_to_prototypes()].
#'
#' Each string is cleaned by removing whitespace, capitalizing letters, dropping
#' an `AU` or `AD` label before a code, and dropping a leading zero from a code
#' number, so `" 4 + 1b"` is read as `"4+1B"` and `"AU06+AU12B+AD19"` as
#' `"6+12B+19"`. A string is invalid if [check_coding()] rejects it, if it
#' repeats a code number, or if it contains a pair of codes listed in
#' [facs_exclusives]. Pairs are matched by code number, so letters in the string
#' do not matter unless the table's entry has a letter itself (as in `7E`; see
#' [facs_exclusives]): `"5C+43"` and `"R5+L43"` are invalid, like `"5+43"`,
#' while `"5+7D"` is valid. A string is also invalid if it scores 0 (neutral)
#' with any action unit or action descriptor, as in `"0+12"`, or gives 0 or 74
#' (unscorable) a prefix letter, as in `"L0"` or `"R74"`, since the FACS Manual
#' scores neither for one side (Ekman, Friesen, & Hager, 2002, p. 350). Neutral
#' may go with supplementary codes, as in `"0+50"`. A string is also invalid
#' if it scores a visibility code (70 to 74) with a code from the part of the
#' face that the visibility code marks as not visible or unscorable, as in
#' `"70+1"` or `"74+12"`, since an area is not scored as not visible if any
#' action that affects it can be scored (Ekman, Friesen, & Hager, 2002,
#' p. 350); [occurrence()] lists each visibility code's area. A visibility
#' code for one side may go with a code for the other side, as in
#' `"L73+R12"` (p. 331). A string is also invalid
#' if it gives an intensity letter to 0 or to the visibility codes 70 to 74,
#' as in `"0C"` or `"L70B"`, since these mark that no action was seen or that
#' the face could not be seen, not an action with a strength. The codes in
#' each valid string are sorted by number.
#'
#' A code number that is not in [facs_codes], such as 99 or the 1978 codes
#' 41, 42, and 44, gives a warning that lists those numbers, and the strings
#' that hold them are kept unless they are invalid for another reason.
#' Likewise, an intensity letter on a code that the FACS Manual does not score
#' for intensity gives a warning that lists those codes, and the strings are
#' kept unless they are invalid for another reason: 45 and 46 (pp. 39--40), 63 and 64 (p. 344), 68, 69, and 83 (pp. 321,
#' 323), and 57, 59, and 60 with the prefix M (p. 340). Software that rates
#' blinks, for example, may give 45 an intensity.
#'
#' A coding keeps its class under [c()] (with a coding first), [rep()],
#' [unique()], subsetting, and dplyr verbs such as `if_else()`, `coalesce()`,
#' and `bind_rows()`. A string or number combined with a coding, or assigned
#' into one, is read with `coding()`, so it is cleaned and checked, and an
#' invalid one is an error. Comparisons such as `x == "12+6"` also read the
#' other side with `coding()`; a string that `coding()` refuses matches no
#' coding.
#'
#' @param x A character vector of FACS coding strings, one per event. Codes
#'   are joined by `+`, and each code is a number with an optional prefix
#'   letter from [facs_prefixes] and an optional suffix letter from
#'   [facs_suffixes]. `NA` marks an event that was not coded.
#' @param error If `TRUE` (the default), an invalid string is an error. If
#'   `FALSE`, invalid strings are reported in a message and set to `NA`.
#' @return A character vector of class `facs_coding`, the same length as `x`.
#' @references Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial
#'   action coding system: The manual. Research Nexus.
#' @examples
#' coding(c("1+2+L12C", "12", NA, " 4 + 1b", "AU1+AU12B"))
#' coding(c("12", "12+12", "0+12"), error = FALSE)
#' @export
coding <- function(x, error = TRUE) {
  validate_coding(x, error = error)
}

#' Check the form of FACS coding strings
#'
#' Checks whether each string has the form of a FACS coding: one or more codes
#' joined by `+`, where each code is a one- or two-digit number with an optional
#' prefix letter from [facs_prefixes] and an optional suffix letter from
#' [facs_suffixes]. The check does not remove whitespace, change case, or drop
#' `AU` and `AD` labels, and does not check for repeated or mutually exclusive
#' codes, or that a number is an official FACS code (see [facs_codes]);
#' [coding()] does these.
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

# TRUE for each element of `x` (a list of character vectors of codes) that
# holds no code number twice, comparing numbers so that "1" and "01" match
check_duplicates <- function(x) {
  idx <- rep(seq_along(x), lengths(x))
  number <- as.numeric(gsub("[A-Z]", "", unlist(x, use.names = FALSE)))
  repeated <- duplicated(cbind(idx, number)) & !is.na(number)
  !seq_along(x) %in% idx[repeated]
}

# Joins each element of `x` (a list of character vectors of codes) into one
# string, with its codes sorted by number; an element that is NA gives NA
combine_codes <- function(x) {
  idx <- rep(seq_along(x), lengths(x))
  codes <- as.character(unlist(x, use.names = FALSE))
  number <- as.numeric(gsub("[A-Z]", "", codes))
  keep <- !is.na(codes)
  o <- order(idx[keep], number[keep])
  joined <- vapply(
    split(codes[keep][o], factor(idx[keep][o], levels = seq_along(x))),
    paste, character(1), collapse = "+"
  )
  joined[!seq_along(x) %in% idx[keep]] <- NA_character_
  names(joined) <- names(x)
  joined
}

# TRUE for each element of `x` (a list of character vectors of codes) that
# holds no pair from facs_exclusives. A code matches an entry of the table when
# its number is the entry's number, its intensity letter is the entry's when
# the entry has one (7E), and it involves the entry's lip when the entry has a
# T or B prefix (B28): a code with no T or B prefix involves both lips. Other
# letters, such as L and R, do not matter.
check_exclusives <- function(x) {
  out <- rep(TRUE, length(x))
  idx <- rep(seq_along(x), lengths(x))
  codes <- unlist(x, use.names = FALSE)
  keep <- !is.na(codes)
  idx <- idx[keep]
  codes <- split_codes(codes[keep])
  if (length(idx) == 0) return(out)
  e1 <- split_codes(facs::facs_exclusives$code1)
  e2 <- split_codes(facs::facs_exclusives$code2)
  for (r in seq_len(nrow(facs::facs_exclusives))) {
    has1 <- idx[matches_entry(codes, e1, r)]
    if (length(has1) == 0) next
    has2 <- idx[matches_entry(codes, e2, r)]
    out[intersect(has1, has2)] <- FALSE
  }
  out
}

# TRUE for each element of `x` (a list of character vectors of codes) that
# follows the FACS Manual's rules for 0 and 74 (Ekman, Friesen, & Hager, 2002,
# p. 350): neutral is not scored with any AU or AD, and neither 0 nor 74 is
# scored for one side, so neither takes a prefix letter
check_neutral <- function(x) {
  au_ad <- facs::facs_codes$number[facs::facs_codes$type %in% c("AU", "AD")]
  idx <- factor(rep(seq_along(x), lengths(x)), levels = seq_along(x))
  parts <- split_codes(unlist(x, use.names = FALSE))
  per_coding <- function(v) {
    out <- tapply(v, idx, any, default = FALSE)
    !is.na(out) & out
  }
  has_neutral <- per_coding(parts$number %in% 0)
  with_action <- per_coding(parts$number %in% setdiff(au_ad, 0))
  prefixed <- per_coding(parts$number %in% c(0, 74) & !is.na(parts$prefix))
  unname(!(has_neutral & with_action) & !prefixed)
}

# TRUE for each element of `x` (a list of character vectors of codes) with no
# visibility code (70 to 74) scored with a code from the area it marks as not
# visible or unscorable, since an area is not scored as not visible if any AU
# that affects it can be scored (Ekman, Friesen, & Hager, 2002, p. 350)
check_visibility <- function(x) {
  idx <- rep(seq_along(x), lengths(x))
  !seq_along(x) %in% idx[hidden_codes(x)]
}

# TRUE for each code of `x` (a list of character vectors of codes), in the
# order unlist() gives, that a visibility code of the same element hides
hidden_codes <- function(x) {
  idx <- rep(seq_along(x), lengths(x))
  parts <- split_codes(unlist(x, use.names = FALSE))
  out <- logical(length(idx))
  vis <- which(parts$number %in% 70:74)
  if (length(vis) == 0) return(out)
  # Pair each visibility code with every code of its element
  pos <- split(seq_along(idx), factor(idx, levels = seq_along(x)))
  others <- pos[idx[vis]]
  v <- rep(vis, lengths(others))
  o <- unlist(others, use.names = FALSE)
  hit <- hides_code(
    parts$number[v], parts$prefix[v], parts$number[o], parts$prefix[o]
  )
  out[o[hit]] <- TRUE
  out
}

# TRUE where the visibility code with number `v` and prefix letter `vp` marks
# the code with number `n` and prefix letter `p` as not visible or unscorable:
# `n` is in the area of `v` (see visibility_areas), unless `v` is for one side
# (L or R) and the code is for the other side, as in L73 with R12, which the
# FACS Manual scores when one side of the face cannot be seen (Ekman, Friesen,
# & Hager, 2002, p. 331)
hides_code <- function(v, vp, n, p) {
  in_area <- logical(length(n))
  for (a in names(visibility_areas)) {
    k <- v %in% as.numeric(a)
    in_area[k] <- n[k] %in% visibility_areas[[a]]
  }
  other_side <- (vp %in% "L" & p %in% "R") | (vp %in% "R" & p %in% "L")
  in_area & !other_side
}

# TRUE for each element of `x` (a list of character vectors of codes) that
# gives no intensity letter to 0 (neutral) or to 70 to 74 (visibility), which
# mark the absence of action or of a view of the face rather than an action
check_no_action_intensity <- function(x) {
  idx <- factor(rep(seq_along(x), lengths(x)), levels = seq_along(x))
  parts <- split_codes(unlist(x, use.names = FALSE))
  bad <- parts$number %in% c(0, 70:74) & !is.na(parts$suffix)
  out <- tapply(bad, idx, any, default = FALSE)
  unname(is.na(out) | !out)
}

# Warns once about the codes in `x` (codes, or a list of vectors of codes)
# that are not in facs_codes, and once about those with an intensity letter
# that the FACS Manual does not score for intensity
warn_codes <- function(x, call = rlang::caller_env()) {
  warn_unofficial_codes(x, call = call)
  warn_no_intensity_codes(x, call = call)
}

# Warns once about the codes in `x` with an intensity letter that the FACS
# Manual says is not scored for intensity: 45 and 46 (pp. 39-40), 63 and 64
# (p. 344), M57, M59, and M60 (p. 340), M68, 69, and M69 (p. 321), and M83
# (p. 323). 68 and 83 are matched with any prefix, since the Manual writes
# them only with M; 57 without M is head forward, which may take a letter.
warn_no_intensity_codes <- function(x, call = rlang::caller_env()) {
  parts <- split_codes(unlist(x, use.names = FALSE))
  lettered <- !is.na(parts$suffix)
  any_prefix <- parts$number %in% c(45, 46, 63, 64, 68, 69, 83)
  with_m <- parts$number %in% c(57, 59, 60) & parts$prefix %in% "M"
  hit <- lettered & (any_prefix | with_m)
  if (!any(hit)) return(invisible(character()))
  number <- parts$number[hit]
  label <- ifelse(any_prefix[hit], number, paste0("M", number))
  label <- unique(label[order(number, label)])
  cli::cli_warn(
    paste(
      "The FACS Manual does not score these codes for intensity, but they",
      "have an intensity letter:", paste(label, collapse = ", ")
    ),
    call = call
  )
  invisible(label)
}

# Warns once about the code numbers in `x` (codes, or a list of vectors of
# codes) that are not in facs_codes
warn_unofficial_codes <- function(x, call = rlang::caller_env()) {
  numbers <- split_codes(unlist(x, use.names = FALSE))$number
  unofficial <- sort(unique(setdiff(numbers, c(facs::facs_codes$number, NA))))
  if (length(unofficial) > 0) {
    cli::cli_warn(
      paste(
        "The following codes are not part of the official FACS:",
        paste(unofficial, collapse = ", ")
      ),
      call = call
    )
  }
  invisible(unofficial)
}

# The prefix letter, number, and intensity letter of each code
split_codes <- function(x) {
  x <- as.character(x)
  list(
    prefix = ifelse(grepl("^[A-Z]", x), substr(x, 1, 1), NA_character_),
    number = as.integer(gsub("[^0-9]", "", x)),
    suffix = ifelse(grepl("[A-Z]$", x), substring(x, nchar(x)), NA_character_)
  )
}

matches_entry <- function(codes, entries, r) {
  prefix <- entries$prefix[[r]]
  suffix <- entries$suffix[[r]]
  ok <- codes$number == entries$number[[r]]
  if (!is.na(suffix)) {
    ok <- ok & codes$suffix %in% suffix
  }
  if (!is.na(prefix)) {
    ok <- ok & (codes$prefix %in% prefix | !codes$prefix %in% c("T", "B"))
  }
  ok
}

# facs_coding is a vctrs vector, so it keeps its class under c(), rep(),
# unique(), and dplyr verbs. A plain string combined with a coding, or
# assigned into one, is read with coding() and so goes through its checks.

#' @export
format.facs_coding <- function(x, ...) {
  vctrs::vec_data(x)
}

# One coding per element, named as in `x`, as lapply() gives for a plain
# character vector
#' @export
as.list.facs_coding <- function(x, ...) {
  out <- vctrs::vec_chop(unname(x))
  names(out) <- names(x)
  out
}

#' @export
vec_ptype_abbr.facs_coding <- function(x, ...) {
  "coding"
}

#' @export
vec_ptype2.facs_coding.facs_coding <- function(x, y, ...) new_coding()

#' @export
vec_ptype2.facs_coding.character <- function(x, y, ...) new_coding()

#' @export
vec_ptype2.character.facs_coding <- function(x, y, ...) new_coding()

#' @export
vec_cast.facs_coding.facs_coding <- function(x, to, ...) x

#' @export
vec_cast.facs_coding.character <- function(x, to, ...,
                                           call = rlang::caller_env()) {
  validate_coding(x, call = call)
}

#' @export
vec_cast.character.facs_coding <- function(x, to, ...) {
  vctrs::vec_data(x)
}

# A number combined with or assigned into a coding is read as a code number,
# so c(x, 4L) adds "4" and x[i] <- NA_real_ marks an event as not coded

#' @export
vec_ptype2.facs_coding.double <- function(x, y, ...) new_coding()

#' @export
vec_ptype2.double.facs_coding <- function(x, y, ...) new_coding()

#' @export
vec_ptype2.facs_coding.integer <- function(x, y, ...) new_coding()

#' @export
vec_ptype2.integer.facs_coding <- function(x, y, ...) new_coding()

#' @export
vec_cast.facs_coding.double <- function(x, to, ...,
                                        call = rlang::caller_env()) {
  validate_coding(as.character(x), call = call)
}

#' @export
vec_cast.facs_coding.integer <- function(x, to, ...,
                                         call = rlang::caller_env()) {
  validate_coding(as.character(x), call = call)
}

#' @export
c.facs_coding <- function(..., recursive = FALSE, use.names = TRUE) {
  out <- vctrs::vec_c(...)
  if (!use.names) names(out) <- NULL
  out
}

# Comparisons work on the strings, as for a character vector, after reading
# the other side with coding(), so "12+6" matches "6+12". A string that
# coding() refuses is compared as it is, so it matches no coding.
#' @export
Ops.facs_coding <- function(e1, e2) {
  if (!.Generic %in% c("==", "!=", "<", ">", "<=", ">=")) {
    return(NextMethod())
  }
  get(.Generic)(coding_strings(e1), coding_strings(e2))
}

coding_strings <- function(x) {
  if (inherits(x, "facs_coding")) return(vctrs::vec_data(x))
  x <- as.character(x)
  read <- suppressMessages(suppressWarnings(
    vctrs::vec_data(validate_coding(x, error = FALSE))
  ))
  read[is.na(read)] <- x[is.na(read)]
  names(read) <- names(x)
  read
}
