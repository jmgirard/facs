#' Expand required and optional codes into every combination
#'
#' Combines the required codes with each subset of the optional codes, from
#' none of them to all of them. Within each combination, codes are sorted by
#' number and repeats are removed.
#'
#' @param required A numeric or character vector of codes that appear in
#'   every combination, such as `c(6, 12)` or `c("6", "12")`.
#' @param optional A numeric or character vector of codes that may or may not
#'   appear.
#' @param stringify If `TRUE` (the default), each combination is returned as
#'   one string with codes joined by `+`. If `FALSE`, each is returned as a
#'   vector.
#' @return A character vector with one string per combination, or a list with
#'   one vector per combination when `stringify = FALSE`. There are
#'   `2^length(optional)` combinations.
#' @examples
#' expand_optional(required = c(6, 12), optional = c(25, 26))
#' expand_optional(required = c(6, 12), optional = 25, stringify = FALSE)
#' @export
expand_optional <- function(required, optional, stringify = TRUE) {
  # Validate input
  stopifnot(is.vector(required), is.atomic(required))
  stopifnot(is.vector(optional), is.atomic(optional))
  stopifnot(rlang::is_bool(stringify))
  # Generate all subsets of optional elements
  optional_subsets <- get_subsets(optional)
  # Combine each optional subset with the required elements
  out <- lapply(
    X = optional_subsets,
    FUN = function(opt_subset) unique(sort_by_numeric(c(required, opt_subset)))
  )
  # If requested, stringify the output
  if (stringify) {
    out <- lapply(
      X = out,
      FUN = function(x) paste(x, collapse = "+")
    )
    out <- unlist(out, recursive = FALSE)
  }
  # Return
  out
}

expand_alternatives <- function(required, alternatives, stringify = TRUE) {
  # Validate input
  stopifnot(is.vector(required))
  stopifnot(is.vector(alternatives))
  stopifnot(rlang::is_bool(stringify))
  # Generate all subsets of alternative elements
  alternative_subsets <- get_subsets(alternatives, drop_empty = TRUE)
  if (length(alternative_subsets) == 0) {
    out <- list(unique(sort_by_numeric(required)))
  } else {
    out <- lapply(
      X = alternative_subsets,
      FUN = function(alt) unique(sort_by_numeric(c(required, alt)))
    )
  }
  # If requested, stringify the output
  if (stringify) {
    out <- lapply(
      X = out,
      FUN = function(x) paste(x, collapse = "+")
    )
    out <- unlist(out, recursive = FALSE)
  }
  # Return
  out
}

get_subsets <- function(vec, drop_empty = FALSE, drop_full = FALSE) {
  # Validate input
  stopifnot(is.vector(vec))
  # Combine positions rather than values, since combn(x) treats a positive
  # whole-number scalar x as seq_len(x); indexing vec by position keeps its type
  n <- length(vec)
  # Find all combinations including empty (0) and full (n)
  out <- lapply(
    X = 0:n,
    function(m) lapply(utils::combn(n, m, simplify = FALSE), function(i) vec[i])
  )
  out <- unlist(out, recursive = FALSE)
  # Drop empty and/or full sets if requested
  if (drop_empty) out <- out[-1]
  if (drop_full) out <- out[-length(out)]
  # Return
  out
}

expand_strings <- function(chr, delim = "+") {
  strsplit(chr, split = delim, fixed = TRUE)
}

sort_by_numeric <- function(chr) {
  # Extract numeric parts from each element
  numeric_parts <- sapply(chr, extract_number)
  # Order the input vector based on the numeric parts
  out <- chr[order(numeric_parts, na.last = TRUE)]
  # Return
  out
}

extract_number <- function(str) {
  # Use a regular expression to extract the numeric part
  matches <- regmatches(str, regexpr("\\d{1,2}", str))
  # Convert to numeric for sorting
  as.numeric(matches)
}
