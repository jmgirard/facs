#' Measure agreement between coders on FACS occurrence
#'
#' Compares the codings of two or more coders on the same events, using
#' specific agreement on occurrence (see [calc_specific_agreement()]). Each
#' coding is turned into a 0/1 matrix by [occurrence()] (`NA` for an event
#' coded as `NA`, and for a code that a visibility code such as 73 hides), and
#' a code counts as agreed when coders both mark it present. A coder's `NA`
#' for a code in an event leaves that coder out of the agreement on that code
#' in that event.
#'
#' To compare binned codings, such as the output of [events_to_bins()], give
#' each coder's data frame of bins instead of a coding. The bins are matched by
#' ID and time with [align_bins()], so the coders' events need not span the
#' same bins. Each bin any coder has becomes one event, and a coder without
#' that bin is left out of it, as with an `NA` coding.
#'
#' With `match_intensity = TRUE`, a code in both `scheme$occurrence` and
#' `scheme$intensity` counts as agreed only when coders mark it present with
#' the same intensity letter, and a code given without a letter matches only
#' another without one. So `"12B"` against `"12C"`, or `"12"` against
#' `"12C"`, counts as a disagreement on 12: both coders' marks count toward
#' the total, and neither is matched. This is how the
#' FACS Investigator's Guide recalculated its agreement ratios with a
#' difference in intensity counted as a disagreement (Ekman, Friesen, &
#' Hager, 2002, p. 21). Codes outside `scheme$intensity` are compared on
#' occurrence alone. With three or more coders, a code in an event counts
#' the pairs of coders who marked it present at the same letter. See
#' [agree_intensity()] for agreement on the letters themselves.
#'
#' The result also gives, for each code, percent agreement and four
#' statistics that adjust it for the agreement expected by chance: Bennett's
#' S, Scott's pi (Fleiss' kappa), Krippendorff's alpha, and Gwet's AC1. Each
#' event is a unit that each coder rates 0 (absent) or 1 (present), and a
#' coder who is `NA` for the code in an event is missing for that event.
#' These are the statistics [agree_intensity()] gives, with the same formulas
#' for any number of coders with missing ratings (see there), but with two
#' levels in place of five and identity weights, as irrCAC computes them
#' (Gwet, 2026). Unlike specific agreement, they count agreement on absence
#' too. They always compare occurrence, whatever `match_intensity` is.
#'
#' @param ... Two or more objects created by [coding()], one per coder, each
#'   holding the same events in the same order. Or two or more data frames of
#'   bins, one per coder, in the form [align_bins()] takes, such as the output
#'   of [events_to_bins()].
#' @param scheme An object created by [scheme()]. Only the codes in
#'   `scheme$occurrence` are compared.
#' @param event_names Optional names for the events. For codings, defaults to
#'   `E1`, `E2`, and so on, with zeros added to keep the numbers the same
#'   width (`E01` to `E10` for ten events). For bins, defaults to each bin's
#'   time, as in `"[0, 0.5)"` or `"frame 10"`, after its ID and a space when
#'   the bins have an `id` column.
#' @param coder_names Optional names for the coders. Defaults to `C1`, `C2`,
#'   and so on, padded the same way.
#' @param match_intensity `TRUE` to count a code that coders scored at
#'   different intensity letters as a disagreement, or `FALSE` (the default)
#'   to compare occurrence only.
#' @return An object of class `facs_agree`: a list holding
#'   \describe{
#'     \item{overall}{The mean of `per_event`, leaving out events where it is
#'       `NaN`.}
#'     \item{per_event}{Agreement on each event, across codes; `NaN` where it
#'       cannot be computed, as when no coder marked any code present or
#'       fewer than two coders coded the event.}
#'     \item{per_code}{Agreement on each code, across events; `NA` where no
#'       coder marked the code.}
#'     \item{per_pair}{Overall agreement for each pair of coders.}
#'     \item{drop_one}{Overall agreement with each coder left out; `NA` when
#'       there are fewer than three coders.}
#'     \item{scheme}{The scheme used.}
#'     \item{per_code_stats}{A data frame with one row per code and
#'       statistic, for each code that at least one coder marked present, in
#'       the order of `scheme$occurrence` and then of `percent`, `bennett_s`,
#'       `scott_pi`, `krippendorff_alpha`, and `gwet_ac`. Its columns are
#'       `code` (integer), `statistic`, `estimate`, and `events` (integer),
#'       the number of events where two or more coders are not `NA` for the
#'       code. `estimate` is
#'       `NA` when `events` is 0, and `NaN` for a chance-adjusted statistic
#'       whose chance agreement is 1.}
#'   }
#'   Printing it shows `overall`. [summary()] prints the counts of events,
#'   codes, and coders, and each agreement part, leaving out `NA` values of
#'   `per_code` and showing `per_code_stats` with one row per code.
#' @references Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial
#'   action coding system: Investigator's guide. Research Nexus.
#'
#'   Gwet, K. L. (2026). irrCAC: Computing chance-corrected agreement
#'   coefficients (CAC) (R package version 1.4).
#'   \url{https://CRAN.R-project.org/package=irrCAC}
#' @examples
#' s <- scheme(list(occurrence = c(1, 2, 4, 5, 6, 12), intensity = numeric(),
#'   asymmetry = numeric()))
#' coder1 <- coding(c("1+2", "4", "12"))
#' coder2 <- coding(c("1+2", "4+5", "12"))
#' coder3 <- coding(c("1", "4", "6+12"))
#' ao <- agree_occurrence(coder1, coder2, coder3, scheme = s)
#' ao
#' summary(ao)
#' ao$per_code_stats
#'
#' # Count a difference in intensity letter as a disagreement
#' s12 <- scheme(list(occurrence = c(1, 12), intensity = 12, asymmetry = 12))
#' agree_occurrence(coding("1+12B"), coding("1+12C"), scheme = s12)
#' agree_occurrence(coding("1+12B"), coding("1+12C"), scheme = s12,
#'   match_intensity = TRUE)
#'
#' # Bins from coders whose events span different stretches
#' bins1 <- events_to_bins(
#'   data.frame(code = c("1+2", "12"), start = c(0, 1), stop = c(1, 2)),
#'   width = 0.5
#' )
#' bins2 <- events_to_bins(
#'   data.frame(code = c("1", "12"), start = c(0.5, 1), stop = c(1, 2.5)),
#'   width = 0.5
#' )
#' summary(agree_occurrence(bins1, bins2, scheme = s))
#' @export
agree_occurrence <- function(
  ...,
  scheme,
  event_names = NULL,
  coder_names = NULL,
  match_intensity = FALSE
) {
  if (!rlang::is_bool(match_intensity)) {
    cli::cli_abort("{.arg match_intensity} must be {.code TRUE} or {.code FALSE}.")
  }
  prep <- agree_inputs(list(...), coder_names, event_names)
  inputs <- prep$inputs
  coder_names <- prep$coder_names
  event_names <- prep$event_names
  occ_rel <- prep_occ_reliability(
    inputs,
    scheme = scheme,
    event_names = event_names,
    coder_names = coder_names
  )
  per_code_stats <- agree_code_stats(occ_rel, scheme$occurrence)
  if (match_intensity) {
    occ_rel <- add_levels(occ_rel, inputs, scheme)
  }
  new_agree(
    overall = agree_overall(occ_rel),
    per_event = agree_per_event(occ_rel),
    per_code = agree_per_code(occ_rel),
    per_code_stats = per_code_stats,
    per_pair = agree_per_pair(occ_rel),
    drop_one = agree_drop_one(occ_rel),
    scheme = scheme
  )
}

# Lines up the coders' codings, or their bins with align_bins(), and checks
# that each coder has one coding per event
agree_inputs <- function(inputs, coder_names = NULL, event_names = NULL,
                         call = rlang::caller_env()) {
  fn <- rlang::call_name(rlang::frame_call(call))
  is_bins <- vapply(inputs, is.data.frame, logical(1))
  if (any(is_bins)) {
    if (!all(is_bins)) {
      cli::cli_abort(
        "Give {.fn {fn}} data frames of bins or codings, not both.",
        call = call
      )
    }
    bins <- rlang::exec(align_bins, !!!inputs, coder_names = coder_names)
    coder_names <- utils::tail(names(bins), length(inputs))
    if (is.null(event_names)) event_names <- bin_names(bins)
    inputs <- unname(as.list(bins[coder_names]))
  }
  if (length(unique(lengths(inputs))) > 1) {
    cli::cli_abort(
      "Each coding must have the same length, one element per event.",
      call = call
    )
  }
  list(inputs = inputs, coder_names = coder_names, event_names = event_names)
}

prep_occ_reliability <- function(
  inputs,
  scheme,
  event_names = NULL,
  coder_names = NULL
) {
  if (is.null(event_names)) {
    event_names <- autopad(seq_along(inputs[[1]]), prefix = "E")
  }
  if (is.null(coder_names)) {
    coder_names <- autopad(seq_along(inputs), prefix = "C")
  }
  allocc <- lapply(inputs, function(x) occurrence(x, scheme))
  out <- simplify2array(allocc)
  dimnames(out)[c(1, 3)] <- list(event_names, coder_names)
  out
}

# Attaches each code's intensity level, as a "levels" array the same shape as
# `occ_rel`: the letter for a code in scheme$intensity, "-" for such a code
# scored without a letter, and "" for every other code, so only codes in
# scheme$intensity can disagree on level
add_levels <- function(occ_rel, inputs, scheme) {
  codes <- scheme$occurrence
  rated <- codes %in% scheme$intensity
  lev <- lapply(inputs, function(x) {
    p <- parse_codes(x)
    letter <- ifelse(is.na(p$suffix), "-", p$suffix)
    out <- code_matrix(p, codes, length(x), value = letter, absent = "")
    out[, !rated] <- ""
    out
  })
  lev <- simplify2array(lev)
  dim(lev) <- dim(occ_rel)
  dimnames(lev) <- dimnames(occ_rel)
  attr(occ_rel, "levels") <- lev
  occ_rel
}

# Keeps some coders of `occ_rel`, with their levels
coders_of <- function(occ_rel, which) {
  out <- occ_rel[, , which, drop = FALSE]
  lev <- attr(occ_rel, "levels")
  if (!is.null(lev)) attr(out, "levels") <- lev[, , which, drop = FALSE]
  out
}

# Names each bin by its time, after its ID when there is one
bin_names <- function(bins) {
  time <- if ("frame" %in% names(bins)) {
    paste("frame", bins$frame)
  } else {
    paste0("[", signif(bins$start, 10), ", ", signif(bins$stop, 10), ")")
  }
  if ("id" %in% names(bins)) paste(bins$id, time) else time
}

# Agreement on each event, across codes, as calc_specific_agreement() gives
# it for the event's code-by-coder matrix
agree_per_event <- function(occ_rel) {
  terms <- agree_terms(occ_rel)
  out <- rowSums(terms$num) / rowSums(terms$den)
  names(out) <- dimnames(occ_rel)[[1]]
  out
}

# Agreement on each code, across events, as calc_specific_agreement() gives
# it for the code's event-by-coder matrix
agree_per_code <- function(occ_rel) {
  terms <- agree_terms(occ_rel)
  out <- colSums(terms$num) / colSums(terms$den)
  names(out) <- dimnames(occ_rel)[[2]]
  out[is.nan(out)] <- NA_real_
  out
}

# The terms of the specific agreement formula on presence for each event and
# code, from an event-by-code-by-coder array: r_ik(r_ik - 1) and r_ik(r_i - 1),
# where r_ik counts the coders who marked the code present and r_i the coders
# who coded it, and both are 0 where fewer than two coders coded it. When
# `occ_rel` has levels, the numerator counts only the ordered pairs of coders
# who marked the code present at the same level, which is r_ik(r_ik - 1) when
# every level matches
agree_terms <- function(occ_rel) {
  present <- !is.na(occ_rel) & occ_rel == 1
  r_ik <- rowSums(present, dims = 2)
  r_i <- rowSums(!is.na(occ_rel), dims = 2)
  keep <- r_i >= 2
  lev <- attr(occ_rel, "levels")
  if (is.null(lev)) {
    num <- r_ik * (r_ik - 1)
  } else {
    num <- 0
    n_coders <- dim(occ_rel)[[3]]
    for (j in seq_len(n_coders)) {
      for (k in setdiff(seq_len(n_coders), j)) {
        num <- num + (present[, , j] & present[, , k] & lev[, , j] == lev[, , k])
      }
    }
    dim(num) <- dim(r_ik)
  }
  list(
    num = num * keep,
    den = r_ik * (r_i - 1) * keep
  )
}

# Percent agreement, Bennett's S, Scott's pi, Krippendorff's alpha, and Gwet's
# AC1 for each code that a coder marked present, with events as units rated 0
# or 1, from an event-by-code-by-coder array and the codes' numbers
agree_code_stats <- function(occ_rel, codes) {
  stats <- c("percent", "bennett_s", "scott_pi", "krippendorff_alpha",
    "gwet_ac")
  n_coders <- dim(occ_rel)[[3]]
  marked <- apply(occ_rel, 2, function(m) any(m == 1, na.rm = TRUE))
  out <- lapply(which(marked), function(j) {
    m <- matrix(occ_rel[, j, ], ncol = n_coders)
    # r_ik counts the coders who rated event i absent (k = 1) or present
    # (k = 2), for the events that at least one coder coded
    r_all <- cbind(rowSums(m == 0, na.rm = TRUE), rowSums(m == 1, na.rm = TRUE))
    r_all <- r_all[rowSums(r_all) >= 1, , drop = FALSE]
    r <- r_all[rowSums(r_all) >= 2, , drop = FALSE]
    est <- if (nrow(r) == 0) {
      rep(NA_real_, length(stats))
    } else {
      c(gwet_pa(r, diag(2)), chance_adjusted(r_all, diag(2)))
    }
    data.frame(
      code = rep(as.integer(codes[[j]]), length(stats)),
      statistic = stats,
      estimate = est,
      events = rep(nrow(r), length(stats))
    )
  })
  out <- do.call(rbind, c(
    list(data.frame(code = integer(), statistic = character(),
      estimate = numeric(), events = integer())),
    out
  ))
  out$events <- as.integer(out$events)
  rownames(out) <- NULL
  out
}

agree_per_pair <- function(occ_rel) {
  pairs <- utils::combn(dimnames(occ_rel)[[3]], m = 2)
  n_pairs <- ncol(pairs)
  out <- vector(mode = "double", length = n_pairs)
  names(out) <- apply(pairs, MARGIN = 2, function(x) paste(x, collapse = "_"))
  for (i in seq_along(out)) {
    out[[i]] <- agree_overall(coders_of(occ_rel, pairs[, i]))
  }
  out
}

agree_drop_one <- function(occ_rel) {
  n_coders <- dim(occ_rel)[[3]]
  out <- rep(NA_real_, length = n_coders)
  names(out) <- paste0("drop_", dimnames(occ_rel)[[3]])
  if (n_coders < 3) return(out)
  for (i in seq_along(out)) {
    out[[i]] <- agree_overall(coders_of(occ_rel, -i))
  }
  out
}

agree_overall <- function(occ_rel) {
  mean(agree_per_event(occ_rel), na.rm = TRUE)
}

# agree ------------------------------------------------------------------------
new_agree <- function(
  overall = numeric(),
  per_event = numeric(),
  per_code = numeric(),
  per_pair = numeric(),
  drop_one = numeric(),
  scheme = list(),
  per_code_stats = data.frame(code = integer(), statistic = character(),
    estimate = numeric(), events = integer())
) {
  stopifnot(is.numeric(overall))
  stopifnot(is.numeric(per_event))
  stopifnot(is.numeric(per_code))
  stopifnot(is.data.frame(per_code_stats))
  stopifnot(is.numeric(per_pair))
  stopifnot(is.numeric(drop_one))
  stopifnot(is.list(scheme), class(scheme) == "facs_scheme")
  out <- structure(
    list(
      overall = overall,
      per_event = per_event,
      per_code = per_code,
      per_pair = per_pair,
      drop_one = drop_one,
      scheme = scheme,
      per_code_stats = per_code_stats
    ),
    class = "facs_agree"
  )
  out
}

#' @method print facs_agree
#' @export
print.facs_agree <- function(x, ...) {
  print.default(x$overall)
}

#' @method summary facs_agree
#' @export
summary.facs_agree <- function(object, digits = 3, ...) {
  cat(
    "# Counts\n",
    "Events = ", length(object$per_event), "\n",
    "Codes  = ", length(object$per_code), "\n",
    "Coders = ", length(object$drop_one), "\n",
    sep = ""
  )
  cat("\n# Overall", round(object$overall, digits), sep = "\n")
  cat("\n# Per Event\n")
  print(object$per_event, digits = digits)
  cat("\n# Per Code\n")
  print(object$per_code[!is.na(object$per_code)], digits = digits)
  cat("\n# Per Code Statistics\n")
  print(wide_code_stats(object$per_code_stats), digits = digits,
    row.names = FALSE)
  cat("\n# Per Pair\n")
  print(object$per_pair, digits = digits)
  cat("\n# Drop One\n")
  print(object$drop_one, digits = digits)
}

# per_code_stats with one row per code: its number, events, and statistics.
# Each code has one block of rows, one per statistic, in the same order
wide_code_stats <- function(stats) {
  st <- unique(stats$statistic)
  first <- seq(1, by = length(st), length.out = nrow(stats) / length(st))
  out <- data.frame(code = stats$code[first], events = stats$events[first])
  for (k in seq_along(st)) {
    out[[st[[k]]]] <- stats$estimate[first + k - 1]
  }
  out
}

#' Calculate specific agreement
#'
#' Calculates specific agreement on one category, such as "present", from a
#' matrix of codings with any number of coders and with missing codings.
#' With two coders, specific agreement on a category is the probability that
#' one coder assigns an object to the category given that the other coder
#' does. With more coders, it is the probability that a randomly chosen coder
#' assigns an object to the category given that another randomly chosen
#' coder does. [agree_occurrence()] gives the same values as this function
#' with category 1 on occurrence matrices, unless `match_intensity = TRUE`.
#'
#' The formula is
#' \deqn{A_k=\frac{\sum_{i=1}^{n'}r_{ik}(r_{ik}-1)}{\sum_{i=1}^{n'}r_{ik}(r_i-1)}}
#' where
#' * \eqn{n'} is the number of objects coded by two or more coders,
#' * \eqn{r_{ik}} is the number of coders who assigned object \eqn{i} to
#'   category \eqn{k}, and
#' * \eqn{r_i} is the number of coders who coded object \eqn{i}.
#'
#' @param mat A matrix with one row per object of coding, such as a FACS
#'   code or an event, and one column per coder. `NA` marks an object a coder
#'   did not code.
#' @param category The category to measure agreement on, as a single value
#'   such as a number, string, or logical. Defaults to `1`, for agreement on
#'   presence in occurrence coding.
#' @return A single number from 0 to 1, or `NaN` when no coder assigned
#'   `category` to an object that two or more coders coded.
#' @examples
#' # Three codes (rows) coded by three coders (columns), 1 for present
#' m <- matrix(
#'   c(1, 1, 0,
#'     1, 0, NA,
#'     0, 0, 0),
#'   nrow = 3, byrow = TRUE
#' )
#' calc_specific_agreement(m)
#' calc_specific_agreement(m, category = 0)
#' @export
calc_specific_agreement <- function(mat, category = 1) {
  # Validate inputs
  stopifnot(is.matrix(mat))
  stopifnot(length(category) == 1 && !is.na(category))
  # Select those objects with two or more codings
  mat_p <- mat[rowSums(!is.na(mat)) >= 2, , drop = FALSE]
  # Count the number of coders assigning each object to the selected category
  r_ik <- rowSums(mat_p == category, na.rm = TRUE)
  # Count the number of coders assigning each object to any category
  r_i <- rowSums(!is.na(mat_p))
  # Calculate specific agreement
  sum(r_ik * (r_ik - 1)) / sum(r_ik * (r_i - 1))
}
