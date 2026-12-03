#' Measure agreement between coders on FACS intensity
#'
#' Compares the intensity letters (A to E) that two or more coders gave to
#' the same codes in the same events. For each code in `scheme$intensity`,
#' the units rated are the events where two or more coders scored the code
#' with a letter, and only those coders' letters are compared. A coder who
#' did not score the code in an event, or scored it without a letter, is
#' missing for that event, as is a coder whose coding is `NA` or hides the
#' code with a visibility code such as 73 (see [intensity()]). So intensity
#' agreement is kept apart from agreement on whether the code occurred, which
#' [agree_occurrence()] measures.
#'
#' Six statistics are given for each code:
#'
#' * `exact`: for each event, the share of its pairs of coders who gave the
#'   same letter, averaged over events. With two coders, this is the share
#'   of events where the letters match, the
#'   measure the FACS Investigator's Guide reported for intensity (Ekman,
#'   Friesen, & Hager, 2002, p. 21).
#' * `within_one`: the same, for letters at most one level apart, as A and B
#'   are.
#' * `bennett_s`, `scott_pi`, `krippendorff_alpha`, and `gwet_ac`: Bennett's
#'   S, Scott's pi (Fleiss' kappa), Krippendorff's alpha, and Gwet's AC (AC1
#'   with identity weights, AC2 with others), which adjust agreement for the
#'   agreement expected by chance.
#'
#' All six use Gwet's formulas for any number of coders with missing ratings,
#' as his irrCAC package computes them (Gwet, 2026). For unit \eqn{i}, let
#' \eqn{r_{ik}} be the number of coders who gave it letter \eqn{k}, \eqn{r_i}
#' the number who gave it any letter, and \eqn{r^*_{ik} = \sum_l w_{kl}
#' r_{il}}, where \eqn{w_{kl}} is the weight for letters \eqn{k} and \eqn{l}.
#' Observed agreement, over the \eqn{n'} units, is
#' \deqn{p_a = \frac{1}{n'} \sum_{i=1}^{n'} \sum_{k=1}^{q}
#'   \frac{r_{ik}(r^*_{ik} - 1)}{r_i(r_i - 1)}}
#' `exact` is \eqn{p_a} with identity weights, and `within_one` is \eqn{p_a}
#' with a weight of 1 for letters at most one level apart and 0 otherwise.
#' Each of the four chance-adjusted statistics is \eqn{(p_a - p_e) / (1 -
#' p_e)}, using \eqn{p_a} with `weights`, and differs in its chance
#' agreement \eqn{p_e}. With \eqn{\pi_k} the mean of \eqn{r_{ik} / r_i}
#' over the events where at least one coder gave a letter, including those
#' where only one did, \eqn{T_w = \sum_{k,l} w_{kl}}, and \eqn{q = 5}:
#'
#' * Bennett's S: \eqn{p_e = T_w / q^2}.
#' * Scott's pi: \eqn{p_e = \sum_{k,l} w_{kl} \pi_k \pi_l}.
#' * Gwet's AC: \eqn{p_e = \frac{T_w}{q(q - 1)} \sum_k \pi_k (1 - \pi_k)}.
#' * Krippendorff's alpha uses only the \eqn{n'} units. With \eqn{\bar r}
#'   the mean of their \eqn{r_i}, it takes \eqn{p'_a} as \eqn{p_a} with
#'   \eqn{\bar r (r_i - 1)} in place of \eqn{r_i (r_i - 1)}, uses \eqn{p_a
#'   = p'_a (1 - \varepsilon) + \varepsilon} with \eqn{\varepsilon = 1 /
#'   (n' \bar r)}, and \eqn{p_e = \sum_{k,l} w_{kl} \pi_k \pi_l} with
#'   \eqn{\pi_k} the mean of \eqn{r_{ik} / \bar r} over the \eqn{n'}
#'   units.
#'
#' The five letters A to E are always the \eqn{q = 5} levels, whichever of
#' them the coders used. Linear weights are \eqn{1 - |k - l| / 4} and
#' quadratic weights \eqn{1 - (k - l)^2 / 16}, with A to E numbered 1 to 5.
#'
#' To compare binned codings, such as the output of [events_to_bins()], give
#' each coder's data frame of bins instead of a coding, as with
#' [agree_occurrence()]. Each bin is then an event.
#'
#' @param ... Two or more objects created by [coding()], one per coder, each
#'   holding the same events in the same order. Or two or more data frames of
#'   bins, one per coder, in the form [align_bins()] takes, such as the output
#'   of [events_to_bins()].
#' @param scheme An object created by [scheme()], with at least one code in
#'   `scheme$intensity`. Only those codes are compared.
#' @param weights The weights the four chance-adjusted statistics give to
#'   pairs of letters: `"identity"` (the default) for credit only when the
#'   letters match, or `"linear"` or `"quadratic"` for partial credit when
#'   they are close. `exact` and `within_one` do not change with `weights`.
#' @param coder_names Optional names for the coders' columns when bins are
#'   given, passed to [align_bins()]. They do not appear in the result.
#' @return A data frame with one row per code and statistic, for each code in
#'   `scheme$intensity` that at least one coder scored, in the order of
#'   `scheme$intensity` and then of the six statistics above. Its columns
#'   are `code` (integer), the code number; `statistic`, the statistic's name;
#'   `estimate`, its value; and `events` (integer), the number of events where
#'   two or more coders scored the code with a letter. `estimate` is `NA`
#'   when `events` is 0, and `NaN` for a chance-adjusted statistic whose
#'   chance agreement is 1, as when every coder gave every event the same
#'   letter.
#' @seealso [agree_occurrence()] for agreement on occurrence, and its
#'   `match_intensity` argument to count a difference in letter as a
#'   disagreement there.
#' @references Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial
#'   action coding system: Investigator's guide. Research Nexus.
#'
#'   Gwet, K. L. (2026). irrCAC: Computing chance-corrected agreement
#'   coefficients (CAC) (R package version 1.4).
#'   \url{https://CRAN.R-project.org/package=irrCAC}
#' @examples
#' s <- scheme(list(occurrence = c(6, 12), intensity = c(6, 12),
#'   asymmetry = numeric()))
#' coder1 <- coding(c("6B+12C", "12A", "6A+12B", "12D"))
#' coder2 <- coding(c("6B+12D", "12A", "12B", "12D"))
#' coder3 <- coding(c("6C+12C", "1", "6A+12C", "12E"))
#' agree_intensity(coder1, coder2, coder3, scheme = s)
#' agree_intensity(coder1, coder2, coder3, scheme = s, weights = "quadratic")
#' @export
agree_intensity <- function(
  ...,
  scheme,
  weights = c("identity", "linear", "quadratic"),
  coder_names = NULL
) {
  weights <- rlang::arg_match(weights)
  inputs <- list(...)
  if (length(inputs) < 2) {
    cli::cli_abort("{.fn agree_intensity} needs two or more coders.")
  }
  if (!inherits(scheme, "facs_scheme") || length(scheme$intensity) == 0) {
    cli::cli_abort(
      "{.arg scheme} must be a scheme with at least one code in {.field intensity}."
    )
  }
  inputs <- agree_inputs(inputs, coder_names)$inputs
  codes <- scheme$intensity
  # Letters as 1 to 5, NA where a coder gave none
  letters <- lapply(inputs, function(x) {
    out <- intensity(x, scheme)
    out[!is.na(out) & out == 0] <- NA
    out
  })
  scored <- Reduce(`|`, lapply(inputs, function(x) {
    code_matrix(parse_codes(x), codes, length(x))
  }))
  w_exact <- diag(5)
  w_one <- intensity_weights("within_one")
  w <- intensity_weights(weights)
  stats <- c("exact", "within_one", "bennett_s", "scott_pi",
    "krippendorff_alpha", "gwet_ac")
  keep <- which(colSums(scored) > 0)
  out <- lapply(keep, function(j) {
    ratings <- vapply(letters, function(m) m[, j], numeric(nrow(scored)))
    ratings <- matrix(ratings, ncol = length(inputs))
    # r_ik counts the coders who gave event i letter k, for the events with a
    # letter from at least one coder; the units compared are those with
    # letters from two or more
    ratings <- ratings[rowSums(!is.na(ratings)) >= 1, , drop = FALSE]
    r_all <- vapply(1:5, function(k) rowSums(ratings == k, na.rm = TRUE),
      numeric(nrow(ratings)))
    r_all <- matrix(r_all, ncol = 5)
    r <- r_all[rowSums(r_all) >= 2, , drop = FALSE]
    est <- if (nrow(r) == 0) {
      rep(NA_real_, length(stats))
    } else {
      c(
        gwet_pa(r, w_exact),
        gwet_pa(r, w_one),
        chance_adjusted(r_all, w)
      )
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

# The 5-by-5 weights for letters A to E, numbered 1 to 5
intensity_weights <- function(type) {
  d <- abs(outer(1:5, 1:5, `-`))
  switch(type,
    identity = diag(5),
    within_one = (d <= 1) + 0,
    linear = 1 - d / 4,
    quadratic = 1 - d^2 / 16
  )
}

# Gwet's observed agreement for any number of coders with missing ratings,
# from a units-by-levels matrix of counts `r` and weights `w`
gwet_pa <- function(r, w) {
  r_i <- rowSums(r)
  r_star <- r %*% t(w)
  mean(rowSums(r * (r_star - 1)) / (r_i * (r_i - 1)))
}

# Bennett's S, Scott's pi, Krippendorff's alpha, and Gwet's AC, as irrCAC
# computes them, from a units-by-levels matrix of counts `r_all` and weights
# `w`. As in irrCAC, units rated once count toward pi_k for Scott's pi and
# Gwet's AC, and are left out of observed agreement and of Krippendorff's
# alpha
chance_adjusted <- function(r_all, w) {
  q <- ncol(r_all)
  pi_k <- colMeans(r_all / rowSums(r_all))
  r <- r_all[rowSums(r_all) >= 2, , drop = FALSE]
  r_i <- rowSums(r)
  pa <- gwet_pa(r, w)
  t_w <- sum(w)
  pe_s <- t_w / q^2
  pe_pi <- sum(w * outer(pi_k, pi_k))
  pe_ac <- t_w / (q * (q - 1)) * sum(pi_k * (1 - pi_k))
  # Krippendorff's alpha uses the mean number of coders per unit
  r_bar <- mean(r_i)
  eps <- 1 / (nrow(r) * r_bar)
  r_star <- r %*% t(w)
  pa_prime <- mean(rowSums(r * (r_star - 1)) / (r_bar * (r_i - 1)))
  pa_alpha <- pa_prime * (1 - eps) + eps
  pi_alpha <- colMeans(r / r_bar)
  pe_alpha <- sum(w * outer(pi_alpha, pi_alpha))
  # NaN when chance agreement is 1, which rounding can leave just below 1
  adjust <- function(pa, pe) {
    if (abs(1 - pe) < sqrt(.Machine$double.eps)) NaN else (pa - pe) / (1 - pe)
  }
  c(
    adjust(pa, pe_s),
    adjust(pa, pe_pi),
    adjust(pa_alpha, pe_alpha),
    adjust(pa, pe_ac)
  )
}
