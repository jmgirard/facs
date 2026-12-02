#' Measure agreement between coders on when FACS events start and stop
#'
#' Compares two or more coders' timed events and reports, for each pair of
#' coders and each code, how often their events start (onset), stop
#' (offset), or both start and stop within a tolerance of each other.
#'
#' Each row of a coder's events is one event of each code it holds, so a row
#' coded `"1+12"` is an event of 1 and an event of 12 with the same times.
#' Only codes in `scheme$occurrence` are compared. For each pair of coders,
#' events are first paired one to one: two events can be paired when they
#' have the same ID (when there is an `id` column) and code number, ignoring
#' prefix and intensity letters, and overlap in time. Among the events that
#' can be paired, those that overlap the longest are paired first, and among
#' equal overlaps, those whose starts are closest. An event left unpaired
#' counts as one the other coder missed, even when it overlaps an event of
#' the other coder that was paired with a longer overlap, as when one coder
#' scored an action as one event and the other split it in two.
#'
#' The onset of a pair agrees within a tolerance when the two events' starts
#' differ by no more than it, and the offset likewise for their stops. The
#' share is out of all the events the two coders scored, counting a pair
#' once and each unpaired event once, so an event that only one coder scored
#' counts against agreement. This is how the FACS Investigator's Guide
#' reported agreement on locating events, within 1/10 and 1/2 second for
#' onsets and offsets and within 1 and 2 seconds for both (Ekman, Friesen, &
#' Hager, 2002, pp. 23–24).
#'
#' Times are read as in [events_to_bins()]:
#'
#' * With `time = "continuous"` (the default), times are numbers in any unit,
#'   usually seconds, and an event covers `[start, stop)`. Events that only
#'   touch, where one's `stop` is the other's `start`, do not overlap.
#' * With `time = "frames"`, times are whole frame numbers, and `start` and
#'   `stop` are the onset and offset frames, both coded. Events that share a
#'   frame overlap.
#'
#' Within one coder, two events with the same code number in the same ID
#' must not overlap, as in [events_to_bins()].
#'
#' @param ... Two or more data frames of events, one per coder, each with the
#'   columns `code`, `start`, and `stop`, and optionally `id`, as
#'   [events_to_bins()] takes them. Either all have an `id` column or none
#'   has one, and `id` must have no `NA`.
#' @param scheme An object created by [scheme()]. Only the codes in
#'   `scheme$occurrence` are compared.
#' @param tolerance One or more tolerances, each a finite number of 0 or
#'   more, in the same unit as `start` and `stop`. There is no default, since
#'   that unit may be seconds or frames. With times in seconds,
#'   `tolerance = c(1/10, 1/2)` gives the Guide's windows for onsets and
#'   offsets; with `time = "frames"` in video at 30 frames per second,
#'   `tolerance = c(3, 15)` gives the same windows.
#' @param time Either `"continuous"` (the default), for times that are
#'   numbers in any unit, or `"frames"`, for times that are whole frame
#'   numbers.
#' @param coder_names Optional names for the coders, one per data frame and
#'   all different. Defaults to `C1`, `C2`, and so on, with zeros added to
#'   keep the numbers the same width.
#' @return A data frame with one row per pair of coders, code, and tolerance,
#'   for each code in `scheme$occurrence` that at least one of the two coders
#'   scored. Rows are in the order of the pairs (the first coder with each
#'   later coder, then the second, and so on), then of `scheme$occurrence`,
#'   then of `tolerance`. Its columns are `coder1` and `coder2`, the pair's
#'   names; `code` (integer), the code number; `tolerance`; `events`
#'   (integer), the number of events the two coders scored, counting a pair
#'   once; `paired` (integer), the number of pairs; and `onset`, `offset`,
#'   and `both`, the shares of `events` whose pairs agree on onset, on
#'   offset, and on both. To pool codes, weight each share by `events`.
#' @seealso [agree_description()] for agreement on which codes occurred.
#' @references Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial
#'   action coding system: Investigator's guide. Research Nexus.
#' @examples
#' s <- scheme(list(occurrence = c(6, 12), intensity = 12, asymmetry = 12))
#' coder1 <- data.frame(
#'   code = c("6+12", "12", "12"),
#'   start = c(0, 4, 9),
#'   stop = c(2, 6, 10)
#' )
#' coder2 <- data.frame(
#'   code = c("6+12", "12"),
#'   start = c(0.1, 4.4),
#'   stop = c(2.3, 5.9)
#' )
#' agree_timing(coder1, coder2, scheme = s, tolerance = c(0.1, 0.5))
#'
#' # Pool the codes, weighting each by its number of events
#' out <- agree_timing(coder1, coder2, scheme = s, tolerance = 0.5)
#' sum(out$both * out$events) / sum(out$events)
#' @export
agree_timing <- function(
  ...,
  scheme,
  tolerance,
  time = c("continuous", "frames"),
  coder_names = NULL
) {
  time <- rlang::arg_match(time)
  inputs <- list(...)
  n <- length(inputs)
  if (n < 2) {
    cli::cli_abort("{.fn agree_timing} needs two or more coders.")
  }
  if (missing(tolerance) || !is.numeric(tolerance) || length(tolerance) == 0 ||
      anyNA(tolerance) || any(!is.finite(tolerance)) || any(tolerance < 0)) {
    cli::cli_abort(
      "{.arg tolerance} must be one or more finite numbers of 0 or more."
    )
  }
  if (!inherits(scheme, "facs_scheme")) {
    cli::cli_abort("{.arg scheme} must be an object created by {.fn scheme}.")
  }
  if (is.null(coder_names)) {
    coder_names <- autopad(seq_len(n), prefix = "C")
  }
  if (!is.character(coder_names) || length(coder_names) != n ||
      anyNA(coder_names) || any(coder_names == "") ||
      anyDuplicated(coder_names) > 0) {
    cli::cli_abort("{.arg coder_names} must be {n} different names.")
  }
  has_id <- vapply(inputs, function(x) is.data.frame(x) && "id" %in% names(x),
    logical(1))
  if (any(has_id) && !all(has_id)) {
    cli::cli_abort(
      "Either every data frame of events must have an {.field id} column, or none must."
    )
  }
  env <- rlang::current_env()
  events <- lapply(seq_len(n), function(j) {
    x <- inputs[[j]]
    if (!is.data.frame(x)) {
      cli::cli_abort("Coder {j}'s events must be a data frame.", call = env)
    }
    check_columns(x, c("code", "start", "stop"), call = env)
    check_id(x, call = env)
    if ("id" %in% names(x) && anyNA(x$id)) {
      cli::cli_abort("{.field id} must have no {.code NA}.", call = env)
    }
    ev <- prep_events(x, time, call = env)
    check_event_overlaps(ev, exact = time == "frames", call = env)
    ev$id <- if (all(has_id)) as.character(ev$id) else rep("1", nrow(ev))
    ev[ev$num %in% scheme$occurrence, , drop = FALSE]
  })

  pairs <- utils::combn(n, 2)
  out <- vector("list", ncol(pairs))
  for (p in seq_len(ncol(pairs))) {
    a <- events[[pairs[1, p]]]
    b <- events[[pairs[2, p]]]
    codes <- scheme$occurrence[scheme$occurrence %in% c(a$num, b$num)]
    rows <- lapply(codes, function(code) {
      timing_code(a[a$num == code, ], b[b$num == code, ], tolerance,
        exact = time == "frames")
    })
    rows <- do.call(rbind, rows)
    if (is.null(rows)) next
    out[[p]] <- cbind(
      data.frame(
        coder1 = coder_names[[pairs[1, p]]],
        coder2 = coder_names[[pairs[2, p]]],
        code = rep(as.integer(codes), each = length(tolerance))
      ),
      rows
    )
  }
  out <- do.call(rbind, c(
    list(data.frame(coder1 = character(), coder2 = character(),
      code = integer(), tolerance = numeric(), events = integer(),
      paired = integer(), onset = numeric(), offset = numeric(),
      both = numeric())),
    out
  ))
  rownames(out) <- NULL
  out
}

# Pairs one code's events from two coders, the longest overlaps first, and
# gives one row per tolerance
timing_code <- function(a, b, tolerance, exact) {
  # Candidate pairs: events of the two coders with the same ID
  by_a <- split(seq_len(nrow(a)), a$id)
  by_b <- split(seq_len(nrow(b)), b$id)
  ids <- intersect(names(by_a), names(by_b))
  cand <- do.call(rbind, c(
    list(data.frame(i = integer(), j = integer())),
    lapply(ids, function(id) expand.grid(i = by_a[[id]], j = by_b[[id]]))
  ))
  overlap <- pmin(a$stop[cand$i], b$stop[cand$j]) -
    pmax(a$start[cand$i], b$start[cand$j])
  keep <- overlap > 0 & !near(overlap, 0, exact)
  cand <- cand[keep, , drop = FALSE]
  overlap <- overlap[keep]
  onset_gap <- abs(a$start[cand$i] - b$start[cand$j])
  cand <- cand[order(-overlap, onset_gap, cand$i, cand$j), , drop = FALSE]
  used_a <- logical(nrow(a))
  used_b <- logical(nrow(b))
  pair_i <- integer()
  pair_j <- integer()
  for (k in seq_len(nrow(cand))) {
    i <- cand$i[[k]]
    j <- cand$j[[k]]
    if (used_a[[i]] || used_b[[j]]) next
    used_a[[i]] <- TRUE
    used_b[[j]] <- TRUE
    pair_i <- c(pair_i, i)
    pair_j <- c(pair_j, j)
  }
  paired <- length(pair_i)
  total <- nrow(a) + nrow(b) - paired
  d_on <- abs(a$start[pair_i] - b$start[pair_j])
  d_off <- abs(a$stop[pair_i] - b$stop[pair_j])
  within <- function(d, tol) d <= tol | near(d, tol, exact)
  on <- vapply(tolerance, function(t) sum(within(d_on, t)), numeric(1))
  off <- vapply(tolerance, function(t) sum(within(d_off, t)), numeric(1))
  both <- vapply(tolerance, function(t) {
    sum(within(d_on, t) & within(d_off, t))
  }, numeric(1))
  data.frame(
    tolerance = tolerance,
    events = as.integer(total),
    paired = as.integer(paired),
    onset = on / total,
    offset = off / total,
    both = both / total
  )
}
