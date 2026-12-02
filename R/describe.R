#' Describe how often each FACS code occurs
#'
#' Counts, for each code in `scheme$occurrence`, the codings or bins where it
#' could be scored, those that hold it, and its base rate: the share of those
#' where it could be scored that hold it. For bins, it also counts the code's
#' events, the runs of bins that hold it, and how long they last.
#'
#' Each event's occurrence of a code is read as in [occurrence()]: 1 when the
#' code is present, 0 when it is absent, and `NA` when the coding is `NA`
#' (uncoded) or a visibility code hides the code, as 73 (entire face not
#' visible) hides the codes of the brows, eyes, and lower face that the
#' coding does not also hold. An event where a code is `NA` is left out of
#' all of that code's counts, so `n` is the number of events where the code
#' could be scored.
#'
#' With codings, each coding is one event, such as one photo or clip. So
#' `events` equals `present`, and the duration columns are `NA`.
#'
#' With bins, each bin is one unit for `n`, `present`, and `rate`, so `rate` is
#' the share of the scored bins that hold the code. For bins of one width, as
#' [events_to_bins()] makes them, this is the share of the scored time. `events`
#' counts runs of bins instead. An event is a run of consecutive bins that hold
#' the code number, ignoring prefix and intensity letters, so `"12B"` followed
#' by `"12C"` is one event, unlike in [bins_to_events()], which splits a run
#' where a letter changes. A run ends at a bin without the code, at a bin where
#' the code is `NA`, or at a gap between bins (a bin whose `start` is not the
#' previous bin's `stop`, or a skipped frame number). Runs never join across
#' IDs, even when `by_id = FALSE` pools them. The bins are sorted by ID and time
#' first, so the order of the rows does not matter, and bins that overlap within
#' an ID are an error.
#'
#' An event's duration is its length in the unit of the bins: from the
#' `start` of its first bin to the `stop` of its last, or its number of
#' frames, counting both the onset and offset frames as [events_to_bins()]
#' does with `time = "frames"`. An event cut off at the start or end of a
#' coded stretch, or of the video, is counted at the length it has in the
#' bins, since there is no way to know how long it lasted. To get events per
#' unit of time, divide `events` by the scored time: `events / (n * width)`
#' for bins `width` wide, or `events / n` for events per frame.
#'
#' The result has a row for each code in `scheme$occurrence` that is present
#' at least once in `x`, in that order. A code that is never present gets no
#' row, as in [agree_intensity()] and [agree_timing()], and with no code
#' present the result has its columns and no rows. With `by_id = TRUE`, every
#' ID gets a row for every code present anywhere in `x`, even a code it never
#' holds. So the rates can be averaged across IDs, and the counts summed over
#' IDs equal the counts with `by_id = FALSE`.
#'
#' @param x An object created by [coding()], with one coding per event, such
#'   as photos or clips. Or one data frame of bins in the form
#'   [events_to_bins()] returns: a `coding` column of coding strings or an
#'   object created by [coding()]; an optional `id` column; and either `start`
#'   and `stop` (finite numbers, with `stop` after `start`) or `frame` (whole
#'   numbers). A data frame with a `frame` column is read as frames, as in
#'   [align_bins()]. Timed events, with one row per event, go through
#'   [events_to_bins()] first, where `fill` sets whether time without an event
#'   is uncoded (`NA`) or neutral (`"0"`).
#' @param scheme An object created by [scheme()], with at least one code in
#'   `scheme$occurrence`. Only those codes are described.
#' @param by_id `FALSE` (the default) pools all events, and the bins of all
#'   IDs. `TRUE` gives one set of rows per ID, and needs a data frame of bins
#'   with an `id` column.
#' @return A data frame with one row per code, as described above. Its
#'   columns are `id`, only with `by_id = TRUE`, of the same type as `x$id`
#'   and with the IDs in the order they first appear in `x`; `code`
#'   (integer), the code number; `n` (integer), the number of events or bins
#'   where the code is not `NA`; `present` (integer), the number where it is
#'   present; `rate`, the base rate `present / n`, which is `NA` when `n` is
#'   0; `events` (integer), the number of events of the code; and
#'   `duration_total`, `duration_mean`, `duration_sd`, `duration_min`,
#'   `duration_median`, and `duration_max`, the sum, mean, standard
#'   deviation, minimum, median, and maximum of those events' durations. For
#'   bins, a code with no events has `duration_total` 0 and the other
#'   durations `NA`, and `duration_sd` is `NA` with one event. For codings, all
#'   six durations are `NA`.
#' @seealso [cooccur_codes()] for how often codes occur together,
#'   [describe_intensity()] and [describe_asymmetry()] for how often each
#'   code has each intensity letter and prefix, and [occurrence()] for each
#'   event's codes.
#' @examples
#' s <- scheme(list(occurrence = c(1, 6, 12, 25), intensity = 12,
#'   asymmetry = 12))
#'
#' # One coding per photo. The NA and the 73 (entire face not visible) are
#' # left out of n, and 25 is never present, so it has no row.
#' x <- coding(c("6+12C", "12", NA, "73", "1", "0"))
#' describe_codes(x, s)
#'
#' # Bins half a second wide. AU 12 has three events: 0 to 1.5 seconds (B and
#' # then C), 2 to 3, and 4 to 4.5. No event covers 1.5 to 2 or 3 to 4, so
#' # those bins are NA (uncoded) and left out of n.
#' ev <- data.frame(
#'   code = c("12B", "12C", "12", "6", "12", "0"),
#'   start = c(0, 0.5, 2, 2.5, 4, 4.5),
#'   stop = c(0.5, 1.5, 3, 3, 4.5, 5)
#' )
#' bins <- events_to_bins(ev, width = 0.5)
#' describe_codes(bins, s)
#'
#' # One set of rows per video
#' ev$id <- c("a", "a", "a", "a", "b", "b")
#' bins <- events_to_bins(ev, width = 0.5)
#' describe_codes(bins, s, by_id = TRUE)
#' @export
describe_codes <- function(x, scheme, by_id = FALSE) {
  d <- describe_inputs(x, scheme, by_id)
  rows <- lapply(seq_along(d$ids), function(g) {
    in_g <- d$group == g
    out <- describe_group(
      d$occ[in_g, , drop = FALSE],
      d$continues[in_g],
      d$duration[in_g]
    )
    if (by_id) out <- cbind(data.frame(id = d$ids[rep(g, nrow(out))]), out)
    out
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- describe_group(
      d$occ[0, , drop = FALSE], logical(), numeric()
    )
    if (by_id) out <- cbind(data.frame(id = d$ids[integer()]), out)
  }
  rownames(out) <- NULL
  out
}

#' Count how often FACS codes occur together
#'
#' Counts, for each pair of codes in `scheme$occurrence`, the codings or bins
#' that hold both codes, and the share of those with the first code that also
#' hold the second.
#'
#' `x` is read as in [describe_codes()]: codings, one per event, or a data frame
#' of bins, where each bin counts once, as in `n` and `present` there. Each
#' event's occurrence of a code is read as in [occurrence()], and an event where
#' either code of a pair is `NA`, because the coding is `NA` or a visibility
#' code hides the code, is left out of that pair's counts. For bins of one
#' width, `rate` is the share of the scored time when both codes are present.
#'
#' The result has one row per ordered pair of different codes, so each pair
#' appears twice, as 1 then 12 and as 12 then 1. `n` and `both` are the same
#' for both orders, but `conditional` can differ. For 1 then 12, it is the share
#' of the events with 1 present that also hold 12. For 12 then 1, it is the
#' share of the events with 12 present that also hold 1. In each case, only
#' events where the second code could be scored count.
#'
#' Only codes in `scheme$occurrence` that are present at least once in `x`
#' form pairs. Rows are ordered by `code1` and then `code2`, each in the
#' order of `scheme$occurrence`. With `by_id = TRUE`, every ID gets a row for
#' every pair, even a pair whose codes it never holds, as in
#' [describe_codes()].
#'
#' To see a result with `by_id = FALSE` as a matrix with one row per `code1`
#' and one column per `code2`, use
#' `xtabs(conditional ~ code1 + code2, data = out)` or
#' `tidyr::pivot_wider(out, id_cols = code1, names_from = code2,
#' values_from = conditional)`. The diagonal is then empty (0 from
#' `xtabs()`), since each code's own base rate is in [describe_codes()].
#'
#' @inheritParams describe_codes
#' @return A data frame with one row per ordered pair of different codes, as
#'   described above. Its columns are `id`, only with `by_id = TRUE`, as in
#'   [describe_codes()]; `code1` and `code2` (integer), the code numbers; `n`
#'   (integer), the number of events or bins where neither code is `NA`;
#'   `both` (integer), the number where both are present; `rate`, `both / n`,
#'   which is `NA` when `n` is 0; and `conditional`, the share of the events
#'   where `code1` is present and `code2` is not `NA` that also hold `code2`,
#'   which is `NA` when there are no such events.
#' @seealso [describe_codes()] for each code's base rate, events, and
#'   durations.
#' @examples
#' s <- scheme(list(occurrence = c(1, 6, 12, 25), intensity = 12,
#'   asymmetry = 12))
#'
#' # 6 always comes with 12, but 12 comes with 6 in three of the four
#' # codings that hold it
#' x <- coding(c("6+12", "12", "6+12", "1", NA, "73", "70+6+12"))
#' out <- cooccur_codes(x, s)
#' out
#'
#' # The same as a matrix, with code1 in rows and code2 in columns
#' xtabs(conditional ~ code1 + code2, data = out)
#'
#' # Bins half a second wide from timed events
#' ev <- data.frame(
#'   code = c("6+12", "12", "1"),
#'   start = c(0, 1, 2),
#'   stop = c(1, 2, 3)
#' )
#' cooccur_codes(events_to_bins(ev, width = 0.5), s)
#' @export
cooccur_codes <- function(x, scheme, by_id = FALSE) {
  d <- describe_inputs(x, scheme, by_id)
  rows <- lapply(seq_along(d$ids), function(g) {
    out <- cooccur_group(d$occ[d$group == g, , drop = FALSE])
    if (by_id) out <- cbind(data.frame(id = d$ids[rep(g, nrow(out))]), out)
    out
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- cooccur_group(d$occ[0, , drop = FALSE])
    if (by_id) out <- cbind(data.frame(id = d$ids[integer()]), out)
  }
  rownames(out) <- NULL
  out
}

# Counts, for one group of events, each ordered pair of different codes:
# the events where both are observed (not NA), where both are present, and
# where the first is present and the second observed
cooccur_group <- function(occ) {
  codes <- as.integer(colnames(occ))
  seen <- !is.na(occ)
  on <- seen & occ == 1
  on[is.na(on)] <- FALSE
  n <- crossprod(seen)
  both <- crossprod(on)
  given <- crossprod(on, seen)
  pairs <- which(row(n) != col(n), arr.ind = TRUE)
  pairs <- pairs[order(pairs[, 1], pairs[, 2]), , drop = FALSE]
  n <- n[pairs]
  both <- both[pairs]
  given <- given[pairs]
  data.frame(
    code1 = codes[pairs[, 1]],
    code2 = codes[pairs[, 2]],
    n = as.integer(n),
    both = as.integer(both),
    rate = ifelse(n == 0, NA_real_, both / n),
    conditional = ifelse(given == 0, NA_real_, both / given)
  )
}

# Counts, for one group of events, each code's events and their durations.
# `continues` is TRUE for an event that follows on from the one before it
# with no gap, and `duration` is each event's length, or NA for codings.
describe_group <- function(occ, continues, duration) {
  codes <- as.integer(colnames(occ))
  rows <- lapply(seq_along(codes), function(j) {
    v <- occ[, j]
    on <- !is.na(v) & v == 1
    n <- sum(!is.na(v))
    present <- sum(on)
    # An event starts at a present bin that does not follow on from a
    # present bin
    before <- c(FALSE, on[-length(on)])
    starts <- on & !(continues & before)
    run <- cumsum(starts)[on]
    len <- vapply(split(duration[on], run), sum, numeric(1))
    timed <- length(duration) > 0 && !anyNA(duration)
    if (!timed) len <- rep(NA_real_, length(len))
    stat <- function(f) if (length(len) == 0 || !timed) NA_real_ else f(len)
    data.frame(
      code = codes[[j]],
      n = as.integer(n),
      present = as.integer(present),
      rate = if (n == 0) NA_real_ else present / n,
      events = as.integer(sum(starts)),
      duration_total = if (timed) sum(len) else NA_real_,
      duration_mean = stat(mean),
      duration_sd = stat(stats::sd),
      duration_min = stat(min),
      duration_median = stat(stats::median),
      duration_max = stat(max)
    )
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- data.frame(
      code = integer(), n = integer(), present = integer(), rate = numeric(),
      events = integer(), duration_total = numeric(),
      duration_mean = numeric(), duration_sd = numeric(),
      duration_min = numeric(), duration_median = numeric(),
      duration_max = numeric()
    )
  }
  out
}

# Reads codings or one table of bins into what describe_codes() and
# cooccur_codes() need: the occurrence matrix, with one column per code in
# `scheme$occurrence` that is present at least once and the bins sorted by ID
# and time; each event's group (its ID, with `by_id`) and the IDs; for bins,
# which events follow on from the one before with no gap, and each one's
# length
describe_inputs <- function(x, scheme, by_id, element = "occurrence",
                            call = rlang::caller_env()) {
  if (!inherits(scheme, "facs_scheme") || length(scheme[[element]]) == 0) {
    cli::cli_abort(
      "{.arg scheme} must be a scheme with at least one code in {.field {element}}.",
      call = call
    )
  }
  if (anyDuplicated(scheme[[element]]) > 0 || anyNA(scheme[[element]])) {
    cli::cli_abort(
      "{.field {element}} in {.arg scheme} must not list a code twice or hold {.code NA}.",
      call = call
    )
  }
  if (!rlang::is_bool(by_id)) {
    cli::cli_abort("{.arg by_id} must be {.code TRUE} or {.code FALSE}.",
      call = call)
  }
  if (inherits(x, "facs_coding")) {
    if (by_id) {
      cli::cli_abort(
        "{.code by_id = TRUE} needs a data frame of bins with an {.field id} column.",
        call = call
      )
    }
    coded <- x
    group <- rep(1L, length(x))
    ids <- if (length(x) > 0) NA else logical()
    continues <- rep(FALSE, length(x))
    duration <- rep(NA_real_, length(x))
  } else if (is.data.frame(x)) {
    check_columns(x, "coding", call = call)
    check_id(x, call = call)
    if (by_id && !"id" %in% names(x)) {
      cli::cli_abort(
        "{.code by_id = TRUE} needs a data frame of bins with an {.field id} column.",
        call = call
      )
    }
    frames <- "frame" %in% names(x)
    if (frames) {
      check_times(x, "frame", whole = TRUE, call = call)
      start <- x$frame
      stop <- x$frame + 1
    } else {
      if (!all(c("start", "stop") %in% names(x))) {
        cli::cli_abort(
          "{.arg x} must have the columns {.field start} and {.field stop}, or the column {.field frame}.",
          call = call
        )
      }
      check_times(x, c("start", "stop"), call = call)
      start <- x$start
      stop <- x$stop
      if (any(stop <= start)) {
        rows <- which(stop <= start)
        cli::cli_abort(
          "{.field stop} must be after {.field start} (rows {rows}).",
          call = call
        )
      }
    }
    coded <- validate_coding(as.character(x$coding), call = call)
    id <- if ("id" %in% names(x)) x$id else rep(NA, nrow(x))
    all_ids <- unique(id)
    id_index <- match(id, all_ids)
    o <- order(id_index, start)
    id_index <- id_index[o]
    start <- start[o]
    stop <- stop[o]
    coded <- coded[o]
    same_id <- c(FALSE, id_index[-1] == id_index[-length(id_index)])
    prev_stop <- c(NA, stop[-length(stop)])
    gap <- start - prev_stop
    overlap <- which(same_id & gap < 0 & !near(start, prev_stop, frames))
    if (length(overlap) > 0) {
      rows <- sort(o[c(overlap[1] - 1, overlap[1])])
      cli::cli_abort(
        "Bins must not overlap (rows {rows[1]} and {rows[2]}).",
        call = call
      )
    }
    continues <- same_id & near(start, prev_stop, frames)
    continues[is.na(continues)] <- FALSE
    duration <- if (frames) rep(1, length(start)) else stop - start
    if (by_id) {
      group <- id_index
      ids <- all_ids
    } else {
      group <- rep(1L, length(start))
      ids <- if (length(start) > 0) NA else logical()
    }
  } else {
    cli::cli_abort(
      "{.arg x} must be an object created by {.fn coding} or a data frame of bins.",
      call = call
    )
  }
  out <- list(
    coded = coded,
    group = group,
    ids = ids,
    continues = continues,
    duration = duration
  )
  if (element != "occurrence") return(out)
  occ <- occurrence(coded, scheme)
  codes <- scheme$occurrence
  keep <- colSums(occ == 1, na.rm = TRUE) > 0
  occ <- occ[, keep, drop = FALSE]
  colnames(occ) <- codes[keep]
  list(
    occ = occ,
    group = group,
    ids = ids,
    continues = continues,
    duration = duration
  )
}

#' Describe the intensity letters and prefixes of each FACS code
#'
#' `describe_intensity()` counts, for each code in `scheme$intensity`, how
#' often it was scored with each intensity letter, from A (trace) to E
#' (maximum). `describe_asymmetry()` counts, for each code in
#' `scheme$asymmetry`, how often it was scored with each prefix letter, such
#' as L (left only) or R (right only). Both count among the codings or bins
#' that hold the code, so for a code also in `scheme$occurrence` they split
#' up its `present` count from [describe_codes()].
#'
#' `x` is read as in [describe_codes()]: codings, one per event, or a data frame
#' of bins. Each coding or bin where a code is present counts once toward that
#' code's rows. Those that do not hold the code, because it is absent or the
#' coding is `NA` (uncoded), are left out, so `share` is a share of the codings
#' or bins that hold the code, not of all of them. For bins of one width, it is
#' the share of the time the code is present. For each code, the counts add up
#' to `present`, which equals `present` in [describe_codes()] when the code is
#' also in `scheme$occurrence`.
#'
#' Letters are counted bin by bin, not by event. Each bin counts toward one
#' letter, so in a run of bins coded `"12B"` and then `"12C"`, the B bins
#' count toward B and the C bins toward C.
#'
#' `describe_intensity()` gives every code a row for each of A, B, C, D, and
#' E, in that order, even a letter with `count` 0. If the code was scored
#' without a letter anywhere in `x`, as in `"12"` rather than `"12C"`, a last
#' row with `intensity` `NA` counts those codings or bins. They count toward
#' `present`, so the shares are out of all the codings or bins that hold the
#' code, with or without a letter.
#'
#' `describe_asymmetry()` gives a code a row only for the prefixes it was
#' scored with somewhere in `x`, in the order of [facs_prefixes]. A code
#' scored without a prefix counts as S (symmetrical), as [asymmetry()] gives
#' it, so `"12"` and `"S12"` both count as S.
#'
#' The result has rows for each code in the scheme's element that is present
#' at least once in `x`, in the order of that element. With no code present,
#' it has its columns and no rows. With `by_id = TRUE`, every ID gets the
#' same rows for a code (A to E, and the other letters used with it anywhere
#' in `x`), with `count` 0 for a letter the ID never used. A code that an ID never
#' holds gets rows with `present` 0, `count` 0, and `share` `NA`. So the
#' counts summed over IDs equal the counts with `by_id = FALSE`.
#'
#' @inheritParams describe_codes
#' @param scheme An object created by [scheme()]. `describe_intensity()`
#'   describes the codes in `scheme$intensity` and `describe_asymmetry()`
#'   those in `scheme$asymmetry`. Each needs at least one code there, and a
#'   code listed twice is an error.
#' @return A data frame with one row per code and letter, as described above.
#'   Its columns are `id`, only with `by_id = TRUE`, as in [describe_codes()];
#'   `code` (integer), the code number; `intensity` (character), the intensity
#'   letter or `NA`, from `describe_intensity()`, or `prefix` (character), the
#'   prefix letter, with `"S"` for a code scored without one, from
#'   `describe_asymmetry()`; `present` (integer), the number of codings or bins
#'   where the code is present; `count` (integer), the number of those with this
#'   letter; and `share`, `count / present`, which is `NA` when `present` is 0.
#' @seealso [describe_codes()] for each code's base rate, and [intensity()]
#'   and [asymmetry()] for each event's letters.
#' @examples
#' s <- scheme(list(occurrence = c(1, 12), intensity = c(1, 12),
#'   asymmetry = c(1, 12)))
#'
#' # One coding per photo. The NA, the 73 (entire face not visible), and the
#' # 6 are left out. AU 12 is present in four photos: once at B, twice at C,
#' # and once without a letter. AU 1 is present once, without a letter.
#' x <- coding(c("12C", "L12B", "12", "1", NA, "73", "R12C", "6"))
#' describe_intensity(x, s)
#'
#' # "1", "12C", and "12" have no prefix, so they count as S (symmetrical)
#' describe_asymmetry(x, s)
#'
#' # Bins half a second wide: AU 12 is B in one bin and C in two
#' ev <- data.frame(
#'   code = c("12B", "12C", "1"),
#'   start = c(0, 0.5, 2),
#'   stop = c(0.5, 1.5, 3)
#' )
#' describe_intensity(events_to_bins(ev, width = 0.5), s)
#'
#' # One set of rows per video. Video a never holds 1, and video b never
#' # holds 12, so those rows have present 0 and share NA.
#' ev$id <- c("a", "a", "b")
#' describe_intensity(events_to_bins(ev, width = 0.5), s, by_id = TRUE)
#' @export
describe_intensity <- function(x, scheme, by_id = FALSE) {
  d <- describe_inputs(x, scheme, by_id, element = "intensity")
  describe_letters(d, scheme$intensity, by_id, "intensity",
    levels = c("A", "B", "C", "D", "E"), unlettered = NA_character_)
}

#' @rdname describe_intensity
#' @export
describe_asymmetry <- function(x, scheme, by_id = FALSE) {
  d <- describe_inputs(x, scheme, by_id, element = "asymmetry")
  describe_letters(d, scheme$asymmetry, by_id, "prefix",
    levels = character(), unlettered = "S")
}

# Counts each code's letters (intensity suffixes or prefixes, as `part`
# says) among the codings or bins where the code is present. Every code gets
# a row for each of `levels`, and for each other letter, or `unlettered` for
# no letter, that it has anywhere in `x`, ordered as in `levels` and then
# facs_prefixes, with NA last.
describe_letters <- function(d, codes, by_id, part, levels, unlettered) {
  p <- parse_codes(d$coded)
  letter <- if (part == "intensity") p$suffix else p$prefix
  letter[is.na(letter)] <- unlettered
  n <- length(d$coded)
  present <- code_matrix(p, codes, n)
  value <- code_matrix(p, codes, n, value = letter, absent = NA_character_)
  keep <- which(colSums(present) > 0)
  order_letters <- function(v) {
    v[order(match(v, c(levels, facs::facs_prefixes)), na.last = TRUE)]
  }
  rows <- lapply(keep, function(j) {
    used <- unique(value[present[, j], j])
    lets <- order_letters(unique(c(levels, used)))
    out <- lapply(seq_along(d$ids), function(g) {
      in_g <- d$group == g & present[, j]
      v <- value[in_g, j]
      count <- vapply(lets, function(l) sum(v %in% l), integer(1))
      total <- sum(in_g)
      data.frame(
        group = g,
        code = as.integer(codes[[j]]),
        letter = unname(lets),
        present = as.integer(total),
        count = unname(count),
        share = if (total == 0) NA_real_ else unname(count) / total
      )
    })
    do.call(rbind, out)
  })
  out <- do.call(rbind, rows)
  if (is.null(out)) {
    out <- data.frame(group = integer(), code = integer(),
      letter = character(), present = integer(), count = integer(),
      share = numeric())
  }
  out <- out[order(out$group), , drop = FALSE]
  names(out)[names(out) == "letter"] <- part
  if (by_id) {
    out <- cbind(data.frame(id = d$ids[out$group]), out)
  }
  out$group <- NULL
  rownames(out) <- NULL
  out
}
