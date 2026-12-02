# events and bins --------------------------------------------------------------

#' Convert between timed events and binned codings
#'
#' `events_to_bins()` turns a data frame of timed FACS events into one coding
#' per temporal bin, such as one per video frame. `bins_to_events()` does the
#' reverse and turns binned codings back into timed events.
#'
#' In `events_to_bins()`, each row of `x` is an event. A row whose `code`
#' holds a combination, such as `"1+2+12C"`, is split into one event per code,
#' each with the row's times. A bin holds an event's code when the event
#' covers the bin's midpoint. So an event that covers part of a bin counts for
#' that bin only if it covers the bin's middle, and an event too short to
#' cover any bin's midpoint appears in no bin. A bin that holds no code gets
#' `fill`, which is `NA` (uncoded) by default, and code 0 given as an event is
#' dropped from any bin that also holds another code. Each ID is binned on its
#' own.
#'
#' A bin with no action scored can mean one of three things:
#'
#' * Neutral: the face was coded and showed no action. FACS scores this as
#'   code 0 (Ekman, Friesen, & Hager, 2002, p. 350).
#' * Not visible or unscorable: the face was coded but could not be scored.
#'   FACS scores this as code 70 (brows and forehead not visible), 71 (eyes
#'   not visible), 72 (lower face not visible), 73 (entire face not visible),
#'   or 74 (unscorable movement), and these codes go in `x` as events like any
#'   other (Ekman, Friesen, & Hager, 2002, p. 322). [occurrence()] and
#'   [intensity()] give `NA` for the codes each one hides.
#' * Uncoded: nobody coded that stretch, such as a gap between the segments a
#'   coder worked on. FACS has no code for this. By default, every bin that
#'   no event covers gets an `NA` coding, so stretches that were coded neutral
#'   need events coded `"0"`. A bin also gets `NA` when an event falls inside
#'   it without covering its midpoint.
#'
#' When `x` leaves neutral stretches out instead of coding them `"0"`, as when
#' each row is one action unit's onset and offset in a fully coded video, use
#' `fill = "0"` so that bins without an event are coded neutral.
#'
#' Times are read in one of two ways:
#'
#' * With `time = "continuous"` (the default), times are numbers in any unit,
#'   usually seconds. An event covers `[start, stop)`, so `stop` itself is not
#'   included, and `stop` must be after `start`. Bins are `width` wide, with
#'   edges at multiples of `width` counted from 0, so each bin covers
#'   `[k * width, (k + 1) * width)` for some whole number `k`. For each ID,
#'   the bins run from the bin that holds the earliest `start` to the last bin
#'   that starts before the latest `stop`, so a `stop` on a bin edge does not
#'   add the bin that begins at that edge. A time within floating-point error
#'   of a bin edge counts as on the edge.
#' * With `time = "frames"`, times are whole frame numbers and each bin is one
#'   frame. An event's `start` and `stop` are its onset and offset frames, and
#'   both are coded, so `stop` may equal `start` but must not be before it.
#'   Every frame from onset to offset holds the event's code. For each ID, the
#'   bins run from the earliest onset frame to the latest offset frame.
#'
#' Two events with the same code number cannot overlap in time within one ID,
#' and if they do, the error names the two rows. Letters are ignored here, so
#' `"12C"` and `"L12"` share the number 12. With `time = "continuous"`, events
#' that only touch, where one event's `stop` equals the other's `start`, do
#' not overlap. With `time = "frames"`, the offset frame is coded, so an event
#' whose onset is another event's offset frame overlaps it. To put two such
#' events back to back, start the second on the frame after the first one's
#' offset.
#'
#' FACS does not score neutral with any AU or AD (Ekman, Friesen, & Hager,
#' 2002, p. 350), so an event coded 0 that overlaps an event with an AU or AD
#' gives a warning that names up to five rows coded 0 and the rows each one
#' overlaps. Overlap is judged by time, as above. The bins the two events
#' share drop the 0, as any bin with another code does. Supplementary codes
#' (type `"SC"` in [facs_codes]), such as 50 (speech) and 70 to 74, can
#' overlap an event coded 0 without a warning.
#'
#' Likewise, an area is not scored as not visible if any action that affects
#' it can be scored (Ekman, Friesen, & Hager, 2002, p. 350), so an event with
#' a visibility code (70 to 74) that overlaps an event with a code from the
#' area it hides gives a warning that names the rows in the same way. The bins
#' the two events share keep the visibility code and drop the hidden code, so
#' [occurrence()] gives `NA` for that code there. A visibility code for one
#' side does not hide a code for the other side, as with events `"L73"` and
#' `"R12"`. [occurrence()] lists the codes each visibility code hides.
#'
#' A bin whose codes include a pair listed in [facs_exclusives] is also an
#' error, which lists each such bin (with its ID when `x` has an `id` column).
#' These pairs are matched as in [coding()], by code number, with the letter
#' conditions described in [facs_exclusives].
#'
#' In `bins_to_events()`, each event is one code, with its prefix and
#' intensity letters (as in `"L12C"`), over a run of consecutive bins that
#' hold that exact code. A run ends at a bin without the code, at a gap
#' between bins (a bin whose `start` is not the previous bin's `stop`, or a
#' skipped frame number), or where the code's prefix or intensity letter
#' changes, so `"12C"` followed by `"12D"` gives two events. Bins coded `"0"`
#' or `NA` give no events. Within each ID, the bins are first sorted by time,
#' and bins that overlap are an error (with `time = "frames"`, a repeated
#' frame number).
#'
#' With `time = "continuous"`, when every `start` and `stop` in `x` falls on a
#' bin edge, `bins_to_events(events_to_bins(x, width = w))` gives back the
#' events in `x` up to floating-point error. With `time = "frames"` passed to
#' both functions, the same holds for any `x`. In both cases, the result
#' differs from `x` in these ways:
#'
#' * A combination row comes back as one row per code.
#' * Two events with the exact same code that touch (in frames, that sit back
#'   to back) come back as one event.
#' * Events coded `"0"` are dropped.
#' * A code that an overlapping visibility event hides is missing from the
#'   bins the two events share, so its event comes back shorter or split in
#'   two.
#' * Codes come back as [coding()] writes them, so `"12c"` becomes `"12C"`.
#' * Rows are ordered by ID, then `start`, then code number.
#'
#' @param x For `events_to_bins()`, a data frame of events with the columns
#'   `code`, `start`, and `stop`, and optionally `id`. `code` is a character
#'   column with no `NA`, and each value is a FACS coding string that
#'   [coding()] accepts: one code (as in `"12C"`) or a combination (as in
#'   `"1+2+12C"`). `start` and `stop` are finite numbers with no `NA`. `id`
#'   is an atomic column, such as character, numeric, or factor.
#'
#'   For `bins_to_events()`, a data frame of bins with a `coding` column
#'   (character or an object created by [coding()]) and optionally an atomic
#'   `id` column. With `time = "continuous"`, it also needs `start` and
#'   `stop`, finite numbers with no `NA` where `stop` is after `start`. With
#'   `time = "frames"`, it needs `frame` instead, whole numbers with no `NA`.
#'   The output of `events_to_bins()` has this form.
#' @param width The width of each bin, as a single positive finite number in
#'   the same unit as `start` and `stop`. For video at 30 frames per second with
#'   times in seconds, use `width = 1/30`. It is required when
#'   `time = "continuous"` and must not be given when `time = "frames"`.
#' @param fill The coding given to a bin that holds no code: `NA` (the
#'   default) to mark it uncoded, or `"0"` to code it neutral.
#' @param time Either `"continuous"` (the default), for times that are numbers
#'   in any unit, or `"frames"`, for times that are whole frame numbers.
#' @return `events_to_bins()` returns a data frame with one row per bin,
#'   ordered by ID (in the order the IDs first appear in `x`) and then by
#'   time. Its columns are `id` (only when `x` has an `id` column, and of the
#'   same type), then `start` and `stop` (with `time = "continuous"`) or
#'   `frame` (with `time = "frames"`), then `coding`, an object of class
#'   `facs_coding` like the output of [coding()]. The `coding` column can go
#'   straight into [occurrence()], [intensity()], and [asymmetry()]. To
#'   compare coders, give each coder's result to [agree_description()], which
#'   matches the bins by ID and time with [align_bins()], so the coders'
#'   events need not span the same bins.
#'
#'   `bins_to_events()` returns a data frame with one row per event, ordered
#'   by ID (in the order the IDs first appear in `x`), then by `start`, then
#'   by code number. Its columns are `id` (only when `x` has one), `code` (a
#'   character column), `start`, and `stop`. With `time = "continuous"`,
#'   `start` is the first bin's `start` and `stop` is the last bin's `stop`.
#'   With `time = "frames"`, `start` and `stop` are the first and last frames
#'   of the run, and both are counted. When `x` has no rows, or none of its
#'   bins holds a code, the result has these columns and no rows.
#' @references Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial
#'   action coding system: The manual. Research Nexus.
#' @examples
#' ev <- data.frame(
#'   id = c("a", "a", "b"),
#'   code = c("1+2", "12C", "L14"),
#'   start = c(0, 0.5, 0),
#'   stop = c(1, 1.5, 0.5)
#' )
#' bins <- events_to_bins(ev, width = 0.5)
#' bins
#' bins_to_events(bins)
#'
#' # 6 covers the midpoint of only one bin, and 12 covers none
#' ev <- data.frame(
#'   code = c("6", "12"), start = c(0.2, 0.4), stop = c(0.6, 0.45)
#' )
#' events_to_bins(ev, width = 0.25)
#'
#' # By default, only events coded "0" give neutral bins, and the gap at 2
#' # is uncoded; with fill = "0", the gap is coded neutral too
#' ev <- data.frame(
#'   code = c("12", "0", "73"), start = c(0, 1, 3), stop = c(1, 2, 4)
#' )
#' events_to_bins(ev, width = 1)
#' events_to_bins(ev, width = 1, fill = "0")
#'
#' # In frames, the onset and offset frames are both coded
#' fr <- data.frame(code = c("1+2", "12"), start = c(10, 12), stop = c(12, 13))
#' bins <- events_to_bins(fr, time = "frames")
#' bins
#' bins_to_events(bins, time = "frames")
#' @export
events_to_bins <- function(x, width = NULL, time = c("continuous", "frames"),
                           fill = NA) {
  time <- rlang::arg_match(time)
  check_data_frame(x)
  check_columns(x, c("code", "start", "stop"))
  check_id(x)
  if (!identical(fill, "0") &&
      !(is.atomic(fill) && length(fill) == 1 && is.na(fill))) {
    cli::cli_abort("{.arg fill} must be {.code \"0\"} or {.code NA}.")
  }
  fill <- if (is.na(fill)) NA_character_ else fill
  if (time == "continuous") {
    if (!is.numeric(width) || length(width) != 1 || !is.finite(width) ||
        width <= 0) {
      cli::cli_abort("{.arg width} must be a single positive finite number.")
    }
  } else {
    if (!is.null(width)) {
      cli::cli_abort(
        "{.arg width} is only used when {.code time = \"continuous\"}."
      )
    }
    width <- 1
  }
  ev <- prep_events(x, time)
  check_event_overlaps(ev, exact = time == "frames")
  warn_neutral_overlaps(ev, exact = time == "frames")
  warn_visibility_overlaps(ev, exact = time == "frames")

  ids <- unique(ev$id)
  out_id <- list()
  out_k <- list()
  out_codes <- list()
  for (i in seq_along(ids)) {
    e <- ev[ev$id %in% ids[i], , drop = FALSE]
    # Bins are [k * width, (k + 1) * width) and span every event of this ID
    # A bin holds an event's code when the event covers the bin's midpoint,
    # (k + 0.5) * width; the division can be off by one at a tie, so the
    # first and last bins are checked against the midpoints themselves
    mid <- function(k) (k + 0.5) * width
    k_first <- ceiling(e$start / width - 0.5)
    k_first <- k_first - (mid(k_first - 1) >= e$start)
    k_first <- k_first + (mid(k_first) < e$start)
    k_last <- ceiling(e$stop / width - 0.5) - 1
    k_last <- k_last + (mid(k_last + 1) < e$stop)
    k_last <- k_last - (mid(k_last) >= e$stop)
    n <- pmax(k_last - k_first + 1, 0)
    # Times within floating-point error of a bin edge count as on the edge,
    # and the span always takes in every bin an event codes
    k_lo <- floor(snap(min(e$start) / width))
    k_hi <- ceiling(snap(max(e$stop) / width)) - 1
    if (any(n > 0)) {
      k_lo <- min(k_lo, k_first[n > 0])
      k_hi <- max(k_hi, k_last[n > 0])
    }
    ks <- seq(k_lo, max(k_lo, k_hi))
    bin <- unlist(Map(function(a, m) a + seq_len(m) - 1, k_first, n))
    code <- rep(e$code, times = n)
    codes <- split(code, factor(bin - k_lo + 1, levels = seq_along(ks)))
    out_id[[i]] <- rep(i, length(ks))
    out_k[[i]] <- ks
    out_codes[[i]] <- unname(codes)
  }
  k <- unlist(out_k)
  codes <- unlist(out_codes, recursive = FALSE)
  # A bin that holds no code gets `fill`, and code 0 (neutral) marks a bin
  # only when no other code is present
  codes <- lapply(codes, function(z) {
    if (length(z) == 0) return(fill)
    z <- z[z != "0"]
    if (length(z) == 0) "0" else z
  })
  # A visibility code drops the codes it hides from its bins
  hidden <- hidden_codes(codes)
  if (any(hidden)) {
    idx <- rep(seq_along(codes), lengths(codes))
    codes <- unname(split(
      unlist(codes, use.names = FALSE)[!hidden],
      factor(idx[!hidden], levels = seq_along(codes))
    ))
  }
  bad <- !check_exclusives(codes)
  if (any(bad)) {
    where <- if (time == "frames") {
      paste("frame", k[bad])
    } else {
      paste0("[", k[bad] * width, ", ", (k[bad] + 1) * width, ")")
    }
    if ("id" %in% names(x)) {
      where <- paste0("ID ", ids[unlist(out_id)][bad], ", ", where)
    }
    cli::cli_abort(c(
      "Some bins hold codes that cannot occur together (see {.code facs_exclusives}):",
      paste0(where, ": ", vapply(codes[bad], paste, "", collapse = "+"))
    ))
  }
  coded <- validate_coding(vapply(codes, function(z) {
    if (anyNA(z)) NA_character_ else paste(z, collapse = "+")
  }, ""), warn = FALSE)

  out <- if (time == "frames") {
    data.frame(frame = k)
  } else {
    data.frame(start = k * width, stop = (k + 1) * width)
  }
  if ("id" %in% names(x)) {
    out <- cbind(data.frame(id = ids[unlist(out_id)]), out)
  }
  out$coding <- coded
  out
}

#' @rdname events_to_bins
#' @export
bins_to_events <- function(x, time = c("continuous", "frames")) {
  time <- rlang::arg_match(time)
  check_data_frame(x)
  if (time == "frames") {
    check_columns(x, c("frame", "coding"))
    check_times(x, "frame", whole = TRUE)
    start <- x$frame
    stop <- x$frame + 1
  } else {
    check_columns(x, c("start", "stop", "coding"))
    check_times(x, c("start", "stop"))
    start <- x$start
    stop <- x$stop
    if (any(stop <= start)) {
      rows <- which(stop <= start)
      cli::cli_abort("{.field stop} must be after {.field start} (rows {rows}).")
    }
  }
  check_id(x)
  coded <- validate_coding(as.character(x$coding))
  id <- if ("id" %in% names(x)) x$id else rep(NA, nrow(x))

  ids <- unique(id)
  out <- vector("list", length(ids))
  for (i in seq_along(ids)) {
    rows <- which(id %in% ids[i])
    rows <- rows[order(start[rows])]
    s <- start[rows]
    e <- stop[rows]
    exact <- time == "frames"
    overlap <- which(
      s[-1] < e[-length(e)] & !near(s[-1], e[-length(e)], exact)
    )
    if (length(overlap) > 0) {
      cli::cli_abort(
        "Bins must not overlap (rows {rows[overlap[1]]} and {rows[overlap[1] + 1]})."
      )
    }
    # Each code in each bin, leaving out code 0 (neutral) and NA bins
    split_codes <- strsplit(as.character(coded[rows]), "+", fixed = TRUE)
    n <- lengths(split_codes)
    bin <- rep(seq_along(rows), times = n)
    code <- unlist(split_codes)
    keep <- !is.na(code) & code != "0"
    bin <- bin[keep]
    code <- code[keep]
    # A run of a code ends at a bin without it or a gap between bins
    pieces <- lapply(split(bin, factor(code, levels = unique(code))), function(b) {
      new_run <- c(
        TRUE,
        diff(b) != 1 | !near(s[b[-1]], e[b[-length(b)]], exact)
      )
      run <- cumsum(new_run)
      data.frame(
        first = b[new_run],
        last = vapply(split(b, run), max, numeric(1))
      )
    })
    runs <- do.call(rbind, pieces)
    if (is.null(runs)) {
      runs <- data.frame(first = numeric(), last = numeric())
      run_code <- character()
    } else {
      run_code <- rep(names(pieces), vapply(pieces, nrow, integer(1)))
    }
    out[[i]] <- data.frame(
      id = rep(ids[i], length(run_code)),
      code = run_code,
      start = s[runs$first],
      stop = if (time == "frames") s[runs$last] else e[runs$last],
      num = code_numbers(run_code)
    )
    out[[i]] <- out[[i]][order(out[[i]]$start, out[[i]]$num), ]
  }
  out <- do.call(rbind, out)
  if (is.null(out)) {
    out <- data.frame(id = x$id, code = character(), start = numeric(),
      stop = numeric(), num = numeric())
  }
  out$num <- NULL
  if (!"id" %in% names(x)) out$id <- NULL
  rownames(out) <- NULL
  out
}

#' Line up several coders' bins
#'
#' `align_bins()` takes two or more coders' binned codings, such as the output
#' of [events_to_bins()], and matches their bins by ID and time, so that each
#' row is one bin and each coder has one coding column.
#'
#' The result has every bin that any coder has. Where a coder has no bin, as
#' when the coders' events span different stretches, that coder's coding is
#' `NA` (uncoded), so [agree_description()] leaves that coder out of that bin.
#' [agree_description()] calls `align_bins()` itself when it is given the
#' coders' bins, so `align_bins()` is needed only to see or use the lined-up
#' table.
#'
#' The tables must all have `start` and `stop`, or all have `frame`, and
#' either all have an `id` column or none has one. With `start` and `stop`,
#' every bin in every table must have the same width, with edges at multiples
#' of that width counted from 0, as [events_to_bins()] makes them with one
#' `width`. Two bins match when they have the same ID and the same edges, up
#' to floating-point error. With `frame`, two bins match when they have the
#' same ID and frame number. A table that has the same bin twice is an error.
#'
#' @param ... Two or more data frames of bins, one per coder, each with a
#'   `coding` column (character or an object created by [coding()]) and
#'   optionally an atomic `id` column. Each also needs `start` and `stop`,
#'   finite numbers with no `NA` where `stop` is after `start`, or `frame`,
#'   whole numbers with no `NA`. The output of [events_to_bins()] has this
#'   form.
#' @param coder_names Optional names for the coders' columns, one per table
#'   and all different. Defaults to `C1`, `C2`, and so on, with zeros added
#'   to keep the numbers the same width (`C01` to `C10` for ten coders). They
#'   cannot be `id`, `start`, `stop`, or `frame`.
#' @return A data frame with one row per bin, ordered by ID (in the order the
#'   IDs first appear, going through the tables in order) and then by time.
#'   Its columns are `id` (only when the tables have one), then `start` and
#'   `stop` or `frame`, then one column per coder, each an object of class
#'   `facs_coding` like the output of [coding()], with `NA` for a bin the
#'   coder does not have.
#' @seealso [agree_description()] to measure agreement on the bins.
#' @examples
#' # Coder 1 coded from 0 to 2 seconds, and coder 2 from 1 to 3
#' coder1 <- events_to_bins(
#'   data.frame(code = c("1+2", "12"), start = c(0, 1), stop = c(1, 2)),
#'   width = 0.5
#' )
#' coder2 <- events_to_bins(
#'   data.frame(code = c("12", "0"), start = c(1, 2), stop = c(2, 3)),
#'   width = 0.5
#' )
#' align_bins(coder1, coder2)
#' @export
align_bins <- function(..., coder_names = NULL) {
  inputs <- list(...)
  n <- length(inputs)
  if (n < 2) {
    cli::cli_abort("{.fn align_bins} needs two or more tables of bins.")
  }
  if (is.null(coder_names)) {
    coder_names <- autopad(seq_len(n), prefix = "C")
  }
  if (!is.character(coder_names) || length(coder_names) != n ||
      anyNA(coder_names) || any(coder_names == "") ||
      anyDuplicated(coder_names) > 0 ||
      any(coder_names %in% c("id", "start", "stop", "frame"))) {
    cli::cli_abort(paste(
      "{.arg coder_names} must be {n} different names, none of them",
      "{.val id}, {.val start}, {.val stop}, or {.val frame}."
    ))
  }
  for (j in seq_len(n)) {
    if (!is.data.frame(inputs[[j]])) {
      cli::cli_abort("Table {j} must be a data frame.")
    }
    if (!"coding" %in% names(inputs[[j]])) {
      cli::cli_abort("Table {j} must have the column {.field coding}.")
    }
    check_id(inputs[[j]])
  }
  has <- function(cols) {
    vapply(inputs, function(b) all(cols %in% names(b)), logical(1))
  }
  frames <- all(has("frame"))
  if (!frames && !all(has(c("start", "stop")))) {
    cli::cli_abort(paste(
      "Every table must have {.field start} and {.field stop},",
      "or every table must have {.field frame}."
    ))
  }
  has_id <- has("id")
  if (any(has_id) && !all(has_id)) {
    cli::cli_abort(
      "Either every table must have an {.field id} column, or none must."
    )
  }
  has_id <- all(has_id)

  # Each bin's index: its frame, or its start in widths from 0
  if (frames) {
    env <- rlang::current_env()
    k <- lapply(inputs, function(b) {
      check_times(b, "frame", whole = TRUE, call = env)
      b$frame
    })
    width <- 1
  } else {
    for (j in seq_len(n)) {
      b <- inputs[[j]]
      check_times(b, c("start", "stop"))
      if (any(b$stop <= b$start)) {
        rows <- which(b$stop <= b$start)
        cli::cli_abort(
          "{.field stop} must be after {.field start} (table {j}, rows {rows})."
        )
      }
    }
    starts <- unlist(lapply(inputs, `[[`, "start"))
    stops <- unlist(lapply(inputs, `[[`, "stop"))
    # The bin nearest 0 gives the width with the least rounding error, which
    # is enough to number the bins; the bin farthest from 0 then gives the
    # width to within floating-point error
    width <- 1
    if (length(starts) > 0) {
      near0 <- which.min(abs(starts))
      width <- stops[[near0]] - starts[[near0]]
      far <- which.max(abs(round(starts / width)))
      k_far <- round(starts[[far]] / width)
      if (k_far != 0) width <- starts[[far]] / k_far
    }
    k_all <- round(starts / width)
    tol <- 1e-9 * pmax(width, abs(starts), abs(stops))
    if (any(abs(starts - k_all * width) > tol) ||
        any(abs(stops - (k_all + 1) * width) > tol)) {
      cli::cli_abort(paste(
        "The bins must all have the same width, with edges at multiples of",
        "it counted from 0, as {.fn events_to_bins} makes them with one",
        "{.arg width}."
      ))
    }
    k <- split(k_all, rep(seq_len(n), vapply(inputs, nrow, integer(1))))
    k <- unname(k[as.character(seq_len(n))])
  }

  # IDs in the order they first appear, going through the tables in order
  if (has_id) {
    all_ids <- do.call(rbind, lapply(inputs, function(b) b["id"]))$id
    ids <- unique(all_ids)
    id_index <- lapply(inputs, function(b) match(b$id, ids))
  } else {
    id_index <- lapply(inputs, function(b) rep(1, nrow(b)))
  }
  # Whole numbers written out in full, so 1e5 and 100000L match
  bin_key <- function(i, kk) paste(i, sprintf("%.0f", kk))
  keys <- Map(bin_key, id_index, k)
  for (j in seq_len(n)) {
    if (anyDuplicated(keys[[j]]) > 0) {
      row <- anyDuplicated(keys[[j]])
      cli::cli_abort("Table {j} has the bin in row {row} more than once.")
    }
  }

  bins <- unique(data.frame(i = unlist(id_index), k = unlist(k)))
  bins <- bins[order(bins$i, bins$k), , drop = FALSE]
  bin_keys <- bin_key(bins$i, bins$k)

  out <- if (frames) {
    data.frame(frame = bins$k)
  } else {
    data.frame(start = bins$k * width, stop = (bins$k + 1) * width)
  }
  if (has_id) {
    out <- cbind(data.frame(id = ids[bins$i]), out)
  }
  coded <- vector("list", n)
  for (j in seq_len(n)) {
    coded[[j]] <- as.character(
      validate_coding(as.character(inputs[[j]]$coding), warn = FALSE)
    )
  }
  warn_codes(strsplit(unlist(coded), "+", fixed = TRUE))
  for (j in seq_len(n)) {
    out[[coder_names[[j]]]] <- validate_coding(
      coded[[j]][match(bin_keys, keys[[j]])],
      warn = FALSE
    )
  }
  rownames(out) <- NULL
  out
}

# helpers ----------------------------------------------------------------------

# Splits each event into one row per code, with times as [start, stop)
prep_events <- function(x, time, call = rlang::caller_env()) {
  if (is.factor(x$code)) x$code <- as.character(x$code)
  if (!is.character(x$code) || anyNA(x$code)) {
    cli::cli_abort(
      "{.field code} must be a character column with no {.code NA}.",
      call = call
    )
  }
  check_times(x, c("start", "stop"), whole = time == "frames", call = call)
  if (time == "frames") {
    if (any(x$stop < x$start)) {
      rows <- which(x$stop < x$start)
      cli::cli_abort(
        "{.field stop} must not be before {.field start} (rows {rows}).",
        call = call
      )
    }
    x$stop <- x$stop + 1
  } else if (any(x$stop <= x$start)) {
    rows <- which(x$stop <= x$start)
    cli::cli_abort(
      "{.field stop} must be after {.field start} (rows {rows}).",
      call = call
    )
  }
  codes <- strsplit(
    as.character(validate_coding(x$code, call = call)), "+", fixed = TRUE
  )
  n <- lengths(codes)
  id <- if ("id" %in% names(x)) x$id else rep(NA, nrow(x))
  code <- unlist(codes)
  data.frame(
    row = rep(seq_len(nrow(x)), times = n),
    id = rep(id, times = n),
    code = code,
    num = code_numbers(code),
    start = rep(x$start, times = n),
    stop = rep(x$stop, times = n)
  )
}

# Two events of one code number cannot be active at the same time in one ID
check_event_overlaps <- function(ev, exact = FALSE,
                                 call = rlang::caller_env()) {
  key <- paste(match(ev$id, unique(ev$id)), ev$num)
  groups <- split(seq_len(nrow(ev)), key)
  for (g in groups) {
    if (length(g) < 2) next
    g <- g[order(ev$start[g])]
    s <- ev$start[g[-1]]
    e <- ev$stop[g[-length(g)]]
    hit <- which(s < e & !near(s, e, exact))
    if (length(hit) > 0) {
      rows <- sort(ev$row[g[c(hit[1], hit[1] + 1)]])
      cli::cli_abort(
        "Rows {rows[1]} and {rows[2]} overlap in time and share code number {ev$num[g[1]]}.",
        call = call
      )
    }
  }
  invisible(TRUE)
}

# Neutral (code 0) cannot be scored with any AU or AD (Ekman, Friesen, &
# Hager, 2002, p. 350), so a 0 event that overlaps one in time gets a warning
# naming the rows; the bins they share drop the 0
warn_neutral_overlaps <- function(ev, exact = FALSE,
                                  call = rlang::caller_env()) {
  au_ad <- facs::facs_codes$number[facs::facs_codes$type %in% c("AU", "AD")]
  warn_overlaps(
    ev,
    first = which(ev$num %in% 0),
    conflicts = function(z, j) ev$num[j] %in% setdiff(au_ad, 0),
    header = paste(
      "Some events coded 0 (neutral) overlap an AU or AD, and the bins",
      "they share drop the 0:"
    ),
    more = "coded 0",
    exact = exact,
    call = call
  )
}

# An area is not scored as not visible if any AU that affects it can be
# scored (Ekman, Friesen, & Hager, 2002, p. 350), so a visibility event that
# overlaps an event it hides (see hides_code()) gets a warning naming the
# rows; the bins they share drop the hidden code
warn_visibility_overlaps <- function(ev, exact = FALSE,
                                     call = rlang::caller_env()) {
  prefix <- split_codes(ev$code)$prefix
  warn_overlaps(
    ev,
    first = which(ev$num %in% 70:74),
    conflicts = function(z, j) {
      hides_code(ev$num[z], prefix[z], ev$num[j], prefix[j])
    },
    header = paste(
      "Some events with a visibility code (70 to 74) overlap an event with a",
      "code from the area it hides, and the bins they share drop that code:"
    ),
    more = "with a visibility code",
    exact = exact,
    call = call
  )
}

# Warns once about the events in `first` (rows of `ev`) that overlap in time,
# within their ID, an event for which `conflicts(z, j)` is TRUE, naming up to
# five rows of `first` and every row each one overlaps
warn_overlaps <- function(ev, first, conflicts, header, more, exact = FALSE,
                          call = rlang::caller_env()) {
  if (length(first) == 0) return(invisible(TRUE))
  id <- match(ev$id, unique(ev$id))
  found <- character()
  for (z in first) {
    a <- which(id == id[z])
    a <- a[conflicts(z, a)]
    if (length(a) == 0) next
    # As in check_event_overlaps(): the later start against the stop of the
    # event that starts first
    s <- pmax(ev$start[z], ev$start[a])
    e <- ifelse(ev$start[z] <= ev$start[a], ev$stop[z], ev$stop[a])
    rows <- sort(unique(ev$row[a[s < e & !near(s, e, exact)]]))
    if (length(rows) > 0) {
      n <- length(rows)
      rows <- if (n <= 2) {
        paste(rows, collapse = " and ")
      } else {
        paste0(paste(rows[-n], collapse = ", "), ", and ", rows[n])
      }
      found <- c(found, paste0(
        "Row ", ev$row[z], " overlaps row", if (n > 1) "s", " ", rows, "."
      ))
    }
  }
  if (length(found) == 0) return(invisible(TRUE))
  shown <- utils::head(found, 5)
  if (length(found) > 5) {
    n_more <- length(found) - 5
    shown <- c(
      shown,
      paste0("And ", n_more, " more row", if (n_more > 1) "s", " ", more, ".")
    )
  }
  cli::cli_warn(
    c(header, stats::setNames(shown, rep("*", length(shown)))),
    call = call
  )
  invisible(FALSE)
}

check_data_frame <- function(x, call = rlang::caller_env()) {
  if (!is.data.frame(x)) {
    cli::cli_abort("{.arg x} must be a data frame.", call = call)
  }
}

check_columns <- function(x, cols, call = rlang::caller_env()) {
  missing <- setdiff(cols, names(x))
  if (length(missing) > 0) {
    cli::cli_abort(
      "{.arg x} must have the column{?s} {.field {missing}}.",
      call = call
    )
  }
}

check_times <- function(x, cols, whole = FALSE, call = rlang::caller_env()) {
  for (col in cols) {
    v <- x[[col]]
    if (!is.numeric(v) || anyNA(v) || any(!is.finite(v))) {
      cli::cli_abort(
        "{.field {col}} must be finite numbers with no {.code NA}.",
        call = call
      )
    }
    if (whole && any(v != round(v))) {
      cli::cli_abort(
        "{.field {col}} must hold whole frame numbers.",
        call = call
      )
    }
  }
}

code_numbers <- function(code) {
  if (length(code) == 0) return(numeric())
  as.numeric(extract_numcodes(code))
}

# Rounds values within floating-point error of a whole number
snap <- function(x) {
  r <- round(x)
  ifelse(abs(x - r) < 1e-9, r, x)
}

near <- function(a, b, exact = FALSE) {
  if (exact) return(a == b)
  abs(a - b) <= 1e-9 * pmax(1, abs(a), abs(b))
}

check_id <- function(x, call = rlang::caller_env()) {
  if ("id" %in% names(x) && !is.atomic(x$id)) {
    cli::cli_abort(
      "{.field id} must be an atomic column, such as character or numeric.",
      call = call
    )
  }
}
