#' Describe how often each FACS code occurs
#'
#' @param x An object created by [coding()], or a data frame of bins.
#' @param scheme An object created by [scheme()].
#' @param by_id `TRUE` to give one set of rows per ID.
#' @return A data frame with one row per code.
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
#' @inheritParams describe_codes
#' @return A data frame with one row per ordered pair of codes.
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
describe_inputs <- function(x, scheme, by_id, call = rlang::caller_env()) {
  if (!inherits(scheme, "facs_scheme") || length(scheme$occurrence) == 0) {
    cli::cli_abort(
      "{.arg scheme} must be a scheme with at least one code in {.field occurrence}.",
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
