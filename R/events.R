# events and bins --------------------------------------------------------------

events_to_bins <- function(x, width = NULL, time = c("continuous", "frames")) {
  time <- match.arg(time)
  check_data_frame(x)
  check_columns(x, c("code", "start", "stop"))
  if (time == "continuous") {
    if (!is.numeric(width) || length(width) != 1 || is.na(width) ||
        width <= 0) {
      cli::cli_abort("{.arg width} must be a single positive number.")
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
  check_event_overlaps(ev)

  ids <- unique(ev$id)
  out_id <- list()
  out_k <- list()
  out_codes <- list()
  for (i in seq_along(ids)) {
    e <- ev[ev$id %in% ids[i], , drop = FALSE]
    # Bins are [k * width, (k + 1) * width) and span every event of this ID
    k_lo <- floor(snap(min(e$start) / width))
    k_hi <- ceiling(snap(max(e$stop) / width)) - 1
    ks <- seq(k_lo, k_hi)
    # A bin holds an event's code when the event covers the bin's midpoint
    k_first <- ceiling(e$start / width - 0.5)
    k_last <- ceiling(e$stop / width - 0.5) - 1
    n <- pmax(k_last - k_first + 1, 0)
    bin <- unlist(Map(function(a, m) a + seq_len(m) - 1, k_first, n))
    code <- rep(e$code, times = n)
    codes <- split(code, factor(bin - k_lo + 1, levels = seq_along(ks)))
    out_id[[i]] <- rep(i, length(ks))
    out_k[[i]] <- ks
    out_codes[[i]] <- unname(codes)
  }
  k <- unlist(out_k)
  codes <- unlist(out_codes, recursive = FALSE)
  # Code 0 (neutral) marks a bin only when no other code is present
  codes <- lapply(codes, function(z) {
    z <- z[z != "0"]
    if (length(z) == 0) "0" else z
  })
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
  coded <- validate_coding(vapply(codes, paste, "", collapse = "+"))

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

bins_to_events <- function(x, time = c("continuous", "frames")) {
  time <- match.arg(time)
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
  coded <- coding(as.character(x$coding))
  id <- if ("id" %in% names(x)) x$id else rep(NA, nrow(x))

  ids <- unique(id)
  out <- vector("list", length(ids))
  for (i in seq_along(ids)) {
    rows <- which(id %in% ids[i])
    rows <- rows[order(start[rows])]
    s <- start[rows]
    e <- stop[rows]
    overlap <- which(s[-1] < e[-length(e)] & !near(s[-1], e[-length(e)]))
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
      new_run <- c(TRUE, diff(b) != 1 | !near(s[b[-1]], e[b[-length(b)]]))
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

# helpers ----------------------------------------------------------------------

# Splits each event into one row per code, with times as [start, stop)
prep_events <- function(x, time) {
  if (is.factor(x$code)) x$code <- as.character(x$code)
  if (!is.character(x$code) || anyNA(x$code)) {
    cli::cli_abort("{.field code} must be a character column with no {.code NA}.")
  }
  check_times(x, c("start", "stop"), whole = time == "frames")
  if (time == "frames") {
    if (any(x$stop < x$start)) {
      rows <- which(x$stop < x$start)
      cli::cli_abort("{.field stop} must not be before {.field start} (rows {rows}).")
    }
    x$stop <- x$stop + 1
  } else if (any(x$stop <= x$start)) {
    rows <- which(x$stop <= x$start)
    cli::cli_abort("{.field stop} must be after {.field start} (rows {rows}).")
  }
  codes <- strsplit(as.character(coding(x$code)), "+", fixed = TRUE)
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
check_event_overlaps <- function(ev) {
  key <- paste(match(ev$id, unique(ev$id)), ev$num)
  groups <- split(seq_len(nrow(ev)), key)
  for (g in groups) {
    if (length(g) < 2) next
    g <- g[order(ev$start[g])]
    s <- ev$start[g[-1]]
    e <- ev$stop[g[-length(g)]]
    hit <- which(s < e & !near(s, e))
    if (length(hit) > 0) {
      rows <- sort(ev$row[g[c(hit[1], hit[1] + 1)]])
      cli::cli_abort(
        "Rows {rows[1]} and {rows[2]} overlap in time and share code number {ev$num[g[1]]}."
      )
    }
  }
  invisible(TRUE)
}

check_data_frame <- function(x) {
  if (!is.data.frame(x)) {
    cli::cli_abort("{.arg x} must be a data frame.")
  }
}

check_columns <- function(x, cols) {
  missing <- setdiff(cols, names(x))
  if (length(missing) > 0) {
    cli::cli_abort("{.arg x} must have the column{?s} {.field {missing}}.")
  }
}

check_times <- function(x, cols, whole = FALSE) {
  for (col in cols) {
    v <- x[[col]]
    if (!is.numeric(v) || anyNA(v) || any(!is.finite(v))) {
      cli::cli_abort("{.field {col}} must be numbers with no {.code NA}.")
    }
    if (whole && any(v != round(v))) {
      cli::cli_abort("{.field {col}} must hold whole frame numbers.")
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

near <- function(a, b) {
  abs(a - b) <= 1e-9 * pmax(1, abs(a), abs(b))
}
