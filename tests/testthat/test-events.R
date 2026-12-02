# test events_to_bins() --------------------------------------------------------
testthat::test_that("events_to_bins() codes bins by their midpoints", {
  ev <- data.frame(
    code = c("12C", "6"),
    start = c(0.25, 1.0),
    stop = c(1.0, 1.9)
  )
  bins <- events_to_bins(ev, width = 0.5)
  # Bins run from 0 (the bin holding 0.25) to 2 (the bin holding 1.9)
  testthat::expect_equal(bins$start, c(0, 0.5, 1, 1.5))
  testthat::expect_equal(bins$stop, c(0.5, 1, 1.5, 2))
  # 12C covers the midpoints 0.25 and 0.75; 6 covers 1.25 and 1.75
  testthat::expect_s3_class(bins$coding, "facs_coding")
  testthat::expect_equal(
    as.character(bins$coding),
    c("12C", "12C", "6", "6")
  )
})

testthat::test_that("events_to_bins() places a midpoint tie by the midpoint", {
  w <- 0.2
  m <- (w + 2 * w) / 2
  # The second bin's midpoint is the event's excluded stop
  bins <- events_to_bins(data.frame(code = "1", start = 0, stop = m), w)
  testthat::expect_equal(as.character(bins$coding), c("1", NA))
  # The second bin's midpoint is the event's included start
  bins <- events_to_bins(data.frame(code = "1", start = m, stop = 0.4), w)
  testthat::expect_equal(as.character(bins$coding), "1")
})

testthat::test_that("events_to_bins() keeps bins in order near an edge", {
  ev <- data.frame(code = "1", start = 1 - 1e-10, stop = 1 + 1e-10)
  bins <- events_to_bins(ev, width = 1)
  testthat::expect_false(is.unsorted(bins$start))
})

testthat::test_that("events_to_bins() fills uncovered bins with 0 on request", {
  ev <- data.frame(code = c("1", "2"), start = c(0, 3), stop = c(1, 4))
  bins <- events_to_bins(ev, width = 1, fill = "0")
  testthat::expect_equal(as.character(bins$coding), c("1", "0", "0", "2"))
})

testthat::test_that("events_to_bins() gives NA to uncovered bins by default", {
  # A gap between events, an event that covers no midpoint, and a 0 event
  ev <- data.frame(
    code = c("1", "2", "0", "4"),
    start = c(0, 1.1, 3, 4),
    stop = c(1, 1.4, 4, 5)
  )
  bins <- events_to_bins(ev, width = 1)
  testthat::expect_equal(bins$start, 0:4)
  testthat::expect_s3_class(bins$coding, "facs_coding")
  testthat::expect_equal(
    as.character(bins$coding),
    c("1", NA, NA, "0", "4")
  )
  frames <- data.frame(code = c("1", "2"), start = c(1, 4), stop = c(2, 4))
  bins <- events_to_bins(frames, time = "frames")
  testthat::expect_equal(as.character(bins$coding), c("1", "1", NA, "2"))
})

testthat::test_that("events_to_bins() defaults to fill = NA", {
  ev <- data.frame(code = c("1", "2"), start = c(0, 3), stop = c(1, 4))
  testthat::expect_identical(
    events_to_bins(ev, width = 1, fill = NA),
    events_to_bins(ev, width = 1)
  )
})

testthat::test_that("events_to_bins() passes visibility codes through", {
  ev <- data.frame(
    code = c("12", "73", "74", "L73+R12"),
    start = 0:3,
    stop = 1:4
  )
  for (fill in list("0", NA)) {
    bins <- events_to_bins(ev, width = 1, fill = fill)
    testthat::expect_equal(
      as.character(bins$coding),
      c("12", "73", "74", "R12+L73")
    )
  }
})

testthat::test_that("events_to_bins() allows NA bins between exclusive codes", {
  pair <- facs_exclusives[1, ]
  ev <- data.frame(
    code = as.character(c(pair$code1, pair$code2)),
    start = c(0, 3),
    stop = c(1, 4)
  )
  bins <- events_to_bins(ev, width = 1)
  testthat::expect_equal(sum(is.na(bins$coding)), 2)
})

testthat::test_that("events_to_bins() skips events that cover no midpoint", {
  ev <- data.frame(code = c("1", "2"), start = c(0, 0.1), stop = c(2, 0.4))
  bins <- events_to_bins(ev, width = 1)
  testthat::expect_equal(as.character(bins$coding), c("1", "1"))
})

testthat::test_that("events_to_bins() counts onset and offset frames", {
  ev <- data.frame(code = c("1+2", "12"), start = c(10, 12), stop = c(12, 12))
  bins <- events_to_bins(ev, time = "frames")
  testthat::expect_equal(names(bins), c("frame", "coding"))
  testthat::expect_equal(bins$frame, 10:12)
  testthat::expect_equal(
    as.character(bins$coding),
    c("1+2", "1+2", "1+2+12")
  )
})

testthat::test_that("events_to_bins() splits combination rows by code", {
  ev <- data.frame(code = c("1+2", "2+4"), start = c(0, 2), stop = c(2, 4))
  bins <- events_to_bins(ev, width = 1)
  testthat::expect_equal(
    as.character(bins$coding),
    c("1+2", "1+2", "2+4", "2+4")
  )
})

testthat::test_that("events_to_bins() bins each ID on its own", {
  ev <- data.frame(
    id = c("b", "a", "b"),
    code = c("1", "2", "4"),
    start = c(0, 5, 1),
    stop = c(1, 6, 2)
  )
  bins <- events_to_bins(ev, width = 1)
  testthat::expect_equal(names(bins), c("id", "start", "stop", "coding"))
  testthat::expect_equal(bins$id, c("b", "b", "a"))
  testthat::expect_equal(bins$start, c(0, 1, 5))
  testthat::expect_equal(as.character(bins$coding), c("1", "4", "2"))
  ev$id <- factor(ev$id)
  testthat::expect_equal(events_to_bins(ev, width = 1)$id, factor(c("b", "b", "a")))
})

testthat::test_that("events_to_bins() refuses overlapping events of a code", {
  ev <- data.frame(code = c("12C", "1", "L12"), start = c(0, 0, 1), stop = 2)
  testthat::expect_error(
    events_to_bins(ev, width = 1),
    "Rows 1 and 3 overlap"
  )
  # Events in different IDs, or that only touch, do not overlap
  ev$id <- c("a", "a", "b")
  testthat::expect_no_error(events_to_bins(ev, width = 1))
  ev <- data.frame(code = c("12C", "12D"), start = c(0, 1), stop = c(1, 2))
  testthat::expect_no_error(events_to_bins(ev, width = 1))
  ev <- data.frame(code = "12", start = c(0, 0.3), stop = c(0.1 + 0.2, 0.4))
  testthat::expect_no_error(events_to_bins(ev, width = 0.1))
  # Frames that share an offset and onset overlap
  ev <- data.frame(code = "12", start = c(10, 12), stop = c(12, 13))
  testthat::expect_error(events_to_bins(ev, time = "frames"), "overlap")
})

testthat::test_that("events_to_bins() warns when a 0 event overlaps an action", {
  ev <- data.frame(code = c("0", "12"), start = c(0, 0.5), stop = c(1, 1.5))
  testthat::expect_warning(
    bins <- events_to_bins(ev, width = 0.5),
    "Row 1 overlaps row 2"
  )
  testthat::expect_equal(as.character(bins$coding), c("0", "12", "12"))
  # Each 0 row is listed with every action row it overlaps
  ev <- data.frame(
    code = c("1+2", "0", "6", "0", "12"),
    start = c(0, 0, 3, 4, 4.5),
    stop = c(2, 3.5, 4, 5, 6)
  )
  testthat::expect_warning(
    events_to_bins(ev, width = 1),
    "Row 2 overlaps rows 1 and 3.*Row 4 overlaps row 5"
  )
  # Every row a 0 event overlaps is named, and five 0 rows at most
  ev <- data.frame(
    code = c("0", rep("12", 30)), start = c(0, 0:29), stop = c(30, 1:30)
  )
  testthat::expect_warning(
    events_to_bins(ev, width = 1),
    paste0("Row 1 overlaps rows ", paste(2:30, collapse = ", "), ", and 31")
  )
  ev <- data.frame(code = rep(c("0", "12"), 6), start = rep(0:5, each = 2),
    stop = rep(1:6, each = 2))
  testthat::expect_warning(
    events_to_bins(ev, width = 1),
    "Row 9 overlaps row 10.*And 1 more row coded 0"
  )
  # A very short action inside a 0 event overlaps it, as with one code
  ev <- data.frame(code = c("0", "12"), start = c(0, 0.25),
    stop = c(1, 0.25 + 1e-10))
  testthat::expect_warning(events_to_bins(ev, width = 0.5), "overlaps")
  # Touching events, other IDs, and codes 70 to 74 give no warning
  ev <- data.frame(code = c("0", "12"), start = c(0, 1), stop = c(1, 2))
  testthat::expect_no_warning(events_to_bins(ev, width = 1))
  ev <- data.frame(id = c("a", "b"), code = c("0", "12"), start = 0, stop = 1)
  testthat::expect_no_warning(events_to_bins(ev, width = 1))
  ev <- data.frame(code = c("0", "73", "R72"), start = 0, stop = 1)
  testthat::expect_no_warning(events_to_bins(ev, width = 1))
  # In frames, an onset on a 0 event's offset frame overlaps it
  fr <- data.frame(code = c("0", "12"), start = c(1, 3), stop = c(3, 5))
  testthat::expect_warning(events_to_bins(fr, time = "frames"), "overlaps")
  fr$start[2] <- 4
  testthat::expect_no_warning(events_to_bins(fr, time = "frames"))
})

testthat::test_that("events_to_bins() warns when a visibility event hides an event", {
  ev <- data.frame(code = c("74", "12"), start = c(0, 0.5), stop = c(1, 1.5))
  testthat::expect_warning(
    bins <- events_to_bins(ev, width = 0.5),
    "Row 1 overlaps row 2"
  )
  testthat::expect_equal(as.character(bins$coding), c("74", "74", "12"))
  # Only the hidden codes leave the shared bins
  ev <- data.frame(
    code = c("L73", "12+53", "70", "1", "6"),
    start = c(0, 0, 2, 2, 2.5),
    stop = c(1, 1, 3, 2.5, 3)
  )
  testthat::expect_warning(
    bins <- events_to_bins(ev, width = 0.5),
    "Row 1 overlaps row 2\\..*Row 3 overlaps row 4\\."
  )
  testthat::expect_equal(
    as.character(bins$coding), c("53+L73", "53+L73", NA, NA, "70", "6+70")
  )
  # Five visibility rows at most
  ev <- data.frame(code = rep(c("72", "12"), 6), start = rep(0:5, each = 2),
    stop = rep(1:6, each = 2))
  testthat::expect_warning(
    events_to_bins(ev, width = 1),
    "Row 9 overlaps row 10.*And 1 more row with a visibility code"
  )
  # The other side, codes outside the area, touching events, and other IDs
  # give no warning
  ev <- data.frame(code = c("L73", "R12", "53", "21"), start = 0, stop = 1)
  testthat::expect_no_warning(bins <- events_to_bins(ev, width = 1))
  testthat::expect_equal(as.character(bins$coding), "R12+21+53+L73")
  ev <- data.frame(code = c("70", "12"), start = 0, stop = 1)
  testthat::expect_no_warning(events_to_bins(ev, width = 1))
  ev <- data.frame(code = c("72", "12"), start = c(0, 1), stop = c(1, 2))
  testthat::expect_no_warning(events_to_bins(ev, width = 1))
  ev <- data.frame(id = c("a", "b"), code = c("72", "12"), start = 0, stop = 1)
  testthat::expect_no_warning(events_to_bins(ev, width = 1))
  # In frames, an onset on a visibility event's offset frame overlaps it
  fr <- data.frame(code = c("71", "6"), start = c(1, 3), stop = c(3, 5))
  testthat::expect_warning(
    bins <- events_to_bins(fr, time = "frames"),
    "overlaps"
  )
  testthat::expect_equal(
    as.character(bins$coding), c("71", "71", "71", "6", "6")
  )
})

testthat::test_that("events_to_bins() refuses bins with exclusive codes", {
  pair <- facs_exclusives[1, ]
  ev <- data.frame(
    code = as.character(c(pair$code1, pair$code2)),
    start = c(0, 1),
    stop = c(2, 3)
  )
  testthat::expect_error(events_to_bins(ev, width = 1), "cannot occur together")
  ev$id <- "v1"
  testthat::expect_error(events_to_bins(ev, width = 1), "ID v1")
})

testthat::test_that("events_to_bins() checks its input", {
  ev <- data.frame(code = "1", start = 0, stop = 1)
  testthat::expect_error(events_to_bins(list(1), width = 1), "data frame")
  testthat::expect_error(
    events_to_bins(ev[, c("code", "start")], width = 1),
    "stop"
  )
  testthat::expect_error(events_to_bins(ev), "width")
  testthat::expect_error(events_to_bins(ev, width = -1), "width")
  testthat::expect_error(events_to_bins(ev, width = Inf), "finite")
  testthat::expect_error(
    events_to_bins(transform(ev, id = I(list("a"))), width = 1),
    "atomic"
  )
  testthat::expect_error(events_to_bins(ev, width = 1, time = "frames"), "width")
  testthat::expect_error(
    events_to_bins(transform(ev, code = NA_character_), width = 1),
    "code"
  )
  testthat::expect_error(events_to_bins(transform(ev, code = "1+1"), width = 1))
  testthat::expect_error(
    events_to_bins(transform(ev, start = NA), width = 1),
    "start"
  )
  testthat::expect_error(events_to_bins(transform(ev, stop = 0), width = 1), "after")
  testthat::expect_error(
    events_to_bins(transform(ev, stop = Inf), width = 1),
    "finite"
  )
  testthat::expect_error(
    events_to_bins(transform(ev, stop = 1.5), time = "frames"),
    "whole"
  )
  testthat::expect_error(
    events_to_bins(transform(ev, stop = -1), time = "frames"),
    "before"
  )
  testthat::expect_error(events_to_bins(ev, width = 1, fill = "74"), "fill")
  testthat::expect_error(events_to_bins(ev, width = 1, fill = 0), "fill")
  testthat::expect_error(events_to_bins(ev, width = 1, fill = NULL), "fill")
  testthat::expect_error(
    events_to_bins(ev, width = 1, fill = c("0", NA)),
    "fill"
  )
})

# test bins_to_events() --------------------------------------------------------
testthat::test_that("bins_to_events() gives one row per run of a code", {
  bins <- data.frame(
    start = 0:5,
    stop = 1:6,
    coding = c("1+12C", "1+12C", "1+12D", "0", "1", NA)
  )
  ev <- bins_to_events(bins)
  testthat::expect_equal(names(ev), c("code", "start", "stop"))
  testthat::expect_equal(ev$code, c("1", "12C", "12D", "1"))
  testthat::expect_equal(ev$start, c(0, 0, 2, 4))
  testthat::expect_equal(ev$stop, c(3, 2, 3, 5))
})

testthat::test_that("bins_to_events() splits runs at gaps between bins", {
  bins <- data.frame(start = c(0, 1, 3), stop = c(1, 2, 4), coding = "6")
  ev <- bins_to_events(bins)
  testthat::expect_equal(ev$start, c(0, 3))
  testthat::expect_equal(ev$stop, c(2, 4))
  frames <- data.frame(frame = c(1, 2, 4, 5), coding = c("L2", "L2", "L2", "R2"))
  ev <- bins_to_events(frames, time = "frames")
  testthat::expect_equal(ev$code, c("L2", "L2", "R2"))
  testthat::expect_equal(ev$start, c(1, 4, 5))
  testthat::expect_equal(ev$stop, c(2, 4, 5))
})

testthat::test_that("bins_to_events() gives no rows for no bins", {
  bins <- data.frame(start = numeric(), stop = numeric(), coding = character())
  ev <- bins_to_events(bins)
  testthat::expect_equal(names(ev), c("code", "start", "stop"))
  testthat::expect_equal(nrow(ev), 0)
})

testthat::test_that("bins_to_events() sorts bins by time within each ID", {
  bins <- data.frame(
    id = c(2, 1, 2, 1),
    start = c(1, 1, 0, 0),
    stop = c(2, 2, 1, 1),
    coding = c("4", "1", "4", "2")
  )
  ev <- bins_to_events(bins)
  testthat::expect_equal(ev$id, c(2, 1, 1))
  testthat::expect_equal(ev$code, c("4", "2", "1"))
  testthat::expect_equal(ev$start, c(0, 0, 1))
})

testthat::test_that("bins_to_events() checks its input", {
  bins <- data.frame(start = 0:1, stop = 1:2, coding = "1")
  testthat::expect_error(bins_to_events(1), "data frame")
  testthat::expect_error(bins_to_events(bins[, c("start", "coding")]), "stop")
  testthat::expect_error(bins_to_events(bins, time = "frames"), "frame")
  testthat::expect_error(bins_to_events(transform(bins, coding = "1+1")))
  testthat::expect_error(bins_to_events(transform(bins, stop = 0:1)), "after")
  testthat::expect_error(
    bins_to_events(transform(bins, start = c(0, 0.5))),
    "overlap"
  )
  testthat::expect_error(
    bins_to_events(transform(bins, id = I(list("a", "b")))),
    "atomic"
  )
  frames <- data.frame(frame = c(1, 1), coding = "1")
  testthat::expect_error(bins_to_events(frames, time = "frames"), "overlap")
  frames <- data.frame(frame = c(1e9, 1e9), coding = "1")
  testthat::expect_error(bins_to_events(frames, time = "frames"), "overlap")
  testthat::expect_error(
    bins_to_events(transform(frames, frame = c(1, 1.5)), time = "frames"),
    "whole"
  )
})

# test align_bins() ------------------------------------------------------------
testthat::test_that("align_bins() keeps every bin and gives NA where a coder has none", {
  a <- events_to_bins(data.frame(code = "12", start = 0, stop = 2), width = 1)
  b <- events_to_bins(data.frame(code = "6", start = 1, stop = 3), width = 1)
  out <- align_bins(a, b)
  testthat::expect_equal(names(out), c("start", "stop", "C1", "C2"))
  testthat::expect_equal(out$start, 0:2)
  testthat::expect_equal(out$stop, 1:3)
  testthat::expect_s3_class(out$C1, "facs_coding")
  testthat::expect_s3_class(out$C2, "facs_coding")
  testthat::expect_equal(as.character(out$C1), c("12", "12", NA))
  testthat::expect_equal(as.character(out$C2), c(NA, "6", "6"))
  out <- align_bins(a, b, coder_names = c("ann", "bo"))
  testthat::expect_equal(names(out), c("start", "stop", "ann", "bo"))
})

testthat::test_that("align_bins() matches bins by ID and orders by ID then time", {
  a <- events_to_bins(
    data.frame(id = c("v2", "v1"), code = c("1", "2"), start = c(0, 5),
      stop = c(1, 6)),
    time = "frames"
  )
  b <- events_to_bins(
    data.frame(id = c("v1", "v3"), code = c("2", "4"), start = c(4, 0),
      stop = c(5, 0)),
    time = "frames"
  )
  out <- align_bins(a, b)
  testthat::expect_equal(names(out), c("id", "frame", "C1", "C2"))
  testthat::expect_equal(out$id, c("v2", "v2", "v1", "v1", "v1", "v3"))
  testthat::expect_equal(out$frame, c(0, 1, 4, 5, 6, 0))
  testthat::expect_equal(
    as.character(out$C1),
    c("1", "1", NA, "2", "2", NA)
  )
  testthat::expect_equal(
    as.character(out$C2),
    c(NA, NA, "2", "2", NA, "4")
  )
})

testthat::test_that("align_bins() matches bins whose times differ by rounding", {
  w <- 1 / 30
  a <- events_to_bins(data.frame(code = "1", start = 0, stop = 3 * w), w)
  # 1 - 29 / 30 is not exactly 1 / 30
  b <- data.frame(start = c(1 - 29 * w, 2 * w), stop = c(2, 3) * w,
    coding = "2")
  testthat::expect_false(b$start[1] == a$start[2])
  out <- align_bins(a, b)
  testthat::expect_equal(nrow(out), 3)
  testthat::expect_equal(as.character(out$C2), c(NA, "2", "2"))
})

testthat::test_that("align_bins() matches whole and double frame numbers", {
  a <- data.frame(frame = c(100000L, 100001L), coding = "1")
  b <- data.frame(frame = c(1e5, 1e15, 1e15 + 1), coding = c("1", "2", "4"))
  out <- align_bins(a, b)
  testthat::expect_equal(out$frame, c(1e5, 1e5 + 1, 1e15, 1e15 + 1))
  testthat::expect_equal(as.character(out$C1), c("1", "1", NA, NA))
  testthat::expect_equal(as.character(out$C2), c("1", NA, "2", "4"))
})

testthat::test_that("align_bins() matches bins far from 0", {
  b <- function(t) {
    events_to_bins(data.frame(code = "1", start = t, stop = t + 0.05), 0.01)
  }
  out <- align_bins(b(3600), b(0))
  testthat::expect_equal(nrow(out), 10)
  out <- align_bins(b(3600), b(3600.02))
  testthat::expect_equal(nrow(out), 7)
  testthat::expect_equal(sum(!is.na(out$C1) & !is.na(out$C2)), 3)
})

testthat::test_that("align_bins() checks its input", {
  a <- data.frame(start = 0:1, stop = 1:2, coding = "1")
  testthat::expect_error(align_bins(a), "two or more")
  testthat::expect_error(align_bins(a, "1"), "data frame")
  testthat::expect_error(align_bins(a, a[c("start", "stop")]), "coding")
  testthat::expect_error(
    align_bins(a, data.frame(frame = 0:1, coding = "1")),
    "frame"
  )
  testthat::expect_error(align_bins(a, cbind(id = "x", a)), "id")
  testthat::expect_error(
    align_bins(a, data.frame(start = c(0, 0.5), stop = c(0.5, 1),
      coding = "1")),
    "width"
  )
  testthat::expect_error(
    align_bins(a, data.frame(start = 0.5, stop = 1.5, coding = "1")),
    "multiples"
  )
  testthat::expect_error(
    align_bins(a, data.frame(start = 1e-6, stop = 1 + 1e-6, coding = "1")),
    "multiples"
  )
  testthat::expect_error(
    align_bins(
      data.frame(start = 0, stop = 1e-9, coding = "1"),
      data.frame(start = 0, stop = 5e-10, coding = "1")
    ),
    "width"
  )
  testthat::expect_error(align_bins(a, rbind(a, a)), "more than once")
  testthat::expect_error(align_bins(a, transform(a, coding = "1+1")))
  testthat::expect_error(align_bins(a, a, coder_names = "x"), "coder_names")
  testthat::expect_error(
    align_bins(a, a, coder_names = c("", "x")),
    "coder_names"
  )
  testthat::expect_error(
    align_bins(a, a, coder_names = c("x", "x")),
    "coder_names"
  )
  testthat::expect_error(
    align_bins(a, a, coder_names = c("start", "x")),
    "coder_names"
  )
})

# test round trips -------------------------------------------------------------
testthat::test_that("events survive a round trip through bins", {
  ev <- data.frame(
    id = c("a", "a", "a", "b"),
    code = c("1", "12C", "12D", "L14"),
    start = c(0, 0.1, 0.3, 0.2),
    stop = c(0.4, 0.3, 0.5, 0.3)
  )
  back <- bins_to_events(events_to_bins(ev, width = 0.1))
  testthat::expect_equal(back, ev)

  frames <- data.frame(
    id = c(1, 1, 2),
    code = c("1", "2", "4B"),
    start = c(1, 3, 7),
    stop = c(5, 3, 9)
  )
  back <- bins_to_events(events_to_bins(frames, time = "frames"), time = "frames")
  testthat::expect_equal(back, frames)
})

testthat::test_that("a code hidden by a visibility event comes back shorter", {
  ev <- data.frame(code = c("74", "12"), start = c(0, 0.5), stop = c(1, 1.5))
  back <- bins_to_events(suppressWarnings(events_to_bins(ev, width = 0.5)))
  testthat::expect_equal(as.character(back$code), c("74", "12"))
  testthat::expect_equal(back$start, c(0, 1))
  testthat::expect_equal(back$stop, c(1, 1.5))
})

testthat::test_that("events survive a round trip through bins with gaps", {
  ev <- data.frame(
    id = c("a", "a", "a", "b"),
    code = c("1", "12C", "0", "L14"),
    start = c(0, 0.1, 0.6, 0.2),
    stop = c(0.4, 0.3, 0.8, 0.3)
  )
  bins <- events_to_bins(ev, width = 0.1)
  testthat::expect_equal(sum(is.na(bins$coding)), 2)
  back <- bins_to_events(bins)
  testthat::expect_equal(back, ev[ev$code != "0", ], ignore_attr = TRUE)
})

testthat::test_that("events and bins warn once about letters on codes not scored for intensity", {
  ev <- data.frame(code = c("45B", "12C+46A"), start = c(0, 2), stop = c(1, 3))
  testthat::expect_warning(
    b1 <- events_to_bins(ev, width = 0.5), "45, 46", class = "warning"
  )
  b2 <- suppressWarnings(events_to_bins(ev, width = 0.5))
  warned <- list()
  withCallingHandlers(
    align_bins(b1, b2),
    warning = function(w) {
      warned[[length(warned) + 1]] <<- conditionMessage(w)
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_length(warned, 1)
  testthat::expect_match(warned[[1]], "45, 46")
})
