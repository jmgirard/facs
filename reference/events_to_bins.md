# Convert between timed events and binned codings

`events_to_bins()` turns a data frame of timed FACS events into one
coding per temporal bin, such as one per video frame. `bins_to_events()`
does the reverse and turns binned codings back into timed events.

## Usage

``` r
events_to_bins(x, width = NULL, time = c("continuous", "frames"), fill = NA)

bins_to_events(x, time = c("continuous", "frames"))
```

## Arguments

- x:

  For `events_to_bins()`, a data frame of events with the columns
  `code`, `start`, and `stop`, and optionally `id`. `code` is a
  character column with no `NA`, and each value is a FACS coding string
  that [`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
  accepts: one code (as in `"12C"`) or a combination (as in
  `"1+2+12C"`). `start` and `stop` are finite numbers with no `NA`. `id`
  is an atomic column, such as character, numeric, or factor.

  For `bins_to_events()`, a data frame of bins with a `coding` column
  (character or an object created by
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md)) and
  optionally an atomic `id` column. With `time = "continuous"`, it also
  needs `start` and `stop`, finite numbers with no `NA` where `stop` is
  after `start`. With `time = "frames"`, it needs `frame` instead, whole
  numbers with no `NA`. The output of `events_to_bins()` has this form.

- width:

  The width of each bin, as a single positive finite number in the same
  unit as `start` and `stop`. For video at 30 frames per second with
  times in seconds, use `width = 1/30`. It is required when
  `time = "continuous"` and must not be given when `time = "frames"`.

- time:

  Either `"continuous"` (the default), for times that are numbers in any
  unit, or `"frames"`, for times that are whole frame numbers.

- fill:

  The coding given to a bin that holds no code: `NA` (the default) to
  mark it uncoded, or `"0"` to code it neutral.

## Value

`events_to_bins()` returns a data frame with one row per bin, ordered by
ID (in the order the IDs first appear in `x`) and then by time. Its
columns are `id` (only when `x` has an `id` column, and of the same
type), then `start` and `stop` (with `time = "continuous"`) or `frame`
(with `time = "frames"`), then `coding`, an object of class
`facs_coding` like the output of
[`coding()`](https://jmgirard.github.io/facs/reference/coding.md). The
`coding` column can go straight into
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
[`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md),
and
[`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md).
To compare coders, give each coder's result to
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md),
which matches the bins by ID and time with
[`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md),
so the coders' events need not span the same bins.

`bins_to_events()` returns a data frame with one row per event, ordered
by ID (in the order the IDs first appear in `x`), then by `start`, then
by code number. Its columns are `id` (only when `x` has one), `code` (a
character column), `start`, and `stop`. With `time = "continuous"`,
`start` is the first bin's `start` and `stop` is the last bin's `stop`.
With `time = "frames"`, `start` and `stop` are the first and last frames
of the run, and both are counted. When `x` has no rows, or none of its
bins holds a code, the result has these columns and no rows.

## Details

In `events_to_bins()`, each row of `x` is an event. A row whose `code`
holds a combination, such as `"1+2+12C"`, is split into one event per
code, each with the row's times. A bin holds an event's code when the
event covers the bin's midpoint. So an event that covers part of a bin
counts for that bin only if it covers the bin's middle, and an event too
short to cover any bin's midpoint appears in no bin. A bin that holds no
code gets `fill`, which is `NA` (uncoded) by default, and code 0 given
as an event is dropped from any bin that also holds another code. Each
ID is binned on its own.

A bin with no action scored can mean one of three things:

- Neutral: the face was coded and showed no action. FACS scores this as
  code 0 (Ekman, Friesen, & Hager, 2002, p. 350).

- Not visible or unscorable: the face was coded but could not be scored.
  FACS scores this as code 70 (brows and forehead not visible), 71 (eyes
  not visible), 72 (lower face not visible), 73 (entire face not
  visible), or 74 (unscorable movement), and these codes go in `x` as
  events like any other (Ekman, Friesen, & Hager, 2002, p. 322).
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  and
  [`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  give `NA` for the codes each one hides.

- Uncoded: nobody coded that stretch, such as a gap between the segments
  a coder worked on. FACS has no code for this. By default, every bin
  that no event covers gets an `NA` coding, so stretches that were coded
  neutral need events coded `"0"`. A bin also gets `NA` when an event
  falls inside it without covering its midpoint.

When `x` leaves neutral stretches out instead of coding them `"0"`, as
when each row is one action unit's onset and offset in a fully coded
video, use `fill = "0"` so that bins without an event are coded neutral.

Times are read in one of two ways:

- With `time = "continuous"` (the default), times are numbers in any
  unit, usually seconds. An event covers `[start, stop)`, so `stop`
  itself is not included, and `stop` must be after `start`. Bins are
  `width` wide, with edges at multiples of `width` counted from 0, so
  each bin covers `[k * width, (k + 1) * width)` for some whole number
  `k`. For each ID, the bins run from the bin that holds the earliest
  `start` to the last bin that starts before the latest `stop`, so a
  `stop` on a bin edge does not add the bin that begins at that edge. A
  time within floating-point error of a bin edge counts as on the edge.

- With `time = "frames"`, times are whole frame numbers and each bin is
  one frame. An event's `start` and `stop` are its onset and offset
  frames, and both are coded, so `stop` may equal `start` but must not
  be before it. Every frame from onset to offset holds the event's code.
  For each ID, the bins run from the earliest onset frame to the latest
  offset frame.

Two events with the same code number cannot overlap in time within one
ID, and if they do, the error names the two rows. Letters are ignored
here, so `"12C"` and `"L12"` share the number 12. With
`time = "continuous"`, events that only touch, where one event's `stop`
equals the other's `start`, do not overlap. With `time = "frames"`, the
offset frame is coded, so an event whose onset is another event's offset
frame overlaps it. To put two such events back to back, start the second
on the frame after the first one's offset.

FACS does not score neutral with any AU or AD (Ekman, Friesen, & Hager,
2002, p. 350), so an event coded 0 that overlaps an event with an AU or
AD gives a warning that names up to five rows coded 0 and the rows each
one overlaps. Overlap is judged by time, as above. The bins the two
events share drop the 0, as any bin with another code does.
Supplementary codes (type `"SC"` in
[facs_codes](https://jmgirard.github.io/facs/reference/facs_codes.md)),
such as 50 (speech) and 70 to 74, can overlap an event coded 0 without a
warning.

Likewise, an area is not scored as not visible if any action that
affects it can be scored (Ekman, Friesen, & Hager, 2002, p. 350), so an
event with a visibility code (70 to 74) that overlaps an event with a
code from the area it hides gives a warning that names the rows in the
same way. The bins the two events share keep the visibility code and
drop the hidden code, so
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
gives `NA` for that code there. A visibility code for one side does not
hide a code for the other side, as with events `"L73"` and `"R12"`.
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
lists the codes each visibility code hides.

A bin whose codes include a pair listed in
[facs_exclusives](https://jmgirard.github.io/facs/reference/facs_exclusives.md)
is also an error, which lists each such bin (with its ID when `x` has an
`id` column). These pairs are matched as in
[`coding()`](https://jmgirard.github.io/facs/reference/coding.md), by
code number, with the letter conditions described in
[facs_exclusives](https://jmgirard.github.io/facs/reference/facs_exclusives.md).

In `bins_to_events()`, each event is one code, with its prefix and
intensity letters (as in `"L12C"`), over a run of consecutive bins that
hold that exact code. A run ends at a bin without the code, at a gap
between bins (a bin whose `start` is not the previous bin's `stop`, or a
skipped frame number), or where the code's prefix or intensity letter
changes, so `"12C"` followed by `"12D"` gives two events. Bins coded
`"0"` or `NA` give no events. Within each ID, the bins are first sorted
by time, and bins that overlap are an error (with `time = "frames"`, a
repeated frame number).

With `time = "continuous"`, when every `start` and `stop` in `x` falls
on a bin edge, `bins_to_events(events_to_bins(x, width = w))` gives back
the events in `x` up to floating-point error. With `time = "frames"`
passed to both functions, the same holds for any `x`. In both cases, the
result differs from `x` in these ways:

- A combination row comes back as one row per code.

- Two events with the exact same code that touch (in frames, that sit
  back to back) come back as one event.

- Events coded `"0"` are dropped.

- A code that an overlapping visibility event hides is missing from the
  bins the two events share, so its event comes back shorter or split in
  two.

- Codes come back as
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
  writes them, so `"12c"` becomes `"12C"`.

- Rows are ordered by ID, then `start`, then code number.

## References

Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial action coding
system: The manual. Research Nexus.

## Examples

``` r
ev <- data.frame(
  id = c("a", "a", "b"),
  code = c("1+2", "12C", "L14"),
  start = c(0, 0.5, 0),
  stop = c(1, 1.5, 0.5)
)
bins <- events_to_bins(ev, width = 0.5)
bins
#>   id start stop  coding
#> 1  a   0.0  0.5     1+2
#> 2  a   0.5  1.0 1+2+12C
#> 3  a   1.0  1.5     12C
#> 4  b   0.0  0.5     L14
bins_to_events(bins)
#>   id code start stop
#> 1  a    1   0.0  1.0
#> 2  a    2   0.0  1.0
#> 3  a  12C   0.5  1.5
#> 4  b  L14   0.0  0.5

# 6 covers the midpoint of only one bin, and 12 covers none
ev <- data.frame(
  code = c("6", "12"), start = c(0.2, 0.4), stop = c(0.6, 0.45)
)
events_to_bins(ev, width = 0.25)
#>   start stop coding
#> 1  0.00 0.25   <NA>
#> 2  0.25 0.50      6
#> 3  0.50 0.75   <NA>

# By default, only events coded "0" give neutral bins, and the gap at 2
# is uncoded; with fill = "0", the gap is coded neutral too
ev <- data.frame(
  code = c("12", "0", "73"), start = c(0, 1, 3), stop = c(1, 2, 4)
)
events_to_bins(ev, width = 1)
#>   start stop coding
#> 1     0    1     12
#> 2     1    2      0
#> 3     2    3   <NA>
#> 4     3    4     73
events_to_bins(ev, width = 1, fill = "0")
#>   start stop coding
#> 1     0    1     12
#> 2     1    2      0
#> 3     2    3      0
#> 4     3    4     73

# In frames, the onset and offset frames are both coded
fr <- data.frame(code = c("1+2", "12"), start = c(10, 12), stop = c(12, 13))
bins <- events_to_bins(fr, time = "frames")
bins
#>   frame coding
#> 1    10    1+2
#> 2    11    1+2
#> 3    12 1+2+12
#> 4    13     12
bins_to_events(bins, time = "frames")
#>   code start stop
#> 1    1    10   12
#> 2    2    10   12
#> 3   12    12   13
```
