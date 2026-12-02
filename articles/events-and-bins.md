# Timed events and bins

If your coders marked when each code started and stopped, your data are
timed events. An event is one code, or one combination of codes, with a
start time and a stop time. Most of the package works on a list of
codings, one for each photo, clip, or other unit you coded, so to
analyze timed events you first cut the time line into bins. A bin is a
short stretch of time of equal width, such as one video frame or half a
second, and each bin gets one coding that lists the codes present during
it.

This article shows how
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
turns events into bins, how
[`bins_to_events()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
turns bins back into events, and how
[`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md)
lines up the bins of two coders. It expands on the “Timed events and
bins” section of the [Get
started](https://jmgirard.github.io/facs/articles/facs.md) article, and
it assumes you know coding strings, schemes, and
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
from there.

``` r

library(facs)
```

## From events to bins

[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
takes a data frame with one row per event and the columns `code`,
`start`, and `stop`. `code` holds a coding string, such as `"12C"` or
`"1+2+12C"`, and `start` and `stop` hold the event’s times. A fourth
column, `id`, is optional and is covered below under several videos.

Here one event holds AUs 1, 2, and 12 at intensity C from 0 to 2
seconds, and a second event holds AU 25 (lips part) from 1 to 2.5
seconds. The bins are half a second wide:

``` r

ev <- data.frame(
  code  = c("1+2+12C", "25"),
  start = c(0, 1),
  stop  = c(2, 2.5)
)
events_to_bins(ev, width = 0.5)
#>   start stop     coding
#> 1   0.0  0.5    1+2+12C
#> 2   0.5  1.0    1+2+12C
#> 3   1.0  1.5 1+2+12C+25
#> 4   1.5  2.0 1+2+12C+25
#> 5   2.0  2.5         25
```

Each row is one bin, with its start and stop times and its coding. A row
whose `code` holds a combination, such as `"1+2+12C"`, is split into one
event per code, each with the row’s times. So 1, 2, and 12C each fill
the four bins from 0 to 2 seconds. From 1 to 2 seconds the two events
overlap, and those bins hold the codes of both.

The `coding` column is an object made by
[`coding()`](https://jmgirard.github.io/facs/reference/coding.md), so it
can go straight into
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
[`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md),
and
[`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md).

## Continuous times

By default (`time = "continuous"`), `start` and `stop` are numbers in
any unit, usually seconds. An event covers the stretch from `start` up
to `stop`, but not `stop` itself. So an event from 1 to 2 and an event
from 2 to 3 meet at 2 without overlapping.

You set the bin width with `width`, in the same unit as the times. Bin
edges fall at multiples of `width` counted from 0, whatever the times of
the events. With `width = 0.5`, the bins are 0 to 0.5, 0.5 to 1, 1 to
1.5, and so on.

Events rarely start and stop on bin edges. A bin holds an event’s code
when the event covers the bin’s midpoint. So an event that covers part
of a bin counts for that bin only if it covers the bin’s middle, and an
event too short to cover any midpoint appears in no bin:

``` r

ev <- data.frame(
  code  = c("6", "12"),
  start = c(1.3, 1.6),
  stop  = c(2.7, 1.7)
)
events_to_bins(ev, width = 0.5)
#>   start stop coding
#> 1   1.0  1.5   <NA>
#> 2   1.5  2.0      6
#> 3   2.0  2.5      6
#> 4   2.5  3.0   <NA>
```

AU 6 runs from 1.3 to 2.7 seconds. It covers the midpoints of the two
middle bins (1.75 and 2.25) but not those of the first and last bins
(1.25 and 2.75), so those two bins are `NA`, R’s value for a missing
entry. AU 12 lasts a tenth of a second, from 1.6 to 1.7, and covers no
midpoint, so it is in no bin.

The output also shows which stretch of time gets bins. The bins run from
the bin that holds the earliest `start` (1.3, in the bin from 1 to 1.5)
to the last bin that starts before the latest `stop` (2.7, in the bin
from 2.5 to 3). There are no rows for 0 to 1 at all, since the earliest
start, 1.3, falls in the bin from 1 to 1.5. A `stop` that falls on a bin
edge does not add the bin that begins there, and a time within
floating-point rounding error of a bin edge counts as on the edge. This
is why the first example has no bin from 2.5 to 3, even though AU 25
stops at 2.5.

For video at 30 frames per second with times in seconds, use
`width = 1/30`, so that each bin is one frame. Here an event from 0.5 to
0.6 seconds fills three frames:

``` r

events_to_bins(
  data.frame(code = "12", start = 0.5, stop = 0.6),
  width = 1/30
)
#>       start      stop coding
#> 1 0.5000000 0.5333333     12
#> 2 0.5333333 0.5666667     12
#> 3 0.5666667 0.6000000     12
```

## Frames

If your times are frame numbers rather than seconds, use
`time = "frames"` and leave out `width`. Each bin is then one frame. An
event’s `start` and `stop` are its onset and offset frames: the first
and last frames that show the action. Both are coded, so every frame
from `start` to `stop` holds the event’s code, and `stop` may equal
`start` for an action seen in one frame.

``` r

fr <- data.frame(
  code  = c("6+12", "12C", "25"),
  start = c(1, 4, 5),
  stop  = c(3, 5, 5)
)
events_to_bins(fr, time = "frames")
#>   frame coding
#> 1     1   6+12
#> 2     2   6+12
#> 3     3   6+12
#> 4     4    12C
#> 5     5 12C+25
```

The bins run from the earliest onset frame to the latest offset frame,
here frames 1 to 5. AU 25 has its onset and offset in frame 5, so it is
coded in that frame only. Because the offset frame is coded, frames and
continuous times treat events that meet in different ways, as the next
section shows.

## Overlapping events

Two events with the same code number cannot overlap in time, since a
coding cannot hold one code number twice. The check compares the events’
times, so an overlap too short to cover any bin’s midpoint is still an
error. Letters are ignored here, so `"12B"` and `"12C"` share the number
12, as do `"12"` and `"L12"` (12 on the left side only). If two such
events overlap,
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
stops with an error that names the two rows.

With continuous times, events that only touch do not overlap. AU 12 at
intensity B from 0 to 1 seconds and at C from 1 to 2 seconds is fine.
With frames, an event whose onset is another’s offset frame does overlap
it, because that frame is coded in both:

``` r

fr <- data.frame(code = c("12B", "12C"), start = c(1, 3), stop = c(3, 5))
events_to_bins(fr, time = "frames")
#> Error in `events_to_bins()`:
#> ! Rows 1 and 2 overlap in time and share code number 12.
```

To put the two events back to back, start the second one on the frame
after the first one’s offset:

``` r

fr <- data.frame(code = c("12B", "12C"), start = c(1, 4), stop = c(3, 5))
events_to_bins(fr, time = "frames")
#>   frame coding
#> 1     1    12B
#> 2     2    12B
#> 3     3    12B
#> 4     4    12C
#> 5     5    12C
```

The other error you may see is a bin that holds two codes that cannot
occur together, such as 5 (upper lid raiser) and 43 (eyes closed). These
are the pairs listed in `facs_exclusives`. The error lists each bin that
holds such a pair:

``` r

ev <- data.frame(code = c("5", "43"), start = c(0, 1), stop = c(2, 3))
events_to_bins(ev, width = 1)
#> Error in `events_to_bins()`:
#> ! Some bins hold codes that cannot occur together (see
#>   `facs_exclusives`):
#> [1, 2): 5+43
```

The bin is written `[1, 2)`, which means from 1 up to but not including
2.

An event coded `"0"` (neutral) that overlaps an event with an action
unit (AU) or action descriptor (AD) gives a warning, not an error like
the two cases above. FACS does not allow neutral to be scored with any
AU or AD (Ekman, Friesen, & Hager, 2002, p. 350), so the two events
contradict each other. The bins they share drop the 0, as any bin with
another code does. The warning names up to five rows coded 0 and the
rows each one overlaps. Overlap follows the same rules as for two events
with the same code number, so even an overlap too short to cover any
bin’s midpoint gives the warning. Supplementary codes (those with type
“SC” in `facs_codes`), such as 50 (speech) and 70 to 74 (not visible or
unscorable), can overlap a neutral event without a warning. The usual
cause is a neutral event whose stop runs past the start of the next
action:

``` r

ev <- data.frame(code = c("0", "12"), start = c(0, 0.6), stop = c(1, 2))
events_to_bins(ev, width = 0.5)
#> Warning in events_to_bins(ev, width = 0.5): Some events coded 0 (neutral) overlap an AU or AD, and the bins they share drop
#> the 0:
#> • Row 1 overlaps row 2.
#>   start stop coding
#> 1   0.0  0.5      0
#> 2   0.5  1.0     12
#> 3   1.0  1.5     12
#> 4   1.5  2.0     12
```

The two events overlap from 0.6 to 1 second, which covers the midpoint
of the bin from 0.5 to 1, so that bin holds 12 and not 0. To fix it,
stop the neutral event at 0.6, where AU 12 starts. With
`time = "frames"`, stop it on the frame before the action’s onset frame.

## Bins with no action scored

A bin can hold no action for three reasons, and each one is coded in its
own way:

- Neutral: the face was coded and showed no action. FACS scores this as
  code 0 (Ekman, Friesen, & Hager, 2002, p. 350). You code it as an
  event with `code = "0"`.
- Not visible or unscorable: the face was coded but could not be scored.
  FACS scores this as code 70 (brows and forehead not visible), 71 (eyes
  not visible), 72 (lower face not visible), 73 (entire face not
  visible), or 74 (unscorable, as when the person moves fast enough to
  blur the image) (Ekman, Friesen, & Hager, 2002, p. 322). You code
  these as events like any other code.
- Uncoded: nobody coded that stretch, such as a gap between the parts of
  a video a coder worked on. FACS has no code for this. The bin’s coding
  is `NA`.

By default, every bin whose midpoint no event covers is `NA`. That
includes a bin that an event covers only in part, such as the first and
last bins of AU 6 in the section on continuous times. So a stretch you
coded as neutral needs an event coded `"0"`, or it will read as uncoded.
Here AU 12 is coded from 0 to 1 seconds, neutral from 1 to 2, nothing
from 2 to 3, the lower face not visible from 3 to 4, and the entire face
not visible from 4 to 5:

``` r

ev <- data.frame(
  code  = c("12", "0", "72", "73"),
  start = c(0, 1, 3, 4),
  stop  = c(1, 2, 4, 5)
)
bins <- events_to_bins(ev, width = 1)
bins
#>   start stop coding
#> 1     0    1     12
#> 2     1    2      0
#> 3     2    3   <NA>
#> 4     3    4     72
#> 5     4    5     73
```

These bins look alike in that none of them holds an action, but they
mean different things in an analysis.
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
gives 0 for a code the bin does not hold, `NA` for every code in an
uncoded bin, and `NA` for the codes that a visibility code hides
([`?occurrence`](https://jmgirard.github.io/facs/reference/occurrence.md)
lists them). With a scheme that covers AUs 1, 2, 6, and 12 for
occurrence:

``` r

my_scheme <- scheme(
  list(
    occurrence = c(1, 2, 6, 12),
    intensity  = numeric(),
    asymmetry  = numeric()
  )
)
occurrence(bins$coding, my_scheme)
#>   O01 O02 O06 O12
#> 1   0   0   0   1
#> 2   0   0   0   0
#> 3  NA  NA  NA  NA
#> 4   0   0   0  NA
#> 5  NA  NA  NA  NA
```

In the neutral bin, every code is 0: the coder saw the face and saw no
action. In the bin coded 72, codes 1, 2, and 6 are 0, but 12 is `NA`,
because the lower face could not be seen. In the bin coded 73 and in the
uncoded bin, every code is `NA`. Had the neutral stretch been left
uncoded, its zeros would be lost. Had the hidden or uncoded stretches
been coded 0, they would count as times with no action, when nobody
could tell.

Some data leave neutral stretches out. For example, each row may be one
AU’s onset and offset in a video that was coded from start to finish, so
any time without an event was neutral. For data like these, use
`fill = "0"`, which codes every bin without an event as neutral:

``` r

au <- data.frame(code = c("12", "6"), start = c(0, 2), stop = c(1, 3))
events_to_bins(au, width = 1, fill = "0")
#>   start stop coding
#> 1     0    1     12
#> 2     1    2      0
#> 3     2    3      6
```

`fill` goes into every bin whose midpoint no event covers, including a
bin that an event covers only in part. It reaches only the bins in the
span described under continuous times, from the bin that holds the
earliest start to the last bin that starts before the latest stop, so a
neutral stretch before the first event or after the last one gets no
bins. To cover a whole video, code those two stretches as events coded
`"0"`: one from the start of the video to the start of the first action,
and one from the stop of the last action to the end of the video.
`fill = "0"` then codes the gaps between the actions. Here the video
runs from 0 to 5 seconds:

``` r

au <- data.frame(
  code  = c("0", "6", "12", "0"),
  start = c(0, 1, 3, 4),
  stop  = c(1, 2, 4, 5)
)
events_to_bins(au, width = 1, fill = "0")
#>   start stop coding
#> 1     0    1      0
#> 2     1    2      6
#> 3     2    3      0
#> 4     3    4     12
#> 5     4    5      0
```

The bins from 0 to 1 and from 4 to 5 seconds get code 0 from the two
neutral events, and the bin from 2 to 3 gets it from `fill`. Don’t code
one event `"0"` for the whole video instead. The bins would come out the
same, but the events would say the face was neutral during the actions,
which FACS rules out, and
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
would give a warning, as described under overlapping events.

## Several videos

If your data hold more than one video, add an `id` column that says
which video each event comes from. Each ID is binned on its own, so its
bins run from its own earliest start to its own latest stop. The bins
are ordered by ID, in the order the IDs first appear, and then by time:

``` r

ev <- data.frame(
  id    = c("a", "a", "b"),
  code  = c("12", "6", "6+12"),
  start = c(0, 0.5, 2),
  stop  = c(1, 1, 3)
)
events_to_bins(ev, width = 0.5)
#>   id start stop coding
#> 1  a   0.0  0.5     12
#> 2  a   0.5  1.0   6+12
#> 3  b   2.0  2.5   6+12
#> 4  b   2.5  3.0   6+12
```

Video a has bins from 0 to 1 seconds and video b from 2 to 3. The rule
against overlapping events applies within each ID, so two videos can
hold the same code at the same time.

## From bins back to events

[`bins_to_events()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
turns bins back into events. It takes a data frame of bins in the form
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
returns: a `coding` column, plus `start` and `stop` columns, or a
`frame` column when you pass `time = "frames"`.

Each event is one code over a run of consecutive bins that hold that
exact code, letters included. A run ends at a bin without the code, at a
gap between bins, or where the code’s prefix or intensity letter
changes. So `"12B"` followed by `"12C"` gives two events. Bins coded
`"0"` or `NA` give no events.

With continuous times, if every `start` and `stop` in your events falls
on a bin edge, `bins_to_events(events_to_bins(x, width = w))` gives back
your events, apart from tiny rounding differences in the times and the
five differences listed below. With frames, passing `time = "frames"` to
both functions, this holds for any events. The five differences are:

- A combination row comes back as one row per code.
- Two events with the exact same code that touch (in frames, that sit
  back to back) come back as one event.
- Events coded `"0"` are dropped.
- Codes come back as
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
  writes them, so `"12c"` becomes `"12C"`.
- Rows are ordered by ID, then `start`, then code number.

This example shows them:

``` r

ev <- data.frame(
  code  = c("1+2", "12b", "12C", "6", "6", "0"),
  start = c(0, 0, 1, 0, 1, 2),
  stop  = c(1, 1, 2, 1, 2, 3)
)
bins_to_events(events_to_bins(ev, width = 0.5))
#>   code start stop
#> 1    1     0    1
#> 2    2     0    1
#> 3    6     0    2
#> 4  12B     0    1
#> 5  12C     1    2
```

The `"1+2"` row came back as two rows, and the two AU 6 events that
touch at 1 second came back as one event from 0 to 2. `"12b"` came back
as `"12B"`, and it stays apart from `"12C"` because their intensity
letters differ. The neutral event is gone. The rows are sorted by
`start` and then by code number, so 6 comes before 12B.

## Describing codes

Bins can go straight into
[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md),
which gives each code’s base rate, its number of events, and how long
they last, and into
[`cooccur_codes()`](https://jmgirard.github.io/facs/reference/cooccur_codes.md),
[`describe_intensity()`](https://jmgirard.github.io/facs/reference/describe_intensity.md),
and
[`describe_asymmetry()`](https://jmgirard.github.io/facs/reference/describe_intensity.md).
The [Describing
codes](https://jmgirard.github.io/facs/articles/describing-codes.md)
article covers these functions, for codings and for bins.

## Lining up two coders

To compare two coders, you need their bins side by side. If their events
span different stretches of time, their tables of bins may not have the
same rows.
[`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md)
matches the bins by ID and time and gives one row per bin, with one
coding column per coder. Where a coder has no bin, their coding is `NA`
(uncoded). Here the first coder coded from 0 to 2 seconds and the second
from 1 to 3:

``` r

coder1 <- events_to_bins(
  data.frame(code = c("1+2", "12"), start = c(0, 1), stop = c(1, 2)),
  width = 0.5
)
coder2 <- events_to_bins(
  data.frame(code = c("6+12", "0"), start = c(1, 2), stop = c(2, 3)),
  width = 0.5
)
align_bins(coder1, coder2, coder_names = c("A", "B"))
#>   start stop    A    B
#> 1   0.0  0.5  1+2 <NA>
#> 2   0.5  1.0  1+2 <NA>
#> 3   1.0  1.5   12 6+12
#> 4   1.5  2.0   12 6+12
#> 5   2.0  2.5 <NA>    0
#> 6   2.5  3.0 <NA>    0
```

`coder_names` names the coders’ columns. Without it, they are `C1` and
`C2`. The coders’ tables must use the same bin width, as they do when
you make each one with
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
and the same `width`. Tables with different widths are an error.

To measure agreement, you do not need to line up the bins first.
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
calls
[`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md)
itself when you give it each coder’s bins:

``` r

ad <- agree_description(coder1, coder2, scheme = my_scheme)
ad
#> [1] 0.6666667
```

Here `my_scheme` is the scheme from the section on bins with no action
scored.
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
measures specific agreement on which codes were present, and each bin
counts as one of the events it compares:

``` r

ad$per_event
#>  [0, 0.5)  [0.5, 1)  [1, 1.5)  [1.5, 2)  [2, 2.5)  [2.5, 3) 
#>       NaN       NaN 0.6666667 0.6666667       NaN       NaN
```

In a bin that only one coder has, the other coder is left out, as with
an `NA` coding. With two coders, that leaves nothing to compare, so
those bins are `NaN`, and only the two bins from 1 to 2 seconds, which
both coders have, count toward agreement. In each of them, the first
coder marked 12 and the second marked 6 and 12. They share one code out
of 1 + 2 = 3 marks, so agreement is 2 × 1 / 3 = 0.67. See
[`?agree_description`](https://jmgirard.github.io/facs/reference/agree_description.md)
for what else the result holds, and
[`summary()`](https://rdrr.io/r/base/summary.html) to print it all.

## References

Ekman, P., Friesen, W. V., & Hager, J. C. (2002). *Facial action coding
system: The manual*. Research Nexus.
