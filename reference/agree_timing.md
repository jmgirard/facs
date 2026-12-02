# Measure agreement between coders on when FACS events start and stop

Compares two or more coders' timed events and reports, for each pair of
coders and each code, how often their events start (onset), stop
(offset), or both start and stop within a tolerance of each other.

## Usage

``` r
agree_timing(
  ...,
  scheme,
  tolerance,
  time = c("continuous", "frames"),
  coder_names = NULL
)
```

## Arguments

- ...:

  Two or more data frames of events, one per coder, each with the
  columns `code`, `start`, and `stop`, and optionally `id`, as
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  takes them. Either all have an `id` column or none has one, and `id`
  must have no `NA`.

- scheme:

  An object created by
  [`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md).
  Only the codes in `scheme$occurrence` are compared.

- tolerance:

  One or more tolerances, each a finite number of 0 or more, in the same
  unit as `start` and `stop`. There is no default, since that unit may
  be seconds or frames. With times in seconds,
  `tolerance = c(1/10, 1/2)` gives the Guide's windows for onsets and
  offsets; with `time = "frames"` in video at 30 frames per second,
  `tolerance = c(3, 15)` gives the same windows.

- time:

  Either `"continuous"` (the default), for times that are numbers in any
  unit, or `"frames"`, for times that are whole frame numbers.

- coder_names:

  Optional names for the coders, one per data frame and all different.
  Defaults to `C1`, `C2`, and so on, with zeros added to keep the
  numbers the same width.

## Value

A data frame with one row per pair of coders, code, and tolerance, for
each code in `scheme$occurrence` that at least one of the two coders
scored. Rows are in the order of the pairs (the first coder with each
later coder, then the second, and so on), then of `scheme$occurrence`,
then of `tolerance`. Its columns are `coder1` and `coder2`, the pair's
names; `code` (integer), the code number; `tolerance`; `events`
(integer), the number of events the two coders scored, counting a pair
once; `paired` (integer), the number of pairs; and `onset`, `offset`,
and `both`, the shares of `events` whose pairs agree on onset, on
offset, and on both. To pool codes, weight each share by `events`.

## Details

Each row of a coder's events is one event of each code it holds, so a
row coded `"1+12"` is an event of 1 and an event of 12 with the same
times. Only codes in `scheme$occurrence` are compared. For each pair of
coders, events are first paired one to one: two events can be paired
when they have the same ID (when there is an `id` column) and code
number, ignoring prefix and intensity letters, and overlap in time.
Among the events that can be paired, those that overlap the longest are
paired first, and among equal overlaps, those whose starts are closest.
An event left unpaired counts as one the other coder missed, even when
it overlaps an event of the other coder that was paired with a longer
overlap, as when one coder scored an action as one event and the other
split it in two.

The onset of a pair agrees within a tolerance when the two events'
starts differ by no more than it, and the offset likewise for their
stops. The share is out of all the events the two coders scored,
counting a pair once and each unpaired event once, so an event that only
one coder scored counts against agreement. This is how the FACS
Investigator's Guide reported agreement on locating events, within 1/10
and 1/2 second for onsets and offsets and within 1 and 2 seconds for
both (Ekman, Friesen, & Hager, 2002, pp. 23–24).

Times are read as in
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md):

- With `time = "continuous"` (the default), times are numbers in any
  unit, usually seconds, and an event covers `[start, stop)`. Events
  that only touch, where one's `stop` is the other's `start`, do not
  overlap.

- With `time = "frames"`, times are whole frame numbers, and `start` and
  `stop` are the onset and offset frames, both coded. Events that share
  a frame overlap.

Within one coder, two events with the same code number in the same ID
must not overlap, as in
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md).

## References

Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial action coding
system: Investigator's guide. Research Nexus.

## See also

[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
for agreement on which codes occurred.

## Examples

``` r
s <- scheme(list(occurrence = c(6, 12), intensity = 12, asymmetry = 12))
coder1 <- data.frame(
  code = c("6+12", "12", "12"),
  start = c(0, 4, 9),
  stop = c(2, 6, 10)
)
coder2 <- data.frame(
  code = c("6+12", "12"),
  start = c(0.1, 4.4),
  stop = c(2.3, 5.9)
)
agree_timing(coder1, coder2, scheme = s, tolerance = c(0.1, 0.5))
#>   coder1 coder2 code tolerance events paired     onset    offset      both
#> 1     C1     C2    6       0.1      1      1 1.0000000 0.0000000 0.0000000
#> 2     C1     C2    6       0.5      1      1 1.0000000 1.0000000 1.0000000
#> 3     C1     C2   12       0.1      3      2 0.3333333 0.3333333 0.0000000
#> 4     C1     C2   12       0.5      3      2 0.6666667 0.6666667 0.6666667

# Pool the codes, weighting each by its number of events
out <- agree_timing(coder1, coder2, scheme = s, tolerance = 0.5)
sum(out$both * out$events) / sum(out$events)
#> [1] 0.75
```
