# Describe how often each FACS code occurs

Counts, for each code in `scheme$occurrence`, the codings or bins where
it could be scored, those that hold it, and its base rate: the share of
those where it could be scored that hold it. For bins, it also counts
the code's events, the runs of bins that hold it, and how long they
last.

## Usage

``` r
describe_codes(x, scheme, by_id = FALSE)
```

## Arguments

- x:

  An object created by
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md),
  with one coding per event, such as photos or clips. Or one data frame
  of bins in the form
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  returns: a `coding` column of coding strings or an object created by
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md); an
  optional `id` column; and either `start` and `stop` (finite numbers,
  with `stop` after `start`) or `frame` (whole numbers). A data frame
  with a `frame` column is read as frames, as in
  [`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md).
  Timed events, with one row per event, go through
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  first, where `fill` sets whether time without an event is uncoded
  (`NA`) or neutral (`"0"`).

- scheme:

  An object created by
  [`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md),
  with at least one code in `scheme$occurrence`. Only those codes are
  described.

- by_id:

  `FALSE` (the default) pools all events, and the bins of all IDs.
  `TRUE` gives one set of rows per ID, and needs a data frame of bins
  with an `id` column.

## Value

A data frame with one row per code, as described above. Its columns are
`id`, only with `by_id = TRUE`, of the same type as `x$id` and with the
IDs in the order they first appear in `x`; `code` (integer), the code
number; `n` (integer), the number of events or bins where the code is
not `NA`; `present` (integer), the number where it is present; `rate`,
the base rate `present / n`, which is `NA` when `n` is 0; `events`
(integer), the number of events of the code; and `duration_total`,
`duration_mean`, `duration_sd`, `duration_min`, `duration_median`, and
`duration_max`, the sum, mean, standard deviation, minimum, median, and
maximum of those events' durations. For bins, a code with no events has
`duration_total` 0 and the other durations `NA`, and `duration_sd` is
`NA` with one event. For codings, all six durations are `NA`.

## Details

Each event's occurrence of a code is read as in
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md):
1 when the code is present, 0 when it is absent, and `NA` when the
coding is `NA` (uncoded) or a visibility code hides the code, as 73
(entire face not visible) hides the codes of the brows, eyes, and lower
face that the coding does not also hold. An event where a code is `NA`
is left out of all of that code's counts, so `n` is the number of events
where the code could be scored.

With codings, each coding is one event, such as one photo or clip. So
`events` equals `present`, and the duration columns are `NA`.

With bins, each bin is one unit for `n`, `present`, and `rate`, so
`rate` is the share of the scored bins that hold the code. For bins of
one width, as
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
makes them, this is the share of the scored time. `events` counts runs
of bins instead. An event is a run of consecutive bins that hold the
code number, ignoring prefix and intensity letters, so `"12B"` followed
by `"12C"` is one event, unlike in
[`bins_to_events()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
which splits a run where a letter changes. A run ends at a bin without
the code, at a bin where the code is `NA`, or at a gap between bins (a
bin whose `start` is not the previous bin's `stop`, or a skipped frame
number). Runs never join across IDs, even when `by_id = FALSE` pools
them. The bins are sorted by ID and time first, so the order of the rows
does not matter, and bins that overlap within an ID are an error.

An event's duration is its length in the unit of the bins: from the
`start` of its first bin to the `stop` of its last, or its number of
frames, counting both the onset and offset frames as
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
does with `time = "frames"`. An event cut off at the start or end of a
coded stretch, or of the video, is counted at the length it has in the
bins, since there is no way to know how long it lasted. To get events
per unit of time, divide `events` by the scored time:
`events / (n * width)` for bins `width` wide, or `events / n` for events
per frame.

The result has a row for each code in `scheme$occurrence` that is
present at least once in `x`, in that order. A code that is never
present gets no row, as in
[`agree_intensity()`](https://jmgirard.github.io/facs/reference/agree_intensity.md)
and
[`agree_timing()`](https://jmgirard.github.io/facs/reference/agree_timing.md),
and with no code present the result has its columns and no rows. With
`by_id = TRUE`, every ID gets a row for every code present anywhere in
`x`, even a code it never holds. So the rates can be averaged across
IDs, and the counts summed over IDs equal the counts with
`by_id = FALSE`.

## See also

[`cooccur_codes()`](https://jmgirard.github.io/facs/reference/cooccur_codes.md)
for how often codes occur together,
[`describe_intensity()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
and
[`describe_asymmetry()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
for how often each code has each intensity letter and prefix, and
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
for each event's codes.

## Examples

``` r
s <- scheme(list(occurrence = c(1, 6, 12, 25), intensity = 12,
  asymmetry = 12))

# One coding per photo. The NA and the 73 (entire face not visible) are
# left out of n, and 25 is never present, so it has no row.
x <- coding(c("6+12C", "12", NA, "73", "1", "0"))
describe_codes(x, s)
#>   code n present rate events duration_total duration_mean duration_sd
#> 1    1 4       1 0.25      1             NA            NA          NA
#> 2    6 4       1 0.25      1             NA            NA          NA
#> 3   12 4       2 0.50      2             NA            NA          NA
#>   duration_min duration_median duration_max
#> 1           NA              NA           NA
#> 2           NA              NA           NA
#> 3           NA              NA           NA

# Bins half a second wide. AU 12 has three events: 0 to 1.5 seconds (B and
# then C), 2 to 3, and 4 to 4.5. No event covers 1.5 to 2 or 3 to 4, so
# those bins are NA (uncoded) and left out of n.
ev <- data.frame(
  code = c("12B", "12C", "12", "6", "12", "0"),
  start = c(0, 0.5, 2, 2.5, 4, 4.5),
  stop = c(0.5, 1.5, 3, 3, 4.5, 5)
)
bins <- events_to_bins(ev, width = 0.5)
describe_codes(bins, s)
#>   code n present      rate events duration_total duration_mean duration_sd
#> 1    6 7       1 0.1428571      1            0.5           0.5          NA
#> 2   12 7       6 0.8571429      3            3.0           1.0         0.5
#>   duration_min duration_median duration_max
#> 1          0.5             0.5          0.5
#> 2          0.5             1.0          1.5

# One set of rows per video
ev$id <- c("a", "a", "a", "a", "b", "b")
bins <- events_to_bins(ev, width = 0.5)
describe_codes(bins, s, by_id = TRUE)
#>   id code n present rate events duration_total duration_mean duration_sd
#> 1  a    6 5       1  0.2      1            0.5          0.50          NA
#> 2  a   12 5       5  1.0      2            2.5          1.25   0.3535534
#> 3  b    6 2       0  0.0      0            0.0            NA          NA
#> 4  b   12 2       1  0.5      1            0.5          0.50          NA
#>   duration_min duration_median duration_max
#> 1          0.5            0.50          0.5
#> 2          1.0            1.25          1.5
#> 3           NA              NA           NA
#> 4          0.5            0.50          0.5
```
