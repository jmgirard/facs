# Count how often FACS codes occur together

Counts, for each pair of codes in `scheme$occurrence`, the codings or
bins that hold both codes, and the share of those with the first code
that also hold the second.

## Usage

``` r
cooccur_codes(x, scheme, by_id = FALSE)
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

A data frame with one row per ordered pair of different codes, as
described above. Its columns are `id`, only with `by_id = TRUE`, as in
[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md);
`code1` and `code2` (integer), the code numbers; `n` (integer), the
number of events or bins where neither code is `NA`; `both` (integer),
the number where both are present; `rate`, `both / n`, which is `NA`
when `n` is 0; and `conditional`, the share of the events where `code1`
is present and `code2` is not `NA` that also hold `code2`, which is `NA`
when there are no such events.

## Details

`x` is read as in
[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md):
codings, one per event, or a data frame of bins, where each bin counts
once, as in `n` and `present` there. Each event's occurrence of a code
is read as in
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
and an event where either code of a pair is `NA`, because the coding is
`NA` or a visibility code hides the code, is left out of that pair's
counts. For bins of one width, `rate` is the share of the scored time
when both codes are present.

The result has one row per ordered pair of different codes, so each pair
appears twice, as 1 then 12 and as 12 then 1. `n` and `both` are the
same for both orders, but `conditional` can differ. For 1 then 12, it is
the share of the events with 1 present that also hold 12. For 12 then 1,
it is the share of the events with 12 present that also hold 1. In each
case, only events where the second code could be scored count.

Only codes in `scheme$occurrence` that are present at least once in `x`
form pairs. Rows are ordered by `code1` and then `code2`, each in the
order of `scheme$occurrence`. With `by_id = TRUE`, every ID gets a row
for every pair, even a pair whose codes it never holds, as in
[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md).

To see a result with `by_id = FALSE` as a matrix with one row per
`code1` and one column per `code2`, use
`xtabs(conditional ~ code1 + code2, data = out)` or
`tidyr::pivot_wider(out, id_cols = code1, names_from = code2, values_from = conditional)`.
The diagonal is then empty (0 from
[`xtabs()`](https://rdrr.io/r/stats/xtabs.html)), since each code's own
base rate is in
[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md).

## See also

[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md)
for each code's base rate, events, and durations.

## Examples

``` r
s <- scheme(list(occurrence = c(1, 6, 12, 25), intensity = 12,
  asymmetry = 12))

# 6 always comes with 12, but 12 comes with 6 in three of the four
# codings that hold it
x <- coding(c("6+12", "12", "6+12", "1", NA, "73", "70+6+12"))
out <- cooccur_codes(x, s)
out
#>   code1 code2 n both rate conditional
#> 1     1     6 4    0  0.0        0.00
#> 2     1    12 4    0  0.0        0.00
#> 3     6     1 4    0  0.0        0.00
#> 4     6    12 5    3  0.6        1.00
#> 5    12     1 4    0  0.0        0.00
#> 6    12     6 5    3  0.6        0.75

# The same as a matrix, with code1 in rows and code2 in columns
xtabs(conditional ~ code1 + code2, data = out)
#>      code2
#> code1    1    6   12
#>    1  0.00 0.00 0.00
#>    6  0.00 0.00 1.00
#>    12 0.00 0.75 0.00

# Bins half a second wide from timed events
ev <- data.frame(
  code = c("6+12", "12", "1"),
  start = c(0, 1, 2),
  stop = c(1, 2, 3)
)
cooccur_codes(events_to_bins(ev, width = 0.5), s)
#>   code1 code2 n both      rate conditional
#> 1     1     6 6    0 0.0000000         0.0
#> 2     1    12 6    0 0.0000000         0.0
#> 3     6     1 6    0 0.0000000         0.0
#> 4     6    12 6    2 0.3333333         1.0
#> 5    12     1 6    0 0.0000000         0.0
#> 6    12     6 6    2 0.3333333         0.5
```
