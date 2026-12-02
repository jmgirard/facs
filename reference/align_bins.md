# Line up several coders' bins

`align_bins()` takes two or more coders' binned codings, such as the
output of
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
and matches their bins by ID and time, so that each row is one bin and
each coder has one coding column.

## Usage

``` r
align_bins(..., coder_names = NULL)
```

## Arguments

- ...:

  Two or more data frames of bins, one per coder, each with a `coding`
  column (character or an object created by
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md)) and
  optionally an atomic `id` column. Each also needs `start` and `stop`,
  finite numbers with no `NA` where `stop` is after `start`, or `frame`,
  whole numbers with no `NA`. The output of
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  has this form.

- coder_names:

  Optional names for the coders' columns, one per table and all
  different. Defaults to `C1`, `C2`, and so on, with zeros added to keep
  the numbers the same width (`C01` to `C10` for ten coders). They
  cannot be `id`, `start`, `stop`, or `frame`.

## Value

A data frame with one row per bin, ordered by ID (in the order the IDs
first appear, going through the tables in order) and then by time. Its
columns are `id` (only when the tables have one), then `start` and
`stop` or `frame`, then one column per coder, each an object of class
`facs_coding` like the output of
[`coding()`](https://jmgirard.github.io/facs/reference/coding.md), with
`NA` for a bin the coder does not have.

## Details

The result has every bin that any coder has. Where a coder has no bin,
as when the coders' events span different stretches, that coder's coding
is `NA` (uncoded), so
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
leaves that coder out of that bin.
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
calls `align_bins()` itself when it is given the coders' bins, so
`align_bins()` is needed only to see or use the lined-up table.

The tables must all have `start` and `stop`, or all have `frame`, and
either all have an `id` column or none has one. With `start` and `stop`,
every bin in every table must have the same width, with edges at
multiples of that width counted from 0, as
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
makes them with one `width`. Two bins match when they have the same ID
and the same edges, up to floating-point error. With `frame`, two bins
match when they have the same ID and frame number. A table that has the
same bin twice is an error.

## See also

[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
to measure agreement on the bins.

## Examples

``` r
# Coder 1 coded from 0 to 2 seconds, and coder 2 from 1 to 3
coder1 <- events_to_bins(
  data.frame(code = c("1+2", "12"), start = c(0, 1), stop = c(1, 2)),
  width = 0.5
)
coder2 <- events_to_bins(
  data.frame(code = c("12", "0"), start = c(1, 2), stop = c(2, 3)),
  width = 0.5
)
align_bins(coder1, coder2)
#>   start stop   C1   C2
#> 1   0.0  0.5  1+2 <NA>
#> 2   0.5  1.0  1+2 <NA>
#> 3   1.0  1.5   12   12
#> 4   1.5  2.0   12   12
#> 5   2.0  2.5 <NA>    0
#> 6   2.5  3.0 <NA>    0
```
