# Describe the intensity letters and prefixes of each FACS code

`describe_intensity()` counts, for each code in `scheme$intensity`, how
often it was scored with each intensity letter, from A (trace) to E
(maximum). `describe_asymmetry()` counts, for each code in
`scheme$asymmetry`, how often it was scored with each prefix letter,
such as L (left only) or R (right only). Both count among the codings or
bins that hold the code, so for a code also in `scheme$occurrence` they
split up its `present` count from
[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md).

## Usage

``` r
describe_intensity(x, scheme, by_id = FALSE)

describe_asymmetry(x, scheme, by_id = FALSE)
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
  [`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md).
  `describe_intensity()` describes the codes in `scheme$intensity` and
  `describe_asymmetry()` those in `scheme$asymmetry`. Each needs at
  least one code there, and a code listed twice is an error.

- by_id:

  `FALSE` (the default) pools all events, and the bins of all IDs.
  `TRUE` gives one set of rows per ID, and needs a data frame of bins
  with an `id` column.

## Value

A data frame with one row per code and letter, as described above. Its
columns are `id`, only with `by_id = TRUE`, as in
[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md);
`code` (integer), the code number; `intensity` (character), the
intensity letter or `NA`, from `describe_intensity()`, or `prefix`
(character), the prefix letter, with `"S"` for a code scored without
one, from `describe_asymmetry()`; `present` (integer), the number of
codings or bins where the code is present; `count` (integer), the number
of those with this letter; and `share`, `count / present`, which is `NA`
when `present` is 0.

## Details

`x` is read as in
[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md):
codings, one per event, or a data frame of bins. Each coding or bin
where a code is present counts once toward that code's rows. Those that
do not hold the code, because it is absent or the coding is `NA`
(uncoded), are left out, so `share` is a share of the codings or bins
that hold the code, not of all of them. For bins of one width, it is the
share of the time the code is present. For each code, the counts add up
to `present`, which equals `present` in
[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md)
when the code is also in `scheme$occurrence`.

Letters are counted bin by bin, not by event. Each bin counts toward one
letter, so in a run of bins coded `"12B"` and then `"12C"`, the B bins
count toward B and the C bins toward C.

`describe_intensity()` gives every code a row for each of A, B, C, D,
and E, in that order, even a letter with `count` 0. If the code was
scored without a letter anywhere in `x`, as in `"12"` rather than
`"12C"`, a last row with `intensity` `NA` counts those codings or bins.
They count toward `present`, so the shares are out of all the codings or
bins that hold the code, with or without a letter.

`describe_asymmetry()` gives a code a row only for the prefixes it was
scored with somewhere in `x`, in the order of
[facs_prefixes](https://jmgirard.github.io/facs/reference/facs_prefixes.md).
A code scored without a prefix counts as S (symmetrical), as
[`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md)
gives it, so `"12"` and `"S12"` both count as S.

The result has rows for each code in the scheme's element that is
present at least once in `x`, in the order of that element. With no code
present, it has its columns and no rows. With `by_id = TRUE`, every ID
gets the same rows for a code (A to E, and the other letters used with
it anywhere in `x`), with `count` 0 for a letter the ID never used. A
code that an ID never holds gets rows with `present` 0, `count` 0, and
`share` `NA`. So the counts summed over IDs equal the counts with
`by_id = FALSE`.

## See also

[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md)
for each code's base rate, and
[`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md)
and
[`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md)
for each event's letters.

## Examples

``` r
s <- scheme(list(occurrence = c(1, 12), intensity = c(1, 12),
  asymmetry = c(1, 12)))

# One coding per photo. The NA, the 73 (entire face not visible), and the
# 6 are left out. AU 12 is present in four photos: once at B, twice at C,
# and once without a letter. AU 1 is present once, without a letter.
x <- coding(c("12C", "L12B", "12", "1", NA, "73", "R12C", "6"))
describe_intensity(x, s)
#>    code intensity present count share
#> 1     1         A       1     0  0.00
#> 2     1         B       1     0  0.00
#> 3     1         C       1     0  0.00
#> 4     1         D       1     0  0.00
#> 5     1         E       1     0  0.00
#> 6     1      <NA>       1     1  1.00
#> 7    12         A       4     0  0.00
#> 8    12         B       4     1  0.25
#> 9    12         C       4     2  0.50
#> 10   12         D       4     0  0.00
#> 11   12         E       4     0  0.00
#> 12   12      <NA>       4     1  0.25

# "1", "12C", and "12" have no prefix, so they count as S (symmetrical)
describe_asymmetry(x, s)
#>   code prefix present count share
#> 1    1      S       1     1  1.00
#> 2   12      L       4     1  0.25
#> 3   12      R       4     1  0.25
#> 4   12      S       4     2  0.50

# Bins half a second wide: AU 12 is B in one bin and C in two
ev <- data.frame(
  code = c("12B", "12C", "1"),
  start = c(0, 0.5, 2),
  stop = c(0.5, 1.5, 3)
)
describe_intensity(events_to_bins(ev, width = 0.5), s)
#>    code intensity present count     share
#> 1     1         A       2     0 0.0000000
#> 2     1         B       2     0 0.0000000
#> 3     1         C       2     0 0.0000000
#> 4     1         D       2     0 0.0000000
#> 5     1         E       2     0 0.0000000
#> 6     1      <NA>       2     2 1.0000000
#> 7    12         A       3     0 0.0000000
#> 8    12         B       3     1 0.3333333
#> 9    12         C       3     2 0.6666667
#> 10   12         D       3     0 0.0000000
#> 11   12         E       3     0 0.0000000

# One set of rows per video. Video a never holds 1, and video b never
# holds 12, so those rows have present 0 and share NA.
ev$id <- c("a", "a", "b")
describe_intensity(events_to_bins(ev, width = 0.5), s, by_id = TRUE)
#>    id code intensity present count     share
#> 1   a    1         A       0     0        NA
#> 2   a    1         B       0     0        NA
#> 3   a    1         C       0     0        NA
#> 4   a    1         D       0     0        NA
#> 5   a    1         E       0     0        NA
#> 6   a    1      <NA>       0     0        NA
#> 7   a   12         A       3     0 0.0000000
#> 8   a   12         B       3     1 0.3333333
#> 9   a   12         C       3     2 0.6666667
#> 10  a   12         D       3     0 0.0000000
#> 11  a   12         E       3     0 0.0000000
#> 12  b    1         A       2     0 0.0000000
#> 13  b    1         B       2     0 0.0000000
#> 14  b    1         C       2     0 0.0000000
#> 15  b    1         D       2     0 0.0000000
#> 16  b    1         E       2     0 0.0000000
#> 17  b    1      <NA>       2     2 1.0000000
#> 18  b   12         A       0     0        NA
#> 19  b   12         B       0     0        NA
#> 20  b   12         C       0     0        NA
#> 21  b   12         D       0     0        NA
#> 22  b   12         E       0     0        NA
```
