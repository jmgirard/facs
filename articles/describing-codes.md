# Describing codes

A FACS study usually reports how often each code occurred, and often how
long its events lasted and which codes occurred together. This article
shows how
[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md)
gives each code’s base rate, number of events, and event durations, how
[`cooccur_codes()`](https://jmgirard.github.io/facs/reference/cooccur_codes.md)
counts how often codes occur together, and how
[`describe_intensity()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
and
[`describe_asymmetry()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
count each code’s intensity letters and prefix letters. All four take
codings, with one coding per photo or clip, or bins made from timed
events. It expands on the “Describing codes” section of the [Get
started](https://jmgirard.github.io/facs/articles/facs.md) article, and
it assumes you know coding strings, schemes, and
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
from there. The [Timed events and
bins](https://jmgirard.github.io/facs/articles/events-and-bins.md)
article shows how bins are made.

``` r

library(facs)
```

## Codings

All the examples use one scheme. It covers AUs 1, 2, 6, and 12 for
occurrence, and AU 12 also for intensity and asymmetry:

``` r

my_scheme <- scheme(
  list(
    occurrence = c(1, 2, 6, 12),
    intensity  = 12,
    asymmetry  = 12
  )
)
```

[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md)
and
[`cooccur_codes()`](https://jmgirard.github.io/facs/reference/cooccur_codes.md)
use only `scheme$occurrence`.
[`describe_intensity()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
uses `scheme$intensity`, and
[`describe_asymmetry()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
uses `scheme$asymmetry`.

Here eight photos were coded. The sixth was coded as neutral (0), the
seventh was not coded (`NA`), and in the eighth the lower face was not
visible (72):

``` r

x <- coding(c("6+12C", "12B", "1+2", "1+2+12", "6+12", "0", NA, "72"))
describe_codes(x, my_scheme)
#>   code n present      rate events duration_total duration_mean duration_sd
#> 1    1 7       2 0.2857143      2             NA            NA          NA
#> 2    2 7       2 0.2857143      2             NA            NA          NA
#> 3    6 7       2 0.2857143      2             NA            NA          NA
#> 4   12 6       4 0.6666667      4             NA            NA          NA
#>   duration_min duration_median duration_max
#> 1           NA              NA           NA
#> 2           NA              NA           NA
#> 3           NA              NA           NA
#> 4           NA              NA           NA
```

[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md)
gives one row for each code in `scheme$occurrence` that is present at
least once, so a code that is never present gets no row. `n` is the
number of codings where the code could be scored, `present` is the
number that hold it, and `rate` is `present / n`, the code’s base rate.
A code is read as in
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
so a coding where the code is `NA` is left out of `n`. The `NA` coding
is left out for every code, and 72 hides AU 12, so 12 has `n` 6 where
the other codes have 7. The neutral photo counts toward `n` for every
code, since the coder saw the face and saw no action. AU 12 is present
in four of its six photos, so its base rate is 0.67.

With codings, each coding is one event, so `events` equals `present`,
and the duration columns are `NA`. These columns matter for bins, as the
next section shows.

[`cooccur_codes()`](https://jmgirard.github.io/facs/reference/cooccur_codes.md)
counts how often codes occur together. It gives one row per ordered pair
of the codes that are present:

``` r

cooccur_codes(x, my_scheme)
#>    code1 code2 n both      rate conditional
#> 1      1     2 7    2 0.2857143        1.00
#> 2      1     6 7    0 0.0000000        0.00
#> 3      1    12 6    1 0.1666667        0.50
#> 4      2     1 7    2 0.2857143        1.00
#> 5      2     6 7    0 0.0000000        0.00
#> 6      2    12 6    1 0.1666667        0.50
#> 7      6     1 7    0 0.0000000        0.00
#> 8      6     2 7    0 0.0000000        0.00
#> 9      6    12 6    2 0.3333333        1.00
#> 10    12     1 6    1 0.1666667        0.25
#> 11    12     2 6    1 0.1666667        0.25
#> 12    12     6 6    2 0.3333333        0.50
```

`n` is the number of codings where both codes could be scored, `both` is
the number that hold both, and `rate` is `both / n`. `conditional` is
the share of the codings that hold `code1`, where `code2` could be
scored, that also hold `code2`. AU 6 is present in two photos, and both
also hold AU 12, so the row for 6 then 12 has `conditional` 1. AU 12 is
present in four photos, and two of them hold AU 6, so the row for 12
then 6 has 0.5. This is why each pair appears in both orders.

## Bins

With bins,
[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md)
also counts each code’s events and how long they last. It takes a data
frame of bins in the form
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
returns.

Here two videos are binned with `fill = "0"`, so time without an event
is neutral. In video a, AU 12 starts with AU 6 and goes on at intensity
C, and the lower face is not visible from 4 to 5 seconds:

``` r

ev <- data.frame(
  id    = c("a", "a", "a", "a", "b", "b"),
  code  = c("6+12", "12C", "1+2", "72", "12", "6"),
  start = c(0, 1, 3, 4, 0, 2),
  stop  = c(1, 2.5, 3.5, 5, 2, 3)
)
bins <- events_to_bins(ev, width = 0.5, fill = "0")
describe_codes(bins, my_scheme)
#>   code  n present      rate events duration_total duration_mean duration_sd
#> 1    1 16       1 0.0625000      1            0.5          0.50          NA
#> 2    2 16       1 0.0625000      1            0.5          0.50          NA
#> 3    6 16       4 0.2500000      2            2.0          1.00   0.0000000
#> 4   12 14       9 0.6428571      2            4.5          2.25   0.3535534
#>   duration_min duration_median duration_max
#> 1          0.5            0.50          0.5
#> 2          0.5            0.50          0.5
#> 3          1.0            1.00          1.0
#> 4          2.0            2.25          2.5
```

Each bin is read as one coding: it counts toward `n` when the code could
be scored in it, and toward `present` when it holds the code. When all
bins have the same width, `rate` is the share of the scored time. The
two bins coded 72 hide AU 12, so 12 has `n` 14 where the other codes
have 16.

`events` counts runs of consecutive bins that hold the code. Letters are
ignored here, so AU 12 in video a, from 0 to 2.5 seconds, is one event
even though it gains the letter C at 1 second.
[`bins_to_events()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
which keeps letters, would give two events. The `duration_` columns
describe how long the events last, in the unit of the bins, here
seconds. AU 12 has two events, of 2.5 and 2 seconds. An event cut off at
the start or end of a coded stretch is counted at the length it has in
the bins. Both events of AU 12 start at 0 seconds, so they may have
begun before the coding did. To get events per second, divide `events`
by the scored time, here `events / (n * 0.5)`.

## Several videos

With `by_id = TRUE`, you get one set of rows per video:

``` r

by_video <- describe_codes(bins, my_scheme, by_id = TRUE)
by_video
#>   id code  n present      rate events duration_total duration_mean duration_sd
#> 1  a    1 10       1 0.1000000      1            0.5           0.5          NA
#> 2  a    2 10       1 0.1000000      1            0.5           0.5          NA
#> 3  a    6 10       2 0.2000000      1            1.0           1.0          NA
#> 4  a   12  8       5 0.6250000      1            2.5           2.5          NA
#> 5  b    1  6       0 0.0000000      0            0.0            NA          NA
#> 6  b    2  6       0 0.0000000      0            0.0            NA          NA
#> 7  b    6  6       2 0.3333333      1            1.0           1.0          NA
#> 8  b   12  6       4 0.6666667      1            2.0           2.0          NA
#>   duration_min duration_median duration_max
#> 1          0.5             0.5          0.5
#> 2          0.5             0.5          0.5
#> 3          1.0             1.0          1.0
#> 4          2.5             2.5          2.5
#> 5           NA              NA           NA
#> 6           NA              NA           NA
#> 7          1.0             1.0          1.0
#> 8          2.0             2.0          2.0
```

Video b has rows for AUs 1 and 2, with `present` 0, even though it never
shows them. With no events, their `duration_total` is 0 and the other
duration columns are `NA`. Every video gets a row for every code present
in any video, so the counts summed over videos equal the counts from
`by_id = FALSE`, and you can average the rates across videos, giving
each video the same weight. A video where a code could never be scored
has `rate` `NA` for it, and
[`aggregate()`](https://rdrr.io/r/stats/aggregate.html) leaves that
video out of the code’s mean:

``` r

aggregate(rate ~ code, data = by_video, FUN = mean)
#>   code      rate
#> 1    1 0.0500000
#> 2    2 0.0500000
#> 3    6 0.2666667
#> 4   12 0.6458333
```

`by_id = TRUE` needs bins with an `id` column. It works the same way in
[`cooccur_codes()`](https://jmgirard.github.io/facs/reference/cooccur_codes.md),
[`describe_intensity()`](https://jmgirard.github.io/facs/reference/describe_intensity.md),
and
[`describe_asymmetry()`](https://jmgirard.github.io/facs/reference/describe_intensity.md).

## Codes that occur together

[`cooccur_codes()`](https://jmgirard.github.io/facs/reference/cooccur_codes.md)
reads bins as
[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md)
does, with each bin counted once:

``` r

co <- cooccur_codes(bins, my_scheme)
co
#>    code1 code2  n both      rate conditional
#> 1      1     2 16    1 0.0625000   1.0000000
#> 2      1     6 16    0 0.0000000   0.0000000
#> 3      1    12 14    0 0.0000000   0.0000000
#> 4      2     1 16    1 0.0625000   1.0000000
#> 5      2     6 16    0 0.0000000   0.0000000
#> 6      2    12 14    0 0.0000000   0.0000000
#> 7      6     1 16    0 0.0000000   0.0000000
#> 8      6     2 16    0 0.0000000   0.0000000
#> 9      6    12 14    2 0.1428571   0.5000000
#> 10    12     1 14    0 0.0000000   0.0000000
#> 11    12     2 14    0 0.0000000   0.0000000
#> 12    12     6 14    2 0.1428571   0.2222222
```

AU 6 is present in four bins, and AU 12 is present in two of them, so
the row for 6 then 12 has `conditional` 0.5. AU 12 is present in nine
bins, and AU 6 in two of them, so the row for 12 then 6 has 0.22.

To see `conditional` as a matrix, with `code1` in rows and `code2` in
columns, use [`xtabs()`](https://rdrr.io/r/stats/xtabs.html):

``` r

round(xtabs(conditional ~ code1 + code2, data = co), 2)
#>      code2
#> code1    1    2    6   12
#>    1  0.00 1.00 0.00 0.00
#>    2  1.00 0.00 0.00 0.00
#>    6  0.00 0.00 0.00 0.50
#>    12 0.00 0.00 0.22 0.00
```

The diagonal is 0 because
[`xtabs()`](https://rdrr.io/r/stats/xtabs.html) fills empty cells with
0. A code’s own base rate is in
[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md).
With `by_id = TRUE`, give
[`xtabs()`](https://rdrr.io/r/stats/xtabs.html) one video’s rows at a
time, since it adds up the rows of each cell.

## Intensity and prefix letters

[`describe_intensity()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
splits up a code’s `present` count from
[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md)
by its intensity letter (A to E), and
[`describe_asymmetry()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
by its prefix letter, such as L for left only. The counts add up to
`present` when the code is also in `scheme$occurrence`. In `my_scheme`,
AU 12 is in all three parts:

``` r

describe_intensity(bins, my_scheme)
#>   code intensity present count     share
#> 1   12         A       9     0 0.0000000
#> 2   12         B       9     0 0.0000000
#> 3   12         C       9     3 0.3333333
#> 4   12         D       9     0 0.0000000
#> 5   12         E       9     0 0.0000000
#> 6   12      <NA>       9     6 0.6666667
describe_asymmetry(bins, my_scheme)
#>   code prefix present count share
#> 1   12      S       9     9     1
```

AU 12 is present in nine bins, as in
[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md).
It is C in the three bins from 1 to 2.5 seconds in video a, and the
other six have no letter, which gives the row with `intensity` `NA`.
`share` is `count / present`, so it is out of the bins that hold the
code, not all the bins. In
[`describe_intensity()`](https://jmgirard.github.io/facs/reference/describe_intensity.md),
every letter from A to E gets a row, even with `count` 0.
[`describe_asymmetry()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
gives rows only for the prefixes the code was scored with somewhere in
the data, so with `by_id = TRUE` a video can have a prefix row with
`count` 0. None of the bins has a prefix, and a code without a prefix
counts as S (symmetrical), so all nine bins are S. Letters are counted
bin by bin, so in an event that goes from B to C, the B bins count
toward B and the C bins toward C.

Both functions take codings in the same way. With the photos from the
first section, AU 12 is present in four codings: one at B, one at C, and
two without a letter:

``` r

describe_intensity(x, my_scheme)
#>   code intensity present count share
#> 1   12         A       4     0  0.00
#> 2   12         B       4     1  0.25
#> 3   12         C       4     1  0.25
#> 4   12         D       4     0  0.00
#> 5   12         E       4     0  0.00
#> 6   12      <NA>       4     2  0.50
```
