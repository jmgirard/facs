# Get started with facs

The Facial Action Coding System (FACS; Ekman, Friesen, & Hager, 2002)
describes a facial expression as a set of numbered codes. They come in
three kinds: action units (AUs), such as 12 (lip corner puller); action
descriptors, such as head and eye positions; and supplementary codes,
such as the visibility codes 70 to 74. The facs package works with data
coded this way, following the 2002 edition of FACS.

This article goes through the steps in the order you would take them
with your own data. First you read your coding strings into R, then you
say which codes your study coded, and then you turn the codings into
matrices you can analyze. After that come four short examples: timed
events, describing codes, agreement between coders, and comparing
codings to emotion prototypes.

The package is not on CRAN yet. You can install the development version
from GitHub with:

``` r

# install.packages("pak")
pak::pak("jmgirard/facs")
```

``` r

library(facs)
```

## Reading coding strings

A coding string lists the codes a coder saw in one event, joined by `+`.
An event is whatever unit you coded, such as a photo, a video clip, or a
stretch of video. Each code is a one- or two-digit number. A letter
before the number marks laterality (which side of the face, as in L for
the left side only), asymmetry, or movement. A letter after the number
gives the intensity, from A (trace) to E (maximum). So `"1+2+L12C"`
means AUs 1 (inner brow raiser) and 2 (outer brow raiser), plus AU 12 on
the left side only at intensity C (marked or pronounced). The full lists
of letters are in `facs_prefixes` and `facs_suffixes`.

[`coding()`](https://jmgirard.github.io/facs/reference/coding.md) takes
a character vector with one coding string per event and returns a
`facs_coding` object, which the rest of the package works with. It
removes spaces, capitalizes letters, and sorts the codes in each string
by number. An `NA` marks an event that was not coded.

``` r

x <- coding(c("1+2+5+26", " 12B+ 6 +L2", "12c+25", NA))
x
#> <facs_coding[4]>
#> [1] 1+2+5+26 L2+6+12B 12C+25   <NA>
```

[`coding()`](https://jmgirard.github.io/facs/reference/coding.md) also
checks each string. A string is invalid if it does not have the form of
a coding, if it repeats a code number, or if it holds one of the 46
pairs of codes listed in `facs_exclusives`, which cannot occur together,
such as 5 (upper lid raiser) and 43 (eyes closed). It is also invalid if
it scores 0 (neutral) with an action unit or action descriptor, as in
“0+12”, or gives 0 or 74 (unscorable) a prefix letter, as in “L0”. By
default, an invalid string is an error. With `error = FALSE`, invalid
strings are reported and set to `NA` instead:

``` r

coding(c("12+12", "5+43", "6+12"), error = FALSE)
#> ✖ The following elements of `x` contain repeated FACS codes: (1) "12+12"
#> ✖ The following elements of `x` contain mutually-exclusive FACS codes: (2) "5+43". Check `facs_exclusives` for the full list of exclusive codes.
#> <facs_coding[3]>
#> [1] <NA> <NA> 6+12
```

[`coding()`](https://jmgirard.github.io/facs/reference/coding.md) checks
the form of each code, not whether its number is an official FACS code.
To look up a code’s name, use `facs_codes`, which lists the 73 official
codes.

[`tidy()`](https://generics.r-lib.org/reference/tidy.html) turns codings
into one data frame with one row per code. `event` is the position of
the coding, `number` is the code number, and `prefix` and `intensity`
hold the code’s letters, or `NA` if it has none. An `NA` coding gets one
row that is `NA` in all but `event`, so every event appears:

``` r

tidy(x)
#>    event number prefix intensity
#> 1      1      1   <NA>      <NA>
#> 2      1      2   <NA>      <NA>
#> 3      1      5   <NA>      <NA>
#> 4      1     26   <NA>      <NA>
#> 5      2      2      L      <NA>
#> 6      2      6   <NA>      <NA>
#> 7      2     12   <NA>         B
#> 8      3     12   <NA>         C
#> 9      3     25   <NA>      <NA>
#> 10     4     NA   <NA>      <NA>
```

## Saying what was coded

Many studies code only some FACS codes, and code some of those for
intensity or asymmetry but not others. A scheme records this. It lists
the code numbers coded in each of three ways: for occurrence (whether
the code is present or absent), for intensity (letters A to E), and for
asymmetry (prefix letters such as L and R). Functions such as
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
and
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
use the scheme to know which codes to report.

You make a scheme with
[`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md),
giving it a list with the three vectors. Here seven codes were coded for
occurrence, two of them also for intensity, and two for asymmetry:

``` r

my_scheme <- scheme(
  list(
    occurrence = c(1, 2, 5, 6, 12, 25, 26),
    intensity  = c(6, 12),
    asymmetry  = c(2, 12)
  )
)
my_scheme
#> A scheme object from the {facs} package:
#>   Occurrence Coded = [1, 2, 5, 6, 12, 25, 26]
#>   Intensity Coded =  [6, 12]
#>   Asymmetry Coded =  [2, 12]
summary(my_scheme)
#>  code occurrence intensity asymmetry
#>     1       TRUE     FALSE     FALSE
#>     2       TRUE     FALSE      TRUE
#>     5       TRUE     FALSE     FALSE
#>     6       TRUE      TRUE     FALSE
#>    12       TRUE      TRUE      TRUE
#>    25       TRUE     FALSE     FALSE
#>    26       TRUE     FALSE     FALSE
```

A vector can be empty, as in `intensity = numeric()`, if nothing was
coded that way. A code number that is not in `facs_codes` gives a
warning.

If your study coded all codes or all AUs, you can use a ready-made
scheme instead. `scheme_full` covers all 73 codes for occurrence,
intensity, and asymmetry, except that it leaves out of intensity the
codes that FACS does not rate for intensity, such as 0 (neutral) and 45
(blink);
[`?scheme_full`](https://jmgirard.github.io/facs/reference/scheme_full.md)
lists them. `scheme_all_oi` covers the same codes for occurrence and
intensity, and `scheme_all_o` all 73 for occurrence only.
`scheme_aus_oia`, `scheme_aus_oi`, and `scheme_aus_o` do the same for
the 33 AUs.

## Turning codings into matrices

With a coding and a scheme, you can make a matrix with one row per
coding and one column per code.
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
gives 1 if the coding contains the code and 0 if not, with `NA` in the
cases described at the end of this section. Its columns are named with
an O and the code number, padded to the same width, as in `O01` and
`O12`.

``` r

occurrence(x, my_scheme)
#>   O01 O02 O05 O06 O12 O25 O26
#> 1   1   1   1   0   0   0   1
#> 2   0   1   0   1   1   0   0
#> 3   0   0   0   0   1   1   0
#> 4  NA  NA  NA  NA  NA  NA  NA
```

[`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md)
gives the intensity letter as a number from 1 (A) to 5 (E), and 0 if the
code is absent. In the second row, 6 is `NA` because it was coded
without an intensity letter. Use `type = "character"` to get the letters
instead of numbers.

``` r

intensity(x, my_scheme)
#>   I06 I12
#> 1   0   0
#> 2  NA   2
#> 3   0   3
#> 4  NA  NA
```

[`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md)
gives the code’s prefix letter, `"S"` (symmetrical) if it was coded
without one, and `NA` if the code is absent.

``` r

asymmetry(x, my_scheme)
#>   A02 A12
#> 1 "S" NA 
#> 2 "L" "S"
#> 3 NA  "S"
#> 4 NA  NA
```

In all three, the row for an `NA` coding is all `NA`. A coding that
holds a visibility code, such as 70 (brows and forehead not visible),
also gives `NA` in
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
and
[`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md)
for the codes in the part of the face that could not be seen.
[`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
refuses a coding that holds one of those codes too, except a code for
the side that can be seen, as in `"L73+R12"`.
[`?occurrence`](https://jmgirard.github.io/facs/reference/occurrence.md)
lists which codes each visibility code hides.

[`columns_to_coding()`](https://jmgirard.github.io/facs/reference/columns_to_coding.md)
goes the other way. It reads tables with one row per event and one
column per code and returns one coding per row. Given the three matrices
above, it gives back `x`:

``` r

columns_to_coding(
  occurrence(x, my_scheme),
  intensity(x, my_scheme),
  asymmetry(x, my_scheme)
)
#> <facs_coding[4]>
#> [1] 1+2+5+26 L2+6+12B 12C+25   <NA>
```

It also reads tables made elsewhere, such as a spreadsheet with one
column per AU. It takes each column’s code number from its name, so
`AU06` is code 6, and it reads intensities as whole numbers from 0 to 5.
With only an intensity table, a code is in the coding when its cell is
above 0. Give it only the code columns, leaving out columns such as
`frame`:

``` r

au <- data.frame(
  frame = 1:4,
  AU06  = c(0, 2, 3, NA),
  AU12  = c(0, 3, 4, NA)
)
columns_to_coding(intensity = au[-1])
#> <facs_coding[4]>
#> [1] 0      6B+12C 6C+12D <NA>
```

The first row has no code, so it gets `fill`, which is `"0"` (neutral)
by default. Use `fill = NA` if such rows were not coded. The last row is
`NA` in every column, so its coding is `NA`. Continuous intensities,
which some software estimates, are an error, because the package does
not choose a threshold for you: round or threshold them first.

## Timed events and bins

If your coders marked when each code started and stopped, your data are
timed events rather than one coding per event.
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
turns them into one coding per bin, where a bin is a short stretch of
time of equal width, such as one video frame. It takes a data frame with
the columns `code`, `start`, and `stop`, and optionally `id` for data
from more than one video.

Here times are in seconds and the bins are half a second wide:

``` r

ev <- data.frame(
  code  = c("6+12", "25", "0"),
  start = c(0, 0.5, 2),
  stop  = c(1.5, 1.5, 3)
)
bins <- events_to_bins(ev, width = 0.5)
bins
#>   start stop  coding
#> 1   0.0  0.5    6+12
#> 2   0.5  1.0 6+12+25
#> 3   1.0  1.5 6+12+25
#> 4   1.5  2.0    <NA>
#> 5   2.0  2.5       0
#> 6   2.5  3.0       0
```

A bin holds an event’s code when the event covers the bin’s midpoint. A
bin that no event covers, like the one from 1.5 to 2, is `NA` (uncoded),
so a stretch where the face was coded as neutral needs an event coded
`"0"`, the FACS code for a neutral face. A bin keeps code 0 only when it
holds no other code. If your data leave neutral stretches out instead,
use `fill = "0"`. For video at 30 frames per second with times in
seconds, use `width = 1/30`, or use `time = "frames"` when your times
are frame numbers.

The `coding` column works like any other coding, so it can go straight
into the matrix functions:

``` r

occurrence(bins$coding, my_scheme)
#>   O01 O02 O05 O06 O12 O25 O26
#> 1   0   0   0   1   1   0   0
#> 2   0   0   0   1   1   1   0
#> 3   0   0   0   1   1   1   0
#> 4  NA  NA  NA  NA  NA  NA  NA
#> 5   0   0   0   0   0   0   0
#> 6   0   0   0   0   0   0   0
```

[`bins_to_events()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
turns bins back into timed events, and
[`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md)
lines up several coders’ bins by ID and time. The [Timed events and
bins](https://jmgirard.github.io/facs/articles/events-and-bins.html)
article covers these functions, frames, and neutral, not visible, and
uncoded stretches in more detail.

## Describing codes

[`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md)
gives, for each code in the scheme’s occurrence vector that is present
at least once, the number of codings or bins where it could be scored
(`n`), the number that hold it (`present`), and its base rate (`rate`).
For bins, it also counts the code’s events, the runs of bins that hold
it, and how long they last. Here it describes the bins from the last
section:

``` r

describe_codes(bins, my_scheme)
#>   code n present rate events duration_total duration_mean duration_sd
#> 1    6 5       3  0.6      1            1.5           1.5          NA
#> 2   12 5       3  0.6      1            1.5           1.5          NA
#> 3   25 5       2  0.4      1            1.0           1.0          NA
#>   duration_min duration_median duration_max
#> 1          1.5             1.5          1.5
#> 2          1.5             1.5          1.5
#> 3          1.0             1.0          1.0
```

The uncoded bin from 1.5 to 2 seconds is left out, so `n` is 5. AUs 6
and 12 are present in 3 of the 5 bins, in one event from 0 to 1.5
seconds.
[`cooccur_codes()`](https://jmgirard.github.io/facs/reference/cooccur_codes.md)
counts how often codes occur together, and
[`describe_intensity()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
and
[`describe_asymmetry()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
count each code’s intensity letters and prefix letters. The [Describing
codes](https://jmgirard.github.io/facs/articles/describing-codes.html)
article covers these functions for codings and for bins, including one
set of rows per video.

## Agreement between coders

[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
measures how well two or more coders agree on which codes were present.
It uses specific agreement: for two coders, the chance that one coder
marks a code present given that the other coder does. Give it each
coder’s codings of the same events in the same order, and a scheme. Only
the codes in the scheme’s occurrence vector are compared.

``` r

coder1 <- coding(c("1+2+5", "6+12", "12+25"))
coder2 <- coding(c("1+2+5+26", "6+12", "12"))
ad <- agree_description(coder1, coder2, scheme = my_scheme)
ad
#> [1] 0.8412698
```

Printing the result shows a single number, the overall agreement: the
mean of the agreement on each event, leaving out events where it cannot
be computed, such as events where no coder marked any code. The result
also holds agreement on each code. Here the coders agreed on every code
except 25 and 26, which only one coder marked:

``` r

ad$per_code
#> O01 O02 O05 O06 O12 O25 O26 
#>   1   1   1   1   1   0   0
```

[`summary()`](https://rdrr.io/r/base/summary.html) prints agreement per
event, per code, per pair of coders, and with each coder left out (which
needs three or more coders, so it is `NA` here). For timed events, you
can give each coder’s
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
data frame in place of their codings. See
[`?agree_description`](https://jmgirard.github.io/facs/reference/agree_description.md)
for details, and
[`calc_specific_agreement()`](https://jmgirard.github.io/facs/reference/calc_specific_agreement.md)
to compute specific agreement on a matrix of your own. The [Agreement
between
coders](https://jmgirard.github.io/facs/articles/coder-agreement.html)
article explains specific agreement and each part of the summary in more
detail, with three coders, missing codings, and bins. It also covers
[`agree_intensity()`](https://jmgirard.github.io/facs/reference/agree_intensity.md),
which measures agreement on intensity letters,
[`agree_timing()`](https://jmgirard.github.io/facs/reference/agree_timing.md),
which measures agreement on when events start and stop, and the
`match_intensity` argument of
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md).
For a code in both the scheme’s occurrence and intensity vectors,
`match_intensity = TRUE` counts a disagreement when the coders give it
different intensity letters, or when only one of them gives it a letter.

## Comparing codings to emotion prototypes

Several published sources list the facial configurations they link to
emotions, such as 6+12 for happiness. A configuration is a coding string
that a source gives for an emotion, either as its prototype or as a
variant of it. The `prototypes` data frame holds 586 configurations from
five sources.

[`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
scores how closely each coding matches each configuration, using the
codes they contain and ignoring letters. The score is the Dice
coefficient: twice the number of codes the two share, divided by the
total number of codes in both. It is 1 when they hold the same codes and
0 when they share none. Here the codings are compared to the
configurations from one source, keeping only the closest matches. The
example uses `scheme_all_o`, which covers every code, so that every
configuration can be scored (more on this below):

``` r

du <- prototypes[prototypes$source == "du2014", ]
compare_to_prototypes(
  coding(c("6+12", "1+2+5+26")),
  scheme_all_o,
  proto = du,
  output = "closest"
)
#>   event source   emotion config_num     score
#> 1     1 du2014     happy          2 0.8000000
#> 2     2 du2014 surprised          2 0.8888889
#> 3     2 du2014      awed          4 0.8888889
```

The result is a data frame with one row per coding and configuration,
here only the closest ones. `event` is the position of the coding, and
`source`, `emotion`, and `config_num` say which configuration the row is
for. The first coding comes closest to the second du2014 configuration
for happiness, which is 6+12+25. They share 2 codes out of 2 + 3 = 5, so
the score is 2 × 2 / 5 = 0.8. The second coding ties between two
configurations, so it has two rows.

The scheme matters here because a coding cannot show a code that was not
coded. By default, a configuration that holds a code outside the
scheme’s occurrence vector gets an `NA` score and a warning. See
[`?compare_to_prototypes`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
for other ways to handle this. The [Emotion
prototypes](https://jmgirard.github.io/facs/articles/emotion-prototypes.html)
article covers the five sources, choosing which configurations to
compare to, codes your study did not code, and building your own
configurations with
[`expand_optional()`](https://jmgirard.github.io/facs/reference/expand_optional.md).

## Where to go next

The [reference index](https://jmgirard.github.io/facs/reference/) lists
every function and data set in the package, grouped by task. Each help
page has more detail and examples than this article, and you can open
them in R with `?` followed by the name, as in
[`?coding`](https://jmgirard.github.io/facs/reference/coding.md) or
[`?scheme_full`](https://jmgirard.github.io/facs/reference/scheme_full.md).

## References

Ekman, P., Friesen, W. V., & Hager, J. C. (2002). *Facial action coding
system: The manual*. Research Nexus.
