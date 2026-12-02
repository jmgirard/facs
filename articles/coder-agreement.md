# Agreement between coders

When two or more coders code the same events, you need to know how often
they agree on which codes were present.
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
measures this with specific agreement, the same ratio the FACS
Investigator’s Guide used in its reliability study (Ekman, Friesen, &
Hager, 2002). This article explains what specific agreement is, how
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
applies it to several events, to three or more coders, to missing
codings, and to bins, and how to read each part of its result. It covers
agreement on occurrence only, not on intensity, asymmetry, or when an
action starts and stops. It expands on the “Agreement between coders”
section of the [Get
started](https://jmgirard.github.io/facs/articles/facs.md) article, and
it assumes you know coding strings, schemes, and
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
from there.

``` r

library(facs)
```

## Specific agreement

Every example in this article uses one scheme, which covers 13 AUs for
occurrence:

``` r

my_scheme <- scheme(
  list(
    occurrence = c(1, 2, 4, 5, 6, 7, 12, 15, 16, 17, 22, 25, 26),
    intensity  = numeric(),
    asymmetry  = numeric()
  )
)
```

Start with one event and two coders. The first coder scored 1+5+7+22 and
the second scored 1+7+16. This is the example the Investigator’s Guide
gives (Ekman, Friesen, & Hager, 2002, p. 18):

``` r

agree_description(coding("1+5+7+22"), coding("1+7+16"), scheme = my_scheme)
#> [1] 0.5714286
```

Both coders marked 1 and 7 present, so they agree on 2 codes. Between
them they marked 4 + 3 = 7 codes. Specific agreement is twice the number
of codes both coders marked, divided by the total number of codes the
two coders marked, so here it is 2 × 2 / 7 = 0.571. It is 1 when the
coders marked the same codes and 0 when they marked no code in common.

You can also read it as a chance. Call each code a coder marked present
a mark. Of the 7 marks, 4 (the two 1s and the two 7s) are for a code the
other coder also marked. So if you pick one of the 7 marks at random,
the chance that the other coder marked the same code is 4 / 7. This is
why the Get started article describes specific agreement as the chance
that one coder marks a code present given that the other coder does.

The Guide computed this ratio for each event and each pair of coders
(pp. 17–18). Its study reported a mean ratio across coders and events of
0.822 against the experts’ scoring and 0.756 between coders (p. 19).

Only the codes in the scheme’s occurrence vector are compared. A code
outside it is ignored, as if no coder had marked it, except that a
visibility code can hide codes in the scheme, as a later section shows.
Codes inside the scheme that neither coder marked do not count either.
Here the coders marked 5 different codes (1, 5, 7, 16, and 22), so 13 −
5 = 8 codes were marked by neither. If you counted agreement on each
code, present or absent, the coders would agree on 2 + 8 = 10 of the 13
codes, or 10 / 13 = 0.769, and that number would rise with each code you
added to the scheme that nobody used. The Guide’s authors chose their
ratio over agreement on presence or absence for this reason: agreement
on presence or absence gives as much credit for agreeing that an AU was
not scored as for agreeing that it was, and it would have given much
higher scores (p. 18). Specific agreement also makes no correction for
the agreement coders would reach by chance, as Cohen’s kappa does.

Because only marked codes count, a disagreement lowers agreement more in
an event with few codes than in one with many (p. 18). In each of these
two events, each coder marked one code that the other did not:

``` r

agree_description(coding("1+2"), coding("1+4"), scheme = my_scheme)
#> [1] 0.5
agree_description(coding("1+2+4+5+6"), coding("1+2+4+5+7"), scheme = my_scheme)
#> [1] 0.8
```

The first pair agrees on 1 code out of 2 + 2 = 4, so 2 × 1 / 4 = 0.5.
The second agrees on 4 codes out of 5 + 5 = 10, so 2 × 4 / 10 = 0.8.
These match the values the Guide gives for an event with one agreement
and an event with four.

## Several events

With more than one event, give
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
each coder’s codings of the same events in the same order. Codings of
different lengths are an error. Here two coders coded five events:

``` r

coder1 <- coding(c("1+2+5", "6+12", "12+25", "0", "4+7"))
coder2 <- coding(c("1+2", "6+12+25", "12+25", "0", "4+17"))
ad <- agree_description(coder1, coder2, scheme = my_scheme)
ad
#> [1] 0.775
```

Printing the result shows the overall agreement, which is the mean of
the agreement on each event. The result holds those values as
`per_event`:

``` r

ad$per_event
#>  E1  E2  E3  E4  E5 
#> 0.8 0.8 1.0 NaN 0.5
```

The events are named `E1` to `E5`, or with the names you give in
`event_names`. In E1, the coders agree on 2 codes out of 3 + 2 = 5, so 2
× 2 / 5 = 0.8. E2 is also 0.8, this time with the extra code from the
second coder. E3 is 1 because the codings match. In E5, the coders agree
on 1 code, 4, out of 2 + 2 = 4, so 2 × 1 / 4 = 0.5.

In E4, both coders coded 0, a neutral face, so neither marked any code.
The ratio is then 0 / 0, which R gives as `NaN` (“not a number”). The
overall agreement leaves these events out, so it is (0.8 + 0.8 + 1 +
0.5) / 4 = 0.775. An event where both coders saw a neutral face neither
raises nor lowers agreement. If only one coder had coded 0 and the other
had marked a code, the event would be 0, since the coders marked no code
in common.

This holds because `my_scheme` leaves out code 0. The ready-made
schemes, such as `scheme_all_o` and `scheme_aus_o`, include it, and then
a neutral face counts as a code like any other. An event that both
coders coded 0 has agreement 1 and counts toward the overall agreement:

``` r

agree_description(coding("0"), coding("0"), scheme = scheme_all_o)
#> [1] 1
```

If you want events that both coders saw as neutral left out, leave 0 out
of your scheme’s occurrence vector.

The overall agreement weights each event the same, whatever the number
of codes in it, so an event with few codes counts as much as an event
with many.

## Agreement on each code

The result also holds agreement on each code in the scheme, across
events. Its values are named with an O and the code number, as
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
names its columns:

``` r

ad$per_code
#>       O01       O02       O04       O05       O06       O07       O12       O15 
#> 1.0000000 1.0000000 1.0000000 0.0000000 1.0000000 0.0000000 1.0000000        NA 
#>       O16       O17       O22       O25       O26 
#>        NA 0.0000000        NA 0.6666667        NA
```

The ratio is the same, but it counts events in place of codes: twice the
number of events in which both coders marked the code, divided by the
number of events in which the first coder marked it plus the number in
which the second coder did. Code 25 was marked by both coders in E3 and
by the second coder alone in E2, so its agreement is 2 × 1 / 3 = 0.667.
Codes 5, 7, and 17 are 0 because only one coder marked each of them, in
one event. Codes that no coder marked, such as 15, are `NA`, since there
is nothing to compare. A code is also `NA` if it was marked only in
events that no other coder coded, as the section on missing codings
shows. A code with low agreement may be one the coders read in different
ways, even when the overall agreement is high.

## Reading the summary

Printing the result shows only the overall agreement.
[`summary()`](https://rdrr.io/r/base/summary.html) prints all of it:

``` r

summary(ad)
#> # Counts
#> Events = 5
#> Codes  = 13
#> Coders = 2
#> 
#> # Overall
#> 0.775
#> 
#> # Per Event
#>  E1  E2  E3  E4  E5 
#> 0.8 0.8 1.0 NaN 0.5 
#> 
#> # Per Code
#>   O01   O02   O04   O05   O06   O07   O12   O17   O25 
#> 1.000 1.000 1.000 0.000 1.000 0.000 1.000 0.000 0.667 
#> 
#> # Per Pair
#> C1_C2 
#> 0.775 
#> 
#> # Drop One
#> drop_C1 drop_C2 
#>      NA      NA
```

“# Counts” gives the number of events, codes, and coders. The number of
codes is the length of the scheme’s occurrence vector, 13 here, not the
number of codes the coders marked. “# Overall”, “# Per Event”, and “#
Per Code” are the values from the sections above, except that “# Per
Code” leaves out the codes that are `NA`, here the codes no coder
marked, so it lists 9 of the 13 codes.

“# Per Pair” and “# Drop One” are for studies with three or more coders,
as the next section shows. With two coders, the one pair’s agreement is
the overall agreement, and “# Drop One” is `NA`, because leaving out one
coder leaves nobody to compare with.

[`summary()`](https://rdrr.io/r/base/summary.html) shortens the numbers
it prints: the overall agreement to 3 decimal places and the other
values to 3 significant digits. You can change this with `digits`. The
result is a list, so to use a value in your own code, take it with `$`,
as in `ad$overall` or `ad$per_code`.

## Three or more coders

Give
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
one set of codings per coder. Here a third coder codes the same five
events, and `coder_names` names the coders (without it, they are `C1`,
`C2`, and `C3`):

``` r

coder3 <- coding(c("1+2+5", "12", "12+25", "0", "4+7+17"))
ad3 <- agree_description(
  coder1, coder2, coder3,
  scheme = my_scheme,
  coder_names = c("Ana", "Ben", "Cal")
)
summary(ad3)
#> # Counts
#> Events = 5
#> Codes  = 13
#> Coders = 3
#> 
#> # Overall
#> 0.814
#> 
#> # Per Event
#>    E1    E2    E3    E4    E5 
#> 0.875 0.667 1.000   NaN 0.714 
#> 
#> # Per Code
#>  O01  O02  O04  O05  O06  O07  O12  O17  O25 
#> 1.00 1.00 1.00 0.50 0.50 0.50 1.00 0.50 0.75 
#> 
#> # Per Pair
#> Ana_Ben Ana_Cal Ben_Cal 
#>   0.775   0.867   0.775 
#> 
#> # Drop One
#> drop_Ana drop_Ben drop_Cal 
#>    0.775    0.867    0.775
```

With more than two coders, specific agreement takes all of them at once.
Each mark is checked against each other coder who coded that code in the
event (the coders whose value for it is not `NA`), and agreement is the
share of these checks in which the other coder also marked the code.
With two coders, each mark is checked against one other coder, and this
is the ratio from the first section.

Take E2. Ana coded 6+12, Ben coded 6+12+25, and Cal coded 12. Two coders
marked 6, each with two other coders, which gives 2 × 2 = 4 checks. In 2
× 1 = 2 of them, the other coder also marked 6. Three coders marked 12,
which gives 3 × 2 = 6 checks, and all 6 are matched. Only Ben marked 25,
which gives 1 × 2 = 2 checks, and none is matched. So E2’s agreement is
(2 + 6 + 0) / (4 + 6 + 2) = 8 / 12 = 0.667. Read as a chance, specific
agreement with three or more coders is the chance that a randomly chosen
coder marks a code present given that another randomly chosen coder
does.
[`?calc_specific_agreement`](https://jmgirard.github.io/facs/reference/calc_specific_agreement.md)
gives the formula.

Agreement on each code works the same way across events. Ana and Cal
marked 5 in E1 and Ben did not, so code 5 has 2 × 1 = 2 matched checks
out of 2 × 2 = 4, or 0.5.

“# Per Pair” gives the overall agreement for each pair of coders, as if
only those two had coded. Ana and Ben coded what `coder1` and `coder2`
coded in the last section, so `Ana_Ben` is 0.775 again. The overall
agreement takes all three coders together, so it is not the mean of the
pairs:

``` r

mean(ad3$per_pair)
#> [1] 0.8055556
```

“# Drop One” gives the overall agreement with each coder left out. With
three coders, leaving one out leaves a pair, so `drop_Ben` equals
`Ana_Cal`. Leaving out Ben raises agreement the most, from the overall
0.814 to 0.867, which points to Ben’s codings as the ones that differ
from the others.

## Missing codings and hidden codes

A coder may not have coded an event, or may not have been able to see
part of the face. Here the first coder did not code the third event, and
the second coder could not see the lower face in the first event, which
FACS scores as 72. Codes 70 to 74 are the visibility codes, for parts of
the face that could not be seen or scored:

``` r

d1 <- coding(c("1+2+12", "6+12", NA))
d2 <- coding(c("1+2+72", "6+12+25", "12"))
occurrence(d2, my_scheme)
#>   O01 O02 O04 O05 O06 O07 O12 O15 O16 O17 O22 O25 O26
#> 1   1   1   0   0   0   0  NA  NA  NA  NA  NA  NA  NA
#> 2   0   0   0   0   1   0   1   0   0   0   0   1   0
#> 3   0   0   0   0   0   0   1   0   0   0   0   0   0
```

[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
gives `NA` for the codes that a visibility code hides, which for 72 in
this scheme are 12, 15, 16, 17, 22, 25, and 26.
[`?occurrence`](https://jmgirard.github.io/facs/reference/occurrence.md)
lists which codes each visibility code hides. An `NA` coding gives `NA`
for every code.

``` r

summary(agree_description(d1, d2, scheme = my_scheme))
#> # Counts
#> Events = 3
#> Codes  = 13
#> Coders = 2
#> 
#> # Overall
#> 0.9
#> 
#> # Per Event
#>  E1  E2  E3 
#> 1.0 0.8 NaN 
#> 
#> # Per Code
#> O01 O02 O06 O12 O25 
#>   1   1   1   1   0 
#> 
#> # Per Pair
#> C1_C2 
#>   0.9 
#> 
#> # Drop One
#> drop_C1 drop_C2 
#>      NA      NA
```

A coder’s `NA` for a code in an event leaves that coder out of the
agreement on that code in that event. A code in an event needs at least
two coders who coded it, meaning their value for it is 0 or 1 rather
than `NA`, or it is left out. In E1, the second coder could not see the
lower face, so code 12 has only the first coder and is left out. The
coders agree on 1 and 2, so E1 is 1. Had the second coder written 1+2
without the 72, code 12 would count as a disagreement, and E1 would be 2
× 2 / 5 = 0.8. E2 is 2 × 2 / 5 = 0.8. E3 is `NaN` because the first
coder did not code it, which leaves one coder. So the overall agreement
is (1 + 0.8) / 2 = 0.9.

The same rule applies to each code across events. E2 is the only event
in which both coders could score 12, and both marked it, so its
agreement is 2 × 1 / 2 = 1. With three or more coders, an `NA` from one
coder still leaves the others to compare.

## Binned codings

For timed events, give
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
each coder’s bins from
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
in place of their codings. The [Timed events and
bins](https://jmgirard.github.io/facs/articles/events-and-bins.md)
article explains bins and
[`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md).
You cannot mix bins and codings in one call. Here the first coder coded
6+12 from 0 to 2 seconds and neutral from 2 to 3. The second coded 12
from 0 to 1, 6+12+25 from 1 to 2, and neutral from 2.5 to 3.5. The bins
are half a second wide, and
[`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md)
shows how they line up:

``` r

ev1 <- data.frame(code = c("6+12", "0"), start = c(0, 2), stop = c(2, 3))
ev2 <- data.frame(
  code  = c("12", "6+12+25", "0"),
  start = c(0, 1, 2.5),
  stop  = c(1, 2, 3.5)
)
bins1 <- events_to_bins(ev1, width = 0.5)
bins2 <- events_to_bins(ev2, width = 0.5)
align_bins(bins1, bins2)
#>   start stop   C1      C2
#> 1   0.0  0.5 6+12      12
#> 2   0.5  1.0 6+12      12
#> 3   1.0  1.5 6+12 6+12+25
#> 4   1.5  2.0 6+12 6+12+25
#> 5   2.0  2.5    0    <NA>
#> 6   2.5  3.0    0       0
#> 7   3.0  3.5 <NA>       0
```

[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
calls
[`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md)
itself, so the coders’ events need not span the same bins. Each bin any
coder has becomes one event, and a coder without that bin is left out of
it, as with an `NA` coding. A bin that
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
leaves `NA`, for a stretch the coder did not code, leaves that coder out
in the same way:

``` r

summary(agree_description(bins1, bins2, scheme = my_scheme))
#> # Counts
#> Events = 7
#> Codes  = 13
#> Coders = 2
#> 
#> # Overall
#> 0.733
#> 
#> # Per Event
#> [0, 0.5) [0.5, 1) [1, 1.5) [1.5, 2) [2, 2.5) [2.5, 3) [3, 3.5) 
#>    0.667    0.667    0.800    0.800      NaN      NaN      NaN 
#> 
#> # Per Code
#>   O06   O12   O25 
#> 0.667 1.000 0.000 
#> 
#> # Per Pair
#> C1_C2 
#> 0.733 
#> 
#> # Drop One
#> drop_C1 drop_C2 
#>      NA      NA
```

The events are named by their times. `[0, 0.5)` means from 0 up to but
not including 0.5. For bins made with `time = "frames"`, the names are
like `frame 10`, and when the bins have an `id` column for several
videos, each name starts with the ID and a space.

In the two bins from 0 to 1, the first coder marked 6+12 and the second
marked 12, so agreement is 2 × 1 / 3 = 0.667. In the two bins from 1 to
2, it is 2 × 2 / 5 = 0.8. From 2 to 2.5, the second coder’s bin is `NA`,
because it falls in a gap between their events, and from 3 to 3.5, only
the second coder has a bin. Each of those bins has one coder and is
`NaN`. From 2.5 to 3, both coders coded neutral, so that bin is `NaN` as
well. The overall agreement is (0.667 × 2 + 0.8 × 2) / 4 = 0.733. For
code 6, the first coder marked it in 4 bins and the second in 2, both in
the same 2, so its agreement is 2 × 2 / 6 = 0.667.

Each bin counts as one event, so a long action counts for more than a
short one. Here the 6+12 the first coder coded from 0 to 2 seconds takes
part in four events. All coders’ bins must have the same width, as they
do when you make each one with
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
and the same `width`. If the bins have an `id` column, the bins of all
videos are pooled into one set of events, and the overall agreement is
the mean over all of them, so a video with more bins that give a value
counts for more. To get agreement for each video, call
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
on each video’s bins in turn.

## Specific agreement on your own matrix

[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
computes each of its values with
[`calc_specific_agreement()`](https://jmgirard.github.io/facs/reference/calc_specific_agreement.md).
You can use it on any matrix with one row per thing coded (such as a
code or an event) and one column per coder, with `NA` for a thing a
coder did not code. By default it measures agreement on the value 1,
which in an occurrence matrix means present. Here the rows are the codes
from the Investigator’s Guide example:

``` r

m <- cbind(
  Ana = occurrence(coding("1+5+7+22"), my_scheme)[1, ],
  Ben = occurrence(coding("1+7+16"), my_scheme)[1, ]
)
m
#>     Ana Ben
#> O01   1   1
#> O02   0   0
#> O04   0   0
#> O05   1   0
#> O06   0   0
#> O07   1   1
#> O12   0   0
#> O15   0   0
#> O16   0   1
#> O17   0   0
#> O22   1   0
#> O25   0   0
#> O26   0   0
calc_specific_agreement(m)
#> [1] 0.5714286
calc_specific_agreement(m, category = 0)
#> [1] 0.8421053
```

The first result is the 0.571 from the first section. With
`category = 0`, the function gives specific agreement on absence
instead. Ana left 9 codes absent and Ben left 10, and they agree on 8,
so 2 × 8 / (9 + 10) = 0.842.

## References

Ekman, P., Friesen, W. V., & Hager, J. C. (2002). *Facial action coding
system: Investigator’s guide*. Research Nexus.
