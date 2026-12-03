# Agreement between coders

When two or more coders code the same events, you need to know how often
they agree on which codes were present.
[`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
measures this with specific agreement, the same ratio the FACS
Investigator’s Guide used in its reliability study (Ekman, Friesen, &
Hager, 2002). This article explains what specific agreement is, how
[`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
applies it to several events, to three or more coders, to missing
codings, and to bins, what chance-adjusted statistics it gives for each
code, and how to read each part of its result. Later sections cover
agreement on intensity, with
[`agree_intensity()`](https://jmgirard.github.io/facs/reference/agree_intensity.md),
and on when an action starts and stops, with
[`agree_timing()`](https://jmgirard.github.io/facs/reference/agree_timing.md).
The article does not cover agreement on asymmetry. It expands on the
“Agreement between coders” section of the [Get
started](https://jmgirard.github.io/facs/articles/facs.md) article, and
it assumes you know coding strings, schemes, and
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
from there.

``` r

library(facs)
```

## Specific agreement

Every example up to the section on matching intensity letters uses one
scheme, which covers 13 AUs for occurrence:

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

agree_occurrence(coding("1+5+7+22"), coding("1+7+16"), scheme = my_scheme)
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
the agreement coders would reach by chance, as Cohen’s kappa does. For
each code,
[`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
also gives statistics that count agreement on absence and correct for
chance, as a later section shows.

Because only marked codes count, a disagreement lowers agreement more in
an event with few codes than in one with many (p. 18). In each of these
two events, each coder marked one code that the other did not:

``` r

agree_occurrence(coding("1+2"), coding("1+4"), scheme = my_scheme)
#> [1] 0.5
agree_occurrence(coding("1+2+4+5+6"), coding("1+2+4+5+7"), scheme = my_scheme)
#> [1] 0.8
```

The first pair agrees on 1 code out of 2 + 2 = 4, so 2 × 1 / 4 = 0.5.
The second agrees on 4 codes out of 5 + 5 = 10, so 2 × 4 / 10 = 0.8.
These match the values the Guide gives for an event with one agreement
and an event with four.

## Several events

With more than one event, give
[`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
each coder’s codings of the same events in the same order. Codings of
different lengths are an error. Here two coders coded five events:

``` r

coder1 <- coding(c("1+2+5", "6+12", "12+25", "0", "4+7"))
coder2 <- coding(c("1+2", "6+12+25", "12+25", "0", "4+17"))
ao <- agree_occurrence(coder1, coder2, scheme = my_scheme)
ao
#> [1] 0.775
```

Printing the result shows the overall agreement, which is the mean of
the agreement on each event. The result holds those values as
`per_event`:

``` r

ao$per_event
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

agree_occurrence(coding("0"), coding("0"), scheme = scheme_all_o)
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

ao$per_code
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

## Chance-adjusted agreement on each code

Specific agreement gives no credit for agreeing that a code was absent,
and it makes no correction for chance, as the first section explains.
The result also holds, as `per_code_stats`, five statistics for each
code that count agreement on absence, and four of them correct for
chance. It has one row per code and statistic, for each code in the
scheme that at least one coder marked. Here are the rows for codes 5 and
25:

``` r

ao$per_code_stats[ao$per_code_stats$code %in% c(5, 25), ]
#>    code          statistic   estimate events
#> 16    5            percent  0.8000000      5
#> 17    5          bennett_s  0.6000000      5
#> 18    5           scott_pi -0.1111111      5
#> 19    5 krippendorff_alpha  0.0000000      5
#> 20    5            gwet_ac  0.7560976      5
#> 41   25            percent  0.8000000      5
#> 42   25          bennett_s  0.6000000      5
#> 43   25           scott_pi  0.5238095      5
#> 44   25 krippendorff_alpha  0.5714286      5
#> 45   25            gwet_ac  0.6551724      5
```

Each event is a unit that each coder rates 0 (absent) or 1 (present). A
coder who is `NA` for the code in an event, from an `NA` coding, a code
hidden by a visibility code, or a missing bin, is left out of that
event, and `events` is the number of events with two or more coders left
in. Here both coders coded all five events, so every code has 5 events.
That includes E4, which both coders coded 0: specific agreement leaves
it out, but here it counts as an event where the coders agree that each
code was absent. Codes that no coder marked, such as 15, have no rows,
and `estimate` is `NA` for a code with no events.

`percent` is the share of events in which the coders agree, on present
or absent. With three or more coders, each event gives the share of its
pairs of coders who agree, and `percent` is the mean of these. Code 5
was marked only by the first coder, in E1, so the coders agree in 4 of 5
events, and `percent` is 0.8, while its specific agreement was 0. The
other four are the chance-adjusted statistics from the section on
agreement on intensity, with two levels, present and absent, in place of
five letters: Bennett’s S, Scott’s pi (which is Fleiss’ kappa),
Krippendorff’s alpha, and Gwet’s AC1 (the column `gwet_ac`). Each is
(observed − chance) / (1 − chance). Bennett’s S counts present and
absent as equally likely, so chance agreement is 1 / 2, and for code 5 S
is (0.8 − 0.5) / (1 − 0.5) = 0.6. Scott’s pi takes the share of ratings
that were present, here 1 of 10, or 0.1. (With missing codings, it takes
each event’s share and averages them over the events.) Its chance
agreement is 0.1² + 0.9² = 0.82, so pi is (0.8 − 0.82) / (1 − 0.82) =
−0.111. It is below zero because, for a code this rare, 82% agreement is
what chance alone would give. Krippendorff’s alpha uses the same chance
agreement here but adds a correction for small samples to observed
agreement, which raises it to 0.82 as well, so alpha is 0. (With missing
codings, alpha uses only the events that two or more coders coded, while
Scott’s pi and Gwet’s AC also count the events that one coder coded.)
Gwet’s AC1 takes chance agreement as 2 × 0.1 × 0.9 = 0.18, so AC1 is
(0.8 − 0.18) / (1 − 0.18) = 0.756.

So the statistics can disagree for a rare code. Codes 5, 7, and 17 each
have percent agreement of 0.8 and AC1 of 0.756, but pi of −0.111.
Scott’s pi and Krippendorff’s alpha fall when a code is rare, even when
percent agreement is high, and AC1 does not. Code 25 was marked in 3 of
the 10 ratings (by the first coder in E3 and by the second in E2 and
E3), so with the same percent agreement as code 5, its pi is 0.524.
[`?agree_intensity`](https://jmgirard.github.io/facs/reference/agree_intensity.md)
gives the formulas, which match the values irrCAC gives (Gwet, 2026). A
chance-adjusted statistic is `NaN` when its chance agreement is 1, as
for Scott’s pi when every coder marked a code in every event. These
statistics always compare present and absent, whatever `match_intensity`
is, and
[`agree_intensity()`](https://jmgirard.github.io/facs/reference/agree_intensity.md)
covers the letters. As in
[`agree_intensity()`](https://jmgirard.github.io/facs/reference/agree_intensity.md),
there is no row that pools the codes.

## Reading the summary

Printing the result shows only the overall agreement.
[`summary()`](https://rdrr.io/r/base/summary.html) prints all of it:

``` r

summary(ao)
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
#> # Per Code Statistics
#>  code events percent bennett_s scott_pi krippendorff_alpha gwet_ac
#>     1      5     1.0       1.0    1.000              1.000   1.000
#>     2      5     1.0       1.0    1.000              1.000   1.000
#>     4      5     1.0       1.0    1.000              1.000   1.000
#>     5      5     0.8       0.6   -0.111              0.000   0.756
#>     6      5     1.0       1.0    1.000              1.000   1.000
#>     7      5     0.8       0.6   -0.111              0.000   0.756
#>    12      5     1.0       1.0    1.000              1.000   1.000
#>    17      5     0.8       0.6   -0.111              0.000   0.756
#>    25      5     0.8       0.6    0.524              0.571   0.655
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
marked, so it lists 9 of the 13 codes. “# Per Code Statistics” is
`per_code_stats` for the same 9 codes, with one row per code and one
column per statistic.

“# Per Pair” and “# Drop One” are for studies with three or more coders,
as the next section shows. With two coders, the one pair’s agreement is
the overall agreement, and “# Drop One” is `NA`, because leaving out one
coder leaves nobody to compare with.

[`summary()`](https://rdrr.io/r/base/summary.html) shortens the numbers
it prints: the overall agreement to 3 decimal places and the other
values to 3 significant digits. You can change this with `digits`. The
result is a list, so to use a value in your own code, take it with `$`,
as in `ao$overall` or `ao$per_code`.

## Three or more coders

Give
[`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
one set of codings per coder. Here a third coder codes the same five
events, and `coder_names` names the coders (without it, they are `C1`,
`C2`, and `C3`):

``` r

coder3 <- coding(c("1+2+5", "12", "12+25", "0", "4+7+17"))
ao3 <- agree_occurrence(
  coder1, coder2, coder3,
  scheme = my_scheme,
  coder_names = c("Ana", "Ben", "Cal")
)
summary(ao3)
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
#> # Per Code Statistics
#>  code events percent bennett_s scott_pi krippendorff_alpha gwet_ac
#>     1      5   1.000     1.000    1.000              1.000   1.000
#>     2      5   1.000     1.000    1.000              1.000   1.000
#>     4      5   1.000     1.000    1.000              1.000   1.000
#>     5      5   0.867     0.733    0.423              0.462   0.827
#>     6      5   0.867     0.733    0.423              0.462   0.827
#>     7      5   0.867     0.733    0.423              0.462   0.827
#>    12      5   1.000     1.000    1.000              1.000   1.000
#>    17      5   0.867     0.733    0.423              0.462   0.827
#>    25      5   0.867     0.733    0.659              0.682   0.781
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

mean(ao3$per_pair)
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

summary(agree_occurrence(d1, d2, scheme = my_scheme))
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
#> # Per Code Statistics
#>  code events percent bennett_s scott_pi krippendorff_alpha gwet_ac
#>     1      2       1         1      1.0                  1   1.000
#>     2      2       1         1      1.0                  1   1.000
#>     6      2       1         1      1.0                  1   1.000
#>    12      1       1         1      NaN                NaN   1.000
#>    25      1       0        -1     -2.6                  0  -0.385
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
[`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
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

[`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
calls
[`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md)
itself, so the coders’ events need not span the same bins. Each bin any
coder has becomes one event, and a coder without that bin is left out of
it, as with an `NA` coding. A bin that
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
leaves `NA`, for a stretch the coder did not code, leaves that coder out
in the same way:

``` r

summary(agree_occurrence(bins1, bins2, scheme = my_scheme))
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
#> # Per Code Statistics
#>  code events percent bennett_s scott_pi krippendorff_alpha gwet_ac
#>     6      5     0.6       0.2    0.183              0.250   0.216
#>    12      5     1.0       1.0    1.000              1.000   1.000
#>    25      5     0.6       0.2   -0.633             -0.125   0.470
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
[`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
on each video’s bins in turn.

## Matching intensity letters

FACS scores the intensity of some codes with a letter from A to E, as in
12B. By default,
[`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
compares occurrence only, so a coder who scored 12B and one who scored
12C agree on 12. To count a difference in intensity letter as a
disagreement, set `match_intensity = TRUE`. This works on the codes in
both the scheme’s occurrence and intensity vectors, and the intensity
vector is empty in `my_scheme`. This scheme adds 6, 12, and 25 for
intensity:

``` r

int_scheme <- scheme(
  list(
    occurrence = c(1, 2, 4, 5, 6, 7, 12, 15, 16, 17, 22, 25, 26),
    intensity  = c(6, 12, 25),
    asymmetry  = numeric()
  )
)
```

Here two coders coded six events:

``` r

i1 <- coding(c("6B+12C", "6C+12D", "12B", "12A+25", "6+12B", "12C"))
i2 <- coding(c("6B+12B", "6C+12D", "12B", "12A+25B", "12B", "12E"))
ao_occ <- agree_occurrence(i1, i2, scheme = int_scheme)
ao_int <- agree_occurrence(
  i1, i2,
  scheme = int_scheme,
  match_intensity = TRUE
)
ao_occ$per_event
#>        E1        E2        E3        E4        E5        E6 
#> 1.0000000 1.0000000 1.0000000 1.0000000 0.6666667 1.0000000
ao_int$per_event
#>        E1        E2        E3        E4        E5        E6 
#> 0.5000000 1.0000000 1.0000000 0.5000000 0.6666667 0.0000000
```

With `match_intensity = TRUE`, a code in both the occurrence and the
intensity vectors counts as agreed only when both coders marked it
present with the same letter. A code scored without a letter matches
only another without one. So 12C against 12B, or 25 against 25B, counts
as a disagreement: both coders’ marks count toward the total, and
neither is matched. In E1, the coders agree on 6B but not on 12, so they
agree on 1 code out of 2 + 2 = 4, and E1 is 2 × 1 / 4 = 0.5 in place
of 1. E4 is 0.5 for the same reason, with 25 in place of 12. In E6, the
only code is 12, scored C by one coder and E by the other, so E6 is 2 ×
0 / 2 = 0. E5 does not change: the first coder scored 6 and the second
did not, which is a disagreement either way. Codes outside the intensity
vector are compared on occurrence alone. `per_code`, `per_pair`, and
`drop_one` change in the same way, so code 12’s agreement falls from 1
to 0.667 and code 25’s from 1 to 0.

The overall agreement falls from (1 + 1 + 1 + 1 + 0.667 + 1) / 6 = 0.944
to (0.5 + 1 + 1 + 0.5 + 0.667 + 0) / 6 = 0.611:

``` r

ao_occ$overall
#> [1] 0.9444444
ao_int$overall
#> [1] 0.6111111
```

The Investigator’s Guide recalculated its agreement ratios in this way,
with a difference in intensity counted as a total disagreement.
Comparing each of six coders with the experts’ scoring across 34 events,
the mean ratio was 0.778, against 0.822 when intensity was ignored
(Ekman, Friesen, & Hager, 2002, p. 21).

With three or more coders, the checks from the section on three or more
coders work the same way: a check is matched only when the other coder
marked the code with the same letter.

## Agreement on intensity

`match_intensity` puts occurrence and intensity into one number.
[`agree_intensity()`](https://jmgirard.github.io/facs/reference/agree_intensity.md)
measures agreement on the letters alone. For each code in the scheme’s
intensity vector, it looks at the events where two or more coders scored
the code with a letter, and it compares only those coders’ letters. A
coder is left out of an event for a code when they did not score the
code, scored it without a letter, have an `NA` coding, or hide the code
with a visibility code. So coders who disagree on whether a code
occurred do not lower agreement on its intensity. Here are the same two
coders:

``` r

agree_intensity(i1, i2, scheme = int_scheme)
#>    code          statistic  estimate events
#> 1     6              exact 1.0000000      2
#> 2     6         within_one 1.0000000      2
#> 3     6          bennett_s 1.0000000      2
#> 4     6           scott_pi 1.0000000      2
#> 5     6 krippendorff_alpha 1.0000000      2
#> 6     6            gwet_ac 1.0000000      2
#> 7    12              exact 0.6666667      6
#> 8    12         within_one 0.8333333      6
#> 9    12          bennett_s 0.5833333      6
#> 10   12           scott_pi 0.5471698      6
#> 11   12 krippendorff_alpha 0.5849057      6
#> 12   12            gwet_ac 0.5914894      6
#> 13   25              exact        NA      0
#> 14   25         within_one        NA      0
#> 15   25          bennett_s        NA      0
#> 16   25           scott_pi        NA      0
#> 17   25 krippendorff_alpha        NA      0
#> 18   25            gwet_ac        NA      0
```

The result has one row per code and statistic, for each code in the
intensity vector that at least one coder scored. `events` is the number
of events compared. Both coders gave 12 a letter in all six events. Code
6 has 2 events, E1 and E2: in E5 the first coder scored 6 without a
letter and the second did not score it. Code 25 has none, since only the
second coder gave it a letter, in E4, so its estimates are `NA`.

`exact` is the share of events where the letters match. For code 12, the
letters match in E2 to E5 and differ in E1 (C and B) and E6 (C and E),
so `exact` is 4 / 6 = 0.667. This is the measure the Guide reported for
intensity, where coders gave the same letter 55% of the time (p. 21).
`within_one` is the share of events where the letters are at most one
level apart, as C and B are. Only E6 is further apart, so `within_one`
is 5 / 6 = 0.833. With three or more coders, each event gives the share
of its pairs of coders who gave the same letter, or letters at most one
level apart, and `exact` and `within_one` are the means of these over
the events.

The other four statistics adjust for the agreement coders would reach by
chance: Bennett’s S, Scott’s pi (which is Fleiss’ kappa), Krippendorff’s
alpha, and Gwet’s AC1. Each is (observed − chance) / (1 − chance), and
they differ in how they estimate chance agreement. Bennett’s S counts
each of the five letters as equally likely, so chance agreement is 1 / 5
= 0.2, and for code 12 it is (0.667 − 0.2) / (1 − 0.2) = 0.583. The
other three estimate chance agreement from how often the coders used
each letter. Scott’s pi and Gwet’s AC also count the letters in events
where only one coder gave one, as irrCAC does.
[`?agree_intensity`](https://jmgirard.github.io/facs/reference/agree_intensity.md)
gives the formulas. All six statistics use Gwet’s formulas for any
number of coders with missing ratings, and they match the values his
irrCAC package gives (Gwet, 2026).

By default, the chance-adjusted statistics give credit only when the
letters match. `weights = "linear"` or `"quadratic"` also gives partial
credit when they are close. With A to E numbered 1 to 5, linear weights
give 1 − \|k − l\| / 4 for letters k and l, so C against B earns 0.75
and C against E earns 0.5. Quadratic weights give 1 − (k − l)² / 16. The
five letters are always the five levels, whichever ones the coders used.

``` r

agree_intensity(i1, i2, scheme = int_scheme, weights = "linear")
#>    code          statistic  estimate events
#> 1     6              exact 1.0000000      2
#> 2     6         within_one 1.0000000      2
#> 3     6          bennett_s 1.0000000      2
#> 4     6           scott_pi 1.0000000      2
#> 5     6 krippendorff_alpha 1.0000000      2
#> 6     6            gwet_ac 1.0000000      2
#> 7    12              exact 0.6666667      6
#> 8    12         within_one 0.8333333      6
#> 9    12          bennett_s 0.6875000      6
#> 10   12           scott_pi 0.6129032      6
#> 11   12 krippendorff_alpha 0.6451613      6
#> 12   12            gwet_ac 0.7209302      6
#> 13   25              exact        NA      0
#> 14   25         within_one        NA      0
#> 15   25          bennett_s        NA      0
#> 16   25           scott_pi        NA      0
#> 17   25 krippendorff_alpha        NA      0
#> 18   25            gwet_ac        NA      0
```

`exact` and `within_one` do not change. For code 12, observed agreement
is now (0.75 + 1 + 1 + 1 + 1 + 0.5) / 6 = 0.875. Chance agreement for
Bennett’s S rises too, to 0.6, since close letters also earn credit by
chance, so S is (0.875 − 0.6) / (1 − 0.6) = 0.688. With weights other
than identity, `gwet_ac` is Gwet’s AC2, his name for the statistic with
weights.

A chance-adjusted statistic is `NaN` when its chance agreement is 1, as
when every coder gave every event the same letter. The result gives each
code on its own and has no row that pools the codes.
[`agree_intensity()`](https://jmgirard.github.io/facs/reference/agree_intensity.md)
also takes each coder’s data frame of bins, as
[`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
does, and then each bin is an event.

## Agreement on timing

[`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
on bins measures whether coders agree on which codes are present at each
moment.
[`agree_timing()`](https://jmgirard.github.io/facs/reference/agree_timing.md)
asks how often two coders placed an event’s start (onset) and end
(offset) at the same time, within a tolerance you choose, and counts an
event that only one of them scored as a disagreement. Give it each
coder’s timed events as data frames with the columns `code`, `start`,
and `stop`, and optionally `id`, as
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
takes them. Here the first coder scored 6+12 from 1 to 3 seconds and 12
from 5 to 6. The second scored 12 from 1.05 to 3.4, 6 from 1.3 to 2.95,
12 from 5.6 to 6.05, and 12 again from 8 to 8.5:

``` r

t1 <- data.frame(code = c("6+12", "12"), start = c(1, 5), stop = c(3, 6))
t2 <- data.frame(
  code  = c("12", "6", "12", "12"),
  start = c(1.05, 1.3, 5.6, 8),
  stop  = c(3.4, 2.95, 6.05, 8.5)
)
at <- agree_timing(t1, t2, scheme = my_scheme, tolerance = c(0.1, 0.5))
at
#>   coder1 coder2 code tolerance events paired     onset    offset      both
#> 1     C1     C2    6       0.1      1      1 0.0000000 1.0000000 0.0000000
#> 2     C1     C2    6       0.5      1      1 1.0000000 1.0000000 1.0000000
#> 3     C1     C2   12       0.1      3      2 0.3333333 0.3333333 0.0000000
#> 4     C1     C2   12       0.5      3      2 0.3333333 0.6666667 0.3333333
```

A row coded 6+12 is an event of 6 and an event of 12 with the same
times, so the first coder has one event of 6 and two of 12. Only codes
in the scheme’s occurrence vector are compared. For each pair of coders,
[`agree_timing()`](https://jmgirard.github.io/facs/reference/agree_timing.md)
pairs each event with at most one event of the other coder: one with the
same code number, ignoring a prefix such as L and any intensity letter,
and the same ID, that overlaps it in time. When an event could pair with
more than one, the events that overlap the longest are paired first. An
event left unpaired counts as one the other coder missed, even when it
overlaps an event the other coder scored that was paired with a longer
overlap, as when one coder scored an action as one event and the other
split it in two.

Here the two events of 6 pair, and so do the coders’ first 12s and their
second 12s. The second coder’s 12 from 8 to 8.5 overlaps nothing, so it
is unpaired. `events` counts a pair once and each unpaired event once,
so code 12 has 3 events, and `paired` counts the 2 pairs.

The onset of a pair agrees within a tolerance when the two starts differ
by no more than it, and the offset agrees when the two stops do.
`onset`, `offset`, and `both` are shares of `events`. For code 12 with a
tolerance of 0.5, the first pair’s starts differ by 0.05 and their stops
by 0.4, so both agree. The second pair’s starts differ by 0.6 and their
stops by 0.05, so only the offset agrees. The unpaired event agrees on
nothing. So `onset` is 1 / 3 = 0.333, `offset` is 2 / 3 = 0.667, and
`both` is 1 / 3 = 0.333. With a tolerance of 0.1, the first pair’s
offset no longer agrees, so `offset` falls to 1 / 3 and `both` to 0. For
code 6, the starts differ by 0.3 and the stops by 0.05, so only the
offset agrees within 0.1, and both agree within 0.5.

Because an event only one coder scored counts against agreement, these
shares follow the way the Guide reported agreement on locating events
(pp. 23–24, Table 2-4). It gave the percent of events whose start agreed
within 1/10 and 1/2 second, whose end agreed within 1/10 and 1/2 second,
and whose start and end both agreed within 1 and 2 seconds, out of all
the events the coders scored, including events only one of them saw.
With times in seconds, `tolerance = c(0.1, 0.5, 1, 2)` gives all four
windows.

`tolerance` has no default, since it is in the same unit as `start` and
`stop`. With `time = "continuous"`, the default, times are numbers in
any unit, an event covers its start up to but not including its stop,
and events that only touch do not overlap. With `time = "frames"`, times
are whole frame numbers, the start and stop frames are both part of the
event, and events that share a frame overlap. In frames of video at 30
frames per second, a tolerance of 3 is 1/10 second. With three or more
coders, each pair of coders gets its own rows, named in `coder1` and
`coder2`.

The result gives each code on its own. To get one share across codes,
weight each code’s share by its number of events:

``` r

at05 <- at[at$tolerance == 0.5, ]
sum(at05$both * at05$events) / sum(at05$events)
#> [1] 0.5
```

Code 6 has 1 event with `both` at 1, and code 12 has 3 events with
`both` at 0.333, so the pooled share is (1 × 1 + 0.333 × 3) / 4 = 0.5.

## Specific agreement on your own matrix

By default,
[`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
gives the same values as
[`calc_specific_agreement()`](https://jmgirard.github.io/facs/reference/calc_specific_agreement.md)
on occurrence matrices. You can use
[`calc_specific_agreement()`](https://jmgirard.github.io/facs/reference/calc_specific_agreement.md)
on any matrix with one row per thing coded (such as a code or an event)
and one column per coder, with `NA` for a thing a coder did not code. By
default it measures agreement on the value 1, which in an occurrence
matrix means present. Here the rows are the codes from the
Investigator’s Guide example:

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

Gwet, K. L. (2026). *irrCAC: Computing chance-corrected agreement
coefficients (CAC)* (R package version 1.4).
<https://CRAN.R-project.org/package=irrCAC>
