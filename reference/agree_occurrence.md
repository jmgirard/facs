# Measure agreement between coders on FACS occurrence

Compares the codings of two or more coders on the same events, using
specific agreement on occurrence (see
[`calc_specific_agreement()`](https://jmgirard.github.io/facs/reference/calc_specific_agreement.md)).
Each coding is turned into a 0/1 matrix by
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
(`NA` for an event coded as `NA`, and for a code that a visibility code
such as 73 hides), and a code counts as agreed when coders both mark it
present. A coder's `NA` for a code in an event leaves that coder out of
the agreement on that code in that event.

## Usage

``` r
agree_occurrence(
  ...,
  scheme,
  event_names = NULL,
  coder_names = NULL,
  match_intensity = FALSE
)
```

## Arguments

- ...:

  Two or more objects created by
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md), one
  per coder, each holding the same events in the same order. Or two or
  more data frames of bins, one per coder, in the form
  [`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md)
  takes, such as the output of
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md).

- scheme:

  An object created by
  [`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md).
  Only the codes in `scheme$occurrence` are compared.

- event_names:

  Optional names for the events. For codings, defaults to `E1`, `E2`,
  and so on, with zeros added to keep the numbers the same width (`E01`
  to `E10` for ten events). For bins, defaults to each bin's time, as in
  `"[0, 0.5)"` or `"frame 10"`, after its ID and a space when the bins
  have an `id` column.

- coder_names:

  Optional names for the coders. Defaults to `C1`, `C2`, and so on,
  padded the same way.

- match_intensity:

  `TRUE` to count a code that coders scored at different intensity
  letters as a disagreement, or `FALSE` (the default) to compare
  occurrence only.

## Value

An object of class `facs_agree`: a list holding

- overall:

  The mean of `per_event`, leaving out events where it is `NaN`.

- per_event:

  Agreement on each event, across codes; `NaN` where it cannot be
  computed, as when no coder marked any code present or fewer than two
  coders coded the event.

- per_code:

  Agreement on each code, across events; `NA` where no coder marked the
  code.

- per_pair:

  Overall agreement for each pair of coders.

- drop_one:

  Overall agreement with each coder left out; `NA` when there are fewer
  than three coders.

- scheme:

  The scheme used.

- per_code_stats:

  A data frame with one row per code and statistic, for each code that
  at least one coder marked present, in the order of `scheme$occurrence`
  and then of `percent`, `bennett_s`, `scott_pi`, `krippendorff_alpha`,
  and `gwet_ac`. Its columns are `code` (integer), `statistic`,
  `estimate`, and `events` (integer), the number of events where two or
  more coders are not `NA` for the code. `estimate` is `NA` when
  `events` is 0, and `NaN` for a chance-adjusted statistic whose chance
  agreement is 1.

Printing it shows `overall`.
[`summary()`](https://rdrr.io/r/base/summary.html) prints the counts of
events, codes, and coders, and each agreement part, leaving out `NA`
values of `per_code` and showing `per_code_stats` with one row per code.

## Details

To compare binned codings, such as the output of
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
give each coder's data frame of bins instead of a coding. The bins are
matched by ID and time with
[`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md),
so the coders' events need not span the same bins. Each bin any coder
has becomes one event, and a coder without that bin is left out of it,
as with an `NA` coding.

With `match_intensity = TRUE`, a code in both `scheme$occurrence` and
`scheme$intensity` counts as agreed only when coders mark it present
with the same intensity letter, and a code given without a letter
matches only another without one. So `"12B"` against `"12C"`, or `"12"`
against `"12C"`, counts as a disagreement on 12: both coders' marks
count toward the total, and neither is matched. This is how the FACS
Investigator's Guide recalculated its agreement ratios with a difference
in intensity counted as a disagreement (Ekman, Friesen, & Hager, 2002,
p. 21). Codes outside `scheme$intensity` are compared on occurrence
alone. With three or more coders, a code in an event counts the pairs of
coders who marked it present at the same letter. See
[`agree_intensity()`](https://jmgirard.github.io/facs/reference/agree_intensity.md)
for agreement on the letters themselves.

The result also gives, for each code, percent agreement and four
statistics that adjust it for the agreement expected by chance:
Bennett's S, Scott's pi (Fleiss' kappa), Krippendorff's alpha, and
Gwet's AC1. Each event is a unit that each coder rates 0 (absent) or 1
(present), and a coder who is `NA` for the code in an event is missing
for that event. These are the statistics
[`agree_intensity()`](https://jmgirard.github.io/facs/reference/agree_intensity.md)
gives, with the same formulas for any number of coders with missing
ratings (see there), but with two levels in place of five and identity
weights, as irrCAC computes them (Gwet, 2026). Unlike specific
agreement, they count agreement on absence too. They always compare
occurrence, whatever `match_intensity` is.

## References

Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial action coding
system: Investigator's guide. Research Nexus.

Gwet, K. L. (2026). irrCAC: Computing chance-corrected agreement
coefficients (CAC) (R package version 1.4).
<https://CRAN.R-project.org/package=irrCAC>

## Examples

``` r
s <- scheme(list(occurrence = c(1, 2, 4, 5, 6, 12), intensity = numeric(),
  asymmetry = numeric()))
coder1 <- coding(c("1+2", "4", "12"))
coder2 <- coding(c("1+2", "4+5", "12"))
coder3 <- coding(c("1", "4", "6+12"))
ao <- agree_occurrence(coder1, coder2, coder3, scheme = s)
ao
#> [1] 0.7666667
summary(ao)
#> # Counts
#> Events = 3
#> Codes  = 6
#> Coders = 3
#> 
#> # Overall
#> 0.767
#> 
#> # Per Event
#>   E1   E2   E3 
#> 0.80 0.75 0.75 
#> 
#> # Per Code
#> O01 O02 O04 O05 O06 O12 
#> 1.0 0.5 1.0 0.0 0.0 1.0 
#> 
#> # Per Code Statistics
#>  code events percent bennett_s scott_pi krippendorff_alpha gwet_ac
#>     1      3   1.000     1.000    1.000              1.000   1.000
#>     2      3   0.778     0.556    0.357              0.429   0.660
#>     4      3   1.000     1.000    1.000              1.000   1.000
#>     5      3   0.778     0.556   -0.125              0.000   0.723
#>     6      3   0.778     0.556   -0.125              0.000   0.723
#>    12      3   1.000     1.000    1.000              1.000   1.000
#> 
#> # Per Pair
#> C1_C2 C1_C3 C2_C3 
#> 0.889 0.778 0.667 
#> 
#> # Drop One
#> drop_C1 drop_C2 drop_C3 
#>   0.667   0.778   0.889 
ao$per_code_stats
#>    code          statistic   estimate events
#> 1     1            percent  1.0000000      3
#> 2     1          bennett_s  1.0000000      3
#> 3     1           scott_pi  1.0000000      3
#> 4     1 krippendorff_alpha  1.0000000      3
#> 5     1            gwet_ac  1.0000000      3
#> 6     2            percent  0.7777778      3
#> 7     2          bennett_s  0.5555556      3
#> 8     2           scott_pi  0.3571429      3
#> 9     2 krippendorff_alpha  0.4285714      3
#> 10    2            gwet_ac  0.6603774      3
#> 11    4            percent  1.0000000      3
#> 12    4          bennett_s  1.0000000      3
#> 13    4           scott_pi  1.0000000      3
#> 14    4 krippendorff_alpha  1.0000000      3
#> 15    4            gwet_ac  1.0000000      3
#> 16    5            percent  0.7777778      3
#> 17    5          bennett_s  0.5555556      3
#> 18    5           scott_pi -0.1250000      3
#> 19    5 krippendorff_alpha  0.0000000      3
#> 20    5            gwet_ac  0.7230769      3
#> 21    6            percent  0.7777778      3
#> 22    6          bennett_s  0.5555556      3
#> 23    6           scott_pi -0.1250000      3
#> 24    6 krippendorff_alpha  0.0000000      3
#> 25    6            gwet_ac  0.7230769      3
#> 26   12            percent  1.0000000      3
#> 27   12          bennett_s  1.0000000      3
#> 28   12           scott_pi  1.0000000      3
#> 29   12 krippendorff_alpha  1.0000000      3
#> 30   12            gwet_ac  1.0000000      3

# Count a difference in intensity letter as a disagreement
s12 <- scheme(list(occurrence = c(1, 12), intensity = 12, asymmetry = 12))
agree_occurrence(coding("1+12B"), coding("1+12C"), scheme = s12)
#> [1] 1
agree_occurrence(coding("1+12B"), coding("1+12C"), scheme = s12,
  match_intensity = TRUE)
#> [1] 0.5

# Bins from coders whose events span different stretches
bins1 <- events_to_bins(
  data.frame(code = c("1+2", "12"), start = c(0, 1), stop = c(1, 2)),
  width = 0.5
)
bins2 <- events_to_bins(
  data.frame(code = c("1", "12"), start = c(0.5, 1), stop = c(1, 2.5)),
  width = 0.5
)
summary(agree_occurrence(bins1, bins2, scheme = s))
#> # Counts
#> Events = 5
#> Codes  = 6
#> Coders = 2
#> 
#> # Overall
#> 0.889
#> 
#> # Per Event
#> [0, 0.5) [0.5, 1) [1, 1.5) [1.5, 2) [2, 2.5) 
#>      NaN    0.667    1.000    1.000      NaN 
#> 
#> # Per Code
#> O01 O02 O12 
#>   1   0   1 
#> 
#> # Per Code Statistics
#>  code events percent bennett_s scott_pi krippendorff_alpha gwet_ac
#>     1      3   1.000     1.000    1.000              1e+00   1.000
#>     2      3   0.667     0.333    0.206             -4e-16   0.425
#>    12      3   1.000     1.000    1.000              1e+00   1.000
#> 
#> # Per Pair
#> C1_C2 
#> 0.889 
#> 
#> # Drop One
#> drop_C1 drop_C2 
#>      NA      NA 
```
