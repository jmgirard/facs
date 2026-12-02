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
agree_description(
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

Printing it shows `overall`.
[`summary()`](https://rdrr.io/r/base/summary.html) prints the counts of
events, codes, and coders, and each agreement part, leaving out `NA`
values of `per_code`.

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

## References

Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial action coding
system: Investigator's guide. Research Nexus.

## Examples

``` r
s <- scheme(list(occurrence = c(1, 2, 4, 5, 6, 12), intensity = numeric(),
  asymmetry = numeric()))
coder1 <- coding(c("1+2", "4", "12"))
coder2 <- coding(c("1+2", "4+5", "12"))
coder3 <- coding(c("1", "4", "6+12"))
ad <- agree_description(coder1, coder2, coder3, scheme = s)
ad
#> [1] 0.7666667
summary(ad)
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
#> # Per Pair
#> C1_C2 C1_C3 C2_C3 
#> 0.889 0.778 0.667 
#> 
#> # Drop One
#> drop_C1 drop_C2 drop_C3 
#>   0.667   0.778   0.889 

# Count a difference in intensity letter as a disagreement
s12 <- scheme(list(occurrence = c(1, 12), intensity = 12, asymmetry = 12))
agree_description(coding("1+12B"), coding("1+12C"), scheme = s12)
#> [1] 1
agree_description(coding("1+12B"), coding("1+12C"), scheme = s12,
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
summary(agree_description(bins1, bins2, scheme = s))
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
#> # Per Pair
#> C1_C2 
#> 0.889 
#> 
#> # Drop One
#> drop_C1 drop_C2 
#>      NA      NA 
```
