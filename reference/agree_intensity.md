# Measure agreement between coders on FACS intensity

Compares the intensity letters (A to E) that two or more coders gave to
the same codes in the same events. For each code in `scheme$intensity`,
the units rated are the events where two or more coders scored the code
with a letter, and only those coders' letters are compared. A coder who
did not score the code in an event, or scored it without a letter, is
missing for that event, as is a coder whose coding is `NA` or hides the
code with a visibility code such as 73 (see
[`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md)).
So intensity agreement is kept apart from agreement on whether the code
occurred, which
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
measures.

## Usage

``` r
agree_intensity(
  ...,
  scheme,
  weights = c("identity", "linear", "quadratic"),
  coder_names = NULL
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
  [`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md),
  with at least one code in `scheme$intensity`. Only those codes are
  compared.

- weights:

  The weights the four chance-adjusted statistics give to pairs of
  letters: `"identity"` (the default) for credit only when the letters
  match, or `"linear"` or `"quadratic"` for partial credit when they are
  close. `exact` and `within_one` do not change with `weights`.

- coder_names:

  Optional names for the coders' columns when bins are given, passed to
  [`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md).
  They do not appear in the result.

## Value

A data frame with one row per code and statistic, for each code in
`scheme$intensity` that at least one coder scored, in the order of
`scheme$intensity` and then of the six statistics above. Its columns are
`code` (integer), the code number; `statistic`, the statistic's name;
`estimate`, its value; and `events` (integer), the number of events
where two or more coders scored the code with a letter. `estimate` is
`NA` when `events` is 0, and `NaN` for a chance-adjusted statistic whose
chance agreement is 1, as when every coder gave every event the same
letter.

## Details

Six statistics are given for each code:

- `exact`: for each event, the share of its pairs of coders who gave the
  same letter, averaged over events. With two coders, this is the share
  of events where the letters match, the measure the FACS Investigator's
  Guide reported for intensity (Ekman, Friesen, & Hager, 2002, p. 21).

- `within_one`: the same, for letters at most one level apart, as A and
  B are.

- `bennett_s`, `scott_pi`, `krippendorff_alpha`, and `gwet_ac`:
  Bennett's S, Scott's pi (Fleiss' kappa), Krippendorff's alpha, and
  Gwet's AC (AC1 with identity weights, AC2 with others), which adjust
  agreement for the agreement expected by chance.

All six use Gwet's formulas for any number of coders with missing
ratings, as his irrCAC package computes them (Gwet, 2026). For unit
\\i\\, let \\r\_{ik}\\ be the number of coders who gave it letter \\k\\,
\\r_i\\ the number who gave it any letter, and \\r^\*\_{ik} = \sum_l
w\_{kl} r\_{il}\\, where \\w\_{kl}\\ is the weight for letters \\k\\ and
\\l\\. Observed agreement, over the \\n'\\ units, is \$\$p_a =
\frac{1}{n'} \sum\_{i=1}^{n'} \sum\_{k=1}^{q} \frac{r\_{ik}(r^\*\_{ik} -
1)}{r_i(r_i - 1)}\$\$ `exact` is \\p_a\\ with identity weights, and
`within_one` is \\p_a\\ with a weight of 1 for letters at most one level
apart and 0 otherwise. Each of the four chance-adjusted statistics is
\\(p_a - p_e) / (1 - p_e)\\, using \\p_a\\ with `weights`, and differs
in its chance agreement \\p_e\\. With \\\pi_k\\ the mean of \\r\_{ik} /
r_i\\ over the events where at least one coder gave a letter, including
those where only one did, \\T_w = \sum\_{k,l} w\_{kl}\\, and \\q = 5\\:

- Bennett's S: \\p_e = T_w / q^2\\.

- Scott's pi: \\p_e = \sum\_{k,l} w\_{kl} \pi_k \pi_l\\.

- Gwet's AC: \\p_e = \frac{T_w}{q(q - 1)} \sum_k \pi_k (1 - \pi_k)\\.

- Krippendorff's alpha uses only the \\n'\\ units. With \\\bar r\\ the
  mean of their \\r_i\\, it takes \\p'\_a\\ as \\p_a\\ with \\\bar r
  (r_i - 1)\\ in place of \\r_i (r_i - 1)\\, uses \\p_a = p'\_a (1 -
  \varepsilon) + \varepsilon\\ with \\\varepsilon = 1 / (n' \bar r)\\,
  and \\p_e = \sum\_{k,l} w\_{kl} \pi_k \pi_l\\ with \\\pi_k\\ the mean
  of \\r\_{ik} / \bar r\\ over the \\n'\\ units.

The five letters A to E are always the \\q = 5\\ levels, whichever of
them the coders used. Linear weights are \\1 - \|k - l\| / 4\\ and
quadratic weights \\1 - (k - l)^2 / 16\\, with A to E numbered 1 to 5.

To compare binned codings, such as the output of
[`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
give each coder's data frame of bins instead of a coding, as with
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md).
Each bin is then an event.

## References

Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial action coding
system: Investigator's guide. Research Nexus.

Gwet, K. L. (2026). irrCAC: Computing chance-corrected agreement
coefficients (CAC) (R package version 1.4).
<https://CRAN.R-project.org/package=irrCAC>

## See also

[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
for agreement on occurrence, and its `match_intensity` argument to count
a difference in letter as a disagreement there.

## Examples

``` r
s <- scheme(list(occurrence = c(6, 12), intensity = c(6, 12),
  asymmetry = numeric()))
coder1 <- coding(c("6B+12C", "12A", "6A+12B", "12D"))
coder2 <- coding(c("6B+12D", "12A", "12B", "12D"))
coder3 <- coding(c("6C+12C", "1", "6A+12C", "12E"))
agree_intensity(coder1, coder2, coder3, scheme = s)
#>    code          statistic  estimate events
#> 1     6              exact 0.6666667      2
#> 2     6         within_one 1.0000000      2
#> 3     6          bennett_s 0.5833333      2
#> 4     6           scott_pi 0.4545455      2
#> 5     6 krippendorff_alpha 0.5000000      2
#> 6     6            gwet_ac 0.6065574      2
#> 7    12              exact 0.5000000      4
#> 8    12         within_one 1.0000000      4
#> 9    12          bennett_s 0.3750000      4
#> 10   12           scott_pi 0.3571429      4
#> 11   12 krippendorff_alpha 0.3617021      4
#> 12   12            gwet_ac 0.3793103      4
agree_intensity(coder1, coder2, coder3, scheme = s, weights = "quadratic")
#>    code          statistic  estimate events
#> 1     6              exact 0.6666667      2
#> 2     6         within_one 1.0000000      2
#> 3     6          bennett_s 0.9166667      2
#> 4     6           scott_pi 0.7000000      2
#> 5     6 krippendorff_alpha 0.7142857      2
#> 6     6            gwet_ac 0.9512195      2
#> 7    12              exact 0.5000000      4
#> 8    12         within_one 1.0000000      4
#> 9    12          bennett_s 0.8750000      4
#> 10   12           scott_pi 0.8518519      4
#> 11   12 krippendorff_alpha 0.8387097      4
#> 12   12            gwet_ac 0.8846154      4
```
