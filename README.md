
<!-- README.md is generated from README.Rmd. Please edit that file -->

# facs

<!-- badges: start -->

[![Lifecycle:
experimental](https://img.shields.io/badge/lifecycle-experimental-orange.svg)](https://lifecycle.r-lib.org/articles/stages.html#experimental)
[![R-CMD-check](https://github.com/jmgirard/facs/actions/workflows/R-CMD-check.yaml/badge.svg)](https://github.com/jmgirard/facs/actions/workflows/R-CMD-check.yaml)
[![Codecov test
coverage](https://codecov.io/gh/jmgirard/facs/graph/badge.svg)](https://app.codecov.io/gh/jmgirard/facs)
<!-- badges: end -->

facs is an R package for data coded with the 2002 edition of the Facial
Action Coding System (FACS; Ekman, Friesen, & Hager, 2002). FACS coders
describe a facial expression as a set of numbered codes, such as 12 for
the lip corner puller, and write them as a coding string such as
“1+2+L12C”. A letter before a code number can mark the side or asymmetry
of the action (L, left side only), and a letter after it gives the
intensity, from A (trace) to E (maximum).

The package reads and checks coding strings, records which codes a study
coded (a scheme), and turns codings into occurrence, intensity, and
asymmetry matrices for analysis. It also converts timed events, with
start and stop times or frames, to and from codings in temporal bins
such as video frames, describes how often codes occur and occur
together, measures agreement between coders on which codes were present
and on their intensity and timing, and compares codings to 586 emotion
configurations from five published sources.

## Installation

You can install the development version of facs from
[GitHub](https://github.com/) with:

``` r
# install.packages("pak")
pak::pak("jmgirard/facs")
```

## Example

Each coding string describes one event. `coding()` cleans up the strings
(removing spaces, capitalizing letters, and sorting codes by number) and
checks that they are valid, and a scheme lists which codes were coded
for occurrence, intensity, and asymmetry. `occurrence()` then gives one
row per event and one column per code, with 1 if the code is present, 0
if not, and `NA` where that cannot be known.

``` r
library("facs")

x <- coding(c(" 12B+ 1 +L2", "6+12C+25"))
x
#> <facs_coding[2]>
#> [1] 1+L2+12B 6+12C+25

my_scheme <- scheme(
  list(
    occurrence = c(1, 2, 6, 12, 25),
    intensity  = c(6, 12),
    asymmetry  = c(2, 12)
  )
)

occurrence(x, my_scheme)
#>   O01 O02 O06 O12 O25
#> 1   1   1   0   1   0
#> 2   0   0   1   1   1
```

`intensity()` and `asymmetry()` give the other two matrices from the
same scheme.

For a longer tour, see the [Get
started](https://jmgirard.github.io/facs/articles/facs.html) vignette.
The [function reference](https://jmgirard.github.io/facs/reference/)
lists every function and dataset in the package.

## References

Ekman, P., Friesen, W. V., & Hager, J. C. (2002). *Facial action coding
system: The manual*. Research Nexus.
