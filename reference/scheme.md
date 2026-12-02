# Create a FACS coding scheme

A coding scheme says which FACS codes were coded and in which ways: for
occurrence (present or absent), for intensity (letters A to E), and for
asymmetry (prefix letters such as L and R). Functions such as
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
and
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
use it to know which codes to report. Ready-made schemes are listed in
[scheme_full](https://jmgirard.github.io/facs/reference/scheme_full.md).

## Usage

``` r
scheme(x = list())
```

## Arguments

- x:

  A list with three numeric vectors, `occurrence`, `intensity`, and
  `asymmetry`, each giving the code numbers coded in that way. A vector
  may be empty, as in
  [`numeric()`](https://rdrr.io/r/base/numeric.html). Codes not in
  [facs_codes](https://jmgirard.github.io/facs/reference/facs_codes.md)
  give a warning.

## Value

A list of class `facs_scheme`.

## Examples

``` r
my_scheme <- scheme(list(
  occurrence = c(1, 2, 4, 6, 12),
  intensity = c(6, 12),
  asymmetry = 12
))
my_scheme
#> A scheme object from the {facs} package:
#>   Occurrence Coded = [1, 2, 4, 6, 12]
#>   Intensity Coded =  [6, 12]
#>   Asymmetry Coded =  [12]
summary(my_scheme)
#>  code occurrence intensity asymmetry
#>     1       TRUE     FALSE     FALSE
#>     2       TRUE     FALSE     FALSE
#>     4       TRUE     FALSE     FALSE
#>     6       TRUE      TRUE     FALSE
#>    12       TRUE      TRUE      TRUE
```
