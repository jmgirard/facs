# Pairs of mutually exclusive FACS codes

Pairs of codes that cannot both appear in one coding.
[`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
refuses a coding that contains both codes in a row, or sets it to `NA`
when `error = FALSE`. Codes are matched as written, so a code given with
a letter (such as `7E`) matches only that exact code.

## Usage

``` r
facs_exclusives
```

## Format

### `facs_exclusives`

A data frame with 48 rows and 2 columns:

- code1:

  One code of the pair.

- code2:

  The other code of the pair.

## Examples

``` r
head(facs_exclusives)
#>   code1 code2
#> 1     5    7E
#> 2     5    43
#> 3     5    45
#> 4     5    46
#> 5     8    24
#> 6     8    34
coding(c("1+2", "5+43"), error = FALSE)
#> ✖ The following elements of `x` contain mutually-exclusive FACS codes: (2) "5+43". Check `facs_exclusives` for the full list of exclusive codes.
#> [1] "1+2" NA   
#> FACS Coding
```
