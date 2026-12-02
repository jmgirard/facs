# Check the form of FACS coding strings

Checks whether each string has the form of a FACS coding: one or more
codes joined by `+`, where each code is a one- or two-digit number with
an optional prefix letter from
[facs_prefixes](https://jmgirard.github.io/facs/reference/facs_prefixes.md)
and an optional suffix letter from
[facs_suffixes](https://jmgirard.github.io/facs/reference/facs_prefixes.md).
The check does not remove whitespace, change case, or drop `AU` and `AD`
labels, and does not check for repeated or mutually exclusive codes, or
that a number is an official FACS code (see
[facs_codes](https://jmgirard.github.io/facs/reference/facs_codes.md));
[`coding()`](https://jmgirard.github.io/facs/reference/coding.md) does
these.

## Usage

``` r
check_coding(x)
```

## Arguments

- x:

  A character vector.

## Value

A logical vector the same length as `x`, `TRUE` where the string has the
form of a FACS coding or is `NA`.

## Examples

``` r
check_coding(c("1+2+L12C", "1 + 2", "12a", "AU12", NA))
#> [1]  TRUE FALSE FALSE FALSE  TRUE
```
