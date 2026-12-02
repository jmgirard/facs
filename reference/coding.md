# Create a FACS coding object

Cleans and checks FACS coding strings, such as `"1+2+L12C"`, and returns
them as a `facs_coding` object for use with
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
[`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md),
[`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md),
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md),
and
[`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md).

## Usage

``` r
coding(x, error = TRUE)
```

## Arguments

- x:

  A character vector of FACS coding strings, one per event. Codes are
  joined by `+`, and each code is a number with an optional prefix
  letter from
  [facs_prefixes](https://jmgirard.github.io/facs/reference/facs_prefixes.md)
  and an optional suffix letter from
  [facs_suffixes](https://jmgirard.github.io/facs/reference/facs_prefixes.md).
  `NA` marks an event that was not coded.

- error:

  If `TRUE` (the default), an invalid string is an error. If `FALSE`,
  invalid strings are reported in a message and set to `NA`.

## Value

A character vector of class `facs_coding`, the same length as `x`.

## Details

Each string is cleaned by removing whitespace and capitalizing letters,
so `" 4 + 1b"` is read as `"4+1B"`. A string is invalid if
[`check_coding()`](https://jmgirard.github.io/facs/reference/check_coding.md)
rejects it, if it repeats a code number, or if it contains a pair of
codes listed in
[facs_exclusives](https://jmgirard.github.io/facs/reference/facs_exclusives.md).
The codes in each valid string are sorted by number.

## Examples

``` r
coding(c("1+2+L12C", "12", NA, " 4 + 1b"))
#> [1] "1+2+L12C" "12"       NA         "1B+4"    
#> FACS Coding
coding(c("12", "12+12"), error = FALSE)
#> ✖ The following elements of `x` contain repeated FACS codes: (2) "12+12"
#> [1] "12" NA  
#> FACS Coding
```
