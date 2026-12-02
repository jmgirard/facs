# Split FACS codings into their codes

Splits the codings in a `facs_coding` object into one data frame with
one row per code, so the parts of each code can be used directly, as in
counting how often each code was scored.
[`tidy()`](https://generics.r-lib.org/reference/tidy.html) is the
generic from the generics package, which facs re-exports.

## Usage

``` r
# S3 method for class 'facs_coding'
tidy(x, ...)
```

## Arguments

- x:

  An object created by
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md).

- ...:

  Not used.

## Value

A data frame with one row per code, in the order of the codings and of
the codes within each coding, and four columns: `event` (integer) is the
position of the coding in `x`, `number` (integer) is the code number,
`prefix` is the prefix letter (as in `"L"`) or `NA`, and `intensity` is
the intensity letter from A to E or `NA`. An `NA` coding, for an event
that was not coded, has one row with `NA` in all but `event`, so every
event appears. Names on `x` are not kept.

## See also

[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
to turn codings into matrices, and
[`pull_numcodes()`](https://jmgirard.github.io/facs/reference/pull_numcodes.md)
to get the code numbers from a single string.

## Examples

``` r
tidy(coding(c("1+2+L12C", NA)))
#>   event number prefix intensity
#> 1     1      1   <NA>      <NA>
#> 2     1      2   <NA>      <NA>
#> 3     1     12      L         C
#> 4     2     NA   <NA>      <NA>
```
