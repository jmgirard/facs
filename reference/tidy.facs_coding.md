# Split FACS codings into their codes

Splits each coding in a `facs_coding` object into a data frame with one
row per code, so the parts of each code can be used directly. This is
the form that
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
[`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md),
and
[`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md)
read before they build their matrices.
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

A list the same length as `x`, with one data frame per coding. Each data
frame has one row per code and three character columns: `occurrence`
holds the code number (as in `"12"`), `intensity` holds the intensity
letter from A to E or `NA`, and `asymmetry` holds the prefix letter (as
in `"L"`) or `NA`. Where the coding is `NA`, the data frame has one row
of `NA`.

## See also

[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
to turn codings into matrices, and
[`pull_numcodes()`](https://jmgirard.github.io/facs/reference/pull_numcodes.md)
to get the code numbers from a single string.

## Examples

``` r
tidy(coding(c("1+2+L12C", NA)))
#> [[1]]
#>   occurrence intensity asymmetry
#> 1          1      <NA>      <NA>
#> 2          2      <NA>      <NA>
#> 3         12         C         L
#> 
#> [[2]]
#>   occurrence intensity asymmetry
#> 1       <NA>      <NA>      <NA>
#> 
```
