# Turn tables with one column per code into FACS codings

`columns_to_coding()` is the reverse of
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
[`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md),
and
[`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md).
It reads tables with one row per event and one column per code, such as
those functions' matrices or a spreadsheet with columns `AU01`, `AU02`,
and so on, and returns one coding per row.

## Usage

``` r
columns_to_coding(
  occurrence = NULL,
  intensity = NULL,
  asymmetry = NULL,
  fill = "0",
  error = TRUE
)
```

## Arguments

- occurrence, intensity, asymmetry:

  Matrices or data frames with one row per event and one column per
  code, all with the same number of rows. Any of them may be `NULL`, but
  not all three.

  - `occurrence` cells are 1 (present), 0 (absent), or `NA`, as numbers
    or as `TRUE` and `FALSE`.

  - `intensity` cells are whole numbers from 0 (absent) to 5, where 1 to
    5 stand for the intensity letters A to E, or the strings `"0"` and
    `"A"` to `"E"`, as `intensity(type = "character")` writes them, or
    `NA`. Other numbers, such as the continuous intensities some
    software estimates, are an error. The package does not choose a
    threshold for you, so round or threshold them first. Give columns
    that mark presence with 0 and 1 as `occurrence`, since in
    `intensity` a 1 means intensity A.

  - `asymmetry` cells are prefix letters from
    [facs_prefixes](https://jmgirard.github.io/facs/reference/facs_prefixes.md),
    `"S"`, or `NA`. `"S"` gives no prefix, since
    [`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md)
    writes `"S"` for a code coded without one.

- fill:

  The coding given to a row with no code in its coding: `"0"` (neutral,
  the default) or `NA` (uncoded). Any other value is an error.

- error:

  If `TRUE` (the default), a row that
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
  finds invalid is an error. If `FALSE`, it is reported in a message and
  set to `NA`.

## Value

An object of class `facs_coding`, like the output of
[`coding()`](https://jmgirard.github.io/facs/reference/coding.md), with
one coding per row.

## Details

Each column's code number is the first run of digits in its name, so
`"O01"`, `"I12"`, `"AU12"`, `"AU12_c"`, and `"12"` all work, and
`"AU01"` gives code 1. Give only columns for codes: a column whose name
has no digits, such as `"frame"`, is an error, as are two columns of one
argument with the same number.

A code is in a row's coding when its `occurrence` cell is 1. A code with
no `occurrence` column is in the coding when its `intensity` cell is
above 0, and a code with neither column when its `asymmetry` cell holds
a letter. The `intensity` cell then gives the code's intensity letter,
and the `asymmetry` cell its prefix letter. Cells that contradict each
other are an error that names the first code with such cells and up to
five of its rows:

- an `intensity` above 0 where `occurrence` is 0 or `NA`,

- an `intensity` of 0 where `occurrence` is 1, or

- an `asymmetry` letter for a code that is not in the coding.

An `NA` cell adds nothing to the coding. A code that is `NA` in
`occurrence` is left out, a code that is in the coding with an `NA`
intensity has no intensity letter, and one with an `NA` asymmetry has no
prefix. A row that is `NA` in every column becomes an `NA` coding, which
marks an event that was not coded. This matches what
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
and its siblings write: `NA` for an uncoded event and for the codes a
visibility code hides, and an `NA` intensity for a code coded without an
intensity letter. A row that has no code in its coding, and is not `NA`
in every column, gets `fill`.

The strings are then read with
[`coding()`](https://jmgirard.github.io/facs/reference/coding.md), so
its checks apply: for example, a row with both 26 and 27 is an error, or
`NA` with `error = FALSE`. The error names `columns_to_coding()` and
gives each such row's number and coding string.

A round trip gives back the codings. For a `facs_coding` object `x` and
`s <- scheme_full`,
`columns_to_coding(occurrence(x, s), intensity(x, s), asymmetry(x, s))`
returns the same codings as `x`, without its names, except that a code
written with an S prefix comes back without it, a code not in
[facs_codes](https://jmgirard.github.io/facs/reference/facs_codes.md)
has no column and is lost, and an intensity letter on 45, 46, 63, 64,
68, 69, or 83 is lost, since `scheme_full` has no `intensity` column for
them. Without `asymmetry`, the side letters are lost, so a coding such
as `"L73+R12"` comes back as `"12+73"`, which
[`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
refuses because 73 with no side letter hides 12.

## See also

[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
[`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md),
and
[`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md)
for the reverse.

## Examples

``` r
# The matrices from occurrence() and its siblings give back the codings
x <- coding(c("1+2+L12C", "12", NA))
s <- scheme(list(occurrence = c(1, 2, 12), intensity = 12, asymmetry = 12))
columns_to_coding(occurrence(x, s), intensity(x, s), asymmetry(x, s))
#> <facs_coding[3]>
#> [1] 1+2+L12C 12       <NA>    

# One column per action unit, with intensities as numbers from 0 to 5
au <- data.frame(AU01 = c(0, 2, 0), AU12 = c(3, 0, 0))
columns_to_coding(intensity = au)
#> <facs_coding[3]>
#> [1] 12C 1B  0  
columns_to_coding(intensity = au, fill = NA)
#> <facs_coding[3]>
#> [1] 12C  1B   <NA>
```
