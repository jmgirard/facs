# Turn FACS codings into matrices

Turn a `facs_coding` object into a matrix with one row per coding and
one column per code in the scheme.

## Usage

``` r
occurrence(x, scheme)

intensity(x, scheme, type = "numerical")

asymmetry(x, scheme)
```

## Arguments

- x:

  An object created by
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md).

- scheme:

  An object created by
  [`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md),
  with at least one code in the element the function reads.

- type:

  For `intensity()`, either `"numerical"` (the default) or
  `"character"`.

## Value

A matrix with one row per element of `x`.

## Details

- `occurrence()` has one column for each code in `scheme$occurrence`,
  named with an `O` and the code number (as in `O01`). A cell is 1 if
  the coding contains the code and 0 if not.

- `intensity()` has one column for each code in `scheme$intensity`,
  named with an `I`. A cell holds the code's intensity letter: as a
  number from 1 (A) to 5 (E) when `type = "numerical"`, or as the letter
  when `type = "character"`. It is 0 (or `"0"`) if the coding does not
  contain the code and `NA` if the code was given without an intensity
  letter.

- `asymmetry()` has one column for each code in `scheme$asymmetry`,
  named with an `A`. A cell holds the code's prefix letter, `"S"`
  (symmetrical) if the code was given without one, or `NA` if the coding
  does not contain the code.

A row is all `NA` where the coding is `NA`. A code that a coding holds
but the scheme's element does not list gets no column, without a
message, so a scheme that lists only some codes gives a matrix of just
those codes. A visibility code outside the scheme still hides codes, as
described below.

A coding that holds a visibility code says that part of the face could
not be seen or scored, so in `occurrence()` and `intensity()` the codes
in that part are `NA`. Each visibility code hides the codes listed with
its area on the FACS score sheet (Ekman, Friesen, & Hager, 2002, pp.
350, 513):

- 70 (brows and forehead not visible) hides 1, 2, and 4.

- 71 (eyes not visible) hides 5, 6, 7, 43, 45, 46, and the eye positions
  61 to 66.

- 72 (lower face not visible) hides 8 to 20 and 22 to 39: the lower face
  AUs, the lip and jaw opening codes 25 to 27, and the mouth and nose
  codes 8, 19, and 29 to 39.

- 73 (entire face not visible) and 74 (unscorable) hide all of these.

A visibility code with a side prefix, as in `"L73"`, hides the same
codes, since an action could be present on the side that cannot be seen
(Ekman, Friesen, & Hager, 2002, p. 331). A code scored for the other
side, as in `"L73+R12"`, keeps its value;
[`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
refuses any other code from the hidden area, as in `"73+12"` or
`"L73+12"`. Head positions, code 21, and the other supplementary codes
are never hidden, and in `occurrence()` the visibility codes' own
columns are 1 or 0 like any other code. `asymmetry()` is unchanged by
visibility codes, since it already gives `NA` for a code the coding does
not contain.

## References

Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial action coding
system: The manual. Research Nexus.

## See also

[`columns_to_coding()`](https://jmgirard.github.io/facs/reference/columns_to_coding.md)
to turn these matrices, or other tables with one column per code, back
into codings.

## Examples

``` r
x <- coding(c("1+2+L12C", "12", NA))
s <- scheme(list(occurrence = c(1, 2, 12), intensity = 12, asymmetry = 12))
occurrence(x, s)
#>   O01 O02 O12
#> 1   1   1   1
#> 2   0   0   1
#> 3  NA  NA  NA
intensity(x, s)
#>   I12
#> 1   3
#> 2  NA
#> 3  NA
intensity(x, s, type = "character")
#>   I12
#> 1 "C"
#> 2 NA 
#> 3 NA 
asymmetry(x, s)
#>   A12
#> 1 "L"
#> 2 "S"
#> 3 NA 

# 70 hides the brow codes 1, 2, and 4, except on the side that can be seen
occurrence(coding(c("70", "R70+L1")), s)
#>   O01 O02 O12
#> 1  NA  NA   0
#> 2   1  NA   0
```
