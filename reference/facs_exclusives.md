# Pairs of mutually exclusive FACS codes

Pairs of codes that cannot both appear in one coding, from the table of
alternative AUs in the FACS Manual (Ekman, Friesen, & Hager, 2002, pp.
455-456).
[`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
refuses a coding that contains both codes in a row, or sets it to `NA`
when `error = FALSE`.

## Usage

``` r
facs_exclusives
```

## Format

### `facs_exclusives`

A data frame with 46 rows and 2 columns:

- code1:

  One code of the pair.

- code2:

  The other code of the pair.

## Source

Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial action coding
system: The manual. Research Nexus.

## Details

Codes are matched by number, so a prefix or intensity letter in the
coding does not matter: `"5C+43"` and `"R5+L43"` are refused like
`"5+43"`. A letter in the table narrows the match:

- An intensity letter, as in `7E`, matches only that intensity, so 5 is
  an alternative to 7 at intensity E but not at A to D.

- A `T` (top) or `B` (bottom) prefix matches a code in that lip, which
  is a code with the same prefix or with no `T` or `B` prefix, since
  such a code involves both lips. So 16 is an alternative to `28` and
  `B28` but not to `T28`, and the rows `T22`/`T28` and `B22`/`B28`
  refuse 22 and 28 in the same lip (as in `"22+28"` or `"22+T28"`) but
  allow `"T22+B28"`.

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
coding(c("1+2", "5+43", "R5+L43", "5+7D", "16+T28"), error = FALSE)
#> ✖ The following elements of `x` contain mutually-exclusive FACS codes: (2) "5+43", (3) "R5+L43". Check `facs_exclusives` for the full list of exclusive codes.
#> [1] "1+2"    NA       NA       "5+7D"   "16+T28"
#> FACS Coding
```
