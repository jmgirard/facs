# Ready-made coding schemes

Coding schemes, as created by
[`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md), for
common ways of coding FACS. Each one says which codes were coded for
occurrence, for intensity, and for asymmetry. Codes come from
[facs_codes](https://jmgirard.github.io/facs/reference/facs_codes.md).
Schemes with intensity leave out of it the codes that have none: 0 and
70 to 74, which name no action, and 45, 46, 63, 64, 68, 69, and 83,
which the FACS Manual does not score for intensity (see
[`coding()`](https://jmgirard.github.io/facs/reference/coding.md)).

## Usage

``` r
scheme_full

scheme_all_oi

scheme_all_o

scheme_aus_oia

scheme_aus_oi

scheme_aus_o
```

## Format

Objects of class `facs_scheme`: lists with numeric vectors `occurrence`,
`intensity`, and `asymmetry`.

## Details

- `scheme_full`: all 73 codes, coded for occurrence and asymmetry, and
  60 of them for intensity.

- `scheme_all_oi`: all 73 codes, coded for occurrence, and 60 of them
  for intensity.

- `scheme_all_o`: all 73 codes, coded for occurrence only.

- `scheme_aus_oia`: the 33 action units (AUs), coded for occurrence and
  asymmetry, and 30 of them for intensity.

- `scheme_aus_oi`: the 33 AUs, coded for occurrence, and 30 of them for
  intensity.

- `scheme_aus_o`: the 33 AUs, coded for occurrence only.

## See also

[`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md) to
build a scheme for other codes.

## Examples

``` r
scheme_aus_o
#> A scheme object from the {facs} package:
#>   Occurrence Coded = [0, 1, 2, 4, 5, 6, 7, 8, 9, 10, 11, 12, 13, 14, 15, 16, 17, 18, 20, 21, 22, 23, 24, 25, 26, 27, 28, 31, 38, 39, 43, 45, 46]
#>   Intensity Coded =  [None]
#>   Asymmetry Coded =  [None]
summary(scheme_aus_oi)
#>  code occurrence intensity asymmetry
#>     0       TRUE     FALSE     FALSE
#>     1       TRUE      TRUE     FALSE
#>     2       TRUE      TRUE     FALSE
#>     4       TRUE      TRUE     FALSE
#>     5       TRUE      TRUE     FALSE
#>     6       TRUE      TRUE     FALSE
#>     7       TRUE      TRUE     FALSE
#>     8       TRUE      TRUE     FALSE
#>     9       TRUE      TRUE     FALSE
#>    10       TRUE      TRUE     FALSE
#>    11       TRUE      TRUE     FALSE
#>    12       TRUE      TRUE     FALSE
#>    13       TRUE      TRUE     FALSE
#>    14       TRUE      TRUE     FALSE
#>    15       TRUE      TRUE     FALSE
#>    16       TRUE      TRUE     FALSE
#>    17       TRUE      TRUE     FALSE
#>    18       TRUE      TRUE     FALSE
#>    20       TRUE      TRUE     FALSE
#>    21       TRUE      TRUE     FALSE
#>    22       TRUE      TRUE     FALSE
#>    23       TRUE      TRUE     FALSE
#>    24       TRUE      TRUE     FALSE
#>    25       TRUE      TRUE     FALSE
#>    26       TRUE      TRUE     FALSE
#>    27       TRUE      TRUE     FALSE
#>    28       TRUE      TRUE     FALSE
#>    31       TRUE      TRUE     FALSE
#>    38       TRUE      TRUE     FALSE
#>    39       TRUE      TRUE     FALSE
#>    43       TRUE      TRUE     FALSE
#>    45       TRUE     FALSE     FALSE
#>    46       TRUE     FALSE     FALSE
```
