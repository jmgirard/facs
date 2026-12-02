# Ready-made coding schemes

Coding schemes, as created by
[`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md), for
common ways of coding FACS. Each one says which codes were coded for
occurrence, for intensity, and for asymmetry. Codes come from
[facs_codes](https://jmgirard.github.io/facs/reference/facs_codes.md).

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

- `scheme_full`: all 73 codes, coded for occurrence, intensity, and
  asymmetry.

- `scheme_all_oi`: all 73 codes, coded for occurrence and intensity.

- `scheme_all_o`: all 73 codes, coded for occurrence only.

- `scheme_aus_oia`: the 33 action units (AUs), coded for occurrence,
  intensity, and asymmetry.

- `scheme_aus_oi`: the 33 AUs, coded for occurrence and intensity.

- `scheme_aus_o`: the 33 AUs, coded for occurrence only.

## See also

[`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md) to
build a scheme for other codes.
