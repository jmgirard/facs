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
