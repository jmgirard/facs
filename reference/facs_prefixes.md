# Letters that can come before or after a FACS code

The letters
[`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
accepts around a numeric code. A prefix letter marks laterality,
asymmetry, or movement, as in `L12` (left only), and a suffix letter
gives intensity, as in `12C`.

## Usage

``` r
facs_prefixes

facs_suffixes
```

## Format

### `facs_prefixes`

A character vector of 18 prefix letters:

- U:

  unilateral (generic)

- L, R:

  unilateral, left or right only

- T, B:

  unilateral, top or bottom only

- S:

  symmetrical

- A:

  asymmetrical (generic)

- V, W, X, Y, Z:

  asymmetrical, left greater by 1 to 5 intensity levels

- G, H, I, J, K:

  asymmetrical, right greater by 1 to 5 intensity levels

- M:

  movement

### `facs_suffixes`

A character vector of 5 intensity letters, from lowest to highest:

- A:

  trace

- B:

  slight

- C:

  marked or pronounced

- D:

  severe or extreme

- E:

  maximum

An object of class `character` of length 5.

## See also

[`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md)
and
[`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md),
which read these letters.

## Examples

``` r
facs_prefixes
#>  [1] "U" "L" "R" "T" "B" "S" "A" "V" "W" "X" "Y" "Z" "G" "H" "I" "J" "K" "M"
facs_suffixes
#> [1] "A" "B" "C" "D" "E"
```
