# Official FACS codes

The official codes of the 2002 Facial Action Coding System, one row per
code: the action units (AUs), the action descriptors (ADs) such as head
and eye positions, and the supplementary codes (SCs) such as the
visibility codes 70 to 74.

## Usage

``` r
facs_codes
```

## Format

### `facs_codes`

A data frame with 73 rows and 5 columns:

- type:

  The kind of code: `"AU"`, `"AD"`, or `"SC"`.

- number:

  The code number, as written in a coding string.

- name:

  The code's name, such as `"inner brow raiser"`.

- group:

  The part of the face or kind of action, such as `"Upper Face"` or
  `"Head Position"`.

- chapter:

  The chapter of the 2002 FACS Manual that describes the code.

## Source

Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial action coding
system: The manual. Research Nexus.

## See also

[scheme_full](https://jmgirard.github.io/facs/reference/scheme_full.md)
for ready-made schemes built from these codes.

## Examples

``` r
head(facs_codes)
#>   type number              name         group chapter
#> 1   AU      0           neutral Miscellaneous       3
#> 2   AU      1 inner brow raiser    Upper Face       2
#> 3   AU      2 outer brow raiser    Upper Face       2
#> 4   AU      4      brow lowerer    Upper Face       2
#> 5   AU      5  upper lid raiser    Upper Face       2
#> 6   AU      6      cheek raiser    Upper Face       2
facs_codes[facs_codes$group == "Upper Face", ]
#>    type number              name      group chapter
#> 2    AU      1 inner brow raiser Upper Face       2
#> 3    AU      2 outer brow raiser Upper Face       2
#> 4    AU      4      brow lowerer Upper Face       2
#> 5    AU      5  upper lid raiser Upper Face       2
#> 6    AU      6      cheek raiser Upper Face       2
#> 7    AU      7     lid tightener Upper Face       2
#> 41   AU     43       eye closure Upper Face       2
#> 42   AU     45             blink Upper Face       2
#> 43   AU     46              wink Upper Face       2
```
