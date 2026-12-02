# Create a FACS coding object

Cleans and checks FACS coding strings, such as `"1+2+L12C"`, and returns
them as a `facs_coding` object for use with
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
[`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md),
[`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md),
[`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md),
and
[`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md).

## Usage

``` r
coding(x, error = TRUE)
```

## Arguments

- x:

  A character vector of FACS coding strings, one per event. Codes are
  joined by `+`, and each code is a number with an optional prefix
  letter from
  [facs_prefixes](https://jmgirard.github.io/facs/reference/facs_prefixes.md)
  and an optional suffix letter from
  [facs_suffixes](https://jmgirard.github.io/facs/reference/facs_prefixes.md).
  `NA` marks an event that was not coded.

- error:

  If `TRUE` (the default), an invalid string is an error. If `FALSE`,
  invalid strings are reported in a message and set to `NA`.

## Value

A character vector of class `facs_coding`, the same length as `x`.

## Details

Each string is cleaned by removing whitespace, capitalizing letters,
dropping an `AU` or `AD` label before a code, and dropping a leading
zero from a code number, so `" 4 + 1b"` is read as `"4+1B"` and
`"AU06+AU12B+AD19"` as `"6+12B+19"`. A string is invalid if
[`check_coding()`](https://jmgirard.github.io/facs/reference/check_coding.md)
rejects it, if it repeats a code number, or if it contains a pair of
codes listed in
[facs_exclusives](https://jmgirard.github.io/facs/reference/facs_exclusives.md).
Pairs are matched by code number, so letters in the string do not matter
unless the table's entry has a letter itself (as in `7E`; see
[facs_exclusives](https://jmgirard.github.io/facs/reference/facs_exclusives.md)):
`"5C+43"` and `"R5+L43"` are invalid, like `"5+43"`, while `"5+7D"` is
valid. A string is also invalid if it scores 0 (neutral) with any action
unit or action descriptor, as in `"0+12"`, or gives 0 or 74 (unscorable)
a prefix letter, as in `"L0"` or `"R74"`, since the FACS Manual scores
neither for one side (Ekman, Friesen, & Hager, 2002, p. 350). Neutral
may go with supplementary codes, as in `"0+50"`. A string is also
invalid if it scores a visibility code (70 to 74) with a code from the
part of the face that the visibility code marks as not visible or
unscorable, as in `"70+1"` or `"74+12"`, since an area is not scored as
not visible if any action that affects it can be scored (Ekman, Friesen,
& Hager, 2002, p. 350);
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
lists each visibility code's area. A visibility code for one side may go
with a code for the other side, as in `"L73+R12"` (p. 331). A string is
also invalid if it gives an intensity letter to 0 or to the visibility
codes 70 to 74, as in `"0C"` or `"L70B"`, since these mark that no
action was seen or that the face could not be seen, not an action with a
strength. The codes in each valid string are sorted by number.

A code number that is not in
[facs_codes](https://jmgirard.github.io/facs/reference/facs_codes.md),
such as 99 or the 1978 codes 41, 42, and 44, gives a warning that lists
those numbers, and the strings that hold them are kept unless they are
invalid for another reason. Likewise, an intensity letter on a code that
the FACS Manual does not score for intensity gives a warning that lists
those codes, and the strings are kept unless they are invalid for
another reason: 45 and 46 (pp. 39–40), 63 and 64 (p. 344), 68, 69, and
83 (pp. 321, 323), and 57, 59, and 60 with the prefix M (p. 340).
Software that rates blinks, for example, may give 45 an intensity.

A coding keeps its class under [`c()`](https://rdrr.io/r/base/c.html)
(with a coding first), [`rep()`](https://rdrr.io/r/base/rep.html),
[`unique()`](https://rdrr.io/r/base/unique.html), subsetting, and dplyr
verbs such as `if_else()`, `coalesce()`, and `bind_rows()`. A string or
number combined with a coding, or assigned into one, is read with
`coding()`, so it is cleaned and checked, and an invalid one is an
error. Comparisons such as `x == "12+6"` also read the other side with
`coding()`; a string that `coding()` refuses matches no coding.

## References

Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial action coding
system: The manual. Research Nexus.

## Examples

``` r
coding(c("1+2+L12C", "12", NA, " 4 + 1b", "AU1+AU12B"))
#> <facs_coding[5]>
#> [1] 1+2+L12C 12       <NA>     1B+4     1+12B   
coding(c("12", "12+12", "0+12"), error = FALSE)
#> ✖ The following elements of `x` contain repeated FACS codes: (2) "12+12"
#> ✖ The following elements of `x` score 0 (neutral) with an AU or AD, or give 0 or 74 (unscorable) a prefix letter: (3) "0+12".
#> <facs_coding[3]>
#> [1] 12   <NA> <NA>
```
