# Expand required and optional codes into every combination

Combines the required codes with each subset of the optional codes, from
none of them to all of them. Within each combination, codes are sorted
by number and repeats are removed.

## Usage

``` r
expand_optional(required, optional, stringify = TRUE)
```

## Arguments

- required:

  A numeric or character vector of codes that appear in every
  combination, such as `c(6, 12)` or `c("6", "12")`.

- optional:

  A numeric or character vector of codes that may or may not appear.

- stringify:

  If `TRUE` (the default), each combination is returned as one string
  with codes joined by `+`. If `FALSE`, each is returned as a vector.

## Value

A character vector with one string per combination, or a list with one
vector per combination when `stringify = FALSE`. There are
`2^length(optional)` combinations.

## Examples

``` r
expand_optional(required = c(6, 12), optional = c(25, 26))
#> [1] "6+12"       "6+12+25"    "6+12+26"    "6+12+25+26"
expand_optional(required = c(6, 12), optional = 25, stringify = FALSE)
#> [[1]]
#> [1]  6 12
#> 
#> [[2]]
#> [1]  6 12 25
#> 
```
