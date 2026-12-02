# Calculate specific agreement

Calculates specific agreement on one category, such as "present", from a
matrix of codings with any number of coders and with missing codings.
With two coders, specific agreement on a category is the probability
that one coder assigns an object to the category given that the other
coder does. With more coders, it is the probability that a randomly
chosen coder assigns an object to the category given that another
randomly chosen coder does.
[`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
gives the same values as this function with category 1 on occurrence
matrices, unless `match_intensity = TRUE`.

## Usage

``` r
calc_specific_agreement(mat, category = 1)
```

## Arguments

- mat:

  A matrix with one row per object of coding, such as a FACS code or an
  event, and one column per coder. `NA` marks an object a coder did not
  code.

- category:

  The category to measure agreement on, as a single value such as a
  number, string, or logical. Defaults to `1`, for agreement on presence
  in occurrence coding.

## Value

A single number from 0 to 1, or `NaN` when no coder assigned `category`
to an object that two or more coders coded.

## Details

The formula is
\$\$A_k=\frac{\sum\_{i=1}^{n'}r\_{ik}(r\_{ik}-1)}{\sum\_{i=1}^{n'}r\_{ik}(r_i-1)}\$\$
where

- \\n'\\ is the number of objects coded by two or more coders,

- \\r\_{ik}\\ is the number of coders who assigned object \\i\\ to
  category \\k\\, and

- \\r_i\\ is the number of coders who coded object \\i\\.

## Examples

``` r
# Three codes (rows) coded by three coders (columns), 1 for present
m <- matrix(
  c(1, 1, 0,
    1, 0, NA,
    0, 0, 0),
  nrow = 3, byrow = TRUE
)
calc_specific_agreement(m)
#> [1] 0.4
calc_specific_agreement(m, category = 0)
#> [1] 0.6666667
```
