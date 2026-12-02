# Calculate specific agreement

Calculate category-specific agreement using a generalized formula that
can accommodate missing data and any number of coders. With two raters,
the interpretation of specific agreement for any category is the
probability of one rater assigning an item to that category given that
the other rater has also assigned that item to that category. With more
than two raters, the interpretation becomes the probability of a
randomly chosen rater assigning an item to that category given that
another randomly chosen rater has also assigned that item to that
category.

## Usage

``` r
calc_specific_agreement(mat, category = 1)
```

## Arguments

- mat:

  A matrix of coding where each row is an object of coding (i.e., an
  action unit when doing description coding or a temporal bin when doing
  location coding) and each column is a source of coding (e.g., human
  coder).

- category:

  A scalar (e.g., number, string, or boolean) that represents which of
  the possible coding categories agreement should be calculated on.
  Defaults to `1` for positive agreement during occurrence coding.

## Value

A scalar double that is the specific agreement estimate from 0 to 1.

## Details

\$\$A_k=\frac{\sum\_{i=1}^{n'}r\_{ik}(r\_{ik}-1)}{\sum\_{i=1}^{n'}r\_{ik}(r_i-1)}\$\$
\\n'\\ is the number of objects that were assigned to any category by
two or more coders  
\\r\_{ik}\\ is the number of coders that assigned object \\i\\ to
category \\k\\  
\\r_i\\ is the number of coders that assigned object \\i\\ to any
category
