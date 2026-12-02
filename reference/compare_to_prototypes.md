# Compare codings to emotion prototypes

Scores how closely each coding matches each emotion configuration, such
as those in
[prototypes](https://jmgirard.github.io/facs/reference/prototypes.md).
Codings and configurations are compared on occurrence only: which code
numbers they contain, without prefix or intensity letters. The score is
the Dice coefficient, twice the number of codes the two share divided by
the total number of codes in both, so it is 1 when they hold the same
codes and 0 when they share none.

## Usage

``` r
compare_to_prototypes(
  x,
  scheme,
  proto = facs::prototypes,
  uncoded = c("warn", "error", "omit"),
  output = c("all", "exact", "closest")
)
```

## Arguments

- x:

  An object created by
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md).

- scheme:

  An object created by
  [`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md). Its
  `occurrence` element says which codes were coded, which `uncoded`
  uses.

- proto:

  A data frame of prototypes, one row per configuration, with the
  columns `code` (a FACS coding string, as in `"6+12"`), `emotion`, and
  `config_num` (a number that tells apart the configurations of one
  emotion). Each result is named by emotion and `config_num`, as in
  `"joy_1"`; an optional `source` column, when it holds more than one
  source, puts the source in front, as in `"du2014_joy_1"`. Defaults to
  [prototypes](https://jmgirard.github.io/facs/reference/prototypes.md);
  to use some of them, give rows of it, as in
  `prototypes[prototypes$source == "du2014", ]`. To make your own, build
  a data frame with these columns;
  [`expand_optional()`](https://jmgirard.github.io/facs/reference/expand_optional.md)
  lists the combinations of a configuration with optional codes.

- uncoded:

  What to do when a configuration contains a code that is not in
  `scheme$occurrence`, so the coding could not have shown it: `"warn"`
  (the default) gives a warning and an `NA` score for each such
  configuration, `"error"` stops with an error, and `"omit"` drops those
  codes from the configurations before scoring, and drops a
  configuration left with no codes, with a message.

- output:

  What to return: `"all"` (the default) for every configuration's score,
  `"exact"` for only the configurations that score 1, or `"closest"` for
  only the configurations with the highest score (none when the highest
  score is 0).

## Value

A list the same length as `x`. Each element is a named numeric vector of
scores, one per configuration kept by `output`, named as described under
`proto`. An `NA` coding, for an event that was not coded, scores `NA`
for every configuration, so `"exact"` and `"closest"` keep none for it.

## Examples

``` r
x <- coding(c("6+12", "1+2+5+26"))
du <- prototypes[prototypes$source == "du2014", ]
compare_to_prototypes(x, scheme_all_o, proto = du, output = "closest")
#> [[1]]
#> happy_2 
#>     0.8 
#> 
#> [[2]]
#> surprised_2      awed_4 
#>   0.8888889   0.8888889 
#> 

# A scheme without 6 cannot score a configuration that contains it
s <- scheme(list(occurrence = c(12, 25), intensity = numeric(),
  asymmetry = numeric()))
happy <- du[du$emotion == "happy", ]
happy$code
#> [1] "12+25"   "6+12+25"
#> FACS Coding
compare_to_prototypes(coding("12+25"), s, proto = happy)
#> Warning: These codes appear in prototypes but not your scheme: [6]. Affected match
#> scores will be NA.
#> [[1]]
#> happy_1 happy_2 
#>       1      NA 
#> 
compare_to_prototypes(coding("12+25"), s, proto = happy, uncoded = "omit")
#> [[1]]
#> happy_1 happy_2 
#>       1       1 
#> 
```
