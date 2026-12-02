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
  emotion), and optionally `source`. These columns are copied into the
  result. Defaults to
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

  Which rows to return: `"all"` (the default) for every configuration's
  score, `"exact"` for only the configurations that score 1, or
  `"closest"` for only the configurations with each coding's highest
  score (none when the highest score is 0). Ties keep every tied
  configuration.

## Value

A data frame with one row per coding and configuration, in the order of
the codings and then of the rows of `proto`, keeping the rows that
`output` asks for. It has five columns: `event` (integer) is the
position of the coding in `x`; `source`, `emotion`, and `config_num`
come from the configuration's row of `proto`, with `source` `NA` when
`proto` has no `source` column; and `score` is the Dice coefficient. An
`NA` coding, for an event that was not coded, scores `NA` for every
configuration, so `"exact"` and `"closest"` keep no rows for it. Names
on `x` are not kept.

## Examples

``` r
x <- coding(c("6+12", "1+2+5+26"))
du <- prototypes[prototypes$source == "du2014", ]
compare_to_prototypes(x, scheme_all_o, proto = du, output = "closest")
#>   event source   emotion config_num     score
#> 1     1 du2014     happy          2 0.8000000
#> 2     2 du2014 surprised          2 0.8888889
#> 3     2 du2014      awed          4 0.8888889

# A scheme without 6 cannot score a configuration that contains it
s <- scheme(list(occurrence = c(12, 25), intensity = numeric(),
  asymmetry = numeric()))
happy <- du[du$emotion == "happy", ]
happy$code
#> [1] "12+25"   "6+12+25"
#> attr(,"class")
#> [1] "facs_coding"
compare_to_prototypes(coding("12+25"), s, proto = happy)
#> Warning: These codes appear in prototypes but not your scheme: [6]. Affected match
#> scores will be NA.
#>   event source emotion config_num score
#> 1     1 du2014   happy          1     1
#> 2     1 du2014   happy          2    NA
compare_to_prototypes(coding("12+25"), s, proto = happy, uncoded = "omit")
#>   event source emotion config_num score
#> 1     1 du2014   happy          1     1
#> 2     1 du2014   happy          2     1
```
