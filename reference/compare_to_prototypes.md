# Compare FACS Coding Objects to Emotion Prototypes

How similar is this coding to each emotion prototype?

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
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md) to
  contain one or more FACS codings.

- scheme:

  An object created by
  [`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md) to
  indicate which AUs were coded and in which ways (i.e., occurrence,
  intensity, asymmetry).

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

  A string indicating how to handle the situation where a prototype or
  coding contains an AU that wasn't included in the scheme. "warn"
  provides a warning and an NA value, "error" provides an error and
  stops, and "omit" drops the uncoded AU before calculating the Dice
  coefficient.

- output:

  A string indicating what to return. "all" returns the Dice
  coefficients for all prototypes, "exact" returns only the prototypes
  where the Dice coefficient equals 1.0, and "closest" returns only the
  prototypes with the maximum observed Dice coefficient.

## Value

A list the same length as `x` wherein each element contains a named
vector containing zero or more prototypes and Dice coefficients
quantifying their match to the coding in `x`.
