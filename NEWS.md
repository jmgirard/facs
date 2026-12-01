# facs (development version)

* `expand_optional()` with `stringify = FALSE` now returns numeric vectors
  for numeric input. Before,
  `expand_optional(required = c(1, 3), optional = 2, stringify = FALSE)[[1]]`
  gave `c("1", "3")`, and it now gives `c(1, 3)`. If `required` and
  `optional` differ in type, the usual `c()` coercion applies. The default
  `stringify = TRUE` output does not change for action units given as whole
  numbers or character strings, and neither do the bundled datasets built
  with this function, such as `prototypes`. A list passed as `required` or
  `optional` is now an error. Before, a list in `optional` produced strings
  such as "1+c(2, 3)" (#3).

* The `prototypes` dataset holds emotion configurations from Table 10-1 of
  the FACS Investigator's Guide (Ekman, Friesen, & Hager, 2002). That table
  prints one disgust prototype as "9+16+15, 26". The 15 is now read as a
  misprint for 25, which matches the table's parallel "10*+16+25, 26" row and
  the FACS Manual, where AU 16 is usually scored as 16+25. Among the disgust
  configurations with `source` `"fig2002"`, 9+15+16 and 9+15+16+26 are
  replaced by 9+16+25 and 9+16+25+26, and 9+16+26 does not change. Results
  of `compare_to_prototypes()`, which uses `prototypes` by default, can change
  for codings that involve AUs 9 and 16. `?prototypes` explains the
  correction and cites the pages.
