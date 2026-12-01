# facs (development version)

* `expand_optional()` now keeps the type of its input when
  `stringify = FALSE`. Before, numeric input such as
  `expand_optional(required = c(1, 3), optional = 2, stringify = FALSE)`
  returned character vectors (`c("1", "3")`) in the list. Each vector now has
  the type of the input (`c(1, 3)`). The default `stringify = TRUE` output
  and the bundled datasets, including `prototypes`, do not change (#3).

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
