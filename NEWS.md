# facs (development version)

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
