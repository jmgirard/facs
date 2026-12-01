# facs (development version)

* The `prototypes` dataset holds emotion configurations from Table 10-1 of
  the FACS Investigator's Guide (Ekman, Friesen, & Hager, 2002). That table
  prints one disgust prototype as "9+16+15, 26". The 15 is now read as a
  misprint for 25, which matches the table's parallel "10*+16+25, 26" row and
  the FACS Manual, where AU 16 is usually scored as 16+25. Among the disgust
  configurations with `source` `"fig2002"`, 9+15+16 and 9+15+16+26 are
  replaced by 9+16+25 and 9+16+25+26. The configurations 9+16 and 9+16+26 do
  not change. In `compare_to_prototypes()`, which uses `prototypes` by
  default, a coding of 9+16+25 now matches a `"fig2002"` disgust prototype
  exactly, and a coding of 9+15+16 no longer does. `?prototypes` explains the
  correction and cites the pages.
