# Roadmap

- Fix 2002 manual subtitle in citations: The `@source` for `facs_codes` in `R/data.R` gives the 2002 manual the 1978 subtitle "A technique for the measurement of facial movement", where the 2002 title is "The Manual" (see `cairn/references/ekman2002.md`).
- Fix row count in prototypes help page: The `prototypes` help page says the data has 606 rows, but it has 586, so the documented shape misleads anyone checking the data against it.
- Declare package data used inside functions: `devtools::check()` gives a "no visible binding for global variable" NOTE because `facs_codes`, `facs_exclusives`, `facs_prefixes`, `facs_suffixes`, and `prototypes` are used by name inside package functions, so every check needs that NOTE justified by hand.
