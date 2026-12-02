# Roadmap

- Settle output shapes before CRAN: Decide before a CRAN release whether `tidy()` returns one long data frame, whether `compare_to_prototypes()` returns a long data frame of scores, and how `facs_coding` keeps its class under `c()` and in data frame pipelines, since changing these after release breaks users' code.
- Add intensity, ratio, and timing agreement: Add agreement on intensity for codes both coders scored, the Ekman–Friesen agreement ratio from the Investigator's Guide, and onset and offset agreement within a tolerance window, which FACS papers report and `agree_description()` does not compute.
- Summarize base rates, durations, and co-occurrence: Add per-code base rates, event counts and durations, and a code co-occurrence matrix, the first table in most FACS papers, which users now build by hand from `occurrence()` and `bins_to_events()`.
