# Roadmap

- Mark uncoded stretches in binned codings: `events_to_bins()` codes every bin between events as `"0"` (neutral), so a stretch of video that was never coded looks the same as one coded neutral; users need a way to give such bins `NA`, and `bins_to_events()` already treats `NA` bins as uncoded.
- Align coders' bins for bin-level agreement: `agree_description()` compares codings by position, so two coders' `events_to_bins()` output lines up only when their events span the same bins, and otherwise gives a wrong agreement or an error; bin-level agreement should match bins by ID and time and handle bins that only some coders cover.
