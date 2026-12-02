# Roadmap

- Align coders' bins for bin-level agreement: `agree_description()` compares codings by position, so two coders' `events_to_bins()` output lines up only when their events span the same bins, and otherwise gives a wrong agreement or an error; bin-level agreement should match bins by ID and time and handle bins that only some coders cover.
