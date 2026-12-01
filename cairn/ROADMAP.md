# Roadmap

- Align coders' bins for bin-level agreement: `agree_description()` compares codings by position, so two coders' `events_to_bins()` output lines up only when their events span the same bins, and otherwise gives a wrong agreement or an error; bin-level agreement should match bins by ID and time and handle bins that only some coders cover.
- Treat not-visible codes as unknown AUs: `occurrence()` and `intensity()` read a bin coded 70 to 74 (part or all of the face not visible, or unscorable) as every AU absent, so a stretch where the face could not be seen counts as no action; the AUs such a code hides should come out `NA`.
