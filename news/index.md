# Changelog

## facs (development version)

- [`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
  now also gives, for each code that a coder marked present, percent
  agreement and four statistics that correct it for chance: Bennett’s S,
  Scott’s pi (Fleiss’ kappa), Krippendorff’s alpha, and Gwet’s AC1. They
  are in the new `per_code_stats` element of the result, a data frame
  with one row per code and statistic, and
  [`summary()`](https://rdrr.io/r/base/summary.html) prints them under
  “# Per Code Statistics” with one row per code. Unlike specific
  agreement, they give credit for agreeing that a code was absent. Each
  coder rates each event 0 (absent) or 1 (present) for the code, and a
  coder who is `NA` for the code in an event is left out of that event.
  The formulas are the ones
  [`agree_intensity()`](https://jmgirard.github.io/facs/reference/agree_intensity.md)
  uses, with two levels in place of five, and they match the irrCAC
  package. They compare present and absent even with
  `match_intensity = TRUE`. The rest of the result is unchanged. The
  “Agreement between coders” article has a new section on these
  statistics.

- `agree_description()` is now
  [`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md).
  Code that calls `agree_description()` must use the new name, because
  there is no alias. This affects only the development version from
  GitHub, since the package is not yet on CRAN. The arguments, the
  result, and the computation are unchanged. The new name says what the
  function compares, as
  [`agree_intensity()`](https://jmgirard.github.io/facs/reference/agree_intensity.md)
  and
  [`agree_timing()`](https://jmgirard.github.io/facs/reference/agree_timing.md)
  do, and matches
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  whose 0/1 matrices it compares. The old name came from the FACS
  Investigator’s Guide, which calls agreement on which AUs were scored
  “description” reliability (p. 15). The help page is now
  [`?agree_occurrence`](https://jmgirard.github.io/facs/reference/agree_occurrence.md),
  and the articles, other help pages, and earlier NEWS entries use the
  new name.

- [`coding()`](https://jmgirard.github.io/facs/reference/coding.md) now
  refuses a string that scores a visibility code (70 to 74) with a code
  from the part of the face that it marks as not visible or unscorable,
  as in “70+1”, “1+70”, “72+12”, or “74+12”. Before, these were
  accepted, so code that read such codings may now stop with an error.
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
  gives the error, as do
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  (for an event coded “70+1”),
  [`bins_to_events()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
  [`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md),
  [`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md),
  [`cooccur_codes()`](https://jmgirard.github.io/facs/reference/cooccur_codes.md),
  [`describe_intensity()`](https://jmgirard.github.io/facs/reference/describe_intensity.md),
  and
  [`describe_asymmetry()`](https://jmgirard.github.io/facs/reference/describe_intensity.md).
  With `error = FALSE`,
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md) and
  [`columns_to_coding()`](https://jmgirard.github.io/facs/reference/columns_to_coding.md)
  give `NA` and a message.
  [`columns_to_coding()`](https://jmgirard.github.io/facs/reference/columns_to_coding.md)
  given occurrence columns without asymmetry columns now refuses a
  coding such as “L73+R12”, which it reads as “12+73”. The areas are the
  ones
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  already used to hide codes (see
  [`?occurrence`](https://jmgirard.github.io/facs/reference/occurrence.md)):
  70 hides 1, 2, and 4; 71 hides 5, 6, 7, 43, 45, 46, and 61 to 66; 72
  hides 8 to 20 and 22 to 39; and 73 and 74 hide all of these. Other
  codes, such as 21, the head positions 51 to 58, and 50 (speech), may
  still go with any visibility code, as in “73+53”. The FACS Manual
  (p. 350) says an area is not scored as not visible if any AU that
  affects it can be scored. The Manual (p. 331) scores a side that
  cannot be seen as L73 or R73 and the other side’s actions as
  one-sided, so a visibility code with L may go with a code with R, and
  R with L, as in “L73+R12” or “R70+L1”. All other pairs are refused,
  including a code with no prefix, as in “L73+12”, “L73+U12”, “L73+L12”,
  and “70+L1”.
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  and
  [`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  did not change, but they no longer get codings such as “70+1”, which
  gave 1 for code 1. A code inside a hidden area now has a value only on
  the side that can be seen, as “R70+L1” gives 1 for code 1.

- [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  now gives a warning when an event with a visibility code overlaps in
  time a separate event with a code from the area it hides, and the bins
  they share now keep the visibility code and drop the hidden one. Check
  the event times or codes when you see this warning, since the dropped
  code no longer counts in those bins. Before, the shared bins got both
  codes with no message, so
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  said the hidden code was present: a 74 event from 0 to 1 and a 12
  event from 0.5 to 1.5, with width 0.5, gave “74”, “12+74”, and “12”.
  Now they give “74”, “74”, and “12”, and
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  gives `NA` for 12 in the second bin. This is the reverse of events
  coded 0, where the 0 is the code dropped. The warning lists up to five
  rows with a visibility code, each with the rows it overlaps. A
  visibility event with L and an event with R, or R with L, as in “L73”
  and “R12”, give no warning and keep both codes. Overlap follows the
  same rules as the error for two events with the same code number:
  events that only touch do not overlap, and with `time = "frames"`, an
  onset on the other event’s offset frame does.

- [`coding()`](https://jmgirard.github.io/facs/reference/coding.md) now
  refuses an intensity letter (A to E) on 0 (neutral), on the visibility
  codes 70 to 73 (brows and forehead, eyes, lower face, or entire face
  not visible) with or without a prefix letter, and on 74 (unscorable),
  as in “0C”, “74B”, or “L70B”. These codes say that no action was seen
  or that the face could not be seen, so there is no action to give a
  strength to.
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
  gives an error for such strings, or `NA` and a message with
  `error = FALSE`, and
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
  [`bins_to_events()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
  [`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md),
  and
  [`columns_to_coding()`](https://jmgirard.github.io/facs/reference/columns_to_coding.md)
  give the same error. Before, they were accepted.

- [`coding()`](https://jmgirard.github.io/facs/reference/coding.md) now
  gives a warning when a code that the FACS Manual does not score for
  intensity has an intensity letter, and keeps the letter. These codes
  are 45 and 46 (pp. 39–40), 63 and 64 (p. 344), and 68, 69, and 83
  (pp. 321, 323), with or without a prefix letter, and 57, 59, and 60
  only with the prefix M (p. 340), since 57 without M (head forward) may
  have an intensity. The warning lists the codes, so
  `coding(c("45B", "M57C", "63A"))` warns “The FACS Manual does not
  score these codes for intensity, but they have an intensity letter:
  45, M57, 63”. It is a warning and not an error because software that
  rates blinks may give 45 an intensity, and tables of such ratings
  passed to
  [`columns_to_coding()`](https://jmgirard.github.io/facs/reference/columns_to_coding.md)
  keep working.
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
  [`bins_to_events()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
  [`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md),
  and
  [`columns_to_coding()`](https://jmgirard.github.io/facs/reference/columns_to_coding.md)
  give the warning once per call, with their own name in it. Before,
  these strings were accepted with no message about intensity.

- `scheme_full`, `scheme_all_oi`, `scheme_aus_oia`, and `scheme_aus_oi`
  no longer list 0, 45, 46, 63, 64, 68, 69, 70 to 74, or 83 for
  intensity, so
  [`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  with these schemes no longer has columns for them. `scheme_full` and
  `scheme_all_oi` now cover 60 of the 73 codes for intensity, and still
  all 73 for occurrence (and for asymmetry in `scheme_full`).
  `scheme_aus_oia` and `scheme_aus_oi` cover 30 of the 33 AUs for
  intensity, leaving out 0, 45, and 46. `scheme_all_o` and
  `scheme_aus_o` are unchanged. Code that selected the removed columns
  by name, such as `I45` or `I00`, must drop them. With
  `s <- scheme_full`, the round trip
  `columns_to_coding(occurrence(x, s), intensity(x, s), asymmetry(x, s))`
  now loses the intensity letter on a code the scheme no longer lists
  for intensity, so “45B” comes back as “45”.

- A new article, “Describing codes”, at
  <https://jmgirard.github.io/facs/articles/describing-codes.html>,
  shows how to describe codings and bins with
  [`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md),
  [`cooccur_codes()`](https://jmgirard.github.io/facs/reference/cooccur_codes.md),
  [`describe_intensity()`](https://jmgirard.github.io/facs/reference/describe_intensity.md),
  and
  [`describe_asymmetry()`](https://jmgirard.github.io/facs/reference/describe_intensity.md),
  starting with one coding per photo or clip and then turning to bins
  from several videos. Its bins material moved out of the “Timed events
  and bins” article, which now links to it. “Get started” adds a
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) example to
  its section on reading coding strings, a new section on describing
  codes with one
  [`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md)
  example that links to the new article, and a note in its section on
  agreement that names
  [`agree_intensity()`](https://jmgirard.github.io/facs/reference/agree_intensity.md),
  [`agree_timing()`](https://jmgirard.github.io/facs/reference/agree_timing.md),
  and the `match_intensity` argument of
  [`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md).
  The overview in the README and in DESCRIPTION now says that the
  package describes how often codes occur and occur together, and the
  README adds that it measures agreement on intensity and timing as well
  as occurrence. No function changed.

- [`tidy()`](https://generics.r-lib.org/reference/tidy.html) on codings
  now returns one data frame with one row per code, in the order of the
  codings and of the codes within each coding. Its columns are `event`
  (the position of the coding in `x`), `number` (the code number, as an
  integer), `prefix` (a prefix letter such as “L”, or `NA`), and
  `intensity` (a letter from A to E, or `NA`). An `NA` coding, for an
  event that was not coded, gets one row that is `NA` in all but
  `event`, so every event appears. So `tidy(coding(c("1+2+L12C", NA)))`
  has four rows: codes 1, 2, and 12 for event 1, and one `NA` row for
  event 2. Names on `x` are not kept. Before,
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) returned a
  list the same length as `x`, with one small data frame per coding and
  three character columns: `occurrence` (the code number as a string, as
  in “12”), `intensity`, and `asymmetry` (the prefix letter). Code
  written for the list can get one data frame per coding with
  `d <- tidy(x)` and `split(d, d$event)`, and needs `number` in place of
  `occurrence` and `prefix` in place of `asymmetry`.

- [`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
  now returns one data frame with one row per coding and configuration,
  in the order of the codings and then of the rows of `proto`, keeping
  the rows that `output` asks for. Its columns are `event` (the position
  of the coding in `x`), `source`, `emotion`, and `config_num`, copied
  from the configuration’s row of `proto` (`source` is `NA` when `proto`
  has no `source` column), and `score`, the Dice coefficient.
  `output = "exact"` keeps the rows that score 1, and `"closest"` keeps
  each coding’s highest-scoring rows: all of them when there is a tie,
  and none when the best score is 0. An `NA` coding scores `NA` on every
  configuration with `output = "all"` and has no rows with `"exact"` or
  `"closest"`. Names on `x` are not kept. Before, it returned a list the
  same length as `x`, each element a vector of scores named by emotion
  and `config_num`, as in “happy_1”, with the source in front
  (“du2014_happy_1”) when `proto` held more than one source. Code
  written for the list can pick out rows of a result `r` with `event`,
  `source`, `emotion`, and `config_num`, as in `r[r$event == 1, ]`. With
  `output = "all"`, `matrix(r$score, nrow = length(x), byrow = TRUE)`
  gives the scores that binding the old list with `do.call(rbind, ...)`
  gave, with one row per coding and one column per configuration scored,
  but without row or column names. The message from `uncoded = "omit"`
  still names dropped configurations in the old style, as in
  `cordaro2018_interest_1`. With 100,000 codings of one to three codes
  each and all 586 prototypes, the result has 58.6 million rows and
  takes 1.7 GB, as
  [`object.size()`](https://rdrr.io/r/utils/object.size.html) measures
  it, where the list took 5.1 GB, and the function takes about 1.2 times
  as long as before. `proto` given as a list now needs its columns to be
  the same length; before, a shorter column was recycled for the names
  and is now an error.

- Codings (what
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
  returns) are now built on the vctrs package, which becomes a
  dependency, so they keep their class in more places.
  [`c()`](https://rdrr.io/r/base/c.html) with a coding first,
  [`rep()`](https://rdrr.io/r/base/rep.html), and
  [`unique()`](https://rdrr.io/r/base/unique.html) now return a coding
  ([`c()`](https://rdrr.io/r/base/c.html) with a plain string first
  still returns a plain character vector, as base R dispatches on the
  first argument;
  [`vctrs::vec_c()`](https://vctrs.r-lib.org/reference/vec_c.html)
  returns a coding in either order). Before, they returned a plain
  character vector, which
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  [`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  [`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  and
  [`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
  refused with the error `class(x) == "facs_coding" is not TRUE`.
  dplyr’s `if_else()`, `coalesce()`, `case_when()`, and `bind_rows()`
  now return a coding when a plain string is mixed with one; before,
  they failed with “Can’t combine and ”. A plain string combined with a
  coding, as in `c(x, "12 + au6")`, or assigned into one, as in
  `x[2] <- "4"`, is read with
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md), so
  it is cleaned (here to “6+12”) and checked, and an invalid string is
  an error that names it. This includes base
  [`rbind()`](https://rdrr.io/r/base/cbind.html) of data frames when the
  first one holds the coding column. A number is read as a code number,
  so `c(x, 4L)` adds “4” and `x[i] <- NA_real_` marks an event as not
  coded. Before, [`rbind()`](https://rdrr.io/r/base/cbind.html) in that
  order and `x[i] <- value` kept the class without checking the new
  strings, so an invalid string such as “1+1” passed as a coding. Code
  that put such strings into a coding now gets an error; to get `NA` for
  them instead, read them first with `coding(value, error = FALSE)`. A
  code not in `facs_codes`, such as 99, now gets the warning that
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
  gives. Comparisons such as `x == "12+6"` read the other side with
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md), so
  it is `TRUE` where `x` is “6+12”; a string that
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
  refuses is compared as it is, so it matches no coding, and the result
  keeps the names of `x`. Printing changed: a coding prints a header
  line, `<facs_coding[n]>`, above its strings without quotes, with `NA`
  shown as `<NA>`. Before, it printed quoted strings followed by a line
  “FACS Coding”. In a tibble the column type shows as `<coding>`.
  [`lapply()`](https://rdrr.io/r/base/lapply.html) over a named coding
  keeps the names.

- New
  [`columns_to_coding()`](https://jmgirard.github.io/facs/reference/columns_to_coding.md)
  turns tables with one row per event and one column per code back into
  codings. It is the reverse of
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  [`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  and
  [`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  and reads their matrices or a spreadsheet with columns such as AU01
  and AU02, taking each column’s code number from its name. So
  `columns_to_coding(intensity = data.frame(AU06 = c(0, 2), AU12 = c(0, 3)))`
  gives “0” and “6B+12C”. Intensities may be whole numbers from 0 to 5
  or the letters A to E; continuous intensities are an error and need to
  be rounded or thresholded first, and columns that mark presence with 0
  and 1 belong in `occurrence`, since in `intensity` a 1 means
  intensity A. For codings `x` and `s <- scheme_full`,
  `columns_to_coding(occurrence(x, s), intensity(x, s), asymmetry(x, s))`
  gives back the codings in `x`, without their names, except that an S
  (symmetrical) prefix is dropped and a code not in `facs_codes` is
  lost. On 100,000 rows with all 73 codes in each of the three tables,
  it takes about 3 seconds.
  [`?columns_to_coding`](https://jmgirard.github.io/facs/reference/columns_to_coding.md)
  describes how cells are read, including `NA` cells and cells that
  contradict each other.

- New
  [`agree_intensity()`](https://jmgirard.github.io/facs/reference/agree_intensity.md)
  measures agreement between two or more coders on the intensity letters
  (A to E) of each code in `scheme$intensity`. For each code, it
  compares the letters of the coders who scored the code with a letter
  in an event. A coder who did not score the code, scored it without a
  letter, has an `NA` coding, or hides it with a visibility code is left
  out of that event, so intensity agreement is kept apart from agreement
  on occurrence. It returns a data frame with one row per code and
  statistic, with the columns `code`, `statistic`, `estimate`, and
  `events`, the number of events compared. The statistics are `exact`,
  the share of pairs of coders in an event who gave the same letter,
  averaged over events, which with two coders is the measure the FACS
  Investigator’s Guide reported for intensity; `within_one`, the same
  for letters at most one level apart; and four that adjust for chance:
  `bennett_s`, `scott_pi` (Fleiss’ kappa), `krippendorff_alpha`, and
  `gwet_ac`. All six use Gwet’s formulas for any number of coders with
  missing ratings and match the values of the irrCAC package, version
  1.4. `weights = "linear"` or `"quadratic"` gives the four
  chance-adjusted statistics partial credit for close letters. So for
  one coder’s “12C”, “12D”, and “12B” and another’s “12B”, “12D”, and
  “12B”, code 12 has `exact` 0.667 and `within_one` 1. Like
  [`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md),
  it also takes each coder’s data frame of bins.

- New
  [`agree_timing()`](https://jmgirard.github.io/facs/reference/agree_timing.md)
  measures agreement on when events start and stop. It takes two or more
  coders’ timed events, as data frames with the columns `code`, `start`,
  and `stop`, and optionally `id`, as
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  takes them. For each pair of coders, it pairs events of the same code
  that overlap in time, and for each code and tolerance it gives the
  share of events whose starts (`onset`), stops (`offset`), or both
  agree within the tolerance. An event only one coder scored counts
  against agreement, as in the FACS Investigator’s Guide’s agreement on
  locating events. `tolerance` has no default and is in the unit of
  `start` and `stop`, and `time = "frames"` reads times as whole frame
  numbers. So if one coder scored 12 from 1 to 3 seconds and the other
  from 1.05 to 3.4, `tolerance = 0.1` gives `onset` 1, `offset` 0, and
  `both` 0. The result has one row per pair of coders, code, and
  tolerance, and
  [`?agree_timing`](https://jmgirard.github.io/facs/reference/agree_timing.md)
  shows how to pool codes.

- New
  [`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md)
  and
  [`cooccur_codes()`](https://jmgirard.github.io/facs/reference/cooccur_codes.md)
  describe how often each code in `scheme$occurrence` occurs and which
  codes occur together. Both take codings, one per event, or a data
  frame of bins in the form
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  returns, and `by_id = TRUE` gives one set of rows per ID.
  [`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md)
  gives, for each code present at least once, the number of codings or
  bins where it could be scored (`n`), the number that hold it
  (`present`), and its base rate (`rate`). For bins, it also counts
  events, where an event is a run of consecutive bins that hold the
  code, ignoring prefix and intensity letters, and gives the total,
  mean, standard deviation, minimum, median, and maximum of their
  durations.
  [`cooccur_codes()`](https://jmgirard.github.io/facs/reference/cooccur_codes.md)
  gives one row per ordered pair of codes, with the number of codings or
  bins that hold both (`both`), its rate, and `conditional`, the share
  of those with the first code, where the second could be scored, that
  also hold the second. A coding or bin where a code is `NA`, because
  the coding is `NA` or a visibility code hides the code, is left out of
  that code’s counts. So for the codings “6+12”, “12”, and “1”, code 12
  has `rate` 0.667, and the pair 6 then 12 has `conditional` 1, while 12
  then 6 has 0.5. A scheme that lists a code twice in `occurrence` is an
  error in both functions.

- New
  [`describe_intensity()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
  and
  [`describe_asymmetry()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
  count how often each code in `scheme$intensity` was scored with each
  intensity letter (A to E), and each code in `scheme$asymmetry` with
  each prefix letter. They take codings or bins and `by_id` as
  [`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md)
  does, and each needs at least one code in the part of the scheme it
  reads. They count each coding or bin where the code is present, so for
  a code also in `scheme$occurrence`, the counts add up to its `present`
  in
  [`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md).
  [`describe_intensity()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
  gives a row for every letter, and an `NA` row when a code was scored
  without a letter anywhere in `x`.
  [`describe_asymmetry()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
  counts a code without a prefix as “S” (symmetrical). The columns are
  `id` (with `by_id = TRUE`), `code`, `intensity` or `prefix`,
  `present`, `count`, and `share`, which is `count / present`, or `NA`
  when `present` is 0. A scheme whose part lists a code twice or holds
  `NA` is an error in these two functions and in
  [`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md)
  and
  [`cooccur_codes()`](https://jmgirard.github.io/facs/reference/cooccur_codes.md).

- [`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
  has a new argument, `match_intensity`. With `match_intensity = TRUE`,
  a code in both `scheme$occurrence` and `scheme$intensity` counts as
  agreed only when the coders gave it the same intensity letter, so
  “12B” against “12C”, or “12” against “12C”, counts as a disagreement
  on 12: both coders’ marks count toward the total, and neither is
  matched. This is how the FACS Investigator’s Guide recalculated its
  agreement ratios with a difference in intensity counted as a
  disagreement. So with a scheme that has 1 and 12 for occurrence and 12
  for intensity, “1+12B” against “1+12C” gives agreement 1 by default
  and 0.5 with `match_intensity = TRUE`. The default, `FALSE`, compares
  occurrence only.

- [`coding()`](https://jmgirard.github.io/facs/reference/coding.md) now
  drops an “AU” or “AD” label before a code number, and a leading zero
  from a code number, so “AU06+AU12B+AD19” reads as “6+12B+19”, “au 6 +
  au12” as “6+12”, and “L01B” as “L1B”. Before, labeled strings were
  invalid, and “L01B” kept its zero.
  [`check_coding()`](https://jmgirard.github.io/facs/reference/check_coding.md),
  which does no cleaning, still returns `FALSE` for “AU12”.

- [`coding()`](https://jmgirard.github.io/facs/reference/coding.md),
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html),
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  [`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  [`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  [`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md),
  and
  [`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
  are faster, because they now parse all codings together and do their
  counting with vector and matrix operations instead of a loop over
  codings. Times on 100,000 codings of one to three codes each, before
  and after (times depend on the computer and the codings):
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md) 3.6
  s and 0.4 s;
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) 12.5 s and
  0.1 s;
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  13.9 s and 0.2 s;
  [`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  14.8 s and 0.1 s;
  [`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  14.0 s and 0.1 s;
  [`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
  with two coders 379 s and 0.5 s.
  [`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
  with all 586 prototypes took 66 s for 10,000 codings and now takes 3.3
  s for 100,000. For scale, one hour of video at 30 frames per second is
  108,000 frames. Tests compare the new code with copies of the old on
  3,000 random codings (400 for
  [`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
  and 300 for
  [`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md))
  and find the same results, apart from the three changes in the next
  item.

- Three results change in small ways. `intensity(type = "character")`
  now always returns a character matrix; before, when no row held a
  scheme code and no row was `NA`, it returned a numeric matrix of 0.
  Because
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md) now
  drops leading zeros (see above), a code written as “01” or “L01B”
  counts as code 1 in
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  [`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  and
  [`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md);
  before, it got no column.
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md) now
  counts “1+01” and “0+00” as repeating a code number and refuses them;
  before, it accepted them.

- [`coding()`](https://jmgirard.github.io/facs/reference/coding.md) now
  matches mutually exclusive codes (the pairs in `facs_exclusives`) by
  code number, so a prefix or intensity letter in the string no longer
  lets a pair through, unless the table’s entry carries a letter itself
  (see the next item). Before, codes were matched as written: “5C+43”,
  “L5+43”, and “R5+L43” were accepted. Now they are refused like “5+43”,
  with an error, or `NA` with `error = FALSE`. Opposite side prefixes do
  not lift the exclusion, because the FACS Manual’s table gives no such
  exception.
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  uses the same check for its bins. Code that passed such strings to
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md),
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
  [`bins_to_events()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
  [`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md),
  or
  [`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
  (which reads prototype codes with
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md)) may
  now get an error. Results for codings that are valid under the new
  rules do not change.

- Letters in the entries of `facs_exclusives` set which codes a pair
  matches, following the FACS Manual’s Master Table of Alternative AUs
  (Ekman, Friesen, & Hager, 2002, pp. 455–456). An intensity letter in
  the table matches only that intensity: the table lists 7E, so “5+7D”
  is accepted, as it was before. A T (top lip) or B (bottom lip) prefix
  in the table matches a code in the string that has the same prefix or
  no T or B prefix, because a code with neither counts as both lips. So
  “16+28” is now refused (before, only “16+B28” was), while “16+T28” is
  accepted; “22+28” and “22+T28” are now refused, while “T22+B28” is
  accepted. For those who read `facs_exclusives` directly, it now has 46
  rows instead of 48: a duplicate 26/27 row is removed, and so is an
  S22/S28 row (S means symmetrical, not both lips), whose case T22/T28
  and B22/B28 now cover.
  [`?facs_exclusives`](https://jmgirard.github.io/facs/reference/facs_exclusives.md)
  explains the matching and cites the Manual.

- [`coding()`](https://jmgirard.github.io/facs/reference/coding.md) now
  refuses a string that scores 0 (neutral) with any action unit (AU) or
  action descriptor (AD), as in “0+12”, and a 0 or 74 (unscorable) with
  any prefix letter, as in “L0” or “R74”. These strings get an error, or
  `NA` from
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md) with
  `error = FALSE`, and an error from
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
  [`bins_to_events()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
  and
  [`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md).
  The FACS Manual (p. 350) says neutral cannot be scored with any AU or
  AD, and that neither 0 nor 74 is scored for one side. 0 with
  supplementary codes (those with type “SC” in `facs_codes`) is still
  accepted, as in “0+50” (speech) or “0+70” (brows and forehead not
  visible).

- [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  now gives a warning when an event coded 0 (neutral) overlaps in time
  an event with an AU or AD.
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
  refuses “0+12”, but before, the same thing in timed events passed
  without a message. The warning lists up to five rows coded 0, each
  with the rows it overlaps. The bins are unchanged: those the two
  events share drop the 0, as before. Overlap follows the same rules as
  the error for two events with the same code number, and supplementary
  codes, such as 50 or 70 to 74, can overlap a 0 event without a
  warning. The “Timed events and bins” article no longer suggests one 0
  event for the whole video, and suggests instead coding the neutral
  stretches before the first action and after the last one as 0 events,
  with `fill = "0"` for the gaps between.

- [`coding()`](https://jmgirard.github.io/facs/reference/coding.md) now
  gives a warning that lists code numbers not in `facs_codes`, such as
  99 or the 1978-edition codes 41, 42, and 44. It only warns, and keeps
  those strings unless they are invalid for another reason; before, it
  accepted them without a message. This matches what
  [`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md)
  already does for unofficial codes.
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  gives the warning once, naming
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  rather than
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md);
  [`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md)
  does the same, naming
  [`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md);
  and
  [`bins_to_events()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  warns as well.

- The [`coding()`](https://jmgirard.github.io/facs/reference/coding.md)
  error for repeated codes now names the right string:
  `coding(c("1+1", "2+4", "6+6"))` reported element 3 as “1+1” and now
  reports it as “6+6”.

- The
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  help page now says that a code a coding holds but the scheme does not
  list is left out without a message.

- In `prototypes`, matsumoto2008 surprise was three identical
  configurations of 1+2+5+26. It is now 1+2+5+25, 1+2+5+26, and
  1+2+5+25+26, following Table 13.1 of Matsumoto et al. (2008, p. 213),
  which gives surprise as 1, 2, and 5 with 25 or 26. Scores from
  [`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
  against these rows change; the number of rows (586) does not
  ([\#26](https://github.com/jmgirard/facs/issues/26)).

- The “Emotion prototypes” article now cites the paper and table each
  source in `prototypes` comes from, and the README lists the FACS
  Manual under References. No function changed.

- [`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
  now gives an `NA` coding, which marks an event that was not coded, an
  `NA` score for every configuration when `output = "all"` (the
  default). Before, it scored 0, the same as a coded event that shares
  no code with any configuration, so uncoded events, such as the `NA`
  bins that
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  gives for stretches no event covers, pulled down averages of scores
  across events. With `output = "closest"` or `"exact"`, an `NA` coding
  still gets no scores. Scores for coded events are the same.

- Errors from
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
  [`bins_to_events()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
  [`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md),
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md), and
  [`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md) now
  name the function you called, as in “Error in
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)”,
  not an internal one such as `validate_coding()`. `scheme(1)` and other
  input that is not a list now give “`x` must be a list.” in place of
  “is.list(x) is not TRUE”. Results are the same; only the messages
  change ([\#21](https://github.com/jmgirard/facs/issues/21)).

- A new article, “Emotion prototypes”, at
  <https://jmgirard.github.io/facs/articles/emotion-prototypes.html>,
  shows how to compare codings to the configurations in `prototypes`
  with
  [`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md).
  It describes the five sources, how to choose the rows to compare to,
  how to read the scores and the `output` choices, what the scheme and
  `uncoded` do with configurations that hold codes your study did not
  code, and how to build your own configurations with
  [`expand_optional()`](https://jmgirard.github.io/facs/reference/expand_optional.md).
  “Get started” links to it from its section on emotion prototypes. No
  function changed.

- A new article, “Agreement between coders”, at
  <https://jmgirard.github.io/facs/articles/coder-agreement.html>,
  explains specific agreement as
  [`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
  computes it and relates it to the agreement ratio in the FACS
  Investigator’s Guide. It shows how to read agreement per event, per
  code, per pair of coders, and with each coder left out, with two and
  three coders, missing codings, visibility codes, and binned codings.
  “Get started” links to it from its section on agreement. No function
  changed.

- A new article, “Timed events and bins”, at
  <https://jmgirard.github.io/facs/articles/events-and-bins.html>, shows
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  with continuous times and frames, events that touch or overlap,
  `fill`, and several videos in `id`. It shows how to code neutral (0),
  not visible or unscorable (70 to 74), and uncoded stretches, and what
  each gives in
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md).
  It also covers
  [`bins_to_events()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  and lining up two coders’ bins with
  [`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md).
  “Get started” links to it from its section on timed events. No
  function changed.

- The documentation is reworked. These changes alter no function. A new
  “Get started” vignette, on the package site at
  <https://jmgirard.github.io/facs/articles/facs.html>, shows how to
  read coding strings with
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md),
  choose a scheme, and get the occurrence, intensity, and asymmetry
  matrices, with a short example each of
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
  [`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md),
  and
  [`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md).
  The README is shorter and links to Get started and the function
  reference, which now groups the help pages by task.
  [`?facs`](https://jmgirard.github.io/facs/reference/facs-package.md)
  opens a package help page, and
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html) on codings
  has its own page,
  [`?tidy.facs_coding`](https://jmgirard.github.io/facs/reference/tidy.facs_coding.md),
  that describes the data frame it returns.

- Several help pages are rewritten.
  [`?compare_to_prototypes`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
  explains the Dice coefficient score and the `uncoded` and `output`
  arguments, and has examples. It said `uncoded` applied to codes in a
  coding as well as in a prototype, but it applies only to codes in the
  prototypes.
  [`?calc_specific_agreement`](https://jmgirard.github.io/facs/reference/calc_specific_agreement.md)
  lists the terms of its formula, has an example, and says it returns
  `NaN` when no coder assigned the category to an object that two or
  more coders coded.
  [`?facs_codes`](https://jmgirard.github.io/facs/reference/facs_codes.md)
  and
  [`?prototypes`](https://jmgirard.github.io/facs/reference/prototypes.md)
  describe each column in plain words, and every data set’s help page
  now has an example.

- The help page for
  [`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
  had a placeholder for `proto`. It now says `proto` must be a data
  frame with the columns `code`, `emotion`, and `config_num`, plus an
  optional `source`. It shows how to use some of the bundled
  `prototypes`, as in `prototypes[prototypes$source == "du2014", ]`, and
  how to build your own, with
  [`expand_optional()`](https://jmgirard.github.io/facs/reference/expand_optional.md)
  for configurations with optional codes. It pointed `scheme` to the
  nonexistent `facs_scheme()` and now points to
  [`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md).
  [`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
  now gives a clear error when `proto` is not a data frame or list, or
  lacks `code`, `emotion`, or `config_num`. Before, a `proto` without
  `code` failed with an unclear error about the length of the `'names'`
  attribute, and one without `emotion` or `config_num` gave blank or
  repeated names, such as `_1` or `joy_`.

- New
  [`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md)
  matches two or more coders’ binned codings, as data frames like the
  output of
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md),
  by ID and time. It returns one row per bin and one `facs_coding`
  column per coder (C1, C2, and so on, or `coder_names`). It keeps every
  bin that any coder has and gives a coder with no bin there an `NA`
  (uncoded) coding. Bins with `start` and `stop` must all share one
  width across coders, with edges at multiples of it counted from 0, as
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  makes them with one `width`.
  [`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
  now also takes these data frames directly and lines them up with
  [`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md).
  A bin that only one coder has gets `NaN` agreement in `per_event` and
  is left out of `overall`, as any event coded by fewer than two coders
  already is. Events are named by time, such as “\[0, 0.5)” or “frame
  10”, with the ID in front when the bins have an `id` column, unless
  `event_names` is given. Given codings,
  [`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
  still compares them by position, so two coders’
  `events_to_bins()$coding` columns of the same length are compared bin
  1 with bin 1 even when those bins are at different times, with no
  warning. To compare coders’ bins, pass each coder’s whole
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  data frame instead of its `$coding` column. Codings of different
  lengths now give a clear error instead of “‘dimnames’ applied to
  non-array”. The
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  help page no longer says coders’ bins must line up row for row.

- [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  and
  [`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  now give `NA` for the codes that a visibility code (70 to 74) hides,
  unless the coding also contains the hidden code. Before, they read
  such a coding as if every AU it did not contain were absent, so a
  stretch where the face could not be seen counted as no action. Each
  visibility code hides the codes in its area of the 2002 FACS Manual’s
  score sheet: 70 hides the brow AUs 1, 2, and 4, 71 the eye AUs and eye
  positions 61 to 66, 72 the lower face and mouth codes, and 73 and 74
  all of these. A side prefix, as in “L73”, hides the same codes as
  “73”, since an action could be on the side that cannot be seen. Head
  positions, AU 21 (neck tightener), and the supplementary codes are
  never hidden, and the visibility codes’ own
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  columns stay 1 or 0. For example, `occurrence(coding("70+1"), s)` with
  a scheme that has 1, 2, and 12 gives O01 = 1, O02 = NA, and O12 = 0.
  The
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  help page lists the codes each visibility code hides. Because
  [`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md)
  uses
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  a coder whose coding hides a code is now left out of the agreement on
  that code in that event.
  [`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  does not change, since it already gives `NA` for a code the coding
  does not contain, and codings with no code 70 to 74 give the same
  results as before.

- New
  [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  turns a data frame of timed FACS events (one code or combination per
  row, with `start` and `stop` columns) into one coding per temporal
  bin, such as one per video frame. A bin holds a code when the event
  covers the bin’s midpoint. A bin that no event covers is coded `NA`
  (uncoded), which FACS has no code for, so a stretch nobody coded, such
  as a gap between the segments a coder worked on, does not look like
  one coded neutral. Give neutral stretches as events coded “0”, or,
  when the events leave neutral stretches out, use `fill = "0"` to code
  every bin without an event as neutral. Codes 70 to 74 (part or all of
  the face not visible, or unscorable) go in as ordinary events and
  reach the bins under either `fill`. The help page explains how
  neutral, not visible or unscorable, and uncoded stretches differ,
  citing the 2002 FACS Manual. Times can be numbers in any unit, where
  `stop` itself is not included (for video at 30 frames per second timed
  in seconds, use `width = 1/30`), or whole frame numbers with
  `time = "frames"`. An optional `id` column lets one table hold several
  videos or coders, each converted on its own. The result’s `coding`
  column can go straight into
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  [`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  and
  [`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md).
  [`bins_to_events()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  does the reverse and gives no events for bins coded “0” or `NA`.

- The help page for `prototypes` said the data set has 606 rows. It has
  586, and the page now says so. The data does not change.

- The help page for `facs_codes` cited its source, the 2002 FACS Manual,
  with the subtitle of the 1978 edition (“A technique for the
  measurement of facial movement”). It now cites the 2002 Manual by its
  own title, “Facial action coding system: The manual”, and gives
  Hager’s middle initial. Only the help page changes.

- [`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
  now gives an `NA` score to any prototype that has AUs outside the
  scheme when `uncoded = "warn"` (the default), as its help page and
  warning say. Before, those prototypes were scored against all their
  AUs, including ones the scheme cannot record. With `scheme_aus_o`, 46
  of the 586 bundled prototypes now get `NA` and the other 540 are
  unchanged; with `scheme_full`, nothing changes. Under
  `output = "closest"`, these prototypes no longer appear. To score them
  on the AUs the scheme does cover, use `uncoded = "omit"`, which drops
  prototypes that have none of those AUs.

- [`check_coding()`](https://jmgirard.github.io/facs/reference/check_coding.md),
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md),
  [`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md),
  [`tidy()`](https://generics.r-lib.org/reference/tidy.html),
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  [`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  [`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  [`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md),
  and
  [`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
  now work when called as `facs::fn()` without first running
  [`library(facs)`](https://jmgirard.github.io/facs/). Before, they
  failed; for example, `facs::check_coding("1+2")` gave the error
  “object ‘facs_prefixes’ not found”. These functions also no longer
  pick up an object in your workspace that has the name of one of the
  package’s data sets, such as `prototypes` or `facs_prefixes`; they
  always use the package’s own. To compare codings with your own
  prototypes, pass them as `proto`
  ([\#6](https://github.com/jmgirard/facs/issues/6)).

- The nine exported functions that had no help page now have one, with
  examples:
  [`coding()`](https://jmgirard.github.io/facs/reference/coding.md),
  [`check_coding()`](https://jmgirard.github.io/facs/reference/check_coding.md),
  [`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md),
  [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  [`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  [`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md),
  [`agree_occurrence()`](https://jmgirard.github.io/facs/reference/agree_occurrence.md),
  [`expand_optional()`](https://jmgirard.github.io/facs/reference/expand_optional.md),
  and
  [`pull_numcodes()`](https://jmgirard.github.io/facs/reference/pull_numcodes.md).
  New help pages also cover `facs_prefixes` and `facs_suffixes` (one
  shared page that lists what each prefix and intensity letter means),
  `facs_exclusives`, and the ready-made schemes, which are listed on the
  [`?scheme_full`](https://jmgirard.github.io/facs/reference/scheme_full.md)
  page. Before, `R CMD check` warned that 26 exported objects were
  undocumented ([\#5](https://github.com/jmgirard/facs/issues/5)).

- The per-source datasets `cordaro2018`, `du2014`, `fig2002`,
  `keltner2019`, and `matsumoto2008` are removed, and calls such as
  `data(du2014)` no longer work. Every row of each one is in
  `prototypes`, where the `source` column names the source:
  `prototypes[prototypes$source == "du2014", ]` gives the rows that
  `du2014` had. The columns of `prototypes` are `source`, `emotion`,
  `emotion_type`, `config_num`, `config_type`, `code`, and `special`.
  `cordaro2018`, `fig2002`, `keltner2019`, and `matsumoto2008` had no
  `emotion_type` column, and `du2014` had no `special` column, so those
  columns are `NA` for their rows. The same four datasets stored an
  empty `special` as `""`, and in `prototypes` it is `NA`. Code that
  tested `special == ""` should test `is.na(special)` instead.

- `facs_inner`, `facs_insides`, and `facs_characters` are removed.
  Nothing in the package used them.

- `scheme_all_oia` is removed. It was identical to `scheme_full`, so use
  that instead. `scheme_occ` is renamed `scheme_all_o` to match the
  other scheme names, such as `scheme_all_oi` and `scheme_aus_o`. Its
  contents do not change: all 73 FACS codes, coded for occurrence only.

- [`pull_numcodes()`](https://jmgirard.github.io/facs/reference/pull_numcodes.md)
  now gives an error (“`x` must be a single string.”) when `x` holds
  more than one string. Before, `pull_numcodes(c("1+2", "4"))` returned
  `c(1L, 2L)` and silently ignored every string after the first. To get
  the numbers for each string, use `lapply(x, pull_numcodes)`.

- [`expand_optional()`](https://jmgirard.github.io/facs/reference/expand_optional.md)
  with `stringify = FALSE` now returns numeric vectors for numeric
  input. Before,
  `expand_optional(required = c(1, 3), optional = 2, stringify = FALSE)[[1]]`
  gave `c("1", "3")`, and it now gives `c(1, 3)`. If `required` and
  `optional` differ in type, the usual
  [`c()`](https://rdrr.io/r/base/c.html) coercion applies. The default
  `stringify = TRUE` output does not change for action units given as
  whole numbers or character strings, and neither do the bundled
  datasets built with this function, such as `prototypes`. A list passed
  as `required` or `optional` is now an error. Before, a list in
  `optional` produced strings such as “1+c(2, 3)”
  ([\#3](https://github.com/jmgirard/facs/issues/3)).

- The `prototypes` dataset holds emotion configurations from Table 10-1
  of the FACS Investigator’s Guide (Ekman, Friesen, & Hager, 2002). That
  table prints one disgust prototype as “9+16+15, 26”. The 15 is now
  read as a misprint for 25, which matches the table’s parallel
  “10\*+16+25, 26” row and the FACS Manual, where AU 16 is usually
  scored as 16+25. Among the disgust configurations with `source`
  `"fig2002"`, 9+15+16 and 9+15+16+26 are replaced by 9+16+25 and
  9+16+25+26, and 9+16+26 does not change. Results of
  [`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md),
  which uses `prototypes` by default, can change for codings that
  involve AUs 9 and 16.
  [`?prototypes`](https://jmgirard.github.io/facs/reference/prototypes.md)
  explains the correction and cites the pages.
