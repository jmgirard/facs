# Package index

## Codings

Read and check FACS coding strings, such as “1+2+L12C”.

- [`coding()`](https://jmgirard.github.io/facs/reference/coding.md) :
  Create a FACS coding object
- [`check_coding()`](https://jmgirard.github.io/facs/reference/check_coding.md)
  : Check the form of FACS coding strings
- [`pull_numcodes()`](https://jmgirard.github.io/facs/reference/pull_numcodes.md)
  : Pull the code numbers from a FACS coding string
- [`tidy(`*`<facs_coding>`*`)`](https://jmgirard.github.io/facs/reference/tidy.facs_coding.md)
  : Split FACS codings into their codes

## Coding schemes

Say which codes were coded for occurrence, intensity, and asymmetry.

- [`scheme()`](https://jmgirard.github.io/facs/reference/scheme.md) :
  Create a FACS coding scheme
- [`scheme_full`](https://jmgirard.github.io/facs/reference/scheme_full.md)
  [`scheme_all_oi`](https://jmgirard.github.io/facs/reference/scheme_full.md)
  [`scheme_all_o`](https://jmgirard.github.io/facs/reference/scheme_full.md)
  [`scheme_aus_oia`](https://jmgirard.github.io/facs/reference/scheme_full.md)
  [`scheme_aus_oi`](https://jmgirard.github.io/facs/reference/scheme_full.md)
  [`scheme_aus_o`](https://jmgirard.github.io/facs/reference/scheme_full.md)
  : Ready-made coding schemes

## Coding matrices

Turn codings into one column per code, and back.

- [`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  [`intensity()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  [`asymmetry()`](https://jmgirard.github.io/facs/reference/occurrence.md)
  : Turn FACS codings into matrices
- [`columns_to_coding()`](https://jmgirard.github.io/facs/reference/columns_to_coding.md)
  : Turn tables with one column per code into FACS codings

## Timed events and bins

Convert timed events to and from codings in temporal bins, such as video
frames.

- [`events_to_bins()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  [`bins_to_events()`](https://jmgirard.github.io/facs/reference/events_to_bins.md)
  : Convert between timed events and binned codings
- [`align_bins()`](https://jmgirard.github.io/facs/reference/align_bins.md)
  : Line up several coders' bins

## Describing codes

Count how often each code occurs, how long its events last, how often it
has each intensity letter and prefix, and which codes occur together.

- [`describe_codes()`](https://jmgirard.github.io/facs/reference/describe_codes.md)
  : Describe how often each FACS code occurs
- [`cooccur_codes()`](https://jmgirard.github.io/facs/reference/cooccur_codes.md)
  : Count how often FACS codes occur together
- [`describe_intensity()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
  [`describe_asymmetry()`](https://jmgirard.github.io/facs/reference/describe_intensity.md)
  : Describe the intensity letters and prefixes of each FACS code

## Agreement between coders

Measure how well coders agree on which codes were present, on their
intensity, and on when events start and stop.

- [`agree_description()`](https://jmgirard.github.io/facs/reference/agree_description.md)
  : Measure agreement between coders on FACS occurrence
- [`agree_intensity()`](https://jmgirard.github.io/facs/reference/agree_intensity.md)
  : Measure agreement between coders on FACS intensity
- [`agree_timing()`](https://jmgirard.github.io/facs/reference/agree_timing.md)
  : Measure agreement between coders on when FACS events start and stop
- [`calc_specific_agreement()`](https://jmgirard.github.io/facs/reference/calc_specific_agreement.md)
  : Calculate specific agreement

## Emotion prototypes

Compare codings to published emotion configurations.

- [`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
  : Compare codings to emotion prototypes
- [`prototypes`](https://jmgirard.github.io/facs/reference/prototypes.md)
  : Emotion configurations from published sources
- [`expand_optional()`](https://jmgirard.github.io/facs/reference/expand_optional.md)
  : Expand required and optional codes into every combination

## Reference data

The official FACS codes and the rules a coding string follows.

- [`facs_codes`](https://jmgirard.github.io/facs/reference/facs_codes.md)
  : Official FACS codes
- [`facs_exclusives`](https://jmgirard.github.io/facs/reference/facs_exclusives.md)
  : Pairs of mutually exclusive FACS codes
- [`facs_prefixes`](https://jmgirard.github.io/facs/reference/facs_prefixes.md)
  [`facs_suffixes`](https://jmgirard.github.io/facs/reference/facs_prefixes.md)
  : Letters that can come before or after a FACS code
