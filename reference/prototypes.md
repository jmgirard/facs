# List of all available emotion prototypes

Emotion configurations from five published sources, one row per
configuration. The `source` column names the source (`"cordaro2018"`,
`"du2014"`, `"fig2002"`, `"keltner2019"`, or `"matsumoto2008"`), so
`prototypes[prototypes$source == "du2014", ]` gives one source's rows.

## Usage

``` r
prototypes
```

## Format

### `prototypes`

A data frame with 586 rows and 7 columns:

- source:

  A string describing the source of the prototype.

- emotion:

  A string describing the name of the emotion.

- emotion_type:

  An optional string describing the emotion type.

- config_num:

  A numerical ID within each source-emotion combo.

- config_type:

  A string describing the configuration type.

- code:

  FACS coding string describing each configuration.

- special:

  A string with additional non-FACS information.

## Details

The `fig2002` configurations come from Table 10-1 of the FACS
Investigator's Guide (Ekman, Friesen, & Hager, 2002, p. 174). The table
prints one disgust prototype as "9+16+15, 26"; it is entered here as
9+16 with 25, 26, or both, because the 15 is taken to be a misprint for
25. The FACS Manual scores AU 16 as 16+25 when it parts the lips, which
it usually does (p. 113), and describes the combination 9+16+25 (p.
121).
