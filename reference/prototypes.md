# Emotion configurations from published sources

Emotion configurations from five published sources, one row per
configuration. Each configuration is a FACS coding string, such as
`"6+12"`, that the source links to an emotion.
[`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
compares codings to them. The `source` column names the source
(`"cordaro2018"`, `"du2014"`, `"fig2002"`, `"keltner2019"`, or
`"matsumoto2008"`), so `prototypes[prototypes$source == "du2014", ]`
gives one source's rows.

## Usage

``` r
prototypes
```

## Format

### `prototypes`

A data frame with 586 rows and 7 columns:

- source:

  The source of the configuration.

- emotion:

  The emotion's name, as the source gives it, such as `"happy"` or
  `"sadly.fearful"`.

- emotion_type:

  For `du2014`, `"basic"` or `"compound"`; `NA` for the other sources.

- config_num:

  A number that tells apart the configurations of one emotion within one
  source.

- config_type:

  `"prototype"` or `"variant"`. In `du2014`, the first configuration of
  each emotion is its prototype, and the others, which add optional
  codes to it, are variants. `fig2002` uses the labels of its table, and
  `keltner2019` and `matsumoto2008` give only prototypes. Every
  `cordaro2018` configuration is `"ICP"`.

- code:

  The configuration as a FACS coding string.

- special:

  Other information the source gives with the configuration, such as
  behavior with no FACS code (`"deep breath"`) or a code's intensity or
  side (`"5B"`); `NA` where there is none.

## Details

The `fig2002` configurations come from Table 10-1 of the FACS
Investigator's Guide (Ekman, Friesen, & Hager, 2002, p. 174). The table
prints one disgust prototype as "9+16+15, 26"; it is entered here as
9+16 with 25, 26, or both, because the 15 is taken to be a misprint for
25. The FACS Manual scores AU 16 as 16+25 when it parts the lips, which
it usually does (p. 113), and describes the combination 9+16+25 (p.
121).

## Examples

``` r
table(prototypes$source)
#> 
#>   cordaro2018        du2014       fig2002   keltner2019 matsumoto2008 
#>            33           352           154            18            29 
prototypes[prototypes$emotion == "happy", c("source", "config_type", "code")]
#> # A tibble: 4 × 3
#>   source  config_type code      
#>   <chr>   <chr>       <fcs_cdng>
#> 1 du2014  prototype   12+25     
#> 2 du2014  variant     6+12+25   
#> 3 fig2002 prototype   6+12      
#> 4 fig2002 prototype   12        
```
