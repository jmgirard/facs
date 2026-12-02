# Emotion prototypes

Several published sources list the facial configurations they link to
emotions. A configuration is a coding string that a source gives for an
emotion, such as 6+12 for happiness.
[`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
scores how closely each of your codings matches each configuration. This
article describes the `prototypes` data that come with the package and
its five sources, how to choose the rows to compare to, how to read the
scores, what happens when a configuration holds codes your study did not
code, and how to build your own configurations with
[`expand_optional()`](https://jmgirard.github.io/facs/reference/expand_optional.md).
It covers occurrence only: the comparison uses code numbers and ignores
letters, so intensity and side play no part. It expands on the
“Comparing codings to emotion prototypes” section of the [Get
started](https://jmgirard.github.io/facs/articles/facs.md) article, and
it assumes you know coding strings, schemes, and
[`occurrence()`](https://jmgirard.github.io/facs/reference/occurrence.md)
from there.

``` r

library(facs)
```

## The prototypes data

`prototypes` is a data frame with one row per configuration. Its columns
are `source`, `emotion`, `emotion_type`, `config_num`, `config_type`,
`code`, and `special`. The `source` column says which of the five
sources a configuration comes from:

``` r

table(prototypes$source)
#> 
#>   cordaro2018        du2014       fig2002   keltner2019 matsumoto2008 
#>            33           352           154            18            29
```

Each source names its emotions in its own way, so the same emotion can
have different names in different sources:

``` r

happy <- prototypes$emotion %in% c("happy", "happiness", "joy")
prototypes[happy, c("source", "emotion", "config_num", "code")]
#>            source   emotion config_num            code
#> 10    cordaro2018 happiness          1 6+7+12+16+25+26
#> 11    cordaro2018 happiness          2 6+7+12+16+25+27
#> 34         du2014     happy          1           12+25
#> 35         du2014     happy          2         6+12+25
#> 421       fig2002     happy          1            6+12
#> 422       fig2002     happy          2              12
#> 550   keltner2019 happiness          1    6+7+12+25+26
#> 578 matsumoto2008 happiness          1            6+12
#> 579 matsumoto2008       joy          1            6+12
```

du2014 and fig2002 say “happy”, and cordaro2018, keltner2019, and
matsumoto2008 say “happiness”. matsumoto2008 lists both “happiness” and
“joy”, each as 6+12. To pick out one emotion across sources, you need to
list all of its names, as above.

du2014 comes from Table 1 of Du, Tao, and Martinez (2014), “Prototypical
AUs observed in each basic and compound emotion category.” The paper
defines 21 emotion categories: 6 basic, such as “happy” and “sad”, and
15 compound, each built from two basic ones. `emotion_type` holds this
label. Most compound names join the names of two basic emotions, as in
“sadly.fearful”, and three do not: “appalled”, “hatred”, and “awed”.
`emotion_type` is `NA` for the other sources.

`config_num` tells apart the configurations of one emotion within one
source, and `config_type` says what kind each one is:

``` r

table(prototypes$source, prototypes$config_type)
#>                
#>                 ICP prototype variant
#>   cordaro2018    33         0       0
#>   du2014          0        21     331
#>   fig2002         0        61      93
#>   keltner2019     0        18       0
#>   matsumoto2008   0        29       0
```

In Table 1 of du2014, the AUs outside parentheses were present in more
than 70% of the subjects, and the AUs in parentheses were seen in some
but not all subjects. The data take the first as required codes and the
second as optional codes, and they list every combination. The first
configuration of each emotion, with only the required codes, is its
prototype, and the rest are variants that add optional codes to it. So
du2014 has one prototype per emotion. For sad, the required codes are
4+15 and the optional codes are 1, 6, 11, and 17, which gives 2⁴ = 16
configurations:

``` r

sad <- prototypes[prototypes$source == "du2014" & prototypes$emotion == "sad", ]
sad$code
#>  [1] "4+15"           "1+4+15"         "4+6+15"         "4+11+15"       
#>  [5] "4+15+17"        "1+4+6+15"       "1+4+11+15"      "1+4+15+17"     
#>  [9] "4+6+11+15"      "4+6+15+17"      "4+11+15+17"     "1+4+6+11+15"   
#> [13] "1+4+6+15+17"    "1+4+11+15+17"   "4+6+11+15+17"   "1+4+6+11+15+17"
```

fig2002 comes from Table 10-1 of the FACS Investigator’s Guide (Ekman,
Friesen, & Hager, 2002, p. 174), which lists prototypes for six emotions
(surprise, fear, happy, sadness, disgust, and anger) and variants for
four of them, all but happy and disgust. `config_type` keeps the table’s
labels.

keltner2019 comes from a review that describes photographs of
prototypical facial-bodily expressions of 18 emotions (Keltner, Sauter,
Tracy, & Cowen, 2019, p. 139). Its Table 2 (pp. 140–145) gives the FACS
action units of each one, and the data take that column. Behaviors the
table does not score with FACS are in `special`.

matsumoto2008 comes from Table 13.1 of a chapter by Matsumoto, Keltner,
Shiota, O’Sullivan, and Frank (2008, p. 213), which lists anger,
contempt, disgust, fear, happiness, joy, sadness, and surprise. The data
take the table’s column of AUs found to be associated with each emotion
in research with humans, in which optional AUs are in parentheses. Where
the table says “or”, as in “9 or 10” for disgust, the data list each
code alone and both together. `config_type` labels every keltner2019 and
matsumoto2008 configuration “prototype”, including the matsumoto2008
ones with optional codes.

cordaro2018 comes from a paper that reports international core patterns
(ICPs), expressions of 22 emotions conserved across five cultures
(Cordaro et al., 2018, p. 75). An ICP is the set of action units that
appear at above-chance frequency across all cultures (p. 82), and every
cordaro2018 configuration is labeled “ICP”. Tables 4 and 5 (pp. 83–84)
give each emotion’s ICP. They have 23 rows because desire had two
stories, food and sex (p. 80), so the data hold “desire food” and
“desire sex”. Behaviors in the tables that are not FACS codes are in
`special`. Where a table gives a jaw drop, the data list one
configuration with 26 and one with 27.

The `special` column holds information a source gives that the
comparison does not use. Some of it is behavior with no FACS code, such
as “deep breath” and “fist in air” in cordaro2018 or “slouched posture,
head on hand” in keltner2019. Some of it is a code’s intensity or side,
such as “5B”, “U20”, or “12CD” in fig2002. Because only code numbers are
compared, configurations that differ only in `special` get the same
score. In fig2002, for example, the first fear prototype and the first
fear variant hold the same codes, and the variant adds that 20 is on one
side only (U20):

``` r

fear <- prototypes[prototypes$source == "fig2002" & prototypes$emotion == "fear", ]
fear[c(1, 11), c("config_num", "config_type", "code", "special")]
#>     config_num config_type          code special
#> 393          1   prototype 1+2+4+5+20+25    <NA>
#> 403         11     variant 1+2+4+5+20+25     U20
```

## Choosing rows

By default,
[`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
compares each coding to all 586 rows of `prototypes`, which gives 586
scores per coding. To compare to one source, or to only its prototypes,
give the `proto` argument those rows of `prototypes`. You can pick rows
by `source`, `emotion`, and `config_type` with ordinary indexing. Here
four codings are compared to the 21 du2014 prototypes:

``` r

x <- coding(c("6+12+25", "1+2+5+26", "4+15+17", "1+4"))
du <- prototypes[
  prototypes$source == "du2014" & prototypes$config_type == "prototype",
]
r <- compare_to_prototypes(x, scheme_all_o, proto = du)
```

The examples in this section and the two after it use `scheme_all_o`,
which covers every code, so that every configuration can be scored. The
section on codes your study did not code explains why the scheme
matters.

The result is a data frame with one row per coding and configuration, so
the 4 codings and 21 prototypes give 84 rows. `event` is the position of
the coding in `x`. `source`, `emotion`, and `config_num` are copied from
the configuration’s row of `proto`, and `score`, which the next section
explains, is in the last column. Here are the rows for the happy and
fearful prototypes:

``` r

nrow(r)
#> [1] 84
r_hf <- r[r$emotion %in% c("happy", "fearful"), ]
r_hf$score <- round(r_hf$score, 2)
r_hf
#>    event source emotion config_num score
#> 1      1 du2014   happy          1  0.80
#> 3      1 du2014 fearful          1  0.29
#> 22     2 du2014   happy          1  0.00
#> 24     2 du2014 fearful          1  0.25
#> 43     3 du2014   happy          1  0.00
#> 45     3 du2014 fearful          1  0.29
#> 64     4 du2014   happy          1  0.00
#> 66     4 du2014 fearful          1  0.67
```

With `output = "all"`, the default, the rows run through every
configuration for the first coding, then every configuration for the
second, and so on, in the order of the rows of `proto`. So
`matrix(r$score, nrow = length(x), byrow = TRUE)` gives a matrix with
one row per coding and one column per configuration, without row or
column names.

## Reading the scores

The score is the Dice coefficient: twice the number of codes the coding
and the configuration share, divided by the total number of codes in
both. It is 1 when they hold the same codes and 0 when they share none.
The first coding, 6+12+25, shares 12 and 25 with the happy prototype,
12+25, so its score is 2 × 2 / (3 + 2) = 0.8. The fourth coding, 1+4,
shares 1 and 4 with the fearful prototype, 1+4+20+25, so its score is 2
× 2 / (2 + 4) = 0.67.

With `output = "closest"`, only each coding’s rows with its highest
score are kept:

``` r

compare_to_prototypes(x, scheme_all_o, proto = du, output = "closest")
#>   event source               emotion config_num     score
#> 1     1 du2014                 happy          1 0.8000000
#> 2     2 du2014             surprised          1 0.7500000
#> 3     2 du2014 disgustedly.surprised          1 0.7500000
#> 4     2 du2014                  awed          1 0.7500000
#> 5     3 du2014                   sad          1 0.8000000
#> 6     3 du2014           sadly.angry          1 0.8000000
#> 7     4 du2014               fearful          1 0.6666667
#> 8     4 du2014         sadly.fearful          1 0.6666667
#> 9     4 du2014       sadly.surprised          1 0.6666667
```

Ties keep every tied configuration. The second coding, 1+2+5+26, shares
3 codes with each of three prototypes, so it has three rows, all scoring
0.75. Some du2014 prototypes hold the same codes, so they always tie.
Sad and sadly.angry are both 4+15, and fearful and sadly.fearful are
both 1+4+20+25, so the third and fourth codings cannot tell them apart.
The fourth coding also scores 0.67 with sadly.surprised, 1+4+25+26,
which shares 1 and 4 with it as well. `"closest"` gives no rows for a
coding whose best score is 0, since it shares no code with any
configuration. With `output = "exact"`, only the rows that score 1 are
kept, and none of these four codings has one.

An `NA` coding, for an event that was not coded, scores `NA` for every
configuration, so `"closest"` and `"exact"` give no rows for it. Here
event 2 has none:

``` r

compare_to_prototypes(coding(c("6+12+25", NA)), scheme_all_o, proto = du,
  output = "closest")
#>   event source emotion config_num score
#> 1     1 du2014   happy          1   0.8
```

## Mixing sources

When `proto` holds rows from more than one source, the `source` column
of the result says which source each row comes from. Here are the du2014
happy configurations and the keltner2019 happiness configuration:

``` r

two <- prototypes[
  prototypes$emotion %in% c("happy", "happiness") &
    prototypes$source %in% c("du2014", "keltner2019"),
]
two$code
#> [1] "12+25"        "6+12+25"      "6+7+12+25+26"
compare_to_prototypes(coding("6+12+25"), scheme_all_o, proto = two)
#>   event      source   emotion config_num score
#> 1     1      du2014     happy          1  0.80
#> 2     1      du2014     happy          2  1.00
#> 3     1 keltner2019 happiness          1  0.75
```

The coding matches the second du2014 configuration exactly. The
keltner2019 configuration, 6+7+12+25+26, holds all three of its codes
and two more, so the score is 2 × 3 / (3 + 5) = 0.75.

## Codes your study did not code

A coding cannot show a code that was not coded. If your study coded only
the 33 AUs, a coding never holds 53 (head up), even when the head went
up. So a configuration that holds 53 cannot be scored fairly against
your codings: a low score could mean the head did not go up or that
nobody looked.

[`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
uses the scheme’s occurrence vector to find these configurations. du2014
and matsumoto2008 use only AUs, but three sources also use other codes.
Most are head and eye positions:

``` r

other <- c(19, 52:57, 61, 64, 85)
facs_codes[facs_codes$number %in% other, c("number", "name")]
#>    number                 name
#> 19     19          tongue show
#> 46     52      head turn right
#> 47     53              head up
#> 48     54            head down
#> 49     55       head tilt left
#> 50     56      head tilt right
#> 51     57         head forward
#> 53     61       eyes turn left
#> 56     64            eyes down
#> 71     85 head nod up and down
```

cordaro2018 uses 53, 54, 57, and 85. fig2002 uses 54 and 64. keltner2019
uses all of them except 85. Take three keltner2019 configurations, and
compare a coding to them with `scheme_aus_o`, which covers the 33 AUs:

``` r

k <- prototypes[
  prototypes$source == "keltner2019" &
    prototypes$emotion %in% c("amusement", "happiness", "pride"),
]
k$code
#> [1] "6+7+12+25+26+53" "6+7+12+25+26"    "53+64"
compare_to_prototypes(coding("6+12+25"), scheme_aus_o, proto = k)
#> Warning: These codes appear in prototypes but not your scheme: [53,64]. Affected match
#> scores will be NA.
#>   event      source   emotion config_num score
#> 1     1 keltner2019 amusement          1    NA
#> 2     1 keltner2019 happiness          1  0.75
#> 3     1 keltner2019     pride          1    NA
```

By default (`uncoded = "warn"`), a configuration that holds a code
outside the scheme gets an `NA` score, and a warning lists those codes.
Amusement holds 53 and pride holds 53 and 64, so both are `NA`. With
`uncoded = "error"`, the function stops instead, with the same list of
codes.

With `uncoded = "omit"`, the codes outside the scheme are dropped from
the configurations before scoring, and a configuration left with no
codes is dropped with a message:

``` r

compare_to_prototypes(
  coding(c("6+12+25", "6+7+12+25+26")),
  scheme_aus_o,
  proto = k,
  uncoded = "omit"
)
#> Dropped 1 prototype(s) with no in-scheme AUs (unassessable in this scheme):
#> [pride_1].
#>   event      source   emotion config_num score
#> 1     1 keltner2019 amusement          1  0.75
#> 2     1 keltner2019 happiness          1  0.75
#> 3     2 keltner2019 amusement          1  1.00
#> 4     2 keltner2019 happiness          1  1.00
```

Pride had only 53 and 64, so it is gone. Without 53, amusement holds the
same codes as happiness, so the two always get the same score, and a
coding of 6+7+12+25+26 matches both exactly. `"omit"` compares your
codings to shortened configurations, which can match one another or
match nothing the source gave, so choose it knowingly.

If you compare codings to all 586 rows with `scheme_aus_o`, 46
configurations get `NA`. With `"omit"`, 3 are dropped, and the message
names them `cordaro2018_interest_1`, `keltner2019_pride_1`, and
`keltner2019_shame_1`.

Pass the scheme your study actually used. Then the warning lists the
codes your data cannot show, and with `output = "all"` the `NA` scores
mark the configurations that hold them. Use `scheme_all_o` only if you
coded every code.

## Building your own configurations

`proto` can be any data frame with the columns `code`, `emotion`, and
`config_num`, as long as each `code` is a valid coding string. An
optional `source` column is copied into the result; without one, the
result’s `source` is `NA`.
[`expand_optional()`](https://jmgirard.github.io/facs/reference/expand_optional.md)
lists every combination of some required codes and some optional ones,
from none of the optional codes to all of them, so there are 2^(n)
combinations for n optional codes:

``` r

expand_optional(required = c(6, 12), optional = c(7, 25))
#> [1] "6+12"      "6+7+12"    "6+12+25"   "6+7+12+25"
```

One way to build the data frame is to make one data frame per emotion,
with `config_num = seq_along(code)`, and combine them with
[`rbind()`](https://rdrr.io/r/base/cbind.html):

``` r

happy_codes <- expand_optional(required = c(6, 12), optional = c(7, 25))
surprise_codes <- c("1+2+5+26", "1+2+5+27")
my <- rbind(
  data.frame(
    emotion = "happy",
    config_num = seq_along(happy_codes),
    code = happy_codes
  ),
  data.frame(
    emotion = "surprise",
    config_num = seq_along(surprise_codes),
    code = surprise_codes
  )
)
my
#>    emotion config_num      code
#> 1    happy          1      6+12
#> 2    happy          2    6+7+12
#> 3    happy          3   6+12+25
#> 4    happy          4 6+7+12+25
#> 5 surprise          1  1+2+5+26
#> 6 surprise          2  1+2+5+27
compare_to_prototypes(
  coding(c("6+12+25", "1+2+5")),
  scheme_aus_o,
  proto = my,
  output = "closest"
)
#>   event source  emotion config_num     score
#> 1     1   <NA>    happy          3 1.0000000
#> 2     2   <NA> surprise          1 0.8571429
#> 3     2   <NA> surprise          2 0.8571429
```

The first coding matches the third happy configuration, 6+12+25,
exactly. The second shares 3 codes with each surprise configuration, so
both score 2 × 3 / (3 + 4) = 0.86.

Surprise is listed by hand because 26 and 27 cannot occur together. They
are one of the pairs in `facs_exclusives`.
`expand_optional(c(1, 2, 5), c(26, 27))` would include 1+2+5+26+27, and
[`compare_to_prototypes()`](https://jmgirard.github.io/facs/reference/compare_to_prototypes.md)
stops with an error that names that string:

``` r

bad <- expand_optional(c(1, 2, 5), c(26, 27))
bad
#> [1] "1+2+5"       "1+2+5+26"    "1+2+5+27"    "1+2+5+26+27"
compare_to_prototypes(
  coding("1+2+5"),
  scheme_aus_o,
  proto = data.frame(emotion = "surprise", config_num = 1:4, code = bad)
)
#> Error in `coding()`:
#> ! The following elements of `x` contain mutually-exclusive FACS codes:
#>   (4) "1+2+5+26+27". Check `facs_exclusives` for the full list of exclusive
#>   codes.
```

To keep the other combinations, `coding(bad, error = FALSE)` sets the
invalid strings to `NA`, which you can then drop. For “26 or 27 but not
both”, list the two configurations yourself, as above.

You can also add your own configurations to some of the bundled ones.
Take the columns `source`, `emotion`, `config_num`, and `code` from the
rows of `prototypes` you want, give your data frame a `source` of its
own, and bind them:

``` r

mine <- data.frame(
  source = "mine",
  emotion = "happy",
  config_num = 1,
  code = "6+12"
)
du_happy <- prototypes[
  prototypes$source == "du2014" & prototypes$emotion == "happy",
  c("source", "emotion", "config_num", "code")
]
both <- rbind(du_happy, mine)
compare_to_prototypes(coding("6+12"), scheme_aus_o, proto = both)
#>   event source emotion config_num score
#> 1     1 du2014   happy          1   0.5
#> 2     1 du2014   happy          2   0.8
#> 3     1   mine   happy          1   1.0
```

## References

Cordaro, D. T., Sun, R., Keltner, D., Kamble, S., Huddar, N., & McNeil,
G. (2018). Universals and cultural variations in 22 emotional
expressions across five cultures. *Emotion*, *18*(1), 75–93.
<https://doi.org/10.1037/emo0000302>

Du, S., Tao, Y., & Martinez, A. M. (2014). Compound facial expressions
of emotion. *Proceedings of the National Academy of Sciences*,
*111*(15), E1454–E1462. <https://doi.org/10.1073/pnas.1322355111>

Ekman, P., Friesen, W. V., & Hager, J. C. (2002). *Facial action coding
system: Investigator’s guide*. Research Nexus.

Keltner, D., Sauter, D., Tracy, J., & Cowen, A. (2019). Emotional
expression: Advances in basic emotion theory. *Journal of Nonverbal
Behavior*, *43*(2), 133–160.
<https://doi.org/10.1007/s10919-019-00293-3>

Matsumoto, D., Keltner, D., Shiota, M. N., O’Sullivan, M., & Frank, M.
G. (2008). Facial expressions of emotion. In M. Lewis, J. M.
Haviland-Jones, & L. F. Barrett (Eds.), *Handbook of emotions* (3rd ed.,
pp. 211–234). Guilford Press.
