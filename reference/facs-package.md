# facs: Work with Facial Action Coding System (FACS) Data

Provides tools for data coded with the 2002 edition of the Facial Action
Coding System, as described by Ekman, Friesen, and Hager (2002). Coding
strings such as "1+2+L12C", in which codes can carry prefix letters
(such as L or R for side) and intensity letters from A to E, are read,
validated, and turned into occurrence, intensity, and asymmetry
matrices, and tables with one column per code, such as these matrices,
are turned back into coding strings. A coding scheme lists which codes
were coded for occurrence, intensity, and asymmetry, and ready-made
schemes are included. Timed events with start and stop times or frames
can be converted to and from codings in temporal bins such as video
frames. Codings and bins can be described by each code's base rate, the
number and duration of its events in bins, how often it occurs with each
other code, and how often it has each intensity and prefix letter.
Agreement between coders on occurrence is measured as specific agreement
(agreement on which codes were present), including for binned codings
whose coders covered different stretches. Agreement on intensity letters
is measured as exact agreement and with chance-adjusted statistics for
any number of coders, and agreement on when events start and stop is
measured within tolerance windows. Codings can also be compared on
occurrence to 586 emotion configurations (prototypes and their variants)
from five published sources, and reference data list the official FACS
codes, mutually exclusive code pairs, and the prefix and intensity
letters.

## See also

Useful links:

- <https://jmgirard.github.io/facs/>

- <https://github.com/jmgirard/facs>

- Report bugs at <https://github.com/jmgirard/facs/issues>

## Author

**Maintainer**: Jeffrey Girard <me@jmgirard.com>
([ORCID](https://orcid.org/0000-0002-7359-3746))

Authors:

- Jeffrey Girard <me@jmgirard.com>
  ([ORCID](https://orcid.org/0000-0002-7359-3746))
