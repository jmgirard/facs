#' Official FACS codes
#'
#' The official codes of the 2002 Facial Action Coding System, one row per
#' code: the action units (AUs), the action descriptors (ADs) such as head
#' and eye positions, and the supplementary codes (SCs) such as the
#' visibility codes 70 to 74.
#'
#' @format ## `facs_codes`
#' A data frame with 73 rows and 5 columns:
#' \describe{
#'   \item{type}{The kind of code: `"AU"`, `"AD"`, or `"SC"`.}
#'   \item{number}{The code number, as written in a coding string.}
#'   \item{name}{The code's name, such as `"inner brow raiser"`.}
#'   \item{group}{The part of the face or kind of action, such as
#'     `"Upper Face"` or `"Head Position"`.}
#'   \item{chapter}{The chapter of the 2002 FACS Manual that describes the
#'     code.}
#' }
#' @source Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial action
#'   coding system: The manual. Research Nexus.
#' @seealso [scheme_full] for ready-made schemes built from these codes.
#' @examples
#' head(facs_codes)
#' facs_codes[facs_codes$group == "Upper Face", ]
"facs_codes"

#' Emotion configurations from published sources
#'
#' Emotion configurations from five published sources, one row per
#' configuration. Each configuration is a FACS coding string, such as
#' `"6+12"`, that the source links to an emotion. [compare_to_prototypes()]
#' compares codings to them. The `source` column names the source
#' (`"cordaro2018"`, `"du2014"`, `"fig2002"`, `"keltner2019"`, or
#' `"matsumoto2008"`), so `prototypes[prototypes$source == "du2014", ]` gives
#' one source's rows.
#'
#' @format ## `prototypes`
#' A data frame with 586 rows and 7 columns:
#' \describe{
#'   \item{source}{The source of the configuration.}
#'   \item{emotion}{The emotion's name, as the source gives it, such as
#'     `"happy"` or `"sadly.fearful"`.}
#'   \item{emotion_type}{For `du2014`, `"basic"` or `"compound"`; `NA` for
#'     the other sources.}
#'   \item{config_num}{A number that tells apart the configurations of one
#'     emotion within one source.}
#'   \item{config_type}{`"prototype"` or `"variant"`. In `du2014`, the first
#'     configuration of each emotion is its prototype, and the others, which
#'     add optional codes to it, are variants. `fig2002` uses the labels of its
#'     table, and `keltner2019` and `matsumoto2008` give only prototypes.
#'     Every `cordaro2018` configuration is `"ICP"`.}
#'   \item{code}{The configuration as a FACS coding string.}
#'   \item{special}{Other information the source gives with the
#'     configuration, such as behavior with no FACS code (`"deep breath"`) or
#'     a code's intensity or side (`"5B"`); `NA` where there is none.}
#' }
#' @details The `fig2002` configurations come from Table 10-1 of the FACS
#'   Investigator's Guide (Ekman, Friesen, & Hager, 2002, p. 174). The table
#'   prints one disgust prototype as "9+16+15, 26"; it is entered here as 9+16
#'   with 25, 26, or both, because the 15 is taken to be a misprint for 25.
#'   The FACS Manual scores AU 16 as 16+25 when it parts the lips, which it
#'   usually does (p. 113), and describes the combination 9+16+25 (p. 121).
#' @examples
#' table(prototypes$source)
#' prototypes[prototypes$emotion == "happy", c("source", "config_type", "code")]
"prototypes"


#' Ready-made coding schemes
#'
#' Coding schemes, as created by [scheme()], for common ways of coding FACS.
#' Each one says which codes were coded for occurrence, for intensity, and for
#' asymmetry. Codes come from [facs_codes]. Schemes with intensity leave out
#' of it the codes that have none: 0 and 70 to 74, which name no action, and
#' 45, 46, 63, 64, 68, 69, and 83, which the FACS Manual does not score for
#' intensity (see [coding()]).
#'
#' * `scheme_full`: all 73 codes, coded for occurrence and asymmetry, and 60
#'   of them for intensity.
#' * `scheme_all_oi`: all 73 codes, coded for occurrence, and 60 of them for
#'   intensity.
#' * `scheme_all_o`: all 73 codes, coded for occurrence only.
#' * `scheme_aus_oia`: the 33 action units (AUs), coded for occurrence and
#'   asymmetry, and 30 of them for intensity.
#' * `scheme_aus_oi`: the 33 AUs, coded for occurrence, and 30 of them for
#'   intensity.
#' * `scheme_aus_o`: the 33 AUs, coded for occurrence only.
#'
#' @format Objects of class `facs_scheme`: lists with numeric vectors
#'   `occurrence`, `intensity`, and `asymmetry`.
#' @seealso [scheme()] to build a scheme for other codes.
#' @examples
#' scheme_aus_o
#' summary(scheme_aus_oi)
"scheme_full"

#' @rdname scheme_full
#' @format NULL
"scheme_all_oi"

#' @rdname scheme_full
#' @format NULL
"scheme_all_o"

#' @rdname scheme_full
#' @format NULL
"scheme_aus_oia"

#' @rdname scheme_full
#' @format NULL
"scheme_aus_oi"

#' @rdname scheme_full
#' @format NULL
"scheme_aus_o"

#' Letters that can come before or after a FACS code
#'
#' The letters [coding()] accepts around a numeric code. A prefix letter
#' marks laterality, asymmetry, or movement, as in `L12` (left only), and a
#' suffix letter gives intensity, as in `12C`.
#'
#' @format ## `facs_prefixes`
#' A character vector of 18 prefix letters:
#' \describe{
#'   \item{U}{unilateral (generic)}
#'   \item{L, R}{unilateral, left or right only}
#'   \item{T, B}{unilateral, top or bottom only}
#'   \item{S}{symmetrical}
#'   \item{A}{asymmetrical (generic)}
#'   \item{V, W, X, Y, Z}{asymmetrical, left greater by 1 to 5 intensity
#'     levels}
#'   \item{G, H, I, J, K}{asymmetrical, right greater by 1 to 5 intensity
#'     levels}
#'   \item{M}{movement}
#' }
#'
#' @format ## `facs_suffixes`
#' A character vector of 5 intensity letters, from lowest to highest:
#' \describe{
#'   \item{A}{trace}
#'   \item{B}{slight}
#'   \item{C}{marked or pronounced}
#'   \item{D}{severe or extreme}
#'   \item{E}{maximum}
#' }
#' @seealso [intensity()] and [asymmetry()], which read these letters.
#' @examples
#' facs_prefixes
#' facs_suffixes
"facs_prefixes"

#' @rdname facs_prefixes
"facs_suffixes"

#' Pairs of mutually exclusive FACS codes
#'
#' Pairs of codes that cannot both appear in one coding, from the table of
#' alternative AUs in the FACS Manual (Ekman, Friesen, & Hager, 2002,
#' pp. 455-456). [coding()] refuses a coding that contains both codes in a
#' row, or sets it to `NA` when `error = FALSE`.
#'
#' Codes are matched by number, so a prefix or intensity letter in the coding
#' does not matter: `"5C+43"` and `"R5+L43"` are refused like `"5+43"`. A
#' letter in the table narrows the match:
#'
#' * An intensity letter, as in `7E`, matches only that intensity, so 5 is an
#'   alternative to 7 at intensity E but not at A to D.
#' * A `T` (top) or `B` (bottom) prefix matches a code in that lip, which is a
#'   code with the same prefix or with no `T` or `B` prefix, since such a code
#'   involves both lips. So 16 is an alternative to `28` and `B28` but not to
#'   `T28`, and the rows `T22`/`T28` and `B22`/`B28` refuse 22 and 28 in the
#'   same lip (as in `"22+28"` or `"22+T28"`) but allow `"T22+B28"`.
#'
#' @format ## `facs_exclusives`
#' A data frame with 46 rows and 2 columns:
#' \describe{
#'   \item{code1}{One code of the pair.}
#'   \item{code2}{The other code of the pair.}
#' }
#' @source Ekman, P., Friesen, W. V., & Hager, J. C. (2002). Facial action
#'   coding system: The manual. Research Nexus.
#' @examples
#' head(facs_exclusives)
#' coding(c("1+2", "5+43", "R5+L43", "5+7D", "16+T28"), error = FALSE)
"facs_exclusives"
