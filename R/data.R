#' List of Official FACS Codes
#'
#' Information about each of the official FACS codes including action units
#' (AUs), action descriptors (ADs), and supplementary codes (SCs).
#'
#' @format ## `facs_codes`
#' A data frame with 73 rows and 5 columns:
#' \describe{
#'   \item{type}{Code type}
#'   \item{number}{Code number}
#'   \item{name}{Code name}
#'   \item{group}{Code group}
#'   \item{chapter}{Primary chapter from FACS 2002 manual}
#' }
#' @source Ekman, P., Friesen, W. V., & Hager, J. (2002). Facial action coding
#'   system: A technique for the measurement of facial movement. Research Nexus.
"facs_codes"

#' List of all available emotion prototypes
#'
#' Emotion configurations from five published sources, one row per
#' configuration. The `source` column names the source (`"cordaro2018"`,
#' `"du2014"`, `"fig2002"`, `"keltner2019"`, or `"matsumoto2008"`), so
#' `prototypes[prototypes$source == "du2014", ]` gives one source's rows.
#'
#' @format ## `prototypes`
#' A data frame with 606 rows and 7 columns:
#' \describe{
#'   \item{source}{A string describing the source of the prototype.}
#'   \item{emotion}{A string describing the name of the emotion.}
#'   \item{emotion_type}{An optional string describing the emotion type.}
#'   \item{config_num}{A numerical ID within each source-emotion combo.}
#'   \item{config_type}{A string describing the configuration type.}
#'   \item{code}{FACS coding string describing each configuration.}
#'   \item{special}{A string with additional non-FACS information.}
#' }
#' @details The `fig2002` configurations come from Table 10-1 of the FACS
#'   Investigator's Guide (Ekman, Friesen, & Hager, 2002, p. 174). The table
#'   prints one disgust prototype as "9+16+15, 26"; it is entered here as 9+16
#'   with 25, 26, or both, because the 15 is taken to be a misprint for 25.
#'   The FACS Manual scores AU 16 as 16+25 when it parts the lips, which it
#'   usually does (p. 113), and describes the combination 9+16+25 (p. 121).
"prototypes"


#' Ready-made coding schemes
#'
#' Coding schemes, as created by [scheme()], for common ways of coding FACS.
#' Each one says which codes were coded for occurrence, for intensity, and for
#' asymmetry. Codes come from [facs_codes].
#'
#' * `scheme_full`: all 73 codes, coded for occurrence, intensity, and
#'   asymmetry.
#' * `scheme_all_oi`: all 73 codes, coded for occurrence and intensity.
#' * `scheme_all_o`: all 73 codes, coded for occurrence only.
#' * `scheme_aus_oia`: the 33 action units (AUs), coded for occurrence,
#'   intensity, and asymmetry.
#' * `scheme_aus_oi`: the 33 AUs, coded for occurrence and intensity.
#' * `scheme_aus_o`: the 33 AUs, coded for occurrence only.
#'
#' @format Objects of class `facs_scheme`: lists with numeric vectors
#'   `occurrence`, `intensity`, and `asymmetry`.
#' @seealso [scheme()] to build a scheme for other codes.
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
"facs_prefixes"

#' @rdname facs_prefixes
"facs_suffixes"

#' Pairs of mutually exclusive FACS codes
#'
#' Pairs of codes that cannot both appear in one coding. [coding()] refuses a
#' coding that contains both codes in a row, or sets it to `NA` when
#' `error = FALSE`. Codes are matched as written, so a code given with a letter
#' (such as `7E`) matches only that exact code.
#'
#' @format ## `facs_exclusives`
#' A data frame with 48 rows and 2 columns:
#' \describe{
#'   \item{code1}{One code of the pair.}
#'   \item{code2}{The other code of the pair.}
#' }
"facs_exclusives"
