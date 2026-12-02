#' Turn tables with one column per code into FACS codings
#'
#' `columns_to_coding()` is the reverse of [occurrence()], [intensity()], and
#' [asymmetry()]. It reads tables with one row per event and one column per
#' code, such as those functions' matrices or a spreadsheet with columns
#' `AU01`, `AU02`, and so on, and returns one coding per row.
#'
#' Each column's code number is the first run of digits in its name, so
#' `"O01"`, `"I12"`, `"AU12"`, `"AU12_c"`, and `"12"` all work, and `"AU01"`
#' gives code 1. Give only columns for codes: a column whose name has no
#' digits, such as `"frame"`, is an error, as are two columns of one argument
#' with the same number.
#'
#' A code is in a row's coding when its `occurrence` cell is 1. A code with no
#' `occurrence` column is in the coding when its `intensity` cell is above 0,
#' and a code with neither column when its `asymmetry` cell holds a letter.
#' The `intensity` cell then gives the code's intensity letter, and the
#' `asymmetry` cell its prefix letter. Cells that contradict each other are an
#' error that names the first code with such cells and up to five of its rows:
#'
#' * an `intensity` above 0 where `occurrence` is 0 or `NA`,
#' * an `intensity` of 0 where `occurrence` is 1, or
#' * an `asymmetry` letter for a code that is not in the coding.
#'
#' An `NA` cell adds nothing to the coding. A code that is `NA` in
#' `occurrence` is left out, a code that is in the coding with an `NA`
#' intensity has no intensity letter, and one with an `NA` asymmetry has no
#' prefix. A row that is `NA` in every column becomes an `NA` coding, which
#' marks an event that was not coded. This matches what [occurrence()] and its
#' siblings write: `NA` for an uncoded event and for the codes a visibility
#' code hides, and an `NA` intensity for a code coded without an intensity
#' letter. A row that has no code in its coding, and is not `NA` in every
#' column, gets `fill`.
#'
#' The strings are then read with [coding()], so its checks apply: for example,
#' a row with both 26 and 27 is an error, or `NA` with `error = FALSE`. The
#' error names `columns_to_coding()` and gives each such row's number and coding
#' string.
#'
#' A round trip gives back the codings. For a `facs_coding` object `x` and
#' `s <- scheme_full`,
#' `columns_to_coding(occurrence(x, s), intensity(x, s), asymmetry(x, s))`
#' returns the same codings as `x`, without its names, except that a code
#' written with an S prefix comes back without it, a code not in
#' [facs_codes] has no column and is lost, and an intensity letter on 45, 46,
#' 63, 64, 68, 69, or 83 is lost, since `scheme_full` has no `intensity`
#' column for them. Without `asymmetry`, the side letters are lost, so a
#' coding such as `"L73+R12"` comes back as `"12+73"`, which [coding()]
#' refuses because 73 with no side letter hides 12.
#'
#' @param occurrence,intensity,asymmetry Matrices or data frames with one row
#'   per event and one column per code, all with the same number of rows. Any
#'   of them may be `NULL`, but not all three.
#'
#'   * `occurrence` cells are 1 (present), 0 (absent), or `NA`, as numbers or
#'     as `TRUE` and `FALSE`.
#'   * `intensity` cells are whole numbers from 0 (absent) to 5, where 1 to 5
#'     stand for the intensity letters A to E, or the strings `"0"` and `"A"`
#'     to `"E"`, as `intensity(type = "character")` writes them, or `NA`.
#'     Other numbers, such as the continuous intensities some software
#'     estimates, are an error. The package does not choose a threshold for
#'     you, so round or threshold them first. Give columns that mark presence
#'     with 0 and 1 as `occurrence`, since in `intensity` a 1 means
#'     intensity A.
#'   * `asymmetry` cells are prefix letters from [facs_prefixes], `"S"`, or
#'     `NA`. `"S"` gives no prefix, since [asymmetry()] writes `"S"` for a
#'     code coded without one.
#' @param fill The coding given to a row with no code in its coding: `"0"`
#'   (neutral, the default) or `NA` (uncoded). Any other value is an error.
#' @param error If `TRUE` (the default), a row that [coding()] finds invalid
#'   is an error. If `FALSE`, it is reported in a message and set to `NA`.
#' @return An object of class `facs_coding`, like the output of [coding()],
#'   with one coding per row.
#' @seealso [occurrence()], [intensity()], and [asymmetry()] for the reverse.
#' @examples
#' # The matrices from occurrence() and its siblings give back the codings
#' x <- coding(c("1+2+L12C", "12", NA))
#' s <- scheme(list(occurrence = c(1, 2, 12), intensity = 12, asymmetry = 12))
#' columns_to_coding(occurrence(x, s), intensity(x, s), asymmetry(x, s))
#'
#' # One column per action unit, with intensities as numbers from 0 to 5
#' au <- data.frame(AU01 = c(0, 2, 0), AU12 = c(3, 0, 0))
#' columns_to_coding(intensity = au)
#' columns_to_coding(intensity = au, fill = NA)
#' @export
columns_to_coding <- function(occurrence = NULL, intensity = NULL,
                              asymmetry = NULL, fill = "0", error = TRUE) {
  tables <- list(
    occurrence = occurrence, intensity = intensity, asymmetry = asymmetry
  )
  tables <- tables[!vapply(tables, is.null, logical(1))]
  if (length(tables) == 0) {
    cli::cli_abort(
      "Give at least one of {.arg occurrence}, {.arg intensity}, or {.arg asymmetry}."
    )
  }
  if (!identical(fill, "0") &&
      !(is.atomic(fill) && length(fill) == 1 && is.na(fill) &&
        !is.nan(fill))) {
    cli::cli_abort("{.arg fill} must be {.code \"0\"} or {.code NA}.")
  }
  call <- rlang::current_env()
  cols <- lapply(names(tables), function(arg) {
    table_columns(tables[[arg]], arg, call = call)
  })
  names(cols) <- names(tables)
  n <- unique(vapply(cols, function(tab) length(tab$rows), integer(1)))
  if (length(n) > 1) {
    cli::cli_abort(
      "{.arg occurrence}, {.arg intensity}, and {.arg asymmetry} must have the same number of rows."
    )
  }
  occ <- if (!is.null(cols$occurrence)) read_occurrence(cols$occurrence)
  int <- if (!is.null(cols$intensity)) read_intensity(cols$intensity)
  asym <- if (!is.null(cols$asymmetry)) read_asymmetry(cols$asymmetry)

  codes <- sort(unique(unlist(lapply(cols, `[[`, "codes"))))
  all_na <- Reduce(`&`, lapply(cols, function(tab) {
    Reduce(`&`, lapply(tab$values, is.na), rep(TRUE, n))
  }))
  out <- rep("", n)
  for (code in codes) {
    key <- as.character(code)
    letter <- if (!is.null(int)) int[[key]]
    prefix <- if (!is.null(asym)) asym[[key]]
    present <- if (!is.null(occ[[key]])) {
      occ[[key]] %in% 1
    } else if (!is.null(letter)) {
      !is.na(letter) & letter != "0"
    } else {
      !is.na(prefix)
    }
    check_contradictions(present, occ[[key]], letter, prefix, code)
    if (!is.null(letter)) letter[is.na(letter) | letter == "0"] <- ""
    if (!is.null(prefix)) prefix[is.na(prefix) | prefix == "S"] <- ""
    cell <- rep_len(paste0(
      if (is.null(prefix)) "" else prefix, code,
      if (is.null(letter)) "" else letter
    ), n)
    add <- present & out != ""
    out[add] <- paste0(out[add], "+", cell[add])
    first <- present & out == ""
    out[first] <- cell[first]
  }
  out[out == ""] <- fill
  out[all_na] <- NA_character_
  validate_coding(out, error = error)
}

# The columns of a table as a list of vectors, with the code number read from
# each column's name
table_columns <- function(x, arg, call = rlang::caller_env()) {
  if (!is.matrix(x) && !is.data.frame(x)) {
    cli::cli_abort("{.arg {arg}} must be a matrix or a data frame.", call = call)
  }
  nms <- colnames(x)
  if (is.null(nms)) nms <- rep("", ncol(x))
  digits <- regmatches(nms, regexpr("[0-9]+", nms))
  has_digits <- grepl("[0-9]", nms)
  if (!all(has_digits)) {
    bad <- nms[!has_digits]
    bad[bad == ""] <- "(unnamed)"
    cli::cli_abort(
      c(
        "Each column of {.arg {arg}} must have a code number in its name.",
        "x" = "These do not: {.val {bad}}."
      ),
      call = call
    )
  }
  codes <- suppressWarnings(as.numeric(digits))
  if (any(codes > 99)) {
    bad <- nms[codes > 99]
    cli::cli_abort(
      c(
        "Code numbers in the column names of {.arg {arg}} must be from 0 to 99.",
        "x" = "These are not: {.val {bad}}."
      ),
      call = call
    )
  }
  if (anyDuplicated(codes)) {
    bad <- nms[codes %in% codes[duplicated(codes)]]
    cli::cli_abort(
      c(
        "Each column of {.arg {arg}} must have a different code number.",
        "x" = "These share one: {.val {bad}}."
      ),
      call = call
    )
  }
  values <- lapply(seq_len(ncol(x)), function(j) {
    v <- if (is.data.frame(x)) x[[j]] else x[, j]
    if (is.factor(v)) v <- as.character(v)
    # An empty column, such as read.csv() gives as logical for an empty
    # spreadsheet column, holds only NA cells, whatever its type
    if (all(is.na(v))) v <- rep(NA_character_, length(v))
    v
  })
  list(
    names = nms,
    codes = codes,
    values = values,
    rows = seq_len(nrow(x))
  )
}

# Each occurrence column as 1, 0, or NA, named by code number
read_occurrence <- function(tab, call = rlang::caller_env()) {
  out <- lapply(seq_along(tab$values), function(j) {
    v <- tab$values[[j]]
    if (is.logical(v)) v <- as.numeric(v)
    if (is.character(v) && all(is.na(v))) v <- as.numeric(v)
    if (!is.numeric(v) || any(!v %in% c(0, 1, NA))) {
      cli::cli_abort(
        "Cells of {.arg occurrence} must be 0 or 1 (or {.code NA}), not as in column {.val {tab$names[[j]]}}.",
        call = call
      )
    }
    v
  })
  names(out) <- tab$codes
  out
}

# Each intensity column as "0", a letter from A to E, or NA, named by code
# number
read_intensity <- function(tab, call = rlang::caller_env()) {
  out <- lapply(seq_along(tab$values), function(j) {
    v <- tab$values[[j]]
    name <- tab$names[[j]]
    if (is.numeric(v)) {
      if (any(!is.na(v) & v != round(v))) {
        cli::cli_abort(
          c(
            "Cells of {.arg intensity} must be whole numbers, not as in column {.val {name}}.",
            "i" = "Round or threshold continuous intensities first."
          ),
          call = call
        )
      }
      if (any(!v %in% c(0:5, NA))) {
        cli::cli_abort(
          "Cells of {.arg intensity} must be from 0 to 5, not as in column {.val {name}}.",
          call = call
        )
      }
      c("0", "A", "B", "C", "D", "E")[v + 1]
    } else if (is.character(v)) {
      v <- toupper(v)
      if (any(!v %in% c("0", "A", "B", "C", "D", "E", NA))) {
        cli::cli_abort(
          "Cells of {.arg intensity} must be {.val 0} or a letter from A to E, not as in column {.val {name}}.",
          call = call
        )
      }
      v
    } else {
      cli::cli_abort(
        "Column {.val {name}} of {.arg intensity} must be numbers or letters.",
        call = call
      )
    }
  })
  names(out) <- tab$codes
  out
}

# Each asymmetry column as a prefix letter, "S", or NA, named by code number
read_asymmetry <- function(tab, call = rlang::caller_env()) {
  out <- lapply(seq_along(tab$values), function(j) {
    v <- tab$values[[j]]
    ok <- c(facs::facs_prefixes, NA)
    if (!is.character(v) || any(!toupper(v) %in% ok)) {
      cli::cli_abort(
        "Cells of {.arg asymmetry} must be prefix letters from {.code facs_prefixes} (or {.code NA}), not as in column {.val {tab$names[[j]]}}.",
        call = call
      )
    }
    toupper(v)
  })
  names(out) <- tab$codes
  out
}

# Refuses cells that disagree about whether a code is in a row's coding
check_contradictions <- function(present, occ, letter, prefix, code,
                                 call = rlang::caller_env()) {
  report <- function(rows, what) {
    rows <- which(rows)
    where <- paste0(
      if (length(rows) > 1) "rows " else "row ",
      paste(utils::head(rows, 5), collapse = ", "),
      if (length(rows) > 5) ", and others" else ""
    )
    cli::cli_abort(paste0(what, ", for code {code} in ", where, "."), call = call)
  }
  if (!is.null(letter)) {
    bad <- !present & !is.na(letter) & letter != "0"
    if (any(bad)) {
      report(bad, "{.arg intensity} is above 0 where {.arg occurrence} is 0 or {.code NA}")
    }
    if (!is.null(occ)) {
      bad <- present & letter %in% "0"
      if (any(bad)) {
        report(bad, "{.arg intensity} is 0 where {.arg occurrence} is 1")
      }
    }
  }
  if (!is.null(prefix)) {
    bad <- !present & !is.na(prefix)
    if (any(bad)) {
      report(bad, "{.arg asymmetry} has a letter where the code is not present")
    }
  }
}
