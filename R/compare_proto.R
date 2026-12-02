#' Compare codings to emotion prototypes
#'
#' Scores how closely each coding matches each emotion configuration, such
#' as those in [prototypes]. Codings and configurations are compared on
#' occurrence only: which code numbers they contain, without prefix or
#' intensity letters. The score is the Dice coefficient, twice the number of
#' codes the two share divided by the total number of codes in both, so it
#' is 1 when they hold the same codes and 0 when they share none.
#'
#' @param x An object created by [coding()].
#' @param scheme An object created by [scheme()]. Its `occurrence` element
#'   says which codes were coded, which `uncoded` uses.
#' @param proto A data frame of prototypes, one row per configuration, with the
#'   columns `code` (a FACS coding string, as in `"6+12"`), `emotion`, and
#'   `config_num` (a number that tells apart the configurations of one
#'   emotion), and optionally `source`. These columns are copied into the
#'   result. Defaults to [prototypes]; to use some of them, give rows of it,
#'   as in `prototypes[prototypes$source == "du2014", ]`. To make your own,
#'   build a data frame with these columns; [expand_optional()] lists the
#'   combinations of a configuration with optional codes.
#' @param uncoded What to do when a configuration contains a code that is
#'   not in `scheme$occurrence`, so the coding could not have shown it:
#'   `"warn"` (the default) gives a warning and an `NA` score for each such
#'   configuration, `"error"` stops with an error, and `"omit"` drops those
#'   codes from the configurations before scoring, and drops a configuration
#'   left with no codes, with a message.
#' @param output Which rows to return: `"all"` (the default) for every
#'   configuration's score, `"exact"` for only the configurations that score
#'   1, or `"closest"` for only the configurations with each coding's highest
#'   score (none when the highest score is 0). Ties keep every tied
#'   configuration.
#' @return A data frame with one row per coding and configuration, in the
#'   order of the codings and then of the rows of `proto`, keeping the rows
#'   that `output` asks for. It has five columns: `event` (integer) is the
#'   position of the coding in `x`; `source`, `emotion`, and `config_num`
#'   come from the configuration's row of `proto`, with `source` `NA` when
#'   `proto` has no `source` column; and `score` is the Dice coefficient. An
#'   `NA` coding, for an event that was not coded, scores `NA` for every
#'   configuration, so `"exact"` and `"closest"` keep no rows for it. Names
#'   on `x` are not kept.
#' @examples
#' x <- coding(c("6+12", "1+2+5+26"))
#' du <- prototypes[prototypes$source == "du2014", ]
#' compare_to_prototypes(x, scheme_all_o, proto = du, output = "closest")
#'
#' # A scheme without 6 cannot score a configuration that contains it
#' s <- scheme(list(occurrence = c(12, 25), intensity = numeric(),
#'   asymmetry = numeric()))
#' happy <- du[du$emotion == "happy", ]
#' happy$code
#' compare_to_prototypes(coding("12+25"), s, proto = happy)
#' compare_to_prototypes(coding("12+25"), s, proto = happy, uncoded = "omit")
#' @export
compare_to_prototypes <- function(
  x,
  scheme,
  proto = facs::prototypes,
  uncoded = c("warn", "error", "omit"),
  output = c("all", "exact", "closest")
) {
  stopifnot(inherits(x, "facs_coding"))
  stopifnot(class(scheme) == "facs_scheme")
  if (!is.list(proto) ||
      !all(c("code", "emotion", "config_num") %in% names(proto))) {
    cli::cli_abort(
      "{.arg proto} must be a data frame with the columns {.field code}, {.field emotion}, and {.field config_num}."
    )
  }
  cols <- intersect(c("code", "emotion", "config_num", "source"), names(proto))
  if (length(unique(lengths(proto[cols]))) > 1) {
    cli::cli_abort(
      "The columns of {.arg proto} must all be the same length."
    )
  }
  uncoded <- match.arg(uncoded, c("warn", "error", "omit"), FALSE)
  output <- match.arg(output, c("all", "exact", "closest"), FALSE)

  # Columns are looked up by their exact names
  plist <- occ_list(coding(proto[["code"]]))
  names(plist) <- if (length(unique(proto[["source"]])) > 1) {
    paste(proto[["source"]], proto[["emotion"]], proto[["config_num"]], sep = "_")
  } else {
    paste(proto[["emotion"]], proto[["config_num"]], sep = "_")
  }

  # The row of proto that each element of plist comes from
  kept <- seq_along(plist)

  # Handle prototype codes not in the scheme
  scheme_codes <- scheme$occurrence
  outside <- setdiff(sort(unique(unlist(plist))), scheme_codes)
  # Under "warn", these prototypes cannot be scored and get NA
  unscorable <- uncoded == "warn" &
    vapply(plist, function(p) any(p %in% outside), logical(1))
  if (uncoded == "warn" && length(outside) > 0) {
    cli::cli_warn(paste0(
      "These codes appear in prototypes but not your scheme: [",
      paste(outside, collapse = ","),
      "]. Affected match scores will be NA.\n"
    ))
  } else if (uncoded == "error" && length(outside) > 0) {
    cli::cli_abort(paste0(
      "These codes appear in prototypes but not your scheme: [",
      paste(outside, collapse = ","),
      "].\n"
    ))
  } else if (uncoded == "omit") {
    plist <- lapply(plist, function(p) p[p %in% scheme_codes])
    empty <- lengths(plist) == 0
    if (any(empty)) {
      cli::cli_inform(paste0(
        "Dropped ",
        sum(empty),
        " prototype(s) with no in-scheme AUs ",
        "(unassessable in this scheme): [",
        paste(names(plist)[empty], collapse = ", "),
        "].\n"
      ))
      plist <- plist[!empty]
      kept <- kept[!empty]
    }
  }

  # Dice coefficient of each observed coding vs each prototype, in chunks of
  # codings so that the matrices stay small. Each chunk gives the rows it
  # keeps: the coding's position, the configuration's position in plist, and
  # the score, in order of coding and then of configuration.
  k <- length(plist)
  chunks <- split(seq_along(x), ceiling(seq_along(x) / 10000))
  parts <- lapply(chunks, function(rows) {
    scores <- dice_scores(x[rows], plist)
    if (any(unscorable)) scores[, unscorable] <- NA_real_
    # An NA coding was not coded, so it cannot be scored against anything
    scores[is.na(x[rows]), ] <- NA_real_
    if (output == "all") {
      return(list(
        event = rep(rows, each = k),
        config = rep.int(seq_len(k), length(rows)),
        score = as.vector(t(scores))
      ))
    }
    keep <- if (output == "exact") {
      !is.na(scores) & scores == 1
    } else {
      best <- scores
      best[is.na(best)] <- -Inf
      best <- if (k == 0) numeric(nrow(scores)) else
        best[cbind(seq_len(nrow(best)), max.col(best, ties.method = "first"))]
      !is.na(scores) & scores == best & best > 0
    }
    # Transposed, so that which() runs coding by coding
    hit <- which(t(keep))
    list(
      event = rows[(hit - 1) %/% k + 1],
      config = (hit - 1) %% k + 1,
      score = t(scores)[hit]
    )
  })
  event <- unlist(lapply(parts, `[[`, "event"), use.names = FALSE)
  config <- kept[unlist(lapply(parts, `[[`, "config"), use.names = FALSE)]
  source <- proto[["source"]]
  if (is.null(source)) source <- rep(NA_character_, length(proto[["code"]]))
  structure(
    list(
      event = as.integer(event),
      source = source[config],
      emotion = proto[["emotion"]][config],
      config_num = proto[["config_num"]][config],
      score = as.numeric(unlist(lapply(parts, `[[`, "score"), use.names = FALSE))
    ),
    class = "data.frame",
    row.names = c(NA_integer_, -length(event))
  )
}

# The code numbers in each coding, as integers
occ_list <- function(x) {
  p <- parse_codes(x)
  unname(split(
    as.integer(p$value), factor(p$event, levels = seq_along(x))
  ))
}

# A matrix with one row per coding in `x` and one column per element of
# `plist` (vectors of code numbers), holding the Dice coefficient: twice the
# number of codes the two share divided by the number of codes in both
dice_scores <- function(x, plist) {
  p <- parse_codes(x)
  n <- length(x)
  # Codes 0 to 99 as columns 1 to 100 of 0/1 incidence matrices
  xmat <- matrix(0, nrow = n, ncol = 100)
  xmat[cbind(p$event, p$value + 1)] <- 1
  pmat <- matrix(0, nrow = length(plist), ncol = 100)
  pmat[cbind(rep(seq_along(plist), lengths(plist)), unlist(plist) + 1)] <- 1
  shared <- xmat %*% t(pmat)
  total <- outer(rowSums(xmat), rowSums(pmat), "+")
  out <- (shared * 2) / total
  out[total == 0] <- NA_real_
  colnames(out) <- names(plist)
  out
}
