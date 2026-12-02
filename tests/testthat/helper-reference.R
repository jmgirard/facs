# Copies of the code before the speed work (columns-and-speed), kept so tests
# can check that the vectorized code gives the same results. Each function is
# renamed with a ref_ prefix.

ref_validate_coding <- function(x, error = TRUE, warn_unofficial = TRUE,
                            call = rlang::caller_env()) {
  # Remove all whitespace characters
  x <- gsub("\\s+", "", x)
  # Capitalize all letters
  x <- toupper(x)
  # Check for unallowed characters
  ccx <- check_coding(x)
  if (!all(ccx)) {
    msg <- paste0(
      "The following elements of `x` are not valid FACS codes: ",
      paste(paste0('(', which(!ccx), ') "', x[!ccx], '"'), collapse = ", ")
    )
    if (error) {
      cli::cli_abort(msg, call = call)
    } else {
      cli::cli_alert_danger(msg)
      x[!ccx] <- NA_character_
    }
  }
  # Split on plus signs
  x <- strsplit(x, split = "+", fixed = TRUE)
  # Check for duplicated codes
  cdx <- ref_check_duplicates(x)
  if (!all(cdx)) {
    msg <- paste0(
      "The following elements of `x` contain repeated FACS codes: ",
      paste(
        paste0(
          '(', which(!cdx), ') "',
          vapply(x[!cdx], paste, character(1), collapse = "+"),
          '"'
        ),
        collapse = ", "
      )
    )
    if (error) {
      cli::cli_abort(msg, call = call)
    } else {
      cli::cli_alert_danger(msg)
      x[!cdx] <- NA_character_
    }
  }
  # Check for exclusive codes
  cex <- check_exclusives(x)
  if (!all(cex)) {
    msg <- paste0(
      "The following elements of `x` contain mutually-exclusive FACS codes: ",
      paste(
        paste0(
          '(', which(!cex), ') "',
          sapply(x[!cex], function(x) paste(x, collapse = "+")),
          '"'
        ),
        collapse = ", "
      ),
      ". Check `facs_exclusives` for the full list of exclusive codes."
    )
    if (error) {
      cli::cli_abort(msg, call = call)
    } else {
      cli::cli_alert_danger(msg)
      x[!cex] <- NA_character_
    }
  }
  # Check the rules for 0 (neutral) and 74 (unscorable)
  cnx <- check_neutral(x)
  if (!all(cnx)) {
    msg <- paste0(
      "The following elements of `x` score 0 (neutral) with an AU or AD, ",
      "or give 0 or 74 (unscorable) a prefix letter: ",
      paste(
        paste0(
          '(', which(!cnx), ') "',
          vapply(x[!cnx], paste, character(1), collapse = "+"),
          '"'
        ),
        collapse = ", "
      ),
      "."
    )
    if (error) {
      cli::cli_abort(msg, call = call)
    } else {
      cli::cli_alert_danger(msg)
      x[!cnx] <- NA_character_
    }
  }
  # A visibility code is not scored with a code from its area, unless the
  # visibility code is for one side and the code is for the other
  areas <- list(
    "70" = c(1, 2, 4), "71" = c(5, 6, 7, 43, 45, 46, 61:66),
    "72" = c(8:20, 22:39)
  )
  areas[["73"]] <- areas[["74"]] <- unlist(areas, use.names = FALSE)
  cvx <- sapply(x, function(z) {
    side <- ifelse(grepl("^[A-Z]", z), substr(z, 1, 1), "")
    num <- gsub("[A-Z]", "", z)
    for (i in which(num %in% names(areas))) {
      for (j in seq_along(z)) {
        if (!num[j] %in% areas[[num[i]]]) next
        if (paste0(side[i], side[j]) %in% c("LR", "RL")) next
        return(FALSE)
      }
    }
    TRUE
  })
  if (!all(cvx)) {
    if (error) {
      cli::cli_abort("visibility code with a code from its area", call = call)
    } else {
      x[!cvx] <- NA_character_
    }
  }
  # Neutral and the visibility codes take no intensity letter
  cix <- sapply(x, function(z) {
    !any(grepl("^[A-Z]?(0|7[0-4])[A-E]$", z))
  })
  if (!all(cix)) {
    if (error) {
      cli::cli_abort("intensity letter on 0 or 70 to 74", call = call)
    } else {
      x[!cix] <- NA_character_
    }
  }
  # Warn about code numbers that are not official FACS codes
  if (warn_unofficial) warn_unofficial_codes(x, call = call)
  # Sort by numeric components
  x <- lapply(x, sort_by_numeric)
  # Recombine into string
  x <- lapply(x, function(z) paste(z, collapse = "+"))
  x <- unlist(x)
  x[x == "NA"] <- NA_character_
  # Return
  new_coding(x)
}

ref_check_duplicates <- function(x) {
  sapply(x, function(x) {
    # Remove all letters from the string
    x <- gsub("[A-Z]", "", x)
    # Check for duplicates
    length(x) == length(unique(x))
  })
}

ref_tidy <- function(x, ...) {
  lapply(x, ref_parse_coding)
}

# The reference tidy() list as one long data frame, the shape tidy() now gives
ref_tidy_long <- function(x) {
  r <- unname(ref_tidy(x))
  d <- do.call(rbind, r)
  data.frame(
    event = rep(seq_along(r), vapply(r, nrow, integer(1))),
    number = as.integer(d$occurrence),
    prefix = d$asymmetry,
    intensity = d$intensity,
    stringsAsFactors = FALSE
  )
}

ref_parse_coding <- function(x) {
  stopifnot(rlang::is_character(x, n = 1))
  # Split on pluses
  y <- strsplit(x, split = "+", fixed = TRUE)[[1]]
  # Extract each part
  prefixes <- ref_extract_prefixes(y)
  numcodes <- ref_extract_numcodes(y)
  suffixes <- ref_extract_suffixes(y)
  # Return
  data.frame(
    occurrence = numcodes,
    intensity = suffixes,
    asymmetry = prefixes
  )
}

ref_extract_prefixes <- function(x) {
  ref_find_matches(
    x,
    pattern = paste0(
      "^[",
      paste(facs::facs_prefixes, collapse = ""),
      "](?=\\d{1,2})"
    )
  )
}

ref_extract_numcodes <- function(x) {
  ref_find_matches(x, pattern = "\\d{1,2}")
}

ref_extract_suffixes <- function(x) {
  pattern <- paste0("\\d{1,2}([", paste(facs::facs_suffixes, collapse = ""), "])$")
  full_matches <- ref_find_matches(x, pattern)
  sub("^\\d{1,2}", "", full_matches)
}

ref_find_matches <- function(x, pattern) {
  if (all(is.na(x))) return(NA_character_)
  matches <- regexpr(pattern, x, perl = TRUE)
  result <- rep(NA_character_, length(x))
  result[matches > 0] <- regmatches(x, matches)
  result
}

ref_occurrence <- function(x, scheme) {
  # Validate input
  stopifnot(inherits(x, "facs_coding"))
  stopifnot(class(scheme) == "facs_scheme")
  stopifnot(length(scheme$occurrence) > 0)
  # Initialize the output matrix
  out <- matrix(0, nrow = length(x), ncol = length(scheme$occurrence))
  colnames(out) <- autopad(scheme$occurrence, prefix = "O")
  rownames(out) <- seq_along(x)
  # Populate the matrix
  tidy_x <- ref_tidy(x)
  for (i in seq_along(tidy_x)) {
    df <- tidy_x[[i]]
    if (all(is.na(df$occurrence))) {
      out[i, ] <- rep(NA_integer_, times = length(scheme$occurrence))
    } else {
      out[i, ] <- as.integer(scheme$occurrence %in% df$occurrence)
      out[i, scheme$occurrence %in% ref_hidden_codes(df$occurrence)] <- NA
    }
  }
  # Return
  out
}

ref_intensity <- function(x, scheme, type = "numerical") {
  # Validate input
  stopifnot(inherits(x, "facs_coding"))
  stopifnot(class(scheme) == "facs_scheme")
  stopifnot(length(scheme$intensity) > 0)
  type <- match.arg(type, choices = c("numerical", "character"))
  # Initialize the output matrix
  out <- matrix(0, nrow = length(x), ncol = length(scheme$intensity))
  colnames(out) <- autopad(scheme$intensity, prefix = "I")
  rownames(out) <- seq_along(x)
  # Populate the matrix
  tidy_x <- ref_tidy(x)
  for (i in seq_along(tidy_x)) {
    df <- tidy_x[[i]]
    # Match occurrences and intensities
    for (j in seq_len(nrow(df))) {
      coded_occ <- df$occurrence[[j]]
      coded_int <- df$intensity[[j]]
      if (all(is.na(coded_occ))) {
        out[i, ] <- rep(
          ifelse(type == "numerical", NA_integer_, NA_character_),
          times = length(scheme$intensity)
        )
      } else {
        # Find the column index in the output matrix
        if (coded_occ %in% scheme$intensity) {
          if (type == "numerical") {
            coded_int <- match(coded_int, c("A", "B", "C", "D", "E"))
          }
          out[i, which(scheme$intensity == coded_occ)] <- coded_int
        }
      }
    }
    out[i, scheme$intensity %in% ref_hidden_codes(df$occurrence)] <- NA
  }
  # Return
  out
}

ref_asymmetry <- function(x, scheme) {
  # Validate input
  stopifnot(inherits(x, "facs_coding"))
  stopifnot(class(scheme) == "facs_scheme")
  stopifnot(length(scheme$asymmetry) > 0)
  # Initialize the output matrix
  out <- matrix(
    NA_character_,
    nrow = length(x),
    ncol = length(scheme$asymmetry)
  )
  colnames(out) <- autopad(scheme$asymmetry, prefix = "A")
  rownames(out) <- seq_along(x)
  # Populate the matrix
  tidy_x <- ref_tidy(x)
  for (i in seq_along(tidy_x)) {
    df <- tidy_x[[i]]
    # Match occurrences and asymmetries
    for (j in seq_len(nrow(df))) {
      coded_occ <- df$occurrence[[j]]
      coded_sym <- df$asymmetry[[j]]
      if (all(is.na(coded_occ))) {
        out[i, ] <- rep(NA_character_, times = length(scheme$asymmetry))
      } else {
        # Find the column index in the output matrix
        if (coded_occ %in% scheme$asymmetry) {
          coded_sym <- ifelse(is.na(coded_sym), "S", coded_sym)
          out[i, which(scheme$asymmetry == coded_occ)] <- coded_sym
        }
      }
    }
  }
  # Return
  out
}

ref_agree_description <- function(
  ...,
  scheme,
  event_names = NULL,
  coder_names = NULL
) {
  inputs <- list(...)
  is_bins <- vapply(inputs, is.data.frame, logical(1))
  if (any(is_bins)) {
    if (!all(is_bins)) {
      cli::cli_abort(
        "Give {.fn agree_description} data frames of bins or codings, not both."
      )
    }
    bins <- align_bins(..., coder_names = coder_names)
    coder_names <- utils::tail(names(bins), length(inputs))
    if (is.null(event_names)) event_names <- bin_names(bins)
    inputs <- unname(as.list(bins[coder_names]))
  }
  if (length(unique(lengths(inputs))) > 1) {
    cli::cli_abort(
      "Each coding must have the same length, one element per event."
    )
  }
  occ_rel <- ref_prep_occ_reliability(
    inputs,
    scheme = scheme,
    event_names = event_names,
    coder_names = coder_names
  )
  new_agree(
    overall = ref_agree_overall(occ_rel),
    per_event = ref_agree_per_event(occ_rel),
    per_code = ref_agree_per_code(occ_rel),
    per_pair = ref_agree_per_pair(occ_rel),
    drop_one = ref_agree_drop_one(occ_rel),
    scheme = scheme
  )
}

ref_prep_occ_reliability <- function(
  inputs,
  scheme,
  event_names = NULL,
  coder_names = NULL
) {
  if (is.null(event_names)) {
    event_names <- autopad(seq_along(inputs[[1]]), prefix = "E")
  }
  if (is.null(coder_names)) {
    coder_names <- autopad(seq_along(inputs), prefix = "C")
  }
  allocc <- lapply(inputs, function(x) ref_occurrence(x, scheme))
  out <- simplify2array(allocc)
  dimnames(out)[c(1, 3)] <- list(event_names, coder_names)
  out
}

ref_agree_per_event <- function(occ_rel) {
  n_events <- dim(occ_rel)[[1]]
  out <- vector(mode = "double", length = n_events)
  names(out) <- dimnames(occ_rel)[[1]]
  for (i in seq_len(n_events)) {
    # Create analysis matrix explicitly to avoid drop errors
    code_coder_matrix <- matrix(
      occ_rel[i, , , drop = FALSE],
      nrow = dim(occ_rel)[[2]],
      ncol = dim(occ_rel)[[3]],
      dimnames = list(
        dimnames(occ_rel)[[2]],
        dimnames(occ_rel)[[3]]
      )
    )
    out[[i]] <- calc_specific_agreement(code_coder_matrix, category = 1)
  }
  out
}

ref_agree_per_code <- function(occ_rel) {
  n_codes <- dim(occ_rel)[[2]]
  out <- vector(mode = "double", length = n_codes)
  names(out) <- dimnames(occ_rel)[[2]]
  for (i in seq_along(out)) {
    # Create analysis matrix explicitly to avoid drop errors
    event_coder_matrix <- matrix(
      occ_rel[, i, , drop = FALSE],
      nrow = dim(occ_rel)[[1]],
      ncol = dim(occ_rel)[[3]],
      dimnames = list(
        dimnames(occ_rel)[[1]],
        dimnames(occ_rel)[[3]]
      )
    )
    out[[i]] <- calc_specific_agreement(event_coder_matrix, category = 1)
  }
  out[is.nan(out)] <- NA_real_
  out
}

ref_agree_per_pair <- function(occ_rel) {
  pairs <- utils::combn(dimnames(occ_rel)[[3]], m = 2)
  n_pairs <- ncol(pairs)
  out <- vector(mode = "double", length = n_pairs)
  names(out) <- apply(pairs, MARGIN = 2, function(x) paste(x, collapse = "_"))
  for (i in seq_along(out)) {
    out[[i]] <- ref_agree_overall(occ_rel[, , pairs[, i], drop = FALSE])
  }
  out
}

ref_agree_drop_one <- function(occ_rel) {
  n_coders <- dim(occ_rel)[[3]]
  out <- rep(NA_real_, length = n_coders)
  names(out) <- paste0("drop_", dimnames(occ_rel)[[3]])
  if (n_coders < 3) return(out)
  for (i in seq_along(out)) {
    out[[i]] <- ref_agree_overall(occ_rel[, , -i, drop = FALSE])
  }
  out
}

ref_agree_overall <- function(occ_rel) {
  mean(ref_agree_per_event(occ_rel), na.rm = TRUE)
}

ref_compare_to_prototypes <- function(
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
  uncoded <- match.arg(uncoded, c("warn", "error", "omit"), FALSE)
  output <- match.arg(output, c("all", "exact", "closest"), FALSE)

  # Tidy both sets of codes
  xlist <- ref_occ_list(ref_tidy(x))
  # Columns are looked up by their exact names
  plist <- ref_occ_list(ref_tidy(coding(proto[["code"]])))
  names(plist) <- if (length(unique(proto[["source"]])) > 1) {
    paste(proto[["source"]], proto[["emotion"]], proto[["config_num"]], sep = "_")
  } else {
    paste(proto[["emotion"]], proto[["config_num"]], sep = "_")
  }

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
    }
  }

  # Dice coefficient of each observed coding vs each prototype
  out <- lapply(xlist, function(xi) {
    vapply(
      plist,
      function(pi) {
        denom <- length(xi) + length(pi)
        if (denom == 0) NA_real_ else (length(intersect(xi, pi)) * 2) / denom
      },
      numeric(1)
    )
  })
  if (any(unscorable)) {
    out <- lapply(out, function(xi) replace(xi, unscorable, NA_real_))
  }
  # An NA coding was not coded, so it cannot be scored against anything
  not_coded <- is.na(x)
  out[not_coded] <- lapply(out[not_coded], function(xi) {
    xi[] <- NA_real_
    xi
  })

  # Reduce output if requested
  if (output == "exact") {
    out <- lapply(out, function(xi) xi[!is.na(xi) & xi == 1])
  } else if (output == "closest") {
    out <- lapply(out, function(xi) {
      m <- suppressWarnings(max(xi, na.rm = TRUE))
      if (!is.finite(m) || m == 0) xi[0] else xi[!is.na(xi) & xi == m]
    })
  }
  out
}

ref_occ_list <- function(x) {
  lapply(x, function(df) as.integer(df[["occurrence"]]))
}

# The codes that the visibility codes among `numcodes` hide, leaving out the
# codes that `numcodes` holds itself
ref_hidden_codes <- function(numcodes) {
  numcodes <- as.numeric(numcodes[!is.na(numcodes)])
  areas <- visibility_areas[names(visibility_areas) %in% numcodes]
  setdiff(unlist(areas, use.names = FALSE), numcodes)
}


# The reference compare_to_prototypes() list as one long data frame, the shape
# compare_to_prototypes() now gives, matching each score's name to its row
# of proto
ref_compare_long <- function(out, proto) {
  key <- if (length(unique(proto[["source"]])) > 1) {
    paste(proto[["source"]], proto[["emotion"]], proto[["config_num"]], sep = "_")
  } else {
    paste(proto[["emotion"]], proto[["config_num"]], sep = "_")
  }
  out <- unname(out)
  rows <- match(unlist(lapply(out, names)), key)
  source <- proto[["source"]]
  if (is.null(source)) source <- rep(NA_character_, length(key))
  data.frame(
    event = rep(seq_along(out), lengths(out)),
    source = source[rows],
    emotion = proto[["emotion"]][rows],
    config_num = proto[["config_num"]][rows],
    score = unname(unlist(out)),
    stringsAsFactors = FALSE
  )
}
