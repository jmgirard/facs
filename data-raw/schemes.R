# Codes with no intensity: 0 and 70 to 74 name no action, and the FACS Manual
# does not score 45, 46, 63, 64, 68, 69, or 83 for intensity
no_intensity <- c(0, 45, 46, 63, 64, 68, 69, 70:74, 83)

# All codes, all information
scheme_full <- 
  list(
    occurrence = facs_codes$number,
    intensity  = setdiff(facs_codes$number, no_intensity),
    asymmetry  = facs_codes$number
  ) |> 
  new_scheme() |> 
  validate_scheme()
usethis::use_data(scheme_full, overwrite = TRUE)


# All codes, occurrence and intensity only
scheme_all_oi <- 
  list(
    occurrence = facs_codes$number,
    intensity  = setdiff(facs_codes$number, no_intensity),
    asymmetry  = numeric()
  ) |> 
  new_scheme() |> 
  validate_scheme()
usethis::use_data(scheme_all_oi, overwrite = TRUE)

# All codes, occurrence only
scheme_all_o <- 
  list(
    occurrence = facs_codes$number,
    intensity  = numeric(),
    asymmetry  = numeric()
  ) |> 
  new_scheme() |> 
  validate_scheme()
usethis::use_data(scheme_all_o, overwrite = TRUE)

# AUs only, all information
scheme_aus_oia <- 
  list(
    occurrence = facs_codes$number[facs_codes$type == "AU"],
    intensity  = setdiff(facs_codes$number[facs_codes$type == "AU"], no_intensity),
    asymmetry  = facs_codes$number[facs_codes$type == "AU"]
  ) |> 
  new_scheme() |> 
  validate_scheme()
usethis::use_data(scheme_aus_oia, overwrite = TRUE)

# AUs only, occurrence and intensity only
scheme_aus_oi <- 
  list(
    occurrence = facs_codes$number[facs_codes$type == "AU"],
    intensity  = setdiff(facs_codes$number[facs_codes$type == "AU"], no_intensity),
    asymmetry  = numeric()
  ) |> 
  new_scheme() |> 
  validate_scheme()
usethis::use_data(scheme_aus_oi, overwrite = TRUE)

# AUs only, occurrence only
scheme_aus_o <- 
  list(
    occurrence = facs_codes$number[facs_codes$type == "AU"],
    intensity  = numeric(),
    asymmetry  = numeric()
  ) |> 
  new_scheme() |> 
  validate_scheme()
usethis::use_data(scheme_aus_o, overwrite = TRUE)
