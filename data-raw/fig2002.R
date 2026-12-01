## code to prepare `fig2002` dataset goes here
## Source: Table 10-1 of the FACS Investigator's Guide (Ekman, Friesen, & Hager,
## 2002, p. 174). The disgust prototype printed as "9+16+15, 26" is entered as
## 9+16 with optional 25 or 26: AU 16 usually parts the lips and is scored
## 16+25 (Manual, p. 113), and the Manual covers 9+16+25 (p. 121) alongside the
## table's parallel "10*+16+25, 26" row.
fig2002 <-
  read.csv("data-raw/fig2002_raw.csv") |>
  dplyr::mutate(
    required2 = expand_strings(required, delim = "+"),
    alternatives2 = expand_strings(alternatives, delim = ","),
    code = purrr::map2(
      .x = required2,
      .y = alternatives2,
      expand_alternatives
    )
  ) |>
  tidyr::unnest(cols = code) |>
  dplyr::select(emotion, code, config_type, special) |>
  dplyr::mutate(source = "fig2002", .before = 1) |>
  dplyr::mutate(code = coding(code, error = FALSE)) |> 
  tidyr::drop_na(code) |> 
  dplyr::mutate(
    .by = emotion,
    .before = config_type,
    config_num = dplyr::row_number()
  )
usethis::use_data(fig2002, overwrite = TRUE)
