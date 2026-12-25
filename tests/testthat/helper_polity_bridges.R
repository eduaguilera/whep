# The reporting areas whose FABIO export code is 999 (Rest of World) and that
# are permanently unfolded onto their own `polity_area_code == area_code`
# (Policy 2, whep#680).
.promoted_row_members <- function() {
  cw <- as.data.frame(whep::polity_area_crosswalk)
  keep <- !is.na(cw$area_code) &
    !is.na(cw$fabio_code) &
    cw$fabio_code == 999L &
    cw$area_code != 999L &
    !is.na(cw$polity_code)
  cw <- cw[keep, , drop = FALSE]
  cw <- cw[!duplicated(cw$area_code), , drop = FALSE]
  tibble::tibble(
    area_code = as.integer(cw$area_code),
    shipped_bucket = as.integer(cw$fabio_code),
    area_code_expected = as.integer(cw$polity_area_code)
  ) |>
    dplyr::arrange(.data$area_code)
}

# The same set keyed by ISO3, for the bridges that join on `area_iso3c`.
.promoted_row_members_iso3 <- function() {
  cw <- as.data.frame(whep:::.polity_crosswalk())
  cw <- cw[cw$area_code %in% .promoted_row_members()$area_code, ]
  cw <- cw[!is.na(cw$area_iso3c), ]
  cw <- cw[!duplicated(cw$area_iso3c), ]
  tibble::tibble(
    area_iso3c = cw$area_iso3c,
    area_code_expected = as.integer(cw$polity_area_code)
  )
}
