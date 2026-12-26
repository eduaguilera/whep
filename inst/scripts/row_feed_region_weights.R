# Re-derive the Rest-of-World Bouwman feed-region weights (whep#467).
#
# `.row_member_herds()` in R/feed_intake_build.R hardcodes the livestock each
# member of reporting bucket 999 carries, because deriving it needs a full
# `get_primary_production()` run and the bucket's membership only changes when
# the polities vintage is re-synced. This script re-derives it, so the table can
# be checked and refreshed rather than trusted.
#
# It reads pins and takes several minutes. Run it manually:
#   Rscript --vanilla inst/scripts/row_feed_region_weights.R

if (!isNamespaceLoaded("whep")) {
  devtools::load_all(quiet = TRUE)
}

.row_members <- function() {
  whep::polity_area_crosswalk |>
    tibble::as_tibble() |>
    dplyr::filter(
      !is.na(.data$area_code),
      .data$fabio_code == 999L,
      .data$area_code != 999L
    ) |>
    dplyr::distinct(
      polity_code = .data$polity_code,
      member_area_code = as.integer(.data$area_code),
      member_area_name = .data$area_name,
      region_bouwman = .data$region
    )
}

.row_compute_weights <- function(production, members) {
  lu <- dplyr::filter(production, .data$unit == "LU", !is.na(.data$value))
  joined <- if ("polity_code" %in% names(lu)) {
    dplyr::inner_join(
      lu,
      dplyr::filter(members, !is.na(.data$polity_code)),
      by = "polity_code"
    )
  } else {
    dplyr::inner_join(
      lu,
      dplyr::distinct(
        members,
        .data$member_area_code,
        .data$member_area_name,
        .data$region_bouwman
      ),
      by = c(area_code = "member_area_code"),
      keep = TRUE
    )
  }

  herds <- joined |>
    dplyr::summarise(
      livestock_units = round(sum(.data$value)),
      .by = c("member_area_code", "member_area_name", "region_bouwman")
    ) |>
    dplyr::arrange(dplyr::desc(.data$livestock_units))

  weights <- herds |>
    dplyr::filter(!is.na(.data$region_bouwman)) |>
    dplyr::summarise(
      livestock_units = sum(.data$livestock_units),
      .by = "region_bouwman"
    ) |>
    dplyr::mutate(
      total_lu = sum(.data$livestock_units),
      region_weight = dplyr::if_else(
        .data$total_lu > 0,
        .data$livestock_units / .data$total_lu,
        NA_real_
      )
    ) |>
    dplyr::select(-"total_lu") |>
    dplyr::arrange(dplyr::desc(.data$region_weight))

  list(herds = herds, weights = weights)
}

# Unfolding promotes each Rest-of-World member to its own polity_area_code, so
# the members' herds stop being summed into a single bucket row.
production <- suppressWarnings(get_primary_production())
members <- .row_members()

# Livestock units, not feed demand: the IPCC Tier-2 demand model is itself
# region-dependent, so weighting by demand would make the weights circular.
res <- .row_compute_weights(production, members)

print(as.data.frame(res$herds), digits = 10)
print(as.data.frame(res$weights), digits = 8)
