#' Decompose cropland N surplus into size, intensity, and inefficiency
#' drivers
#'
#' @description
#' Decomposes the year-on-year change in Spain's cropland nitrogen (N)
#' surplus into three multiplicative drivers, following an additive LMDI
#' (logarithmic mean Divisia index) shift-share decomposition computed at
#' the national level:
#' - **Size**: national cropland area.
#' - **Intensity**: N input per hectare of cropland.
#' - **Inefficiency**: surplus fraction of inputs (1 - nitrogen use
#'   efficiency).
#'
#' Contributions are additive and residual-free: they sum exactly to the
#' observed change in cropland N surplus for every year-on-year transition.
#'
#' This is a simplified, national-only view (no provincial or destiny
#' breakdown); [decompose_specialization_cov()] still uses the
#' full province x destiny detail for its `cropland_province` and
#' `cropland_destiny` series.
#'
#' Still built from [create_n_prov_destiny()] and summed to national
#' afterwards (`.national_area_panel()`), even though the result is
#' national-only: unlike [decompose_destiny_mix()], this function does not
#' report a destiny breakdown, so the provincial `"export"` destiny's
#' inter-provincial/true-export ambiguity washes out in the total (every
#' destiny sums into the same national surplus regardless). Aquaculture
#' feed (#379) is the one thing this misses, since it is reported
#' nationally only and provincial data cannot carry it -- not switched to
#' [create_n_nat_destiny()] to pick it up, since that would need this
#' function's shared area-allocation machinery
#' ([decompose_specialization_cov()] also uses it, and needs real
#' provinces) to support two incompatible shapes for one small addition.
#'
#' @param n_prov_destiny Nitrogen flows tibble from
#'   [create_n_prov_destiny()]. If `NULL`, loaded automatically.
#' @param npp_ygpit Land use and area tibble from
#'   `whep_read_file("npp_ygpit")`. If `NULL`, loaded automatically.
#' @param codes_coefs Item and biomass coefficients tibble from
#'   `whep_read_file("codes_coefs")`. If `NULL`, loaded automatically.
#' @param by_period If `TRUE`, compares each reference period (each
#'   averaged across its ten years) against the immediately preceding
#'   one — 1860-1870 -> 1925-1935 -> 1960-1970 -> 2013-2023 — plus one
#'   extra transition spanning the full analysis window, 1860-1870
#'   straight to 2013-2023 (the total change) — instead of chaining year
#'   on year.
#' @param example If `TRUE`, return a small hardcoded output without
#'   downloading remote data. Default is `FALSE`.
#'
#' @return A tibble from [calculate_lmdi()] with columns `period`,
#'   `period_years`, `factor_label`, `component_type`, `additive`,
#'   `multiplicative`, and `multiplicative_log`.
#' @export
#'
#' @examples
#' decompose_cropland_surplus(example = TRUE)
decompose_cropland_surplus <- function(
  n_prov_destiny = NULL,
  npp_ygpit = NULL,
  codes_coefs = NULL,
  by_period = FALSE,
  example = FALSE
) {
  if (example) {
    return(.example_decomp_cropland())
  }
  if (is.null(n_prov_destiny)) {
    n_prov_destiny <- create_n_prov_destiny()
  }
  if (is.null(npp_ygpit)) {
    npp_ygpit <- whep_read_file("npp_ygpit")
  }
  if (is.null(codes_coefs)) {
    codes_coefs <- whep_read_file("codes_coefs")
  }

  panel <- .build_cropland_national_panel(
    n_prov_destiny,
    npp_ygpit,
    codes_coefs
  )
  .warn_if_sign_change(panel, surplus, character(0), "Cropland surplus")
  if (by_period) {
    panel <- .period_average_panel(panel, character(0))
  }

  identity <- .simple_area_identity("Cropland N surplus")
  .run_compartment_lmdi(panel, identity, by_period)
}


#' Decompose semi-natural agroecosystem N surplus into size, intensity,
#' and inefficiency drivers
#'
#' @description
#' Decomposes the year-on-year change in Spain's semi-natural agroecosystem
#' (grazing land, dehesa, and non-cropland vegetation) nitrogen (N) surplus
#' into three multiplicative drivers, following an additive LMDI
#' shift-share decomposition computed at the national level:
#' - **Size**: national semi-natural area.
#' - **Intensity**: N input per hectare of semi-natural land.
#' - **Inefficiency**: surplus fraction of inputs (1 - nitrogen use
#'   efficiency).
#'
#' No destiny factor is used because grazed and cut vegetation is assumed
#' to be overwhelmingly a single destiny (livestock feed).
#'
#' The land-use categories included (`Dehesa`, `Forest_high`, `Forest_low`,
#' `Other`, `Pasture_Shrubland`) are all of `npp_ygpit`'s non-cropland
#' categories, matching the existing `semi_natural_agroecosystems` box used
#' elsewhere in the package. Some of that land (e.g. `Forest_high`/
#' `Forest_low`) may not actually be grazed and can produce non-feed output
#' (firewood), which would call for its own destiny factor (as in
#' [decompose_cropland_surplus()]) rather than the single-destiny
#' assumption above; that refinement is not implemented here.
#'
#' This is a simplified, national-only view (no provincial breakdown).
#' Semi-natural surplus can turn negative (soil N mining) in some years.
#' LMDI relies on logarithms and cannot handle a series that changes sign
#' between two compared years; this function warns when that occurs
#' instead of silently returning `NA`, but does not implement the
#' Shapley/Sun alternative required for those cases.
#'
#' Still built from [create_n_prov_destiny()], for the same reason as
#' [decompose_cropland_surplus()]: no destiny breakdown is reported, so
#' every destiny (including `"export"`) sums into the same national
#' surplus regardless of whether it is correctly classified, and the one
#' thing provincial data cannot carry -- aquaculture feed, reported
#' nationally only (#379) -- remains omitted from this provincial aggregation.
#' A national overlay requires extending the shared area-allocation machinery
#' ([decompose_specialization_cov()] also uses it and needs real provinces);
#' no provincial aquaculture allocation is inferred here.
#'
#' @param n_prov_destiny Nitrogen flows tibble from
#'   [create_n_prov_destiny()]. If `NULL`, loaded automatically.
#' @param npp_ygpit Land use and area tibble from
#'   `whep_read_file("npp_ygpit")`. If `NULL`, loaded automatically.
#' @param by_period If `TRUE`, compares each reference period (each
#'   averaged across its ten years) against the immediately preceding
#'   one — 1860-1870 -> 1925-1935 -> 1960-1970 -> 2013-2023 — plus one
#'   extra transition spanning the full analysis window, 1860-1870
#'   straight to 2013-2023 (the total change) — instead of chaining year
#'   on year.
#' @param example If `TRUE`, return a small hardcoded output without
#'   downloading remote data. Default is `FALSE`.
#'
#' @return A tibble from [calculate_lmdi()] with columns `period`,
#'   `period_years`, `factor_label`, `component_type`, `additive`,
#'   `multiplicative`, and `multiplicative_log`.
#' @export
#'
#' @examples
#' decompose_semi_natural_surplus(example = TRUE)
decompose_semi_natural_surplus <- function(
  n_prov_destiny = NULL,
  npp_ygpit = NULL,
  by_period = FALSE,
  example = FALSE
) {
  if (example) {
    return(.example_decomp_seminat())
  }
  if (is.null(n_prov_destiny)) {
    n_prov_destiny <- create_n_prov_destiny()
  }
  if (is.null(npp_ygpit)) {
    npp_ygpit <- whep_read_file("npp_ygpit")
  }

  panel <- .build_seminat_nat_panel(n_prov_destiny, npp_ygpit)
  .warn_if_sign_change(panel, surplus, character(0), "Semi-natural surplus")
  if (by_period) {
    panel <- .period_average_panel(panel, character(0))
  }

  identity <- .simple_area_identity("Semi-natural N surplus")
  .run_compartment_lmdi(panel, identity, by_period)
}


#' Decompose livestock manure management losses into herd, feed,
#' excretion, and management-loss drivers
#'
#' @description
#' Decomposes the year-on-year change in nitrogen (N) lost from livestock
#' housing and manure storage (before any manure reaches land) into four
#' multiplicative drivers, computed at the national level: herd size,
#' feed N intake per livestock unit, excreted fraction of feed N
#' (1 - feed nitrogen use efficiency), and the management-loss fraction of
#' excreted N.
#'
#' This is a simplified, national-only view with no species breakdown
#' (no species-mix factor); [decompose_specialization_cov()] still
#' uses the full per-species detail for its `livestock_species` series.
#' Only livestock categories with a livestock-unit (LU) coefficient in
#' `livestock_units` are included in the underlying herd/feed/excretion
#' totals (currently Cattle_milk, Cattle_meat, Sheep, Goats, Horses,
#' Donkeys_mules, Pigs, Poultry, Rabbits); categories present in
#' `intake_ygiac`/`n_excretion_ygs` but absent from `livestock_units`
#' (e.g. "Fur animals", "Other", "Other_birds") are dropped.
#'
#' `n_prov_destiny` records manure already applied to land without
#' retaining which species it came from, so the management-loss fraction
#' has always been computed nationally, not per species.
#'
#' @param n_prov_destiny Nitrogen flows tibble from
#'   [create_n_prov_destiny()]. If `NULL`, loaded automatically.
#' @param intake_ygiac Feed intake tibble from
#'   `whep_read_file("intake_ygiac")`. If `NULL`, loaded automatically.
#' @param n_excretion_ygs Livestock excretion tibble from
#'   `whep_read_file("n_excretion_ygs")`. If `NULL`, loaded automatically.
#' @param stock_prod_ygps Livestock stock tibble from
#'   `whep_read_file("stock_prod_ygps")`. If `NULL`, loaded automatically.
#' @param livestock_units Livestock unit coefficients tibble from
#'   `whep_read_file("livestock_units")`. If `NULL`, loaded automatically.
#' @param by_period If `TRUE`, compares each reference period (each
#'   averaged across its ten years) against the immediately preceding
#'   one — 1860-1870 -> 1925-1935 -> 1960-1970 -> 2013-2023 — plus one
#'   extra transition spanning the full analysis window, 1860-1870
#'   straight to 2013-2023 (the total change) — instead of chaining year
#'   on year.
#' @param example If `TRUE`, return a small hardcoded output without
#'   downloading remote data. Default is `FALSE`.
#'
#' @return A tibble from [calculate_lmdi()] with columns `period`,
#'   `period_years`, `factor_label`, `component_type`, `additive`,
#'   `multiplicative`, and `multiplicative_log`.
#' @export
#'
#' @examples
#' decompose_manure_losses(example = TRUE)
decompose_manure_losses <- function(
  n_prov_destiny = NULL,
  intake_ygiac = NULL,
  n_excretion_ygs = NULL,
  stock_prod_ygps = NULL,
  livestock_units = NULL,
  by_period = FALSE,
  example = FALSE
) {
  if (example) {
    return(.example_decomp_manure())
  }
  if (is.null(n_prov_destiny)) {
    n_prov_destiny <- create_n_prov_destiny()
  }
  raw <- .default_raw_inputs(
    list(
      intake_ygiac = intake_ygiac,
      n_excretion_ygs = n_excretion_ygs,
      stock_prod_ygps = stock_prod_ygps,
      livestock_units = livestock_units
    ),
    keys = c(
      "intake_ygiac",
      "n_excretion_ygs",
      "stock_prod_ygps",
      "livestock_units"
    )
  )

  panel <- .build_manure_panel(
    n_prov_destiny,
    raw$intake_ygiac,
    raw$n_excretion_ygs,
    raw$stock_prod_ygps,
    raw$livestock_units
  ) |>
    .national_manure_panel()
  .warn_if_sign_change(panel, loss, character(0), "Manure losses")
  if (by_period) {
    panel <- .period_average_panel(panel, character(0))
  }

  identity <- .manure_identity()
  .run_compartment_lmdi(panel, identity, by_period)
}


#' Decompose urban nitrogen losses into population, per-capita, and
#' recycling drivers
#'
#' @description
#' Decomposes the year-on-year change in non-recycled human excreta
#' nitrogen (N) into three multiplicative drivers, computed at the
#' national level: population, per-capita excreted N (approximated by
#' per-capita food N consumption, since intake is approximately equal to
#' excretion), and the non-recycled fraction of excreted N.
#'
#' Only the `population_food` destiny is used as the excretion proxy.
#' `population_other_uses` (non-food industrial use, e.g. cotton/tobacco)
#' is deliberately excluded even though `.create_wastewater_surplus_df()`
#' in `grafs_plot_df.R` includes it: that material is not ingested, so it
#' cannot be assumed to leave the body as excreta, breaking the
#' intake-approximates-excretion logic this compartment relies on.
#' `population_food_inedible` -- the non-edible remainder
#' `.split_food_inedible_loss()` (n_prov_destiny.R) split out of
#' `population_food` (peel, bone, and similar trimmings) -- is excluded for
#' the same reason: it is never ingested, so it cannot leave the body as
#' excreta either. Unlike `population_other_uses`, it never reaches the
#' population's ingested-food quantity. The GRAFS diagram displays it through
#' `{CRP_PROCLOSS}`/`{LVSTCK_INEDIBLE}`; circularity retains whole delivered
#' food in its People compartment. These accounting/display conventions do
#' not establish the physical location at which refuse is generated.
#'
#' This compartment captures excreta loss only, not consumer food waste
#' (spoilage, plate waste and similar, once ingredients have already
#' reached the household) -- `n_prov_destiny` has no destiny for that.
#' Whether the `urban`/`People` recycling flows already folded in some food
#' waste from the original source is unconfirmed.
#'
#' @param n_prov_destiny Nitrogen flows tibble from
#'   [create_n_prov_destiny()]. If `NULL`, loaded automatically.
#' @param population_yg Population tibble from
#'   `whep_read_file("population_yg")`. If `NULL`, loaded automatically.
#' @param by_period If `TRUE`, compares each reference period (each
#'   averaged across its ten years) against the immediately preceding
#'   one — 1860-1870 -> 1925-1935 -> 1960-1970 -> 2013-2023 — plus one
#'   extra transition spanning the full analysis window, 1860-1870
#'   straight to 2013-2023 (the total change) — instead of chaining year
#'   on year.
#' @param example If `TRUE`, return a small hardcoded output without
#'   downloading remote data. Default is `FALSE`.
#'
#' @return A tibble from [calculate_lmdi()] with columns `period`,
#'   `period_years`, `factor_label`, `component_type`, `additive`,
#'   `multiplicative`, and `multiplicative_log`.
#' @export
#'
#' @examples
#' decompose_urban_losses(example = TRUE)
decompose_urban_losses <- function(
  n_prov_destiny = NULL,
  population_yg = NULL,
  by_period = FALSE,
  example = FALSE
) {
  if (example) {
    return(.example_decomp_urban())
  }
  if (is.null(n_prov_destiny)) {
    n_prov_destiny <- create_n_prov_destiny()
  }
  if (is.null(population_yg)) {
    population_yg <- whep_read_file("population_yg") |>
      .forwardfill_population(max(
        as.numeric(n_prov_destiny$year),
        na.rm = TRUE
      ))
  }

  panel <- .build_urban_panel(n_prov_destiny, population_yg)
  .warn_if_sign_change(panel, loss, character(0), "Urban losses")
  if (by_period) {
    panel <- .period_average_panel(panel, character(0))
  }

  identity <- .urban_identity()
  .run_compartment_lmdi(panel, identity, by_period)
}


#' Decompose total territorial N losses into compartments and mechanisms
#'
#' @description
#' Runs the cropland ([decompose_cropland_surplus()]), semi-natural
#' ([decompose_semi_natural_surplus()]), manure ([decompose_manure_losses()]),
#' and urban ([decompose_urban_losses()]) decompositions, then combines
#' them into two cumulative, year-on-year contribution series:
#' - `by_compartment`: change in total territorial N losses attributed to
#'   each of the four compartments.
#' - `by_mechanism`: the same total change regrouped across compartments
#'   into scale, intensification, and efficiency (population and
#'   per-capita excretion are grouped under scale, since together they
#'   represent total human N throughput). Cropland, semi-natural, and
#'   manure no longer carry a spatial/destiny/species-mix factor (see
#'   their own simplified decompositions), so no factor currently maps to
#'   a "specialization" mechanism — that signal now lives only in
#'   [decompose_specialization_cov()] and
#'   [decompose_crop_livestock_conn()].
#'
#' @param n_prov_destiny Nitrogen flows tibble from
#'   [create_n_prov_destiny()], shared across all four compartments. If
#'   `NULL`, loaded automatically.
#' @param raw Named list overriding any of the raw inputs shared across
#'   compartments (`npp_ygpit`, `codes_coefs`, `intake_ygiac`,
#'   `n_excretion_ygs`, `stock_prod_ygps`, `livestock_units`,
#'   `population_yg`). Missing elements are loaded automatically.
#' @param example If `TRUE`, return a small hardcoded output without
#'   downloading remote data. Default is `FALSE`.
#'
#' @return A named list with tibbles `detail` (per-compartment LMDI
#'   output, with `compartment` and `mechanism` columns added),
#'   `by_compartment`, and `by_mechanism` (each with `t0`,
#'   `contribution_mgn`, and `cumulative_mgn`).
#' @export
#'
#' @examples
#' decompose_terr_losses(example = TRUE)
decompose_terr_losses <- function(
  n_prov_destiny = NULL,
  raw = NULL,
  example = FALSE
) {
  if (example) {
    return(.example_decomp_terr())
  }
  if (is.null(n_prov_destiny)) {
    n_prov_destiny <- create_n_prov_destiny()
  }
  if (is.null(raw)) {
    raw <- list()
  }
  raw <- .default_raw_inputs(raw, keys = names(.raw_input_loaders()))

  compartments <- list(
    cropland = decompose_cropland_surplus(
      n_prov_destiny,
      raw$npp_ygpit,
      raw$codes_coefs
    ),
    semi_natural = decompose_semi_natural_surplus(
      n_prov_destiny,
      raw$npp_ygpit
    ),
    manure = decompose_manure_losses(
      n_prov_destiny,
      raw$intake_ygiac,
      raw$n_excretion_ygs,
      raw$stock_prod_ygps,
      raw$livestock_units
    ),
    urban = decompose_urban_losses(n_prov_destiny, raw$population_yg)
  )

  detail <- purrr::imap(compartments, ~ dplyr::mutate(.x, compartment = .y)) |>
    purrr::list_rbind() |>
    .tag_mechanism() |>
    .add_period_start()

  list(
    detail = detail,
    by_compartment = .cumulate_series(
      detail,
      "compartment",
      target_only = TRUE
    ),
    by_mechanism = .cumulate_series(detail, "mechanism", target_only = FALSE)
  )
}


#' Decompose territorial N losses by reference period (chained)
#'
#' @description
#' Runs the same four compartments as [decompose_terr_losses()],
#' but comparing each reference period (each averaged across its ten
#' years) against the immediately preceding one — 1860-1870 ->
#' 1925-1935 -> 1960-1970 -> 2013-2023 — plus one extra transition
#' spanning the full analysis window, 1860-1870 straight to 2013-2023
#' (the total change), instead of chaining year on year. This is the
#' periodised table recommended alongside the main chained figure in the
#' decomposition proposal (section 12), summarizing the four historical
#' phases rather than following the full 160-year trajectory.
#'
#' @param n_prov_destiny Nitrogen flows tibble from
#'   [create_n_prov_destiny()], shared across all four compartments. If
#'   `NULL`, loaded automatically.
#' @param raw Named list overriding any of the raw inputs shared across
#'   compartments (`npp_ygpit`, `codes_coefs`, `intake_ygiac`,
#'   `n_excretion_ygs`, `stock_prod_ygps`, `livestock_units`,
#'   `population_yg`). Missing elements are loaded automatically.
#' @param example If `TRUE`, return a small hardcoded output without
#'   downloading remote data. Default is `FALSE`.
#'
#' @return A named list with tibbles `detail` (per-compartment LMDI
#'   output, with `compartment` and `mechanism` columns added),
#'   `by_compartment`, and `by_mechanism` (each with `period` — one of
#'   "1865-1930", "1930-1965", "1965-2018", "Total (1865-2018)", the mean
#'   year of each reference window (1865 = mean of 1860-1870, and so on)
#'   — plus `contribution_mgn`, `period_years`, and
#'   `contribution_per_yr_mgn`, the per-year-normalized value used for
#'   plotting).
#' @export
#'
#' @examples
#' decompose_terr_losses_periods(example = TRUE)
decompose_terr_losses_periods <- function(
  n_prov_destiny = NULL,
  raw = NULL,
  example = FALSE
) {
  if (example) {
    return(.example_decomp_terr_periods())
  }
  if (is.null(n_prov_destiny)) {
    n_prov_destiny <- create_n_prov_destiny()
  }
  if (is.null(raw)) {
    raw <- list()
  }
  raw <- .default_raw_inputs(raw, keys = names(.raw_input_loaders()))

  compartments <- list(
    cropland = decompose_cropland_surplus(
      n_prov_destiny,
      raw$npp_ygpit,
      raw$codes_coefs,
      by_period = TRUE
    ),
    semi_natural = decompose_semi_natural_surplus(
      n_prov_destiny,
      raw$npp_ygpit,
      by_period = TRUE
    ),
    manure = decompose_manure_losses(
      n_prov_destiny,
      raw$intake_ygiac,
      raw$n_excretion_ygs,
      raw$stock_prod_ygps,
      raw$livestock_units,
      by_period = TRUE
    ),
    urban = decompose_urban_losses(
      n_prov_destiny,
      raw$population_yg,
      by_period = TRUE
    )
  )

  detail <- purrr::imap(compartments, ~ dplyr::mutate(.x, compartment = .y)) |>
    purrr::list_rbind() |>
    .tag_mechanism()

  list(
    detail = detail,
    by_compartment = .aggregate_period_series(
      detail,
      "compartment",
      target_only = TRUE
    ),
    by_mechanism = .aggregate_period_series(
      detail,
      "mechanism",
      target_only = FALSE
    )
  )
}


#' Decompose specialization from diversification via the Olley-Pakes
#' allocation covariance
#'
#' @description
#' [decompose_cropland_surplus()], [decompose_semi_natural_surplus()], and
#' [decompose_manure_losses()] are all simplified to national-only views
#' with no spatial, destiny, or species-mix factor, so the LMDI
#' "Specialization" mechanism (in [decompose_terr_losses()]) is
#' currently empty. This function recovers the provincial and species
#' allocation signal independently, straight from the underlying panels:
#' it shows whether the allocation of area or herd across units
#' (provinces, destinies, species) concentrated into high-surplus units
#' (genuine specialization) or spread towards low-surplus ones
#' (diversification) — a distinction the mix alone cannot make. This
#' function adds that signal, following the Olley-Pakes
#' allocation identity used in the decomposition proposal
#' (`sum(w_i * s_i) = mean(s) + covariance(w_i, s_i)`): for a set of units
#' with area/herd share `w_i` and per-unit surplus `s_i`, the covariance
#' between the two is positive and growing when the allocation
#' concentrates into high-surplus units (specialization raising surplus),
#' and shrinks towards zero or turns negative under diversification.
#'
#' Unlike the additive LMDI contributions (in Mg N), the covariance is
#' expressed in per-unit-area or per-unit-herd surplus terms (Mg N per ha,
#' or Mg N per livestock unit) — it is not directly comparable in
#' magnitude to the "Specialization" mechanism total from
#' [decompose_terr_losses()], only in sign and trend.
#'
#' @param n_prov_destiny Nitrogen flows tibble from
#'   [create_n_prov_destiny()]. If `NULL`, loaded automatically.
#' @param raw Named list overriding any of the raw inputs (`npp_ygpit`,
#'   `codes_coefs`, `intake_ygiac`, `n_excretion_ygs`, `stock_prod_ygps`,
#'   `livestock_units`). Missing elements are loaded automatically.
#' @param example If `TRUE`, return a small hardcoded output without
#'   downloading remote data. Default is `FALSE`.
#'
#' @return A named list with tibbles `cropland_province`,
#'   `cropland_destiny`, and `livestock_species`, each with columns `year`
#'   and `covariance`.
#' @export
#'
#' @examples
#' decompose_specialization_cov(example = TRUE)
decompose_specialization_cov <- function(
  n_prov_destiny = NULL,
  raw = NULL,
  example = FALSE
) {
  if (example) {
    return(.example_decomp_spec_cov())
  }
  if (is.null(n_prov_destiny)) {
    n_prov_destiny <- create_n_prov_destiny()
  }
  if (is.null(raw)) {
    raw <- list()
  }
  raw <- .default_raw_inputs(
    raw,
    keys = c(
      "npp_ygpit",
      "codes_coefs",
      "intake_ygiac",
      "n_excretion_ygs",
      "stock_prod_ygps",
      "livestock_units"
    )
  )

  cropland_panel <- .build_cropland_destiny_panel(
    n_prov_destiny,
    raw$npp_ygpit,
    raw$codes_coefs
  )

  manure_panel <- .build_manure_panel(
    n_prov_destiny,
    raw$intake_ygiac,
    raw$n_excretion_ygs,
    raw$stock_prod_ygps,
    raw$livestock_units
  )

  list(
    cropland_province = .cropland_area_surplus_units(
      cropland_panel,
      "province_name"
    ) |>
      .olley_pakes_covariance(),
    cropland_destiny = .cropland_area_surplus_units(
      cropland_panel,
      "destiny_grp"
    ) |>
      .olley_pakes_covariance(),
    livestock_species = .manure_species_units(manure_panel) |>
      .olley_pakes_covariance()
  )
}


#' Compute the crop-livestock connectivity index per province
#'
#' @description
#' Computes, per province and year, two indicators of local crop-livestock
#' integration described in the decomposition proposal (section 7c) as the
#' "specialization of greatest interest" — regional crop-livestock
#' disconnection:
#' - **Local feed self-sufficiency**: the share of feed consumed by
#'   livestock in a province that was itself grown in that same province
#'   (rather than sourced from anywhere else, whether another Spanish
#'   province or abroad — `n_prov_destiny` does not distinguish
#'   inter-provincial trade from international imports, so both count as
#'   "not self-sufficient" here).
#' - **Manure-recycling ratio**: the share of a province's total cropland
#'   and semi-natural N inputs that comes from its own livestock manure,
#'   rather than synthetic fertilizer, deposition, fixation, or urban
#'   waste.
#'
#' A well-connected (mixed) province has high values on both; a
#' disconnected (specialized crop-only or livestock-only) province has low
#' values on both, since its livestock has nowhere local to send manure
#' and/or its cropland has no local manure to draw on.
#'
#' @param n_prov_destiny Nitrogen flows tibble from
#'   [create_n_prov_destiny()]. If `NULL`, loaded automatically.
#' @param example If `TRUE`, return a small hardcoded output without
#'   downloading remote data. Default is `FALSE`.
#'
#' @return A named list with tibbles `by_province` (columns `year`,
#'   `province_name`, `self_sufficiency`, `recycling_ratio`) and `national`
#'   (the unweighted across-province average of both indicators, by
#'   `year`).
#' @export
#'
#' @examples
#' decompose_crop_livestock_conn(example = TRUE)
decompose_crop_livestock_conn <- function(
  n_prov_destiny = NULL,
  example = FALSE
) {
  if (example) {
    return(.example_decomp_cl_conn())
  }
  if (is.null(n_prov_destiny)) {
    n_prov_destiny <- create_n_prov_destiny()
  }

  by_province <- .crop_livestock_conn_panel(n_prov_destiny)

  national <- by_province |>
    dplyr::summarise(
      self_sufficiency = mean(self_sufficiency, na.rm = TRUE),
      recycling_ratio = mean(recycling_ratio, na.rm = TRUE),
      .by = year
    )

  list(by_province = by_province, national = national)
}


#' Compute the national cropland destiny mix over time
#'
#' @description
#' Computes, per year, the share of Spain's cropland output (by mass N)
#' going to each destiny — domestic food, feed, exported food, non-food —
#' from [create_n_nat_destiny()]'s national commodity balance sheets.
#' Deliberately *not* [create_n_prov_destiny()]'s provincial data summed
#' up: the provincial `"export"` destiny does not distinguish
#' inter-provincial trade from true international export (per
#' [decompose_crop_livestock_conn()]'s same caveat on `"Outside"`
#' imports), which would overstate the export share here.
#' [create_n_nat_destiny()] instead recomputes export/import directly
#' from the national production-vs-consumption balance per item, so
#' trade between two Spanish provinces nets out rather than counting as
#' export. This is the supplementary diagnostic recommended in the
#' decomposition proposal (section 14, "attach to existing figures"), to
#' show the local-food -> feed + export transition directly, since
#' [decompose_cropland_surplus()] no longer carries a destiny factor.
#'
#' @param n_nat_destiny National nitrogen flows tibble from
#'   [create_n_nat_destiny()]. If `NULL`, computed automatically (slow).
#' @param example If `TRUE`, return a small hardcoded output without
#'   downloading remote data. Default is `FALSE`.
#'
#' @return A tibble with columns `year`, `destiny_grp` (one of
#'   `"domestic_food"`, `"feed"`, `"exported"`, `"non_food"`),
#'   `output_mg`, and `share` (that destiny's share of the year's total
#'   cropland output).
#' @export
#'
#' @examples
#' decompose_destiny_mix(example = TRUE)
decompose_destiny_mix <- function(n_nat_destiny = NULL, example = FALSE) {
  if (example) {
    return(.example_decomp_destiny())
  }
  if (is.null(n_nat_destiny)) {
    n_nat_destiny <- create_n_nat_destiny()
  }

  .crop_output_by_destiny(n_nat_destiny) |>
    dplyr::summarise(
      output_mg = sum(output_mg, na.rm = TRUE),
      .by = c(year, destiny_grp)
    ) |>
    dplyr::mutate(
      share = output_mg / sum(output_mg, na.rm = TRUE),
      .by = year
    )
}


#' Plot cumulative drivers of the change in territorial N losses
#'
#' @description
#' Plots two stacked-area charts of the cumulative, year-on-year
#' contribution to the change in Spain's total territorial nitrogen (N)
#' losses since the start of the reconstruction: one broken down by
#' compartment (cropland, semi-natural, manure, urban), one regrouped by
#' transformation mechanism (scale, specialization, intensification,
#' efficiency), as computed by [decompose_terr_losses()].
#'
#' @param decomp A named list from [decompose_terr_losses()].
#'   If `NULL`, computed automatically (slow).
#'
#' @return A named list with ggplot objects `by_compartment` and
#'   `by_mechanism`.
#' @export
#'
#' @examples
#' decomp <- list(
#'   by_compartment = tibble::tribble(
#'     ~t0, ~compartment, ~contribution_mgn, ~cumulative_mgn,
#'     1861, "cropland", 12000, 12000,
#'     1861, "manure", 4000, 4000,
#'     1862, "cropland", 8000, 20000,
#'     1862, "manure", -1000, 3000
#'   ),
#'   by_mechanism = tibble::tribble(
#'     ~t0, ~mechanism, ~contribution_mgn, ~cumulative_mgn,
#'     1861, "Size", 9000, 9000,
#'     1861, "Inefficiency", 7000, 7000,
#'     1862, "Size", 5000, 14000,
#'     1862, "Inefficiency", 2000, 9000
#'   )
#' )
#' plots <- plot_loss_decomp(decomp)
plot_loss_decomp <- function(decomp = NULL) {
  rlang::check_installed("ggplot2", "to draw the decomposition plot.")
  if (is.null(decomp)) {
    decomp <- decompose_terr_losses()
  }

  list(
    by_compartment = .plot_cumulative_stack(
      decomp$by_compartment,
      compartment,
      "Drivers of Spain's territorial N losses, by compartment",
      colors = .compartment_typology_colors(),
      labels = .compartment_display_labels()
    ),
    by_mechanism = .plot_cumulative_stack(
      decomp$by_mechanism,
      mechanism,
      "Drivers of Spain's territorial N losses, by mechanism",
      colors = .mechanism_colors()
    )
  )
}


#' Plot year-on-year (non-cumulative) drivers of the change in
#' territorial N losses
#'
#' @description
#' Uses the same data as [plot_loss_decomp()], but plots each
#' year's own additive contribution directly, without accumulating it
#' over time: each bar shows how much a compartment or mechanism
#' contributed to the change in territorial N losses in that one
#' year-on-year transition, not the running total since 1860.
#'
#' @param decomp A named list from [decompose_terr_losses()].
#'   If `NULL`, computed automatically (slow).
#'
#' @return A named list with ggplot objects `by_compartment` and
#'   `by_mechanism`.
#' @export
#'
#' @examples
#' decomp <- list(
#'   by_compartment = tibble::tribble(
#'     ~t0, ~compartment, ~contribution_mgn, ~cumulative_mgn,
#'     1861, "cropland", 12000, 12000,
#'     1862, "cropland", 8000, 20000,
#'     1861, "urban", 500, 500,
#'     1862, "urban", 700, 1200
#'   ),
#'   by_mechanism = tibble::tribble(
#'     ~t0, ~mechanism, ~contribution_mgn, ~cumulative_mgn,
#'     1861, "Size", 9000, 9000,
#'     1862, "Size", 5000, 14000,
#'     1861, "Intensification", 3500, 3500,
#'     1862, "Intensification", 3700, 7200
#'   )
#' )
#' plots <- plot_loss_decomp_yearly(decomp)
plot_loss_decomp_yearly <- function(decomp = NULL) {
  rlang::check_installed("ggplot2", "to draw the decomposition plot.")
  if (is.null(decomp)) {
    decomp <- decompose_terr_losses()
  }

  list(
    by_compartment = .plot_yearly_stack(
      decomp$by_compartment,
      compartment,
      "Year-on-year drivers of Spain's territorial N losses, by compartment",
      colors = .compartment_typology_colors(),
      labels = .compartment_display_labels()
    ),
    by_mechanism = .plot_yearly_stack(
      decomp$by_mechanism,
      mechanism,
      "Year-on-year drivers of Spain's territorial N losses, by mechanism",
      colors = .mechanism_colors()
    )
  )
}


#' Plot rolling-mean year-on-year drivers of the change in territorial N
#' losses
#'
#' @description
#' Same data as [plot_loss_decomp_yearly()], but smooths each
#' year's own additive contribution with a centered rolling mean
#' (`window` years wide, `NA`-padded at the edges) before plotting, to
#' make sustained multi-year trends (e.g. a period of continuously
#' improving efficiency) easier to see than in the raw, noisy
#' year-on-year series.
#'
#' @param decomp A named list from [decompose_terr_losses()].
#'   If `NULL`, computed automatically (slow).
#' @param window Width of the centered rolling-mean window, in years.
#'   Default `10`.
#'
#' @return A named list with ggplot objects `by_compartment` and
#'   `by_mechanism`.
#' @export
#'
#' @examples
#' # `window` must not exceed the number of years available per group.
#' decomp <- list(
#'   by_compartment = tibble::tribble(
#'     ~t0, ~compartment, ~contribution_mgn, ~cumulative_mgn,
#'     1861, "cropland", 12000, 12000,
#'     1862, "cropland", 8000, 20000,
#'     1863, "cropland", 9000, 29000
#'   ),
#'   by_mechanism = tibble::tribble(
#'     ~t0, ~mechanism, ~contribution_mgn, ~cumulative_mgn,
#'     1861, "Size", 9000, 9000,
#'     1862, "Size", 5000, 14000,
#'     1863, "Size", 6000, 20000
#'   )
#' )
#' plots <- plot_loss_decomp_rolling(decomp, window = 3)
plot_loss_decomp_rolling <- function(decomp = NULL, window = 10) {
  rlang::check_installed("ggplot2", "to draw the decomposition plot.")
  if (is.null(decomp)) {
    decomp <- decompose_terr_losses()
  }

  compartment_title <- paste0(
    window,
    "-year rolling mean drivers of Spain's territorial N losses, ",
    "by compartment"
  )
  mechanism_title <- paste0(
    window,
    "-year rolling mean drivers of Spain's territorial N losses, ",
    "by mechanism"
  )

  caption <- .rolling_caption(window)

  list(
    by_compartment = decomp$by_compartment |>
      .add_rolling_mean("compartment", window) |>
      .plot_rolling_stack(
        compartment,
        compartment_title,
        colors = .compartment_typology_colors(),
        labels = .compartment_display_labels(),
        caption = caption
      ),
    by_mechanism = decomp$by_mechanism |>
      .add_rolling_mean("mechanism", window) |>
      .plot_rolling_stack(
        mechanism,
        mechanism_title,
        colors = .mechanism_colors(),
        caption = caption
      )
  )
}


#' Plot rolling-mean year-on-year drivers of territorial N losses, as
#' one combined panel plot
#'
#' @description
#' Combines the two views from [plot_loss_decomp_rolling()]
#' (by compartment and by mechanism) side by side into a single
#' patchwork plot, matching [plot_loss_decomp_periods_panel()]'s
#' style: one shared y-axis label, each panel keeping its own legend
#' (compartment and mechanism are different fill scales, so the legends
#' aren't collected into one).
#'
#' @param decomp A named list from [decompose_terr_losses()].
#'   If `NULL`, computed automatically (slow).
#' @param window Width of the centered rolling-mean window, in years.
#'   Default `10`.
#'
#' @return A patchwork ggplot object with two panels ("By compartment",
#'   "By mechanism").
#' @export
#'
#' @examples
#' if (
#'   requireNamespace("ggplot2", quietly = TRUE) &&
#'     requireNamespace("patchwork", quietly = TRUE)
#' ) {
#'   decomp <- list(
#'     by_compartment = tibble::tribble(
#'       ~t0, ~compartment, ~contribution_mgn, ~cumulative_mgn,
#'       1861, "cropland", 12000, 12000,
#'       1862, "cropland", 8000, 20000,
#'       1863, "cropland", 9000, 29000
#'     ),
#'     by_mechanism = tibble::tribble(
#'       ~t0, ~mechanism, ~contribution_mgn, ~cumulative_mgn,
#'       1861, "Size", 9000, 9000,
#'       1862, "Size", 5000, 14000,
#'       1863, "Size", 6000, 20000
#'     )
#'   )
#'   panel <- plot_loss_decomp_rolling_panel(decomp, window = 3)
#' }
plot_loss_decomp_rolling_panel <- function(
  decomp = NULL,
  window = 10
) {
  rlang::check_installed(
    c("ggplot2", "patchwork"),
    "to draw the decomposition panel."
  )
  if (is.null(decomp)) {
    decomp <- decompose_terr_losses()
  }

  p_compartment <- decomp$by_compartment |>
    .add_rolling_mean("compartment", window) |>
    .plot_rolling_stack(
      compartment,
      "By compartment",
      colors = .compartment_typology_colors(),
      labels = .compartment_display_labels()
    )
  p_mechanism <- decomp$by_mechanism |>
    .add_rolling_mean("mechanism", window) |>
    .plot_rolling_stack(
      mechanism,
      "By mechanism",
      colors = .mechanism_colors(),
      y_label = NULL
    )

  .n_losses_two_panel(
    p_compartment,
    p_mechanism,
    title = paste0(
      window,
      "-year rolling mean drivers of Spain's territorial N surplus and losses"
    )
  )
}


#' Plot period-based drivers of the change in territorial N losses
#'
#' @description
#' Plots two stacked bar charts from
#' [decompose_terr_losses_periods()]: one bar per reference
#' period comparison, labeled by mean year (1865-1930, 1930-1965,
#' 1965-2018), each compared against the immediately preceding reference
#' period (chained), plus one extra bar for the full analysis window
#' (Total (1865-2018)), broken down by compartment in one chart and by
#' mechanism in the other. Contributions are normalized to Gg N/yr (see
#' [decompose_terr_losses_periods()]), since the chained
#' transitions and the Total span very different numbers of years.
#'
#' @param decomp A named list from
#'   [decompose_terr_losses_periods()]. If `NULL`, computed
#'   automatically (slow).
#'
#' @return A named list with ggplot objects `by_compartment` and
#'   `by_mechanism`.
#' @export
#'
#' @examples
#' decomp <- list(
#'   by_compartment = tibble::tribble(
#'     ~period, ~compartment, ~contribution_per_yr_mgn,
#'     "1865-1930", "cropland", 120,
#'     "1865-1930", "manure", 40,
#'     "1930-1965", "cropland", 260,
#'     "1930-1965", "manure", 90
#'   ),
#'   by_mechanism = tibble::tribble(
#'     ~period, ~mechanism, ~contribution_per_yr_mgn,
#'     "1865-1930", "Size", 90,
#'     "1865-1930", "Inefficiency", 70,
#'     "1930-1965", "Size", 150,
#'     "1930-1965", "Inefficiency", 200
#'   )
#' )
#' plots <- plot_loss_decomp_periods(decomp)
plot_loss_decomp_periods <- function(decomp = NULL) {
  rlang::check_installed("ggplot2", "to draw the decomposition plot.")
  if (is.null(decomp)) {
    decomp <- decompose_terr_losses_periods()
  }

  list(
    by_compartment = .plot_period_bars(
      decomp$by_compartment,
      compartment,
      "Drivers of Spain's territorial N surplus and losses by period and compartment",
      colors = .compartment_typology_colors(),
      labels = .compartment_display_labels()
    ),
    by_mechanism = .plot_period_bars(
      decomp$by_mechanism,
      mechanism,
      "Drivers of Spain's territorial N surplus and losses by period and mechanism",
      colors = .mechanism_colors()
    )
  )
}


#' Plot period-based drivers of territorial N losses, as one combined
#' panel plot
#'
#' @description
#' Combines the two views from [plot_loss_decomp_periods()]
#' (by compartment and by mechanism) side by side into a single
#' patchwork plot with one shared y-axis label, since both break down
#' contributions to the same total territorial N losses. Each panel
#' keeps its own legend (compartment and mechanism are different fill
#' scales, so the legends aren't collected into one).
#'
#' @param decomp A named list from
#'   [decompose_terr_losses_periods()]. If `NULL`, computed
#'   automatically (slow).
#'
#' @return A patchwork ggplot object with two panels ("By compartment",
#'   "By mechanism").
#' @export
#'
#' @examples
#' if (
#'   requireNamespace("ggplot2", quietly = TRUE) &&
#'     requireNamespace("patchwork", quietly = TRUE)
#' ) {
#'   decomp <- list(
#'     by_compartment = tibble::tribble(
#'       ~period, ~compartment, ~contribution_per_yr_mgn,
#'       "1865-1930", "cropland", 120,
#'       "1930-1965", "cropland", 260,
#'       "1865-1930", "urban", 15,
#'       "1930-1965", "urban", 35
#'     ),
#'     by_mechanism = tibble::tribble(
#'       ~period, ~mechanism, ~contribution_per_yr_mgn,
#'       "1865-1930", "Size", 90,
#'       "1930-1965", "Size", 150,
#'       "1865-1930", "Intensification", 45,
#'       "1930-1965", "Intensification", 145
#'     )
#'   )
#'   panel <- plot_loss_decomp_periods_panel(decomp)
#' }
plot_loss_decomp_periods_panel <- function(decomp = NULL) {
  rlang::check_installed(
    c("ggplot2", "patchwork"),
    "to draw the decomposition panel."
  )
  if (is.null(decomp)) {
    decomp <- decompose_terr_losses_periods()
  }

  p_compartment <- .plot_period_bars(
    decomp$by_compartment,
    compartment,
    "By compartment",
    colors = .compartment_typology_colors(),
    labels = .compartment_display_labels(),
    caption = NULL
  )
  p_mechanism <- .plot_period_bars(
    decomp$by_mechanism,
    mechanism,
    "By mechanism",
    colors = .mechanism_colors(),
    y_label = NULL,
    caption = NULL
  )

  .n_losses_two_panel(
    p_compartment,
    p_mechanism,
    title = "Drivers of Spain's territorial N surplus and losses by period",
    caption = .period_caption()
  )
}


#' Plot the specialization-vs-diversification allocation covariance
#'
#' @description
#' Plots the Olley-Pakes allocation covariance from
#' [decompose_specialization_cov()] as a line chart, one line per
#' dimension (cropland province, cropland destiny, livestock species), with
#' a zero reference line. Positive and rising values indicate genuine
#' specialization (allocation concentrating into high-surplus units);
#' values near zero or falling indicate diversification. This is meant as
#' a supplementary diagnostic reported alongside (not inside) the main
#' additive decomposition, per the decomposition proposal.
#'
#' @param covariance A named list from
#'   [decompose_specialization_cov()]. If `NULL`, computed
#'   automatically (slow).
#'
#' @return A ggplot object.
#' @export
#'
#' @examples
#' covariance <- list(
#'   cropland_province = tibble::tribble(
#'     ~year, ~covariance,
#'     1960, -0.02,
#'     1980, 0.05,
#'     2000, 0.11
#'   ),
#'   livestock_species = tibble::tribble(
#'     ~year, ~covariance,
#'     1960, 0.01,
#'     1980, 0.08,
#'     2000, 0.17
#'   )
#' )
#' p <- plot_specialization_cov(covariance)
plot_specialization_cov <- function(covariance = NULL) {
  rlang::check_installed("ggplot2", "to draw the specialization plot.")
  if (is.null(covariance)) {
    covariance <- decompose_specialization_cov()
  }

  combined <- purrr::imap(covariance, ~ dplyr::mutate(.x, dimension = .y)) |>
    purrr::list_rbind()

  ggplot2::ggplot(
    combined,
    ggplot2::aes(x = year, y = covariance, color = dimension)
  ) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.4, color = "grey40") +
    ggplot2::scale_color_manual(values = .specialization_colors()) +
    ggplot2::labs(
      x = NULL,
      y = "Allocation covariance (specialization > 0, diversification < 0)",
      color = NULL,
      title = "Specialization vs. diversification (Olley-Pakes covariance)"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom")
}


#' Plot the crop-livestock connectivity index
#'
#' @description
#' Plots the national, unweighted average of local feed self-sufficiency
#' and the manure-recycling ratio from
#' [decompose_crop_livestock_conn()] as a line chart over time.
#' Falling lines indicate growing crop-livestock disconnection. This is
#' meant as a supplementary diagnostic reported alongside (not inside) the
#' main additive decomposition, per the decomposition proposal.
#'
#' @param connectivity A named list from
#'   [decompose_crop_livestock_conn()]. If `NULL`, computed
#'   automatically (slow).
#'
#' @return A ggplot object.
#' @export
#'
#' @examples
#' connectivity <- list(
#'   national = tibble::tribble(
#'     ~year, ~self_sufficiency, ~recycling_ratio,
#'     1960, 0.95, 0.62,
#'     1980, 0.71, 0.48,
#'     2000, 0.54, 0.39
#'   )
#' )
#' p <- plot_crop_livestock_conn(connectivity)
plot_crop_livestock_conn <- function(connectivity = NULL) {
  rlang::check_installed("ggplot2", "to draw the connectivity plot.")
  if (is.null(connectivity)) {
    connectivity <- decompose_crop_livestock_conn()
  }

  national_long <- connectivity$national |>
    tidyr::pivot_longer(
      cols = c(self_sufficiency, recycling_ratio),
      names_to = "indicator",
      values_to = "value"
    )

  ggplot2::ggplot(
    national_long,
    ggplot2::aes(x = year, y = value, color = indicator)
  ) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::labs(
      x = NULL,
      y = "Share",
      color = NULL,
      title = "Crop-livestock connectivity: feed self-sufficiency and manure recycling"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom")
}


#' Plot the cropland destiny mix over time
#'
#' @description
#' Plots the national cropland destiny mix (domestic food / feed /
#' exported food / non-food shares) from [decompose_destiny_mix()] as a
#' line chart over time, showing the local-food -> feed + export
#' transition described in the decomposition proposal (sections 3 and
#' 14). This is meant as a supplementary diagnostic reported alongside
#' (not inside) the main additive decomposition, since
#' [decompose_cropland_surplus()] no longer carries a destiny factor.
#'
#' @param destiny_mix A tibble from [decompose_destiny_mix()]. If `NULL`,
#'   computed automatically (slow).
#'
#' @return A ggplot object.
#' @export
#'
#' @examples
#' destiny_mix <- tibble::tribble(
#'   ~year, ~destiny_grp, ~share,
#'   1960, "domestic_food", 0.55,
#'   1960, "feed", 0.30,
#'   1960, "exported", 0.10,
#'   1960, "non_food", 0.05,
#'   2000, "domestic_food", 0.35,
#'   2000, "feed", 0.45,
#'   2000, "exported", 0.15,
#'   2000, "non_food", 0.05
#' )
#' p <- plot_destiny_mix(destiny_mix)
plot_destiny_mix <- function(destiny_mix = NULL) {
  rlang::check_installed("ggplot2", "to draw the destiny mix plot.")
  if (is.null(destiny_mix)) {
    destiny_mix <- decompose_destiny_mix()
  }

  ggplot2::ggplot(
    destiny_mix,
    ggplot2::aes(x = year, y = share, color = destiny_grp)
  ) +
    ggplot2::geom_line(linewidth = 0.8) +
    ggplot2::scale_color_manual(
      values = .destiny_mix_colors(),
      labels = .destiny_mix_labels()
    ) +
    ggplot2::scale_y_continuous(labels = scales::label_percent()) +
    ggplot2::labs(
      x = NULL,
      y = "Share of cropland output",
      color = NULL,
      title = "Cropland destiny mix: domestic food, feed, export, non-food"
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom")
}


#' Plot each compartment's own factor breakdown
#'
#' @description
#' Plots panels 3-6 of the composite decomposition figure described in the
#' decomposition proposal (section 14): the cumulative, year-on-year
#' contribution of each factor *within* one compartment's own
#' decomposition (e.g. Cropland's Size/Intensity/Inefficiency), as
#' opposed to the AFS-wide panels 1-2 from
#' [plot_loss_decomp()], which only show each compartment's
#' total contribution.
#'
#' @param cropland A tibble from [decompose_cropland_surplus()]. If
#'   `NULL`, computed automatically (slow).
#' @param semi_natural A tibble from [decompose_semi_natural_surplus()].
#'   If `NULL`, computed automatically (slow).
#' @param manure A tibble from [decompose_manure_losses()]. If `NULL`,
#'   computed automatically (slow).
#' @param urban A tibble from [decompose_urban_losses()]. If `NULL`,
#'   computed automatically (slow).
#'
#' @return A named list with ggplot objects `cropland`, `semi_natural`,
#'   `manure`, and `urban`.
#' @export
#'
#' @examples
#' # Each argument is a calculate_lmdi() table; the same shape is reused for
#' # all four compartments here.
#' lmdi <- tibble::tribble(
#'   ~period, ~factor_label, ~component_type, ~additive,
#'   "1861-1862", "N surplus", "target", 20000,
#'   "1861-1862", "Size", "factor", 9000,
#'   "1861-1862", "Intensity", "factor", 7000,
#'   "1861-1862", "Inefficiency", "factor", 4000,
#'   "1862-1863", "N surplus", "target", 10000,
#'   "1862-1863", "Size", "factor", 5000,
#'   "1862-1863", "Intensity", "factor", 3000,
#'   "1862-1863", "Inefficiency", "factor", 2000
#' )
#' plots <- plot_compart_factor(lmdi, lmdi, lmdi, lmdi)
plot_compart_factor <- function(
  cropland = NULL,
  semi_natural = NULL,
  manure = NULL,
  urban = NULL
) {
  rlang::check_installed("ggplot2", "to draw the compartment factor plot.")
  if (is.null(cropland)) {
    cropland <- decompose_cropland_surplus()
  }
  if (is.null(semi_natural)) {
    semi_natural <- decompose_semi_natural_surplus()
  }
  if (is.null(manure)) {
    manure <- decompose_manure_losses()
  }
  if (is.null(urban)) {
    urban <- decompose_urban_losses()
  }

  list(
    cropland = .plot_compartment_factor_panel(cropland),
    semi_natural = .plot_compartment_factor_panel(semi_natural),
    manure = .plot_compartment_factor_panel(manure),
    urban = .plot_compartment_factor_panel(urban)
  )
}


#' Plot each compartment's own factor breakdown, year-on-year
#' (non-cumulative)
#'
#' @description
#' Same as [plot_compart_factor()], but plots each year's own
#' additive contribution directly, without accumulating it over time —
#' matching [plot_loss_decomp_yearly()]'s year-on-year view,
#' one panel per compartment.
#'
#' @param cropland A tibble from [decompose_cropland_surplus()]. If
#'   `NULL`, computed automatically (slow).
#' @param semi_natural A tibble from [decompose_semi_natural_surplus()].
#'   If `NULL`, computed automatically (slow).
#' @param manure A tibble from [decompose_manure_losses()]. If `NULL`,
#'   computed automatically (slow).
#' @param urban A tibble from [decompose_urban_losses()]. If `NULL`,
#'   computed automatically (slow).
#'
#' @return A named list with ggplot objects `cropland`, `semi_natural`,
#'   `manure`, and `urban`.
#' @export
#'
#' @examples
#' lmdi <- tibble::tribble(
#'   ~period, ~factor_label, ~component_type, ~additive,
#'   "1861-1862", "N surplus", "target", 20000,
#'   "1861-1862", "Size", "factor", 9000,
#'   "1861-1862", "Intensity", "factor", 7000,
#'   "1862-1863", "N surplus", "target", 10000,
#'   "1862-1863", "Size", "factor", 5000,
#'   "1862-1863", "Intensity", "factor", 3000
#' )
#' plots <- plot_compart_factor_yearly(lmdi, lmdi, lmdi, lmdi)
plot_compart_factor_yearly <- function(
  cropland = NULL,
  semi_natural = NULL,
  manure = NULL,
  urban = NULL
) {
  rlang::check_installed("ggplot2", "to draw the compartment factor plot.")
  if (is.null(cropland)) {
    cropland <- decompose_cropland_surplus()
  }
  if (is.null(semi_natural)) {
    semi_natural <- decompose_semi_natural_surplus()
  }
  if (is.null(manure)) {
    manure <- decompose_manure_losses()
  }
  if (is.null(urban)) {
    urban <- decompose_urban_losses()
  }

  list(
    cropland = .plot_compart_factor_yearly(cropland),
    semi_natural = .plot_compart_factor_yearly(semi_natural),
    manure = .plot_compart_factor_yearly(manure),
    urban = .plot_compart_factor_yearly(urban)
  )
}


#' Plot each compartment's own factor breakdown, rolling mean
#'
#' @description
#' Same as [plot_compart_factor_yearly()], but smooths each
#' year's own additive contribution with a centered rolling mean
#' (`window` years wide, `NA`-padded at the edges) before plotting, one
#' panel per compartment.
#'
#' @param cropland A tibble from [decompose_cropland_surplus()]. If
#'   `NULL`, computed automatically (slow).
#' @param semi_natural A tibble from [decompose_semi_natural_surplus()].
#'   If `NULL`, computed automatically (slow).
#' @param manure A tibble from [decompose_manure_losses()]. If `NULL`,
#'   computed automatically (slow).
#' @param urban A tibble from [decompose_urban_losses()]. If `NULL`,
#'   computed automatically (slow).
#' @param window Width of the centered rolling-mean window, in years.
#'   Default `10`.
#'
#' @return A named list with ggplot objects `cropland`, `semi_natural`,
#'   `manure`, and `urban`.
#' @export
#'
#' @examples
#' # `window` must not exceed the number of periods available per factor.
#' lmdi <- tibble::tribble(
#'   ~period, ~factor_label, ~component_type, ~additive,
#'   "1861-1862", "N surplus", "target", 20000,
#'   "1861-1862", "Size", "factor", 9000,
#'   "1862-1863", "N surplus", "target", 10000,
#'   "1862-1863", "Size", "factor", 5000,
#'   "1863-1864", "N surplus", "target", 12000,
#'   "1863-1864", "Size", "factor", 6000
#' )
#' plots <- plot_compart_factor_roll(lmdi, lmdi, lmdi, lmdi, window = 3)
plot_compart_factor_roll <- function(
  cropland = NULL,
  semi_natural = NULL,
  manure = NULL,
  urban = NULL,
  window = 10
) {
  rlang::check_installed("ggplot2", "to draw the compartment factor plot.")
  if (is.null(cropland)) {
    cropland <- decompose_cropland_surplus()
  }
  if (is.null(semi_natural)) {
    semi_natural <- decompose_semi_natural_surplus()
  }
  if (is.null(manure)) {
    manure <- decompose_manure_losses()
  }
  if (is.null(urban)) {
    urban <- decompose_urban_losses()
  }

  list(
    cropland = .plot_compart_factor_roll(cropland, window),
    semi_natural = .plot_compart_factor_roll(
      semi_natural,
      window
    ),
    manure = .plot_compart_factor_roll(manure, window),
    urban = .plot_compart_factor_roll(urban, window)
  )
}


#' Plot each compartment's own factor breakdown, rolling mean, as one
#' combined panel plot
#'
#' @description
#' Same factor-level breakdown as
#' [plot_compart_factor_roll()], combining all four
#' compartments side by side into a single patchwork plot, matching
#' [plot_compart_factor_periods()]'s style: one shared y-axis
#' per axis-sharing pair (Cropland+Semi-natural share "N surpluses",
#' Livestock+Urban share "N losses"), one shared legend, fixed unique
#' colors per factor label.
#'
#' @param cropland A tibble from [decompose_cropland_surplus()]. If
#'   `NULL`, computed automatically (slow).
#' @param semi_natural A tibble from [decompose_semi_natural_surplus()].
#'   If `NULL`, computed automatically (slow).
#' @param manure A tibble from [decompose_manure_losses()]. If `NULL`,
#'   computed automatically (slow).
#' @param urban A tibble from [decompose_urban_losses()]. If `NULL`,
#'   computed automatically (slow).
#' @param window Width of the centered rolling-mean window, in years.
#'   Default `10`.
#'
#' @return A patchwork ggplot object: one panel per compartment, side by
#'   side, with a single shared legend.
#' @export
#'
#' @examples
#' if (
#'   requireNamespace("ggplot2", quietly = TRUE) &&
#'     requireNamespace("patchwork", quietly = TRUE)
#' ) {
#'   lmdi <- tibble::tribble(
#'     ~period, ~factor_label, ~component_type, ~additive,
#'     "1861-1862", "N surplus", "target", 20000,
#'     "1861-1862", "Size", "factor", 9000,
#'     "1862-1863", "N surplus", "target", 10000,
#'     "1862-1863", "Size", "factor", 5000,
#'     "1863-1864", "N surplus", "target", 12000,
#'     "1863-1864", "Size", "factor", 6000
#'   )
#'   panel <- plot_compart_factor_roll_panel(
#'     lmdi,
#'     lmdi,
#'     lmdi,
#'     lmdi,
#'     window = 3
#'   )
#' }
plot_compart_factor_roll_panel <- function(
  cropland = NULL,
  semi_natural = NULL,
  manure = NULL,
  urban = NULL,
  window = 10
) {
  rlang::check_installed(
    c("ggplot2", "patchwork"),
    "to draw the decomposition panel."
  )
  if (is.null(cropland)) {
    cropland <- decompose_cropland_surplus()
  }
  if (is.null(semi_natural)) {
    semi_natural <- decompose_semi_natural_surplus()
  }
  if (is.null(manure)) {
    manure <- decompose_manure_losses()
  }
  if (is.null(urban)) {
    urban <- decompose_urban_losses()
  }

  titles <- .compartment_panel_titles()
  plot_data <- list(
    cropland = .compart_roll_factor_data(cropland, window),
    semi_natural = .compart_roll_factor_data(semi_natural, window),
    manure = .compart_roll_factor_data(manure, window),
    urban = .compart_roll_factor_data(urban, window)
  )
  surplus_ylim <- .stacked_bar_range(
    list(plot_data$cropland, plot_data$semi_natural),
    value_col = "rolling_mgn",
    x_col = "t0"
  )
  loss_ylim <- .stacked_bar_range(
    list(plot_data$manure, plot_data$urban),
    value_col = "rolling_mgn",
    x_col = "t0"
  )

  panels <- list(
    cropland = .plot_compartment_rolling_bar(
      plot_data$cropland,
      titles[["cropland"]],
      y_label = "Contribution to territorial N surpluses (Gg N/yr)",
      ylim = surplus_ylim
    ),
    semi_natural = .plot_compartment_rolling_bar(
      plot_data$semi_natural,
      titles[["semi_natural"]],
      ylim = surplus_ylim
    ),
    manure = .plot_compartment_rolling_bar(
      plot_data$manure,
      titles[["manure"]],
      y_label = "Contribution to territorial N losses (Gg N/yr)",
      ylim = loss_ylim
    ),
    urban = .plot_compartment_rolling_bar(
      plot_data$urban,
      titles[["urban"]],
      ylim = loss_ylim
    )
  )

  .compartment_panel_row(
    panels$cropland,
    panels$semi_natural,
    panels$manure,
    panels$urban,
    title = paste0(
      window,
      "-year rolling mean drivers of Spain's territorial N surplus and losses"
    )
  )
}


#' Plot each compartment's own factor breakdown by period, as one
#' combined panel plot
#'
#' @description
#' Same factor-level breakdown as [plot_compart_factor()], but
#' using the four reference-period bars from
#' [decompose_terr_losses_periods()] (matching
#' [plot_loss_decomp_periods()]) instead of the year-on-year
#' cumulative view, and combining all four compartments side by side into
#' a single patchwork plot sharing one legend, instead of four separate
#' ggplot objects. Each factor label has a fixed, unique color across the
#' whole plot, so no two factors share a color.
#'
#' @param cropland A tibble from [decompose_cropland_surplus()] with
#'   `by_period = TRUE`. If `NULL`, computed automatically (slow).
#' @param semi_natural A tibble from [decompose_semi_natural_surplus()]
#'   with `by_period = TRUE`. If `NULL`, computed automatically (slow).
#' @param manure A tibble from [decompose_manure_losses()] with
#'   `by_period = TRUE`. If `NULL`, computed automatically (slow).
#' @param urban A tibble from [decompose_urban_losses()] with
#'   `by_period = TRUE`. If `NULL`, computed automatically (slow).
#'
#' @return A patchwork ggplot object: one panel per compartment, side by
#'   side, with a single shared legend.
#' @export
#'
#' @examples
#' if (
#'   requireNamespace("ggplot2", quietly = TRUE) &&
#'     requireNamespace("patchwork", quietly = TRUE)
#' ) {
#'   # Each argument is a by-period calculate_lmdi() table, as returned by
#'   # decompose_cropland_surplus(by_period = TRUE).
#'   lmdi <- tibble::tribble(
#'     ~period, ~period_years, ~factor_label, ~component_type, ~additive,
#'     "1865-1930", 65, "Size", "factor", 5400,
#'     "1865-1930", 65, "Intensity", "factor", 3600,
#'     "1865-1930", 65, "Inefficiency", "factor", -1200,
#'     "1930-1965", 35, "Size", "factor", 4000,
#'     "1930-1965", 35, "Intensity", "factor", 9200,
#'     "1930-1965", 35, "Inefficiency", "factor", 2800
#'   )
#'   panel <- plot_compart_factor_periods(lmdi, lmdi, lmdi, lmdi)
#' }
plot_compart_factor_periods <- function(
  cropland = NULL,
  semi_natural = NULL,
  manure = NULL,
  urban = NULL
) {
  rlang::check_installed(
    c("ggplot2", "patchwork"),
    "to draw the decomposition panel."
  )
  if (is.null(cropland)) {
    cropland <- decompose_cropland_surplus(by_period = TRUE)
  }
  if (is.null(semi_natural)) {
    semi_natural <- decompose_semi_natural_surplus(by_period = TRUE)
  }
  if (is.null(manure)) {
    manure <- decompose_manure_losses(by_period = TRUE)
  }
  if (is.null(urban)) {
    urban <- decompose_urban_losses(by_period = TRUE)
  }

  titles <- .compartment_panel_titles()
  plot_data <- list(
    cropland = .compart_period_factor_data(cropland),
    semi_natural = .compart_period_factor_data(semi_natural),
    manure = .compart_period_factor_data(manure),
    urban = .compart_period_factor_data(urban)
  )
  surplus_ylim <- .stacked_bar_range(
    list(plot_data$cropland, plot_data$semi_natural),
    value_col = "contribution_per_yr_mgn",
    x_col = "period"
  )
  loss_ylim <- .stacked_bar_range(
    list(plot_data$manure, plot_data$urban),
    value_col = "contribution_per_yr_mgn",
    x_col = "period"
  )

  panels <- list(
    cropland = .plot_compartment_period_bar(
      plot_data$cropland,
      titles[["cropland"]],
      y_label = "Contribution to territorial N surpluses (Gg N/yr)",
      ylim = surplus_ylim
    ),
    semi_natural = .plot_compartment_period_bar(
      plot_data$semi_natural,
      titles[["semi_natural"]],
      ylim = surplus_ylim
    ),
    manure = .plot_compartment_period_bar(
      plot_data$manure,
      titles[["manure"]],
      y_label = "Contribution to territorial N losses (Gg N/yr)",
      ylim = loss_ylim
    ),
    urban = .plot_compartment_period_bar(
      plot_data$urban,
      titles[["urban"]],
      ylim = loss_ylim
    )
  )

  .compartment_panel_row(
    panels$cropland,
    panels$semi_natural,
    panels$manure,
    panels$urban,
    caption = .period_caption()
  )
}


# --- Private helpers: fast single-threaded grouping --------------------------

.dc_to_tbl <- function(dt, ...) {
  out <- tibble::new_tibble(as.list(dt), nrow = nrow(dt))
  whep_carry_access(out, ...)
}

.dc_col_ci <- function(df, target) {
  idx <- match(tolower(target), tolower(names(df)))
  if (is.na(idx)) {
    return(NULL)
  }
  names(df)[[idx]]
}

# Fast match helper using data.table::chmatch() for character vectors.
.dc_match <- function(x, table) {
  if (is.character(x) && is.character(table)) {
    data.table::chmatch(x, table)
  } else {
    match(x, table)
  }
}

.dc_in <- function(x, table) {
  if (is.character(x) && is.character(table)) {
    data.table::`%chin%`(x, table)
  } else {
    x %in% table
  }
}

# Fast 1-key numeric sum by year using C rowsum() (avoids multi-threaded
# data.table overhead on tiny 20-160 year aggregations).
.dc_sum_by_year <- function(yr, val) {
  if (length(yr) == 0L) {
    return(list(year = double(), value = double()))
  }
  u_yr <- unique(yr)
  gid <- match(yr, u_yr)
  sums <- as.numeric(rowsum(val, group = gid, reorder = FALSE, na.rm = TRUE))
  list(year = u_yr, value = sums)
}

# Sum one or more numeric vectors by key columns in first-appearance order
# using C-level data.table GForce for multi-key high-cardinality panels.
.dc_sum_by <- function(key_list, val_list) {
  if (length(key_list) == 1L) {
    k_nm <- names(key_list)[[1L]]
    k_v <- key_list[[1L]]
    if (length(k_v) == 0L) {
      out <- lapply(key_list, \(v) v[0L])
      for (nm in names(val_list)) {
        out[[nm]] <- double()
      }
      return(out)
    }
    u1 <- unique(k_v)
    gid <- .dc_match(k_v, u1)
    out <- list()
    out[[k_nm]] <- u1
    if (length(val_list) == 1L) {
      nm <- names(val_list)[[1L]]
      out[[nm]] <- as.numeric(rowsum(
        val_list[[1L]],
        group = gid,
        reorder = FALSE,
        na.rm = TRUE
      ))
    } else {
      sums <- rowsum(
        do.call(cbind, val_list),
        group = gid,
        reorder = FALSE,
        na.rm = TRUE
      )
      for (j in seq_along(val_list)) {
        out[[names(val_list)[[j]]]] <- unname(sums[, j])
      }
    }
    return(out)
  }
  dt <- data.table::as.data.table(c(key_list, val_list))
  agg <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = names(key_list),
    .SDcols = names(val_list)
  ]
  as.list(agg)
}

# --- Private helpers: cropland panel -----------------------------------------

.destiny_group <- function(destiny) {
  # population_food_inedible is the remainder .split_food_inedible_loss()
  # (n_prov_destiny.R) split out of population_food -- it left the field
  # the same way, so it stays grouped as domestic_food here.
  keys <- c(
    "population_food",
    "population_food_inedible",
    "population_other_uses",
    "livestock_rum",
    "livestock_mono",
    "aquaculture",
    "export"
  )
  vals <- c(
    "domestic_food",
    "domestic_food",
    "non_food",
    "feed",
    "feed",
    "feed",
    "exported"
  )
  vals[data.table::chmatch(as.character(destiny), keys)]
}

# Direct national cropland panel for decompose_cropland_surplus(). When every
# tracked cropland output is positive and codes_coefs maps Name_biomass 1:1,
# every item's destiny shares sum to 1 (or 1 on "no_tracked_output"), so
# summing inputs, outputs, and area directly by year matches
# .build_cropland_destiny_panel() |> .national_area_panel() without computing
# per-item x province x destiny allocations only to sum them away.
.build_cropland_national_panel <- function(
  n_prov_destiny,
  npp_ygpit,
  codes_coefs
) {
  if (anyDuplicated(codes_coefs[["Name_biomass"]]) > 0L) {
    return(
      .build_cropland_destiny_panel(n_prov_destiny, npp_ygpit, codes_coefs) |>
        .national_area_panel()
    )
  }
  tracked <- c(
    "population_food",
    "population_food_inedible",
    "population_other_uses",
    "livestock_rum",
    "livestock_mono",
    "aquaculture",
    "export"
  )
  soil_origins <- c(
    "Deposition",
    "Fixation",
    "Synthetic",
    "Livestock",
    "People"
  )
  orig <- n_prov_destiny[["origin"]]
  dst <- n_prov_destiny[["destiny"]]
  mg <- as.numeric(n_prov_destiny[["mg_n"]])
  yr_n <- n_prov_destiny[["year"]]

  keep_out <- !is.na(orig) & orig == "Cropland" & .dc_in(dst, tracked)
  out_mg <- mg[keep_out]
  if (length(out_mg) > 0L && any(is.na(out_mg) | out_mg <= 0)) {
    return(
      .build_cropland_destiny_panel(n_prov_destiny, npp_ygpit, codes_coefs) |>
        .national_area_panel()
    )
  }
  keep_in <- .dc_in(orig, soil_origins) & !is.na(dst) & dst == "Cropland"

  lu <- npp_ygpit[["LandUse"]]
  keep_ar <- !is.na(lu) & lu == "Cropland"

  in_yr <- if (any(keep_in)) {
    .dc_sum_by(
      list(year = as.numeric(yr_n[keep_in])),
      list(inputs = mg[keep_in])
    )
  } else {
    list(year = double(), inputs = double())
  }
  out_yr <- if (any(keep_out)) {
    .dc_sum_by(
      list(year = as.numeric(yr_n[keep_out])),
      list(outputs = out_mg)
    )
  } else {
    list(year = double(), outputs = double())
  }
  ar_yr <- if (any(keep_ar)) {
    .dc_sum_by(
      list(year = as.numeric(npp_ygpit[["Year"]][keep_ar])),
      list(total_area = as.numeric(npp_ygpit[["Area_ygpit_ha"]][keep_ar]))
    )
  } else {
    list(year = double(), total_area = double())
  }

  all_yrs <- sort(
    unique(c(in_yr$year, ar_yr$year, out_yr$year)),
    na.last = TRUE
  )
  if (length(all_yrs) == 0L) {
    empty <- tibble::tibble(
      year = double(),
      total_area = double(),
      inputs = double(),
      surplus = double()
    )
    return(whep_carry_access(empty, n_prov_destiny, npp_ygpit, codes_coefs))
  }
  inp_v <- in_yr$inputs[match(all_yrs, in_yr$year)]
  inp_v[is.na(inp_v)] <- 0
  out_v <- out_yr$outputs[match(all_yrs, out_yr$year)]
  out_v[is.na(out_v)] <- 0
  ar_v <- ar_yr$total_area[match(all_yrs, ar_yr$year)]
  ar_v[is.na(ar_v)] <- 0

  out <- tibble::new_tibble(
    list(
      year = all_yrs,
      total_area = ar_v,
      inputs = inp_v,
      surplus = inp_v - out_v
    ),
    nrow = length(all_yrs)
  )
  whep_carry_access(out, n_prov_destiny, npp_ygpit, codes_coefs)
}

# Direct national semi-natural panel for decompose_semi_natural_surplus().
.build_seminat_nat_panel <- function(n_prov_destiny, npp_ygpit) {
  soil_origins <- c(
    "Deposition",
    "Fixation",
    "Synthetic",
    "Livestock",
    "People"
  )
  tracked <- c(
    "population_food",
    "population_food_inedible",
    "population_other_uses",
    "livestock_rum",
    "livestock_mono",
    "aquaculture",
    "export"
  )
  orig <- n_prov_destiny[["origin"]]
  dst <- n_prov_destiny[["destiny"]]
  mg <- as.numeric(n_prov_destiny[["mg_n"]])
  yr_n <- n_prov_destiny[["year"]]

  keep_in <- .dc_in(orig, soil_origins) &
    !is.na(dst) &
    dst == "semi_natural_agroecosystems"
  keep_out <- !is.na(orig) &
    orig == "semi_natural_agroecosystems" &
    .dc_in(dst, tracked)

  yr_c <- .dc_col_ci(npp_ygpit, "year")
  lu_c <- .dc_col_ci(npp_ygpit, "landuse")
  ar_c <- .dc_col_ci(npp_ygpit, "area_ygpit_ha")
  keep_ar <- .dc_in(npp_ygpit[[lu_c]], .semi_natural_landuse_cats())

  in_yr <- if (any(keep_in)) {
    .dc_sum_by(
      list(year = as.numeric(yr_n[keep_in])),
      list(inputs = mg[keep_in])
    )
  } else {
    list(year = double(), inputs = double())
  }
  out_yr <- if (any(keep_out)) {
    .dc_sum_by(
      list(year = as.numeric(yr_n[keep_out])),
      list(outputs = mg[keep_out])
    )
  } else {
    list(year = double(), outputs = double())
  }
  ar_yr <- if (any(keep_ar)) {
    .dc_sum_by(
      list(year = as.numeric(npp_ygpit[[yr_c]][keep_ar])),
      list(total_area = as.numeric(npp_ygpit[[ar_c]][keep_ar]))
    )
  } else {
    list(year = double(), total_area = double())
  }

  all_yrs <- unique(c(in_yr$year, out_yr$year, ar_yr$year))
  if (length(all_yrs) == 0L) {
    empty <- tibble::tibble(
      year = double(),
      total_area = double(),
      inputs = double(),
      surplus = double()
    )
    return(whep_carry_access(empty, n_prov_destiny, npp_ygpit))
  }
  inp_v <- in_yr$inputs[match(all_yrs, in_yr$year)]
  inp_v[is.na(inp_v)] <- 0
  out_v <- out_yr$outputs[match(all_yrs, out_yr$year)]
  out_v[is.na(out_v)] <- 0
  ar_v <- ar_yr$total_area[match(all_yrs, ar_yr$year)]
  ar_v[is.na(ar_v)] <- 0

  out <- tibble::new_tibble(
    list(
      year = all_yrs,
      total_area = ar_v,
      inputs = inp_v,
      surplus = inp_v - out_v
    ),
    nrow = length(all_yrs)
  )
  whep_carry_access(out, n_prov_destiny, npp_ygpit)
}

.crop_output_by_destiny <- function(n_prov_destiny) {
  tracked <- c(
    "population_food",
    "population_food_inedible",
    "population_other_uses",
    "livestock_rum",
    "livestock_mono",
    "aquaculture",
    "export"
  )
  orig <- n_prov_destiny[["origin"]]
  dst <- n_prov_destiny[["destiny"]]
  keep <- !is.na(orig) & orig == "Cropland" & .dc_in(dst, tracked)
  if (!any(keep)) {
    empty <- tibble::tibble(
      year = double(),
      province_name = character(),
      item = character(),
      destiny_grp = character(),
      output_mg = double()
    )
    return(whep_carry_access(empty, n_prov_destiny))
  }
  cols <- .dc_sum_by(
    list(
      year = as.numeric(n_prov_destiny[["year"]][keep]),
      province_name = n_prov_destiny[["province_name"]][keep],
      item = n_prov_destiny[["item"]][keep],
      destiny_grp = .destiny_group(dst[keep])
    ),
    list(output_mg = as.numeric(n_prov_destiny[["mg_n"]][keep]))
  )
  out <- tibble::new_tibble(cols, nrow = length(cols[[1L]]))
  whep_carry_access(out, n_prov_destiny)
}

.crop_item_destiny_shares <- function(output_by_destiny) {
  n <- nrow(output_by_destiny)
  if (n == 0L) {
    empty <- tibble::tibble(
      year = double(),
      province_name = character(),
      item = character(),
      destiny_grp = character(),
      share = double(),
      output_mg = double()
    )
    return(whep_carry_access(empty, output_by_destiny))
  }
  yr <- output_by_destiny[["year"]]
  pr <- output_by_destiny[["province_name"]]
  it <- output_by_destiny[["item"]]
  dg <- output_by_destiny[["destiny_grp"]]
  out_mg <- output_by_destiny[["output_mg"]]

  key <- c("year", "province_name", "item")
  dt <- data.table::data.table(
    year = yr,
    province_name = pr,
    item = it,
    output_mg = out_mg
  )
  tot <- dt[, lapply(.SD, sum, na.rm = TRUE), by = key, .SDcols = "output_mg"]
  item_tot <- tot[dt[, key, with = FALSE], on = key][["output_mg"]]
  share <- ifelse(!is.na(item_tot) & item_tot > 0, out_mg / item_tot, 0)
  out <- tibble::new_tibble(
    list(
      year = yr,
      province_name = pr,
      item = it,
      destiny_grp = dg,
      share = share,
      output_mg = out_mg
    ),
    nrow = n
  )
  whep_carry_access(out, output_by_destiny)
}

.crop_item_inputs <- function(n_prov_destiny) {
  soil_origins <- c(
    "Deposition",
    "Fixation",
    "Synthetic",
    "Livestock",
    "People"
  )
  orig <- n_prov_destiny[["origin"]]
  dst <- n_prov_destiny[["destiny"]]
  keep <- .dc_in(orig, soil_origins) & !is.na(dst) & dst == "Cropland"
  if (!any(keep)) {
    empty <- tibble::tibble(
      year = double(),
      province_name = character(),
      item = character(),
      input_mg = double()
    )
    return(whep_carry_access(empty, n_prov_destiny))
  }
  cols <- .dc_sum_by(
    list(
      year = as.numeric(n_prov_destiny[["year"]][keep]),
      province_name = n_prov_destiny[["province_name"]][keep],
      item = n_prov_destiny[["item"]][keep]
    ),
    list(input_mg = as.numeric(n_prov_destiny[["mg_n"]][keep]))
  )
  out <- tibble::new_tibble(cols, nrow = length(cols[[1L]]))
  whep_carry_access(out, n_prov_destiny)
}

.crop_item_area <- function(npp_ygpit, codes_coefs) {
  lu <- npp_ygpit[["LandUse"]]
  keep <- !is.na(lu) & lu == "Cropland"
  if (!any(keep)) {
    empty <- tibble::tibble(
      year = double(),
      province_name = character(),
      item = character(),
      area_ha = double()
    )
    return(whep_carry_access(empty, npp_ygpit, codes_coefs))
  }
  nb_sub <- npp_ygpit[["Name_biomass"]][keep]
  cb_nb <- codes_coefs[["Name_biomass"]]
  cb_it <- codes_coefs[["Item"]]

  if (anyDuplicated(cb_nb) == 0L) {
    cols <- .dc_sum_by(
      list(
        year = as.numeric(npp_ygpit[["Year"]][keep]),
        province_name = npp_ygpit[["Province_name"]][keep],
        item = cb_it[match(nb_sub, cb_nb)]
      ),
      list(area_ha = as.numeric(npp_ygpit[["Area_ygpit_ha"]][keep]))
    )
    out <- tibble::new_tibble(cols, nrow = length(cols[[1L]]))
    return(whep_carry_access(out, npp_ygpit, codes_coefs))
  }
  npp_dt <- data.table::data.table(
    year = as.numeric(npp_ygpit[["Year"]][keep]),
    province_name = npp_ygpit[["Province_name"]][keep],
    Name_biomass = nb_sub,
    area_ha = as.numeric(npp_ygpit[["Area_ygpit_ha"]][keep])
  )
  cb_dt <- data.table::data.table(Name_biomass = cb_nb, item = cb_it)
  dt <- cb_dt[npp_dt, on = "Name_biomass", allow.cartesian = TRUE]
  grp <- c("year", "province_name", "item")
  agg <- dt[, lapply(.SD, sum, na.rm = TRUE), by = grp, .SDcols = "area_ha"]
  .dc_to_tbl(agg, npp_ygpit, codes_coefs)
}

.allocate_by_destiny_share <- function(item_values, shares, value_col) {
  if (nrow(item_values) == 0L && nrow(shares) == 0L) {
    empty <- tibble::tibble(
      year = double(),
      province_name = character(),
      destiny_grp = character(),
      allocated = double()
    )
    return(whep_carry_access(empty, item_values, shares))
  }
  key <- c("year", "province_name", "item")
  sh_dt <- data.table::data.table(
    year = as.numeric(shares[["year"]]),
    province_name = shares[["province_name"]],
    item = shares[["item"]],
    destiny_grp = shares[["destiny_grp"]],
    share = as.numeric(shares[["share"]])
  )
  val_dt <- data.table::data.table(
    year = as.numeric(item_values[["year"]]),
    province_name = item_values[["province_name"]],
    item = item_values[["item"]],
    val_col = as.numeric(item_values[[value_col]])
  )
  merged <- merge(
    sh_dt,
    val_dt,
    by = key,
    all = TRUE,
    sort = FALSE,
    allow.cartesian = TRUE
  )
  # Items with no tracked-destiny output keep their full mass here,
  # tagged instead of silently dropped or misattributed.
  dg <- merged[["destiny_grp"]]
  dg[is.na(dg)] <- "no_tracked_output"
  sh <- merged[["share"]]
  sh[is.na(sh)] <- 1
  vv <- merged[["val_col"]]
  vv[is.na(vv)] <- 0

  dt <- data.table::data.table(
    year = merged[["year"]],
    province_name = merged[["province_name"]],
    destiny_grp = dg,
    allocated = vv * sh
  )
  grp <- c("year", "province_name", "destiny_grp")
  agg <- dt[, lapply(.SD, sum, na.rm = TRUE), by = grp, .SDcols = "allocated"]
  .dc_to_tbl(agg, item_values, shares)
}

.build_cropland_destiny_panel <- function(
  n_prov_destiny,
  npp_ygpit,
  codes_coefs
) {
  shares <- .crop_output_by_destiny(n_prov_destiny) |>
    .crop_item_destiny_shares()

  inputs_pu <- .allocate_by_destiny_share(
    .crop_item_inputs(n_prov_destiny),
    shares,
    "input_mg"
  )
  names(inputs_pu)[names(inputs_pu) == "allocated"] <- "inputs"

  area_pu <- .allocate_by_destiny_share(
    .crop_item_area(npp_ygpit, codes_coefs),
    shares,
    "area_ha"
  )
  names(area_pu)[names(area_pu) == "allocated"] <- "area"

  out_cols <- .dc_sum_by(
    list(
      year = shares[["year"]],
      province_name = shares[["province_name"]],
      destiny_grp = shares[["destiny_grp"]]
    ),
    list(outputs = shares[["output_mg"]])
  )
  outputs_pu <- tibble::new_tibble(out_cols, nrow = length(out_cols[[1L]])) |>
    whep_carry_access(shares)

  .assemble_cropland_panel(inputs_pu, area_pu, outputs_pu)
}

.assemble_cropland_panel <- function(inputs_pu, area_pu, outputs_pu) {
  if (nrow(inputs_pu) == 0L && nrow(area_pu) == 0L && nrow(outputs_pu) == 0L) {
    empty <- tibble::tibble(
      year = double(),
      province_name = character(),
      destiny_grp = character(),
      inputs = double(),
      area = double(),
      outputs = double(),
      surplus = double(),
      total_area = double()
    )
    return(whep_carry_access(empty, inputs_pu, area_pu, outputs_pu))
  }

  key <- c("year", "province_name", "destiny_grp")
  in_dt <- data.table::data.table(
    year = as.numeric(inputs_pu[["year"]]),
    province_name = as.character(inputs_pu[["province_name"]]),
    destiny_grp = as.character(inputs_pu[["destiny_grp"]]),
    inputs = as.numeric(inputs_pu[["inputs"]])
  )
  ar_dt <- data.table::data.table(
    year = as.numeric(area_pu[["year"]]),
    province_name = as.character(area_pu[["province_name"]]),
    destiny_grp = as.character(area_pu[["destiny_grp"]]),
    area = as.numeric(area_pu[["area"]])
  )
  ou_dt <- data.table::data.table(
    year = as.numeric(outputs_pu[["year"]]),
    province_name = as.character(outputs_pu[["province_name"]]),
    destiny_grp = as.character(outputs_pu[["destiny_grp"]]),
    outputs = as.numeric(outputs_pu[["outputs"]])
  )
  merged <- merge(
    merge(
      in_dt,
      ar_dt,
      by = key,
      all = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    ),
    ou_dt,
    by = key,
    all = TRUE,
    sort = FALSE,
    allow.cartesian = TRUE
  )

  yp <- unique(merged[, c("year", "province_name")])
  data.table::setorderv(yp, c("year", "province_name"), na.last = TRUE)
  canon <- c(
    "domestic_food",
    "feed",
    "exported",
    "non_food",
    "no_tracked_output"
  )
  dest_levels <- sort(unique(c(canon, merged[["destiny_grp"]])), na.last = TRUE)
  n_yp <- nrow(yp)
  n_d <- length(dest_levels)
  grid <- data.table::data.table(
    year = rep(yp[["year"]], each = n_d),
    province_name = rep(yp[["province_name"]], each = n_d),
    destiny_grp = rep(dest_levels, times = n_yp)
  )
  full <- merged[grid, on = key, allow.cartesian = TRUE]
  inp_v <- full[["inputs"]]
  inp_v[is.na(inp_v)] <- 0
  ar_v <- full[["area"]]
  ar_v[is.na(ar_v)] <- 0
  out_v <- full[["outputs"]]
  out_v[is.na(out_v)] <- 0

  yr_sums <- .dc_sum_by_year(full[["year"]], ar_v)
  tot_area <- yr_sums$value[match(full[["year"]], yr_sums$year)]

  out <- tibble::new_tibble(
    list(
      year = full[["year"]],
      province_name = full[["province_name"]],
      destiny_grp = full[["destiny_grp"]],
      inputs = inp_v,
      area = ar_v,
      outputs = out_v,
      surplus = inp_v - out_v,
      total_area = tot_area
    ),
    nrow = nrow(full)
  )
  whep_carry_access(out, inputs_pu, area_pu, outputs_pu)
}


# --- Private helpers: Olley-Pakes specialization covariance -------------------

.cropland_area_surplus_units <- function(panel, unit_col) {
  if (nrow(panel) == 0L) {
    empty <- tibble::tibble(
      year = double(),
      area = double(),
      surplus = double(),
      total_area = double(),
      w = double(),
      s = double()
    )
    empty[[unit_col]] <- character()
    empty <- empty[, c(
      "year",
      unit_col,
      "area",
      "surplus",
      "total_area",
      "w",
      "s"
    )]
    return(whep_carry_access(empty, panel))
  }
  grp <- c("year", unit_col)
  dt <- data.table::data.table(
    year = panel[["year"]],
    unit_v = panel[[unit_col]],
    area = panel[["area"]],
    surplus = panel[["surplus"]],
    total_area = panel[["total_area"]]
  )
  data.table::setnames(dt, "unit_v", unit_col)
  sums <- dt[,
    lapply(.SD, sum, na.rm = TRUE),
    by = grp,
    .SDcols = c("area", "surplus")
  ]
  ta <- dt[!duplicated(dt, by = grp)][["total_area"]]
  ar <- sums[["area"]]
  sp <- sums[["surplus"]]
  out <- tibble::new_tibble(
    list(
      year = sums[["year"]],
      unit_v = sums[[unit_col]],
      area = ar,
      surplus = sp,
      total_area = ta,
      w = ifelse(!is.na(ta) & ta > 0, ar / ta, 0),
      s = ifelse(!is.na(ar) & ar > 0, sp / ar, 0)
    ),
    nrow = nrow(sums)
  )
  names(out)[2L] <- unit_col
  whep_carry_access(out, panel)
}

.manure_species_units <- function(panel) {
  p_safe <- if (data.table::is.data.table(panel)) {
    data.table::copy(panel)
  } else {
    panel
  }
  ht <- p_safe[["herd_total"]]
  hl <- p_safe[["herd_lu"]]
  ls <- p_safe[["loss"]]
  cols <- as.list(p_safe)
  cols[["w"]] <- ifelse(!is.na(ht) & ht > 0, hl / ht, 0)
  cols[["s"]] <- ifelse(!is.na(hl) & hl > 0, ls / hl, 0)
  out <- tibble::new_tibble(cols, nrow = nrow(p_safe))
  whep_carry_access(out, panel)
}

# Olley-Pakes allocation covariance: sum_i w_i*s_i = mean(s) + covariance,
# where the covariance is computed unweighted across units i within a year.
.olley_pakes_covariance <- function(units) {
  if (nrow(units) == 0L) {
    return(whep_carry_access(
      tibble::tibble(year = double(), covariance = double()),
      units
    ))
  }
  yr <- units[["year"]]
  wv <- units[["w"]]
  sv <- units[["s"]]
  u_yr <- unique(yr)
  gid <- match(yr, u_yr)
  w_sum <- as.numeric(rowsum(wv, group = gid, reorder = FALSE, na.rm = TRUE))
  w_cnt <- as.numeric(rowsum(
    as.integer(!is.na(wv)),
    group = gid,
    reorder = FALSE
  ))
  s_sum <- as.numeric(rowsum(sv, group = gid, reorder = FALSE, na.rm = TRUE))
  s_cnt <- as.numeric(rowsum(
    as.integer(!is.na(sv)),
    group = gid,
    reorder = FALSE
  ))
  w_mean <- (w_sum / w_cnt)[gid]
  s_mean <- (s_sum / s_cnt)[gid]
  cov_v <- as.numeric(rowsum(
    (wv - w_mean) * (sv - s_mean),
    group = gid,
    reorder = FALSE,
    na.rm = TRUE
  ))
  ord <- order(u_yr, na.last = TRUE)
  out <- tibble::new_tibble(
    list(year = u_yr[ord], covariance = cov_v[ord]),
    nrow = length(u_yr)
  )
  whep_carry_access(out, units)
}


# --- Private helpers: crop-livestock connectivity -----------------------------

.local_feed_self_sufficiency <- function(n_prov_destiny) {
  dst <- n_prov_destiny[["destiny"]]
  keep <- .dc_in(dst, c("livestock_rum", "livestock_mono"))
  if (!any(keep)) {
    empty <- tibble::tibble(
      year = double(),
      province_name = character(),
      total_feed = double(),
      local_feed = double(),
      self_sufficiency = double()
    )
    return(whep_carry_access(empty, n_prov_destiny))
  }
  orig <- n_prov_destiny[["origin"]][keep]
  mg <- as.numeric(n_prov_destiny[["mg_n"]][keep])
  local_mg <- mg
  local_mg[is.na(orig) | orig == "Outside"] <- 0
  cols <- .dc_sum_by(
    list(
      year = as.numeric(n_prov_destiny[["year"]][keep]),
      province_name = n_prov_destiny[["province_name"]][keep]
    ),
    list(total_feed = mg, local_feed = local_mg)
  )
  tf <- cols$total_feed
  lf <- cols$local_feed
  out <- tibble::new_tibble(
    list(
      year = cols$year,
      province_name = cols$province_name,
      total_feed = tf,
      local_feed = lf,
      self_sufficiency = ifelse(!is.na(tf) & tf > 0, lf / tf, 0)
    ),
    nrow = length(cols$year)
  )
  whep_carry_access(out, n_prov_destiny)
}

.manure_recycling_ratio <- function(n_prov_destiny) {
  land_destinies <- c("Cropland", "semi_natural_agroecosystems")
  soil_origins <- c(
    "Deposition",
    "Fixation",
    "Synthetic",
    "Livestock",
    "People"
  )
  orig <- n_prov_destiny[["origin"]]
  dst <- n_prov_destiny[["destiny"]]
  keep <- .dc_in(orig, soil_origins) & .dc_in(dst, land_destinies)
  if (!any(keep)) {
    empty <- tibble::tibble(
      year = double(),
      province_name = character(),
      total_n = double(),
      manure_n = double(),
      recycling_ratio = double()
    )
    return(whep_carry_access(empty, n_prov_destiny))
  }
  orig_k <- orig[keep]
  mg <- as.numeric(n_prov_destiny[["mg_n"]][keep])
  man_mg <- mg
  man_mg[orig_k != "Livestock"] <- 0
  cols <- .dc_sum_by(
    list(
      year = as.numeric(n_prov_destiny[["year"]][keep]),
      province_name = n_prov_destiny[["province_name"]][keep]
    ),
    list(total_n = mg, manure_n = man_mg)
  )
  tn <- cols$total_n
  mn <- cols$manure_n
  out <- tibble::new_tibble(
    list(
      year = cols$year,
      province_name = cols$province_name,
      total_n = tn,
      manure_n = mn,
      recycling_ratio = ifelse(!is.na(tn) & tn > 0, mn / tn, 0)
    ),
    nrow = length(cols$year)
  )
  whep_carry_access(out, n_prov_destiny)
}

.crop_livestock_conn_panel <- function(n_prov_destiny) {
  ss <- .local_feed_self_sufficiency(n_prov_destiny)
  rr <- .manure_recycling_ratio(n_prov_destiny)
  ss_dt <- data.table::data.table(
    year = ss[["year"]],
    province_name = ss[["province_name"]],
    self_sufficiency = ss[["self_sufficiency"]]
  )
  rr_dt <- data.table::data.table(
    year = rr[["year"]],
    province_name = rr[["province_name"]],
    recycling_ratio = rr[["recycling_ratio"]]
  )
  merged <- merge(
    ss_dt,
    rr_dt,
    by = c("year", "province_name"),
    all = TRUE,
    sort = FALSE,
    allow.cartesian = TRUE
  )
  .dc_to_tbl(merged, n_prov_destiny)
}


# --- Private helpers: semi-natural panel ---------------------------------------

.semi_natural_landuse_cats <- function() {
  c("Dehesa", "Forest_high", "Forest_low", "Other", "Pasture_Shrubland")
}

.build_semi_natural_panel <- function(n_prov_destiny, npp_ygpit) {
  soil_origins <- c(
    "Deposition",
    "Fixation",
    "Synthetic",
    "Livestock",
    "People"
  )
  tracked <- c(
    "population_food",
    "population_food_inedible",
    "population_other_uses",
    "livestock_rum",
    "livestock_mono",
    "aquaculture",
    "export"
  )
  orig <- n_prov_destiny[["origin"]]
  dst <- n_prov_destiny[["destiny"]]

  keep_in <- .dc_in(orig, soil_origins) &
    !is.na(dst) &
    dst == "semi_natural_agroecosystems"
  inputs_p <- if (any(keep_in)) {
    c_in <- .dc_sum_by(
      list(
        year = as.numeric(n_prov_destiny[["year"]][keep_in]),
        province_name = n_prov_destiny[["province_name"]][keep_in]
      ),
      list(inputs = as.numeric(n_prov_destiny[["mg_n"]][keep_in]))
    )
    tibble::new_tibble(c_in, nrow = length(c_in$year)) |>
      whep_carry_access(n_prov_destiny)
  } else {
    tibble::tibble(
      year = double(),
      province_name = character(),
      inputs = double()
    )
  }

  keep_out <- !is.na(orig) &
    orig == "semi_natural_agroecosystems" &
    .dc_in(dst, tracked)
  outputs_p <- if (any(keep_out)) {
    c_out <- .dc_sum_by(
      list(
        year = as.numeric(n_prov_destiny[["year"]][keep_out]),
        province_name = n_prov_destiny[["province_name"]][keep_out]
      ),
      list(outputs = as.numeric(n_prov_destiny[["mg_n"]][keep_out]))
    )
    tibble::new_tibble(c_out, nrow = length(c_out$year)) |>
      whep_carry_access(n_prov_destiny)
  } else {
    tibble::tibble(
      year = double(),
      province_name = character(),
      outputs = double()
    )
  }

  yr_c <- .dc_col_ci(npp_ygpit, "year")
  pr_c <- .dc_col_ci(npp_ygpit, "province_name")
  lu_c <- .dc_col_ci(npp_ygpit, "landuse")
  ar_c <- .dc_col_ci(npp_ygpit, "area_ygpit_ha")
  lu_v <- npp_ygpit[[lu_c]]
  keep_ar <- .dc_in(lu_v, .semi_natural_landuse_cats())
  area_p <- if (any(keep_ar)) {
    c_ar <- .dc_sum_by(
      list(
        year = as.numeric(npp_ygpit[[yr_c]][keep_ar]),
        province_name = npp_ygpit[[pr_c]][keep_ar]
      ),
      list(area = as.numeric(npp_ygpit[[ar_c]][keep_ar]))
    )
    tibble::new_tibble(c_ar, nrow = length(c_ar$year)) |>
      whep_carry_access(npp_ygpit)
  } else {
    tibble::tibble(
      year = double(),
      province_name = character(),
      area = double()
    )
  }

  .assemble_semi_natural_panel(inputs_p, outputs_p, area_p) |>
    whep_carry_access(n_prov_destiny, npp_ygpit)
}

.assemble_semi_natural_panel <- function(inputs_p, outputs_p, area_p) {
  if (nrow(inputs_p) == 0L && nrow(outputs_p) == 0L && nrow(area_p) == 0L) {
    empty <- tibble::tibble(
      year = double(),
      province_name = character(),
      inputs = double(),
      outputs = double(),
      area = double(),
      surplus = double(),
      total_area = double()
    )
    return(whep_carry_access(empty, inputs_p, outputs_p, area_p))
  }
  grp <- c("year", "province_name")
  in_dt <- data.table::data.table(
    year = as.numeric(inputs_p[["year"]]),
    province_name = as.character(inputs_p[["province_name"]]),
    inputs = as.numeric(inputs_p[["inputs"]])
  )
  ou_dt <- data.table::data.table(
    year = as.numeric(outputs_p[["year"]]),
    province_name = as.character(outputs_p[["province_name"]]),
    outputs = as.numeric(outputs_p[["outputs"]])
  )
  ar_dt <- data.table::data.table(
    year = as.numeric(area_p[["year"]]),
    province_name = as.character(area_p[["province_name"]]),
    area = as.numeric(area_p[["area"]])
  )
  merged <- merge(
    merge(
      in_dt,
      ou_dt,
      by = grp,
      all = TRUE,
      sort = FALSE,
      allow.cartesian = TRUE
    ),
    ar_dt,
    by = grp,
    all = TRUE,
    sort = FALSE,
    allow.cartesian = TRUE
  )
  inp_v <- merged[["inputs"]]
  inp_v[is.na(inp_v)] <- 0
  out_v <- merged[["outputs"]]
  out_v[is.na(out_v)] <- 0
  ar_v <- merged[["area"]]
  ar_v[is.na(ar_v)] <- 0
  yr_s <- .dc_sum_by_year(merged[["year"]], ar_v)
  tot_area <- yr_s$value[match(merged[["year"]], yr_s$year)]
  out <- tibble::new_tibble(
    list(
      year = merged[["year"]],
      province_name = merged[["province_name"]],
      inputs = inp_v,
      outputs = out_v,
      area = ar_v,
      surplus = inp_v - out_v,
      total_area = tot_area
    ),
    nrow = nrow(merged)
  )
  whep_carry_access(out, inputs_p, outputs_p, area_p)
}


# --- Private helpers: manure panel --------------------------------------------

.manure_identity <- function() {
  list(
    formula = paste0(
      "loss:herd_total*",
      "(feed_total/herd_total)*",
      "(excr_total/feed_total)*",
      "loss_frac"
    ),
    labels = c(
      "Manure management loss",
      "Herd size",
      "Feed intensity",
      "Excreted feed fraction",
      "Management loss fraction"
    )
  )
}

# Collapses the per-species manure panel down to the national level (no
# species-mix factor): herd_total/excr_total/loss_frac are already
# national broadcast columns in .build_manure_panel()'s output, only
# feed_total needs summing across species.
.national_manure_panel <- function(panel) {
  if (nrow(panel) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
        year = double(),
        herd_total = double(),
        feed_total = double(),
        excr_total = double(),
        loss_frac = double(),
        loss = double()
      ),
      panel
    ))
  }
  ft <- .dc_sum_by(
    list(year = panel[["year"]]),
    list(feed_total = panel[["feed_n"]])
  )
  dt <- unique(data.table::data.table(
    year = panel[["year"]],
    herd_total = panel[["herd_total"]],
    feed_total = ft$feed_total[match(panel[["year"]], ft$year)],
    excr_total = panel[["excr_total"]],
    loss_frac = panel[["loss_frac"]]
  ))
  cols <- as.list(dt)
  cols[["loss"]] <- dt[["excr_total"]] * dt[["loss_frac"]]
  out <- tibble::new_tibble(cols, nrow = nrow(dt))
  whep_carry_access(out, panel)
}

.national_livestock_lu <- function(stock_prod_ygps, livestock_units) {
  yr_c <- .dc_col_ci(stock_prod_ygps, "year")
  pr_c <- .dc_col_ci(stock_prod_ygps, "province_name")
  lc_c <- .dc_col_ci(stock_prod_ygps, "livestock_cat")
  sn_c <- .dc_col_ci(stock_prod_ygps, "stock_number")

  lu_lc_c <- .dc_col_ci(livestock_units, "livestock_cat")
  lu_hd_c <- .dc_col_ci(livestock_units, "lu_head")

  if (nrow(stock_prod_ygps) == 0L) {
    return(whep_carry_access(
      tibble::tibble(
        year = double(),
        livestock_cat = character(),
        herd_lu = double()
      ),
      stock_prod_ygps,
      livestock_units
    ))
  }
  dt <- unique(data.table::data.table(
    year = as.numeric(stock_prod_ygps[[yr_c]]),
    province_name = stock_prod_ygps[[pr_c]],
    livestock_cat = stock_prod_ygps[[lc_c]],
    stock_number = as.numeric(stock_prod_ygps[[sn_c]])
  ))
  agg <- .dc_sum_by(
    list(year = dt[["year"]], livestock_cat = dt[["livestock_cat"]]),
    list(stock_number = dt[["stock_number"]])
  )
  lu_cats <- livestock_units[[lu_lc_c]]
  lu_vals <- as.numeric(livestock_units[[lu_hd_c]])
  if (anyDuplicated(lu_cats) == 0L) {
    lu_matched <- lu_vals[match(agg$livestock_cat, lu_cats)]
    keep <- !is.na(lu_matched) &
      !is.na(agg$livestock_cat) &
      agg$livestock_cat != "Pets"
    out <- tibble::new_tibble(
      list(
        year = agg$year[keep],
        livestock_cat = agg$livestock_cat[keep],
        herd_lu = agg$stock_number[keep] * lu_matched[keep]
      ),
      nrow = sum(keep)
    )
    return(whep_carry_access(out, stock_prod_ygps, livestock_units))
  }
  agg_dt <- data.table::as.data.table(agg)
  lu_dt <- data.table::data.table(livestock_cat = lu_cats, lu_head = lu_vals)
  j <- lu_dt[agg_dt, on = "livestock_cat", allow.cartesian = TRUE]
  keep <- !is.na(j[["lu_head"]]) &
    !is.na(j[["livestock_cat"]]) &
    j[["livestock_cat"]] != "Pets"
  out <- tibble::new_tibble(
    list(
      year = j[["year"]][keep],
      livestock_cat = j[["livestock_cat"]][keep],
      herd_lu = j[["stock_number"]][keep] * j[["lu_head"]][keep]
    ),
    nrow = sum(keep)
  )
  whep_carry_access(out, stock_prod_ygps, livestock_units)
}

.national_feed_n <- function(intake_ygiac) {
  yr_c <- .dc_col_ci(intake_ygiac, "year")
  lc_c <- .dc_col_ci(intake_ygiac, "livestock_cat")
  in_c <- .dc_col_ci(intake_ygiac, "intake_mgn")
  lc <- intake_ygiac[[lc_c]]
  keep <- !is.na(lc) & lc != "Pets"
  if (!any(keep)) {
    return(whep_carry_access(
      tibble::tibble(
        year = double(),
        livestock_cat = character(),
        feed_n = double()
      ),
      intake_ygiac
    ))
  }
  cols <- .dc_sum_by(
    list(
      year = as.numeric(intake_ygiac[[yr_c]][keep]),
      livestock_cat = lc[keep]
    ),
    list(feed_n = as.numeric(intake_ygiac[[in_c]][keep]))
  )
  out <- tibble::new_tibble(cols, nrow = length(cols$year))
  whep_carry_access(out, intake_ygiac)
}

.national_excretion_n <- function(n_excretion_ygs) {
  yr_c <- .dc_col_ci(n_excretion_ygs, "year")
  lc_c <- .dc_col_ci(n_excretion_ygs, "livestock_cat")
  ex_c <- .dc_col_ci(n_excretion_ygs, "n_excr_mgn")
  lc <- n_excretion_ygs[[lc_c]]
  keep <- !is.na(lc) & lc != "Pets"
  if (!any(keep)) {
    return(whep_carry_access(
      tibble::tibble(
        year = double(),
        livestock_cat = character(),
        excr_n = double()
      ),
      n_excretion_ygs
    ))
  }
  cols <- .dc_sum_by(
    list(
      year = as.numeric(n_excretion_ygs[[yr_c]][keep]),
      livestock_cat = lc[keep]
    ),
    list(excr_n = as.numeric(n_excretion_ygs[[ex_c]][keep]))
  )
  out <- tibble::new_tibble(cols, nrow = length(cols$year))
  whep_carry_access(out, n_excretion_ygs)
}

.national_manure_applied <- function(n_prov_destiny) {
  orig <- n_prov_destiny[["origin"]]
  dst <- n_prov_destiny[["destiny"]]
  keep <- !is.na(orig) &
    orig == "Livestock" &
    .dc_in(dst, c("Cropland", "semi_natural_agroecosystems"))
  if (!any(keep)) {
    return(whep_carry_access(
      tibble::tibble(year = double(), applied = double()),
      n_prov_destiny
    ))
  }
  cols <- .dc_sum_by(
    list(year = as.numeric(n_prov_destiny[["year"]][keep])),
    list(applied = as.numeric(n_prov_destiny[["mg_n"]][keep]))
  )
  out <- tibble::new_tibble(cols, nrow = length(cols$year))
  whep_carry_access(out, n_prov_destiny)
}

.build_manure_panel <- function(
  n_prov_destiny,
  intake_ygiac,
  n_excretion_ygs,
  stock_prod_ygps,
  livestock_units
) {
  excr_by_cat <- .national_excretion_n(n_excretion_ygs)
  # left_join (not full_join): the row set is anchored to species with a
  # valid LU coefficient (.national_livestock_lu()'s output). intake_ygiac /
  # n_excretion_ygs can carry categories absent from livestock_units (e.g.
  # "Fur animals", "Other", "Other_birds"); a full_join would add those with
  # herd_lu = 0 after completion, sending feed_n/herd_lu to infinity.
  panel <- .national_livestock_lu(stock_prod_ygps, livestock_units) |>
    dplyr::left_join(
      .national_feed_n(intake_ygiac),
      by = c("year", "livestock_cat")
    ) |>
    dplyr::left_join(
      excr_by_cat,
      by = c("year", "livestock_cat")
    ) |>
    tidyr::complete(
      year,
      livestock_cat,
      fill = list(herd_lu = 0, feed_n = 0, excr_n = 0)
    )

  # excr_total must cover all species like `applied` does, not just the
  # LU-covered ones in `panel`, or loss_frac compares mismatched scopes.
  ex_cols <- .dc_sum_by(
    list(year = excr_by_cat[["year"]]),
    list(excr_total = excr_by_cat[["excr_n"]])
  )
  excr_total <- tibble::new_tibble(ex_cols, nrow = length(ex_cols$year)) |>
    whep_carry_access(excr_by_cat)

  .finalize_manure_panel(
    panel,
    excr_total,
    .national_manure_applied(n_prov_destiny)
  ) |>
    whep_carry_access(
      n_prov_destiny,
      intake_ygiac,
      n_excretion_ygs,
      stock_prod_ygps,
      livestock_units
    )
}

.finalize_manure_panel <- function(panel, excr_total, applied) {
  panel |>
    dplyr::left_join(excr_total, by = "year") |>
    dplyr::left_join(applied, by = "year") |>
    dplyr::mutate(
      loss_frac = dplyr::if_else(
        excr_total > 0,
        (excr_total - dplyr::coalesce(applied, 0)) / excr_total,
        0
      ),
      loss = excr_n * loss_frac
    ) |>
    dplyr::mutate(herd_total = sum(herd_lu, na.rm = TRUE), .by = year)
}


# --- Private helpers: urban panel ----------------------------------------------

.urban_identity <- function() {
  list(
    formula = "loss:population*excr_pc*loss_frac",
    labels = c(
      "Urban N loss",
      "Population",
      "Per-capita excretion",
      "Non-recycled fraction"
    )
  )
}

.build_urban_panel <- function(n_prov_destiny, population_yg) {
  orig <- n_prov_destiny[["origin"]]
  dst <- n_prov_destiny[["destiny"]]
  yr_n <- n_prov_destiny[["year"]]
  mg_n <- n_prov_destiny[["mg_n"]]

  keep_ex <- !is.na(dst) & dst == "population_food"
  excr_h <- if (any(keep_ex)) {
    c_ex <- .dc_sum_by(
      list(year = as.numeric(yr_n[keep_ex])),
      list(excr_h = as.numeric(mg_n[keep_ex]))
    )
    tibble::new_tibble(c_ex, nrow = length(c_ex$year)) |>
      whep_carry_access(n_prov_destiny)
  } else {
    tibble::tibble(year = double(), excr_h = double())
  }

  keep_rc <- !is.na(orig) &
    orig == "People" &
    .dc_in(dst, c("Cropland", "semi_natural_agroecosystems"))
  recycled <- if (any(keep_rc)) {
    c_rc <- .dc_sum_by(
      list(year = as.numeric(yr_n[keep_rc])),
      list(recycled = as.numeric(mg_n[keep_rc]))
    )
    tibble::new_tibble(c_rc, nrow = length(c_rc$year)) |>
      whep_carry_access(n_prov_destiny)
  } else {
    tibble::tibble(year = double(), recycled = double())
  }

  yr_p <- .dc_col_ci(population_yg, "year")
  pp_c <- .dc_col_ci(population_yg, "pop_mpeop_yg")
  pop <- if (nrow(population_yg) > 0L) {
    c_pp <- .dc_sum_by(
      list(year = as.numeric(population_yg[[yr_p]])),
      list(population = as.numeric(population_yg[[pp_c]]))
    )
    tibble::new_tibble(c_pp, nrow = length(c_pp$year)) |>
      whep_carry_access(population_yg)
  } else {
    tibble::tibble(year = double(), population = double())
  }

  .assemble_urban_panel(excr_h, recycled, pop) |>
    whep_carry_access(n_prov_destiny, population_yg)
}

.assemble_urban_panel <- function(excr_h, recycled, pop) {
  panel <- excr_h |>
    dplyr::full_join(recycled, by = "year") |>
    dplyr::full_join(pop, by = "year") |>
    dplyr::mutate(
      dplyr::across(c(excr_h, recycled, population), ~ dplyr::coalesce(.x, 0))
    ) |>
    dplyr::mutate(
      excr_pc = dplyr::if_else(population > 0, excr_h / population, 0),
      loss_frac = dplyr::if_else(excr_h > 0, (excr_h - recycled) / excr_h, 0),
      loss = excr_h - recycled
    )

  # excr_h = 0 forces the identity to 0 even when loss (excr_h - recycled)
  # isn't; warn instead of letting that mismatch pass silently.
  n_broken <- sum(panel$excr_h == 0 & panel$recycled != 0)
  if (n_broken > 0) {
    cli::cli_warn(c(
      "Urban losses: {n_broken} year{?s} with excr_h = 0 but recycled > 0.",
      "i" = "excr_pc and loss_frac both collapse to 0 there, so the",
      "i" = "additive identity no longer equals the observed loss."
    ))
  }

  panel
}


# --- Private helpers: shared across compartments ------------------------------

# Collapses an area/inputs/surplus panel (at any finer grain, e.g. province
# x destiny) down to the national level by summing, for the simplified
# Size/Intensity/Inefficiency decomposition used by cropland and
# semi-natural.
.national_area_panel <- function(panel) {
  panel |>
    dplyr::summarise(
      total_area = sum(area, na.rm = TRUE),
      inputs = sum(inputs, na.rm = TRUE),
      surplus = sum(surplus, na.rm = TRUE),
      .by = year
    )
}

.simple_area_identity <- function(target_label) {
  list(
    formula = "surplus:total_area*(inputs/total_area)*(surplus/inputs)",
    labels = c(target_label, "Size", "Intensity", "Inefficiency")
  )
}

# Reuses .assign_period_label() (circularity_index.R) for the same four
# reference periods (1860-1870, 1925-1935, 1960-1970, 2013-2023), then
# averages every numeric column within each period (plus any extra
# grouping columns), replacing `year` with the period's start year.
.period_average_panel <- function(panel, group_cols) {
  panel |>
    .assign_period_label() |>
    dplyr::mutate(
      year = as.numeric(stringr::str_extract(period_label, "^[0-9]+"))
    ) |>
    dplyr::summarise(
      dplyr::across(dplyr::where(is.numeric), ~ mean(.x, na.rm = TRUE)),
      .by = dplyr::all_of(c("year", group_cols))
    )
}

# Each reference period vs. the immediately preceding one (chained, not
# vs. a fixed 1860-1870 baseline), plus one extra transition spanning the
# full analysis window (1860-1870 straight to 2013-2023), for
# calculate_lmdi()'s `periods` argument: 1860-1870 -> 1925-1935 ->
# 1960-1970 -> 2013-2023, and 1860-1870 -> 2013-2023 (total change).
.reference_period_pairs <- function() {
  tibble::tibble(
    t0 = c(1860, 1925, 1960, 1860),
    t_t = c(1925, 1960, 2013, 2013)
  )
}

.raw_input_loaders <- function() {
  list(
    npp_ygpit = function() whep_read_file("npp_ygpit"),
    codes_coefs = function() whep_read_file("codes_coefs"),
    intake_ygiac = function() whep_read_file("intake_ygiac"),
    n_excretion_ygs = function() whep_read_file("n_excretion_ygs"),
    stock_prod_ygps = function() whep_read_file("stock_prod_ygps"),
    livestock_units = function() whep_read_file("livestock_units"),
    population_yg = function() whep_read_file("population_yg")
  )
}

# Only loads (via whep_read_file(), which may hit the network) the `keys`
# not already supplied as a non-NULL element of `raw`, so callers that only
# need a subset of the raw inputs never pay for the rest.
.default_raw_inputs <- function(raw, keys) {
  supplied <- names(raw)[!vapply(raw, is.null, logical(1))]
  missing <- setdiff(keys, supplied)
  raw[missing] <- purrr::map(.raw_input_loaders()[missing], ~ .x())
  raw[keys]
}

.empty_lmdi_decomp <- function() {
  tibble::tibble(
    period = character(),
    period_years = double(),
    factor_label = character(),
    component_type = character(),
    identity = character(),
    identity_var = character(),
    additive = double(),
    multiplicative = double(),
    multiplicative_log = double(),
    method_zero_handling = character()
  )
}

.run_compartment_lmdi <- function(panel, identity, by_period) {
  out <- calculate_lmdi(
    panel,
    identity = identity$formula,
    identity_labels = identity$labels,
    time_var = year,
    periods = if (by_period) .reference_period_pairs() else NULL,
    verbose = FALSE
  )
  if (nrow(out) == 0L && ncol(out) == 0L) {
    return(whep_carry_access(.empty_lmdi_decomp(), out, panel))
  }
  out
}

.warn_if_sign_change <- function(panel, value_col, group_cols, label) {
  nonzero <- panel |>
    dplyr::filter(!is.na({{ value_col }}), {{ value_col }} != 0) |>
    dplyr::arrange(year)
  flagged <- if (length(group_cols) > 0) {
    nonzero |>
      dplyr::mutate(
        prev_sign = dplyr::lag(sign({{ value_col }})),
        .by = dplyr::all_of(group_cols)
      )
  } else {
    nonzero |> dplyr::mutate(prev_sign = dplyr::lag(sign({{ value_col }})))
  }

  n_changes <- flagged |>
    dplyr::filter(!is.na(prev_sign), sign({{ value_col }}) * prev_sign < 0) |>
    nrow()

  if (n_changes > 0) {
    cli::cli_warn(c(
      "{label}: sign changes detected in {n_changes} year cell{?s}.",
      "i" = "LMDI cannot handle sign-changing series; consider Shapley/Sun."
    ))
  }
}

.decomp_mechanism_lookup <- function() {
  tibble::tribble(
    ~factor_label, ~mechanism,
    "Size", "Size",
    "Intensity", "Intensification",
    "Inefficiency", "Inefficiency",
    "Herd size", "Size",
    "Feed intensity", "Intensification",
    "Excreted feed fraction", "Inefficiency",
    "Management loss fraction", "Inefficiency",
    "Population", "Size",
    "Per-capita excretion", "Size",
    "Non-recycled fraction", "Inefficiency"
  )
}

.tag_mechanism <- function(decomp_df) {
  if (
    nrow(decomp_df) == 0L &&
      !all(c("factor_label", "component_type") %in% names(decomp_df))
  ) {
    return(
      whep_carry_access(
        ensure_columns(decomp_df, .empty_lmdi_decomp()) |>
          dplyr::mutate(mechanism = character()),
        decomp_df
      )
    )
  }
  decomp_df |>
    dplyr::left_join(.decomp_mechanism_lookup(), by = "factor_label") |>
    dplyr::mutate(
      mechanism = dplyr::if_else(component_type == "target", "Total", mechanism)
    )
}

.add_period_start <- function(decomp_df) {
  decomp_df |>
    dplyr::mutate(t0 = as.numeric(stringr::str_extract(period, "^[0-9]+")))
}

.cumulate_series <- function(detail, group_col, target_only) {
  component <- if (target_only) "target" else "factor"

  detail |>
    dplyr::filter(component_type == component) |>
    dplyr::summarise(
      contribution_mgn = sum(additive, na.rm = TRUE),
      .by = dplyr::all_of(c("t0", group_col))
    ) |>
    dplyr::arrange(t0) |>
    dplyr::mutate(
      cumulative_mgn = cumsum(contribution_mgn),
      .by = dplyr::all_of(group_col)
    )
}

# Smooths the noisy year-on-year contribution with a centered rolling
# mean (zoo::rollmean(), NA-padded at the edges, dropping the first/last
# ~window/2 years), to make sustained multi-year trends (e.g. a period
# of continuously improving efficiency) easier to see than in the raw
# series.
.add_rolling_mean <- function(df, group_col, window) {
  df |>
    dplyr::arrange(t0) |>
    dplyr::mutate(
      rolling_mgn = zoo::rollmean(
        contribution_mgn,
        k = window,
        fill = NA,
        align = "center"
      ),
      .by = dplyr::all_of(group_col)
    )
}

# Unlike .cumulate_series(), each transition already compares against the
# immediately preceding reference period (via .reference_period_pairs()),
# so contributions are just summed per transition, not accumulated
# further over time. Also normalizes to a per-year rate
# (contribution_per_yr_mgn = contribution_mgn / period_years), since the
# chained transitions and the Total transition span very different
# numbers of years and are otherwise not directly comparable.
.aggregate_period_series <- function(detail, group_col, target_only) {
  component <- if (target_only) "target" else "factor"

  detail |>
    dplyr::filter(component_type == component) |>
    dplyr::summarise(
      contribution_mgn = sum(additive, na.rm = TRUE),
      period_years = dplyr::first(period_years),
      .by = dplyr::all_of(c("period", group_col))
    ) |>
    dplyr::mutate(contribution_per_yr_mgn = contribution_mgn / period_years) |>
    .relabel_period_transitions()
}

# calculate_lmdi() labels a transition "1860-1925" (t0-t_final); relabel
# it with the short mean-year-vs-mean-year label shown under each bar
# (e.g. "1865-1930"), and the 1860-2013 transition as the full-period
# total. Levels are set explicitly (not left to alphabetical sort) so
# the total bar always plots last. See .period_caption() for the label
# key (which mean year stands for which reference window).
.relabel_period_transitions <- function(df) {
  window_labels <- c(
    `1860-1925` = "1865-1930",
    `1925-1960` = "1930-1965",
    `1960-2013` = "1965-2018",
    `1860-2013` = "Total (1865-2018)"
  )
  period_levels <- unname(window_labels)
  raw_period <- as.character(df$period)
  relabeled <- dplyr::coalesce(unname(window_labels[raw_period]), raw_period)
  extra_levels <- setdiff(unique(relabeled[!is.na(relabeled)]), period_levels)
  dplyr::mutate(
    df,
    period = factor(relabeled, levels = c(period_levels, extra_levels))
  )
}

# Explains the shorthand mean-year period labels (e.g. "1865-1930") used
# throughout the period plots and panels.
.period_caption <- function() {
  paste0(
    "Period labels show the mean year of each reference window: ",
    "1865 = mean of 1860-1870, 1930 = mean of 1925-1935, ",
    "1965 = mean of 1960-1970, 2018 = mean of 2013-2023."
  )
}

# Explains the rolling-mean window size, so the smoothed panels are
# never mistaken for the raw yearly ones.
.rolling_caption <- function(window) {
  paste0(
    "Contributions smoothed with a ",
    window,
    "-year centered rolling mean (edges dropped where undefined). ",
    "The black line marks the net (summed) change."
  )
}

# Sums the per-group rolling_mgn back into a single net-per-year series,
# for overlaying a net-total line on a stacked rolling-mean plot: with
# mixed-sign components, geom_col(position = "stack") plots positive and
# negative segments on opposite sides of zero, so the net change is not
# otherwise visible from the stack alone. Rows where any group is still
# NA (the rolling-mean edges) are dropped rather than partially summed.
.net_rolling_series <- function(df) {
  df |>
    dplyr::summarise(net_mgn = sum(rolling_mgn), .by = t0) |>
    dplyr::filter(!is.na(net_mgn))
}


# --- Private helpers: plots ---------------------------------------------------

# One dot per year on the net (summed-across-group) rolling-mean series,
# connected by a line, in black so it reads as a single net-change trend
# distinct from the stacked, colored components underneath it.
.geom_net_line <- function(net) {
  list(
    ggplot2::geom_line(
      data = net,
      mapping = ggplot2::aes(x = t0, y = net_mgn / 1000),
      inherit.aes = FALSE,
      color = "black"
    ),
    ggplot2::geom_point(
      data = net,
      mapping = ggplot2::aes(x = t0, y = net_mgn / 1000),
      inherit.aes = FALSE,
      color = "black",
      size = 1.5
    )
  )
}

.plot_cumulative_stack <- function(
  df,
  fill_var,
  title,
  colors = NULL,
  labels = ggplot2::waiver()
) {
  plot <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = t0, y = cumulative_mgn / 1000, fill = {{ fill_var }})
  ) +
    ggplot2::geom_area(position = "stack") +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.4, color = "grey40") +
    ggplot2::labs(
      x = NULL,
      y = "Cumulative contribution to territorial N losses (Gg N)",
      fill = NULL,
      title = title
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom")

  if (is.null(colors)) {
    plot
  } else {
    plot + ggplot2::scale_fill_manual(values = colors, labels = labels)
  }
}

# Same data as .plot_cumulative_stack(), but plots the un-accumulated
# year-on-year contribution (contribution_mgn) instead of the running
# total (cumulative_mgn).
.plot_yearly_stack <- function(
  df,
  fill_var,
  title,
  colors = NULL,
  labels = ggplot2::waiver()
) {
  plot <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = t0, y = contribution_mgn / 1000, fill = {{ fill_var }})
  ) +
    ggplot2::geom_col(position = "stack") +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.4, color = "grey40") +
    ggplot2::labs(
      x = NULL,
      y = "Year-on-year contribution to territorial N losses (Gg N)",
      fill = NULL,
      title = title
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom")

  if (is.null(colors)) {
    plot
  } else {
    plot + ggplot2::scale_fill_manual(values = colors, labels = labels)
  }
}

# Same data as .plot_yearly_stack(), but plots the smoothed rolling_mgn
# (see .add_rolling_mean()) instead of the raw, noisy year-on-year
# contribution.
.plot_rolling_stack <- function(
  df,
  fill_var,
  title,
  colors = NULL,
  labels = ggplot2::waiver(),
  y_label = "Contribution to territorial N surplus and losses (Gg N/yr)",
  caption = NULL
) {
  plot <- ggplot2::ggplot(
    df,
    ggplot2::aes(x = t0, y = rolling_mgn / 1000, fill = {{ fill_var }})
  ) +
    ggplot2::geom_col(position = "stack") +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.4, color = "grey40") +
    .geom_net_line(.net_rolling_series(df)) +
    ggplot2::labs(
      x = NULL,
      y = y_label,
      fill = NULL,
      title = title,
      caption = caption
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom")

  if (is.null(colors)) {
    plot
  } else {
    plot + ggplot2::scale_fill_manual(values = colors, labels = labels)
  }
}

.plot_period_bars <- function(
  df,
  fill_var,
  title,
  colors,
  labels = ggplot2::waiver(),
  y_label = "Contribution to territorial N surplus and losses (Gg N/yr)",
  caption = .period_caption()
) {
  ggplot2::ggplot(
    df,
    ggplot2::aes(
      x = period,
      y = contribution_per_yr_mgn / 1000,
      fill = {{ fill_var }}
    )
  ) +
    ggplot2::geom_col() +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.4, color = "grey40") +
    ggplot2::scale_fill_manual(values = colors, labels = labels) +
    ggplot2::labs(
      x = NULL,
      y = y_label,
      fill = NULL,
      title = title,
      caption = caption
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom")
}

# One compartment's own factors (not its total contribution to the AFS-wide
# view): cumulates each factor_label over time and stacks them, auto-titled
# from the compartment's own target label (e.g. "Cropland N surplus").
.plot_compartment_factor_panel <- function(decomp) {
  title <- unique(decomp$factor_label[decomp$component_type == "target"])[1]

  decomp |>
    .add_period_start() |>
    .cumulate_series("factor_label", target_only = FALSE) |>
    .plot_cumulative_stack(factor_label, title)
}

.plot_compart_factor_yearly <- function(decomp) {
  title <- unique(decomp$factor_label[decomp$component_type == "target"])[1]

  decomp |>
    .add_period_start() |>
    .cumulate_series("factor_label", target_only = FALSE) |>
    .plot_yearly_stack(factor_label, title)
}

.plot_compart_factor_roll <- function(decomp, window) {
  title <- unique(decomp$factor_label[decomp$component_type == "target"])[1]

  .compart_roll_factor_data(decomp, window) |>
    .plot_rolling_stack(factor_label, title)
}

# One compartment's own factors, rolling mean (not cumulated), keeping
# factor_label instead of collapsing it — the rolling counterpart of
# .compart_period_factor_data().
.compart_roll_factor_data <- function(decomp, window) {
  decomp |>
    .add_period_start() |>
    .cumulate_series("factor_label", target_only = FALSE) |>
    .add_rolling_mean("factor_label", window)
}

# Rolling counterpart of .plot_compartment_period_bar(): same
# axis-sharing (`y_label`/`ylim`) support, but one bar per year (the
# rolling-mean-smoothed value) instead of one bar per reference period.
.plot_compartment_rolling_bar <- function(
  plot_data,
  title,
  y_label = NULL,
  ylim = NULL
) {
  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(x = t0, y = rolling_mgn / 1000, fill = factor_label)
  ) +
    ggplot2::geom_col(position = "stack") +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.4, color = "grey40") +
    .geom_net_line(.net_rolling_series(plot_data)) +
    ggplot2::scale_fill_manual(values = .factor_label_colors()) +
    ggplot2::coord_cartesian(ylim = ylim) +
    ggplot2::labs(
      x = NULL,
      y = y_label,
      fill = NULL,
      title = title
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(legend.position = "bottom")
}

# Aggregates one compartment's own factors per reference-period
# transition (not cumulated, matching .aggregate_period_series(), but
# keeping factor_label instead of collapsing it), and normalizes to a
# per-year rate the same way .aggregate_period_series() does.
.compart_period_factor_data <- function(decomp) {
  decomp |>
    dplyr::filter(component_type == "factor") |>
    dplyr::summarise(
      contribution_mgn = sum(additive, na.rm = TRUE),
      period_years = dplyr::first(period_years),
      .by = dplyr::all_of(c("period", "factor_label"))
    ) |>
    dplyr::mutate(contribution_per_yr_mgn = contribution_mgn / period_years) |>
    .relabel_period_transitions()
}

# Stacked geom_col() bars sum positive and negative factor contributions
# separately per period; the range must be computed the same way (not
# just min/max of the raw values) for each data frame in `plot_data_list`
# *separately* (each is one compartment's own bars), then combined by
# taking the overall min/max across them — summing across compartments
# first would inflate the range, since they're never actually stacked
# together in the same bar.
.stacked_bar_totals <- function(df, value_col, x_col) {
  df |>
    dplyr::mutate(
      stack_side = dplyr::if_else(.data[[value_col]] >= 0, "pos", "neg")
    ) |>
    dplyr::summarise(
      stack_total = sum(.data[[value_col]], na.rm = TRUE) / 1000,
      .by = dplyr::all_of(c(x_col, "stack_side"))
    )
}

.stacked_bar_range <- function(plot_data_list, value_col, x_col) {
  totals <- plot_data_list |>
    purrr::map(\(df) .stacked_bar_totals(df, value_col, x_col)) |>
    purrr::list_rbind()
  c(min(c(totals$stack_total, 0)), max(c(totals$stack_total, 0)))
}

# Titled with the compartment's panel title so it reads like a facet
# strip once combined by .compartment_panel_row(). `y_label` is left
# `NULL` for panels that share the same y-axis meaning as their neighbor
# (Semi-natural reuses Cropland's "N surpluses" axis, Urban reuses
# Livestock's "N losses" axis), so the title is only printed once per
# pair. `ylim` fixes both axis-sharing panels to the same numeric range
# (see .stacked_bar_range()), for a direct visual comparison.
.plot_compartment_period_bar <- function(
  plot_data,
  title,
  y_label = NULL,
  ylim = NULL
) {
  ggplot2::ggplot(
    plot_data,
    ggplot2::aes(
      x = period,
      y = contribution_per_yr_mgn / 1000,
      fill = factor_label
    )
  ) +
    ggplot2::geom_col() +
    ggplot2::geom_hline(yintercept = 0, linewidth = 0.4, color = "grey40") +
    ggplot2::scale_fill_manual(values = .factor_label_colors()) +
    ggplot2::coord_cartesian(ylim = ylim) +
    ggplot2::labs(
      x = NULL,
      y = y_label,
      fill = NULL,
      title = title
    ) +
    ggplot2::theme_minimal() +
    ggplot2::theme(
      legend.position = "bottom",
      axis.text.x = ggplot2::element_text(
        angle = 30,
        hjust = 1,
        margin = ggplot2::margin(t = 6)
      ),
      plot.margin = ggplot2::margin(t = 5, r = 5, b = 10, l = 15)
    )
}

# Combines the four compartment panels side by side, collecting all
# four fill legends into a single shared one at the bottom.
.compartment_panel_row <- function(
  p_cropland,
  p_semi_natural,
  p_manure,
  p_urban,
  title = NULL,
  caption = NULL
) {
  patchwork::wrap_plots(
    p_cropland,
    p_semi_natural,
    p_manure,
    p_urban,
    nrow = 1
  ) +
    patchwork::plot_layout(guides = "collect") +
    patchwork::plot_annotation(title = title, caption = caption) &
    ggplot2::theme(
      legend.position = "bottom",
      legend.box.spacing = ggplot2::unit(0.5, "cm"),
      legend.text = ggplot2::element_text(size = 11)
    )
}

# Combines the by-compartment and by-mechanism period panels side by
# side, under one shared overall title (each panel keeps its own short
# title and legend, since the two use different fill scales).
.n_losses_two_panel <- function(
  p_compartment,
  p_mechanism,
  title,
  caption = NULL
) {
  patchwork::wrap_plots(p_compartment, p_mechanism, nrow = 1) +
    patchwork::plot_annotation(title = title, caption = caption)
}

# One fixed, unique color per factor_label across all four compartments
# (Cropland and Semi-natural share the Size/Intensity/Inefficiency
# labels, so they get the same color for the same concept). Chosen to
# also stay reasonably distinct from .compartment_typology_colors() and
# .mechanism_colors(), though those two aren't shown on this plot.
.factor_label_colors <- function() {
  c(
    "Size" = "#E41A1C",
    "Intensity" = "#377EB8",
    "Inefficiency" = "#4DAF4A",
    "Herd size" = "#984EA3",
    "Feed intensity" = "#F781BF",
    "Excreted feed fraction" = "#999999",
    "Management loss fraction" = "#66C2A5",
    "Population" = "#FC8D62",
    "Per-capita excretion" = "#8DA0CB",
    "Non-recycled fraction" = "#A6D854"
  )
}

# Matches the typology colors used in typologies_spain.R /
# typologies_spain_plot.R, so compartment colors read consistently with
# the typology figures elsewhere in the package.
.compartment_typology_colors <- function() {
  c(
    cropland = "#F7DD5A",
    semi_natural = "#66a61e",
    manure = "#b3001b",
    urban = "#6A5ACD"
  )
}

# Cropland dimensions reuse the cropland/livestock typology colors
# (yellow/red) for visual consistency; cropland_destiny gets blue since
# there's no third typology color to reuse.
.specialization_colors <- function() {
  c(
    cropland_province = "#F7DD5A",
    cropland_destiny = "#377EB8",
    livestock_species = "#b3001b"
  )
}

.destiny_mix_colors <- function() {
  c(
    domestic_food = "#1B9E77",
    feed = "#D95F02",
    exported = "#7570B3",
    non_food = "#999999"
  )
}

.destiny_mix_labels <- function() {
  c(
    domestic_food = "Domestic food",
    feed = "Feed",
    exported = "Export",
    non_food = "Non-food"
  )
}

.compartment_display_labels <- function() {
  c(
    cropland = "Cropland",
    semi_natural = "Semi-natural",
    manure = "Livestock",
    urban = "Urban"
  )
}

# Spells out "Semi-natural agroecosystems" in full, unlike the shorter
# .compartment_display_labels() used for legends elsewhere — this is the
# only place each compartment name appears as a standalone panel title.
.compartment_panel_titles <- function() {
  c(
    cropland = "Cropland",
    semi_natural = "Semi-natural agroecosystems",
    manure = "Livestock",
    urban = "Urban"
  )
}

# Deliberately outside the yellow/green/dark-red/slate-blue-purple hues
# used by .compartment_typology_colors(), so the two plots never share a
# color for a different meaning.
.mechanism_colors <- function() {
  c(
    Size = "#4477AA",
    Specialization = "#E67E00",
    Intensification = "#22A6B3",
    Inefficiency = "#795548"
  )
}
