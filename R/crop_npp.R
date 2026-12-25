#' Estimate potential net primary production.
#'
#' Estimates potential net primary production per unit area, used downstream to
#' scale weed biomass on cropland. Several methods are available; the default
#' `lpjml` reads gross managed-grassland NPP from a finished LPJmL run, while the
#' climate methods compute potential NPP from temperature, water input and
#' actual evapotranspiration.
#'
#' @param x A tibble. The climate methods require `temp_c` (mean annual
#'   temperature, degrees C), `water_input_mm` (precipitation plus irrigation)
#'   and `aet_mm` (actual evapotranspiration). The `lpjml` method instead needs
#'   a spatial key to join the gridded grass NPP (see `lpjml`).
#' @param method Potential-NPP method, one of `"lpjml"` (default), `"miami"`,
#'   `"nceas"` or `"rosenzweig"`.
#' @param lpjml A named list of options for the `lpjml` method (passed to the
#'   LPJmL grass reader). Ignored by the climate methods.
#' @return The input tibble with `npp_potential_dm_t_ha` (potential NPP, t DM per
#'   hectare) and `method_npp_potential` (the method used).
#' @export
#' @examples
#' calculate_potential_npp(
#'   tibble::tibble(temp_c = 15, water_input_mm = 800, aet_mm = 700),
#'   method = "miami"
#' )
calculate_potential_npp <- function(
  x,
  method = c("lpjml", "miami", "nceas", "rosenzweig"),
  lpjml = list()
) {
  method <- rlang::arg_match(method)
  out <- switch(
    method,
    lpjml = .potential_npp_lpjml(x, lpjml),
    miami = .potential_npp_miami(x),
    nceas = .potential_npp_nceas(x),
    rosenzweig = .potential_npp_rosenzweig(x)
  )
  dplyr::mutate(out, method_npp_potential = method)
}

#' Estimate crop above-ground residue biomass.
#'
#' Estimates crop residue dry matter from production and area using an ensemble
#' of an IPCC 2019 linear model and a `bio_coefs` residue:product ratio. The
#' irrigation and modern-variety adjustments activate only when their driver
#' columns are present in `x`.
#'
#' @param x A tibble with `item_prod_code`, `production_t` (fresh matter) and
#'   `area_ha`. Optional `water_regime` (`"Irrigated"`, `"Rainfed"` or
#'   `"Mixed"`; any other value, including `NA`, aborts) enables the
#'   irrigation adjustment; optional `year` plus `region_hanpp` enable the
#'   modern-variety adjustment.
#' @param method Residue method: `"ensemble"` (default, weighted IPCC + ratio),
#'   `"ipcc"` (IPCC linear only) or `"ratio"` (`bio_coefs` ratio only).
#' @param weights Named list; `w_ipcc` is the IPCC weight in the ensemble (0-1,
#'   default 0.5), used only when `method = "ensemble"`.
#' @param residue_anchor How sugar cane (`156`) and oil palm fruit (`254`)
#'   residues are priced: `"ensemble"` (default, keeps `method` unchanged for
#'   all crops) or `"cbs_anchored"` (replaces those two crops with the
#'   commodity-balance field-measurement anchors from [get_primary_residues()]:
#'   0.14 t DM per t fresh sugar cane stalk, Hassuani, da Silva & Neves 2005,
#'   Proc. ISSCT 25, p. 394; and 60 Mt DM / 83.09 Mt fresh oil palm fruit
#'   bunches, Agensi Inovasi Malaysia 2013, National Biomass Strategy 2020,
#'   Exhibit 1; whep#1653). Recorded in `method_residue_anchor`.
#' @param ipcc_crop_scope Which `ipcc_crop_mapping` items enter the IPCC linear
#'   residue model: `"core"` (default, keeps the 62 `crop_group = "Other"` rows
#'   added in whep#1437 at `ipcc_crop = NA` so published values stay unchanged)
#'   or `"extended"` (fills missing `ipcc_crop` from `ipcc_crop_extended`:
#'   `Cotton`, `Other_fiber`, `Permanent_crops`, `Fodder_crops`, `Vegetables`;
#'   whep#1498). Note that `Cotton`, `Other_fiber`, `Permanent_crops` and
#'   `Vegetables` carry `assumed, unverified` lines in `ipcc_residue_coefs`,
#'   and only `Fodder_crops` cites IPCC (2006/2019) Table 11.2. Recorded in
#'   `method_ipcc_crop_scope`.
#' @return The input tibble with `product_dm_t`, `yield_dm_t_ha`, `residue_dm_t`,
#'   `method_residue`, `method_residue_anchor`, `method_ipcc_crop_scope` and
#'   `method_residue_group`. The latter is `"ipcc_group"` for an item with an
#'   IPCC crop group, and `"unmapped_uncorrected"` for one without: that item
#'   gets no irrigation or modern-variety residue correction (both are keyed on
#'   the crop group), which is not the same as a correction that was computed
#'   and found to be 1.
#' @export
#' @examples
#' calculate_crop_residues(
#'   tibble::tibble(item_prod_code = "15", production_t = 100, area_ha = 40)
#' )
calculate_crop_residues <- function(
  x,
  method = c("ensemble", "ipcc", "ratio"),
  weights = list(w_ipcc = 0.5),
  residue_anchor = c("ensemble", "cbs_anchored"),
  ipcc_crop_scope = c("core", "extended")
) {
  method <- rlang::arg_match(method)
  residue_anchor <- rlang::arg_match(residue_anchor)
  ipcc_crop_scope <- rlang::arg_match(ipcc_crop_scope)
  .crop_npp_validate(
    x,
    c("item_prod_code", "production_t", "area_ha"),
    "calculate_crop_residues"
  )
  w_ipcc <- .residue_weight(weights)
  x |>
    .residue_dm_conversions() |>
    .residue_ipcc(ipcc_crop_scope) |>
    .residue_ratio() |>
    .stamp_residue_group() |>
    .residue_irrigation_factor() |>
    .residue_variety_factor() |>
    .residue_combine(method, w_ipcc) |>
    dplyr::mutate(
      method_residue = method,
      method_residue_anchor = residue_anchor,
      method_ipcc_crop_scope = ipcc_crop_scope
    ) |>
    .residue_apply_cbs_anchors(residue_anchor) |>
    .residue_cleanup()
}

#' Estimate crop below-ground (root) biomass.
#'
#' Estimates root dry matter from above-ground biomass using an ensemble of a
#' root:shoot ratio (`rs_default`) and a reference below-ground biomass per
#' hectare (`bg_ref_dm_t_ha`). Both come from `ipcc_root_coefs`, with
#' `bio_coefs` fallbacks. Verified rows in `ipcc_root_coefs` cite IPCC (2006)
#' Vol. 4 Ch. 11 Table 11.2 and IPCC (2019) Vol. 4 Ch. 11 Table 11.1a. Eleven
#' crop rows absent from those tables (permanent crops, vegetables, groundnuts,
#' oilseeds, sugar crops, and fiber crops) and all `bg_ref_dm_t_ha` values are
#' marked assumed or origin unverified in the table's provenance columns. The
#' nitrogen-input and irrigation adjustments activate only when their driver
#' columns are present in `x`.
#'
#' @param x A tibble with `item_prod_code`, `product_dm_t`, `residue_dm_t` and
#'   `area_ha`. Optional `n_input_kg_ha` enables the nitrogen adjustment;
#'   optional `water_regime` (`"Irrigated"`, `"Rainfed"` or `"Mixed"`; any
#'   other value, including `NA`, aborts) enables the irrigation adjustment.
#' @param method Root method: `"ensemble"` (default, weighted root:shoot +
#'   reference), `"root_shoot"` (root:shoot ratio only) or `"reference"`
#'   (reference below-ground biomass only).
#' @param weights Named list; `w_ref` is the reference weight in the ensemble
#'   (0-1, default 0.5), used only when `method = "ensemble"`.
#' @param irrigation Which irrigated crops take the root:shoot factor of
#'   `irrigation_adj` (0.85 irrigated), used only when `x` has
#'   `water_regime`: `"except_paddy"` (default) applies it to every crop but
#'   paddy rice, which is flooded whether irrigated or not; `"all_crops"`
#'   applies it to every crop, as afsetools does; `"none"` applies no
#'   irrigation factor. Water stress raises root:shoot across crops (Eziz et
#'   al. 2017, \doi{10.1002/ece3.3630}; Kou et al. 2022,
#'   \doi{10.3389/fpls.2022.1085409}; Seidel et al. 2024,
#'   \doi{10.1016/j.scitotenv.2024.176738}), implying an irrigated factor of
#'   about 0.70 to 0.88 (whep#1536).
#' @param unmapped_root_n How crops absent from `ipcc_crop_mapping` (or whose
#'   `crop_group` is absent from `crop_rs_n_response`) are treated when `x`
#'   has `n_input_kg_ha`: `"wheat_reference"` (default; assumed, unverified,
#'   fills missing `rs_n_sensitivity` with 1, the Wheat reference maximum in
#'   `crop_rs_n_response`, keeping existing outputs unchanged pending
#'   maintainer decision on whep#1663) or `"uncorrected"` (fills missing
#'   `rs_n_sensitivity` with 0, applying no nitrogen root:shoot adjustment,
#'   matching [calculate_crop_residues()]). Recorded per row in
#'   `method_root_n_group`.
#' @param ipcc_crop_scope Which `ipcc_crop_mapping` items enter
#'   `ipcc_root_coefs`: `"core"` (default, keeps the 62 `crop_group = "Other"`
#'   rows added in whep#1437 at `ipcc_crop = NA` so published values stay
#'   unchanged) or `"extended"` (fills missing `ipcc_crop` from
#'   `ipcc_crop_extended`: `Cotton`, `Other_fiber`, `Permanent_crops`,
#'   `Fodder_crops`, `Vegetables`; whep#1498). Note that `Cotton`,
#'   `Other_fiber`, `Permanent_crops` and `Vegetables` carry `assumed,
#'   unverified` `rs_default` rows, `Fodder_crops` applies perennial-grass
#'   `rs_default = 0.80` (vs 0.54 non-N-fixing forages and 0.22 grain maize),
#'   and all five carry unverified `bg_ref_dm_t_ha`. Recorded in
#'   `method_ipcc_crop_scope`.
#' @return The input tibble with `root_dm_t`, `method_root`,
#'   `method_ipcc_crop_scope` and `method_root_n_group`, plus
#'   `method_root_irrigation` when `x` has `water_regime`.
#'   `method_root_n_group` is `"not_applied"` when `x` has no `n_input_kg_ha`,
#'   `"ipcc_group"` when `n_input_kg_ha` is present and the item maps to
#'   `crop_rs_n_response`, and `"unmapped_wheat_reference"` or
#'   `"unmapped_uncorrected"` for an unmapped item according to
#'   `unmapped_root_n`.
#' @export
#' @examples
#' calculate_crop_roots(
#'   tibble::tibble(
#'     item_prod_code = "15",
#'     product_dm_t = 87.9,
#'     residue_dm_t = 135.75,
#'     area_ha = 40
#'   )
#' )
calculate_crop_roots <- function(
  x,
  method = c("ensemble", "root_shoot", "reference"),
  weights = list(w_ref = 0.5),
  irrigation = c("except_paddy", "all_crops", "none"),
  unmapped_root_n = c("wheat_reference", "uncorrected"),
  ipcc_crop_scope = c("core", "extended")
) {
  method <- rlang::arg_match(method)
  irrigation <- rlang::arg_match(irrigation)
  unmapped_root_n <- rlang::arg_match(unmapped_root_n)
  ipcc_crop_scope <- rlang::arg_match(ipcc_crop_scope)
  .crop_npp_validate(
    x,
    c("item_prod_code", "product_dm_t", "residue_dm_t", "area_ha"),
    "calculate_crop_roots"
  )
  w_ref <- .root_weight(weights)
  x |>
    .root_coefs_join(ipcc_crop_scope) |>
    .root_n_factor(unmapped_root_n) |>
    .root_irrigation_factor(irrigation) |>
    .root_estimates() |>
    .root_combine(method, w_ref) |>
    dplyr::mutate(
      method_root = method,
      method_ipcc_crop_scope = ipcc_crop_scope
    ) |>
    .root_cleanup()
}

#' Estimate total crop net primary production.
#'
#' Assembles total crop net primary production (product plus residue plus root
#' dry matter) by running [calculate_crop_residues()] then
#' [calculate_crop_roots()].
#'
#' @param x A tibble with `item_prod_code`, `production_t` and `area_ha`, plus
#'   any optional adjustment columns used by the residue and root steps.
#' @param residue_method Residue method passed to [calculate_crop_residues()].
#' @param root_method Root method passed to [calculate_crop_roots()].
#' @param weights Named list of ensemble weights; `w_ipcc` for residues and
#'   `w_ref` for roots (each 0-1, default 0.5).
#' @param root_irrigation Irrigated root:shoot scope passed to
#'   [calculate_crop_roots()] as `irrigation`.
#' @param residue_anchor Residue anchor option passed to
#'   [calculate_crop_residues()]: `"ensemble"` (default) or `"cbs_anchored"`.
#' @param unmapped_root_n Unmapped-crop root nitrogen-response option passed
#'   to [calculate_crop_roots()]: `"wheat_reference"` (default) or
#'   `"uncorrected"`.
#' @param ipcc_crop_scope IPCC crop-mapping scope passed to
#'   [calculate_crop_residues()] and [calculate_crop_roots()]: `"core"`
#'   (default) or `"extended"` (whep#1498).
#' @return The input tibble with `product_dm_t`, `yield_dm_t_ha`, `residue_dm_t`,
#'   `root_dm_t`, `crop_npp_dm_t`, `method_residue`, `method_residue_anchor`,
#'   `method_ipcc_crop_scope`, `method_residue_group`, `method_root` and
#'   `method_root_n_group`.
#' @export
#' @examples
#' calculate_crop_npp(
#'   tibble::tibble(item_prod_code = "15", production_t = 100, area_ha = 40)
#' )
calculate_crop_npp <- function(
  x,
  residue_method = "ensemble",
  root_method = "ensemble",
  weights = list(w_ipcc = 0.5, w_ref = 0.5),
  root_irrigation = "except_paddy",
  residue_anchor = c("ensemble", "cbs_anchored"),
  unmapped_root_n = c("wheat_reference", "uncorrected"),
  ipcc_crop_scope = c("core", "extended")
) {
  residue_anchor <- rlang::arg_match(residue_anchor)
  unmapped_root_n <- rlang::arg_match(unmapped_root_n)
  ipcc_crop_scope <- rlang::arg_match(ipcc_crop_scope)
  x |>
    calculate_crop_residues(
      method = residue_method,
      weights = weights,
      residue_anchor = residue_anchor,
      ipcc_crop_scope = ipcc_crop_scope
    ) |>
    calculate_crop_roots(
      method = root_method,
      weights = weights,
      irrigation = root_irrigation,
      unmapped_root_n = unmapped_root_n,
      ipcc_crop_scope = ipcc_crop_scope
    ) |>
    dplyr::mutate(crop_npp_dm_t = product_dm_t + residue_dm_t + root_dm_t)
}

#' Estimate cropland NPP components including weeds.
#'
#' Assembles full cropland net primary production: scales weed biomass from
#' potential NPP and the `weed_npp_scaling` factors, then partitions crop and
#' weed biomass into dry matter, carbon and nitrogen via
#' [calculate_npp_carbon_nitrogen()].
#'
#' The `weed_npp_scaling` table is taken from an earlier regional historical
#' reconstruction and is flagged `to_be_revised`: it is Spain-specific and not
#' validated for WHEP's global scope. A `weed_scaling_to_be_revised` column
#' records this on the output and a one-time warning is emitted.
#'
#' @param x A tibble with `item_prod_code`, `area_ha`, `year`, `product_dm_t`,
#'   `residue_dm_t` and `root_dm_t` (e.g. the output of [calculate_crop_npp()]).
#'   When `npp_potential_dm_t_ha` is absent it is computed via
#'   [calculate_potential_npp()] (which, for the default `lpjml` method, needs
#'   `lon`/`lat`).
#' @param .by Optional character vector of grouping columns used to fill missing
#'   weed-scaling factors with the group mean.
#' @param potential A named list selecting the potential-NPP source: `method`
#'   (default `"lpjml"`) and `lpjml` options.
#' @return The input tibble with weed dry matter, the dry-matter / nitrogen /
#'   carbon partition for crop, weeds and total, and `weed_scaling_to_be_revised`.
#' @export
#' @examples
#' tibble::tibble(
#'   item_prod_code = "15", production_t = 100, area_ha = 40,
#'   year = 2000, npp_potential_dm_t_ha = 5
#' ) |>
#'   calculate_crop_npp() |>
#'   calculate_crop_npp_components()
calculate_crop_npp_components <- function(
  x,
  .by = NULL,
  potential = list(method = "lpjml")
) {
  .crop_npp_validate(
    x,
    c(
      "item_prod_code",
      "area_ha",
      "year",
      "product_dm_t",
      "residue_dm_t",
      "root_dm_t"
    ),
    "calculate_crop_npp_components"
  )
  x |>
    .components_potential(potential) |>
    .components_weeds(.by) |>
    calculate_npp_carbon_nitrogen()
}

#' Partition crop and weed NPP into dry matter, carbon and nitrogen.
#'
#' Converts crop NPP components (product, residue, root) and weed biomass to
#' nitrogen and carbon using the `bio_coefs` per-component coefficients and the
#' `weed_coefs` scalars. Root and weed below-ground nitrogen include
#' rhizodeposits. Root carbon uses `root_c_kgdm`, which includes root biomass
#' carbon plus rhizodeposit carbon per tonne of root dry matter; use
#' `root_mass_c_kgdm` in `bio_coefs` for root tissue carbon alone. The
#' residue-to-soil split is computed only when a `residue_soil_dm_t` column
#' (from [calculate_residue_destinies()]) is present.
#'
#' @param x A tibble with `item_prod_code`, `product_dm_t`, `residue_dm_t` and
#'   `root_dm_t`. Optional `weed_ag_dm_t` (above-ground weed dry matter; treated
#'   as 0 when absent), `crop_npp_dm_t` (kept when present) and
#'   `residue_soil_dm_t` (enables the soil-residue nitrogen and carbon split).
#' @return The input tibble with weed dry matter, and nitrogen (`*_n_t`) and
#'   carbon (`*_c_t`) for product, residue, root, weeds, crop NPP and total NPP,
#'   plus `method_weed_npp`: `"supplied"` where `weed_ag_dm_t` arrived and
#'   `"absent_zero"` where it did not and the weed terms are a fill. Filter on
#'   it before reading `weed_npp_c_t` or `weed_npp_n_t` as a measurement -- an
#'   absent weed stream and a weed-free field are the same zero otherwise
#'   (whep#1034).
#' @export
#' @examples
#' tibble::tibble(item_prod_code = "15", production_t = 100, area_ha = 40) |>
#'   calculate_crop_npp() |>
#'   calculate_npp_carbon_nitrogen()
calculate_npp_carbon_nitrogen <- function(x) {
  .crop_npp_validate(
    x,
    c("item_prod_code", "product_dm_t", "residue_dm_t", "root_dm_t"),
    "calculate_npp_carbon_nitrogen"
  )
  x |>
    .npp_cn_join_coefs() |>
    .npp_cn_weeds() |>
    .npp_cn_crop() |>
    .npp_cn_soil_residue() |>
    .npp_cn_cleanup()
}

.npp_coef <- function(coefs, model, param, component = NULL) {
  mask <- coefs$model == model & coefs$parameter == param
  if (!is.null(component)) {
    mask <- mask & coefs$component == component
  }
  val <- coefs$value[mask]
  if (length(val) != 1L) {
    cli::cli_abort(
      "npp_model_coefs: no unique match for model {.val {model}}, parameter \\
       {.val {param}}{if (is.null(component)) '' else \\
       paste0(', component ', component)}."
    )
  }
  val
}

.potential_npp_miami <- function(x) {
  coefs <- whep::whep_coef_table("npp_model_coefs")
  t_max <- .npp_coef(coefs, "Miami", "Max_gCm2yr", "F_MAT")
  t_mid <- .npp_coef(coefs, "Miami", "Midpoint", "F_MAT")
  t_rate <- .npp_coef(coefs, "Miami", "Rate", "F_MAT")
  p_max <- .npp_coef(coefs, "Miami", "Max_gCm2yr", "F_MAP")
  p_rate <- .npp_coef(coefs, "Miami", "Rate", "F_MAP")
  dplyr::mutate(
    x,
    npp_potential_dm_t_ha = pmin(
      (t_max / (1 + exp(t_mid - t_rate * temp_c))) / 100,
      (p_max * (1 - exp(-p_rate * water_input_mm))) / 100
    )
  )
}

.potential_npp_nceas <- function(x) {
  coefs <- whep::whep_coef_table("npp_model_coefs")
  carbon_fraction <- whep::whep_coef_table("weed_coefs")$residue_c_kgdm_weed
  a_max <- .npp_coef(coefs, "NCEAS_nontree_ANPP", "Max_gCm2yr")
  a_rate <- .npp_coef(coefs, "NCEAS_nontree_ANPP", "Rate")
  dplyr::mutate(
    x,
    npp_potential_dm_t_ha = a_max *
      (1 - exp(-a_rate * water_input_mm)) /
      (100 * carbon_fraction)
  )
}

.potential_npp_rosenzweig <- function(x) {
  coefs <- whep::whep_coef_table("npp_model_coefs")
  slope <- .npp_coef(coefs, "Rosenzweig", "Slope")
  intercept <- .npp_coef(coefs, "Rosenzweig", "Intercept")
  dplyr::mutate(
    x,
    npp_potential_dm_t_ha = 10^(slope * log10(aet_mm) + intercept) / 100
  )
}

.potential_npp_lpjml <- function(x, options) {
  if (!all(c("lon", "lat", "year") %in% names(x))) {
    cli::cli_abort(
      "calculate_potential_npp(method = \"lpjml\") needs {.field lon}, \\
       {.field lat} and {.field year} to join the gridded grass NPP."
    )
  }
  # Gross above-ground grass NPP: grass_access_shares() keeps grazable = 1, so
  # .lpjml_grass_to_dm() applies only the above-ground (0.46) and carbon-to-DM
  # conversion, not the grazing access reduction.
  grass <- do.call(read_lpjml_grass_productivity, options) |>
    dplyr::mutate(
      lon = round(lon, 2),
      lat = round(lat, 2),
      npp_potential_dm_t_ha = .lpjml_grass_to_dm(
        grass_npp,
        grass_access_shares()
      )
    ) |>
    dplyr::select(lon, lat, year, npp_potential_dm_t_ha)
  x |>
    dplyr::mutate(lon = round(lon, 2), lat = round(lat, 2)) |>
    dplyr::inner_join(grass, by = c("lon", "lat", "year"))
}

.crop_npp_validate <- function(x, required, fn) {
  missing <- required[
    !purrr::map_lgl(required, function(col) {
      rlang::has_name(x, col)
    })
  ]
  if (length(missing) > 0) {
    cli::cli_abort("{fn}: missing required column{?s} {.field {missing}}.")
  }
  invisible(x)
}

.residue_weight <- function(weights) {
  w <- weights[["w_ipcc"]]
  if (is.null(w)) {
    w <- 0.5
  }
  if (w < 0 || w > 1) {
    cli::cli_abort("{.arg w_ipcc} must be between 0 and 1, not {w}.")
  }
  w
}

.residue_dm_conversions <- function(x) {
  coefs <- whep::whep_coef_table("bio_coefs")
  code <- as.character(x$item_prod_code)
  idx <- match(code, coefs$item_prod_code)
  prod_t <- as.numeric(x$production_t)
  prod_t[is.na(prod_t)] <- 0
  prod_dm <- prod_t * coefs$product_dm_kgfm[idx]
  x$item_prod_code <- code
  x$product_dm_kgfm <- coefs$product_dm_kgfm[idx]
  x$residue_dm_kgfm <- coefs$residue_dm_kgfm[idx]
  x$residue_kg_product_fm_kg <- coefs$residue_kg_product_fm_kg[idx]
  x$production_t <- prod_t
  x$product_dm_t <- prod_dm
  x$yield_dm_t_ha <- data.table::fifelse(x$area_ha > 0, prod_dm / x$area_ha, 0)
  x
}

# Resolve `ipcc_crop` under `ipcc_crop_scope` (whep#1498):
# - `"core"` (default): leaves the 62 `crop_group` "Other" rows added in
#   whep#1437 without an `ipcc_crop`, preserving published residue and root
#   values.
# - `"extended"`: coalesces `ipcc_crop` with `ipcc_crop_extended` (the
#   afsetools classes Cotton, Other_fiber, Permanent_crops, Fodder_crops,
#   Vegetables). Four of the five classes (`Cotton`, `Other_fiber`,
#   `Permanent_crops`, `Vegetables`) carry `assumed, unverified` rows in
#   `ipcc_residue_coefs` and `ipcc_root_coefs`; `Fodder_crops` takes IPCC
#   2006/2019 Tab.11.2 non-N-fixing-forage residue slope 0.30/0 but perennial-
#   grass `rs_default` 0.80 (vs 0.54 non-N-fixing forages and 0.22 grain
#   maize) plus an unverified `bg_ref_dm_t_ha` of 4.0.
.ipcc_crop_for_scope <- function(mapping, ipcc_crop_scope = "core") {
  if (identical(ipcc_crop_scope, "extended")) {
    dplyr::coalesce(mapping$ipcc_crop, mapping$ipcc_crop_extended)
  } else {
    mapping$ipcc_crop
  }
}

.residue_ipcc <- function(x, ipcc_crop_scope = "core") {
  mapping <- whep::whep_coef_table("ipcc_crop_mapping")
  coefs <- whep::whep_coef_table("ipcc_residue_coefs")
  m_idx <- match(x$item_prod_code, mapping$item_prod_code)
  ipcc_crop <- .ipcc_crop_for_scope(mapping, ipcc_crop_scope)[m_idx]
  c_idx <- match(ipcc_crop, coefs$ipcc_crop)
  slope <- coefs$slope_ag[c_idx]
  intercept <- coefs$intercept_ag_dm_t_ha[c_idx]
  res_ha <- data.table::fifelse(
    !is.na(slope),
    slope * x$yield_dm_t_ha + intercept,
    NA_real_
  )
  x$ipcc_crop <- ipcc_crop
  x$crop_group <- mapping$crop_group[m_idx]
  x$slope_ag <- slope
  x$intercept_ag_dm_t_ha <- intercept
  x$residue_ipcc_t_ha <- res_ha
  x$residue_ipcc_t <- pmax(res_ha, 0) * x$area_ha
  x
}

.residue_ratio <- function(x) {
  dplyr::mutate(
    x,
    residue_ratio_t = production_t * residue_kg_product_fm_kg * residue_dm_kgfm
  )
}

# Items absent from `ipcc_crop_mapping` have no crop group, so the irrigation
# sensitivity and the modern-variety correction both miss and fall back to 1;
# this records which rows that applies to. The crops afsetools' mapping names
# (cotton, fibres, tree crops, forages, some vegetables) carry the group it
# gives them, all "Other" (whep#1437). What remains unmapped (spices, flowers,
# green peas and beans, mustard and poppy seed) has no upstream row.
.stamp_residue_group <- function(x) {
  dplyr::mutate(
    x,
    method_residue_group = dplyr::if_else(
      is.na(crop_group),
      "unmapped_uncorrected",
      "ipcc_group"
    )
  )
}

# Provenance of the irrigation coefficients (checked 2026-10-14; see
# whep#1536). `irrigation_adj` cites "Sadras 2007; Zhang et al. 2019" for the
# irrigated residue ratio factor of 0.9 and root:shoot factor of 0.85; the
# afsetools original also cites Benjamin et al. 2014. Neither citation holds
# (below), so the 0.9 residue factor stays ASSUMED, UNVERIFIED. The 0.85
# root:shoot factor is grounded instead in three meta-analyses and reviews
# cited at `.root_irrigation_factor()`.
# - Sadras, V. O. (2007). Evolutionary aspects of the trade-off between seed
#   size and number in crops. Field Crops Research 100, 125-138,
#   doi 10.1016/j.fcr.2006.07.004. Full text read: its subject is seed size
#   against seed number, and it gives no irrigated residue or harvest index
#   factor.
# - "Benjamin et al. 2014" as cited in afsetools (Agronomy Journal
#   106:2033-2040) does not exist; it merges two real papers:
#   Benjamin, J. G. and Nielsen, D. C. (2006). Water deficit effects on root
#   distribution of soybean, field pea and chickpea. Field Crops Research
#   97, 248-253, doi 10.1016/j.fcr.2005.10.005. Irrigation kept more chickpea
#   and field pea roots in the top 0.23 m (about 80% against 66% rainfed),
#   soybean unchanged; it measures no shoot mass, so no root:shoot ratio.
#   Benjamin, J. G., Nielsen, D. C., Vigil, M. F., Mikha, M. M. and
#   Calderon, F. (2014). Water deficit stress effects on corn root:shoot
#   ratio. Open Journal of Soil Science 4, 151-160, doi 10.4236/ojss.2014.44018.
#   Maize root:shoot rises with stress; unstressed over stressed ranges
#   about 0.45 to 0.79, not 0.85.
# - "Zhang et al. 2019" matches no paper. The closest, Zhang, H., Han, K.,
#   Gu, S. and Wang, D. (2019), Agricultural Water Management 214, 1-8,
#   doi 10.1016/j.agwat.2018.12.028, finds a LOWER harvest index under
#   supplemental irrigation of wheat, the opposite of the 0.9 factor.
# - The rs_irrigated and rs_rainfed columns of ipcc_root_coefs are not in
#   IPCC 2019 Table 11.1a, which has one root:shoot column; nothing reads them.
# The Mixed row is labelled an intermediate assumption. The per-group
# sensitivities in `irr_residue_crop_adj` cite "Ludemann 2025", the Dryad
# dataset of Ludemann et al. (2025), doi 10.5061/dryad.djh9w0w4m. Its maize
# residue ratios show no irrigation effect (median 1.28 irrigated, 1.30
# rainfed), so the cited 1.50 against 1.74 is not reproduced from it.
.residue_irrigation_factor <- function(x) {
  if (!rlang::has_name(x, "water_regime")) {
    x$residue_ratio_factor <- rep(1, nrow(x))
    return(x)
  }
  irr <- whep::whep_coef_table("irrigation_adj")
  .check_water_regime_labels(x, irr)
  sens <- whep::whep_coef_table("irr_residue_crop_adj")
  f_irr <- irr$residue_ratio_factor[match(x$water_regime, irr$water_regime)]
  f_irr[is.na(f_irr)] <- 1
  s_val <- sens$irr_residue_sensitivity[match(x$crop_group, sens$crop_group)]
  s_val[is.na(s_val)] <- 0
  x$irr_residue_sensitivity <- s_val
  x$residue_ratio_factor <- 1 + s_val * (f_irr - 1)
  x
}

# Every `water_regime` must be a label of the irrigation table. One it does
# not carry -- a lower-case "irrigated", as WHEP's regime columns elsewhere
# spell it, or a missing value -- joins nothing, and the
# `replace_na(..., 1)` after the join then reads the row as rainfed: an
# irrigated maize row lost its 0.9 residue and 0.85 root:shoot factors with no
# message (whep#1034). The regime is a vocabulary contract, not an absent
# quantity: no factor is a defensible estimate for a label the table does not
# define, so the row is refused, as `.rr_model_regime()` refuses one. The
# `replace_na()` fills below now reach only a row with no `crop_group`.
.check_water_regime_labels <- function(x, irr) {
  bad <- !x$water_regime %in% irr$water_regime
  if (!any(bad)) {
    return(invisible(x))
  }
  found <- unique(x$water_regime[bad])
  cli::cli_abort(
    c(
      "{cli::qty(sum(bad))}{sum(bad)} row{?s} carr{?ies/y} a
       {.field water_regime} the irrigation table does not define:
       {.val {found}}.",
      i = "Use one of {.val {irr$water_regime}}, or drop the column to apply
           no irrigation adjustment."
    ),
    class = "whep_regime_label"
  )
}

.residue_variety_factor <- function(x) {
  if (!all(c("year", "region_hanpp") %in% names(x))) {
    x$hi_correction_factor <- rep(1, nrow(x))
    return(x)
  }
  adoption <- whep::whep_coef_table("modern_variety_adoption")
  .check_variety_regions(adoption, x)
  adoption <- .annual_variety_adoption(adoption, x$year)
  ranges <- whep::whep_coef_table("hi_crop_ranges")
  valid <- !is.na(x$region_hanpp) & !is.na(x$crop_group) & !is.na(x$year)
  mod_share <- rep(1, nrow(x))
  if (any(valid) && nrow(adoption) > 0L) {
    a_key <- paste(
      adoption$region_hanpp,
      adoption$crop_group,
      adoption$year,
      sep = "\r"
    )
    x_key <- paste(
      x$region_hanpp[valid],
      x$crop_group[valid],
      x$year[valid],
      sep = "\r"
    )
    matched <- adoption$modern_share[match(x_key, a_key)]
    matched[is.na(matched)] <- 1
    mod_share[valid] <- matched
  }
  gap <- ranges$hi_gap_factor[match(x$crop_group, ranges$crop_group)]
  gap[is.na(gap)] <- 1
  x$modern_share <- mod_share
  x$hi_gap_factor <- gap
  x$hi_correction_factor <- 1 + (1 - mod_share) * (gap - 1)
  x
}

.annual_variety_adoption <- function(adoption, years) {
  target <- sort(unique(years[!is.na(years)]))
  if (length(target) == 0L) {
    return(tibble::tibble(
      region_hanpp = character(),
      crop_group = character(),
      year = integer(),
      modern_share = numeric()
    ))
  }
  dt <- data.table::data.table(
    region_hanpp = adoption$region_hanpp,
    crop_group = adoption$crop_group,
    year = adoption$year,
    modern_share = adoption$modern_share
  )
  out <- dt[,
    .(
      year = target,
      modern_share = stats::approx(year, modern_share, target, rule = 2)$y
    ),
    by = c("region_hanpp", "crop_group")
  ]
  data.table::setDF(out)
  tibble::as_tibble(out)
}

# A region label the adoption table does not carry joins no row, and the fill
# above reads it as full adoption: the correction is silently off for that
# whole region. The HANPP labels come from `polity_regions`, so a label outside
# the table's eight is a moved vocabulary, not an absent quantity.
.check_variety_regions <- function(adoption, x) {
  regions <- unique(x$region_hanpp[!is.na(x$region_hanpp)])
  if (length(regions) == 0L) {
    return(adoption)
  }
  check_labels_supplied(
    adoption,
    "region_hanpp",
    regions,
    details = c(
      i = "{.field region_hanpp} must use the {.code polity_regions} labels."
    )
  )
}

.residue_combine <- function(x, method, w_ipcc) {
  dplyr::mutate(
    x,
    residue_ratio_adj_t = residue_ratio_t *
      residue_ratio_factor *
      hi_correction_factor,
    residue_ipcc_adj_t = residue_ipcc_t *
      residue_ratio_factor *
      hi_correction_factor,
    residue_dm_t = .residue_pick(
      method,
      w_ipcc,
      residue_ipcc_adj_t,
      residue_ratio_adj_t
    ),
    residue_dm_t = pmax(tidyr::replace_na(residue_dm_t, 0), 0)
  )
}

.residue_pick <- function(method, w_ipcc, ipcc, ratio) {
  switch(
    method,
    ipcc = ipcc,
    ratio = ratio,
    ensemble = dplyr::if_else(
      !is.na(ipcc),
      w_ipcc * ipcc + (1 - w_ipcc) * ratio,
      ratio
    )
  )
}

# Opt-in CBS field-measurement anchors for oil palm fruit (254) and sugar cane
# (156), reusing the exact live-CBS helpers in R/residue_base.R and reading
# get_primary_residues()'s default method per crop so the two chains cannot
# drift apart (whep#1653).
.residue_apply_cbs_anchors <- function(x, residue_anchor) {
  if (identical(residue_anchor, "ensemble") || nrow(x) == 0L) {
    return(x)
  }
  is_palm <- x$item_prod_code == "254"
  if (any(is_palm)) {
    palm_method <- .sci_palm_residue_method(.cbs_palm_residue_method())
    palm <- x[is_palm, , drop = FALSE]
    if (
      identical(palm_method, "per_hectare") &&
        any(palm$production_t > 0 & (is.na(palm$area_ha) | palm$area_ha <= 0))
    ) {
      cli::cli_abort(
        c(
          "Oil palm rows with production need positive {.field area_ha} for
           {.code oil_palm_residue = \"per_hectare\"}.",
          i = "Supply positive {.field area_ha} or use
               {.code oil_palm_residue = \"per_product\"}."
        ),
        class = c("whep_oil_palm_no_product", "whep_residue_anchor_no_product")
      )
    }
    anchored <- .live_oil_palm_residues(palm, method = palm_method)
    x$residue_dm_t[is_palm] <- pmax(
      tidyr::replace_na(anchored$residue_dm_t, 0),
      0
    )
    x$method_residue[is_palm] <- anchored$method_residue
  }
  is_cane <- x$item_prod_code == "156"
  if (any(is_cane)) {
    cane_method <- .sci_cane_residue_method(.cbs_cane_residue_method())
    anchored <- .live_sugar_cane_residues(
      x[is_cane, , drop = FALSE],
      method = cane_method
    )
    x$residue_dm_t[is_cane] <- pmax(
      tidyr::replace_na(anchored$residue_dm_t, 0),
      0
    )
    x$method_residue[is_cane] <- anchored$method_residue
  }
  x
}

.cbs_palm_residue_method <- function() {
  eval(formals(get_primary_residues)$oil_palm_residue)[[1]]
}

.cbs_cane_residue_method <- function() {
  eval(formals(get_primary_residues)$sugar_cane_residue)[[1]]
}

.sci_palm_residue_method <- function(method) {
  available <- c("per_product", "per_hectare")
  if (!method %in% available) {
    cli::cli_abort(
      c(
        "The commodity balance prices oil palm residue with {.val {method}},
         which the soil chain cannot evaluate.",
        i = "The soil chain evaluates {.or {.val {available}}}."
      ),
      class = "whep_soil_residue_method"
    )
  }
  method
}

.sci_cane_residue_method <- function(method) {
  available <- "per_product"
  if (!method %in% available) {
    cli::cli_abort(
      c(
        "The commodity balance prices sugar cane residue with {.val {method}},
         which the soil chain cannot evaluate.",
        i = "The soil chain evaluates {.val {available}}."
      ),
      class = "whep_soil_residue_method"
    )
  }
  method
}

.residue_cleanup <- function(x) {
  dplyr::select(
    x,
    -dplyr::any_of(c(
      "product_dm_kgfm",
      "residue_dm_kgfm",
      "residue_kg_product_fm_kg",
      "ipcc_crop",
      "crop_group",
      "slope_ag",
      "intercept_ag_dm_t_ha",
      "residue_ipcc_t_ha",
      "residue_ipcc_t",
      "residue_ipcc_adj_t",
      "residue_ratio_t",
      "residue_ratio_adj_t",
      "residue_ratio_factor",
      "irr_residue_sensitivity",
      "hi_correction_factor",
      "modern_share",
      "hi_gap_factor"
    ))
  )
}

.root_weight <- function(weights) {
  w <- weights[["w_ref"]]
  if (is.null(w)) {
    w <- 0.5
  }
  if (w < 0 || w > 1) {
    cli::cli_abort("{.arg w_ref} must be between 0 and 1, not {w}.")
  }
  w
}

.root_coefs_join <- function(x, ipcc_crop_scope = "core") {
  bio <- whep::whep_coef_table("bio_coefs")
  mapping <- whep::whep_coef_table("ipcc_crop_mapping")
  root <- whep::whep_coef_table("ipcc_root_coefs")
  code <- as.character(x$item_prod_code)
  b_idx <- match(code, bio$item_prod_code)
  m_idx <- match(code, mapping$item_prod_code)
  ipcc_crop <- .ipcc_crop_for_scope(mapping, ipcc_crop_scope)[m_idx]
  r_idx <- match(ipcc_crop, root$ipcc_crop)
  x$item_prod_code <- code
  x$root_shoot_ratio <- bio$root_shoot_ratio[b_idx]
  x$bg_biomass_dm_kg_ha <- bio$bg_biomass_dm_kg_ha[b_idx]
  x$ipcc_crop <- ipcc_crop
  x$crop_group <- mapping$crop_group[m_idx]
  x$rs_default <- root$rs_default[r_idx]
  x$bg_ref_dm_t_ha <- root$bg_ref_dm_t_ha[r_idx]
  x
}

# Provenance of the unmapped-crop fill for root:shoot N response (whep#1663).
# Items absent from `ipcc_crop_mapping` (or whose `crop_group` is absent from
# `crop_rs_n_response`) have no group-specific `rs_n_sensitivity`.
# - `"wheat_reference"` (default; assumed, unverified, kept unchanged pending
#   maintainer decision on whep#1663): fills missing `rs_n_sensitivity` with
#   1 (the Wheat reference maximum in `crop_rs_n_response`, Poorter & Nagel
#   2000).
# - `"uncorrected"`: fills missing `rs_n_sensitivity` with 0 (no N root:shoot
#   response, matching `.residue_irrigation_factor()` and
#   `.stamp_residue_group()` on the residue side).
.root_n_factor <- function(x, unmapped_root_n = "wheat_reference") {
  if (!rlang::has_name(x, "n_input_kg_ha")) {
    x$n_rs_factor <- rep(1, nrow(x))
    x$method_root_n_group <- rep("not_applied", nrow(x))
    return(x)
  }
  adj <- whep::whep_coef_table("n_input_rs_adj")
  resp <- whep::whep_coef_table("crop_rs_n_response")
  n_rs_idx <- findInterval(x$n_input_kg_ha, vec = adj$n_input_min)
  # Clamp into the valid N-input class range; out-of-range inputs (incl.
  # any negative) fall back to the nearest class rather than erroring.
  n_rs_idx <- pmax(1L, pmin(n_rs_idx, nrow(adj)))
  n_rs_factor_raw <- adj$rs_adjustment[n_rs_idx]
  s_val <- resp$rs_n_sensitivity[match(x$crop_group, resp$crop_group)]
  unmapped <- is.na(s_val)
  fill_val <- if (identical(unmapped_root_n, "uncorrected")) 0 else 1
  s_val[unmapped] <- fill_val
  x$n_rs_idx <- n_rs_idx
  x$n_rs_factor_raw <- n_rs_factor_raw
  x$rs_n_sensitivity <- s_val
  x$n_rs_factor <- 1 + (n_rs_factor_raw - 1) * s_val
  x$method_root_n_group <- dplyr::if_else(
    unmapped,
    paste0("unmapped_", unmapped_root_n),
    "ipcc_group"
  )
  x
}

# Every irrigated crop takes the root:shoot factor except paddy rice
# ("except_paddy", maintainer decision on whep#1536). Paddy is flooded
# whether or not it is irrigated, so the irrigated-against-rainfed contrast
# the factor stands for does not apply to it. The factor is not gated by the
# residue sensitivity groups: water stress raises root:shoot more in
# tap-rooted plants, the group legumes belong to, not less (Kou et al. 2022).
# - Eziz, A., Yan, Z., Tian, D., Han, W., Tang, Z. and Fang, J. (2017).
#   Drought effect on plant biomass allocation: a meta-analysis. Ecology and
#   Evolution 7, 11002-11010, doi 10.1002/ece3.3630. 164 studies; drought
#   raises the root mass fraction by 9.07% (11.58% in herbs), with no
#   contrast between cultivated and wild plants.
# - Kou, X., Han, W. and Kang, J. (2022). Responses of root system
#   architecture to water stress at multiple levels: a meta-analysis of
#   trials under controlled conditions. Frontiers in Plant Science 13,
#   1085409, doi 10.3389/fpls.2022.1085409. Not crops only: its pot and
#   tube trials span crops, grasses, a weed, poplar and apple. Across about
#   70 papers, water stress raises root:shoot by 21.6% in fibrous (Fig. 5A)
#   and 42.6% in tap root systems (Fig. 5B).
# - Seidel, S. J. et al. (2024). The overlooked effects of environmental
#   impacts on root:shoot ratio in experiments and soil-crop models. Science
#   of the Total Environment, doi 10.1016/j.scitotenv.2024.176738. Drought
#   raises root:shoot by 13.5% (Zhou et al. 2018); in section 2.1.2, field
#   rainfed against irrigated winter wheat by 27% in an old and 4% in a
#   modern cultivar (Fang et al. 2017).
# Read as rainfed over irrigated, these imply an irrigated factor of 0.70
# (tap roots) to 0.88 (the Zhou et al. 2018 mean), or 0.96 for the modern
# wheat cultivar in the field; 0.85 sits inside that range. Paddy is crop
# group "Rice" (item 27, the only rice item in `ipcc_crop_mapping`).
.root_irrigation_factor <- function(x, irrigation = "except_paddy") {
  if (!rlang::has_name(x, "water_regime")) {
    x$rs_ratio_factor <- rep(1, nrow(x))
    return(x)
  }
  irr <- whep::whep_coef_table("irrigation_adj")
  .check_water_regime_labels(x, irr)
  f_irr <- irr$rs_ratio_factor[match(x$water_regime, irr$water_regime)]
  f_irr[is.na(f_irr)] <- 1
  x$rs_ratio_factor <- .root_irrigation_scope(f_irr, x$crop_group, irrigation)
  x$method_root_irrigation <- rep(irrigation, nrow(x))
  x
}

.root_irrigation_scope <- function(factor, crop_group, irrigation) {
  switch(
    irrigation,
    all_crops = factor,
    none = rep(1, length(factor)),
    except_paddy = dplyr::if_else(crop_group %in% "Rice", 1, factor)
  )
}

.root_estimates <- function(x) {
  dplyr::mutate(
    x,
    rs_base = dplyr::if_else(!is.na(rs_default), rs_default, root_shoot_ratio),
    rs_effective = rs_base * n_rs_factor * rs_ratio_factor,
    aerial_dm_t = product_dm_t + residue_dm_t,
    root_rs_t = aerial_dm_t * rs_effective,
    bg_ref_used = dplyr::case_when(
      !is.na(bg_ref_dm_t_ha) ~ bg_ref_dm_t_ha,
      !is.na(bg_biomass_dm_kg_ha) ~ bg_biomass_dm_kg_ha / 1000,
      TRUE ~ NA_real_
    ),
    root_ref_t = dplyr::if_else(
      !is.na(bg_ref_used),
      bg_ref_used * area_ha,
      NA_real_
    )
  )
}

.root_combine <- function(x, method, w_ref) {
  dplyr::mutate(
    x,
    root_dm_t = .root_pick(method, w_ref, root_rs_t, root_ref_t),
    root_dm_t = .root_cap(root_dm_t, aerial_dm_t, rs_base),
    root_dm_t = pmax(tidyr::replace_na(root_dm_t, 0), 0)
  )
}

.root_pick <- function(method, w_ref, rs, ref) {
  switch(
    method,
    root_shoot = rs,
    reference = ref,
    ensemble = dplyr::case_when(
      !is.na(rs) & !is.na(ref) ~ (1 - w_ref) * rs + w_ref * ref,
      !is.na(rs) ~ rs,
      !is.na(ref) ~ ref,
      TRUE ~ 0
    )
  )
}

.root_cap <- function(root, aerial, rs_base) {
  dplyr::case_when(
    is.na(rs_base) | aerial <= 0 ~ root,
    root / aerial > rs_base * 3 ~ aerial * rs_base * 3,
    TRUE ~ root
  )
}

.root_cleanup <- function(x) {
  dplyr::select(
    x,
    -dplyr::any_of(c(
      "ipcc_crop",
      "crop_group",
      "rs_default",
      "bg_ref_dm_t_ha",
      "root_shoot_ratio",
      "bg_biomass_dm_kg_ha",
      "n_rs_idx",
      "n_rs_factor_raw",
      "n_rs_factor",
      "rs_n_sensitivity",
      "rs_ratio_factor",
      "rs_base",
      "rs_effective",
      "aerial_dm_t",
      "root_rs_t",
      "bg_ref_used",
      "root_ref_t"
    ))
  )
}

.npp_cn_coef_cols <- function() {
  c(
    "product_n_kgdm",
    "residue_n_kgdm",
    "root_n_kgdm",
    "product_c_kgdm",
    "residue_c_kgdm",
    "root_c_kgdm",
    "rhizodeposit_n_kgn_krootn",
    "residue_dm_kgfm"
  )
}

.npp_cn_join_coefs <- function(x) {
  coefs <- whep::whep_coef_table("bio_coefs") |>
    dplyr::select(dplyr::all_of(c("item_prod_code", .npp_cn_coef_cols())))
  x |>
    dplyr::mutate(item_prod_code = as.character(item_prod_code)) |>
    dplyr::select(-dplyr::any_of(.npp_cn_coef_cols())) |>
    dplyr::left_join(coefs, by = "item_prod_code")
}

# Weed biomass is a genuinely optional input: only
# `calculate_crop_npp_components()` produces it, and the soil-carbon chain's own
# default reader does not call that function, so on the default build every weed
# row here is filled with zero. That fill is documented, but until whep#1034 it
# was not RECOVERABLE: `weed_npp_c_t` arrived downstream as a column of zeros
# that `build_soil_carbon_inputs()` accepts as one of its three carbon streams,
# and `total_npp_c_t == crop_npp_c_t + weed_npp_c_t` holds exactly either way,
# because zero satisfies a sum. So the row says which it is, per row, before the
# fill erases the distinction.
.npp_cn_weeds <- function(x) {
  weed <- whep::whep_coef_table("weed_coefs")
  if (!rlang::has_name(x, "weed_ag_dm_t")) {
    x <- dplyr::mutate(x, weed_ag_dm_t = NA_real_)
  }
  dplyr::mutate(
    x,
    method_weed_npp = dplyr::if_else(
      is.na(weed_ag_dm_t),
      "absent_zero",
      "supplied"
    ),
    weed_ag_dm_t = tidyr::replace_na(weed_ag_dm_t, 0),
    weed_bg_dm_t = weed_ag_dm_t * weed$root_shoot_ratio_weed,
    weed_npp_dm_t = weed_ag_dm_t + weed_bg_dm_t,
    weed_ag_n_t = weed_ag_dm_t * weed$residue_n_kgdm_weed,
    weed_bg_n_t = weed_bg_dm_t *
      weed$root_n_kgdm_weed *
      (1 + weed$rhizodeposit_n_weed),
    weed_npp_n_t = weed_ag_n_t + weed_bg_n_t,
    weed_ag_c_t = weed_ag_dm_t * weed$residue_c_kgdm_weed,
    weed_bg_c_t = weed_bg_dm_t * weed$root_c_kgdm_weed,
    weed_npp_c_t = weed_ag_c_t + weed_bg_c_t
  )
}

.npp_cn_crop <- function(x) {
  has_crop_npp <- rlang::has_name(x, "crop_npp_dm_t")
  dplyr::mutate(
    x,
    crop_npp_dm_t = if (has_crop_npp) {
      crop_npp_dm_t
    } else {
      product_dm_t + residue_dm_t + root_dm_t
    },
    total_npp_dm_t = crop_npp_dm_t + weed_npp_dm_t,
    product_n_t = product_dm_t * product_n_kgdm,
    residue_n_t = residue_dm_t * residue_n_kgdm,
    root_n_t = root_dm_t * root_n_kgdm * (1 + rhizodeposit_n_kgn_krootn),
    crop_npp_n_t = product_n_t + residue_n_t + root_n_t,
    total_npp_n_t = crop_npp_n_t + weed_npp_n_t,
    product_c_t = product_dm_t * product_c_kgdm,
    residue_c_t = residue_dm_t * residue_c_kgdm,
    root_c_t = root_dm_t * root_c_kgdm,
    crop_npp_c_t = product_c_t + residue_c_t + root_c_t,
    total_npp_c_t = crop_npp_c_t + weed_npp_c_t,
    residue_fm_t = dplyr::if_else(
      residue_dm_kgfm > 0,
      residue_dm_t / residue_dm_kgfm,
      0
    )
  )
}

.npp_cn_soil_residue <- function(x) {
  if (!rlang::has_name(x, "residue_soil_dm_t")) {
    return(x)
  }
  dplyr::mutate(
    x,
    residue_soil_n_t = residue_soil_dm_t * residue_n_kgdm,
    residue_soil_c_t = residue_soil_dm_t * residue_c_kgdm
  )
}

.npp_cn_cleanup <- function(x) {
  dplyr::select(x, -dplyr::any_of(.npp_cn_coef_cols()))
}

.components_potential <- function(x, potential) {
  if (rlang::has_name(x, "npp_potential_dm_t_ha")) {
    return(x)
  }
  calculate_potential_npp(
    x,
    method = potential$method %||% "lpjml",
    lpjml = potential$lpjml %||% list()
  )
}

.components_weeds <- function(x, .by) {
  cli::cli_warn(
    c(
      "Weed scaling uses the Spain-specific {.field weed_npp_scaling} table.",
      i = "It is flagged {.field to_be_revised}: not validated for global scope."
    ),
    .frequency = "once",
    .frequency_id = "weed_npp_scaling_provisional"
  )
  scaling <- whep::whep_coef_table("weed_npp_scaling") |>
    dplyr::select(item_prod_code, year, weed_scaling)
  x |>
    dplyr::mutate(item_prod_code = as.character(item_prod_code)) |>
    dplyr::left_join(scaling, by = c("item_prod_code", "year")) |>
    .components_fill_scaling(.by) |>
    dplyr::mutate(
      weed_ag_dm_t = area_ha * weed_scaling * npp_potential_dm_t_ha,
      weed_scaling_to_be_revised = TRUE
    )
}

.components_fill_scaling <- function(x, .by) {
  if (is.null(.by)) {
    return(dplyr::mutate(
      x,
      weed_scaling = tidyr::replace_na(weed_scaling, .mean_or_na(weed_scaling))
    ))
  }
  dplyr::mutate(
    x,
    weed_scaling = tidyr::replace_na(weed_scaling, .mean_or_na(weed_scaling)),
    .by = dplyr::all_of(.by)
  )
}

# Group mean of the available values; NA (not NaN) when a whole group is empty,
# so an unmatched weed-scaling group surfaces as missing rather than a silent NaN.
.mean_or_na <- function(v) {
  m <- mean(v, na.rm = TRUE)
  if (is.nan(m)) NA_real_ else m
}
