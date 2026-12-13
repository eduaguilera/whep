#' Build per-crop physical cropland extension.
#'
#' @description
#' Convert gridded crop *harvested* area into per-crop *physical* land area and
#' aggregate it to commodity-balance items, producing a land extension keyed by
#' `(year, polity_code, item_cbs_code)` for the footprint model.
#'
#' The gridded land-use pipeline ([build_gridded_landuse()]) distributes FAOSTAT
#' harvested area across grid cells; per-crop totals therefore conserve to
#' harvested area, which over-counts multi-cropped land and under-counts fallow.
#' This function turns that harvested area into physical occupied land:
#'
#' - `"cropland_apportion"` (default): within each cell, the cell's physical
#'   cropland (`cropland_ha`, from LUH2) is split across crops in proportion to
#'   their share of the cell's harvested area. Per-crop physical area then
#'   conserves to physical cropland rather than to harvested area, capturing both
#'   double-cropping (scaled down) and fallow (resting land charged to the crops
#'   the rotation supports) at the resolution of the grid.
#' - `"intensity_divide"`: each crop's harvested area is divided by the cell
#'   multi-cropping intensity (`mc_rainfed`, `mc_irrigated`). Requires
#'   `multicropping`.
#'
#' Unlike a single country-level cropping-intensity factor applied uniformly to
#' every crop, both methods distribute physical cropland by the actual spatial
#' pattern of each crop.
#'
#' Coverage note: with `"cropland_apportion"` the per-country crop total is
#' bounded by the LUH2 `cropland` layer, which can under-represent perennial or
#' plantation crops (e.g. oil palm, rubber) classified outside cropland; such
#' crops may receive less land than a harvested-area baseline implies.
#'
#' @param gridded_crops Tibble of gridded crop harvested area, the crop-level
#'   output of [build_gridded_landuse()] (built without CFT aggregation). Must
#'   have columns `lon`, `lat`, `year`, `polity_code` (or Boundary-1
#'   `area_code`), `item_prod_code`, `rainfed_ha`, `irrigated_ha`.
#' @param gridded_cropland Tibble of physical cropland per cell. Must have
#'   columns `lon`, `lat`, `year`, `cropland_ha`.
#' @param items_prod_full Crosswalk from production items to commodity-balance
#'   items. Defaults to [items_prod_full]. Must have columns `item_prod_code`
#'   and `item_cbs_code`.
#' @param method Physical-area conversion method. One of `"cropland_apportion"`
#'   (default) or `"intensity_divide"`.
#' @param multicropping Tibble of per-cell multi-cropping intensity, required for
#'   `method = "intensity_divide"`. Must have columns `lon`, `lat`,
#'   `mc_rainfed`, `mc_irrigated` (and optionally `year`).
#'
#' @return A tibble with columns `year`, `polity_code`, `item_cbs_code`,
#'   `impact_u` (physical land area in hectares), and `method_land` (the chosen
#'   method), plus reporting polity metadata columns.
#'
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' gridded_crops <- tibble::tribble(
#'   ~lon, ~lat, ~year, ~area_code, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
#'   0.25, 50.25, 2000L, 1L, 15L, 600, 0,
#'   0.25, 50.25, 2000L, 1L, 27L, 200, 0,
#'   0.75, 50.25, 2000L, 1L, 15L, 400, 0
#' )
#' gridded_cropland <- tibble::tribble(
#'   ~lon, ~lat, ~year, ~cropland_ha,
#'   0.25, 50.25, 2000L, 1000,
#'   0.75, 50.25, 2000L, 500
#' )
#' items <- tibble::tribble(
#'   ~item_prod_code, ~item_cbs_code,
#'   15L, 2511L,
#'   27L, 2805L
#' )
#' build_crop_land_extension(gridded_crops, gridded_cropland, items_prod_full = items)
build_crop_land_extension <- function(
  gridded_crops,
  gridded_cropland,
  items_prod_full = whep::items_prod_full,
  method = c("cropland_apportion", "intensity_divide"),
  multicropping = NULL
) {
  method <- match.arg(method)
  .validate_crop_land_inputs(
    gridded_crops,
    gridded_cropland,
    items_prod_full,
    method,
    multicropping
  )
  gridded_crops <- .ensure_polity_key(gridded_crops)

  physical <- switch(
    method,
    cropland_apportion = .crop_physical_apportion(
      gridded_crops,
      gridded_cropland
    ),
    intensity_divide = .crop_physical_intensity(
      gridded_crops,
      multicropping
    )
  )

  .aggregate_crop_land_to_cbs(physical, items_prod_full) |>
    dplyr::mutate(method_land = method) |>
    .attach_polity_label_meta()
}

.ext_key_col <- function(df) {
  if (is.data.frame(df) && rlang::has_name(df, "area_code")) {
    return("area_code")
  }
  "polity_code"
}

#' Get the per-crop physical cropland extension from spatialization inputs.
#'
#' @description
#' Convenience wrapper that loads the gridded land-use inputs, spatializes crop
#' harvested area with [build_gridded_landuse()] (crop-level, no CFT
#' aggregation), and converts it to a per-crop physical land extension with
#' [build_crop_land_extension()]. The result is keyed by
#' `(year, polity_code, item_cbs_code)` and ready to use as `extensions` in
#' [compute_footprint()].
#'
#' @param input_dir Directory holding the spatialization inputs
#'   (`country_areas.parquet`, `crop_patterns.parquet`,
#'   `gridded_cropland.parquet`, `country_grid.parquet`, and optionally
#'   `multicropping.parquet`). Typically `<l_files_dir>/whep/inputs`. If `NULL`
#'   or unset, the pinned WHEP spatialization inputs are used.
#' @param years Numeric vector of years to compute, or `NULL` for all available.
#' @param method Physical-area conversion method passed to
#'   [build_crop_land_extension()].
#' @param use_type_constraint If `TRUE`, restrict each crop to cells of its LUH2
#'   type (requires `type_cropland.parquet`). Defaults to `FALSE`.
#' @param fill_missing_patterns If `TRUE` (default), crops that have harvested
#'   area but no `crop_patterns` rows (e.g. Barley, absent from the Monfreda
#'   layer) are placed with a uniform fallback pattern over each producing
#'   country's cropland, so their land is not silently dropped.
#' @param example If `TRUE`, return a small example output without reading
#'   remote/large data. Defaults to `FALSE`.
#'
#' @return A tibble with columns `year`, `polity_code`, `item_cbs_code`,
#'   `impact_u` (physical land in hectares), and `method_land`, plus reporting
#'   polity metadata columns.
#'
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' get_crop_land_extension(example = TRUE)
get_crop_land_extension <- function(
  input_dir = NULL,
  years = NULL,
  method = c("cropland_apportion", "intensity_divide"),
  use_type_constraint = FALSE,
  fill_missing_patterns = TRUE,
  example = FALSE
) {
  method <- match.arg(method)
  if (isTRUE(example)) {
    return(.example_crop_land_extension())
  }
  if (!.has_path(input_dir)) {
    input_dir <- NULL
  }
  if (!is.null(input_dir) && !dir.exists(input_dir)) {
    cli::cli_abort(c(
      "{.arg input_dir} must be an existing directory with the
      spatialization inputs.",
      "x" = "{.path {input_dir}} does not exist."
    ))
  }

  inputs <- .load_landuse_inputs(
    input_dir,
    list(use_type_constraint = use_type_constraint)
  )
  if (isTRUE(fill_missing_patterns)) {
    inputs$crop_patterns <- .augment_missing_crop_patterns(
      inputs$crop_patterns,
      inputs$country_areas
    )
  }
  lu_config <- list(
    years = years,
    multicropping = inputs$multicropping,
    type_cropland = if (use_type_constraint) inputs$type_cropland,
    type_mapping = if (use_type_constraint) inputs$type_mapping,
    n_workers = 1L
  )
  gridded_crops <- build_gridded_landuse(
    inputs$country_areas,
    inputs$crop_patterns,
    inputs$gridded_cropland,
    inputs$country_grid,
    config = lu_config
  )
  build_crop_land_extension(
    gridded_crops,
    inputs$gridded_cropland,
    method = method,
    multicropping = inputs$multicropping
  )
}

#' Build a per-crop physical land extension from CROPGRIDS.
#'
#' @description
#' Convert FAOSTAT harvested area into per-crop *physical* cropland using
#' CROPGRIDS, then return a land extension keyed by
#' `(year, area_code, item_cbs_code)` for the FABIO footprint model.
#'
#' CROPGRIDS (Tang et al. 2024) reports, per crop and country, both **harvested**
#' area and **crop (physical) area** for 2020. Their ratio is a genuinely
#' per-crop multi-cropping correction — e.g. rice ~0.81 (heavily double-cropped),
#' most other crops ~0.95-1.0 (single-cropped) — which a single country-level
#' cropping-intensity factor, or a cell-level apportionment by harvested share,
#' cannot reproduce. This function applies that per-(area, item) physical /
#' harvested ratio to WHEP harvested area in each year:
#' \eqn{physical = harvested \times (physical_{cg} / harvested_{cg})}.
#'
#' Note: CROPGRIDS physical area is the land where each crop actually grows; it
#' excludes fallow land (unlike fallow-inclusive cropland-apportionment), so
#' totals are typically a few percent below harvested area.
#'
#' Coverage: crops absent from CROPGRIDS (notably the FAOSTAT fodder items and a
#' few minor crops) have no physical/harvested ratio and fall back to a ratio of
#' 1 (physical = harvested, no multi-cropping correction). The share of
#' harvested area hitting this fallback is reported via a warning.
#'
#' @param harvested Tibble of harvested area with columns `year`, `area_code`,
#'   `item_cbs_code`, `harvested_ha`. If `NULL`, built from
#'   [get_primary_production()] (`unit == "ha"`).
#' @param cropgrids Tibble of national crop areas with columns `area_code`,
#'   `item_cbs_code`, `physical_ha`, `harvested_ha`, where `area_code` is a
#'   `polity_area_code` (the basis `harvested` is keyed on). If `NULL`, the
#'   remote pin selected by `source` is read via [whep_read_file()] and re-keyed
#'   from its source-native raw FAOSTAT area codes to `polity_area_code`, so
#'   areas that FABIO merges (Sudan and South Sudan into 206) get one combined
#'   CROPGRIDS ratio instead of falling through to the global per-item ratio.
#' @param source Which CROPGRIDS pin to read when `cropgrids` is `NULL`:
#'   `"cropgrids"` (`cropgrids-land`: physical crop area, excludes fallow) or
#'   `"cropgrids_fallow"` (`cropgrids-fallow-land`: physical area with rotational
#'   fallow attributed to crops by [attribute_fallow_to_crops()]). Also recorded
#'   in `method_land`.
#' @param max_ratio Cap on the per-area physical/harvested ratio (default
#'   `1.5`). CROPGRIDS occasionally pairs a normal physical area with a
#'   near-zero harvested area for minor/aggregate crops, yielding a spurious
#'   ratio in the hundreds; physical area cannot realistically exceed harvested
#'   by more than the fallow share, so the ratio is clamped here.
#' @param min_cropgrids_ha Minimum CROPGRIDS harvested area (ha, default `100`)
#'   for a per-area physical/harvested ratio to be trusted. CROPGRIDS leaves
#'   rounding stubs of a few hectares for marginal crop-country pairs whose
#'   ratio is unreliable; below this floor the crop falls through to the global
#'   per-item ratio instead.
#'
#' @return A tibble with columns `year`, `area_code`, `item_cbs_code`,
#'   `impact_u` (physical land area in hectares), and `method_land`.
#'
#' @export
#'
#' @examples
#' harvested <- tibble::tribble(
#'   ~year, ~area_code, ~item_cbs_code, ~harvested_ha,
#'   2000L, 33L, 2511L, 1000,
#'   2000L, 33L, 2807L, 500
#' )
#' cropgrids <- tibble::tribble(
#'   ~area_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
#'   33L, 2511L, 990, 1000,
#'   33L, 2807L, 400, 500
#' )
#' build_cropgrids_land_extension(harvested, cropgrids)
build_cropgrids_land_extension <- function(
  harvested = NULL,
  cropgrids = NULL,
  source = c("cropgrids", "cropgrids_fallow"),
  max_ratio = 1.5,
  min_cropgrids_ha = 100
) {
  source <- match.arg(source)
  if (is.null(harvested)) {
    harvested <- .harvested_area_by_cbs(get_primary_production())
  }
  if (is.null(cropgrids)) {
    cropgrids <- .read_cropgrids_land(source)
  }
  if (identical(.ext_key_col(harvested), "polity_code")) {
    return(.build_cropgrids_polity(
      harvested,
      cropgrids,
      source,
      max_ratio,
      min_cropgrids_ha
    ))
  }
  .check_required_cols(
    harvested,
    c("year", "area_code", "item_cbs_code", "harvested_ha"),
    "harvested"
  )
  .check_required_cols(
    cropgrids,
    c("area_code", "item_cbs_code", "physical_ha", "harvested_ha"),
    "cropgrids"
  )
  # Keep the crop land extension crop-only even when `harvested` is supplied by
  # a caller (grassland is the separate grass extension; see .grass_item_cbs()).
  harvested <- harvested |>
    dplyr::filter(!as.integer(.data$item_cbs_code) %in% .grass_item_cbs())

  # Require a minimum CROPGRIDS harvested area before trusting the per-area
  # ratio: a few-hectare rounding stub yields an unreliable physical/harvested
  # ratio (and so a spurious cropping intensity), so such crops fall through to
  # the global per-item ratio instead.
  area_ratio <- cropgrids |>
    dplyr::filter(.data$harvested_ha >= min_cropgrids_ha) |>
    dplyr::transmute(
      area_code = as.integer(.data$area_code),
      item_cbs_code = as.integer(.data$item_cbs_code),
      ratio = .data$physical_ha / .data$harvested_ha
    )
  global_ratio <- cropgrids |>
    dplyr::summarise(
      ratio_global = sum(.data$physical_ha, na.rm = TRUE) /
        sum(.data$harvested_ha, na.rm = TRUE),
      .by = item_cbs_code
    ) |>
    dplyr::mutate(item_cbs_code = as.integer(.data$item_cbs_code))

  joined <- harvested |>
    dplyr::mutate(
      area_code = as.integer(.data$area_code),
      item_cbs_code = as.integer(.data$item_cbs_code)
    ) |>
    dplyr::left_join(area_ratio, by = c("area_code", "item_cbs_code")) |>
    dplyr::left_join(global_ratio, by = "item_cbs_code")
  .warn_ratio_fallback(joined)

  joined |>
    dplyr::mutate(
      # Cap the ratio: CROPGRIDS occasionally records a normal physical area
      # against a near-zero harvested area for minor/aggregate crops, giving a
      # spurious ratio in the hundreds. Physical area cannot realistically
      # exceed harvested by more than the fallow share, so clamp to max_ratio.
      ratio = pmin(
        dplyr::coalesce(.data$ratio, .data$ratio_global, 1),
        max_ratio
      ),
      impact_u = .data$harvested_ha * .data$ratio,
      method_land = source
    ) |>
    dplyr::filter(.data$impact_u > 0) |>
    dplyr::transmute(
      year = as.integer(.data$year),
      area_code = .data$area_code,
      item_cbs_code = .data$item_cbs_code,
      impact_u = .data$impact_u,
      method_land = .data$method_land
    )
}

.build_cropgrids_polity <- function(
  harvested,
  cropgrids,
  source,
  max_ratio,
  min_cropgrids_ha
) {
  .check_required_cols(
    harvested,
    c("year", "item_cbs_code", "harvested_ha"),
    "harvested"
  )
  harvested <- .ensure_polity_key(harvested) |>
    dplyr::filter(!as.integer(.data$item_cbs_code) %in% .grass_item_cbs()) |>
    dplyr::mutate(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      item_cbs_code = as.integer(.data$item_cbs_code)
    )

  cg_is_polity <- identical(.ext_key_col(cropgrids), "polity_code")
  if (cg_is_polity) {
    cropgrids <- .ensure_polity_key(cropgrids, year_col = NULL)
  }
  cg_key <- if (cg_is_polity) "polity_code" else "area_code"
  .check_required_cols(
    cropgrids,
    c(cg_key, "item_cbs_code", "physical_ha", "harvested_ha"),
    "cropgrids"
  )

  cg_ok <- dplyr::filter(cropgrids, .data$harvested_ha >= min_cropgrids_ha)
  cg_ratio <- cg_ok$physical_ha / cg_ok$harvested_ha
  cg_keys <- paste(
    as.character(cg_ok[[cg_key]]),
    as.integer(cg_ok$item_cbs_code),
    sep = "\r"
  )

  harv_lookup_key <- if (cg_is_polity) {
    paste(harvested$polity_code, harvested$item_cbs_code, sep = "\r")
  } else {
    # Boundary-1 reporting-code match onto unfolded CROPGRIDS pins (never
    # Boundary-2 FABIO bucketing, which would fold SDN/SSD -> 206 and RoW -> 999
    # and miss unfolded pin rows).
    rep_area <- .polity_reporting_area_code(harvested$polity_code)
    paste(
      as.character(rep_area),
      harvested$item_cbs_code,
      sep = "\r"
    )
  }

  g_items <- sort(unique(as.integer(cropgrids$item_cbs_code)))
  g_phys <- tapply(
    cropgrids$physical_ha,
    factor(as.integer(cropgrids$item_cbs_code), levels = g_items),
    sum,
    na.rm = TRUE
  )
  g_harv <- tapply(
    cropgrids$harvested_ha,
    factor(as.integer(cropgrids$item_cbs_code), levels = g_items),
    sum,
    na.rm = TRUE
  )
  g_ratio <- as.numeric(g_phys) / as.numeric(g_harv)

  joined <- harvested |>
    dplyr::mutate(
      ratio = cg_ratio[match(harv_lookup_key, cg_keys)],
      ratio_global = g_ratio[match(.data$item_cbs_code, g_items)]
    )
  .warn_ratio_fallback(joined)

  joined |>
    dplyr::mutate(
      ratio = pmin(
        dplyr::coalesce(.data$ratio, .data$ratio_global, 1),
        max_ratio
      ),
      impact_u = .data$harvested_ha * .data$ratio,
      method_land = source
    ) |>
    dplyr::filter(.data$impact_u > 0) |>
    dplyr::transmute(
      year = .data$year,
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      impact_u = .data$impact_u,
      method_land = .data$method_land
    )
}

# Crops absent from CROPGRIDS get no physical/harvested ratio and fall back to
# 1 (physical = harvested, no multi-cropping correction). Surface that share so
# the fallback is a recorded choice rather than a silent assumption.
.warn_ratio_fallback <- function(joined) {
  total <- sum(joined$harvested_ha[joined$harvested_ha > 0], na.rm = TRUE)
  miss <- joined |>
    dplyr::filter(
      is.na(.data$ratio),
      is.na(.data$ratio_global),
      .data$harvested_ha > 0
    )
  if (nrow(miss) == 0L || total <= 0) {
    return(invisible(NULL))
  }
  share <- round(100 * sum(miss$harvested_ha, na.rm = TRUE) / total, 1)
  items <- sort(unique(miss$item_cbs_code))
  cli::cli_warn(c(
    "!" = "{share}% of harvested area in {length(items)} crop{?s} absent from
      CROPGRIDS charged its full harvested area as physical (ratio 1).",
    "i" = "Affected item_cbs_code values: {items}."
  ))
}

#' Build a hectare-year (land-occupation) crop land extension.
#'
#' @description
#' Per-crop land *occupation* in hectare-years (the LCA `m2*year` convention):
#' the land-time each crop's production ties up,
#' \eqn{occupation_i = harvested_i \times L_i/12 + fallow_i}.
#'
#' The first term is **active growing occupation** — harvested area times mean
#' cycle length \eqn{L_i} (months, from MIRCA2000). Because it uses harvested
#' area, a field double-cropped twice contributes both cycles, and a long-cycle
#' perennial contributes close to a full year. The second term is the
#' **rotational fallow** attributed to the crop, which occupies land the whole
#' year while it rests.
#'
#' This is "active" occupation: land is charged only while a crop is growing on
#' it or resting in its rotation, so the national total falls below physical
#' cropland area (which also counts off-season idle). It is **distinct from, and
#' complementary to**, the physical-area extensions
#' ([build_cropgrids_land_extension()]): those measure the field area each crop
#' holds; this measures how much land-*time* each crop's activity occupies.
#' Short single-cropped crops and intensively double-cropped staples occupy less
#' land-time per hectare than long-cycle and perennial crops.
#'
#' @param harvested Tibble of harvested area with columns `year`, `polity_code`
#'   (or Boundary-1 `area_code`), `item_cbs_code`, `harvested_ha`. If `NULL`,
#'   built from [get_primary_production()] (and reused to build the fallow
#'   term).
#' @param fallow Tibble of attributed rotational fallow with columns `year`,
#'   `polity_code` (or Boundary-1 `area_code`), `item_cbs_code`, `fallow_ha`.
#'   If `NULL`: for `base = "cropgrids_fallow"` it is the difference between the
#'   fallow-inclusive and cropped CROPGRIDS physical extensions; for
#'   `base = "cropgrids"` it is zero (growing occupation only).
#' @param season Tibble of mean crop cycle length with columns `item_cbs_code`,
#'   `season_months` (strictly positive, unique keys). If `NULL`, the packaged
#'   MIRCA2000 season table is used. Crops with no season are given the median
#'   cycle length.
#' @param base `"cropgrids_fallow"` (default, include rotational fallow) or
#'   `"cropgrids"` (growing occupation only). Recorded in `method_land` as
#'   `<base>_hayr`.
#'
#' @return A tibble with columns `year`, `polity_code`, `item_cbs_code`,
#'   `impact_u` (land occupation in hectare-years), and `method_land`.
#'
#' @export
#'
#' @examples
#' harvested <- tibble::tribble(
#'   ~year, ~area_code, ~item_cbs_code, ~harvested_ha,
#'   2000L, 1L, 2807L, 200, # rice, double-cropped (two harvests per field)
#'   2000L, 1L, 2511L, 100 # wheat, single-cropped
#' )
#' season <- tibble::tribble(
#'   ~item_cbs_code, ~season_months,
#'   2807L, 5,
#'   2511L, 8
#' )
#' fallow <- tibble::tribble(
#'   ~year, ~area_code, ~item_cbs_code, ~fallow_ha,
#'   2000L, 1L, 2511L, 20
#' )
#' build_hayr_land_extension(harvested, fallow, season)
build_hayr_land_extension <- function(
  harvested = NULL,
  fallow = NULL,
  season = NULL,
  base = c("cropgrids_fallow", "cropgrids")
) {
  base <- match.arg(base)
  if (is.null(harvested)) {
    harvested <- .harvested_area_by_cbs(get_primary_production())
  }
  .check_required_cols(
    harvested,
    c("year", "item_cbs_code", "harvested_ha"),
    "harvested"
  )
  harvested <- .ensure_polity_key(harvested) |>
    dplyr::transmute(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      item_cbs_code = as.integer(.data$item_cbs_code),
      harvested_ha = as.numeric(.data$harvested_ha)
    )
  if (is.null(season)) {
    season <- .read_hayr_table("mirca_season.csv")
  }
  .check_required_cols(season, c("item_cbs_code", "season_months"), "season")
  if (is.null(fallow)) {
    fallow <- .hayr_attributed_fallow(harvested, base)
  } else {
    .check_required_cols(
      fallow,
      c("year", "item_cbs_code", "fallow_ha"),
      "fallow"
    )
    fallow <- .ensure_polity_key(fallow)
  }
  prepared <- .prepare_hayr_season(season)
  season <- prepared$season
  default_months <- prepared$default_months

  fallow <- fallow |>
    dplyr::transmute(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      item_cbs_code = as.integer(.data$item_cbs_code),
      fallow_ha = as.numeric(.data$fallow_ha)
    )

  occ <- harvested |>
    dplyr::filter(
      !.data$item_cbs_code %in% .grass_item_cbs(),
      .data$harvested_ha > 0
    ) |>
    dplyr::left_join(season, by = "item_cbs_code")
  .warn_default_season(occ)

  occ |>
    dplyr::mutate(
      season_months = dplyr::coalesce(.data$season_months, default_months)
    ) |>
    dplyr::left_join(fallow, by = c("year", "polity_code", "item_cbs_code")) |>
    .hayr_check_fallow(base) |>
    dplyr::mutate(
      fallow_ha = dplyr::coalesce(.data$fallow_ha, 0),
      impact_u = .data$harvested_ha *
        .data$season_months /
        12 +
        .data$fallow_ha,
      method_land = paste0(base, "_hayr")
    ) |>
    dplyr::filter(.data$impact_u > 0) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      "impact_u",
      "method_land"
    )
}

# `base = "cropgrids_fallow"` stamps every row `cropgrids_fallow_hayr`, a claim
# that rotational fallow is in the figure. The fallow is a difference of two
# pins, joined on keys and coalesced to zero, so a fallow pin that matches the
# cropped one, or one whose keys match no harvested row, yields zero fallow
# everywhere -- and the extension ships as cropped-only land under the
# fallow-inclusive label, with `impact_u` still non-negative and still
# summing (whep#1034). The joined rows are checked, not `fallow`, so a fallow
# table keyed on a code space the harvested rows do not share is caught too.
# One crop without fallow is an observation; none anywhere is not.
.hayr_check_fallow <- function(occ, base) {
  if (base != "cropgrids_fallow") {
    return(occ)
  }
  check_inputs_supplied(
    occ,
    c("rotational fallow" = "fallow_ha"),
    details = c(
      i = "{.code base = \"cropgrids_fallow\"} would label cropped-only land
           as fallow-inclusive.",
      i = "Use {.code base = \"cropgrids\"} for an extension without
           fallow."
    )
  )
}

# Rotational fallow attributed to each crop = the fallow-inclusive CROPGRIDS
# physical extension minus the cropped-only one. Zero when fallow is excluded.
.hayr_attributed_fallow <- function(harvested, base) {
  harvested <- .ensure_polity_key(harvested) |>
    dplyr::transmute(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code),
      item_cbs_code = as.integer(.data$item_cbs_code),
      harvested_ha = as.numeric(.data$harvested_ha)
    )
  if (base != "cropgrids_fallow") {
    return(dplyr::transmute(
      harvested,
      year = .data$year,
      polity_code = .data$polity_code,
      item_cbs_code = .data$item_cbs_code,
      fallow_ha = 0
    ))
  }
  cropped <- build_cropgrids_land_extension(
    harvested = harvested,
    source = "cropgrids"
  ) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      cropped_ha = "impact_u"
    )
  full <- build_cropgrids_land_extension(
    harvested = harvested,
    source = "cropgrids_fallow"
  ) |>
    dplyr::select(
      "year",
      "polity_code",
      "item_cbs_code",
      full_ha = "impact_u"
    )
  dplyr::full_join(
    cropped,
    full,
    by = c("year", "polity_code", "item_cbs_code")
  ) |>
    dplyr::mutate(
      fallow_ha = pmax(
        dplyr::coalesce(.data$full_ha, 0) -
          dplyr::coalesce(.data$cropped_ha, 0),
        0
      )
    ) |>
    dplyr::select("year", "polity_code", "item_cbs_code", "fallow_ha")
}

#' Attribute reported fallow land to crops.
#'
#' @description
#' Distribute each country's FAOSTAT-reported fallow area among its crops using a
#' precomputed allocation weight, adding the result to each crop's cropped
#' physical area. The weight is typically [gridded_fallow_weights()], which puts
#' fallow on rainfed dryland cereals and rainfed monsoon rice and keeps it off
#' irrigated/continuous systems.
#'
#' The fallow *magnitude* comes from `fallow_total` (FAOSTAT "Land with temporary
#' fallow", item 6640) — reported separately from temporary meadows/pastures, so
#' it isolates real fallow from fodder.
#'
#' @param cropgrids Tibble of national crop areas with columns `area_code`,
#'   `item_cbs_code`, `physical_ha` (cropped physical area), `harvested_ha`.
#' @param fallow_total Tibble of reported fallow area with columns `area_code`
#'   and `fallow_ha`.
#' @param alloc_weight Tibble of `area_code`, `item_cbs_code`, `weight` giving
#'   the within-country allocation weight, e.g. from [gridded_fallow_weights()].
#'
#' @return A tibble with `area_code`, `item_cbs_code`, `physical_ha` (cropped
#'   physical area plus attributed fallow), and `harvested_ha`.
#'
#' @export
#'
#' @examples
#' cropgrids <- tibble::tribble(
#'   ~area_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
#'   1L, 2511L, 500, 500,
#'   1L, 2807L, 400, 400
#' )
#' fallow_total <- tibble::tribble(~area_code, ~fallow_ha, 1L, 200)
#' # all weight on wheat -> the 200 ha reported fallow goes to wheat
#' alloc_weight <- tibble::tribble(
#'   ~area_code, ~item_cbs_code, ~weight,
#'   1L, 2511L, 1,
#'   1L, 2807L, 0
#' )
#' attribute_fallow_to_crops(cropgrids, fallow_total, alloc_weight)
attribute_fallow_to_crops <- function(cropgrids, fallow_total, alloc_weight) {
  if (identical(.ext_key_col(cropgrids), "polity_code")) {
    return(.attribute_fallow_polity(cropgrids, fallow_total, alloc_weight))
  }
  .check_required_cols(
    cropgrids,
    c("area_code", "item_cbs_code", "physical_ha", "harvested_ha"),
    "cropgrids"
  )
  .check_required_cols(
    fallow_total,
    c("area_code", "fallow_ha"),
    "fallow_total"
  )
  .check_required_cols(
    alloc_weight,
    c("area_code", "item_cbs_code", "weight"),
    "alloc_weight"
  )

  fallow <- fallow_total |>
    dplyr::transmute(
      area_code = as.integer(.data$area_code),
      fallow_ha = as.numeric(.data$fallow_ha)
    )
  weights <- alloc_weight |>
    dplyr::transmute(
      area_code = as.integer(.data$area_code),
      item_cbs_code = as.integer(.data$item_cbs_code),
      weight = .data$weight
    )

  cropgrids |>
    dplyr::mutate(
      area_code = as.integer(.data$area_code),
      item_cbs_code = as.integer(.data$item_cbs_code)
    ) |>
    dplyr::left_join(weights, by = c("area_code", "item_cbs_code")) |>
    dplyr::left_join(fallow, by = "area_code") |>
    dplyr::mutate(
      weight = tidyr::replace_na(.data$weight, 0),
      fallow_ha = tidyr::replace_na(.data$fallow_ha, 0)
    ) |>
    dplyr::mutate(
      weight_sum = sum(.data$weight, na.rm = TRUE),
      physical_ha = .data$physical_ha +
        dplyr::if_else(
          .data$weight_sum > 0,
          .data$fallow_ha * .data$weight / .data$weight_sum,
          0
        ),
      .by = area_code
    ) |>
    dplyr::transmute(
      area_code = .data$area_code,
      item_cbs_code = .data$item_cbs_code,
      physical_ha = .data$physical_ha,
      harvested_ha = .data$harvested_ha
    ) |>
    dplyr::arrange(.data$area_code, .data$item_cbs_code)
}

.attribute_fallow_polity <- function(cropgrids, fallow_total, alloc_weight) {
  cropgrids <- .ensure_polity_key(cropgrids, year_col = NULL)
  fallow_total <- .ensure_polity_key(fallow_total, year_col = NULL)
  alloc_weight <- .ensure_polity_key(alloc_weight, year_col = NULL)
  .check_required_cols(
    cropgrids,
    c("polity_code", "item_cbs_code", "physical_ha", "harvested_ha"),
    "cropgrids"
  )
  .check_required_cols(
    fallow_total,
    c("polity_code", "fallow_ha"),
    "fallow_total"
  )
  .check_required_cols(
    alloc_weight,
    c("polity_code", "item_cbs_code", "weight"),
    "alloc_weight"
  )

  cg <- cropgrids |>
    dplyr::mutate(
      polity_code = as.character(.data$polity_code),
      item_cbs_code = as.integer(.data$item_cbs_code)
    )
  wt_key <- paste(
    as.character(alloc_weight$polity_code),
    as.integer(alloc_weight$item_cbs_code),
    sep = "\r"
  )
  cg_key <- paste(cg$polity_code, cg$item_cbs_code, sep = "\r")
  wt <- as.numeric(alloc_weight$weight)[match(cg_key, wt_key)]
  wt[is.na(wt)] <- 0

  fal <- as.numeric(fallow_total$fallow_ha)[
    match(cg$polity_code, as.character(fallow_total$polity_code))
  ]
  fal[is.na(fal)] <- 0

  wsum_by_pol <- tapply(wt, cg$polity_code, sum, na.rm = TRUE)
  wsum <- as.numeric(wsum_by_pol[cg$polity_code])
  added <- ifelse(wsum > 0, fal * wt / wsum, 0)

  tibble::tibble(
    polity_code = cg$polity_code,
    item_cbs_code = cg$item_cbs_code,
    physical_ha = cg$physical_ha + added,
    harvested_ha = cg$harvested_ha
  ) |>
    dplyr::arrange(.data$polity_code, .data$item_cbs_code)
}

#' Build agro-climatic, rainfed-gated fallow allocation weights.
#'
#' @description
#' Compute a per-(area, item) weight for distributing reported fallow to crops,
#' from gridded crop placement and a crop x agro-climatic-zone propensity. For
#' each grid cell, rainfed crop area is multiplied by the crop's propensity in
#' the cell's agro-climatic zone (derived from GAEZ length of growing period and
#' thermal climate), then summed to country x item. Dryland cereals/pulses score
#' high in arid/semi-arid zones, rainfed rice high in the humid tropics
#' (rice-fallow); perennials and the irrigated share score ~zero.
#'
#' @param gridded_crops Tibble keyed by grid cell and `item_cbs_code` with
#'   columns `lon`, `lat`, `area_code`, `rainfed_ha`.
#' @param grid_aez Tibble of `lon`, `lat`, `lgp` (length of growing period in
#'   days), `thermal` (GAEZ thermal-climate class). If `NULL`, the `grid-aez`
#'   pin is read via [whep_read_file()] (built by `data-raw/grid_aez.R`).
#' @param propensity Tibble of `item_cbs_code`, `zone`, `fallow_propensity`. If
#'   `NULL`, the packaged `fallow_propensity.csv` is used.
#'
#' @return A tibble with `area_code`, `item_cbs_code`, `weight`.
#'
#' @export
#'
#' @examples
#' gridded_crops <- tibble::tribble(
#'   ~lon, ~lat, ~area_code, ~item_cbs_code, ~rainfed_ha,
#'   0.25, 50.25, 1L, 2511L, 500
#' )
#' grid_aez <- tibble::tribble(~lon, ~lat, ~lgp, ~thermal, 0.25, 50.25, 100, 7L)
#' propensity <- tibble::tribble(
#'   ~item_cbs_code, ~zone, ~fallow_propensity,
#'   2511L, "semiarid", 0.8
#' )
#' gridded_fallow_weights(gridded_crops, grid_aez, propensity)
gridded_fallow_weights <- function(
  gridded_crops,
  grid_aez = NULL,
  propensity = NULL
) {
  if (is.null(grid_aez)) {
    grid_aez <- .read_grid_aez()
  }
  if (is.null(propensity)) {
    propensity <- .read_fallow_propensity()
  }
  if (identical(.ext_key_col(gridded_crops), "polity_code")) {
    return(.gridded_fallow_wt_polity(gridded_crops, grid_aez, propensity))
  }
  .check_required_cols(
    gridded_crops,
    c("lon", "lat", "area_code", "item_cbs_code", "rainfed_ha"),
    "gridded_crops"
  )
  .check_required_cols(grid_aez, c("lon", "lat", "lgp", "thermal"), "grid_aez")
  .check_required_cols(
    propensity,
    c("item_cbs_code", "zone", "fallow_propensity"),
    "propensity"
  )

  aez <- grid_aez |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      zone = .aez_zone(.data$lgp, .data$thermal)
    )
  prop <- propensity |>
    dplyr::transmute(
      item_cbs_code = as.integer(.data$item_cbs_code),
      zone = .data$zone,
      p = .data$fallow_propensity
    )

  # Weighting area is rainfed crop area (irrigated land is continuously cropped,
  # so it does not contribute to rotational fallow).
  gridded_crops |>
    dplyr::mutate(
      area_code = as.integer(.data$area_code),
      item_cbs_code = as.integer(.data$item_cbs_code)
    ) |>
    dplyr::left_join(aez, by = c("lon", "lat")) |>
    .check_aez_joined() |>
    .assume_aez_zone() |>
    dplyr::left_join(prop, by = c("item_cbs_code", "zone")) |>
    dplyr::mutate(p = tidyr::replace_na(.data$p, 0)) |>
    dplyr::summarise(
      weight = sum(.ext_na0(.data$rainfed_ha) * .data$p, na.rm = TRUE),
      .by = c(area_code, item_cbs_code)
    ) |>
    dplyr::filter(.data$weight > 0)
}

.gridded_fallow_wt_polity <- function(gridded_crops, grid_aez, propensity) {
  gridded_crops <- .ensure_polity_key(gridded_crops, year_col = NULL)
  .check_required_cols(
    gridded_crops,
    c("lon", "lat", "polity_code", "item_cbs_code", "rainfed_ha"),
    "gridded_crops"
  )
  .check_required_cols(grid_aez, c("lon", "lat", "lgp", "thermal"), "grid_aez")
  .check_required_cols(
    propensity,
    c("item_cbs_code", "zone", "fallow_propensity"),
    "propensity"
  )

  aez <- grid_aez |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      zone = .aez_zone(.data$lgp, .data$thermal)
    )
  prop <- propensity |>
    dplyr::transmute(
      item_cbs_code = as.integer(.data$item_cbs_code),
      zone = .data$zone,
      p = .data$fallow_propensity
    )

  scored <- gridded_crops |>
    dplyr::mutate(
      polity_code = as.character(.data$polity_code),
      item_cbs_code = as.integer(.data$item_cbs_code)
    ) |>
    dplyr::left_join(aez, by = c("lon", "lat")) |>
    .check_aez_joined() |>
    .assume_aez_zone() |>
    dplyr::left_join(prop, by = c("item_cbs_code", "zone")) |>
    dplyr::mutate(
      p = tidyr::replace_na(.data$p, 0),
      w = .ext_na0(.data$rainfed_ha) * .data$p
    )

  if (nrow(scored) == 0L) {
    return(tibble::tibble(
      polity_code = character(),
      item_cbs_code = integer(),
      weight = numeric()
    ))
  }
  keys <- paste(scored$polity_code, scored$item_cbs_code, sep = "\r")
  agg <- rowsum(matrix(scored$w, ncol = 1L), group = keys, reorder = FALSE)
  parts <- strsplit(rownames(agg), "\r", fixed = TRUE)
  tibble::tibble(
    polity_code = vapply(parts, `[[`, character(1L), 1L),
    item_cbs_code = as.integer(vapply(parts, `[[`, character(1L), 2L)),
    weight = as.numeric(agg[, 1L])
  ) |>
    dplyr::filter(.data$weight > 0)
}

# An AEZ grid on another lattice from the crops -- offset centres, rounded
# coordinates -- classifies no crop cell. Every cell then took the assumed zone
# below, every crop still got a positive weight and the fallow it distributes
# still summed to the national total, so nothing could see that no climate had
# been read (whep#1034). Judged on rainfed area, the only area that is weighted.
.check_aez_joined <- function(joined) {
  rainfed <- dplyr::filter(joined, .ext_na0(.data$rainfed_ha) > 0)
  if (nrow(rainfed) == 0L) {
    return(joined)
  }
  check_inputs_supplied(
    dplyr::mutate(rainfed, zone_classified = as.numeric(!is.na(.data$zone))),
    c(grid_aez = "zone_classified"),
    details = c(
      i = "No rainfed {.arg gridded_crops} cell has an agro-climatic zone in
           {.arg grid_aez}.",
      i = "Key {.arg grid_aez} on the same 0.5-degree cell centres as the
           crops (the {.val grid-aez} pin is built on the spatializer grid)."
    )
  )
  joined
}

# A rainfed cell the AEZ grid does not classify -- absent from it, or present
# with no growing period -- is booked to the subhumid zone. Assumed,
# unverified: the default arrived with this function (commit 7098e2bb) with no
# source or rationale recorded; subhumid is an intermediate moisture zone
# between semiarid and humid. It stays a fill rather than a
# refusal because the cell does have a climate and its rainfed area must still
# carry fallow; dropping it would hand its share to the classified cells. On
# the `grid-aez` pin no cell lacks a growing period, and the 33 spatializer
# cells it does not cover (Great Lakes and Azores water cells) carry no
# cropland, so this changes nothing today; it says so when it does.
.assume_aez_zone <- function(joined) {
  unclassified <- is.na(joined$zone) & .ext_na0(joined$rainfed_ha) > 0
  if (any(unclassified)) {
    assumed_ha <- sum(joined$rainfed_ha[unclassified])
    share <- assumed_ha / sum(.ext_na0(joined$rainfed_ha))
    cli::cli_warn(
      c(
        "{.fn gridded_fallow_weights} booked {signif(assumed_ha, 4)} ha of
         rainfed crop area ({signif(100 * share, 3)}%) to the assumed
         {.val subhumid} zone.",
        i = "Those cells have no agro-climatic class in {.arg grid_aez}
             (absent from it, or no growing period)."
      ),
      class = "whep_assumed_aez_zone"
    )
  }
  dplyr::mutate(joined, zone = tidyr::replace_na(.data$zone, "subhumid"))
}

# Agro-climatic zone from GAEZ length of growing period (days) and thermal class
# (classes 1-5 = tropics/subtropics). The humid tropics is the rice-fallow zone.
# A cell with no growing period has no zone: an unknown LGP used to be read as
# 200 days, which put a tropical cell in the rice-fallow zone on no evidence.
.aez_zone <- function(lgp, thermal) {
  tropical <- !is.na(thermal) & thermal %in% 1:5
  dplyr::case_when(
    is.na(lgp) ~ NA_character_,
    tropical & lgp >= 180 ~ "tropical_humid",
    lgp < 90 ~ "arid",
    lgp < 180 ~ "semiarid",
    lgp < 270 ~ "subhumid",
    TRUE ~ "humid"
  )
}

.read_grid_aez <- function() {
  whep_read_file("grid-aez") |>
    tibble::as_tibble()
}

.read_fallow_propensity <- function() {
  path <- system.file("extdata", "fallow_propensity.csv", package = "whep")
  if (!nzchar(path)) {
    cli::cli_abort(
      "{.file fallow_propensity.csv} not found in installed package."
    )
  }
  readr::read_csv(path, show_col_types = FALSE)
}

# Grassland items (group "Grass", e.g. item_cbs 3000/3002/3003) carry an area
# in hectares too, but are not crops: their land is the separate grassland
# extension. Excluding them keeps the crop land extension crop-only and avoids
# duplicate keys when crop and grass extensions are combined.
.grass_item_cbs <- function() {
  whep::items_full |>
    dplyr::filter(.data$group == "Grass") |>
    dplyr::pull(.data$item_cbs_code) |>
    unique() |>
    as.integer()
}

# Harvested area is selected by `unit == "ha"`. A production table in another
# unit vocabulary matches no row, and both CROPGRIDS and ha*yr extensions then
# return no rows: every footprint built on them loses its whole crop-land term
# while the conservation checks pass, because an empty extension distributes
# to nothing (whep#1034).
.harvested_area_by_cbs <- function(primary_prod) {
  grass_items <- .grass_item_cbs()
  check_labels_supplied(
    primary_prod,
    "unit",
    "ha",
    details = c(
      i = "Harvested area is read from the {.val ha} rows of
           {.fn get_primary_production}."
    )
  )
  key_col <- .ext_key_col(primary_prod)
  if (identical(key_col, "polity_code")) {
    primary_prod <- .ensure_polity_key(primary_prod)
  }
  primary_prod |>
    dplyr::filter(
      .data$unit == "ha",
      !is.na(.data$item_cbs_code),
      !.data$item_cbs_code %in% grass_items
    ) |>
    dplyr::summarise(
      harvested_ha = sum(.data$value, na.rm = TRUE),
      .by = dplyr::all_of(c("year", key_col, "item_cbs_code"))
    )
}

.read_cropgrids_land <- function(source = "cropgrids") {
  alias <- switch(
    source,
    cropgrids = "cropgrids-land",
    cropgrids_fallow = "cropgrids-fallow-land"
  )
  .cropgrids_to_polity_area(whep_read_file(alias))
}

# Re-key CROPGRIDS from raw FAOSTAT reporting areas to WHEP polity_area_code.
# The pins are built at CROPGRIDS' own national grain, which is the raw FAOSTAT
# `code` in regions_full, but `harvested` comes from production and is keyed on
# polity_area_code. Any area whose two codes differ therefore never matched and
# fell silently through to the global per-item ratio. MEASURED on the shipped
# cropgrids-land pin: 7 areas, 276 of 6269 rows, 1.71% of pin harvested area.
# Sudan 276 and South Sudan 277 both collapse to polity_area_code 206, which the
# pin never carries at all, so every Sudanese crop lost its CROPGRIDS
# multi-cropping ratio.
#
# Summing physical and harvested area BEFORE the ratio is taken is what makes
# the merged ratio right: it is the area-weighted ratio of the parts, not a mean
# of their ratios. The mapping is idempotent, since every polity_area_code maps
# to itself, so a pin rebuilt directly on polity_area_code passes through
# unchanged; unmapped areas keep their own code rather than being dropped.
.cropgrids_to_polity_area <- function(cropgrids) {
  if (identical(.ext_key_col(cropgrids), "polity_code")) {
    cg <- .ensure_polity_key(cropgrids, year_col = NULL)
    .check_required_cols(
      cg,
      c("polity_code", "item_cbs_code", "physical_ha", "harvested_ha"),
      "cropgrids"
    )
    dt <- data.table::data.table(
      polity_code = as.character(cg$polity_code),
      item_cbs_code = as.integer(cg$item_cbs_code),
      physical_ha = as.numeric(cg$physical_ha),
      harvested_ha = as.numeric(cg$harvested_ha)
    )
    grp_cols <- c("polity_code", "item_cbs_code")
    out <- dt[,
      .(
        physical_ha = sum(physical_ha, na.rm = TRUE),
        harvested_ha = sum(harvested_ha, na.rm = TRUE)
      ),
      by = grp_cols
    ]
    data.table::setorderv(out, grp_cols)
    return(tibble::as_tibble(out))
  }
  .check_required_cols(
    cropgrids,
    c("area_code", "item_cbs_code", "physical_ha", "harvested_ha"),
    "cropgrids"
  )
  cropgrids |>
    tibble::as_tibble() |>
    add_polity_code(code_column = "area_code", year_column = NULL) |>
    dplyr::mutate(
      area_code = dplyr::coalesce(
        as.integer(.data$polity_area_code),
        as.integer(.data$area_code)
      ),
      item_cbs_code = as.integer(.data$item_cbs_code)
    ) |>
    dplyr::summarise(
      physical_ha = sum(.data$physical_ha, na.rm = TRUE),
      harvested_ha = sum(.data$harvested_ha, na.rm = TRUE),
      .by = c(area_code, item_cbs_code)
    ) |>
    dplyr::arrange(.data$area_code, .data$item_cbs_code)
}

.read_hayr_table <- function(file) {
  path <- system.file("extdata", file, package = "whep")
  if (!nzchar(path)) {
    cli::cli_abort("{.file {file}} not found in installed package.")
  }
  readr::read_csv(path, show_col_types = FALSE)
}

# Validate and normalise the season table: unique keys, strictly positive
# lengths, and a usable median fallback for crops with no MIRCA season.
.prepare_hayr_season <- function(season) {
  season <- season |>
    dplyr::transmute(
      item_cbs_code = as.integer(.data$item_cbs_code),
      season_months = as.numeric(.data$season_months)
    )
  if (anyDuplicated(season$item_cbs_code) > 0) {
    cli::cli_abort("{.arg season} has duplicate {.field item_cbs_code} values.")
  }
  if (any(season$season_months <= 0, na.rm = TRUE)) {
    cli::cli_abort(
      "{.arg season} {.field season_months} must be strictly positive."
    )
  }
  default_months <- stats::median(season$season_months, na.rm = TRUE)
  if (!is.finite(default_months)) {
    cli::cli_abort(
      "{.arg season} has no usable {.field season_months} (empty or all NA)."
    )
  }
  list(season = season, default_months = default_months)
}

# Crops with no MIRCA season fall back to the median cycle length. Surface which
# items so the substitution is visible rather than silent.
.warn_default_season <- function(base_weighted) {
  miss <- base_weighted |>
    dplyr::filter(is.na(.data$season_months)) |>
    dplyr::distinct(.data$item_cbs_code) |>
    dplyr::pull(.data$item_cbs_code)
  if (length(miss) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "!" = "{length(miss)} item{?s} have no MIRCA season; using the median
      cycle length.",
    "i" = "Affected item_cbs_code values: {sort(miss)}."
  ))
}

# --- Fallback patterns for crops absent from crop_patterns --------------------

.augment_missing_crop_patterns <- function(
  crop_patterns,
  country_areas
) {
  missing <- setdiff(
    unique(country_areas$item_prod_code),
    unique(crop_patterns$item_prod_code)
  )
  if (length(missing) == 0L) {
    return(crop_patterns)
  }

  # Place missing-pattern crops where crops actually grow, by weighting each
  # cell by the aggregate cropping intensity of all mapped crops, rather than
  # uniformly over cropland (which would push them onto low-intensity land).
  agg_pattern <- crop_patterns |>
    dplyr::summarise(
      harvest_fraction = sum(.data$harvest_fraction, na.rm = TRUE),
      .by = c("lon", "lat")
    ) |>
    dplyr::filter(.data$harvest_fraction > 0)
  synthetic <- tidyr::expand_grid(
    dplyr::select(agg_pattern, "lon", "lat", "harvest_fraction"),
    item_prod_code = missing
  )

  cli::cli_alert_info(
    "Aggregate-pattern fallback added for {length(missing)} crop{?s}
    missing from {.field crop_patterns}."
  )
  dplyr::bind_rows(crop_patterns, synthetic)
}

# --- Physical-area conversion -------------------------------------------------

.crop_physical_apportion <- function(gridded_crops, gridded_cropland) {
  crops <- data.table::as.data.table(gridded_crops)
  crops[, harvested_ha := .ext_na0(rainfed_ha) + .ext_na0(irrigated_ha)]
  crops <- crops[harvested_ha > 0]
  crops[, cell_harv_total := sum(harvested_ha), by = c("lon", "lat", "year")]

  cropland <- data.table::as.data.table(gridded_cropland)[,
    .(lon, lat, year, cropland_ha)
  ]
  crops <- merge(
    crops,
    cropland,
    by = c("lon", "lat", "year"),
    all.x = TRUE
  )
  # When a cell has crops but no recorded physical cropland, fall back to the
  # cell's harvested total so its area is conserved rather than dropped.
  crops[,
    cropland_ha := data.table::fifelse(
      is.na(cropland_ha) | cropland_ha <= 0,
      cell_harv_total,
      cropland_ha
    )
  ]
  crops[,
    physical_ha := data.table::fifelse(
      cell_harv_total > 0,
      cropland_ha * harvested_ha / cell_harv_total,
      0
    )
  ]
  crops[, .(lon, lat, year, polity_code, item_prod_code, physical_ha)]
}

.crop_physical_intensity <- function(gridded_crops, multicropping) {
  crops <- data.table::as.data.table(gridded_crops)
  mc <- data.table::as.data.table(multicropping)
  join_cols <- intersect(c("lon", "lat", "year"), names(mc))
  crops <- merge(crops, mc, by = join_cols, all.x = TRUE)
  crops[is.na(mc_rainfed), mc_rainfed := 1]
  crops[is.na(mc_irrigated), mc_irrigated := 1]
  crops[,
    physical_ha := .ext_na0(rainfed_ha) /
      pmax(mc_rainfed, 1) +
      .ext_na0(irrigated_ha) / pmax(mc_irrigated, 1)
  ]
  crops[, .(lon, lat, year, polity_code, item_prod_code, physical_ha)]
}

# --- Aggregation to commodity-balance items -----------------------------------

.aggregate_crop_land_to_cbs <- function(physical, items_prod_full) {
  crosswalk <- items_prod_full |>
    dplyr::transmute(
      item_prod_code = .as_integer_quiet(.data$item_prod_code),
      item_cbs_code = .as_integer_quiet(.data$item_cbs_code)
    ) |>
    dplyr::filter(
      !is.na(.data$item_prod_code),
      !is.na(.data$item_cbs_code)
    ) |>
    dplyr::distinct()

  dt <- data.table::as.data.table(physical)
  dt[, item_prod_code := as.integer(item_prod_code)]
  dt <- data.table::as.data.table(crosswalk)[dt, on = "item_prod_code"]

  .warn_unmapped_crop_land(dt)
  # Keep the crop land extension crop-only, like the other crop-land methods
  # (grassland is the separate grass extension; see .grass_item_cbs()).
  dt <- dt[!is.na(item_cbs_code) & !item_cbs_code %in% .grass_item_cbs()]

  out <- dt[,
    .(impact_u = sum(physical_ha, na.rm = TRUE)),
    by = c("year", "polity_code", "item_cbs_code")
  ]
  out[,
    `:=`(
      year = as.integer(year),
      polity_code = as.character(polity_code),
      item_cbs_code = as.integer(item_cbs_code)
    )
  ]
  out <- out[impact_u > 0]
  data.table::setorderv(out, c("year", "polity_code", "item_cbs_code"))
  tibble::as_tibble(out)
}

.warn_unmapped_crop_land <- function(dt) {
  unmapped <- dt[is.na(item_cbs_code), sum(physical_ha, na.rm = TRUE)]
  total <- dt[, sum(physical_ha, na.rm = TRUE)]
  if (unmapped > 0 && total > 0) {
    pct <- round(100 * unmapped / total, 2)
    cli::cli_warn(c(
      "!" = "Dropping {pct}% of physical crop land with no
        {.field item_cbs_code} mapping.",
      "i" = "Add the missing {.field item_prod_code}s to
        {.arg items_prod_full}."
    ))
  }
}

# --- Validation ---------------------------------------------------------------

.validate_crop_land_inputs <- function(
  gridded_crops,
  gridded_cropland,
  items_prod_full,
  method,
  multicropping
) {
  key_col <- if (
    is.data.frame(gridded_crops) &&
      rlang::has_name(gridded_crops, "reporting_polity_code") &&
      !rlang::has_name(gridded_crops, "polity_code") &&
      !rlang::has_name(gridded_crops, "area_code")
  ) {
    "reporting_polity_code"
  } else {
    .ext_key_col(gridded_crops)
  }
  .check_required_cols(
    gridded_crops,
    c(
      "lon",
      "lat",
      "year",
      key_col,
      "item_prod_code",
      "rainfed_ha",
      "irrigated_ha"
    ),
    "gridded_crops"
  )
  .check_required_cols(
    gridded_cropland,
    c("lon", "lat", "year", "cropland_ha"),
    "gridded_cropland"
  )
  .check_required_cols(
    items_prod_full,
    c("item_prod_code", "item_cbs_code"),
    "items_prod_full"
  )
  if (method == "intensity_divide") {
    if (is.null(multicropping)) {
      cli::cli_abort(
        '{.arg multicropping} is required when
        {.code method = "intensity_divide"}.'
      )
    }
    .check_required_cols(
      multicropping,
      c("lon", "lat", "mc_rainfed", "mc_irrigated"),
      "multicropping"
    )
  }
}

.ext_na0 <- function(x) {
  data.table::fcoalesce(as.numeric(x), 0)
}
