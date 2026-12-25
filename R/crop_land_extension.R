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
#'   have columns `lon`, `lat`, `year`, `polity_code`, `item_prod_code`,
#'   `rainfed_ha`, `irrigated_ha`.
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
#'   ~lon, ~lat, ~year, ~polity_code, ~item_prod_code, ~rainfed_ha, ~irrigated_ha,
#'   0.25, 50.25, 2000L, "ARM-1991-2025", 15L, 600, 0,
#'   0.25, 50.25, 2000L, "ARM-1991-2025", 27L, 200, 0,
#'   0.75, 50.25, 2000L, "ARM-1991-2025", 15L, 400, 0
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

  out <- .aggregate_crop_land_to_cbs(physical, items_prod_full)
  out[["method_land"]] <- rep.int(method, nrow(out))
  out |>
    .attach_polity_label_meta() |>
    whep_carry_access(
      gridded_crops,
      gridded_cropland,
      items_prod_full,
      multicropping
    )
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
#' `(year, polity_code, item_cbs_code)` for the footprint model.
#'
#' CROPGRIDS (Tang et al. 2024) reports, per crop and country, both **harvested**
#' area and **crop (physical) area** for 2020. Their ratio is a genuinely
#' per-crop multi-cropping correction — e.g. rice ~0.81 (heavily double-cropped),
#' most other crops ~0.95-1.0 (single-cropped) — which a single country-level
#' cropping-intensity factor, or a cell-level apportionment by harvested share,
#' cannot reproduce. This function applies that per-(polity, item) physical /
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
#' @param harvested Tibble of harvested area with columns `year`, `polity_code`,
#'   `item_cbs_code`, `harvested_ha`. If `NULL`, built from
#'   [get_primary_production()] (`unit == "ha"`).
#' @param cropgrids Tibble of national crop areas with columns `polity_code`
#'   (or raw Boundary-1 FAOSTAT `area_code`), `item_cbs_code`, `physical_ha`,
#'   `harvested_ha`. If `NULL`, the remote pin selected by `source` is read via
#'   [whep_read_file()].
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
#' @return A tibble with columns `year`, `polity_code`, `item_cbs_code`,
#'   `impact_u` (physical land area in hectares), and `method_land`.
#'
#' @export
#'
#' @examples
#' harvested <- tibble::tribble(
#'   ~year, ~polity_code, ~item_cbs_code, ~harvested_ha,
#'   2000L, "CAN-1949-2025", 2511L, 1000,
#'   2000L, "CAN-1949-2025", 2807L, 500
#' )
#' cropgrids <- tibble::tribble(
#'   ~polity_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
#'   "CAN-1949-2025", 2511L, 990, 1000,
#'   "CAN-1949-2025", 2807L, 400, 500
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
  .check_required_cols(
    harvested,
    c("year", "item_cbs_code", "harvested_ha"),
    "harvested"
  )
  # Keep the crop land extension crop-only even when `harvested` is supplied by
  # a caller (grassland is the separate grass extension; see .grass_item_cbs()).
  harvested <- .ensure_polity_key(harvested)
  h_item_raw <- as.integer(harvested[["item_cbs_code"]])
  keep_crop <- !(h_item_raw %in% .grass_item_cbs())
  h_yr <- as.integer(harvested[["year"]][keep_crop])
  h_pol <- as.character(harvested[["polity_code"]][keep_crop])
  h_item <- h_item_raw[keep_crop]
  h_ha <- as.numeric(harvested[["harvested_ha"]][keep_crop])

  cg_is_polity <- !is.data.frame(cropgrids) ||
    rlang::has_name(cropgrids, "polity_code") ||
    rlang::has_name(cropgrids, "reporting_polity_code") ||
    !rlang::has_name(cropgrids, "area_code")
  cg_key <- if (cg_is_polity) "polity_code" else "area_code"
  if (
    cg_is_polity &&
      is.data.frame(cropgrids) &&
      (rlang::has_name(cropgrids, "polity_code") ||
        rlang::has_name(cropgrids, "reporting_polity_code"))
  ) {
    cropgrids <- .ensure_polity_key(cropgrids, year_col = NULL)
  }
  .check_required_cols(
    cropgrids,
    c(cg_key, "item_cbs_code", "physical_ha", "harvested_ha"),
    "cropgrids"
  )

  # Require a minimum CROPGRIDS harvested area before trusting the per-polity
  # ratio: a few-hectare rounding stub yields an unreliable physical/harvested
  # ratio, so such crops fall through to the global per-item ratio instead.
  cg_harv <- as.numeric(cropgrids[["harvested_ha"]])
  cg_phys <- as.numeric(cropgrids[["physical_ha"]])
  cg_item <- as.integer(cropgrids[["item_cbs_code"]])
  ok_cg <- !is.na(cg_harv) & cg_harv >= min_cropgrids_ha
  cg_ratio <- cg_phys[ok_cg] / cg_harv[ok_cg]
  cg_k1 <- as.character(cropgrids[[cg_key]][ok_cg])
  cg_k2 <- cg_item[ok_cg]

  harv_k1 <- if (cg_is_polity) {
    h_pol
  } else {
    # Boundary-1 reporting-code match onto unfolded raw CROPGRIDS pins.
    as.character(.polity_reporting_area_code(h_pol))
  }

  ratio <- .fep_lookup_2key(harv_k1, h_item, cg_k1, cg_k2, cg_ratio)

  ok_g <- !is.na(cg_item)
  if (any(ok_g)) {
    g_it <- cg_item[ok_g]
    g_u <- sort(unique(g_it))
    g_id <- match(g_it, g_u)
    g_p <- data.table::fcoalesce(cg_phys[ok_g], 0)
    g_h <- data.table::fcoalesce(cg_harv[ok_g], 0)
    g_sums <- rowsum.default(cbind(g_p, g_h), g_id, reorder = FALSE)
    g_ord <- as.integer(rownames(g_sums))
    g_ratio <- numeric(length(g_u))
    g_ratio[g_ord] <- g_sums[, 1L] / g_sums[, 2L]
    ratio_global <- g_ratio[match(h_item, g_u)]
  } else {
    ratio_global <- rep.int(NA_real_, length(h_item))
  }

  .fep_warn_ratio_fallback(h_ha, h_item, ratio, ratio_global)

  eff_ratio <- pmin(
    data.table::fcoalesce(ratio, ratio_global, 1),
    max_ratio
  )
  impact_u <- h_ha * eff_ratio
  pos <- !is.na(impact_u) & impact_u > 0
  n_out <- sum(pos)
  out <- tibble::new_tibble(
    list(
      year = h_yr[pos],
      polity_code = h_pol[pos],
      item_cbs_code = h_item[pos],
      impact_u = impact_u[pos],
      method_land = rep.int(source, n_out)
    ),
    nrow = n_out
  )
  whep_carry_access(out, harvested, cropgrids)
}

# Fast first-match numeric lookup keyed by (character, integer) pair without
# allocating concatenated key strings.
.fep_lookup_2key <- function(q1, q2, r1, r2, vals) {
  n_q <- length(q1)
  if (n_q == 0L || length(vals) == 0L) {
    return(rep.int(NA_real_, n_q))
  }
  u1 <- unique(r1)
  u2 <- unique(r2)
  n1 <- length(u1)
  n2 <- length(u2)
  if (as.double(n1) * as.double(n2) <= 5e6) {
    r1_i <- data.table::chmatch(r1, u1)
    r2_i <- match(r2, u2)
    lut <- rep.int(NA_real_, n1 * n2)
    rev_i <- rev(seq_along(vals))
    lut[r1_i[rev_i] + (r2_i[rev_i] - 1L) * n1] <- vals[rev_i]
    q1_i <- data.table::chmatch(q1, u1)
    q2_i <- match(q2, u2)
    hit <- !is.na(q1_i) & !is.na(q2_i)
    out <- rep.int(NA_real_, n_q)
    if (any(hit)) {
      out[hit] <- lut[q1_i[hit] + (q2_i[hit] - 1L) * n1]
    }
    return(out)
  }
  idx <- vctrs::vec_match(
    tibble::new_tibble(list(a = q1, b = q2), nrow = n_q),
    tibble::new_tibble(list(a = r1, b = r2), nrow = length(vals))
  )
  vals[idx]
}

.fep_warn_ratio_fallback <- function(harv_ha, item_cbs, ratio, ratio_global) {
  pos <- !is.na(harv_ha) & harv_ha > 0
  total <- sum(harv_ha[pos])
  miss <- is.na(ratio) & is.na(ratio_global) & pos
  if (!any(miss) || total <= 0) {
    return(invisible(NULL))
  }
  share <- round(100 * sum(harv_ha[miss]) / total, 1)
  items <- sort(unique(item_cbs[miss]))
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
#'   ~year, ~polity_code, ~item_cbs_code, ~harvested_ha,
#'   2000L, "ARM-1991-2025", 2807L, 200, # rice, double-cropped
#'   2000L, "ARM-1991-2025", 2511L, 100 # wheat, single-cropped
#' )
#' season <- tibble::tribble(
#'   ~item_cbs_code, ~season_months,
#'   2807L, 5,
#'   2511L, 8
#' )
#' fallow <- tibble::tribble(
#'   ~year, ~polity_code, ~item_cbs_code, ~fallow_ha,
#'   2000L, "ARM-1991-2025", 2511L, 20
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
  harvested <- .ensure_polity_key(harvested)
  h_yr_all <- as.integer(harvested[["year"]])
  h_pol_all <- as.character(harvested[["polity_code"]])
  h_item_all <- as.integer(harvested[["item_cbs_code"]])
  h_ha_all <- as.numeric(harvested[["harvested_ha"]])
  if (is.null(season)) {
    season <- .read_hayr_table("mirca_season.csv")
  }
  .check_required_cols(season, c("item_cbs_code", "season_months"), "season")
  if (is.null(fallow)) {
    harv_norm <- tibble::new_tibble(
      list(
        year = h_yr_all,
        polity_code = h_pol_all,
        item_cbs_code = h_item_all,
        harvested_ha = h_ha_all
      ),
      nrow = length(h_yr_all)
    )
    fallow <- .hayr_attributed_fallow(harv_norm, base)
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

  keep <- !(h_item_all %in% .grass_item_cbs()) &
    !is.na(h_ha_all) &
    h_ha_all > 0
  occ_yr <- h_yr_all[keep]
  occ_pol <- h_pol_all[keep]
  occ_item <- h_item_all[keep]
  occ_ha <- h_ha_all[keep]
  n_occ <- length(occ_yr)

  s_months <- season[["season_months"]][match(
    occ_item,
    season[["item_cbs_code"]]
  )]
  miss_s <- unique(occ_item[is.na(s_months)])
  if (length(miss_s) > 0L) {
    cli::cli_warn(c(
      "!" = "{length(miss_s)} item{?s} have no MIRCA season; using the median
        cycle length.",
      "i" = "Affected item_cbs_code values: {sort(miss_s)}."
    ))
  }
  s_months <- data.table::fcoalesce(s_months, default_months)

  fal_keys <- tibble::new_tibble(
    list(
      year = as.integer(fallow[["year"]]),
      polity_code = as.character(fallow[["polity_code"]]),
      item_cbs_code = as.integer(fallow[["item_cbs_code"]])
    ),
    nrow = nrow(fallow)
  )
  fal_vals <- as.numeric(fallow[["fallow_ha"]])

  if (!vctrs::vec_duplicate_any(fal_keys)) {
    occ_keys <- tibble::new_tibble(
      list(year = occ_yr, polity_code = occ_pol, item_cbs_code = occ_item),
      nrow = n_occ
    )
    f_idx <- if (nrow(fal_keys) > 0L && n_occ > 0L) {
      vctrs::vec_match(occ_keys, fal_keys)
    } else {
      rep.int(NA_integer_, n_occ)
    }
    fal_joined <- fal_vals[f_idx]
    .hayr_check_fallow(
      tibble::new_tibble(list(fallow_ha = fal_joined), nrow = n_occ),
      base
    )
    impact_u <- occ_ha * s_months / 12 + data.table::fcoalesce(fal_joined, 0)
    pos <- !is.na(impact_u) & impact_u > 0
    n_out <- sum(pos)
    out <- tibble::new_tibble(
      list(
        year = occ_yr[pos],
        polity_code = occ_pol[pos],
        item_cbs_code = occ_item[pos],
        impact_u = impact_u[pos],
        method_land = rep.int(paste0(base, "_hayr"), n_out)
      ),
      nrow = n_out
    )
    return(whep_carry_access(out, harvested, fallow, season))
  }

  occ <- tibble::new_tibble(
    list(
      year = occ_yr,
      polity_code = occ_pol,
      item_cbs_code = occ_item,
      harvested_ha = occ_ha,
      season_months = s_months
    ),
    nrow = n_occ
  )
  fal_tbl <- tibble::new_tibble(
    c(as.list(fal_keys), list(fallow_ha = fal_vals)),
    nrow = nrow(fal_keys)
  )
  out <- occ |>
    dplyr::left_join(fal_tbl, by = c("year", "polity_code", "item_cbs_code")) |>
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
  whep_carry_access(out, harvested, fallow, season)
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
#' @param cropgrids Tibble of national crop areas with columns `polity_code`,
#'   `item_cbs_code`, `physical_ha` (cropped physical area), `harvested_ha`.
#' @param fallow_total Tibble of reported fallow area with columns `polity_code`
#'   and `fallow_ha`.
#' @param alloc_weight Tibble of `polity_code`, `item_cbs_code`, `weight` giving
#'   the within-polity allocation weight, e.g. from [gridded_fallow_weights()].
#'
#' @return A tibble with `polity_code`, `item_cbs_code`, `physical_ha` (cropped
#'   physical area plus attributed fallow), and `harvested_ha`.
#'
#' @export
#'
#' @examples
#' cropgrids <- tibble::tribble(
#'   ~polity_code, ~item_cbs_code, ~physical_ha, ~harvested_ha,
#'   "ARM-1991-2025", 2511L, 500, 500,
#'   "ARM-1991-2025", 2807L, 400, 400
#' )
#' fallow_total <- tibble::tribble(~polity_code, ~fallow_ha, "ARM-1991-2025", 200)
#' # all weight on wheat -> the 200 ha reported fallow goes to wheat
#' alloc_weight <- tibble::tribble(
#'   ~polity_code, ~item_cbs_code, ~weight,
#'   "ARM-1991-2025", 2511L, 1,
#'   "ARM-1991-2025", 2807L, 0
#' )
#' attribute_fallow_to_crops(cropgrids, fallow_total, alloc_weight)
attribute_fallow_to_crops <- function(cropgrids, fallow_total, alloc_weight) {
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

  cg_pol <- as.character(cropgrids[["polity_code"]])
  cg_item <- as.integer(cropgrids[["item_cbs_code"]])
  cg_phys <- cropgrids[["physical_ha"]]
  cg_harv <- cropgrids[["harvested_ha"]]
  n_cg <- length(cg_pol)

  wt <- .fep_lookup_2key(
    cg_pol,
    cg_item,
    as.character(alloc_weight[["polity_code"]]),
    as.integer(alloc_weight[["item_cbs_code"]]),
    as.numeric(alloc_weight[["weight"]])
  )
  fal <- as.numeric(fallow_total[["fallow_ha"]])[
    data.table::chmatch(cg_pol, as.character(fallow_total[["polity_code"]]))
  ]
  .check_fallow_attribution(fal, wt, fallow_total)
  wt[is.na(wt)] <- 0
  fal[is.na(fal)] <- 0

  if (n_cg == 0L) {
    empty <- tibble::tibble(
      polity_code = character(),
      item_cbs_code = integer(),
      physical_ha = numeric(),
      harvested_ha = numeric()
    )
    return(whep_carry_access(empty, cropgrids, fallow_total, alloc_weight))
  }
  u_pol <- unique(cg_pol)
  pol_id <- data.table::chmatch(cg_pol, u_pol)
  wsum_u <- as.numeric(rowsum.default(wt, pol_id, reorder = FALSE))
  wsum <- wsum_u[pol_id]
  added <- numeric(n_cg)
  pos <- wsum > 0
  if (any(pos)) {
    added[pos] <- fal[pos] * wt[pos] / wsum[pos]
  }
  out_dt <- data.table::data.table(
    polity_code = cg_pol,
    item_cbs_code = cg_item,
    physical_ha = cg_phys + added,
    harvested_ha = cg_harv
  )
  data.table::setorderv(
    out_dt,
    c("polity_code", "item_cbs_code"),
    na.last = TRUE
  )
  out <- tibble::new_tibble(as.list(out_dt), nrow = n_cg)
  whep_carry_access(out, cropgrids, fallow_total, alloc_weight)
}

# Positive fallow that reaches no crop turns every fallow hectare into zero
# while `physical_ha >= cropped_physical_ha` still holds on every row
# (whep#1034). Only checked when positive fallow was supplied and `cropgrids`
# has rows, so a zero-fallow table or empty cropgrids passes unchanged.
.check_fallow_attribution <- function(fal, wt, fallow_total) {
  if (length(fal) == 0L || !any(fallow_total$fallow_ha > 0, na.rm = TRUE)) {
    return(invisible(NULL))
  }
  check_inputs_supplied(
    tibble::tibble(fallow_ha = fal),
    c(fallow_total = "fallow_ha"),
    details = c(
      i = "No {.arg fallow_total} polity matched {.arg cropgrids}, so
           reported fallow would become zero everywhere.",
      i = "Key {.arg fallow_total} on the same {.field polity_code}
           vocabulary as {.arg cropgrids}."
    )
  )
  has_fal <- !is.na(fal) & fal > 0
  # Tested on the join rather than the value: an explicit matched weight of 0
  # is a real answer (downstream reconciliation checks it directly), whereas no
  # matching row at all is a key mismatch (e.g. item_prod_code vs item_cbs_code).
  check_inputs_supplied(
    tibble::tibble(weight_joined = as.numeric(!is.na(wt[has_fal]))),
    c(alloc_weight = "weight_joined"),
    details = c(
      i = "No {.arg alloc_weight} row matched any crop in a polity with
           positive fallow, so reported fallow would become zero everywhere.",
      i = "Key {.arg alloc_weight} on the same {.field polity_code} and
           {.field item_cbs_code} values as {.arg cropgrids}."
    )
  )
  invisible(NULL)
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
#'   columns `lon`, `lat`, `polity_code`, `rainfed_ha`.
#' @param grid_aez Tibble of `lon`, `lat`, `lgp` (length of growing period in
#'   days), `thermal` (GAEZ thermal-climate class). If `NULL`, the `grid-aez`
#'   pin is read via [whep_read_file()] (built by `data-raw/grid_aez.R`).
#' @param propensity Tibble of `item_cbs_code`, `zone`, `fallow_propensity`. If
#'   `NULL`, the packaged `fallow_propensity.csv` is used.
#'
#' @return A tibble with `polity_code`, `item_cbs_code`, `weight`.
#'
#' @export
#'
#' @examples
#' gridded_crops <- tibble::tribble(
#'   ~lon, ~lat, ~polity_code, ~item_cbs_code, ~rainfed_ha,
#'   0.25, 50.25, "ARM-1991-2025", 2511L, 500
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

  aez_zone <- .aez_zone(grid_aez[["lgp"]], grid_aez[["thermal"]])
  aez_keys <- grid_aez[c("lon", "lat")]
  prop_item <- as.integer(propensity[["item_cbs_code"]])
  prop_zone <- as.character(propensity[["zone"]])
  prop_p <- as.numeric(propensity[["fallow_propensity"]])
  prop_keys <- tibble::new_tibble(
    list(item_cbs_code = prop_item, zone = prop_zone),
    nrow = length(prop_item)
  )

  if (
    !vctrs::vec_duplicate_any(aez_keys) && !vctrs::vec_duplicate_any(prop_keys)
  ) {
    n_gc <- nrow(gridded_crops)
    if (n_gc == 0L) {
      empty <- tibble::tibble(
        polity_code = character(),
        item_cbs_code = integer(),
        weight = numeric()
      )
      return(whep_carry_access(empty, gridded_crops, grid_aez, propensity))
    }
    pol <- as.character(gridded_crops[["polity_code"]])
    item <- as.integer(gridded_crops[["item_cbs_code"]])
    rf <- .ext_na0(gridded_crops[["rainfed_ha"]])
    aez_idx <- if (nrow(aez_keys) > 0L) {
      vctrs::vec_match(gridded_crops[c("lon", "lat")], aez_keys)
    } else {
      rep.int(NA_integer_, n_gc)
    }
    zone <- aez_zone[aez_idx]
    .check_aez_joined(tibble::new_tibble(
      list(rainfed_ha = rf, zone = zone),
      nrow = n_gc
    ))
    rf_pos <- rf > 0
    unclass <- is.na(zone) & rf_pos
    if (any(unclass)) {
      assumed_ha <- sum(gridded_crops[["rainfed_ha"]][unclass])
      share <- assumed_ha / sum(rf)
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
    zone[is.na(zone)] <- "subhumid"
    p_val <- .fep_lookup_2key(zone, item, prop_zone, prop_item, prop_p)
    p_val[is.na(p_val)] <- 0
    w <- rf * p_val
    key_tbl <- tibble::new_tibble(
      list(polity_code = pol, item_cbs_code = item),
      nrow = n_gc
    )
    gid <- vctrs::vec_group_id(key_tbl)
    n_u <- attr(gid, "n")
    first_idx <- match(seq_len(n_u), gid)
    w_agg <- as.numeric(rowsum.default(w, gid, reorder = FALSE))
    pos_w <- w_agg > 0
    n_out <- sum(pos_w)
    out <- tibble::new_tibble(
      list(
        polity_code = pol[first_idx[pos_w]],
        item_cbs_code = item[first_idx[pos_w]],
        weight = w_agg[pos_w]
      ),
      nrow = n_out
    )
    return(whep_carry_access(out, gridded_crops, grid_aez, propensity))
  }

  aez <- tibble::new_tibble(
    list(lon = grid_aez[["lon"]], lat = grid_aez[["lat"]], zone = aez_zone),
    nrow = nrow(grid_aez)
  )
  prop <- tibble::new_tibble(
    list(item_cbs_code = prop_item, zone = prop_zone, p = prop_p),
    nrow = length(prop_item)
  )

  # Weighting area is rainfed crop area (irrigated land is continuously cropped,
  # so it does not contribute to rotational fallow).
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
    empty <- tibble::tibble(
      polity_code = character(),
      item_cbs_code = integer(),
      weight = numeric()
    )
    return(whep_carry_access(empty, gridded_crops, grid_aez, propensity))
  }
  keys <- paste(scored$polity_code, scored$item_cbs_code, sep = "\r")
  agg <- rowsum(matrix(scored$w, ncol = 1L), group = keys, reorder = FALSE)
  parts <- strsplit(rownames(agg), "\r", fixed = TRUE)
  out <- tibble::tibble(
    polity_code = vapply(parts, `[[`, character(1L), 1L),
    item_cbs_code = as.integer(vapply(parts, `[[`, character(1L), 2L)),
    weight = as.numeric(agg[, 1L])
  ) |>
    dplyr::filter(.data$weight > 0)
  whep_carry_access(out, gridded_crops, grid_aez, propensity)
}

# An AEZ grid on another lattice from the crops -- offset centres, rounded
# coordinates -- classifies no crop cell. Every cell then took the assumed zone
# below, every crop still got a positive weight and the fallow it distributes
# still summed to the national total, so nothing could see that no climate had
# been read (whep#1034). Judged on rainfed area, the only area that is weighted.
.check_aez_joined <- function(joined) {
  rf <- .ext_na0(joined[["rainfed_ha"]])
  rf_pos <- rf > 0
  if (!any(rf_pos)) {
    return(joined)
  }
  check_inputs_supplied(
    tibble::new_tibble(
      list(zone_classified = as.numeric(!is.na(joined[["zone"]][rf_pos]))),
      nrow = sum(rf_pos)
    ),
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
  n <- length(lgp)
  out <- rep.int(NA_character_, n)
  ok <- !is.na(lgp)
  if (!any(ok)) {
    return(out)
  }
  tropical <- !is.na(thermal) & thermal %in% 1:5
  z <- rep.int("humid", n)
  z[ok & lgp < 270] <- "subhumid"
  z[ok & lgp < 180] <- "semiarid"
  z[ok & lgp < 90] <- "arid"
  z[ok & tropical & lgp >= 180] <- "tropical_humid"
  out[ok] <- z[ok]
  out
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
  it <- whep::items_full
  grp <- it[["group"]]
  as.integer(unique(it[["item_cbs_code"]][!is.na(grp) & grp == "Grass"]))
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
  primary_prod <- .ensure_polity_key(primary_prod)
  units <- primary_prod[["unit"]]
  items <- primary_prod[["item_cbs_code"]]
  keep <- !is.na(units) &
    units == "ha" &
    !is.na(items) &
    !(items %in% grass_items)
  if (!any(keep)) {
    empty <- tibble::tibble(
      year = primary_prod[["year"]][0L],
      polity_code = primary_prod[["polity_code"]][0L],
      item_cbs_code = items[0L],
      harvested_ha = numeric()
    )
    return(whep_carry_access(empty, primary_prod))
  }
  dt <- data.table::data.table(
    year = primary_prod[["year"]][keep],
    polity_code = primary_prod[["polity_code"]][keep],
    item_cbs_code = items[keep],
    value = primary_prod[["value"]][keep]
  )
  out <- dt[,
    .(harvested_ha = sum(value, na.rm = TRUE)),
    by = c("year", "polity_code", "item_cbs_code")
  ]
  whep_carry_access(
    tibble::new_tibble(as.list(out), nrow = nrow(out)),
    primary_prod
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

# Normalise and aggregate CROPGRIDS pin rows by (polity_code, item_cbs_code) for
# polity-native pins, or by (area_code, item_cbs_code) for frozen Boundary-1
# FAOSTAT pins. Under Policy 2 unfolded buckets, every raw FAOSTAT area keeps
# its own code and stays separate (e.g. Sudan 276 and South Sudan 277).
.cropgrids_to_polity_area <- function(cropgrids) {
  is_pol <- is.data.frame(cropgrids) &&
    (rlang::has_name(cropgrids, "polity_code") ||
      rlang::has_name(cropgrids, "reporting_polity_code"))
  if (is_pol) {
    cropgrids <- .ensure_polity_key(cropgrids, year_col = NULL)
  }
  key_col <- if (is_pol) "polity_code" else "area_code"
  .check_required_cols(
    cropgrids,
    c(key_col, "item_cbs_code", "physical_ha", "harvested_ha"),
    "cropgrids"
  )
  key_vals <- if (is_pol) {
    as.character(cropgrids[[key_col]])
  } else {
    as.integer(cropgrids[[key_col]])
  }
  dt <- data.table::data.table(
    item_cbs_code = as.integer(cropgrids$item_cbs_code),
    physical_ha = as.numeric(cropgrids$physical_ha),
    harvested_ha = as.numeric(cropgrids$harvested_ha)
  )
  dt[, (key_col) := key_vals]
  grp_cols <- c(key_col, "item_cbs_code")
  out <- dt[,
    .(
      physical_ha = sum(physical_ha, na.rm = TRUE),
      harvested_ha = sum(harvested_ha, na.rm = TRUE)
    ),
    by = grp_cols
  ]
  data.table::setorderv(out, grp_cols)
  tibble::as_tibble(out)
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
  harv <- .ext_na0(gridded_crops[["rainfed_ha"]]) +
    .ext_na0(gridded_crops[["irrigated_ha"]])
  keep <- harv > 0
  if (!any(keep)) {
    return(data.table::data.table(
      lon = gridded_crops[["lon"]][0L],
      lat = gridded_crops[["lat"]][0L],
      year = gridded_crops[["year"]][0L],
      polity_code = gridded_crops[["polity_code"]][0L],
      item_prod_code = gridded_crops[["item_prod_code"]][0L],
      physical_ha = numeric()
    ))
  }
  lon_k <- gridded_crops[["lon"]][keep]
  lat_k <- gridded_crops[["lat"]][keep]
  yr_k <- gridded_crops[["year"]][keep]
  pol_k <- gridded_crops[["polity_code"]][keep]
  item_k <- gridded_crops[["item_prod_code"]][keep]
  harv_k <- harv[keep]
  n_k <- length(harv_k)

  cell_keys <- tibble::new_tibble(
    list(lon = lon_k, lat = lat_k, year = yr_k),
    nrow = n_k
  )
  gid <- vctrs::vec_group_id(cell_keys)
  cell_sums <- as.numeric(rowsum.default(harv_k, gid, reorder = FALSE))
  cell_harv <- cell_sums[gid]

  cl_keys <- gridded_cropland[c("lon", "lat", "year")]
  if (!vctrs::vec_duplicate_any(cl_keys)) {
    cl_idx <- if (nrow(cl_keys) > 0L) {
      vctrs::vec_match(cell_keys, cl_keys)
    } else {
      rep.int(NA_integer_, n_k)
    }
    cl_ha <- as.numeric(gridded_cropland[["cropland_ha"]][cl_idx])
    miss_cl <- is.na(cl_ha) | cl_ha <= 0
    cl_ha[miss_cl] <- cell_harv[miss_cl]
    phys <- ifelse(cell_harv > 0, cl_ha * harv_k / cell_harv, 0)
    return(data.table::data.table(
      lon = lon_k,
      lat = lat_k,
      year = yr_k,
      polity_code = pol_k,
      item_prod_code = item_k,
      physical_ha = phys
    ))
  }

  crops <- data.table::data.table(
    lon = lon_k,
    lat = lat_k,
    year = yr_k,
    polity_code = pol_k,
    item_prod_code = item_k,
    harvested_ha = harv_k,
    cell_harv_total = cell_harv
  )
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
  join_cols <- intersect(c("lon", "lat", "year"), names(multicropping))
  mc_keys <- multicropping[join_cols]
  if (!vctrs::vec_duplicate_any(mc_keys)) {
    n_c <- nrow(gridded_crops)
    idx <- if (nrow(mc_keys) > 0L && n_c > 0L) {
      vctrs::vec_match(gridded_crops[join_cols], mc_keys)
    } else {
      rep.int(NA_integer_, n_c)
    }
    mc_rf <- data.table::fcoalesce(
      as.numeric(multicropping[["mc_rainfed"]][idx]),
      1
    )
    mc_ir <- data.table::fcoalesce(
      as.numeric(multicropping[["mc_irrigated"]][idx]),
      1
    )
    phys <- .ext_na0(gridded_crops[["rainfed_ha"]]) /
      pmax(mc_rf, 1) +
      .ext_na0(gridded_crops[["irrigated_ha"]]) / pmax(mc_ir, 1)
    return(data.table::data.table(
      lon = gridded_crops[["lon"]],
      lat = gridded_crops[["lat"]],
      year = gridded_crops[["year"]],
      polity_code = gridded_crops[["polity_code"]],
      item_prod_code = gridded_crops[["item_prod_code"]],
      physical_ha = phys
    ))
  }
  crops <- data.table::as.data.table(gridded_crops)
  mc <- data.table::as.data.table(multicropping)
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
  cw_prod <- .as_integer_quiet(items_prod_full[["item_prod_code"]])
  cw_cbs <- .as_integer_quiet(items_prod_full[["item_cbs_code"]])
  cw_ok <- !is.na(cw_prod) & !is.na(cw_cbs)
  cw_tbl <- vctrs::vec_unique(tibble::new_tibble(
    list(item_prod_code = cw_prod[cw_ok], item_cbs_code = cw_cbs[cw_ok]),
    nrow = sum(cw_ok)
  ))
  cw_p <- cw_tbl[["item_prod_code"]]
  cw_c <- cw_tbl[["item_cbs_code"]]

  if (!anyDuplicated(cw_p)) {
    phys_ha <- as.numeric(physical[["physical_ha"]])
    cbs <- cw_c[match(as.integer(physical[["item_prod_code"]]), cw_p)]
    unmapped <- sum(phys_ha[is.na(cbs)], na.rm = TRUE)
    total <- sum(phys_ha, na.rm = TRUE)
    if (unmapped > 0 && total > 0) {
      pct <- round(100 * unmapped / total, 2)
      cli::cli_warn(c(
        "!" = "Dropping {pct}% of physical crop land with no
          {.field item_cbs_code} mapping.",
        "i" = "Add the missing {.field item_prod_code}s to
          {.arg items_prod_full}."
      ))
    }
    keep <- !is.na(cbs) & !(cbs %in% .grass_item_cbs())
    if (!any(keep)) {
      return(tibble::tibble(
        year = integer(),
        polity_code = character(),
        item_cbs_code = integer(),
        impact_u = numeric()
      ))
    }
    dt <- data.table::data.table(
      year = as.integer(physical[["year"]][keep]),
      polity_code = as.character(physical[["polity_code"]][keep]),
      item_cbs_code = cbs[keep],
      physical_ha = phys_ha[keep]
    )
  } else {
    dt <- data.table::as.data.table(physical)
    dt[, item_prod_code := as.integer(item_prod_code)]
    dt <- data.table::as.data.table(cw_tbl)[dt, on = "item_prod_code"]
    .warn_unmapped_crop_land(dt)
    # Keep the crop land extension crop-only, like the other crop-land methods
    # (grassland is the separate grass extension; see .grass_item_cbs()).
    dt <- dt[!is.na(item_cbs_code) & !item_cbs_code %in% .grass_item_cbs()]
    if (nrow(dt) == 0L) {
      return(tibble::tibble(
        year = integer(),
        polity_code = character(),
        item_cbs_code = integer(),
        impact_u = numeric()
      ))
    }
    dt[,
      `:=`(
        year = as.integer(year),
        polity_code = as.character(polity_code),
        item_cbs_code = as.integer(item_cbs_code)
      )
    ]
  }

  out <- dt[,
    .(impact_u = sum(physical_ha, na.rm = TRUE)),
    by = c("year", "polity_code", "item_cbs_code")
  ]
  out <- out[impact_u > 0]
  data.table::setorderv(out, c("year", "polity_code", "item_cbs_code"))
  tibble::new_tibble(as.list(out), nrow = nrow(out))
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
  .check_required_cols(
    gridded_crops,
    c(
      "lon",
      "lat",
      "year",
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
