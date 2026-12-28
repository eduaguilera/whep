#' Assemble soil carbon inputs per cell, crop and year.
#'
#' @description
#' Builds the carbon returned to soil from crop residues, crop roots, weeds and
#' applied manure, as the carbon-input layer the soil-organic-carbon turnover
#' models ([calculate_soc_dynamics()]) consume. Soil-returned residue carbon
#' (residue net of the fraction removed for feed, fuel and burning), root carbon
#' and weed (spontaneous-grass) carbon come from
#' [calculate_npp_carbon_nitrogen()] (per polity, crop and year); manure carbon
#' comes from [build_livestock_nutrient_flows()]'s `applied` stream. The four
#' component carbon masses are converted to megagrams of carbon (1 tonne =
#' 1 Mg), gridded to cells in proportion to each crop's harvested area, and
#' divided by the cell-crop area to give Mg C per hectare per year. A
#' carbon-weighted humification fraction is computed per cell-year from
#' [residue_humification], with the weed carbon humified at the weed
#' (spontaneous-grass) coefficient.
#'
#' The weed stream is structurally present but ZERO on the default path: the
#' turnkey chain runs [calculate_crop_npp()] and
#' [calculate_npp_carbon_nitrogen()] without [calculate_crop_npp_components()],
#' which is the only producer of `weed_ag_dm_t`, so weed carbon is zero for
#' every crop, polity and year unless `data$npp` is supplied from a chain that
#' includes it. Whether to wire it into the default path is open (whep#806);
#' until then the zero is reported rather than passed off as computed.
#'
#' At `"polity"` resolution the component carbon masses are summed back to
#' `(polity_code, item_prod_code, year)` (or legacy `area_code`) and the
#' per-hectare values and humified fraction re-derived from the polity totals.
#'
#' @param resolution `"grid"` (default, per cell) or `"polity"` (aggregated to
#'   the polity key).
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   (default) keeps every year the inputs cover. Threaded into the default NPP
#'   and manure readers so they slice to the requested years; ignored for inputs
#'   supplied via `data`.
#' @param data Optional named list of pre-loaded inputs, each falling back to
#'   its reader when absent: `npp` (soil-returned residue, root and weed carbon
#'   per `polity_code` (or Boundary-1 `area_code`), `item_prod_code`, `year`,
#'   columns `residue_soil_c_t`, `root_c_t` and `weed_npp_c_t`, tonnes C);
#'   `manure` (the `applied` tibble of [build_livestock_nutrient_flows()], with
#'   `crop` either an existing `item_prod_code` or an `item_prod` name from
#'   [items_prod_full] (matched case-insensitively), and `territory` a
#'   `polity_code` or legacy stringified `area_code` -- an `iso3c` literal is
#'   still resolved but deprecated, see [estimate_n_excretion()]);
#'   `country_grid`, the polycell support resolved to one row per cell and
#'   polity (`lon`, `lat`, `polity_code` or legacy `area_code`,
#'   `cell_area_frac`, the polycell's share of the cell's land), refused when a
#'   cell-polity group is duplicated or `NA` (DA-23);
#'   `crop_patterns` (the static per-cell `crop_area_ha` layer, read only
#'   under `method_crop_weights = "static"`); `gridded_crops` (the crop-level
#'   [build_gridded_landuse()] output on the same `country_grid` support,
#'   `lon`, `lat`, `polity_code` or legacy `area_code`, `item_prod_code`,
#'   `year`, `rainfed_ha`, `irrigated_ha`, read only under `"spatialized"` and
#'   built from the pinned spatialization inputs when absent); `harvested_area`
#'   (the FAOSTAT national harvested area per polity, `item_prod_code`, `year`
#'   in a `faostat_area_ha` column, used to renormalize each polity-crop-year's
#'   spatialized cell area to the national total so per-hectare densities are
#'   the national density and carbon mass is conserved; defaults to the same
#'   `get_primary_production()` table the NPP reader uses, and is skipped when a
#'   hand-supplied `npp` keeps the pipeline offline unless supplied here);
#'   `residue_humification` (defaults to [residue_humification]);
#'   `fodder_patterns` (only read under
#'   `method_unspatialized = "fodder_pattern"`: per-cell fodder crop area in
#'   the `crop_patterns` schema, defaulting to the pooled Monfreda et al.
#'   (2008) forage layer from the `spatialize-fodder-patterns` pin, or rebuilt
#'   from the rasters under `WHEP_MONFREDA_DIR` when that is set).
#' @param method_unspatialized What happens to a polity-crop whose crop has no
#'   hectares in the (time-invariant) `crop_patterns` layer.
#'   `"fodder_pattern"` (default) first places the fodder crops (FAOSTAT items
#'   636-649, 651 and 655) on the pooled 16 forage layers of Monfreda,
#'   Ramankutty and Foley (2008, \doi{10.1029/2007GB002947}), which the
#'   crop-pattern pin omits, gridded exactly as a crop-pattern crop is. The
#'   layers are pooled because the per-item ones follow the circa-2000
#'   reporting vocabulary, not where each item is grown later. Whatever the
#'   layer still cannot place is reallocated as under `"reallocate"`. The layer
#'   is read from the `spatialize-fodder-patterns` pin (built by
#'   `inst/scripts/prepare_fodder_patterns.R`); setting `WHEP_MONFREDA_DIR` to
#'   the `HarvestedAreaYield175Crops_Geotiff` folder of the Monfreda archive
#'   (`inst/scripts/download/download_monfreda.R`) rebuilds it from the
#'   rasters instead, and `data$fodder_patterns` replaces it. It aborts rather
#'   than falling back to uniform reallocation when the layer is empty or a
#'   set `WHEP_MONFREDA_DIR` is wrong. The layer codes are matched on the layer
#'   names, as the archive's metadata gives no FAO name for them (assumed,
#'   unverified against a Monfreda table). At 2010 it moves 83.6 Mt C between
#'   cells relative to `"reallocate"`, with polity totals unchanged.
#'   `"reallocate"` spreads that carbon over the polity's crop-pattern cropland
#'   cells in proportion to each cell's total cropland area, and puts it on the
#'   crop's FAOSTAT national harvested area, so the polity's gridded carbon
#'   mass equals its national mass; this is the rule the sibling nitrogen
#'   spatialization already applies to the same gap
#'   ([spatialize_country_n_to_crops()]), and was the default before whep#1118.
#'   `"drop"` discards it, which is what the package did before and what a
#'   caller who prefers a hole to a smear should ask for. Either way the mass
#'   and the affected crops are reported,
#'   and the choice is recorded in `method_unspatialized`. Reallocation needs a
#'   national area to put the carbon on, so a polity-crop with no
#'   `harvested_area` row -- and a polity with no cell at all in the support,
#'   which no rule here can reach (see whep#1002) -- is dropped under all
#'   three methods, reported separately. Under either `method_crop_weights`,
#'   the fodder layer only fills the polity-crops that year's crop weights do
#'   not place, and the 83.6 Mt C figure above was measured on the static
#'   weights.
#' @param method_crop_weights Where each crop's within-polity cell weights
#'   come from. `"spatialized"` (default) takes them from the spatialization
#'   engine's crop-level output, [build_gridded_landuse()] run on the pinned
#'   spatialization inputs and the same cell support, year by year: the
#'   crop's placement follows that year's cropland, its irrigated share and
#'   the engine's per-cell capacity ceiling, so the carbon lands where the
#'   gridded land use puts the crop. `data$gridded_crops` supplies that output
#'   pre-built. `"static"` uses the time-invariant `crop_patterns` layer
#'   (`harvest_fraction` times each cell's cropland averaged over every year
#'   of the gridded-cropland pin), one map for every year, which is what the
#'   package did before (whep#1002). Measured on the pins, the L1 distance
#'   between the two cell-share vectors of a polity-crop (0 = same placement,
#'   2 = disjoint) has an area-weighted mean of 0.30 in 1961, 0.44 in 2010 and
#'   0.47 in 2020. Polity totals are the same under both; only where the
#'   carbon sits moves. Recorded in `method_crop_weights`.
#' @param method_manure_placement Where the cropland manure carbon is put.
#'   `"livestock"` (default) places it where the animals are, the grain the
#'   gridded nitrogen balance uses for the same manure (whep#1300): the feed
#'   intake is spread to cells by gridded livestock heads on `country_grid`
#'   (the local grain of [build_feed_intake_local()]), and
#'   [build_livestock_nutrient_flows()] runs at `"subnational"` with
#'   `disposal_method = "polity_room"`, so each cell's collected manure goes to
#'   that cell's crops up to the 170 kg N/ha EU Nitrates Directive (91/676/EEC)
#'   ceiling, the excess is trucked to neighbouring cells with room, and any
#'   post-transport residual fills remaining cropland room elsewhere in the same
#'   polity before any true polity-wide surplus is spread over the polity's
#'   cropland in proportion to cropland area (preventing extreme per-hectare
#'   blow-ups on trace-cropland cells while conserving polity manure mass). Its
#'   crop layer is that year's cell-crop area, the hectares the carbon is
#'   divided by. Manure with no crop -- trucked in, or spread across the polity
#'   -- is spread over its cell's crops by area, as the nitrogen balance
#'   spreads it, and manure on a cell with no crop over its polity's
#'   cropland; only a polity with no cropland cell loses it, with a warning.
#'   Measured at 2010, it places 322.1 Tg C of cropland manure where
#'   `"crop_area"` places 346.9 Tg C, because the cell-grain intake caps
#'   grazing at each cell's grass; 41.5% of the manure carbon sits on a
#'   different cell.
#'   `"crop_area"` allocates the polity's manure to its crops by harvested
#'   area and fans each polity-crop out to cells by crop area, as residue and
#'   roots are, which is what the package did before (whep#1307); it drops
#'   the over-cap manure the national allocation leaves with no crop
#'   (whep#805). A supplied
#'   `data$manure` must be keyed on cells (`sub_territory` a `"lon_lat"` cell
#'   id) under `"livestock"`; a national stream aborts. Recorded in
#'   `method_manure_placement`.
#' @param residue_anchor How the turnkey NPP reader prices sugar cane (`156`)
#'   and oil palm fruit (`254`) residues. `"ensemble"` (default) keeps the
#'   existing `calculate_crop_npp()` ensemble unchanged. `"cbs_anchored"`
#'   prices both crops with the commodity-balance field-measurement anchors of
#'   [get_primary_residues()] (Hassuani, da Silva & Neves 2005, 0.14 t DM per
#'   t fresh sugar cane stalk; Agensi Inovasi Malaysia 2013, 60 Mt DM /
#'   83.09 Mt fresh oil palm fruit bunches; whep#1653), reducing global
#'   cropland soil-returned residue carbon by 20.1 Tg C (2010) and 31.6 Tg C
#'   (2020), root carbon by 12.5 Tg C (2010) and 19.8 Tg C (2020), and
#'   soil-returned residue plus root nitrogen by 0.56 Tg N (2010) and 0.89 Tg N
#'   (2020). Passing `"cbs_anchored"` alongside a pre-computed `data$npp`
#'   aborts rather than silently ignoring the argument. Recorded in
#'   `method_residue_anchor` (`"supplied"` when `data$npp` is supplied).
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#'
#' @return A tibble keyed by `(lon, lat, polity_code, item_prod_code, year)`
#'   at `"grid"` resolution (or `(polity_code, item_prod_code, year)` at
#'   `"polity"`, or legacy `area_code` when legacy inputs are supplied), with
#'   `residue_c_mgc_ha_yr`, `root_c_mgc_ha_yr`,
#'   `weed_c_mgc_ha_yr`, `manure_c_mgc_ha_yr`, `total_c_input_mgc_ha_yr`,
#'   `input_cn` (the C:N of the components whose nitrogen is known),
#'   `input_n_mgn_ha_yr` (their nitrogen, Mg N per hectare per year, so
#'   `input_cn` times it is their carbon), `residue_n_mgn_ha_yr` and
#'   `root_n_mgn_ha_yr` (the soil-returned residue and root nitrogen within
#'   it, `NA` where unknown), `humified_fraction`, `method_c_input`,
#'   `method_unspatialized`, `method_crop_weights`, `method_manure_placement`,
#'   `method_residue_anchor` and
#'   `crop_area_ha` -- the crop's area at that grain on the basis the
#'   densities are computed on: the FAOSTAT-renormalised cell area where a
#'   national harvested area was supplied, the spatialized area otherwise, so
#'   a consumer can recover the carbon mass without re-deriving it -- plus the
#'   polity columns below.
#'
#' @inheritSection whep_polity_columns Polity columns
#'
#' @export
#'
#' @examples
#' build_soil_carbon_inputs(example = TRUE)
build_soil_carbon_inputs <- function(
  resolution = c("grid", "polity"),
  data = list(),
  years = NULL,
  method_unspatialized = c("fodder_pattern", "reallocate", "drop"),
  method_crop_weights = c("spatialized", "static"),
  method_manure_placement = c("livestock", "crop_area"),
  residue_anchor = c("ensemble", "cbs_anchored"),
  example = FALSE
) {
  resolution <- rlang::arg_match(resolution)
  method_unspatialized <- rlang::arg_match(method_unspatialized)
  method_crop_weights <- rlang::arg_match(method_crop_weights)
  method_manure_placement <- rlang::arg_match(method_manure_placement)
  residue_anchor <- rlang::arg_match(residue_anchor)
  if (isTRUE(example)) {
    return(.example_soil_carbon_inputs())
  }
  .sci_check_weight_layers(data, method_crop_weights)
  .sci_check_residue_anchor(data, residue_anchor)
  out <- .sci_build(
    resolution,
    data,
    years,
    method = method_unspatialized,
    weights = method_crop_weights,
    manure = method_manure_placement,
    residue_anchor = residue_anchor
  )
  out <- .attach_polity_label_meta(out)
  .scip_carry_list(out, data)
}

# The gridded carbon inputs WITHOUT the reporting polity columns.
#
# build_carbon_inputs() collapses this table by ~42x (a 40-year span is 5.0e7
# rows before .ci_cropland_class() and 1.2e6 after) and then adds the reporting
# polity columns to its own output. Attaching them here first costs +20.4 GB and
# 20 s on that 5.0e7-row intermediate -- two of the four are character columns --
# and .ci_cropland_class() then discards all four. So the internal caller takes
# this, and only the exported wrapper above pays for the columns (#624).
.sci_build <- function(
  resolution,
  data,
  years,
  reduce = NULL,
  method = "fodder_pattern",
  weights = "spatialized",
  manure = "livestock",
  residue_anchor = "ensemble"
) {
  .crop_alloc_check_years(years)
  d <- .sci_resolve_inputs(data, years, weights, method, manure, residue_anchor)
  components <- .sci_assemble_components(d$npp, d$manure)
  out <- .sci_grid_and_finalise(components, d, resolution, reduce, method)
  .scip_carry_list(out, c(d, list(d$cell_manure$manure)))
}

# Private helpers ----

# A static `crop_patterns` handed in under `"spatialized"` would otherwise be
# ignored while the engine inputs are read from the pins in its place, so the
# caller would get a different geography from the one they supplied without
# being told. Here `crop_patterns` has no other use, so it is refused; in
# build_carbon_inputs() it can also feed `density_basis = "static"`, which is
# why this check sits on this entry point only.
.sci_check_weight_layers <- function(data, method_crop_weights) {
  if (
    method_crop_weights == "spatialized" &&
      !is.null(data$crop_patterns) &&
      is.null(data$gridded_crops)
  ) {
    cli::cli_abort(
      c(
        "{.code data$crop_patterns} is the static weight layer, which
         {.code method_crop_weights = 'spatialized'} does not read.",
        i = "Pass {.code method_crop_weights = 'static'} to weight by it, or
             supply {.code data$gridded_crops} instead."
      ),
      class = "whep_sci_weight_layer_mismatch"
    )
  }
  invisible(NULL)
}

.sci_check_residue_anchor <- function(data, residue_anchor) {
  if (!identical(residue_anchor, "ensemble") && !is.null(data$npp)) {
    cli::cli_abort(
      c(
        "{.code data$npp} is pre-computed and ignores
         {.arg residue_anchor} = {.val {residue_anchor}}.",
        i = "Omit {.code data$npp} to build NPP with
             {.code residue_anchor = 'cbs_anchored'}, or pre-compute
             {.code data$npp} with that anchor."
      ),
      class = "whep_sci_residue_anchor_conflict"
    )
  }
  invisible(NULL)
}

# Spatialize and aggregate ONE YEAR AT A TIME, then bind.
#
# Under "static" the spatial weights are time-invariant (crop_patterns has no
# year) and are built once; under "spatialized" each year's weights come from
# that year's engine run, built inside the loop so only one year of the
# ~1.9e6-row engine output is ever held. Joining every requested year at once
# inflates the intermediate by the number of years for no benefit: 2.25e6 cell-crop weights x 3 input types x 123 years is 8.3e8
# rows, ~49 GB of payload, and dplyr's copies through the join took a 1901-2023
# run to 89 GB before the kernel killed it (#624). The crop dimension only
# collapses later in .ci_cropland_class(), so chunking the join alone would not
# help -- .sci_finalise() has to be inside the loop too, which is why this wraps
# both.
#
# Output is unchanged: `year` is one of the .sci_finalise() grouping keys, so
# grouping within a year gives exactly what grouping across years gave, and the
# weights each year sees are identical.
.sci_grid_and_finalise <- function(
  components,
  d,
  resolution,
  reduce = NULL,
  method = "fodder_pattern"
) {
  is_dynamic <- isTRUE(d$year_aware_support) ||
    (!is.null(d$country_grid) && .country_grid_is_dynamic(d$country_grid))
  static <- if (!is_dynamic && d$method_crop_weights == "static") {
    .scip_index_weights(
      .sci_support_weights(
        .sci_grid_weights(d$country_grid, d$crop_patterns),
        method,
        d
      )
    )
  }
  if (!is_dynamic && is.null(static) && method == "fodder_pattern") {
    d$fodder_grid <- .sci_fodder_grid_weights(d$country_grid, d$fodder_patterns)
  }
  faostat <- .sci_faostat_area(d$harvested_area)
  faostat_by_year <- if (!is.null(faostat)) .scip_split_by_year(faostat)
  crops_by_year <- if (
    d$method_crop_weights != "static" && !is.null(d$gridded_crops)
  ) {
    .scip_split_by_year(d$gridded_crops)
  }
  cell_manure_by_year <- if (
    d$manure_placement == "livestock" && !is.null(d$cell_manure$manure)
  ) {
    .scip_split_by_year(d$cell_manure$manure)
  }
  hum_lookup <- .sci_humification_lookup(d$residue_humification)
  can_polity_shortcut <- identical(resolution, "polity") &&
    d$manure_placement != "livestock" &&
    is.null(reduce)
  static_pol <- if (can_polity_shortcut && !is.null(static)) {
    .scip_index_weights(.scip_polity_weights(static, 0L))
  }
  reduce_takes_layer <- !is.null(reduce) &&
    "year_layer" %in% names(formals(reduce))

  wide_all <- .scip_components_wide(components)
  wide_by_year <- .scip_split_by_year(wide_all)
  by_year <- .scip_split_by_year(components)
  comp_years <- as.integer(names(by_year))
  man_years <- if (
    d$manure_placement == "livestock" &&
      !is.null(d$cell_manure$manure) &&
      nrow(d$cell_manure$manure) > 0L
  ) {
    cm <- d$cell_manure$manure
    is_crop <- !is.na(cm$land_use) & cm$land_use == "Cropland"
    unique(as.integer(cm$year[is_crop]))
  } else {
    integer(0L)
  }
  all_years <- sort(unique(c(comp_years, man_years)))
  parts <- lapply(all_years, function(yr) {
    yr_key <- as.character(yr)
    chunk <- by_year[[yr_key]] %||% components[0L, , drop = FALSE]
    yr_ha <- if (!is.null(faostat_by_year)) faostat_by_year[[yr_key]]
    wide_chunk <- wide_by_year[[yr_key]] %||% wide_all[0L, , drop = FALSE]
    d_yr <- d
    if (!is.null(cell_manure_by_year)) {
      d_yr$cell_manure$manure <- cell_manure_by_year[[yr_key]] %||%
        d$cell_manure$manure[0L, ]
    }
    if (is_dynamic) {
      d_yr$country_grid <- .sci_grid_for_year(d_yr, yr, chunk, yr_ha)
      d_yr$fodder_grid <- NULL
    }
    if (!is.null(yr_ha) && nrow(yr_ha) > 0L) {
      d_yr$harvested_area <- yr_ha
    }
    year_layer <- if (d_yr$method_crop_weights != "static") {
      if (!is.null(crops_by_year)) {
        crops_by_year[[yr_key]] %||% d_yr$gridded_crops[0L, ]
      } else {
        .sci_year_layer(d_yr, yr)
      }
    }
    w <- if (!is.null(static)) {
      static
    } else if (d_yr$method_crop_weights == "static") {
      .scip_year_support_weights(
        .sci_grid_weights(d_yr$country_grid, d_yr$crop_patterns),
        method,
        d_yr,
        wide_chunk
      )
    } else {
      .scip_year_support_weights(
        .sci_year_weights(d_yr, chunk, year_layer, yr = yr),
        method,
        d_yr,
        wide_chunk
      )
    }
    manure <- .sci_year_cell_manure(yr, d_yr, w$weights_dt %||% w$weights)
    w_grid <- if (can_polity_shortcut) {
      static_pol %||% .scip_index_weights(.scip_polity_weights(w, yr))
    } else {
      w
    }
    gridded_base <- .sci_grid_chunk(
      wide_chunk,
      w_grid$weights_dt %||% w_grid$weights,
      w_grid$fallback,
      yr_ha
    )
    gridded <- .scip_finalise_wide(
      gridded_base,
      manure$rows,
      resolution,
      hum_lookup,
      method,
      d_yr$method_crop_weights,
      d_yr$manure_placement,
      d_yr$method_residue_anchor,
      stamp_methods = !is.null(reduce)
    )
    collapsed <- if (is.null(reduce)) {
      gridded
    } else if (reduce_takes_layer) {
      reduce(gridded, year_layer)
    } else {
      reduce(gridded)
    }
    list(
      gridded = collapsed,
      lost = .sci_classify_unspatialized(chunk, w, yr_ha),
      fodder = .sci_fodder_placed(chunk, w$added),
      manure = manure[c("over_cap", "reallocated", "dropped")]
    )
  })
  .sci_report_cell_manure(purrr::map(parts, "manure"))
  .sci_inform_fodder_placed(dplyr::bind_rows(purrr::map(parts, "fodder")))
  .sci_warn_unspatialized(
    dplyr::bind_rows(purrr::map(parts, "lost")),
    method
  )
  gridded_parts <- purrr::map(parts, "gridded")
  rm(parts)
  if (length(gridded_parts) == 0L && is.null(reduce)) {
    return(.scip_empty_output(resolution))
  }
  if (is.null(reduce)) {
    if (length(gridded_parts) == 1L) {
      lst <- .subset(gridded_parts[[1L]], seq_along(gridded_parts[[1L]]))
      n_out <- nrow(gridded_parts[[1L]])
      rm(gridded_parts)
    } else {
      out <- data.table::rbindlist(
        gridded_parts,
        use.names = FALSE,
        fill = FALSE
      )
      rm(gridded_parts)
      n_out <- nrow(out)
      lst <- .subset(out, seq_along(out))
      rm(out)
    }
    lst$method_c_input <- rep("humified_weighted", n_out)
    lst$method_unspatialized <- rep(method, n_out)
    lst$method_crop_weights <- rep(d$method_crop_weights, n_out)
    lst$method_manure_placement <- rep(d$manure_placement, n_out)
    lst$method_residue_anchor <- rep(d$method_residue_anchor, n_out)
    return(tibble::new_tibble(lst, nrow = n_out))
  }
  out <- data.table::rbindlist(gridded_parts, use.names = TRUE, fill = TRUE)
  rm(gridded_parts)
  n_out <- nrow(out)
  lst <- .subset(out, seq_along(out))
  rm(out)
  tibble::new_tibble(lst, nrow = n_out)
}

# Resolve the cell support for one calendar year `yr`: year-aware polycell
# support on the turnkey path, interval-filtered on a dynamic caller grid, or
# stripped of a stale single-year snapshot label (e.g. `year = 2015`) when a
# static snapshot is handed in for a different year (whep#1812).
.sci_grid_for_year <- function(d, yr, chunk, yr_ha = NULL) {
  if (isTRUE(d$year_aware_support)) {
    prod_pols <- NULL
    prod_tbl <- d$cell_manure$intake_ctx$production
    if (
      is.data.frame(prod_tbl) &&
        rlang::has_name(prod_tbl, "polity_code") &&
        rlang::has_name(prod_tbl, "year")
    ) {
      prod_pols <- as.character(
        prod_tbl$polity_code[as.integer(prod_tbl$year) == yr]
      )
    }
    man_pols <- NULL
    if (nrow(chunk) == 0L) {
      man_tbl <- d$cell_manure$manure
      if (is.data.frame(man_tbl) && nrow(man_tbl) > 0L) {
        is_crop <- !is.na(man_tbl$land_use) & man_tbl$land_use == "Cropland"
        if (any(is_crop)) {
          man_pols <- .sci_manure_to_polity(man_tbl[is_crop, , drop = FALSE])
        }
      }
    }
    active <- unique(c(
      as.character(chunk$polity_code),
      if (!is.null(yr_ha)) as.character(yr_ha$polity_code),
      prod_pols,
      man_pols
    ))
    return(.carbon_year_support(
      d$raw_support,
      year = yr,
      active_polities = active
    ))
  }
  grid <- d$country_grid
  if (rlang::has_name(grid, "year")) {
    grid_years <- unique(as.integer(grid$year))
    if (length(grid_years) == 1L && grid_years != yr) {
      return(dplyr::select(grid, -"year"))
    }
  }
  .filter_country_grid_year(grid, yr)
}

.sci_support_weights <- function(weights, method, d) {
  fallback <- if (method != "drop") .sci_cropland_weights(weights)
  added <- NULL
  if (method == "fodder_pattern") {
    merged <- .sci_fodder_merge(
      weights,
      d$country_grid,
      d$fodder_patterns,
      fodder_grid = d$fodder_grid
    )
    weights <- merged$weights
    added <- merged$added
  }
  list(weights = weights, fallback = fallback, added = added)
}

.sci_year_layer <- function(d, yr) {
  layer <- d$gridded_crops %||%
    .sci_engine_crops(yr, d$country_grid, d$engine_inputs)
  dplyr::filter(layer, .data$year == yr)
}

.sci_year_weights <- function(d, chunk, layer = NULL, yr = NULL) {
  yr <- as.integer(yr %||% chunk$year[[1]])
  layer <- layer %||% .sci_year_layer(d, yr)
  weights <- .sci_spatialized_weights(layer)
  if (nrow(weights) == 0L) {
    cli::cli_abort(
      c(
        "The spatialized crop layer has no cells for {yr}.",
        i = "Supply {.code data$gridded_crops} covering {yr}, or use
             {.code method_crop_weights = 'static'}."
      ),
      class = "whep_sci_no_crop_cells"
    )
  }
  weights
}

# Engine output (rainfed + irrigated harvested area per cell, polycell and
# crop) to per-polity-crop cell shares. Keys are coerced and coordinates
# rounded exactly as .sci_cell_crop_area() treats the static layer, so the two
# methods join the components on the same keys.
.sci_spatialized_weights <- function(layer) {
  # Legacy `area_code` branch retained solely for unmigrated crop_allocation.R.
  if (
    !rlang::has_name(layer, "area_code") ||
      rlang::has_name(layer, "polity_code")
  ) {
    .crop_alloc_table_years(layer)
    layer <- .ensure_polity_key(layer)
    .check_columns(
      layer,
      c(
        "lon",
        "lat",
        "polity_code",
        "item_prod_code",
        "year",
        "rainfed_ha",
        "irrigated_ha"
      ),
      "gridded_crops"
    )
    if (nrow(layer) == 0L) {
      return(tibble::new_tibble(
        list(
          lon = numeric(0L),
          lat = numeric(0L),
          polity_code = character(0L),
          item_prod_code = character(0L),
          crop_area_ha = numeric(0L),
          area_weight = numeric(0L)
        ),
        nrow = 0L
      ))
    }
    dt <- data.table::setDT(list(
      lon = round(layer$lon, 2),
      lat = round(layer$lat, 2),
      polity_code = if (is.character(layer$polity_code)) {
        layer$polity_code
      } else {
        as.character(layer$polity_code)
      },
      item_prod_code = if (is.character(layer$item_prod_code)) {
        layer$item_prod_code
      } else {
        as.character(layer$item_prod_code)
      },
      crop_area_ha = layer$rainfed_ha + layer$irrigated_ha
    ))
    cell_cols <- c("lon", "lat", "polity_code", "item_prod_code")
    grp_cols <- c("polity_code", "item_prod_code")
    out <- dt[, .(crop_area_ha = sum(crop_area_ha)), by = cell_cols]
    out <- out[is.finite(crop_area_ha) & crop_area_ha > 0]
    out[, area_weight := crop_area_ha / sum(crop_area_ha), by = grp_cols]
    return(tibble::new_tibble(
      .subset(out, seq_along(out)),
      nrow = nrow(out)
    ))
  }
  .crop_alloc_legacy_check(layer)
  .check_columns(
    layer,
    c(
      "lon",
      "lat",
      "area_code",
      "item_prod_code",
      "year",
      "rainfed_ha",
      "irrigated_ha"
    ),
    "gridded_crops"
  )
  dt <- data.table::data.table(
    lon = round(layer$lon, 2),
    lat = round(layer$lat, 2),
    area_code = as.integer(layer$area_code),
    item_prod_code = as.character(layer$item_prod_code),
    crop_area_ha = layer$rainfed_ha + layer$irrigated_ha
  )
  out <- dt[,
    .(crop_area_ha = sum(crop_area_ha)),
    by = c("lon", "lat", "area_code", "item_prod_code")
  ]
  out <- out[is.finite(crop_area_ha) & crop_area_ha > 0]
  out[,
    area_weight := crop_area_ha / sum(crop_area_ha),
    by = c("area_code", "item_prod_code")
  ]
  data.table::setDF(out)
  tibble::as_tibble(out)
}

# Run the spatialization engine for `years` on the pinned inputs and the
# carbon path's own cell support. The support, not the spatialize chain's
# centroid `country_grid.parquet`: that file carries no polity share, which
# build_gridded_landuse() refuses (S-A5), and a second crosswalk would key the
# weights on different polycells than the carbon they weight. This is the same
# engine call the irrigated-share split in build_carbon_inputs() makes, so the
# crop geography and its irrigation split come from one allocation.
.sci_engine_crops <- function(years, country_grid, inputs = NULL) {
  inputs <- inputs %||% .sci_read_engine_inputs()
  support <- .normalize_carbon_support(country_grid)
  # Legacy `area_code` branch retained solely for unmigrated crop_allocation.R.
  if (
    !rlang::has_name(support, "area_code") ||
      rlang::has_name(support, "polity_code")
  ) {
    support <- .sci_engine_support_cols(support, years, "polity_code")
    return(build_gridded_landuse(
      country_areas = .sci_areas_to_polity(
        inputs$country_areas,
        support,
        years = years
      ),
      crop_patterns = inputs$crop_patterns,
      gridded_cropland = inputs$gridded_cropland,
      country_grid = support,
      config = list(years = years)
    ))
  }
  support <- .sci_engine_support_cols(support, years, "area_code")
  folded <- .sci_legacy_lineage_fold(inputs$country_areas, support, years)
  build_gridded_landuse(
    country_areas = .sci_areas_to_bucket(folded, unique(support$area_code)),
    crop_patterns = inputs$crop_patterns,
    gridded_cropland = inputs$gridded_cropland,
    country_grid = support,
    config = list(years = years)
  )
}

# Keep only the compartment key, share, and valid temporal metadata covering
# `years` (dropping a stale single-year snapshot stamp like `year = 2015` when
# allocating another year, and adding no extra column to static grids).
.sci_engine_support_cols <- function(support, years, key_col) {
  yr_req <- if (!is.null(years)) sort(unique(as.integer(years)))
  time_cols <- character(0L)
  if (rlang::has_name(support, "year")) {
    sup_yrs <- unique(as.integer(support$year))
    if (is.null(yr_req) || all(yr_req %in% sup_yrs)) {
      time_cols <- "year"
    }
  } else {
    for (pair in list(
      c("start_year", "end_year"),
      c("valid_from", "valid_to"),
      c("from_year", "to_year")
    )) {
      if (all(pair %in% names(support))) {
        time_cols <- pair
        break
      }
    }
  }
  dplyr::select(
    support,
    dplyr::all_of(c("lon", "lat", key_col, "cell_area_frac", time_cols))
  )
}

# Resolve crop harvested areas onto the polities carried by `support_polities`
# (either a support data frame or a character vector of polity codes). When
# successor-keyed rows meet a year-aware union support (whep#1817), walks
# `whep::polities` lineage edges to fold successors onto the active union and
# sums harvested areas cleanly; warns if any positive area remains unplaced.
.sci_areas_to_polity <- function(
  country_areas,
  support_polities = NULL,
  years = NULL
) {
  .crop_alloc_table_years(country_areas)
  if (nrow(country_areas) == 0L) {
    return(tibble::tibble(
      year = integer(),
      polity_code = character(),
      item_prod_code = character(),
      harvested_area_ha = numeric()
    ))
  }
  ca <- country_areas
  if (!is.null(years)) {
    ca <- dplyr::filter(ca, as.integer(.data$year) %in% as.integer(years))
  }
  ca <- .ensure_polity_key(ca) |>
    dplyr::filter(!is.na(.data$polity_code)) |>
    dplyr::mutate(
      year = as.integer(.data$year),
      polity_code = as.character(.data$polity_code)
    )
  if (!is.null(support_polities) && nrow(ca) > 0L) {
    ca <- .sci_fold_areas_lineage(ca, support_polities)
  }
  value_cols <- intersect(
    c("harvested_area_ha", "irrigated_area_ha"),
    names(ca)
  )
  if (nrow(ca) == 0L) {
    return(ca[,
      c("year", "polity_code", "item_prod_code", value_cols),
      drop = FALSE
    ])
  }
  dt <- data.table::setDT(as.list(ca[,
    c("year", "polity_code", "item_prod_code", value_cols),
    drop = FALSE
  ]))
  agg <- dt[,
    lapply(.SD, sum),
    by = c("year", "polity_code", "item_prod_code"),
    .SDcols = value_cols
  ]
  data.table::setDF(agg)
  tibble::as_tibble(agg)
}

.sci_fold_areas_lineage <- function(ca, support_polities) {
  is_grid <- is.data.frame(support_polities)
  pol_tbl <- NULL
  unplaced_parts <- list()
  out_parts <- lapply(sort(unique(ca$year)), function(yr) {
    sub <- ca[ca$year == yr, , drop = FALSE]
    sup_pols <- if (is_grid) {
      unique(as.character(
        .filter_country_grid_year(support_polities, yr)$polity_code
      ))
    } else {
      unique(as.character(support_polities))
    }
    miss <- setdiff(unique(sub$polity_code), sup_pols)
    if (length(miss) > 0L && length(sup_pols) > 0L) {
      if (is.null(pol_tbl)) {
        pol_tbl <<- .polities_attr_table()
      }
      walked <- .polity_lineage_walk_codes(miss, yr, sup_pols, pol_tbl)
      hit <- !is.na(walked)
      if (any(hit)) {
        idx <- match(sub$polity_code, names(walked)[hit])
        sub$polity_code[!is.na(idx)] <- unname(walked[hit])[idx[!is.na(idx)]]
      }
    }
    keep <- sub$polity_code %in% sup_pols
    if (!all(keep)) {
      unplaced_parts[[length(unplaced_parts) + 1L]] <<- sub[
        !keep,
        ,
        drop = FALSE
      ]
    }
    sub[keep, , drop = FALSE]
  })
  if (length(unplaced_parts) > 0L) {
    .sci_warn_unplaced_crop_area(dplyr::bind_rows(unplaced_parts), ca)
  }
  dplyr::bind_rows(out_parts)
}

.sci_warn_unplaced_crop_area <- function(unplaced, total_ca) {
  if (!rlang::has_name(unplaced, "harvested_area_ha")) {
    return(invisible(NULL))
  }
  lost_ha <- sum(unplaced$harvested_area_ha, na.rm = TRUE)
  if (!is.finite(lost_ha) || lost_ha <= 0) {
    return(invisible(NULL))
  }
  tot_ha <- sum(total_ca$harvested_area_ha, na.rm = TRUE)
  pct <- if (is.finite(tot_ha) && tot_ha > 0) {
    round(100 * lost_ha / tot_ha, 2)
  } else {
    NA_real_
  }
  codes <- sort(unique(unplaced$polity_code))
  n_codes <- length(codes)
  cli::cli_warn(
    c(
      "!" = "{cli::qty(n_codes)}{n_codes} crop-area polit{?y/ies}
             ({round(lost_ha / 1e6, 2)} Mha, {pct}% of harvested area) have no
             matching cell in {.arg country_grid} after lineage resolution and
             are dropped.",
      i = "Unplaced {.field polity_code}: {.val {cli::cli_vec(codes, list('vec-trunc' = 12))}}."
    ),
    class = "whep_sci_unplaced_crop_area"
  )
  invisible(NULL)
}

# Lineage fold for legacy `area_code`-keyed year-aware supports (whep#1817).
# Only rekeys via historical predecessor/aggregate edges valid at `yr` in
# `whep::polities` (or active `polity_cell_support_map.csv`), so artificial
# post-split buckets such as 206 in 2015 stay untouched and are still refused
# by `.sci_areas_to_bucket()`.
.sci_legacy_lineage_fold <- function(country_areas, support, years = NULL) {
  .crop_alloc_legacy_check(country_areas)
  ca <- country_areas
  if (!is.null(years) && nrow(ca) > 0L) {
    ca <- dplyr::filter(ca, as.integer(.data$year) %in% as.integer(years))
  }
  if (nrow(ca) == 0L) {
    return(ca)
  }
  pol_tbl <- NULL
  map_all <- NULL
  parts <- lapply(sort(unique(as.integer(ca$year))), function(yr) {
    sub <- ca[as.integer(ca$year) == yr, , drop = FALSE]
    sup_yr <- .filter_country_grid_year(support, yr)
    sup_codes <- unique(as.integer(sup_yr$area_code))
    miss_ac <- setdiff(unique(as.integer(sub$area_code)), sup_codes)
    if (length(miss_ac) == 0L || length(sup_codes) == 0L) {
      return(sub)
    }
    sup_map <- suppressWarnings(
      .ensure_polity_key(tibble::tibble(area_code = sup_codes, year = yr))
    )
    sup_map <- sup_map[!is.na(sup_map$polity_code), , drop = FALSE]
    if (nrow(sup_map) == 0L) {
      return(sub)
    }
    if (is.null(pol_tbl)) {
      pol_tbl <<- .polities_attr_table()
      map_all <<- .cell_polity_support_map()
    }
    p_idx <- match(sup_map$polity_code, pol_tbl$polity_code)
    in_span <- !is.na(p_idx) &
      pol_tbl$start_year[p_idx] <= yr &
      yr < pol_tbl$end_year[p_idx]
    in_map <- sup_map$polity_code %in%
      .cpy_active_map(map_all, yr)$target_polity_code
    sup_map <- sup_map[in_span | in_map, , drop = FALSE]
    if (nrow(sup_map) == 0L) {
      return(sub)
    }
    miss_map <- suppressWarnings(
      .ensure_polity_key(tibble::tibble(area_code = miss_ac, year = yr))
    )
    miss_map <- miss_map[!is.na(miss_map$polity_code), , drop = FALSE]
    if (nrow(miss_map) == 0L) {
      return(sub)
    }
    walked <- .polity_lineage_walk_codes(
      miss_map$polity_code,
      yr,
      sup_map$polity_code,
      pol_tbl
    )
    target_pol <- unname(walked[miss_map$polity_code])
    target_ac <- sup_map$area_code[match(target_pol, sup_map$polity_code)]
    hit <- !is.na(target_ac)
    if (any(hit)) {
      idx <- match(as.integer(sub$area_code), miss_map$area_code[hit])
      sub$area_code[!is.na(idx)] <- as.integer(target_ac[hit][idx[!is.na(idx)]])
    }
    sub
  })
  out <- dplyr::bind_rows(parts)
  value_cols <- intersect(
    c("harvested_area_ha", "irrigated_area_ha"),
    names(out)
  )
  out |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(value_cols), sum),
      .by = c("year", "area_code", "item_prod_code")
    )
}

# Legacy support may still use a matrix bucket where national observations
# retain source codes. Keep a source code the support carries, and do not fold
# into a bucket absent from a selected support. A shared bucket is not an
# identity: reject both joint pooling and expanding a single successor over
# a multi-territory support. Identity-keyed producer/consumer migration is
# tracked in #1483/#458; totals alone cannot validate a territorial fold.
.sci_areas_to_bucket <- function(country_areas, support_codes = NULL) {
  .crop_alloc_legacy_check(country_areas)
  lookup <- .cell_polity_bucket_lookup()
  code <- as.integer(country_areas$area_code)
  bucket <- lookup$polity_area_code[match(code, lookup$area_code)]
  bucket[code %in% support_codes] <- NA_integer_
  # A subset support cannot justify a fold into a bucket it does not carry.
  bucket[!is.null(support_codes) & !bucket %in% support_codes] <- NA_integer_
  target <- dplyr::coalesce(bucket, code)
  collisions <- tibble::tibble(
    source = code,
    target = target,
    year = country_areas$year
  ) |>
    dplyr::distinct() |>
    dplyr::count(.data$target, .data$year) |>
    dplyr::filter(.data$n > 1L)
  shared <- lookup |>
    dplyr::distinct(.data$area_code, .data$polity_area_code) |>
    dplyr::count(.data$polity_area_code) |>
    dplyr::filter(.data$n > 1L)
  expands <- target != code & target %in% shared$polity_area_code
  if (nrow(collisions) > 0L || any(expands)) {
    cli::cli_abort(
      "Crop area bucket folding would pool distinct source territories.",
      class = "whep_crop_allocation_identity"
    )
  }
  country_areas$area_code <- target
  value_cols <- intersect(
    c("harvested_area_ha", "irrigated_area_ha"),
    names(country_areas)
  )
  country_areas |>
    dplyr::summarise(
      dplyr::across(dplyr::all_of(value_cols), sum),
      .by = c("year", "area_code", "item_prod_code")
    )
}

# The engine's three pinned inputs, read once per build rather than per year.
.sci_read_engine_inputs <- function() {
  aliases <- .spatial_input_aliases()
  list(
    country_areas = .read_spatial_input(
      NULL,
      "country_areas.parquet",
      aliases[["country_areas"]]
    ),
    crop_patterns = .read_spatial_input(
      NULL,
      "crop_patterns.parquet",
      aliases[["crop_patterns"]]
    ),
    gridded_cropland = .read_spatial_input(
      NULL,
      "gridded_cropland.parquet",
      aliases[["gridded_cropland"]]
    )
  )
}

# One year's components on cells: the crop-pattern cells of the crops that have
# them, plus -- under "reallocate" -- the polity's cropland cells for the crops
# that do not. A crop is in exactly one of the two branches, so no cell-crop
# group is built twice.
.sci_grid_chunk <- function(chunk, weights, fallback, harvested_area) {
  matched <- .sci_check_gridded_n(
    .sci_join_weights(chunk, weights, harvested_area)
  )
  if (is.null(fallback)) {
    return(matched)
  }
  reallocated <- .sci_check_gridded_n(
    .sci_reallocate(chunk, weights, fallback, harvested_area)
  )
  if (is.null(reallocated) || nrow(reallocated) == 0L) {
    return(matched)
  }
  if (
    rlang::has_name(matched, "residue_c_mg") &&
      rlang::has_name(reallocated, "input_type")
  ) {
    reallocated <- .sci_sum_components(
      reallocated,
      c("lon", "lat", "polity_code", "item_prod_code", "year")
    )
  }
  out <- data.table::rbindlist(
    list(matched, reallocated),
    use.names = !identical(names(matched), names(reallocated))
  )
  tibble::new_tibble(.subset(out, seq_along(out)), nrow = nrow(out))
}

# Refuse a gridded branch that lost the component nitrogen.
#
# Both terminal selects that put a component on cells have dropped
# `n_mass_mg` once each -- `.sci_join_weights()` (whep#1058) and
# `.sci_reallocate()` (whep#1123) -- and neither showed up as an error,
# because `.sci_sum_components()` rebuilds a missing column as NA and the loss
# then presents as "no component carried a nitrogen" rather than as a dropped
# column. Checked per branch, not on the bound result: a branch that keeps the
# column hides one that does not, which is exactly how the second deletion
# survived the guard written for the first.
.sci_check_gridded_n <- function(part) {
  if (
    is.null(part) ||
      rlang::has_name(part, "n_mass_mg") ||
      rlang::has_name(part, "input_n_mg")
  ) {
    return(part)
  }
  cli::cli_abort(c(
    "Gridding the soil carbon inputs dropped {.field n_mass_mg}.",
    i = "The input C:N would come out missing on every row of this branch and
         its cropland class would silently take the land-use default C:N
         (whep#1123)."
  ))
}

# harvested_area is the FAOSTAT national harvested area per (area_code,
# item_prod_code, year); .sci_join_weights() renormalizes each polity-crop-year's
# spatialized cell area so its cell-sum equals this national truth (see there).
# It is paired with the default NPP reader: the turnkey path derives it from the
# same get_primary_production() table the NPP chain starts from, while a
# hand-supplied npp keeps the BYO path offline (harvested_area stays NULL and no
# renormalization happens) unless the caller also supplies data$harvested_area.
# Each method reads only its own spatial layer: the static pattern is never
# read under "spatialized", nor the engine inputs under "static", so neither
# can stand in for the other. The fodder layer is read only when
# `method_unspatialized` asks for it: the Monfreda rasters are a local archive
# (WHEP_MONFREDA_DIR), so the other methods must not need them.
#
# Under `manure = "livestock"` the manure is built per year inside the gridding
# loop (.sci_year_cell_manure()), on that year's crop weights, so only its
# cell-grain inputs are resolved here and `manure` stays NULL.
.sci_resolve_inputs <- function(
  data,
  years = NULL,
  weights = "spatialized",
  method = "fodder_pattern",
  manure = "livestock",
  residue_anchor = "ensemble"
) {
  purrr::walk(
    data[c("npp", "manure", "harvested_area", "gridded_crops")],
    .crop_alloc_table_years
  )
  npp <- data$npp %||% .sci_read_npp(years, residue_anchor = residue_anchor)
  harvested_area <- data$harvested_area %||%
    (if (is.null(data$npp)) .sci_read_harvested_area(years) else NULL)
  sup <- .sci_resolve_support(data$country_grid)
  gridded_crops <- if (weights != "static") data$gridded_crops
  npp <- .cb_to_polity_only(npp)
  if (!is.null(harvested_area)) {
    harvested_area <- .cb_to_polity_only(harvested_area)
  }
  if (!is.null(gridded_crops)) {
    gridded_crops <- .cb_to_polity_only(gridded_crops)
  }
  fodder_patterns <- if (method == "fodder_pattern") {
    data$fodder_patterns %||% .sci_read_fodder_patterns()
  }
  static <- weights == "static"
  engine <- !static && is.null(gridded_crops)
  cell_manure <- if (manure == "livestock") {
    cm <- .sci_cell_manure_inputs(data, years)
    if (!is.null(cm$manure)) {
      .sci_check_cell_manure_c(cm$manure)
    }
    cm
  }
  list(
    fodder_patterns = fodder_patterns,
    npp = npp,
    manure = if (manure == "crop_area") {
      data$manure %||% .sci_read_manure(years, residue_anchor = residue_anchor)
    },
    cell_manure = cell_manure,
    manure_placement = manure,
    method_residue_anchor = if (is.null(data$npp)) {
      residue_anchor
    } else {
      "supplied"
    },
    country_grid = sup$country_grid,
    raw_support = sup$raw_support,
    year_aware_support = sup$year_aware_support,
    crop_patterns = if (static) {
      data$crop_patterns %||% .sci_read_crop_patterns()
    },
    gridded_crops = gridded_crops,
    engine_inputs = if (engine) .sci_read_engine_inputs(),
    method_crop_weights = weights,
    harvested_area = harvested_area,
    residue_humification = data$residue_humification %||%
      whep::residue_humification
  )
}

# Resolve the cell support once per build: default turnkey runs read the
# unfolded `polycell_support` pin (including `"overlap"` reporting footprints)
# and slice it year-aware per year inside `.sci_grid_and_finalise()`, while
# caller-supplied grids are preserved as given (whep#1812, #1816).
.sci_resolve_support <- function(country_grid) {
  if (is.null(country_grid)) {
    raw <- read_polycell_support(role = "all")
    if (all(c("start_year", "end_year") %in% names(raw))) {
      return(list(
        country_grid = NULL,
        raw_support = raw,
        year_aware_support = TRUE
      ))
    }
    cg <- .carbon_cell_support(raw, geographic_key = "polity") |>
      .cb_to_polity_only(allow_static = TRUE) |>
      dplyr::select(-dplyr::any_of("year"))
    return(list(
      country_grid = cg,
      raw_support = NULL,
      year_aware_support = FALSE
    ))
  }
  is_raw <- all(
    c("start_year", "end_year", "cell_area_ha", "land_area_ha") %in%
      names(country_grid)
  ) &&
    !rlang::has_name(country_grid, "cell_area_frac")
  if (is_raw) {
    return(list(
      country_grid = NULL,
      raw_support = .cb_to_polity_only(country_grid, allow_static = TRUE),
      year_aware_support = TRUE
    ))
  }
  list(
    country_grid = .cb_to_polity_only(country_grid, allow_static = TRUE),
    raw_support = NULL,
    year_aware_support = FALSE
  )
}

# Long component table: one row per polity x crop x year x input_type, carrying
# the carbon mass in Mg C (1 tonne = 1 Mg) and the humification key. Residue
# uses residue_soil_c_t (residue net of feed/fuel/burning removal), never the
# gross residue_c_t; weeds carry the combined above- and below-ground weed
# carbon humified at the spontaneous-grass coefficient.
.sci_assemble_components <- function(npp, manure) {
  .sci_check_npp(npp)
  # The nitrogen of each component travels with its carbon, so the input C:N
  # the SOM stoichiometry needs (`.soc_marginal_cn()`) can be formed from the
  # same masses rather than from a second, differently-keyed table.
  residue <- .sci_npp_component(
    npp,
    "crop_residue",
    "residue_soil_c_t",
    "residue_soil_n_t"
  )
  root <- .sci_npp_component(npp, "root", "root_c_t", "root_n_t")
  weed <- .sci_npp_component(npp, "weed", "weed_npp_c_t", "weed_npp_n_t")
  # NULL under the "livestock" placement, whose manure joins on cells instead.
  manure <- if (!is.null(manure)) {
    .sci_manure_components(manure)
  }
  dplyr::bind_rows(residue, root, weed, manure)
}

.sci_npp_component <- function(npp, input_type, c_col, n_col = NULL) {
  npp <- .ensure_polity_key(npp)
  out <- npp |>
    dplyr::transmute(
      polity_code = as.character(.data$polity_code),
      item_prod_code = as.character(.data$item_prod_code),
      year = as.integer(.data$year),
      input_type = input_type,
      c_mass_mg = .data[[c_col]]
    )
  # NA rather than 0 when the nitrogen column is absent: a component whose
  # nitrogen is unknown must not be counted as nitrogen-free, which would make
  # the input C:N infinite and the derived SOM C:N its ceiling.
  out$n_mass_mg <- if (!is.null(n_col) && rlang::has_name(npp, n_col)) {
    npp[[n_col]]
  } else {
    NA_real_
  }
  out
}

# Report a weed stream that is identically zero. The exported description
# advertises weeds as one of the four cropland carbon components, but the
# turnkey chain never calls calculate_crop_npp_components(), the only function
# creating weed_ag_dm_t, so the column exists and is zero throughout. Checking
# that the column is PRESENT -- which is all this file used to do -- cannot tell
# those two cases apart (whep#806).
.sci_warn_zero_weeds <- function(npp) {
  weed <- npp$weed_npp_c_t
  if (length(weed) > 0 && all(is.na(weed) | weed == 0)) {
    cli::cli_warn(
      c(
        "Weed carbon is zero for every row of {.field npp}.",
        "i" = "The default chain omits {.fun calculate_crop_npp_components}, \
        weeds contribute nothing to the cropland carbon input (whep#806)."
      ),
      # Weeds are zero on EVERY default build, so an unconditional
      # warning would drown the ones that mean something (whep#647).
      .frequency = "once",
      .frequency_id = "sci_zero_weeds"
    )
  }
  invisible(npp)
}

.sci_check_carbon_masses <- function(tbl, cols, source_name) {
  for (col in cols) {
    vals <- tbl[[col]]
    bad <- !is.numeric(vals)
    if (!bad && length(vals) > 0L) {
      r <- range(vals)
      bad <- !is.finite(r[[1L]]) || !is.finite(r[[2L]]) || r[[1L]] < 0
    }
    if (bad) {
      cli::cli_abort(
        "{.field {source_name}} column {.field {col}} must contain finite,
         non-negative carbon masses.",
        class = "whep_sci_invalid_carbon_mass"
      )
    }
  }
  invisible(tbl)
}

.sci_check_cell_manure_c <- function(manure) {
  if (!rlang::has_name(manure, "applied_c")) {
    return(invisible(manure))
  }
  is_crop <- !is.na(manure$land_use) & manure$land_use == "Cropland"
  if (any(is_crop)) {
    .sci_check_carbon_masses(
      manure[is_crop, , drop = FALSE],
      "applied_c",
      "manure"
    )
  }
  invisible(manure)
}

.sci_check_npp <- function(npp) {
  .crop_alloc_table_years(npp)
  required <- c("residue_soil_c_t", "root_c_t", "weed_npp_c_t")
  missing <- required[
    !purrr::map_lgl(required, \(col) rlang::has_name(npp, col))
  ]
  if (length(missing) == 0) {
    .sci_check_carbon_masses(npp, required, "npp")
    return(.sci_warn_zero_weeds(npp))
  }
  cli::cli_abort(c(
    "{.field npp} is missing required carbon column{?s} {.field {missing}}.",
    i = "Supply {.code data$npp} from {.fun calculate_npp_carbon_nitrogen} run
         with a {.field residue_soil_dm_t} column (from
         {.fun calculate_residue_destinies}) so soil-returned residue carbon is
         used, not gross residue."
  ))
}

# Manure carbon applied to cropland, keyed like the NPP components. The manure
# engine emits crop names, while hand-supplied applied streams may already carry
# item_prod_code strings; resolve either form through items_prod_full. Territory
# is a stringified area_code or an iso3c, resolved via the same helper the
# N-inputs manure engine uses (both mappings abort rather than silently emit NA).
# The default disposal method puts manure above the nitrogen ceiling back on
# CROPLAND with no crop attached, and gives it carbon like any other applied row
# (R/manure_allocation.R:462-481, :380). The filter below then drops it, because
# it has no crop -- so the nitrogen balance applies that manure and the carbon
# balance does not. Which way the two should agree is a science decision
# (whep#805); reporting the mass is what stops it being invisible meanwhile.
# This is the "crop_area" placement only: under "livestock" the cell-grain
# path keeps that manure on its cell (.sci_place_cell_manure()).
.sci_warn_dropped_manure_c <- function(manure) {
  if (!rlang::has_name(manure, "applied_c")) {
    return(invisible(manure))
  }
  dropped <- manure |>
    dplyr::filter(.data$land_use == "Cropland", is.na(.data$crop)) |>
    dplyr::pull("applied_c")
  total <- sum(dropped, na.rm = TRUE)
  if (total <= 0) {
    return(invisible(manure))
  }
  cli::cli_warn(c(
    "{.val {round(total)}} t C of cropland manure has no crop and is dropped \
    from the carbon input.",
    "i" = "The nitrogen balance keeps this manure; the carbon balance does not \
      (whep#805)."
  ))
  invisible(manure)
}

.sci_manure_components <- function(manure) {
  .crop_alloc_table_years(manure)
  .sci_warn_dropped_manure_c(manure)
  keep <- (manure$land_use == "Cropland" & !is.na(manure$crop)) %in% TRUE
  if (!any(keep)) {
    return(tibble::tibble(
      polity_code = character(),
      item_prod_code = character(),
      year = integer(),
      input_type = character(),
      c_mass_mg = numeric(),
      n_mass_mg = numeric()
    ))
  }
  sub <- manure[keep, , drop = FALSE]
  .sci_check_carbon_masses(sub, "applied_c", "manure")
  item_code <- .sci_manure_crop_prod_code(sub$crop)
  yr <- as.integer(sub$year)
  sub$year <- yr
  pol <- .sci_manure_to_polity(sub)
  app_c <- as.numeric(sub$applied_c)
  app_n <- if (rlang::has_name(sub, "applied_n")) {
    as.numeric(sub$applied_n)
  } else {
    rep(NA_real_, nrow(sub))
  }
  dt <- data.table::setDT(list(
    year = yr,
    polity_code = as.character(pol),
    item_prod_code = item_code,
    c_mass_mg = app_c,
    n_mass_mg = app_n
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c("year", "polity_code", "item_prod_code"),
    .SDcols = c("c_mass_mg", "n_mass_mg")
  ]
  tibble::tibble(
    polity_code = as.character(agg$polity_code),
    item_prod_code = agg$item_prod_code,
    year = as.integer(agg$year),
    input_type = rep("manure", nrow(agg)),
    c_mass_mg = agg$c_mass_mg,
    n_mass_mg = agg$n_mass_mg
  )
}

.sci_manure_to_polity <- function(df) {
  if (nrow(df) == 0L) {
    return(character(0L))
  }
  if (
    rlang::has_name(df, "polity_code") &&
      !all(is.na(df$polity_code))
  ) {
    res <- as.character(.ensure_polity_key(df)$polity_code)
    if (anyNA(res) || any(!nzchar(trimws(res)))) {
      cli::cli_abort(
        "Could not resolve manure {.field polity_code}: missing or blank value."
      )
    }
    return(res)
  }
  if (!rlang::has_name(df, "territory")) {
    cli::cli_abort(
      "Could not resolve manure {.field territory}: column is missing."
    )
  }
  terr <- trimws(as.character(df$territory))
  if (anyNA(terr) || any(!nzchar(terr))) {
    cli::cli_abort(c(
      "Could not resolve manure {.field territory}: missing or blank value.",
      i = "Supply a valid {.field polity_code}, stringified {.field area_code},
           or ISO3 code."
    ))
  }
  known <- .subset2(whep::polities, "polity_code")
  is_pol <- terr %in% known | grepl("-[0-9]{4}-[0-9]{4}$", terr)
  need_res <- !is_pol
  if (!any(need_res)) {
    return(terr)
  }
  ac <- .manure_territory_to_area_code(terr[need_res])
  terr[need_res] <- .nb_territory_to_polity(
    as.character(ac),
    df$year[need_res]
  )
  terr
}

.sci_manure_crop_prod_code <- function(crop) {
  crop <- trimws(as.character(crop))
  ipf <- whep::items_prod_full
  l_code <- trimws(as.character(ipf$item_prod_code))
  ok <- !is.na(l_code) & nzchar(l_code)
  l_code <- l_code[ok]
  l_name <- stringr::str_to_lower(trimws(as.character(ipf$item_prod[ok])))

  codes <- unique(l_code)
  resolved <- rep(NA_character_, length(crop))
  is_code <- !is.na(crop) & crop %in% codes
  resolved[is_code] <- crop[is_code]

  needs_name <- !is.na(crop) & is.na(resolved)
  if (any(needs_name)) {
    nm_ok <- !is.na(l_name) & nzchar(l_name)
    nm_dt <- unique(data.table::setDT(list(
      crop_lower = l_name[nm_ok],
      item_prod_code = l_code[nm_ok]
    )))
    dup <- duplicated(nm_dt$crop_lower) |
      duplicated(nm_dt$crop_lower, fromLast = TRUE)
    unamb <- nm_dt[!dup]
    name_match <- match(
      .scip_tolower_fast(crop[needs_name]),
      unamb$crop_lower
    )
    resolved[needs_name] <- unamb$item_prod_code[name_match]
  }

  unresolved <- unique(crop[!is.na(crop) & is.na(resolved)])
  if (length(unresolved) > 0) {
    cli::cli_abort(c(
      "Could not resolve manure {.field crop} to an {.field item_prod_code}.",
      i = "Unrecognised or ambiguous value{?s}: {.val {unresolved}}. Expected
           an existing {.field item_prod_code} or an {.field item_prod} name in
           {.code whep::items_prod_full} (matched case-insensitively)."
    ))
  }
  resolved
}

# Distribute each polity-crop-year carbon mass across cells in proportion to the
# cell's harvested area, then attach the cell-crop area for per-hectare scaling.
# The spatialized crop_area_ha is only a spatial PATTERN: its cell-sum can
# undershoot (or overshoot) the FAOSTAT national harvested area, which would
# distort the per-hectare density (per-ha = polity mass / sum of spatialized
# area). When harvested_area is supplied, renormalize each polity-crop-year's
# cell area so its cell-sum equals the FAOSTAT national area, making per-ha the
# national density and conserving the polity carbon mass (in
# .sci_join_weights). This leaves area_weight, and therefore the cell mass
# distribution, unchanged.
# The per-cell share of each polity-crop's area. Time-invariant, so it is built
# once and reused for every year (see .sci_grid_and_finalise()).
.sci_grid_weights <- function(country_grid, crop_patterns) {
  cell_area <- .sci_cell_crop_area(country_grid, crop_patterns)
  keep <- is.finite(cell_area$crop_area_ha) & cell_area$crop_area_ha > 0
  cell_area <- cell_area[keep, , drop = FALSE]
  if (
    !rlang::has_name(cell_area, "area_code") ||
      rlang::has_name(cell_area, "polity_code")
  ) {
    if (nrow(cell_area) == 0L) {
      cell_area$area_weight <- numeric(0L)
      return(cell_area)
    }
    dt <- data.table::setDT(as.list(cell_area))
    grp_cols <- c("polity_code", "item_prod_code")
    dt[, area_weight := crop_area_ha / sum(crop_area_ha), by = grp_cols]
    lst <- as.list(dt)
    attr(lst, ".internal.selfref") <- NULL
    return(tibble::new_tibble(lst, nrow = nrow(dt)))
  }
  cell_area |>
    dplyr::mutate(
      area_weight = .data$crop_area_ha /
        sum(.data$crop_area_ha),
      .by = c("area_code", "item_prod_code")
    )
}

.sci_join_weights <- function(components, weights, harvested_area = NULL) {
  is_wide <- !rlang::has_name(components, "input_type") &&
    rlang::has_name(components, "residue_c_mg")
  c_dt <- data.table::setDT(as.list(components))
  w_dt <- if (data.table::is.data.table(weights)) {
    weights
  } else {
    data.table::setDT(as.list(weights))
  }
  faostat <- .sci_faostat_area(harvested_area)
  if (!is.null(faostat)) {
    f_dt <- data.table::setDT(as.list(faostat))
    c_dt <- f_dt[c_dt, on = c("polity_code", "item_prod_code", "year")]
  }
  out <- w_dt[
    c_dt,
    on = c("polity_code", "item_prod_code"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  aw <- if (is.double(out$area_weight)) {
    out$area_weight
  } else {
    as.numeric(out$area_weight)
  }
  if (!is.null(faostat)) {
    fa <- if (is.double(out$faostat_area_ha)) {
      out$faostat_area_ha
    } else {
      as.numeric(out$faostat_area_ha)
    }
    r_fa <- if (length(fa) > 0L) range(fa) else c(NA_real_, NA_real_)
    if (is.finite(r_fa[[1L]]) && is.finite(r_fa[[2L]]) && r_fa[[1L]] > 0) {
      data.table::set(out, j = "crop_area_ha", value = aw * fa)
    } else {
      data.table::set(
        out,
        j = "crop_area_ha",
        value = data.table::fifelse(
          is.finite(fa) & fa > 0,
          aw * fa,
          as.numeric(out$crop_area_ha)
        )
      )
    }
  }
  if (is_wide) {
    mass_cols <- .scip_wide_mass_cols()
    for (col in mass_cols) {
      data.table::set(out, j = col, value = out[[col]] * aw)
    }
    keep <- c(
      "lon",
      "lat",
      "polity_code",
      "item_prod_code",
      "year",
      "crop_area_ha",
      mass_cols
    )
    drop_cols <- setdiff(names(out), keep)
    if (length(drop_cols) > 0L) {
      data.table::set(out, j = drop_cols, value = NULL)
    }
    data.table::setcolorder(out, keep)
    return(tibble::new_tibble(
      .subset(out, seq_along(out)),
      nrow = nrow(out)
    ))
  }
  data.table::set(out, j = "c_mass_mg", value = out$c_mass_mg * aw)
  data.table::set(out, j = "n_mass_mg", value = out$n_mass_mg * aw)
  keep <- c(
    "lon",
    "lat",
    "polity_code",
    "item_prod_code",
    "year",
    "input_type",
    "c_mass_mg",
    "n_mass_mg",
    "crop_area_ha"
  )
  drop_cols <- setdiff(names(out), keep)
  if (length(drop_cols) > 0L) {
    data.table::set(out, j = drop_cols, value = NULL)
  }
  data.table::setcolorder(out, keep)
  tibble::new_tibble(.subset(out, seq_along(out)), nrow = nrow(out))
}

.sci_faostat_area <- function(harvested_area) {
  .crop_alloc_table_years(harvested_area)
  if (is.null(harvested_area) || nrow(harvested_area) == 0L) {
    return(NULL)
  }
  harvested_area <- .ensure_polity_key(harvested_area)
  area <- as.numeric(harvested_area$faostat_area_ha)
  keep <- is.finite(area) & area > 0
  out <- tibble::tibble(
    polity_code = as.character(harvested_area$polity_code[keep]),
    item_prod_code = as.character(harvested_area$item_prod_code[keep]),
    year = as.integer(harvested_area$year[keep]),
    faostat_area_ha = area[keep]
  )
  if (nrow(out) > 1L) {
    key_dt <- data.table::setDT(list(
      polity_code = out$polity_code,
      item_prod_code = out$item_prod_code,
      year = out$year
    ))
    if (anyDuplicated(key_dt) > 0L) {
      n_dup <- sum(duplicated(key_dt))
      cli::cli_abort(
        c(
          "{.field harvested_area} has {n_dup} duplicate
           {.field (polity_code, item_prod_code, year)} row{?s}.",
          i = "Aggregate national harvested areas to one row per polity, crop
               and year before joining so carbon mass is not multiplied."
        ),
        class = "whep_sci_duplicate_harvested_area"
      )
    }
  }
  out
}

# Each cell's share of its polity's crop-pattern cropland: the support a crop
# with no pattern of its own is spread over. Summing the per-crop cell areas is
# the same cropland the matched crops are gridded onto, so the two branches
# cannot disagree about where a polity's cropland is; the nitrogen sibling uses
# the LUH2 cropland layer instead, which is a different (yearly) support for the
# same idea -- see whep#1002, which is about making all of these one layer.
.sci_cropland_weights <- function(weights) {
  # Legacy `area_code` branch retained solely for unmigrated crop_allocation.R.
  if (
    !rlang::has_name(weights, "area_code") ||
      rlang::has_name(weights, "polity_code")
  ) {
    if (nrow(weights) == 0L) {
      return(.scip_empty_fallback())
    }
    lon_v <- weights$lon
    lat_v <- weights$lat
    pol_v <- if (is.character(weights$polity_code)) {
      weights$polity_code
    } else {
      as.character(weights$polity_code)
    }
    ckey <- .scip_pack_cell_key(lon_v, lat_v)
    if (!is.null(ckey)) {
      pol_u <- unique(pol_v)
      pol_id <- data.table::chmatch(pol_v, pol_u)
      dt <- data.table::setDT(list(
        .p = pol_id,
        .c = ckey,
        lon = lon_v,
        lat = lat_v,
        crop_area_ha = weights$crop_area_ha
      ))
      out <- dt[,
        .(
          lon = data.table::first(lon),
          lat = data.table::first(lat),
          cropland_area_ha = sum(crop_area_ha)
        ),
        by = c(".p", ".c")
      ]
      out <- out[is.finite(cropland_area_ha) & cropland_area_ha > 0]
      if (nrow(out) == 0L) {
        return(.scip_empty_fallback())
      }
      out[,
        cropland_weight := cropland_area_ha / sum(cropland_area_ha),
        by = ".p"
      ]
      return(tibble::new_tibble(
        list(
          lon = out$lon,
          lat = out$lat,
          polity_code = pol_u[out[[".p"]]],
          cropland_weight = out$cropland_weight
        ),
        nrow = nrow(out)
      ))
    }
    dt <- data.table::setDT(list(
      lon = lon_v,
      lat = lat_v,
      polity_code = pol_v,
      crop_area_ha = weights$crop_area_ha
    ))
    cell_by <- c("lon", "lat", "polity_code")
    pol_by <- "polity_code"
    out <- dt[, .(cropland_area_ha = sum(crop_area_ha)), by = cell_by]
    out <- out[is.finite(cropland_area_ha) & cropland_area_ha > 0]
    out[,
      cropland_weight := cropland_area_ha / sum(cropland_area_ha),
      by = pol_by
    ]
    data.table::set(out, j = "cropland_area_ha", value = NULL)
    return(tibble::new_tibble(
      .subset(out, seq_along(out)),
      nrow = nrow(out)
    ))
  }
  dt <- data.table::data.table(
    lon = weights$lon,
    lat = weights$lat,
    area_code = weights$area_code,
    crop_area_ha = weights$crop_area_ha
  )
  out <- dt[,
    .(cropland_area_ha = sum(crop_area_ha)),
    by = c("lon", "lat", "area_code")
  ]
  out <- out[is.finite(cropland_area_ha) & cropland_area_ha > 0]
  out[,
    cropland_weight := cropland_area_ha / sum(cropland_area_ha),
    by = "area_code"
  ]
  out[, cropland_area_ha := NULL]
  data.table::setDF(out)
  tibble::as_tibble(out)
}

# Fan the polity-crops that have NO crop-pattern cells onto the polity's
# cropland cells instead, uniformly per hectare of cropland. The cell area a
# reallocated crop carries is its share of the polity's FAOSTAT national
# harvested area, exactly as .sci_join_weights() gives a matched crop, so
# the per-hectare density is the national density and the cell masses sum back
# to the polity mass. A group with no national area has no basis for a density
# -- inventing one would smear the carbon over an area it never grew on -- so it
# stays out, and .sci_warn_unspatialized() reports it.
#
# The nitrogen travels with the carbon, scaled by the SAME cropland weight, for
# the reason `.sci_join_weights()` gives: dropping it in this terminal
# transmute made `input_cn` NA on every reallocated row, and `.ci_wmean()` then
# voided the whole cropland class the row sat in. On the 2000 pins that was
# 306.3 Tg C of the year's 1,994.4 Tg gridded cropland carbon input (15.4%),
# 96.8% of it fodder, carrying no input C:N at all -- measured over the NPP
# components, the manure stream being unbuildable while whep#1025 stands
# (whep#1123).
.sci_reallocate <- function(chunk, weights, fallback, harvested_area) {
  faostat <- .sci_faostat_area(harvested_area)
  if (is.null(faostat) || nrow(fallback) == 0L) {
    return(NULL)
  }
  is_wide <- !rlang::has_name(chunk, "input_type") &&
    rlang::has_name(chunk, "residue_c_mg")
  if (nrow(chunk) == 0L) {
    return(.scip_empty_reallocated(is_wide))
  }
  c_dt <- data.table::setDT(as.list(chunk))
  present <- .scip_present_keys(weights)
  unplaced <- if (nrow(present) == 0L) {
    c_dt
  } else {
    c_dt[!present, on = c("polity_code", "item_prod_code")]
  }
  if (nrow(unplaced) == 0L) {
    return(.scip_empty_reallocated(is_wide))
  }
  f_dt <- data.table::setDT(as.list(faostat))
  with_ha <- f_dt[
    unplaced,
    on = c("polity_code", "item_prod_code", "year"),
    nomatch = NULL
  ]
  if (nrow(with_ha) == 0L) {
    return(.scip_empty_reallocated(is_wide))
  }
  fb_dt <- data.table::setDT(as.list(fallback))
  joined <- fb_dt[
    with_ha,
    on = "polity_code",
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  cw <- joined$cropland_weight
  if (is_wide) {
    mass_cols <- .scip_wide_mass_cols()
    res <- list(
      lon = joined$lon,
      lat = joined$lat,
      polity_code = joined$polity_code,
      item_prod_code = joined$item_prod_code,
      year = joined$year,
      crop_area_ha = cw * joined$faostat_area_ha
    )
    for (col in mass_cols) {
      res[[col]] <- joined[[col]] * cw
    }
    return(tibble::new_tibble(res, nrow = nrow(joined)))
  }
  tibble::new_tibble(
    list(
      lon = joined$lon,
      lat = joined$lat,
      polity_code = joined$polity_code,
      item_prod_code = joined$item_prod_code,
      year = joined$year,
      input_type = joined$input_type,
      c_mass_mg = joined$c_mass_mg * cw,
      n_mass_mg = joined$n_mass_mg * cw,
      crop_area_ha = cw * joined$faostat_area_ha
    ),
    nrow = nrow(joined)
  )
}

# The inner_join that spatializes polity-crop carbon to cells silently drops any
# (polity, item_prod_code) present in the carbon components but absent from
# that year's crop weights. Surface that carbon loss rather than letting it
# vanish, matching this codebase's no-silent-failures convention.
#
# Under "reallocate" (fallback supplied) most of that carbon is not lost but
# moved, so each group is tagged by what actually happened to it: moved onto
# the polity's cropland cells, or still dropped because no national area gives
# it a density, or still dropped because the polity has no cell at all in the
# support. Only the first is a policy choice; the other two are coverage gaps
# (whep#1002) that no allocation rule inside this file can close.
#
# Classified per year, because under "spatialized" the weights -- and so the
# set of unplaced groups and the polities with a cropland support -- change
# from year to year. The rows of every year are then reported together.
.sci_classify_unspatialized <- function(chunk, w, harvested_area = NULL) {
  c_dt <- data.table::setDT(as.list(chunk))
  present <- w$present_keys %||% .scip_present_keys(w$weights_dt %||% w$weights)
  lost_dt <- if (nrow(c_dt) == 0L || nrow(present) == 0L) {
    c_dt
  } else {
    c_dt[!present, on = c("polity_code", "item_prod_code")]
  }
  n_lost <- nrow(lost_dt)
  if (n_lost == 0L || is.null(w$fallback)) {
    lst <- .subset(lost_dt, seq_along(lost_dt))
    lst$fate <- rep("dropped", n_lost)
    return(tibble::new_tibble(lst, nrow = n_lost))
  }
  faostat <- .sci_faostat_area(harvested_area)
  has_cells <- lost_dt$polity_code %in% w$fallback$polity_code
  has_area <- if (is.null(faostat) || nrow(faostat) == 0L) {
    rep(FALSE, n_lost)
  } else {
    f_dt <- data.table::setDT(list(
      polity_code = faostat$polity_code,
      item_prod_code = faostat$item_prod_code,
      year = faostat$year
    ))
    !is.na(f_dt[
      lost_dt[, c("polity_code", "item_prod_code", "year"), with = FALSE],
      on = c("polity_code", "item_prod_code", "year"),
      which = TRUE
    ])
  }
  lst <- .subset(lost_dt, seq_along(lost_dt))
  lst$fate <- data.table::fifelse(
    !has_cells,
    "no_cells",
    data.table::fifelse(has_area, "moved", "no_area")
  )
  tibble::new_tibble(lst, nrow = n_lost)
}

.sci_warn_unspatialized <- function(lost, method = "reallocate") {
  if (nrow(lost) == 0) {
    return(invisible(NULL))
  }
  if (method != "drop") {
    return(.sci_warn_reallocated(lost))
  }
  crops <- sort(unique(lost$item_prod_code))
  # Every plural marker gets its quantity pinned with cli::qty(), and the numbers
  # are precomputed into scalars instead of being interpolated inline.
  #
  # Left to infer, cli has to decide which value each marker refers to, and with
  # two numbers in the first bullet and a vector in the second it can conclude
  # the answer is ambiguous and throw "Multiple quantities for pluralization" --
  # from inside the warning, so the abort lands on the caller. That killed
  # build_carbon_balance(1901:2023) outright after ~10 minutes of work, and only
  # on multi-year spans: 1901-1905 warns fine, 1901-1910 dies. No single-year
  # test would have caught it. polity_folds.R already pins a marker this way.
  n_lost <- nrow(lost)
  n_crops <- length(crops)
  lost_mass <- round(sum(lost$c_mass_mg), 3)
  cli::cli_warn(c(
    "!" = "{cli::qty(n_lost)}{n_lost} polity-crop carbon component{?s}
           ({lost_mass} Mg C) had no crop-pattern cells and
           {cli::qty(n_lost)}{?was/were} dropped from the gridded soil carbon
           input.",
    i = "{cli::qty(n_crops)}Unspatialized item_prod_code{?s}: {.val {crops}}.
         Add {cli::qty(n_crops)}{?its/their} cells to {.field crop_patterns} to
         retain the carbon."
  ))
  invisible(lost)
}

# Report the three fates of an unspatialized polity-crop under "reallocate".
.sci_warn_reallocated <- function(lost) {
  .sci_warn_moved(dplyr::filter(lost, .data$fate == "moved"))
  .sci_warn_dropped(
    dplyr::filter(lost, .data$fate == "no_area"),
    "no national harvested area to put it on",
    "Supply {.code data$harvested_area} for these crops; without a national
     area the carbon has no basis for a per-hectare density."
  )
  .sci_warn_dropped(
    dplyr::filter(lost, .data$fate == "no_cells"),
    "no cell in the polity support",
    "Affected polity_code values: {.val {codes}}. No allocation rule can reach a
     polity the cell support does not carry (whep#1002)."
  )
  invisible(lost)
}

# Carbon moved onto the polity's cropland cells rather than dropped.
.sci_warn_moved <- function(moved) {
  if (nrow(moved) == 0) {
    return(invisible(NULL))
  }
  # Plural quantities are pinned with cli::qty() and the numbers precomputed
  # into scalars: left to infer, cli aborts from inside its own warning when a
  # bullet carries more than one quantity (see .sci_warn_unspatialized()).
  n <- nrow(moved)
  crops <- sort(unique(moved$item_prod_code))
  n_crops <- length(crops)
  mass <- round(sum(moved$c_mass_mg, na.rm = TRUE), 3)
  cli::cli_warn(c(
    "!" = "{cli::qty(n)}{n} polity-crop carbon component{?s} ({mass} Mg C) had
           no crop-pattern cells; reallocating uniformly across the polity's
           cropland cells.",
    i = "{cli::qty(n_crops)}Reallocated item_prod_code{?s}: {.val {crops}}.
         Adding {cli::qty(n_crops)}{?its/their} cells to {.field crop_patterns}
         would place the carbon instead of spreading it."
  ))
  invisible(moved)
}

# Carbon that no rule in this file can place, with the reason it cannot.
.sci_warn_dropped <- function(dropped, reason, hint) {
  if (nrow(dropped) == 0) {
    return(invisible(NULL))
  }
  n <- nrow(dropped)
  codes <- sort(unique(dropped$polity_code))
  mass <- round(sum(dropped$c_mass_mg, na.rm = TRUE), 3)
  cli::cli_warn(c(
    "!" = "{cli::qty(n)}{n} polity-crop carbon component{?s} ({mass} Mg C) had
           {reason} and {cli::qty(n)}{?was/were} dropped from the gridded soil
           carbon input.",
    i = hint
  ))
  invisible(dropped)
}

# Per-cell harvested area of each crop, split between the cell's polycells by
# their share of the cell's land.
.sci_cell_crop_area <- function(country_grid, crop_patterns) {
  grid <- .normalize_carbon_support(country_grid)
  geo_key <- if (
    rlang::has_name(grid, "area_code") && !rlang::has_name(grid, "polity_code")
  ) {
    "area_code"
  } else {
    "polity_code"
  }
  g_dt <- data.table::setDT(list(
    lon = round(grid$lon, 2),
    lat = round(grid$lat, 2),
    cell_area_frac = grid$cell_area_frac
  ))
  data.table::set(g_dt, j = geo_key, value = grid[[geo_key]])
  cp_dt <- data.table::setDT(list(
    lon = round(crop_patterns$lon, 2),
    lat = round(crop_patterns$lat, 2),
    item_prod_code = as.character(crop_patterns$item_prod_code),
    crop_area_ha = as.numeric(crop_patterns$crop_area_ha)
  ))
  cp_dt <- cp_dt[is.finite(crop_area_ha) & crop_area_ha > 0]
  if (nrow(cp_dt) > 1L) {
    cp_dt <- cp_dt[,
      lapply(.SD, sum),
      by = c("lon", "lat", "item_prod_code"),
      .SDcols = "crop_area_ha"
    ]
  }
  out <- g_dt[
    cp_dt,
    on = c("lon", "lat"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  data.table::set(
    out,
    j = "crop_area_ha",
    value = out$crop_area_ha * out$cell_area_frac
  )
  keep <- c("lon", "lat", geo_key, "item_prod_code", "crop_area_ha")
  data.table::set(out, j = "cell_area_frac", value = NULL)
  data.table::setcolorder(out, keep)
  tibble::new_tibble(.subset(out, seq_along(out)), nrow = nrow(out))
}

# Wide per-component carbon mass plus the crop area, summed to the grain. The
# crop area is summed once per cell (the components share a cell's area) so the
# polity grain recovers the polity crop area, the grid grain the cell area.
.sci_sum_components <- function(gridded, keys) {
  cell_keys <- unique(c(keys, "lon", "lat"))
  # Pre-mask the carbon mass by input_type ONCE (vectorised) so the per-cell
  # aggregation is a plain GForce grouped sum, instead of a dplyr summarise that
  # re-resolves .data and sub-sets c_mass_mg per group. At global cell grain the
  # per-group .data-pronoun path dominated the whole soil-carbon-input read.
  # fifelse propagates NA (in c_mass_mg or input_type) exactly as the
  # `c_mass_mg[input_type == ...]` subset did; data.table `by=` keeps
  # first-appearance group order, matching dplyr `.by`.
  dt <- data.table::as.data.table(gridded)
  # A caller (or a fixture) may supply components with no nitrogen at all.
  # That is "no information", so the column is created as NA and the input C:N
  # comes out NA, which `.soc_marginal_cn()` answers with the land-use default.
  # A hand-built fixture may legitimately arrive with no nitrogen column at
  # all. A PIPELINE table must not: `.sci_join_weights()` carries `n_mass_mg`
  # through, and its silent absence is how a dropped column presented as "no
  # component carried a nitrogen" for every row of a real build rather than as
  # an error.
  if (!("n_mass_mg" %in% names(dt))) {
    dt[, n_mass_mg := NA_real_]
  }
  dt[, `:=`(
    .residue = data.table::fifelse(input_type == "crop_residue", c_mass_mg, 0),
    .root = data.table::fifelse(input_type == "root", c_mass_mg, 0),
    .weed = data.table::fifelse(input_type == "weed", c_mass_mg, 0),
    .manure = data.table::fifelse(input_type == "manure", c_mass_mg, 0),
    # Nitrogen totals only the components that HAVE a nitrogen, and counts how
    # much carbon those were, so the ratio below is formed from a matched pair
    # rather than dividing all the carbon by some of the nitrogen.
    .n_known = data.table::fifelse(is.na(n_mass_mg), 0, n_mass_mg),
    .c_with_n = data.table::fifelse(is.na(n_mass_mg), 0, c_mass_mg),
    # The residue and root nitrogen on their own, NA where unknown: the
    # rainfed/irrigated split of build_carbon_inputs() moves them with the
    # residue and root carbon and re-forms each part's input C:N from them.
    .residue_n = data.table::fifelse(
      input_type == "crop_residue",
      n_mass_mg,
      0
    ),
    .root_n = data.table::fifelse(input_type == "root", n_mass_mg, 0)
  )]
  per_cell <- dt[,
    .(
      crop_area_ha = crop_area_ha[1L],
      residue_c_mg = sum(.residue),
      root_c_mg = sum(.root),
      weed_c_mg = sum(.weed),
      manure_c_mg = sum(.manure),
      input_n_mg = sum(.n_known),
      input_c_with_n_mg = sum(.c_with_n),
      residue_n_mg = sum(.residue_n),
      root_n_mg = sum(.root_n)
    ),
    by = cell_keys
  ]
  out <- if (identical(cell_keys, keys)) {
    per_cell
  } else {
    per_cell[,
      .(
        crop_area_ha = sum(crop_area_ha),
        residue_c_mg = sum(residue_c_mg),
        root_c_mg = sum(root_c_mg),
        weed_c_mg = sum(weed_c_mg),
        manure_c_mg = sum(manure_c_mg),
        input_n_mg = sum(input_n_mg),
        input_c_with_n_mg = sum(input_c_with_n_mg),
        residue_n_mg = sum(residue_n_mg),
        root_n_mg = sum(root_n_mg)
      ),
      by = keys
    ]
  }
  data.table::setDF(out)
  tibble::as_tibble(out)
}

# Per-hectare carbon by dividing the grain's carbon mass by its crop area.
.sci_per_hectare <- function(x) {
  area <- x$crop_area_ha
  pos_area <- area > 0
  res <- data.table::fifelse(pos_area, x$residue_c_mg / area, 0)
  root <- data.table::fifelse(pos_area, x$root_c_mg / area, 0)
  weed <- data.table::fifelse(pos_area, x$weed_c_mg / area, 0)
  man <- data.table::fifelse(pos_area, x$manure_c_mg / area, 0)
  x$residue_c_mgc_ha_yr <- res
  x$root_c_mgc_ha_yr <- root
  x$weed_c_mgc_ha_yr <- weed
  x$manure_c_mgc_ha_yr <- man
  x$input_cn <- data.table::fifelse(
    x$input_n_mg > 0,
    x$input_c_with_n_mg / x$input_n_mg,
    NA_real_
  )
  x$input_n_mgn_ha_yr <- data.table::fifelse(pos_area, x$input_n_mg / area, 0)
  x$residue_n_mgn_ha_yr <- data.table::fifelse(
    pos_area,
    x$residue_n_mg / area,
    0
  )
  x$root_n_mgn_ha_yr <- data.table::fifelse(pos_area, x$root_n_mg / area, 0)
  x$total_c_input_mgc_ha_yr <- res + root + weed + man
  x
}

.sci_humified_fraction <- function(x, keys, residue_humification) {
  .sci_check_carbon_masses(
    x,
    c("residue_c_mg", "root_c_mg", "weed_c_mg", "manure_c_mg"),
    "carbon inputs"
  )
  h <- .sci_humification_lookup(residue_humification)
  total_c <- x$residue_c_mg + x$root_c_mg + x$weed_c_mg + x$manure_c_mg
  hum_num <- x$residue_c_mg *
    h$crop_residue +
    x$root_c_mg * h$root +
    x$weed_c_mg * h$weed +
    x$manure_c_mg * h$manure
  x$humified_fraction <- data.table::fifelse(total_c > 0, hum_num / total_c, 0)
  keep <- c(
    keys,
    "crop_area_ha",
    "residue_c_mgc_ha_yr",
    "root_c_mgc_ha_yr",
    "weed_c_mgc_ha_yr",
    "manure_c_mgc_ha_yr",
    "total_c_input_mgc_ha_yr",
    "input_cn",
    "input_n_mgn_ha_yr",
    "residue_n_mgn_ha_yr",
    "root_n_mgn_ha_yr",
    "humified_fraction"
  )
  x[, keep, drop = FALSE]
}

.sci_humification_lookup <- function(residue_humification) {
  list(
    crop_residue = .sci_humification_pick(residue_humification, "crop_residue"),
    root = .sci_humification_pick(residue_humification, "root"),
    weed = .sci_humification_pick(residue_humification, "weed"),
    manure = .sci_humification_pick(residue_humification, "manure")
  )
}

.sci_humification_pick <- function(residue_humification, type) {
  v <- residue_humification$humified_fraction[
    residue_humification$input_type == type
  ]
  if (length(v) != 1L) {
    cli::cli_abort(
      "{.field residue_humification} needs one {.val {type}} row."
    )
  }
  v
}

# -- Default input readers ----------------------------------------------------

# Soil-returned residue, root and weed carbon per polity, crop and year, from
# the crop-NPP chain run on the real primary production: get_primary_production()
# (product tonnage and harvested area per crop) -> calculate_crop_npp() (residue
# and root dry matter) -> calculate_residue_destinies() (the soil-returned
# residue fraction) -> calculate_npp_carbon_nitrogen() (the carbon partition,
# including residue_soil_c_t, root_c_t and weed_npp_c_t).
.sci_read_npp <- function(
  years = NULL,
  residue_anchor = c("ensemble", "cbs_anchored")
) {
  residue_anchor <- rlang::arg_match(residue_anchor)
  .sci_npp_from_primary_prod(
    get_primary_production(years = years),
    years,
    residue_anchor = residue_anchor
  )
}

# FAOSTAT national harvested area (ha) per (area_code, item_prod_code, year),
# the truth .sci_join_weights() renormalizes the spatialized cell area to. Read from
# the same get_primary_production() table the NPP chain starts from, filtered to
# crop harvested-area rows (grassland and livestock dropped, matching
# .sci_crop_prod_wide). One table serves every input_type (residue/root/weed and
# manure), all keyed by (area_code, item_prod_code, year).
.sci_read_harvested_area <- function(years = NULL) {
  .sci_harvested_area(get_primary_production(years = years))
}

.sci_harvested_area <- function(primary_prod) {
  .crop_alloc_table_years(primary_prod)
  primary_prod <- .ensure_polity_key(primary_prod)
  grass <- c(3000L, 3002L, 3003L)
  keep <- (primary_prod$unit == "ha" &
    !is.na(primary_prod$item_prod_code) &
    is.na(primary_prod$live_anim_code) &
    !(primary_prod$item_cbs_code %in% grass)) %in%
    TRUE
  if (!any(keep)) {
    return(tibble::tibble(
      polity_code = character(),
      item_prod_code = character(),
      year = integer(),
      faostat_area_ha = numeric()
    ))
  }
  val <- as.numeric(primary_prod$value[keep])
  val[is.na(val)] <- 0
  dt <- data.table::setDT(list(
    polity_code = as.character(primary_prod$polity_code[keep]),
    item_prod_code = as.character(primary_prod$item_prod_code[keep]),
    year = as.integer(primary_prod$year[keep]),
    faostat_area_ha = val
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c("polity_code", "item_prod_code", "year"),
    .SDcols = "faostat_area_ha"
  ]
  pos <- agg$faostat_area_ha > 0
  tibble::tibble(
    polity_code = agg$polity_code[pos],
    item_prod_code = agg$item_prod_code[pos],
    year = agg$year[pos],
    faostat_area_ha = agg$faostat_area_ha[pos]
  )
}

# Run the crop-NPP carbon chain on a get_primary_production() table and keep the
# soil-carbon input columns build_soil_carbon_inputs() consumes.
.sci_npp_from_primary_prod <- function(
  primary_prod,
  years = NULL,
  residue_anchor = c("ensemble", "cbs_anchored")
) {
  residue_anchor <- rlang::arg_match(residue_anchor)
  out <- primary_prod |>
    .sci_crop_prod_wide(years) |>
    .sci_crop_npp(residue_anchor = residue_anchor) |>
    calculate_residue_destinies(method = "recovery_regional") |>
    calculate_npp_carbon_nitrogen()
  # Keep the nitrogen of the two components that carry carbon here
  # (`residue_soil_n_t`, `root_n_t`) so `input_cn` reflects the whole input
  # rather than manure alone; weed carbon is identically zero on this path.
  dplyr::transmute(
    out,
    polity_code = as.character(.data$polity_code),
    item_prod_code = as.character(.data$item_prod_code),
    year = as.integer(.data$year),
    residue_soil_c_t = .data$residue_soil_c_t,
    root_c_t = .data$root_c_t,
    weed_npp_c_t = .data$weed_npp_c_t,
    residue_soil_n_t = .data$residue_soil_n_t,
    root_n_t = .data$root_n_t
  )
}

# The crop-NPP chain on the residue the commodity balance books. The
# recovered and the soil-returned residue are two parts of the same straw
# (whep#1003), so each crop is priced by the model get_primary_residues()
# prices it with:
# - cereals by its `cereal_residue` default, with rice per tonne of paddy as
#   the CBS prices it on the `crop_residues` pin's production (whep#1519);
# - the non-cereals with their own IPCC Table 11.2 line
#   (`.residue_ipcc_line_codes()`: soybean, groundnut, the pulses, potato and
#   the tubers) by its `non_cereal_residue` default (whep#1609);
# - every other crop by the estimator's `"ensemble"`. The CBS keeps the pin's
#   ratio there (or re-anchors oil palm and sugar cane), which has no
#   counterpart in calculate_crop_residues(); `"ipcc"` would price these
#   crops at zero, as IPCC gives them no line.
# Before whep#1609 the lined non-cereals ran the ensemble here while the CBS
# ran `"ipcc"`: on the same 2010 production the soil chain booked 778 Tg DM
# of their residue against the CBS model's 699 Tg.
.sci_crop_npp <- function(
  wide,
  residue_anchor = c("ensemble", "cbs_anchored")
) {
  residue_anchor <- rlang::arg_match(residue_anchor)
  codes <- as.character(wide$item_prod_code)
  cereal <- codes %in% .residue_cereal_codes()
  lined <- !cereal & codes %in% .residue_ipcc_line_codes()
  other <- !cereal & !lined
  use_affine <- .scip_can_affine_npp(wide)
  parts <- list()
  if (any(cereal)) {
    parts[[length(parts) + 1L]] <- .scip_crop_npp_bucket(
      wide[cereal, , drop = FALSE],
      "cereal",
      residue_anchor,
      use_affine
    )
  }
  if (any(lined)) {
    parts[[length(parts) + 1L]] <- .scip_crop_npp_bucket(
      wide[lined, , drop = FALSE],
      "lined",
      residue_anchor,
      use_affine
    )
  }
  if (any(other) || length(parts) == 0L) {
    parts[[length(parts) + 1L]] <- .scip_crop_npp_bucket(
      wide[other, , drop = FALSE],
      "other",
      residue_anchor,
      use_affine
    )
  }
  if (length(parts) == 1L) {
    return(parts[[1L]])
  }
  out <- data.table::rbindlist(parts, use.names = TRUE, fill = TRUE)
  data.table::setDF(out)
  tibble::as_tibble(out)
}

# The cereal residue method the commodity balance prices straw with: the
# default of get_primary_residues()'s `cereal_residue` (`"ipcc"`; PR #1522).
# This shares the current model between the two chains; it is not independent
# validation of its crop, regional or historical applicability.
.cbs_cereal_residue_method <- function() {
  eval(formals(get_primary_residues)$cereal_residue)[[1]]
}

# The method the commodity balance prices the lined non-cereals with: the
# default of get_primary_residues()'s `non_cereal_residue` (`"ipcc"`; PR
# #1561). Shared, as for cereals, so the two chains cannot drift apart.
.cbs_non_cereal_residue_method <- function() {
  eval(formals(get_primary_residues)$non_cereal_residue)[[1]]
}

# A CBS residue method the soil chain can evaluate per crop-polity-year.
# `"pin"` (the predecessor's ratio) exists only as pin rows, so a CBS
# default of `"pin"` has no soil-chain counterpart: abort rather than
# quietly price the same residue with a different model.
.sci_residue_method <- function(method) {
  available <- c("ipcc", "ensemble", "ratio")
  if (!method %in% available) {
    cli::cli_abort(
      c(
        "The commodity balance prices residue with {.val {method}}, which
         the soil chain cannot evaluate.",
        i = "The soil chain evaluates {.or {.val {available}}}."
      ),
      class = "whep_soil_residue_method"
    )
  }
  method
}

# Rescale rice's product columns by `factor`. get_primary_production()
# carries rice milled, its paddy tonnes times .rice_milled_extraction_rate()
# (.fix_rice_milled_equiv(); the CBS-imputed rows are milled by the CBS
# harmonizer at the same rate). The IPCC rice residue line (2006 Table 11.2,
# p. 11.17: slope 0.95, intercept 2.46 Mg DM/ha) takes the harvested yield
# (Equation 11.7, p. 11.15), and harvested rice is paddy: FAOSTAT's item
# 0027 is "rice in the husk" (FAO 1994, Definition and Classification of
# Commodities, ch. 1) and rice yield "is usually reported as rough rice
# (paddy)" (Yoshida 1981, Fundamentals of Rice Crop Science, s. 1.12.1).
# Decision whep-soil-chain-rice-residue-paddy-basis. It is also the basis
# the CBS reads off the pin. So `.sci_crop_npp()` divides by that rate to
# price the straw and the root, then multiplies back: the product stays the
# milled rice the rest of WHEP books, and the residue and root keep the
# paddy pricing. Hectares are never touched. The existing bio_coefs rice
# dry-matter fraction (0.864) is retained in both chains, rather than the
# Table 11.2 default (0.89). IPCC p. 11.14 allows reporting-specific moisture
# corrections; this change does not validate that fraction for every row.
# Roots retain the existing ensemble, not the complete IPCC root method.
.sci_paddy_basis <- function(x, factor) {
  rice <- as.character(x$item_prod_code) == "27"
  if (!any(rice, na.rm = TRUE)) {
    return(x)
  }
  rice[is.na(rice)] <- FALSE
  cols <- intersect(
    c("production_t", "product_dm_t", "yield_dm_t_ha"),
    names(x)
  )
  for (col in cols) {
    v <- x[[col]]
    v[rice] <- v[rice] * factor
    x[[col]] <- v
  }
  x
}

# Reshape the long primary-production table to one crop-polity-year row carrying
# production tonnage and harvested area, plus the regional groupings the
# residue-destiny split needs. Grassland and livestock rows are dropped; only
# crop production (tonnes) and area (ha) are kept.
.sci_crop_prod_wide <- function(primary_prod, years = NULL) {
  .crop_alloc_table_years(primary_prod)
  .crop_alloc_check_years(years)
  primary_prod <- .ensure_polity_key(primary_prod)
  grass <- c(3000L, 3002L, 3003L)
  keep <- (primary_prod$unit %in%
    c("tonnes", "ha") &
    !is.na(primary_prod$item_prod_code) &
    is.na(primary_prod$live_anim_code) &
    !(primary_prod$item_cbs_code %in% grass)) %in%
    TRUE
  if (!any(keep)) {
    .check_crop_rows(primary_prod[0L, , drop = FALSE], years)
  }
  u_k <- primary_prod$unit[keep]
  v_k <- as.numeric(primary_prod$value[keep])
  v_k[is.na(v_k)] <- 0
  is_t <- u_k == "tonnes"
  dt <- data.table::setDT(list(
    polity_code = primary_prod$polity_code[keep],
    item_prod_code = as.character(primary_prod$item_prod_code[keep]),
    year = primary_prod$year[keep],
    .t = data.table::fifelse(is_t, v_k, 0),
    .a = data.table::fifelse(is_t, 0, v_k)
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c("polity_code", "item_prod_code", "year"),
    .SDcols = c(".t", ".a")
  ]
  pos <- agg[[".t"]] > 0 & agg[[".a"]] > 0
  first_is_tonnes <- identical(u_k[[1L]], "tonnes")
  pol_out <- agg$polity_code[pos]
  reg <- .polity_region_attributes(
    c("region_krausmann", "region_hanpp", "region_un_sub"),
    key = "polity_code"
  )
  idx <- match(as.character(pol_out), reg$polity_code)
  cols <- list(
    polity_code = pol_out,
    item_prod_code = agg$item_prod_code[pos],
    year = agg$year[pos]
  )
  if (first_is_tonnes) {
    cols$production_t <- agg[[".t"]][pos]
    cols$area_ha <- agg[[".a"]][pos]
  } else {
    cols$area_ha <- agg[[".a"]][pos]
    cols$production_t <- agg[[".t"]][pos]
  }
  cols$region_krausmann <- reg$region_krausmann[idx]
  cols$region_hanpp <- reg$region_hanpp[idx]
  cols$region_un_sub <- reg$region_un_sub[idx]
  tibble::as_tibble(cols)
}

# Refuse an empty crop-production table: the pivot would create neither a
# production_t nor an area_ha column and fail later with an internal error.
.check_crop_rows <- function(crop_rows, years = NULL) {
  if (nrow(crop_rows) > 0L) {
    return(invisible(crop_rows))
  }
  span <- if (is.null(years)) {
    "the requested years"
  } else {
    paste(range(years), collapse = "-")
  }
  cli::cli_abort(
    c(
      "No crop production rows (tonnes or ha) for {span}.",
      "i" = "A span wholly before 1961 reads no crop production.",
      "i" = "See issue #369 (pre-1961 drivers) and #1093 (pre-1961 stock).",
      "x" = "Extend the span to reach 1961, or supply crop production."
    ),
    class = "whep_sci_no_crop_production"
  )
}

# The regional groupings the crop-NPP chain keys coefficients by, per polity,
# from whep::polity_regions and keyed by the legacy numeric area_code:
# region_krausmann for the residue recovery rate, region_hanpp for the
# modern-variety adoption share (whose table really is HANPP-valued), and
# region_un_sub for the residue feed-use fraction (whose table is M49
# sub-region-valued; see .residue_destiny_recovery and #405).
.sci_crop_regions <- function() {
  .area_region_attributes(
    c("region_krausmann", "region_hanpp", "region_un_sub")
  )
}

# Manure carbon applied to cropland, the `applied` stream of
# build_livestock_nutrient_flows(). The realised feed intake it consumes is the
# canonical national redistribute_feed() schema (the same contract
# estimate_n_excretion needs: year, territory, sub_territory,
# livestock_category, item_cbs_code, feed_quality, intake_dm_t), built turnkey
# via get_feed_intake(format = "redistribute") with feed_mode = "historical"
# (distribute_surplus = FALSE). allocate_manure_to_land() requires a cropland
# receptivity layer, supplied turnkey by .sci_manure_crop_layer() with the
# fixed-ceiling (EU Nitrates-Directive 170 kg N/ha) cap, which needs only
# harvested area. The `crop` it emits is the item_prod_code, so it resolves
# straight back through .sci_manure_crop_prod_code(). The housed litter-using
# streams are bedded with the straw .sci_bedding_supply() traces (whep#1005).
.sci_read_manure <- function(years = NULL, residue_anchor = "ensemble") {
  production <- get_primary_production(years = years)
  intake <- get_feed_intake(
    grain = "national",
    demand_tier = "ipcc",
    feed_mode = "historical",
    years = years,
    format = "redistribute"
  )
  if (rlang::has_name(intake, "territory")) {
    intake$territory <- .nb_territory_to_polity(intake$territory, intake$year)
  }
  build_livestock_nutrient_flows(
    intake,
    resolution = "national",
    methods = list(allocation = list(cap_method = "fixed_ceiling")),
    gridded = list(
      crops = .sci_manure_crop_layer(.cb_to_polity_only(production))
    ),
    bedding = .sci_bedding_supply(
      production,
      years,
      residue_anchor = residue_anchor
    )
  )$applied
}

# The bedding straw that goes through the yard (whep#1005), per polity and
# year, from the same crop-NPP residue chain .sci_read_npp() partitions: its
# residue_bedding_dm_t is carved out of the recovered non-feed residue, never
# out of residue_soil_dm_t, so the straw reaching the soil as bedded manure is
# not also counted as soil-returned residue. calculate_residue_destinies()'s
# default bedding rule is the Wirsenius (2000) Table 3.21 share. The manure
# territory is the stringified area_code (see .manure_territory_to_area_code()).
.sci_bedding_supply <- function(
  production,
  years = NULL,
  residue_anchor = c("ensemble", "cbs_anchored")
) {
  residue_anchor <- rlang::arg_match(residue_anchor)
  production |>
    .sci_crop_prod_wide(years) |>
    .sci_crop_npp(residue_anchor = residue_anchor) |>
    calculate_residue_destinies(method = "recovery_regional") |>
    dplyr::transmute(
      year = as.integer(.data$year),
      territory = as.character(.data$polity_code),
      item_prod_code = as.character(.data$item_prod_code),
      residue_bedding_dm_t = .data$residue_bedding_dm_t
    ) |>
    build_residue_bedding_supply()
}

# Turnkey cropland receptivity layer for the manure allocation: per polity-crop
# harvested area (ha) from the primary production, keyed to the manure engine's
# (year, territory, sub_territory, crop) grain. `crop` is the item_prod_code so
# it resolves straight back through .sci_manure_crop_prod_code();
# manure_n_receptivity is the harvested area, so collected manure is spread
# across a polity's crops in proportion to each crop's area (the same basis
# .sci_join_weights() re-grids by); the fixed_ceiling cap needs only crop_area_ha.
# Grassland and livestock rows are excluded, matching .sci_crop_prod_wide().
.sci_manure_crop_layer <- function(production) {
  .crop_alloc_table_years(production)
  # Legacy `area_code` branch kept until R/n_balance_inputs.R and
  # inst/scripts/run_nitrogen_balance.R retire area_code.
  geo_key <- if (
    !rlang::has_name(production, "area_code") ||
      rlang::has_name(production, "polity_code")
  ) {
    production <- .ensure_polity_key(production)
    "polity_code"
  } else {
    "area_code"
  }
  grass <- c(3000L, 3002L, 3003L)
  keep <- (production$unit == "ha" &
    !is.na(production$item_prod_code) &
    is.na(production$live_anim_code) &
    !(production$item_cbs_code %in% grass)) %in%
    TRUE
  if (!any(keep)) {
    return(tibble::tibble(
      year = integer(),
      territory = character(),
      sub_territory = character(),
      crop = character(),
      manure_n_receptivity = numeric(),
      crop_area_ha = numeric()
    ))
  }
  val <- as.numeric(production$value[keep])
  val[is.na(val)] <- 0
  dt <- data.table::setDT(list(
    .geo = as.character(production[[geo_key]][keep]),
    item_prod_code = as.character(production$item_prod_code[keep]),
    year = as.integer(production$year[keep]),
    crop_area_ha = val
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c(".geo", "item_prod_code", "year"),
    .SDcols = "crop_area_ha"
  ]
  pos <- agg$crop_area_ha > 0
  area <- agg$crop_area_ha[pos]
  tibble::tibble(
    year = agg$year[pos],
    territory = agg[[".geo"]][pos],
    sub_territory = rep(NA_character_, length(area)),
    crop = agg$item_prod_code[pos],
    manure_n_receptivity = area,
    crop_area_ha = area
  )
}

# The carbon path's shared polycell support (see `.carbon_cell_support()` in
# R/spatial_support.R). Its `cell_area_frac` is the polycell's share of the
# cell's LAND, which is the fraction a whole-cell crop area must be split by --
# never `land_area_ha / cell_area_ha`, which would remove the water twice from
# an already land-only quantity.
.sci_read_country_grid <- function(geographic_key = NULL) {
  out <- .carbon_cell_support(geographic_key = geographic_key)
  dplyr::select(out, -dplyr::any_of("year"))
}

# Per-cell crop harvested area (ha) used to grid the polity-crop carbon masses.
# crop_patterns.parquet (pin "spatialize-crop-patterns") carries only the static
# per-cell harvest_fraction, so the absolute per-cell crop area is
# harvest_fraction times the cell's cropland area from the gridded-cropland pin
# ("spatialize-gridded-cropland", per-cell-year cropland_ha, collapsed to a
# time-invariant per-cell mean to match the time-invariant crop_patterns
# contract).
.sci_read_crop_patterns <- function() {
  .sci_combine_crop_patterns(
    whep_read_file("spatialize-crop-patterns"),
    whep_read_file("spatialize-gridded-cropland")
  )
}

# Turn the static per-cell harvest_fraction and the per-cell-year gridded
# cropland area into a time-invariant per-cell-crop area (ha):
# crop_area_ha = harvest_fraction * mean-over-years cropland_ha. Kept pure so
# it is testable without the pins.
.sci_combine_crop_patterns <- function(patterns, cropland) {
  p_dt <- data.table::setDT(list(
    lon = round(patterns$lon, 2),
    lat = round(patterns$lat, 2),
    item_prod_code = as.character(patterns$item_prod_code),
    harvest_fraction = patterns$harvest_fraction
  ))
  c_dt <- data.table::setDT(list(
    lon = round(cropland$lon, 2),
    lat = round(cropland$lat, 2),
    cropland_ha = cropland$cropland_ha
  ))
  c_agg <- c_dt[,
    .(cropland_ha = mean(cropland_ha, na.rm = TRUE)),
    by = c("lon", "lat")
  ]
  out <- c_agg[
    p_dt,
    on = c("lon", "lat"),
    nomatch = NULL,
    allow.cartesian = TRUE
  ]
  tibble::tibble(
    lon = out$lon,
    lat = out$lat,
    item_prod_code = out$item_prod_code,
    crop_area_ha = out$harvest_fraction * out$cropland_ha
  )
}

# -- Wide-grain gridding and affine NPP helpers ------------------------------

.scip_wide_mass_cols <- function() {
  c(
    "residue_c_mg",
    "root_c_mg",
    "weed_c_mg",
    "manure_c_mg",
    "input_n_mg",
    "input_c_with_n_mg",
    "residue_n_mg",
    "root_n_mg"
  )
}

.scip_components_wide <- function(components) {
  mass_cols <- .scip_wide_mass_cols()
  if (nrow(components) == 0L) {
    res <- list(
      polity_code = character(),
      item_prod_code = character(),
      year = integer()
    )
    for (col in mass_cols) {
      res[[col]] <- numeric()
    }
    return(tibble::as_tibble(res))
  }
  it <- components$input_type
  c_m <- as.numeric(components$c_mass_mg)
  n_m <- if (rlang::has_name(components, "n_mass_mg")) {
    as.numeric(components$n_mass_mg)
  } else {
    rep(NA_real_, nrow(components))
  }
  no_n <- is.na(n_m)
  dt <- data.table::setDT(list(
    polity_code = as.character(components$polity_code),
    item_prod_code = as.character(components$item_prod_code),
    year = as.integer(components$year),
    residue_c_mg = data.table::fifelse(it == "crop_residue", c_m, 0),
    root_c_mg = data.table::fifelse(it == "root", c_m, 0),
    weed_c_mg = data.table::fifelse(it == "weed", c_m, 0),
    manure_c_mg = data.table::fifelse(it == "manure", c_m, 0),
    input_n_mg = data.table::fifelse(no_n, 0, n_m),
    input_c_with_n_mg = data.table::fifelse(no_n, 0, c_m),
    residue_n_mg = data.table::fifelse(it == "crop_residue", n_m, 0),
    root_n_mg = data.table::fifelse(it == "root", n_m, 0)
  ))
  agg <- dt[,
    lapply(.SD, sum),
    by = c("polity_code", "item_prod_code", "year"),
    .SDcols = mass_cols
  ]
  data.table::setDF(agg)
  tibble::as_tibble(agg)
}

.scip_polity_weights <- function(w, yr) {
  wt <- w$weights
  w_pol <- if (nrow(wt) == 0L) {
    wt
  } else {
    dt <- data.table::setDT(list(
      polity_code = wt$polity_code,
      item_prod_code = wt$item_prod_code,
      year = rep(as.integer(yr), nrow(wt)),
      crop_area_ha = wt$crop_area_ha
    ))
    agg <- dt[,
      lapply(.SD, sum),
      by = c("polity_code", "item_prod_code", "year"),
      .SDcols = "crop_area_ha"
    ]
    n <- nrow(agg)
    tibble::tibble(
      lon = rep(0, n),
      lat = rep(0, n),
      polity_code = agg$polity_code,
      item_prod_code = agg$item_prod_code,
      crop_area_ha = agg$crop_area_ha,
      area_weight = rep(1, n)
    )
  }
  fb <- w$fallback
  fb_pol <- if (is.null(fb) || nrow(fb) == 0L) {
    fb
  } else {
    u_pol <- unique(fb$polity_code)
    n <- length(u_pol)
    tibble::tibble(
      lon = rep(0, n),
      lat = rep(0, n),
      polity_code = u_pol,
      cropland_weight = rep(1, n)
    )
  }
  list(weights = w_pol, fallback = fb_pol, added = w$added)
}

.scip_merge_cell_manure_wide <- function(base_dt, manure_rows) {
  if (is.null(manure_rows) || nrow(manure_rows) == 0L) {
    return(base_dt)
  }
  cell_keys <- c("lon", "lat", "polity_code", "item_prod_code", "year")
  c_m <- as.numeric(manure_rows$c_mass_mg)
  n_m <- if (rlang::has_name(manure_rows, "n_mass_mg")) {
    as.numeric(manure_rows$n_mass_mg)
  } else {
    rep(NA_real_, nrow(manure_rows))
  }
  no_n <- is.na(n_m)
  m_dt <- data.table::setDT(list(
    lon = manure_rows$lon,
    lat = manure_rows$lat,
    polity_code = as.character(manure_rows$polity_code),
    item_prod_code = as.character(manure_rows$item_prod_code),
    year = as.integer(manure_rows$year),
    crop_area_ha = as.numeric(manure_rows$crop_area_ha),
    manure_c_mg = c_m,
    input_n_mg = data.table::fifelse(no_n, 0, n_m),
    input_c_with_n_mg = data.table::fifelse(no_n, 0, c_m)
  ))
  m_sum <- m_dt[,
    .(
      manure_c_mg = sum(manure_c_mg),
      input_n_mg = sum(input_n_mg),
      input_c_with_n_mg = sum(input_c_with_n_mg),
      crop_area_ha = data.table::first(crop_area_ha)
    ),
    by = cell_keys
  ]
  if (nrow(base_dt) == 0L) {
    n <- nrow(m_sum)
    zero <- numeric(n)
    return(data.table::setDT(list(
      lon = m_sum$lon,
      lat = m_sum$lat,
      polity_code = m_sum$polity_code,
      item_prod_code = m_sum$item_prod_code,
      year = m_sum$year,
      crop_area_ha = m_sum$crop_area_ha,
      residue_c_mg = zero,
      root_c_mg = zero,
      weed_c_mg = zero,
      manure_c_mg = m_sum$manure_c_mg,
      input_n_mg = m_sum$input_n_mg,
      input_c_with_n_mg = m_sum$input_c_with_n_mg,
      residue_n_mg = zero,
      root_n_mg = zero
    )))
  }
  pos <- .scip_match_manure_rows(base_dt, m_sum, cell_keys)
  matched <- !is.na(pos)
  if (any(matched)) {
    b_pos <- pos[matched]
    mc <- base_dt$manure_c_mg
    mc[b_pos] <- mc[b_pos] + m_sum$manure_c_mg[matched]
    data.table::set(base_dt, j = "manure_c_mg", value = mc)
    in_v <- base_dt$input_n_mg
    in_v[b_pos] <- in_v[b_pos] + m_sum$input_n_mg[matched]
    data.table::set(base_dt, j = "input_n_mg", value = in_v)
    icn <- base_dt$input_c_with_n_mg
    icn[b_pos] <- icn[b_pos] + m_sum$input_c_with_n_mg[matched]
    data.table::set(base_dt, j = "input_c_with_n_mg", value = icn)
  }
  unmatched <- !matched
  if (!any(unmatched)) {
    return(base_dt)
  }
  n_u <- sum(unmatched)
  zero <- numeric(n_u)
  extra <- data.table::setDT(list(
    lon = m_sum$lon[unmatched],
    lat = m_sum$lat[unmatched],
    polity_code = m_sum$polity_code[unmatched],
    item_prod_code = m_sum$item_prod_code[unmatched],
    year = m_sum$year[unmatched],
    crop_area_ha = m_sum$crop_area_ha[unmatched],
    residue_c_mg = zero,
    root_c_mg = zero,
    weed_c_mg = zero,
    manure_c_mg = m_sum$manure_c_mg[unmatched],
    input_n_mg = m_sum$input_n_mg[unmatched],
    input_c_with_n_mg = m_sum$input_c_with_n_mg[unmatched],
    residue_n_mg = zero,
    root_n_mg = zero
  ))
  data.table::rbindlist(list(base_dt, extra), use.names = TRUE)
}

.scip_empty_output <- function(resolution) {
  keys <- if (resolution == "polity") {
    list(
      polity_code = character(),
      item_prod_code = character(),
      year = integer()
    )
  } else {
    list(
      lon = numeric(),
      lat = numeric(),
      polity_code = character(),
      item_prod_code = character(),
      year = integer()
    )
  }
  tibble::new_tibble(
    c(
      keys,
      list(
        crop_area_ha = numeric(),
        residue_c_mgc_ha_yr = numeric(),
        root_c_mgc_ha_yr = numeric(),
        weed_c_mgc_ha_yr = numeric(),
        manure_c_mgc_ha_yr = numeric(),
        total_c_input_mgc_ha_yr = numeric(),
        input_cn = numeric(),
        input_n_mgn_ha_yr = numeric(),
        residue_n_mgn_ha_yr = numeric(),
        root_n_mgn_ha_yr = numeric(),
        humified_fraction = numeric(),
        method_c_input = character(),
        method_unspatialized = character(),
        method_crop_weights = character(),
        method_manure_placement = character(),
        method_residue_anchor = character()
      )
    ),
    nrow = 0L
  )
}

.scip_finalise_wide <- function(
  gridded_wide,
  manure_rows,
  resolution,
  h,
  method,
  method_crop_weights,
  manure_placement,
  method_residue_anchor,
  stamp_methods = TRUE
) {
  dt <- data.table::setDT(as.list(gridded_wide))
  dt <- .scip_merge_cell_manure_wide(dt, manure_rows)
  .sci_check_carbon_masses(
    dt,
    c("residue_c_mg", "root_c_mg", "weed_c_mg", "manure_c_mg"),
    "carbon inputs"
  )
  keys <- if (resolution == "polity") {
    c("polity_code", "item_prod_code", "year")
  } else {
    c("lon", "lat", "polity_code", "item_prod_code", "year")
  }
  if (resolution == "polity" && nrow(dt) > 0L) {
    sum_cols <- c("crop_area_ha", .scip_wide_mass_cols())
    if (anyDuplicated(dt, by = keys) > 0L) {
      dt <- dt[, lapply(.SD, sum), by = keys, .SDcols = sum_cols]
    }
  }
  area <- dt$crop_area_ha
  n_out <- nrow(dt)
  min_area <- if (n_out > 0L) min(area) else NA_real_
  all_pos_area <- !is.na(min_area) && min_area > 0
  res_c <- dt$residue_c_mg
  root_c <- dt$root_c_mg
  weed_c <- dt$weed_c_mg
  man_c <- dt$manure_c_mg
  if (all_pos_area) {
    res_ha <- res_c / area
    root_ha <- root_c / area
    weed_ha <- weed_c / area
    man_ha <- man_c / area
    in_n_ha <- dt$input_n_mg / area
    res_n_ha <- dt$residue_n_mg / area
    root_n_ha <- dt$root_n_mg / area
  } else {
    pos_area <- area > 0
    res_ha <- data.table::fifelse(pos_area, res_c / area, 0)
    root_ha <- data.table::fifelse(pos_area, root_c / area, 0)
    weed_ha <- data.table::fifelse(pos_area, weed_c / area, 0)
    man_ha <- data.table::fifelse(pos_area, man_c / area, 0)
    in_n_ha <- data.table::fifelse(pos_area, dt$input_n_mg / area, 0)
    res_n_ha <- data.table::fifelse(pos_area, dt$residue_n_mg / area, 0)
    root_n_ha <- data.table::fifelse(pos_area, dt$root_n_mg / area, 0)
  }
  total_c <- res_c + root_c + weed_c + man_c
  hum_num <- res_c *
    h$crop_residue +
    root_c * h$root +
    weed_c * h$weed +
    man_c * h$manure
  out_cols <- list()
  for (k in keys) {
    out_cols[[k]] <- dt[[k]]
  }
  out_cols$crop_area_ha <- area
  out_cols$residue_c_mgc_ha_yr <- res_ha
  out_cols$root_c_mgc_ha_yr <- root_ha
  out_cols$weed_c_mgc_ha_yr <- weed_ha
  out_cols$manure_c_mgc_ha_yr <- man_ha
  out_cols$total_c_input_mgc_ha_yr <- res_ha + root_ha + weed_ha + man_ha
  in_n <- dt$input_n_mg
  min_n <- if (n_out > 0L) min(in_n) else NA_real_
  out_cols$input_cn <- if (!is.na(min_n) && min_n > 0) {
    dt$input_c_with_n_mg / in_n
  } else {
    data.table::fifelse(in_n > 0, dt$input_c_with_n_mg / in_n, NA_real_)
  }
  out_cols$input_n_mgn_ha_yr <- in_n_ha
  out_cols$residue_n_mgn_ha_yr <- res_n_ha
  out_cols$root_n_mgn_ha_yr <- root_n_ha
  min_tc <- if (n_out > 0L) min(total_c) else NA_real_
  out_cols$humified_fraction <- if (!is.na(min_tc) && min_tc > 0) {
    hum_num / total_c
  } else {
    data.table::fifelse(total_c > 0, hum_num / total_c, 0)
  }
  if (stamp_methods) {
    out_cols$method_c_input <- rep("humified_weighted", n_out)
    out_cols$method_unspatialized <- rep(method, n_out)
    out_cols$method_crop_weights <- rep(method_crop_weights, n_out)
    out_cols$method_manure_placement <- rep(manure_placement, n_out)
    out_cols$method_residue_anchor <- rep(method_residue_anchor, n_out)
  }
  tibble::new_tibble(out_cols, nrow = n_out)
}

.scip_can_affine_npp <- function(wide) {
  if (nrow(wide) <= 500L) {
    return(FALSE)
  }
  allowed <- c(
    "item_prod_code",
    "year",
    "region_hanpp",
    "water_regime",
    "yield_t_ha",
    "production_t",
    "area_ha"
  )
  if (!all(names(wide) %in% allowed)) {
    return(FALSE)
  }
  if (!all(c("item_prod_code", "production_t", "area_ha") %in% names(wide))) {
    return(FALSE)
  }
  all(is.finite(wide$area_ha) & wide$area_ha == 1)
}

.scip_crop_npp_direct <- function(sub, bucket_type, residue_anchor) {
  if (identical(bucket_type, "cereal")) {
    out <- sub |>
      .sci_paddy_basis(1 / .rice_milled_extraction_rate()) |>
      calculate_crop_npp(
        residue_method = .cbs_cereal_residue_method(),
        residue_anchor = residue_anchor
      ) |>
      .sci_paddy_basis(.rice_milled_extraction_rate())
    out$crop_npp_dm_t <- out$product_dm_t + out$residue_dm_t + out$root_dm_t
    return(out)
  }
  if (identical(bucket_type, "lined")) {
    return(calculate_crop_npp(
      sub,
      residue_method = .sci_residue_method(.cbs_non_cereal_residue_method()),
      residue_anchor = residue_anchor
    ))
  }
  calculate_crop_npp(sub, residue_anchor = residue_anchor)
}

.scip_crop_npp_bucket <- function(
  sub,
  bucket_type,
  residue_anchor,
  use_affine
) {
  if (!use_affine || nrow(sub) <= 200L) {
    return(.scip_crop_npp_direct(sub, bucket_type, residue_anchor))
  }
  cov_cols <- intersect(
    c("item_prod_code", "year", "region_hanpp", "water_regime"),
    names(sub)
  )
  if (length(cov_cols) == 0L) {
    return(.scip_crop_npp_direct(sub, bucket_type, residue_anchor))
  }
  y <- as.numeric(sub$production_t)
  ok_row <- is.finite(y) & y > 0
  if (sum(ok_row) <= 200L) {
    return(.scip_crop_npp_direct(sub, bucket_type, residue_anchor))
  }
  ok_idx <- which(ok_row)
  ok_y <- y[ok_idx]
  dt <- data.table::setDT(c(
    as.list(sub[ok_idx, cov_cols, drop = FALSE]),
    list(.y = ok_y)
  ))
  j_stats <- as.call(list(
    quote(list),
    .lo = call("min", as.name(".y")),
    .hi = call("max", as.name(".y")),
    .cnt = quote(.N)
  ))
  grp <- eval(call("[", quote(dt), substitute(), j_stats, by = quote(cov_cols)))
  n_g <- nrow(grp)
  y_lo <- grp[[".lo"]]
  y_hi <- grp[[".hi"]]
  cnt <- grp[[".cnt"]]
  elig <- cnt >= 4L
  if (!any(elig)) {
    return(.scip_crop_npp_direct(sub, bucket_type, residue_anchor))
  }
  e_idx <- which(elig)
  is_const <- y_lo[e_idx] == y_hi[e_idx]
  const_g <- e_idx[is_const]
  span_g <- e_idx[!is_const]
  p_gid <- c(const_g, span_g, span_g, span_g)
  p_y <- c(
    y_lo[const_g],
    y_lo[span_g],
    0.5 * (y_lo[span_g] + y_hi[span_g]),
    y_hi[span_g]
  )
  probe_in <- grp[p_gid, cov_cols, with = FALSE]
  data.table::setDF(probe_in)
  if (rlang::has_name(sub, "yield_t_ha")) {
    probe_in$yield_t_ha <- p_y
  }
  probe_in$production_t <- p_y
  probe_in$area_ha <- rep(1, length(p_y))
  probe_in <- probe_in[, names(sub), drop = FALSE]
  probe_out <- .scip_crop_npp_direct(
    tibble::as_tibble(probe_in),
    bucket_type,
    residue_anchor
  )

  n_c <- length(const_g)
  n_s <- length(span_g)
  proven <- rep(FALSE, n_g)
  g_p_lo <- rep(NA_real_, n_g)
  g_p_hi <- rep(NA_real_, n_g)
  g_r_lo <- rep(NA_real_, n_g)
  g_r_hi <- rep(NA_real_, n_g)
  g_rt_lo <- rep(NA_real_, n_g)
  g_rt_hi <- rep(NA_real_, n_g)
  g_probe_row <- rep(NA_integer_, n_g)

  if (n_c > 0L) {
    c_pos <- seq_len(n_c)
    proven[const_g] <- TRUE
    g_p_lo[const_g] <- probe_out$product_dm_t[c_pos]
    g_p_hi[const_g] <- probe_out$product_dm_t[c_pos]
    g_r_lo[const_g] <- probe_out$residue_dm_t[c_pos]
    g_r_hi[const_g] <- probe_out$residue_dm_t[c_pos]
    g_rt_lo[const_g] <- probe_out$root_dm_t[c_pos]
    g_rt_hi[const_g] <- probe_out$root_dm_t[c_pos]
    g_probe_row[const_g] <- c_pos
  }
  if (n_s > 0L) {
    i_lo <- seq.int(n_c + 1L, n_c + n_s)
    i_mid <- seq.int(n_c + n_s + 1L, n_c + 2L * n_s)
    i_hi <- seq.int(n_c + 2L * n_s + 1L, n_c + 3L * n_s)
    p0 <- probe_out$product_dm_t[i_lo]
    pm <- probe_out$product_dm_t[i_mid]
    p1 <- probe_out$product_dm_t[i_hi]
    r0 <- probe_out$residue_dm_t[i_lo]
    rm_v <- probe_out$residue_dm_t[i_mid]
    r1 <- probe_out$residue_dm_t[i_hi]
    rt0 <- probe_out$root_dm_t[i_lo]
    rtm <- probe_out$root_dm_t[i_mid]
    rt1 <- probe_out$root_dm_t[i_hi]
    aff <- is.finite(p0) &
      is.finite(p1) &
      is.finite(r0) &
      is.finite(r1) &
      is.finite(rt0) &
      is.finite(rt1) &
      r0 > 0 &
      r1 > 0 &
      rt0 > 0 &
      rt1 > 0 &
      abs(pm - 0.5 * (p0 + p1)) <= 1e-12 * pmax(1, abs(p1)) &
      abs(rm_v - 0.5 * (r0 + r1)) <= 1e-12 * pmax(1, abs(r1)) &
      abs(rtm - 0.5 * (rt0 + rt1)) <= 1e-12 * pmax(1, abs(rt1))
    aff[is.na(aff)] <- FALSE
    ok_s <- which(aff)
    if (length(ok_s) > 0L) {
      sg <- span_g[ok_s]
      proven[sg] <- TRUE
      g_p_lo[sg] <- p0[ok_s]
      g_p_hi[sg] <- p1[ok_s]
      g_r_lo[sg] <- r0[ok_s]
      g_r_hi[sg] <- r1[ok_s]
      g_rt_lo[sg] <- rt0[ok_s]
      g_rt_hi[sg] <- rt1[ok_s]
      g_probe_row[sg] <- i_lo[ok_s]
    }
  }
  if (!any(proven)) {
    return(.scip_crop_npp_direct(sub, bucket_type, residue_anchor))
  }

  g_map <- grp[, cov_cols, with = FALSE]
  data.table::set(g_map, j = ".gid", value = seq_len(n_g))
  row_gid <- rep(NA_integer_, nrow(sub))
  row_gid[ok_idx] <- g_map[dt[, cov_cols, with = FALSE], on = cov_cols][[
    ".gid"
  ]]
  use_aff_row <- !is.na(row_gid) & proven[row_gid]

  out_names <- names(probe_out)
  n_sub <- nrow(sub)
  fb_rows <- which(!use_aff_row)
  meta_cols <- setdiff(
    out_names,
    c(
      names(sub),
      "product_dm_t",
      "yield_dm_t_ha",
      "residue_dm_t",
      "root_dm_t",
      "crop_npp_dm_t"
    )
  )
  if (length(fb_rows) == 0L) {
    ag <- row_gid
    pr <- g_probe_row[ag]
    span_val <- y_hi[ag] - y_lo[ag]
    t_val <- data.table::fifelse(span_val > 0, (y - y_lo[ag]) / span_val, 0)
    p_dm <- g_p_lo[ag] + t_val * (g_p_hi[ag] - g_p_lo[ag])
    r_dm <- g_r_lo[ag] + t_val * (g_r_hi[ag] - g_r_lo[ag])
    rt_dm <- g_rt_lo[ag] + t_val * (g_rt_hi[ag] - g_rt_lo[ag])
    out_list <- vector("list", length(out_names))
    names(out_list) <- out_names
    for (col in names(sub)) {
      if (col %in% out_names) {
        out_list[[col]] <- sub[[col]]
      }
    }
    for (col in meta_cols) {
      pv <- probe_out[[col]]
      chk <- .scip_const_any(pv)
      out_list[[col]] <- if (chk$const) rep(chk$val, n_sub) else pv[pr]
    }
    out_list$product_dm_t <- p_dm
    out_list$yield_dm_t_ha <- p_dm
    out_list$residue_dm_t <- r_dm
    out_list$root_dm_t <- rt_dm
    out_list$crop_npp_dm_t <- p_dm + r_dm + rt_dm
    return(tibble::as_tibble(out_list))
  }

  out_list <- vector("list", length(out_names))
  names(out_list) <- out_names
  for (col in out_names) {
    if (col %in% names(sub)) {
      out_list[[col]] <- sub[[col]]
    } else {
      out_list[[col]] <- probe_out[[col]][rep(1L, n_sub)]
    }
  }
  aff_rows <- which(use_aff_row)
  ag <- row_gid[aff_rows]
  pr <- g_probe_row[ag]
  span_val <- y_hi[ag] - y_lo[ag]
  t_val <- data.table::fifelse(
    span_val > 0,
    (y[aff_rows] - y_lo[ag]) / span_val,
    0
  )
  p_dm <- g_p_lo[ag] + t_val * (g_p_hi[ag] - g_p_lo[ag])
  r_dm <- g_r_lo[ag] + t_val * (g_r_hi[ag] - g_r_lo[ag])
  rt_dm <- g_rt_lo[ag] + t_val * (g_rt_hi[ag] - g_rt_lo[ag])
  for (col in meta_cols) {
    out_list[[col]][aff_rows] <- probe_out[[col]][pr]
  }
  out_list$product_dm_t[aff_rows] <- p_dm
  out_list$yield_dm_t_ha[aff_rows] <- p_dm
  out_list$residue_dm_t[aff_rows] <- r_dm
  out_list$root_dm_t[aff_rows] <- rt_dm
  out_list$crop_npp_dm_t[aff_rows] <- p_dm + r_dm + rt_dm

  fb_out <- .scip_crop_npp_direct(
    sub[fb_rows, , drop = FALSE],
    bucket_type,
    residue_anchor
  )
  for (col in out_names) {
    out_list[[col]][fb_rows] <- fb_out[[col]]
  }
  tibble::as_tibble(out_list)
}

.scip_const_any <- function(x) {
  if (length(x) == 0L) {
    return(list(const = TRUE, val = x[1L]))
  }
  u1 <- x[[1L]]
  is_c <- if (is.na(u1)) {
    all(is.na(x))
  } else {
    !anyNA(x) && all(x == u1)
  }
  list(const = is_c, val = u1)
}

.scip_index_weights <- function(w) {
  if (is.null(w$weights) || !rlang::has_name(w$weights, "polity_code")) {
    return(w)
  }
  w_dt <- data.table::as.data.table(w$weights)
  if (!is.character(w_dt$polity_code)) {
    data.table::set(
      w_dt,
      j = "polity_code",
      value = as.character(w_dt$polity_code)
    )
  }
  if (!is.character(w_dt$item_prod_code)) {
    data.table::set(
      w_dt,
      j = "item_prod_code",
      value = as.character(w_dt$item_prod_code)
    )
  }
  data.table::setkeyv(w_dt, c("polity_code", "item_prod_code"))
  w$weights_dt <- whep_carry_access(w_dt, w$weights)
  w$present_keys <- .scip_present_keys(w_dt)
  w
}

.scip_present_keys <- function(weights) {
  n <- nrow(weights)
  if (n == 0L) {
    return(data.table::data.table(
      polity_code = character(),
      item_prod_code = character()
    ))
  }
  if (
    data.table::is.data.table(weights) &&
      identical(data.table::key(weights), c("polity_code", "item_prod_code"))
  ) {
    out <- unique(weights, by = c("polity_code", "item_prod_code"))
    return(data.table::setDT(list(
      polity_code = out$polity_code,
      item_prod_code = out$item_prod_code
    )))
  }
  unique(data.table::setDT(list(
    polity_code = as.character(weights$polity_code),
    item_prod_code = as.character(weights$item_prod_code)
  )))
}

.scip_match_manure_rows <- function(base_dt, m_sum, cell_keys) {
  yr0 <- base_dt$year[[1L]]
  same_yr <- !is.na(yr0) &&
    !anyNA(base_dt$year) &&
    all(base_dt$year == yr0) &&
    !anyNA(m_sum$year) &&
    all(m_sum$year == yr0)
  if (same_yr && nrow(m_sum) < nrow(base_dt)) {
    pol_u <- unique(m_sum$polity_code)
    it_u <- unique(m_sum$item_prod_code)
    n_it <- length(it_u)
    max_g <- as.double(length(pol_u)) * n_it + 1
    if (
      !anyNA(pol_u) &&
        !anyNA(it_u) &&
        max_g * 648054001 < 4.5e15
    ) {
      mc <- .scip_pack_cell_key(m_sum$lon, m_sum$lat)
      if (!is.null(mc)) {
        bp <- data.table::chmatch(base_dt$polity_code, pol_u)
        bi <- data.table::chmatch(base_dt$item_prod_code, it_u)
        cand <- which(!is.na(bp) & !is.na(bi))
        if (length(cand) == 0L) {
          return(rep(NA_integer_, nrow(m_sum)))
        }
        bc <- .scip_pack_cell_key(base_dt$lon[cand], base_dt$lat[cand])
        if (!is.null(bc)) {
          mg <- (data.table::chmatch(m_sum$polity_code, pol_u) - 1L) *
            n_it +
            data.table::chmatch(m_sum$item_prod_code, it_u)
          bg <- (bp[cand] - 1L) * n_it + bi[cand]
          m_key <- as.double(mc) * max_g + mg
          b_key <- as.double(bc) * max_g + bg
          return(cand[match(m_key, b_key)])
        }
      }
    }
  }
  b_idx <- data.table::setDT(list(
    lon = base_dt$lon,
    lat = base_dt$lat,
    polity_code = base_dt$polity_code,
    item_prod_code = base_dt$item_prod_code,
    year = base_dt$year,
    .row_id = seq_len(nrow(base_dt))
  ))
  b_idx[m_sum[, cell_keys, with = FALSE], on = cell_keys][[".row_id"]]
}

.scip_year_support_weights <- function(raw_weights, method, d, wide_chunk) {
  weights <- raw_weights
  added <- NULL
  if (method == "fodder_pattern") {
    merged <- .sci_fodder_merge(
      weights,
      d$country_grid,
      d$fodder_patterns,
      fodder_grid = d$fodder_grid
    )
    weights <- merged$weights
    added <- merged$added
  }
  w <- .scip_index_weights(list(
    weights = weights,
    fallback = NULL,
    added = added
  ))
  if (method != "drop") {
    w$fallback <- .scip_needed_fallback(
      raw_weights,
      wide_chunk,
      w$present_keys
    )
  }
  w
}

.scip_needed_fallback <- function(raw_weights, wide_chunk, present_keys) {
  if (nrow(wide_chunk) == 0L || nrow(raw_weights) == 0L) {
    return(whep_carry_access(.scip_empty_fallback(), raw_weights))
  }
  chunk_pol <- as.character(wide_chunk$polity_code)
  chunk_keys <- tibble::new_tibble(
    list(
      polity_code = chunk_pol,
      item_prod_code = as.character(wide_chunk$item_prod_code)
    ),
    nrow = length(chunk_pol)
  )
  unplaced <- if (nrow(present_keys) == 0L) {
    rep(TRUE, length(chunk_pol))
  } else {
    pres_tbl <- tibble::new_tibble(
      list(
        polity_code = present_keys$polity_code,
        item_prod_code = present_keys$item_prod_code
      ),
      nrow = nrow(present_keys)
    )
    !vctrs::vec_in(chunk_keys, pres_tbl)
  }
  if (!any(unplaced)) {
    return(whep_carry_access(.scip_empty_fallback(), raw_weights))
  }
  lost_pols <- unique(chunk_pol[unplaced])
  keep <- raw_weights$polity_code %in% lost_pols
  if (!any(keep)) {
    return(whep_carry_access(.scip_empty_fallback(), raw_weights))
  }
  sub_w <- if (all(keep)) {
    raw_weights
  } else {
    raw_weights[keep, , drop = FALSE]
  }
  whep_carry_access(.sci_cropland_weights(sub_w), raw_weights)
}

.scip_split_by_year <- function(df, yr_col = "year") {
  n <- nrow(df)
  if (n == 0L) {
    return(list())
  }
  yr <- as.integer(df[[yr_col]])
  if (!anyNA(yr)) {
    r <- rle(yr)
    vals <- r$values
    if (length(vals) == 1L) {
      out <- list(df)
      names(out) <- as.character(vals)
      return(out)
    }
    if (!anyDuplicated(vals)) {
      ends <- cumsum(r$lengths)
      starts <- ends - r$lengths + 1L
      ord <- order(vals)
      out <- lapply(ord, function(i) {
        whep_carry_access(
          vctrs::vec_slice(df, seq.int(starts[[i]], ends[[i]])),
          df
        )
      })
      names(out) <- as.character(vals[ord])
      return(out)
    }
  }
  idx_by_yr <- split(seq_len(n), yr)
  lapply(idx_by_yr, function(idx) {
    whep_carry_access(vctrs::vec_slice(df, idx), df)
  })
}

.scip_pack_cell_key <- function(lon, lat) {
  if (length(lon) == 0L) {
    return(NULL)
  }
  r_lon <- range(lon)
  r_lat <- range(lat)
  if (
    !all(is.finite(r_lon)) ||
      !all(is.finite(r_lat)) ||
      r_lon[[1L]] < -180 ||
      r_lon[[2L]] > 180 ||
      r_lat[[1L]] < -90 ||
      r_lat[[2L]] > 90
  ) {
    return(NULL)
  }
  lon100 <- lon * 100
  lat100 <- lat * 100
  lon_i <- round(lon100)
  lat_i <- round(lat100)
  if (
    max(abs(lon100 - lon_i)) >= 1e-9 ||
      max(abs(lat100 - lat_i)) >= 1e-9
  ) {
    return(NULL)
  }
  (as.integer(lon_i) + 18000L) * 18001L + (as.integer(lat_i) + 9000L)
}

.scip_empty_fallback <- function() {
  tibble::new_tibble(
    list(
      lon = numeric(0L),
      lat = numeric(0L),
      polity_code = character(0L),
      cropland_weight = numeric(0L)
    ),
    nrow = 0L
  )
}

.scip_empty_reallocated <- function(is_wide) {
  if (is_wide) {
    res <- list(
      lon = numeric(0L),
      lat = numeric(0L),
      polity_code = character(0L),
      item_prod_code = character(0L),
      year = integer(0L),
      crop_area_ha = numeric(0L)
    )
    for (col in .scip_wide_mass_cols()) {
      res[[col]] <- numeric(0L)
    }
    return(tibble::new_tibble(res, nrow = 0L))
  }
  tibble::new_tibble(
    list(
      lon = numeric(0L),
      lat = numeric(0L),
      polity_code = character(0L),
      item_prod_code = character(0L),
      year = integer(0L),
      input_type = character(0L),
      c_mass_mg = numeric(0L),
      n_mass_mg = numeric(0L),
      crop_area_ha = numeric(0L)
    ),
    nrow = 0L
  )
}
