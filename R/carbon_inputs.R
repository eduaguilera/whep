# Per-land-use-class soil carbon-input assembly (Module B, Task B2c-4). Combines
# the two carbon-input builders into the single c_inputs layer
# build_carbon_balance() consumes, keyed (lon, lat, area_code, year, land_use):
#   - cropland: build_soil_carbon_inputs() emits per CROP within cropland, so it
#     is aggregated to the cropland class by area-weighting the per-hectare
#     carbon densities (weight = the crop's harvested area) and carbon-weighting
#     the humification fraction (weight = each crop's carbon mass = density x
#     area). This is the class-level counterpart of the crop-level input.
#     Under crop groups each crop is first split into a rainfed and an
#     irrigated part (.ci_split_into_groups()): residue and root carbon per
#     hectare re-evaluated at each part's yield from the regime yield ratio
#     the nitrogen chain uses, weed and manure carbon by area.
#   - grassland + natural: build_grass_natural_carbon_inputs() already emits at
#     the class grain, so its rows pass through unchanged.
# All densities are MgC/ha/yr.

#' Assemble the per-land-use-class soil carbon inputs.
#'
#' @description
#' Build the carbon-input layer [build_carbon_balance()] consumes, keyed by
#' `(lon, lat, area_code, year, land_use)`. The cropland class aggregates the
#' per-crop cropland inputs from [build_soil_carbon_inputs()] to the class
#' grain: the class carbon density is the harvested-area-weighted mean of the
#' per-crop densities, and the humification fraction is the carbon-mass-weighted
#' mean of the per-crop fractions (mass = density times area). The grassland and
#' natural classes come from [build_grass_natural_carbon_inputs()] unchanged.
#'
#' @param resolution `"grid"` (default, per cell and class) or `"polity"`
#'   (aggregated to `area_code`, area-weighting the cropland density by the
#'   polity crop area).
#' @param years Optional integer vector of calendar years to keep. `NULL`
#'   (default) keeps every year the inputs cover. Threaded into the default
#'   [build_soil_carbon_inputs()] and [build_grass_natural_carbon_inputs()]
#'   builders so their readers slice to the requested years; ignored for inputs
#'   supplied via `data`.
#' @param data Named list of pre-loaded inputs, each falling back to its builder
#'   when absent: `cropland` (the [build_soil_carbon_inputs()] output, per cell,
#'   crop and year, with `total_c_input_mgc_ha_yr` and `humified_fraction`);
#'   `crop_area` (per cell, crop and year harvested area with columns `lon`,
#'   `lat`, `area_code`, `item_prod_code`, `year`, `crop_area_ha`, used to
#'   area-weight the crop densities); `grass_natural` (the
#'   [build_grass_natural_carbon_inputs()] output at the class grain); and
#'   optional `land_use` (per-cell class `area_ha`, used to area-weight
#'   grassland/natural polity output); and `country_grid`, the polycell support
#'   resolved to one row per cell and `area_code`, from which `crop_area` is
#'   derived when absent. It is the same support [build_soil_carbon_inputs()]
#'   reads, so the weights and the carbon they weight can never come from two
#'   different crosswalks. When
#'   `cropland` or `grass_natural` are absent the respective builder is called
#'   with the remaining members of `data`. The yield split of
#'   `crop_groups$regime` reads three more, each built when absent:
#'   `regime_ratio` ([build_regime_yield_ratio()] output; built on the crop
#'   rows that carry a share and a national yield, so pass the table
#'   [build_nitrogen_balance()] used to make both chains read one ratio);
#'   `regime_production` ([get_primary_production()] output, for each crop's
#'   national yield and the yield bounds; read for `years` and for 1961-2023
#'   when absent); and `residue_humification` (defaults to
#'   [residue_humification]), whose residue and root coefficients re-weight
#'   each part's humified fraction.
#' @param crop_groups How cropland is resolved into land-use classes, a named
#'   list validated element-wise. `method`: `"rotation_groups"` (default)
#'   resolves cropland into crop GROUPS -- herbaceous crops pooled per
#'   irrigation regime (they rotate, so nothing inside the pool is a land-use
#'   change), woody crops per species, rainfed and irrigated separate --
#'   labelled by [soc_crop_group()]; `"none"` keeps the single `cropland`
#'   class the package used before, for comparison and for a caller that
#'   wants one cropland number. The former name of `"rotation_groups"` is
#'   still accepted as a deprecated alias: it resolves to
#'   `"rotation_groups"`, with identical results, and warns once per session.
#'   `irrigation`: where each crop's irrigated share of its cell area comes
#'   from. `"spatialized"` (default) uses [build_gridded_landuse()] on the
#'   pinned spatialization inputs, crop-specific and yearly; `"none"` puts
#'   every crop in its rainfed group. Recorded in `method_c_input`. A
#'   pre-built share layer can be supplied as `data$crop_regime_share` (`lon`,
#'   `lat`, `area_code`, `item_prod_code`, `year`, `irrigated_share`).
#'   `regime`: how a crop's carbon per hectare differs between its rainfed
#'   and irrigated parts. `"yield_split"` (default) re-evaluates each part's
#'   residue and root at the part's own yield. The parts' yields keep the
#'   crop's production, with the irrigated:rainfed yield ratio `R` of the
#'   cell-crop-year that [build_nitrogen_balance()] splits synthetic
#'   nitrogen with (the bounded `ratio` of [split_regime_yield()] on
#'   [build_regime_yield_ratio()]): with irrigated share `s` and mean yield
#'   `Y`, `Y_r = Y / (1 + s (R - 1))` and `Y_i = R Y_r`. Each part carries
#'   the crop's residue and root carbon per hectare times the response of
#'   [calculate_crop_residues()] and [calculate_crop_roots()] from the
#'   crop's mean yield to the part's yield, evaluated in the part's water
#'   regime, so the model's irrigation terms (a lower residue ratio for the
#'   crop groups that respond, a lower root:shoot ratio) apply to the
#'   irrigated part. Residue and root are affine in yield, so a high-yield
#'   hectare carries less than its yield share, and with the irrigation
#'   terms the crop's residue and root carbon fall on irrigated land rather
#'   than being kept. A crop wholly in one regime is re-evaluated at its
#'   mean yield in that regime. Weed and manure carbon keep the crop's
#'   density on both parts. `"area_split"` keeps the crop's densities on
#'   both parts, the rule before the yield split. Recorded per class in
#'   `method_regime`. `uncovered_ratio`: what to do under `"yield_split"` when
#'   a dual-regime cell-crop-year has no matching ratio in `data$regime_ratio`
#'   (or `ratio_unbounded` is `NA`). `"area_split"` (default) keeps the crop's
#'   own densities on both parts and stamps `method_regime_split = "no_ratio"`.
#'   `"abort"` aborts loudly (`whep_regime_ratio_uncovered`) naming the
#'   uncovered `(polity_code, item_prod_code, year, lon, lat)` keys. Ignored
#'   when `regime = "area_split"` or `method = "none"`. `residue_anchor`: how
#'   sugar cane (`156`) and oil palm fruit (`254`) residues are priced in both
#'   the default [build_soil_carbon_inputs()] build and the regime split's
#'   per-part residue and root re-evaluation: `"ensemble"` (default, keeps the
#'   existing ensemble unchanged) or `"cbs_anchored"` (uses the
#'   commodity-balance field-measurement anchors of [get_primary_residues()];
#'   whep#1653). Recorded on cropland rows in `method_residue_anchor`.
#'
#'   **Inputs the default needs.** Unless `data$regime_ratio` and
#'   `data$regime_production` are supplied, `"yield_split"` builds the ratio
#'   with [build_regime_yield_ratio()] and the national yields with
#'   [get_primary_production()], which read: SPAM2010 ([read_spam_yields()],
#'   downloaded from Harvard Dataverse into the user cache on first use, so
#'   the first run needs network, unless `WHEP_SPAM_DIR` points at a copy);
#'   the LPJmL crop regime yields (the `lpjml-crop-regime-yield` pin, or the
#'   run in `WHEP_LPJML_RUN_DIR` when set); and the FAOSTAT pins for
#'   production, fertiliser nutrients and land use, plus the `luh2-areas`
#'   pin. `"area_split"` builds no ratio and reads none of them.
#' @param density_basis Which crop area weights the per-crop densities when
#'   they collapse to a class. `"renormalised"` (default) uses the yearly cell
#'   crop area the densities were computed on -- the FAOSTAT-renormalised area
#'   [build_soil_carbon_inputs()] returns as `crop_area_ha` -- so the class
#'   carbon mass equals the sum of the crop masses that were spatialized.
#'   `"static"` uses the time-invariant crop-pattern area split by the
#'   polycell's share of the cell, which the package used before. The two
#'   differ wherever the spatialized cell areas of a polity-crop-year do not
#'   sum to its FAOSTAT harvested area: measured on the 2010 pins over 40,065
#'   cropland cells the per-cell class density ratio renormalised/static has
#'   an area-weighted median of 0.988 (p5-p95 0.922-1.043). Recorded in
#'   `method_area_basis` on cropland rows.
#' @param method_grazing Whose grazing removes carbon from grassland and
#'   returns it as excreta; see [build_grass_natural_carbon_inputs()].
#'   `"whep"` (default) charges the class WHEP's own grass intake and applied
#'   excreta, and so needs `data$livestock_intake` and `data$excreta`;
#'   `"lpjml"` uses the model's livestock module instead and needs neither.
#' @param method_input_cn What a crop of unknown input C:N does to the C:N of
#'   the class it sits in. `"known_crops"` (default) forms the class ratio
#'   from the crops that have one, weighted by the carbon that came with them
#'   -- the rule [build_soil_carbon_inputs()] already applies one level down,
#'   where the input nitrogen totals only the components that carry a nitrogen
#'   and the carbon paired with them. `"require_all"` leaves the class ratio
#'   `NA` as soon as any one crop's is unknown, so the class takes the
#'   land-use default C:N instead of the ratio its other crops measured.
#'   Recorded in `method_input_cn` on cropland rows.
#' @inheritParams build_soil_carbon_inputs
#' @param example If `TRUE`, return a small fixture instead of reading remote
#'   data. Defaults to `FALSE`.
#' @return A tibble keyed by `(lon, lat, area_code, year, land_use)` at `"grid"`
#'   resolution (or `(area_code, year, land_use)` at `"polity"`), with
#'   `c_input_mgc_ha_yr`, `humified_fraction`, `method_c_input`, and
#'   `method_unspatialized`, `method_input_cn`, `method_crop_weights`,
#'   `method_manure_placement` and `method_residue_anchor` (all `NA` on the
#'   grassland and natural classes, which are neither spatialized from
#'   polity-crop totals nor collapsed from crops), for `land_use` in
#'   `"cropland"`, `"grassland"` and `"natural"`, plus the polity columns
#'   below. Cropland groups also carry the regime split, `NA` on the single
#'   `"cropland"` class and on grassland and natural:
#'   - `method_regime`: the `crop_groups$regime` rule, `"yield_split"` or
#'     `"area_split"`.
#'   - `method_regime_split`: the split rules of the class's crop parts,
#'     sorted and joined by `"|"`: `"yield_ratio"` (part yields from the
#'     regime yield ratio), `"trivial_rainfed_only"` and
#'     `"trivial_irrigated_only"` (the crop has one regime in the cell),
#'     `"no_ratio"` (no ratio for the cell-crop-year),
#'     `"area_no_production"` (no national yield), `"area_no_components"`
#'     (the per-crop layer has no residue and root densities),
#'     `"area_split"` (asked for) and `"no_regime_share"` (no irrigated
#'     share; booked rainfed). The last five keep the crop's own densities
#'     on both parts.
#'   - `method_residue_regime`: how the parts' residue and root were set,
#'     joined the same way: `"part_yield"` (re-evaluated at a rainfed
#'     part's yield), `"part_yield_irrigation_terms"` (re-evaluated at an
#'     irrigated part's yield, with the model's irrigation terms) or
#'     `"crop_density"` (the crop's own density).
#'   - `yield_split_c_share`: the share of the class's carbon input from crop
#'     parts re-evaluated at the part yields of the regime yield ratio (rule
#'     `"yield_ratio"`).
#'   - `method_regime_cn`: how the parts' input C:N was formed, joined the
#'     same way: `"part_input_cn"` (from the part's own components' carbon
#'     and nitrogen) or `"crop_input_cn"` (the crop's, where the per-crop
#'     layer carries no component nitrogen).
#' @inheritSection whep_polity_columns Polity columns
#' @source Cropland inputs from [build_soil_carbon_inputs()]; grassland and
#'   natural inputs from [build_grass_natural_carbon_inputs()]; assembled per
#'   the WHEP historical carbon-balance design.
#' @export
#' @examples
#' build_carbon_inputs(example = TRUE)
build_carbon_inputs <- function(
  resolution = c("grid", "polity"),
  data = list(),
  years = NULL,
  crop_groups = list(),
  density_basis = c("renormalised", "static"),
  method_grazing = c("whep", "lpjml"),
  method_unspatialized = c("fodder_pattern", "reallocate", "drop"),
  method_input_cn = c("known_crops", "require_all"),
  method_crop_weights = c("spatialized", "static"),
  method_manure_placement = c("livestock", "crop_area"),
  example = FALSE
) {
  resolution <- rlang::arg_match(resolution)
  density_basis <- rlang::arg_match(density_basis)
  method_grazing <- rlang::arg_match(method_grazing)
  method_unspatialized <- rlang::arg_match(method_unspatialized)
  method_input_cn <- rlang::arg_match(method_input_cn)
  method_crop_weights <- rlang::arg_match(method_crop_weights)
  method_manure_placement <- rlang::arg_match(method_manure_placement)
  cfg <- .ci_group_config(crop_groups)
  if (isTRUE(example)) {
    return(.example_carbon_inputs())
  }
  d <- .ci_resolve_inputs(
    data,
    years,
    cfg,
    density_basis,
    method_grazing,
    list(
      unspatialized = method_unspatialized,
      weights = method_crop_weights,
      manure = method_manure_placement
    ),
    method_input_cn
  )
  dplyr::bind_rows(d$cropland, d$grass_natural) |>
    .ci_finalise(resolution, d$land_use) |>
    tibble::as_tibble()
}

# -- Input resolution ---------------------------------------------------------

.ci_resolve_inputs <- function(
  data,
  years = NULL,
  cfg = .ci_group_config(),
  density_basis = "renormalised",
  method_grazing = "whep",
  spatial = list(unspatialized = "fodder_pattern", weights = "spatialized"),
  method_input_cn = "known_crops"
) {
  data <- .ci_normalize_data(data)
  # The static weights are only read when they are the basis; the
  # renormalised basis rides on the layer's own yearly area.
  crop_area <- if (density_basis == "static") {
    data$crop_area %||% .ci_crop_area(data)
  }
  list(
    cropland = .ci_cropland_input(
      data,
      years,
      crop_area,
      cfg,
      density_basis,
      spatial,
      method_input_cn
    ),
    crop_area = crop_area,
    grass_natural = data$grass_natural %||%
      build_grass_natural_carbon_inputs(
        data = data,
        years = years,
        method_grazing = method_grazing
      ),
    land_use = data$land_use
  )
}

.ci_normalize_data <- function(data) {
  keys <- c(
    "cropland",
    "grass_natural",
    "land_use",
    "crop_area",
    "country_grid",
    "crop_regime_share",
    "regime_ratio",
    "regime_production"
  )
  present <- intersect(keys, names(data))
  for (nm in present) {
    tbl <- data[[nm]]
    if (is.data.frame(tbl)) {
      data[[nm]] <- .cb_to_polity_only(
        tbl,
        allow_static = nm %in% c("country_grid", "crop_area")
      )
    }
  }
  data
}

# -- Cropland crop -> class aggregation ---------------------------------------

# Aggregate the per-crop cropland densities to the cropland class per cell-year.
# The class carbon density is the harvested-area-weighted mean of the per-crop
# densities; the humification fraction is the carbon-mass-weighted mean (mass =
# density x area), so a crop supplying more carbon dominates the class fraction.
# `class_area_ha` (the cell's total cropland area) is carried so the downstream
# polity aggregation can area-weight the per-hectare density and conserve mass.
# The cropland carbon-input class, collapsed to one row per cell-year.
#
# When we build the gridded inputs ourselves the collapse runs per year inside
# the gridding loop, so the pre-collapse table -- ~1.25e6 rows per simulated
# year, of which .ci_cropland_class() keeps about one in forty-two -- never
# accumulates across the span. A caller-supplied `cropland` arrives whole and is
# collapsed in one pass, as before (#624).
#
# The irrigated shares are built for the years each chunk ACTUALLY carries,
# not for the `years` argument: the production chain reads `years` as a
# range (`.build_years()` expands `c(2000, 2010)` to 2000:2010) while
# `build_gridded_landuse()` takes exact years, so shares built up front for
# the argument covered two of eleven years on a real run and booked the
# other nine wholly rainfed, with only the per-year gap count to show it.
.ci_cropland_input <- function(
  data,
  years,
  crop_area,
  cfg,
  basis = "renormalised",
  spatial = list(unspatialized = "fodder_pattern", weights = "spatialized"),
  method_input_cn = "known_crops"
) {
  anchor <- cfg$residue_anchor %||% "ensemble"
  regime <- if (identical(cfg$method, "rotation_groups")) {
    .ci_regime_context(data, years, cfg)
  }
  ctx <- list(
    data = data,
    crop_area = crop_area,
    cfg = cfg,
    basis = basis,
    method_input_cn = method_input_cn,
    regime = regime,
    share_cache = new.env(parent = emptyenv())
  )
  if (!is.null(data$cropland)) {
    .ci_check_cropland_anchor(data$cropland, cfg)
    return(.ci_collapse_cropland(data$cropland, ctx))
  }
  .sci_check_residue_anchor(data, anchor)
  .sci_build(
    "grid",
    data,
    years,
    reduce = \(cropland, year_layer = NULL) {
      .ci_collapse_cropland(cropland, ctx, year_layer = year_layer)
    },
    method = spatial$unspatialized,
    weights = spatial$weights,
    manure = spatial$manure %||% "livestock",
    residue_anchor = anchor
  )
}

.ci_check_cropland_anchor <- function(cropland, cfg) {
  if (!rlang::has_name(cropland, "method_residue_anchor")) {
    return(invisible(NULL))
  }
  anchor <- cfg$residue_anchor %||% "ensemble"
  explicit <- unique(as.character(cropland$method_residue_anchor))
  explicit <- explicit[explicit %in% c("ensemble", "cbs_anchored")]
  if (length(explicit) == 0L) {
    return(invisible(NULL))
  }
  yield_split <- identical(cfg$method, "rotation_groups") &&
    identical(cfg$regime, "yield_split")
  mismatch <- setdiff(explicit, anchor)
  if (
    length(mismatch) > 0L &&
      (yield_split || !identical(anchor, "ensemble"))
  ) {
    cli::cli_abort(
      c(
        "{.code data$cropland} carries {.field method_residue_anchor} =
         {.val {mismatch}}, which conflicts with
         {.code crop_groups$residue_anchor} = {.val {anchor}}.",
        i = "Pass matching {.code crop_groups$residue_anchor} or rebuild
             {.code data$cropland} with {.code residue_anchor = {.val {anchor}}}."
      ),
      class = "whep_ci_residue_anchor_conflict"
    )
  }
  invisible(NULL)
}

.ci_collapse_cropland <- function(cropland, ctx, year_layer = NULL) {
  shares <- .ci_regime_shares(
    ctx$data,
    unique(cropland$year),
    ctx$cfg,
    year_layer = year_layer,
    share_cache = ctx$share_cache
  )
  .ci_cropland_class(
    cropland,
    ctx$crop_area,
    shares,
    ctx$basis,
    ctx$method_input_cn,
    ctx$regime,
    residue_anchor = ctx$cfg$residue_anchor %||% "ensemble"
  )
}

.ci_cropland_class <- function(
  cropland,
  crop_area,
  shares = NULL,
  basis = "renormalised",
  method_input_cn = "known_crops",
  regime = NULL,
  residue_anchor = NULL
) {
  joined <- .ci_weighted_cropland(cropland, crop_area, basis)
  if (is.null(shares)) {
    joined <- dplyr::mutate(
      joined,
      land_use = "cropland",
      method_c_input = "humified_weighted"
    )
  } else {
    joined <- .ci_split_into_groups(joined, shares, regime)
  }
  joined <- joined |>
    ensure_columns(tibble::tibble(input_cn = numeric())) |>
    ensure_columns(tibble::tibble(
      method_unspatialized = character(),
      method_crop_weights = character(),
      method_regime = character(),
      method_regime_split = character(),
      method_residue_regime = character(),
      method_regime_cn = character(),
      method_manure_placement = character(),
      method_residue_anchor = character()
    ))
  anchor_stamp <- residue_anchor %||% regime$residue_anchor
  if (!is.null(anchor_stamp)) {
    joined$method_residue_anchor <- dplyr::coalesce(
      joined$method_residue_anchor,
      anchor_stamp
    )
  }
  .ci_collapse_class_dt(joined, basis, method_input_cn)
}

.ci_collapse_class_dt <- function(joined, basis, method_input_cn) {
  if (nrow(joined) == 0L) {
    return(.ci_empty_class_tibble())
  }
  keys <- c("lon", "lat", "polity_code", "year", "land_use")
  tot_v <- as.numeric(joined$total_c_input_mgc_ha_yr)
  hf_v <- as.numeric(joined$humified_fraction)
  cn_v <- as.numeric(joined$input_cn)
  area <- as.numeric(joined$crop_area_ha)
  c_mass <- tot_v * area
  req_all <- identical(method_input_cn, "require_all")
  cn_keep <- !is.na(cn_v) & !is.na(c_mass)
  ys_flag <- as.numeric(joined$method_regime_split %in% "yield_ratio")
  s_split <- .ci_stamp_prep(joined$method_regime_split)
  s_res <- .ci_stamp_prep(joined$method_residue_regime)
  s_cn <- .ci_stamp_prep(joined$method_regime_cn)

  dt <- data.table::data.table(
    lon = joined$lon,
    lat = joined$lat,
    polity_code = joined$polity_code,
    year = joined$year,
    land_use = joined$land_use,
    .tot_v = tot_v,
    .hf_v = hf_v,
    .cn_v = cn_v,
    .area = area,
    .c_mass = c_mass,
    .hf_c = hf_v * c_mass,
    .cn_keep = cn_keep,
    .cn_k = as.integer(cn_keep),
    .cn_w = if (req_all) c_mass else data.table::fifelse(cn_keep, c_mass, 0),
    .cn_vw = if (req_all) {
      cn_v * c_mass
    } else {
      data.table::fifelse(cn_keep, cn_v * c_mass, 0)
    },
    .rs_non_na = as.integer(!is.na(joined$method_regime_split)),
    .ys_flag = ys_flag,
    .ys_c = ys_flag * c_mass,
    .m_c = joined$method_c_input,
    .m_unsp = joined$method_unspatialized,
    .m_cw = joined$method_crop_weights,
    .m_reg = joined$method_regime,
    .m_man = joined$method_manure_placement,
    .id_sp = s_split$id,
    .lo_sp = s_split$lo,
    .hi_sp = s_split$hi,
    .id_re = s_res$id,
    .lo_re = s_res$lo,
    .hi_re = s_res$hi,
    .id_cn = s_cn$id,
    .lo_cn = s_cn$lo,
    .hi_cn = s_cn$hi
  )

  agg <- dt[,
    .(
      .sw_area = sum(.area),
      .sc_mass = sum(.c_mass),
      .shf_c = sum(.hf_c),
      .n_cn_k = sum(.cn_k),
      .sw_cn = sum(.cn_w),
      .svw_cn = sum(.cn_vw),
      .n_rs = sum(.rs_non_na),
      .sys_c = sum(.ys_c),
      .m_c = .m_c[1L],
      .m_unsp = .m_unsp[1L],
      .m_cw = .m_cw[1L],
      .m_reg = .m_reg[1L],
      .m_man = .m_man[1L],
      .lo_sp = min(.lo_sp),
      .hi_sp = max(.hi_sp),
      .lo_re = min(.lo_re),
      .hi_re = max(.hi_re),
      .lo_cn = min(.lo_cn),
      .hi_cn = max(.hi_cn)
    ),
    by = keys
  ]

  means <- .ci_collapse_means(dt, agg, keys, req_all)
  n_out <- nrow(agg)
  m_ra <- if (rlang::has_name(joined, "method_residue_anchor")) {
    as.character(joined$method_residue_anchor)
  } else {
    rep(NA_character_, nrow(joined))
  }
  tibble::tibble(
    lon = agg$lon,
    lat = agg$lat,
    polity_code = agg$polity_code,
    year = agg$year,
    land_use = agg$land_use,
    c_input_mgc_ha_yr = means$c_in,
    humified_fraction = means$hf,
    input_cn = means$cn,
    class_area_ha = agg$.sw_area,
    method_c_input = agg$.m_c,
    method_area_basis = rep(basis, n_out),
    method_input_cn = rep(method_input_cn, n_out),
    method_unspatialized = agg$.m_unsp,
    method_crop_weights = agg$.m_cw,
    yield_split_c_share = means$ys,
    method_regime = agg$.m_reg,
    method_regime_split = .ci_stamp_resolve(
      s_split,
      dt,
      agg,
      keys,
      ".id_sp",
      agg$.lo_sp,
      agg$.hi_sp
    ),
    method_residue_regime = .ci_stamp_resolve(
      s_res,
      dt,
      agg,
      keys,
      ".id_re",
      agg$.lo_re,
      agg$.hi_re
    ),
    method_regime_cn = .ci_stamp_resolve(
      s_cn,
      dt,
      agg,
      keys,
      ".id_cn",
      agg$.lo_cn,
      agg$.hi_cn
    ),
    method_manure_placement = agg$.m_man,
    method_residue_anchor = .ci_first_by_group(m_ra, joined, n_out)
  )
}

.ci_first_by_group <- function(vals, joined, n_out) {
  u <- unique(vals)
  if (length(u) == 1L) {
    return(rep(u, n_out))
  }
  dt <- data.table::data.table(
    lon = joined$lon,
    lat = joined$lat,
    polity_code = joined$polity_code,
    year = joined$year,
    land_use = joined$land_use,
    .val = vals
  )
  dt[,
    lapply(.SD, `[`, 1L),
    by = c("lon", "lat", "polity_code", "year", "land_use"),
    .SDcols = ".val"
  ][[".val"]]
}

.ci_empty_class_tibble <- function() {
  tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    year = integer(),
    land_use = character(),
    c_input_mgc_ha_yr = numeric(),
    humified_fraction = numeric(),
    input_cn = numeric(),
    class_area_ha = numeric(),
    method_c_input = character(),
    method_area_basis = character(),
    method_input_cn = character(),
    method_unspatialized = character(),
    method_crop_weights = character(),
    yield_split_c_share = numeric(),
    method_regime = character(),
    method_regime_split = character(),
    method_residue_regime = character(),
    method_regime_cn = character(),
    method_manure_placement = character(),
    method_residue_anchor = character()
  )
}

.ci_collapse_means <- function(dt, agg, keys, req_all) {
  c_in <- agg$.sc_mass / agg$.sw_area
  zero_area <- which(!is.na(agg$.sw_area) & agg$.sw_area == 0)
  if (length(zero_area) > 0L) {
    c_in[zero_area] <- dt[
      agg[zero_area, keys, with = FALSE],
      on = keys,
      .(v = mean(.tot_v)),
      by = .EACHI
    ]$v
  }

  hf <- agg$.shf_c / agg$.sc_mass
  ys <- data.table::fifelse(
    agg$.n_rs == 0L,
    NA_real_,
    agg$.sys_c / agg$.sc_mass
  )
  zero_cm <- which(!is.na(agg$.sc_mass) & agg$.sc_mass == 0)
  if (length(zero_cm) > 0L) {
    zm_vals <- dt[
      agg[zero_cm, keys, with = FALSE],
      on = keys,
      .(hf = mean(.hf_v), ys = mean(.ys_flag)),
      by = .EACHI
    ]
    hf[zero_cm] <- zm_vals$hf
    ys_zero <- agg$.n_rs[zero_cm] > 0L
    ys[zero_cm[ys_zero]] <- zm_vals$ys[ys_zero]
  }

  cn <- if (req_all) {
    out_cn <- agg$.svw_cn / agg$.sw_cn
    if (length(zero_cm) > 0L) {
      out_cn[zero_cm] <- dt[
        agg[zero_cm, keys, with = FALSE],
        on = keys,
        .(v = mean(.cn_v)),
        by = .EACHI
      ]$v
    }
    out_cn
  } else {
    out_cn <- data.table::fifelse(
      agg$.n_cn_k == 0L,
      NA_real_,
      agg$.svw_cn / agg$.sw_cn
    )
    zero_cn <- which(
      agg$.n_cn_k > 0L & !is.na(agg$.sw_cn) & agg$.sw_cn == 0
    )
    if (length(zero_cn) > 0L) {
      out_cn[zero_cn] <- dt[
        agg[zero_cn, keys, with = FALSE],
        on = keys,
        .(v = mean(.cn_v[.cn_keep])),
        by = .EACHI
      ]$v
    }
    out_cn
  }

  list(c_in = c_in, hf = hf, cn = cn, ys = ys)
}

.ci_stamp_prep <- function(x) {
  n <- length(x)
  u <- sort(unique(x[!is.na(x) & nzchar(x)]))
  max_int <- .Machine$integer.max
  if (length(u) == 0L) {
    return(list(
      u = u,
      id = rep(NA_integer_, n),
      lo = rep(max_int, n),
      hi = integer(n)
    ))
  }
  id <- match(x, u)
  list(
    u = u,
    id = id,
    lo = data.table::fifelse(is.na(id), max_int, id),
    hi = data.table::fifelse(is.na(id), 0L, id)
  )
}

.ci_stamp_resolve <- function(prep, dt, agg, keys, id_col, lo, hi) {
  n <- length(lo)
  u <- prep$u
  if (length(u) == 0L) {
    return(rep(NA_character_, n))
  }
  out <- rep(NA_character_, n)
  has_val <- hi > 0L
  single <- has_val & lo == hi
  if (any(single)) {
    out[single] <- u[hi[single]]
  }
  pair <- has_val & (hi - lo) == 1L
  if (any(pair)) {
    out[pair] <- paste0(u[lo[pair]], "|", u[hi[pair]])
  }
  multi <- which(has_val & (hi - lo) >= 2L)
  if (length(multi) > 0L) {
    m_keys <- agg[multi, keys, with = FALSE]
    m_keys[, .m_idx := seq_len(.N)]
    sub <- dt[m_keys, on = keys, nomatch = NULL]
    id_vec <- sub[[id_col]]
    sub <- unique(sub[!is.na(id_vec), c(".m_idx", id_col), with = FALSE])
    sub[, .bit := bitwShiftL(1L, sub[[id_col]] - 1L)]
    masks <- sub[, .(mask = sum(.bit)), by = ".m_idx"]
    u_masks <- unique(masks$mask)
    bits <- bitwShiftL(1L, seq_along(u) - 1L)
    u_labs <- vapply(
      u_masks,
      \(m) paste(u[bitwAnd(m, bits) != 0L], collapse = "|"),
      character(1)
    )
    out[multi[masks$.m_idx]] <- u_labs[match(masks$mask, u_masks)]
  }
  out
}

# The per-crop rows with the area that weights them. `"static"` joins the
# time-invariant crop-pattern weights (dropping any area the layer itself
# carries, so the join cannot suffix two `crop_area_ha` columns);
# `"renormalised"` keeps the layer's own yearly `crop_area_ha`, the basis
# its densities were computed on, and refuses a layer that lacks it.
.ci_weighted_cropland <- function(cropland, crop_area, basis) {
  if (basis == "renormalised") {
    if (!rlang::has_name(cropland, "crop_area_ha")) {
      cli::cli_abort(c(
        "{.arg density_basis} = {.val renormalised} needs {.field crop_area_ha}
         on the per-crop cropland layer.",
        i = "{.fn build_soil_carbon_inputs} returns it; a hand-built
             {.arg data$cropland} must carry it, or use
             {.val static}."
      ))
    }
    return(cropland)
  }
  join_keys <- c("lon", "lat", "polity_code", "item_prod_code")
  if (rlang::has_name(crop_area, "year")) {
    join_keys <- c(join_keys, "year")
  }
  cropland |>
    dplyr::select(-dplyr::any_of("crop_area_ha")) |>
    dplyr::inner_join(crop_area, by = join_keys)
}

# Fan each crop row out into its rainfed and irrigated parts and label each
# with its crop group. The area splits by the crop's irrigated share s of
# its cell area. The carbon per hectare follows what each component grows
# with:
# - Residue and root carbon are re-evaluated at the part's yield. An
#   irrigated hectare of the crop yields R times a rainfed one, R the regime
#   yield ratio of the cell-crop-year: the bounded `ratio` split_regime_yield()
#   gives on build_regime_yield_ratio() (the SPAM2010 irrigated:rainfed
#   yield ratio carried over time by synthetic N and over cells and years by
#   LPJmL, issue #1233), through the item split the nitrogen chain splits
#   synthetic N with (`.ryr_item_split()`). The parts keep the crop's
#   production: Y_r = Y / (1 + s (R - 1)) and Y_i = R Y_r. Each part's
#   residue and root carbon per hectare is the crop's times the response of
#   the package's residue and root model from the crop's mean yield to the
#   part's yield and water regime (`.rr_part_factors()`, R/regime_residue.R),
#   so the model's irrigation terms apply to the irrigated part. The residue
#   carbon here is the soil-returned residue, and the destinies are
#   yield-independent fractions, so the part's soil share is the crop's.
# - Weed and manure carbon do not follow the harvest, so both parts keep the
#   crop's own density, as the nitrogen chain splits the matching N inputs
#   by area.
# Each part's total is the sum of its four components and its humified
# fraction the carbon-weighted mean over them. Its input C:N is formed from
# its own components' carbon and nitrogen where the layer carries the
# residue, root and input nitrogen, and is the crop's otherwise
# (`method_regime_cn`). How each crop row was split is stamped in
# `method_regime_split` (see `.ci_regime_items()`), how each part's residue
# and root were set in `method_residue_regime`, and the requested rule in
# `method_regime`. A crop with no share row is wholly rainfed; that is a
# data gap worth seeing, so the count is reported rather than absorbed.
.ci_split_into_groups <- function(joined, shares, regime = NULL) {
  items <- .ci_regime_items(joined, shares, regime)
  dplyr::bind_rows(
    .ci_regime_part(items, FALSE, regime$humification),
    .ci_regime_part(items, TRUE, regime$humification)
  ) |>
    dplyr::filter(.data$crop_area_ha > 0) |>
    dplyr::mutate(
      land_use = soc_crop_group(
        as.integer(.data$item_prod_code),
        .data$irrigated
      ),
      method_c_input = "humified_weighted_rotation_groups",
      method_regime = regime$method %||% "area_split"
    ) |>
    dplyr::select(-dplyr::any_of(.ci_regime_item_cols()))
}

# The per-crop working columns of the split, dropped once the parts exist.
.ci_regime_item_cols <- function() {
  c(
    "irrigated",
    "irrigated_share",
    "has_share",
    "regime_ratio",
    "yield_mean",
    "yield_rainfed",
    "yield_irrigated",
    paste0(
      c("residue_factor_", "root_factor_", "method_residue_regime_"),
      rep(c("rainfed", "irrigated"), each = 3)
    )
  )
}

# Each crop row with its irrigated share, the regime yield ratio, the part
# yields and the factors its two parts scale residue and root carbon by.
# The rule that set them is `method_regime_split`, in the nitrogen chain's
# vocabulary:
# - "yield_ratio": both regimes, each part re-evaluated at its yield from
#   the bounded ratio;
# - "trivial_rainfed_only", "trivial_irrigated_only": one regime only, so
#   one part, re-evaluated at the crop's mean yield in that regime (the
#   irrigation terms apply to a wholly irrigated crop);
# - "no_ratio": both regimes but no ratio for the cell-crop-year;
# - "area_no_production": no national yield (no production, or none on a
#   positive area) to set the yield bounds against;
# - "area_no_components": no residue and root densities to scale (a
#   hand-supplied layer);
# - "area_split": the area split was asked for (`crop_groups$regime`);
# - "no_regime_share": no irrigated share, so wholly rainfed.
# The last five keep the crop's own densities on both parts: with no part
# yield there is nothing to re-evaluate the model at.
.ci_regime_items <- function(joined, shares, regime = NULL) {
  .check_columns(
    shares,
    c("lon", "lat", "polity_code", "item_prod_code", "year", "irrigated_share"),
    "data$crop_regime_share"
  )
  sh_dt <- data.table::data.table(
    lon = round(shares$lon, 2),
    lat = round(shares$lat, 2),
    polity_code = shares$polity_code,
    item_prod_code = as.character(shares$item_prod_code),
    year = shares$year,
    irrigated_share = as.numeric(shares$irrigated_share)
  )
  j_dt <- data.table::setDT(as.list(joined))
  if ("irrigated_share" %in% names(j_dt)) {
    j_dt[, irrigated_share := NULL]
  }
  j_dt[, `:=`(
    lon = round(lon, 2),
    lat = round(lat, 2),
    item_prod_code = as.character(item_prod_code)
  )]
  by_cols <- c("lon", "lat", "polity_code", "item_prod_code", "year")
  with_share <- sh_dt[j_dt, on = by_cols, allow.cartesian = TRUE]
  data.table::setcolorder(with_share, c(names(j_dt), "irrigated_share"))
  n_gap <- sum(is.na(with_share$irrigated_share))
  if (n_gap > 0L) {
    cli::cli_inform(c(
      i = "{n_gap} cell-crop-year{?s} carr{?ies/y} no irrigated share and
           {?is/are} booked as rainfed."
    ))
  }
  irr <- as.numeric(with_share$irrigated_share)
  with_share[, `:=`(
    has_share = !is.na(irr),
    irrigated_share = pmin(pmax(data.table::fifelse(is.na(irr), 0, irr), 0), 1)
  )]
  data.table::setDF(with_share)
  .ci_regime_factors(tibble::as_tibble(with_share), regime)
}

# The rule, ratio, mean yield and part factors of every crop row.
.ci_regime_factors <- function(rows, regime) {
  rows$method_regime_split <- .ci_regime_gate(rows, regime)
  rows$regime_ratio <- NA_real_
  rows$yield_mean <- NA_real_
  todo <- is.na(rows$method_regime_split)
  if (any(todo)) {
    bounded <- .ci_bounded_ratio(rows[todo, ], regime)
    rows$regime_ratio[todo] <- bounded$ratio
    rows$yield_mean[todo] <- bounded$yield_mean
    rows$method_regime_split[todo] <- bounded$method_regime_split
  }
  .ci_inform_unsplit(rows)
  .ci_part_factors(rows, residue_anchor = regime$residue_anchor %||% "ensemble")
}

# The part yields and the residue and root factors of both parts of every
# crop row. A part is re-evaluated where its yield is known (the rules of
# .rr_reevaluated_rules()) and it has area; every other part keeps factor 1,
# the crop's own densities.
.ci_part_factors <- function(
  rows,
  residue_anchor = c("ensemble", "cbs_anchored")
) {
  residue_anchor <- rlang::arg_match(residue_anchor)
  reevaluate <- rows$method_regime_split %in% .rr_reevaluated_rules()
  yields <- .rr_part_yields(
    rows$yield_mean,
    rows$irrigated_share,
    rows$regime_ratio
  )
  rows$yield_rainfed <- data.table::fifelse(
    reevaluate,
    yields$rainfed,
    NA_real_
  )
  rows$yield_irrigated <- data.table::fifelse(
    reevaluate,
    yields$irrigated,
    NA_real_
  )
  eval_r <- which(reevaluate & rows$irrigated_share < 1)
  eval_i <- which(reevaluate & rows$irrigated_share > 0)
  n_r <- length(eval_r)
  n_i <- length(eval_i)
  res_r <- rep(1, nrow(rows))
  root_r <- rep(1, nrow(rows))
  res_i <- rep(1, nrow(rows))
  root_i <- rep(1, nrow(rows))
  if (n_r + n_i > 0L) {
    idx <- c(eval_r, eval_i)
    part_tbl <- tibble::tibble(
      item_prod_code = rows$item_prod_code[idx],
      polity_code = as.character(rows$polity_code[idx]),
      year = rows$year[idx],
      yield_mean = rows$yield_mean[idx],
      yield_part = c(rows$yield_rainfed[eval_r], rows$yield_irrigated[eval_i]),
      water_regime = c(rep("rainfed", n_r), rep("irrigated", n_i))
    )
    factors <- .rr_part_factors(part_tbl, residue_anchor = residue_anchor)
    if (n_r > 0L) {
      r_pos <- seq_len(n_r)
      res_r[eval_r] <- factors$residue_factor[r_pos]
      root_r[eval_r] <- factors$root_factor[r_pos]
    }
    if (n_i > 0L) {
      i_pos <- seq.int(n_r + 1L, n_r + n_i)
      res_i[eval_i] <- factors$residue_factor[i_pos]
      root_i[eval_i] <- factors$root_factor[i_pos]
    }
  }
  rows$residue_factor_rainfed <- res_r
  rows$root_factor_rainfed <- root_r
  rows$residue_factor_irrigated <- res_i
  rows$root_factor_irrigated <- root_i
  rows$method_residue_regime_rainfed <- .rr_residue_stamp(reevaluate, FALSE)
  rows$method_residue_regime_irrigated <- .rr_residue_stamp(reevaluate, TRUE)
  rows
}

# The rows that cannot reach the yield split, with the reason; NA marks the
# rows that go on to it.
.ci_regime_gate <- function(rows, regime) {
  scalable <- if (
    rlang::has_name(rows, "residue_c_mgc_ha_yr") &&
      rlang::has_name(rows, "root_c_mgc_ha_yr")
  ) {
    !is.na(rows$residue_c_mgc_ha_yr) & !is.na(rows$root_c_mgc_ha_yr)
  } else {
    FALSE
  }
  area_split <- is.null(regime) || identical(regime$method, "area_split")
  dplyr::case_when(
    !rows$has_share ~ "no_regime_share",
    area_split ~ "area_split",
    !scalable ~ "area_no_components",
    .default = NA_character_
  )
}

# The bounded regime yield ratio of each crop row, its mean yield and the
# rule that gave them, from the item split the nitrogen chain shares. The
# production is the crop's national yield on its cell area -- the yield of
# the production its carbon densities were computed from; the ratio depends
# on it only through that mean yield and the irrigated share. A row with no
# national yield is "area_no_production" and never reaches the split. The
# ratio is built on this call's cells, as the country normaliser of
# build_regime_yield_ratio() pools the cells it is given, with the build's
# shared cache for the inputs that do not depend on them.
.ci_bounded_ratio <- function(rows, regime) {
  key <- c("lon", "lat", "polity_code", "item_prod_code", "year")
  row_years <- unique(as.integer(rows$year))
  nat_yield <- .ci_cached_national_yield(regime, row_years)
  cells <- data.table::data.table(
    lon = round(as.numeric(rows$lon), 2),
    lat = round(as.numeric(rows$lat), 2),
    polity_code = as.character(rows$polity_code),
    item_prod_code = as.integer(rows$item_prod_code),
    year = as.integer(rows$year),
    crop_area_ha = rows$crop_area_ha,
    irrigated_share = rows$irrigated_share
  )
  ny_dt <- data.table::as.data.table(nat_yield)
  cells <- ny_dt[cells, on = c("polity_code", "item_prod_code", "year")]
  has_yield <- !is.na(cells$yield_t_ha) & is.finite(cells$crop_area_ha)
  out <- list(
    ratio = rep(NA_real_, nrow(cells)),
    yield_mean = data.table::fifelse(has_yield, cells$yield_t_ha, NA_real_),
    method_regime_split = rep("area_no_production", nrow(cells))
  )
  if (!any(has_yield)) {
    return(out)
  }
  hy <- cells[has_yield]
  irr_ha <- hy$crop_area_ha * hy$irrigated_share
  hy[, `:=`(
    production_t = yield_t_ha * crop_area_ha,
    irrigated_ha = irr_ha,
    rainfed_ha = crop_area_ha - irr_ha
  )]
  is_unique <- !anyDuplicated(hy, by = key)
  split_in <- if (is_unique) {
    hy[, c(key, "production_t", "irrigated_ha", "rainfed_ha"), with = FALSE]
  } else {
    hy[,
      .(
        production_t = sum(production_t),
        irrigated_ha = sum(irrigated_ha),
        rainfed_ha = sum(rainfed_ha)
      ),
      by = key
    ]
  }
  data.table::setDF(split_in)
  yr_ratio <- if (!is.null(regime$ratio_by_year) && length(row_years) == 1L) {
    regime$ratio_by_year[[as.character(row_years)]] %||% regime$ratio[0L, ]
  } else if (!is.null(regime$ratio) && rlang::has_name(regime$ratio, "year")) {
    regime$ratio[regime$ratio$year %in% row_years, ]
  } else {
    regime$ratio
  }
  split <- .ryr_item_split(
    tibble::as_tibble(split_in),
    yr_ratio,
    regime$production,
    regime$ratio_data,
    uncovered_ratio = regime$uncovered_ratio %||% "area_split"
  )
  if (is_unique) {
    out$ratio[has_yield] <- split$ratio
    out$method_regime_split[has_yield] <- split$method_regime_split
  } else {
    sp_dt <- data.table::as.data.table(
      split[, c(key, "ratio", "method_regime_split"), drop = FALSE]
    )
    back <- sp_dt[hy[, key, with = FALSE], on = key]
    out$ratio[has_yield] <- back$ratio
    out$method_regime_split[has_yield] <- back$method_regime_split
  }
  out
}

.ci_cached_national_yield <- function(regime, row_years) {
  cache <- regime$cache
  if (!is.null(cache)) {
    if (is.null(cache$national_yield)) {
      production <- regime$production %||%
        get_primary_production(years = regime$years)
      cache$national_yield <- .ci_national_yield(production, NULL)
    }
    return(cache$national_yield[cache$national_yield$year %in% row_years, ])
  }
  production <- regime$production %||%
    get_primary_production(years = regime$years)
  .ci_national_yield(production, row_years)
}

.ci_national_yield <- function(production, years = NULL) {
  production <- .cb_to_polity_only(production)
  .check_columns(
    production,
    c("year", "polity_code", "item_prod_code", "unit", "value"),
    "data$regime_production"
  )
  dt <- data.table::as.data.table(production)
  keep <- dt$unit %in% c("tonnes", "ha")
  if (!is.null(years)) {
    keep <- keep & (dt$year %in% years)
  }
  dt <- dt[keep]
  if (nrow(dt) == 0L) {
    return(tibble::tibble(
      polity_code = character(),
      item_prod_code = integer(),
      year = integer(),
      yield_t_ha = numeric()
    ))
  }
  dt[, `:=`(
    .tonnes = data.table::fifelse(
      unit == "tonnes" & !is.na(value),
      as.numeric(value),
      0
    ),
    .ha = data.table::fifelse(
      unit == "ha" & !is.na(value),
      as.numeric(value),
      0
    )
  )]
  agg <- dt[,
    .(tonnes = sum(.tonnes), ha = sum(.ha)),
    by = c("polity_code", "item_prod_code", "year")
  ]
  agg <- agg[tonnes > 0 & ha > 0]
  tibble::tibble(
    polity_code = as.character(agg$polity_code),
    item_prod_code = as.integer(agg$item_prod_code),
    year = as.integer(agg$year),
    yield_t_ha = agg$tonnes / agg$ha
  )
}

# A crop row with both regimes whose densities could not be split by yield
# is a gap worth seeing, like a crop with no share row: reported, by rule.
.ci_inform_unsplit <- function(rows) {
  gap <- rows$irrigated_share > 0 &
    rows$irrigated_share < 1 &
    rows$crop_area_ha > 0 &
    rows$method_regime_split %in%
      c("no_ratio", "area_no_production", "area_no_components")
  gap <- gap %in% TRUE
  n_gap <- sum(gap)
  if (n_gap == 0L) {
    return(invisible(NULL))
  }
  counts <- table(rows$method_regime_split[gap])
  detail <- paste0(names(counts), ": ", as.integer(counts), collapse = ", ")
  cli::cli_inform(c(
    i = "{n_gap} cell-crop-year{?s} with both regimes kept the crop's carbon
         densities on both parts ({detail})."
  ))
}

# One regime's part of every crop row: its share of the crop's area, and its
# residue and root carbon per hectare scaled by its two factors.
.ci_regime_part <- function(items, irrigated, humification) {
  regime <- if (irrigated) "irrigated" else "rainfed"
  share <- if (irrigated) items$irrigated_share else 1 - items$irrigated_share
  area <- items$crop_area_ha * share
  keep <- !is.na(area) & area > 0
  if (!all(keep)) {
    items <- items[keep, , drop = FALSE]
    area <- area[keep]
  }
  if (nrow(items) == 0L) {
    items$irrigated <- logical()
    items$crop_area_ha <- numeric()
    items$method_residue_regime <- character()
    items$method_regime_cn <- character()
    return(items)
  }
  items$irrigated <- rep(irrigated, nrow(items))
  items$crop_area_ha <- area
  items$method_residue_regime <- items[[paste0(
    "method_residue_regime_",
    regime
  )]]
  .ci_scale_part(
    items,
    items[[paste0("residue_factor_", regime)]],
    items[[paste0("root_factor_", regime)]],
    humification
  )
}

.ci_scale_part <- function(x, residue_factor, root_factor, h) {
  x <- .ci_scale_part_cn(x, residue_factor, root_factor)
  scaled <- (residue_factor != 1 | root_factor != 1) %in% TRUE
  if (!any(scaled)) {
    return(x)
  }
  residue <- as.numeric(x$residue_c_mgc_ha_yr)
  root <- as.numeric(x$root_c_mgc_ha_yr)
  total <- as.numeric(x$total_c_input_mgc_ha_yr)
  hf <- as.numeric(x$humified_fraction)
  d_residue <- (residue_factor - 1) * residue
  d_root <- (root_factor - 1) * root
  new_total <- total + d_residue + d_root
  humified <- hf *
    total +
    d_residue * h$crop_residue +
    d_root * h$root
  x$residue_c_mgc_ha_yr <- data.table::fifelse(
    scaled,
    residue * residue_factor,
    residue
  )
  x$root_c_mgc_ha_yr <- data.table::fifelse(scaled, root * root_factor, root)
  x$total_c_input_mgc_ha_yr <- data.table::fifelse(scaled, new_total, total)
  x$humified_fraction <- data.table::fifelse(
    scaled & new_total > 0,
    humified / new_total,
    hf
  )
  x
}

.ci_scale_part_cn <- function(x, residue_factor, root_factor) {
  n_cols <- c(
    "residue_n_mgn_ha_yr",
    "root_n_mgn_ha_yr",
    "input_n_mgn_ha_yr",
    "input_cn"
  )
  if (!all(rlang::has_name(x, n_cols))) {
    x$method_regime_cn <- rep("crop_input_cn", nrow(x))
    return(x)
  }
  x$method_regime_cn <- rep("part_input_cn", nrow(x))
  scaled <- (residue_factor != 1 | root_factor != 1) %in% TRUE
  if (!any(scaled)) {
    return(x)
  }
  residue_n <- as.numeric(x$residue_n_mgn_ha_yr)
  root_n <- as.numeric(x$root_n_mgn_ha_yr)
  input_n <- as.numeric(x$input_n_mgn_ha_yr)
  input_cn <- as.numeric(x$input_cn)
  d_c <- data.table::fifelse(
    is.na(residue_n),
    0,
    (residue_factor - 1) * as.numeric(x$residue_c_mgc_ha_yr)
  ) +
    data.table::fifelse(
      is.na(root_n),
      0,
      (root_factor - 1) * as.numeric(x$root_c_mgc_ha_yr)
    )
  dr_n <- (residue_factor - 1) * residue_n
  dt_n <- (root_factor - 1) * root_n
  d_n <- data.table::fifelse(is.na(dr_n), 0, dr_n) +
    data.table::fifelse(is.na(dt_n), 0, dt_n)
  n <- input_n + d_n
  c_with_n <- input_cn * input_n + d_c
  x$input_cn <- data.table::fifelse(
    scaled,
    data.table::fifelse(n > 0, c_with_n / n, NA_real_),
    input_cn
  )
  x$input_n_mgn_ha_yr <- data.table::fifelse(scaled, n, input_n)
  x$residue_n_mgn_ha_yr <- data.table::fifelse(
    scaled,
    residue_n * residue_factor,
    residue_n
  )
  x$root_n_mgn_ha_yr <- data.table::fifelse(
    scaled,
    root_n * root_factor,
    root_n
  )
  x
}

# -- Crop groups: configuration and the irrigated-share layer -----------------

# Validate the crop_groups configuration element-wise. Absent elements take
# their default; unknown names or values abort, so a typo cannot silently
# select the single-class path.
.ci_group_config <- function(crop_groups = list()) {
  known <- c(
    "method",
    "irrigation",
    "regime",
    "uncovered_ratio",
    "residue_anchor"
  )
  extra <- setdiff(names(crop_groups), known)
  if (length(extra) > 0L) {
    cli::cli_abort(
      "Unknown {.arg crop_groups} element{?s}: {.val {extra}}."
    )
  }
  list(
    method = rlang::arg_match0(
      .ci_group_method_alias(crop_groups$method %||% "rotation_groups"),
      c("none", "rotation_groups"),
      arg_nm = "crop_groups$method"
    ),
    irrigation = rlang::arg_match0(
      crop_groups$irrigation %||% "spatialized",
      c("spatialized", "none"),
      arg_nm = "crop_groups$irrigation"
    ),
    regime = rlang::arg_match0(
      crop_groups$regime %||% "yield_split",
      c("yield_split", "area_split"),
      arg_nm = "crop_groups$regime"
    ),
    uncovered_ratio = rlang::arg_match0(
      crop_groups$uncovered_ratio %||% "area_split",
      c("area_split", "abort"),
      arg_nm = "crop_groups$uncovered_ratio"
    ),
    residue_anchor = rlang::arg_match0(
      crop_groups$residue_anchor %||% "ensemble",
      c("ensemble", "cbs_anchored"),
      arg_nm = "crop_groups$residue_anchor"
    )
  )
}

# `"spain_hist"` is the former name of `"rotation_groups"`. It still resolves,
# so existing calls keep working and give identical results, but it warns once
# per session and every output records the new name.
.ci_group_method_alias <- function(method) {
  if (!identical(method, "spain_hist")) {
    return(method)
  }
  cli::cli_warn(
    c(
      "{.code crop_groups = list(method = \"spain_hist\")} is deprecated.",
      i = "Use {.code crop_groups = list(method = \"rotation_groups\")}; the
           results are identical and the output records
           {.val rotation_groups}."
    ),
    class = c(
      "whep_crop_groups_method_deprecated",
      "lifecycle_warning_deprecated"
    ),
    .frequency = "once",
    .frequency_id = "whep_crop_groups_method_deprecated"
  )
  "rotation_groups"
}

# The irrigated share of each crop's cell area, per year. NULL means the
# single-class path (or, under `irrigation = "none"`, every crop rainfed, which
# the split treats as a share of zero everywhere).
.ci_regime_shares <- function(
  data,
  years,
  cfg,
  year_layer = NULL,
  share_cache = NULL
) {
  if (!identical(cfg$method, "rotation_groups")) {
    return(NULL)
  }
  if (!is.null(data$crop_regime_share)) {
    return(.ci_shares_for_years(data$crop_regime_share, years))
  }
  if (identical(cfg$irrigation, "none")) {
    return(tibble::tibble(
      lon = numeric(),
      lat = numeric(),
      polity_code = character(),
      item_prod_code = character(),
      year = integer(),
      irrigated_share = numeric()
    ))
  }
  if (!is.null(year_layer)) {
    return(.ci_layer_regime_share(year_layer))
  }
  country_grid <- if (!is.null(share_cache)) {
    if (is.null(share_cache$country_grid)) {
      share_cache$country_grid <- data$country_grid %||%
        .sci_read_country_grid(geographic_key = "polity")
    }
    share_cache$country_grid
  } else {
    data$country_grid %||% .sci_read_country_grid(geographic_key = "polity")
  }
  .ci_spatialized_regime_share(years, country_grid)
}

# What the regime split needs besides the shares, resolved once per build:
# the rule (`crop_groups$regime`), the ratio table and production a caller
# may supply (`data$regime_ratio`, `data$regime_production`, as in
# build_nitrogen_balance()), the years the national yields are read for
# when they are not -- the `years` the crop-NPP chain read its production
# for, so the read is the same one -- the residue and root humification
# coefficients the crop's humified fraction was built with, and the `data` the
# ratio is built with when none is supplied. That `data` holds one cache: the
# collapse runs once per year, and the inputs of build_regime_yield_ratio()
# that do not depend on the year's cells (SPAM, fertiliser, the LPJmL window)
# are read by the first year that needs them and reused by the others. It is
# only filled when a year builds a ratio.
.ci_regime_context <- function(data, years, cfg) {
  ratio_by_year <- if (
    identical(cfg$regime, "yield_split") &&
      !is.null(data$regime_ratio) &&
      rlang::has_name(data$regime_ratio, "year")
  ) {
    split(data$regime_ratio, data$regime_ratio$year)
  }
  list(
    method = cfg$regime,
    uncovered_ratio = cfg$uncovered_ratio %||% "area_split",
    residue_anchor = cfg$residue_anchor %||% "ensemble",
    ratio = data$regime_ratio,
    ratio_by_year = ratio_by_year,
    production = data$regime_production,
    cache = new.env(parent = emptyenv()),
    ratio_data = list(cache = new.env(parent = emptyenv())),
    years = years,
    humification = .sci_humification_lookup(
      data$residue_humification %||% whep::residue_humification
    )
  )
}

# Trim an injected share layer to the years being collapsed. A layer without
# a `year` column is passed through so the column check downstream names
# what is missing, rather than failing here on the filter.
.ci_shares_for_years <- function(shares, years) {
  if (is.null(years) || !rlang::has_name(shares, "year")) {
    return(shares)
  }
  dplyr::filter(shares, .data$year %in% years)
}

.ci_layer_regime_share <- function(layer) {
  total <- as.numeric(layer$rainfed_ha) + as.numeric(layer$irrigated_ha)
  tibble::tibble(
    lon = layer$lon,
    lat = layer$lat,
    polity_code = layer$polity_code,
    item_prod_code = layer$item_prod_code,
    year = layer$year,
    irrigated_share = data.table::fifelse(
      total > 0,
      as.numeric(layer$irrigated_ha) / total,
      0
    )
  )
}

# Crop-specific, yearly irrigated shares from the spatialization chain on its
# pinned inputs: build_gridded_landuse() allocates each crop's national
# irrigated area over cells, so the share is rainfed_ha / irrigated_ha per
# cell x crop x year -- the only source WHEP has that is both crop-specific
# and dynamic (LPJmL's cftfrac folds woody crops into one PFT and cannot
# recover species; MIRCA is a static 2000 snapshot).
#
# The cell-polity support is the carbon path's own (`.sci_read_country_grid()`,
# or the `country_grid` the caller injected), not the spatialize chain's
# `country_grid.parquet`: that file is the centroid crosswalk with no polity
# share, which `build_gridded_landuse()` refuses (S-A5), and using a second
# crosswalk here would key the regime split on different polycells than the
# carbon it splits. The engine call is `.sci_engine_crops()`, the one the
# `"spatialized"` crop weights of build_soil_carbon_inputs() make, so the crop
# geography and its irrigated split come from the same allocation (whep#1002).
.ci_spatialized_regime_share <- function(
  years,
  country_grid,
  engine_inputs = NULL
) {
  .sci_engine_crops(years, country_grid, engine_inputs) |>
    .ci_layer_regime_share()
}

# The static per-cell crop area that weights each crop's density in its class.
#
# This used to be an inner_join, which threw away every cell-crop the static
# crop-pattern layer has no row for -- re-imposing at the class step the loss
# build_soil_carbon_inputs() had just been taught to avoid, because a crop
# reallocated onto a polity's cropland cells is by definition absent from the
# pattern (whep#599). The layer now carries the area its own densities were
# -- Finalisation -------------------------------------------------------------

# Grid output keeps per-cell per-class rows; polity output aggregates to
# (area_code, year, land_use). The per-hectare density is area-weighted by the
# cell's class area (`class_area_ha`) so the polity density times the polity
# class area equals the summed grid-level carbon mass; the humification fraction
# is carbon-mass-weighted (mass = density x class area) so humified carbon is
# likewise conserved. Grassland/natural class areas are attached from
# `land_use` when supplied; a class with no available area retains the plain
# mean fallback via .ci_wmean's zero-weight guard.
.ci_finalise <- function(x, resolution, land_use = NULL) {
  # Grassland and natural rows are not spatialized from polity-crop totals and
  # are not collapsed from crops, so they carry neither the allocation rule nor
  # the class-C:N rule nor a regime split; the columns still have to exist
  # for them.
  x <- ensure_columns(
    x,
    tibble::tibble(
      method_unspatialized = character(),
      method_input_cn = character(),
      method_crop_weights = character(),
      method_regime = character(),
      method_regime_split = character(),
      yield_split_c_share = numeric(),
      method_residue_regime = character(),
      method_regime_cn = character(),
      method_manure_placement = character(),
      method_residue_anchor = character()
    )
  )
  drop_cols <- c("class_area_ha")
  if (resolution == "grid") {
    # Grouped cropland keeps its area as `group_area_ha`: the balance splits
    # the cell's LUH2 cropland over the groups in that proportion, since
    # LUH2 knows cropland but not which crops are on it.
    grouped <- .soc_is_cropland(x$land_use) & x$land_use != "cropland"
    if (any(grouped)) {
      x <- dplyr::mutate(
        x,
        group_area_ha = dplyr::if_else(grouped, .data$class_area_ha, NA_real_)
      )
    }
    return(tibble::as_tibble(dplyr::select(x, -dplyr::any_of(drop_cols))))
  }
  if (!is.null(land_use)) {
    x <- .ci_attach_land_use_area(x, land_use)
  }
  x |>
    dplyr::mutate(
      area_weight = dplyr::coalesce(.data$class_area_ha, 0),
      c_mass = .data$c_input_mgc_ha_yr * .data$area_weight
    ) |>
    dplyr::summarise(
      c_input_mgc_ha_yr = .ci_wmean(.data$c_input_mgc_ha_yr, .data$area_weight),
      humified_fraction = .ci_wmean(.data$humified_fraction, .data$c_mass),
      # The yield-split share is a share of carbon, so it is carbon-weighted
      # like the humified fraction; the rules are the union of the cells'.
      yield_split_c_share = .ci_wmean(
        .data$yield_split_c_share,
        .data$c_mass
      ),
      method_regime_split = .ci_rule_union(.data$method_regime_split),
      method_residue_regime = .ci_rule_union(.data$method_residue_regime),
      method_regime_cn = .ci_rule_union(.data$method_regime_cn),
      dplyr::across(
        dplyr::any_of(c(
          "method_c_input",
          "method_area_basis",
          "method_input_cn",
          "method_unspatialized",
          "method_crop_weights",
          "method_regime",
          "method_manure_placement",
          "method_residue_anchor"
        )),
        \(x) x[1]
      ),
      .by = c("polity_code", "year", "land_use")
    ) |>
    tibble::as_tibble()
}

# The distinct rules of a set of "|"-joined rule stamps, joined the same way.
.ci_rule_union <- function(stamps) {
  .nb_method_stamp(unlist(stringr::str_split(stamps, stringr::fixed("|"))))
}

# Supply class-area weights for grassland/natural rows from the same LUH2 layer
# consumed by the carbon balance. Cropland retains its harvested-area weight;
# unmatched classes retain the existing zero-weight/plain-mean fallback.
.ci_attach_land_use_area <- function(x, land_use) {
  areas <- land_use |>
    dplyr::mutate(
      lon = round(.data$lon, 2),
      lat = round(.data$lat, 2),
      land_use = stringr::str_to_lower(.data$land_use)
    ) |>
    dplyr::summarise(
      land_area_ha = sum(.data$area_ha),
      .by = c("lon", "lat", "polity_code", "year", "land_use")
    )
  x |>
    dplyr::left_join(
      areas,
      by = c("lon", "lat", "polity_code", "year", "land_use")
    ) |>
    dplyr::mutate(
      class_area_ha = dplyr::coalesce(
        .data$class_area_ha,
        .data$land_area_ha
      )
    ) |>
    dplyr::select(-"land_area_ha")
}

.ci_wmean <- function(value, weight) {
  if (sum(weight) == 0) {
    return(mean(value))
  }
  sum(value * weight) / sum(weight)
}

# -- Crop-area reader ---------------------------------------------------------

# Per cell-crop harvested area (ha), split between the cell's polycells by their
# share of the cell's land, from the same static support + crop_patterns
# build_soil_carbon_inputs uses (crop_patterns is time-invariant, so no year
# key). Only reached when data$crop_area is absent; country_grid and
# crop_patterns fall back to the same default readers build_soil_carbon_inputs
# uses -- `.sci_read_country_grid()` being the carbon path's shared polycell
# support -- so these weights and the cropland carbon they weight can never be
# built on two different crosswalks.
.ci_crop_area <- function(data) {
  country_grid <- data$country_grid %||%
    .sci_read_country_grid(geographic_key = "polity")
  crop_patterns <- data$crop_patterns %||% .sci_read_crop_patterns()
  cg <- .cb_to_polity_only(
    .normalize_carbon_support(country_grid),
    allow_static = TRUE
  ) |>
    dplyr::mutate(lon = round(.data$lon, 2), lat = round(.data$lat, 2))
  crop_patterns |>
    dplyr::mutate(
      lon = round(.data$lon, 2),
      lat = round(.data$lat, 2),
      item_prod_code = as.character(.data$item_prod_code)
    ) |>
    dplyr::inner_join(cg, by = c("lon", "lat")) |>
    dplyr::transmute(
      lon = .data$lon,
      lat = .data$lat,
      polity_code = .data$polity_code,
      item_prod_code = .data$item_prod_code,
      crop_area_ha = .data$crop_area_ha * .data$cell_area_frac
    )
}
