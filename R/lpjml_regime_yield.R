# LPJmL irrigated and rainfed crop yields per cell, crop and year: the ratio
# that splits a crop row's synthetic N, production N and residue removals
# between its rainfed and irrigated parts (#1233).
#
# CONFIRMED LPJmL FACTS (run inspected 2026-09-24; do not re-guess):
# - pft_harvestc.nc holds var "harvestc", "harvested carbon excluding
#   residuals", gC/m2/yr, annual, 32 CFT bands named in NamePFT (the same 32
#   names, in the same order, as cftfrac.nc). It is already a density per m2
#   of the band's OWN STAND, not of the cell, so the harvest per unit crop
#   area is pft_harvestc itself and must NOT be divided by cftfrac again.
#   Measured on global_1750-2023_spinup_300_our_inputs_lpjml611_preindustrial
#   _v2 at 2010 against the cell total in harvestc.nc:
#     * managed-grassland-only cells (4,590; no crop stand, so no residue
#       term): sum over bands of pft_harvestc x cftfrac equals harvestc.nc,
#       p5 = p50 = p95 = 1.0000. The per-cell reading (plain band sum) gives
#       median 1.50 and p95 26.0 on the same cells.
#     * all 33,230 cells with harvestc.nc > 1 gC/m2: the stand-weighted sum
#       is median 0.82 of the cell total and never above it (p95 1.000),
#       because harvestc.nc is "including residuals" -- the residue LPJmL
#       removes ("fixed_residue_remove") is in the cell total and not in
#       pft_harvestc. The plain band sum is median 31x, p95 459x.
#     * within each crop band, the log-log slope of pft_harvestc on cftfrac
#       across cells is between -0.19 and +0.44 (27 bands with harvest), not
#       the 1 a per-cell density would show.
#   This is the same per-stand convention R/lpjml_npp.R verified for pft_npp
#   and R/lpjml_hydrology.R for the per-CFT water cubes.
# - A band with zero stand fraction has no yield: pft_harvestc is exactly 0
#   there (2010: 0 cells carry harvest on a zero-area band), which is "no
#   stand", not "a stand that yielded nothing". Such bands are NA here. A
#   band WITH area and zero harvest (2010: 10,924 of 405,943 band-cells, crop
#   failure or no maturity) is a real zero and stays 0.
# - Climate before 1901: the run's CRU TS 4.09 forcing starts in 1901, and
#   LPJmL recycles the 1901-1930 window (shuffled, undetrended) for
#   1750-1900 (run README "Known gaps"; config fix_climate_interval
#   1901-1930, fix_climate_shuffle true). Land use, CO2, fertiliser and
#   deposition stay historical (landuse file 1750-2023; fertiliser, manure
#   and deposition from 1851). So pre-1901 yields are real model output of a
#   real land-use state under a recycled weather year, not a held climatology
#   of yields; `method_regime_yield` says so rather than hiding it.
# - Rainfed rice is watered: LPJmL books paddy water on the RAINFED rice band
#   too (cft_nir and cft_airrig_month both carry band 2; see
#   read_lpjml_hydrology()). Its harvest is therefore a paddy harvest, and the
#   rice irrigated:rainfed ratio is compressed toward 1 relative to a truly
#   unwatered rainfed stand. Documented, not corrected: which is right for
#   upland versus lowland rice is a science question outside this reader.
# - Run dir from Sys.getenv("WHEP_LPJML_RUN_DIR"); never hardcode a path.

#' Read LPJmL irrigated and rainfed crop yields per cell.
#'
#' @description
#' Derives the harvest per unit crop area of the rainfed and the irrigated
#' stand of each crop in each 0.5-degree cell and year from a finished LPJmL
#' run, and maps the LPJmL crop functional types (CFTs) onto WHEP production
#' items. It is the yield ratio that weights the rainfed/irrigated split of
#' a crop row's synthetic nitrogen, production nitrogen and residue removals
#' toward the more productive hectares.
#'
#' The harvest is `pft_harvestc` (harvested carbon excluding residues), which
#' LPJmL already writes per square metre of the band's own stand; it is not
#' divided by the stand fraction again. The evidence is in the header of
#' `R/lpjml_regime_yield.R`: weighted by `cftfrac`, the bands reproduce the
#' cell total in `harvestc.nc` exactly on grassland-only cells, while their
#' plain sum overshoots it 1.5 to 26 times.
#'
#' @section Which crops carry a yield:
#' Only production items mapped in [cft_mapping] to one of LPJmL's twelve
#' crop-specific CFTs (temperate and tropical cereals, rice, maize, pulses,
#' temperate and tropical roots, sugarcane, and the soybean, groundnut,
#' sunflower and rapeseed oil crops) get rows: 40 items. The other 113 mapped
#' items sit on LPJmL's `"others"` catch-all stand (fruits, vegetables, nuts,
#' fibres, stimulants, oil palm, cotton...), whose yield is that of a
#' composite rather than of the crop, and items absent from [cft_mapping]
#' (fodder crops among them) have no band at all. By default neither gets a
#' row, so a join against this layer leaves them without a yield, and the
#' caller has to decide what to use instead.
#'
#' `include_others = TRUE` adds the `"others"` stand as a crop of its own,
#' expanded to the items [cft_mapping] puts on it. Its yield is the composite
#' stand's, not the item's. The regime yield ratio uses it as the year-to-year
#' anomaly source for crops without a crop-specific CFT, where only the ratio
#' of the two regimes' yields matters; see [build_regime_yield_ratio()].
#'
#' The natural key is `item_prod_code`: each production item maps to one
#' CFT, while four `item_cbs_code`s mix CFTs across their production items
#' (2520 "Cereals, Other", temperate and tropical cereals; 2534 "Roots,
#' Other", tropical roots and an unmapped item; 2537 "Sugar beet", temperate
#' roots and an unmapped item; 2605 "Vegetables, Other", where only green
#' maize has a band). `item_cbs_code` is carried for joining, not as a key.
#'
#' @section Zero-area stands:
#' A regime whose stand fraction is zero in a cell has no harvest to divide,
#' so its yield is `NA`, not zero. A cell-crop-year gets a row when at least
#' one of the two stands has area. A stand with area and no harvest (a crop
#' that failed or never matured) keeps its real zero.
#'
#' @section Years before 1901:
#' The run's climate forcing starts in 1901, and LPJmL recycles the
#' 1901-1930 window for 1750-1900 while land use and CO2 stay historical.
#' Those years are stamped `"lpjml_band_harvest_recycled_climate"` in
#' `method_regime_yield`; later years `"lpjml_band_harvest"`.
#'
#' @section Rainfed rice:
#' LPJmL waters paddy rice on the rainfed stand too (see
#' [read_lpjml_hydrology()]), so rainfed rice yields are paddy yields and the
#' rice irrigated:rainfed ratio sits closer to one than for an unwatered
#' upland stand.
#'
#' @param years Optional integer vector of calendar years. `NULL` reads every
#'   year the run's `pft_harvestc.nc` carries. A year the run does not cover
#'   aborts, naming the coverage it has.
#' @param run_dir Path to a finished LPJmL run output directory holding
#'   `pft_harvestc.nc` and `cftfrac.nc`. `NULL` (default) uses
#'   `WHEP_LPJML_RUN_DIR`, and with neither set reads the pinned
#'   `lpjml-crop-regime-yield` layer, built from one LPJmL run together with
#'   the other LPJmL-derived pins. A run that is named but lacks either file
#'   aborts rather than falling back to the pin.
#' @param data Optional list used in place of reading a run, for testing:
#'   `harvestc` (as [read_lpjml_npp()] returns it for `"harvestc"`) and
#'   `stand_frac` (as [read_lpjml_hydrology()] returns it for
#'   `"stand_frac"`).
#' @param include_others If `TRUE`, also return LPJmL's `"others"` catch-all
#'   stand, expanded to the items [cft_mapping] puts on it. Defaults to
#'   `FALSE`, the crop-specific stands only.
#' @param example If `TRUE`, return a small fixture instead of reading a
#'   run. Defaults to `FALSE`.
#' @return A tibble with one row per cell, production item and year:
#'   - `lon`, `lat`: cell centre, 0.5-degree grid.
#'   - `year`: calendar year.
#'   - `item_prod_code`, `item_cbs_code`: the WHEP production item and its
#'     commodity balance item.
#'   - `lpjml_crop`: the LPJmL CFT the item's yield comes from.
#'   - `yield_rainfed`, `yield_irrigated`: harvested carbon, excluding
#'     residues, in grams of carbon per square metre of that regime's own
#'     stand per year; `NA` where the regime has no stand in the cell.
#'   - `method_regime_yield`: how the yields were obtained (see *Years before
#'     1901*).
#' @source LPJmL 6.1.1 (Potsdam Institute for Climate Impact Research), fork
#'   `lbm364dl/LPJmL` at git hash `e6e6c42b88354f4a0df945e55f2ccf3c4a3cb605`
#'   (as stamped in the output metadata), run
#'   `global_1750-2023_spinup_300_our_inputs_lpjml611_preindustrial_v2`,
#'   outputs `pft_harvestc.nc` and `cftfrac.nc`.
#' @export
#' @examples
#' read_lpjml_regime_yield(example = TRUE)
read_lpjml_regime_yield <- function(
  years = NULL,
  run_dir = NULL,
  data = NULL,
  include_others = FALSE,
  example = FALSE
) {
  if (isTRUE(example)) {
    return(.example_lpjml_regime_yield())
  }
  .lrg_crop_yield(years, run_dir, data, include_others) |>
    .lrg_expand_items(include_others)
}

# -- Private helpers ----------------------------------------------------------

# Per cell, LPJmL crop and year: the rainfed and irrigated per-stand yields,
# and the two stands' fractions of the cell (`stand_frac_*`, which weight the
# yields when they are aggregated over cells; `NA` where a stand is absent).
# This CFT grain is the compact form of the layer (twelve crops, or thirteen
# with "others", rather than forty items); the item expansion is a pure join
# on package data, so a pinned copy of this layer should hold this grain and
# expand on read.
.lrg_crop_yield <- function(
  years = NULL,
  run_dir = NULL,
  data = NULL,
  include_others = FALSE
) {
  if (!is.null(data)) {
    out <- .lrg_band_yield(data$harvestc, data$stand_frac, include_others)
    return(.filter_years_if_present(out, years))
  }
  run_dir <- .lrg_run_dir_or_pin(run_dir)
  if (is.null(run_dir)) {
    return(.lrg_read_pin(years, include_others))
  }
  years <- years %||% .lrg_run_years(run_dir)
  # One year at a time: a year of cftfrac is 6.4 million band-cells, and the
  # whole 274-year record at once would not fit in memory.
  purrr::map(as.integer(years), function(year) {
    .lrg_read_year(run_dir, year, include_others)
  }) |>
    dplyr::bind_rows()
}

.lrg_read_year <- function(run_dir, year, include_others = FALSE) {
  harvestc <- read_lpjml_npp("harvestc", years = year, run_dir = run_dir)
  stand_frac <- read_lpjml_hydrology(
    "stand_frac",
    run_dir = run_dir,
    years = year
  )
  .lrg_band_yield(harvestc, stand_frac, include_others)
}

# Join the per-stand harvest onto the stand fractions by band NAME (never by
# band position), keep the stands that have area, and spread the two regimes
# of each crop side by side.
.lrg_band_yield <- function(harvestc, stand_frac, include_others = FALSE) {
  hc_in <- harvestc
  sf_in <- stand_frac
  bands <- .lrg_crop_bands(include_others)
  band_names <- bands$band_name
  n_bands <- length(band_names)
  m_h <- match(harvestc$name_pft, band_names)
  m_s <- match(stand_frac$band_name, band_names)
  miss_h <- tabulate(m_h, nbins = n_bands) == 0L
  miss_s <- tabulate(m_s, nbins = n_bands) == 0L
  if (any(miss_h) || any(miss_s)) {
    missing_h <- band_names[miss_h]
    missing_s <- band_names[miss_s]
    cli::cli_abort(
      c(
        "The LPJmL run does not carry every crop band this layer needs.",
        x = "Absent from {.file pft_harvestc.nc}: {.val {missing_h}}.",
        x = "Absent from {.file cftfrac.nc}: {.val {missing_s}}.",
        i = "Bands are matched by name against
             {.file inst/extdata/lpjml_cft_bands.csv}."
      ),
      class = "whep_lpjml_regime_yield_bands"
    )
  }

  sf_val <- stand_frac$value
  keep_s <- which(!is.na(m_s) & is.finite(sf_val) & sf_val > 0)
  if (length(keep_s) == 0L) {
    return(whep_carry_access(.lrg_crop_prototype(), hc_in, sf_in))
  }

  s_lon <- stand_frac$lon[keep_s]
  s_lat <- stand_frac$lat[keep_s]
  s_yr <- stand_frac$year[keep_s]
  s_b <- m_s[keep_s]
  s_sf <- sf_val[keep_s]
  if (!identical(typeof(s_lon), typeof(harvestc$lon))) {
    s_lon <- vctrs::vec_cast_common(s_lon, harvestc$lon[0L])[[1L]]
  }
  if (!identical(typeof(s_lat), typeof(harvestc$lat))) {
    s_lat <- vctrs::vec_cast_common(s_lat, harvestc$lat[0L])[[1L]]
  }
  if (!identical(typeof(s_yr), typeof(harvestc$year))) {
    s_yr <- vctrs::vec_cast_common(s_yr, harvestc$year[0L])[[1L]]
  }

  fast_out <- .lrg_band_yield_lut(
    s_lon,
    s_lat,
    s_yr,
    s_b,
    s_sf,
    harvestc,
    m_h,
    bands
  )
  if (!is.null(fast_out)) {
    return(whep_carry_access(fast_out, hc_in, sf_in))
  }

  keep_h <- which(!is.na(m_h))
  h_lon <- harvestc$lon[keep_h]
  h_lat <- harvestc$lat[keep_h]
  h_yr <- harvestc$year[keep_h]
  if (!identical(typeof(s_lon), typeof(h_lon))) {
    h_lon <- vctrs::vec_cast(h_lon, s_lon[0L])
  }
  if (!identical(typeof(s_lat), typeof(h_lat))) {
    h_lat <- vctrs::vec_cast(h_lat, s_lat[0L])
  }
  if (!identical(typeof(s_yr), typeof(h_yr))) {
    h_yr <- vctrs::vec_cast(h_yr, s_yr[0L])
  }

  s_dt <- data.table::setDT(list(
    lon = s_lon,
    lat = s_lat,
    year = s_yr,
    .lrg_b = s_b,
    stand_frac = s_sf
  ))
  h_dt <- data.table::setDT(list(
    lon = h_lon,
    lat = h_lat,
    year = h_yr,
    .lrg_b = m_h[keep_h],
    harvest = harvestc$value[keep_h]
  ))
  joined <- h_dt[
    s_dt,
    on = c("lon", "lat", "year", ".lrg_b"),
    allow.cartesian = TRUE
  ]
  .lrg_check_harvest_present(joined)

  b_idx <- joined[[".lrg_b"]]
  crop_vec <- bands$lpjml_crop[b_idx]
  is_irrig <- bands$regime[b_idx] == "irrigated"
  key_tbl <- tibble::new_tibble(
    list(
      lon = joined$lon,
      lat = joined$lat,
      year = joined$year,
      lpjml_crop = crop_vec
    ),
    nrow = nrow(joined)
  )
  grp <- vctrs::vec_group_id(key_tbl)
  n_g <- attr(grp, "n")
  if (is.null(n_g)) {
    n_g <- max(grp)
  }
  rf_pos <- which(!is_irrig)
  ir_pos <- which(is_irrig)
  rf_g <- grp[rf_pos]
  ir_g <- grp[ir_pos]

  if (anyDuplicated(rf_g) == 0L && anyDuplicated(ir_g) == 0L) {
    out <- .lrg_scatter_regimes(
      joined$lon,
      joined$lat,
      joined$year,
      crop_vec,
      joined$harvest,
      joined$stand_frac,
      grp,
      n_g,
      rf_pos,
      ir_pos
    )
    return(whep_carry_access(out, hc_in, sf_in))
  }

  stands_tbl <- tibble::new_tibble(
    list(
      lon = joined$lon,
      lat = joined$lat,
      year = joined$year,
      lpjml_crop = crop_vec,
      regime = bands$regime[b_idx],
      harvest = joined$harvest,
      stand_frac = joined$stand_frac
    ),
    nrow = nrow(joined)
  )
  whep_carry_access(.lrg_spread_regimes(stands_tbl), hc_in, sf_in)
}

.lrg_band_yield_lut <- function(
  s_lon,
  s_lat,
  s_yr,
  s_b,
  s_sf,
  harvestc,
  m_h,
  bands
) {
  u_lon <- unique(s_lon)
  u_lat <- unique(s_lat)
  u_yr <- unique(s_yr)
  if (anyNA(u_lon) || anyNA(u_lat) || anyNA(u_yr)) {
    return(NULL)
  }
  n_lon <- length(u_lon)
  n_lat <- length(u_lat)
  n_yr <- length(u_yr)
  n_bands <- nrow(bands)
  max_key <- as.double(n_lon) *
    as.double(n_lat) *
    as.double(n_yr) *
    as.double(n_bands)
  if (!is.finite(max_key) || max_key > 10000000) {
    return(NULL)
  }
  hl <- match(harvestc$lon, u_lon)
  ha <- match(harvestc$lat, u_lat)
  hy_raw <- harvestc$year
  if (n_yr == 1L) {
    all_yr <- !anyNA(hy_raw) && all(hy_raw == u_yr[[1L]])
    if (all_yr && !anyNA(hl) && !anyNA(ha)) {
      h_keep <- which(!is.na(m_h))
    } else {
      h_keep <- which(
        !is.na(m_h) &
          !is.na(hl) &
          !is.na(ha) &
          !is.na(hy_raw) &
          hy_raw == u_yr[[1L]]
      )
    }
    h_key <- ((hl[h_keep] - 1L) * n_lat + (ha[h_keep] - 1L)) *
      n_bands +
      m_h[h_keep]
    rm(hl, ha, hy_raw)
    s_ci <- (match(s_lon, u_lon) - 1L) * n_lat + (match(s_lat, u_lat) - 1L)
  } else {
    hy <- match(hy_raw, u_yr)
    h_keep <- which(!is.na(m_h) & !is.na(hl) & !is.na(ha) & !is.na(hy))
    n_cells <- n_lon * n_lat
    h_key <- ((hy[h_keep] - 1L) *
      n_cells +
      (hl[h_keep] - 1L) * n_lat +
      (ha[h_keep] - 1L)) *
      n_bands +
      m_h[h_keep]
    rm(hl, ha, hy, hy_raw)
    s_ci <- (match(s_yr, u_yr) - 1L) *
      n_cells +
      (match(s_lon, u_lon) - 1L) * n_lat +
      (match(s_lat, u_lat) - 1L)
  }
  lut <- integer(as.integer(max_key))
  lut[h_key] <- h_keep
  n_hk <- length(h_key)
  rm(h_key, h_keep)
  if (sum(lut > 0L) != n_hk) {
    return(NULL)
  }
  h_idx <- lut[s_ci * n_bands + s_b]
  rm(lut)
  harvest <- rep(NA_real_, length(s_ci))
  ok <- h_idx > 0L
  harvest[ok] <- harvestc$value[h_idx[ok]]
  .lrg_check_harvest_present(list(harvest = harvest))

  u_crops <- unique(bands$lpjml_crop)
  n_crops <- length(u_crops)
  crop_id <- match(bands$lpjml_crop, u_crops)[s_b]
  is_irrig <- (bands$regime == "irrigated")[s_b]
  cg_key <- s_ci * n_crops + crop_id
  u_cg <- unique(cg_key)
  grp <- match(cg_key, u_cg)
  rf_pos <- which(!is_irrig)
  ir_pos <- which(is_irrig)
  if (anyDuplicated(grp[rf_pos]) > 0L || anyDuplicated(grp[ir_pos]) > 0L) {
    return(NULL)
  }
  .lrg_scatter_regimes(
    s_lon,
    s_lat,
    s_yr,
    bands$lpjml_crop[s_b],
    harvest,
    s_sf,
    grp,
    length(u_cg),
    rf_pos,
    ir_pos
  )
}

.lrg_scatter_regimes <- function(
  lon,
  lat,
  year,
  crop_vec,
  harvest,
  stand_frac,
  grp,
  n_g,
  rf_pos,
  ir_pos
) {
  first_idx <- which(!duplicated(grp))
  y_rf <- rep(NA_real_, n_g)
  y_ir <- rep(NA_real_, n_g)
  sf_rf <- rep(NA_real_, n_g)
  sf_ir <- rep(NA_real_, n_g)
  if (length(rf_pos) > 0L) {
    rf_g <- grp[rf_pos]
    y_rf[rf_g] <- as.double(harvest[rf_pos])
    sf_rf[rf_g] <- as.double(stand_frac[rf_pos])
  }
  if (length(ir_pos) > 0L) {
    ir_g <- grp[ir_pos]
    y_ir[ir_g] <- as.double(harvest[ir_pos])
    sf_ir[ir_g] <- as.double(stand_frac[ir_pos])
  }
  yr_out <- year[first_idx]
  tibble::new_tibble(
    list(
      lon = lon[first_idx],
      lat = lat[first_idx],
      year = yr_out,
      lpjml_crop = crop_vec[first_idx],
      yield_rainfed = y_rf,
      yield_irrigated = y_ir,
      stand_frac_rainfed = sf_rf,
      stand_frac_irrigated = sf_ir,
      method_regime_yield = .lrg_method(yr_out)
    ),
    nrow = n_g
  )
}

# One row per cell, crop and year with the two regimes' yields side by side.
# A regime with no stand in the cell has no row going in and comes out NA.
.lrg_spread_regimes <- function(stands) {
  stands |>
    dplyr::select(
      "lon",
      "lat",
      "year",
      "lpjml_crop",
      "regime",
      yield = "harvest",
      "stand_frac"
    ) |>
    tidyr::pivot_wider(
      names_from = "regime",
      values_from = c("yield", "stand_frac"),
      names_glue = "{.value}_{regime}"
    ) |>
    dplyr::mutate(method_regime_yield = .lrg_method(.data$year)) |>
    ensure_columns(.lrg_crop_prototype(), extra = "drop")
}

.lrg_crop_prototype <- function() {
  tibble::tibble(
    lon = double(),
    lat = double(),
    year = integer(),
    lpjml_crop = character(),
    yield_rainfed = double(),
    yield_irrigated = double(),
    stand_frac_rainfed = double(),
    stand_frac_irrigated = double(),
    method_regime_yield = character()
  )
}

# Attach every production item that maps to each LPJmL crop.
.lrg_expand_items <- function(crop_yield, include_others = FALSE) {
  items <- .lrg_item_bands(include_others)
  if (nrow(crop_yield) == 0L || nrow(items) == 0L) {
    return(.lrg_empty_items(crop_yield))
  }
  u_crops <- unique(items$lpjml_crop)
  ic <- match(items$lpjml_crop, u_crops)
  ord <- order(ic)
  item_prod <- items$item_prod_code[ord]
  item_cbs <- items$item_cbs_code[ord]
  lens <- tabulate(ic, nbins = length(u_crops))
  starts <- cumsum(c(1L, lens[-length(lens)]))

  c_idx <- match(crop_yield$lpjml_crop, u_crops)
  keep <- which(!is.na(c_idx))
  if (length(keep) == 0L) {
    return(.lrg_empty_items(crop_yield))
  }
  c_matched <- c_idx[keep]
  counts <- lens[c_matched]
  row_idx <- rep.int(keep, counts)
  item_idx <- sequence(counts, from = starts[c_matched])
  rm(c_idx, keep, c_matched, counts)
  n_out <- length(row_idx)
  out_cols <- list(
    lon = crop_yield$lon[row_idx],
    lat = crop_yield$lat[row_idx],
    year = crop_yield$year[row_idx],
    item_prod_code = item_prod[item_idx],
    item_cbs_code = item_cbs[item_idx],
    lpjml_crop = crop_yield$lpjml_crop[row_idx],
    yield_rainfed = crop_yield$yield_rainfed[row_idx],
    yield_irrigated = crop_yield$yield_irrigated[row_idx],
    method_regime_yield = crop_yield$method_regime_yield[row_idx]
  )
  rm(row_idx, item_idx)
  out <- tibble::new_tibble(out_cols, nrow = n_out)
  whep_carry_access(out, crop_yield)
}

.lrg_empty_items <- function(crop_yield) {
  out <- tibble::new_tibble(
    list(
      lon = crop_yield$lon[0L],
      lat = crop_yield$lat[0L],
      year = crop_yield$year[0L],
      item_prod_code = integer(0L),
      item_cbs_code = integer(0L),
      lpjml_crop = character(0L),
      yield_rainfed = double(0L),
      yield_irrigated = double(0L),
      method_regime_yield = character(0L)
    ),
    nrow = 0L
  )
  whep_carry_access(out, crop_yield)
}

# The rainfed and irrigated band of each crop-specific LPJmL CFT, read from
# the band vocabulary in inst/extdata/lpjml_cft_bands.csv. Grassland and the
# two bioenergy stands are not crops, and "others" is LPJmL's catch-all stand,
# whose yield is that of a composite rather than of any one item; it is kept
# only on request (`include_others`), for the regime yield ratio's anomaly.
.lrg_crop_bands <- function(include_others = FALSE) {
  path <- system.file("extdata", "lpjml_cft_bands.csv", package = "whep")
  excluded <- .lrg_non_crop_bands()
  if (isTRUE(include_others)) {
    excluded <- setdiff(excluded, "others")
  }
  utils::read.csv(path, stringsAsFactors = FALSE) |>
    tibble::as_tibble() |>
    dplyr::filter(
      .data$output == "pft_harvestc",
      !.data$crop %in% excluded
    ) |>
    dplyr::transmute(
      band_name = .data$band_name,
      regime = .data$regime,
      lpjml_crop = .data$crop
    )
}

.lrg_non_crop_bands <- function() {
  c("grassland", "biomass grass", "biomass tree", "others")
}

# Production items -> LPJmL crop, via cft_mapping's `cft_lpjml` (underscored,
# "temperate_cereals") against the band vocabulary's crop ("temperate
# cereals"), plus each item's commodity balance code.
.lrg_item_bands <- function(include_others = FALSE) {
  crops <- unique(.lrg_crop_bands(include_others)$lpjml_crop)
  cbs <- whep::items_prod_full |>
    dplyr::transmute(
      item_prod_code = .as_integer_quiet(.data$item_prod_code),
      item_cbs_code = .as_integer_quiet(.data$item_cbs_code)
    ) |>
    dplyr::filter(!is.na(.data$item_prod_code)) |>
    dplyr::distinct()
  whep::cft_mapping |>
    dplyr::transmute(
      item_prod_code = as.integer(.data$item_prod_code),
      lpjml_crop = stringr::str_replace_all(.data$cft_lpjml, "_", " ")
    ) |>
    dplyr::filter(.data$lpjml_crop %in% crops) |>
    dplyr::left_join(cbs, by = "item_prod_code") |>
    dplyr::select("item_prod_code", "item_cbs_code", "lpjml_crop")
}

# Every crop band must be present, by name, in both inputs. A run configured
# with a different band set then fails here rather than silently leaving a
# crop without a regime.
.lrg_check_bands <- function(harvest_names, stand_names, bands) {
  missing_h <- setdiff(bands$band_name, harvest_names)
  missing_s <- setdiff(bands$band_name, stand_names)
  if (length(missing_h) == 0L && length(missing_s) == 0L) {
    return(invisible(TRUE))
  }
  cli::cli_abort(
    c(
      "The LPJmL run does not carry every crop band this layer needs.",
      x = "Absent from {.file pft_harvestc.nc}: {.val {missing_h}}.",
      x = "Absent from {.file cftfrac.nc}: {.val {missing_s}}.",
      i = "Bands are matched by name against
           {.file inst/extdata/lpjml_cft_bands.csv}."
    ),
    class = "whep_lpjml_regime_yield_bands"
  )
}

# A stand with area but no harvest value means the two files do not describe
# the same cells; refuse rather than turn the gap into a missing yield.
.lrg_check_harvest_present <- function(stands) {
  n_gap <- sum(!is.finite(stands$harvest))
  if (n_gap == 0L) {
    return(invisible(TRUE))
  }
  cli::cli_abort(
    c(
      "{n_gap} crop stand{?s} with area in {.file cftfrac.nc} ha{?s/ve} no
       finite harvest in {.file pft_harvestc.nc}.",
      i = "The two outputs should cover the same cells; check they come from
           the same run."
    ),
    class = "whep_lpjml_regime_yield_gap"
  )
}

# First year of the run's observed climate forcing (CRU TS 4.09 starts in
# 1901); earlier years run on the recycled 1901-1930 window.
.lrg_climate_first_year <- function() {
  1901L
}

.lrg_method <- function(year) {
  out <- rep("lpjml_band_harvest", length(year))
  na_m <- is.na(year)
  if (any(na_m)) {
    out[na_m] <- NA_character_
  }
  out[!na_m & year < .lrg_climate_first_year()] <-
    "lpjml_band_harvest_recycled_climate"
  out
}

# The run directory, or an abort naming what to set. There is deliberately no
# pin fallback: no `lpjml-crop-regime-yield` pin has been published, and a
# pin cannot be registered in whep_inputs.csv without its board URL and
# version.
.lrg_resolve_run_dir <- function(run_dir) {
  resolved <- .resolve_whep_path(
    run_dir,
    "WHEP_LPJML_RUN_DIR",
    label = "LPJmL run to derive the regime yields from",
    arg = "run_dir",
    class = "whep_lpjml_regime_yield_no_run"
  )
  files <- file.path(resolved, c("pft_harvestc.nc", "cftfrac.nc"))
  absent <- basename(files[!file.exists(files)])
  if (length(absent) > 0L) {
    cli::cli_abort(
      c(
        "The LPJmL run lacks {.file {absent}}.",
        i = "Run directory: {.file {resolved}}.",
        i = "Both {.file pft_harvestc.nc} and {.file cftfrac.nc} are needed;
             there is no substitute for either."
      ),
      class = "whep_lpjml_regime_yield_no_run"
    )
  }
  resolved
}

# The run to derive the layer from: an explicit `run_dir`, else
# `WHEP_LPJML_RUN_DIR`, else NULL, meaning the pinned layer is read instead,
# as for the other LPJmL-derived layers. A run that is named but incomplete
# still aborts: it is never silently swapped for the pin.
.lrg_run_dir_or_pin <- function(run_dir) {
  if (
    is.null(run_dir) &&
      is.null(.resolve_whep_path(NULL, "WHEP_LPJML_RUN_DIR", required = FALSE))
  ) {
    return(NULL)
  }
  .lrg_resolve_run_dir(run_dir)
}

# The pinned crop-grain layer (`lpjml-crop-regime-yield`, built by the
# whep_inputs project's regenerate_whep_lpjml_pins() from one LPJmL run with
# the other LPJmL-derived pins). It carries the "others" stand, dropped here
# unless asked for.
.lrg_read_pin <- function(years = NULL, include_others = FALSE) {
  out <- .read_input(
    "lpjml-crop-regime-yield",
    years = years,
    year_col = if (is.null(years)) NULL else "year"
  ) |>
    tibble::as_tibble() |>
    .filter_years_if_present(years)
  if (isTRUE(include_others)) {
    return(out)
  }
  dplyr::filter(out, .data$lpjml_crop != "others")
}

# Every calendar year pft_harvestc.nc carries, read from its own time axis.
.lrg_run_years <- function(run_dir) {
  rlang::check_installed("ncdf4")
  nc <- ncdf4::nc_open(file.path(run_dir, "pft_harvestc.nc"))
  on.exit(ncdf4::nc_close(nc))
  first_year <- .lpjml_resolve_first_year(nc, NULL, "pft_harvestc.nc")
  first_year + seq_len(nc$dim[["time"]]$len) - 1L
}
