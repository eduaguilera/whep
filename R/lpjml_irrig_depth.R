# Annual irrigation depth per cell, crop and water regime, from LPJmL's
# per-crop monthly applied irrigation. It is the irrigation half of the water
# term WHEP puts into the IPCC 2019 wet/dry climate test, whose thresholds
# compare annual water with potential evapotranspiration (2019 Refinement,
# Vol. 4, Chapter 11, footnotes to Table 11.1, p. 11.13, and Table 11.3,
# p. 11.26). Counting the water applied to irrigated land as well as the
# precipitation is WHEP's choice; precipitation alone stays selectable in the
# classifier. Rainfed land receives no irrigation by definition of its regime.
#
# CONFIRMED LPJmL FACTS (run inspected 2026-10-05; do not re-guess):
# - cft_airrig_month.nc holds var "irrig", "CFT-specific applied irrigation",
#   mm/month, 32 bands named in NamePFT exactly as cftfrac.nc names them. It
#   is a density per square metre of the band's OWN STAND (the section "Per-CFT
#   cubes are per-STAND densities" of read_lpjml_hydrology()), so the twelve
#   months summed are the depth applied to the irrigated stand in a year, and
#   that depth times cftfrac is the same water spread over the whole cell.
# - Rainfed rice is watered: LPJmL books paddy water on the RAINFED rice band
#   (read_lpjml_hydrology(), section "Rainfed rice carries applied water").
#   This layer keeps that depth beside the irrigated one at the crop grain,
#   so it stays visible, and the regime rows give rainfed land zero, as the
#   regime defines it.
# - Every LPJmL output carries global attributes `source` (the model version,
#   "LPJmL C Version 6.1.1"), `GIT_hash` (the model source) and `history`
#   (the start time and configuration of the simulation). They are the run's
#   vintage, stamped on every row.
# - cft_airrig_month first exists in the run of 2026-08-27, whose cube put
#   every crop's water on one band; read_lpjml_hydrology() refuses that cube
#   (.hydro_check_band_spread()). The rerun started 2026-08-31 is the first
#   usable vintage (whep#916). Earlier runs have no cft_airrig_month.nc at all,
#   and there is no substitute for it: the crop-less mirrig.nc cannot say which
#   crop received the water.
# - Climate before 1901: the run's forcing starts in 1901 and LPJmL recycles
#   the 1901-1930 window for earlier years (see R/lpjml_regime_yield.R), so a
#   pre-1901 depth is the model's irrigation of a historical land-use state
#   under recycled weather, stamped "_recycled_climate".
# - Run dir from Sys.getenv("WHEP_LPJML_RUN_DIR"); never hardcode a path.

# Annual irrigation depth per cell, polity, commodity balance item, year and
# water regime: the table the wet/dry classifier adds to precipitation.
#
# `areas`: WHEP's own regime areas, the hectares the N chain splits
# (`lon`, `lat`, `area_code`, `item_prod_code`, `year`, `rainfed_ha`,
# `irrigated_ha`), as `.sci_engine_crops()` builds them. They give the rows
# (an irrigated row where the item's irrigated hectares are positive, a
# rainfed row where its rainfed hectares are) and the weights of the pooled
# items below. `years` defaults to the years `areas` carries.
#
# Returns `irrig_mm` (mm/yr per square metre of the irrigated stand; 0 on
# rainfed rows), `method_irrig_depth`, `lpjml_crop` (the LPJmL crops the depth
# comes from, "+"-joined) and the vintage stamps `lpjml_version`,
# `lpjml_git_hash` and `lpjml_run`. `method_irrig_depth` is one of:
# - "lpjml_airrig_stand": the item's own LPJmL crop;
# - "lpjml_crop_proxy": another named LPJmL crop stands in for the item, per
#   regime_yield_crop_mapping (fodder crops, for example);
# - "lpjml_others_proxy": the item sits on LPJmL's "others" stand, a
#   composite of minor crops, so its depth is that composite's;
# - "no_irrigated_stand": a production item irrigated in WHEP has no
#   irrigated stand of its LPJmL crop in the cell, so there is no depth
#   (`irrig_mm` NA);
# - "no_band": an irrigated production item has no LPJmL crop at all
#   (`irrig_mm` NA);
# - "rainfed_regime": a rainfed row, 0 by definition.
# The three LPJmL methods carry the suffix "_recycled_climate" before 1901.
#
# Where a commodity balance item pools production items on several LPJmL
# crops, the depth is the mean of their crops' depths weighted by WHEP's own
# irrigated hectares of each production item in the cell, the rule by which
# the regime split sums production items to the balance item. LPJmL's stand
# area is not a weight: it pools a whole LPJmL crop (all maize, say) into
# whichever minor item shares the crop.
.lpjml_irrig_depth <- function(
  areas,
  years = NULL,
  run_dir = NULL,
  data = NULL
) {
  areas <- .lid_check_areas(areas)
  years <- years %||% sort(unique(areas$year))
  areas <- whep_carry_access(
    vctrs::vec_slice(areas, areas$year %in% years),
    areas
  )
  if (nrow(areas) == 0L) {
    return(whep_carry_access(.lid_output_prototype(), areas, data))
  }
  crop <- .lid_crop_depth(years, run_dir, data)
  vintage <- .lid_vintage_of(crop)
  irrig_areas <- whep_carry_access(
    vctrs::vec_slice(
      areas,
      !is.na(areas$irrigated_ha) & areas$irrigated_ha > 0
    ),
    areas
  )
  irrig_areas |>
    .lid_item_depth(crop = crop) |>
    .lid_cbs_depth() |>
    .lid_regime_rows(areas = areas, vintage = vintage)
}

# -- Crop grain ---------------------------------------------------------------

# Per cell, LPJmL crop and year: the annual applied depth on the irrigated
# and on the rainfed stand (`irrig_mm_irrigated`, `irrig_mm_rainfed`, mm/yr
# per square metre of that stand; NA where the stand is absent), both stand
# fractions of the cell, and the run's vintage stamps. This is the compact
# form of the layer (thirteen crops, "others" included, rather than one row
# per item), the grain a pinned copy holds.
#
# `data` (optional, in place of a run): `airrig_month` and `stand_frac` as
# read_lpjml_hydrology() returns "cft_airrig_month" and "stand_frac", and
# `vintage`, a one-row tibble with `lpjml_version`, `lpjml_git_hash` and
# `lpjml_run`.
.lid_crop_depth <- function(years = NULL, run_dir = NULL, data = NULL) {
  if (!is.null(data)) {
    vintage <- .lid_check_vintage(data$vintage)
    .hydro_check_band_spread(data$airrig_month, "cft_airrig_month")
    out <- .lid_band_depth(data$airrig_month, data$stand_frac, vintage)
    return(.filter_years_if_present(out, years))
  }
  run_dir <- .lid_run_dir_or_pin(run_dir)
  if (is.null(run_dir)) {
    return(.lid_read_pin(years))
  }
  vintage <- .lid_run_vintage(run_dir)
  years <- years %||% .lid_run_years(run_dir)
  # One year at a time: a year of cft_airrig_month is 7.7e7 long-form rows,
  # so the record cannot be held at once.
  purrr::map(
    as.integer(years),
    .lid_read_year,
    run_dir = run_dir,
    vintage = vintage
  ) |>
    dplyr::bind_rows()
}

.lid_read_year <- function(year, run_dir, vintage) {
  airrig <- read_lpjml_hydrology(
    "cft_airrig_month",
    run_dir = run_dir,
    years = year
  )
  stand_frac <- read_lpjml_hydrology(
    "stand_frac",
    run_dir = run_dir,
    years = year
  )
  .lid_band_depth(airrig, stand_frac, vintage)
}

# Join the monthly applied irrigation onto the stands with area (reusing
# build_crop_water_use()'s assembly, so the per-stand convention has one
# definition), sum the year, and spread the two regimes of each crop side by
# side. Bands are matched by NAME, never by position.
.lid_band_depth <- function(airrig, stand_frac, vintage) {
  bands <- .lrg_crop_bands(include_others = TRUE)
  .check_columns(airrig, c("band_name", "value"), "data$airrig_month")
  .check_columns(stand_frac, c("band_name", "value"), "data$stand_frac")
  .lid_check_bands(airrig$band_name, stand_frac$band_name, bands)
  band_set <- bands$band_name
  stand_frac <- vctrs::vec_slice(
    stand_frac,
    stand_frac$band_name %in% band_set
  )
  airrig_filt <- vctrs::vec_slice(airrig, airrig$band_name %in% band_set)
  annual <- airrig_filt |>
    .cwu_assemble(stand_frac) |>
    .lid_annual_depth()
  # Checked only over the years the irrigation cube covers: a supplied stand
  # table may carry more, and those years have nothing to be missing from.
  .lid_check_stands_watered(stand_frac, annual, unique(airrig$year))
  b_pos <- match(annual$band_name, bands$band_name)
  keep_b <- !is.na(b_pos)
  if (!all(keep_b)) {
    annual <- vctrs::vec_slice(annual, keep_b)
    b_pos <- b_pos[keep_b]
  }
  annual$lpjml_crop <- bands$lpjml_crop[b_pos]
  annual$regime <- bands$regime[b_pos]
  wide <- .lid_spread_regimes(annual)
  n_out <- nrow(wide)
  out <- tibble::new_tibble(
    list(
      lon = round(as.numeric(wide$lon), 2),
      lat = round(as.numeric(wide$lat), 2),
      year = as.integer(wide$year),
      lpjml_crop = as.character(wide$lpjml_crop),
      irrig_mm_irrigated = as.double(wide$irrig_mm_irrigated),
      irrig_mm_rainfed = as.double(wide$irrig_mm_rainfed),
      stand_frac_irrigated = as.double(wide$stand_frac_irrigated),
      stand_frac_rainfed = as.double(wide$stand_frac_rainfed),
      lpjml_version = rep(as.character(vintage$lpjml_version), n_out),
      lpjml_git_hash = rep(as.character(vintage$lpjml_git_hash), n_out),
      lpjml_run = rep(as.character(vintage$lpjml_run), n_out)
    ),
    nrow = n_out
  )
  whep_carry_access(out, airrig, stand_frac)
}

# The twelve monthly depths of each stand summed to the year. A stand short of
# a month would return eleven months' water as the year's, with nothing
# downstream able to tell, so it aborts here, where the gap is created.
.lid_annual_depth <- function(monthly) {
  n <- nrow(monthly)
  if (n == 0L) {
    out <- tibble::tibble(
      lon = double(),
      lat = double(),
      year = integer(),
      band_name = character(),
      irrig_mm = double(),
      stand_frac = double()
    )
    return(whep_carry_access(out, monthly))
  }
  key_cols <- c("lon", "lat", "year", "band_name")
  key_df <- monthly[key_cols]
  gid <- vctrs::vec_group_id(key_df)
  first_pos <- vctrs::vec_unique_loc(key_df)
  n_grp <- length(first_pos)
  .lid_check_twelve_months(monthly$month, gid, n_grp)

  dt <- data.table::data.table(
    .gid = gid,
    irrig_mm = as.numeric(monthly$airrig_stand_mm)
  )
  sum_dt <- dt[, lapply(.SD, sum), by = ".gid", .SDcols = "irrig_mm"]
  irrig_mm <- numeric(n_grp)
  irrig_mm[sum_dt$.gid] <- sum_dt$irrig_mm
  out <- tibble::new_tibble(
    list(
      lon = monthly$lon[first_pos],
      lat = monthly$lat[first_pos],
      year = monthly$year[first_pos],
      band_name = monthly$band_name[first_pos],
      irrig_mm = irrig_mm,
      stand_frac = monthly$stand_frac[first_pos]
    ),
    nrow = n_grp
  )
  whep_carry_access(out, monthly)
}

.lid_check_twelve_months <- function(months, gid, n_grp) {
  n <- length(months)
  valid_m <- if (is.numeric(months)) {
    is.finite(months) &
      months >= 1 &
      months <= 12 &
      months == floor(months)
  } else {
    rep(FALSE, n)
  }
  fast_ok <- FALSE
  if (
    n == 12L * n_grp &&
      as.numeric(n_grp) * 12 <= 5e7 &&
      all(valid_m)
  ) {
    k <- (gid - 1L) * 12L + as.integer(months)
    fast_ok <- all(tabulate(k, nbins = 12L * n_grp) == 1L)
  }
  if (fast_ok) {
    return(invisible(TRUE))
  }
  n_rows <- tabulate(gid, nbins = n_grp)
  uniq_dt <- unique(data.table::data.table(
    .gid = gid[valid_m],
    .m = as.integer(months[valid_m])
  ))
  n_months <- tabulate(uniq_dt$.gid, nbins = n_grp)
  short <- n_months != 12L | n_rows != 12L
  if (any(short)) {
    cli::cli_abort(
      c(
        "{sum(short)} crop stand{?s} do{?es/} not carry exactly twelve finite
         monthly values of {.field cft_airrig_month}.",
        i = "An annual depth summed over fewer months would be too small, and
             nothing downstream could tell."
      ),
      class = "whep_lpjml_irrig_depth_months"
    )
  }
  invisible(TRUE)
}

# A stand with area and no applied-irrigation row at all means the two cubes
# do not describe the same cells; refuse rather than leave the crop dry.
.lid_check_stands_watered <- function(stand_frac, annual, years) {
  keep <- stand_frac$year %in%
    years &
    is.finite(stand_frac$value) &
    stand_frac$value > 0
  if (!any(keep)) {
    return(invisible(TRUE))
  }
  s_dt <- unique(data.table::data.table(
    lon = as.numeric(stand_frac$lon[keep]),
    lat = as.numeric(stand_frac$lat[keep]),
    year = as.integer(stand_frac$year[keep]),
    band_name = as.character(stand_frac$band_name[keep])
  ))
  a_dt <- data.table::data.table(
    lon = as.numeric(annual$lon),
    lat = as.numeric(annual$lat),
    year = as.integer(annual$year),
    band_name = as.character(annual$band_name)
  )
  dry <- s_dt[!a_dt, on = c("lon", "lat", "year", "band_name")]
  if (nrow(dry) == 0L) {
    return(invisible(TRUE))
  }
  cli::cli_abort(
    c(
      "{nrow(dry)} crop stand{?s} with area in {.file cftfrac.nc} ha{?s/ve} no
       applied irrigation in {.file cft_airrig_month.nc}.",
      i = "The two outputs should cover the same cells; check they come from
           the same run."
    ),
    class = "whep_lpjml_irrig_depth_gap"
  )
}

# Every crop band must be present, by name, in both cubes, so a run with a
# different band set fails here instead of leaving a crop without a depth.
.lid_check_bands <- function(airrig_names, stand_names, bands) {
  missing_a <- setdiff(bands$band_name, airrig_names)
  missing_s <- setdiff(bands$band_name, stand_names)
  if (length(missing_a) == 0L && length(missing_s) == 0L) {
    return(invisible(TRUE))
  }
  cli::cli_abort(
    c(
      "The LPJmL cubes do not carry every crop band this layer needs.",
      x = "Absent from {.file cft_airrig_month.nc}: {.val {missing_a}}.",
      x = "Absent from {.file cftfrac.nc}: {.val {missing_s}}.",
      i = "Bands are matched by name against
           {.file inst/extdata/lpjml_cft_bands.csv}."
    ),
    class = "whep_lpjml_irrig_depth_bands"
  )
}

# One row per cell, crop and year with both regimes side by side; a regime
# with no stand in the cell has no row going in and comes out NA.
.lid_spread_regimes <- function(annual) {
  if (nrow(annual) == 0L) {
    return(tibble::tibble(
      lon = double(),
      lat = double(),
      year = integer(),
      lpjml_crop = character(),
      irrig_mm_irrigated = double(),
      irrig_mm_rainfed = double(),
      stand_frac_irrigated = double(),
      stand_frac_rainfed = double()
    ))
  }
  key_df <- annual[c("lon", "lat", "year", "lpjml_crop")]
  gid <- vctrs::vec_group_id(key_df)
  first_pos <- vctrs::vec_unique_loc(key_df)
  n_g <- length(first_pos)
  is_ir <- annual$regime == "irrigated"
  is_rf <- annual$regime == "rainfed"
  irrig_ir <- rep(NA_real_, n_g)
  irrig_rf <- rep(NA_real_, n_g)
  sf_ir <- rep(NA_real_, n_g)
  sf_rf <- rep(NA_real_, n_g)
  irrig_ir[gid[is_ir]] <- annual$irrig_mm[is_ir]
  irrig_rf[gid[is_rf]] <- annual$irrig_mm[is_rf]
  sf_ir[gid[is_ir]] <- annual$stand_frac[is_ir]
  sf_rf[gid[is_rf]] <- annual$stand_frac[is_rf]
  tibble::new_tibble(
    list(
      lon = annual$lon[first_pos],
      lat = annual$lat[first_pos],
      year = annual$year[first_pos],
      lpjml_crop = annual$lpjml_crop[first_pos],
      irrig_mm_irrigated = irrig_ir,
      irrig_mm_rainfed = irrig_rf,
      stand_frac_irrigated = sf_ir,
      stand_frac_rainfed = sf_rf
    ),
    nrow = n_g
  )
}

.lid_crop_prototype <- function() {
  tibble::tibble(
    lon = double(),
    lat = double(),
    year = integer(),
    lpjml_crop = character(),
    irrig_mm_irrigated = double(),
    irrig_mm_rainfed = double(),
    stand_frac_irrigated = double(),
    stand_frac_rainfed = double(),
    lpjml_version = character(),
    lpjml_git_hash = character(),
    lpjml_run = character()
  )
}

.lid_output_prototype <- function() {
  tibble::tibble(
    lon = double(),
    lat = double(),
    polity_code = character(),
    item_cbs_code = integer(),
    year = integer(),
    water_regime = character(),
    irrig_mm = double(),
    lpjml_crop = character(),
    method_irrig_depth = character(),
    lpjml_version = character(),
    lpjml_git_hash = character(),
    lpjml_run = character()
  )
}

# -- Items --------------------------------------------------------------------

# Production items -> LPJmL crop and the depth's method, from the mapping the
# regime yield ratio uses (regime_yield_crop_mapping, `lpjml_cft` and
# `lpjml_basis`).
.lid_item_bands <- function() {
  mapping <- whep::regime_yield_crop_mapping
  odd <- setdiff(mapping$lpjml_basis, .lid_known_basis())
  if (length(odd) > 0L) {
    cli::cli_abort(
      "Unknown {.field lpjml_basis} {.val {odd}} in
       {.code regime_yield_crop_mapping}.",
      class = "whep_lpjml_irrig_depth_items"
    )
  }
  mapping |>
    dplyr::transmute(
      item_prod_code = as.integer(.data$item_prod_code),
      lpjml_crop = stringr::str_replace_all(.data$lpjml_cft, "_", " "),
      method_irrig_depth = .lid_item_method(.data$lpjml_crop, .data$lpjml_basis)
    )
}

.lid_known_basis <- function() {
  c("direct", "direct_aggregate", "proxy", "group_proxy")
}

# The item's own crop, another named crop standing in for it, or LPJmL's
# composite "others" stand.
.lid_item_method <- function(lpjml_crop, lpjml_basis) {
  dplyr::case_when(
    lpjml_crop == "others" ~ "lpjml_others_proxy",
    lpjml_basis %in% c("direct", "direct_aggregate") ~ "lpjml_airrig_stand",
    .default = "lpjml_crop_proxy"
  )
}

# Methods from most to least direct. A commodity balance item pooling crops of
# different standing carries the least direct of them, so a proxy is never
# relabelled as the crop's own depth, nor a filled depth as a computed one.
.lid_method_rank <- function() {
  c(
    .lid_lpjml_methods(),
    .lid_stand_fill_methods(),
    "no_irrigated_stand",
    "no_band"
  )
}

# The methods whose depth LPJmL computed.
.lid_lpjml_methods <- function() {
  c("lpjml_airrig_stand", "lpjml_crop_proxy", "lpjml_others_proxy")
}

# The depths build_cell_moisture_regime() fills where WHEP irrigates a crop
# the LPJmL run has no irrigated stand of in the cell, in a year the run
# covers: the crop's LPJmL depth averaged over the polity's cells that have
# the stand, else over the world's. `lpjml_landuse_vintage` is a cell on the
# LPJmL grid (the run's land-use forcing differs from WHEP's current land
# use there), `no_lpjml_cell` a cell outside it. This layer itself never
# fills; its rows keep "no_irrigated_stand".
.lid_stand_fill_methods <- function() {
  c(
    "lpjml_landuse_vintage",
    "no_lpjml_cell",
    "lpjml_landuse_vintage_world_mean",
    "no_lpjml_cell_world_mean"
  )
}

# Each production item's commodity balance item.
.lid_prod_cbs <- function() {
  raw <- whep::items_prod_full
  ipc <- .as_integer_quiet(raw$item_prod_code)
  keep <- !is.na(ipc)
  tbl <- tibble::new_tibble(
    list(
      item_prod_code = ipc[keep],
      item_cbs_code = .as_integer_quiet(raw$item_cbs_code[keep])
    ),
    nrow = sum(keep)
  )
  vctrs::vec_unique(tbl)
}

# WHEP's regime areas normalised the way the other grid layers key their rows
# (two-decimal centres, integer codes), summed to one row per cell, polity,
# production item and year, with each item's commodity balance item. A
# production item with no balance item (flowers) has no balance row to carry a
# depth, so it leaves here, counted.
.lid_check_areas <- function(areas) {
  .check_columns(areas, .lid_area_cols(), "regime_areas")
  key <- c("lon", "lat", "polity_code", "item_prod_code", "year")
  n <- nrow(areas)
  out <- tibble::new_tibble(
    list(
      lon = round(as.numeric(areas$lon), 2),
      lat = round(as.numeric(areas$lat), 2),
      polity_code = as.character(areas$polity_code),
      item_prod_code = .as_integer_quiet(areas$item_prod_code),
      year = as.integer(areas$year),
      rainfed_ha = as.numeric(areas$rainfed_ha),
      irrigated_ha = as.numeric(areas$irrigated_ha)
    ),
    nrow = n
  )
  .lid_check_area_values(out)
  if (n == 0L) {
    out$item_cbs_code <- integer()
    return(whep_carry_access(out, areas))
  }
  dt <- data.table::setDT(as.list(out))
  agg <- dt[,
    lapply(.SD, sum),
    by = key,
    .SDcols = c("rainfed_ha", "irrigated_ha")
  ]
  prod_cbs <- .lid_prod_cbs()
  cbs_pos <- match(agg$item_prod_code, prod_cbs$item_prod_code)
  res <- tibble::new_tibble(
    c(as.list(agg), list(item_cbs_code = prod_cbs$item_cbs_code[cbs_pos])),
    nrow = nrow(agg)
  )
  res <- .lid_drop_unbalanced(res)
  whep_carry_access(res, areas)
}

.lid_area_cols <- function() {
  c(
    "lon",
    "lat",
    "polity_code",
    "item_prod_code",
    "year",
    "rainfed_ha",
    "irrigated_ha"
  )
}

# A missing key or hectare cannot be told from an absent crop, and a negative
# hectare is not an area: the regime areas are both the rows and the weights,
# so neither is repaired here.
.lid_check_area_values <- function(areas) {
  pol <- areas$polity_code
  u_pol <- unique(pol)
  bad_u <- !is.na(u_pol) & !nzchar(trimws(u_pol))
  blank_pol <- if (any(bad_u)) {
    pol %in% u_pol[bad_u]
  } else {
    rep(FALSE, length(pol))
  }
  bad <- !stats::complete.cases(areas) |
    !is.finite(areas$lon) |
    !is.finite(areas$lat) |
    !is.finite(areas$rainfed_ha) |
    !is.finite(areas$irrigated_ha) |
    areas$rainfed_ha < 0 |
    areas$irrigated_ha < 0 |
    blank_pol
  bad <- bad %in% TRUE
  if (any(bad)) {
    cols <- .lid_area_cols()
    cli::cli_abort(
      c(
        "{sum(bad)} row{?s} of the regime areas carr{?ies/y} a missing or
         non-finite key or hectare, or a negative hectare.",
        i = "Each row needs {.field {cols}}, with finite non-negative hectares."
      ),
      class = "whep_lpjml_irrig_depth_areas"
    )
  }
}

.lid_drop_unbalanced <- function(areas) {
  orphan <- is.na(areas$item_cbs_code)
  if (any(orphan)) {
    codes <- sort(unique(areas$item_prod_code[orphan]))
    n_codes <- length(codes)
    hectares <- signif(
      sum(areas$rainfed_ha[orphan] + areas$irrigated_ha[orphan]),
      3
    )
    cli::cli_inform(
      "{cli::qty(n_codes)}Production item{?s} {.val {codes}}
       {cli::qty(n_codes)}ha{?s/ve} no commodity balance item to carry a depth;
       {.val {hectares}} ha left out.",
      class = "whep_lpjml_irrig_depth_unbalanced"
    )
    return(whep_carry_access(vctrs::vec_slice(areas, !orphan), areas))
  }
  areas
}

# Per production item row of `items` (WHEP's regime areas; other columns ride
# along): the irrigated depth of the item's LPJmL crop in the cell that year.
# An item with no LPJmL crop is "no_band" and one whose crop has no irrigated
# stand in the cell "no_irrigated_stand"; neither has a depth (NA).
.lid_item_depth <- function(items, crop) {
  bands <- .lid_item_bands()
  b_pos <- match(items$item_prod_code, bands$item_prod_code)
  lpjml_crop <- bands$lpjml_crop[b_pos]
  method_base <- bands$method_irrig_depth[b_pos]

  crop_key <- tibble::new_tibble(
    list(
      lon = as.numeric(crop$lon),
      lat = as.numeric(crop$lat),
      year = as.integer(crop$year),
      lpjml_crop = as.character(crop$lpjml_crop)
    ),
    nrow = nrow(crop)
  )
  if (nrow(crop_key) > 0L && vctrs::vec_duplicate_any(crop_key)) {
    cli::cli_abort(
      "Duplicate (lon, lat, year, lpjml_crop) rows in {.arg crop}.",
      class = "whep_lpjml_irrig_depth_duplicate_crop"
    )
  }
  item_key <- tibble::new_tibble(
    list(
      lon = as.numeric(items$lon),
      lat = as.numeric(items$lat),
      year = as.integer(items$year),
      lpjml_crop = lpjml_crop
    ),
    nrow = nrow(items)
  )
  c_pos <- vctrs::vec_match(item_key, crop_key)
  irrig_raw <- crop$irrig_mm_irrigated[c_pos]
  sf_ir <- crop$stand_frac_irrigated[c_pos]

  watered <- .lid_has_irrigated_stand(sf_ir, irrig_raw)
  irrig_mm <- rep(NA_real_, nrow(items))
  irrig_mm[watered] <- irrig_raw[watered]
  method <- method_base
  method[!watered] <- "no_irrigated_stand"
  method[is.na(lpjml_crop)] <- "no_band"

  out <- tibble::as_tibble(items)
  out$lpjml_crop <- lpjml_crop
  out$method_irrig_depth <- method
  out$stand_frac_irrigated <- sf_ir
  out$irrig_mm <- irrig_mm
  whep_carry_access(out, items, crop)
}

# A crop has an irrigated depth in a cell only where its irrigated stand has
# area; a zero-area stand has no depth to report, which is not a zero depth.
.lid_has_irrigated_stand <- function(stand_frac, irrig_mm) {
  is.finite(stand_frac) & stand_frac > 0 & is.finite(irrig_mm)
}

# Per cell, polity, commodity balance item and year: the depth of the item's
# irrigated production items, weighted by WHEP's own irrigated hectares of
# each. A balance item resting on one LPJmL crop takes that crop's depth
# unchanged, however many production items share it. One with any irrigated
# production item lacking a depth gets none (NA), labelled with the least
# direct method among them, so a missing stand is never averaged away.
.lid_cbs_depth <- function(items) {
  .lid_check_weights(items)
  key <- intersect(
    c("lon", "lat", "polity_code", "item_cbs_code", "year"),
    names(items)
  )
  keep <- !is.na(items$irrigated_ha) & items$irrigated_ha > 0
  if (!any(keep)) {
    empty_cols <- c(
      as.list(items[0L, key, drop = FALSE]),
      list(
        irrig_mm = double(),
        lpjml_crop = character(),
        method_irrig_depth = character()
      )
    )
    return(whep_carry_access(tibble::new_tibble(empty_cols, nrow = 0L), items))
  }
  sub <- vctrs::vec_slice(items, keep)
  key_df <- sub[key]
  gid <- vctrs::vec_group_id(key_df)
  first_pos <- vctrs::vec_unique_loc(key_df)
  n_grp <- length(first_pos)

  ranks_tbl <- .lid_method_rank()
  rank_v <- match(sub$method_irrig_depth, ranks_tbl)
  crop_v <- sub$lpjml_crop
  non_na_crop <- !is.na(crop_v)
  u_crops <- sort(unique(crop_v[non_na_crop]))
  crop_id <- match(crop_v, u_crops)

  dt_sum <- data.table::data.table(
    .gid = gid,
    w = sub$irrig_mm * sub$irrigated_ha,
    h = sub$irrigated_ha
  )
  s_agg <- dt_sum[, lapply(.SD, sum), by = ".gid", .SDcols = c("w", "h")]
  w_tot <- numeric(n_grp)
  h_tot <- numeric(n_grp)
  w_tot[s_agg$.gid] <- s_agg$w
  h_tot[s_agg$.gid] <- s_agg$h

  dt_max <- data.table::data.table(
    .gid = gid,
    r = rank_v,
    cmax = data.table::fifelse(non_na_crop, crop_id, 0L)
  )
  mx_agg <- dt_max[, lapply(.SD, max), by = ".gid", .SDcols = c("r", "cmax")]
  r_max <- integer(n_grp)
  c_max <- integer(n_grp)
  r_max[mx_agg$.gid] <- mx_agg$r
  c_max[mx_agg$.gid] <- mx_agg$cmax

  dt_min <- data.table::data.table(
    .gid = gid,
    cmin = data.table::fifelse(non_na_crop, crop_id, 2147483647L)
  )
  mn_agg <- dt_min[, lapply(.SD, min), by = ".gid", .SDcols = "cmin"]
  c_min <- integer(n_grp)
  c_min[mn_agg$.gid] <- mn_agg$cmin

  lpjml_crop <- rep(NA_character_, n_grp)
  single <- c_max > 0L & c_min == c_max
  if (any(single)) {
    lpjml_crop[single] <- u_crops[c_max[single]]
  }
  multi <- c_max > 0L & c_min < c_max
  if (any(multi)) {
    in_m <- multi[gid] & non_na_crop
    by_g <- split(crop_id[in_m], gid[in_m])
    m_ids <- as.integer(names(by_g))
    lpjml_crop[m_ids] <- vapply(
      by_g,
      \(ids) paste(u_crops[sort(unique(ids))], collapse = "+"),
      character(1L)
    )
  }

  out_cols <- c(
    as.list(vctrs::vec_slice(key_df, first_pos)),
    list(
      irrig_mm = w_tot / h_tot,
      lpjml_crop = lpjml_crop,
      method_irrig_depth = ranks_tbl[r_max]
    )
  )
  out <- tibble::new_tibble(out_cols, nrow = n_grp)
  whep_carry_access(out, items)
}

# The weights are WHEP's own irrigated hectares per production item; nothing
# else, LPJmL's stand area included, may stand in for them.
.lid_check_weights <- function(items) {
  has_weights <- rlang::has_name(items, "irrigated_ha") &&
    !anyNA(items$irrigated_ha)
  if (!has_weights) {
    cli::cli_abort(
      c(
        "Pooling production items into a commodity balance item needs WHEP's
         irrigated hectares of each, in {.field irrigated_ha}, on every row.",
        i = "LPJmL's stand area is not a weight: it pools a whole LPJmL crop
             into whichever minor item shares it."
      ),
      class = "whep_lpjml_irrig_depth_weights"
    )
  }
}

# -- Regimes ------------------------------------------------------------------

# One row per cell, polity, balance item, year and regime of the regime areas:
# an irrigated row where the balance item's irrigated hectares are positive,
# carrying the depth; a rainfed row where its rainfed hectares are, carrying 0
# by definition of the regime.
.lid_regime_rows <- function(cbs, areas, vintage) {
  key <- c("lon", "lat", "polity_code", "item_cbs_code", "year")
  keys <- .lid_regime_keys(areas)
  is_ir <- keys$water_regime == "irrigated"
  is_rf <- keys$water_regime == "rainfed"
  ir_k <- vctrs::vec_slice(keys, is_ir)
  rf_k <- vctrs::vec_slice(keys, is_rf)

  if (nrow(cbs) > 0L && vctrs::vec_duplicate_any(cbs[key])) {
    cli::cli_abort(
      "Duplicate key rows in {.arg cbs}.",
      class = "whep_lpjml_irrig_depth_duplicate_cbs"
    )
  }
  pos <- vctrs::vec_match(ir_k[key], cbs[key])
  n_ir <- nrow(ir_k)
  n_rf <- nrow(rf_k)
  n_tot <- n_ir + n_rf

  ir_method <- .lid_climate_stamp(cbs$method_irrig_depth[pos], ir_k$year)
  dt <- data.table::data.table(
    lon = c(ir_k$lon, rf_k$lon),
    lat = c(ir_k$lat, rf_k$lat),
    polity_code = c(ir_k$polity_code, rf_k$polity_code),
    item_cbs_code = c(ir_k$item_cbs_code, rf_k$item_cbs_code),
    year = c(ir_k$year, rf_k$year),
    water_regime = c(ir_k$water_regime, rf_k$water_regime),
    irrig_mm = c(cbs$irrig_mm[pos], rep(0, n_rf)),
    lpjml_crop = c(cbs$lpjml_crop[pos], rep(NA_character_, n_rf)),
    method_irrig_depth = c(ir_method, rep("rainfed_regime", n_rf)),
    lpjml_version = rep(as.character(vintage$lpjml_version), n_tot),
    lpjml_git_hash = rep(as.character(vintage$lpjml_git_hash), n_tot),
    lpjml_run = rep(as.character(vintage$lpjml_run), n_tot)
  )
  data.table::setorderv(dt, c("year", "lon", "lat", "item_cbs_code"))
  out <- tibble::new_tibble(as.list(dt), nrow = n_tot)
  whep_carry_access(out, cbs, areas)
}

# The rows of the regime areas at the balance item grain: per cell, polity,
# balance item and year, one row per regime with positive hectares.
.lid_regime_keys <- function(areas) {
  key <- c("lon", "lat", "polity_code", "item_cbs_code", "year")
  if (nrow(areas) == 0L) {
    empty_cols <- c(
      as.list(areas[0L, key, drop = FALSE]),
      list(water_regime = character())
    )
    return(whep_carry_access(tibble::new_tibble(empty_cols, nrow = 0L), areas))
  }
  dt <- data.table::setDT(as.list(areas[c(key, "irrigated_ha", "rainfed_ha")]))
  agg <- dt[,
    lapply(.SD, sum),
    by = key,
    .SDcols = c("irrigated_ha", "rainfed_ha")
  ]
  ir_idx <- which(!is.na(agg$irrigated_ha) & agg$irrigated_ha > 0)
  rf_idx <- which(!is.na(agg$rainfed_ha) & agg$rainfed_ha > 0)
  n_ir <- length(ir_idx)
  n_rf <- length(rf_idx)
  idx <- c(ir_idx, rf_idx)
  out_cols <- c(
    lapply(as.list(agg)[key], `[`, idx),
    list(water_regime = c(rep("irrigated", n_ir), rep("rainfed", n_rf)))
  )
  out <- tibble::new_tibble(out_cols, nrow = n_ir + n_rf)
  whep_carry_access(out, areas)
}

# A depth LPJmL computed under the recycled 1901-1930 weather says so.
.lid_climate_stamp <- function(method, year) {
  lpjml <- method %in% .lid_lpjml_methods()
  dplyr::if_else(
    lpjml & year < .lrg_climate_first_year(),
    paste0(method, "_recycled_climate"),
    method
  )
}

# -- Vintage ------------------------------------------------------------------

.lid_vintage_cols <- function() {
  c("lpjml_version", "lpjml_git_hash", "lpjml_run")
}

.lid_check_vintage <- function(vintage) {
  cols <- .lid_vintage_cols()
  if (is.null(vintage)) {
    cli::cli_abort(
      c(
        "{.code data$vintage} is missing.",
        i = "Supplied cubes need the run they came from: a one-row tibble
             with {.field {cols}}."
      ),
      class = "whep_lpjml_irrig_depth_vintage"
    )
  }
  .check_columns(vintage, cols, "data$vintage")
  .lid_vintage_of(tibble::as_tibble(vintage))
}

# The one vintage a crop table carries. A table mixing runs cannot be stamped
# with any one of them.
.lid_vintage_of <- function(crop) {
  vintage <- dplyr::distinct(crop[.lid_vintage_cols()])
  if (nrow(vintage) != 1L) {
    cli::cli_abort(
      c(
        "The irrigation depth layer carries {nrow(vintage)} LPJmL vintages;
         it must carry exactly one.",
        i = "No vintage means no crop stand in the years asked for; several
             mean rows from different runs were combined."
      ),
      class = "whep_lpjml_irrig_depth_vintage"
    )
  }
  vintage
}

# The run's vintage from the two cubes' own global attributes. Both must come
# from the same simulation; a cube copied in from another run would otherwise
# be weighted by stands it was never computed on.
.lid_run_vintage <- function(run_dir) {
  files <- c("cft_airrig_month.nc", "cftfrac.nc")
  attrs <- purrr::map(file.path(run_dir, files), .lid_file_attrs)
  if (!identical(attrs[[1L]], attrs[[2L]])) {
    cli::cli_abort(
      c(
        "{.file {files[[1L]]}} and {.file {files[[2L]]}} come from different
         LPJmL simulations.",
        i = "Their {.field source}, {.field GIT_hash} or {.field history}
             attributes differ. Run directory: {.file {run_dir}}."
      ),
      class = "whep_lpjml_irrig_depth_vintage"
    )
  }
  tibble::tibble(
    lpjml_version = attrs[[1L]]$source,
    lpjml_git_hash = attrs[[1L]]$GIT_hash,
    lpjml_run = .lid_run_label(run_dir, attrs[[1L]]$history)
  )
}

.lid_file_attrs <- function(path) {
  rlang::check_installed("ncdf4")
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc))
  out <- purrr::map(
    c(source = "source", GIT_hash = "GIT_hash", history = "history"),
    .lid_attr,
    attrs = ncdf4::ncatt_get(nc, 0)
  )
  if (is.na(out$source)) {
    cli::cli_abort(
      c(
        "{.file {basename(path)}} carries no {.field source} attribute, so the
         LPJmL version that wrote it is unknown.",
        i = "Every LPJmL output stamps it; this file may not come from a
             finished run."
      ),
      class = "whep_lpjml_irrig_depth_vintage"
    )
  }
  out
}

# One global attribute as a string; NA when the file does not carry it.
.lid_attr <- function(name, attrs) {
  as.character(attrs[[name]] %||% NA_character_)
}

# The run's name (the directory above `output/` in an LPJmL run layout, plus
# the simulation's own folder) and the time the simulation started, from the
# `history` attribute ("Mon Aug 31 14:13:10 2026: ./bin/lpjml ...").
.lid_run_label <- function(run_dir, history) {
  path <- normalizePath(run_dir, winslash = "/", mustWork = FALSE)
  parent <- dirname(path)
  name <- if (identical(basename(parent), "output")) {
    paste0(basename(dirname(parent)), "/", basename(path))
  } else {
    basename(path)
  }
  started <- stringr::str_match(history, "^(.+?\\d{4}):")[, 2]
  if (is.na(started)) {
    return(name)
  }
  paste0(name, ", started ", started)
}

# -- Run or pin ---------------------------------------------------------------

.lid_pin_alias <- function() {
  "lpjml-crop-irrig-depth"
}

# The run to derive the layer from: an explicit `run_dir`, else
# `WHEP_LPJML_RUN_DIR`, else NULL, meaning the pinned layer is read instead.
# A run that is named but too old still aborts: it is never swapped for the
# pin.
.lid_run_dir_or_pin <- function(run_dir) {
  if (
    is.null(run_dir) &&
      is.null(.resolve_whep_path(NULL, "WHEP_LPJML_RUN_DIR", required = FALSE))
  ) {
    return(NULL)
  }
  .lid_resolve_run_dir(run_dir)
}

# Detects a run that predates the per-crop monthly applied irrigation the way
# the other LPJmL readers detect a missing output: by the file. The defective
# 2026-08-27 cube that does exist is refused on read, by its single band.
.lid_resolve_run_dir <- function(run_dir) {
  resolved <- .resolve_whep_path(
    run_dir,
    "WHEP_LPJML_RUN_DIR",
    label = "LPJmL run to derive the irrigation depth from",
    arg = "run_dir",
    class = "whep_lpjml_irrig_depth_no_run"
  )
  if (!file.exists(file.path(resolved, "cft_airrig_month.nc"))) {
    cli::cli_abort(
      c(
        "The LPJmL run has no {.file cft_airrig_month.nc}.",
        x = "Runs before whep#916 do not write per-crop monthly applied
             irrigation, and nothing else says which crop received the water.",
        i = "Run directory: {.file {resolved}}.",
        i = "Use a run that writes {.file cft_airrig_month.nc} (LPJmL runs
             from 2026-08-31 on)."
      ),
      class = "whep_lpjml_irrig_depth_vintage"
    )
  }
  if (!file.exists(file.path(resolved, "cftfrac.nc"))) {
    cli::cli_abort(
      c(
        "The LPJmL run has no {.file cftfrac.nc}.",
        i = "Run directory: {.file {resolved}}."
      ),
      class = "whep_lpjml_irrig_depth_no_run"
    )
  }
  resolved
}

# The pinned crop-grain layer, once published. Until it is registered in
# whep_inputs.csv, there is nothing to read, and the way out is a run.
.lid_read_pin <- function(years = NULL) {
  alias <- .lid_pin_alias()
  if (!.lid_pin_registered()) {
    cli::cli_abort(
      c(
        "The {.val {alias}} pin has not been published yet.",
        i = "Derive the irrigation depth from a run instead: pass
             {.arg run_dir} or set {.envvar WHEP_LPJML_RUN_DIR} to a finished
             LPJmL run that writes {.file cft_airrig_month.nc}."
      ),
      class = "whep_lpjml_irrig_depth_no_pin"
    )
  }
  .read_lpjml_pin(alias, years = years) |>
    tibble::as_tibble() |>
    .filter_years_if_present(years)
}

.lid_pin_registered <- function() {
  .lid_pin_alias() %in% whep::whep_inputs$alias
}

# Every calendar year cft_airrig_month.nc carries, from its own time axis.
.lid_run_years <- function(run_dir) {
  rlang::check_installed("ncdf4")
  nc <- ncdf4::nc_open(file.path(run_dir, "cft_airrig_month.nc"))
  on.exit(ncdf4::nc_close(nc))
  first_year <- .lpjml_resolve_first_year(nc, NULL, "cft_airrig_month.nc")
  first_year + seq_len(nc$dim[["time"]]$len %/% 12L) - 1L
}
