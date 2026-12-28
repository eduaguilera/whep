# -----------------------------------------------------------------------
# prepare_spatialize_all.R
#
# Consolidated script that prepares all inputs for the WHEP
# spatialization pipeline and runs both crop and livestock
# spatialization.
#
# Merges logic from 13 individual scripts into a single pipeline with
# 12 sections, each wrapped as a callable function.  Can be sourced
# (to load functions without auto-running) or executed directly.
#
# Requires: pass the L_files directory path to main() when calling it.
# Reference N datasets are bundled as package data or fetched via pins.
#
# Data sources (see individual section headers for full citations):
#   - FAOSTAT Production/Emissions/Fertilizers (FAO, 2024)
#   - LUH2 v2h states/management/static (Hurtt et al., 2020)
#   - EarthStat HarvestedAreaYield175Crops (Monfreda et al., 2008)
#   - EarthStat Crop Specific Fertilizers (Mueller et al., 2012)
#   - MIRCA2000 irrigated/rainfed areas (Portmann et al., 2010)
#   - NaturalEarth ne_10m_admin_0_countries (v5.1)
#   - West et al. (2014) Manure N application rates
#   - HWSD v1.21 soil texture and pH
#   - WorldClim/SRTM elevation via geodata package
#   - GRanD v1.1 dam database
#   - GLWD lakes/rivers
#   - DRT/DDM30 drainage routing
#   - Coello et al. (2025) crop-group fertilization
#   - HaNi atmospheric N deposition (Tian et al., 2022)
#
# Outputs (to L_files/whep/inputs/ and L_files/whep/):
#   country_grid, country_areas, crop_patterns,
#   crop_fertilizer_patterns, gridded_cropland, type_cropland,
#   mirca_irrigation_country, mirca_irrigation_grid,
#   mirca_irrigation_patterns, livestock_country_data,
#   gridded_pasture, manure_pattern, country_yields,
#   spatial_yield_index, nitrogen_inputs, n_deposition,
#   pk_totals, coello_crop_rates, spatial_n_index,
#   gridded_west_manure, gridded_earthstat_synth,
#   elevation, reservoirs, lakes_rivers, drainage, soil,
#   gridded_landuse_crops,
#   lpjml_inputs/gadm/, lpjml_inputs/soil/, lpjml_inputs/river_routing/,
#   lpjml_inputs/lakes_rivers/, lpjml_inputs/nitrogen/ (NC: static fields),
#   lpjml_inputs/landuse/ (NC: landuse, fert_N, manure_N, yields),
#   lpjml_inputs/livestock/ (NC: heads, enteric_ch4, manure vars)
#
# Usage:
#   - Rscript this file to run every section in order.
#   - Source the file to make the section functions available in an
#     interactive R session, then call them one by one.
#   - After this script completes, run run_lpjml.R to execute the model.
# -----------------------------------------------------------------------

library(dplyr, warn.conflicts = FALSE)
library(ncdf4)

# ==== Shared helpers ====================================================

# ---- Grid and NetCDF helpers -------------------------------------------

make_target_grid <- function() {
  lon <- seq(-179.75, 179.75, by = 0.5)
  lat <- seq(83.75, -59.25, by = -0.5)
  list(
    lon = lon,
    lat = lat,
    lon_key = sprintf("%.2f", lon),
    lat_key = sprintf("%.2f", lat),
    nlon = length(lon),
    nlat = length(lat)
  )
}

cell_area_ha_by_lat <- function(lat_vals) {
  r <- 6371000
  dlon <- 0.5 * pi / 180
  lat_n <- (lat_vals + 0.25) * pi / 180
  lat_s <- (lat_vals - 0.25) * pi / 180
  r * r * dlon * (sin(lat_n) - sin(lat_s)) / 10000
}

coord_to_rowcol <- function(dt, grid) {
  nlat <- length(grid$lat)
  nlon <- length(grid$lon)
  dt[, row := round((83.75 - lat) / 0.5) + 1L]
  dt[, col := round((lon + 179.75) / 0.5) + 1L]
  dt[row >= 1L & row <= nlat & col >= 1L & col <= nlon]
}

.pft_nc_create <- function(
  path,
  var_name,
  long_name,
  units,
  grid,
  pft_vals,
  years
) {
  npft <- length(pft_vals)
  dlon <- ncdim_def("longitude", "degrees_east", vals = grid$lon)
  dlat <- ncdim_def("latitude", "degrees_north", vals = grid$lat)
  dpft <- ncdim_def("pft", "plant functional types", vals = pft_vals)
  dtime <- ncdim_def("time", "years since 0000-1-1 0:0:0", vals = years)
  v <- ncvar_def(
    var_name,
    units,
    list(dlon, dlat, dpft, dtime),
    missval = -1.175494e+38,
    longname = long_name,
    prec = "float",
    compression = 1,
    chunksizes = c(grid$nlon, grid$nlat, npft, 1L)
  )
  nc <- nc_create(path, vars = list(v), force_v4 = TRUE)
  list(nc = nc, var = v)
}

.pft_nc_write_chunk <- function(
  nc_info,
  data_dt,
  yr_chunk,
  all_years,
  grid,
  npft
) {
  m4 <- array(0, dim = c(grid$nlon, grid$nlat, npft, length(yr_chunk)))
  if (nrow(data_dt) > 0L) {
    ti <- match(data_dt$year, yr_chunk)
    pi <- data_dt$pft
    flat <- (ti - 1L) *
      grid$nlon *
      grid$nlat *
      npft +
      (pi - 1L) * grid$nlon * grid$nlat +
      (data_dt$row - 1L) * grid$nlon +
      data_dt$col
    m4[flat] <- data_dt$value
  }
  t_start <- match(yr_chunk[1L], all_years)
  ncvar_put(
    nc_info$nc,
    nc_info$var,
    m4,
    start = c(1L, 1L, 1L, t_start),
    count = c(grid$nlon, grid$nlat, npft, length(yr_chunk))
  )
}

.lsuha_nc_create <- function(path, grid, years) {
  dlon <- ncdim_def("lon", "degrees_east", vals = grid$lon)
  dlat <- ncdim_def("lat", "degrees_north", vals = grid$lat)
  dtime <- ncdim_def(
    "time",
    "years since 0000-1-1 0:0:0",
    vals = years
  )
  v <- ncvar_def(
    "grassland_lsuha",
    "-",
    list(dlon, dlat, dtime),
    missval = -1.175494e+38,
    longname = "Grassland livestock density",
    prec = "float",
    compression = 1,
    chunksizes = c(grid$nlon, grid$nlat, 1L)
  )
  nc <- nc_create(path, vars = list(v), force_v4 = TRUE)
  list(nc = nc, var = v)
}

.lsuha_nc_write_chunk <- function(nc_info, data_dt, yr_chunk, all_years, grid) {
  m3 <- array(0, dim = c(grid$nlon, grid$nlat, length(yr_chunk)))
  if (nrow(data_dt) > 0L) {
    ti <- match(data_dt$year, yr_chunk)
    flat <- (ti - 1L) *
      grid$nlon *
      grid$nlat +
      (data_dt$row - 1L) * grid$nlon +
      data_dt$col
    m3[flat] <- data_dt$value
  }
  t_start <- match(yr_chunk[1L], all_years)
  ncvar_put(
    nc_info$nc,
    nc_info$var,
    m3,
    start = c(1L, 1L, t_start),
    count = c(grid$nlon, grid$nlat, length(yr_chunk))
  )
}

.nc_finalise <- function(nc_info, creator = "WHEP prepare_spatialize_all.R") {
  ncatt_put(nc_info$nc, 0, "Conventions", "CF-1.8")
  ncatt_put(nc_info$nc, 0, "created_by", creator)
  ncatt_put(nc_info$nc, 0, "created_date", as.character(Sys.time()))
  nc_close(nc_info$nc)
}

`%||%` <- function(x, y) if (is.null(x) || length(x) == 0L) y else x

.mem_available_mb <- function() {
  meminfo <- "/proc/meminfo"
  if (!file.exists(meminfo)) {
    return(NA_real_)
  }
  lines <- readLines(meminfo, warn = FALSE)
  available <- grep("^MemAvailable:", lines, value = TRUE)
  if (length(available) == 0L) {
    return(NA_real_)
  }
  as.numeric(gsub("[^0-9]", "", available[[1L]])) / 1024
}

.parse_positive_env_num <- function(name, default) {
  raw <- trimws(Sys.getenv(name, unset = ""))
  if (!nzchar(raw)) {
    return(default)
  }
  val <- suppressWarnings(as.numeric(raw))
  if (!is.finite(val) || val <= 0) {
    cli::cli_abort(
      "{.envvar {name}} must be a positive finite number, not {.val {raw}}."
    )
  }
  val
}

.parse_positive_env_int <- function(name, default) {
  raw <- trimws(Sys.getenv(name, unset = ""))
  if (!nzchar(raw)) {
    return(as.integer(default))
  }
  val <- suppressWarnings(as.integer(raw))
  if (is.na(val) || val < 1L) {
    cli::cli_abort(
      "{.envvar {name}} must be a positive integer, not {.val {raw}}."
    )
  }
  val
}

.auto_spatialize_workers <- function(max_years, worker_mb_default = 4500) {
  cores <- parallel::detectCores(logical = TRUE) %||% 1L
  mem_mb <- .mem_available_mb()
  mem_fraction <- .parse_positive_env_num(
    "WHEP_SPATIALIZE_MEM_FRACTION",
    0.70
  )
  worker_mb <- .parse_positive_env_num(
    "WHEP_SPATIALIZE_WORKER_MB",
    worker_mb_default
  )
  core_limit <- max(1L, cores - 1L)
  mem_limit <- if (is.finite(mem_mb)) {
    max(1L, floor((mem_mb * mem_fraction) / worker_mb))
  } else {
    1L
  }
  max(1L, min(max_years, core_limit, mem_limit))
}

new_slice <- function(nlon, nlat, fill = 0) {
  matrix(fill, nrow = nlon, ncol = nlat)
}

lat_idx_of <- function(lat) as.integer(round((83.75 - lat) / 0.5))
lon_idx_of <- function(lon) as.integer(round((lon + 179.75) / 0.5))
flat_of <- function(lon, lat, nlon_g) lat_idx_of(lat) * nlon_g + lon_idx_of(lon)

haver_m <- function(lo1, la1, lo2, la2) {
  r <- 6371000
  p1 <- la1 * pi / 180
  p2 <- la2 * pi / 180
  dp <- (la2 - la1) * pi / 180
  dl <- (lo2 - lo1) * pi / 180
  a <- sin(dp / 2)^2 + cos(p1) * cos(p2) * sin(dl / 2)^2
  2 * r * asin(pmin(sqrt(a), 1))
}

write_nc_2d <- function(
  path,
  var_name,
  long_name,
  units,
  values_lon_lat,
  lon,
  lat,
  prec = "float",
  missval = -1.175494e+38
) {
  dlon <- ncdim_def("longitude", "degrees_east", vals = lon)
  dlat <- ncdim_def("latitude", "degrees_north", vals = lat)
  v <- ncvar_def(
    name = var_name,
    units = units,
    dim = list(dlon, dlat),
    missval = missval,
    longname = long_name,
    prec = prec,
    compression = 1
  )
  nc <- nc_create(path, vars = list(v), force_v4 = TRUE)
  on.exit(nc_close(nc), add = TRUE)
  ncvar_put(
    nc,
    v,
    values_lon_lat,
    start = c(1, 1),
    count = c(length(lon), length(lat))
  )
  ncatt_put(nc, 0, "Conventions", "CF-1.8")
  ncatt_put(nc, 0, "created_by", "WHEP prepare_spatialize_all.R")
  ncatt_put(nc, 0, "created_date", as.character(Sys.time()))
}

.write_dep_monthly <- function(
  out_path,
  var_name,
  value_col,
  grid,
  dep_monthly,
  time_vals
) {
  ntime <- length(time_vals)
  nlon <- grid$nlon
  nlat <- grid$nlat
  dlon <- ncdim_def("longitude", "degrees_east", vals = grid$lon)
  dlat <- ncdim_def("latitude", "degrees_north", vals = grid$lat)
  dtime <- ncdim_def(
    "time",
    "months since 0000-1-1 0:0:0",
    vals = time_vals,
    unlim = FALSE
  )
  v <- ncvar_def(
    name = var_name,
    units = "g/m2/day",
    dim = list(dlon, dlat, dtime),
    missval = -1.175494e+38,
    longname = sprintf("%s deposition (WHEP/HaNi)", var_name),
    prec = "float",
    compression = 1
  )
  cli::cli_alert_info("Building {var_name} array ({ntime} months)...")
  m3 <- array(0, dim = c(nlon, nlat, ntime))
  ti_idx <- match(dep_monthly$time_idx, time_vals)
  valid <- !is.na(ti_idx)
  if (any(valid)) {
    sub <- dep_monthly[valid, ]
    flat <- (ti_idx[valid] - 1L) * nlon * nlat + (sub$row - 1L) * nlon + sub$col
    m3[flat] <- sub[[value_col]]
  }
  cli::cli_alert_info("Writing {var_name} NetCDF...")
  nc <- nc_create(out_path, vars = list(v), force_v4 = TRUE)
  on.exit(nc_close(nc), add = TRUE)
  ncvar_put(nc, v, m3)
  ncatt_put(nc, 0, "Conventions", "CF-1.8")
  ncatt_put(nc, 0, "created_by", "WHEP prepare_spatialize_all.R")
  ncatt_put(nc, 0, "created_date", as.character(Sys.time()))
}

.filter_years <- function(dt, export_years) {
  if (!is.null(export_years) && "year" %in% names(dt)) {
    dt <- dt[dt$year %in% export_years, ]
  }
  dt
}

.downstream_vec <- function(start, nextcell, max_steps = 60L) {
  out <- integer(max_steps)
  n <- 0L
  cur <- nextcell[start]
  while (cur > 0L && n < max_steps) {
    n <- n + 1L
    out[n] <- cur
    cur <- nextcell[cur]
  }
  out[seq_len(n)]
}

.upstream_vec <- function(start, parents_list, max_steps = 60L) {
  out <- integer(max_steps)
  n <- 0L
  q <- parents_list[[start]]
  while (length(q) > 0L && n < max_steps) {
    cur <- q[1L]
    q <- q[-1L]
    n <- n + 1L
    out[n] <- cur
    q <- c(q, parents_list[[cur]])
  }
  out[seq_len(n)]
}

cft_to_pft <- c(
  temperate_cereals = 1L,
  rice = 2L,
  maize = 3L,
  tropical_cereals = 4L,
  pulses = 5L,
  temperate_roots = 6L,
  tropical_roots = 7L,
  oil_crops_sunflower = 8L,
  oil_crops_soybean = 9L,
  oil_crops_groundnut = 10L,
  oil_crops_rapeseed = 11L,
  sugarcane = 12L,
  others = 13L
)

# Resolve LPJmL-level CFT labels (`cft_lpjml`: 12 named CFTs + "others") to
# LPJmL crop PFT indices 1..13, aborting loudly instead of silently dropping
# unmatched crops (whep#1523).
.resolve_lpjml_pft <- function(cft_lpjml) {
  cft_chr <- as.character(cft_lpjml)
  pft <- unname(as.integer(cft_to_pft[cft_chr]))
  bad_idx <- is.na(pft)
  if (any(bad_idx)) {
    bad <- unique(cft_chr[bad_idx])
    bad[is.na(bad)] <- "<NA>"
    cli::cli_abort(
      c(
        "Unmapped LPJmL CFT{?s}: {.val {bad}}.",
        i = paste0(
          "Every {.field cft_lpjml} value must be in {.var cft_to_pft} ",
          "({.val {names(cft_to_pft)}})."
        )
      ),
      class = "whep_lpjml_unmapped_cft"
    )
  }
  pft
}

.build_lpjml_cft_map <- function(cft_mapping) {
  req <- c("item_prod_code", "cft_name", "cft_lpjml")
  missing <- setdiff(req, names(cft_mapping))
  if (length(missing) > 0L) {
    cli::cli_abort(
      "{.arg cft_mapping} is missing required column{?s}: {.field {missing}}.",
      class = "whep_lpjml_unmapped_cft"
    )
  }
  pft <- .resolve_lpjml_pft(cft_mapping$cft_lpjml)
  data.table::data.table(
    item_prod_code = as.integer(cft_mapping$item_prod_code),
    cft_name = as.character(cft_mapping$cft_name),
    cft_lpjml = as.character(cft_mapping$cft_lpjml),
    pft = pft
  )
}

.attach_lpjml_cft_pft <- function(crops_dt, cft_map_dt) {
  if (!"pft" %in% names(cft_map_dt)) {
    cft_map_dt <- .build_lpjml_cft_map(cft_map_dt)
  }
  cc <- data.table::as.data.table(crops_dt)
  if (nrow(cc) == 0L) {
    cc[, `:=`(
      cft_name = character(0L),
      cft_lpjml = character(0L),
      pft = integer(0L)
    )]
    return(cc)
  }
  cc[, `:=`(
    cft_name = NA_character_,
    cft_lpjml = NA_character_,
    pft = NA_integer_
  )]
  cc[
    cft_map_dt,
    `:=`(
      cft_name = i.cft_name,
      cft_lpjml = i.cft_lpjml,
      pft = i.pft
    ),
    on = "item_prod_code"
  ]
  unmapped <- unique(cc$item_prod_code[is.na(cc$pft)])
  if (length(unmapped) > 0L) {
    cli::cli_abort(
      c(
        paste0(
          "{length(unmapped)} crop code{?s} did not map to an LPJmL PFT: ",
          "{.val {unmapped}}."
        ),
        i = paste0(
          "Check {.file cft_mapping.csv} ({.field cft_lpjml}) ",
          "and {.var cft_to_pft}."
        )
      ),
      class = "whep_lpjml_unmapped_cft"
    )
  }
  cc
}

# ---- Find extdata file (inst/ or installed package) --------------------
.find_extdata_file <- function(filename) {
  local_path <- file.path("inst", "extdata", filename)
  if (file.exists(local_path)) {
    return(local_path)
  }
  pkg_path <- system.file("extdata", filename, package = "whep")
  if (nchar(pkg_path) > 0) {
    return(pkg_path)
  }
  cli::cli_abort("Cannot find {.file {filename}} in inst/extdata.")
}

# ---- Raster to tibble --------------------------------------------------
.raster_to_tibble <- function(r, value_name) {
  coords <- terra::xyFromCell(r, seq_len(terra::ncell(r)))
  vals <- terra::values(r)[, 1]
  tibble::tibble(
    lon = round(coords[, 1], 2),
    lat = round(coords[, 2], 2),
    !!value_name := vals
  )
}

# ---- Read CFT mapping ---------------------------------------------------
.read_cft_mapping <- function() {
  .find_extdata_file("cft_mapping.csv") |>
    readr::read_csv(show_col_types = FALSE)
}

# ---- Read EarthStat mapping ---------------------------------------------
# One row per crop layer in the Monfreda et al. (2008) 175-crop archive,
# whether or not WHEP maps it. Rows whose `item_prod_code` is NA carry an
# `unmapped_reason` saying which kind of gap they are:
#
#   no_fao_crop_name  the archive's own metadata table gives no FAO crop
#                     name for the layer, repeating the EarthStat code in
#                     its Cropname_FAO column instead. No row uses it now:
#                     the 16 layers it once covered are the archive's
#                     "Forage" group, and they map one to one to WHEP's
#                     forage items 636-649, 651 and 655 (whep#1271).
#   unmapped          the archive names an FAO crop but WHEP has not
#                     chosen an item code for it.
#
# `pattern_group` pools layers: every code in a group gets the summed
# pattern of the whole group (`.share_pattern_groups()`). The forage layers
# are one group, `"fodder"`, as in `R/soil_carbon_fodder.R`, because the
# per-item layers keep the circa-2000 reporting vocabulary: the United
# States' `grassnes` sits only on its Mexican border.
#
# The distinction is the point. Before it, a layer WHEP had simply never
# been told about looked exactly like one deliberately left out, and
# barley -- a major cereal -- sat absent from the file for as long as it
# existed. `test_earthstat_mapping.R` now asserts the file covers all 175
# layers, so the next omission fails a test instead of vanishing.
#
# `in_raster_archive` is a separate axis: whether the layer actually SHIPS
# in the zip the EarthStat URL serves. Three of the metadata table's 175
# names -- coir, gums and popcorn -- do not, verified by a fresh download on
# 2026-08-19 that extracted 172 crop directories. They exist as rasters in an
# older distribution, so this is the served archive being incomplete against
# its own metadata rather than the crops not existing.
#
# Downstream consumers usually filter with
# `dplyr::filter(!is.na(item_prod_code))`.
#
# The crosswalk is the *only* thing `prepare_crop_patterns()` iterates, so a
# crop absent from it gets no cell and `build_gridded_landuse()` drops its
# whole world total, in every country and every year, with no error. That is
# how barley -- the fourth-largest crop on Earth -- was missing until
# whep#877: 169 rows against the 172 crop directories the EarthStat tree
# ships. `tests/testthat/test_earthstat_mapping.R` is the guard; it asserts
# the set of `cft_mapping.csv` crops with no row here is exactly the six
# EarthStat publishes no raster for. Adding a row is inert until the
# `spatialize-crop-patterns` pin is rebuilt from it.
.read_earthstat_mapping <- function() {
  .find_extdata_file("earthstat_mapping.csv") |>
    readr::read_csv(
      show_col_types = FALSE,
      col_types = readr::cols(
        earthstat_name = readr::col_character(),
        item_prod_code = readr::col_integer(),
        item_prod_name = readr::col_character(),
        unmapped_reason = readr::col_character(),
        in_raster_archive = readr::col_logical(),
        pattern_group = readr::col_character()
      )
    )
}

# ---- EarthStat Crop Specific Fertilizer mapping (17 crops) ---------------
# The 17 crops of the EarthStat Crop Specific Fertilizer product, keyed to
# the same `item_prod_code` space as `earthstat_mapping.csv` above.
#
# Seven of these codes were from another vintage of the item table and
# named a different crop, or no crop at all: cassava 340 and cotton 274
# resolved to nothing in `items_prod`, while potato 328 was "Seed cotton,
# unginned", oilpalm 217 "Cashew nuts, in shell", rapeseed 223
# "Pistachios, in shell", sugarcane 780 "Jute, raw or retted" and
# sunflower 222 "Walnuts, in shell". The crosswalk 900 lines above had the
# right code for every one of them under the same EarthStat name, which is
# what these now use; `test_earthstat_mapping.R` asserts the two agree.
.earthstat_fertilizer_mapping <- function() {
  # Codes are the ones `inst/extdata/earthstat_mapping.csv` gives for the SAME
  # raster name, which is this script's own answer to the same question for the
  # harvested-area layer. Seven of the seventeen disagreed with it (#889), and
  # only two of the seven were detectable as bad codes: `cassava` 340 and
  # `cotton` 274 are not in `items_prod` at all, but `oilpalm` 217, `potato`
  # 328, `rapeseed` 223, `sugarcane` 780 and `sunflower` 222 are all perfectly
  # good item codes naming the WRONG crop -- cashews, seed cotton, pistachios,
  # jute and walnuts. So an existence check passes on five of them, and the
  # guard in `tests/testthat/test_earthstat_fertilizer_mapping.R` compares codes
  # against the CSV instead.
  tibble::tribble(
    ~earthstat_fert_name, ~item_prod_code,
    "barley",      44L,
    "cassava",    125L,
    "cotton",     328L,
    "groundnut",  242L,
    "maize",       56L,
    "millet",      79L,
    "oilpalm",    254L,
    "potato",     116L,
    "rapeseed",   270L,
    "rice",        27L,
    "rye",         71L,
    "sorghum",     83L,
    "soybean",    236L,
    "sugarbeet",  157L,
    "sugarcane",  156L,
    "sunflower",  267L,
    "wheat",       15L
  )
}

# ---- Read one EarthStat HarvestedAreaFraction crop ----------------------
.read_one_earthstat_crop <- function(
  earthstat_dir,
  crop_name,
  item_prod_code,
  target_res
) {
  tif_path <- file.path(
    earthstat_dir,
    crop_name,
    paste0(crop_name, "_HarvestedAreaFraction.tif")
  )
  if (!file.exists(tif_path)) {
    cli::cli_alert_warning("Missing: {tif_path}")
    return(tibble::tibble())
  }
  r <- terra::rast(tif_path)
  agg_factor <- as.integer(target_res / (5 / 60))
  r_agg <- terra::aggregate(r, fact = agg_factor, fun = "mean", na.rm = TRUE)
  # whep#1070 and whep#985: `harvest_fraction > 0` is not a tolerance.
  # EarthStat's float32 rasters carry their own arithmetic residue down to
  # denormals -- the `brazil` layer's smallest positive cell is 8.24e-42, and
  # 98.3% of its 510,866 positive cells are below 1e-12 -- and every one of
  # those is greater than zero, so 13.886% of this pin's rows were underflow
  # presented as an area. The floor lives in the package so the reasoning for
  # it is in one place and under test:
  # `whep:::.crop_pattern_signal_floor()` argues it from EarthStat's own
  # float32 precision.
  #
  # Zeroed, not dropped. The row set of this pin is the raster's footprint for
  # the crop, and the landuse engine reads absence as something other than
  # zero: it spreads a national area uniformly over a pair's pattern cells
  # when the pattern carries no signal, and cannot do that for a pair with no
  # cell at all. Writing zero keeps it seeing what it saw before, so re-pinning
  # moves no number; dropping the rows would not. The yield weighting in
  # `prepare_yield_inputs()` below used to be the second reason -- it promoted
  # a missing `harvest_fraction` to a weight of 1, the largest in the table --
  # and no longer is, because whep#1091 made an absent crop weigh zero there.
  .raster_to_tibble(r_agg, "harvest_fraction") |>
    dplyr::filter(!is.na(harvest_fraction), harvest_fraction > 0) |>
    dplyr::mutate(
      harvest_fraction = dplyr::if_else(
        harvest_fraction < whep:::.crop_pattern_signal_floor(),
        0,
        harvest_fraction
      ),
      item_prod_code = item_prod_code
    )
}

# ---- Read one EarthStat fertilizer raster (N, P, or K) ------------------
.read_one_earthstat_fertilizer <- function(
  fert_dir,
  crop_name,
  item_prod_code,
  nutrient,
  target_res
) {
  tif_name <- paste0(crop_name, "_", nutrient, "Application_Rate.tif")
  tif_path <- file.path(fert_dir, paste0("Fertilizer_", crop_name), tif_name)
  if (!file.exists(tif_path)) {
    # Said out loud, like the harvested-area reader above. A layer that is
    # simply absent used to leave nothing behind at all: an empty tibble
    # binds away to nothing, so the output was short by one crop with no
    # record anywhere that it had been asked for.
    cli::cli_alert_warning("Missing: {tif_path}")
    return(tibble::tibble())
  }
  r <- terra::rast(tif_path)
  src_res <- terra::res(r)[1]
  agg_factor <- max(1L, as.integer(round(target_res / src_res)))
  if (agg_factor > 1) {
    r_agg <- terra::aggregate(r, fact = agg_factor, fun = "mean", na.rm = TRUE)
  } else {
    r_agg <- r
  }
  col_name <- paste0("kg_", tolower(substr(nutrient, 1, 1)), "_ha")
  .raster_to_tibble(r_agg, col_name) |>
    dplyr::filter(!is.na(.data[[col_name]]), .data[[col_name]] > 0) |>
    dplyr::mutate(item_prod_code = item_prod_code)
}

# ---- Read one EarthStat YieldPerHectare raster ---------------------------
.read_one_earthstat_yield <- function(
  earthstat_dir,
  crop_name,
  item_prod_code,
  target_res
) {
  tif_path <- file.path(
    earthstat_dir,
    crop_name,
    paste0(crop_name, "_YieldPerHectare.tif")
  )
  if (!file.exists(tif_path)) {
    cli::cli_alert_warning("Missing: {tif_path}")
    return(tibble::tibble())
  }
  r <- terra::rast(tif_path)
  agg_factor <- as.integer(target_res / (5 / 60))
  r_agg <- terra::aggregate(r, fact = agg_factor, fun = "mean", na.rm = TRUE)
  .raster_to_tibble(r_agg, "yield_t_ha") |>
    dplyr::filter(!is.na(yield_t_ha), yield_t_ha > 0) |>
    dplyr::mutate(item_prod_code = item_prod_code)
}

# ---- LUH2 static variable reader ----------------------------------------
.read_luh2_static <- function(luh2_dir, var_name) {
  static_path <- file.path(luh2_dir, "staticData_quarterdeg.nc")
  nc <- ncdf4::nc_open(static_path)
  on.exit(ncdf4::nc_close(nc))
  lat <- ncdf4::ncvar_get(nc, "lat")
  vals <- ncdf4::ncvar_get(nc, var_name)
  r <- terra::rast(t(vals), extent = terra::ext(-180, 180, -90, 90))
  if (lat[1] < lat[length(lat)]) {
    r <- terra::flip(r, direction = "vertical")
  }
  r
}

.read_luh2_carea <- function(luh2_dir) {
  .read_luh2_static(luh2_dir, "carea")
}

# ---- LUH2 single-variable reader (for livestock/pasture) -----------------
# `time_idx` must already be resolved with `.luh2_time_idx()`: clamping here
# would be invisible to the caller writing the year label (whep#256).
.read_luh2_variable <- function(nc_path, varname, time_idx) {
  nc <- ncdf4::nc_open(nc_path)
  on.exit(ncdf4::nc_close(nc))
  lat <- ncdf4::ncvar_get(nc, "lat")
  vals <- ncdf4::ncvar_get(
    nc,
    varname,
    start = c(1, 1, time_idx),
    count = c(-1, -1, 1)
  )
  vals[is.na(vals)] <- 0
  r <- terra::rast(t(vals), extent = terra::ext(-180, 180, -90, 90))
  if (lat[1] < lat[length(lat)]) {
    r <- terra::flip(r, direction = "vertical")
  }
  r
}

# ---- LUH2 multi-variable reader (for cropland types) --------------------
# Calendar year -> 1-based LUH2 time index, clamped to the end of the record
# with a warning. The logic lives in `whep:::.luh2_clamped_time_idx()` so it is
# covered by the test suite and shared with `_gen_type_cropland.R`, which used
# to compute the index bare and abort inside `ncvar_get()` (whep#256).
.luh2_time_idx <- function(nc_path, yr) {
  whep:::.luh2_clamped_time_idx(nc_path, yr)
}

.read_luh2_variables <- function(nc_path, var_names, time_idx) {
  nc <- ncdf4::nc_open(nc_path)
  on.exit(ncdf4::nc_close(nc))
  lon <- ncdf4::ncvar_get(nc, "lon")
  lat <- ncdf4::ncvar_get(nc, "lat")
  n_lon <- length(lon)
  n_lat <- length(lat)
  lat_desc <- lat[1] > lat[length(lat)]
  purrr::map(var_names, \(vname) {
    vals <- ncdf4::ncvar_get(
      nc,
      vname,
      start = c(1, 1, time_idx),
      count = c(n_lon, n_lat, 1)
    )
    r <- terra::rast(t(vals), extent = terra::ext(-180, 180, -90, 90))
    if (!lat_desc) {
      r <- terra::flip(r, direction = "vertical")
    }
    r[is.nan(terra::values(r))] <- 0
    r[is.na(terra::values(r))] <- 0
    r
  }) |>
    rlang::set_names(var_names)
}

# ---- Read LUH2 cropland for one year (per-type + total) ------------------
.read_luh2_year <- function(luh2_dir, yr, crop_vars, carea_rast, target_res) {
  states_path <- file.path(luh2_dir, "states.nc")
  mgmt_path <- file.path(luh2_dir, "management.nc")
  irrig_vars <- paste0("irrig_", crop_vars)

  # LUH2 v2h time axis: index 1 = year 850 CE. The historical record
  # currently ends at 2022 (1173 time steps). For requested years past
  # the LUH2 record (e.g. 2023+ in releases where FAOSTAT extends further
  # than LUH2), reuse the most recent LUH2 slice so the prep does not
  # abort. .read_luh2_variables is given the clamped index.
  time_idx <- .luh2_time_idx(states_path, yr)

  crop_rasters <- .read_luh2_variables(states_path, crop_vars, time_idx)
  irrig_rasters <- .read_luh2_variables(mgmt_path, irrig_vars, time_idx)

  agg_factor <- as.integer(target_res / 0.25)
  carea_ha <- carea_rast * 100

  type_rows <- purrr::map(crop_vars, \(cv) {
    iv <- paste0("irrig_", cv)
    type_ha_r <- crop_rasters[[cv]] * carea_ha
    type_ir_r <- irrig_rasters[[iv]] * crop_rasters[[cv]] * carea_ha
    type_ha_r <- terra::aggregate(
      type_ha_r,
      fact = agg_factor,
      fun = "sum",
      na.rm = TRUE
    )
    type_ir_r <- terra::aggregate(
      type_ir_r,
      fact = agg_factor,
      fun = "sum",
      na.rm = TRUE
    )
    ha_tbl <- .raster_to_tibble(type_ha_r, "type_ha")
    ir_tbl <- .raster_to_tibble(type_ir_r, "type_irrig_ha")
    dplyr::left_join(ha_tbl, ir_tbl, by = c("lon", "lat")) |>
      dplyr::filter(!is.na(type_ha), type_ha > 0) |>
      dplyr::mutate(
        type_irrig_ha = dplyr::if_else(is.na(type_irrig_ha), 0, type_irrig_ha),
        luh2_type = cv,
        year = yr
      )
  }) |>
    dplyr::bind_rows() |>
    dplyr::mutate(
      luh2_type = dplyr::if_else(luh2_type == "c4per", "c3per", luh2_type)
    ) |>
    dplyr::summarise(
      type_ha = sum(type_ha),
      type_irrig_ha = sum(type_irrig_ha),
      .by = c(lon, lat, year, luh2_type)
    )

  total_rows <- type_rows |>
    dplyr::summarise(
      cropland_ha = sum(type_ha),
      irrigated_ha = sum(type_irrig_ha),
      .by = c(lon, lat, year)
    )

  list(total = total_rows, by_type = type_rows)
}

# ---- LUH2 country-level cropland + irrigation totals ---------------------
.luh2_country_totals <- function(
  luh2_dir,
  year_range,
  country_grid,
  target_res
) {
  cli::cli_alert_info("Computing country-level cropland & irrigation from LUH2")

  crop_vars <- c("c3ann", "c4ann", "c3per", "c4per", "c3nfx")
  irrig_vars <- paste0("irrig_", crop_vars)
  states_path <- file.path(luh2_dir, "states.nc")
  mgmt_path <- file.path(luh2_dir, "management.nc")
  carea_ha_r <- .read_luh2_carea(luh2_dir) * 100
  agg_factor <- as.integer(target_res / 0.25)

  n_workers <- .auto_spatialize_workers(
    length(year_range),
    worker_mb_default = 9000
  )
  cli::cli_alert_info("LUH2 country-total workers: {n_workers}")
  per_year_fn <- \(yr) {
    if (yr %% 10 == 0) {
      cli::cli_alert("LUH2 country totals: year {yr}")
    }
    time_idx <- .luh2_time_idx(states_path, yr)
    crop_r <- .read_luh2_variables(states_path, crop_vars, time_idx)
    irrig_r <- .read_luh2_variables(mgmt_path, irrig_vars, time_idx)
    purrr::map(crop_vars, \(cv) {
      iv <- paste0("irrig_", cv)
      crop_ha_r <- crop_r[[cv]] * carea_ha_r
      irrig_ha_r <- irrig_r[[iv]] * crop_r[[cv]] * carea_ha_r
      crop_agg <- terra::aggregate(
        crop_ha_r,
        fact = agg_factor,
        fun = "sum",
        na.rm = TRUE
      )
      irrig_agg <- terra::aggregate(
        irrig_ha_r,
        fact = agg_factor,
        fun = "sum",
        na.rm = TRUE
      )
      crop_tbl <- .raster_to_tibble(crop_agg, "crop_ha")
      irrig_tbl <- .raster_to_tibble(irrig_agg, "irrig_ha")
      dplyr::left_join(crop_tbl, irrig_tbl, by = c("lon", "lat")) |>
        dplyr::filter(!is.na(.data$crop_ha), .data$crop_ha > 0) |>
        dplyr::mutate(
          irrig_ha = dplyr::if_else(is.na(.data$irrig_ha), 0, .data$irrig_ha),
          luh2_type = cv
        )
    }) |>
      dplyr::bind_rows() |>
      dplyr::inner_join(country_grid, by = c("lon", "lat")) |>
      dplyr::summarise(
        crop_ha = sum(.data$crop_ha),
        irrig_ha = sum(.data$irrig_ha),
        .by = c("area_code", "luh2_type")
      ) |>
      dplyr::mutate(year = yr)
  }
  per_year_results <- if (.Platform$OS.type == "windows") {
    lapply(year_range, per_year_fn)
  } else {
    parallel::mclapply(year_range, per_year_fn, mc.cores = n_workers)
  }
  per_year_results |>
    dplyr::bind_rows() |>
    dplyr::mutate(
      luh2_type = dplyr::if_else(
        .data$luh2_type == "c4per",
        "c3per",
        .data$luh2_type
      )
    ) |>
    dplyr::summarise(
      crop_ha = sum(.data$crop_ha),
      irrig_ha = sum(.data$irrig_ha),
      .by = c("year", "area_code", "luh2_type")
    )
}

# ---- Predecessor -> successor country mappings ---------------------------
.predecessor_successors <- function() {
  tibble::tribble(
    ~predecessor_code, ~successor_code,
    228L,   1L,    228L,  52L,    228L,  57L,    228L,  63L,
    228L,  73L,    228L, 108L,    228L, 113L,    228L, 119L,
    228L, 126L,    228L, 146L,    228L, 185L,    228L, 208L,
    228L, 213L,    228L, 230L,    228L, 235L,
    248L,  80L,    248L,  98L,    248L, 154L,
    248L, 198L,    248L, 272L,    248L, 273L,
     51L, 167L,     51L, 199L,
     15L, 255L,     15L, 256L,
    186L, 272L,    186L, 273L,
     62L, 238L,     62L, 178L,
    206L, 276L,    206L, 277L
  )
}

# ---- Redistribute predecessor data to successors -------------------------
.redistribute_predecessors <- function(crop_areas, luh2_totals) {
  pred_map <- .predecessor_successors()
  pred_codes <- unique(pred_map$predecessor_code)
  pred_rows <- crop_areas |>
    dplyr::filter(.data$area_code %in% pred_codes)
  if (nrow(pred_rows) == 0) {
    return(crop_areas)
  }

  other_rows <- crop_areas |>
    dplyr::filter(!.data$area_code %in% pred_codes)

  luh2_ctry <- luh2_totals |>
    dplyr::summarise(crop_ha = sum(.data$crop_ha), .by = c("year", "area_code"))

  redistributed <- pred_rows |>
    dplyr::inner_join(
      pred_map,
      by = c("area_code" = "predecessor_code"),
      relationship = "many-to-many"
    ) |>
    dplyr::left_join(
      luh2_ctry,
      by = c("year", "successor_code" = "area_code")
    ) |>
    dplyr::mutate(
      crop_ha = dplyr::if_else(is.na(.data$crop_ha), 0, .data$crop_ha)
    ) |>
    dplyr::mutate(
      group_total = sum(.data$crop_ha),
      share = dplyr::if_else(
        .data$group_total > 0,
        .data$crop_ha / .data$group_total,
        1 / dplyr::n()
      ),
      .by = c("year", "area_code", "item_prod_code")
    ) |>
    dplyr::mutate(
      harvested_area_ha = .data$harvested_area_ha * .data$share,
      area_code = .data$successor_code
    ) |>
    dplyr::filter(.data$harvested_area_ha > 0) |>
    dplyr::select("year", "area_code", "item_prod_code", "harvested_area_ha")

  n_pred <- length(unique(pred_rows$area_code))
  n_succ <- length(unique(redistributed$area_code))
  cli::cli_alert_success(
    "Redistributed {n_pred} predecessor entities to {n_succ} successor states"
  )

  dplyr::bind_rows(other_rows, redistributed)
}

# ---- Dual-key polity attachment (epic #458 / Policy 14) ------------------
# Attach canonical year-aware `polity_code` alongside legacy `area_code` on
# `country_areas` and `livestock_country_data`. Dual-key pins work natively on
# `polity_code` grids and fall back cleanly to legacy `area_code`-only grids
# (PR #1858). Resolves distinct `(area_code, year)` pairs once via
# `whep::add_polity_code()` and aborts if any row fails to resolve or collides
# onto a duplicate native key.
.attach_spatial_polity_code <- function(df, key_cols, label) {
  out <- tibble::as_tibble(df)
  if (nrow(out) == 0L) {
    out$polity_code <- character(0L)
    return(dplyr::relocate(out, "polity_code", .after = "area_code"))
  }

  pairs <- dplyr::distinct(out, .data$area_code, .data$year)
  resolved <- whep::add_polity_code(
    pairs,
    code_column = "area_code",
    year_column = "year",
    polity_code_column = "polity_code"
  ) |>
    dplyr::select("area_code", "year", "polity_code")

  missing_rows <- resolved |>
    dplyr::filter(
      is.na(.data$polity_code) | !nzchar(trimws(.data$polity_code))
    )
  if (nrow(missing_rows) > 0L) {
    bad_areas <- sort(unique(missing_rows$area_code))
    cli::cli_abort(
      c(
        "{label} has {nrow(missing_rows)} {.code (area_code, year)} pair{?s}
         with no canonical {.field polity_code}.",
        x = "Unresolved area_code{?s}: {.val {utils::head(bad_areas, 10L)}}.",
        i = "Every row in dual-key spatialize pins must carry a non-missing
             {.field polity_code}."
      ),
      class = "whep_spatialize_polity_unresolved"
    )
  }

  out <- out |>
    dplyr::select(-dplyr::any_of("polity_code")) |>
    dplyr::left_join(
      resolved,
      by = c("area_code", "year"),
      relationship = "many-to-one"
    ) |>
    dplyr::relocate("polity_code", .after = "area_code")

  dup_mask <- duplicated(out[key_cols])
  if (any(dup_mask)) {
    bad_pols <- sort(unique(out$polity_code[dup_mask]))
    cli::cli_abort(
      c(
        "{label} repeats a native {.field polity_code} key after resolution.",
        x = "Duplicate polity_code{?s}: {.val {utils::head(bad_pols, 10L)}}.",
        i = "Distinct {.field area_code} rows collided onto the same
             {.val {key_cols}} key."
      ),
      class = "whep_spatialize_polity_duplicate"
    )
  }
  out
}

# ---- Atomic write helpers ------------------------------------------------
.write_parquet_atomic <- function(data, path) {
  out_dir <- dirname(path)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = ".whep.", tmpdir = out_dir, fileext = ".parquet")
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  nanoparquet::write_parquet(data, tmp)
  if (!file.rename(tmp, path)) {
    cli::cli_abort("Failed to move parquet into place: {.path {path}}.")
  }
  invisible(path)
}

.save_rds_atomic <- function(object, path) {
  out_dir <- dirname(path)
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)
  tmp <- tempfile(pattern = ".whep.", tmpdir = out_dir, fileext = ".rds")
  on.exit(if (file.exists(tmp)) unlink(tmp), add = TRUE)
  saveRDS(object, tmp)
  if (!file.rename(tmp, path)) {
    cli::cli_abort("Failed to move RDS into place: {.path {path}}.")
  }
  invisible(path)
}

.finalise_nc_list <- function(nc_list) {
  errs <- character()
  for (item in nc_list) {
    if (is.null(item)) {
      next
    }
    err_msg <- tryCatch(
      {
        .nc_finalise(item)
        NULL
      },
      error = function(e) conditionMessage(e)
    )
    if (!is.null(err_msg)) {
      errs <- c(errs, err_msg)
    }
  }
  if (length(errs) > 0L) {
    cli::cli_abort(c(
      "Failed to finalise {length(errs)} NetCDF file{?s}.",
      stats::setNames(errs, rep("x", length(errs)))
    ))
  }
  invisible(NULL)
}

# ---- Save parquet helper -------------------------------------------------
.save_parquet <- function(data, dir, name) {
  path <- file.path(dir, paste0(name, ".parquet"))
  .write_parquet_atomic(data, path)
  sz <- round(file.size(path) / 1024 / 1024, 1)
  cli::cli_alert_success("{name}.parquet: {nrow(data)} rows ({sz} MB)")
  invisible(path)
}

# ---- Load or cache production data ----------------------------------------
# The cache is keyed on a fingerprint of every package dataset plus the
# cached table's own schema and `area_code` domain, not on the year span
# alone: a cache written under an older area model must be rebuilt loudly
# rather than silently reused (whep#657). The logic lives in
# `whep:::.prod_cache_*()` so it is covered by the test suite.
#
# `unfold_predecessor` is `options(whep.unfold_predecessor_bucket)` for the
# build, set here rather than inherited so a session-wide option cannot leak
# into a cache that does not record it. Each mode has its own cache file, and
# a non-default mode enters the fingerprint as well.
.load_or_cache_production <- function(
  output_dir,
  year_range,
  unfold_predecessor = "none"
) {
  suffix <- if (identical(unfold_predecessor, "none")) {
    ""
  } else {
    paste0("_unfold_", unfold_predecessor)
  }
  prod_cache <- file.path(output_dir, paste0(".prod_cache", suffix, ".parquet"))
  meta_path <- file.path(output_dir, paste0(".prod_cache", suffix, ".meta.rds"))
  withr::local_options(whep.unfold_predecessor_bucket = unfold_predecessor)
  fingerprint <- .prod_cache_mode_fingerprint(unfold_predecessor)
  if (file.exists(prod_cache)) {
    cached <- nanoparquet::read_parquet(prod_cache)
    meta <- if (file.exists(meta_path)) readRDS(meta_path) else NULL
    reason <- whep:::.prod_cache_stale_reason(
      meta,
      year_range,
      fingerprint,
      cached
    )
    if (is.null(reason)) {
      cli::cli_alert_info("Reading cached production data")
      return(cached)
    }
    cli::cli_alert_warning(
      "Discarding stale production cache ({reason}); rebuilding for \\
      {min(year_range)}-{max(year_range)}"
    )
  }
  prod <- whep::build_primary_production(
    start_year = min(year_range),
    end_year = max(year_range)
  )
  .write_parquet_atomic(prod, prod_cache)
  .save_rds_atomic(whep:::.prod_cache_meta(prod, fingerprint), meta_path)
  cli::cli_alert_info("Cached production data for reuse")
  prod
}

# The default mode keeps the fingerprint it always had, so no existing cache
# is invalidated by this argument existing.
.prod_cache_mode_fingerprint <- function(unfold_predecessor) {
  digests <- whep:::.whep_data_digests()
  if (!identical(unfold_predecessor, "none")) {
    digests <- c(digests, unfold_predecessor_bucket = unfold_predecessor)
  }
  whep:::.prod_cache_fingerprint(digests)
}


# ==== Section 1: Country grid ============================================
#
# Rasterize NaturalEarth to a 0.5-degree grid with WHEP area_code.

# Present-day iso3c -> area_code from whep::polity_area_crosswalk.
# Shared by prepare_country_grid() and build_cell_polity_fraction() so the
# country grid and the cell x polity crosswalk stay consistent.
.spatialize_area_lookup <- function() {
  tbl <- .spatialize_regions_table()
  lookup <- tbl[
    !is.na(tbl$iso3c) & !is.na(tbl$area_code),
    c("iso3c", "area_code")
  ]
  lookup[!duplicated(lookup$iso3c), , drop = FALSE]
}

.spatialize_regions_table <- function() {
  cw <- whep::polity_area_crosswalk
  open_end_year <- max(cw$polity_end_year, na.rm = TRUE)
  is_current <- !is.na(cw$polity_end_year) & cw$polity_end_year >= open_end_year
  keep <- !is.na(cw$area_code) &
    !is.na(cw$polity_code) &
    (is_current | cw$area_code %in% c(15L, 51L, 151L, 186L, 228L, 248L))
  cw <- cw[keep, , drop = FALSE]
  ord <- order(
    as.integer(cw$area_code),
    !is_current[keep],
    -ifelse(is.na(cw$polity_end_year), -Inf, cw$polity_end_year)
  )
  cw <- cw[ord, , drop = FALSE]
  cw <- cw[!duplicated(as.integer(cw$area_code)), , drop = FALSE]
  pr <- whep::polity_regions
  idx <- match(cw$polity_code, pr$polity_code)
  tibble::tibble(
    iso3c = as.character(cw$area_iso3c),
    area_code = as.integer(cw$area_code),
    area_name = as.character(cw$area_name),
    continent = pr$continent[idx],
    region = pr$region[idx],
    EU27 = pr$eu27[idx]
  )
}

# The iso3c a Natural Earth admin-0 feature is looked up under: ISO_A3, then
# ISO_A3_EH, then ADM0_A3, then the polity-registry aliases below. Shared by
# the country grid and the cell x polity crosswalk so the two cannot resolve a
# feature differently -- the crosswalk is restricted to the country grid's
# cells, so a feature only one of them resolved would still vanish.
.natural_earth_iso3c <- function(countries) {
  iso_raw <- as.character(countries$ISO_A3)
  iso_eh <- as.character(countries$ISO_A3_EH)
  iso_adm <- as.character(countries$ADM0_A3)
  iso3c <- dplyr::if_else(
    iso_raw != "-99",
    iso_raw,
    dplyr::if_else(iso_eh != "-99", iso_eh, iso_adm)
  )
  aliases <- .natural_earth_iso3c_aliases()
  aliased <- aliases$iso3c[match(iso3c, aliases$ne_iso3c)]
  dplyr::coalesce(aliased, iso3c)
}

# NATURAL EARTH CODES THAT ARE NOT ISO3, MAPPED TO THE POLITY THAT HOLDS THEM.
#
# Natural Earth gives de facto entities and disputed patches their own ADM0_A3
# with no ISO3 code, and regions.csv cannot match a code that is not ISO3, so
# the feature contributed no cell to either grid and its land vanished from
# every gridded build. Somaliland (`SOL`) is the large one: 55 cells and
# 10.5 Mha of IMAGE 2010 agricultural land in northern Somalia (whep#1297).
#
# The targets are not chosen here; they are read off the polity registry. Each
# feature was intersected with the present-day (2020) national polities of
# `whep::polities`, and is aliased only when one polity holds at least half of
# the feature's area and at least 90% of the part any polity covers, and that
# polity has a regions.csv code. `overlap` is that polity's share of the
# feature's area; the rest lies outside every polity (a coastline-resolution
# difference -- a third of Aland), except 4.3% of the Patagonian ice field,
# which the registry puts in Chile. This keeps the fractional crosswalk on the
# same territory the year-aware polycell support assigns from those geometries.
#
# Deliberately NOT aliased, because the registry does not settle them:
#   * Western Sahara (`ESH`): 98% inside `ESH-1975-2025` and 99.5% inside
#     `MAR-1979-2025` at once, and `ESH` has no regions.csv row;
#   * Kosovo (`KOS`): its own polity, `KOS-2008-2025`, with no area_code
#     (whep#933); `SRB-2008-2025` covers 1.4% of it;
#   * Vatican, Monaco, Andorra, Liechtenstein, San Marino: their own polities;
#   * Akrotiri (`WSB`, 30% inside Cyprus) and Guantanamo Bay (`USG`, 16%
#     inside Cuba): below the coverage threshold.
.natural_earth_iso3c_aliases <- function() {
  tibble::tribble(
    ~ne_iso3c, ~iso3c, ~polity_code,    ~overlap, ~ne_admin,
    "SOL",     "SOM",  "SOM-1960-2025", 0.991,    "Somaliland",
    "CYN",     "CYP",  "CYP-1879-2025", 0.940,    "Northern Cyprus",
    "CNM",     "CYP",  "CYP-1879-2025", 0.996,    "Cyprus No Mans Area",
    "ESB",     "CYP",  "CYP-1879-2025", 0.992,    "Dhekelia Sovereign Base",
    "ALA",     "FIN",  "FIN-1940-2025", 0.677,    "Aland",
    "KAS",     "PAK",  "PAK-1971-2025", 0.994,    "Siachen Glacier",
    "BRT",     "SDN",  "SDN-2011-2025", 1.000,    "Bir Tawil",
    "SPI",     "ARG",  "ARG-1800-2025", 0.959,    "S. Patagonian Ice Field"
  )
}

# Resolve a reference dataset's own country labels to the grid's `area_code`.
#
# The reference N datasets name countries in their own vocabulary, so each one
# used to carry its own repair list in this script. `resolve_polity_label()`
# decides those labels against `whep::polity_label_aliases`, the map published
# by whep-polities, so the decision lives upstream instead of being re-stated
# here (#494).
#
# THE RESOLVER ANSWERS A POLITY AND THIS SCRIPT IS KEYED ON AN AREA, so the
# answer has to be bridged back, and WHICH bridge is not a free choice.
# `polity_area_crosswalk$polity_area_code` is a different code space from the
# one the grid carries: it holds 206 "Sudan (former)" where `regions.csv` holds
# 276, and Ethiopia's two FAOSTAT areas (62 and 238) both sit under 238. Neither
# 206 nor 62 is a code any grid cell has, so bridging through it would attach
# Sudan's rates to cells that do not exist. The bridge therefore goes through
# the polity's own `iso3_code` and back through the SAME iso3c -> area_code
# table the grid is rasterised from, which is a relabelling of the join this
# script already did rather than a change of code space.
#
# `area_lookup` is any data frame carrying `iso3c` and `area_code`; pass the
# same one the caller joins with.
.spatialize_label_area_code <- function(label, source, year, area_lookup) {
  keys <- unique(data.frame(
    label = as.character(label),
    year = as.integer(year),
    stringsAsFactors = FALSE
  ))
  polity <- whep::resolve_polity_label(
    keys$label,
    source = source,
    year = keys$year
  )
  # `match()` treats NA as a value, so an unresolved label would otherwise pick
  # up whatever row happens to carry an NA key. An unresolved label must stay
  # unresolved through both hops.
  iso <- .lookup_no_na(
    polity,
    whep::polities$polity_code,
    whep::polities$iso3_code
  )
  area <- .lookup_no_na(iso, area_lookup$iso3c, area_lookup$area_code)
  area[match(
    paste(as.character(label), as.integer(year)),
    paste(keys$label, keys$year)
  )]
}

# `match()` with `NA` on either side, made to answer NA.
.lookup_no_na <- function(x, from, to) {
  hit <- match(x, from)
  hit[is.na(x)] <- NA_integer_
  to[hit]
}

# Mueller et al. (2012) publish crop-specific fertiliser application rates
# "circa 2000" (Nature 490:254-257, doi:10.1038/nature11420; the archived
# rasters are Zenodo record 5260732), and `whep::mueller_synthetic_n` carries no
# year of its own. The year is load-bearing rather than cosmetic: the published
# alias `SRM -> SCG-1992-2006` is scoped to 1992-2006, which is what makes the
# dataset's "SRM" resolve to Serbia and Montenegro instead of to nothing.
.mueller_base_year <- function() 2000L

# The year that scopes an alias is the vintage of the LABEL VOCABULARY, not the
# year the measurement refers to, and for `whep::crops_manure_n` the two are
# decades apart. West et al. (2014) distribute their manure N over EarthStat's
# circa-2000 harvested areas (Science 345:325-328,
# doi:10.1126/science.1246067), but the dataset names countries in the ISO
# 3166-1 vocabulary current when it was published: it carries `SRB`, `MNE`,
# `SSD`, `CZE`, `SVK`, `COD` and `TLS`, and carries no `SCG`, `SUD`, `CSK`,
# `YUG`, `ZAR` or `TMP`. `SSD` alone dates the vocabulary to 2011 or later.
#
# Reading these labels "in 2000", as whep#576 measured, would therefore fold
# Serbia and Montenegro back into `SCG` and merge South Sudan into Sudan
# (former) -- discarding a distinction the source itself makes, and attaching
# the result to codes the present-day country grid has no cells for. Every year
# from 2011 on maps all 183 country labels exactly as the plain `iso3c` join
# does, so the constant is not load-bearing (test_prepare_nitrogen.R asserts
# that over 2011-2023); 2014 is West et al.'s publication year.
.crops_manure_label_year <- function() 2014L

# West et al.'s `RoW` row is a residual over the countries they did not
# itemise. The published alias map sends it to polity ROW and hence to area
# 999, but WHEP's 999 is a DIFFERENTLY DEFINED residual -- since whep#628 it
# holds only the territories that report nothing -- and the country grid is
# rasterised from NaturalEarth ISO3 polygons, none of which carry it. Equating
# the two residuals would attach 55,582 Mg of manure N (0.05 % of the 112.8 Mt
# total) to an area code with no cells, so the reader drops it, exactly as the
# straight `iso3c` join it replaces did.
.rest_of_world_area_code <- function() 999L

# Resolve `whep::lassaletta_grassland_share`'s country labels to the grid's
# `area_code`. THE TWO ROUTES ARE ALTERNATIVES, NOT A FALLBACK CHAIN, and they
# disagree on 547 of 6,909 rows, so which one runs is the caller's choice:
#
#   "alias_map"  (default) decides it against `whep::polity_label_aliases` at
#                the row's own year, then bridges polity -> iso3 -> area
#                exactly as `.spatialize_label_area_code()` does for the
#                other readers.
#   "area_name"  joins the label onto `regions.csv`'s `area_name` (the
#                pre-#649 default, kept for comparison).
#
# Measured against real package data, `"alias_map"` resolves 6,713 rows where
# `"area_name"` resolves 6,370. It gains 445 rows over 10 labels the name join
# only spells differently (China, Cote d'Ivoire, DPRepublic of Korea, Cape
# Verde, Swaziland, Sudan (former), Ethiopia PDR, Belgium-Luxemburg, FSU,
# Occupied Palestinian Territory). It loses 102 over 5 labels it dates outside
# their polity's life (South Sudan 49, Yugoslav SFR 18, Czechoslovakia 16, Viet
# Nam 14, Botswana 5).
#
# Why the alias route is the default (whep#649): every gain is a misspelling,
# i.e. a share the name join silently dropped. China, the large one, has no
# share at all under the name join, so its 1961-2009 synthetic N fell through
# to 100% cropland. Against the FAOSTAT synthetic-N totals of 1961-2009, the
# Lassaletta-routed grassland synthetic N goes from 156.7 to 197.9 Mt: China
# +22.5, USSR +16.2, Belgium-Luxembourg +2.4. That is before the EuroAgriDB
# override, which replaces the Belgium-Luxembourg share in every year, and the
# present-day grid has no USSR (SUN) cell, so China is what reaches the grid.
# The losses move almost nothing.
# South Sudan's and Botswana's shares are zero. Czechoslovakia and Yugoslav SFR
# are refused only after they dissolved, when FAOSTAT books no N total under
# codes 51 and 248. Viet Nam 1961-1974 loses shares of at most 0.003 (0.002 Mt
# of its 24.8 Mt). The test file pins this. A name-join fallback for the
# refused years would recover only that 0.002 Mt, and it would be a silent
# fallback, so it is not built. The route actually used is stamped in
# `method_grass_share`.
.grass_share_area_code <- function(label, year, area_lookup, route) {
  if (identical(route, "alias_map")) {
    return(.spatialize_label_area_code(
      label,
      source = "lassaletta-grassland-share",
      year = year,
      area_lookup = area_lookup
    ))
  }
  .lookup_no_na(label, area_lookup$area_name, area_lookup$area_code)
}

# `.distribute_n_to_crops()` joins the grassland share on (year, area_code), so
# a second row for one key fans every national nitrogen row out -- a structural
# break that no row count, mass total or area-code set on this reader's own
# output would show (the shape of the whep#480 revert, whep#563).
#
# The name route never produces one. The alias route produces 49, all on area
# 276: Lassaletta lists both "Sudan" and "Sudan (former)" for every year
# 1961-2009 and both resolve to Sudan. Collapsing them is only safe while they
# agree, which they do (both series are 0 throughout), so a disagreement aborts
# instead of averaging the two shares or preferring one label -- either would
# be a methodological choice, and this helper must not take it.
.dedup_grass_share <- function(lass) {
  shares <- dplyr::distinct(lass, year, area_code, grass_share)
  clash <- shares |>
    dplyr::add_count(year, area_code, name = "n_shares") |>
    dplyr::filter(n_shares > 1)
  if (nrow(clash) > 0) {
    cli::cli_abort(c(
      "Two grassland shares resolve to one {.field (year, area_code)} key.",
      x = "{nrow(clash)} row{?s} over
        {dplyr::n_distinct(clash$area_code)} area code{?s}.",
      i = "Averaging them or preferring one label is a methodological
        choice, so it is not made here."
    ))
  }
  shares
}

prepare_country_grid <- function(l_files_dir, target_res) {
  cli::cli_h2("Section 1: Country grid")

  shp_path <- file.path(
    l_files_dir,
    "NaturalEarth",
    "Countries_shape",
    "ne_10m_admin_0_countries.shp"
  )
  countries <- terra::vect(shp_path)
  iso3c <- .natural_earth_iso3c(countries)

  countries$area_code <- dplyr::left_join(
    tibble::tibble(iso3c = iso3c),
    .spatialize_area_lookup(),
    by = "iso3c"
  )$area_code

  ref <- terra::rast(
    resolution = target_res,
    xmin = -180,
    xmax = 180,
    ymin = -90,
    ymax = 90
  )

  cli::cli_alert_info("Rasterizing shapefile to {target_res}-degree grid")
  grid_rast <- terra::rasterize(countries, ref, field = "area_code")

  # Coerce to integer BEFORE dropping NA: terra writes its integer NoData as the
  # sentinel -2147483648, which is not NA, so filtering first would leave those
  # ocean/unassigned cells in and only NA them at as.integer(). as.integer()
  # maps the sentinel to NA, then the filter drops it (#381).
  result <- .raster_to_tibble(grid_rast, "area_code") |>
    dplyr::mutate(area_code = as.integer(area_code)) |>
    dplyr::filter(!is.na(area_code))

  cli::cli_alert_success("country_grid: {nrow(result)} cells")
  result
}


# ==== Section 1b: Cell x polity fractions ================================
#
# Fraction of each cell's land area in each polity, from FRACTIONAL coverage of
# the same NaturalEarth polygons the country grid uses (vs the centroid
# assignment in prepare_country_grid, which gives one polity per cell). Border
# cells split proportionally so grass / livestock are attributed across
# polities respecting within-cell boundaries. Writes cell_polity_fraction
# (lon, lat, area_code, polity_frac); polity_frac sums to 1 per cell.

build_cell_polity_fraction <- function(
  l_files_dir,
  country_grid = NULL,
  target_res = 0.5,
  subcells = 6L,
  restrict_to_grid = TRUE
) {
  if (
    !is.logical(restrict_to_grid) ||
      length(restrict_to_grid) != 1L ||
      is.na(restrict_to_grid)
  ) {
    cli::cli_abort(
      "{.arg restrict_to_grid} must be {.val {TRUE}} or {.val {FALSE}}.",
      class = "whep_polity_fraction_restrict_arg"
    )
  }
  if (isTRUE(restrict_to_grid) && is.null(country_grid)) {
    cli::cli_abort(
      c(
        "{.arg country_grid} is required when {.code restrict_to_grid = TRUE}.",
        i = "Pass the simulated {.arg country_grid} or set
          {.code restrict_to_grid = FALSE} for the unrestricted Natural Earth
          fractional grid."
      ),
      class = "whep_polity_fraction_missing_grid"
    )
  }

  cli::cli_h2("Section 1b: Cell x polity fractions")
  shp_path <- file.path(
    l_files_dir,
    "NaturalEarth",
    "Countries_shape",
    "ne_10m_admin_0_countries.shp"
  )
  countries <- terra::vect(shp_path)
  iso3c <- .natural_earth_iso3c(countries)
  # Same iso3c -> area_code lookup as the country grid, so the crosswalk covers
  # the same vocabulary as the simulated grid.
  matched <- dplyr::left_join(
    tibble::tibble(iso3c = iso3c),
    .spatialize_area_lookup(),
    by = "iso3c"
  )$area_code
  countries$area_code <- matched
  n_features <- length(matched)
  n_matched <- sum(!is.na(matched))
  cli::cli_alert_info(
    "iso3c -> area_code: matched {n_matched} of {n_features} country features"
  )
  if (n_matched < n_features) {
    unmatched <- sort(unique(iso3c[is.na(matched) & iso3c != "-99"]))
    cli::cli_warn(c(
      "!" = "{length(unmatched)} country feature{?s} had no area_code and
        contribute no cells.",
      i = "Unmatched iso3c: {unmatched}."
    ))
  }

  ref <- terra::rast(
    resolution = target_res / subcells,
    xmin = -180,
    xmax = 180,
    ymin = -90,
    ymax = 90
  )
  fine <- terra::rasterize(countries, ref, field = "area_code")
  d <- data.table::as.data.table(.raster_to_tibble(fine, "area_code"))
  d <- d[!is.na(area_code)]
  d[,
    lon := floor((lon + 180) / target_res) * target_res - 180 + target_res / 2
  ]
  d[, lat := floor((lat + 90) / target_res) * target_res - 90 + target_res / 2]
  counts <- d[, .(n = .N), by = .(lon, lat, area_code)]
  # Coerce to the integer polity code and drop any subcells that carry no valid
  # code, before the fraction is normalised, so the crosswalk never emits an NA
  # area_code and the surviving fractions still sum to 1.
  counts[, area_code := as.integer(area_code)]
  counts <- counts[!is.na(area_code)]

  matched_codes <- sort(unique(as.integer(matched[!is.na(matched)])))
  raw_codes <- sort(unique(counts$area_code))
  before <- nrow(unique(counts[, .(lon, lat)]))
  grid_cells_missing <- 0L

  if (isTRUE(restrict_to_grid)) {
    # Restrict to the simulated model grid: without this the Natural Earth land
    # mask (Antarctica, small territories, etc.) injects cells LPJmL never
    # simulates, which arrive downstream with non-finite drainage (see #381 and
    # #695). The cell filter keeps every polity fragment of a retained cell.
    grid_cells <- unique(
      data.table::as.data.table(country_grid)[, .(lon, lat)]
    )
    counts <- merge(counts, grid_cells, by = c("lon", "lat"))
    after <- nrow(unique(counts[, .(lon, lat)]))
    grid_cells_missing <- as.integer(nrow(grid_cells) - after)
    cli::cli_alert_info(
      "restricted crosswalk to the simulated grid: {before} -> {after} cells"
    )
  } else {
    after <- before
  }

  kept_codes <- sort(unique(counts$area_code))
  diag <- .polity_frac_coverage(
    matched_codes = matched_codes,
    raw_codes = raw_codes,
    kept_codes = kept_codes,
    grid_stats = list(
      restrict_to_grid = isTRUE(restrict_to_grid),
      n_cells_before_grid = as.integer(before),
      n_cells_after_grid = as.integer(after),
      grid_cells_missing = grid_cells_missing
    ),
    subcell_spec = list(
      subcells = as.integer(subcells),
      target_res = target_res
    )
  )

  # Renormalise so each retained cell's polity fractions still sum to 1 after
  # dropping unassigned subcells.
  counts[, polity_frac := n / sum(n), by = .(lon, lat)]
  cli::cli_alert_success("cell x polity: {nrow(counts)} (cell, polity) rows")
  out <- tibble::as_tibble(counts[, .(lon, lat, area_code, polity_frac)])
  attr(out, "coverage_diagnostics") <- diag
  out
}

.polity_frac_coverage <- function(
  matched_codes,
  raw_codes,
  kept_codes,
  grid_stats,
  subcell_spec
) {
  dropped_sub <- sort(setdiff(matched_codes, raw_codes))
  dropped_grid <- if (isTRUE(grid_stats$restrict_to_grid)) {
    sort(setdiff(raw_codes, kept_codes))
  } else {
    integer(0)
  }
  if (length(dropped_sub) > 0L) {
    sub_deg <- signif(subcell_spec$target_res / subcell_spec$subcells, 3)
    cli::cli_warn(
      c(
        "!" = "{length(dropped_sub)} matched area code{?s} produced no subcell
          at {sub_deg}-degree spacing ({subcell_spec$subcells}x subcells) and
          contribute no cells.",
        x = "Dropped area_code{cli::qty(length(dropped_sub))}{?s}:
          {.val {dropped_sub}}.",
        i = "Use the polygon-intersection {.fn read_polycell_support} /
          {.fn build_cell_polity} (year-aware) support to retain sub-grid
          territories (see #695)."
      ),
      class = "whep_polity_fraction_subcell_dropped"
    )
  }
  if (length(dropped_grid) > 0L) {
    cli::cli_warn(
      c(
        "!" = "{length(dropped_grid)} area code{?s} had subcell coverage but
          lost all cells when restricted to {.arg country_grid}.",
        x = "Dropped area_code{cli::qty(length(dropped_grid))}{?s}:
          {.val {dropped_grid}}.",
        i = "Their cells lie outside the simulated grid mask; pass
          {.code restrict_to_grid = FALSE} for an unrestricted Natural Earth
          grid or use {.fn read_polycell_support} (see #695)."
      ),
      class = "whep_polity_fraction_grid_dropped"
    )
  }
  if (grid_stats$grid_cells_missing > 0L) {
    cli::cli_alert_info(
      "{grid_stats$grid_cells_missing} simulated grid cell{?s} had no valid
       subcell in Natural Earth and are absent from the fractional crosswalk."
    )
  }
  c(
    grid_stats,
    list(
      dropped_by_subcells = dropped_sub,
      dropped_by_grid_mask = dropped_grid
    )
  )
}


# ==== Section 2: Country areas ===========================================
#
# FAOSTAT harvested area + LUH2/MIRCA irrigation allocation.

# ---- Back-extend country crop areas before the production series starts -----
# `build_primary_production()` reconstructs FAOSTAT back to 1850 and no further,
# so a `year_range` starting earlier has no country-level crop areas for its
# first years -- and `run_crop_spatialize()` takes the output year axis from
# `country_areas`, so those years would silently vanish from the LPJmL forcing
# rather than fail. (LPJmL would then clamp them to the file's first year:
# `readdata()` sets `year<0` to 0 with no warning, so a 1750 run would have used
# 1851 land use for a century and completed cleanly.)
#
# Method: hold each country's crop MIX at the earliest year the production
# series covers, and scale it by LUH2's own growth for that crop's LUH2 type in
# that country:
#
#   area(country, crop, y) = area(country, crop, base)
#                            * luh2_crop_ha(country, type(crop), y)
#                            / luh2_crop_ha(country, type(crop), base)
#
# Scaling per LUH2 type rather than by one cropland total lets annuals,
# N-fixers and perennials diverge as LUH2 says they did. What is frozen is the
# split WITHIN a type -- wheat versus barley -- which no dataset gives us for
# 1750 anyway, and which `crop_patterns` already holds constant across all
# years. Irrigation is NOT scaled here: it is allocated downstream from LUH2's
# own per-year irrigated fractions, so the added years get real LUH2 irrigation.
.backcast_crop_areas <- function(crop_areas, luh2_totals, year_range) {
  base_year <- min(crop_areas$year)
  pre_years <- sort(year_range[year_range < base_year])
  if (length(pre_years) == 0L) {
    return(crop_areas)
  }
  cli::cli_alert_info(
    "Back-extending crop areas to {min(pre_years)}-{max(pre_years)} from LUH2
     growth, crop mix held at {base_year}"
  )
  base_mix <- crop_areas |>
    dplyr::filter(.data$year == base_year) |>
    dplyr::select(
      "area_code",
      "item_prod_code",
      "luh2_type",
      "harvested_area_ha"
    )
  base_luh2 <- luh2_totals |>
    dplyr::filter(.data$year == base_year) |>
    dplyr::select("area_code", "luh2_type", base_crop_ha = "crop_ha") |>
    dplyr::filter(.data$base_crop_ha > 0)
  pre <- luh2_totals |>
    dplyr::filter(.data$year %in% pre_years) |>
    dplyr::select("year", "area_code", "luh2_type", "crop_ha") |>
    dplyr::inner_join(base_luh2, by = c("area_code", "luh2_type")) |>
    dplyr::inner_join(
      base_mix,
      by = c("area_code", "luh2_type"),
      relationship = "many-to-many"
    ) |>
    dplyr::mutate(
      harvested_area_ha = .data$harvested_area_ha *
        .data$crop_ha /
        .data$base_crop_ha
    ) |>
    dplyr::filter(.data$harvested_area_ha > 0) |>
    dplyr::select(
      "year",
      "area_code",
      "item_prod_code",
      "harvested_area_ha",
      "luh2_type"
    )
  cli::cli_alert_success(
    "Added {nrow(pre)} back-extended crop-area rows for
     {dplyr::n_distinct(pre$year)} year{?s}"
  )
  dplyr::bind_rows(pre, crop_areas)
}

prepare_country_areas <- function(
  l_files_dir,
  year_range,
  country_grid,
  target_res,
  prod = NULL
) {
  cli::cli_h2("Section 2: Country areas")

  cft_mapping <- .read_cft_mapping()

  if (is.null(prod)) {
    prod <- withr::with_options(
      list(whep.unfold_predecessor_bucket = "all"),
      whep::build_primary_production(
        start_year = min(year_range),
        end_year = max(year_range)
      )
    )
  }
  prod <- .crop_reporting_areas(prod)

  crop_areas <- prod |>
    dplyr::filter(
      .data$unit == "ha",
      as.integer(.data$item_prod_code) %in% cft_mapping$item_prod_code,
      .data$year %in% year_range
    ) |>
    dplyr::transmute(
      year = as.integer(.data$year),
      area_code = as.integer(.data$area_code),
      item_prod_code = as.integer(.data$item_prod_code),
      harvested_area_ha = .data$value
    ) |>
    dplyr::filter(.data$harvested_area_ha > 0) |>
    .check_no_residual_buckets()

  cli::cli_alert_success(
    "{nrow(crop_areas)} crop-area rows from production pipeline"
  )

  luh2_dir <- file.path(l_files_dir, "LUH2", "LUH2 v2h")
  luh2_totals <- .luh2_country_totals(
    luh2_dir,
    year_range,
    country_grid,
    target_res
  )

  crop_areas <- .redistribute_predecessors(crop_areas, luh2_totals)

  type_map <- dplyr::select(cft_mapping, "item_prod_code", "luh2_type")
  crop_areas <- crop_areas |>
    dplyr::left_join(type_map, by = "item_prod_code")

  crop_areas <- .backcast_crop_areas(crop_areas, luh2_totals, year_range)

  luh2_irrig <- luh2_totals |>
    dplyr::select("year", "area_code", "luh2_type", "irrig_ha")

  mirca_file <- file.path(
    l_files_dir,
    "whep",
    "inputs",
    "mirca_irrigation_country.parquet"
  )
  has_mirca <- file.exists(mirca_file)

  if (has_mirca) {
    cli::cli_alert_info("Using MIRCA2000 crop-specific irrigation fractions")
    mirca <- nanoparquet::read_parquet(mirca_file) |>
      dplyr::select("area_code", "item_prod_code", "irrig_frac")
    .check_mirca_covers_mapping(mirca, cft_mapping)

    luh2_total_irrig <- luh2_totals |>
      dplyr::summarize(
        total_irrig_ha = sum(.data$irrig_ha, na.rm = TRUE),
        .by = c("year", "area_code")
      )

    crop_areas <- crop_areas |>
      dplyr::left_join(mirca, by = c("area_code", "item_prod_code")) |>
      dplyr::left_join(luh2_total_irrig, by = c("year", "area_code"))

    crop_areas <- crop_areas |>
      dplyr::mutate(
        mirca_irrig_raw = dplyr::if_else(
          !is.na(.data$irrig_frac),
          .data$irrig_frac * .data$harvested_area_ha,
          NA_real_
        ),
        mirca_total = sum(.data$mirca_irrig_raw, na.rm = TRUE),
        .by = c("year", "area_code")
      ) |>
      dplyr::mutate(
        total_irrig_ha = dplyr::if_else(
          is.na(.data$total_irrig_ha),
          0,
          .data$total_irrig_ha
        ),
        mirca_scale = dplyr::if_else(
          .data$mirca_total > 0,
          .data$total_irrig_ha / .data$mirca_total,
          1
        ),
        irrigated_area_ha = dplyr::case_when(
          !is.na(.data$mirca_irrig_raw) ~
            .data$mirca_irrig_raw * .data$mirca_scale,
          TRUE ~ NA_real_
        )
      )

    needs_fallback <- is.na(crop_areas$irrigated_area_ha)
    if (any(needs_fallback)) {
      crop_areas$irrigated_area_ha[needs_fallback] <-
        .fallback_irrigation(crop_areas, luh2_irrig)[needs_fallback]
    }
    crop_areas <- .cap_national_irrigation(crop_areas)
  } else {
    cli::cli_alert_info(
      "MIRCA not found -- using LUH2-proportional irrigation allocation"
    )
    crop_areas <- crop_areas |>
      dplyr::mutate(
        cft_total_ha = sum(.data$harvested_area_ha),
        crop_share = .data$harvested_area_ha / .data$cft_total_ha,
        .by = c("year", "area_code", "luh2_type")
      ) |>
      dplyr::left_join(luh2_irrig, by = c("year", "area_code", "luh2_type")) |>
      dplyr::mutate(
        irrig_ha = dplyr::if_else(is.na(.data$irrig_ha), 0, .data$irrig_ha),
        irrigated_area_ha = .data$crop_share * .data$irrig_ha
      )
  }

  crop_areas |>
    dplyr::mutate(
      irrigated_area_ha = dplyr::if_else(
        is.na(.data$irrigated_area_ha),
        0,
        .data$irrigated_area_ha
      ),
      irrigated_area_ha = pmin(
        .data$irrigated_area_ha,
        .data$harvested_area_ha
      )
    ) |>
    dplyr::select(
      "year",
      "area_code",
      "item_prod_code",
      "harvested_area_ha",
      "irrigated_area_ha"
    ) |>
    .attach_spatial_polity_code(
      key_cols = c("year", "polity_code", "item_prod_code"),
      label = "country_areas"
    )
}

# ---- Residual reporting buckets stay out of the country table (whep#656) ----
# 901-906 ("Africa Other" ... "Oceania Other") and 999 RoW are residual
# reporting buckets: each stands for whichever small territories were not
# reported on their own code, so it is neither a country nor a total of
# countries. Decision: `country_areas` does not carry them. The country table
# should not hold a regional bucket (the rule `energy_co2_extension.R` states for
# "the regional buckets RAFR to ROW"), and here it would lose area: a bucket has
# no `country_grid` cell, so `build_gridded_landuse()` warns and drops it while
# the national table still sums it. The June 2026 pin carried 904 and 906 that
# way, 9.76 and 3.07 Mha summed over 1851-2006 and 1851-2023, standing in for
# Guadeloupe, Martinique, New Caledonia and the others that production now
# reports under their own codes (measured on 1900-1962: no 9xx code at all).
# So a bucket here means production regressed to folding them again; that is a
# broken input with no defensible fill, and the build aborts rather than drop
# the area or keep a row no cell can receive.
.residual_bucket_codes <- function() {
  buckets <- c("RAFR", "RASI", "REUR", "RLAM", "RNAM", "ROCE", "ROW")
  whep::polity_area_crosswalk |>
    dplyr::filter(
      .data$area_iso3c %in% buckets,
      .data$area_code == .data$polity_area_code
    ) |>
    dplyr::distinct(.data$area_code) |>
    dplyr::pull() |>
    as.integer()
}

.check_no_residual_buckets <- function(crop_areas) {
  found <- crop_areas |>
    dplyr::filter(.data$area_code %in% .residual_bucket_codes()) |>
    dplyr::summarise(
      ha = sum(.data$harvested_area_ha),
      .by = "area_code"
    )
  if (nrow(found) > 0L) {
    cli::cli_abort(
      c(
        "Production carries {cli::qty(nrow(found))}{?a/} residual reporting
         bucket{?s} {.val {found$area_code}} with
         {.val {round(sum(found$ha))}} ha of crop area.",
        x = "A bucket has no {.file country_grid} cell, so its area cannot be
             gridded and {.file country_areas} must not carry it.",
        i = "Report the bucket's members under their own area codes in
             {.fn build_primary_production} before rebuilding (whep#656)."
      ),
      class = "whep_crop_residual_bucket"
    )
  }
  crop_areas
}

# LUH2-proportional irrigation for the MIRCA-absent rows of `crop_areas`
# (returned for every row; the caller keeps the absent ones). A fallback crop
# gets the irrigation DENSITY of its LUH2 type: the type's irrigation over the
# harvested area of ALL the type's crops in the country, MIRCA-covered ones
# included (whep#1368). Sharing it over the fallback rows alone handed them the
# type's whole irrigation, which `.cap_national_irrigation()` then took from
# the covered crops. The alternative, giving fallback crops only the residual
# irrigation the MIRCA crops leave, is not implemented: MIRCA already absorbs
# the national total, so that residual is ~0.
.fallback_irrigation <- function(crop_areas, luh2_irrig) {
  crop_areas |>
    dplyr::left_join(luh2_irrig, by = c("year", "area_code", "luh2_type")) |>
    dplyr::mutate(
      irrig_ha = dplyr::if_else(is.na(.data$irrig_ha), 0, .data$irrig_ha),
      type_total_ha = sum(.data$harvested_area_ha),
      type_density = dplyr::if_else(
        .data$type_total_ha > 0,
        .data$irrig_ha / .data$type_total_ha,
        0
      ),
      .by = c("year", "area_code", "luh2_type")
    ) |>
    dplyr::mutate(
      fallback_ha = .data$type_density * .data$harvested_area_ha
    ) |>
    dplyr::pull("fallback_ha")
}

# `mirca_irrigation_country.parquet` is keyed on the `cft_mapping.csv` codes
# that `prepare_mirca_irrigation()` read when it was built. A code mapped since
# then has no MIRCA row in ANY country, so every row of it takes the
# LUH2-proportional fallback below. That fallback used to share a LUH2 type's
# whole national irrigation among the fallback crops alone (whep#1368), so
# `.cap_national_irrigation()` shrank every other crop to make room. When
# whep#1292 moved coconut, linum, hemp and kapok onto their area-carrying codes
# against the old table, 2010 irrigated area fell from 254.1 to 173.1 Mha and
# Linum came out 96% irrigated. A code absent from the whole table is a stale
# table, not a country MIRCA does not cover, so it aborts here.
.check_mirca_covers_mapping <- function(mirca, cft_mapping) {
  absent <- setdiff(cft_mapping$item_prod_code, mirca$item_prod_code)
  if (length(absent) > 0L) {
    cli::cli_abort(c(
      "{.file mirca_irrigation_country.parquet} has no row for
       {cli::qty(length(absent))}{?this/these} {.file cft_mapping.csv}
       code{?s}: {.val {absent}}.",
      i = "It predates the mapping. Re-run
           {.fn prepare_mirca_irrigation} (Section 5) first."
    ))
  }
  invisible(mirca)
}

# Section 2 keys crop areas on the REPORTING codes FAOSTAT publishes, as
# Section 8 keys the herds (see `.livestock_reporting_areas()`). Production
# folds Sudan 276 and South Sudan 277 into bucket 206 in every year, and
# `.redistribute_predecessors()` would then split 206 back by LUH2 cropland
# share -- replacing FAOSTAT's own split from 2012, where it reports South
# Sudan separately: 2.50 of Sudan's 12.19 Mha in 2012 is South Sudan's, the
# LUH2 share gives it 1.18 (whep#1367). So Section 2 reads production under
# `options(whep.unfold_predecessor_bucket = "all")` and drops the retired
# bucket's rows after its last reporting year, which that mode carries flat
# beside the successors. Up to 2011 the bucket is 206 in either mode and is
# split by `.redistribute_predecessors()` as before.
.crop_reporting_areas <- function(
  prod,
  buckets = .livestock_predecessor_buckets()
) {
  .check_livestock_unfolded(
    prod,
    buckets,
    section = "Section 2",
    class = "whep_crop_folded_production"
  )
  prod[!.livestock_after_bucket_end(prod, buckets), , drop = FALSE]
}

# Cap summed irrigated area per country-year at the LUH2 national total. MIRCA
# rescaling makes covered crops absorb the whole national total, so the per-CFT
# fallback for MIRCA-absent crops would otherwise add irrigation on top of an
# already-complete allocation (double-counting). Scaling proportionally when the
# country sum exceeds `total_irrig_ha` conserves the national irrigation total.
.cap_national_irrigation <- function(crop_areas) {
  crop_areas |>
    dplyr::mutate(
      national_irrig_ha = sum(.data$irrigated_area_ha, na.rm = TRUE),
      cap_scale = dplyr::if_else(
        .data$national_irrig_ha > .data$total_irrig_ha &
          .data$national_irrig_ha > 0,
        .data$total_irrig_ha / .data$national_irrig_ha,
        1
      ),
      irrigated_area_ha = .data$irrigated_area_ha * .data$cap_scale,
      .by = c("year", "area_code")
    ) |>
    dplyr::select(-"national_irrig_ha", -"cap_scale")
}


# ==== Section 3: Crop patterns (EarthStat) ================================

prepare_crop_patterns <- function(l_files_dir, target_res) {
  cli::cli_h2("Section 3: EarthStat crop patterns")

  earthstat_dir <- file.path(
    l_files_dir,
    "HarvestedAreaYield175Crops_Geotiff",
    "GeoTiff"
  )
  xwalk <- .read_earthstat_mapping() |>
    dplyr::filter(!is.na(item_prod_code))

  cli::cli_alert_info(
    "Processing {nrow(xwalk)} crops from EarthStat in parallel"
  )

  read_one_pattern <- function(i) {
    .read_one_earthstat_crop(
      earthstat_dir,
      xwalk$earthstat_name[i],
      xwalk$item_prod_code[i],
      target_res
    )
  }
  n_workers <- min(nrow(xwalk), max(1L, parallel::detectCores() - 1L))
  parts <- if (.Platform$OS.type == "windows") {
    lapply(seq_len(nrow(xwalk)), read_one_pattern)
  } else {
    parallel::mclapply(
      seq_len(nrow(xwalk)),
      read_one_pattern,
      mc.cores = n_workers
    )
  }
  # The floor is re-applied after the sum: several EarthStat crops can map to
  # one `item_prod_code`, and a sum of sub-floor residues is still residue.
  dplyr::bind_rows(parts) |>
    dplyr::summarise(
      harvest_fraction = sum(harvest_fraction),
      .by = c(lon, lat, item_prod_code)
    ) |>
    dplyr::mutate(
      harvest_fraction = dplyr::if_else(
        harvest_fraction < whep:::.crop_pattern_signal_floor(),
        0,
        harvest_fraction
      )
    ) |>
    # Pooling runs AFTER the floor, so a group's members are each judged as
    # signal or residue on their own before they are summed; flooring the
    # pooled value instead would let two sub-floor residues add up to a
    # spurious signal, which is the case the floor exists to remove.
    whep:::.share_pattern_groups(xwalk)
}


# ==== Section 3b: Crop fertilizer patterns ================================

prepare_crop_fert_patterns <- function(l_files_dir, target_res) {
  cli::cli_h2("Section 3b: EarthStat fertilizer rates")

  fert_dir <- file.path(l_files_dir, "EarthStat - Crop Specific Fertilizers")
  if (!dir.exists(fert_dir)) {
    cli::cli_alert_warning("EarthStat fertilizer dir not found: {fert_dir}")
    return(NULL)
  }

  fert_map <- .earthstat_fertilizer_mapping()
  nutrients <- c("Nitrogen", "Phosphorus", "Potassium")
  cli::cli_alert_info(
    "Processing {nrow(fert_map)} crops x {length(nutrients)} nutrients"
  )

  tasks <- tidyr::expand_grid(
    nutrient = nutrients,
    crop_idx = seq_len(nrow(fert_map))
  )
  n_workers <- min(
    nrow(tasks),
    max(1L, parallel::detectCores() - 1L)
  )
  read_one <- function(k) {
    .read_one_earthstat_fertilizer(
      fert_dir,
      fert_map$earthstat_fert_name[tasks$crop_idx[k]],
      fert_map$item_prod_code[tasks$crop_idx[k]],
      tasks$nutrient[k],
      target_res
    )
  }
  all_results <- if (.Platform$OS.type == "windows") {
    lapply(seq_len(nrow(tasks)), read_one)
  } else {
    parallel::mclapply(
      seq_len(nrow(tasks)),
      read_one,
      mc.cores = n_workers
    )
  }
  results <- split(all_results, tasks$nutrient)
  results <- purrr::map(results, dplyr::bind_rows)
  results <- rlang::set_names(
    results[nutrients],
    c("n", "p", "k")
  )

  combined <- results$n |>
    dplyr::full_join(results$p, by = c("lon", "lat", "item_prod_code")) |>
    dplyr::full_join(results$k, by = c("lon", "lat", "item_prod_code")) |>
    dplyr::mutate(
      dplyr::across(dplyr::starts_with("kg_"), \(x) {
        dplyr::if_else(is.na(x), 0, x)
      })
    )

  n_crops <- dplyr::n_distinct(combined$item_prod_code)
  n_cells <- dplyr::n_distinct(paste(combined$lon, combined$lat))
  cli::cli_alert_success(
    "Fertilizer rates: {n_crops} crops, {n_cells} cells, {nrow(combined)} rows"
  )
  combined
}


# ==== Section 4: Gridded cropland (LUH2) =================================
#
# Includes type_cropland.parquet generation (from _gen_type_cropland.R).

prepare_gridded_cropland <- function(
  l_files_dir,
  year_range,
  target_res,
  output_dir = NULL
) {
  cli::cli_h2("Section 4: LUH2 gridded cropland + type_cropland")

  luh2_dir <- file.path(l_files_dir, "LUH2", "LUH2 v2h")
  carea_rast <- .read_luh2_carea(luh2_dir)
  crop_vars <- c("c3ann", "c4ann", "c3per", "c4per", "c3nfx")

  cli::cli_alert_info("Processing {length(year_range)} years of LUH2 data")

  n_workers <- .auto_spatialize_workers(
    length(year_range),
    worker_mb_default = 9000
  )
  cli::cli_alert_info("LUH2 gridded-cropland workers: {n_workers}")
  per_year_fn <- \(yr) {
    if (yr %% 10 == 0) {
      cli::cli_alert("Processing year {yr}")
    }
    .read_luh2_year(luh2_dir, yr, crop_vars, carea_rast, target_res)
  }
  all_years <- if (.Platform$OS.type == "windows") {
    lapply(year_range, per_year_fn)
  } else {
    parallel::mclapply(year_range, per_year_fn, mc.cores = n_workers)
  }

  total <- purrr::map(all_years, "total") |> dplyr::bind_rows()
  by_type <- purrr::map(all_years, "by_type") |> dplyr::bind_rows()

  if (!is.null(output_dir)) {
    .save_parquet(by_type, output_dir, "type_cropland")
  }

  cli::cli_alert_success(
    "gridded_cropland: {nrow(total)} rows, type_cropland: {nrow(by_type)} rows"
  )
  total
}


# ---- MIRCA post-processing: expand to FAO codes and aggregate --------------
.mirca_expand_aggregate <- function(gridded_mirca, mirca_to_fao) {
  dt <- data.table::as.data.table(gridded_mirca)
  map_dt <- data.table::as.data.table(mirca_to_fao)
  expanded <- map_dt[
    dt,
    on = "mirca_class",
    allow.cartesian = TRUE,
    nomatch = NULL
  ]

  country <- expanded[,
    .(
      total_irrig_ha = sum(irrig_ha),
      total_rainfed_ha = sum(rainfed_ha)
    ),
    by = .(area_code, item_prod_code)
  ]
  country[, total_ha := total_irrig_ha + total_rainfed_ha]
  country[,
    irrig_frac := data.table::fifelse(
      total_ha > 0,
      total_irrig_ha / total_ha,
      0
    )
  ]
  country[, c("total_irrig_ha", "total_rainfed_ha", "total_ha") := NULL]

  patterns <- expanded[,
    .(irrig_ha = sum(irrig_ha), rainfed_ha = sum(rainfed_ha)),
    by = .(lon, lat, item_prod_code)
  ]

  list(
    country = tibble::as_tibble(country),
    patterns = tibble::as_tibble(patterns)
  )
}

# ---- MIRCA binary reader ---------------------------------------------------
.mirca_read_binary <- function(fpath, ncols, nrows, nmonths) {
  ncells <- ncols * nrows
  is_gz <- grepl("\\.gz$", fpath)
  if (is_gz) {
    con <- gzfile(fpath, "rb")
    on.exit(close(con))
    raw_vals <- readBin(con, "double", n = ncells * nmonths, size = 4L)
  } else {
    raw_vals <- readBin(fpath, "double", n = ncells * nmonths, size = 4L)
  }
  if (length(raw_vals) != ncells * nmonths) {
    cli::cli_abort(
      "Expected {ncells * nmonths} values, got {length(raw_vals)} from {fpath}"
    )
  }
  annual <- raw_vals[seq_len(ncells)]
  for (m in 2:nmonths) {
    idx <- ((m - 1L) * ncells + 1L):(m * ncells)
    annual <- pmax(annual, raw_vals[idx])
  }
  r <- terra::rast(
    nrows = nrows,
    ncols = ncols,
    xmin = -180,
    xmax = 180,
    ymin = -90,
    ymax = 90
  )
  terra::values(r) <- annual
  r
}

# ---- MIRCA file finder -----------------------------------------------------
.mirca_find_file <- function(mirca_dir, crop_num, type) {
  fname <- sprintf("crop_%02d_%s_12", crop_num, type)
  gz_path <- file.path(mirca_dir, paste0(fname, ".flt.gz"))
  if (file.exists(gz_path)) {
    return(gz_path)
  }
  sub_dir <- file.path(mirca_dir, type, paste0(fname, ".flt"))
  sub_file <- file.path(sub_dir, paste0(fname, ".flt"))
  if (file.exists(sub_file)) {
    return(sub_file)
  }
  sub_dir_tilde <- file.path(mirca_dir, type, paste0(fname, ".flt~"))
  sub_file_tilde <- file.path(sub_dir_tilde, paste0(fname, ".flt"))
  if (file.exists(sub_file_tilde)) {
    return(sub_file_tilde)
  }
  standalone <- file.path(mirca_dir, type, paste0(fname, ".flt"))
  if (file.exists(standalone)) {
    return(standalone)
  }
  alt_dir <- file.path(mirca_dir, type, fname)
  alt_file <- file.path(alt_dir, paste0(fname, ".flt"))
  if (file.exists(alt_file)) {
    return(alt_file)
  }
  NULL
}

# ---- MIRCA raster aggregator -----------------------------------------------
.mirca_aggregate <- function(r, target_res) {
  agg_factor <- as.integer(target_res / (5 / 60))
  terra::aggregate(r, fact = agg_factor, fun = "sum", na.rm = TRUE)
}

# ---- Process one MIRCA crop class ------------------------------------------
.mirca_process_crop <- function(crop_num, mirca_dir, target_res, dims) {
  irrig_path <- .mirca_find_file(mirca_dir, crop_num, "irrigated")
  rain_path <- .mirca_find_file(mirca_dir, crop_num, "rainfed")
  if (is.null(irrig_path) || is.null(rain_path)) {
    cli::cli_alert_warning("Crop {crop_num}: missing files")
    return(NULL)
  }
  irrig_r <- .mirca_read_binary(
    irrig_path,
    dims$ncols,
    dims$nrows,
    dims$nmonths
  ) |>
    .mirca_aggregate(target_res)
  rain_r <- .mirca_read_binary(
    rain_path,
    dims$ncols,
    dims$nrows,
    dims$nmonths
  ) |>
    .mirca_aggregate(target_res)
  irrig_tbl <- .raster_to_tibble(irrig_r, "irrig_ha") |>
    dplyr::filter(!is.na(irrig_ha), irrig_ha > 0)
  rain_tbl <- .raster_to_tibble(rain_r, "rainfed_ha") |>
    dplyr::filter(!is.na(rainfed_ha), rainfed_ha > 0)
  dplyr::full_join(irrig_tbl, rain_tbl, by = c("lon", "lat")) |>
    dplyr::mutate(
      irrig_ha = dplyr::if_else(is.na(irrig_ha), 0, irrig_ha),
      rainfed_ha = dplyr::if_else(is.na(rainfed_ha), 0, rainfed_ha),
      mirca_class = crop_num
    ) |>
    dplyr::filter(irrig_ha > 0 | rainfed_ha > 0)
}

# ==== Section 5: MIRCA irrigation =========================================
#
# Processes MIRCA2000 binary grids to produce country-level and gridded
# irrigation fractions.  Merges logic from prepare_mirca_inputs.R and
# prepare_mirca_irrigation.R.

prepare_mirca_irrigation <- function(
  l_files_dir,
  output_dir,
  country_grid,
  target_res
) {
  cli::cli_h2("Section 5: MIRCA2000 irrigation")

  mirca_dir <- file.path(l_files_dir, "Irrigation maps_CIRCA-2000")
  if (!dir.exists(mirca_dir)) {
    cli::cli_alert_warning("MIRCA2000 directory not found: {mirca_dir}")
    return(NULL)
  }

  dims <- list(ncols = 4320L, nrows = 2160L, nmonths = 12L)

  # Read MIRCA mapping
  mirca_map <- readr::read_csv(
    .find_extdata_file("mirca_mapping.csv"),
    show_col_types = FALSE
  )
  cft_map <- readr::read_csv(
    .find_extdata_file("cft_mapping.csv"),
    show_col_types = FALSE
  )

  # Build MIRCA -> FAOSTAT expansion
  direct <- mirca_map |>
    dplyr::filter(!is.na(item_prod_code)) |>
    dplyr::select(mirca_class, item_prod_code)

  citrus_codes <- c(490L, 495L, 497L, 507L, 512L)
  citrus_class <- mirca_map$mirca_class[
    mirca_map$mirca_group == "citrus" & !is.na(mirca_map$mirca_group)
  ]
  citrus_expanded <- tibble::tibble(
    mirca_class = rep(citrus_class, length(citrus_codes)),
    item_prod_code = citrus_codes
  )

  # MIRCA "pulses", "others_perennial", "others_annual" are catch-alls
  # that must expand to every item_prod_code not already assigned to
  # a specific MIRCA class. We derive the buckets from the cft_map's
  # luh2_type so the expansion stays consistent with the WHEP
  # taxonomy (whose cft_name is now granular).
  direct_codes <- direct$item_prod_code
  pulses_ipc <- cft_map$item_prod_code[cft_map$cft_name == "pulses"]
  perennial_ipc <- cft_map$item_prod_code[
    cft_map$luh2_type == "c3per" &
      !cft_map$item_prod_code %in% c(direct_codes, citrus_codes)
  ]
  annual_ipc <- cft_map$item_prod_code[
    cft_map$luh2_type %in%
      c("c3ann", "c4ann", "c3nfx") &
      !cft_map$item_prod_code %in% c(direct_codes, pulses_ipc)
  ]
  group_lookup <- list(
    pulses = pulses_ipc,
    others_perennial = perennial_ipc,
    others_annual = annual_ipc
  )

  group_rows <- mirca_map |>
    dplyr::filter(is.na(item_prod_code), !is.na(mirca_group)) |>
    dplyr::filter(mirca_group %in% names(group_lookup)) |>
    dplyr::select(mirca_class, mirca_group)
  group_rows <- purrr::pmap_dfr(group_rows, function(mirca_class, mirca_group) {
    tibble::tibble(
      mirca_class = mirca_class,
      item_prod_code = group_lookup[[mirca_group]]
    )
  })

  mirca_to_fao <- dplyr::bind_rows(direct, citrus_expanded, group_rows)
  cli::cli_alert_info(
    "MIRCA mapping: {n_distinct(mirca_to_fao$mirca_class)} classes -> {nrow(mirca_to_fao)} codes"
  )

  # Process all 26 MIRCA crop classes in parallel
  n_workers <- .auto_spatialize_workers(26L, worker_mb_default = 2000)
  cli::cli_alert_info(
    "Processing 26 MIRCA crops ({n_workers} worker{?s})..."
  )
  all_crops <- if (.Platform$OS.type == "windows") {
    lapply(1:26, \(crop_num) {
      .mirca_process_crop(crop_num, mirca_dir, target_res, dims)
    })
  } else {
    parallel::mclapply(
      1:26,
      \(crop_num) .mirca_process_crop(crop_num, mirca_dir, target_res, dims),
      mc.cores = n_workers
    )
  }
  all_crops <- purrr::compact(all_crops)

  gridded_mirca <- dplyr::bind_rows(all_crops) |>
    dplyr::inner_join(country_grid, by = c("lon", "lat"))

  agg <- .mirca_expand_aggregate(gridded_mirca, mirca_to_fao)

  .save_parquet(agg$country, output_dir, "mirca_irrigation_country")
  .save_parquet(agg$patterns, output_dir, "mirca_irrigation_patterns")

  cli::cli_alert_success("MIRCA2000 preparation complete")
  invisible(list(
    country = agg$country,
    patterns = agg$patterns
  ))
}


# ==== Section 6: Yield inputs =============================================
#
# Country-level yields from FAOSTAT + EarthStat spatial yield index.

prepare_yield_inputs <- function(
  l_files_dir,
  output_dir,
  target_res,
  year_range = 1961L:2022L,
  prod = NULL
) {
  cli::cli_h2("Section 6: Yield inputs")

  cft_mapping <- .read_cft_mapping()

  if (is.null(prod)) {
    prod <- .load_or_cache_production(output_dir, year_range)
  }

  # Country yields from production/area

  production <- prod |>
    dplyr::filter(
      .data$unit == "tonnes",
      as.integer(.data$item_prod_code) %in% cft_mapping$item_prod_code,
      .data$year %in% year_range
    ) |>
    dplyr::transmute(
      year = as.integer(.data$year),
      area_code = as.integer(.data$area_code),
      item_prod_code = as.integer(.data$item_prod_code),
      production_t = .data$value
    ) |>
    dplyr::filter(production_t > 0)

  area_harvested <- prod |>
    dplyr::filter(
      .data$unit == "ha",
      as.integer(.data$item_prod_code) %in% cft_mapping$item_prod_code,
      .data$year %in% year_range
    ) |>
    dplyr::transmute(
      year = as.integer(.data$year),
      area_code = as.integer(.data$area_code),
      item_prod_code = as.integer(.data$item_prod_code),
      harvested_area_ha = .data$value
    ) |>
    dplyr::filter(harvested_area_ha > 0)

  country_yields <- production |>
    dplyr::inner_join(
      area_harvested,
      by = c("year", "area_code", "item_prod_code")
    ) |>
    dplyr::mutate(yield_t_ha = production_t / harvested_area_ha) |>
    dplyr::filter(is.finite(yield_t_ha), yield_t_ha > 0) |>
    dplyr::select(year, area_code, item_prod_code, yield_t_ha)

  .save_parquet(country_yields, output_dir, "country_yields")

  # Spatial yield index from EarthStat
  earthstat_dir <- file.path(
    l_files_dir,
    "HarvestedAreaYield175Crops_Geotiff",
    "GeoTiff"
  )
  xwalk <- .read_earthstat_mapping() |> dplyr::filter(!is.na(item_prod_code))

  cli::cli_alert_info(
    "Reading yield rasters for {nrow(xwalk)} EarthStat crops in parallel..."
  )
  read_one_yield <- function(i) {
    .read_one_earthstat_yield(
      earthstat_dir,
      xwalk$earthstat_name[i],
      xwalk$item_prod_code[i],
      target_res
    )
  }
  n_workers <- min(nrow(xwalk), max(1L, parallel::detectCores() - 1L))
  raw_yields <- if (.Platform$OS.type == "windows") {
    lapply(seq_len(nrow(xwalk)), read_one_yield)
  } else {
    parallel::mclapply(
      seq_len(nrow(xwalk)),
      read_one_yield,
      mc.cores = n_workers
    )
  }
  raw_yields <- dplyr::bind_rows(raw_yields)

  raw_yields <- raw_yields |>
    dplyr::summarise(
      yield_t_ha = mean(yield_t_ha, na.rm = TRUE),
      .by = c(lon, lat, item_prod_code)
    )

  country_grid <- nanoparquet::read_parquet(
    file.path(output_dir, "country_grid.parquet")
  )
  crop_patterns <- nanoparquet::read_parquet(
    file.path(output_dir, "crop_patterns.parquet")
  )

  yields_with_country <- raw_yields |>
    dplyr::inner_join(country_grid, by = c("lon", "lat"))

  # A cell the crop-pattern table has no row for is a cell EarthStat's
  # harvested-area raster says the crop is ABSENT from, and its say in the
  # country mean yield is none -- not the weight of 1.0 a `coalesce()` here
  # used to give it, which is larger than 99.99942% of the real weights
  # (whep#1091). The zero-weight-total fallback of whep#1070 is kept.
  #
  # The weighting lives in the package, next to `.crop_pattern_signal_floor()`
  # and for the same reason: `inst/scripts` is `.Rbuildignore`d, so nothing
  # here is under test, and this is the arithmetic that decides a published
  # number. `tests/testthat/test_spatialize.R` pins it.
  country_mean_yields <- yields_with_country |>
    dplyr::left_join(crop_patterns, by = c("lon", "lat", "item_prod_code")) |>
    whep:::.country_mean_yield()

  spatial_yield_index <- yields_with_country |>
    dplyr::inner_join(
      country_mean_yields,
      by = c("area_code", "item_prod_code")
    ) |>
    dplyr::mutate(
      spatial_yield_index = yield_t_ha / country_mean
    ) |>
    dplyr::select(lon, lat, item_prod_code, spatial_yield_index) |>
    dplyr::mutate(
      spatial_yield_index = pmin(pmax(spatial_yield_index, 0.1), 5.0)
    )

  .save_parquet(spatial_yield_index, output_dir, "spatial_yield_index")

  cli::cli_alert_success("Yield inputs complete")
  invisible(list(
    country_yields = country_yields,
    spatial_yield_index = spatial_yield_index
  ))
}


# ==== Section 7 helpers ===================================================
#
# Country-year totals for Synthetic / Manure / Grassland_excretion N
# consumed by prepare_nitrogen_inputs(). Defined at file scope so they
# stay testable in isolation. Manure-applied and grassland-excretion are
# derived from WHEP's own livestock pipeline (heads x IPCC NEx) split
# by constant per-country shares calibrated against FAOSTAT 1961-1965;
# FAOSTAT manure-applied is no longer consumed directly. Synthetic N is
# FAOSTAT for 1961+ and Smil (2001) for 1913-1960.

.faostat_synth_country_total <- function(regions) {
  whep::whep_read_file("faostat-fertilizer-nutrients") |>
    dplyr::filter(
      Element == "Agricultural Use",
      Item == "Nutrient nitrogen N (total)"
    ) |>
    dplyr::transmute(
      area_code = as.integer(`Area Code`),
      year = as.integer(Year),
      mg_n = Value
    ) |>
    dplyr::inner_join(
      dplyr::select(regions, area_code, area_name),
      by = "area_code"
    ) |>
    dplyr::filter(!is.na(mg_n), mg_n >= 0)
}

.faostat_manure_country_long <- function(regions) {
  elements <- c(
    applied = "Manure applied to soils (N content)",
    pasture = "Manure left on pasture (N content)",
    mms = "Manure management (manure treated, N content)",
    excreted = "Amount excreted in manure (N content)"
  )
  whep::whep_read_file("faostat-emissions-livestock") |>
    dplyr::filter(Item == "All Animals", Element %in% elements) |>
    dplyr::transmute(
      area_code = as.integer(`Area Code`),
      year = as.integer(Year),
      element = names(elements)[match(Element, elements)],
      mg_n = Value / 1000
    ) |>
    dplyr::inner_join(
      dplyr::select(regions, area_code, area_name),
      by = "area_code"
    ) |>
    dplyr::filter(!is.na(mg_n), mg_n >= 0)
}

.faostat_manure_shares_const <- function(
  manure_long,
  share_window = 1961L:1965L
) {
  manure_long |>
    dplyr::filter(year %in% share_window) |>
    tidyr::pivot_wider(names_from = element, values_from = mg_n) |>
    dplyr::filter(!is.na(excreted), excreted > 0) |>
    dplyr::mutate(
      applied_share = dplyr::coalesce(applied, 0) / excreted,
      pasture_share = dplyr::coalesce(pasture, 0) / excreted
    ) |>
    dplyr::summarise(
      applied_share = mean(applied_share, na.rm = TRUE),
      pasture_share = mean(pasture_share, na.rm = TRUE),
      .by = c(area_code, area_name)
    )
}

.livestock_manure_n_country <- function(prod, regions) {
  livestock_mapping <- readr::read_csv(
    .find_extdata_file("livestock_mapping.csv"),
    show_col_types = FALSE
  )
  stocks <- prod |>
    dplyr::filter(
      unit == "heads",
      as.integer(item_prod_code) %in% livestock_mapping$item_code
    ) |>
    dplyr::transmute(
      area_code = as.integer(area_code),
      item_code = as.integer(item_prod_code),
      year = as.integer(year),
      heads = value
    ) |>
    dplyr::filter(!is.na(area_code), heads > 0) |>
    dplyr::inner_join(
      dplyr::select(livestock_mapping, item_code, species_group),
      by = "item_code"
    ) |>
    dplyr::summarise(
      heads = sum(heads, na.rm = TRUE),
      .by = c(year, area_code, species_group)
    )
  nex <- .compute_default_n_excretion(
    dplyr::distinct(stocks, year, area_code, species_group)
  )
  stocks |>
    dplyr::inner_join(
      dplyr::select(nex, year, area_code, species_group, nex_kg_n_head),
      by = c("year", "area_code", "species_group")
    ) |>
    dplyr::mutate(manure_n_mg = heads * nex_kg_n_head / 1000) |>
    dplyr::summarise(
      mg_n_excreted = sum(manure_n_mg, na.rm = TRUE),
      .by = c(year, area_code)
    ) |>
    dplyr::inner_join(
      dplyr::select(regions, area_code, area_name),
      by = "area_code"
    )
}

.livestock_manure_split <- function(excreted_country, shares_const) {
  excreted_country |>
    dplyr::inner_join(
      dplyr::select(shares_const, area_code, applied_share, pasture_share),
      by = "area_code"
    ) |>
    dplyr::transmute(
      year,
      area_code,
      area_name,
      Manure = mg_n_excreted * applied_share,
      Grassland_excretion = mg_n_excreted * pasture_share
    ) |>
    tidyr::pivot_longer(
      c("Manure", "Grassland_excretion"),
      names_to = "fert_type",
      values_to = "mg_n"
    ) |>
    dplyr::filter(!is.na(mg_n), mg_n >= 0)
}

.smil_global_yearly <- function(first_year = 1913L, last_year = 1960L) {
  anchors <- whep::smil_2001_synthetic_n_global |>
    dplyr::transmute(
      year = as.integer(year),
      global_mg_n = global_kt_n * 1000
    )
  tibble::tibble(year = seq.int(first_year, last_year)) |>
    dplyr::left_join(anchors, by = "year") |>
    whep::fill_linear(global_mg_n, time_col = year)
}

.smil_country_share <- function(
  synth_country_faostat,
  share_window = 1961L:1965L
) {
  # Interpolate from the first Smil anchor, not from the window's first year:
  # 1961-1965 holds only the 1965 anchor, so a frame of those years alone
  # back-fills 19.0 Mt across them, against an interpolated mean of 15.6 Mt
  # with the 1960 anchor, and the back-cast stepped up 1.40x at 1960/61
  # (whep#1303). Same divisor as `.ryr_smil_backcast()` in
  # R/regime_yield_ratio.R.
  smil_window_avg <- .smil_global_yearly(
    first_year = min(whep::smil_2001_synthetic_n_global$year),
    last_year = max(share_window)
  ) |>
    dplyr::filter(year %in% share_window) |>
    dplyr::pull(global_mg_n) |>
    mean()
  synth_country_faostat |>
    dplyr::filter(year %in% share_window, mg_n > 0) |>
    dplyr::summarise(
      country_avg_mg_n = mean(mg_n, na.rm = TRUE),
      .by = c(area_code, area_name)
    ) |>
    dplyr::mutate(country_share = country_avg_mg_n / smil_window_avg) |>
    dplyr::select(area_code, area_name, country_share)
}

.smil_synth_pre_1961 <- function(
  synth_country_faostat,
  share_window = 1961L:1965L,
  first_year = 1913L
) {
  smil_yearly <- .smil_global_yearly(first_year, 1960L)
  country_share <- .smil_country_share(synth_country_faostat, share_window)
  tidyr::expand_grid(smil_yearly, country_share) |>
    dplyr::mutate(mg_n = global_mg_n * country_share) |>
    dplyr::transmute(year, area_code, area_name, mg_n) |>
    dplyr::filter(!is.na(mg_n), mg_n > 0)
}


# ---- HaNi atmospheric N deposition --------------------------------------
#
# HaNi (Tian et al. 2022, doi:10.5194/essd-14-4551-2022; PANGAEA dataset
# 942069) stores each 5-arcmin cell as an extensive MASS, not a density: the
# NetCDF declares `units = "g N"` with `long_name = "NHX-N deposition to land
# within the grid cell"` (read off ndep_nhx.nc / ndep_noy.nc directly). Two
# consequences, and the terra path this replaces got both wrong (whep#259):
#
#   1. aggregating to 0.5 degrees must SUM the 6x6 native block, because mass
#      is additive. `terra::aggregate(fun = "mean")` left grams per native
#      cell instead.
#   2. turning that into kg N/ha needs the block's TRUE area, which shrinks
#      with cos(lat). The old divisor 1e7 hard-coded 1000 g/kg times a fixed
#      1e4 ha per native cell, i.e. it assumed every 5-arcmin cell was
#      exactly 100 km2. On this sphere a 5-arcmin cell is 8586 ha at the
#      equator and 4288 ha at 60 degrees, so the rate came out low
#      everywhere: 14% at the equator, 29% at 40 degrees, 50% at 60 degrees,
#      and 2014 NHx reconstructed 24.60 Tg against HaNi's own 34.77 Tg.
#
# It also dated the series one year late: terra names the NetCDF layers
# `ndep_nhx_1 ...`, which the old code read as `1850 + n` and so as
# 1851-2021, but the file's `time` axis is `0:170` on
# `units = "years since 1850-01-01"`, i.e. 1850-2020.
#
# `whep::read_n_deposition()` already does the block sum and the year mapping,
# and is covered by tests/testthat/test_n_deposition.R, so nothing is
# reimplemented here; this only divides, on the same whole-cell convention
# `build_n_deposition()` uses (`value_g / 1000 / cell_area_ha`). The rate
# times the whole 0.5-degree cell area therefore returns the source mass
# exactly, which is the invariant test_prepare_nitrogen.R asserts.
#
# The input is now the extracted NetCDF rather than the PANGAEA zip;
# download_nitrogen.R already unpacks both archives, so a directory it filled
# needs nothing further.

# Whole-cell deposition rate (kg N/ha/yr) from the two HaNi species masses.
.hani_deposition_rate <- function(nhx, noy) {
  dplyr::full_join(
    nhx,
    noy,
    by = c("lon", "lat", "year"),
    suffix = c("_nhx", "_noy")
  ) |>
    dplyr::mutate(
      cell_area_ha = cell_area_ha_by_lat(lat),
      nhx = dplyr::coalesce(value_g_nhx, 0) / 1000 / cell_area_ha,
      noy = dplyr::coalesce(value_g_noy, 0) / 1000 / cell_area_ha,
      deposit_kg_n_ha = nhx + noy,
      method_deposition = "hani",
      lon = round(lon, 2),
      lat = round(lat, 2)
    ) |>
    # HaNi is land-masked, and `read_n_deposition()` block-sums every cell of
    # the globe, so the ocean arrives as an exact zero. Dropping it keeps the
    # parquet at land cells, as the previous NA filter did.
    dplyr::filter(deposit_kg_n_ha > 0) |>
    dplyr::select(
      lon,
      lat,
      year,
      deposit_kg_n_ha,
      nhx,
      noy,
      method_deposition
    )
}

# Read both HaNi species from `<l_files_dir>/HaNi` onto WHEP's 0.5-degree
# grid. Returns NULL when the extracted NetCDFs are absent, so the caller can
# report the pipeline step as unavailable rather than abort.
.extract_hani_deposition <- function(l_files_dir) {
  hani_dir <- file.path(l_files_dir, "HaNi")
  nc_files <- file.path(hani_dir, c("ndep_nhx.nc", "ndep_noy.nc"))
  if (!all(file.exists(nc_files))) {
    return(NULL)
  }
  cli::cli_alert(
    "Reading HaNi N deposition and block-summing to 0.5 degrees..."
  )
  dep <- .hani_deposition_rate(
    whep::read_n_deposition("nhx", hani_dir = hani_dir),
    whep::read_n_deposition("noy", hani_dir = hani_dir)
  )
  n_cells <- dplyr::n_distinct(paste(dep$lon, dep$lat))
  cli::cli_alert_success(
    "HaNi deposition: {n_cells} cells, {min(dep$year)}-{max(dep$year)}"
  )
  dep
}


# ==== Section 7: Nitrogen inputs ==========================================
#
# N/P/K inputs from FAOSTAT + spatial distribution.
# Reference datasets are bundled as package data or fetched via pins.
# Pre-FAOSTAT (pre-1961) synthetic N: Smil (2001) global anchors scaled by
# 1961-1965 country shares. Manure (applied + pasture): livestock heads x
# IPCC NEx, split by constant per-country shares calibrated to FAOSTAT
# 1961-1965.

prepare_nitrogen_inputs <- function(
  l_files_dir,
  output_dir,
  year_range,
  prod = NULL,
  grass_share_route = c("alias_map", "area_name")
) {
  cli::cli_h2("Section 7: Nitrogen / fertilizer inputs")
  grass_share_route <- rlang::arg_match(grass_share_route)
  cli::cli_alert_info(
    "Lassaletta grassland share keyed by {.val {grass_share_route}}."
  )

  regions <- .spatialize_regions_table()
  items_prod <- readr::read_csv(
    system.file("extdata", "items_prod.csv", package = "whep"),
    show_col_types = FALSE
  )

  # ---- 7a. N totals: synth (FAOSTAT 1961+ + Smil 1913-1960) and
  #          manure (livestock heads x NEx, split by constant shares) ----
  .read_n_totals_local <- function(regions, prod) {
    synth_faostat <- .faostat_synth_country_total(regions)
    synth_smil <- .smil_synth_pre_1961(synth_faostat)
    synth <- dplyr::bind_rows(synth_faostat, synth_smil) |>
      dplyr::mutate(fert_type = "Synthetic") |>
      dplyr::select(year, area_code, area_name, fert_type, mg_n)

    manure_long <- .faostat_manure_country_long(regions)
    shares_const <- .faostat_manure_shares_const(manure_long)
    excreted_country <- .livestock_manure_n_country(prod, regions)
    manure_lu <- .livestock_manure_split(excreted_country, shares_const) |>
      dplyr::select(year, area_code, area_name, fert_type, mg_n)

    dplyr::bind_rows(synth, manure_lu) |>
      dplyr::filter(!is.na(mg_n), mg_n >= 0)
  }

  # ---- 7b. P/K totals (via pin) ----
  .read_faostat_pk_totals_local <- function(regions) {
    whep::whep_read_file("faostat-fertilizer-nutrients") |>
      dplyr::filter(
        Element == "Agricultural Use",
        Item %in%
          c("Nutrient phosphate P2O5 (total)", "Nutrient potash K2O (total)")
      ) |>
      dplyr::transmute(
        area_code = `Area Code`,
        year = as.integer(Year),
        nutrient = dplyr::if_else(grepl("phosphate", Item), "P", "K"),
        mg_nutrient = Value
      ) |>
      dplyr::inner_join(
        regions |> dplyr::select(area_code, area_name),
        by = "area_code"
      ) |>
      dplyr::filter(!is.na(mg_nutrient), mg_nutrient >= 0)
  }

  # ---- 7c. Cropland/Grassland split (EuroAgriDB via pins) ----
  .read_crop_grass_split_local <- function(regions, route) {
    synth_eu <- whep::whep_read_file("eu-agridb-synthetic-fertilizer") |>
      filter(Symbol %in% c("Q_C", "Q_PG")) |>
      mutate(
        land_use = if_else(Symbol == "Q_C", "Cropland", "Grassland"),
        fert_type = "Synthetic"
      )
    manure_eu <- whep::whep_read_file("eu-agridb-manure-flows") |>
      filter(Symbol %in% c("A_C", "A_PG")) |>
      mutate(
        land_use = if_else(Symbol == "A_C", "Cropland", "Grassland"),
        fert_type = "Manure"
      )
    euadb <- bind_rows(synth_eu, manure_eu) |>
      rename(iso2c = Region) |>
      mutate(mg_n_lu = Value * 1000) |>
      left_join(
        regions |>
          select(iso2c, area_code, area_name),
        by = "iso2c"
      ) |>
      filter(!is.na(area_code)) |>
      select(
        year = Year,
        area_code,
        area_name,
        land_use,
        fert_type,
        mg_n_lu
      ) |>
      mutate(
        lu_share_eu = mg_n_lu / sum(mg_n_lu),
        .by = c(year, area_code, fert_type)
      )

    lass <- whep::lassaletta_grassland_share |>
      rename(lassaletta_name = Country) |>
      mutate(
        area_code = .grass_share_area_code(
          lassaletta_name,
          year = as.integer(year),
          area_lookup = regions,
          route = route
        )
      ) |>
      filter(!is.na(area_code)) |>
      .dedup_grass_share()

    list(euadb = euadb, lassaletta = lass)
  }

  # ---- 7d. Crop-specific base-year rates (from package data) ----
  .read_crop_base_rates_local <- function(regions) {
    crop_manure <- whep::crops_manure_n |>
      rename(crop_name = Crop_name, iso3c = ISO, manure_mg_n = Manure_N_Mg) |>
      mutate(
        area_code = .spatialize_label_area_code(
          iso3c,
          source = "crops-manure-n",
          year = .crops_manure_label_year(),
          area_lookup = regions
        )
      ) |>
      filter(!is.na(area_code), area_code != .rest_of_world_area_code()) |>
      summarize(manure_mg_n = sum(manure_mg_n), .by = c(area_code, crop_name))

    crop_synthetic <- whep::mueller_synthetic_n |>
      rename(crop_name = crop_process) |>
      mutate(
        area_code = .spatialize_label_area_code(
          iso3c,
          source = "mueller-synthetic-n",
          year = .mueller_base_year(),
          area_lookup = regions
        )
      ) |>
      filter(!is.na(area_code), !is.na(rate_value)) |>
      summarize(
        kg_n_ha_synth = mean(rate_value, na.rm = TRUE),
        .by = c(area_code, crop_name)
      )
    list(crop_manure = crop_manure, crop_synthetic = crop_synthetic)
  }

  # ---- 7e. West gridded manure ----
  .read_west_manure_local <- function(
    l_files_dir,
    country_grid,
    items_prod,
    target_res,
    output_dir
  ) {
    west_dir <- file.path(l_files_dir, "Manure_Westetal2014", "N")
    if (!dir.exists(west_dir)) {
      return(NULL)
    }

    # Same 17 crops and the same codes as `.earthstat_fertilizer_mapping()`, so
    # it is read from there rather than restated. It carried an independent copy
    # of the tribble with the identical seven wrong codes (#889), which is how a
    # fix to one of them would have left the other misattributing manure N:
    # oil palm to cashews, potato to seed cotton, rapeseed to pistachios, sugar
    # cane to jute, sunflower to walnuts, and cassava and cotton to codes that
    # do not exist. One definition, one place to be wrong.
    crop_map <- .earthstat_fertilizer_mapping()
    names(crop_map)[names(crop_map) == "earthstat_fert_name"] <- "west_crop"

    .read_one_west <- function(i) {
      crop <- crop_map$west_crop[i]
      code <- crop_map$item_prod_code[i]
      nc_path <- file.path(
        west_dir,
        paste0("NappliedperHA", crop, "Westetal.nc")
      )
      if (!file.exists(nc_path)) {
        return(tibble::tibble())
      }
      tryCatch(
        {
          r <- terra::rast(nc_path)
          src_res <- terra::res(r)[1]
          agg_factor <- max(1L, as.integer(round(target_res / src_res)))
          if (agg_factor > 1) {
            r_agg <- terra::aggregate(
              r,
              fact = agg_factor,
              fun = "mean",
              na.rm = TRUE
            )
          } else {
            r_agg <- r
          }
          coords <- terra::xyFromCell(r_agg, seq_len(terra::ncell(r_agg)))
          tibble::tibble(
            lon = round(coords[, 1], 2),
            lat = round(coords[, 2], 2),
            kg_n_ha_manure = terra::values(r_agg)[, 1]
          ) |>
            dplyr::filter(!is.na(kg_n_ha_manure), kg_n_ha_manure > 0) |>
            dplyr::mutate(item_prod_code = code)
        },
        error = \(e) tibble::tibble()
      )
    }
    n_workers <- min(
      nrow(crop_map),
      max(1L, parallel::detectCores() - 1L)
    )
    raw_results <- if (.Platform$OS.type == "windows") {
      lapply(seq_len(nrow(crop_map)), .read_one_west)
    } else {
      parallel::mclapply(
        seq_len(nrow(crop_map)),
        .read_one_west,
        mc.cores = n_workers
      )
    }
    results <- dplyr::bind_rows(raw_results)

    if (nrow(results) == 0) {
      return(NULL)
    }

    results_geo <- results |>
      dplyr::inner_join(country_grid, by = c("lon", "lat"))

    nanoparquet::write_parquet(
      dplyr::select(
        results_geo,
        lon,
        lat,
        area_code,
        item_prod_code,
        kg_n_ha_manure
      ),
      file.path(output_dir, "gridded_west_manure.parquet")
    )

    results_geo |>
      dplyr::summarize(
        kg_n_ha_manure_west = mean(kg_n_ha_manure, na.rm = TRUE),
        .by = c("area_code", "item_prod_code")
      ) |>
      dplyr::left_join(
        dplyr::select(items_prod, item_prod_code, item_prod_name),
        by = "item_prod_code"
      ) |>
      dplyr::rename(crop_name = item_prod_name) |>
      dplyr::filter(!is.na(crop_name))
  }

  # ---- 7f. EarthStat country N rates ----
  .read_earthstat_rates_local <- function(
    l_files_dir,
    country_grid,
    items_prod,
    target_res,
    output_dir
  ) {
    fert_dir <- file.path(l_files_dir, "EarthStat - Crop Specific Fertilizers")
    if (!dir.exists(fert_dir)) {
      return(NULL)
    }

    crop_map <- .earthstat_fertilizer_mapping()

    .read_one_es <- function(i) {
      crop <- crop_map$earthstat_fert_name[i]
      code <- crop_map$item_prod_code[i]
      tif_path <- file.path(
        fert_dir,
        paste0("Fertilizer_", crop),
        paste0(crop, "_NitrogenApplication_Rate.tif")
      )
      if (!file.exists(tif_path)) {
        return(tibble::tibble())
      }
      tryCatch(
        {
          r <- terra::rast(tif_path)
          src_res <- terra::res(r)[1]
          agg_factor <- max(1L, as.integer(round(target_res / src_res)))
          if (agg_factor > 1) {
            r_agg <- terra::aggregate(
              r,
              fact = agg_factor,
              fun = "mean",
              na.rm = TRUE
            )
          } else {
            r_agg <- r
          }
          coords <- terra::xyFromCell(r_agg, seq_len(terra::ncell(r_agg)))
          tibble::tibble(
            lon = round(coords[, 1], 2),
            lat = round(coords[, 2], 2),
            kg_n_ha_synth_es = terra::values(r_agg)[, 1]
          ) |>
            dplyr::filter(!is.na(kg_n_ha_synth_es), kg_n_ha_synth_es > 0) |>
            dplyr::mutate(item_prod_code = code)
        },
        error = \(e) tibble::tibble()
      )
    }
    n_workers <- min(
      nrow(crop_map),
      max(1L, parallel::detectCores() - 1L)
    )
    raw_results <- if (.Platform$OS.type == "windows") {
      lapply(seq_len(nrow(crop_map)), .read_one_es)
    } else {
      parallel::mclapply(
        seq_len(nrow(crop_map)),
        .read_one_es,
        mc.cores = n_workers
      )
    }
    results <- dplyr::bind_rows(raw_results)

    if (nrow(results) == 0) {
      return(NULL)
    }

    results_geo <- results |>
      dplyr::inner_join(country_grid, by = c("lon", "lat"))

    nanoparquet::write_parquet(
      dplyr::select(
        results_geo,
        lon,
        lat,
        area_code,
        item_prod_code,
        kg_n_ha_synth_es
      ),
      file.path(output_dir, "gridded_earthstat_synth.parquet")
    )

    results_geo |>
      dplyr::summarize(
        kg_n_ha_synth_es = mean(kg_n_ha_synth_es, na.rm = TRUE),
        .by = c("area_code", "item_prod_code")
      ) |>
      dplyr::left_join(
        dplyr::select(items_prod, item_prod_code, item_prod_name),
        by = "item_prod_code"
      ) |>
      dplyr::rename(crop_name = item_prod_name) |>
      dplyr::filter(!is.na(crop_name))
  }

  # ---- 7g. Spatial N rate index ----
  .compute_spatial_n_index_local <- function(output_dir) {
    west_path <- file.path(output_dir, "gridded_west_manure.parquet")
    es_path <- file.path(output_dir, "gridded_earthstat_synth.parquet")
    parts <- list()

    if (file.exists(west_path)) {
      west <- nanoparquet::read_parquet(west_path)
      west_means <- west |>
        dplyr::summarize(
          country_mean = mean(kg_n_ha_manure, na.rm = TRUE),
          .by = c("area_code", "item_prod_code")
        ) |>
        dplyr::filter(country_mean > 0)
      west_idx <- west |>
        dplyr::inner_join(west_means, by = c("area_code", "item_prod_code")) |>
        dplyr::mutate(
          spatial_n_index = kg_n_ha_manure / country_mean,
          fert_type = "Manure"
        ) |>
        dplyr::select(lon, lat, item_prod_code, fert_type, spatial_n_index)
      parts <- c(parts, list(west_idx))
    }

    if (file.exists(es_path)) {
      es <- nanoparquet::read_parquet(es_path)
      es_means <- es |>
        dplyr::summarize(
          country_mean = mean(kg_n_ha_synth_es, na.rm = TRUE),
          .by = c("area_code", "item_prod_code")
        ) |>
        dplyr::filter(country_mean > 0)
      es_idx <- es |>
        dplyr::inner_join(es_means, by = c("area_code", "item_prod_code")) |>
        dplyr::mutate(
          spatial_n_index = kg_n_ha_synth_es / country_mean,
          fert_type = "Synthetic"
        ) |>
        dplyr::select(lon, lat, item_prod_code, fert_type, spatial_n_index)
      parts <- c(parts, list(es_idx))
    }

    if (length(parts) == 0) {
      return(NULL)
    }
    spatial_idx <- dplyr::bind_rows(parts) |>
      dplyr::mutate(spatial_n_index = pmax(0.1, pmin(10, spatial_n_index)))
    .save_parquet(spatial_idx, output_dir, "spatial_n_index")
    spatial_idx
  }

  # ---- 7h. Coello et al. 2025 ----
  .prepare_coello_inputs_local <- function(l_files_dir, regions, output_dir) {
    coello_file <- file.path(output_dir, "coello_crop_rates.parquet")
    if (file.exists(coello_file)) {
      return(nanoparquet::read_parquet(coello_file))
    }
    coello_dir <- file.path(l_files_dir, "Coello2025")
    csv_file <- file.path(coello_dir, "Prediction_corrected.csv")
    if (!file.exists(csv_file)) {
      return(NULL)
    }

    raw <- data.table::fread(csv_file) |> tibble::as_tibble()
    coello <- raw |>
      transmute(
        area_code = as.integer(FAOStat_area_code),
        coello_crop_code = as.character(Crop_Code),
        year = as.integer(Year),
        kg_n_ha_coello = as.numeric(predicted_N_avg_app_cor),
        kg_p2o5_ha_coello = as.numeric(predicted_P2O5_avg_app_cor),
        kg_k2o_ha_coello = as.numeric(predicted_K2O_avg_app_cor)
      ) |>
      filter(!is.na(area_code), !is.na(year))

    mapping_file <- .find_extdata_file("coello_mapping.csv")
    if (!file.exists(mapping_file)) {
      return(coello)
    }

    coello_map <- readr::read_csv(mapping_file, show_col_types = FALSE) |>
      select(item_prod_code, coello_crop_code, coello_crop_name)

    items_ref <- readr::read_csv(
      system.file("extdata", "items_prod.csv", package = "whep"),
      show_col_types = FALSE
    ) |>
      select(item_prod_code, item_prod_name)

    coello_items <- coello |>
      inner_join(
        coello_map,
        by = "coello_crop_code",
        relationship = "many-to-many"
      ) |>
      left_join(select(regions, area_code, area_name), by = "area_code") |>
      filter(!is.na(area_name)) |>
      mutate(
        kg_n_ha_coello = pmax(kg_n_ha_coello, 0),
        kg_p2o5_ha_coello = pmax(kg_p2o5_ha_coello, 0),
        kg_k2o_ha_coello = pmax(kg_k2o_ha_coello, 0)
      ) |>
      left_join(items_ref, by = "item_prod_code") |>
      select(
        year,
        area_code,
        area_name,
        item_prod_code,
        crop_name = item_prod_name,
        coello_crop_code,
        coello_crop_name,
        kg_n_ha_coello,
        kg_p2o5_ha_coello,
        kg_k2o_ha_coello
      )

    .save_parquet(coello_items, output_dir, "coello_crop_rates")
    coello_items
  }

  # ---- 7i. N deposition ----
  # The cache gate keys on `method_deposition`, not on the NHx/NOy split
  # alone: every parquet written before whep#259 carries the split but holds
  # rates scaled by the fixed 1e4 ha per native cell, and column presence
  # cannot tell the two vintages apart. Requiring the column re-extracts a
  # stale cache instead of silently reusing it.
  .prepare_n_deposition_local <- function(l_files_dir, output_dir) {
    dep_file <- file.path(output_dir, "n_deposition.parquet")
    if (file.exists(dep_file)) {
      dep <- nanoparquet::read_parquet(dep_file)
      if (all(c("nhx", "noy", "method_deposition") %in% names(dep))) {
        cli::cli_alert_info(
          "Reading pre-computed deposition with NHx/NOy split"
        )
        return(dep)
      }
      cli::cli_alert_info(
        "Cached deposition is pre-whep#259 or lacks the split; re-extracting"
      )
    }
    dep <- .extract_hani_deposition(l_files_dir)
    if (!is.null(dep)) {
      .save_parquet(dep, output_dir, "n_deposition")
      return(dep)
    }
    cli::cli_alert_warning(
      "N deposition data not available (run download_nitrogen.R)"
    )
    NULL
  }

  # ---- Execute nitrogen pipeline ----
  cli::cli_alert_info("Running nitrogen input pipeline")

  if (is.null(prod)) {
    prod <- .load_or_cache_production(output_dir, year_range)
  }

  # Load crop areas
  crop_areas_file <- file.path(output_dir, "country_areas.parquet")
  crop_areas <- NULL
  if (file.exists(crop_areas_file)) {
    crop_areas_raw <- nanoparquet::read_parquet(crop_areas_file)
    crop_areas <- crop_areas_raw |>
      left_join(select(regions, area_code, area_name), by = "area_code") |>
      left_join(
        items_prod |> select(item_prod_code, item_prod_name),
        by = "item_prod_code"
      ) |>
      transmute(
        year,
        area_code,
        area_name,
        crop_name = item_prod_name,
        area_ha = harvested_area_ha
      ) |>
      filter(!is.na(area_ha), area_ha > 0)
  }

  n_totals <- .read_n_totals_local(regions, prod)
  pk_totals <- .read_faostat_pk_totals_local(regions)
  lu_split <- .read_crop_grass_split_local(regions, grass_share_route)
  base_rates <- .read_crop_base_rates_local(regions)

  # Spatial rate enhancements
  country_grid_file <- file.path(output_dir, "country_grid.parquet")
  if (file.exists(country_grid_file)) {
    country_grid <- nanoparquet::read_parquet(country_grid_file)
    base_rates$west_manure_rates <- .read_west_manure_local(
      l_files_dir,
      country_grid,
      items_prod,
      0.5,
      output_dir
    )
    base_rates$earthstat_synth_rates <- .read_earthstat_rates_local(
      l_files_dir,
      country_grid,
      items_prod,
      0.5,
      output_dir
    )
    .compute_spatial_n_index_local(output_dir)
  }

  coello_rates <- .prepare_coello_inputs_local(l_files_dir, regions, output_dir)
  if (!is.null(coello_rates)) {
    base_rates$coello_rates <- coello_rates
  }

  n_deposition <- .prepare_n_deposition_local(l_files_dir, output_dir)

  # Distribute N among crops (full algorithm from prepare_nitrogen_inputs.R)
  n_crops <- NULL
  nsbnf <- NULL
  pk_crop <- NULL

  if (!is.null(crop_areas) && nrow(crop_areas) > 0) {
    # Distribute N to crops using the three-layer approach
    n_crops <- .distribute_n_to_crops(
      n_totals,
      lu_split,
      base_rates,
      crop_areas,
      regions
    )
    # NSBNF
    nsbnf_rate <- 13
    nsbnf <- crop_areas |>
      filter(!is.na(area_ha), area_ha > 0) |>
      mutate(
        fert_type = "NSBNF",
        kg_n_ha = nsbnf_rate,
        mg_n = kg_n_ha * area_ha / 1000,
        land_use = "Cropland"
      ) |>
      select(
        year,
        area_code,
        area_name,
        crop_name,
        land_use,
        fert_type,
        area_ha,
        mg_n,
        kg_n_ha
      )
    # P/K via Coello
    if (!is.null(coello_rates) && !is.null(pk_totals)) {
      pk_crop_raw <- crop_areas |>
        filter(!is.na(area_ha), area_ha > 0) |>
        left_join(
          coello_rates |>
            select(
              year,
              area_code,
              crop_name,
              kg_p2o5_ha_coello,
              kg_k2o_ha_coello
            ),
          by = c("year", "area_code", "crop_name")
        ) |>
        filter(!is.na(kg_p2o5_ha_coello) | !is.na(kg_k2o_ha_coello))
      if (nrow(pk_crop_raw) > 0) {
        pk_ref <- pk_totals |> filter(!is.na(mg_nutrient), mg_nutrient > 0)
        pk_p <- pk_crop_raw |>
          filter(!is.na(kg_p2o5_ha_coello)) |>
          mutate(
            mg_raw = kg_p2o5_ha_coello * area_ha / 1000,
            mg_raw_total = sum(mg_raw, na.rm = TRUE),
            .by = c("year", "area_code")
          ) |>
          left_join(
            pk_ref |>
              filter(nutrient == "P") |>
              select(year, area_code, mg_total = mg_nutrient),
            by = c("year", "area_code")
          ) |>
          filter(!is.na(mg_total), mg_raw_total > 0) |>
          mutate(
            scaling = mg_total / mg_raw_total,
            kg_ha = kg_p2o5_ha_coello * scaling,
            mg = kg_ha * area_ha / 1000,
            fert_type = "Synthetic_P2O5",
            land_use = "Cropland"
          ) |>
          select(
            year,
            area_code,
            area_name,
            crop_name,
            land_use,
            fert_type,
            area_ha,
            mg_n = mg,
            kg_n_ha = kg_ha
          )
        pk_k <- pk_crop_raw |>
          filter(!is.na(kg_k2o_ha_coello)) |>
          mutate(
            mg_raw = kg_k2o_ha_coello * area_ha / 1000,
            mg_raw_total = sum(mg_raw, na.rm = TRUE),
            .by = c("year", "area_code")
          ) |>
          left_join(
            pk_ref |>
              filter(nutrient == "K") |>
              select(year, area_code, mg_total = mg_nutrient),
            by = c("year", "area_code")
          ) |>
          filter(!is.na(mg_total), mg_raw_total > 0) |>
          mutate(
            scaling = mg_total / mg_raw_total,
            kg_ha = kg_k2o_ha_coello * scaling,
            mg = kg_ha * area_ha / 1000,
            fert_type = "Synthetic_K2O",
            land_use = "Cropland"
          ) |>
          select(
            year,
            area_code,
            area_name,
            crop_name,
            land_use,
            fert_type,
            area_ha,
            mg_n = mg,
            kg_n_ha = kg_ha
          )
        pk_crop <- bind_rows(pk_p, pk_k)
      }
    }
  }

  # Combine and save
  all_parts <- list(n_crops, nsbnf, pk_crop)
  all_parts <- all_parts[!sapply(all_parts, is.null)]
  if (length(all_parts) > 0) {
    target_year <- max(as.integer(year_range))
    nitrogen_inputs <- bind_rows(all_parts) |>
      .fill_n_inputs_to_target_year(target_year) |>
      mutate(method_grass_share = grass_share_route) |>
      arrange(year, area_code, crop_name, fert_type)
    .save_parquet(nitrogen_inputs, output_dir, "nitrogen_inputs")
    cli::cli_alert_success(
      "Nitrogen: {n_distinct(nitrogen_inputs$crop_name)} crops, {n_distinct(nitrogen_inputs$fert_type)} types"
    )
  }
  if (!is.null(pk_totals) && nrow(pk_totals) > 0) {
    .save_parquet(pk_totals, output_dir, "pk_totals")
  }

  cli::cli_alert_success("Nitrogen inputs complete")
  invisible(NULL)
}

# ---- N distribution helper (from prepare_nitrogen_inputs.R section 5) ----
.distribute_n_to_crops <- function(
  n_totals,
  lu_split,
  base_rates,
  crop_areas,
  regions
) {
  euadb <- lu_split$euadb
  lass <- lu_split$lassaletta
  crop_manure <- base_rates$crop_manure
  crop_synthetic <- base_rates$crop_synthetic
  west_rates <- base_rates$west_manure_rates
  es_rates <- base_rates$earthstat_synth_rates
  coello <- base_rates$coello_rates

  # LU split
  n_by_lu <- n_totals |>
    cross_join(tibble(land_use = c("Cropland", "Grassland"))) |>
    left_join(
      euadb |> select(year, area_code, land_use, fert_type, lu_share_eu),
      by = c("year", "area_code", "land_use", "fert_type")
    )

  if (!is.null(lass)) {
    n_by_lu <- n_by_lu |> left_join(lass, by = c("year", "area_code"))
  } else {
    n_by_lu <- n_by_lu |> mutate(grass_share = NA_real_)
  }

  # Manure is already livestock-applied-to-soil only (.read_n_totals_local
  # routes the pasture share into Grassland_excretion) so it must not be
  # re-split here. Synthetic still uses EuroAgriDB/Lassaletta where
  # available; pre-1961 Smil synth falls through to the 100% cropland
  # default (no Lassaletta coverage that far back).
  n_by_lu <- n_by_lu |>
    mutate(
      lu_share = case_when(
        fert_type == "Grassland_excretion" & land_use == "Grassland" ~ 1.0,
        fert_type == "Grassland_excretion" & land_use == "Cropland" ~ 0.0,
        fert_type == "Manure" & land_use == "Cropland" ~ 1.0,
        fert_type == "Manure" & land_use == "Grassland" ~ 0.0,
        !is.na(lu_share_eu) ~ lu_share_eu,
        !is.na(grass_share) & land_use == "Grassland" ~ grass_share,
        !is.na(grass_share) & land_use == "Cropland" ~ 1 - grass_share,
        land_use == "Cropland" ~ 1.0,
        TRUE ~ 0.0
      ),
      mg_n_lu = mg_n * lu_share
    ) |>
    select(year, area_code, area_name, fert_type, land_use, mg_n, mg_n_lu)

  if (is.null(crop_areas) || nrow(crop_areas) == 0) {
    return(n_by_lu)
  }

  cropland_n <- n_by_lu |>
    filter(land_use == "Cropland", fert_type %in% c("Synthetic", "Manure"))
  rate_limit <- 4

  # Layer 1: Base-year rates
  crop_ids <- crop_areas |> distinct(area_code, crop_name)
  base_tbl <- crop_ids |>
    cross_join(tibble(fert_type = c("Synthetic", "Manure")))

  if (!is.null(crop_synthetic)) {
    base_tbl <- base_tbl |>
      left_join(
        crop_synthetic |>
          summarize(
            kg_n_ha_synth = mean(kg_n_ha_synth, na.rm = TRUE),
            .by = c(area_code, crop_name)
          ),
        by = c("area_code", "crop_name")
      )
  } else {
    base_tbl$kg_n_ha_synth <- NA_real_
  }
  if (!is.null(crop_manure)) {
    base_tbl <- base_tbl |>
      left_join(
        crop_manure |> select(area_code, crop_name, manure_mg_n),
        by = c("area_code", "crop_name")
      )
  } else {
    base_tbl$manure_mg_n <- NA_real_
  }
  if (!is.null(west_rates)) {
    base_tbl <- base_tbl |>
      left_join(
        west_rates |> select(area_code, crop_name, kg_n_ha_manure_west),
        by = c("area_code", "crop_name")
      )
  } else {
    base_tbl$kg_n_ha_manure_west <- NA_real_
  }
  if (!is.null(es_rates)) {
    base_tbl <- base_tbl |>
      left_join(
        es_rates |> select(area_code, crop_name, kg_n_ha_synth_es),
        by = c("area_code", "crop_name")
      )
  } else {
    base_tbl$kg_n_ha_synth_es <- NA_real_
  }

  base_year <- 2000L
  base_area <- crop_areas |>
    filter(
      year >= base_year - 2L,
      year <= base_year + 2L,
      !is.na(area_ha),
      area_ha > 0
    ) |>
    summarize(area_ha_base = median(area_ha), .by = c(area_code, crop_name))

  base_tbl <- base_tbl |>
    left_join(base_area, by = c("area_code", "crop_name")) |>
    mutate(
      kg_n_ha_base = case_when(
        fert_type == "Manure" & !is.na(manure_mg_n) & !is.na(area_ha_base) ~
          manure_mg_n * 1000 / area_ha_base,
        fert_type == "Manure" & !is.na(kg_n_ha_manure_west) ~
          kg_n_ha_manure_west,
        fert_type == "Synthetic" & !is.na(kg_n_ha_synth) ~ kg_n_ha_synth,
        fert_type == "Synthetic" & !is.na(kg_n_ha_synth_es) ~ kg_n_ha_synth_es,
        TRUE ~ NA_real_
      )
    ) |>
    mutate(
      kg_n_ha_global_crop = median(kg_n_ha_base, na.rm = TRUE),
      .by = c("crop_name", "fert_type")
    ) |>
    mutate(
      kg_n_ha_country_med = median(kg_n_ha_base, na.rm = TRUE),
      .by = c("area_code", "fert_type")
    ) |>
    mutate(
      kg_n_ha_global = median(kg_n_ha_base, na.rm = TRUE),
      .by = "fert_type"
    ) |>
    mutate(
      kg_n_ha_capped = case_when(
        is.na(kg_n_ha_base) ~ NA_real_,
        kg_n_ha_base == 0 ~ kg_n_ha_country_med / rate_limit,
        kg_n_ha_base > kg_n_ha_country_med * rate_limit ~
          kg_n_ha_country_med * rate_limit,
        TRUE ~ kg_n_ha_base
      ),
      kg_n_ha_ref = coalesce(
        kg_n_ha_capped,
        kg_n_ha_country_med,
        kg_n_ha_global_crop,
        kg_n_ha_global
      )
    )

  base_ref <- base_tbl |>
    select(area_code, crop_name, fert_type, kg_n_ha_ref)

  # Layer 2: Coello temporal index
  coello_idx <- NULL
  if (!is.null(coello)) {
    mapping_file <- .find_extdata_file("coello_mapping.csv")
    if (file.exists(mapping_file)) {
      coello_map <- readr::read_csv(mapping_file, show_col_types = FALSE) |>
        select(item_prod_code, coello_crop_code)
      coello_group <- coello |>
        distinct(year, area_code, coello_crop_code, kg_n_ha_coello)
      coello_base <- coello_group |>
        filter(year >= base_year - 2L, year <= base_year + 2L) |>
        summarize(
          kg_n_ha_coello_ref = median(kg_n_ha_coello, na.rm = TRUE),
          .by = c(area_code, coello_crop_code)
        ) |>
        filter(!is.na(kg_n_ha_coello_ref), kg_n_ha_coello_ref > 0)
      coello_idx <- coello_group |>
        inner_join(coello_base, by = c("area_code", "coello_crop_code")) |>
        mutate(coello_temporal_idx = kg_n_ha_coello / kg_n_ha_coello_ref) |>
        select(year, area_code, coello_crop_code, coello_temporal_idx)
      items_ref <- readr::read_csv(
        system.file("extdata", "items_prod.csv", package = "whep"),
        show_col_types = FALSE
      ) |>
        select(item_prod_code, item_prod_name)
      item_group <- coello_map |>
        left_join(items_ref, by = "item_prod_code") |>
        select(crop_name = item_prod_name, coello_crop_code)
    }
  }

  # Combine
  n_crop <- crop_areas |>
    filter(!is.na(area_ha), area_ha > 0) |>
    left_join(
      cropland_n |> select(year, area_code, fert_type, land_use, mg_n_lu),
      by = c("year", "area_code"),
      relationship = "many-to-many"
    ) |>
    filter(!is.na(mg_n_lu)) |>
    left_join(base_ref, by = c("area_code", "crop_name", "fert_type"))

  if (!is.null(coello_idx)) {
    n_crop <- n_crop |>
      left_join(item_group, by = "crop_name") |>
      left_join(coello_idx, by = c("year", "area_code", "coello_crop_code")) |>
      mutate(
        kg_n_ha_trended = kg_n_ha_ref * coalesce(coello_temporal_idx, 1.0)
      ) |>
      select(-coello_crop_code, -coello_temporal_idx)
  } else {
    n_crop <- n_crop |>
      mutate(kg_n_ha_trended = kg_n_ha_ref)
  }

  # Layer 3: Scale to country totals
  n_crop <- n_crop |>
    mutate(
      mg_n_raw = kg_n_ha_trended * area_ha / 1000,
      mg_n_raw_total = sum(mg_n_raw, na.rm = TRUE),
      scaling = if_else(mg_n_raw_total > 0, mg_n_lu / mg_n_raw_total, 0),
      kg_n_ha = kg_n_ha_trended * scaling,
      mg_n_crop = kg_n_ha * area_ha / 1000,
      .by = c("year", "area_code", "fert_type")
    )

  n_crop |>
    select(
      year,
      area_code,
      area_name,
      crop_name,
      land_use,
      fert_type,
      area_ha,
      mg_n = mg_n_crop,
      kg_n_ha
    )
}

# Forward-fill the combined nitrogen_inputs table to a target year so
# the downstream LPJmL NetCDF writer never sees terminal gaps. Currently
# Synthetic / P / K trail behind FAOSTAT's last observed year; this
# extrapolates per (area_code, crop_name, fert_type, land_use) using
# whep::fill_linear on MgN and area_ha. kg_n_ha is re-derived from the
# filled MgN / area pair.
.fill_n_inputs_to_target_year <- function(nitrogen_inputs, target_year) {
  if (nrow(nitrogen_inputs) == 0L) {
    return(nitrogen_inputs)
  }
  key_cols <- c("area_code", "area_name", "crop_name", "land_use", "fert_type")
  year_seq <- seq.int(min(nitrogen_inputs$year), target_year)
  # Carry-forward only: linear extrapolation past the last observed
  # year quickly produces implausible fertilizer levels, and carrying
  # the first observation backward would propagate a much later level
  # into the pre-Haber-Bosch / pre-FAOSTAT period.
  nitrogen_inputs |>
    tidyr::complete(
      year = year_seq,
      tidyr::nesting(!!!rlang::syms(key_cols))
    ) |>
    whep::fill_linear(
      mg_n,
      time_col = year,
      .by = key_cols,
      fill_backward = FALSE
    ) |>
    whep::fill_linear(
      area_ha,
      time_col = year,
      .by = key_cols,
      fill_backward = FALSE
    ) |>
    dplyr::filter(!is.na(mg_n), !is.na(area_ha), area_ha > 0) |>
    dplyr::mutate(kg_n_ha = mg_n * 1000 / area_ha) |>
    dplyr::select(
      year,
      area_code,
      area_name,
      crop_name,
      land_use,
      fert_type,
      area_ha,
      mg_n,
      kg_n_ha
    )
}


# ==== Section 4b: Multi-cropping factor ====================================
#
# Purpose
# -------
# Disaggregating FAOSTAT country-level harvested area to a 0.5 degree
# grid runs into the multi-cropping problem: in regions where land is
# cropped more than once a year (rice double-cropping, cereal-pulse
# rotations, etc.), country harvested area exceeds country physical
# cropland. The spatializer's capacity-constraint path
# (.apply_capacity_constraint() in R/spatialize.R) re-allocates excess
# area between cells within a country, but it needs an explicit budget
# per cell: how much harvested area each cell can hold, expressed as
# a multiple of its physical cropland area. This function builds that
# budget for every cell and every year of the 1850-2022 series.
#
# Method
# ------
# The per-hectare budget combines two distinct phenomena:
#
#   budget_per_ha(country, year) =
#       (1 - fallow_share)         # share of cropland actually cropped this year
#     * cropping_intensity         # cycles per cropped hectare, always >= 1
#
# We currently do not have an independent fallow_share series we trust
# for the full 1850-2022 range, so the two phenomena stay fused in a
# single country-year factor equal to their product:
#
#   mc_factor(country, year) =
#     sum_{herbaceous items} harvested_area_ha       (from country_areas)
#     ---------------------------------------------
#     sum_{herbaceous LUH2 types} physical_ha       (from type_cropland)
#
# When mc_factor > 1, multi-cropping dominates (e.g. monsoon Asia
# rice double-cropping). When mc_factor < 1, fallow dominates
# (e.g. Sahel rotational fallow, US set-aside, dryland biennial wheat).
# When mc_factor = 1, either nothing is happening or the two cancel.
# Pre-FAOSTAT extension years (1850-1960) give mc ~ 1.0 because the
# LUH2-driven country_areas extension encodes neither phenomenon.
#
# "Herbaceous" = LUH2 types c3ann + c4ann + c3nfx (annuals + N-fixing
# annuals). Woody / perennial cropland (c3per, c4per) is excluded from
# both numerator and denominator because multi-cropping is an
# annual-crop phenomenon; perennials occupy land continuously.
#
# Bounds: capped at 3.0 (the documented maximum cropping intensity in
# MIRCA2000 and GAEZ -- triple cropping). No lower bound: fallow
# countries legitimately have mc < 1, and the spatializer's logit
# redistribution handles the resulting tighter per-cell cap correctly.
#
# Upgrade path
# ------------
# When a defensible fallow_share(country, year) series becomes
# available, prepare_multicropping should be split into two outputs:
# fallow_share and cropping_intensity. The product remains
# mc_factor, so the spatializer's cap math does not change; the
# value is that the two phenomena become individually inspectable
# (visualisation, separate spatial fallow modelling, sensitivity
# analysis). Plumbing such an input through this function would mean
# adding a fallow_share argument; the function would compute
# cropping_intensity = harvested / (physical * (1 - fallow_share))
# and the parquet would gain explicit fallow_share + cropping_intensity
# columns alongside mc_rainfed and mc_irrigated.
#
# Spatial expansion
# -----------------
# The country-year factor is broadcast uniformly to every cell of the
# country for that year (mc_rainfed = mc_irrigated = mc_factor). The
# spatializer's logit redistribution (.apply_capacity_constraint and
# its .redistribute_* helpers) then handles within-country reallocation
# when the crop-pattern-derived initial allocation puts more harvested
# area in a cell than the country budget allows.
#
# Inputs and outputs
# ------------------
# Reads country_areas.parquet, type_cropland.parquet, country_grid.parquet,
# and gridded_cropland.parquet from output_dir (all produced by earlier
# sections of this pipeline). Writes inputs/multicropping.parquet with
# columns lon, lat, year, mc_rainfed, mc_irrigated.

prepare_multicropping <- function(l_files_dir, output_dir) {
  cli::cli_h2("Section 4b: Multi-cropping factor")

  cft_mapping <- readr::read_csv(
    .find_extdata_file("cft_mapping.csv"),
    show_col_types = FALSE
  )
  herb_types <- c("c3ann", "c4ann", "c3nfx")
  herb_items <- cft_mapping |>
    dplyr::filter(luh2_type %in% herb_types) |>
    dplyr::pull(item_prod_code)
  cli::cli_alert_info(
    "{length(herb_items)} herbaceous items \\
    ({length(herb_types)} LUH2 types)"
  )

  ca <- nanoparquet::read_parquet(
    file.path(output_dir, "country_areas.parquet")
  ) |>
    tibble::as_tibble() |>
    dplyr::filter(item_prod_code %in% herb_items)

  num <- ca |>
    dplyr::summarise(
      harvested_ha = sum(harvested_area_ha, na.rm = TRUE),
      .by = c(year, area_code)
    )

  tc <- nanoparquet::read_parquet(
    file.path(output_dir, "type_cropland.parquet")
  ) |>
    tibble::as_tibble() |>
    dplyr::filter(luh2_type %in% herb_types)

  cg <- nanoparquet::read_parquet(
    file.path(output_dir, "country_grid.parquet")
  ) |>
    tibble::as_tibble()

  den <- tc |>
    dplyr::inner_join(cg, by = c("lon", "lat")) |>
    dplyr::summarise(
      physical_ha = sum(type_ha, na.rm = TRUE),
      .by = c(year, area_code)
    )

  mc_country <- num |>
    dplyr::inner_join(den, by = c("year", "area_code")) |>
    dplyr::mutate(
      mc_factor = dplyr::case_when(
        physical_ha < 1 ~ 1.0,
        TRUE ~ pmin(harvested_ha / physical_ha, 3.0)
      )
    )

  gc <- nanoparquet::read_parquet(
    file.path(output_dir, "gridded_cropland.parquet")
  ) |>
    tibble::as_tibble() |>
    dplyr::filter(cropland_ha > 0) |>
    dplyr::select(lon, lat, year, cropland_ha)

  mc_cell <- gc |>
    dplyr::inner_join(cg, by = c("lon", "lat")) |>
    dplyr::inner_join(
      dplyr::select(mc_country, year, area_code, mc_factor),
      by = c("year", "area_code")
    ) |>
    dplyr::mutate(
      mc_rainfed = mc_factor,
      mc_irrigated = mc_factor
    ) |>
    dplyr::select(lon, lat, year, mc_rainfed, mc_irrigated)

  .save_parquet(mc_cell, output_dir, "multicropping")

  invisible(mc_cell)
}


# ==== Section 8: Livestock inputs ==========================================
#
# Livestock stocks, emissions, gridded pasture, manure pattern. The
# per-animal nitrogen-excretion rate (nex_kg_n_head) used to derive
# country-level manure-N (manure_n_mg) is a separate WHEP output, see
# .compute_default_n_excretion() below.

# --- N excretion (default = IPCC 2019 Tier 1, by IPCC region) -------------
#
# Purpose
# -------
# Country x year x species_group N excretion rate (kg N per head per year)
# used to translate livestock heads into manure-N flows. This is the
# Tier 1 default; downstream modules (notably .calc_n_excretion() in
# R/livestock_manure.R, which derives N excretion from gross energy
# and dietary crude protein) can provide a more sophisticated Tier 2
# series. To override the default, pass a tibble with columns
# (year, area_code, species_group, nex_kg_n_head) as the nex_source
# argument of prepare_livestock_inputs().
#
# Method
# ------
# Looks up each species_group in whep::ipcc_n_excretion_tier1: the IPCC
# 2019 Refinement Vol 4 Ch 10 Equation 10.30 (Updated) over the Table
# 10.19 (Updated) rate and the Table 10A.5 (New) typical animal mass, by
# IPCC region, reached through the country -> region_krausmann -> IPCC
# region mapping below (whep#601). Before whep#601 only the two cattle
# groups were regional and every value came from whep::ipcc_2019_n_excretion,
# whose per-head numbers no IPCC table publishes.
#   - Missing region/category coefficients abort with `whep_missing_nex` and
#     a `missing_coefficients` table. An absent input never becomes zero.
#   - Only an explicit `nex_missing = "as_shipped"` requests the old Global
#     coefficient (`as_shipped_global`) and, for groups without one, the
#     assumed 2 kg N/head/year (`fallback_other_2kg`). To request that hybrid
#     from prepare_livestock_inputs(), pass this explicitly built table as
#     nex_source. It is not the fully sourced 2019 method.
#
# The Krausmann -> IPCC region table below covers all 11 Krausmann
# regions; countries with no Krausmann classification require an explicit
# missing-coefficient policy. Output is materialised to L_files/whep/outputs/n_excretion.parquet
# so it can be inspected and reused outside this prep step.

.species_to_ipcc_2019_category <- function() {
  tibble::tribble(
    ~species_group,      ~ipcc_category,
    "cattle_dairy",      "Dairy Cattle",
    "cattle_non_dairy",  "Other Cattle",
    "buffalo",           "Buffalo",
    "sheep_goats",       "Sheep",
    "pigs",              "Swine - Market",
    "chickens_layers",   "Poultry - Layers",
    "chickens_broilers", "Poultry - Broilers",
    "poultry",           "Poultry - Broilers",
    "equines",           "Horses",
    "camels",            "Camels",
    "other",             NA_character_
  )
}

.krausmann_to_ipcc_nex_region <- function() {
  tibble::tribble(
    ~region_krausmann,                       ~ipcc_region,
    "Australia and Oceania",                 "Oceania",
    "Central Asia and Russian Federation",   "Eastern Europe",
    "Eastern and South Eastern Europe",      "Eastern Europe",
    "Eastern Asia",                          "Asia",
    "Latin America and the Caribbean",       "Latin America",
    "Northern Africa and Western Asia",      "Middle East",
    "Northern America",                      "North America",
    "Southeastern Asia",                     "Asia",
    "Southern Asia",                         "Indian Subcontinent",
    "Subsaharan Africa",                     "Africa",
    "Western Europe",                        "Western Europe"
  )
}

.compute_default_n_excretion <- function(keys, nex_missing = "error") {
  nex_missing <- rlang::arg_match(nex_missing, c("error", "as_shipped"))
  species_to_ipcc <- .species_to_ipcc_2019_category()
  krausmann_to_ipcc <- .krausmann_to_ipcc_nex_region()

  area_to_region <- whep:::.area_region_attributes("region_krausmann") |>
    dplyr::left_join(krausmann_to_ipcc, by = "region_krausmann") |>
    dplyr::select(area_code, ipcc_region)

  nex_2019 <- whep::ipcc_n_excretion_tier1 |>
    dplyr::filter(edition == "ipcc_2019") |>
    dplyr::select(
      ipcc_region = region,
      ipcc_category = category,
      nex_2019 = nex_kg_n_head_yr
    )
  nex_global <- whep::ipcc_2019_n_excretion |>
    dplyr::filter(region == "Global") |>
    dplyr::select(ipcc_category = category, nex_global = nex_kg_n_head_yr)

  matched <- keys |>
    dplyr::left_join(species_to_ipcc, by = "species_group") |>
    dplyr::left_join(area_to_region, by = "area_code") |>
    dplyr::left_join(nex_2019, by = c("ipcc_region", "ipcc_category")) |>
    dplyr::left_join(nex_global, by = "ipcc_category")
  missing <- is.na(matched$nex_2019)
  if (nex_missing == "error" && any(missing)) {
    cli::cli_abort(
      c(
        "No IPCC 2019 N-excretion coefficient for {sum(missing)} row{?s}.",
        i = "Inspect the condition's {.field missing_coefficients} table.",
        i = "Supply a sourced {.arg nex_source} table, or explicitly build \
          one with {.code nex_missing = 'as_shipped'} to request the legacy \
          regional fallback and assumed 2 kg N/head/year for other animals."
      ),
      class = "whep_missing_nex",
      missing_coefficients = dplyr::select(
        matched[missing, ],
        year,
        area_code,
        species_group,
        ipcc_region,
        ipcc_category
      )
    )
  }
  matched |>
    dplyr::mutate(
      source = dplyr::case_when(
        !is.na(nex_2019) ~ "ipcc_2019_tier1_regional",
        !is.na(nex_global) ~ "as_shipped_global",
        TRUE ~ "fallback_other_2kg"
      ),
      nex_kg_n_head = dplyr::coalesce(nex_2019, nex_global, 2.0)
    ) |>
    dplyr::select(year, area_code, species_group, nex_kg_n_head, source)
}

.resolve_n_excretion <- function(nex_source, keys) {
  if (is.null(nex_source)) {
    return(.compute_default_n_excretion(keys))
  }
  required <- c("year", "area_code", "species_group", "nex_kg_n_head")
  missing <- setdiff(required, names(nex_source))
  if (length(missing) > 0L) {
    cli::cli_abort(c(
      # qty() pinned: the column names live in the next bullet, and each
      # bullet is its own cli format string, so this one carried a marker with
      # no quantity at all and aborted on "Cannot pluralize without a
      # quantity" instead of listing the missing columns (#621).
      "{.arg nex_source} is missing required \\
       {cli::qty(length(missing))}column{?s}:",
      "x" = "{.val {missing}}."
    ))
  }
  out <- nex_source
  if (!"source" %in% names(out)) {
    out <- dplyr::mutate(out, source = "user_supplied")
  }
  out |>
    dplyr::select(year, area_code, species_group, nex_kg_n_head, source)
}

# The three FAOSTAT emission Elements read from the
# `faostat-emissions-livestock` pin, named by the output column each lands in.
.livestock_emission_elements <- function() {
  c(
    enteric_ch4_kt = "Enteric fermentation (Emissions CH4)",
    manure_ch4_kt = "Manure management (Emissions CH4)",
    manure_n2o_kt = "Manure management (Emissions N2O)"
  )
}

# The (species group, emission column) pairs whose absence is structural, so a
# 0 kt there is an observation rather than an invention. Nothing else is
# filled.
#
# Poultry: neither IPCC nor FAOSTAT publishes an enteric factor, and WHEP
# books the absence as 0. Be precise about why, because "birds do not ferment
# enterically" is NOT the reason and this package's own documentation says so:
# `ipcc_2019_enteric_ef_other`'s @source records that both the 2006 Guidelines
# and the 2019 Refinement give poultry "insufficient data for calculation", so
# the stored 0 is a project choice rather than a published factor, tracked in
# whep#601. What makes it safe to treat as structural HERE is narrower and
# checkable: FAOSTAT publishes no enteric row for any bird, so nothing is being
# overwritten and the 0 matches the coefficient the package already applies.
# If whep#601 ever resolves to a non-zero factor, these rows must move with it.
# Measured on pin vintage
# 20260325T113403Z-23bf8: the items "Chickens", "Chickens, layers",
# "Chickens, broilers", "Ducks", "Turkeys" and "Poultry Birds" carry 0
# "Enteric fermentation (Emissions CH4)" rows under either Source, against
# 14,081 manure-CH4 rows for each chicken item.
#
# The list stops there deliberately. On that same vintage, 29,722 of 90,273
# joined rows carry an NA `enteric_ch4_kt` before any fill: chickens_broilers
# 11,781, chickens_layers 11,781 and poultry 6,034 -- 29,596 structural zeros
# -- plus 126 camel rows, which are not. Those 126 are area codes 19 and 170
# over 1961-2050, reporting camels under the FAOSTAT item "Camels and
# Llamas", which carries 4,167 manure-CH4 rows and 0 enteric rows. Camels do
# ferment enterically (IPCC Table 10.10 gives them 46 kg CH4/head/yr), so a 0
# there would be a fabricated observation; they stay NA and are reported.
.livestock_structural_zeros <- function() {
  tibble::tribble(
    ~species_group, ~emission_col,
    "chickens_layers", "enteric_ch4_kt",
    "chickens_broilers", "enteric_ch4_kt",
    "poultry", "enteric_ch4_kt"
  )
}

# FAOSTAT emission items to WHEP species groups.
#
# "Mules and Asses" is deliberately absent. It is the FAOSTAT aggregate of
# "Asses" and "Mules and hinnies", so mapping all three to `equines` counts
# the aggregate's areas twice (whep#1016). Measured on pin vintage
# 20260325T113403Z-23bf8, over areas with `Area Code` < 5000 under
# "FAO TIER 1": 133 areas report the aggregate at some point, 83 of them
# alongside BOTH parts, 133 alongside at least one part, and 0 alongside
# neither. At the finest grain measured -- area x year x Element -- all 22,179
# combinations carrying the aggregate also carry at least one part, and 13,986
# carry both. So the aggregate is never the only equine row: dropping it loses
# nothing and keeping it double counts. In 2020 it removes exactly the 634.3
# kt that "Asses" (549.0 kt) and "Mules and hinnies" (85.3 kt) already carry.
#
# Under "UNFCCC" 2 areas do report the aggregate alone, but the Source filter
# removes those rows before this map is applied.
#
# "Camels" and "Camels and Llamas" overlap in 0 areas, so both stay.
.livestock_emi_species_map <- function() {
  tibble::tribble(
    ~emi_item, ~species_group,
    "Cattle, dairy", "cattle_dairy",
    "Cattle, non-dairy", "cattle_non_dairy",
    "Buffalo", "buffalo",
    "Sheep", "sheep_goats",
    "Goats", "sheep_goats",
    "Swine, market", "pigs",
    "Swine, breeding", "pigs",
    "Chickens, layers", "chickens_layers",
    "Chickens, broilers", "chickens_broilers",
    "Ducks", "poultry",
    "Turkeys", "poultry",
    "Horses", "equines",
    "Asses", "equines",
    "Mules and hinnies", "equines",
    "Camels", "camels",
    "Camels and Llamas", "camels"
  )
}

# The version of a pin as frozen in inst/extdata/whep_inputs.csv, so an abort
# can name the vintage that has to be replaced.
.registered_pin_version <- function(alias) {
  inputs <- whep::whep_inputs
  idx <- match(alias, inputs$alias)
  if (is.na(idx)) {
    return(NA_character_)
  }
  inputs$version[[idx]]
}

# The columns without which the pin cannot even be inspected for the emission
# Elements. `Source` is NOT one of them: the registered vintage
# 20260526T151303Z-bac9d has 14 columns and no `Source` at all, and demanding
# it here reported a UNFCCC duplication that vintage cannot have, instead of
# the absent Elements that are the actual defect (whep#1016).
.check_emission_columns <- function(emi_raw, pin_version) {
  required <- c("Element", "Area Code", "Year", "Item", "Value")
  missing <- setdiff(required, names(emi_raw))
  if (length(missing) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_abort(c(
    "The {.val faostat-emissions-livestock} pin is missing
     {length(missing)} required column{?s}: {.val {missing}}.",
    x = "Reading the emission Elements needs every column listed above.",
    i = "Registered pin version: {.val {pin_version}}.",
    i = "Columns present: {.val {names(emi_raw)}}."
  ))
}

# whep#1016 itself, and the first thing checked once the pin is readable: an
# emission Element that is not in the pin at all.
#
# This is the condition the registered vintage is in. It must be diagnosed
# before anything else, because every later check -- the `Source` column, the
# `FAO TIER 1` subset, the item map -- describes a pin that still HAS the
# Elements, and reporting one of those sends the reader after a problem that
# is not there.
.check_emission_elements <- function(emi_raw, pin_version) {
  wanted <- unname(.livestock_emission_elements())
  have <- sort(unique(emi_raw$Element))
  absent <- setdiff(wanted, have)
  if (length(absent) == 0L) {
    return(invisible(NULL))
  }
  cli::cli_abort(c(
    "The {.val faostat-emissions-livestock} pin carries no rows for
     {.val {absent}}.",
    x = "Registered pin version: {.val {pin_version}}.",
    i = "The {length(have)} Element{?s} it does carry: {.val {have}}.",
    i = "The build stops rather than filling the gap with zeros. Global
     enteric CH4 alone is 107,993 kt in 2020 (FAO TIER 1, equine aggregate
     dropped -- what this code produces), measured on the last vintage that
     carried it, {.val 20260325T113403Z-23bf8}. A zero column would silently
     book roughly 108 Tg CH4/yr as an observed absence (whep#1016).",
    i = "Restore a pin vintage carrying {.val {absent}} and freeze its
     version in {.file inst/extdata/whep_inputs.csv}."
  ))
}

# The `FAO TIER 1` subset, and the second condition: a pin that HAS the
# Elements but no `Source` column. That is not whep#1016 -- the rows are there
# and usable -- but the UNFCCC duplication sitting on top of them cannot be
# removed, so the totals would be inflated rather than missing.
.filter_fao_tier1 <- function(emi_raw, pin_version) {
  if (!rlang::has_name(emi_raw, "Source")) {
    cli::cli_abort(c(
      "The {.val faostat-emissions-livestock} pin is missing column
       {.val Source}, but does carry the emission Elements.",
      x = "Measured on vintage {.val 20260325T113403Z-23bf8}: 41 areas
       report under both {.val FAO TIER 1} and {.val UNFCCC} in 2020 (179
       across 1961-2050), and keeping both raises 2020 enteric CH4 from
       107,993 kt to 130,793 kt, a 1.21x inflation.",
      i = "Registered pin version: {.val {pin_version}}.",
      i = "Without {.field Source} that duplication cannot be removed, so
       the build stops rather than publishing the inflated total."
    ))
  }
  # Keep FAO TIER 1 only, as .read_livestock_stocks() already does for the
  # stock rows of the same pin (R/build_production.R).
  tier1 <- dplyr::filter(emi_raw, .data$Source == "FAO TIER 1")
  if (nrow(tier1) == 0L) {
    cli::cli_abort(c(
      "No {.val FAO TIER 1} rows in the
       {.val faostat-emissions-livestock} pin.",
      x = "{nrow(emi_raw)} row{?s} read, none of them {.val FAO TIER 1};
       sources present: {.val {sort(unique(emi_raw$Source))}}.",
      i = "Registered pin version: {.val {pin_version}}."
    ))
  }
  tier1
}

# One emission Element, aggregated from FAOSTAT items to WHEP species groups.
#
# Aborts when the Element contributes no observation, which is the whole
# point: a `filter()` that matches 0 rows and a genuine 0 kt are
# indistinguishable once the result is joined and gap-filled, and that is
# exactly how the registered pin came to ship 208,244 rows of exactly zero
# emissions (whep#1016).
.extract_emission_element <- function(emi, element, value_col, pin_version) {
  rows <- dplyr::filter(emi, .data$Element == element)
  mapped <- rows |>
    dplyr::transmute(
      area_code = as.integer(`Area Code`),
      year = as.integer(Year),
      emi_item = Item,
      value = Value
    ) |>
    dplyr::filter(!is.na(area_code), area_code < 5000L) |>
    dplyr::inner_join(.livestock_emi_species_map(), by = "emi_item")
  out <- mapped |>
    dplyr::summarise(
      n_obs = sum(!is.na(value)),
      n_missing = sum(is.na(value)),
      value = sum(value, na.rm = TRUE),
      .by = c(year, area_code, species_group)
    ) |>
    # `sum(NA, na.rm = TRUE)` is 0, so a group whose rows all carry a missing
    # `Value` collapsed to a literal 0 kt inside a non-empty result, and the
    # row-count guard never fired. That is the whep#1016 output shape reached
    # by a second route. A group with no observation in it is missing.
    dplyr::mutate(value = dplyr::if_else(n_obs == 0L, NA_real_, value))
  .check_element_observed(out, nrow(rows), nrow(mapped), element, pin_version)
  .warn_partly_observed(out, element)
  out |>
    dplyr::select(year, area_code, species_group, value) |>
    dplyr::rename(!!value_col := value)
}

# The Element contributed nothing usable. The three causes need different
# repairs, so they get different messages: no row carries the element in this
# subset, rows exist but no area or item survives the filters, or rows and
# items exist but every `Value` is missing.
.check_element_observed <- function(
  out,
  n_raw,
  n_mapped,
  element,
  pin_version
) {
  if (nrow(out) > 0L && any(!is.na(out$value))) {
    return(invisible(NULL))
  }
  cause <- if (n_raw == 0L) {
    "No {.val FAO TIER 1} row carries this element."
  } else if (n_mapped == 0L) {
    "The pin carries {n_raw} row{?s} for it, but none survived the
     area filter and the item-to-species map."
  } else {
    "The pin carries {n_raw} row{?s} for it and {n_mapped} survived the
     filters, but every Value in them is missing."
  }
  cli::cli_abort(c(
    "No usable {.val {element}} data in the
     {.val faostat-emissions-livestock} pin.",
    x = cause,
    i = "Registered pin version: {.val {pin_version}}.",
    i = "The build stops here rather than filling the gap with zeros:
     global enteric CH4 alone is 107,993 kt in 2020 (FAO TIER 1, equine
     aggregate dropped; measured on vintage
     {.val 20260325T113403Z-23bf8}), so a zero column would silently drop
     roughly 108 Tg CH4/yr (whep#1016)."
  ))
}

# A group with some observed items and some missing ones keeps the observed
# sum, which treats each missing item as contributing nothing. That is the
# long-standing behaviour and no number moves, but the total is partial, so it
# is warned about rather than left silent. No vintage triggers it today:
# 20260325T113403Z-23bf8 has 0 missing Values across all 708,443 rows of the
# three Elements.
.warn_partly_observed <- function(out, element) {
  partial <- out$n_obs > 0L & out$n_missing > 0L
  if (!any(partial)) {
    return(invisible(NULL))
  }
  cli::cli_warn(c(
    "In {sum(partial)} {.val {element}} group{?s}, at least one item row
     carries a missing Value.",
    i = "{sum(out$n_missing[partial])} such row{?s} contribute nothing to
     their group's total, so those totals are partial, not complete.",
    i = "Groups are keyed on {.field year}, {.field area_code} and
     {.field species_group}."
  ))
}

# The three Elements, aggregated and joined into one emissions table.
#
# The checks are ordered so the diagnosis matches the failure: the Elements
# being absent (whep#1016) is tested before the `Source` column, because the
# registered pin is missing both and only the first is the defect.
.summarise_livestock_emissions <- function(emi_raw, pin_version) {
  .check_emission_columns(emi_raw, pin_version)
  .check_emission_elements(emi_raw, pin_version)
  tier1 <- .filter_fao_tier1(emi_raw, pin_version)
  parts <- purrr::imap(
    .livestock_emission_elements(),
    \(element, value_col) {
      .extract_emission_element(tier1, element, value_col, pin_version)
    }
  )
  purrr::reduce(
    parts,
    \(x, y) {
      dplyr::full_join(x, y, by = c("year", "area_code", "species_group"))
    }
  ) |>
    .fill_structural_zeros()
}

# Fill only the gaps `.livestock_structural_zeros()` names. Everything else
# stays NA: a species that has the process but no published row is missing,
# not zero, and the previous blanket fill booked 126 camel rows at 0 kt
# enteric CH4 on that basis.
.fill_structural_zeros <- function(emissions) {
  emissions |>
    dplyr::mutate(dplyr::across(
      dplyr::all_of(names(.livestock_emission_elements())),
      \(x) {
        groups <- .structural_zero_groups(dplyr::cur_column())
        dplyr::if_else(is.na(x) & species_group %in% groups, 0, x)
      }
    ))
}

# The species groups whose absence from one emission column is structural.
.structural_zero_groups <- function(column) {
  .livestock_structural_zeros() |>
    dplyr::filter(.data$emission_col == column) |>
    dplyr::pull(species_group)
}

# Attach the emissions table to the national stock rows.
#
# What used to be here turned every unmatched row into a literal 0 kt. With
# the pin's emission Elements gone, that meant every row: 208,244 rows of
# exactly zero shipped as if observed (whep#1016). Unmatched rows now keep
# NA, and a join that matches nothing at all aborts, which is the case the
# zero-fill could not distinguish from a world with no emissions in it.
.join_livestock_emissions <- function(stocks_grouped, emissions) {
  value_cols <- names(.livestock_emission_elements())
  joined <- stocks_grouped |>
    dplyr::left_join(emissions, by = c("year", "area_code", "species_group"))
  # A matched row can now carry an NA in one column and a value in another --
  # camels have manure emissions and no enteric row -- so no single column
  # decides whether the row matched.
  matched <- joined |>
    dplyr::mutate(
      is_matched = dplyr::if_any(
        dplyr::all_of(value_cols),
        \(x) !is.na(x)
      )
    ) |>
    dplyr::pull(is_matched)
  if (!any(matched)) {
    cli::cli_abort(c(
      "No livestock stock row matched an emissions row.",
      x = "{nrow(emissions)} emission row{?s} joined onto
       {nrow(stocks_grouped)} stock row{?s} and matched none.",
      i = "The join keys {.field year}, {.field area_code} and
       {.field species_group} do not line up between the two tables."
    ))
  }
  if (any(!matched)) {
    gap_years <- range(joined$year[!matched])
    cli::cli_warn(c(
      "{sum(!matched)} of {nrow(joined)} stock row{?s} have no FAOSTAT
       emissions row; their emission columns stay {.val {NA}}.",
      i = "Years {gap_years[[1]]}-{gap_years[[2]]}. FAOSTAT emissions begin
       in 1961 while stocks run from 1851, so the historical extension has
       no emissions by construction.",
      i = "They are left missing rather than set to {.val {0}}: a zero here
       reads downstream as an observed absence (whep#1016)."
    ))
  }
  joined
}


# FAOSTAT live-animal items that production reports in heads and that
# `livestock_mapping.csv` leaves out on purpose, each with its reason. Any
# other unmapped head item aborts `.livestock_country_stocks()`, because an
# item the mapping does not know is dropped from the pin without a word: that
# is how the 94 M breeding swine (1051) that whep#1153 restored to production
# would have stayed off the grid (whep#1274).
.livestock_unspatialized_items <- function() {
  tibble::tribble(
    ~item_code, ~reason,
    # A beehive is a colony count, not a herd: there is no grazing fraction,
    # no excretion rate and no FAOSTAT emission item for it, and no spatial
    # proxy the livestock engine could place it on.
    1181L, "Beehives",
    # Synthetic yield-scaffold herd for wild game meat (1163 -> 1190,
    # whep#1487): hunting, not managed livestock; FAOSTAT publishes no stock,
    # excretion rate or emission item, and no farm spatial proxy applies.
    1190L, "Game"
  )
}

# The livestock table is keyed on the REPORTING code, because the year-aware
# country grid `run_spatialize()` allocates on is: it holds Sudan (former) 206
# up to 2011 and Sudan 276 / South Sudan 277 from then on, and the lineage
# re-key in `.level0_reconcile_vintage()` resolves a 206 row after 2011 to no
# polity at all, so the herd would find no cell (whep#1274). Production
# publishes the fold instead -- 276 + 277 summed into 206 in every year -- so
# Section 8 reads it under `options(whep.unfold_predecessor_bucket = "all")`.
#
# That mode also carries the retired bucket forward: the livestock fill
# completes every area over every year and holds 206's 2011 herd flat through
# 2023 (`fill_linear`, 176.0 M head a year) beside the successors that now
# report it. Those rows are dropped here, which is what keeps the table's
# heads equal to the sum the default fold publishes.
#
# Whether the herd should be folded instead, to match the 206-keyed carbon
# cell support, is issue whep#1312's open choice; this keeps the keying the
# registered pin has always had.
.livestock_reporting_areas <- function(
  prod,
  buckets = .livestock_predecessor_buckets()
) {
  .check_livestock_unfolded(prod, buckets)
  keep <- !.livestock_after_bucket_end(prod, buckets)
  n_dropped <- sum(!keep & prod$unit == "heads")
  if (n_dropped > 0L) {
    cli::cli_alert_info(
      "Dropped {n_dropped} head row{?s} of a retired predecessor bucket
       after its last reporting year."
    )
  }
  prod[keep, , drop = FALSE]
}

# TRUE for a row of a predecessor bucket in a year after the bucket's own
# area last reported.
.livestock_after_bucket_end <- function(prod, buckets) {
  ends <- dplyr::distinct(buckets, .data$bucket, .data$last_year)
  last <- ends$last_year[match(as.integer(prod$area_code), ends$bucket)]
  !is.na(last) & as.integer(prod$year) > last
}

# A table built under the default fold has the bucket after its end year and
# none of its successors. That table cannot be split back, so it is refused.
.check_livestock_unfolded <- function(
  prod,
  buckets,
  section = "Section 8",
  class = "whep_livestock_folded_production"
) {
  after <- .livestock_after_bucket_end(prod, buckets)
  folded <- unique(as.integer(prod$area_code[after]))
  members <- buckets$member[buckets$bucket %in% folded]
  if (length(folded) == 0L || any(prod$area_code %in% members)) {
    return(invisible(NULL))
  }
  cli::cli_abort(
    c(
      "The production table carries predecessor
       {cli::qty(length(folded))}bucket{?s} {.val {folded}} after
       {cli::qty(length(folded))}{?its/their} last reporting year and none
       of the successor areas {.val {members}}.",
      i = "It was built under the default fold. Build it with
           {.code options(whep.unfold_predecessor_bucket = \"all\")}, which
           is what {.fn .load_or_cache_production} does for {section}."
    ),
    class = class
  )
}

# Each retired FABIO predecessor bucket (whose own area stopped reporting before
# its successor areas did), the last year its own area reported, and its
# successor areas.
.livestock_predecessor_buckets <- function(
  crosswalk = whep::polity_area_crosswalk
) {
  cw <- tibble::as_tibble(crosswalk)
  last <- cw |>
    dplyr::filter(!is.na(.data$area_code), !is.na(.data$map_year_end)) |>
    dplyr::summarise(
      last_year = as.integer(max(.data$map_year_end)),
      .by = "area_code"
    ) |>
    dplyr::transmute(
      area_code = as.integer(.data$area_code),
      .data$last_year
    )
  members <- cw |>
    dplyr::filter(
      !is.na(.data$area_code),
      !is.na(.data$fabio_code),
      .data$area_code != .data$fabio_code,
      .data$fabio_code != 999L
    ) |>
    dplyr::distinct(
      bucket = as.integer(.data$fabio_code),
      member = as.integer(.data$area_code)
    )
  members |>
    dplyr::inner_join(
      dplyr::rename(last, member = "area_code", member_last_year = "last_year"),
      by = "member"
    ) |>
    dplyr::inner_join(
      dplyr::rename(last, bucket = "area_code"),
      by = "bucket"
    ) |>
    dplyr::filter(.data$member_last_year > .data$last_year) |>
    dplyr::select("bucket", "last_year", "member")
}

# National head counts per species group, from the production table's
# "heads" rows. Every head item is either mapped to a group or declared in
# `.livestock_unspatialized_items()`; anything else aborts.
.livestock_country_stocks <- function(prod, livestock_mapping) {
  heads <- .livestock_production_heads(prod)
  .check_livestock_items_mapped(heads, livestock_mapping)
  heads |>
    dplyr::inner_join(
      dplyr::select(livestock_mapping, item_code, species_group),
      by = "item_code"
    ) |>
    dplyr::summarise(
      heads = sum(heads),
      .by = c(year, area_code, species_group)
    )
}

.livestock_production_heads <- function(prod) {
  prod |>
    dplyr::filter(.data$unit == "heads") |>
    dplyr::transmute(
      area_code = as.integer(.data$area_code),
      item_code = as.integer(.data$item_prod_code),
      year = as.integer(.data$year),
      heads = .data$value
    ) |>
    dplyr::filter(!is.na(.data$area_code), .data$heads > 0)
}

.check_livestock_items_mapped <- function(heads, livestock_mapping) {
  known <- c(
    livestock_mapping$item_code,
    .livestock_unspatialized_items()$item_code
  )
  unmapped <- heads |>
    dplyr::filter(!.data$item_code %in% known) |>
    dplyr::summarise(heads = sum(.data$heads), .by = "item_code") |>
    dplyr::arrange(.data$item_code)
  if (nrow(unmapped) == 0L) {
    return(invisible(NULL))
  }
  labels <- paste0(
    unmapped$item_code,
    " (",
    format(unmapped$heads, big.mark = ",", scientific = FALSE, trim = TRUE),
    " head-years)"
  )
  cli::cli_abort(
    c(
      "{cli::qty(nrow(unmapped))}Production reports head counts for
       {nrow(unmapped)} live-animal item{?s} that
       {.file livestock_mapping.csv} maps to no species group.",
      x = "{.val {labels}}.",
      i = "Map each one to a group, or declare it in
           {.fn .livestock_unspatialized_items} with its reason. Leaving it
           out drops the herd from the pin silently (whep#1274)."
    ),
    class = "whep_livestock_unmapped_item"
  )
}

# The pin's heads per year and species group, against the production table it
# was built from. `.livestock_country_stocks()` sums them by construction, so
# what this guards is everything after it -- the excretion and emission joins,
# which would duplicate a row on a repeated key or drop one on a filter. It is
# recomputed from `prod` rather than from the grouped stocks so it does not
# share their code path.
.check_livestock_heads_conserved <- function(
  livestock_out,
  prod,
  livestock_mapping,
  tolerance = 1e-9
) {
  expected <- .livestock_production_heads(prod) |>
    dplyr::inner_join(
      dplyr::select(livestock_mapping, item_code, species_group),
      by = "item_code"
    ) |>
    dplyr::summarise(
      expected = sum(.data$heads),
      .by = c("year", "species_group")
    )
  actual <- livestock_out |>
    dplyr::summarise(
      actual = sum(.data$heads),
      .by = c("year", "species_group")
    )
  off <- dplyr::full_join(expected, actual, by = c("year", "species_group")) |>
    dplyr::mutate(
      expected = dplyr::coalesce(.data$expected, 0),
      actual = dplyr::coalesce(.data$actual, 0),
      rel = abs(.data$actual - .data$expected) / pmax(.data$expected, 1)
    ) |>
    dplyr::filter(.data$rel > tolerance)
  if (nrow(off) == 0L) {
    return(invisible(NULL))
  }
  worst <- dplyr::slice_max(off, .data$rel, n = 1L, with_ties = FALSE)
  cli::cli_abort(
    c(
      "{cli::qty(nrow(off))}The livestock country table does not carry the
       production head count in {nrow(off)} year-group pair{?s}.",
      x = "Worst: {.val {worst$species_group}} in {worst$year},
           {format(worst$actual, big.mark = ',', scientific = FALSE)} head
           against {format(worst$expected, big.mark = ',',
           scientific = FALSE)} in production.",
      i = "A join after the grouping dropped or duplicated rows."
    ),
    class = "whep_livestock_heads_not_conserved"
  )
}


# The `livestock_country_data` table: national heads per species group with
# their N excretion and FAOSTAT emissions. Writes `n_excretion` to
# `outputs_dir` as a side output. Separate from `prepare_livestock_inputs()`
# so the pin can be rebuilt from a production table without the LUH2 pasture
# step that follows it there.
.build_livestock_country_data <- function(
  prod,
  livestock_mapping,
  outputs_dir,
  nex_source = NULL
) {
  prod <- .livestock_reporting_areas(prod)
  stocks_grouped <- .livestock_country_stocks(prod, livestock_mapping)

  # --- N excretion (separate WHEP output, materialised to outputs/) ---
  nex_tbl <- .resolve_n_excretion(
    nex_source = nex_source,
    keys = dplyr::distinct(stocks_grouped, year, area_code, species_group)
  )
  .save_parquet(nex_tbl, outputs_dir, "n_excretion")

  stocks_grouped <- stocks_grouped |>
    dplyr::left_join(
      dplyr::select(nex_tbl, year, area_code, species_group, nex_kg_n_head),
      by = c("year", "area_code", "species_group")
    )

  # --- Emissions from pin ---
  # No tryCatch here. A swallowed read error used to leave `emissions` NULL
  # and the three emission columns set to a literal 0, so an outage and a
  # world without livestock emissions produced the same output (whep#1016).
  # A failure to read an input must propagate.
  emi_pin <- "faostat-emissions-livestock"
  emi_raw <- tibble::as_tibble(whep:::.read_input(emi_pin))
  emissions <- .summarise_livestock_emissions(
    emi_raw,
    .registered_pin_version(emi_pin)
  )

  # --- Merge stocks + emissions ---
  livestock_country <- stocks_grouped |>
    mutate(manure_n_mg = heads * nex_kg_n_head / 1000) |>
    .join_livestock_emissions(emissions)

  livestock_out <- livestock_country |>
    select(
      year,
      area_code,
      species_group,
      heads,
      enteric_ch4_kt,
      manure_ch4_kt,
      manure_n2o_kt,
      manure_n_mg
    ) |>
    .attach_spatial_polity_code(
      key_cols = c("year", "polity_code", "species_group"),
      label = "livestock_country_data"
    )
  .check_livestock_heads_conserved(livestock_out, prod, livestock_mapping)
  livestock_out
}


prepare_livestock_inputs <- function(
  l_files_dir,
  output_dir,
  year_range,
  target_res,
  prod = NULL,
  nex_source = NULL
) {
  cli::cli_h2("Section 8: Livestock inputs")

  outputs_dir <- file.path(l_files_dir, "whep", "outputs")
  if (!dir.exists(outputs_dir)) {
    dir.create(outputs_dir, recursive = TRUE)
  }

  mapping_path <- .find_extdata_file("livestock_mapping.csv")
  livestock_mapping <- readr::read_csv(mapping_path, show_col_types = FALSE)

  # --- Stocks from build_primary_production ---
  # In the reporting vocabulary, not the published fold: see
  # `.livestock_reporting_areas()`. A `prod` passed in must be built the same
  # way, and one that was not is refused there.
  if (is.null(prod)) {
    prod <- .load_or_cache_production(
      output_dir,
      year_range,
      unfold_predecessor = "all"
    )
  }

  livestock_out <- .build_livestock_country_data(
    prod,
    livestock_mapping,
    outputs_dir,
    nex_source
  )
  .save_parquet(livestock_out, output_dir, "livestock_country_data")

  # --- Gridded pasture from LUH2 ---
  cli::cli_alert_info("Preparing gridded pasture (LUH2)")
  luh2_dir <- file.path(l_files_dir, "LUH2", "LUH2 v2h")
  states_path <- file.path(luh2_dir, "states.nc")
  carea_ha <- .read_luh2_carea(luh2_dir) * 100
  agg_factor <- as.integer(target_res / 0.25)

  # Pasture AREA is read straight from LUH2 below, so it is bounded by LUH2
  # (850-2022), not by the livestock series. Intersecting with
  # livestock_country$year capped it at that series' 1851 start for no reason:
  # having no head counts for 1800 does not mean there was no pasture. The
  # livestock-dependent output is grassland_lsuha, which is written elsewhere
  # and legitimately still starts at 1851.
  pasture_years <- sort(year_range)
  n_workers <- .auto_spatialize_workers(
    length(pasture_years),
    worker_mb_default = 9000
  )
  cli::cli_alert_info("LUH2 pasture workers: {n_workers}")
  per_year_pasture <- function(yr) {
    time_idx <- .luh2_time_idx(states_path, yr)
    pastr_r <- .read_luh2_variable(states_path, "pastr", time_idx)
    range_r <- .read_luh2_variable(states_path, "range", time_idx)
    pastr_ha <- terra::aggregate(
      pastr_r * carea_ha,
      fact = agg_factor,
      fun = "sum",
      na.rm = TRUE
    )
    range_ha <- terra::aggregate(
      range_r * carea_ha,
      fact = agg_factor,
      fun = "sum",
      na.rm = TRUE
    )
    p_tbl <- .raster_to_tibble(pastr_ha, "pasture_ha")
    r_tbl <- .raster_to_tibble(range_ha, "rangeland_ha")
    left_join(p_tbl, r_tbl, by = c("lon", "lat")) |>
      mutate(
        pasture_ha = if_else(is.na(pasture_ha), 0, pasture_ha),
        rangeland_ha = if_else(is.na(rangeland_ha), 0, rangeland_ha)
      ) |>
      filter(pasture_ha > 0 | rangeland_ha > 0) |>
      mutate(year = yr)
  }
  pasture_list <- if (.Platform$OS.type == "windows") {
    lapply(pasture_years, per_year_pasture)
  } else {
    parallel::mclapply(pasture_years, per_year_pasture, mc.cores = n_workers)
  }

  gridded_pasture <- bind_rows(pasture_list)
  .save_parquet(gridded_pasture, output_dir, "gridded_pasture")

  # --- Manure pattern (West et al. 2014) ---
  cli::cli_alert_info("Preparing manure intensity pattern (West et al. 2014)")
  west_dir <- file.path(l_files_dir, "Manure_Westetal2014", "N")
  if (dir.exists(west_dir)) {
    nc_files <- list.files(west_dir, pattern = "\\.nc$", full.names = TRUE)
    manure_total <- NULL
    for (nc_path in nc_files) {
      r <- terra::rast(nc_path)
      agg_f <- round(target_res / terra::res(r)[1])
      if (agg_f > 1) {
        r <- terra::aggregate(r, fact = agg_f, fun = "mean", na.rm = TRUE)
      }
      if (is.null(manure_total)) {
        manure_total <- r
      } else {
        if (terra::compareGeom(manure_total, r, stopOnError = FALSE)) {
          manure_total <- manure_total + r
        } else {
          r_aligned <- terra::resample(r, manure_total, method = "bilinear")
          manure_total <- manure_total + r_aligned
        }
      }
    }
    manure_tbl <- .raster_to_tibble(manure_total, "manure_intensity") |>
      filter(!is.na(manure_intensity), manure_intensity > 0)
    max_intensity <- max(manure_tbl$manure_intensity, na.rm = TRUE)
    if (max_intensity > 0) {
      manure_tbl <- manure_tbl |>
        mutate(manure_intensity = manure_intensity / max_intensity)
    }
    .save_parquet(manure_tbl, output_dir, "manure_pattern")
  } else {
    cli::cli_alert_warning(
      "West et al. 2014 not found at {west_dir} -- skipping manure pattern"
    )
  }

  cli::cli_alert_success("Livestock inputs complete")
  invisible(livestock_out)
}


# ==== Section 9: Hydrology + Soil =========================================

prepare_hydrology_inputs <- function(l_files_dir, output_dir, lpjml_out_dir) {
  cli::cli_h2("Section 9a: Hydrology inputs")

  country_grid <- nanoparquet::read_parquet(
    file.path(output_dir, "country_grid.parquet")
  )
  grid <- make_target_grid()
  grand_dir <- file.path(l_files_dir, "GIS", "Global dams")
  glwd_dir <- file.path(l_files_dir, "GLWD")
  drainage_paths <- c(
    file.path(l_files_dir, "DRT", "DRT_half_FDR_globe.asc"),
    file.path(l_files_dir, "DDM30", "ddm30.asc")
  )

  # ---- Elevation ----
  .prepare_elevation <- function(country_grid, l_files_dir, output_dir) {
    cli::cli_alert_info("Elevation")
    elev_path <- file.path(
      l_files_dir,
      "WorldClim",
      "elevation",
      "wc2.1_10m_elev.tif"
    )
    if (!file.exists(elev_path)) {
      cli::cli_abort(
        "Elevation raster not found at {elev_path}. Run download_all() first."
      )
    }
    elev_10m <- terra::rast(elev_path)
    elev_30m <- terra::aggregate(
      elev_10m,
      fact = 3,
      fun = "median",
      na.rm = TRUE
    )
    grid_coords <- as.matrix(country_grid[, c("lon", "lat")])
    cell_ids <- terra::cellFromXY(elev_30m, grid_coords)
    elev_vals <- terra::values(elev_30m)[cell_ids]
    n_na <- sum(is.na(elev_vals))
    if (n_na > 0) {
      na_idx <- which(is.na(elev_vals))
      for (i in na_idx) {
        lon_i <- grid_coords[i, 1]
        lat_i <- grid_coords[i, 2]
        for (radius in seq_len(50)) {
          nearby <- which(
            abs(grid_coords[, 1] - lon_i) <= radius * 0.5 &
              abs(grid_coords[, 2] - lat_i) <= radius * 0.5 &
              !is.na(elev_vals)
          )
          if (length(nearby) > 0) {
            dists <- sqrt(
              (grid_coords[nearby, 1] - lon_i)^2 +
                (grid_coords[nearby, 2] - lat_i)^2
            )
            weights <- 1 / pmax(dists, 0.01)
            elev_vals[i] <- round(
              stats::weighted.mean(elev_vals[nearby], weights)
            )
            break
          }
        }
      }
    }
    result <- country_grid |>
      select(lon, lat) |>
      mutate(elevation_m = pmax(as.integer(round(elev_vals)), 0L))
    .save_parquet(result, output_dir, "elevation")
  }

  # ---- Reservoirs ----
  .prepare_reservoirs <- function(country_grid, grand_dir, output_dir) {
    cli::cli_alert_info("Reservoirs (GRanD)")
    shp_path <- file.path(grand_dir, "GRanD_dams_v1_1.shp")
    if (!file.exists(shp_path)) {
      cli::cli_alert_warning("GRanD not found -- skipping reservoirs")
      return(invisible(NULL))
    }
    dams_v <- terra::vect(shp_path)
    dams <- as.data.frame(dams_v) |>
      tibble::as_tibble() |>
      select(
        grand_id = GRAND_ID,
        dam_name = DAM_NAME,
        year = YEAR,
        cap_mcm = CAP_MCM,
        area_skm = AREA_SKM,
        catch_skm = CATCH_SKM,
        main_use = MAIN_USE,
        lon_dam = LONG_DD,
        lat_dam = LAT_DD
      ) |>
      mutate(
        year = if_else(year < 0, NA_integer_, as.integer(year)),
        cap_mcm = if_else(cap_mcm < 0, NA_real_, cap_mcm),
        area_skm = if_else(area_skm < 0, NA_real_, area_skm),
        catch_skm = if_else(catch_skm < 0, NA_real_, catch_skm),
        lon = round(floor(lon_dam / 0.5) * 0.5 + 0.25, 2),
        lat = round(floor(lat_dam / 0.5) * 0.5 + 0.25, 2),
        purpose_code = if_else(main_use == "Irrigation", 1L, 2L)
      )
    cell_reservoirs <- dams |>
      filter(!is.na(cap_mcm), cap_mcm > 0) |>
      summarise(
        n_dams = n(),
        total_cap_mcm = sum(cap_mcm, na.rm = TRUE),
        total_area_skm = sum(area_skm, na.rm = TRUE),
        min_year = suppressWarnings(min(year, na.rm = TRUE)),
        mean_catch_skm = mean(catch_skm, na.rm = TRUE),
        purpose_code = purpose_code[which.max(cap_mcm)],
        .by = c(lon, lat)
      ) |>
      mutate(min_year = if_else(is.finite(min_year), min_year, NA_integer_))
    result <- country_grid |>
      select(lon, lat) |>
      left_join(cell_reservoirs, by = c("lon", "lat")) |>
      mutate(
        across(
          c(
            n_dams,
            total_cap_mcm,
            total_area_skm,
            min_year,
            mean_catch_skm,
            purpose_code
          ),
          ~ replace(.x, is.na(.x), 0)
        ),
        n_dams = as.integer(n_dams),
        purpose_code = as.integer(purpose_code)
      )
    .save_parquet(result, output_dir, "reservoirs")
  }

  # ---- Lakes & Rivers ----
  .prepare_lakes_rivers <- function(
    country_grid,
    glwd_dir,
    lpjml_out_dir,
    grid
  ) {
    cli::cli_alert_info("Lakes & Rivers (GLWD)")
    # The derivation lives in the package (`whep::glwd_water_fraction()`), not
    # here. It used to live only in this script, so `read_glwd_water()` read a
    # hand-made `.clm` artefact of an LPJmL run instead and the two answers
    # were free to diverge -- which they did, by about 20%.
    water <- tryCatch(
      whep::glwd_water_fraction(glwd_dir, cells = country_grid),
      error = function(e) {
        cli::cli_alert_warning("GLWD data not found -- skipping")
        NULL
      }
    )
    if (is.null(water)) {
      return(invisible(NULL))
    }
    lr_tbl <- tibble::tibble(
      lon = water$lon,
      lat = water$lat,
      water_fraction = round(water$water_frac, 6)
    )
    lr_dt <- coord_to_rowcol(data.table::as.data.table(lr_tbl), grid)
    m_lakes <- new_slice(grid$nlon, grid$nlat, fill = 0)
    # Lakes and rivers are already summed and clamped inside
    # `glwd_water_fraction()`, so this is a placement, not a second sum.
    m_lakes[cbind(lr_dt$col, lr_dt$row)] <- lr_dt$water_fraction
    dir.create(
      file.path(lpjml_out_dir, "lakes_rivers"),
      recursive = TRUE,
      showWarnings = FALSE
    )
    write_nc_2d(
      file.path(
        lpjml_out_dir,
        "lakes_rivers",
        "glwd_lakes_and_rivers_30arcmin.nc"
      ),
      "lakes",
      "Lake and river fraction",
      "1",
      m_lakes,
      grid$lon,
      grid$lat,
      prec = "float"
    )
  }

  # ---- Drainage ----
  .prepare_drainage <- function(country_grid, drainage_paths) {
    cli::cli_alert_info("Drainage Routing")
    drainage_path <- NULL
    drainage_type <- NULL
    for (p in drainage_paths) {
      if (file.exists(p)) {
        drainage_path <- p
        drainage_type <- if (grepl("DRT|drt", p, ignore.case = TRUE)) {
          "DRT"
        } else {
          "DDM30"
        }
        break
      }
    }
    if (is.null(drainage_path)) {
      cli::cli_alert_warning("No drainage direction file found -- skipping")
      return(invisible(NULL))
    }
    ddm <- terra::rast(drainage_path)
    grid_coords <- as.matrix(country_grid[, c("lon", "lat")])
    cell_ids <- terra::cellFromXY(ddm, grid_coords)
    flow_dir_vals <- terra::values(ddm)[cell_ids]
    if (drainage_type == "DRT") {
      esri_to_ddm <- c(
        `1` = 1L,
        `2` = 2L,
        `4` = 3L,
        `8` = 4L,
        `16` = 5L,
        `32` = 6L,
        `64` = 7L,
        `128` = 8L
      )
      flow_dir_vals <- esri_to_ddm[as.character(as.integer(flow_dir_vals))]
      flow_dir_vals[is.na(flow_dir_vals)] <- 0L
    }
    result <- country_grid |>
      select(lon, lat) |>
      mutate(
        flow_direction = as.integer(
          replace(flow_dir_vals, is.na(flow_dir_vals), 0L)
        )
      )
    result
  }

  .prepare_elevation(country_grid, l_files_dir, output_dir)
  .prepare_reservoirs(country_grid, grand_dir, output_dir)
  .prepare_lakes_rivers(country_grid, glwd_dir, lpjml_out_dir, grid)
  drainage_dt <- .prepare_drainage(country_grid, drainage_paths)

  cli::cli_alert_success("Hydrology inputs complete")
  invisible(drainage_dt)
}

prepare_soil_inputs <- function(
  l_files_dir,
  output_dir,
  lpjml_out_dir,
  target_res = 0.5
) {
  cli::cli_h2("Section 9b: Soil inputs (HWSD)")

  hwsd_dir <- file.path(l_files_dir, "HWSD")

  .read_hwsd_attributes_local <- function(hwsd_dir) {
    csv_path <- file.path(hwsd_dir, "hwsd_data.csv")
    if (!file.exists(csv_path)) {
      cli::cli_abort("HWSD CSV not found at {csv_path}")
    }
    readr::read_csv(csv_path, show_col_types = FALSE)
  }

  # HWSD v2 USDA texture codes → LPJmL soil type codes (1-13)
  # HWSD2: 1=Clay(heavy), 2=Silty clay, 3=Clay(light), 4=Silty clay loam,
  #   5=Clay loam, 6=Silt, 7=Silt loam, 8=Sandy clay, 9=Loam,
  #   10=Sandy clay loam, 11=Sandy loam, 12=Loamy sand, 13=Sand
  # LPJmL: 1=clay, 2=silty clay, 3=sandy clay, 4=clay loam,
  #   5=silty clay loam, 6=sandy clay loam, 7=loam, 8=silt loam,
  #   9=sandy loam, 10=silt, 11=loamy sand, 12=sand, 13=rock and ice
  .hwsd2_to_lpjml_tex <- c(
    "1" = 1L, # Clay(heavy) → clay
    "2" = 2L, # Silty clay
    "3" = 1L, # Clay(light) → clay
    "4" = 5L, # Silty clay loam
    "5" = 4L, # Clay loam
    "6" = 10L, # Silt
    "7" = 8L, # Silt loam
    "8" = 3L, # Sandy clay
    "9" = 7L, # Loam
    "10" = 6L, # Sandy clay loam
    "11" = 9L, # Sandy loam
    "12" = 11L, # Loamy sand
    "13" = 12L # Sand
  )

  .derive_dominant_soil <- function(hwsd_attr) {
    hwsd_attr <- hwsd_attr |>
      mutate(
        t_usda_tex_class = .hwsd2_to_lpjml_tex[as.character(t_usda_tex)]
      )
    soils <- hwsd_attr |> filter(!is.na(t_usda_tex_class))
    dom_tex <- soils |>
      summarise(
        tex_share = sum(share, na.rm = TRUE),
        .by = c(mu_global, t_usda_tex_class)
      ) |>
      slice_max(tex_share, n = 1, with_ties = FALSE, by = mu_global) |>
      select(mu_global, t_usda_tex_class)
    ph_data <- soils |>
      inner_join(dom_tex, by = c("mu_global", "t_usda_tex_class")) |>
      slice_max(share, n = 1, with_ties = FALSE, by = mu_global) |>
      select(mu_global, t_ph_h2o)
    # Leave map units with missing pH as NA instead of inventing 7.0
    # (whep#1034, matching R/hwsd_soil.R from whep#1546): missing-pH units
    # drop out of `rcl_ph` so block means average only measured pixels and
    # empty blocks are gap-filled from neighbours.
    dom_tex |>
      left_join(ph_data, by = "mu_global")
  }

  .aggregate_hwsd <- function(hwsd_dir, mu_soils, target_res) {
    hwsd_path <- file.path(hwsd_dir, "hwsd.bil")
    if (!file.exists(hwsd_path)) {
      cli::cli_abort("HWSD raster not found at {hwsd_path}")
    }
    hwsd_rast <- terra::rast(hwsd_path)
    # Rounded and refused-if-not-whole in the package helper, which is covered
    # by the test suite: `as.integer()` truncated a header round trip's residue
    # and aggregated the whole world one block short (whep#1043).
    agg_factor <- whep:::.hwsd_agg_factor(
      target_res,
      terra::res(hwsd_rast)[1]
    )

    # Reclassify mu_global IDs -> texture code and pH directly on the raster,
    # then aggregate spatially. Both ops run in terra's C++ layer.
    ph_soils <- mu_soils[!is.na(mu_soils$t_ph_h2o), , drop = FALSE]
    if (nrow(ph_soils) == 0L) {
      cli::cli_abort("No HWSD map units carry a soil pH value.")
    }
    rcl_tex <- as.matrix(mu_soils[, c("mu_global", "t_usda_tex_class")])
    rcl_ph <- as.matrix(ph_soils[, c("mu_global", "t_ph_h2o")])

    tex_rast <- terra::classify(hwsd_rast, rcl_tex, others = NA)
    ph_rast <- terra::classify(hwsd_rast, rcl_ph, others = NA)

    tex_coarse <- terra::aggregate(
      tex_rast,
      fact = agg_factor,
      fun = "modal",
      na.rm = TRUE
    )
    ph_coarse <- terra::aggregate(
      ph_rast,
      fact = agg_factor,
      fun = "mean",
      na.rm = TRUE
    )

    tex_df <- terra::as.data.frame(tex_coarse, xy = TRUE, na.rm = TRUE)
    ph_df <- terra::as.data.frame(ph_coarse, xy = TRUE, na.rm = TRUE)
    names(tex_df) <- c("lon", "lat", "soil_texture_code")
    names(ph_df) <- c("lon", "lat", "soil_ph")

    dplyr::inner_join(
      tibble::as_tibble(tex_df),
      tibble::as_tibble(ph_df),
      by = c("lon", "lat")
    ) |>
      dplyr::mutate(
        lon = round(lon, 2),
        lat = round(lat, 2),
        soil_texture_code = as.integer(soil_texture_code),
        soil_ph = round(soil_ph, 2)
      )
  }

  .gapfill_soil <- function(soil_grid, country_grid, max_search = 100L) {
    missing <- country_grid |>
      anti_join(soil_grid, by = c("lon", "lat"))
    if (nrow(missing) == 0) {
      return(soil_grid)
    }
    cli::cli_alert_info("Gap-filling {nrow(missing)} soil cells...")
    soil_lookup <- soil_grid |>
      select(lon, lat, soil_texture_code, soil_ph)
    filled <- vector("list", nrow(missing))
    for (i in seq_len(nrow(missing))) {
      m_lon <- missing$lon[i]
      m_lat <- missing$lat[i]
      found <- FALSE
      for (radius in seq_len(max_search)) {
        neighbours <- soil_lookup |>
          filter(
            abs(lon - m_lon) <= radius * 0.5,
            abs(lat - m_lat) <= radius * 0.5
          )
        if (nrow(neighbours) > 0) {
          neighbours <- neighbours |>
            mutate(
              dist = sqrt((lon - m_lon)^2 + (lat - m_lat)^2),
              dist = pmax(dist, 0.01),
              w = 1.0 / dist^2
            )
          dom_tex <- neighbours |>
            summarise(total_w = sum(w), .by = soil_texture_code) |>
            slice_max(total_w, n = 1, with_ties = FALSE)
          ph_val <- neighbours |>
            filter(soil_texture_code == dom_tex$soil_texture_code[1]) |>
            summarise(ph = stats::weighted.mean(soil_ph, w = w)) |>
            pull(ph)
          filled[[i]] <- tibble::tibble(
            lon = m_lon,
            lat = m_lat,
            soil_texture_code = dom_tex$soil_texture_code[1],
            soil_ph = round(ph_val, 2)
          )
          found <- TRUE
          break
        }
      }
      if (!found) {
        filled[[i]] <- tibble::tibble(
          lon = m_lon,
          lat = m_lat,
          soil_texture_code = 0L,
          soil_ph = 7.0
        )
      }
    }
    bind_rows(soil_grid, bind_rows(filled))
  }

  # Execute soil pipeline
  hwsd_attr <- .read_hwsd_attributes_local(hwsd_dir)
  mu_soils <- .derive_dominant_soil(hwsd_attr)
  soil_grid <- .aggregate_hwsd(hwsd_dir, mu_soils, target_res)

  country_grid <- nanoparquet::read_parquet(
    file.path(output_dir, "country_grid.parquet")
  )
  soil_grid <- .gapfill_soil(soil_grid, country_grid)
  soil_grid <- soil_grid |>
    inner_join(country_grid |> select(lon, lat), by = c("lon", "lat"))

  grid <- make_target_grid()
  soil_dt <- coord_to_rowcol(data.table::as.data.table(soil_grid), grid)
  dir.create(
    file.path(lpjml_out_dir, "soil"),
    recursive = TRUE,
    showWarnings = FALSE
  )

  m_soil_type <- new_slice(grid$nlon, grid$nlat, fill = NA_real_)
  m_soil_type[cbind(soil_dt$col, soil_dt$row)] <- as.numeric(
    soil_dt$soil_texture_code
  )
  write_nc_2d(
    file.path(lpjml_out_dir, "soil", "soil_30arcmin_13_types.nc"),
    "soil_type",
    "USDA soil texture class (1-13)",
    "index",
    m_soil_type,
    grid$lon,
    grid$lat,
    prec = "float"
  )

  m_soil_ph <- new_slice(grid$nlon, grid$nlat, fill = NA_real_)
  m_soil_ph[cbind(soil_dt$col, soil_dt$row)] <- as.numeric(soil_dt$soil_ph)
  write_nc_2d(
    file.path(lpjml_out_dir, "soil", "soil_pH_30arcmin.nc"),
    "soil_pH",
    "Top-soil pH",
    "pH",
    m_soil_ph,
    grid$lon,
    grid$lat,
    prec = "float"
  )

  cli::cli_alert_success("Soil inputs complete")
}


# ==== Section 9d: Climate forcing (CRU TS, CO2, wind) =====================

# LPJmL input key -> (CRU variable, the unit string run_lpjml.R declares).
# Keep the units in step with the `input.<x>.unit` entries there: LPJmL uses
# the config-declared unit for its udunits conversion (getvar_netcdf.c takes
# `fromstr` from the config when one is given) and only warns when the file
# attribute differs, so writing the same string avoids a spurious WARNING408.
LPJML_CRU_VARIABLES <- list(
  temp = c(var = "tmp", unit = "celsius"),
  prec = c(var = "pre", unit = "kg/m2/month"),
  cloud = c(var = "cld", unit = "%"),
  wetdays = c(var = "wet", unit = "day")
)

# Derives the LPJmL climate forcing from the raw downloads, writing real
# files into <lpjml_out_dir>/climate. This replaced a block that symlinked
# pre-made files from an out-of-tree directory: the symlinks hardcoded the
# CRU 3.10 names, which end in 2009, so a pipeline re-run could silently
# relink a 2009 forcing under a config expecting a longer one -- the exact
# trap behind issue #340.
prepare_climate_inputs <- function(
  l_files_dir,
  lpjml_out_dir,
  cru_version = NULL,
  grid_path = NULL,
  # Where the raw CRU TS release lives. Defaults to the download_climate()
  # destination; override when the release is already held elsewhere, so a
  # ~18 GB archive does not have to be duplicated into the L_files tree.
  cru_dir = file.path(l_files_dir, "CRU"),
  # Years the run must be forced for; wind is assembled to cover them.
  target_years = 1901:2023
) {
  cli::cli_h2("Section 9d: Climate forcing")

  climate_out <- file.path(lpjml_out_dir, "climate")
  dir.create(climate_out, recursive = TRUE, showWarnings = FALSE)

  release <- .resolve_cru_release(cru_dir, cru_version)
  if (is.null(release)) {
    return(invisible(NULL))
  }
  cli::cli_alert_info(
    "CRU TS {release$version} ({release$first_year}-{release$last_year})"
  )

  written <- lapply(
    names(LPJML_CRU_VARIABLES),
    function(key) {
      .write_cru_variable(
        spec = LPJML_CRU_VARIABLES[[key]],
        cru_dir = cru_dir,
        climate_out = climate_out,
        release = release,
        grid_path = grid_path
      )
    }
  )
  .prepare_co2_input(l_files_dir, climate_out)
  .prepare_wind_input(l_files_dir, climate_out, target_years)
  # Downwelling radiation, needed only by LPJmL 6.x (which dropped the
  # cloudiness option). Warns and continues when the ERA5 artefacts are absent,
  # so a 5.x-only setup still completes.
  .prepare_radiation_inputs(l_files_dir, climate_out, target_years)

  invisible(unlist(written))
}

.resolve_cru_release <- function(cru_dir, version = NULL) {
  pattern <- "^cru_ts(\\d+\\.\\d+)\\.(\\d{4})\\.(\\d{4})\\..*\\.dat\\.nc$"
  found <- if (dir.exists(cru_dir)) {
    grep(pattern, list.files(cru_dir), value = TRUE)
  } else {
    character()
  }
  if (length(found) == 0L) {
    cli::cli_warn(
      "Climate: no CRU TS files in {.path {cru_dir}} — run
       download_all(datasets = \"climate\") first; skipping"
    )
    return(NULL)
  }

  parts <- regmatches(found, regexec(pattern, found))
  versions <- vapply(parts, `[[`, character(1L), 2L)
  keep <- if (is.null(version)) {
    versions == max(versions)
  } else {
    versions == version
  }
  if (!any(keep)) {
    cli::cli_abort("CRU TS {version} not found in {.path {cru_dir}}")
  }
  chosen <- parts[keep][[1L]]

  list(
    version = chosen[[2L]],
    first_year = as.integer(chosen[[3L]]),
    last_year = as.integer(chosen[[4L]])
  )
}

.cru_tag <- function(release) {
  sprintf(
    "cru_ts%s.%d.%d",
    release$version,
    release$first_year,
    release$last_year
  )
}

# Writes one CRU variable as an LPJmL forcing file: keeps only the forcing
# field (CRU also ships stn/mae/maea diagnostics LPJmL never reads, which are
# most of the file), stamps the declared unit, and fills the handful of grid
# cells CRU's land mask misses.
#
# Left uncompressed and contiguous like the CRU 3.10 files it replaces: LPJmL
# runs under MPI with each task reading its own cells, so chunking would make
# every task inflate whole chunks to reach them.
.write_cru_variable <- function(
  spec,
  cru_dir,
  climate_out,
  release,
  grid_path
) {
  variable <- spec[["var"]]
  tag <- .cru_tag(release)
  src <- file.path(cru_dir, paste0(tag, ".", variable, ".dat.nc"))
  if (!file.exists(src)) {
    cli::cli_warn("Climate: {basename(src)} missing — skipping {variable}")
    return(NULL)
  }
  dst <- file.path(climate_out, paste0(tag, ".", variable, ".dat.nc"))

  .run_nc_tool(
    "ncks",
    c(
      "-O",
      "-v",
      paste(variable, "lon", "lat", "time", sep = ","),
      shQuote(src),
      shQuote(dst)
    )
  )
  .run_nc_tool(
    "ncatted",
    c(
      "-O",
      "-a",
      paste0("units,", variable, ",o,c,", shQuote(spec[["unit"]])),
      shQuote(dst)
    )
  )
  .verify_cru_steps(dst, release)
  if (!is.null(grid_path)) {
    .fill_cru_grid_gaps(dst, grid_path)
  }
  cli::cli_alert_success("Climate: {basename(dst)}")

  dst
}

.run_nc_tool <- function(tool, args) {
  if (!nzchar(Sys.which(tool))) {
    cli::cli_abort("{tool} not found on PATH; install NCO (`apt install nco`).")
  }
  status <- system2(tool, args)
  if (status != 0L) {
    cli::cli_abort("{tool} failed with status {status}")
  }

  invisible(TRUE)
}

.verify_cru_steps <- function(path, release) {
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  expected <- 12L * (release$last_year - release$first_year + 1L)
  if (nc$dim$time$len != expected) {
    cli::cli_abort(
      "{basename(path)} has {nc$dim$time$len} monthly steps, expected
       {expected} for {release$first_year}-{release$last_year}."
    )
  }

  invisible(TRUE)
}

# CRU's land mask does not quite cover LPJmL's grid: ~20 of 58795 cells --
# Arctic and small islands, plus lake cells such as Ladoga and the IJsselmeer
# -- carry no CRU value, and LPJmL aborts on the first of them with
#   ERROR423: Missing value for cell=... at month 1
# The CRU 3.10 files dodged this by being filled globally with ocean set to 0;
# 0 degrees C over land is wrong, so borrow the nearest valid CRU cell. The
# mask is time-invariant, so one donor lookup serves the whole series.
.fill_cru_grid_gaps <- function(path, grid_path) {
  cells <- .read_grid_cells(grid_path)
  nc <- ncdf4::nc_open(path, write = TRUE)
  on.exit(ncdf4::nc_close(nc), add = TRUE)

  variable <- setdiff(names(nc$var), c("lon", "lat", "time"))[[1L]]
  lon <- as.vector(ncdf4::ncvar_get(nc, "lon"))
  lat <- as.vector(ncdf4::ncvar_get(nc, "lat"))
  mask <- ncdf4::ncvar_get(
    nc,
    variable,
    start = c(1, 1, 1),
    count = c(-1, -1, 1)
  )

  i <- match(round(cells$lon, 2L), round(lon, 2L))
  j <- match(round(cells$lat, 2L), round(lat, 2L))
  if (anyNA(i) || anyNA(j)) {
    cli::cli_abort("LPJmL grid has cells outside the CRU lon/lat axes.")
  }
  gaps <- which(!is.finite(mask[cbind(i, j)]))
  if (length(gaps) == 0L) {
    return(invisible(0L))
  }

  valid <- which(is.finite(mask), arr.ind = TRUE)
  n_steps <- nc$dim$time$len
  for (k in gaps) {
    d <- haver_m(
      cells$lon[[k]],
      cells$lat[[k]],
      lon[valid[, 1L]],
      lat[valid[, 2L]]
    )
    donor <- valid[which.min(d), ]
    series <- ncdf4::ncvar_get(
      nc,
      variable,
      start = c(donor[[1L]], donor[[2L]], 1),
      count = c(1, 1, n_steps)
    )
    ncdf4::ncvar_put(
      nc,
      variable,
      series,
      start = c(i[[k]], j[[k]], 1),
      count = c(1, 1, n_steps)
    )
  }
  cli::cli_alert_info(
    "Climate: filled {length(gaps)} grid cell(s) in {basename(path)}"
  )

  invisible(length(gaps))
}

.read_grid_cells <- function(grid_path) {
  nc <- ncdf4::nc_open(grid_path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  coord <- ncdf4::ncvar_get(nc, "coord")
  lon <- as.vector(ncdf4::ncvar_get(nc, "longitude"))
  lat <- as.vector(ncdf4::ncvar_get(nc, "latitude"))
  idx <- which(is.finite(coord), arr.ind = TRUE)

  list(lon = lon[idx[, 1L]], lat = lat[idx[, 2L]])
}

# Extends LPJmL's historical CO2 series with NOAA's global annual means. The
# two are different products -- they differ by a few tenths of a ppm in the
# overlap -- so the NOAA tail is offset-corrected onto the existing series
# rather than concatenated raw, keeping the joint continuous.
.prepare_co2_input <- function(l_files_dir, climate_out, overlap_years = 5L) {
  noaa_path <- file.path(l_files_dir, "CO2", "co2_annmean_gl.txt")
  base_path <- .find_base_co2(climate_out, l_files_dir)
  if (is.null(base_path) || !file.exists(noaa_path)) {
    cli::cli_warn("CO2: base series or NOAA file missing — skipping")
    return(invisible(NULL))
  }

  existing <- utils::read.table(base_path, col.names = c("year", "ppm"))
  noaa <- utils::read.table(
    noaa_path,
    comment.char = "#",
    col.names = c("year", "ppm", "unc")
  )
  overlap <- merge(existing, noaa, by = "year", suffixes = c("_base", "_noaa"))
  if (nrow(overlap) < overlap_years) {
    cli::cli_warn("CO2: only {nrow(overlap)} overlapping years — skipping")
    return(invisible(NULL))
  }
  overlap <- utils::tail(overlap[order(overlap$year), ], overlap_years)
  offset <- mean(overlap$ppm_base - overlap$ppm_noaa)

  tail_rows <- noaa[noaa$year > max(existing$year), c("year", "ppm")]
  tail_rows$ppm <- round(tail_rows$ppm + offset, 2L)
  extended <- rbind(existing, tail_rows)
  out_path <- file.path(
    climate_out,
    sprintf(
      "historical_CO2_annual_%d_%d.txt",
      min(extended$year),
      max(extended$year)
    )
  )
  utils::write.table(
    extended,
    out_path,
    sep = "\t",
    row.names = FALSE,
    col.names = FALSE,
    quote = FALSE
  )
  cli::cli_alert_success(
    "CO2: {basename(out_path)} (NOAA tail offset {round(offset, 3)} ppm)"
  )

  invisible(out_path)
}

# Picks the shortest-running historical series as the base to extend, so a
# re-run finds the original rather than a previously extended output. A
# path-length heuristic would tie between e.g. _1765_2018 and _1765_2025.
.find_base_co2 <- function(climate_out, l_files_dir) {
  pattern <- "^historical_CO2_annual_(\\d{4})_(\\d{4})\\.txt$"
  candidates <- c(
    list.files(
      file.path(l_files_dir, "CO2"),
      pattern = pattern,
      full.names = TRUE
    ),
    list.files(climate_out, pattern = pattern, full.names = TRUE)
  )
  if (length(candidates) == 0L) {
    return(NULL)
  }
  last_year <- as.integer(sub(pattern, "\\2", basename(candidates)))

  candidates[[which.min(last_year)]]
}

# Reports the last year each prepared forcing supports, so a run's end year
# can be set to a year that is actually forced. This is the check whose
# absence let the global_1901-2018 run be configured nine years past the end
# of its climate (issue #340); the years come from the filenames, which is
# what LPJmL itself keys the coverage warning off.
report_forcing_end_years <- function(climate_dir, used = NULL) {
  files <- if (is.null(used)) {
    list.files(
      climate_dir,
      pattern = "\\.(nc|nc4|txt)$",
      full.names = TRUE
    )
  } else {
    file.path(climate_dir, basename(used))
  }
  files <- files[file.exists(files)]
  if (length(files) == 0L) {
    cli::cli_warn("No forcing files in {.path {climate_dir}}")
    return(invisible(NULL))
  }
  # Without `used`, this lists every file present -- including superseded ones
  # a config no longer names -- so the ceiling reported below would be
  # whatever the oldest leftover happens to be. Pass the names the run
  # actually uses to get a ceiling that applies to that run.
  if (is.null(used)) {
    cli::cli_alert_warning(
      "Listing every file present; pass `used =` the run's forcing names for
       the ceiling that actually applies to it."
    )
  }

  ends <- vapply(files, .forcing_last_year, numeric(1L))
  ends <- sort(ends[is.finite(ends)])
  if (length(ends) == 0L) {
    cli::cli_warn("No forcing file names carried a year range")
    return(invisible(NULL))
  }

  cli::cli_h3("Forcing end years (earliest first)")
  for (nm in names(ends)) {
    cli::cli_li("{basename(nm)}: {ends[[nm]]}")
  }
  cli::cli_alert_info(
    "Binding forcing: {basename(names(ends)[[1L]])} — a run cannot pass
     {ends[[1L]]}."
  )

  invisible(ends)
}

# CO2 is a plain year/ppm table, so its coverage is read from the data; the
# raster forcings carry their range in the filename.
.forcing_last_year <- function(path) {
  if (grepl("\\.txt$", path)) {
    return(tryCatch(
      max(utils::read.table(path)[[1L]]),
      error = function(e) NA_real_
    ))
  }
  found <- regmatches(
    basename(path),
    regexec("(\\d{4})[._-](\\d{4})", basename(path))
  )[[1L]]
  if (length(found) < 3L) {
    return(NA_real_)
  }

  as.numeric(found[[3L]])
}

# Assembles the LPJmL monthly wind forcing from the two pinned artefacts that
# download_climate() places under <l_files_dir>/wind: the ISIMIP 1901-2019
# monthly base and the ERA5 monthly means. Both are pinned for cost, not
# because the code is lost: rebuilding the base streams ~34 GB of ISIMIP daily
# files (inst/scripts/fetch_isimip_wind.sh) and the ERA5 means ~85 GB
# (fetch_era5_wind.py).
#
# Wind is a *hard* LPJmL input: readclimate() aborts on a year outside the
# file range rather than holding the last year constant, so a short wind file
# caps the run. It was the last forcing standing short of 2023 (issue #340).
.prepare_wind_input <- function(l_files_dir, climate_out, target_years) {
  existing <- list.files(climate_out, pattern = "^wind_.*\\.nc$")
  if (length(existing) > 0L) {
    last_yrs <- vapply(
      file.path(climate_out, existing),
      .forcing_last_year,
      numeric(1L)
    )
    valid <- is.finite(last_yrs)
    if (any(valid)) {
      best_idx <- which(valid)[order(last_yrs[valid], decreasing = TRUE)][[1L]]
      best <- existing[[best_idx]]
      if (last_yrs[[best_idx]] >= max(target_years)) {
        cli::cli_alert_success("Wind: {best}")
        return(invisible(file.path(climate_out, best)))
      }
    }
  }

  wind_dir <- file.path(l_files_dir, "wind")
  base <- list.files(
    wind_dir,
    pattern = "^wind_gswp3.*\\.nc$",
    full.names = TRUE
  )
  era5 <- list.files(
    wind_dir,
    pattern = "^era5_wind.*\\.nc$",
    full.names = TRUE
  )
  if (length(base) == 0L || length(era5) == 0L) {
    cli::cli_warn(
      "Wind: need both pinned artefacts in {.path {wind_dir}} — run
       download_all(datasets = \"climate\") first. LPJmL aborts without wind."
    )
    return(invisible(NULL))
  }

  base <- base[[1L]]
  base_last <- .forcing_last_year(base)
  if (!is.finite(base_last)) {
    cli::cli_abort("Cannot parse year span from wind base {.file {base}}.")
  }
  if (max(target_years) <= base_last) {
    out_path <- file.path(climate_out, basename(base))
    if (!file.exists(out_path)) {
      if (!file.copy(base, out_path, overwrite = FALSE)) {
        cli::cli_abort("Failed to copy wind base to {.path {out_path}}.")
      }
    }
    cli::cli_alert_success("Wind: {basename(out_path)} (covers target years)")
    return(invisible(out_path))
  }
  out_path <- file.path(
    climate_out,
    sprintf("wind_gswp3-w5e5_era5_1901_%d_monthly.nc", max(target_years))
  )
  tail_path <- tempfile(fileext = ".nc")
  on.exit(if (file.exists(tail_path)) unlink(tail_path), add = TRUE)

  cli::cli_alert("Wind: bias-correcting ERA5 onto {basename(base)}...")
  extend_lpjml_wind(
    era5_path = era5[[1L]],
    wind_path = base,
    out_path = tail_path,
    target_years = seq.int(as.integer(base_last) + 1L, max(target_years))
  )
  # cdo, not ncks: mergetime reconciles the two time axes.
  .run_nc_tool(
    "cdo",
    c(
      "-s",
      "-O",
      "mergetime",
      shQuote(base),
      shQuote(tail_path),
      shQuote(out_path)
    )
  )
  .verify_wind_coverage(out_path, target_years)
  cli::cli_alert_success("Wind: {basename(out_path)}")

  invisible(out_path)
}

.verify_wind_coverage <- function(path, target_years) {
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  expected <- 12L * (max(target_years) - 1901L + 1L)
  if (nc$dim$time$len != expected) {
    cli::cli_abort(
      "{basename(path)} has {nc$dim$time$len} monthly steps, expected
       {expected} for 1901-{max(target_years)}."
    )
  }

  invisible(TRUE)
}

extend_lpjml_wind <- function(
  era5_path,
  wind_path,
  out_path,
  overlap_years = 2017:2019,
  target_years = 2020:2023,
  wind_first_year = 1901
) {
  .require_cdo()
  regridded <- .remap_era5_to_lpjml(era5_path)
  on.exit(unlink(regridded), add = TRUE)

  era5 <- .read_monthly_wind(regridded, "wind")
  isimip <- .read_monthly_wind(wind_path, "wind")
  factors <- .wind_bias_factors(era5, isimip, overlap_years, wind_first_year)

  corrected <- .apply_wind_factors(
    era5,
    factors,
    target_years,
    era5_first_year = min(overlap_years)
  )
  .write_wind_tail(corrected, regridded, target_years, out_path)
  .verify_wind_splice(era5, isimip, factors, overlap_years, wind_first_year)

  invisible(out_path)
}

# ---- private helpers --------------------------------------------------

.require_cdo <- function() {
  if (!nzchar(Sys.which("cdo"))) {
    stop("CDO not found on PATH. Install CDO (e.g. `apt install cdo`).")
  }
  invisible(TRUE)
}

# ERA5 cell centres start at 90N/0E; the LPJmL grid starts at 89.75N/-179.75E.
# Conservative remapping handles both the half-cell offset and the 0-360 to
# -180-180 rotation; a nearest-neighbour or plain 2x2 mean would not.
.remap_era5_to_lpjml <- function(era5_path) {
  grid_file <- tempfile(fileext = ".txt")
  writeLines(
    c(
      "gridtype = lonlat",
      "xsize    = 720",
      "ysize    = 360",
      "xfirst   = -179.75",
      "xinc     = 0.5",
      "yfirst   = 89.75",
      "yinc     = -0.5"
    ),
    grid_file
  )
  on.exit(unlink(grid_file), add = TRUE)

  out <- tempfile(fileext = ".nc")
  .run_nc_tool(
    "cdo",
    c(
      "-s",
      "-O",
      paste0("remapcon,", shQuote(grid_file)),
      shQuote(era5_path),
      shQuote(out)
    )
  )

  out
}

.read_coord <- function(nc, candidates) {
  found <- intersect(candidates, c(names(nc$var), names(nc$dim)))
  if (length(found) == 0L) {
    stop(
      "None of ",
      paste(candidates, collapse = "/"),
      " found in ",
      basename(nc$filename)
    )
  }

  ncdf4::ncvar_get(nc, found[[1L]])
}

.read_monthly_wind <- function(path, variable) {
  nc <- ncdf4::nc_open(path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  ncdf4::ncvar_get(nc, variable)
}

# One multiplicative factor per cell and calendar month, so the corrected
# ERA5 reproduces the ISIMIP seasonal cycle and spatial pattern.
.wind_bias_factors <- function(era5, isimip, overlap_years, wind_first_year) {
  era5_first <- min(overlap_years)
  months <- seq_len(12L)
  factors <- vapply(
    months,
    function(m) {
      e <- .month_mean(era5, overlap_years, m, era5_first)
      i <- .month_mean(isimip, overlap_years, m, wind_first_year)
      # Guard near-calm cells: a ratio against ~0 wind is meaningless.
      ratio <- ifelse(e > 0.05, i / e, 1)
      ratio[!is.finite(ratio)] <- 1
      ratio
    },
    matrix(0, nrow = dim(era5)[[1L]], ncol = dim(era5)[[2L]])
  )
  dim(factors) <- c(dim(era5)[[1L]], dim(era5)[[2L]], 12L)

  factors
}

.month_mean <- function(cube, years, month, first_year) {
  steps <- (years - first_year) * 12L + month
  slices <- lapply(steps, function(s) cube[,, s])
  Reduce(`+`, slices) / length(slices)
}

.apply_wind_factors <- function(era5, factors, target_years, era5_first_year) {
  slices <- lapply(
    target_years,
    function(y) {
      lapply(
        seq_len(12L),
        function(m) era5[,, (y - era5_first_year) * 12L + m] * factors[,, m]
      )
    }
  )
  out <- array(
    unlist(slices, use.names = FALSE),
    dim = c(dim(era5)[[1L]], dim(era5)[[2L]], 12L * length(target_years))
  )

  out
}

# Writes the corrected tail with the coordinate layout of the regridded ERA5
# file, so `cdo mergetime` can splice it onto the existing wind series.
.write_wind_tail <- function(tail_cube, template_path, target_years, out_path) {
  .write_climate_tail(
    tail_cube,
    template_path,
    target_years,
    out_path,
    "wind",
    "m/s"
  )
}

# Shared by the wind and radiation ERA5 tails: same grid, same time stamping,
# only the variable name and unit differ.
.write_climate_tail <- function(
  tail_cube,
  template_path,
  target_years,
  out_path,
  variable,
  units
) {
  template <- ncdf4::nc_open(template_path)
  on.exit(ncdf4::nc_close(template), add = TRUE)
  # cdo writes lon/lat; the ERA5 fetch writes longitude/latitude.
  lon <- .read_coord(template, c("longitude", "lon"))
  lat <- .read_coord(template, c("latitude", "lat"))

  months <- expand.grid(month = seq_len(12L), year = target_years)
  stamps <- as.numeric(
    as.Date(sprintf("%d-%02d-15", months$year, months$month)) -
      as.Date("1900-01-01")
  )

  dim_lon <- ncdf4::ncdim_def("longitude", "degrees_east", lon)
  dim_lat <- ncdf4::ncdim_def("latitude", "degrees_north", lat)
  dim_time <- ncdf4::ncdim_def("time", "days since 1900-01-01", stamps)
  var_def <- ncdf4::ncvar_def(
    variable,
    units,
    list(dim_lon, dim_lat, dim_time),
    missval = -1.175494e38,
    prec = "float"
  )

  nc <- ncdf4::nc_create(out_path, var_def)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  ncdf4::ncvar_put(nc, var_def, .clamp_non_negative(tail_cube, variable))

  invisible(out_path)
}

# Every variable written through .write_climate_tail() is a non-negative
# physical quantity (wind speed, downwelling shortwave, downwelling longwave),
# so a negative value can only be numerical noise.
#
# It does occur. The remap onto the LPJmL grid interpolates, and interpolation
# overshoots where the field has a sharp gradient -- for shortwave that is the
# polar-night terminator, where the true flux is exactly zero. The overshoot is
# ~1e-5 W/m2, symmetric about zero, and physically nothing; the 1901-2019
# ISIMIP base contains no negatives at all, so it is introduced purely by the
# ERA5 tail we build here.
#
# Left unclamped it is still not harmless: LPJmL's SAFE build rejects negative
# shortwave for every affected cell-day (update_daily_cell.c) without clamping
# it, which produced 138k ERROR038 lines and a 12 MB error log on the
# 1901-2023 run -- enough to bury a real error. Clamped here rather than in the
# model because the input is what is wrong.
#
# The count is reported rather than silently applied: a large count, or a
# magnitude that is not round-off, would mean something else is broken.
.clamp_non_negative <- function(cube, variable) {
  negative <- !is.na(cube) & cube < 0
  count <- sum(negative)
  if (count == 0L) {
    return(cube)
  }
  cli::cli_alert_info(
    "{variable}: clamping {count} negative value{?s} to zero
     (most negative {signif(min(cube[negative]), 3)})."
  )
  cube[negative] <- 0
  cube
}

# Extend one ISIMIP radiation series (rsds or rlds) to `target_years` with a
# bias-corrected ERA5 tail.
#
# Why: LPJmL 6.x cannot use CRU cloudiness and must read downwelling shortwave
# and longwave, but the ISIMIP obsclim products supplying those end in 2019
# (W5E5 ends there; the v1.1-v1.3 releases are corrections, not extensions).
# That makes radiation the forcing that caps a 6.x run at 2019, exactly as wind
# capped 5.9.7 at 2019 before its own ERA5 tail (issue #340).
#
# The correction is multiplicative per cell and calendar month, fitted on the
# overlap, identical in form to extend_lpjml_wind(). A multiplicative factor
# cannot itself drive a non-negative flux below zero, but the remap onto the
# LPJmL grid can: see .clamp_non_negative(), which is why the tail is clamped
# on the way out.
extend_lpjml_radiation <- function(
  era5_path,
  isimip_path,
  out_path,
  variable,
  overlap_years = 2017:2019,
  target_years = 2020:2023,
  isimip_first_year = 1901
) {
  .require_cdo()
  regridded <- .remap_era5_to_lpjml(era5_path)
  on.exit(unlink(regridded), add = TRUE)

  era5 <- .read_monthly_wind(regridded, variable)
  isimip <- .read_monthly_wind(isimip_path, variable)
  factors <- .wind_bias_factors(era5, isimip, overlap_years, isimip_first_year)

  corrected <- .apply_wind_factors(
    era5,
    factors,
    target_years,
    era5_first_year = min(overlap_years)
  )
  .write_climate_tail(
    corrected,
    regridded,
    target_years,
    out_path,
    variable,
    "W m-2"
  )
  .verify_wind_splice(
    era5,
    isimip,
    factors,
    overlap_years,
    isimip_first_year,
    units = "W m-2"
  )

  invisible(out_path)
}

# Assemble the 6.x radiation forcing: ISIMIP head + bias-corrected ERA5 tail,
# for both downwelling shortwave and longwave.
#
# Mirrors .prepare_wind_input(): skip when an existing file already reaches the
# target years, otherwise splice and merge. Absent ERA5 artefacts are a warning
# rather than an error, since a 5.x run does not read these at all.
.prepare_radiation_inputs <- function(l_files_dir, climate_out, target_years) {
  written <- character(0)
  tail_paths <- character(0)
  on.exit(
    for (tp in tail_paths) {
      if (file.exists(tp)) unlink(tp)
    },
    add = TRUE
  )
  for (variable in c("rsds", "rlds")) {
    out_path <- file.path(
      climate_out,
      sprintf(
        "%s_gswp3-w5e5_era5_1901_%d_monthly.nc",
        variable,
        max(target_years)
      )
    )
    out_last <- if (file.exists(out_path)) {
      .forcing_last_year(out_path)
    } else {
      NA_real_
    }
    if (is.finite(out_last) && out_last >= max(target_years)) {
      cli::cli_alert_success("Radiation: {basename(out_path)}")
      written <- c(written, out_path)
      next
    }
    rad_dir <- file.path(l_files_dir, "radiation")
    base <- list.files(
      rad_dir,
      pattern = sprintf("^%s_gswp3.*\\.nc$", variable),
      full.names = TRUE
    )
    era5 <- list.files(
      rad_dir,
      pattern = sprintf("^era5_%s.*\\.nc$", variable),
      full.names = TRUE
    )
    if (length(base) == 0L || length(era5) == 0L) {
      cli::cli_warn(
        "Radiation {variable}: need both pinned artefacts in
         {.path {rad_dir}} — run download_all(datasets = \"climate\") first.
         Required only for LPJmL 6.x."
      )
      next
    }
    base <- base[[1L]]
    base_last <- .forcing_last_year(base)
    if (!is.finite(base_last)) {
      cli::cli_abort(
        "Cannot parse year span from radiation base {.file {base}}."
      )
    }
    if (max(target_years) <= base_last) {
      base_out <- file.path(climate_out, basename(base))
      if (!file.exists(base_out)) {
        if (!file.copy(base, base_out, overwrite = FALSE)) {
          cli::cli_abort("Failed to copy radiation base to {.path {base_out}}.")
        }
      }
      cli::cli_alert_success(
        "Radiation: {basename(base_out)} (covers target years)"
      )
      written <- c(written, base_out)
      next
    }
    tail_path <- tempfile(fileext = ".nc")
    tail_paths <- c(tail_paths, tail_path)

    cli::cli_alert("Radiation: splicing ERA5 onto {basename(base)}...")
    extend_lpjml_radiation(
      era5_path = era5[[1L]],
      isimip_path = base,
      out_path = tail_path,
      variable = variable,
      target_years = seq.int(as.integer(base_last) + 1L, max(target_years))
    )
    # cdo, not ncks: mergetime reconciles the two time axes.
    .run_nc_tool(
      "cdo",
      c(
        "-s",
        "-O",
        "mergetime",
        shQuote(base),
        shQuote(tail_path),
        shQuote(out_path)
      )
    )
    cli::cli_alert_success("Radiation: wrote {basename(out_path)}")
    written <- c(written, out_path)
  }
  invisible(if (length(written)) written else NULL)
}

# By construction the corrected ERA5 must reproduce the ISIMIP overlap mean.
# Checking it catches a mis-rotated longitude axis or a bad remap, which a
# global mean alone would hide.
.verify_wind_splice <- function(
  era5,
  isimip,
  factors,
  overlap_years,
  wind_first_year,
  units = "m/s"
) {
  era5_first <- min(overlap_years)
  errors <- vapply(
    seq_len(12L),
    function(m) {
      e <- .month_mean(era5, overlap_years, m, era5_first) * factors[,, m]
      i <- .month_mean(isimip, overlap_years, m, wind_first_year)
      max(abs(e - i), na.rm = TRUE)
    },
    numeric(1L)
  )

  raw_corr <- stats::cor(
    as.vector(.month_mean(era5, overlap_years, 7L, era5_first)),
    as.vector(.month_mean(isimip, overlap_years, 7L, wind_first_year)),
    use = "complete.obs"
  )
  message(
    "Overlap check: max |corrected ERA5 - ISIMIP| = ",
    signif(max(errors), 3L),
    " ",
    units,
    "; raw July spatial correlation = ",
    round(raw_corr, 4L)
  )
  if (raw_corr < 0.8) {
    stop(
      "Regridded ERA5 correlates only ",
      round(raw_corr, 3L),
      " with ISIMIP wind; the grids are probably misaligned (check the ",
      "0-360 vs -180-180 longitude convention)."
    )
  }

  invisible(TRUE)
}

# ==== Section 9c: Population density (LPJmL popdens) ======================

# Converts the ISIMIP3a gridded population product into the population
# density field LPJmL's fire module reads for human ignition, replacing the
# stock `popdens_HYDE3_1901_2011_bi.clm` and extending 2011 -> 2021.
#
# popdens is a *clamped* LPJmL input: it warns (WARNING024) and holds the
# last year constant rather than aborting, so a short file never blocks a run
# -- it just silently freezes ignition pressure at 2011 population.
#
# The conversion is the point: ISIMIP publishes people *per cell*
# (`units = "1"`), while src/spitfire/popdens.c opens the input expecting
# "km-2". A constant cell area would be badly wrong, since a 0.5 degree cell
# shrinks from ~3090 km2 at the equator to ~15 km2 at 84 N, so area comes
# from cell_area_ha_by_lat() per latitude band.
prepare_popdens_input <- function(
  l_files_dir,
  lpjml_out_dir,
  pop_file = "population_histsoc_30arcmin_annual_1901_2021.nc",
  variable = "total-population"
) {
  cli::cli_h2("Section 9c: Population density")

  pop_path <- file.path(l_files_dir, "ISIMIP", "pop", pop_file)
  if (!file.exists(pop_path)) {
    cli::cli_warn(
      "Population: {.path {pop_path}} not found — skipping (LPJmL will fall
       back to whatever popdens the config names)"
    )
    return(invisible(NULL))
  }

  grid <- make_target_grid()
  nc <- ncdf4::nc_open(pop_path)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  # ncvar_get returns 1-D arrays for coordinates; the dim attribute makes the
  # later arithmetic non-conformable, so drop it.
  src_lon <- as.vector(ncdf4::ncvar_get(nc, "lon"))
  src_lat <- as.vector(ncdf4::ncvar_get(nc, "lat"))
  counts <- ncdf4::ncvar_get(nc, variable)
  years <- .popdens_years(nc)

  lon_idx <- match(sprintf("%.2f", src_lon), grid$lon_key)
  lat_idx <- match(sprintf("%.2f", src_lat), grid$lat_key)
  if (all(is.na(lon_idx)) || all(is.na(lat_idx))) {
    cli::cli_abort("Population grid does not align with the WHEP target grid.")
  }

  # cell_area_ha_by_lat() is in hectares; 1 km2 = 100 ha.
  area_km2 <- cell_area_ha_by_lat(grid$lat) / 100
  density <- .popdens_to_target(counts, lon_idx, lat_idx, area_km2, grid)
  .check_popdens_totals(counts, density, area_km2, years)

  out_path <- file.path(
    lpjml_out_dir,
    "socioeconomic",
    sprintf("popdens_isimip3a_%d_%d.nc", min(years), max(years))
  )
  .write_popdens_nc(density, grid, years, out_path)
  cli::cli_alert_success("Population: {basename(out_path)}")

  invisible(out_path)
}

.popdens_years <- function(nc) {
  time <- ncdf4::ncvar_get(nc, "time")
  units <- ncdf4::ncatt_get(nc, "time", "units")$value
  origin <- as.Date(substr(sub("^days since ", "", units), 1L, 10L))
  if (is.na(origin)) {
    cli::cli_abort("Cannot parse the population time axis: {units}")
  }

  as.integer(format(origin + time, "%Y"))
}

# Ocean and no-data cells become 0 people/km2 rather than NA: LPJmL aborts on
# a missing value at any cell of its grid (ERROR423), and zero population is
# physically meaningful, unlike a zero-filled temperature would be.
.popdens_to_target <- function(counts, lon_idx, lat_idx, area_km2, grid) {
  counts[!is.finite(counts)] <- 0
  keep_lon <- !is.na(lon_idx)
  keep_lat <- !is.na(lat_idx)
  out <- array(0, dim = c(grid$nlon, grid$nlat, dim(counts)[[3L]]))
  out[lon_idx[keep_lon], lat_idx[keep_lat], ] <-
    counts[keep_lon, keep_lat, , drop = FALSE]

  sweep(out, 2L, area_km2, FUN = "/")
}

# Densities must carry the same people the counts did, over the cells the
# target grid keeps. This catches an area vector applied along the wrong axis,
# which per-cell spot checks miss because the values stay plausible.
.check_popdens_totals <- function(counts, density, area_km2, years) {
  last <- length(years)
  recovered <- sum(sweep(density[,, last], 2L, area_km2, FUN = "*"))
  counts[!is.finite(counts)] <- 0
  published <- sum(counts[,, last])
  if (recovered > published * 1.000001) {
    cli::cli_abort(
      "Population density integrates to more people than published for
       {years[[last]]} ({signif(recovered / 1e9, 4)} vs
       {signif(published / 1e9, 4)} bn)."
    )
  }

  cli::cli_alert_info(
    "Population {years[[last]]}: {signif(recovered / 1e9, 4)} bn on the target
     grid of {signif(published / 1e9, 4)} bn published"
  )

  invisible(TRUE)
}

.write_popdens_nc <- function(density, grid, years, out_path) {
  dlon <- ncdim_def("longitude", "degrees_east", vals = grid$lon)
  dlat <- ncdim_def("latitude", "degrees_north", vals = grid$lat)
  dtime <- ncdim_def(
    "time",
    "days since 1901-01-01",
    vals = as.numeric(as.Date(paste0(years, "-01-01")) - as.Date("1901-01-01"))
  )
  # "km-2" matches both src/spitfire/popdens.c and the
  # `input.popdens.unit` declared in run_lpjml.R, so no udunits conversion
  # is applied.
  v <- ncvar_def(
    "popdens",
    "km-2",
    dim = list(dlon, dlat, dtime),
    longname = "population density",
    prec = "float",
    compression = 1
  )

  nc <- nc_create(out_path, vars = list(v), force_v4 = TRUE)
  on.exit(nc_close(nc), add = TRUE)
  ncvar_put(nc, v, density)
  ncatt_put(nc, 0, "Conventions", "CF-1.8")
  ncatt_put(nc, 0, "created_by", "WHEP prepare_spatialize_all.R")
  ncatt_put(nc, 0, "created_date", as.character(Sys.time()))
  ncatt_put(
    nc,
    0,
    "source",
    "ISIMIP3a population_histsoc_30arcmin, converted to people per km2"
  )

  invisible(out_path)
}

# ==== Section 10a: Write static LPJmL inputs to NetCDF ====================

write_lpjml_static_inputs <- function(
  input_dir,
  lpjml_out_dir,
  drainage_dt = NULL,
  export_years = NULL
) {
  cli::cli_h2("Section 10a: Write static LPJmL inputs to NetCDF")

  lpjml_dirs <- c(
    "climate",
    "gadm",
    "lakes_rivers",
    "landuse",
    "nitrogen",
    "river_routing",
    "socioeconomic",
    "soil"
  )
  for (d in lpjml_dirs) {
    dir.create(
      file.path(lpjml_out_dir, d),
      recursive = TRUE,
      showWarnings = FALSE
    )
  }

  grid <- make_target_grid()
  nlon_g <- grid$nlon
  nlat_g <- grid$nlat

  ddm_dlon <- c(0, 0.5, 0.5, 0, -0.5, -0.5, -0.5, 0, 0.5)
  ddm_dlat <- c(0, 0, -0.5, -0.5, -0.5, 0, 0.5, 0.5, 0.5)
  search_radius_m <- 75000

  # ---- 1) GADM-like static grids ------------------------------------------
  country_grid_file <- file.path(input_dir, "country_grid.parquet")
  if (file.exists(country_grid_file)) {
    cli::cli_alert_info("GADM: writing countrycode / coord / landfrac")
    cg <- data.table::as.data.table(
      nanoparquet::read_parquet(country_grid_file)
    )
    cg <- coord_to_rowcol(cg, grid)

    cow_path <- system.file("extdata", "cow_to_lpjml.csv", package = "whep")
    cow_lpjml <- data.table::as.data.table(read.csv(cow_path))
    cg <- cow_lpjml[cg, on = "area_code"]
    n_unmatched <- sum(is.na(cg$lpjml_code))
    if (n_unmatched > 0L) {
      cli::cli_warn(
        "{n_unmatched} cells with area_code not in cow_to_lpjml.csv (set to 0)"
      )
    }
    cg_matched <- cg[!is.na(cg$lpjml_code), ]

    m_country <- new_slice(grid$nlon, grid$nlat, fill = 0L)
    m_country[cbind(cg_matched$col, cg_matched$row)] <- cg_matched$lpjml_code
    write_nc_2d(
      file.path(lpjml_out_dir, "gadm", "cow_gadm_30arcmin.nc"),
      "countrycode",
      "LPJmL country index (per managepar.h) mapped to grid",
      "index",
      m_country,
      grid$lon,
      grid$lat,
      prec = "integer",
      missval = -9999L
    )

    m_coord <- new_slice(grid$nlon, grid$nlat, fill = -9999L)
    ord <- order(cg$row, cg$col)
    m_coord[cbind(cg$col[ord], cg$row[ord])] <- seq_len(nrow(cg)) - 1L
    write_nc_2d(
      file.path(lpjml_out_dir, "gadm", "grid_gadm_30arcmin.nc"),
      "coord",
      "Land-cell index on LPJmL grid",
      "index",
      m_coord,
      grid$lon,
      grid$lat,
      prec = "integer",
      missval = -9999L
    )

    m_landfrac <- new_slice(grid$nlon, grid$nlat, fill = 0)
    m_landfrac[cbind(cg$col, cg$row)] <- 1
    write_nc_2d(
      file.path(lpjml_out_dir, "gadm", "landfrac_gadm_30arcmin.nc"),
      "landfrac",
      "Land fraction (binary from country grid)",
      "1",
      m_landfrac,
      grid$lon,
      grid$lat,
      prec = "float"
    )
    cli::cli_alert_success("GADM: done")
  } else {
    cli::cli_warn("GADM: {.path {country_grid_file}} not found — skipping")
  }

  # ---- 3) Drainage routing ------------------------------------------------
  if (!is.null(drainage_dt)) {
    cli::cli_alert_info("Drainage: building river_routing.nc")
    dr <- data.table::as.data.table(drainage_dt)
    dr[, flat_idx := flat_of(lon, lat, nlon_g)]
    land_flat <- dr$flat_idx
    valid <- !is.na(dr$flow_direction) & dr$flow_direction > 0L
    dr[, nx_lon := lon]
    dr[, nx_lat := lat]
    dr[valid, nx_lon := round((lon + ddm_dlon[flow_direction + 1L]) * 2) / 2]
    dr[valid, nx_lat := round((lat + ddm_dlat[flow_direction + 1L]) * 2) / 2]
    dr[, nx_flat := -1L]
    dr[valid, nx_flat := flat_of(nx_lon, nx_lat, nlon_g)]
    dr[valid & !(nx_flat %in% land_flat), nx_flat := -1L]
    dr[, riverlen := 0]
    dr[nx_flat != -1L, riverlen := haver_m(lon, lat, nx_lon, nx_lat)]

    m_index <- matrix(-9999L, nrow = nlon_g, ncol = nlat_g)
    m_riverlen <- matrix(0, nrow = nlon_g, ncol = nlat_g)
    dr_rc <- coord_to_rowcol(dr, grid)
    m_index[cbind(dr_rc$col, dr_rc$row)] <- dr_rc$nx_flat
    m_riverlen[cbind(dr_rc$col, dr_rc$row)] <- dr_rc$riverlen

    out_drain <- file.path(lpjml_out_dir, "river_routing", "river_routing.nc")
    dlon_dim <- ncdim_def("longitude", "degrees_east", grid$lon)
    dlat_dim <- ncdim_def("latitude", "degrees_north", grid$lat)
    v_index <- ncvar_def(
      "index",
      "1",
      list(dlon_dim, dlat_dim),
      missval = -9999L,
      longname = "Flat 2D index of downstream cell",
      prec = "integer",
      compression = 1
    )
    v_riverlen <- ncvar_def(
      "riverlen",
      "m",
      list(dlon_dim, dlat_dim),
      missval = -9999,
      longname = "River length to downstream cell (m)",
      prec = "float",
      compression = 1
    )
    nc <- nc_create(
      out_drain,
      vars = list(v_index, v_riverlen),
      force_v4 = TRUE
    )
    ncvar_put(nc, v_index, m_index)
    ncvar_put(nc, v_riverlen, m_riverlen)
    ncatt_put(nc, 0, "Conventions", "CF-1.8")
    ncatt_put(nc, 0, "created_by", "WHEP prepare_spatialize_all.R")
    ncatt_put(nc, 0, "created_date", as.character(Sys.time()))
    nc_close(nc)
    cli::cli_alert_success(
      "Drainage: {sum(dr$nx_flat != -1L)} routed, {sum(dr$nx_flat == -1L)} sinks"
    )
  } else {
    cli::cli_warn("Drainage: drainage_dt not provided — skipping")
  }

  # ---- 4) Irrigation neighbour index --------------------------------------
  if (!is.null(drainage_dt) && file.exists(country_grid_file)) {
    cli::cli_alert_info(
      "Neighbour irrig: parallel search (radius {search_radius_m} m)..."
    )
    dr_n <- data.table::as.data.table(drainage_dt)
    cgi <- data.table::as.data.table(
      nanoparquet::read_parquet(country_grid_file)
    )
    cgi <- dr_n[cgi, on = c("lon", "lat")]
    cgi[, cell := .I]
    n_cells <- nrow(cgi)

    cgi[, flat_idx := flat_of(lon, lat, nlon_g)]
    lon_all <- cgi$lon
    lat_all <- cgi$lat
    flat_all <- cgi$flat_idx

    grid_lookup <- matrix(-1L, nrow = nlon_g, ncol = nlat_g)
    grid_lookup[cbind(lon_idx_of(lon_all) + 1L, lat_idx_of(lat_all) + 1L)] <-
      cgi$cell

    nextcell <- integer(n_cells)
    ddir <- cgi[!is.na(flow_direction) & flow_direction > 0L]
    nx_lon <- round((ddir$lon + ddm_dlon[ddir$flow_direction + 1L]) * 2) / 2
    nx_lat <- round((ddir$lat + ddm_dlat[ddir$flow_direction + 1L]) * 2) / 2
    nx_loi <- lon_idx_of(nx_lon) + 1L
    nx_li <- lat_idx_of(nx_lat) + 1L
    in_bounds <- nx_loi >= 1L & nx_loi <= nlon_g & nx_li >= 1L & nx_li <= nlat_g
    nx_cell <- integer(nrow(ddir))
    nx_cell[in_bounds] <- grid_lookup[cbind(
      nx_loi[in_bounds],
      nx_li[in_bounds]
    )]
    nextcell[ddir$cell] <- pmax(nx_cell, 0L)

    in_deg <- tabulate(nextcell[nextcell > 0L], nbins = n_cells)
    upstream_count <- rep(1L, n_cells)
    queue <- which(in_deg == 0L)
    qi <- 1L
    while (qi <= length(queue)) {
      ci <- queue[qi]
      qi <- qi + 1L
      parent <- nextcell[ci]
      if (parent > 0L) {
        upstream_count[parent] <- upstream_count[parent] + upstream_count[ci]
        in_deg[parent] <- in_deg[parent] - 1L
        if (in_deg[parent] == 0L) queue <- c(queue, parent)
      }
    }

    parents_list <- vector("list", n_cells)
    valid_nc <- which(nextcell > 0L)
    tmp <- split(valid_nc, nextcell[valid_nc])
    parents_list[as.integer(names(tmp))] <- tmp

    search_cells <- ceiling(search_radius_m / (111111 * 0.5)) + 1L
    ncores <- parallel::detectCores(logical = FALSE) %||% 1L
    neighbour_flat <- unlist(
      parallel::mclapply(
        seq_len(n_cells),
        function(i) {
          loi0 <- lon_idx_of(lon_all[i]) + 1L
          li0 <- lat_idx_of(lat_all[i]) + 1L
          loi_r <- seq(
            max(1L, loi0 - search_cells),
            min(nlon_g, loi0 + search_cells)
          )
          li_r <- seq(
            max(1L, li0 - search_cells),
            min(nlat_g, li0 + search_cells)
          )
          cands <- as.integer(grid_lookup[loi_r, li_r])
          cands <- cands[cands > 0L & cands != i]
          if (length(cands) == 0L) {
            return(flat_all[i])
          }
          dist_m <- haver_m(
            lon_all[i],
            lat_all[i],
            lon_all[cands],
            lat_all[cands]
          )
          keep <- dist_m <= search_radius_m
          cands <- cands[keep]
          dist_m <- dist_m[keep]
          if (length(cands) == 0L) {
            return(flat_all[i])
          }
          excl <- c(
            .downstream_vec(i, nextcell),
            .upstream_vec(i, parents_list)
          )
          cands <- cands[!cands %in% excl]
          if (length(cands) == 0L) {
            return(flat_all[i])
          }
          dist_m <- haver_m(
            lon_all[i],
            lat_all[i],
            lon_all[cands],
            lat_all[cands]
          )
          best <- cands[which.max(upstream_count[cands] / dist_m^2)]
          flat_all[best]
        },
        mc.cores = ncores
      ),
      use.names = FALSE
    )

    m_neighbour <- matrix(-9999L, nrow = nlon_g, ncol = nlat_g)
    m_neighbour[cbind(lon_idx_of(lon_all) + 1L, lat_idx_of(lat_all) + 1L)] <-
      neighbour_flat
    out_neighbour <- file.path(
      lpjml_out_dir,
      "river_routing",
      "neighbour_irrig_30arcmin_75000m_radius_exclude_downstream_exclude_upstream_idw.nc"
    )
    v_neigh <- ncvar_def(
      "neighbour",
      "index",
      list(dlon_dim, dlat_dim),
      missval = -9999L,
      longname = "Flat 2D index of irrigation neighbour cell",
      prec = "integer",
      compression = 1
    )
    nc_neigh <- nc_create(out_neighbour, vars = list(v_neigh), force_v4 = TRUE)
    ncvar_put(nc_neigh, v_neigh, m_neighbour)
    ncatt_put(nc_neigh, 0, "Conventions", "CF-1.8")
    ncatt_put(nc_neigh, 0, "search_radius_m", search_radius_m)
    ncatt_put(nc_neigh, 0, "created_by", "WHEP prepare_spatialize_all.R")
    ncatt_put(nc_neigh, 0, "created_date", as.character(Sys.time()))
    nc_close(nc_neigh)
    cli::cli_alert_success(
      "Neighbour irrig: {sum(neighbour_flat != flat_all)} non-self assignments"
    )
  } else {
    cli::cli_warn(
      "Neighbour irrig: missing drainage or country_grid — skipping"
    )
  }

  # ---- 8) NHx / NOy deposition --------------------------------------------
  dep_file <- file.path(input_dir, "n_deposition.parquet")
  if (file.exists(dep_file)) {
    cli::cli_alert_info("Deposition: reading {.path {dep_file}}")
    dep <- .filter_years(
      data.table::as.data.table(nanoparquet::read_parquet(dep_file)),
      export_years
    )
    has_coords <- "lon" %in% names(dep)
    if (has_coords) {
      dep_cells <- coord_to_rowcol(dep, grid)
    } else {
      cg_dep <- data.table::as.data.table(
        nanoparquet::read_parquet(country_grid_file)
      )
      cg_dep <- coord_to_rowcol(cg_dep, grid)
      dep_cells <- merge(
        dep,
        cg_dep[, .(area_code, row, col)],
        by = "area_code",
        allow.cartesian = TRUE
      )
    }
    has_split <- all(c("nhx", "noy") %in% names(dep_cells))
    if (has_split) {
      dep_cells[, value_nhx := nhx * 0.1 / 365]
      dep_cells[, value_noy := noy * 0.1 / 365]
    } else {
      dep_cells[, value_nhx := deposit_kg_n_ha * 0.1 / 365 * 0.5]
      dep_cells[, value_noy := deposit_kg_n_ha * 0.1 / 365 * 0.5]
      cli::cli_warn(
        "nhx/noy columns absent in deposition — using 50/50 fallback"
      )
    }
    years_d <- sort(unique(dep_cells$year))
    month_grid <- data.table::CJ(year = years_d, month = 1L:12L)
    dep_monthly <- merge(
      month_grid,
      dep_cells,
      by = "year",
      allow.cartesian = TRUE
    )
    dep_monthly[, time_idx := (year * 12L) + (month - 1L)]
    time_vals <- sort(unique(dep_monthly$time_idx))

    out_nhx <- file.path(
      lpjml_out_dir,
      "nitrogen",
      sprintf(
        "ndep_nhx_whep_monthly_%d_%d.nc4",
        min(years_d),
        max(years_d)
      )
    )
    out_noy <- file.path(
      lpjml_out_dir,
      "nitrogen",
      sprintf(
        "ndep_noy_whep_monthly_%d_%d.nc4",
        min(years_d),
        max(years_d)
      )
    )
    cli::cli_alert_info("Deposition: writing NHx -> {.path {out_nhx}}")
    .write_dep_monthly(
      out_nhx,
      "nhx",
      "value_nhx",
      grid,
      dep_monthly,
      time_vals
    )
    cli::cli_alert_info("Deposition: writing NOy -> {.path {out_noy}}")
    .write_dep_monthly(
      out_noy,
      "noy",
      "value_noy",
      grid,
      dep_monthly,
      time_vals
    )
    cli::cli_alert_success("Deposition: done")
  } else {
    cli::cli_warn("Deposition: {.path {dep_file}} not found — skipping")
  }

  # Climate is no longer handled here. It used to be symlinked in from an
  # out-of-tree directory under hardcoded filenames; it is now derived from
  # the raw downloads by prepare_climate_inputs() (Section 9d), like every
  # other input.

  cli::cli_alert_success("Static LPJmL inputs complete")
}

# ==== Section 10b: LPJmL 6.x mandatory static inputs ========================
#
# LPJmL 6.x opens four static fields that 5.9.7 has no concept of and aborts
# without them: a groundwater baseflow coefficient (`kbf`, celldata.c:131),
# three slope statistics (`slope_mean`/`slope_min`/`slope_max`, celldata.c:175 —
# filesexist.c names only slope_mean, but the run demands all three), and
# hydrotopes (a 3-band compound topographic index).
#
# They are not derivable from WHEP data; they come from PIK's standard input
# set, which stays on local disk and is read via an environment variable like
# the other multi-GB rasters. PIK ships them as .clm on their own 67420-cell
# grid, so they must be rewritten as NetCDF on the 0.5 degree grid: the CDF
# branch of readinputdata() matches by coordinate, while the clm branch reads
# sequentially in cell order and would misalign every value against WHEP's
# 58795-cell grid without any error.

# Resolve PIK's standard input directory from the argument or the environment.
.resolve_lpjml_stock_dir <- function(stock_dir) {
  resolved <- stock_dir %||% Sys.getenv("WHEP_LPJML_STOCK_DIR")
  if (!whep:::.has_path(resolved)) {
    cli::cli_abort(c(
      "No LPJmL standard input directory available.",
      i = "Pass {.arg stock_dir} or set {.envvar WHEP_LPJML_STOCK_DIR}.",
      i = "It must contain PIK's grid.clm plus kbf/slope/hydrotope .clm files."
    ))
  }
  resolved
}

# Read one PIK .clm field, using its sidecar .clm.json for layout and scaling.
.read_pik_clm <- function(stem, stock_dir, what, size, nbands) {
  meta_path <- file.path(stock_dir, paste0(stem, ".clm.json"))
  data_path <- file.path(stock_dir, paste0(stem, ".clm"))
  if (!file.exists(meta_path) || !file.exists(data_path)) {
    cli::cli_abort("Missing {.path {stem}.clm} in {.path {stock_dir}}.")
  }
  meta <- jsonlite::fromJSON(meta_path)
  raw <- readBin(data_path, what = "raw", n = file.size(data_path))
  body <- raw[(meta$offset + 1L):length(raw)]
  values <- readBin(
    body,
    what = what,
    size = size,
    n = meta$ncell * nbands,
    endian = if (isTRUE(meta$bigendian)) "big" else "little",
    signed = TRUE
  )
  list(meta = meta, values = values * meta$scalar)
}

# Place PIK's cell-ordered values onto the 0.5 degree grid by coordinate.
.pik_clm_to_grid <- function(values, coords, nbands, grid) {
  bands <- matrix(values, ncol = nbands, byrow = TRUE)
  field <- array(NA_real_, dim = c(grid$nlon, grid$nlat, nbands))
  i <- match(sprintf("%.2f", coords[, 1L]), sprintf("%.2f", grid$lon))
  j <- match(sprintf("%.2f", coords[, 2L]), sprintf("%.2f", grid$lat))
  if (anyNA(i) || anyNA(j)) {
    cli::cli_abort("PIK grid coordinates fall outside the WHEP target grid.")
  }
  for (b in seq_len(nbands)) {
    field[cbind(i, j, b)] <- bands[, b]
  }
  field
}

# Fill cells that WHEP simulates but PIK's grid omits, from the nearest cell
# that has a value. These are smooth geophysical fields, so a neighbour is
# defensible where a constant would not be; the same approach fills the CRU
# land-mask gaps in Section 9d.
.fill_missing_from_nearest <- function(field, grid, cells) {
  gi <- match(sprintf("%.2f", cells$lon), sprintf("%.2f", grid$lon))
  gj <- match(sprintf("%.2f", cells$lat), sprintf("%.2f", grid$lat))
  missing <- which(!is.finite(field[cbind(gi, gj, rep(1L, length(gi)))]))
  if (!length(missing)) {
    return(list(field = field, n_filled = 0L))
  }
  have <- which(is.finite(field[,, 1L]), arr.ind = TRUE)
  hlon <- grid$lon[have[, 1L]]
  hlat <- grid$lat[have[, 2L]]
  to_rad <- pi / 180
  for (k in missing) {
    d <- 2 *
      asin(pmin(
        1,
        sqrt(
          sin((hlat - cells$lat[k]) * to_rad / 2)^2 +
            cos(cells$lat[k] * to_rad) *
              cos(hlat * to_rad) *
              sin((hlon - cells$lon[k]) * to_rad / 2)^2
        )
      ))
    n <- which.min(d)
    field[gi[k], gj[k], ] <- field[have[n, 1L], have[n, 2L], ]
  }
  list(field = field, n_filled = length(missing))
}

# Write one regridded static field. A missing value is mandatory: LPJmL aborts
# with ERROR402 when a NetCDF input declares none.
.write_static_nc <- function(
  out_path,
  field,
  var,
  units,
  longname,
  grid,
  nbands,
  source_note
) {
  dims <- list(
    ncdf4::ncdim_def("lon", "degrees_east", grid$lon),
    ncdf4::ncdim_def("lat", "degrees_north", grid$lat)
  )
  if (nbands > 1L) {
    dims <- c(dims, list(ncdf4::ncdim_def("band", "", seq_len(nbands))))
  } else {
    field <- field[,, 1L]
  }
  v <- ncdf4::ncvar_def(
    var,
    units,
    dims,
    missval = -9999,
    longname = longname,
    prec = "float"
  )
  nc <- ncdf4::nc_create(out_path, v, force_v4 = TRUE)
  on.exit(ncdf4::nc_close(nc), add = TRUE)
  ncdf4::ncvar_put(nc, v, field)
  ncdf4::ncatt_put(nc, 0, "Conventions", "CF-1.8")
  ncdf4::ncatt_put(nc, 0, "created_by", "WHEP prepare_spatialize_all.R")
  ncdf4::ncatt_put(nc, 0, "source", source_note)
  invisible(out_path)
}

# PIK ships these under their own upstream names; `out` is the name LPJmL is
# pointed at from run_lpjml.R.
.lpjml6_static_specs <- function() {
  tibble::tribble(
    ~stem, ~out, ~var, ~nbands, ~what, ~size, ~longname,
    "kbf",
    "kbf_30arcmin.nc",
    "kbf", 1L, "numeric", 4L,
    "groundwater baseflow coefficient",
    "GloSlope-30as_mean",
    "slope_mean_30arcmin.nc",
    "slope", 1L, "numeric", 4L,
    "mean terrain slope",
    "GloSlope-30as_min",
    "slope_min_30arcmin.nc",
    "slope", 1L, "numeric", 4L,
    "minimum terrain slope",
    "GloSlope-30as_max",
    "slope_max_30arcmin.nc",
    "slope", 1L, "numeric", 4L,
    "maximum terrain slope",
    "hydro2_shuffle_new",
    "hydrotopes_cti_30arcmin.nc",
    "cti", 3L, "integer", 2L,
    "compound topographic index (mean, sd, skewness)"
  )
}

prepare_lpjml6_static_inputs <- function(
  input_dir,
  lpjml_out_dir,
  stock_dir = NULL
) {
  cli::cli_h2("Section 10b: LPJmL 6.x mandatory static inputs")
  stock <- .resolve_lpjml_stock_dir(stock_dir)
  out_dir <- file.path(lpjml_out_dir, "soil")
  dir.create(out_dir, recursive = TRUE, showWarnings = FALSE)

  grid <- make_target_grid()
  cells <- nanoparquet::read_parquet(
    file.path(input_dir, "country_grid.parquet")
  )
  pik_grid <- .read_pik_clm("grid", stock, "integer", 2L, 2L)
  coords <- matrix(pik_grid$values, ncol = 2L, byrow = TRUE)

  specs <- .lpjml6_static_specs()
  for (k in seq_len(nrow(specs))) {
    s <- specs[k, ]
    src <- .read_pik_clm(s$stem, stock, s$what, s$size, s$nbands)
    if (src$meta$ncell != pik_grid$meta$ncell) {
      cli::cli_abort("{.file {s$stem}.clm} cell count differs from grid.clm.")
    }
    field <- .pik_clm_to_grid(src$values, coords, s$nbands, grid)
    filled <- .fill_missing_from_nearest(field, grid, cells)
    out_path <- file.path(out_dir, s$out)
    .write_static_nc(
      out_path,
      filled$field,
      s$var,
      "1",
      s$longname,
      grid,
      s$nbands,
      paste("PIK LPJmL standard input set,", s$stem)
    )
    cli::cli_alert_info(
      "{s$stem}: wrote {.path {s$out}} ({filled$n_filled} cell(s) filled)"
    )
  }
  cli::cli_alert_success("LPJmL 6.x static inputs complete")
  invisible(out_dir)
}

# ==== Section 10: Run crop spatialization ==================================

.prepare_item_irrig_rf_ratios <- function(cft_mapping, irrig_rf_map = NULL) {
  method <- whep:::.resolve_irrig_rf_map(irrig_rf_map)
  ratios <- whep::default_irrig_rf_ratios()
  item_ratios <- whep::map_irrig_rf_ratios(
    cft_mapping,
    irrig_rf_ratios = ratios,
    method = method
  )
  cov <- attr(
    whep::diagnose_irrig_rf_coverage(
      cft_mapping,
      irrig_rf_ratios = ratios,
      method = method
    ),
    "summary"
  )
  cli::cli_alert_info(
    paste0(
      "Irrigated/rainfed ratios (method = {.val {method}}): ",
      "{cov$n_matched}/{cov$n_items} items matched, ",
      "{cov$n_dropped} dropped"
    )
  )
  item_ratios
}

# ---- Per-year yield spatialization ----------------------------------------
.spatialize_yields_chunk <- function(
  crops_with_country,
  country_yields,
  spatial_yield_idx,
  item_ratios
) {
  gridded_y <- data.table::as.data.table(country_yields)[
    data.table::as.data.table(crops_with_country),
    on = .(year, area_code, item_prod_code),
    nomatch = NULL
  ]

  if (!is.null(spatial_yield_idx)) {
    sy <- data.table::as.data.table(spatial_yield_idx)
    gridded_y[
      sy,
      spatial_yield_index := i.spatial_yield_index,
      on = .(lon, lat, item_prod_code)
    ]
    gridded_y[is.na(spatial_yield_index), spatial_yield_index := 1]
    gridded_y[, total_ha := rainfed_ha + irrigated_ha]
    gridded_y[,
      `:=`(
        weighted_sum = sum(spatial_yield_index * total_ha, na.rm = TRUE),
        ha_sum = sum(total_ha, na.rm = TRUE)
      ),
      by = .(year, area_code, item_prod_code)
    ]
    gridded_y[,
      renorm := data.table::fifelse(weighted_sum > 0, ha_sum / weighted_sum, 1)
    ]
    gridded_y[, yield_t_ha := yield_t_ha * spatial_yield_index * renorm]
    gridded_y[,
      c(
        "spatial_yield_index",
        "total_ha",
        "weighted_sum",
        "ha_sum",
        "renorm"
      ) := NULL
    ]
  }

  ir <- data.table::as.data.table(
    dplyr::select(item_ratios, item_prod_code, yield_ratio)
  )
  gridded_y[ir, yield_ratio := i.yield_ratio, on = "item_prod_code"]
  gridded_y[is.na(yield_ratio), yield_ratio := 1]
  gridded_y[, `:=`(
    total_ha = rainfed_ha + irrigated_ha,
    denom = rainfed_ha + yield_ratio * irrigated_ha
  )]
  gridded_y[,
    yield_rainfed := data.table::fifelse(
      denom > 0,
      yield_t_ha * total_ha / denom,
      yield_t_ha
    )
  ]
  gridded_y[, yield_irrigated := yield_ratio * yield_rainfed]
  gridded_y[,
    c("yield_t_ha", "yield_ratio", "total_ha", "denom") := NULL
  ]
  gridded_y
}

# ---- Chunk-level nitrogen spatialization ----------------------------------
# Downstream .write_nitrogen_nc_chunks only consumes kg_n_ha (mean per cell),
# so we skip the rainfed/irrigated split computed in earlier versions.
.spatialize_nitrogen_chunk <- function(
  crops_with_country,
  n_rates,
  spatial_n_idx,
  item_ratios
) {
  # Downstream only uses Synthetic and Manure; filter before the cartesian
  # to avoid carrying ~2-3× extra rows through the join and groupbys.
  nr <- data.table::as.data.table(n_rates)
  nr <- nr[fert_type %in% c("Synthetic", "Manure")]
  gridded_n <- nr[
    data.table::as.data.table(crops_with_country),
    on = .(year, area_code, item_prod_code),
    allow.cartesian = TRUE,
    nomatch = NULL
  ]

  if (!is.null(spatial_n_idx)) {
    sni <- data.table::as.data.table(spatial_n_idx)
    gridded_n[
      sni,
      spatial_n_index := i.spatial_n_index,
      on = .(lon, lat, item_prod_code, fert_type)
    ]
    gridded_n[is.na(spatial_n_index), spatial_n_index := 1]
    gridded_n[, total_ha := rainfed_ha + irrigated_ha]
    gridded_n[,
      `:=`(
        weighted_sum = sum(spatial_n_index * total_ha, na.rm = TRUE),
        ha_sum = sum(total_ha, na.rm = TRUE)
      ),
      by = .(year, area_code, item_prod_code, fert_type)
    ]
    gridded_n[,
      renorm := data.table::fifelse(weighted_sum > 0, ha_sum / weighted_sum, 1)
    ]
    gridded_n[, kg_n_ha := kg_n_ha * spatial_n_index * renorm]
    gridded_n[,
      c(
        "spatial_n_index",
        "total_ha",
        "weighted_sum",
        "ha_sum",
        "renorm"
      ) := NULL
    ]
  }

  gridded_n
}

# Managed grassland fraction (LPJmL grassland CFT, rainfed band 14) from whep's
# own grassland estimation (currently LUH2 pasture + rangeland, via
# gridded_pasture). Irrigated grassland (band 30) stays 0. Without this band the
# grassland stand never establishes in LPJmL and every grazing output is zero.
.grassland_lu_band <- function(pasture_chunk, grid, row_area_ha) {
  if (is.null(pasture_chunk) || nrow(pasture_chunk) == 0L) {
    return(NULL)
  }
  g <- data.table::as.data.table(pasture_chunk)
  g <- coord_to_rowcol(g, grid)
  g[, cell_area_ha := row_area_ha[row]]
  g[, value := pmin(1, pmax(0, (pasture_ha + rangeland_ha) / cell_area_ha))]
  res <- g[
    value > 0,
    .(value = sum(value, na.rm = TRUE)),
    by = .(year, row, col)
  ]
  res[, pft := 14L]
  data.table::setcolorder(res, c("year", "pft", "row", "col", "value"))
  res[]
}

# Grassland livestock density (LSU/ha) for the LPJmL grazing module: whep grazer
# heads x livestock-unit coefficients / grass area. Grazers are the pasture and
# rangeland species; LU per head from liv_lu_coefs. ls_dt already carries
# row/col + species_group + heads. Density is capped at max_lsuha (default 4 =
# the hard ceiling of LPJmL's own stock grassland_lsuha input on the same 0.5
# degree grid, and the grass-only forage-balance maximum). The cap is a
# temporary safeguard against denominator collapse where a country's ruminants
# land in cells with near-zero mapped grass (uncapped tail reaches ~2174); the
# real fix is upstream in the pasture mask / livestock-to-pasture allocation.
.grassland_lsuha_chunk <- function(
  ls_dt,
  pasture_chunk,
  grid,
  grazer_lu,
  max_lsuha = 4
) {
  d <- data.table::as.data.table(ls_dt)
  d <- d[species_group %in% names(grazer_lu)]
  if (nrow(d) == 0L || is.null(pasture_chunk) || nrow(pasture_chunk) == 0L) {
    return(NULL)
  }
  d[, lu_head := grazer_lu[species_group]]
  lsu <- d[,
    .(lsu = sum(heads * lu_head, na.rm = TRUE)),
    by = .(year, row, col)
  ]
  g <- coord_to_rowcol(data.table::as.data.table(pasture_chunk), grid)
  g <- g[,
    .(grass_ha = sum(pasture_ha + rangeland_ha, na.rm = TRUE)),
    by = .(year, row, col)
  ]
  m <- merge(lsu, g, by = c("year", "row", "col"))
  m[
    grass_ha > 0,
    .(year, row, col, value = pmin(lsu / grass_ha, max_lsuha))
  ]
}

.write_lu_nc_chunk <- function(
  nc_lu,
  cft_chunk,
  pasture_chunk,
  chunk_years,
  all_years,
  grid,
  row_area_ha,
  landuse_floor = "float32_resolution"
) {
  lu <- data.table::as.data.table(cft_chunk)
  cft_key <- if ("cft_lpjml" %in% names(lu)) {
    lu$cft_lpjml
  } else if ("cft_name" %in% names(lu)) {
    lu$cft_name
  } else {
    cli::cli_abort(
      paste0(
        "{.arg cft_chunk} must carry {.field cft_lpjml} ",
        "(or LPJmL-level {.field cft_name})."
      ),
      class = "whep_lpjml_unmapped_cft"
    )
  }
  lu[, base_pft := .resolve_lpjml_pft(cft_key)]
  lu <- coord_to_rowcol(lu, grid)
  lu[, cell_area_ha := row_area_ha[row]]
  lu[, rainfed_frac := pmin(1, pmax(0, rainfed_ha / cell_area_ha))]
  lu[, irrigated_frac := pmin(1, pmax(0, irrigated_ha / cell_area_ha))]
  rf <- lu[,
    .(value = sum(rainfed_frac, na.rm = TRUE)),
    by = .(year, pft = base_pft, row, col)
  ]
  ir <- lu[,
    .(value = sum(irrigated_frac, na.rm = TRUE)),
    by = .(year, pft = base_pft + 16L, row, col)
  ]
  out <- rbind(rf, ir, .grassland_lu_band(pasture_chunk, grid, row_area_ha))
  out[, value := pmin(1, pmax(0, value))]
  # whep#985: `value > 0` is not a tolerance on a float32 file. Drop what
  # float32 cannot resolve at the cell's own scale (and, for "hectare", any
  # band under 1 ha) and fold it back into the cell; the floor is argued in
  # R/lpjml_landuse_floor.R.
  out[, cell_area_ha := row_area_ha[row]]
  out <- whep:::.floor_landuse_fractions(out, landuse_floor)
  out[, `:=`(value = pmin(1, value), cell_area_ha = NULL)]
  .pft_nc_write_chunk(nc_lu, out, chunk_years, all_years, grid, 32L)
}

# Collapse per-crop N rates to LPJmL PFT bands with an area-weighted mean
# (weight = rainfed_ha + irrigated_ha), mirroring the yields writer. Many crops
# share one band; a plain mean would bias the band rate toward minor-area crops
# and break the implied applied-N mass (LPJmL multiplies rate x band area).
.aggregate_nitrogen_pft <- function(ng) {
  ng <- data.table::as.data.table(ng)
  ng[, w := rainfed_ha + irrigated_ha]
  agg <- ng[
    w > 0,
    .(num = sum(kg_n_ha * w, na.rm = TRUE), w_sum = sum(w, na.rm = TRUE)),
    by = .(year, pft, fert_type, row, col)
  ]
  agg[, value := num / w_sum]
  agg[is.nan(value), value := 0]
  agg[, .(year, pft, fert_type, row, col, value)]
}

.write_nitrogen_nc_chunks <- function(
  nc_syn,
  nc_man,
  chunk_years,
  all_years,
  grid,
  n_dt,
  cft_map_dt
) {
  ng <- data.table::as.data.table(n_dt)
  ng <- coord_to_rowcol(ng, grid)
  agg <- .aggregate_nitrogen_pft(ng)
  # Duplicate PFTs 1-16 into 17-32 for irrigated bands (LPJmL expects 32 bands)
  # Convert kgN/ha -> g/m2 (LPJmL expects g/m2)
  rf <- agg[, .(year, pft, row, col, value = value * 0.1, fert_type)]
  ir <- agg[, .(
    year,
    pft = pft + 16L,
    row,
    col,
    value = value * 0.1,
    fert_type
  )]
  both <- rbind(rf, ir)
  .pft_nc_write_chunk(
    nc_syn,
    both[fert_type == "Synthetic", !"fert_type"],
    chunk_years,
    all_years,
    grid,
    32L
  )
  .pft_nc_write_chunk(
    nc_man,
    both[fert_type == "Manure", !"fert_type"],
    chunk_years,
    all_years,
    grid,
    32L
  )
}

.write_yields_nc_chunk <- function(
  nc_yld,
  chunk_years,
  all_years,
  grid,
  yld_dt,
  cft_map_dt
) {
  yld <- data.table::as.data.table(yld_dt)
  if (nrow(yld) == 0L) {
    return(invisible(NULL))
  }
  yld <- coord_to_rowcol(yld, grid)
  yld[, w := rainfed_ha + irrigated_ha]
  agg <- yld[
    w > 0,
    .(
      rf_num = sum(yield_rainfed * w, na.rm = TRUE),
      ir_num = sum(yield_irrigated * w, na.rm = TRUE),
      w_sum = sum(w, na.rm = TRUE)
    ),
    by = .(year, pft, row, col)
  ]
  rf <- agg[, .(year, pft, row, col, value = rf_num / w_sum)]
  ir <- agg[, .(year, pft = pft + 16L, row, col, value = ir_num / w_sum)]
  rf[is.nan(value), value := 0]
  ir[is.nan(value), value := 0]
  .pft_nc_write_chunk(nc_yld, rbind(rf, ir), chunk_years, all_years, grid, 32L)
}

# ---- Give the centroid grid the explicit share the engines now demand -------
# `build_gridded_landuse()` has refused a share-less grid since whep C8
# (`.abort_missing_polity_share()`), because giving a whole border cell to one
# polity is a real defect. `country_grid.parquet` is the centroid crosswalk and
# carries no share, so this script -- which passed it straight through -- could
# not run at all since that guard landed, for ANY year range. The last forcing
# it produced is dated 2026-06-09.
#
# All three available crosswalks are impaired, measured against `country_areas`
# at 2015:
#
#   centroid  19 reporting areas with no cell,  0.094 Mha  (0.007%)
#   polycell  11 reporting areas with no cell, 18.771 Mha  (1.374%)
#   fraction  deletes Ethiopia and Sudan,      27.1  Mha   (whep#461)
#
# polycell drops Sudan (12.9 Mha), Syria (3.8), South Sudan (1.4), North
# Macedonia, Eswatini, Palestine, Equatorial Guinea and New Caledonia -- every
# one of which the centroid grid covers. So the guard has no unimpaired
# alternative to offer this caller, and the centroid grid is what every deployed
# WHEP forcing was built on.
#
# `cell_area_frac = 1` is therefore attached EXPLICITLY rather than defaulted:
# it is the honest encoding of what a centroid grid asserts -- this cell belongs
# wholly to this polity -- and the guard's instruction is to supply a share, not
# to let one be assumed. It is announced on every call so the crudeness is
# visible in the log, and so that moving to a fixed polycell grid later is a
# deliberate change rather than a silent one.
.spatialize_grid_with_share <- function(country_grid) {
  share_cols <- c("cell_area_frac", "polity_frac", "area_frac", "country_frac")
  if (any(share_cols %in% names(country_grid))) {
    return(country_grid)
  }
  # cli_alert_warning, not cli_warn: rlang defers a warning to the end of the
  # top-level call, so in a multi-hour script cli_warn() would surface only
  # after the forcing was already written -- the opposite of visible.
  cli::cli_alert_warning(c(
    "{.arg country_grid} carries no polity share; attaching
     {.code cell_area_frac = 1}.",
    " This is the centroid crosswalk: each cell goes WHOLLY to one polity, so a
     border cell's crops are not split. It reproduces every deployed WHEP
     forcing. The alternatives drop more harvested area: polycell loses
     18.8 Mha (Sudan, Syria, South Sudan and five others), fraction loses
     27.1 Mha (whep#461)."
  ))
  dplyr::mutate(country_grid, cell_area_frac = 1)
}

# Resolve the cell-polity crosswalk for crop and livestock spatialization
# (whep#1334). Default `"centroid"` reproduces every deployed LPJmL forcing
# bit-for-bit by reading `country_grid.parquet` and attaching
# `cell_area_frac = 1` explicitly. Opt-in `"polity_fraction"` loads the
# fractional crosswalk via `whep::build_cell_polity()` (reading
# `WHEP_POLITY_FRACTION_PATH`, a local `cell_polity_fraction.parquet` in
# `input_dir`, or the `spatialize-cell-polity-fraction` pin) and preserves its
# true `polity_frac` as `cell_area_frac` without forcing `cell_area_frac = 1`.
.load_spatialize_grid <- function(
  input_dir,
  grid_source = c("centroid", "polity_fraction")
) {
  grid_source <- rlang::arg_match(grid_source)
  if (identical(grid_source, "centroid")) {
    return(.spatialize_grid_with_share(
      nanoparquet::read_parquet(
        file.path(input_dir, "country_grid.parquet")
      )
    ))
  }
  env_path <- Sys.getenv("WHEP_POLITY_FRACTION_PATH", unset = "")
  local_path <- if (!is.null(input_dir) && nzchar(input_dir)) {
    file.path(input_dir, "cell_polity_fraction.parquet")
  } else {
    ""
  }
  src_path <- if (nzchar(env_path)) {
    NULL
  } else if (nzchar(local_path) && file.exists(local_path)) {
    local_path
  } else {
    NULL
  }
  raw <- whep::build_cell_polity(
    polity_fraction_path = src_path,
    area_key = "grid"
  )
  frac <- as.numeric(raw$polity_frac)
  grid <- tibble::tibble(
    lon = as.numeric(raw$lon),
    lat = as.numeric(raw$lat),
    area_code = as.integer(raw$area_code),
    polity_frac = frac,
    cell_area_frac = frac
  )
  cli::cli_alert_info(paste0(
    "Grid source = {.val polity_fraction}: ",
    "{nrow(grid)} cell-polity rows across ",
    "{dplyr::n_distinct(grid$area_code)} area codes ",
    "(true polity_frac as cell_area_frac)"
  ))
  grid
}

run_crop_spatialize <- function(
  run_dir,
  input_dir,
  year_range,
  lpjml_out_dir = file.path(run_dir, "lpjml_inputs"),
  n_workers = NULL,
  landuse_floor = "float32_resolution",
  irrig_rf_map = NULL,
  grid_source = c("centroid", "polity_fraction")
) {
  cli::cli_h2("Section 10: Crop spatialization")
  landuse_floor <- rlang::arg_match(
    landuse_floor,
    c("float32_resolution", "denormal", "hectare", "none")
  )
  irrig_rf_map <- whep:::.resolve_irrig_rf_map(irrig_rf_map)
  grid_source <- rlang::arg_match(grid_source)

  country_grid <- .load_spatialize_grid(input_dir, grid_source = grid_source)
  country_areas <- nanoparquet::read_parquet(
    file.path(input_dir, "country_areas.parquet")
  ) |>
    dplyr::filter(year %in% year_range)

  # whep grassland estimation -> LPJmL grassland landuse band (.grassland_lu_band).
  gridded_pasture <- tryCatch(
    nanoparquet::read_parquet(file.path(input_dir, "gridded_pasture.parquet")),
    error = function(e) NULL
  )
  if (is.null(gridded_pasture)) {
    cli::cli_warn(
      "gridded_pasture.parquet not found; LPJmL landuse grassland band stays empty (no grazing)."
    )
  }

  crop_patterns <- nanoparquet::read_parquet(
    file.path(input_dir, "crop_patterns.parquet")
  )
  gridded_cropland <- nanoparquet::read_parquet(
    file.path(input_dir, "gridded_cropland.parquet")
  ) |>
    dplyr::filter(year %in% year_range)

  type_cl_path <- file.path(input_dir, "type_cropland.parquet")
  type_cropland <- NULL
  if (file.exists(type_cl_path)) {
    type_cropland <- nanoparquet::read_parquet(type_cl_path) |>
      dplyr::filter(year %in% year_range)
  }

  mc_path <- file.path(input_dir, "multicropping.parquet")
  multicropping <- NULL
  if (file.exists(mc_path)) {
    multicropping <- nanoparquet::read_parquet(mc_path) |>
      dplyr::filter(year %in% year_range)
    cli::cli_alert_info(
      "multicropping: {nrow(multicropping)} rows loaded"
    )
  }

  cft_mapping <- .read_cft_mapping()
  cft_map_dt <- .build_lpjml_cft_map(cft_mapping)
  mapped_items <- cft_mapping$item_prod_code
  country_areas <- dplyr::filter(
    country_areas,
    item_prod_code %in% mapped_items
  )
  crop_patterns <- dplyr::filter(
    crop_patterns,
    item_prod_code %in% mapped_items
  )

  cli::cli_alert_info(
    "Years: {min(year_range)}-{max(year_range)}"
  )

  item_ratios <- .prepare_item_irrig_rf_ratios(
    cft_mapping,
    irrig_rf_map = irrig_rf_map
  )

  yields_file <- file.path(input_dir, "country_yields.parquet")
  yield_idx_file <- file.path(input_dir, "spatial_yield_index.parquet")
  has_yields <- file.exists(yields_file)
  country_yields <- if (has_yields) {
    nanoparquet::read_parquet(yields_file)
  }
  spatial_yield_idx <- if (has_yields && file.exists(yield_idx_file)) {
    nanoparquet::read_parquet(yield_idx_file)
  } else {
    NULL
  }

  n_inputs_file <- file.path(input_dir, "nitrogen_inputs.parquet")
  has_nitrogen <- file.exists(n_inputs_file)
  n_rates <- NULL
  spatial_n_idx <- NULL
  if (has_nitrogen) {
    n_inputs <- nanoparquet::read_parquet(n_inputs_file)
    items_prod <- readr::read_csv(
      system.file("extdata", "items_prod.csv", package = "whep"),
      show_col_types = FALSE
    )
    n_rates <- n_inputs |>
      dplyr::filter(!is.na(kg_n_ha), kg_n_ha > 0) |>
      dplyr::summarize(
        kg_n_ha = sum(kg_n_ha, na.rm = TRUE),
        .by = c(year, area_code, crop_name, fert_type)
      ) |>
      dplyr::left_join(
        dplyr::select(items_prod, item_prod_code, item_prod_name),
        by = c("crop_name" = "item_prod_name")
      ) |>
      dplyr::filter(!is.na(item_prod_code))
    spatial_idx_file <- file.path(input_dir, "spatial_n_index.parquet")
    if (file.exists(spatial_idx_file)) {
      spatial_n_idx <- nanoparquet::read_parquet(spatial_idx_file)
    }
  }

  years <- sort(unique(country_areas$year))
  years <- years[years %in% year_range]
  if (is.null(n_workers)) {
    n_workers <- .auto_spatialize_workers(
      length(years),
      worker_mb_default = 15000
    )
  }

  grid <- make_target_grid()
  row_area_ha <- cell_area_ha_by_lat(grid$lat)
  lu_dir <- file.path(lpjml_out_dir, "landuse")
  dir.create(lu_dir, recursive = TRUE, showWarnings = FALSE)
  yr_label <- sprintf("%d-%d", min(years), max(years))

  nc_lu <- .pft_nc_create(
    file.path(
      lu_dir,
      paste0("cft_default_cft_aggregation_30min_", yr_label, ".nc")
    ),
    "landuse",
    "Land use fraction",
    "1",
    grid,
    1:32,
    years
  )
  # whep#985: record which float32 floor the landuse fractions went through.
  ncatt_put(nc_lu$nc, 0, "whep_method_landuse_floor", landuse_floor)
  ncatt_put(nc_lu$nc, 0, "whep_method_grid_source", grid_source)
  nc_syn <- if (has_nitrogen) {
    .pft_nc_create(
      file.path(
        lu_dir,
        paste0("fert_N_default_cft_aggregation_30min_", yr_label, ".nc")
      ),
      "fertilizer_nr",
      "Synthetic fertilizer nitrogen rate",
      "g/m2",
      grid,
      1:32,
      years
    )
  }
  nc_man <- if (has_nitrogen) {
    .pft_nc_create(
      file.path(
        lu_dir,
        paste0("manure_N_default_cft_aggregation_30min_", yr_label, ".nc")
      ),
      "manure_nr",
      "Manure nitrogen rate",
      "g/m2",
      grid,
      1:32,
      years
    )
  }
  if (has_nitrogen) {
    ncatt_put(nc_syn$nc, 0, "whep_method_grid_source", grid_source)
    ncatt_put(nc_man$nc, 0, "whep_method_grid_source", grid_source)
  }
  nc_yld <- if (has_yields) {
    .pft_nc_create(
      file.path(lu_dir, paste0("yields_cft_30min_", yr_label, ".nc")),
      "yield_t_ha",
      "Crop yield (rainfed PFTs 1-16, irrigated 17-32)",
      "t ha-1 yr-1",
      grid,
      1:32,
      years
    )
  }
  if (has_yields) {
    ncatt_put(nc_yld$nc, 0, "whep_method_irrig_rf_map", irrig_rf_map)
    ncatt_put(nc_yld$nc, 0, "whep_method_grid_source", grid_source)
  }

  chunk_size <- .parse_positive_env_int(
    "WHEP_SPATIALIZE_CHUNK_SIZE",
    max(1L, min(30L, n_workers * 2L))
  )
  cli::cli_alert_info(
    "Crop spatialization workers: {n_workers}; chunk size: {chunk_size}"
  )
  n_chunks <- ceiling(length(years) / chunk_size)
  year_chunks <- split(years, ceiling(seq_along(years) / chunk_size))

  t_start <- proc.time()
  summary_rows <- vector("list", n_chunks)

  for (i in seq_along(year_chunks)) {
    chunk_years <- year_chunks[[i]]
    cli::cli_alert(
      "Chunk {i}/{n_chunks}: years {min(chunk_years)}-{max(chunk_years)}"
    )

    .step <- function(label, expr) {
      t0 <- proc.time()[["elapsed"]]
      out <- eval.parent(substitute(expr))
      dt <- round(proc.time()[["elapsed"]] - t0, 2)
      cli::cli_alert_info("  [{dt}s] {label}")
      out
    }

    crops_chunk <- .step(
      "build_gridded_landuse",
      whep::build_gridded_landuse(
        country_areas = dplyr::filter(country_areas, year %in% chunk_years),
        crop_patterns = crop_patterns,
        gridded_cropland = dplyr::filter(
          gridded_cropland,
          year %in% chunk_years
        ),
        country_grid = country_grid,
        config = list(
          type_cropland = if (!is.null(type_cropland)) {
            dplyr::filter(type_cropland, year %in% chunk_years)
          },
          type_mapping = cft_mapping,
          multicropping = if (!is.null(multicropping)) {
            dplyr::filter(multicropping, year %in% chunk_years)
          },
          n_workers = min(n_workers, length(chunk_years))
        )
      )
    )
    cli::cli_alert_info("    → {nrow(crops_chunk)} crop-cell rows")

    # Attach cft_name, cft_lpjml, and LPJmL pft once on crops_chunk; both the
    # landuse CFT aggregation and the nitrogen/yields helpers reuse it.
    crops_chunk <- .step(
      "attach cft_name + cft_lpjml + pft",
      .attach_lpjml_cft_pft(crops_chunk, cft_map_dt)
    )

    cft_chunk <- .step(
      "aggregate to CFT",
      crops_chunk[,
        .(
          rainfed_ha = sum(rainfed_ha),
          irrigated_ha = sum(irrigated_ha)
        ),
        by = .(lon, lat, year, cft_name, cft_lpjml)
      ]
    )

    # Normalize to physical cropland before writing LPJmL landuse.
    # The spatializer may have allocated harvested area > cropland
    # (multicropping). LPJmL expects physical managed-area fractions,
    # so we scale each cell proportionally. Relative crop shares are
    # preserved; only the absolute hectares are clipped to cropland.
    cft_chunk_norm <- .step("normalize to cropland", {
      gc_chunk <- data.table::as.data.table(
        dplyr::filter(gridded_cropland, year %in% chunk_years)
      )
      dt <- data.table::as.data.table(cft_chunk)
      dt[gc_chunk, cropland_ha := i.cropland_ha, on = .(lon, lat, year)]
      dt[,
        total_ha := sum(rainfed_ha + irrigated_ha, na.rm = TRUE),
        by = .(lon, lat, year)
      ]
      dt[,
        scale := data.table::fifelse(
          !is.na(cropland_ha) & total_ha > cropland_ha & total_ha > 0,
          cropland_ha / total_ha,
          1
        )
      ]
      dt[, `:=`(
        rainfed_ha = rainfed_ha * scale,
        irrigated_ha = irrigated_ha * scale,
        total_ha = NULL,
        scale = NULL,
        cropland_ha = NULL
      )]
      dt
    })

    n_cft_chunk <- nrow(cft_chunk_norm)
    .step(
      paste0("write landuse NC (", n_cft_chunk, " CFT rows)"),
      .write_lu_nc_chunk(
        nc_lu,
        cft_chunk_norm,
        if (is.null(gridded_pasture)) {
          NULL
        } else {
          gridded_pasture[gridded_pasture$year %in% chunk_years, , drop = FALSE]
        },
        chunk_years,
        years,
        grid,
        row_area_ha,
        landuse_floor
      )
    )
    summary_rows[[i]] <- dplyr::summarise(
      data.table::setDF(cft_chunk_norm),
      total_rainfed_ha = sum(rainfed_ha, na.rm = TRUE),
      total_irrigated_ha = sum(irrigated_ha, na.rm = TRUE),
      n_cells = dplyr::n(),
      .by = c(year, cft_name)
    )
    rm(cft_chunk, cft_chunk_norm)

    crops_with_country <- .step("attach area_code", {
      cwc <- data.table::as.data.table(crops_chunk)
      if (!"area_code" %in% names(cwc)) {
        if (!identical(grid_source, "centroid")) {
          cli::cli_abort(paste0(
            "{.var crops_chunk} must carry {.field area_code} under ",
            "{.code grid_source = \"polity_fraction\"}."
          ))
        }
        cg_keys <- data.table::as.data.table(
          dplyr::select(country_grid, lon, lat, area_code)
        )
        cwc[cg_keys, area_code := i.area_code, on = .(lon, lat)]
      }
      cwc[!is.na(area_code)]
    })
    rm(crops_chunk)

    if (has_nitrogen) {
      n_chunk <- .step(
        "spatialize nitrogen",
        .spatialize_nitrogen_chunk(
          crops_with_country,
          n_rates = dplyr::filter(n_rates, year %in% chunk_years),
          spatial_n_idx = spatial_n_idx,
          item_ratios = item_ratios
        )
      )
      .step(
        "write nitrogen NC",
        .write_nitrogen_nc_chunks(
          nc_syn,
          nc_man,
          chunk_years,
          years,
          grid,
          n_chunk,
          cft_map_dt
        )
      )
      rm(n_chunk)
    }
    if (has_yields) {
      yields_chunk <- .step(
        "spatialize yields",
        .spatialize_yields_chunk(
          crops_with_country,
          country_yields = dplyr::filter(country_yields, year %in% chunk_years),
          spatial_yield_idx = spatial_yield_idx,
          item_ratios = item_ratios
        )
      )
      .step(
        "write yields NC",
        .write_yields_nc_chunk(
          nc_yld,
          chunk_years,
          years,
          grid,
          yields_chunk,
          cft_map_dt
        )
      )
      rm(yields_chunk)
    }

    rm(crops_with_country)
    mem_mb <- round(sum(gc()[, 2]), 0)
    cli::cli_alert_success(
      "Chunk {i} saved: cft={n_cft_chunk} rows, mem={mem_mb} MB"
    )
  }

  elapsed <- (proc.time() - t_start)[["elapsed"]]
  cli::cli_alert_success(
    "Individual crops done in {round(elapsed / 60, 1)} minutes"
  )

  .finalise_nc_list(list(
    nc_lu,
    if (has_nitrogen) nc_syn else NULL,
    if (has_nitrogen) nc_man else NULL,
    if (has_yields) nc_yld else NULL
  ))

  summary_tbl <- dplyr::bind_rows(summary_rows) |>
    dplyr::arrange(year, cft_name)
  readr::write_csv(summary_tbl, file.path(run_dir, "landuse_summary.csv"))

  cli::cli_alert_success("Crop spatialization complete")
  invisible(NULL)
}


# ==== Section 11: Run livestock spatialization ==============================

# Sum polycell livestock outputs to physical (year, species_pft, row, col)
# cells before writing NetCDF arrays. On a centroid grid each cell has at most
# one polity row so values pass through identically; on a polity-fraction grid,
# split border cells carry multiple polities that must sum rather than
# overwrite each other in `.pft_nc_write_chunk()`.
.aggregate_livestock_cell_var <- function(ls_dt, var_name) {
  vals <- ls_dt[[var_name]]
  dt <- data.table::data.table(
    year = ls_dt$year,
    pft = ls_dt$species_pft,
    row = ls_dt$row,
    col = ls_dt$col,
    val = vals,
    has_val = !is.na(vals)
  )
  dt[,
    .(
      value = data.table::fifelse(
        any(has_val),
        sum(val, na.rm = TRUE),
        NA_real_
      )
    ),
    by = .(year, pft, row, col)
  ]
}

run_livestock_spatialize <- function(
  run_dir,
  input_dir,
  lpjml_out_dir = file.path(run_dir, "lpjml_inputs"),
  grid_source = c("centroid", "polity_fraction")
) {
  cli::cli_h2("Section 11: Livestock spatialization")
  grid_source <- rlang::arg_match(grid_source)

  livestock_data <- nanoparquet::read_parquet(
    file.path(input_dir, "livestock_country_data.parquet")
  )
  gridded_pasture <- nanoparquet::read_parquet(
    file.path(input_dir, "gridded_pasture.parquet")
  )
  gridded_cropland <- nanoparquet::read_parquet(
    file.path(input_dir, "gridded_cropland.parquet")
  )
  country_grid <- .load_spatialize_grid(input_dir, grid_source = grid_source)

  mapping_path <- .find_extdata_file("livestock_mapping.csv")
  livestock_mapping <- readr::read_csv(mapping_path, show_col_types = FALSE)
  species_proxy <- livestock_mapping |>
    dplyr::distinct(species_group, spatial_proxy)

  manure_pattern_path <- file.path(input_dir, "manure_pattern.parquet")
  manure_pattern <- NULL
  if (file.exists(manure_pattern_path)) {
    manure_pattern <- nanoparquet::read_parquet(manure_pattern_path)
  }

  years <- sort(unique(gridded_pasture$year))
  livestock_data <- dplyr::filter(livestock_data, year %in% years)

  grid <- make_target_grid()
  species_groups <- sort(unique(livestock_data$species_group))
  n_species <- length(species_groups)
  species_idx <- stats::setNames(seq_len(n_species), species_groups)

  ls_dir <- file.path(lpjml_out_dir, "livestock")
  dir.create(ls_dir, recursive = TRUE, showWarnings = FALSE)
  yr_label <- sprintf("%d-%d", min(years), max(years))

  ls_vars <- c(
    "heads",
    "enteric_ch4_kt",
    "manure_ch4_kt",
    "manure_n2o_kt",
    "manure_n_mg"
  )
  ls_units <- c(
    "1000 heads",
    "kt CH4 yr-1",
    "kt CH4 yr-1",
    "kt N2O yr-1",
    "Mg N yr-1"
  )
  nc_ls <- stats::setNames(
    purrr::map2(ls_vars, ls_units, \(v, u) {
      info <- .pft_nc_create(
        file.path(ls_dir, paste0("livestock_", v, "_", yr_label, ".nc")),
        v,
        paste("Gridded livestock", v),
        u,
        grid,
        seq_len(n_species),
        years
      )
      ncatt_put(info$nc, 0, "whep_method_grid_source", grid_source)
      info
    }),
    ls_vars
  )
  readr::write_csv(
    tibble::tibble(
      index = seq_len(n_species),
      species_group = species_groups
    ),
    file.path(ls_dir, "livestock_species_index.csv")
  )

  # Grassland livestock density (LSU/ha) input for the LPJmL grazing module,
  # written next to the landuse so run_lpjml() can wire it. Grazers = pasture and
  # rangeland species; LU per head from liv_lu_coefs (dairy 1.0, cattle 0.8,
  # sheep/goats 0.1, equines 0.8, camels 1.0).
  grazer_lu <- c(
    cattle_dairy = 1.0,
    cattle_non_dairy = 0.8,
    buffalo = 0.8,
    sheep_goats = 0.1,
    equines = 0.8,
    camels = 1.0
  )
  grazing_dir <- file.path(lpjml_out_dir, "landuse")
  dir.create(grazing_dir, recursive = TRUE, showWarnings = FALSE)
  nc_lsuha <- .lsuha_nc_create(
    file.path(grazing_dir, paste0("grassland_lsuha_", yr_label, ".nc")),
    grid,
    years
  )
  ncatt_put(nc_lsuha$nc, 0, "whep_method_grid_source", grid_source)

  chunk_size <- 20L
  year_chunks <- split(years, ceiling(seq_along(years) / chunk_size))

  cli::cli_alert_info(
    "Processing {length(years)} years in {length(year_chunks)} chunks"
  )

  summary_rows <- vector("list", length(year_chunks))
  grid_heads_rows <- vector("list", length(year_chunks))

  for (i in seq_along(year_chunks)) {
    chunk_years <- year_chunks[[i]]
    cli::cli_alert(
      "  Chunk {i}/{length(year_chunks)}: {min(chunk_years)}-{max(chunk_years)}"
    )
    chunk_result <- whep::build_gridded_livestock(
      livestock_data = dplyr::filter(livestock_data, year %in% chunk_years),
      gridded_pasture = dplyr::filter(gridded_pasture, year %in% chunk_years),
      gridded_cropland = dplyr::filter(gridded_cropland, year %in% chunk_years),
      country_grid = country_grid,
      species_proxy = species_proxy,
      manure_pattern = manure_pattern,
      glw_density = NULL
    )
    ls_dt <- coord_to_rowcol(data.table::as.data.table(chunk_result), grid)
    ls_dt[, species_pft := as.integer(species_idx[species_group])]

    for (v in ls_vars) {
      d <- .aggregate_livestock_cell_var(ls_dt, v)
      .pft_nc_write_chunk(
        nc_ls[[v]],
        d,
        chunk_years,
        years,
        grid,
        n_species
      )
    }

    lsuha_chunk <- .grassland_lsuha_chunk(
      ls_dt,
      dplyr::filter(gridded_pasture, year %in% chunk_years),
      grid,
      grazer_lu
    )
    if (!is.null(lsuha_chunk) && nrow(lsuha_chunk) > 0L) {
      .lsuha_nc_write_chunk(nc_lsuha, lsuha_chunk, chunk_years, years, grid)
    }

    summary_rows[[i]] <- dplyr::summarise(
      chunk_result,
      total_heads = round(sum(heads, na.rm = TRUE)),
      enteric_ch4_kt = round(sum(enteric_ch4_kt, na.rm = TRUE), 2),
      manure_ch4_kt = round(sum(manure_ch4_kt, na.rm = TRUE), 2),
      manure_n2o_kt = round(sum(manure_n2o_kt, na.rm = TRUE), 2),
      manure_n_mg = round(sum(manure_n_mg, na.rm = TRUE), 1),
      n_cells = dplyr::n_distinct(paste(lon, lat)),
      .by = c(year, species_group)
    )
    grid_heads_rows[[i]] <- dplyr::summarise(
      chunk_result,
      grid_heads = sum(heads, na.rm = TRUE),
      .by = year
    )
    rm(chunk_result, ls_dt)
    gc()
  }

  .finalise_nc_list(c(nc_ls, list(nc_lsuha)))

  country_totals <- dplyr::summarise(
    livestock_data,
    total_heads = sum(heads, na.rm = TRUE),
    .by = year
  )
  grid_totals <- dplyr::bind_rows(grid_heads_rows)
  check <- dplyr::inner_join(country_totals, grid_totals, by = "year") |>
    dplyr::mutate(heads_ratio = grid_heads / total_heads)
  heads_range <- range(check$heads_ratio, na.rm = TRUE)
  cli::cli_alert_info(
    "Heads conservation ratio: {round(heads_range[1], 4)} - {round(heads_range[2], 4)}"
  )

  summary_tbl <- dplyr::bind_rows(summary_rows) |>
    dplyr::arrange(year, species_group)
  readr::write_csv(summary_tbl, file.path(run_dir, "livestock_summary.csv"))

  cli::cli_alert_success("Livestock spatialization complete")
  invisible(NULL)
}


# ==== Main execution ===================================================

prepare_spatialize_all <- function(
  l_files_dir = "LPJmL_inputs",
  year_range = 1851:2023,
  target_res = 0.5,
  cru_version = NULL,
  grass_share_route = c("alias_map", "area_name"),
  irrig_rf_map = NULL,
  grid_source = c("centroid", "polity_fraction")
) {
  grid_source <- rlang::arg_match(grid_source)
  # For a quick test run use: year_range = 2000:2001
  #
  # Note on year_range upper bound: FAOSTAT QCL (faostat-production pin)
  # currently carries data through 2024; LUH2 v2h states.nc + management.nc
  # cover 850-2022, so years > 2022 reuse the 2022 LUH2 slice (handled by
  # the LUH2 reader). FAOSTAT-side data dominates the 2023+ values.
  cli::cli_h1("WHEP Spatialization Pipeline")

  if (!dir.exists(l_files_dir)) {
    cli::cli_abort("Directory does not exist: {.path {l_files_dir}}")
  }
  l_files_dir <- normalizePath(l_files_dir, mustWork = FALSE)
  output_dir <- file.path(l_files_dir, "whep", "inputs")
  run_dir <- file.path(l_files_dir, "whep")
  lpjml_out_dir <- file.path(run_dir, "lpjml_inputs")

  if (!dir.exists(output_dir)) {
    dir.create(output_dir, recursive = TRUE)
  }

  # Cache production data (shared by crops + livestock)
  prod <- .load_or_cache_production(output_dir, year_range)

  # Section 1: Country grid
  country_grid <- prepare_country_grid(l_files_dir, target_res)
  .save_parquet(country_grid, output_dir, "country_grid")

  # Section 1b: Cell x polity fractions (fractional crosswalk for the balance
  # modules; build_cell_polity() reads this parquet).
  cell_polity_fraction <- build_cell_polity_fraction(
    l_files_dir,
    country_grid,
    target_res
  )
  .save_parquet(cell_polity_fraction, output_dir, "cell_polity_fraction")

  # Section 5: MIRCA irrigation (run before country_areas so MIRCA
  # is available on the first pass)
  prepare_mirca_irrigation(l_files_dir, output_dir, country_grid, target_res)

  # Section 2: Country areas. Keyed on the reporting codes, like Section 8
  # (see `.crop_reporting_areas()`), so it reads the un-folded production.
  country_areas <- prepare_country_areas(
    l_files_dir,
    year_range,
    country_grid,
    target_res,
    .load_or_cache_production(
      output_dir,
      year_range,
      unfold_predecessor = "all"
    )
  )
  .save_parquet(country_areas, output_dir, "country_areas")

  # Section 3: Crop patterns
  crop_patterns <- prepare_crop_patterns(l_files_dir, target_res)
  .save_parquet(crop_patterns, output_dir, "crop_patterns")

  # Section 3b: Crop fertilizer patterns
  crop_fert <- prepare_crop_fert_patterns(l_files_dir, target_res)
  if (!is.null(crop_fert)) {
    .save_parquet(crop_fert, output_dir, "crop_fertilizer_patterns")
  }

  # Section 4: Gridded cropland + type_cropland
  gridded_cropland <- prepare_gridded_cropland(
    l_files_dir,
    year_range,
    target_res,
    output_dir = output_dir
  )
  .save_parquet(gridded_cropland, output_dir, "gridded_cropland")

  # Section 4b: Multi-cropping factor (needs country_areas + type_cropland)
  prepare_multicropping(l_files_dir, output_dir)

  # Section 6: Yield inputs
  prepare_yield_inputs(
    l_files_dir,
    output_dir,
    target_res,
    year_range = year_range,
    prod = prod
  )

  # Section 7: Nitrogen inputs
  prepare_nitrogen_inputs(
    l_files_dir,
    output_dir,
    year_range,
    prod = prod,
    grass_share_route = grass_share_route
  )

  # Section 8: Livestock inputs. Not handed `prod`: it reads production in
  # the reporting vocabulary the year-aware grid carries, a second cache
  # (see `.livestock_reporting_areas()`).
  prepare_livestock_inputs(
    l_files_dir,
    output_dir,
    year_range,
    target_res
  )

  # Section 9: Hydrology + Soil — write NC directly, no intermediary parquets
  drainage_dt <- prepare_hydrology_inputs(
    l_files_dir,
    output_dir,
    lpjml_out_dir
  )
  prepare_soil_inputs(l_files_dir, output_dir, lpjml_out_dir, target_res)

  # Section 9c: Population density (LPJmL popdens, ISIMIP3a)
  prepare_popdens_input(l_files_dir, lpjml_out_dir)

  # Section 10a: Write static LPJmL inputs (GADM, routing, deposition)
  write_lpjml_static_inputs(
    output_dir,
    lpjml_out_dir,
    drainage_dt,
    export_years = year_range
  )

  # Section 10b: LPJmL 6.x mandatory static inputs (kbf, slope, hydrotopes).
  # Skipped unless PIK's standard input set is available, since 5.9.7 does not
  # read these and a 5.9.7-only setup should still build end to end.
  if (nzchar(Sys.getenv("WHEP_LPJML_STOCK_DIR"))) {
    prepare_lpjml6_static_inputs(output_dir, lpjml_out_dir)
  } else {
    cli::cli_alert_info(
      "Section 10b: {.envvar WHEP_LPJML_STOCK_DIR} unset — skipping LPJmL 6.x
       static inputs (required only for LPJmL 6.x runs)"
    )
  }

  # Section 9d: Climate forcing derived from the raw CRU/CO2/wind downloads.
  # Runs after 10a because the CRU gap fill needs the grid file 10a writes.
  prepare_climate_inputs(
    l_files_dir,
    lpjml_out_dir,
    cru_version = cru_version,
    grid_path = file.path(lpjml_out_dir, "gadm", "grid_gadm_30arcmin.nc"),
    target_years = year_range[year_range >= 1901L]
  )

  # Section 10: Run crop spatialization
  run_crop_spatialize(
    run_dir,
    output_dir,
    year_range,
    lpjml_out_dir,
    irrig_rf_map = irrig_rf_map,
    grid_source = grid_source
  )

  # Section 11: Run livestock spatialization
  run_livestock_spatialize(
    run_dir,
    output_dir,
    lpjml_out_dir,
    grid_source = grid_source
  )

  cli::cli_alert_success("Pipeline complete")
}

# Run if executed directly (not just sourced)
if (sys.nframe() == 0L) {
  stop(
    "Call prepare_spatialize_all() with the path to your L_files directory, e.g.:\n",
    "  prepare_spatialize_all(\"/path/to/L_files\")"
  )
}
