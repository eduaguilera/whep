# read_lpjml_regime_yield(): the LPJmL rainfed and irrigated per-stand crop
# yields behind the regime split of #1233. Fully offline: the reader is fed
# injected tibbles, mocked readers or a tiny NetCDF written to a temp dir.
# Nothing here reaches a WHEP_* path.

.lrg_band_names <- function() {
  path <- system.file("extdata", "lpjml_cft_bands.csv", package = "whep")
  bands <- utils::read.csv(path, stringsAsFactors = FALSE)
  bands$band_name[bands$output == "pft_harvestc"]
}

# Injected inputs in the shape the two run readers return: every one of the
# 32 bands in every cell, zero unless `harvest`/`frac` (named by band) set it.
.lrg_inputs <- function(
  harvest = numeric(),
  frac = numeric(),
  lon = 10.25,
  lat = 45.25,
  year = 2010L
) {
  names_pft <- .lrg_band_names()
  grid <- tidyr::expand_grid(
    tibble::tibble(lon = lon, lat = lat),
    year = year,
    npft = seq_along(names_pft)
  ) |>
    dplyr::mutate(name_pft = names_pft[.data$npft])
  h <- unname(harvest[grid$name_pft])
  f <- unname(frac[grid$name_pft])
  list(
    harvestc = dplyr::mutate(grid, value = dplyr::coalesce(h, 0)),
    stand_frac = grid |>
      dplyr::transmute(
        lon,
        lat,
        year,
        band = .data$npft,
        value = dplyr::coalesce(f, 0),
        band_name = .data$name_pft
      )
  )
}

testthat::test_that("the yield is the per-stand harvest, not divided again", {
  # pft_harvestc is already per m2 of the band's own stand (see the header of
  # R/lpjml_regime_yield.R), so a stand fraction of 0.2 must not inflate
  # 100 gC/m2 to 500.
  data <- .lrg_inputs(
    harvest = c("rainfed maize" = 100, "irrigated maize" = 150),
    frac = c("rainfed maize" = 0.2, "irrigated maize" = 0.05)
  )
  out <- whep:::.lrg_crop_yield(data = data)
  testthat::expect_identical(nrow(out), 1L)
  testthat::expect_identical(out$lpjml_crop, "maize")
  testthat::expect_identical(out$yield_rainfed, 100)
  testthat::expect_identical(out$yield_irrigated, 150)
})

testthat::test_that("a regime with no stand is NA; a failed stand stays 0", {
  data <- .lrg_inputs(
    harvest = c("rainfed rice" = 80, "rainfed pulses" = 0),
    frac = c(
      "rainfed rice" = 0.3,
      "rainfed pulses" = 0.1,
      "irrigated pulses" = 0.1
    )
  )
  out <- whep:::.lrg_crop_yield(data = data)
  rice <- out[out$lpjml_crop == "rice", ]
  pulses <- out[out$lpjml_crop == "pulses", ]
  testthat::expect_identical(rice$yield_rainfed, 80)
  testthat::expect_true(is.na(rice$yield_irrigated))
  # Both pulse stands have area; neither harvested anything.
  testthat::expect_identical(pulses$yield_rainfed, 0)
  testthat::expect_identical(pulses$yield_irrigated, 0)
  # A crop with no stand in either regime gets no row at all.
  testthat::expect_setequal(out$lpjml_crop, c("rice", "pulses"))
})

testthat::test_that("harvest on a band with no area does not make a yield", {
  data <- .lrg_inputs(
    harvest = c("rainfed maize" = 90, "irrigated maize" = 500),
    frac = c("rainfed maize" = 0.4)
  )
  out <- whep:::.lrg_crop_yield(data = data)
  testthat::expect_identical(out$yield_rainfed, 90)
  testthat::expect_true(is.na(out$yield_irrigated))
})

testthat::test_that("non-crop and catch-all bands never become a crop", {
  data <- .lrg_inputs(
    harvest = c(
      "rainfed grassland" = 40,
      "irrigated others" = 120,
      "rainfed biomass grass" = 300
    ),
    frac = c(
      "rainfed grassland" = 0.5,
      "irrigated others" = 0.1,
      "rainfed biomass grass" = 0.1
    )
  )
  out <- whep:::.lrg_crop_yield(data = data)
  testthat::expect_identical(nrow(out), 0L)
  testthat::expect_identical(
    names(out),
    names(whep:::.lrg_crop_prototype())
  )
})

testthat::test_that("the others stand is kept only on request", {
  data <- .lrg_inputs(
    harvest = c(
      "rainfed others" = 60,
      "irrigated others" = 120,
      "rainfed grassland" = 40
    ),
    frac = c(
      "rainfed others" = 0.2,
      "irrigated others" = 0.1,
      "rainfed grassland" = 0.5
    )
  )
  out <- whep:::.lrg_crop_yield(data = data, include_others = TRUE)
  # Grassland stays out: only the catch-all crop stand is added.
  testthat::expect_identical(out$lpjml_crop, "others")
  testthat::expect_identical(out$yield_rainfed, 60)
  testthat::expect_identical(out$yield_irrigated, 120)
  testthat::expect_identical(out$stand_frac_rainfed, 0.2)
  testthat::expect_identical(out$stand_frac_irrigated, 0.1)
  testthat::expect_identical(
    names(out),
    names(whep:::.lrg_crop_prototype())
  )
})

testthat::test_that("an absent stand has no stand fraction either", {
  data <- .lrg_inputs(
    harvest = c("rainfed maize" = 90),
    frac = c("rainfed maize" = 0.4)
  )
  out <- whep:::.lrg_crop_yield(data = data)
  testthat::expect_identical(out$stand_frac_rainfed, 0.4)
  testthat::expect_true(is.na(out$stand_frac_irrigated))
})

testthat::test_that("include_others expands others to its cft_mapping items", {
  data <- .lrg_inputs(
    harvest = c("rainfed others" = 60, "rainfed maize" = 90),
    frac = c("rainfed others" = 0.2, "rainfed maize" = 0.3)
  )
  with_others <- whep::read_lpjml_regime_yield(
    data = data,
    include_others = TRUE
  )
  without <- whep::read_lpjml_regime_yield(data = data)
  others_items <- as.integer(
    whep::cft_mapping$item_prod_code[whep::cft_mapping$cft_lpjml == "others"]
  )
  testthat::expect_setequal(
    with_others$item_prod_code[with_others$lpjml_crop == "others"],
    others_items
  )
  testthat::expect_false("others" %in% without$lpjml_crop)
  # The default output keeps its documented columns.
  testthat::expect_identical(names(with_others), names(without))
  testthat::expect_false("stand_frac_rainfed" %in% names(without))
})

testthat::test_that("each LPJmL crop expands to its production items", {
  testthat::skip_if_not_installed("pointblank")
  data <- .lrg_inputs(
    harvest = c("rainfed temperate cereals" = 200),
    frac = c("rainfed temperate cereals" = 0.3)
  )
  out <- whep::read_lpjml_regime_yield(data = data)
  expected <- whep::cft_mapping$item_prod_code[
    whep::cft_mapping$cft_lpjml == "temperate_cereals"
  ]
  testthat::expect_setequal(out$item_prod_code, as.integer(expected))
  testthat::expect_true(all(out$yield_rainfed == 200))
  wheat <- out[out$item_prod_code == 15L, ]
  testthat::expect_identical(wheat$item_cbs_code, 2511L)
  pointblank::expect_col_vals_not_null(out, "item_cbs_code")
})

testthat::test_that("every crop-specific cft_mapping entry resolves to a band", {
  testthat::skip_if_not_installed("pointblank")
  items <- whep:::.lrg_item_bands()
  mapped <- whep::cft_mapping[whep::cft_mapping$cft_lpjml != "others", ]
  # A renamed CFT in either table would silently drop its items; this pins
  # that all 41 crop-specific items find a band, and "others" finds none.
  testthat::expect_identical(nrow(items), 41L)
  testthat::expect_setequal(
    items$item_prod_code,
    as.integer(mapped$item_prod_code)
  )
  testthat::expect_identical(length(unique(items$lpjml_crop)), 12L)
  testthat::expect_identical(anyDuplicated(items$item_prod_code), 0L)
  pointblank::expect_col_vals_not_null(items, "item_cbs_code")
})

testthat::test_that("years before 1901 are stamped as recycled climate", {
  data <- .lrg_inputs(
    harvest = c("rainfed maize" = 90),
    frac = c("rainfed maize" = 0.4),
    year = c(1900L, 1901L)
  )
  out <- whep:::.lrg_crop_yield(data = data)
  testthat::expect_identical(
    out$method_regime_yield[order(out$year)],
    c("lpjml_band_harvest_recycled_climate", "lpjml_band_harvest")
  )
  one <- whep:::.lrg_crop_yield(years = 1901L, data = data)
  testthat::expect_identical(one$year, 1901L)
})

testthat::test_that("a run missing a crop band aborts rather than guessing", {
  data <- .lrg_inputs(
    harvest = c("rainfed maize" = 90),
    frac = c("rainfed maize" = 0.4)
  )
  data$harvestc <- dplyr::filter(
    data$harvestc,
    .data$name_pft != "irrigated sugarcane"
  )
  testthat::expect_error(
    whep:::.lrg_crop_yield(data = data),
    class = "whep_lpjml_regime_yield_bands"
  )
})

testthat::test_that("a stand with area but no harvest value aborts", {
  data <- .lrg_inputs(
    harvest = c("rainfed maize" = 90),
    frac = c("rainfed maize" = 0.4, "irrigated maize" = 0.1)
  )
  data$harvestc <- dplyr::filter(
    data$harvestc,
    !(.data$name_pft == "irrigated maize")
  ) |>
    dplyr::bind_rows(
      tibble::tibble(
        lon = 10.25,
        lat = 45.25,
        year = 2010L,
        npft = 19L,
        name_pft = "irrigated maize",
        value = NA_real_
      )
    )
  testthat::expect_error(
    whep:::.lrg_crop_yield(data = data),
    class = "whep_lpjml_regime_yield_gap"
  )
})

testthat::test_that("with no run directory the reader reads the pinned layer", {
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  seen <- new.env()
  pinned <- tibble::tribble(
    ~lon, ~lat, ~year, ~lpjml_crop, ~yield_rainfed, ~yield_irrigated,
    ~stand_frac_rainfed, ~stand_frac_irrigated, ~method_regime_yield,
    0.25, 40.25, 2010L, "maize", 400, 600, 0.2, 0.1, "lpjml_band_harvest",
    0.25, 40.25, 2010L, "others", 100, 150, 0.1, 0.0, "lpjml_band_harvest",
    0.25, 40.25, 2011L, "maize", 420, 610, 0.2, 0.1, "lpjml_band_harvest"
  )
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) {
      seen$alias <- pin_alias
      data.table::as.data.table(pinned)
    },
    .package = "whep"
  )
  crops <- whep:::.lrg_crop_yield(years = 2010L)
  testthat::expect_equal(seen$alias, "lpjml-crop-regime-yield")
  testthat::expect_equal(crops$lpjml_crop, "maize")
  testthat::expect_equal(crops$year, 2010L)
  with_others <- whep:::.lrg_crop_yield(years = 2010L, include_others = TRUE)
  testthat::expect_setequal(with_others$lpjml_crop, c("maize", "others"))
})

testthat::test_that("a named but missing run directory aborts, never reads the pin", {
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  testthat::expect_error(
    whep::read_lpjml_regime_yield(
      years = 2010L,
      run_dir = file.path(withr::local_tempdir(), "absent")
    ),
    class = "whep_lpjml_regime_yield_no_run"
  )
})

testthat::test_that("a run directory without pft_harvestc.nc aborts", {
  dir <- withr::local_tempdir()
  file.create(file.path(dir, "cftfrac.nc"))
  testthat::expect_error(
    whep::read_lpjml_regime_yield(years = 2010L, run_dir = dir),
    class = "whep_lpjml_regime_yield_no_run"
  )
})

testthat::test_that("the run path reads each year from the given run", {
  dir <- withr::local_tempdir()
  file.create(file.path(dir, c("pft_harvestc.nc", "cftfrac.nc")))
  seen <- new.env()
  seen$dirs <- character()
  seen$years <- integer()
  testthat::local_mocked_bindings(
    read_lpjml_npp = function(var, years, run_dir, ...) {
      seen$dirs <- c(seen$dirs, run_dir)
      seen$years <- c(seen$years, years)
      .lrg_inputs(
        harvest = c("rainfed maize" = 90),
        frac = c("rainfed maize" = 0.4),
        year = years
      )$harvestc
    },
    read_lpjml_hydrology = function(var, run_dir, years, ...) {
      seen$dirs <- c(seen$dirs, run_dir)
      .lrg_inputs(
        harvest = c("rainfed maize" = 90),
        frac = c("rainfed maize" = 0.4),
        year = years
      )$stand_frac
    }
  )
  out <- whep::read_lpjml_regime_yield(years = c(1990L, 2010L), run_dir = dir)
  testthat::expect_identical(seen$years, c(1990L, 2010L))
  testthat::expect_true(all(seen$dirs == dir))
  testthat::expect_setequal(out$year, c(1990L, 2010L))
  testthat::expect_setequal(out$lpjml_crop, "maize")
})

# A tiny run directory: pft_harvestc.nc and cftfrac.nc for 2 cells x 32
# bands x 2 years, with the harvest file's bands in REVERSED order so that a
# positional join would pair every band with the wrong crop.
.lrg_write_run <- function(first_year = 1900L) {
  dir <- withr::local_tempdir(.local_envir = parent.frame())
  names_pft <- .lrg_band_names()
  lon <- c(10.25, 10.75)
  lat <- 45.25
  n_year <- 2L
  frac <- array(0, dim = c(2, 1, 32, n_year))
  harv <- array(0, dim = c(2, 1, 32, n_year))
  rm <- match("rainfed maize", names_pft)
  im <- match("irrigated maize", names_pft)
  frac[1, 1, rm, ] <- 0.3
  frac[1, 1, im, ] <- 0.1
  frac[2, 1, rm, ] <- 0.2
  harv[1, 1, rm, ] <- c(120, 130)
  harv[1, 1, im, ] <- c(200, 210)
  harv[2, 1, rm, ] <- c(50, 60)
  rev_idx <- rev(seq_along(names_pft))
  .lrg_write_cube(dir, "cftfrac.nc", "CFTfrac", frac, names_pft, first_year)
  .lrg_write_cube(
    dir,
    "pft_harvestc.nc",
    "harvestc",
    harv[,, rev_idx, , drop = FALSE],
    names_pft[rev_idx],
    first_year
  )
  dir
}

.lrg_write_cube <- function(dir, file, var_name, vals, names_pft, first_year) {
  testthat::skip_if_not_installed("ncdf4")
  dim_lon <- ncdf4::ncdim_def("lon", "degrees_east", c(10.25, 10.75))
  dim_lat <- ncdf4::ncdim_def("lat", "degrees_north", 45.25)
  dim_pft <- ncdf4::ncdim_def("npft", "", seq_along(names_pft))
  dim_time <- ncdf4::ncdim_def(
    "time",
    paste0("years since ", first_year, "-1-1"),
    seq_len(dim(vals)[4]) - 1L
  )
  dim_char <- ncdf4::ncdim_def(
    "len",
    "",
    seq_len(max(nchar(names_pft))),
    create_dimvar = FALSE
  )
  name_var <- ncdf4::ncvar_def(
    "NamePFT",
    "",
    list(dim_char, dim_pft),
    prec = "char"
  )
  var <- ncdf4::ncvar_def(
    var_name,
    "",
    list(dim_lon, dim_lat, dim_pft, dim_time),
    missval = -9999
  )
  nc <- ncdf4::nc_create(file.path(dir, file), list(name_var, var))
  ncdf4::ncvar_put(nc, var, vals)
  ncdf4::ncvar_put(nc, name_var, names_pft)
  ncdf4::nc_close(nc)
}

testthat::test_that("a real NetCDF run joins the two files by band name", {
  testthat::skip_if_not_installed("ncdf4")
  dir <- .lrg_write_run(first_year = 1900L)
  out <- whep:::.lrg_crop_yield(run_dir = dir)
  out <- out[order(out$year, out$lon), ]
  testthat::expect_identical(out$year, c(1900L, 1900L, 1901L, 1901L))
  testthat::expect_identical(out$lpjml_crop, rep("maize", 4L))
  testthat::expect_identical(out$yield_rainfed, c(120, 50, 130, 60))
  testthat::expect_identical(
    out$yield_irrigated,
    c(200, NA_real_, 210, NA_real_)
  )
  testthat::expect_identical(
    out$method_regime_yield,
    rep(
      c("lpjml_band_harvest_recycled_climate", "lpjml_band_harvest"),
      each = 2
    )
  )
  one <- whep::read_lpjml_regime_yield(years = 1901L, run_dir = dir)
  testthat::expect_true(all(one$year == 1901L))
  testthat::expect_setequal(one$item_prod_code, c(56L, 446L))
})

testthat::test_that("the example returns the documented schema", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::read_lpjml_regime_yield(example = TRUE)
  testthat::expect_s3_class(out, "tbl_df")
  testthat::expect_identical(
    names(out),
    c(
      "lon",
      "lat",
      "year",
      "item_prod_code",
      "item_cbs_code",
      "lpjml_crop",
      "yield_rainfed",
      "yield_irrigated",
      "method_regime_yield"
    )
  )
  pointblank::expect_col_vals_in_set(
    out,
    "method_regime_yield",
    c("lpjml_band_harvest", "lpjml_band_harvest_recycled_climate")
  )
  testthat::expect_type(out$yield_irrigated, "double")
  testthat::expect_type(out$item_prod_code, "integer")
})

testthat::test_that("lpjml regime yield preserves dt immutability, access, multi-year LUT, and fallback", {
  # Multi-year scrambled inputs exercise n_yr > 1 LUT path and dt immutability
  inp <- .lrg_inputs(
    harvest = c("rainfed maize" = 110, "irrigated maize" = 175),
    frac = c("rainfed maize" = 0.25, "irrigated maize" = 0.10),
    year = c(1900L, 2010L)
  )
  dt_inp <- list(
    harvestc = data.table::as.data.table(inp$harvestc[
      rev(seq_len(nrow(inp$harvestc))),
    ]),
    stand_frac = data.table::as.data.table(inp$stand_frac)
  )
  dt_inp$harvestc[, year := as.numeric(year)]
  hc_snap <- data.table::copy(dt_inp$harvestc)
  sf_snap <- data.table::copy(dt_inp$stand_frac)

  out <- whep::read_lpjml_regime_yield(data = dt_inp)
  testthat::expect_identical(dt_inp$harvestc, hc_snap)
  testthat::expect_identical(dt_inp$stand_frac, sf_snap)
  testthat::expect_null(attr(out, ".internal.selfref"))
  testthat::expect_setequal(out$year, c(1900, 2010))
  testthat::expect_true(all(out$yield_rainfed == 110))
  testthat::expect_true(all(out$yield_irrigated == 175))

  # All-zero stand_frac returns 0-row schema from read_lpjml_regime_yield
  zero_inp <- .lrg_inputs()
  zero_out <- whep::read_lpjml_regime_yield(data = zero_inp)
  testthat::expect_identical(nrow(zero_out), 0L)
  testthat::expect_identical(names(zero_out), names(out))

  # Duplicate harvestc key triggers data.table fallback path without error
  dup_inp <- .lrg_inputs(
    harvest = c("rainfed maize" = 90),
    frac = c("rainfed maize" = 0.3)
  )
  extra_row <- dup_inp$harvestc[dup_inp$harvestc$name_pft == "rainfed rice", ]
  dup_inp$harvestc <- dplyr::bind_rows(dup_inp$harvestc, extra_row)
  dup_out <- whep:::.lrg_crop_yield(data = dup_inp)
  testthat::expect_identical(nrow(dup_out), 1L)
  testthat::expect_identical(dup_out$yield_rainfed, 90)

  # Restricted provenance propagates through crop_yield and expand_items
  res_inp <- .lrg_inputs(
    harvest = c("rainfed maize" = 90),
    frac = c("rainfed maize" = 0.3)
  )
  res_inp$harvestc <- res_inp$harvestc |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()
  res_out <- whep::read_lpjml_regime_yield(data = res_inp)
  testthat::expect_identical(whep::whep_data_access(res_out), "restricted")
  testthat::expect_s3_class(res_out, "whep_restricted_tbl")
  testthat::expect_null(attr(res_out, ".internal.selfref"))
})

testthat::test_that("scaling, regime independence, harvest conservation, and idempotency hold", {
  base_data <- .lrg_inputs(
    harvest = c(
      "rainfed maize" = 120,
      "irrigated maize" = 260,
      "rainfed rice" = 180,
      "irrigated temperate cereals" = 310
    ),
    frac = c(
      "rainfed maize" = 0.25,
      "irrigated maize" = 0.10,
      "rainfed rice" = 0.15,
      "irrigated temperate cereals" = 0.20
    ),
    lon = c(10.25, 10.75),
    lat = c(45.25, 45.75),
    year = c(1900L, 2010L)
  )
  crop_base <- whep:::.lrg_crop_yield(data = base_data) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$lpjml_crop)
  item_base <- whep::read_lpjml_regime_yield(data = base_data) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$item_prod_code)

  # Idempotency on repeated calls.
  testthat::expect_identical(
    whep::read_lpjml_regime_yield(data = base_data) |>
      dplyr::arrange(.data$lon, .data$lat, .data$year, .data$item_prod_code),
    item_base
  )

  # Linear scaling of harvestc scales both regime yields by k while keeping
  # stand fractions invariant.
  k <- 1.75
  scaled_h <- base_data
  scaled_h$harvestc <- dplyr::mutate(
    base_data$harvestc,
    value = .data$value * k
  )
  crop_k <- whep:::.lrg_crop_yield(data = scaled_h) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$lpjml_crop)
  testthat::expect_equal(
    crop_k$yield_rainfed,
    crop_base$yield_rainfed * k,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    crop_k$yield_irrigated,
    crop_base$yield_irrigated * k,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    crop_k$stand_frac_rainfed,
    crop_base$stand_frac_rainfed
  )
  testthat::expect_identical(
    crop_k$stand_frac_irrigated,
    crop_base$stand_frac_irrigated
  )

  # Scaling positive stand fractions leaves per-stand yields strictly invariant.
  scaled_sf <- base_data
  scaled_sf$stand_frac <- dplyr::mutate(
    base_data$stand_frac,
    value = .data$value * 0.5
  )
  crop_sf <- whep:::.lrg_crop_yield(data = scaled_sf) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$lpjml_crop)
  testthat::expect_identical(crop_sf$yield_rainfed, crop_base$yield_rainfed)
  testthat::expect_identical(crop_sf$yield_irrigated, crop_base$yield_irrigated)
  testthat::expect_equal(
    crop_sf$stand_frac_rainfed,
    crop_base$stand_frac_rainfed * 0.5,
    tolerance = 1e-12
  )

  # Regime independence: changing irrigated maize harvest moves only
  # yield_irrigated and never yield_rainfed.
  bump_ir <- base_data
  bump_ir$harvestc <- dplyr::mutate(
    base_data$harvestc,
    value = dplyr::if_else(
      .data$name_pft == "irrigated maize",
      .data$value + 50,
      .data$value
    )
  )
  crop_bump <- whep:::.lrg_crop_yield(data = bump_ir) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$lpjml_crop)
  testthat::expect_identical(crop_bump$yield_rainfed, crop_base$yield_rainfed)
  maize_rows <- crop_bump$lpjml_crop == "maize"
  testthat::expect_equal(
    crop_bump$yield_irrigated[maize_rows],
    crop_base$yield_irrigated[maize_rows] + 50
  )

  # Stand-weighted harvest conservation: sum of yield * stand_frac over both
  # regimes reproduces total crop-band harvest * stand_frac from inputs.
  out_weighted <- sum(
    dplyr::coalesce(crop_base$yield_rainfed * crop_base$stand_frac_rainfed, 0) +
      dplyr::coalesce(
        crop_base$yield_irrigated * crop_base$stand_frac_irrigated,
        0
      )
  )
  crop_band_names <- whep:::.lrg_crop_bands(include_others = FALSE)$band_name
  in_weighted <- base_data$harvestc |>
    dplyr::filter(.data$name_pft %in% crop_band_names) |>
    dplyr::inner_join(
      dplyr::rename(base_data$stand_frac, frac = "value"),
      by = c("lon", "lat", "year", "name_pft" = "band_name")
    ) |>
    dplyr::summarise(total = sum(.data$value * .data$frac)) |>
    dplyr::pull("total")
  testthat::expect_equal(out_weighted, in_weighted, tolerance = 1e-12)

  # Item expansion gives every item in a CFT identical yields and exact counts.
  item_map <- whep:::.lrg_item_bands(include_others = FALSE)
  counts <- dplyr::count(item_map, .data$lpjml_crop, name = "n_items")
  expected_rows <- crop_base |>
    dplyr::left_join(counts, by = "lpjml_crop") |>
    dplyr::summarise(n = sum(.data$n_items)) |>
    dplyr::pull("n")
  testthat::expect_identical(nrow(item_base), expected_rows)
  joined_back <- item_base |>
    dplyr::left_join(
      dplyr::select(
        crop_base,
        "lon",
        "lat",
        "year",
        "lpjml_crop",
        ref_rf = "yield_rainfed",
        ref_ir = "yield_irrigated"
      ),
      by = c("lon", "lat", "year", "lpjml_crop")
    )
  testthat::expect_identical(joined_back$yield_rainfed, joined_back$ref_rf)
  testthat::expect_identical(joined_back$yield_irrigated, joined_back$ref_ir)
})

testthat::test_that("edge cases: non-finite values, LUT/DT parity, env var, and provenance", {
  # Missing crop band in stand_frac aborts with whep_lpjml_regime_yield_bands.
  miss_sf <- .lrg_inputs(
    harvest = c("rainfed maize" = 90),
    frac = c("rainfed maize" = 0.4)
  )
  miss_sf$stand_frac <- dplyr::filter(
    miss_sf$stand_frac,
    .data$band_name != "rainfed maize"
  )
  testthat::expect_error(
    whep:::.lrg_crop_yield(data = miss_sf),
    class = "whep_lpjml_regime_yield_bands"
  )

  # Inf, -Inf, and NaN harvest on an active stand abort; non-finite harvest on
  # a zero-area stand does not abort.
  for (bad_val in c(Inf, -Inf, NaN)) {
    bad_h <- .lrg_inputs(
      harvest = c("rainfed maize" = 100),
      frac = c("rainfed maize" = 0.2)
    )
    bad_h$harvestc$value[bad_h$harvestc$name_pft == "rainfed maize"] <- bad_val
    testthat::expect_error(
      whep:::.lrg_crop_yield(data = bad_h),
      class = "whep_lpjml_regime_yield_gap"
    )
  }
  zero_area_inf <- .lrg_inputs(
    harvest = c("rainfed maize" = 100, "irrigated maize" = Inf),
    frac = c("rainfed maize" = 0.2)
  )
  out_zi <- whep:::.lrg_crop_yield(data = zero_area_inf)
  testthat::expect_identical(out_zi$yield_rainfed, 100)
  testthat::expect_true(is.na(out_zi$yield_irrigated))

  # NA, NaN, Inf, and negative stand_frac rows are excluded as non-active.
  bad_sf <- .lrg_inputs(
    harvest = c(
      "rainfed maize" = 100,
      "irrigated maize" = 120,
      "rainfed rice" = 80,
      "irrigated rice" = 90
    )
  )
  sf_bn <- bad_sf$stand_frac$band_name
  bad_sf$stand_frac$value[sf_bn == "rainfed maize"] <- NA_real_
  bad_sf$stand_frac$value[sf_bn == "irrigated maize"] <- NaN
  bad_sf$stand_frac$value[sf_bn == "rainfed rice"] <- Inf
  bad_sf$stand_frac$value[sf_bn == "irrigated rice"] <- -0.2
  testthat::expect_identical(nrow(whep:::.lrg_crop_yield(data = bad_sf)), 0L)

  # Multi-cell, multi-year parity between LUT fast path and data.table
  # fallback (triggered by a harmless duplicate on an inactive band).
  multi <- .lrg_inputs(
    harvest = c(
      "rainfed maize" = 110,
      "irrigated maize" = 180,
      "rainfed pulses" = 45
    ),
    frac = c(
      "rainfed maize" = 0.2,
      "irrigated maize" = 0.05,
      "rainfed pulses" = 0.1
    ),
    lon = c(10.25, 10.75),
    lat = c(45.25, 45.75),
    year = c(1900L, 1901L)
  )
  lut_out <- whep:::.lrg_crop_yield(data = multi) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$lpjml_crop)
  fb_data <- multi
  inactive <- fb_data$harvestc[fb_data$harvestc$name_pft == "rainfed rice", ]
  fb_data$harvestc <- dplyr::bind_rows(fb_data$harvestc, inactive[1L, ])
  fb_out <- whep:::.lrg_crop_yield(data = fb_data) |>
    dplyr::arrange(.data$lon, .data$lat, .data$year, .data$lpjml_crop)
  testthat::expect_identical(fb_out, lut_out)

  # Missing cftfrac.nc in run_dir aborts with whep_lpjml_regime_yield_no_run.
  dir_no_sf <- withr::local_tempdir()
  file.create(file.path(dir_no_sf, "pft_harvestc.nc"))
  testthat::expect_error(
    whep::read_lpjml_regime_yield(years = 2010L, run_dir = dir_no_sf),
    class = "whep_lpjml_regime_yield_no_run"
  )

  # WHEP_LPJML_RUN_DIR pointing to an absent path aborts rather than falling
  # back to the pin.
  withr::with_envvar(
    c(WHEP_LPJML_RUN_DIR = file.path(withr::local_tempdir(), "missing_run")),
    testthat::expect_error(
      whep::read_lpjml_regime_yield(years = 2010L),
      class = "whep_lpjml_regime_yield_no_run"
    )
  )

  # Filtering data to an absent year returns 0 rows and preserves provenance.
  res_sf <- .lrg_inputs(
    harvest = c("rainfed maize" = 90),
    frac = c("rainfed maize" = 0.3)
  )
  res_sf$stand_frac <- res_sf$stand_frac |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()
  out_sf_res <- whep::read_lpjml_regime_yield(data = res_sf)
  testthat::expect_identical(whep::whep_data_access(out_sf_res), "restricted")
  out_miss_yr <- whep::read_lpjml_regime_yield(years = 2050L, data = res_sf)
  testthat::expect_identical(nrow(out_miss_yr), 0L)
  testthat::expect_identical(names(out_miss_yr), names(out_sf_res))
  testthat::expect_identical(whep::whep_data_access(out_miss_yr), "restricted")

  # All-zero stand_frac with restricted provenance still preserves provenance.
  zero_res <- .lrg_inputs()
  zero_res$stand_frac <- zero_res$stand_frac |>
    dplyr::mutate(data_access = "restricted") |>
    whep::whep_carry_access()
  out_zr <- whep::read_lpjml_regime_yield(data = zero_res)
  testthat::expect_identical(nrow(out_zr), 0L)
  testthat::expect_identical(whep::whep_data_access(out_zr), "restricted")

  # Pinned read returning whep_restricted_dt propagates provenance cleanly.
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  pin_dt <- data.table::as.data.table(tibble::tribble(
    ~lon, ~lat, ~year, ~lpjml_crop, ~yield_rainfed, ~yield_irrigated,
    ~stand_frac_rainfed, ~stand_frac_irrigated, ~method_regime_yield,
    0.25, 40.25, 2010L, "maize", 400, 600, 0.2, 0.1, "lpjml_band_harvest"
  ))
  pin_dt <- whep::whep_carry_access(
    dplyr::mutate(pin_dt, data_access = "restricted")
  )
  testthat::local_mocked_bindings(
    .read_input = function(pin_alias, years = NULL, year_col = NULL) pin_dt,
    .package = "whep"
  )
  pin_out <- whep::read_lpjml_regime_yield(years = 2010L)
  testthat::expect_identical(whep::whep_data_access(pin_out), "restricted")
  testthat::expect_s3_class(pin_out, "whep_restricted_tbl")
  testthat::expect_null(attr(pin_out, ".internal.selfref"))

  # Boundary years in .lrg_method(), including NA.
  testthat::expect_identical(
    whep:::.lrg_method(c(1750L, 1900L, 1901L, 2023L, NA_integer_)),
    c(
      "lpjml_band_harvest_recycled_climate",
      "lpjml_band_harvest_recycled_climate",
      "lpjml_band_harvest",
      "lpjml_band_harvest",
      NA_character_
    )
  )
})

testthat::test_that("single-year NetCDF run auto-discovers its single year via env var", {
  testthat::skip_if_not_installed("ncdf4")
  dir <- withr::local_tempdir()
  names_pft <- .lrg_band_names()
  frac <- array(0, dim = c(2, 1, 32, 1))
  harv <- array(0, dim = c(2, 1, 32, 1))
  rm <- match("rainfed maize", names_pft)
  im <- match("irrigated maize", names_pft)
  frac[1, 1, rm, 1] <- 0.25
  frac[1, 1, im, 1] <- 0.10
  harv[1, 1, rm, 1] <- 145
  harv[1, 1, im, 1] <- 220
  .lrg_write_cube(dir, "cftfrac.nc", "CFTfrac", frac, names_pft, 1901L)
  .lrg_write_cube(dir, "pft_harvestc.nc", "harvestc", harv, names_pft, 1901L)

  withr::local_envvar(WHEP_LPJML_RUN_DIR = dir)
  out <- whep::read_lpjml_regime_yield()
  testthat::expect_true(all(out$year == 1901L))
  testthat::expect_true(all(out$yield_rainfed == 145))
  testthat::expect_true(all(out$yield_irrigated == 220))
  testthat::expect_true(all(out$method_regime_yield == "lpjml_band_harvest"))
})

testthat::test_that("empty years on run_dir returns typed 0-row tibble", {
  dir <- withr::local_tempdir()
  file.create(file.path(dir, c("pft_harvestc.nc", "cftfrac.nc")))
  out <- testthat::expect_no_warning(
    whep::read_lpjml_regime_yield(years = integer(0), run_dir = dir)
  )
  testthat::expect_identical(nrow(out), 0L)
  testthat::expect_identical(
    vapply(out, typeof, character(1L)),
    c(
      lon = "double",
      lat = "double",
      year = "integer",
      item_prod_code = "integer",
      item_cbs_code = "integer",
      lpjml_crop = "character",
      yield_rainfed = "double",
      yield_irrigated = "double",
      method_regime_yield = "character"
    )
  )
})

testthat::test_that("duplicate active keys abort cleanly", {
  inp_h <- .lrg_inputs(
    harvest = c("rainfed maize" = 100),
    frac = c("rainfed maize" = 0.3)
  )
  dup_h <- dplyr::mutate(
    inp_h$harvestc[inp_h$harvestc$name_pft == "rainfed maize", ],
    value = 200
  )
  inp_h$harvestc <- dplyr::bind_rows(inp_h$harvestc, dup_h)
  testthat::expect_no_warning(
    testthat::expect_error(
      whep:::.lrg_crop_yield(data = inp_h),
      class = "whep_lpjml_regime_yield_dups"
    )
  )

  inp_s <- .lrg_inputs(
    harvest = c("rainfed maize" = 100),
    frac = c("rainfed maize" = 0.3)
  )
  dup_s <- inp_s$stand_frac[inp_s$stand_frac$band_name == "rainfed maize", ]
  inp_s$stand_frac <- dplyr::bind_rows(inp_s$stand_frac, dup_s)
  testthat::expect_no_warning(
    testthat::expect_error(
      whep:::.lrg_crop_yield(data = inp_s),
      class = "whep_lpjml_regime_yield_dups"
    )
  )
})

testthat::test_that("missing value column in harvestc or stand_frac aborts", {
  inp <- .lrg_inputs(
    harvest = c("rainfed maize" = 100),
    frac = c("rainfed maize" = 0.3)
  )
  no_hv <- inp
  no_hv$harvestc <- dplyr::select(inp$harvestc, -"value")
  testthat::expect_no_warning(
    testthat::expect_error(
      whep:::.lrg_crop_yield(data = no_hv),
      "value"
    )
  )

  no_sv <- inp
  no_sv$stand_frac <- dplyr::select(inp$stand_frac, -"value")
  testthat::expect_no_warning(
    testthat::expect_error(
      whep:::.lrg_crop_yield(data = no_sv),
      "value"
    )
  )
})

testthat::test_that("multi-year run_dir preserves restricted provenance", {
  dir <- withr::local_tempdir()
  file.create(file.path(dir, c("pft_harvestc.nc", "cftfrac.nc")))
  testthat::local_mocked_bindings(
    read_lpjml_npp = function(var, years, run_dir, ...) {
      tbl <- .lrg_inputs(
        harvest = c("rainfed maize" = 90),
        frac = c("rainfed maize" = 0.4),
        year = years
      )$harvestc
      if (identical(as.integer(years), 2010L)) {
        tbl <- whep::whep_carry_access(
          dplyr::mutate(tbl, data_access = "restricted")
        ) |>
          dplyr::select(-"data_access")
      }
      tbl
    },
    read_lpjml_hydrology = function(var, run_dir, years, ...) {
      .lrg_inputs(
        harvest = c("rainfed maize" = 90),
        frac = c("rainfed maize" = 0.4),
        year = years
      )$stand_frac
    },
    .package = "whep"
  )
  out <- whep::read_lpjml_regime_yield(years = c(2009L, 2010L), run_dir = dir)
  testthat::expect_identical(whep::whep_data_access(out), "restricted")
  testthat::expect_s3_class(out, "whep_restricted_tbl")
  testthat::expect_setequal(out$year, c(2009L, 2010L))
})
