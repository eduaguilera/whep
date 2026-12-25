# Offline unit tests for R/nh3_wind_wiring.R and opt-in LPJmL windspeed wiring
# into calculate_nh3() and build_nitrogen_balance() (eduaguilera/whep#1078).

.nh3w_test_wind <- function() {
  tibble::tribble(
    ~lon,   ~lat,   ~year, ~month, ~windspeed_ms,
    -3.75,   40.25, 2010L, 1L,     2.5,
    -3.75,   40.25, 2010L, 7L,     3.5,
     0.25,   52.25, 2010L, 1L,     6.5,
     0.25,   52.25, 2010L, 7L,     5.5,
    -68.75, -51.75, 2010L, 1L,     9.0,
    -68.75, -51.75, 2010L, 7L,     9.4,
    -3.75,   40.25, 2019L, 1L,     2.0,
    -3.75,   40.25, 2019L, 7L,     2.4,
     0.25,   52.25, 2019L, 1L,     5.0,
     0.25,   52.25, 2019L, 7L,     5.4
  )
}

.nh3w_test_organic_rows <- function() {
  tibble::tribble(
    ~lon,   ~lat,   ~year, ~n_input_t, ~fert_type, ~manner_fertiliser,
    ~rainfall_mm, ~irrigated, ~technique, ~system, ~temp_c,
    ~incorporation_delay_h, ~species,
    -3.75,   40.25, 2010L, 10, "Liquid", "cattle_slurry",
    40, FALSE, "Broadcast", "Arable", 15, Inf, "Cattle",
     0.25,   52.25, 2010L, 10, "Liquid", "cattle_slurry",
    40, FALSE, "Broadcast", "Arable", 15, Inf, "Cattle",
    -68.75, -51.75, 2010L, 10, "Liquid", "cattle_slurry",
    40, FALSE, "Broadcast", "Arable", 15, Inf, "Cattle"
  )
}

# ---- Legacy default preservation (Policy 18) --------------------------------

testthat::test_that("calculate_nh3 keeps legacy default wind_source = 'none'", {
  state <- new.env(parent = emptyenv())
  state$called <- FALSE
  testthat::local_mocked_bindings(
    read_lpjml_wind = function(...) {
      state$called <- TRUE
      .nh3w_test_wind()
    },
    .package = "whep"
  )

  rows <- .nh3w_test_organic_rows()
  testthat::expect_error(
    whep::calculate_nh3(rows, method = "manner"),
    class = "whep_error_nh3_missing_driver"
  )
  testthat::expect_false(state$called)

  with_wind <- dplyr::mutate(rows, windspeed_ms = 3.0)
  out <- whep::calculate_nh3(with_wind, method = "manner")
  testthat::expect_false(state$called)
  testthat::expect_false(rlang::has_name(out, "method_windspeed"))
  testthat::expect_false(rlang::has_name(out, "wind_fill_km"))
  testthat::expect_true(all(out$method_nh3 == "manner"))
})

testthat::test_that("calculate_nh3 refuses NA windspeed on organic rows instead of silently using nowind", {
  org <- dplyr::mutate(.nh3w_test_organic_rows()[1L, ], windspeed_ms = NA_real_)
  testthat::expect_error(
    whep::calculate_nh3(org, method = "manner"),
    class = "whep_error_nh3_wind_na"
  )
  testthat::expect_error(
    whep::calculate_nh3(org, method = "manner_default"),
    class = "whep_error_nh3_wind_na"
  )

  neg <- dplyr::mutate(.nh3w_test_organic_rows()[1L, ], windspeed_ms = -1.0)
  testthat::expect_error(
    whep::calculate_nh3(neg, method = "manner"),
    class = "whep_error_nh3_wind_invalid"
  )

  synth <- tibble::tribble(
    ~n_input_t, ~fert_type, ~manner_fertiliser, ~soil_ph, ~rate_kg_ha,
    ~rainfall_mm, ~irrigated, ~temp_c, ~temp_c_annual_mean, ~windspeed_ms,
    10, "Synthetic", "Urea", 6, 50, 0, FALSE, 8.4, 8.4, NA_real_
  )
  out <- whep::calculate_nh3(synth, method = "manner")
  testthat::expect_true(is.finite(out$nh3_n_t))
})

# ---- attach_nh3_windspeed() -------------------------------------------------

testthat::test_that("attach_nh3_windspeed joins annual mean from mocked read_lpjml_wind", {
  state <- new.env(parent = emptyenv())
  state$years <- NULL
  testthat::local_mocked_bindings(
    read_lpjml_wind = function(years = NULL, wind_dir = NULL, ...) {
      state$years <- years
      w <- .nh3w_test_wind()
      if (!is.null(years)) {
        w <- dplyr::filter(w, .data$year %in% years)
      }
      w
    },
    .package = "whep"
  )

  x <- tibble::tribble(
    ~lon,     ~lat,    ~year, ~id,
    -3.75001,  40.25,  2010L, 1L,
     0.25,     52.25,  2010L, 2L,
    -68.75,   -51.75,  2010L, 3L
  )
  out <- whep::attach_nh3_windspeed(x)

  testthat::expect_identical(state$years, 2010L)
  testthat::expect_identical(out$id, c(1L, 2L, 3L))
  testthat::expect_equal(out$lon[1L], -3.75001)
  testthat::expect_equal(out$windspeed_ms, c(3.0, 6.0, 9.2), tolerance = 1e-12)
  testthat::expect_true(all(out$method_windspeed == "lpjml_annual_mean"))
  testthat::expect_equal(out$wind_fill_km, c(0, 0, 0))
})

testthat::test_that("attach_nh3_windspeed supports monthly and months_mean aggregations", {
  wind <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~month, ~windspeed_ms,
    -3.75, 40.25, 2010L, 1L,     2.0,
    -3.75, 40.25, 2010L, 4L,     5.0,
    -3.75, 40.25, 2010L, 5L,     7.0,
    -3.75, 40.25, 2010L, 10L,    3.0
  )

  x_m <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~month,
    -3.75, 40.25, 2010L, 1L,
    -3.75, 40.25, 2010L, 5L
  )
  out_m <- whep::attach_nh3_windspeed(
    x_m,
    wind = wind,
    options = list(aggregation = "monthly")
  )
  testthat::expect_equal(out_m$windspeed_ms, c(2.0, 7.0))
  testthat::expect_true(all(out_m$method_windspeed == "lpjml_monthly"))

  x_s <- tibble::tribble(
    ~lon,  ~lat,  ~year,
    -3.75, 40.25, 2010L
  )
  out_s <- whep::attach_nh3_windspeed(
    x_s,
    wind = wind,
    options = list(aggregation = "months_mean", months = c(4L, 5L))
  )
  testthat::expect_equal(out_s$windspeed_ms, 6.0)
  testthat::expect_identical(out_s$method_windspeed, "lpjml_months_mean=4,5")

  testthat::expect_error(
    whep::attach_nh3_windspeed(
      x_s,
      wind = wind,
      options = list(aggregation = "monthly")
    ),
    class = "whep_error_nh3_wind_missing_month"
  )
  testthat::expect_error(
    whep::attach_nh3_windspeed(
      x_s,
      wind = wind,
      options = list(aggregation = "months_mean")
    ),
    class = "whep_error_nh3_wind_options"
  )
  testthat::expect_error(
    whep::attach_nh3_windspeed(
      x_s,
      wind = wind,
      options = list(aggregation = "annual_mean", months = 4L)
    ),
    class = "whep_error_nh3_wind_options"
  )

  dup_wind <- dplyr::bind_rows(wind, wind[1L, ])
  testthat::expect_error(
    whep::attach_nh3_windspeed(
      x_m,
      wind = dup_wind,
      options = list(aggregation = "monthly")
    ),
    class = "whep_error_nh3_wind_duplicate"
  )
})

testthat::test_that("attach_nh3_windspeed enforces year_policy abort, nearest_year and climatology", {
  wind <- .nh3w_test_wind()
  x <- tibble::tribble(
    ~lon,  ~lat,  ~year,
    -3.75, 40.25, 2000L,
    -3.75, 40.25, 2010L,
    -3.75, 40.25, 2023L
  )

  testthat::expect_error(
    whep::attach_nh3_windspeed(x, wind = wind),
    class = "whep_error_nh3_wind_year_coverage"
  )

  out_near <- whep::attach_nh3_windspeed(
    x,
    wind = wind,
    options = list(year_policy = "nearest_year")
  )
  testthat::expect_equal(
    out_near$windspeed_ms,
    c(3.0, 3.0, 2.2),
    tolerance = 1e-12
  )
  testthat::expect_identical(
    out_near$method_windspeed,
    c(
      "lpjml_annual_mean;year_hold_first=2010",
      "lpjml_annual_mean",
      "lpjml_annual_mean;year_hold_last=2019"
    )
  )

  out_clim <- whep::attach_nh3_windspeed(
    x,
    wind = wind,
    options = list(year_policy = "climatology")
  )
  testthat::expect_equal(
    out_clim$windspeed_ms,
    c(2.6, 3.0, 2.6),
    tolerance = 1e-12
  )
  testthat::expect_identical(
    out_clim$method_windspeed,
    c(
      "lpjml_annual_mean;year_climatology=2010-2019",
      "lpjml_annual_mean",
      "lpjml_annual_mean;year_climatology=2010-2019"
    )
  )
})

testthat::test_that("attach_nh3_windspeed requires reference_years when loading uncovered years from reader", {
  testthat::local_mocked_bindings(
    read_lpjml_wind = function(years = NULL, wind_dir = NULL, ...) {
      w <- .nh3w_test_wind()
      if (!is.null(years)) {
        w <- dplyr::filter(w, .data$year %in% years)
      }
      w
    },
    .package = "whep"
  )

  x <- tibble::tribble(
    ~lon,  ~lat,  ~year,
    -3.75, 40.25, 2022L
  )
  testthat::expect_error(
    whep::attach_nh3_windspeed(
      x,
      options = list(year_policy = "nearest_year")
    ),
    class = "whep_error_nh3_wind_reference_years"
  )

  out <- whep::attach_nh3_windspeed(
    x,
    options = list(year_policy = "nearest_year", reference_years = 2019L)
  )
  testthat::expect_equal(out$windspeed_ms, 2.2, tolerance = 1e-12)
  testthat::expect_identical(
    out$method_windspeed,
    "lpjml_annual_mean;year_hold_last=2019"
  )
})

testthat::test_that("attach_nh3_windspeed handles missing_policy abort, nearest_cell and keep_na", {
  wind <- .nh3w_test_wind()
  x <- tibble::tribble(
    ~lon,  ~lat,  ~year,
    -3.75, 40.25, 2010L,
    -3.25, 40.25, 2010L
  )

  testthat::expect_error(
    whep::attach_nh3_windspeed(x, wind = wind),
    class = "whep_error_nh3_wind_unmatched"
  )

  out_near <- whep::attach_nh3_windspeed(
    x,
    wind = wind,
    options = list(missing_policy = "nearest_cell")
  )
  testthat::expect_equal(out_near$windspeed_ms, c(3.0, 3.0), tolerance = 1e-12)
  testthat::expect_equal(out_near$wind_fill_km[1L], 0)
  testthat::expect_gt(out_near$wind_fill_km[2L], 40)
  testthat::expect_lt(out_near$wind_fill_km[2L], 45)
  testthat::expect_match(
    out_near$method_windspeed[2L],
    "^lpjml_annual_mean;nearest_wind_cell="
  )

  out_na <- whep::attach_nh3_windspeed(
    x,
    wind = wind,
    options = list(missing_policy = "keep_na")
  )
  testthat::expect_equal(out_na$windspeed_ms[1L], 3.0)
  testthat::expect_true(is.na(out_na$windspeed_ms[2L]))
  testthat::expect_identical(out_na$method_windspeed[2L], "missing_wind")
  testthat::expect_true(is.na(out_na$wind_fill_km[2L]))
})

testthat::test_that("attach_nh3_windspeed respects overwrite and handles empty inputs", {
  state <- new.env(parent = emptyenv())
  state$called <- FALSE
  testthat::local_mocked_bindings(
    read_lpjml_wind = function(...) {
      state$called <- TRUE
      .nh3w_test_wind()
    },
    .package = "whep"
  )

  supplied <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~windspeed_ms,
    -3.75, 40.25, 2010L, 7.5
  )
  out_keep <- whep::attach_nh3_windspeed(supplied)
  testthat::expect_false(state$called)
  testthat::expect_equal(out_keep$windspeed_ms, 7.5)
  testthat::expect_identical(out_keep$method_windspeed, "supplied")
  testthat::expect_equal(out_keep$wind_fill_km, 0)

  out_over <- whep::attach_nh3_windspeed(
    supplied,
    options = list(overwrite = TRUE)
  )
  testthat::expect_true(state$called)
  testthat::expect_equal(out_over$windspeed_ms, 3.0)
  testthat::expect_identical(out_over$method_windspeed, "lpjml_annual_mean")

  empty_x <- supplied[0L, c("lon", "lat", "year")]
  out_empty <- whep::attach_nh3_windspeed(empty_x)
  testthat::expect_equal(nrow(out_empty), 0L)
  testthat::expect_true(all(
    c("windspeed_ms", "method_windspeed", "wind_fill_km") %in% names(out_empty)
  ))
})

testthat::test_that("attach_nh3_windspeed example fixture is schema-complete", {
  testthat::skip_if_not_installed("pointblank")
  out <- whep::attach_nh3_windspeed(example = TRUE)
  pointblank::expect_col_exists(
    out,
    c("lon", "lat", "year", "windspeed_ms", "method_windspeed", "wind_fill_km")
  )
  testthat::expect_gt(nrow(out), 0L)
})

# ---- calculate_nh3(..., wind_source = "lpjml") ------------------------------

testthat::test_that("calculate_nh3(wind_source = 'lpjml') wires windspeed into MANNER and MANNER default", {
  testthat::local_mocked_bindings(
    read_lpjml_wind = function(years = NULL, wind_dir = NULL, ...) {
      w <- .nh3w_test_wind()
      if (!is.null(years)) {
        w <- dplyr::filter(w, .data$year %in% years)
      }
      w
    },
    .package = "whep"
  )

  rows <- .nh3w_test_organic_rows()
  out <- whep::calculate_nh3(rows, method = "manner", wind_source = "lpjml")
  testthat::expect_equal(out$windspeed_ms, c(3.0, 6.0, 9.2), tolerance = 1e-12)
  testthat::expect_true(all(out$method_windspeed == "lpjml_annual_mean"))
  testthat::expect_equal(
    out$nh3_n_t[2L] / out$nh3_n_t[1L],
    1.2,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out$nh3_n_t[3L] / out$nh3_n_t[1L],
    1.6,
    tolerance = 1e-12
  )

  def_rows <- dplyr::select(rows, -"technique", -"incorporation_delay_h")
  out_def <- whep::calculate_nh3(
    def_rows,
    method = "manner_default",
    wind_source = "lpjml"
  )
  testthat::expect_equal(
    out_def$nh3_n_t[2L] / out_def$nh3_n_t[1L],
    1.2,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_def$nh3_n_t[3L] / out_def$nh3_n_t[1L],
    1.6,
    tolerance = 1e-12
  )
  testthat::expect_true(all(out_def$method_nh3 == "manner_default"))
})

testthat::test_that("calculate_nh3(wind_source = 'lpjml') skips wind on synthetic and IPCC rows", {
  state <- new.env(parent = emptyenv())
  state$calls <- 0L
  testthat::local_mocked_bindings(
    read_lpjml_wind = function(years = NULL, wind_dir = NULL, ...) {
      state$calls <- state$calls + 1L
      .nh3w_test_wind()
    },
    .package = "whep"
  )

  mixed <- tibble::tribble(
    ~lon,   ~lat,  ~year, ~n_input_t, ~fert_type, ~manner_fertiliser,
    ~soil_ph, ~rate_kg_ha, ~rainfall_mm, ~irrigated, ~technique, ~system,
    ~temp_c, ~temp_c_annual_mean, ~incorporation_delay_h, ~species,
    99.75,  89.75, 2010L, 10, "Synthetic", "Urea",
    6, 50, 0, FALSE, NA_character_, NA_character_, 8.4, 8.4, NA_real_, NA_character_,
     0.25,  52.25, 2010L, 10, "Liquid", "cattle_slurry",
    NA_real_, NA_real_, 40, FALSE, "Broadcast", "Arable", 15, NA_real_, Inf, "Cattle"
  )
  out_mixed <- whep::calculate_nh3(
    mixed,
    method = "manner",
    wind_source = "lpjml"
  )
  testthat::expect_identical(state$calls, 1L)
  testthat::expect_identical(
    out_mixed$method_windspeed,
    c("not_used_synthetic", "lpjml_annual_mean")
  )
  testthat::expect_equal(out_mixed$windspeed_ms[2L], 6.0)

  synth_only <- mixed[1L, ]
  out_synth <- whep::calculate_nh3(
    synth_only,
    method = "manner",
    wind_source = "lpjml"
  )
  testthat::expect_identical(state$calls, 1L)
  testthat::expect_identical(out_synth$method_windspeed, "not_used_synthetic")

  out_ipcc <- whep::calculate_nh3(
    mixed,
    method = "ipcc",
    wind_source = "lpjml"
  )
  testthat::expect_identical(state$calls, 1L)
  testthat::expect_true(all(out_ipcc$method_nh3 == "ipcc"))
})

testthat::test_that("calculate_nh3(wind_source = 'lpjml') aborts if keep_na leaves unmatched organic wind", {
  x <- .nh3w_test_organic_rows()[1L, ]
  x$lon <- 10.25
  testthat::expect_error(
    whep::calculate_nh3(
      x,
      method = "manner",
      wind_source = "lpjml",
      wind = .nh3w_test_wind(),
      wind_options = list(missing_policy = "keep_na")
    ),
    class = "whep_error_nh3_wind_na"
  )
})

# ---- build_nitrogen_balance() opt-in wiring ---------------------------------

testthat::test_that("build_nitrogen_balance refuses lpjml wind at polity resolution before assembly", {
  testthat::local_mocked_bindings(
    .n_balance_npp = function(...) {
      cli::cli_abort("assembly reached", class = "nh3w_test_assembly_reached")
    },
    .package = "whep"
  )

  drivers <- tibble::tribble(
    ~fert_type, ~manner_fertiliser, ~rainfall_mm, ~irrigated, ~technique,
    ~system, ~temp_c, ~incorporation_delay_h, ~species,
    "Liquid", "cattle_slurry", 40, FALSE, "Broadcast", "Arable", 15, Inf, "Cattle"
  )
  testthat::expect_error(
    whep::build_nitrogen_balance(
      methods = list(nh3 = "manner", nh3_wind_source = "lpjml"),
      resolution = "polity",
      data = list(n_balance_drivers = drivers)
    ),
    class = "whep_error_nh3_wind_resolution"
  )
})

testthat::test_that("build_nitrogen_balance opt-in nh3_wind_source = 'lpjml' matches supplied windspeed", {
  n_inputs <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~year, ~fert_type, ~n_input_t,
    0.25, 52.25, "GBR-1921-2025", 2511L, 2010L, "manure_liquid", 10
  )
  npp <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~item_prod_code, ~year,
    ~product_dm_t, ~residue_dm_t, ~root_dm_t,
    0.25, 52.25, "GBR-1921-2025", 2511L, "15", 2010L,
    80, 100, 20
  )
  res_dest <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~item_prod_code, ~year,
    ~residue_dm_t, ~region_krausmann, ~region_un_sub,
    0.25, 52.25, "GBR-1921-2025", 2511L, "15", 2010L,
    100, "Western Europe", "Western Europe"
  )
  cb <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~year, ~land_use, ~area_ha,
    ~son_change_kgn_ha,
    0.25, 52.25, "GBR-1921-2025", 2010L, "Cropland", 10, -0.4
  )
  drivers_nowind <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~year, ~fert_type,
    ~moisture_regime, ~manner_fertiliser, ~rainfall_mm, ~irrigated,
    ~technique, ~system, ~temp_c, ~incorporation_delay_h, ~species,
    0.25, 52.25, "GBR-1921-2025", 2511L, 2010L, "Liquid",
    "wet", "cattle_slurry", 40, FALSE,
    "Broadcast", "Arable", 15, Inf, "Cattle"
  )
  leach_drv <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~item_cbs_code, ~year, ~moisture_regime,
    0.25, 52.25, "GBR-1921-2025", 2511L, 2010L, "wet",
    0.25, 52.25, "GBR-1921-2025", NA_integer_, 2010L, "wet"
  )

  base_data <- list(
    n_inputs = n_inputs,
    npp_n_input = npp,
    ag_land_support = tibble::tribble(
      ~lon, ~lat, ~polity_code, ~item_cbs_code, ~year, ~land_use, ~area_ha,
      0.25, 52.25, "GBR-1921-2025", 2511L, 2010L, "cropland", 10
    ),
    residue_destiny_input = res_dest,
    carbon_balance = cb,
    n_balance_leaching_drivers = leach_drv
  )

  opt_in <- whep::build_nitrogen_balance(
    methods = list(
      nh3 = "manner",
      nh3_wind_source = "lpjml",
      leaching = "ipcc_fracleach",
      regime = "none"
    ),
    data = c(
      base_data,
      list(
        n_balance_drivers = drivers_nowind,
        wind = .nh3w_test_wind()
      )
    )
  )
  manual <- whep::build_nitrogen_balance(
    methods = list(
      nh3 = "manner",
      leaching = "ipcc_fracleach",
      regime = "none"
    ),
    data = c(
      base_data,
      list(
        n_balance_drivers = dplyr::mutate(drivers_nowind, windspeed_ms = 6.0)
      )
    )
  )

  testthat::expect_equal(opt_in$nh3_n_t, manual$nh3_n_t, tolerance = 1e-12)
  testthat::expect_equal(
    opt_in$n2o_indirect_nh3_n_t,
    manual$n2o_indirect_nh3_n_t,
    tolerance = 1e-12
  )
  crop_row <- dplyr::filter(opt_in, .data$item_cbs_code == 2511L)
  na_row <- dplyr::filter(opt_in, is.na(.data$item_cbs_code))
  testthat::expect_identical(crop_row$method_windspeed, "lpjml_annual_mean")
  testthat::expect_identical(na_row$method_windspeed, "lpjml_no_loss_row")
  testthat::expect_false(rlang::has_name(manual, "method_windspeed"))
})

# ---- diagnose_nh3_wind_driver() ---------------------------------------------

testthat::test_that("diagnose_nh3_wind_driver compares methods, wind scenarios and unmatched cells", {
  testthat::skip_if_not_installed("pointblank")
  rows <- dplyr::bind_rows(
    .nh3w_test_organic_rows(),
    dplyr::mutate(.nh3w_test_organic_rows()[1L, ], lon = 15.25, n_input_t = 25)
  )
  diag <- whep::diagnose_nh3_wind_driver(
    rows,
    wind = .nh3w_test_wind(),
    constant_wind_ms = c(2, 5, 9)
  )

  testthat::expect_identical(
    names(diag),
    c("coverage", "comparison", "by_wind_class", "unmatched")
  )
  pointblank::expect_col_exists(
    diag$coverage,
    c(
      "n_rows",
      "n_matched_rows",
      "n_unmatched_rows",
      "n_matched_cells",
      "n_unmatched_cells",
      "share_nowind",
      "share_moderawind",
      "share_strongwind"
    )
  )
  testthat::expect_identical(diag$coverage$n_rows, 4L)
  testthat::expect_identical(diag$coverage$n_matched_rows, 3L)
  testthat::expect_identical(diag$coverage$n_unmatched_rows, 1L)
  testthat::expect_equal(diag$unmatched$lon, 15.25)
  testthat::expect_equal(diag$unmatched$n_input_t, 25)

  cmp <- diag$comparison
  testthat::expect_setequal(
    unique(cmp$method),
    c("ipcc_tier1", "manner", "manner_default")
  )
  m_rows <- dplyr::filter(cmp, .data$method == "manner")
  lpjml_val <- m_rows$nh3_n_t[m_rows$wind_scenario == "lpjml_wind"]
  nowind_val <- m_rows$nh3_n_t[m_rows$wind_scenario == "missing_wind_nowind"]
  c5_val <- m_rows$nh3_n_t[m_rows$wind_scenario == "constant_5ms"]
  c9_val <- m_rows$nh3_n_t[m_rows$wind_scenario == "constant_9ms"]

  # 3 matched rows of equal N: factors 1.0, 1.2, 1.6 -> average factor 3.8/3.
  testthat::expect_equal(
    lpjml_val / nowind_val,
    (1.0 + 1.2 + 1.6) / 3,
    tolerance = 1e-12
  )
  testthat::expect_equal(c5_val / nowind_val, 1.2, tolerance = 1e-12)
  testthat::expect_equal(c9_val / nowind_val, 1.6, tolerance = 1e-12)

  # Same exact multiplicative scaling on manner_default.
  md_rows <- dplyr::filter(cmp, .data$method == "manner_default")
  testthat::expect_equal(
    md_rows$nh3_n_t[md_rows$wind_scenario == "lpjml_wind"] /
      md_rows$nh3_n_t[md_rows$wind_scenario == "missing_wind_nowind"],
    (1.0 + 1.2 + 1.6) / 3,
    tolerance = 1e-12
  )

  # Total N across wind classes conserves input N exactly.
  testthat::expect_equal(
    sum(diag$by_wind_class$n_input_t),
    sum(rows$n_input_t),
    tolerance = 1e-12
  )
})

testthat::test_that("diagnose_nh3_wind_driver handles mixed synthetic+organic and zero-match inputs", {
  mixed <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~n_input_t, ~fert_type, ~manner_fertiliser,
    ~soil_ph, ~rate_kg_ha, ~rainfall_mm, ~irrigated, ~technique, ~system,
    ~temp_c, ~temp_c_annual_mean, ~incorporation_delay_h, ~species,
    -3.75, 40.25, 2010L, 10, "Synthetic", "Urea",
    6, 50, 0, FALSE, NA_character_, NA_character_, 8.4, 8.4, NA_real_, NA_character_,
     0.25, 52.25, 2010L, 10, "Liquid", "cattle_slurry",
    NA_real_, NA_real_, 40, FALSE, "Broadcast", "Arable", 15, NA_real_, Inf, "Cattle"
  )
  diag_mix <- whep::diagnose_nh3_wind_driver(
    mixed,
    wind = .nh3w_test_wind(),
    constant_wind_ms = 5
  )
  testthat::expect_setequal(
    unique(diag_mix$comparison$scope),
    c("all", "organic")
  )
  ipcc_org <- diag_mix$comparison |>
    dplyr::filter(.data$method == "ipcc_tier1", .data$scope == "organic")
  testthat::expect_equal(ipcc_org$n_input_t, 10)

  unmatched_only <- dplyr::mutate(.nh3w_test_organic_rows()[1L, ], lon = 123.25)
  diag_zero <- whep::diagnose_nh3_wind_driver(
    unmatched_only,
    wind = .nh3w_test_wind()
  )
  testthat::expect_equal(nrow(diag_zero$comparison), 0L)
  testthat::expect_equal(nrow(diag_zero$unmatched), 1L)
  testthat::expect_equal(diag_zero$coverage$n_matched_rows, 0L)

  ex <- whep::diagnose_nh3_wind_driver(example = TRUE)
  testthat::expect_gt(nrow(ex$comparison), 0L)
})

testthat::test_that("attach_nh3_windspeed and diagnose_nh3_wind_driver preserve restricted access and symmetric tie order", {
  x_res <- whep::whep_carry_access(
    dplyr::mutate(.nh3w_test_organic_rows(), data_access = "restricted")
  )
  w_pub <- .nh3w_test_wind()
  w_res <- whep::whep_carry_access(
    dplyr::mutate(w_pub, data_access = "restricted")
  )

  att_x <- whep::attach_nh3_windspeed(
    x_res,
    wind = w_pub,
    options = list(missing_policy = "nearest_cell")
  )
  att_w <- whep::attach_nh3_windspeed(
    .nh3w_test_organic_rows(),
    wind = w_res,
    options = list(missing_policy = "keep_na")
  )
  testthat::expect_identical(whep::whep_data_access(att_x), "restricted")
  testthat::expect_identical(whep::whep_data_access(att_w), "restricted")
  testthat::expect_null(attr(att_x, ".internal.selfref"))
  testthat::expect_null(attr(att_w, ".internal.selfref"))

  diag_res <- whep::diagnose_nh3_wind_driver(x_res, wind = w_pub)
  for (nm in names(diag_res)) {
    testthat::expect_identical(
      whep::whep_data_access(diag_res[[nm]]),
      "restricted"
    )
    testthat::expect_null(attr(diag_res[[nm]], ".internal.selfref"))
  }

  # Exact symmetric grid tie picks the first donor in input order.
  lacking <- tibble::tibble(.nh3w_lon = 0, .nh3w_lat = 40)
  donors <- tibble::tibble(
    .nh3w_lon = c(-0.5, 0.5),
    .nh3w_lat = c(40, 40),
    windspeed_ms = c(3.3, 7.7)
  )
  near <- whep:::.nh3w_nearest_coords(lacking, donors)
  testthat::expect_identical(near$windspeed_ms, 3.3)
})
