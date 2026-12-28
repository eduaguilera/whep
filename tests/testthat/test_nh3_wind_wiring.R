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

testthat::test_that("wind classification and MANNER scaling obey exact band boundaries and monotonicity", {
  ws <- c(0, 3.9999, 4.0, 4.0001, 6.0, 8.0, 8.0001, 25.0, NA_real_)
  cls <- whep:::.nh3w_classify_wind(ws)
  fac <- whep:::.nh3w_wind_factor(cls)

  testthat::expect_identical(
    cls,
    c(
      "nowind",
      "nowind",
      "nowind",
      "moderawind",
      "moderawind",
      "moderawind",
      "strongwind",
      "strongwind",
      "missing"
    )
  )
  testthat::expect_equal(
    fac,
    c(1.0, 1.0, 1.0, 1.2, 1.2, 1.2, 1.6, 1.6, NA_real_)
  )
  # Non-decreasing wind factor across finite non-negative wind speeds.
  fin_fac <- fac[!is.na(fac)]
  testthat::expect_true(all(diff(fin_fac) >= 0))
  testthat::expect_true(all(fin_fac %in% c(1.0, 1.2, 1.6)))

  # Parity with calculate_nh3() at exact band thresholds 4.0 and 8.0 m/s.
  base_row <- .nh3w_test_organic_rows()[1L, ]
  bnd <- dplyr::bind_rows(
    dplyr::mutate(base_row, windspeed_ms = 0),
    dplyr::mutate(base_row, windspeed_ms = 4.0),
    dplyr::mutate(base_row, windspeed_ms = 4.001),
    dplyr::mutate(base_row, windspeed_ms = 8.0),
    dplyr::mutate(base_row, windspeed_ms = 8.001)
  )
  out_m <- whep::calculate_nh3(bnd, method = "manner")
  testthat::expect_equal(
    out_m$nh3_n_t[2L],
    out_m$nh3_n_t[1L],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_m$nh3_n_t[3L] / out_m$nh3_n_t[2L],
    1.2,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_m$nh3_n_t[4L],
    out_m$nh3_n_t[3L],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_m$nh3_n_t[5L] / out_m$nh3_n_t[1L],
    1.6,
    tolerance = 1e-12
  )

  bnd_def <- dplyr::select(bnd, -"technique", -"incorporation_delay_h")
  out_d <- whep::calculate_nh3(bnd_def, method = "manner_default")
  testthat::expect_equal(
    out_d$nh3_n_t[2L],
    out_d$nh3_n_t[1L],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_d$nh3_n_t[3L] / out_d$nh3_n_t[2L],
    1.2,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    out_d$nh3_n_t[5L] / out_d$nh3_n_t[1L],
    1.6,
    tolerance = 1e-12
  )
})

testthat::test_that("attach_nh3_windspeed handles partial supplied wind, options = NULL, coordinate rounding, and wind_dir precedence", {
  state <- new.env(parent = emptyenv())
  state$years <- NULL
  state$dir <- NULL
  testthat::local_mocked_bindings(
    read_lpjml_wind = function(years = NULL, wind_dir = NULL, ...) {
      state$years <- years
      state$dir <- wind_dir
      w <- .nh3w_test_wind()
      if (!is.null(years)) {
        w <- dplyr::filter(w, .data$year %in% years)
      }
      w
    },
    .package = "whep"
  )

  # Partial supplied: row 1 has 0 m/s (valid boundary), row 2 is NA (needs LPJmL),
  # row 3 has 7.2 m/s (valid supplied). Only row 2's year (2019) should be read.
  partial <- tibble::tribble(
    ~lon,   ~lat,  ~year, ~id, ~windspeed_ms,
    -3.75,  40.25, 2010L, 1L,  0,
     0.25,  52.25, 2019L, 2L,  NA_real_,
    -68.75, -51.75, 2010L, 3L, 7.2
  )
  out_p <- whep::attach_nh3_windspeed(partial, options = NULL)
  testthat::expect_identical(state$years, 2019L)
  testthat::expect_identical(out_p$id, c(1L, 2L, 3L))
  testthat::expect_equal(out_p$windspeed_ms, c(0, 5.2, 7.2), tolerance = 1e-12)
  testthat::expect_identical(
    out_p$method_windspeed,
    c("supplied", "lpjml_annual_mean", "supplied")
  )
  testthat::expect_equal(out_p$wind_fill_km, c(0, 0, 0))

  # options$wind_dir is forwarded when wind_dir = NULL; explicit wind_dir overrides it.
  x1 <- tibble::tibble(lon = -3.75, lat = 40.25, year = 2010L)
  whep::attach_nh3_windspeed(x1, options = list(wind_dir = "/opt/wind"))
  testthat::expect_identical(state$dir, "/opt/wind")

  whep::attach_nh3_windspeed(
    x1,
    options = list(wind_dir = "/opt/wind"),
    wind_dir = "/explicit/wind"
  )
  testthat::expect_identical(state$dir, "/explicit/wind")

  # Coordinate rounding to 2 decimals applies to both x and wind while keeping
  # caller's original lon/lat untouched.
  w_unrnd <- tibble::tribble(
    ~lon,    ~lat,   ~year, ~month, ~windspeed_ms,
    -3.754,  40.246, 2010L, 1L,     4.5
  )
  x_unrnd <- tibble::tibble(lon = -3.749, lat = 40.253, year = 2010L)
  out_r <- whep::attach_nh3_windspeed(x_unrnd, wind = w_unrnd)
  testthat::expect_equal(out_r$windspeed_ms, 4.5)
  testthat::expect_equal(out_r$lon, -3.749)
  testthat::expect_equal(out_r$lat, 40.253)
})

testthat::test_that("attach_nh3_windspeed covers interior year_nearest ties, monthly climatology, and combined year+cell fill", {
  wind_span <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~month, ~windspeed_ms,
    -3.75, 40.25, 2010L, 1L,     2.0,
    -3.75, 40.25, 2010L, 7L,     4.0,
    -3.75, 40.25, 2020L, 1L,     6.0,
    -3.75, 40.25, 2020L, 7L,     8.0
  )

  # Interior years: 2014 -> 2010, exact midpoint 2015 -> earlier 2010, 2016 -> 2020.
  x_gap <- tibble::tribble(
    ~lon,  ~lat,  ~year,
    -3.75, 40.25, 2014L,
    -3.75, 40.25, 2015L,
    -3.75, 40.25, 2016L
  )
  out_gap <- whep::attach_nh3_windspeed(
    x_gap,
    wind = wind_span,
    options = list(year_policy = "nearest_year")
  )
  testthat::expect_equal(out_gap$windspeed_ms, c(3.0, 3.0, 7.0))
  testthat::expect_identical(
    out_gap$method_windspeed,
    c(
      "lpjml_annual_mean;year_nearest=2010",
      "lpjml_annual_mean;year_nearest=2010",
      "lpjml_annual_mean;year_nearest=2020"
    )
  )

  # Monthly climatology averages each calendar month independently across years.
  x_mclim <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~month,
    -3.75, 40.25, 2023L, 1L,
    -3.75, 40.25, 2023L, 7L
  )
  out_mc <- whep::attach_nh3_windspeed(
    x_mclim,
    wind = wind_span,
    options = list(aggregation = "monthly", year_policy = "climatology")
  )
  testthat::expect_equal(out_mc$windspeed_ms, c(4.0, 6.0))
  testthat::expect_identical(
    out_mc$method_windspeed,
    rep("lpjml_monthly;year_climatology=2010-2020", 2L)
  )

  # Combined year_policy + missing_policy = "nearest_cell" stamps both tags.
  x_far <- tibble::tibble(lon = -3.25, lat = 40.25, year = 2023L)
  out_yn <- whep::attach_nh3_windspeed(
    x_far,
    wind = wind_span,
    options = list(
      year_policy = "nearest_year",
      missing_policy = "nearest_cell"
    )
  )
  testthat::expect_equal(out_yn$windspeed_ms, 7.0)
  testthat::expect_match(
    out_yn$method_windspeed,
    "^lpjml_annual_mean;year_hold_last=2020;nearest_wind_cell="
  )

  out_cn <- whep::attach_nh3_windspeed(
    x_far,
    wind = wind_span,
    options = list(
      year_policy = "climatology",
      missing_policy = "nearest_cell"
    )
  )
  testthat::expect_equal(out_cn$windspeed_ms, 5.0)
  testthat::expect_match(
    out_cn$method_windspeed,
    "^lpjml_annual_mean;year_climatology=2010-2020;nearest_wind_cell="
  )

  # Monthly nearest_cell selects donors from the matching calendar month only.
  x_mfar <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~month,
    -3.25, 40.25, 2010L, 1L,
    -3.25, 40.25, 2010L, 7L
  )
  out_mn <- whep::attach_nh3_windspeed(
    x_mfar,
    wind = wind_span,
    options = list(aggregation = "monthly", missing_policy = "nearest_cell")
  )
  testthat::expect_equal(out_mn$windspeed_ms, c(2.0, 4.0))
  testthat::expect_true(all(grepl(
    "^lpjml_monthly;nearest_wind_cell=",
    out_mn$method_windspeed
  )))

  # nearest_cell when all rows already match exact cells returns 0 km fill.
  x_exact <- tibble::tibble(lon = -3.75, lat = 40.25, year = 2010L)
  out_ex <- whep::attach_nh3_windspeed(
    x_exact,
    wind = wind_span,
    options = list(missing_policy = "nearest_cell")
  )
  testthat::expect_equal(out_ex$wind_fill_km, 0)
  testthat::expect_identical(out_ex$method_windspeed, "lpjml_annual_mean")

  # Climatology with wind = NULL requires reference_years and uses union of years.
  state <- new.env(parent = emptyenv())
  state$years <- NULL
  testthat::local_mocked_bindings(
    read_lpjml_wind = function(years = NULL, wind_dir = NULL, ...) {
      state$years <- years
      dplyr::filter(wind_span, .data$year %in% years)
    },
    .package = "whep"
  )
  testthat::expect_error(
    whep::attach_nh3_windspeed(
      tibble::tibble(lon = -3.75, lat = 40.25, year = 2023L),
      options = list(year_policy = "climatology")
    ),
    class = "whep_error_nh3_wind_reference_years"
  )
  out_ref <- whep::attach_nh3_windspeed(
    tibble::tibble(lon = -3.75, lat = 40.25, year = 2023L),
    options = list(
      year_policy = "climatology",
      reference_years = c(2010L, 2020L)
    )
  )
  testthat::expect_identical(state$years, c(2010L, 2020L, 2023L))
  testthat::expect_equal(out_ref$windspeed_ms, 5.0)
})

testthat::test_that(".nh3w_nearest_coords satisfies spherical distance and antimeridian wrap invariants", {
  # 1 degree of latitude = R * pi / 180 km.
  meridian <- whep:::.nh3w_nearest_coords(
    tibble::tibble(.nh3w_lon = 0, .nh3w_lat = 1),
    tibble::tibble(.nh3w_lon = 0, .nh3w_lat = 0, windspeed_ms = 5.0)
  )
  testthat::expect_equal(
    meridian$wind_fill_km,
    6371.0088 * pi / 180,
    tolerance = 1e-6
  )

  # 1 degree of longitude at 60 N is cos(60 deg) = 0.5 times equator distance.
  eq <- whep:::.nh3w_nearest_coords(
    tibble::tibble(.nh3w_lon = 1, .nh3w_lat = 0),
    tibble::tibble(.nh3w_lon = 0, .nh3w_lat = 0, windspeed_ms = 2.0)
  )
  lat60 <- whep:::.nh3w_nearest_coords(
    tibble::tibble(.nh3w_lon = 1, .nh3w_lat = 60),
    tibble::tibble(.nh3w_lon = 0, .nh3w_lat = 60, windspeed_ms = 2.0)
  )
  testthat::expect_equal(
    lat60$wind_fill_km / eq$wind_fill_km,
    0.5,
    tolerance = 1e-3
  )

  # Antimeridian wrap-around: 179.75 E is 0.5 deg from -179.75 W, not 1.75 deg from 178 E.
  anti <- whep:::.nh3w_nearest_coords(
    tibble::tibble(.nh3w_lon = 179.75, .nh3w_lat = 0),
    tibble::tibble(
      .nh3w_lon = c(178.0, -179.75),
      .nh3w_lat = c(0, 0),
      windspeed_ms = c(2.0, 9.5)
    )
  )
  testthat::expect_equal(anti$windspeed_ms, 9.5)
  testthat::expect_equal(
    anti$wind_fill_km,
    0.5 * 6371.0088 * pi / 180,
    tolerance = 1e-6
  )

  # Duplicate lacking coordinates in attach_nh3_windspeed share exact fill.
  dup_x <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~row_id,
    -3.25, 40.25, 2010L, 1L,
    -3.25, 40.25, 2010L, 2L
  )
  out_dup <- whep::attach_nh3_windspeed(
    dup_x,
    wind = .nh3w_test_wind(),
    options = list(missing_policy = "nearest_cell")
  )
  testthat::expect_identical(out_dup$windspeed_ms[1L], out_dup$windspeed_ms[2L])
  testthat::expect_identical(out_dup$wind_fill_km[1L], out_dup$wind_fill_km[2L])
})

testthat::test_that("attach_nh3_windspeed, diagnose_nh3_wind_driver, and private helpers validate all invalid inputs", {
  x_ok <- tibble::tibble(lon = -3.75, lat = 40.25, year = 2010L)
  w_ok <- .nh3w_test_wind()

  # Invalid options arms.
  testthat::expect_error(
    whep::attach_nh3_windspeed(x_ok, wind = w_ok, options = "bad"),
    class = "whep_error_nh3_wind_options"
  )
  testthat::expect_error(
    whep::attach_nh3_windspeed(x_ok, wind = w_ok, options = list(bogus = 1)),
    class = "whep_error_nh3_wind_options"
  )
  for (bad_m in list(integer(), NA_integer_, 0L, 13L, 1.5, "Jan")) {
    testthat::expect_error(
      whep::attach_nh3_windspeed(
        x_ok,
        wind = w_ok,
        options = list(aggregation = "months_mean", months = bad_m)
      ),
      class = "whep_error_nh3_wind_options"
    )
  }
  for (bad_ry in list(integer(), NA_integer_, Inf, "2010")) {
    testthat::expect_error(
      whep::attach_nh3_windspeed(
        x_ok,
        wind = w_ok,
        options = list(reference_years = bad_ry)
      ),
      class = "whep_error_nh3_wind_options"
    )
  }
  for (bad_ow in list(NA, "yes", c(TRUE, FALSE))) {
    testthat::expect_error(
      whep::attach_nh3_windspeed(
        x_ok,
        wind = w_ok,
        options = list(overwrite = bad_ow)
      ),
      class = "whep_error_nh3_wind_options"
    )
  }
  for (bad_wd in list(123, c("a", "b"))) {
    testthat::expect_error(
      whep::attach_nh3_windspeed(
        x_ok,
        wind = w_ok,
        options = list(wind_dir = bad_wd)
      ),
      class = "whep_error_nh3_wind_options"
    )
  }

  # Invalid x arms.
  testthat::expect_error(
    whep::attach_nh3_windspeed("not_a_df", wind = w_ok),
    class = "whep_error_nh3_wind_input"
  )
  testthat::expect_error(
    whep::attach_nh3_windspeed(tibble::tibble(lon = 0, lat = 0), wind = w_ok),
    class = "whep_error_nh3_wind_input"
  )
  testthat::expect_error(
    whep::attach_nh3_windspeed(
      tibble::tibble(lon = Inf, lat = 40.25, year = 2010L),
      wind = w_ok
    ),
    class = "whep_error_nh3_wind_input"
  )
  testthat::expect_error(
    whep::attach_nh3_windspeed(
      tibble::tibble(lon = -3.75, lat = 40.25, year = 2010L, month = 13L),
      wind = w_ok,
      options = list(aggregation = "monthly")
    ),
    class = "whep_error_nh3_wind_missing_month"
  )

  # Invalid supplied windspeed_ms arms.
  testthat::expect_error(
    whep::attach_nh3_windspeed(
      dplyr::mutate(x_ok, windspeed_ms = "fast"),
      wind = w_ok
    ),
    class = "whep_error_nh3_wind_invalid"
  )
  testthat::expect_error(
    whep::attach_nh3_windspeed(
      dplyr::mutate(x_ok, windspeed_ms = -0.5),
      wind = w_ok
    ),
    class = "whep_error_nh3_wind_invalid"
  )
  testthat::expect_error(
    whep::attach_nh3_windspeed(
      dplyr::mutate(x_ok, windspeed_ms = Inf),
      wind = w_ok
    ),
    class = "whep_error_nh3_wind_invalid"
  )

  # Invalid / empty wind table arms (annual and monthly).
  testthat::expect_error(
    whep::attach_nh3_windspeed(x_ok, wind = "not_a_df"),
    class = "whep_error_nh3_wind_table"
  )
  testthat::expect_error(
    whep::attach_nh3_windspeed(x_ok, wind = tibble::tibble(lon = 0)),
    class = "whep_error_nh3_wind_table"
  )
  testthat::expect_error(
    whep::attach_nh3_windspeed(x_ok, wind = w_ok[0L, ]),
    class = "whep_error_nh3_wind_year_coverage"
  )
  testthat::expect_error(
    whep::attach_nh3_windspeed(
      dplyr::mutate(x_ok, month = 1L),
      wind = dplyr::mutate(w_ok, windspeed_ms = -1),
      options = list(aggregation = "monthly")
    ),
    class = "whep_error_nh3_wind_year_coverage"
  )
  testthat::expect_error(
    whep::attach_nh3_windspeed(
      x_ok,
      wind = w_ok,
      options = list(aggregation = "months_mean", months = 12L)
    ),
    class = "whep_error_nh3_wind_year_coverage"
  )

  # Invalid diagnose_nh3_wind_driver inputs.
  testthat::expect_error(
    whep::diagnose_nh3_wind_driver("bad", wind = w_ok),
    class = "whep_error_nh3_wind_diag_input"
  )
  testthat::expect_error(
    whep::diagnose_nh3_wind_driver(x_ok, wind = w_ok),
    class = "whep_error_nh3_wind_diag_input"
  )
  for (bad_cw in list(-1, NA_real_, Inf, "fast")) {
    testthat::expect_error(
      whep::diagnose_nh3_wind_driver(
        .nh3w_test_organic_rows(),
        wind = w_ok,
        constant_wind_ms = bad_cw
      ),
      class = "whep_error_nh3_wind_diag_input"
    )
  }

  # Direct .nh3w_attach_for_nh3 & .nh3w_check_organic_wind edge arms.
  no_mf <- tibble::tibble(lon = -3.75, lat = 40.25, year = 2010L)
  testthat::expect_identical(
    whep:::.nh3w_attach_for_nh3(no_mf, "manner", wind = w_ok),
    no_mf
  )
  res_0 <- whep:::.mark_access(.nh3w_test_organic_rows()[0L, ], "restricted")
  out_0 <- whep:::.nh3w_attach_for_nh3(res_0, "manner", wind = w_ok)
  testthat::expect_equal(nrow(out_0), 0L)
  testthat::expect_identical(whep::whep_data_access(out_0), "restricted")

  testthat::expect_null(
    whep:::.nh3w_check_organic_wind(no_mf, FALSE)
  )
  testthat::expect_null(
    whep:::.nh3w_check_organic_wind(no_mf, TRUE)
  )
  testthat::expect_error(
    whep:::.nh3w_check_organic_wind(
      tibble::tibble(windspeed_ms = Inf),
      TRUE
    ),
    class = "whep_error_nh3_wind_invalid"
  )
})

testthat::test_that("diagnose_nh3_wind_driver handles 0-row, 0-N, IPCC-only, urban, manner_default-only, and monthly paths", {
  w <- .nh3w_test_wind()

  # 1. 0-row input returns schema-complete diagnostic with NA ratios.
  x0 <- tibble::tibble(
    lon = double(),
    lat = double(),
    year = integer(),
    n_input_t = double(),
    fert_type = character()
  )
  d0 <- whep::diagnose_nh3_wind_driver(x0, wind = w)
  testthat::expect_identical(d0$coverage$n_rows, 0L)
  testthat::expect_identical(d0$coverage$n_cells, 0L)
  testthat::expect_true(is.na(d0$coverage$share_matched_rows))
  testthat::expect_true(is.na(d0$coverage$mean_windspeed_ms))
  testthat::expect_equal(nrow(d0$comparison), 0L)
  testthat::expect_equal(nrow(d0$by_wind_class), 4L)
  testthat::expect_true(all(d0$by_wind_class$n_rows == 0L))
  testthat::expect_true(all(is.na(d0$by_wind_class$share_n_input)))
  testthat::expect_equal(nrow(d0$unmatched), 0L)

  # 2. All-zero n_input_t produces NA implied_ef and pct deltas on MANNER rows (no NaN/Inf).
  x_zero <- dplyr::mutate(.nh3w_test_organic_rows()[1L, ], n_input_t = 0)
  dz <- whep::diagnose_nh3_wind_driver(x_zero, wind = w, constant_wind_ms = 5)
  dz_m <- dplyr::filter(dz$comparison, .data$method != "ipcc_tier1")
  testthat::expect_true(all(dz$comparison$nh3_n_t == 0))
  testthat::expect_true(all(is.na(dz$comparison$implied_ef)))
  testthat::expect_true(all(is.na(dz_m$pct_vs_lpjml)))
  testthat::expect_true(all(is.na(dz_m$pct_vs_ipcc)))
  testthat::expect_true(all(is.na(dz$by_wind_class$share_n_input)))

  # 3. No manner_fertiliser column -> falls back to fert_type classification
  #    and evaluates IPCC Tier 1 only.
  x_nomf <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~n_input_t, ~fert_type,
    -3.75, 40.25, 2010L, 10,         "Synthetic",
     0.25, 52.25, 2010L, 20,         "Liquid",
    -68.75, -51.75, 2010L, 5,        "Recycling"
  )
  d_nomf <- whep::diagnose_nh3_wind_driver(x_nomf, wind = w)
  testthat::expect_identical(d_nomf$coverage$n_organic_rows, 1L)
  testthat::expect_identical(d_nomf$coverage$n_synthetic_rows, 2L)
  testthat::expect_identical(unique(d_nomf$comparison$method), "ipcc_tier1")
  testthat::expect_setequal(d_nomf$comparison$scope, c("all", "organic"))

  # 4. NA in manner_fertiliser disables both MANNER paths -> IPCC only.
  x_namf <- dplyr::mutate(
    .nh3w_test_organic_rows()[1L, ],
    manner_fertiliser = NA_character_
  )
  d_namf <- whep::diagnose_nh3_wind_driver(x_namf, wind = w)
  testthat::expect_identical(unique(d_namf$comparison$method), "ipcc_tier1")

  # 5. manner_fertiliser = "urban" requires NO species column and runs both
  #    manner and manner_default.
  x_urb <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~n_input_t, ~fert_type, ~manner_fertiliser,
    ~rainfall_mm, ~irrigated, ~technique, ~system, ~temp_c,
    ~incorporation_delay_h,
    -3.75, 40.25, 2010L, 10, "Human", "urban",
    40, FALSE, "Broadcast", "Arable", 15, Inf,
     0.25, 52.25, 2010L, 10, "Human", "urban",
    40, FALSE, "Broadcast", "Arable", 15, Inf
  )
  d_urb <- whep::diagnose_nh3_wind_driver(
    x_urb,
    wind = w,
    constant_wind_ms = 9
  )
  testthat::expect_setequal(
    unique(d_urb$comparison$method),
    c("ipcc_tier1", "manner", "manner_default")
  )

  # 6. Missing technique / incorporation_delay_h runs manner_default without manner.
  x_def_only <- dplyr::select(
    .nh3w_test_organic_rows(),
    -"technique",
    -"incorporation_delay_h"
  )
  d_def <- whep::diagnose_nh3_wind_driver(
    x_def_only,
    wind = w,
    constant_wind_ms = 5
  )
  testthat::expect_setequal(
    unique(d_def$comparison$method),
    c("ipcc_tier1", "manner_default")
  )

  # 7. Monthly diagnosis retains month in unmatched and aggregates descending by N.
  x_mon <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~month, ~n_input_t, ~fert_type,
    -3.75, 40.25, 2010L, 1L,     10,         "Liquid",
    15.25, 40.25, 2010L, 1L,     5,          "Liquid",
    15.25, 40.25, 2010L, 1L,     8,          "Liquid",
    20.25, 40.25, 2010L, 7L,     30,         "Liquid"
  )
  d_mon <- whep::diagnose_nh3_wind_driver(
    x_mon,
    wind = w,
    options = list(aggregation = "monthly")
  )
  testthat::expect_true("month" %in% names(d_mon$unmatched))
  testthat::expect_equal(d_mon$unmatched$n_input_t, c(30, 13))
  testthat::expect_identical(d_mon$unmatched$n_rows, c(1L, 2L))
  testthat::expect_equal(
    sum(d_mon$unmatched$n_input_t),
    d_mon$by_wind_class$n_input_t[d_mon$by_wind_class$wind_class == "missing"]
  )
  testthat::expect_equal(sum(d_mon$by_wind_class$share_n_input), 1)
  testthat::expect_identical(
    sum(d_mon$by_wind_class$n_rows),
    d_mon$coverage$n_rows
  )
  testthat::expect_equal(
    d_mon$coverage$share_nowind +
      d_mon$coverage$share_moderawind +
      d_mon$coverage$share_strongwind,
    1
  )
})

testthat::test_that("diagnose_nh3_wind_driver keeps synthetic NH3 invariant across wind scenarios", {
  mixed <- tibble::tribble(
    ~lon,   ~lat,  ~year, ~n_input_t, ~fert_type, ~manner_fertiliser,
    ~soil_ph, ~rate_kg_ha, ~rainfall_mm, ~irrigated, ~technique, ~system,
    ~temp_c, ~temp_c_annual_mean, ~incorporation_delay_h, ~species,
    -3.75,  40.25, 2010L, 15, "Synthetic", "Urea",
    6, 50, 0, FALSE, NA_character_, NA_character_, 8.4, 8.4, NA_real_, NA_character_,
     0.25,  52.25, 2010L, 10, "Liquid", "cattle_slurry",
    NA_real_, NA_real_, 40, FALSE, "Broadcast", "Arable", 15, NA_real_, Inf, "Cattle"
  )
  diag <- whep::diagnose_nh3_wind_driver(
    mixed,
    wind = .nh3w_test_wind(),
    constant_wind_ms = c(2, 5, 9)
  )
  m_all <- dplyr::filter(diag$comparison, .data$method == "manner")
  synth_nh3 <- whep::calculate_nh3(
    dplyr::mutate(mixed[1L, ], windspeed_ms = 3.0),
    method = "manner"
  )$nh3_n_t
  org_nowind <- whep::calculate_nh3(
    dplyr::mutate(mixed[2L, ], windspeed_ms = 2.0),
    method = "manner"
  )$nh3_n_t

  # Organic part scales by 1.0, 1.2, 1.6 while synthetic part stays exact.
  by_scen <- stats::setNames(m_all$nh3_n_t, m_all$wind_scenario)
  testthat::expect_equal(
    unname(by_scen[["missing_wind_nowind"]] - synth_nh3),
    org_nowind,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    unname(by_scen[["constant_5ms"]] - synth_nh3),
    org_nowind * 1.2,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    unname(by_scen[["constant_9ms"]] - synth_nh3),
    org_nowind * 1.6,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    unname(by_scen[["lpjml_wind"]] - synth_nh3),
    org_nowind * 1.2,
    tolerance = 1e-12
  )
})

testthat::test_that("diagnose_nh3_wind_driver handles empty constant_wind_ms without crashing", {
  rows <- .nh3w_test_organic_rows()
  w <- .nh3w_test_wind()

  diag_empty <- whep::diagnose_nh3_wind_driver(
    rows,
    wind = w,
    constant_wind_ms = numeric(0)
  )
  cmp <- diag_empty$comparison
  testthat::expect_setequal(
    unique(cmp$method),
    c("ipcc_tier1", "manner", "manner_default")
  )
  for (m_name in c("manner", "manner_default")) {
    sub <- dplyr::filter(cmp, .data$method == m_name)
    testthat::expect_identical(
      sub$wind_scenario,
      c("lpjml_wind", "missing_wind_nowind")
    )
    testthat::expect_true(all(is.finite(sub$nh3_n_t)))
  }
  testthat::expect_false(any(grepl("^constant_", cmp$wind_scenario)))

  # integer(0) works identically and restricted provenance still propagates.
  rows_res <- whep:::.mark_access(rows, "restricted")
  diag_int0 <- whep::diagnose_nh3_wind_driver(
    rows_res,
    wind = w,
    constant_wind_ms = integer(0)
  )
  testthat::expect_identical(nrow(diag_int0$comparison), nrow(cmp))
  testthat::expect_identical(
    whep::whep_data_access(diag_int0$comparison),
    "restricted"
  )
})

testthat::test_that("attach_nh3_windspeed aborts under nearest_cell when no monthly donor exists", {
  w <- .nh3w_test_wind()
  x_miss_m <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    year = 2010L,
    month = 3L
  )

  # Direct monthly match: year 2010 exists in `w`, but only months 1 and 7.
  testthat::expect_error(
    whep::attach_nh3_windspeed(
      x_miss_m,
      wind = w,
      options = list(
        aggregation = "monthly",
        missing_policy = "nearest_cell"
      )
    ),
    class = "whep_error_nh3_wind_unmatched"
  )

  # Monthly climatology with 0 donors for month 3 also aborts cleanly.
  x_clim_m <- tibble::tibble(
    lon = -3.75,
    lat = 40.25,
    year = 2023L,
    month = 3L
  )
  testthat::expect_error(
    whep::attach_nh3_windspeed(
      x_clim_m,
      wind = w,
      options = list(
        aggregation = "monthly",
        year_policy = "climatology",
        missing_policy = "nearest_cell"
      )
    ),
    class = "whep_error_nh3_wind_unmatched"
  )

  # keep_na still retains NA_real_ stamped "missing_wind" for coverage diagnostics.
  out_keep <- whep::attach_nh3_windspeed(
    x_miss_m,
    wind = w,
    options = list(aggregation = "monthly", missing_policy = "keep_na")
  )
  testthat::expect_true(is.na(out_keep$windspeed_ms))
  testthat::expect_identical(out_keep$method_windspeed, "missing_wind")
})

testthat::test_that(".nh3w_is_organic_row matches explicit known organic labels rather than negation", {
  ft_tbl <- tibble::tibble(
    fert_type = c(
      "Solid",
      "Liquid",
      "Human",
      "Urban",
      "Excreta",
      "Excreta_cattle_monog",
      "Excreta_other",
      "Synthetic",
      "Recycling",
      "SOM",
      "BNF",
      "Deposition",
      NA_character_,
      "Bogus"
    )
  )
  testthat::expect_identical(
    whep:::.nh3w_is_organic_row(ft_tbl),
    c(rep(TRUE, 7L), rep(FALSE, 7L))
  )

  mf_tbl <- tibble::tibble(
    manner_fertiliser = c(
      "cattle_slurry",
      "pig_slurry",
      "FYM",
      "poultry_manure",
      "urban",
      "Urea",
      "AN",
      "CAN",
      "AS",
      NA_character_,
      "Bogus"
    )
  )
  testthat::expect_identical(
    whep:::.nh3w_is_organic_row(mf_tbl),
    c(rep(TRUE, 5L), rep(FALSE, 6L))
  )
})
