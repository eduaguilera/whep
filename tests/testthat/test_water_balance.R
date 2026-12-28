# Every SOC driver build releases the hydrology pin with a full garbage
# collection, which on these few-cell fixtures costs more than the build itself
# and changes no value (whep#1349). The guard test below checks that the
# package still collects once per build.
.socd_real_collect_garbage <- whep:::.collect_garbage
testthat::local_mocked_bindings(
  .collect_garbage = function() invisible(NULL),
  .package = "whep"
)

# Several tests build exactly the same fixture with exactly the same arguments
# and then check a different property of it (whep#1349). `.wb_shared()` runs
# each distinct call once per file. It records the warnings that call raised
# and signals the same condition objects again, in the same order, on every
# use, so `expect_warning()` and `expect_no_warning()` see what the builder
# said. The key is the builder's name plus every argument, so a call that
# differs in anything is built on its own. Results are tibbles, which R copies
# on modification, so a test cannot change what the next one reads.
.wb_shared_env <- new.env(parent = emptyenv())

.wb_shared <- function(builder, ...) {
  key <- rlang::hash(list(builder, ...))
  if (!exists(key, envir = .wb_shared_env, inherits = FALSE)) {
    assign(key, .wb_record(builder, ...), envir = .wb_shared_env)
  }
  hit <- get(key, envir = .wb_shared_env, inherits = FALSE)
  purrr::walk(hit$warnings, warning)
  hit$value
}

.wb_record <- function(builder, ...) {
  warnings <- list()
  value <- withCallingHandlers(
    getExportedValue("whep", builder)(...),
    warning = \(w) {
      warnings <<- c(warnings, list(w))
      invokeRestart("muffleWarning")
    }
  )
  list(value = value, warnings = warnings)
}

testthat::test_that("build_water_balance closes the water budget exactly", {
  testthat::skip_if_not_installed("pointblank")
  wb <- whep::build_water_balance(example = TRUE)

  resid <- wb$water_input_mm -
    (wb$aet_mm + wb$runoff_mm + wb$drainage_mm + wb$soil_water_change_mm)
  testthat::expect_true(all(abs(resid) < 1e-6))

  pointblank::expect_col_exists(
    wb,
    c(
      "lon",
      "lat",
      "polity_code",
      "year",
      "drainage_mm",
      "aet_mm",
      "water_input_mm",
      "method_water"
    )
  )
})

testthat::test_that("method_water records every method member", {
  wb <- whep::build_water_balance(example = TRUE)
  testthat::expect_true(all(
    wb$method_water ==
      "aet:components|drain:seepage|runoff:total_minus_seepage|bg:cft_native"
  ))
})

testthat::test_that("residual drainage still closes the 4-term budget", {
  wb <- whep::build_water_balance(
    method = list(drainage = "residual", runoff = "surface_lateral"),
    example = TRUE
  )
  resid <- wb$water_input_mm -
    (wb$aet_mm + wb$runoff_mm + wb$drainage_mm + wb$soil_water_change_mm)
  testthat::expect_true(all(abs(resid) < 1e-6))
  testthat::expect_true(all(
    wb$method_water ==
      "aet:components|drain:residual|runoff:surface_lateral|bg:cft_native"
  ))
})

testthat::test_that("example exposes footprint columns and prec+irrig split", {
  testthat::skip_if_not_installed("pointblank")
  wb <- whep::build_water_balance(example = TRUE)

  pointblank::expect_col_exists(
    wb,
    c(
      "prec_mm",
      "irrig_mm",
      "blue_consump_mm",
      "green_consump_mm",
      "cft_nir_mm"
    )
  )
  # water input is precipitation plus irrigation, exactly.
  split_resid <- wb$water_input_mm - (wb$prec_mm + wb$irrig_mm)
  testthat::expect_true(all(abs(split_resid) < 1e-6))
})

testthat::test_that("get_soc_climate_drivers returns monthly climate drivers", {
  testthat::skip_if_not_installed("pointblank")
  drv <- whep::get_soc_climate_drivers(example = TRUE)
  pointblank::expect_col_exists(
    drv,
    c(
      "lon",
      "lat",
      "polity_code",
      "year",
      "month",
      "temp_c",
      "swc_topsoil",
      "clay_pct"
    )
  )
  pointblank::expect_col_vals_between(drv, "month", 1, 12)
})

# ---- get_soc_climate_drivers real-path wiring (CRU temp + LPJmL prec/irrig -
# CRU pet). Inject synthetic CRU + LPJmL monthly inputs so no NetCDF is read.

.socd_synthetic <- function() {
  cells <- tibble::tribble(
    ~lon, ~lat,
    9.25, 47.75,
    -3.25, 40.25
  )
  months <- tidyr::expand_grid(cells, year = 2000L, month = 1:12)
  # temp in degrees Celsius; pet in mm per day; prec and irrig in mm per month.
  temp <- dplyr::mutate(months, value = 5 + 10 * (month / 12))
  pet <- dplyr::mutate(months, value = 1 + 2 * (month / 12))
  prec <- dplyr::mutate(months, value = 60)
  irrig <- dplyr::mutate(months, value = 5)
  swc <- tidyr::expand_grid(cells, year = 2000L, month = 1:12, layer = 1:2) |>
    dplyr::mutate(value = dplyr::if_else(layer == 1L, 0.45, 0.40))
  clay <- dplyr::mutate(cells, clay_pct = 22)
  cell_polity <- dplyr::mutate(cells, area_code = c(11L, 203L))
  # Injected loam-class soil hydraulics (t_field 0.29, t_wilt 0.14, porosity
  # 0.43) so the ICBM driver path never reaches the real HWSD reader.
  soil_hydraulic <- dplyr::mutate(
    cells,
    t_field = 0.29,
    t_wilt = 0.14,
    porosity = 0.43
  )
  list(
    temp = temp,
    pet = pet,
    prec = prec,
    irrig = irrig,
    swc = swc,
    clay = clay,
    cell_polity = cell_polity,
    soil_hydraulic = soil_hydraulic
  )
}

testthat::test_that("get_soc_climate_drivers wires CRU temp + prec+irrig-PET", {
  testthat::skip_if_not_installed("pointblank")
  drv <- .wb_shared("get_soc_climate_drivers", data = .socd_synthetic())
  pointblank::expect_col_exists(
    drv,
    c(
      "lon",
      "lat",
      "area_code",
      "year",
      "month",
      "temp_c",
      "swc_topsoil",
      "water_minus_pet_mm",
      "clay_pct",
      "method_water_input"
    )
  )
  # temp_c comes straight from the CRU tmp input.
  jan <- dplyr::filter(drv, month == 1L, area_code == 11L)
  testthat::expect_equal(jan$temp_c, 5 + 10 / 12, tolerance = 1e-8)
  # The water surplus is precipitation plus irrigation minus PET as a monthly
  # total (PET mm per day times the days in the month). January 2000 has 31
  # days and PET per day of one plus two-twelfths.
  expected_wmp <- (60 + 5) - (1 + 2 / 12) * 31
  testthat::expect_equal(jan$water_minus_pet_mm, expected_wmp, tolerance = 1e-6)
  # area_code arrives from the cell-polity crosswalk; swc from LPJmL topsoil.
  testthat::expect_true(all(drv$swc_topsoil == 0.45))
  testthat::expect_setequal(unique(drv$area_code), c(11L, 203L))
})

testthat::test_that("SOC LPJmL readers receive the requested run directory", {
  data <- .socd_synthetic()
  lpjml <- data[c("prec", "irrig")]
  data$prec <- NULL
  data$irrig <- NULL
  calls <- list()
  testthat::local_mocked_bindings(
    read_lpjml_hydrology = function(
      var,
      run_dir = NULL,
      years = NULL,
      monthly = FALSE,
      ...
    ) {
      calls[[length(calls) + 1L]] <<- list(
        var = var,
        run_dir = run_dir,
        years = years,
        monthly = monthly
      )
      lpjml[[var]]
    },
    .package = "whep"
  )

  whep::get_soc_climate_drivers(
    run_dir = "/tmp/intended-lpjml-run",
    years = 2000L,
    data = data
  )

  # soiltemp1/soiltemp2 join the list because the SOC drivers now emit
  # `temp_soil_c` as the depth-weighted 0-30 cm blend of LPJmL's two layers.
  testthat::expect_setequal(
    vapply(calls, `[[`, character(1), "var"),
    c("prec", "irrig", "soiltemp1", "soiltemp2")
  )
  testthat::expect_true(all(vapply(
    calls,
    \(x) identical(x$run_dir, "/tmp/intended-lpjml-run"),
    logical(1)
  )))
  testthat::expect_true(all(vapply(
    calls,
    \(x) identical(x$years, 2000L) && isTRUE(x$monthly),
    logical(1)
  )))
})

testthat::test_that("SOC years filter also applies to injected inputs", {
  data <- .socd_synthetic()
  time_inputs <- c("temp", "pet", "prec", "irrig", "swc")
  for (name in time_inputs) {
    data[[name]] <- dplyr::bind_rows(
      data[[name]],
      dplyr::mutate(data[[name]], year = 2001L)
    )
  }

  out <- whep::get_soc_climate_drivers(years = 2000L, data = data)

  testthat::expect_setequal(out$year, 2000L)
  testthat::expect_equal(nrow(out), 24L)
})

testthat::test_that("SOC drivers feed a plausible HSOC modifier", {
  drv <- .wb_shared("get_soc_climate_drivers", data = .socd_synthetic())
  one <- dplyr::filter(drv, area_code == 11L) |> dplyr::arrange(month)
  cm <- whep::soc_rate_modifier_rothc(
    temp_c = one$temp_c,
    water_minus_pet_mm = one$water_minus_pet_mm,
    clay_pct = one$clay_pct[1],
    soil_cover = 0
  )
  testthat::expect_true(is.finite(cm))
  testthat::expect_gt(cm, 0)
  testthat::expect_lt(cm, 2)
})

testthat::test_that("SOC drivers emit the Century and AMG climate columns", {
  testthat::skip_if_not_installed("pointblank")
  drv <- .wb_shared("get_soc_climate_drivers", data = .socd_synthetic())
  pointblank::expect_col_exists(
    drv,
    c("precip_mm", "pet_mm", "water_balance_mm")
  )
  one <- dplyr::filter(drv, area_code == 11L) |> dplyr::arrange(month)
  # precip_mm is precipitation only (irrigation excluded), from the LPJmL prec
  # input of 60 mm every month; pet_mm is the CRU mm/day times days in month.
  testthat::expect_true(all(one$precip_mm == 60))
  testthat::expect_equal(one$pet_mm[1], (1 + 2 / 12) * 31, tolerance = 1e-8)
  # water_balance_mm is the annual sum of the monthly water surplus, identical
  # on every month of the cell-year (the AMG per-cell-year scalar).
  testthat::expect_equal(
    unique(one$water_balance_mm),
    sum(one$water_minus_pet_mm),
    tolerance = 1e-8
  )
  testthat::expect_length(unique(one$water_balance_mm), 1)
})

testthat::test_that("SOC drivers drive non-neutral Century and AMG modifiers", {
  drv <- .wb_shared("get_soc_climate_drivers", data = .socd_synthetic())
  one <- dplyr::filter(drv, area_code == 11L) |> dplyr::arrange(month)
  century <- whep::soc_rate_modifier_century(
    temp_c = one$temp_c,
    precip_mm = one$precip_mm,
    pet_mm = one$pet_mm
  )
  amg <- whep::soc_rate_modifier_amg(
    temp_c = one$temp_c,
    water_balance_mm = one$water_balance_mm
  )
  # A finite modifier that is NOT exactly 1 confirms the drivers reach the
  # modifier rather than the neutral fallback the missing columns used to force.
  testthat::expect_true(is.finite(century) && century > 0 && century != 1)
  testthat::expect_true(is.finite(amg) && amg > 0 && amg != 1)
  testthat::expect_equal(century, 0.19223662444227, tolerance = 1e-6)
  testthat::expect_equal(amg, 0.603259664579879, tolerance = 1e-6)
})

testthat::test_that("SOC drivers emit the ICBM moisture columns", {
  testthat::skip_if_not_installed("pointblank")
  drv <- .wb_shared("get_soc_climate_drivers", data = .socd_synthetic())
  pointblank::expect_col_exists(
    drv,
    c("theta", "t_field", "t_wilt", "porosity")
  )
  # The injected loam-class references arrive unchanged, and theta is the
  # topsoil fractional saturation times the cell porosity, NOT the 0.4
  # whole-profile constant used elsewhere in the water balance.
  testthat::expect_true(all(drv$t_field == 0.29))
  testthat::expect_true(all(drv$t_wilt == 0.14))
  testthat::expect_true(all(drv$porosity == 0.43))
  testthat::expect_equal(drv$theta, drv$swc_topsoil * drv$porosity)
  # swc_topsoil is 0.45 in the fixture, so theta is 0.45 * 0.43, well above the
  # 0.4 * 0.45 the old whole-profile porosity constant would have given.
  testthat::expect_true(all(abs(drv$theta - 0.45 * 0.43) < 1e-9))
  testthat::expect_false(isTRUE(all.equal(unique(drv$theta), 0.45 * 0.4)))
})

testthat::test_that("the texture-class hydraulic table is physically ordered", {
  hyd <- whep::soil_hydraulic_by_texture
  # Every USDA class: wilting point < field capacity < porosity, all in (0, 1).
  testthat::expect_true(all(hyd$wilting_point > 0 & hyd$wilting_point < 1))
  testthat::expect_true(all(hyd$field_capacity > hyd$wilting_point))
  testthat::expect_true(all(hyd$porosity > hyd$field_capacity))
  testthat::expect_true(all(hyd$porosity < 1))
  # The HWSD code crosswalk resolves every code 1..13 to a class in the table.
  joined <- dplyr::inner_join(
    whep::hwsd_texture_usda,
    hyd,
    by = "usda_texture_class"
  )
  testthat::expect_equal(nrow(joined), 13L)
  # Spot-check the two clay codes (heavy = 1, light = 3) both map to clay
  # (porosity 0.47), and code 13 maps to sand (porosity 0.43).
  clay_codes <- joined[joined$t_usda_tex %in% c(1L, 3L), ]
  testthat::expect_true(all(clay_codes$usda_texture_class == "clay"))
  testthat::expect_true(all(clay_codes$porosity == 0.47))
  sand <- joined[joined$t_usda_tex == 13L, ]
  testthat::expect_equal(sand$field_capacity, 0.08)
})

testthat::test_that("SOC drivers drive a non-neutral ICBM modifier end-to-end", {
  drv <- .wb_shared("get_soc_climate_drivers", data = .socd_synthetic())
  one <- dplyr::filter(drv, area_code == 11L) |> dplyr::arrange(month)
  # The all-present check in .soc_climate_drivers("icbm") now succeeds, so the
  # ICBM moisture response actually runs instead of the neutral-1 fallback.
  icbm <- whep::soc_rate_modifier_icbm(
    temp_c = one$temp_c,
    theta = one$theta,
    t_field = one$t_field,
    t_wilt = one$t_wilt,
    porosity = one$porosity
  )
  testthat::expect_true(is.finite(icbm) && icbm > 0 && icbm != 1)
  # Feeding the four ICBM drivers into calculate_soc_dynamics(model = "icbm")
  # yields a trajectory that DIFFERS from the neutral-modifier one.
  driven <- whep::calculate_soc_dynamics(
    model = "icbm",
    data = list(
      initial_soc_mgc_ha = 50,
      c_input_mgc_ha_yr = 2,
      years = 5,
      temp_c = one$temp_c,
      theta = one$theta,
      t_field = one$t_field[1],
      t_wilt = one$t_wilt[1],
      porosity = one$porosity[1]
    )
  )
  neutral <- whep::calculate_soc_dynamics(
    model = "icbm",
    data = list(
      initial_soc_mgc_ha = 50,
      c_input_mgc_ha_yr = 2,
      years = 5,
      climate_modifier = 1
    )
  )
  final_driven <- dplyr::last(driven$soc_total)
  final_neutral <- dplyr::last(neutral$soc_total)
  testthat::expect_true(is.finite(final_driven))
  testthat::expect_gt(abs(final_driven - final_neutral), 1e-6)
})

# ---- Real-data smoke test (skip if CRU dir absent): read a few 2000 cells.
testthat::test_that("get_soc_climate_drivers reads real CRU for a few cells", {
  cru_dir <- Sys.getenv("WHEP_CRU_DIR", "")
  testthat::skip_if_not(
    file.exists(file.path(cru_dir, "cru_ts4.09.1901.2024.tmp.dat.nc")),
    "CRU TS 4.09 tmp file not found."
  )
  tmp <- whep::read_cru_climate("tmp", years = 2000L)
  pet <- whep::read_cru_climate("pet", years = 2000L)
  # A handful of European land cells.
  sel <- tmp |>
    dplyr::filter(lon > -5, lon < 5, lat > 40, lat < 50) |>
    dplyr::distinct(lon, lat) |>
    head(4)
  temp_sel <- dplyr::semi_join(tmp, sel, by = c("lon", "lat"))
  pet_sel <- dplyr::semi_join(pet, sel, by = c("lon", "lat"))
  testthat::expect_true(all(is.finite(temp_sel$value)))
  testthat::expect_true(all(temp_sel$value > -40 & temp_sel$value < 40))
  # PET in mm/day is small and positive.
  testthat::expect_true(all(pet_sel$value >= 0 & pet_sel$value < 20))
})

testthat::test_that("polity resolution aggregates by year and polity_code", {
  testthat::skip_if_not_installed("pointblank")
  grid <- whep::build_water_balance(resolution = "grid", example = TRUE)
  pol <- whep::build_water_balance(resolution = "polity", example = TRUE)

  pointblank::expect_col_exists(pol, c("year", "polity_code"))
  testthat::expect_false(rlang::has_name(pol, "lon"))
  testthat::expect_equal(
    nrow(pol),
    nrow(dplyr::distinct(grid, year, polity_code))
  )
})

testthat::test_that("an invalid drainage method is rejected", {
  testthat::expect_error(
    whep::build_water_balance(method = list(drainage = "nonsense")),
    "drainage"
  )
})

testthat::test_that("an invalid runoff method is rejected", {
  testthat::expect_error(
    whep::build_water_balance(method = list(runoff = "total")),
    "runoff"
  )
})

# Residual drainage stands in for an absent seepage file; total_minus_seepage
# subtracts that file. The pair cannot be computed, and silently swapping the
# runoff method would be a fallback, so it aborts -- on the example path too.
testthat::test_that("residual drainage refuses total_minus_seepage runoff", {
  testthat::expect_error(
    whep::build_water_balance(
      method = list(drainage = "residual"),
      example = TRUE
    ),
    class = "whep_wb_runoff_drainage"
  )
  testthat::expect_error(
    whep::build_water_balance(
      method = list(drainage = "residual", runoff = "total_minus_seepage"),
      data = .wb_synthetic_monthly()$inputs
    ),
    class = "whep_wb_runoff_drainage"
  )
})

# ---- Real-path closure test (exercises read -> compute -> blue_green ->
# finalise on synthetic per-cell MONTHLY inputs; NOT the fixture). The synthetic
# inputs are constructed so the 4-term budget closes exactly, i.e. precipitation
# plus irrigation equals AET plus runoff plus seepage plus the storage change.
# .wb_synthetic_monthly() lives in helper_water_balance.R.
testthat::test_that("real-path 4-term budget closes within 1% (runoff included)", {
  testthat::skip_if_not_installed("pointblank")
  syn <- .wb_synthetic_monthly()
  wb <- suppressWarnings(
    whep::build_water_balance(data = syn$inputs, example = FALSE)
  )

  resid <- wb$water_input_mm -
    (wb$aet_mm + wb$runoff_mm + wb$drainage_mm + wb$soil_water_change_mm)
  testthat::expect_true(all(abs(resid) < 0.01 * wb$water_input_mm))
  testthat::expect_true(all(wb$runoff_mm > 0))
  pointblank::expect_col_exists(wb, c("runoff_mm", "drainage_mm"))
})

# whep#1530: LPJmL's total runoff already carries the groundwater outflow that
# seepage feeds, so adding seepage on top of it books the same water twice.
# The fixture's total runoff includes the seepage, as LPJmL's does; the budget
# must close with seepage counted once, as drainage, and runoff_mm must be the
# runoff that is not seepage.
testthat::test_that("seepage is counted once, not in runoff and drainage", {
  syn <- .wb_synthetic_monthly()
  wb <- suppressWarnings(
    whep::build_water_balance(data = syn$inputs, example = FALSE)
  )

  resid <- wb$water_input_mm -
    (wb$aet_mm + wb$runoff_mm + wb$drainage_mm + wb$soil_water_change_mm)
  testthat::expect_equal(resid, rep(0, nrow(wb)), tolerance = 1e-9)
  testthat::expect_equal(wb$drainage_mm, rep(syn$seepage_annual, nrow(wb)))
  testthat::expect_equal(
    wb$runoff_mm,
    rep(syn$surface_lateral_annual, nrow(wb))
  )
})

testthat::test_that("surface_lateral runoff also counts seepage once", {
  syn <- .wb_synthetic_monthly()
  inputs <- syn$inputs
  # Only the surface and lateral outputs may be read: poison the total so a
  # read of it would move runoff_mm.
  inputs$runoff <- dplyr::mutate(inputs$runoff, value = NA_real_)
  wb <- suppressWarnings(whep::build_water_balance(
    method = list(runoff = "surface_lateral"),
    data = inputs
  ))

  resid <- wb$water_input_mm -
    (wb$aet_mm + wb$runoff_mm + wb$drainage_mm + wb$soil_water_change_mm)
  testthat::expect_equal(resid, rep(0, nrow(wb)), tolerance = 1e-9)
  testthat::expect_equal(
    wb$runoff_mm,
    rep(syn$surface_lateral_annual, nrow(wb))
  )
  testthat::expect_true(all(stringr::str_detect(
    wb$method_water,
    "runoff:surface_lateral"
  )))
})

# total_minus_seepage nets this year's seepage out of this year's runoff, so a
# cell whose groundwater store is draining (outflow above seepage) keeps the
# excess in runoff_mm, and one that is filling can go negative. That is the
# method's documented behaviour, not an error; the guard is that it is returned
# as computed, not floored to zero, which would reopen the budget.
testthat::test_that("total_minus_seepage keeps a negative runoff as computed", {
  inputs <- .wb_synthetic_monthly()$inputs
  inputs$runoff <- dplyr::mutate(inputs$runoff, value = 0)
  wb <- suppressWarnings(whep::build_water_balance(data = inputs))
  testthat::expect_equal(wb$runoff_mm, rep(-120, nrow(wb)))
})

testthat::test_that("residual drainage does not read an absent seepage file", {
  inputs <- .wb_synthetic_monthly()$inputs
  inputs$seepage <- NULL
  testthat::local_mocked_bindings(
    read_lpjml_hydrology = function(...) {
      stop("no hydrology reader should be called for fully injected inputs")
    },
    .package = "whep"
  )

  wb <- suppressWarnings(whep::build_water_balance(
    method = list(drainage = "residual", runoff = "surface_lateral"),
    data = inputs
  ))

  testthat::expect_true(all(is.finite(wb$drainage_mm)))
  # The fixture has no baseflow or overflow, so the residual is the seepage.
  testthat::expect_equal(
    wb$drainage_mm,
    rep(.wb_synthetic_monthly()$seepage_annual, nrow(wb))
  )
  testthat::expect_true(all(stringr::str_detect(
    wb$method_water,
    "drain:residual"
  )))
})

testthat::test_that("real-path method_water records the blue_green choice", {
  syn <- .wb_synthetic_monthly()
  wb <- suppressWarnings(
    whep::build_water_balance(data = syn$inputs, example = FALSE)
  )
  testthat::expect_true(all(stringr::str_detect(wb$method_water, "bg:")))
})

testthat::test_that("cft_native without per-CFT data warns and falls back", {
  syn <- .wb_synthetic_monthly()
  testthat::expect_warning(
    wb <- whep::build_water_balance(data = syn$inputs, example = FALSE),
    "per-CFT consumptive water"
  )
  testthat::expect_true(all(
    stringr::str_detect(wb$method_water, "bg:irrig_share_fallback")
  ))
})

testthat::test_that("cft_native uses per-CFT consumptive water when supplied", {
  syn <- .wb_synthetic_monthly()
  cells <- dplyr::distinct(syn$inputs$prec, lon, lat, year)
  # A real per-CFT cube always carries a band identity; the weighting
  # needs one to look up the stand fraction.
  syn$inputs$cft_consump_water_b <- dplyr::mutate(
    cells,
    band = 3L,
    band_name = "irrigated maize",
    value = 120
  )
  syn$inputs$cft_consump_water_g <- dplyr::mutate(
    cells,
    band = 3L,
    band_name = "irrigated maize",
    value = 280
  )

  wb <- whep::build_water_balance(data = syn$inputs, example = FALSE)
  testthat::expect_true(all(stringr::str_detect(
    wb$method_water,
    "bg:cft_native"
  )))
  # blue share = 120 / (120 + 280) = 0.3 of total AET.
  testthat::expect_equal(wb$aet_blue_mm, wb$aet_mm * 0.3, tolerance = 1e-8)
})

testthat::test_that("real-path rejects an invalid drainage method", {
  syn <- .wb_synthetic_monthly()
  testthat::expect_error(
    whep::build_water_balance(
      method = list(drainage = "nonsense"),
      data = syn$inputs
    ),
    "drainage"
  )
})

testthat::test_that("real-path exposes prec/irrig split and footprint cols", {
  testthat::skip_if_not_installed("pointblank")
  syn <- .wb_synthetic_monthly()
  wb <- suppressWarnings(
    whep::build_water_balance(data = syn$inputs, example = FALSE)
  )

  pointblank::expect_col_exists(
    wb,
    c(
      "prec_mm",
      "irrig_mm",
      "blue_consump_mm",
      "green_consump_mm",
      "cft_nir_mm"
    )
  )
  split_resid <- wb$water_input_mm - (wb$prec_mm + wb$irrig_mm)
  testthat::expect_true(all(abs(split_resid) < 1e-6))
  # 4-term closure STILL holds alongside the additive prec/irrig split.
  resid <- wb$water_input_mm -
    (wb$aet_mm + wb$runoff_mm + wb$drainage_mm + wb$soil_water_change_mm)
  testthat::expect_true(all(abs(resid) < 0.01 * wb$water_input_mm))
})

testthat::test_that("blue/green consumptive equal the per-CFT mm summed", {
  syn <- .wb_synthetic_monthly()
  cells <- dplyr::distinct(syn$inputs$prec, lon, lat, year)
  # Two crop bands per cell so the per-cell sum is exercised.
  syn$inputs$cft_consump_water_b <- dplyr::bind_rows(
    dplyr::mutate(cells, band = 3L, band_name = "irrigated maize", value = 50),
    dplyr::mutate(
      cells,
      band = 30L,
      band_name = "irrigated grassland",
      value = 70
    )
  )
  syn$inputs$cft_consump_water_g <- dplyr::bind_rows(
    dplyr::mutate(cells, band = 3L, band_name = "irrigated maize", value = 100),
    dplyr::mutate(
      cells,
      band = 30L,
      band_name = "irrigated grassland",
      value = 180
    )
  )

  wb <- whep::build_water_balance(data = syn$inputs, example = FALSE)
  # cft_consump_water_b summed over bands gives blue_consump_mm (50 + 70).
  testthat::expect_equal(
    wb$blue_consump_mm,
    rep(120, nrow(wb)),
    tolerance = 1e-8
  )
  testthat::expect_equal(
    wb$green_consump_mm,
    rep(280, nrow(wb)),
    tolerance = 1e-8
  )
})

testthat::test_that("bands selects which CFT bands are summed", {
  syn <- .wb_synthetic_monthly()
  cells <- dplyr::distinct(syn$inputs$prec, lon, lat, year)
  syn$inputs$cft_consump_water_g <- dplyr::bind_rows(
    dplyr::mutate(cells, band = 3L, band_name = "rainfed maize", value = 180),
    dplyr::mutate(
      cells,
      band = 14L,
      band_name = "rainfed grassland",
      value = 100
    )
  )
  syn$inputs$cft_consump_water_b <- dplyr::mutate(
    cells,
    band = 14L,
    band_name = "rainfed grassland",
    value = 20
  )

  grass <- whep::build_water_balance(
    data = syn$inputs,
    bands = "rainfed grassland"
  )
  # Grassland alone (100), not the whole-cell total (100 + 180).
  testthat::expect_equal(
    grass$green_consump_mm,
    rep(100, nrow(grass)),
    tolerance = 1e-8
  )

  # The default still totals every band, so existing callers are unaffected.
  all_bands <- whep::build_water_balance(data = syn$inputs)
  testthat::expect_equal(
    all_bands$green_consump_mm,
    rep(280, nrow(all_bands)),
    tolerance = 1e-8
  )
})

testthat::test_that("an unknown or unnameable band aborts", {
  syn <- .wb_synthetic_monthly()
  cells <- dplyr::distinct(syn$inputs$prec, lon, lat, year)
  named <- dplyr::mutate(
    cells,
    band = 14L,
    band_name = "rainfed grassland",
    value = 100
  )
  syn$inputs$cft_consump_water_b <- named
  syn$inputs$cft_consump_water_g <- named

  # suppressWarnings: equal blue and green on a rainfed band also trips the
  # #737 rainfed-blue detector, which fires before this abort.
  testthat::expect_error(
    suppressWarnings(
      whep::build_water_balance(data = syn$inputs, bands = "rainfed sorghum")
    ),
    "not in this input"
  )

  # A band-name-less input cannot be filtered: aborting beats silently
  # returning the whole-cell total under a grassland-only request.
  syn$inputs$cft_consump_water_g <- dplyr::select(named, -band_name)
  testthat::expect_error(
    whep::build_water_balance(data = syn$inputs, bands = "rainfed grassland"),
    "band_name"
  )
})

testthat::test_that("polity resolution carries the new footprint columns", {
  testthat::skip_if_not_installed("pointblank")
  pol <- whep::build_water_balance(resolution = "polity", example = TRUE)
  pointblank::expect_col_exists(
    pol,
    c(
      "prec_mm",
      "irrig_mm",
      "blue_consump_mm",
      "green_consump_mm",
      "cft_nir_mm"
    )
  )
  # cft_nir_mm is all-NA in the fixture; the all-NA guard keeps it NA, not NaN.
  testthat::expect_true(all(is.na(pol$cft_nir_mm)))
})

testthat::test_that("a single NA-weight cell does not poison the polity mean", {
  # Put both synthetic cells in one polity, then give the second cell an NA
  # cell_area_ha (a border/coastal crosswalk row). The polity aggregate must be
  # the first cell's value, not NA for the whole polity.
  syn <- .wb_synthetic_monthly()
  cells <- dplyr::distinct(syn$inputs$prec, lon, lat)
  syn$inputs$cell_polity <- tibble::tibble(
    lon = cells$lon,
    lat = cells$lat,
    area_code = 11L,
    polity_frac = 1,
    cell_area_ha = c(30000, NA_real_)
  )
  grid <- suppressWarnings(
    whep::build_water_balance(data = syn$inputs, resolution = "grid")
  )
  pol <- suppressWarnings(
    whep::build_water_balance(data = syn$inputs, resolution = "polity")
  )
  keep_cell <- dplyr::filter(grid, lon == cells$lon[1], lat == cells$lat[1])
  # Exactly one polity-year row, and every depth column finite (not NA) and
  # equal to the surviving (non-NA-weight) cell's value.
  testthat::expect_equal(nrow(pol), 1L)
  testthat::expect_false(is.na(pol$water_input_mm))
  testthat::expect_equal(
    pol$water_input_mm,
    keep_cell$water_input_mm,
    tolerance = 1e-6
  )
  testthat::expect_equal(pol$aet_mm, keep_cell$aet_mm, tolerance = 1e-6)
  testthat::expect_equal(
    pol$drainage_mm,
    keep_cell$drainage_mm,
    tolerance = 1e-6
  )
})

testthat::test_that("zero-area polity weights return NA rather than NaN", {
  all_zero <- whep:::.wb_weighted_mean(c(1, 2), c(0, 0))
  one_valid <- whep:::.wb_weighted_mean(c(1, 3), c(0, 2))

  testthat::expect_true(is.na(all_zero))
  testthat::expect_false(is.nan(all_zero))
  testthat::expect_equal(one_valid, 3)
})

# Two cells in one polity with DIFFERENT per-cell flux totals (so
# water_input_mm/aet_mm genuinely differ) and DIFFERENT weights
# (polity_frac * cell_area_ha). Each cell's own 4-term budget closes exactly
# (no runoff/drainage, single-layer swc held constant so soil_water_change is
# 0), which keeps the fixture simple while still varying the two depth values
# the weighted mean must respect.
.wb_two_cell_diff_depths <- function() {
  cells <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~prec, ~irrig, ~aet_total,
    9.25, 47.75, 11L, 500, 0, 300,
    -3.25, 40.25, 11L, 900, 0, 300
  )
  months <- tidyr::expand_grid(
    dplyr::select(cells, lon, lat, area_code, prec, irrig, aet_total),
    month = 1:12
  ) |>
    dplyr::mutate(
      year = 2000L,
      transp = aet_total / 12,
      evap = 0,
      interc = 0,
      runoff = 0,
      seepage = 0,
      prec_m = prec / 12,
      irrig_m = irrig / 12
    )
  to_long <- function(var) {
    dplyr::select(months, lon, lat, year, month, value = dplyr::all_of(var))
  }
  swc <- tidyr::expand_grid(
    dplyr::select(cells, lon, lat),
    year = 2000L,
    month = 1:12,
    layer = 1L
  ) |>
    dplyr::mutate(value = 0.3)
  cell_polity <- tibble::tibble(
    lon = cells$lon,
    lat = cells$lat,
    area_code = cells$area_code,
    polity_frac = 1,
    cell_area_ha = c(10000, 90000)
  )
  list(
    transp = to_long("transp"),
    evap = to_long("evap"),
    interc = to_long("interc"),
    prec = to_long("prec_m"),
    irrig = to_long("irrig_m"),
    runoff = to_long("runoff"),
    seepage = to_long("seepage"),
    swc = swc,
    cell_polity = cell_polity
  )
}

testthat::test_that("polity mean is genuinely area-weighted, not a plain mean", {
  # water_input_mm (prec) is 500 for the light-weight cell (10000 ha) and 900
  # for the heavy-weight cell (90000 ha). A plain unweighted mean would give
  # 700; the area-weighted mean is much closer to 900, so this fails if
  # .wb_aggregate_polity() silently used mean() instead of
  # stats::weighted.mean().
  inputs <- .wb_two_cell_diff_depths()
  grid <- suppressWarnings(
    whep::build_water_balance(data = inputs, resolution = "grid")
  )
  pol <- suppressWarnings(
    whep::build_water_balance(data = inputs, resolution = "polity")
  )
  grid <- dplyr::inner_join(grid, inputs$cell_polity, by = c("lon", "lat"))
  expected_water_input <- stats::weighted.mean(
    grid$water_input_mm,
    grid$cell_area_ha
  )
  unweighted_water_input <- mean(grid$water_input_mm)

  testthat::expect_equal(nrow(pol), 1L)
  testthat::expect_equal(
    pol$water_input_mm,
    expected_water_input,
    tolerance = 1e-8
  )
  testthat::expect_equal(pol$water_input_mm, 860, tolerance = 1e-8)
  # Sanity: the two cells' depths and weights genuinely differ, so the
  # weighted and unweighted means are not coincidentally equal.
  testthat::expect_true(
    abs(expected_water_input - unweighted_water_input) > 1e-3
  )
})

testthat::test_that("a genuinely mixed NA-weight polity keeps only the valid cells' weighted mean", {
  # T10a fix regression (R/water_balance.R .wb_weighted_mean): three cells in
  # one polity, two with DIFFERENT valid depths/weights (the 500/10000 and
  # 900/90000 fixture cells) and a third with an NA cell_area_ha. The polity
  # aggregate must equal the weighted mean of the two VALID cells only, not NA
  # and not a mean that folds in the NA-weight cell.
  inputs <- .wb_two_cell_diff_depths()
  third_cell <- tibble::tribble(
    ~lon, ~lat, ~area_code,
    50.25, 10.25, 11L
  )
  months <- tidyr::expand_grid(third_cell, month = 1:12) |>
    dplyr::mutate(
      year = 2000L,
      transp = 60,
      evap = 0,
      interc = 0,
      irrig = 0,
      runoff = 0,
      seepage = 0,
      prec = 100
    )
  swc_extra <- tidyr::expand_grid(third_cell, month = 1:12, layer = 1L) |>
    dplyr::mutate(year = 2000L, value = 0.3)
  to_long <- function(data, var) {
    dplyr::select(data, lon, lat, year, month, value = dplyr::all_of(var))
  }
  inputs$transp <- dplyr::bind_rows(inputs$transp, to_long(months, "transp"))
  inputs$evap <- dplyr::bind_rows(inputs$evap, to_long(months, "evap"))
  inputs$interc <- dplyr::bind_rows(inputs$interc, to_long(months, "interc"))
  inputs$prec <- dplyr::bind_rows(inputs$prec, to_long(months, "prec"))
  inputs$irrig <- dplyr::bind_rows(inputs$irrig, to_long(months, "irrig"))
  inputs$runoff <- dplyr::bind_rows(inputs$runoff, to_long(months, "runoff"))
  inputs$seepage <- dplyr::bind_rows(inputs$seepage, to_long(months, "seepage"))
  inputs$swc <- dplyr::bind_rows(inputs$swc, swc_extra)

  cells <- dplyr::distinct(inputs$prec, lon, lat)
  inputs$cell_polity <- tibble::tibble(
    lon = cells$lon,
    lat = cells$lat,
    area_code = 11L,
    polity_frac = 1,
    cell_area_ha = c(10000, 90000, NA_real_)
  )

  grid <- suppressWarnings(
    whep::build_water_balance(data = inputs, resolution = "grid")
  )
  pol <- suppressWarnings(
    whep::build_water_balance(data = inputs, resolution = "polity")
  )
  valid_grid <- dplyr::filter(grid, lon != third_cell$lon) |>
    dplyr::inner_join(inputs$cell_polity, by = c("lon", "lat"))
  expected_water_input <- stats::weighted.mean(
    valid_grid$water_input_mm,
    valid_grid$cell_area_ha
  )

  testthat::expect_equal(nrow(pol), 1L)
  testthat::expect_false(is.na(pol$water_input_mm))
  testthat::expect_equal(
    pol$water_input_mm,
    expected_water_input,
    tolerance = 1e-8
  )
  testthat::expect_equal(pol$water_input_mm, 860, tolerance = 1e-8)
})

testthat::test_that(".wb_attach_polity drops unsimulated cells and warns (#381)", {
  # A, B: simulated (finite drainage) and in the crosswalk -> kept.
  # C: in the crosswalk but no model data (non-finite drainage, a crosswalk
  #    cell outside the simulated grid) -> must be dropped, not passed as NaN.
  # E: simulated but absent from the crosswalk -> warned (would be dropped by
  #    the join and silently lost from the polity aggregation).
  terms <- tibble::tribble(
    ~lon, ~lat, ~drainage_mm, ~aet_mm,
    0.25, 0.25, 100, 1,
    0.75, 0.25, 120, 1,
    0.25, 0.75, NaN, 1,
    0.75, 0.75, 90, 1
  )
  crosswalk <- tibble::tribble(
    ~lon, ~lat, ~area_code, ~polity_frac, ~cell_area_ha,
    0.25, 0.25, 11L, 1, 30000,
    0.75, 0.25, 203L, 1, 30000,
    0.25, 0.75, 250L, 1, 30000,
    0.15, 0.15, 76L, 1, 30000
  )
  warnings <- character(0)
  out <- withCallingHandlers(
    whep:::.wb_attach_polity(terms, list(cell_polity = crosswalk)),
    warning = function(cond) {
      warnings <<- c(warnings, conditionMessage(cond))
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_true(any(grepl("no polity", warnings)))
  testthat::expect_true(any(grepl("no LPJmL model data", warnings)))
  testthat::expect_setequal(
    paste(out$lon, out$lat),
    c("0.25 0.25", "0.75 0.25")
  )
  testthat::expect_true(all(is.finite(out$drainage_mm)))
})

testthat::test_that("polity_area_crosswalk carries the iso3c->area_code crosswalk (#381 guard)", {
  # inst/scripts/prepare_spatialize_all.R maps iso3c -> area_code via
  # whep::polity_area_crosswalk for both the country grid and the cell x polity
  # crosswalk. Guard the columns it needs so a future schema drift fails loudly.
  cw <- whep::polity_area_crosswalk
  testthat::expect_true(all(c("area_iso3c", "area_code") %in% names(cw)))
  testthat::expect_true(any(!is.na(cw$area_code) & !is.na(cw$area_iso3c)))
})

# ---- The LPJmL hydrology pin seam ------------------------------------------
# get_soc_climate_drivers() must work without an LPJmL run. Only the three
# LPJmL monthly drivers are pinned; CRU temperature and the HWSD texture
# products stay local because a user can download both.

.socd_pin_fixture <- function() {
  tibble::tribble(
    ~lon, ~lat, ~year, ~month, ~swc_topsoil, ~prec_mm, ~irrig_mm,
    0.25, 40.25, 2000L, 1L, 0.4, 50, 5,
    0.25, 40.25, 2000L, 2L, 0.5, 60, 0
  )
}

testthat::test_that("no pin is fetched when a run directory is available", {
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "/some/run")
  testthat::expect_null(whep:::.socd_pin_hydrology(list(), NULL, NULL))
  testthat::expect_null(
    whep:::.socd_pin_hydrology(list(), "/explicit/run", NULL)
  )
})

testthat::test_that("no pin is fetched when every LPJmL var is supplied", {
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  supplied <- list(swc = "a", prec = "b", irrig = "c")
  testthat::expect_null(whep:::.socd_pin_hydrology(supplied, NULL, NULL))
})

testthat::test_that("a partial injection still needs the pin", {
  # Only prec supplied: swc and irrig must still be sourced, so the pin is
  # needed. Guards against a partial override silently zeroing the others.
  # Asserts the decision, not a failed fetch, so it never touches the network.
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  testthat::expect_true(
    whep:::.socd_needs_pin(list(prec = .socd_pin_fixture()), NULL)
  )
  testthat::expect_false(
    whep:::.socd_needs_pin(list(prec = 1, swc = 1, irrig = 1), NULL)
  )
})

testthat::test_that("pin columns are reshaped to the reader contract", {
  out <- whep:::.socd_pin_var(.socd_pin_fixture(), "prec_mm")
  testthat::expect_equal(
    names(out),
    c("lon", "lat", "year", "month", "value")
  )
  testthat::expect_equal(out$value, c(50, 60))
  testthat::expect_null(whep:::.socd_pin_var(NULL, "prec_mm"))
})

testthat::test_that("the pin error names both ways out", {
  # A deliberately unregistered alias so this fails in the local lookup and
  # never reaches the board -- the point is the message, not the transport.
  testthat::expect_error(
    whep:::.read_lpjml_pin("lpjml-not-a-registered-alias"),
    "WHEP_LPJML_RUN_DIR"
  )
})

# ---- Year-scoped polity validity (whep#462) ---------------------------------
#
# `data$cell_polity` is a present-day rasterization with no year dimension,
# while polity validity IS year-scoped, so a cell labelled `area_code` 52
# (Azerbaijan) carries that label in 1901 as readily as in 2009 and the polity
# resolution falls back to `AZE-1991-2025`, a state that did not exist then.
# Two cells, one whose area code is valid across the whole span (11, Austria)
# and one that is not, over two years straddling AZE-1991-2025's start, so the
# same cell is a stand-in in one year and a real period hit in the other.
.wb_validity_inputs <- function(years = c(1990L, 2000L)) {
  cells <- tibble::tribble(
    ~lon, ~lat, ~area_code,
    9.25, 47.75, 11L,
    47.75, 40.25, 52L
  )
  flux <- tidyr::expand_grid(cells, year = years, month = 1:12) |>
    dplyr::mutate(
      transp = 40,
      evap = 15,
      interc = 5,
      irrig = 8,
      runoff = 12,
      seepage = 10,
      prec = 100
    )
  swc <- tidyr::expand_grid(cells, year = years, month = 1:12, layer = 1:6) |>
    dplyr::mutate(value = 0.4)
  to_long <- function(var) {
    dplyr::select(flux, lon, lat, year, month, value = dplyr::all_of(var))
  }
  list(
    transp = to_long("transp"),
    evap = to_long("evap"),
    interc = to_long("interc"),
    prec = to_long("prec"),
    irrig = to_long("irrig"),
    runoff = to_long("runoff"),
    seepage = to_long("seepage"),
    swc = swc,
    cell_polity = dplyr::mutate(cells, polity_frac = 1, cell_area_ha = 30000)
  )
}

# blue_green is pinned to irrig_share so the per-CFT fallback warning does not
# compete with the validity warning these tests are about.
.wb_validity_call <- function(...) {
  .wb_shared(
    "build_water_balance",
    data = .wb_validity_inputs(),
    method = list(blue_green = "irrig_share"),
    ...
  )
}

testthat::test_that("a pre-independence cell-year is named, not silent", {
  testthat::expect_warning(
    wb <- .wb_validity_call(resolution = "polity"),
    "did not exist in that row's year"
  )

  az <- dplyr::filter(wb, area_code == 52L)
  testthat::expect_setequal(az$year, c(1990L, 2000L))
  # Both years land on the same post-1991 polity: that is the defect, and the
  # warning above is the only thing on the default path that says so.
  testthat::expect_setequal(az$reporting_polity_code, "AZE-1991-2025")
})

testthat::test_that("the validity warning names the count and the codes", {
  testthat::expect_warning(
    .wb_validity_call(resolution = "polity"),
    "1 row over 1 area code"
  )
  testthat::expect_warning(
    .wb_validity_call(resolution = "polity"),
    "1990-1990"
  )
  testthat::expect_warning(.wb_validity_call(resolution = "polity"), "52")
})

testthat::test_that("flag marks exactly the out-of-span rows", {
  testthat::skip_if_not_installed("pointblank")
  testthat::expect_warning(
    wb <- .wb_validity_call(resolution = "polity", polity_validity = "flag"),
    "kept and flagged"
  )

  pointblank::expect_col_exists(wb, "reporting_polity_out_of_span")
  flagged <- dplyr::filter(wb, reporting_polity_out_of_span)
  testthat::expect_equal(nrow(flagged), 1L)
  testthat::expect_equal(flagged$area_code, 52L)
  testthat::expect_equal(flagged$year, 1990L)
})

testthat::test_that("drop removes only the out-of-span rows", {
  testthat::expect_warning(
    .wb_validity_call(resolution = "polity"),
    "kept as-is"
  )
  testthat::expect_warning(
    .wb_validity_call(resolution = "polity", polity_validity = "drop"),
    "dropped"
  )
  kept <- suppressWarnings(.wb_validity_call(resolution = "polity"))
  dropped <- suppressWarnings(
    .wb_validity_call(resolution = "polity", polity_validity = "drop")
  )

  testthat::expect_equal(nrow(kept), 4L)
  testthat::expect_equal(nrow(dropped), 3L)
  gone <- dplyr::anti_join(kept, dropped, by = c("area_code", "year"))
  testthat::expect_equal(gone$area_code, 52L)
  testthat::expect_equal(gone$year, 1990L)
  # The surviving rows are untouched: dropping must not re-weight anything.
  testthat::expect_equal(
    dplyr::semi_join(kept, dropped, by = c("area_code", "year")),
    dropped,
    ignore_attr = TRUE
  )
})

testthat::test_that("the grid resolution reports validity too", {
  testthat::expect_warning(
    grid <- .wb_validity_call(resolution = "grid", polity_validity = "drop"),
    "did not exist in that row's year"
  )

  testthat::expect_equal(nrow(grid), 3L)
  testthat::expect_false(any(grid$area_code == 52L & grid$year == 1990L))
})

testthat::test_that("keep is the default and leaves the numbers alone", {
  testthat::expect_warning(
    .wb_validity_call(resolution = "polity", polity_validity = "keep"),
    "kept as-is"
  )
  explicit <- suppressWarnings(
    .wb_validity_call(resolution = "polity", polity_validity = "keep")
  )
  default <- suppressWarnings(.wb_validity_call(resolution = "polity"))

  testthat::expect_equal(default, explicit)
  testthat::expect_false(
    rlang::has_name(default, "reporting_polity_out_of_span")
  )
})

testthat::test_that("an in-span build warns about nothing", {
  testthat::expect_no_warning(
    whep::build_water_balance(resolution = "polity", example = TRUE)
  )
  testthat::expect_no_warning(whep::get_soc_climate_drivers(example = TRUE))
})

testthat::test_that("an invalid polity_validity is rejected", {
  testthat::expect_error(
    whep::build_water_balance(polity_validity = "nonsense"),
    "polity_validity"
  )
  testthat::expect_error(
    whep::get_soc_climate_drivers(polity_validity = "nonsense"),
    "polity_validity"
  )
})

testthat::test_that("SOC drivers honour polity_validity as well", {
  data <- .socd_synthetic()
  monthly <- c("temp", "pet", "prec", "irrig", "swc")
  data[monthly] <- purrr::map(
    data[monthly],
    \(x) dplyr::mutate(x, year = 1950L)
  )
  data$cell_polity <- dplyr::mutate(data$cell_polity, area_code = 52L)

  testthat::expect_warning(
    drv <- whep::get_soc_climate_drivers(data = data, polity_validity = "flag"),
    "did not exist in that row's year"
  )
  testthat::expect_true(all(drv$reporting_polity_out_of_span))
  testthat::expect_warning(
    empty <- whep::get_soc_climate_drivers(
      data = data,
      polity_validity = "drop"
    ),
    "dropped"
  )
  testthat::expect_equal(nrow(empty), 0L)

  # Native polity_code-only cell_polity honours flag/drop with a single warning.
  nat_data <- data
  nat_data$cell_polity <- data$cell_polity |>
    dplyr::select(-"area_code") |>
    dplyr::mutate(polity_code = "AZE-1991-2025")
  nat_warns <- character()
  drv_nat <- withCallingHandlers(
    whep::get_soc_climate_drivers(data = nat_data, polity_validity = "flag"),
    warning = function(w) {
      nat_warns <<- c(nat_warns, conditionMessage(w))
      invokeRestart("muffleWarning")
    }
  )
  testthat::expect_length(nat_warns, 1L)
  testthat::expect_match(nat_warns[[1L]], "AZE-1991-2025")
  testthat::expect_true(all(drv_nat$reporting_polity_out_of_span))
  testthat::expect_warning(
    empty_nat <- whep::get_soc_climate_drivers(
      data = nat_data,
      polity_validity = "drop"
    ),
    "dropped"
  )
  testthat::expect_equal(nrow(empty_nat), 0L)
})

# --- #737: the LPJmL 6.x green/blue defect makes cft_native wrong ------------
# A rainfed CFT band receives no irrigation, so consumptive blue water on one
# is proof that the run books infiltrating rain as blue (whep#710).

.wb_cft_bands <- function(inputs, blue_grass, green_grass) {
  cells <- dplyr::distinct(inputs$prec, lon, lat, year)
  inputs$cft_consump_water_b <- dplyr::bind_rows(
    dplyr::mutate(
      cells,
      band = 14L,
      band_name = "rainfed grassland",
      value = blue_grass
    ),
    dplyr::mutate(
      cells,
      band = 30L,
      band_name = "irrigated grassland",
      value = 400
    )
  )
  inputs$cft_consump_water_g <- dplyr::bind_rows(
    dplyr::mutate(
      cells,
      band = 14L,
      band_name = "rainfed grassland",
      value = green_grass
    ),
    dplyr::mutate(
      cells,
      band = 30L,
      band_name = "irrigated grassland",
      value = 100
    )
  )
  inputs
}

testthat::test_that("blue water on a rainfed band warns (LPJmL 6.x defect)", {
  syn <- .wb_synthetic_monthly()
  # The measured 6.1.1 rainfed grassland split: green 134.2, blue 382.2 mm.
  inputs <- .wb_cft_bands(syn$inputs, blue_grass = 382.2, green_grass = 134.2)
  testthat::expect_warning(
    wb <- whep::build_water_balance(data = inputs, example = FALSE),
    "receive no irrigation"
  )
  # The split is still computed, so the numbers are unchanged: warn, not abort.
  testthat::expect_true(all(stringr::str_detect(
    wb$method_water,
    "bg:cft_native"
  )))
})

testthat::test_that("the rainfed-blue warning carries its condition class", {
  syn <- .wb_synthetic_monthly()
  inputs <- .wb_cft_bands(syn$inputs, blue_grass = 382.2, green_grass = 134.2)
  # Asserted on the helper directly: dplyr::mutate() re-signals an inner
  # warning with its own class, so a class filter through the pipeline would
  # match nothing and pass vacuously.
  testthat::expect_warning(
    whep:::.wb_warn_rainfed_blue(
      inputs$cft_consump_water_b,
      inputs$cft_consump_water_g
    ),
    class = "whep_rainfed_blue_water"
  )
})

testthat::test_that("a run with the fix does not warn", {
  syn <- .wb_synthetic_monthly()
  # The same cells from a run built with lbm364dl/LPJmL#3: rainfed grassland
  # blue is 0.007 mm against 516.4 mm green.
  inputs <- .wb_cft_bands(syn$inputs, blue_grass = 0.007, green_grass = 516.4)
  testthat::expect_no_warning(
    whep::build_water_balance(data = inputs, example = FALSE)
  )
  # The whole-run figure is the binding one: summed over every rainfed band and
  # cell, that fixed run puts 1.99% of rainfed consumptive water in blue (soil
  # water carried over from stands irrigated in an earlier year). That must
  # stay silent, or the detector cries wolf on a correct run.
  measured <- .wb_cft_bands(syn$inputs, blue_grass = 1.99, green_grass = 98.01)
  testthat::expect_no_warning(
    whep::build_water_balance(data = measured, example = FALSE)
  )
})

testthat::test_that("irrig_share does not warn about the per-CFT cubes", {
  syn <- .wb_synthetic_monthly()
  inputs <- .wb_cft_bands(syn$inputs, blue_grass = 382.2, green_grass = 134.2)
  # irrig_share never reads the cubes, so their partition cannot mislead it.
  testthat::expect_no_warning(
    whep::build_water_balance(
      method = list(blue_green = "irrig_share"),
      data = inputs,
      example = FALSE
    )
  )
})

testthat::test_that("the detector needs band names and rainfed bands", {
  syn <- .wb_synthetic_monthly()
  inputs <- .wb_cft_bands(syn$inputs, blue_grass = 382.2, green_grass = 134.2)
  cubes <- inputs[c("cft_consump_water_b", "cft_consump_water_g")]
  # No band_name: nothing identifies a rainfed band, so no claim is made.
  unnamed <- purrr::map(cubes, \(x) dplyr::select(x, -band_name))
  testthat::expect_no_warning(
    whep:::.wb_warn_rainfed_blue(unnamed[[1]], unnamed[[2]])
  )
  # Irrigated bands only: blue there is physical, not a defect.
  irrigated <- purrr::map(
    cubes,
    \(x) dplyr::filter(x, band_name == "irrigated grassland")
  )
  testthat::expect_no_warning(
    whep:::.wb_warn_rainfed_blue(irrigated[[1]], irrigated[[2]])
  )
  # All-zero rainfed rows: no share to compute, and no division by zero.
  zeroed <- purrr::map(
    cubes,
    \(x) {
      x |>
        dplyr::filter(band_name == "rainfed grassland") |>
        dplyr::mutate(value = 0)
    }
  )
  testthat::expect_no_warning(
    whep:::.wb_warn_rainfed_blue(zeroed[[1]], zeroed[[2]])
  )
})

# The cell water budget is not per-CFT: `bands` restricts only which crop's
# consumptive water and net irrigation requirement are reported, which is what
# @param bands promises ("this leaves the water budget itself (AET, runoff,
# drainage) untouched"). aet_blue_mm / aet_green_mm are budget terms, so asking
# for one crop's water must not repartition the whole cell's AET (#916).
testthat::test_that("bands does not repartition the cell-level AET split", {
  syn <- .wb_synthetic_monthly()
  cells <- dplyr::distinct(syn$inputs$prec, lon, lat, year)
  syn$inputs$cft_consump_water_g <- dplyr::bind_rows(
    dplyr::mutate(cells, band = 3L, band_name = "irrigated maize", value = 180),
    dplyr::mutate(
      cells,
      band = 14L,
      band_name = "rainfed grassland",
      value = 100
    )
  )
  syn$inputs$cft_consump_water_b <- dplyr::bind_rows(
    dplyr::mutate(cells, band = 3L, band_name = "irrigated maize", value = 60),
    dplyr::mutate(
      cells,
      band = 14L,
      band_name = "rainfed grassland",
      value = 20
    )
  )

  all_bands <- suppressWarnings(whep::build_water_balance(data = syn$inputs))
  grass <- suppressWarnings(whep::build_water_balance(
    data = syn$inputs,
    bands = "rainfed grassland"
  ))

  # bands did take effect: the reported consumptive water is grassland's alone.
  testthat::expect_equal(
    grass$green_consump_mm,
    rep(100, nrow(grass)),
    tolerance = 1e-8
  )
  testthat::expect_equal(
    grass$blue_consump_mm,
    rep(20, nrow(grass)),
    tolerance = 1e-8
  )

  # ... but the cell's own AET and its blue/green split are band-independent.
  testthat::expect_equal(grass$aet_mm, all_bands$aet_mm, tolerance = 1e-8)
  testthat::expect_equal(
    grass$aet_blue_mm,
    all_bands$aet_blue_mm,
    tolerance = 1e-8
  )
  testthat::expect_equal(
    grass$aet_green_mm,
    all_bands$aet_green_mm,
    tolerance = 1e-8
  )
  # The all-band share is the whole cell's: 80 / (80 + 280).
  testthat::expect_equal(
    all_bands$aet_blue_mm,
    all_bands$aet_mm * (80 / 360),
    tolerance = 1e-8
  )
})

# --- per-CFT cubes are per-STAND densities (2026-09-01) ---------------------
# Until this date the bands were summed with a bare sum(value). Every per-CFT
# cube is a density per square metre of its OWN STAND, so that overstated the
# three per-CFT columns by 1 / (managed fraction of the cell): a median 2.7x
# and up to 1000x where a cell holds a sliver of cropland. In aggregate it put
# consumptive blue+green water at 7.1 times whole-cell evapotranspiration,
# which is impossible.

.wb_two_band_cube <- function(value_a, value_b) {
  tibble::tribble(
    ~lon, ~lat, ~year, ~band, ~band_name, ~value,
    0.25, 0.25, 2010L, 1L, "rainfed maize", value_a,
    0.25, 0.25, 2010L, 2L, "irrigated rice", value_b
  )
}

.wb_two_band_frac <- function(frac_a, frac_b) {
  tibble::tribble(
    ~lon, ~lat, ~year, ~band, ~band_name, ~value,
    0.25, 0.25, 2010L, 1L, "rainfed maize", frac_a,
    0.25, 0.25, 2010L, 2L, "irrigated rice", frac_b
  )
}

testthat::test_that("bands are weighted by stand fraction before summing", {
  out <- whep:::.wb_cell_consump(
    .wb_two_band_cube(100, 200),
    "blue_mm",
    .wb_two_band_frac(0.3, 0.1)
  )
  # 100 * 0.3 + 200 * 0.1, not the 300 an unweighted sum gives.
  testthat::expect_equal(out$blue_mm, 50)
  testthat::expect_false(isTRUE(all.equal(out$blue_mm, 300)))
})

testthat::test_that("a fully covered cell is unchanged by weighting", {
  # The one case where weighted and unweighted agree, which is why an
  # unweighted sum looked right on any single-crop test cell.
  out <- whep:::.wb_cell_consump(
    .wb_two_band_cube(100, 200),
    "blue_mm",
    .wb_two_band_frac(1, 1)
  )
  testthat::expect_equal(out$blue_mm, 300)
})

testthat::test_that("a band with no stand fraction contributes nothing, loudly", {
  # The zero-fill is kept, because a caller may legitimately supply a
  # narrower cube than its weights -- but it is no longer SILENT. An
  # unmatched band is an input mismatch, not a zero-area stand (cftfrac.nc
  # carries every band, a zero-area one included, so a real absence joins
  # with value 0), and zero-filling it publishes an entirely plausible
  # fully rainfed world.
  testthat::expect_warning(
    out <- whep:::.wb_cell_consump(
      .wb_two_band_cube(100, 200),
      "blue_mm",
      .wb_two_band_frac(0.3, 0.1)[1, ]
    ),
    "match no"
  )
  testthat::expect_equal(out$blue_mm, 30)
})

testthat::test_that("missing stand fractions abort, never fall back", {
  # An unweighted sum is not a worse estimate of a cell total; it is a
  # different quantity with the wrong units that looks plausible alone.
  testthat::expect_error(
    whep:::.wb_cell_consump(.wb_two_band_cube(100, 200), "blue_mm", NULL),
    "per-STAND"
  )
  testthat::expect_error(
    whep:::.wb_cell_consump(
      .wb_two_band_cube(100, 200),
      "blue_mm",
      tibble::tibble(lon = 0.25)
    ),
    "data[$]stand_frac"
  )
})

testthat::test_that("band identity is matched by name, then by index", {
  cube <- .wb_two_band_cube(100, 200)
  frac <- .wb_two_band_frac(0.3, 0.1)
  testthat::expect_identical(whep:::.wb_band_key(cube, frac), "band_name")
  # Without names on either side the index is the only identity left, and it
  # is safe only because both cubes come from the same run.
  testthat::expect_identical(
    whep:::.wb_band_key(
      dplyr::select(cube, -"band_name"),
      dplyr::select(frac, -"band_name")
    ),
    "band"
  )
  testthat::expect_error(
    whep:::.wb_band_key(
      dplyr::select(cube, -"band_name", -"band"),
      dplyr::select(frac, -"band_name", -"band")
    ),
    "which band"
  )
})

testthat::test_that("a NULL per-CFT input still yields NULL", {
  testthat::expect_null(
    whep:::.wb_cell_consump(NULL, "blue_mm", .wb_two_band_frac(0.3, 0.1))
  )
})

testthat::test_that("an unmatched band with water warns instead of vanishing", {
  # A band that fails to join a stand fraction is an input mismatch, never a
  # real zero: cftfrac.nc carries every band including the zero-area ones, so
  # a genuinely absent stand joins with value 0. Zero-filling an unmatched row
  # deletes that band's water and leaves 0 rather than NA, so the downstream
  # usability check still passes and publishes a fully rainfed world.
  raw <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = c(2000L, 2010L),
    band_name = c("irrigated rice", "irrigated rice"),
    value = c(5, 5)
  )
  frac <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 2010L,
    band_name = "irrigated rice",
    value = 0.4
  )
  testthat::expect_warning(
    out <- whep:::.wb_weight_by_stand(raw, "consump_blue_mm", frac),
    "match no"
  )
  testthat::expect_equal(out$weighted, c(0, 2))
})

testthat::test_that("a genuinely zero-area stand does not warn", {
  # The other half: a band present in the stand table with value 0 is a real
  # measurement and must stay silent, or the guard cries wolf on every cell.
  raw <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 2010L,
    band_name = c("irrigated rice", "irrigated maize"),
    value = c(5, 5)
  )
  frac <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 2010L,
    band_name = c("irrigated rice", "irrigated maize"),
    value = c(0.4, 0)
  )
  testthat::expect_silent(
    out <- whep:::.wb_weight_by_stand(raw, "consump_blue_mm", frac)
  )
  testthat::expect_equal(out$weighted, c(2, 0))
})

testthat::test_that("soil temperature is never read without an explicit run_dir", {
  # AGENTS.md: the suite must never read a WHEP_* path. `.socd_soil_temp()`
  # briefly fell back to WHEP_LPJML_RUN_DIR, so a caller that injected all its
  # own data still opened NetCDF rasters whenever a developer machine had the
  # env var set -- which stalled a gate run for 40 minutes. Reading is now
  # explicit, and this pins it with the env var deliberately SET.
  withr::with_envvar(
    c(WHEP_LPJML_RUN_DIR = "/nonexistent/run"),
    {
      testthat::expect_null(whep:::.socd_soil_temp(list(), NULL, 2020L))
    }
  )
})

testthat::test_that("an injected soil temperature is used and validated", {
  st <- tibble::tibble(
    lon = 0.25,
    lat = 0.25,
    year = 2020L,
    month = 1L,
    temp_soil_c = 7.5
  )
  got <- whep:::.socd_soil_temp(list(soil_temp = st), NULL, 2020L)
  testthat::expect_equal(got$temp_soil_c, 7.5)
  # A malformed injection must abort rather than be silently ignored.
  testthat::expect_error(
    whep:::.socd_soil_temp(
      list(soil_temp = dplyr::select(st, -"temp_soil_c")),
      NULL,
      2020L
    ),
    "temp_soil_c"
  )
})

# ---- incomplete cell-month lattices (whep#1073) -----------------------
#
# Drop `month` from one of the monthly inputs of .wb_synthetic_monthly(),
# leaving every other input complete. The result is an absent ROW: nothing is
# NA, no column is missing and the water budget still closes, because both
# sides of it are built from the eleven months that arrived.
.wb_drop_month <- function(inputs, name, month_out) {
  inputs[[name]] <- dplyr::filter(inputs[[name]], month != month_out)
  inputs
}

.wb_budget_closes <- function(wb, tol = 0.01) {
  resid <- wb$water_input_mm -
    (wb$aet_mm + wb$runoff_mm + wb$drainage_mm + wb$soil_water_change_mm)
  all(abs(resid) / wb$water_input_mm < tol)
}

testthat::test_that("an injected eleven-month flux aborts, budget or no", {
  syn <- .wb_synthetic_monthly()
  short <- .wb_drop_month(syn$inputs, "prec", 7L)

  expect_lattice_guard(
    # The budget still closes on the eleven-month input: water_input_mm is
    # short by one month of precipitation and the residual method has nothing
    # to say about it, so no identity in this file notices.
    well_formed = {
      wb <- suppressWarnings(whep::build_water_balance(
        method = list(
          drainage = "residual",
          runoff = "surface_lateral",
          partial_year = "warn"
        ),
        data = short
      ))
      nrow(wb) == 2L && .wb_budget_closes(wb) && !anyNA(wb$water_input_mm)
    },
    guard = suppressWarnings(whep::build_water_balance(data = short))
  )
})

testthat::test_that("the injected-flux abort names the cell-month", {
  syn <- .wb_synthetic_monthly()
  short <- .wb_drop_month(syn$inputs, "runoff", 3L)
  cnd <- .lattice_cnd(
    suppressWarnings(whep::build_water_balance(data = short))
  )
  testthat::expect_s3_class(cnd, "whep_incomplete_lattice")
  testthat::expect_setequal(cnd$missing$month, 3L)
  testthat::expect_equal(nrow(cnd$missing), 2L)
  testthat::expect_match(conditionMessage(cnd), "runoff")
})

testthat::test_that("a short flux shifts the annual total it is summed to", {
  # The magnitude the guard exists to stop: an absent month of runoff is a
  # month of the year's runoff, and the annual number simply comes out
  # smaller with nothing to mark it.
  syn <- .wb_synthetic_monthly()
  full <- suppressWarnings(whep::build_water_balance(data = syn$inputs))
  short <- suppressWarnings(whep::build_water_balance(
    method = list(partial_year = "warn"),
    data = .wb_drop_month(syn$inputs, "runoff", 3L)
  ))
  testthat::expect_equal(
    unique(full$runoff_mm) - unique(short$runoff_mm),
    unique(syn$inputs$runoff$value)
  )
})

testthat::test_that("an absent December becomes November without the guard", {
  # .wb_swc_column_state() reads the December state as max(month), so dropping
  # December does not fail: it silently takes November's storage and the
  # soil-water change term moves.
  syn <- .wb_synthetic_monthly()
  short <- .wb_drop_month(syn$inputs, "swc", 12L)

  full <- suppressWarnings(whep::build_water_balance(data = syn$inputs))
  moved <- suppressWarnings(whep::build_water_balance(
    method = list(partial_year = "warn"),
    data = short
  ))
  expect_lattice_guard(
    well_formed = {
      !anyNA(moved$soil_water_change_mm) &&
        !isTRUE(all.equal(
          unique(moved$soil_water_change_mm),
          unique(full$soil_water_change_mm)
        ))
    },
    guard = suppressWarnings(whep::build_water_balance(data = short))
  )
})

testthat::test_that("a mid-year swc hole is not a gap for the boundary term", {
  # Months 2-11 are genuinely immaterial to a December-minus-January change,
  # so the expected lattice there is months 1 and 12 and nothing else. A hole
  # at month 7 must not be refused.
  syn <- .wb_synthetic_monthly()
  hole <- .wb_drop_month(syn$inputs, "swc", 7L)
  full <- suppressWarnings(whep::build_water_balance(data = syn$inputs))
  kept <- suppressWarnings(whep::build_water_balance(data = hole))
  testthat::expect_equal(
    kept$soil_water_change_mm,
    full$soil_water_change_mm
  )
})

testthat::test_that("absent January and December in swc abort and drop", {
  # Dropping BOTH boundary months removes the cell-year-layer from a naive
  # `month %in% c(1L, 12L)` filter; without checking whether groups vanished,
  # .wb_swc_column_state() silently takes February and November instead.
  syn <- .wb_synthetic_monthly()
  cells <- dplyr::distinct(syn$inputs$swc, lon, lat)
  no_bounds <- syn$inputs
  no_bounds$swc <- dplyr::filter(
    no_bounds$swc,
    !(lon == cells$lon[[1L]] & month %in% c(1L, 12L))
  )

  full <- suppressWarnings(whep::build_water_balance(data = syn$inputs))
  moved <- suppressWarnings(whep::build_water_balance(
    method = list(partial_year = "warn"),
    data = no_bounds
  ))
  expect_lattice_guard(
    well_formed = {
      !anyNA(moved$soil_water_change_mm) &&
        !isTRUE(all.equal(
          moved$soil_water_change_mm[moved$lon == cells$lon[[1L]]],
          full$soil_water_change_mm[full$lon == cells$lon[[1L]]]
        ))
    },
    guard = suppressWarnings(whep::build_water_balance(data = no_bounds))
  )

  cnd <- .lattice_cnd(
    suppressWarnings(whep::build_water_balance(data = no_bounds))
  )
  testthat::expect_s3_class(cnd, "whep_incomplete_lattice")
  testthat::expect_setequal(cnd$missing$month, c(1L, 12L))
  testthat::expect_identical(unique(cnd$missing$lon), cells$lon[[1L]])

  dropped <- suppressWarnings(suppressMessages(whep::build_water_balance(
    method = list(partial_year = "drop"),
    data = no_bounds
  )))
  testthat::expect_equal(nrow(dropped), 1L)
  testthat::expect_equal(dropped$lon, cells$lon[[2L]])
  testthat::expect_equal(
    dropped$soil_water_change_mm,
    full$soil_water_change_mm[full$lon == cells$lon[[2L]]]
  )
})

testthat::test_that("complete swc stays on the Stage-1 count fast path", {
  syn <- .wb_synthetic_monthly()
  testthat::local_mocked_bindings(
    .lattice_distinct_keys = function(...) {
      cli::cli_abort("the enumerating path was reached")
    }
  )
  testthat::expect_no_error(
    whep:::.wb_check_swc_boundary(syn$inputs$swc, "abort")
  )
})

testthat::test_that("drop excludes the short cell-years and stamps itself", {
  syn <- .wb_synthetic_monthly()
  cells <- dplyr::distinct(syn$inputs$prec, lon, lat)
  one_cell <- syn$inputs
  one_cell$prec <- dplyr::filter(
    one_cell$prec,
    !(lon == cells$lon[[1L]] & month == 5L)
  )
  wb <- suppressWarnings(suppressMessages(whep::build_water_balance(
    method = list(partial_year = "drop"),
    data = one_cell
  )))
  testthat::expect_equal(nrow(wb), 1L)
  testthat::expect_equal(wb$lon, cells$lon[[2L]])
  testthat::expect_true(all(stringr::str_detect(
    wb$method_water,
    stringr::fixed("|partial:drop")
  )))
})

testthat::test_that("the default policy leaves method_water unstamped", {
  # partial_year is a refusal policy, not an estimation method: on the default
  # the numbers are byte-identical, so stamping it would change a published
  # provenance string for every caller and say nothing.
  syn <- .wb_synthetic_monthly()
  wb <- suppressWarnings(whep::build_water_balance(data = syn$inputs))
  testthat::expect_false(any(
    stringr::str_detect(wb$method_water, "partial:")
  ))
  warned <- suppressWarnings(whep::build_water_balance(
    method = list(partial_year = "warn"),
    data = syn$inputs
  ))
  testthat::expect_true(all(stringr::str_detect(
    warned$method_water,
    stringr::fixed("|partial:warn")
  )))
  testthat::expect_equal(warned$water_input_mm, wb$water_input_mm)
})

testthat::test_that("an unknown partial_year member is rejected", {
  syn <- .wb_synthetic_monthly()
  testthat::expect_error(
    whep::build_water_balance(
      method = list(partial_year = "ignore"),
      data = syn$inputs
    ),
    class = "rlang_error"
  )
})

testthat::test_that("a month lost to the SOC driver joins aborts", {
  # The highest-value site: a cell-month reaches water_balance_mm only if CRU
  # temperature, CRU PET, LPJmL precipitation and LPJmL irrigation all carry
  # it, so an inner join can strip one and the annual surplus is then summed
  # over eleven.
  data <- .socd_synthetic()
  short <- data
  short$irrig <- dplyr::filter(short$irrig, month != 9L)

  expect_lattice_guard(
    well_formed = {
      drv <- suppressWarnings(
        whep::get_soc_climate_drivers(data = short, partial_year = "warn")
      )
      # Eleven months per cell-year, no NA, and water_balance_mm is the sum of
      # exactly the monthly surpluses present -- an internally consistent
      # table that is simply missing a month of surplus.
      per_cell <- dplyr::summarise(
        drv,
        n_month = dplyr::n_distinct(month),
        recomputed = sum(water_minus_pet_mm),
        annual = dplyr::first(water_balance_mm),
        .by = c(lon, lat, year)
      )
      all(per_cell$n_month == 11L) &&
        !anyNA(drv$water_balance_mm) &&
        isTRUE(all.equal(per_cell$recomputed, per_cell$annual))
    },
    guard = suppressWarnings(whep::get_soc_climate_drivers(data = short))
  )
})

testthat::test_that("the SOC driver abort names the source candidates", {
  data <- .socd_synthetic()
  data$irrig <- dplyr::filter(data$irrig, month != 9L)
  cnd <- .lattice_cnd(
    suppressWarnings(whep::get_soc_climate_drivers(data = data))
  )
  testthat::expect_s3_class(cnd, "whep_incomplete_lattice")
  testthat::expect_setequal(cnd$missing$month, 9L)
  testthat::expect_match(conditionMessage(cnd), "water_balance_mm")
  testthat::expect_match(conditionMessage(cnd), "CRU temperature")
})

testthat::test_that("the SOC drivers shift measurably over eleven months", {
  data <- .socd_synthetic()
  full <- suppressWarnings(whep::get_soc_climate_drivers(data = data))
  short_in <- data
  short_in$irrig <- dplyr::filter(short_in$irrig, month != 9L)
  short <- suppressWarnings(
    whep::get_soc_climate_drivers(data = short_in, partial_year = "warn")
  )
  full_annual <- unique(dplyr::filter(full, area_code == 11L)$water_balance_mm)
  short_annual <- unique(
    dplyr::filter(short, area_code == 11L)$water_balance_mm
  )
  testthat::expect_length(full_annual, 1L)
  testthat::expect_length(short_annual, 1L)
  # September's surplus is (60 + 5) - (1 + 2 * 9 / 12) * 30 mm.
  september <- (60 + 5) - (1 + 2 * 9 / 12) * 30
  testthat::expect_equal(short_annual, full_annual - september)
})

testthat::test_that("SOC drivers drop the short cell-years on request", {
  data <- .socd_synthetic()
  cells <- dplyr::distinct(data$irrig, lon, lat)
  data$irrig <- dplyr::filter(
    data$irrig,
    !(lon == cells$lon[[1L]] & month == 9L)
  )
  drv <- suppressWarnings(suppressMessages(
    whep::get_soc_climate_drivers(data = data, partial_year = "drop")
  ))
  testthat::expect_equal(nrow(drv), 12L)
  testthat::expect_setequal(unique(drv$lon), cells$lon[[2L]])
})

testthat::test_that("a complete SOC driver build is silent about lattices", {
  data <- .socd_synthetic()
  policies <- c("abort", "warn", "drop")
  results <- purrr::map(policies, function(policy) {
    suppressWarnings(suppressMessages(
      whep::get_soc_climate_drivers(data = data, partial_year = policy)
    ))
  })
  testthat::expect_equal(results[[2]], results[[1]])
  testthat::expect_equal(results[[3]], results[[1]])
})

# ---- whep#1095: cells the LPJmL grid carries but CRU does not ---------------

# A `.socd_synthetic()`-shaped input on `n` cells, every source on every cell.
.socd_grid <- function(n) {
  cells <- tidyr::expand_grid(
    lat = 10.25 + 0.5 * (0:99),
    lon = -179.75 + 0.5 * (0:99)
  )[seq_len(n), c("lon", "lat")]
  months <- tidyr::expand_grid(cells, year = 2000L, month = 1:12)
  list(
    temp = dplyr::mutate(months, value = 10),
    pet = dplyr::mutate(months, value = 2),
    prec = dplyr::mutate(months, value = 60),
    irrig = dplyr::mutate(months, value = 5),
    swc = tidyr::expand_grid(months, layer = 1:2) |>
      dplyr::mutate(value = 0.4),
    clay = dplyr::mutate(cells, clay_pct = 22),
    cell_polity = dplyr::mutate(cells, area_code = 11L),
    soil_hydraulic = dplyr::mutate(
      cells,
      t_field = 0.29,
      t_wilt = 0.14,
      porosity = 0.43
    )
  )
}

testthat::test_that("a cell CRU lacks is reported, not silently dropped", {
  # Measured on CRU TS 4.09 x the lpjml-soc-hydrology pin: 22 of 58,795 LPJmL
  # cells have no CRU PET (20 have no temperature) -- small islands, coasts
  # and lakes CRU masks as water. The inner joins drop them; the drop must be
  # reported with its size, because no total will ever reveal it.
  data <- .socd_grid(2000L)
  gone <- data$pet[1L, c("lon", "lat")]
  data$pet <- dplyr::anti_join(data$pet, gone, by = c("lon", "lat"))
  testthat::expect_message(
    drv <- whep::get_soc_climate_drivers(data = data),
    class = "whep_socd_cell_shortfall"
  )
  testthat::expect_equal(nrow(dplyr::distinct(drv, lon, lat)), 1999L)
  testthat::expect_equal(
    nrow(dplyr::semi_join(drv, gone, by = c("lon", "lat"))),
    0L
  )
})

testthat::test_that("the cell shortfall report names the short source", {
  data <- .socd_grid(2000L)
  data$pet <- dplyr::anti_join(
    data$pet,
    data$pet[1L, c("lon", "lat")],
    by = c("lon", "lat")
  )
  cnd <- testthat::expect_message(
    whep::get_soc_climate_drivers(data = data),
    class = "whep_socd_cell_shortfall"
  )
  testthat::expect_s3_class(cnd, "whep_socd_cell_shortfall")
  testthat::expect_equal(cnd$shortfall$n_grid, 2000L)
  testthat::expect_equal(cnd$shortfall$n_lost, 1L)
  testthat::expect_equal(cnd$shortfall$pet, 1L)
  testthat::expect_equal(cnd$shortfall$temp, 0L)
  testthat::expect_match(conditionMessage(cnd), "CRU PET: 1")
})

testthat::test_that("a cell shortfall beyond the expected one aborts", {
  # A count assertion, not a membership one: the known ~0.04% passes, a
  # change of mask or grid that loses far more fails loudly.
  data <- .socd_synthetic()
  data$temp <- dplyr::filter(data$temp, lon != data$temp$lon[[1L]])
  testthat::expect_error(
    whep::get_soc_climate_drivers(data = data),
    class = "whep_socd_cell_loss"
  )
})

testthat::test_that("the real 22-cell shortfall is within the cell tolerance", {
  shortfall <- tibble::tibble(
    year = 2000L,
    n_grid = 58795L,
    n_lost = c(22L, 2200L),
    temp = c(20L, 2200L),
    pet = c(22L, 2200L),
    irrig = 0L
  )
  testthat::expect_message(
    whep:::.socd_report_cell_loss(shortfall[1, ]),
    class = "whep_socd_cell_shortfall"
  )
  testthat::expect_error(
    whep:::.socd_report_cell_loss(shortfall),
    class = "whep_socd_cell_loss"
  )
})

testthat::test_that("a complete grid reports no cell shortfall", {
  testthat::expect_no_message(
    whep::get_soc_climate_drivers(data = .socd_grid(3L)),
    class = "whep_socd_cell_shortfall"
  )
})

# A non-land cell carries NA in both the per-CFT cube and cftfrac.nc. Its row
# JOINS (an anti-join finds nothing unmatched) but carries an NA stand
# fraction, and `NA > 0` made the unmatched-band check index one NA row per
# such cell: on the 2010 global run it warned that 4,500,640 rows "carry water
# but match no stand fraction" while naming no band and no year (#916).
testthat::test_that("NA water on a non-land cell is not an unmatched band", {
  cube <- .wb_two_band_cube(NA_real_, 200)
  frac <- .wb_two_band_frac(NA_real_, 0.1)
  testthat::expect_no_warning(
    out <- whep:::.wb_cell_consump(cube, "blue_mm", frac)
  )
  testthat::expect_true(is.na(out$blue_mm))
})

testthat::test_that("a SOC driver build still collects garbage once", {
  # The file mocks the collection away for speed; this pins that the package
  # still makes it, once per build, after the pin is released.
  calls <- 0L
  testthat::local_mocked_bindings(
    .collect_garbage = function() {
      calls <<- calls + 1L
      invisible(NULL)
    },
    .package = "whep"
  )
  whep::get_soc_climate_drivers(data = .socd_synthetic())
  testthat::expect_identical(calls, 1L)
  testthat::expect_match(
    paste(deparse(body(.socd_real_collect_garbage)), collapse = " "),
    "gc(full = TRUE)",
    fixed = TRUE
  )
})

testthat::test_that("a shared build replays what a fresh build raises", {
  # .wb_shared() stands in for repeated identical builds above; it must hand
  # back the same value and the same warnings as calling the builder afresh.
  fresh_warnings <- testthat::capture_warnings(
    fresh <- whep::build_water_balance(
      data = .wb_validity_inputs(),
      method = list(blue_green = "irrig_share"),
      resolution = "polity"
    )
  )
  suppressWarnings(.wb_validity_call(resolution = "polity"))
  replayed <- testthat::capture_warnings(
    shared <- .wb_validity_call(resolution = "polity")
  )
  testthat::expect_identical(shared, fresh)
  testthat::expect_identical(replayed, fresh_warnings)
  testthat::expect_length(fresh_warnings, 1L)
})

testthat::test_that("build_water_balance runs natively on polity_code and conserves budget", {
  inputs_area <- .wb_two_cell_diff_depths()
  inputs_area$irrig <- dplyr::mutate(inputs_area$irrig, value = 10)
  inputs_area$seepage <- dplyr::mutate(
    inputs_area$seepage,
    value = dplyr::if_else(.data$lon > 0, 200 / 12, 600 / 12)
  )
  inputs_area$runoff <- dplyr::mutate(
    inputs_area$runoff,
    value = dplyr::if_else(.data$lon > 0, 320 / 12, 720 / 12)
  )
  inputs_area$cell_polity$area_code <- c(11L, 203L)
  wb_method <- list(blue_green = "irrig_share")
  area_grid <- whep::build_water_balance(
    data = inputs_area,
    method = wb_method,
    resolution = "grid"
  )
  area_pol <- whep::build_water_balance(
    data = inputs_area,
    method = wb_method,
    resolution = "polity"
  )

  # Pure polity_code crosswalk (zero area_code column)
  code_map <- c("11" = "AUT-1919-2025", "203" = "ESP-1978-2025")
  pol_inputs <- inputs_area
  pol_inputs$cell_polity <- pol_inputs$cell_polity |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")
  testthat::expect_false("area_code" %in% names(pol_inputs$cell_polity))

  pol_grid <- whep::build_water_balance(
    data = pol_inputs,
    method = wb_method,
    resolution = "grid"
  )
  pol_agg <- whep::build_water_balance(
    data = pol_inputs,
    method = wb_method,
    resolution = "polity",
    polity_validity = "flag"
  )

  testthat::expect_true("polity_code" %in% names(pol_grid))
  testthat::expect_false("area_code" %in% names(pol_grid))
  testthat::expect_true("polity_code" %in% names(pol_agg))
  testthat::expect_false("area_code" %in% names(pol_agg))
  testthat::expect_true("reporting_polity_out_of_span" %in% names(pol_agg))
  testthat::expect_false(any(pol_agg$reporting_polity_out_of_span))

  # Water budget conservation: water_input == aet + drainage + runoff + dS
  for (res in list(pol_grid, pol_agg)) {
    testthat::expect_equal(
      res$water_input_mm,
      res$aet_mm + res$drainage_mm + res$runoff_mm + res$soil_water_change_mm,
      tolerance = 1e-10
    )
    testthat::expect_equal(
      res$aet_mm,
      res$aet_blue_mm + res$aet_green_mm,
      tolerance = 1e-10
    )
  }

  # Exact numeric parity with area_code-keyed runs
  num_cols <- c(
    "water_input_mm",
    "prec_mm",
    "irrig_mm",
    "aet_mm",
    "aet_blue_mm",
    "aet_green_mm",
    "drainage_mm",
    "runoff_mm",
    "soil_water_change_mm"
  )
  area_pol_cmp <- area_pol |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::arrange(.data$year, .data$polity_code)
  pol_agg_cmp <- dplyr::arrange(pol_agg, .data$year, .data$polity_code)
  testthat::expect_equal(
    pol_agg_cmp[num_cols],
    area_pol_cmp[num_cols],
    tolerance = 1e-12
  )
})

testthat::test_that("get_soc_climate_drivers runs natively on polity_code without area_code", {
  syn <- .socd_synthetic()
  code_map <- c("11" = "AUT-1919-2025", "203" = "ESP-1978-2025")
  area_out <- whep::get_soc_climate_drivers(data = syn)
  pol_data <- syn
  pol_data$cell_polity <- pol_data$cell_polity |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")
  pol_out <- whep::get_soc_climate_drivers(data = pol_data)

  testthat::expect_true("polity_code" %in% names(pol_out))
  testthat::expect_false("area_code" %in% names(pol_out))
  testthat::expect_equal(nrow(pol_out), nrow(area_out))
  testthat::expect_equal(pol_out$temp_c, area_out$temp_c)
  testthat::expect_equal(pol_out$theta, area_out$theta)
  testthat::expect_equal(pol_out$water_balance_mm, area_out$water_balance_mm)
})

testthat::test_that("water balance and SOC drivers promote reporting_polity_code at Boundary 1", {
  syn <- .socd_synthetic()
  code_map <- c("11" = "AUT-1919-2025", "203" = "ESP-1800-2025")
  pol_data <- syn
  pol_data$cell_polity <- pol_data$cell_polity |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")
  rep_data <- pol_data
  rep_data$cell_polity <- dplyr::rename(
    pol_data$cell_polity,
    reporting_polity_code = "polity_code"
  )

  out_pol <- whep::get_soc_climate_drivers(data = pol_data)
  out_rep <- whep::get_soc_climate_drivers(data = rep_data)
  testthat::expect_false("area_code" %in% names(out_rep))
  testthat::expect_identical(out_rep, out_pol)

  wb_inputs <- .wb_two_cell_diff_depths()
  wb_inputs$cell_polity$area_code <- c(11L, 203L)
  wb_pol_in <- wb_inputs
  wb_pol_in$cell_polity <- wb_inputs$cell_polity |>
    dplyr::mutate(
      polity_code = unname(code_map[as.character(.data$area_code)])
    ) |>
    dplyr::select(-"area_code")
  wb_rep_in <- wb_pol_in
  wb_rep_in$cell_polity <- dplyr::rename(
    wb_pol_in$cell_polity,
    reporting_polity_code = "polity_code"
  )
  wb_pol <- whep::build_water_balance(
    data = wb_pol_in,
    method = list(blue_green = "irrig_share"),
    resolution = "polity"
  )
  wb_rep <- whep::build_water_balance(
    data = wb_rep_in,
    method = list(blue_green = "irrig_share"),
    resolution = "polity"
  )
  testthat::expect_false("area_code" %in% names(wb_rep))
  testthat::expect_identical(wb_rep, wb_pol)
})

# ---- whep#1034: absent SOC texture and vacuous stand fractions ---------------

testthat::test_that("shifted or vacuous clay and soil_hydraulic abort in SOC drivers", {
  syn <- .socd_synthetic()
  shifted_clay <- syn
  shifted_clay$clay <- dplyr::mutate(syn$clay, lon = .data$lon + 10)
  unguarded_clay <- testthat::with_mocked_bindings(
    whep::get_soc_climate_drivers(data = shifted_clay),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  # Unguarded, every climate row survives and all 12 months close cleanly while
  # clay_pct is NA everywhere.
  expect_supplied_guard(
    identity = nrow(unguarded_clay) == 24L &&
      all(is.na(unguarded_clay$clay_pct)),
    guard = whep::get_soc_climate_drivers(data = shifted_clay)
  )

  zero_clay <- syn
  zero_clay$clay <- dplyr::mutate(syn$clay, clay_pct = 0)
  testthat::expect_error(
    whep::get_soc_climate_drivers(data = zero_clay),
    class = "whep_absent_input"
  )

  shifted_hyd <- syn
  shifted_hyd$soil_hydraulic <- dplyr::mutate(
    syn$soil_hydraulic,
    lon = .data$lon + 10
  )
  unguarded_hyd <- testthat::with_mocked_bindings(
    whep::get_soc_climate_drivers(data = shifted_hyd),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  expect_supplied_guard(
    identity = nrow(unguarded_hyd) == 24L && all(is.na(unguarded_hyd$theta)),
    guard = whep::get_soc_climate_drivers(data = shifted_hyd)
  )

  # Supplied soil_temp that joins no cell-month must abort, whereas a real 0 C
  # soil temperature stays valid.
  shifted_st <- syn
  shifted_st$soil_temp <- dplyr::transmute(
    syn$temp,
    lon = .data$lon,
    lat = .data$lat,
    year = .data$year + 1L,
    month = .data$month,
    temp_soil_c = 8.0
  )
  unguarded_st <- testthat::with_mocked_bindings(
    whep::get_soc_climate_drivers(data = shifted_st),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  expect_supplied_guard(
    identity = nrow(unguarded_st) == 24L &&
      all(is.na(unguarded_st$temp_soil_c)),
    guard = whep::get_soc_climate_drivers(data = shifted_st)
  )

  freezing_st <- syn
  freezing_st$soil_temp <- dplyr::transmute(
    syn$temp,
    lon = .data$lon,
    lat = .data$lat,
    year = .data$year,
    month = .data$month,
    temp_soil_c = 0
  )
  out_zero_c <- testthat::expect_no_error(
    whep::get_soc_climate_drivers(data = freezing_st)
  )
  testthat::expect_true(all(out_zero_c$temp_soil_c == 0))
})

testthat::test_that("vacuous or unmatched stand_frac cannot zero-fill water balance", {
  syn <- .wb_synthetic_monthly()
  cells <- dplyr::distinct(syn$inputs$prec, lon, lat, year)
  syn$inputs$cft_consump_water_b <- dplyr::mutate(
    cells,
    band = 3L,
    band_name = "irrigated maize",
    value = 220
  )
  syn$inputs$cft_consump_water_g <- dplyr::mutate(
    cells,
    band = 3L,
    band_name = "irrigated maize",
    value = 180
  )

  zero_frac <- syn$inputs
  zero_frac$stand_frac <- dplyr::mutate(syn$inputs$stand_frac, value = 0)
  unguarded <- testthat::with_mocked_bindings(
    whep::build_water_balance(data = zero_frac),
    check_inputs_supplied = function(data, ...) invisible(data)
  )
  # Unguarded, zero stand_frac emits no warning, stamps bg:cft_native, closes
  # the 4-term budget and aet_blue + aet_green == aet, while blue water is 0.
  expect_supplied_guard(
    identity = all(unguarded$blue_consump_mm == 0) &&
      all(unguarded$aet_blue_mm == 0) &&
      isTRUE(all.equal(
        unguarded$aet_blue_mm + unguarded$aet_green_mm,
        unguarded$aet_mm
      )) &&
      all(grepl("bg:cft_native", unguarded$method_water, fixed = TRUE)),
    guard = whep::build_water_balance(data = zero_frac)
  )

  wrong_year_frac <- syn$inputs
  wrong_year_frac$stand_frac <- dplyr::mutate(
    syn$inputs$stand_frac,
    year = .data$year + 1L
  )
  testthat::expect_error(
    whep::build_water_balance(data = wrong_year_frac),
    class = "whep_absent_input"
  )

  # A genuinely all-zero rainfed blue cube carries no positive water to drop.
  rainfed_zero <- dplyr::mutate(
    cells,
    band = 1L,
    band_name = "rainfed maize",
    value = 0
  )
  testthat::expect_no_error(
    whep:::.wb_weight_by_stand(
      rainfed_zero,
      "consump_blue_mm",
      zero_frac$stand_frac
    )
  )
})

testthat::test_that("build_water_balance multi-year storage lag and polity weights are invariant to input order", {
  cells <- tibble::tribble(
    ~lon, ~lat,
    9.25, 47.75,
    -3.25, 40.25,
    14.75, 48.25
  )
  years <- 2000:2002
  months <- 1:12
  grid <- tidyr::expand_grid(cells, year = years, month = months)

  mk <- function(val) {
    dplyr::mutate(grid, value = val)
  }
  transp <- mk(30 + (grid$year - 2000L) * 2 + ifelse(grid$lon > 0, 5, 0))
  evap <- mk(10 + grid$month * 0.2)
  interc <- mk(4)
  irrig <- mk(ifelse(grid$lon < 0, 12, 3))
  seepage <- mk(9)
  runoff <- mk(20)
  prec <- mk(65 + (grid$year - 2000L) * 3)

  # Distinct saturation trends per cell and year so year 1 uses Dec - Jan and
  # years 2-3 use Dec_t - Dec_{t-1}.
  swc <- tidyr::expand_grid(cells, year = years, month = months, layer = 1:6) |>
    dplyr::mutate(
      value = 0.40 -
        0.005 * (.data$month - 1L) +
        0.02 * (.data$year - 2000L) +
        ifelse(.data$lon > 10, 0.03, 0)
    )

  # Cell 1 splits across two polities; cell 3 has zero weight in one polity.
  cell_polity <- tibble::tribble(
    ~lon, ~lat, ~polity_code, ~polity_frac, ~cell_area_ha,
    9.25, 47.75, "AUT-1919-2025", 0.6, 30000,
    9.25, 47.75, "ESP-1978-2025", 0.4, 30000,
    -3.25, 40.25, "ESP-1978-2025", 1.0, 20000,
    14.75, 48.25, "AUT-1919-2025", 0.0, 25000
  )

  # Include per-CFT cubes + stand_frac with two bands.
  cy <- tidyr::expand_grid(cells, year = years)
  bands_tbl <- tibble::tribble(
    ~band, ~band_name,
    1L, "rainfed maize",
    2L, "irrigated maize"
  )
  cyb <- tidyr::expand_grid(cy, bands_tbl)
  stand_frac <- dplyr::mutate(
    cyb,
    value = ifelse(.data$band == 1L, 0.30, 0.20)
  )
  cft_b <- dplyr::mutate(
    cyb,
    value = ifelse(.data$band == 1L, 0.0, 150 + (.data$year - 2000L) * 10)
  )
  cft_g <- dplyr::mutate(
    cyb,
    value = ifelse(.data$band == 1L, 250, 180)
  )
  cft_nir <- dplyr::mutate(
    cyb,
    value = ifelse(.data$band == 1L, 0.0, 90)
  )

  ordered_in <- list(
    transp = transp,
    evap = evap,
    interc = interc,
    prec = prec,
    irrig = irrig,
    runoff = runoff,
    seepage = seepage,
    swc = swc,
    cft_consump_water_b = cft_b,
    cft_consump_water_g = cft_g,
    cft_nir = cft_nir,
    stand_frac = stand_frac,
    cell_polity = cell_polity
  )

  # Shuffle rows on several inputs so non-aligned join paths are exercised.
  shuffled_in <- ordered_in
  shuffled_in$prec <- dplyr::slice(prec, rev(seq_len(nrow(prec))))
  shuffled_in$swc <- dplyr::slice(swc, rev(seq_len(nrow(swc))))
  shuffled_in$stand_frac <- dplyr::slice(
    stand_frac,
    rev(seq_len(nrow(stand_frac)))
  )

  wb_grid_ord <- whep::build_water_balance(
    resolution = "grid",
    bands = "irrigated maize",
    data = ordered_in
  )
  wb_grid_shuf <- whep::build_water_balance(
    resolution = "grid",
    bands = "irrigated maize",
    data = shuffled_in
  )
  wb_pol_ord <- whep::build_water_balance(
    resolution = "polity",
    bands = "irrigated maize",
    data = ordered_in
  )
  wb_pol_shuf <- whep::build_water_balance(
    resolution = "polity",
    bands = "irrigated maize",
    data = shuffled_in
  )

  # Exact parity between aligned and shuffled inputs.
  testthat::expect_equal(
    dplyr::arrange(
      wb_grid_ord,
      .data$year,
      .data$lon,
      .data$lat,
      .data$polity_code
    ),
    dplyr::arrange(
      wb_grid_shuf,
      .data$year,
      .data$lon,
      .data$lat,
      .data$polity_code
    ),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    dplyr::arrange(wb_pol_ord, .data$year, .data$polity_code),
    dplyr::arrange(wb_pol_shuf, .data$year, .data$polity_code),
    tolerance = 1e-12
  )

  # Verify multi-year storage change for cell 1: layer thickness sum = 13000 mm,
  # porosity = 0.4, so column factor = 5200 mm.
  # Year 2000: Dec - Jan = -0.055 * 5200 = -286 mm.
  # Years 2001 & 2002: Dec_t - Dec_{t-1} = +0.02 * 5200 = +104 mm.
  c1 <- wb_grid_ord |>
    dplyr::filter(.data$lon == 9.25, .data$polity_code == "AUT-1919-2025") |>
    dplyr::arrange(.data$year)
  testthat::expect_equal(
    c1$soil_water_change_mm,
    c(-286, 104, 104),
    tolerance = 1e-10
  )

  # Verify ESP weighted mean in 2000 uses weights 0.4*30000 = 12000 (cell 1)
  # and 1.0*20000 = 20000 (cell 2).
  esp_2000 <- dplyr::filter(
    wb_pol_ord,
    .data$year == 2000L,
    .data$polity_code == "ESP-1978-2025"
  )
  c_esp <- dplyr::filter(
    wb_grid_ord,
    .data$year == 2000L,
    .data$polity_code == "ESP-1978-2025"
  )
  w_esp <- ifelse(c_esp$lon == 9.25, 12000, 20000)
  testthat::expect_equal(
    esp_2000$aet_mm,
    stats::weighted.mean(c_esp$aet_mm, w_esp),
    tolerance = 1e-12
  )
  testthat::expect_true(is.na(esp_2000$pet_mm))
})

testthat::test_that("get_soc_climate_drivers multi-year leap days and shuffled inputs agree", {
  cells <- tibble::tribble(
    ~lon, ~lat,
    9.25, 47.75,
    -3.25, 40.25
  )
  # 2000 is a leap year (Feb = 29 days); 2001 is non-leap (Feb = 28 days).
  months <- tidyr::expand_grid(cells, year = 2000:2001, month = 1:12)
  base_data <- list(
    temp = dplyr::mutate(months, value = 8 + .data$month),
    pet = dplyr::mutate(months, value = 2.0),
    prec = dplyr::mutate(months, value = 50 + .data$year - 2000L),
    irrig = dplyr::mutate(months, value = 5),
    swc = tidyr::expand_grid(months, layer = 1:2) |>
      dplyr::mutate(value = ifelse(.data$layer == 1L, 0.45, 0.35)),
    soil_temp = dplyr::mutate(months, temp_soil_c = 7 + 0.5 * .data$month),
    clay = dplyr::mutate(cells, clay_pct = c(20, 30)),
    cell_polity = tibble::tribble(
      ~lon, ~lat, ~polity_code,
      9.25, 47.75, "AUT-1919-2025",
      9.25, 47.75, "ESP-1978-2025",
      -3.25, 40.25, "ESP-1978-2025"
    ),
    soil_hydraulic = dplyr::mutate(
      cells,
      t_field = 0.30,
      t_wilt = 0.12,
      porosity = c(0.42, 0.46)
    )
  )

  shuf_data <- base_data
  shuf_data$pet <- dplyr::slice(
    base_data$pet,
    rev(seq_len(nrow(base_data$pet)))
  )
  shuf_data$soil_temp <- dplyr::slice(
    base_data$soil_temp,
    rev(seq_len(nrow(base_data$soil_temp)))
  )

  out_ord <- whep::get_soc_climate_drivers(data = base_data)
  out_shuf <- whep::get_soc_climate_drivers(data = shuf_data)

  testthat::expect_equal(
    dplyr::arrange(
      out_ord,
      .data$year,
      .data$month,
      .data$lon,
      .data$lat,
      .data$polity_code
    ),
    dplyr::arrange(
      out_shuf,
      .data$year,
      .data$month,
      .data$lon,
      .data$lat,
      .data$polity_code
    ),
    tolerance = 1e-12
  )

  feb_2000 <- dplyr::filter(
    out_ord,
    .data$year == 2000L,
    .data$month == 2L,
    .data$lon == 9.25,
    .data$polity_code == "AUT-1919-2025"
  )
  feb_2001 <- dplyr::filter(
    out_ord,
    .data$year == 2001L,
    .data$month == 2L,
    .data$lon == 9.25,
    .data$polity_code == "AUT-1919-2025"
  )
  testthat::expect_equal(feb_2000$pet_mm, 2.0 * 29, tolerance = 1e-12)
  testthat::expect_equal(feb_2001$pet_mm, 2.0 * 28, tolerance = 1e-12)
  testthat::expect_equal(feb_2000$theta, 0.45 * 0.42, tolerance = 1e-12)
})

testthat::test_that("build_water_balance and get_soc_climate_drivers carry restricted provenance (#1615)", {
  mk_rest <- function(df, drop_col = TRUE) {
    out <- whep::whep_carry_access(
      dplyr::mutate(df, data_access = "restricted")
    )
    if (drop_col) {
      out <- dplyr::select(out, -"data_access")
    }
    out
  }
  expect_restricted_guard <- function(out) {
    testthat::expect_true(inherits(out, "whep_restricted_tbl"))
    testthat::expect_identical(whep::whep_data_access(out), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(out),
      class = "whep_restricted_publish"
    )
    agg <- dplyr::summarise(out, n = dplyr::n())
    testthat::expect_identical(whep::whep_data_access(agg), "restricted")
    testthat::expect_error(
      whep::whep_assert_publishable(agg),
      class = "whep_restricted_publish"
    )
  }
  expect_unmarked_guard <- function(out) {
    testthat::expect_false(inherits(out, "whep_restricted_tbl"))
    testthat::expect_identical(whep::whep_data_access(out), "unknown")
    testthat::expect_no_error(whep::whep_assert_publishable(out))
  }

  cells <- tibble::tribble(
    ~lon, ~lat, ~year,
    -3.25, 40.25, 2000L,
    9.25, 47.75, 2000L
  )
  wb_open <- list(
    transp = dplyr::mutate(cells, value = c(100, 120)),
    evap = dplyr::mutate(cells, value = c(50, 60)),
    interc = dplyr::mutate(cells, value = c(10, 15)),
    prec = dplyr::mutate(cells, value = c(300, 400)),
    irrig = dplyr::mutate(cells, value = c(20, 10)),
    runoff = dplyr::mutate(cells, value = c(120, 150)),
    seepage = dplyr::mutate(cells, value = c(40, 55)),
    swc = tidyr::expand_grid(cells, month = c(1L, 12L), layer = 1L) |>
      dplyr::mutate(value = 0.4),
    cell_polity = tibble::tribble(
      ~lon, ~lat, ~polity_code, ~polity_frac, ~cell_area_ha,
      -3.25, 40.25, "ESP-1978-2025", 1, 20000,
      9.25, 47.75, "AUT-1919-2025", 1, 30000
    )
  )

  # Open inputs stay unmarked
  expect_unmarked_guard(whep::build_water_balance(
    method = list(blue_green = "irrig_share"),
    resolution = "grid",
    data = wb_open
  ))
  expect_unmarked_guard(whep::build_water_balance(
    method = list(blue_green = "irrig_share"),
    resolution = "polity",
    data = wb_open
  ))

  # Restricted hydrology flux propagates through grid and polity resolutions
  wb_flux_r <- wb_open
  wb_flux_r$transp <- mk_rest(wb_open$transp, drop_col = TRUE)
  expect_restricted_guard(whep::build_water_balance(
    method = list(blue_green = "irrig_share"),
    resolution = "grid",
    data = wb_flux_r
  ))
  expect_restricted_guard(whep::build_water_balance(
    method = list(blue_green = "irrig_share"),
    resolution = "polity",
    data = wb_flux_r
  ))

  # Restricted cell_polity (including legacy area_code) and unsorted inputs
  wb_cp_r <- wb_open
  wb_cp_r$cell_polity <- mk_rest(
    tibble::tribble(
      ~lon, ~lat, ~area_code, ~polity_frac, ~cell_area_ha,
      9.25, 47.75, 11L, 1, 30000,
      -3.25, 40.25, 203L, 1, 20000
    ),
    drop_col = FALSE
  )
  expect_restricted_guard(whep::build_water_balance(
    method = list(blue_green = "irrig_share"),
    resolution = "grid",
    data = wb_cp_r
  ))
  expect_restricted_guard(whep::build_water_balance(
    method = list(blue_green = "irrig_share"),
    resolution = "polity",
    data = wb_cp_r
  ))

  # Restricted per-CFT cube under blue_green = "cft_native"
  wb_cft_r <- wb_open
  wb_cft_r$cft_consump_water_b <- mk_rest(
    dplyr::mutate(cells, band_name = "irrigated wheat", value = c(30, 15))
  )
  wb_cft_r$cft_consump_water_g <- dplyr::mutate(
    cells,
    band_name = "irrigated wheat",
    value = c(100, 120)
  )
  wb_cft_r$stand_frac <- dplyr::mutate(
    cells,
    band_name = "irrigated wheat",
    value = c(0.5, 0.5)
  )
  expect_restricted_guard(whep::build_water_balance(
    method = list(blue_green = "cft_native"),
    resolution = "grid",
    data = wb_cft_r
  ))

  # 0-row restricted inputs carry provenance through both resolutions
  wb_empty_r <- lapply(wb_open, \(df) df[0L, ])
  wb_empty_r$transp <- mk_rest(wb_open$transp)[0L, ]
  testthat::expect_identical(
    whep::whep_data_access(wb_empty_r$transp),
    "restricted"
  )
  expect_restricted_guard(whep::build_water_balance(
    method = list(blue_green = "irrig_share"),
    resolution = "grid",
    data = wb_empty_r
  ))
  expect_restricted_guard(whep::build_water_balance(
    method = list(blue_green = "irrig_share"),
    resolution = "polity",
    data = wb_empty_r
  ))

  # get_soc_climate_drivers: restricted climate/polity inputs vs open inputs
  sc_cells <- tibble::tibble(lon = -3.25, lat = 40.25)
  sc_months <- tidyr::expand_grid(sc_cells, year = 2000L:2001L, month = 1L:12L)
  sc_open <- list(
    temp = dplyr::mutate(sc_months, value = 10 + .data$month),
    pet = dplyr::mutate(sc_months, value = 2.0),
    prec = dplyr::mutate(sc_months, value = 50),
    irrig = dplyr::mutate(sc_months, value = 5),
    swc = dplyr::mutate(sc_months, layer = 1L, value = 0.45),
    clay = dplyr::mutate(sc_cells, clay_pct = 25),
    cell_polity = tibble::tibble(
      lon = -3.25,
      lat = 40.25,
      polity_code = "ESP-1978-2025"
    ),
    soil_hydraulic = dplyr::mutate(
      sc_cells,
      t_field = 0.30,
      t_wilt = 0.12,
      porosity = 0.42
    )
  )
  expect_unmarked_guard(whep::get_soc_climate_drivers(data = sc_open))

  sc_rest <- sc_open
  sc_rest$temp <- mk_rest(sc_open$temp)
  expect_restricted_guard(whep::get_soc_climate_drivers(data = sc_rest))

  sc_rest_legacy <- sc_open
  sc_rest_legacy$cell_polity <- mk_rest(
    tibble::tibble(lon = -3.25, lat = 40.25, area_code = 203L)
  )
  expect_restricted_guard(
    whep::get_soc_climate_drivers(data = sc_rest_legacy)
  )
})

# ---- Offline mathematical invariants and edge cases -------------------------

testthat::test_that("build_water_balance closes budget and scales linearly across methods and resolutions", {
  cells <- tibble::tribble(
    ~lon,  ~lat,
    -3.25, 40.25,
    9.25,  47.75
  )
  # Annual fluxes constructed so 4-term budget closes exactly on both cells.
  # Cell 1: swc change = (0.35 - 0.50) * 200 * 0.4 = -12 mm.
  # Cell 2: swc change = (0.55 - 0.45) * 200 * 0.4 = +8 mm.
  mk_ann <- function(v) {
    dplyr::mutate(cells, year = 2000L, value = v)
  }
  base_in <- list(
    transp = mk_ann(c(180, 220)),
    evap = mk_ann(c(70, 80)),
    interc = mk_ann(c(30, 40)),
    irrig = mk_ann(c(60, 20)),
    runoff_surf = mk_ann(c(40, 60)),
    runoff_lat = mk_ann(c(30, 50)),
    seepage = mk_ann(c(50, 90)),
    runoff = mk_ann(c(120, 200)),
    prec = mk_ann(c(328, 528)),
    swc = tibble::tribble(
      ~lon,  ~lat,  ~year, ~month, ~layer, ~value,
      -3.25, 40.25, 2000L, 1L,     1L,     0.50,
      -3.25, 40.25, 2000L, 12L,    1L,     0.35,
      9.25,  47.75, 2000L, 1L,     1L,     0.45,
      9.25,  47.75, 2000L, 12L,    1L,     0.55
    ),
    cft_consump_water_b = mk_ann(c(80, 30)) |>
      dplyr::mutate(band = 3L, band_name = "irrigated maize"),
    cft_consump_water_g = mk_ann(c(120, 170)) |>
      dplyr::mutate(band = 3L, band_name = "irrigated maize"),
    stand_frac = mk_ann(c(0.5, 0.25)) |>
      dplyr::mutate(band = 3L, band_name = "irrigated maize"),
    cell_polity = tibble::tribble(
      ~lon,  ~lat,  ~polity_code,    ~polity_frac, ~cell_area_ha,
      -3.25, 40.25, "ESP-1978-2025", 0.75,         20000,
      9.25,  47.75, "ESP-1978-2025", 0.50,         30000
    )
  )

  combos <- list(
    list(
      drainage = "seepage",
      runoff = "total_minus_seepage",
      blue_green = "irrig_share"
    ),
    list(
      drainage = "seepage",
      runoff = "surface_lateral",
      blue_green = "irrig_share"
    ),
    list(
      drainage = "residual",
      runoff = "surface_lateral",
      blue_green = "irrig_share"
    ),
    list(
      drainage = "seepage",
      runoff = "total_minus_seepage",
      blue_green = "cft_native"
    )
  )
  for (m in combos) {
    for (res in c("grid", "polity")) {
      wb <- whep::build_water_balance(
        method = m,
        resolution = res,
        data = base_in
      )
      wb2 <- whep::build_water_balance(
        method = m,
        resolution = res,
        data = base_in
      )
      testthat::expect_identical(wb2, wb)
      testthat::expect_equal(
        wb$water_input_mm,
        wb$prec_mm + wb$irrig_mm,
        tolerance = 1e-10
      )
      testthat::expect_equal(
        wb$water_input_mm,
        wb$aet_mm + wb$runoff_mm + wb$drainage_mm + wb$soil_water_change_mm,
        tolerance = 1e-10
      )
      testthat::expect_equal(
        wb$aet_mm,
        wb$aet_blue_mm + wb$aet_green_mm,
        tolerance = 1e-10
      )
      testthat::expect_true(all(wb$aet_blue_mm >= 0 & wb$aet_green_mm >= 0))
      testthat::expect_true(all(wb$aet_blue_mm <= wb$aet_mm + 1e-12))
    }
  }

  # Homogeneity: scaling fluxes and storage deltas by k scales depths by k
  # while keeping the blue AET share invariant.
  k_scale <- 2.5
  scaled_in <- base_in
  flux_nms <- c(
    "transp",
    "evap",
    "interc",
    "irrig",
    "runoff_surf",
    "runoff_lat",
    "seepage",
    "runoff",
    "prec",
    "cft_consump_water_b",
    "cft_consump_water_g"
  )
  for (nm in flux_nms) {
    scaled_in[[nm]] <- dplyr::mutate(
      base_in[[nm]],
      value = .data$value * k_scale
    )
  }
  scaled_in$swc <- dplyr::mutate(base_in$swc, value = .data$value * k_scale)
  wb_g1 <- whep::build_water_balance(
    method = list(blue_green = "cft_native"),
    resolution = "grid",
    data = base_in
  )
  wb_g2 <- whep::build_water_balance(
    method = list(blue_green = "cft_native"),
    resolution = "grid",
    data = scaled_in
  )
  depth_cols <- c(
    "water_input_mm",
    "prec_mm",
    "irrig_mm",
    "aet_mm",
    "aet_blue_mm",
    "aet_green_mm",
    "blue_consump_mm",
    "green_consump_mm",
    "drainage_mm",
    "runoff_mm",
    "soil_water_change_mm"
  )
  for (col in depth_cols) {
    testthat::expect_equal(
      wb_g2[[col]],
      wb_g1[[col]] * k_scale,
      tolerance = 1e-10
    )
  }
  testthat::expect_equal(
    wb_g2$aet_blue_mm / wb_g2$aet_mm,
    wb_g1$aet_blue_mm / wb_g1$aet_mm,
    tolerance = 1e-12
  )
})

testthat::test_that("build_water_balance handles zero water, single-row annuals, partial NA nir, and zero-weight polity", {
  # Zero water input & zero CFT consumptive water must yield 0 (never NaN).
  one <- tibble::tibble(lon = -3.25, lat = 40.25, year = 2000L, value = 0)
  zero_in <- list(
    transp = one,
    evap = one,
    interc = one,
    prec = one,
    irrig = one,
    runoff = one,
    seepage = one,
    swc = tibble::tibble(
      lon = -3.25,
      lat = 40.25,
      year = 2000L,
      month = c(1L, 12L),
      layer = 1L,
      value = c(0.4, 0.4)
    ),
    cft_consump_water_b = dplyr::mutate(
      one,
      band = 3L,
      band_name = "irrigated maize"
    ),
    cft_consump_water_g = dplyr::mutate(
      one,
      band = 3L,
      band_name = "irrigated maize"
    ),
    stand_frac = dplyr::mutate(
      one,
      band = 3L,
      band_name = "irrigated maize",
      value = 0.5
    ),
    cell_polity = tibble::tibble(
      lon = -3.25,
      lat = 40.25,
      polity_code = "ESP-1978-2025",
      polity_frac = 1,
      cell_area_ha = 25000
    )
  )
  for (bg in c("irrig_share", "cft_native")) {
    wb0 <- whep::build_water_balance(
      method = list(blue_green = bg),
      resolution = "grid",
      data = zero_in
    )
    testthat::expect_identical(nrow(wb0), 1L)
    testthat::expect_equal(wb0$aet_blue_mm, 0)
    testthat::expect_equal(wb0$aet_green_mm, 0)
    testthat::expect_false(is.nan(wb0$aet_blue_mm))
    testthat::expect_false(is.nan(wb0$aet_green_mm))
    testthat::expect_equal(wb0$soil_water_change_mm, 0)
  }

  # Partial-NA cft_nir_mm in one polity + all-zero-weight second polity.
  cells <- tibble::tribble(
    ~lon,  ~lat,
    -3.25, 40.25,
    9.25,  47.75,
    14.75, 48.25
  )
  mk_v <- function(v) dplyr::mutate(cells, year = 2000L, value = v)
  nir_in <- list(
    transp = mk_v(c(100, 200, 150)),
    evap = mk_v(c(50, 50, 50)),
    interc = mk_v(c(10, 10, 10)),
    prec = mk_v(c(300, 400, 350)),
    irrig = mk_v(c(20, 40, 10)),
    runoff = mk_v(c(100, 120, 100)),
    seepage = mk_v(c(60, 60, 50)),
    swc = tidyr::expand_grid(
      cells,
      year = 2000L,
      month = c(1L, 12L),
      layer = 1L
    ) |>
      dplyr::mutate(value = 0.4),
    cft_nir = tibble::tribble(
      ~lon,  ~lat,  ~year, ~band_name,        ~value,
      -3.25, 40.25, 2000L, "irrigated maize", 100,
      9.25,  47.75, 2000L, "irrigated maize", NA_real_,
      14.75, 48.25, 2000L, "irrigated maize", 80
    ),
    stand_frac = tibble::tribble(
      ~lon,  ~lat,  ~year, ~band_name,        ~value,
      -3.25, 40.25, 2000L, "irrigated maize", 0.5,
      9.25,  47.75, 2000L, "irrigated maize", 0.5,
      14.75, 48.25, 2000L, "irrigated maize", 0.5
    ),
    cell_polity = tibble::tribble(
      ~lon,  ~lat,  ~polity_code,    ~polity_frac, ~cell_area_ha,
      -3.25, 40.25, "ESP-1978-2025", 1.0,          10000,
      9.25,  47.75, "ESP-1978-2025", 1.0,          30000,
      14.75, 48.25, "AUT-1919-2025", 0.0,          20000
    )
  )
  pol <- whep::build_water_balance(
    method = list(blue_green = "irrig_share"),
    resolution = "polity",
    bands = "irrigated maize",
    data = nir_in
  )
  esp <- dplyr::filter(pol, .data$polity_code == "ESP-1978-2025")
  aut <- dplyr::filter(pol, .data$polity_code == "AUT-1919-2025")
  # Cell 1 weighted NIR is 100 * 0.5 = 50; cell 2 NIR is NA -> partial mode uses cell 1.
  testthat::expect_equal(esp$cft_nir_mm, 50, tolerance = 1e-10)
  testthat::expect_equal(
    esp$prec_mm,
    (300 * 10000 + 400 * 30000) / 40000,
    tolerance = 1e-10
  )
  # Zero-weight polity produces NA_real_ (never NaN).
  testthat::expect_true(is.na(aut$water_input_mm))
  testthat::expect_false(is.nan(aut$water_input_mm))
  testthat::expect_true(is.na(aut$cft_nir_mm))
  testthat::expect_false(is.nan(aut$cft_nir_mm))
})

testthat::test_that("build_water_balance preserves 0-row schemas, enforces guards, and mocks hydrology reader", {
  empty_flux <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    year = integer(),
    value = numeric()
  )
  empty_swc <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    year = integer(),
    month = integer(),
    layer = integer(),
    value = numeric()
  )
  empty_pol <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    polity_code = character(),
    polity_frac = numeric(),
    cell_area_ha = numeric()
  )
  empty_leg <- tibble::tibble(
    lon = numeric(),
    lat = numeric(),
    area_code = integer(),
    polity_frac = numeric(),
    cell_area_ha = numeric()
  )
  empty_base <- list(
    transp = empty_flux,
    evap = empty_flux,
    interc = empty_flux,
    prec = empty_flux,
    irrig = empty_flux,
    runoff = empty_flux,
    seepage = empty_flux,
    swc = empty_swc
  )
  for (cp in list(empty_pol, empty_leg)) {
    dat <- c(empty_base, list(cell_polity = cp))
    for (res in c("grid", "polity")) {
      for (pv in c("keep", "flag", "drop")) {
        out <- whep::build_water_balance(
          method = list(blue_green = "irrig_share"),
          resolution = res,
          polity_validity = pv,
          data = dat
        )
        testthat::expect_identical(nrow(out), 0L)
        testthat::expect_s3_class(out, "tbl_df")
        testthat::expect_true(all(
          c(
            "year",
            "water_input_mm",
            "aet_mm",
            "drainage_mm",
            "method_water"
          ) %in%
            names(out)
        ))
        if (pv == "flag") {
          testthat::expect_true("reporting_polity_out_of_span" %in% names(out))
        }
      }
    }
  }

  # Missing cell_polity or missing required crosswalk columns abort cleanly.
  testthat::expect_error(
    whep::build_water_balance(
      method = list(blue_green = "irrig_share"),
      data = empty_base
    ),
    "cell_polity"
  )
  testthat::expect_error(
    whep::build_water_balance(
      method = list(blue_green = "irrig_share"),
      data = c(
        empty_base,
        list(
          cell_polity = tibble::tibble(
            lon = -3.25,
            lat = 40.25,
            polity_code = "ESP-1978-2025"
          )
        )
      )
    ),
    "polity_frac|cell_area_ha"
  )

  # Mock read_lpjml_hydrology() for default reader path + stand_frac fallback.
  rec <- new.env(parent = emptyenv())
  rec$vars <- character(0L)
  rec$sf_years <- NULL
  one_ann <- tibble::tibble(lon = -3.25, lat = 40.25, year = 2005L, value = 50)
  one_swc <- tibble::tibble(
    lon = -3.25,
    lat = 40.25,
    year = 2005L,
    month = c(1L, 12L),
    layer = 1L,
    value = c(0.4, 0.4)
  )
  one_sf <- tibble::tibble(
    lon = -3.25,
    lat = 40.25,
    year = 2005L,
    band_name = "irrigated maize",
    value = 0.5
  )
  testthat::local_mocked_bindings(
    read_lpjml_hydrology = function(var, years = NULL, monthly = FALSE, ...) {
      rec$vars <- c(rec$vars, var)
      if (identical(var, "swc")) {
        return(one_swc)
      }
      if (identical(var, "stand_frac")) {
        rec$sf_years <- years
        return(one_sf)
      }
      one_ann
    },
    .package = "whep"
  )
  wb_mock <- whep::build_water_balance(
    method = list(blue_green = "cft_native"),
    data = list(
      cft_consump_water_b = tibble::tibble(
        lon = -3.25,
        lat = 40.25,
        year = 2005L,
        band_name = "irrigated maize",
        value = 40
      ),
      cft_consump_water_g = tibble::tibble(
        lon = -3.25,
        lat = 40.25,
        year = 2005L,
        band_name = "irrigated maize",
        value = 60
      ),
      cell_polity = tibble::tibble(
        lon = -3.25,
        lat = 40.25,
        polity_code = "ESP-1978-2025",
        polity_frac = 1,
        cell_area_ha = 25000
      )
    )
  )
  testthat::expect_setequal(
    rec$vars,
    c(
      "transp",
      "evap",
      "interc",
      "prec",
      "irrig",
      "runoff",
      "drainage",
      "swc",
      "stand_frac"
    )
  )
  testthat::expect_identical(rec$sf_years, 2005L)
  testthat::expect_equal(wb_mock$blue_consump_mm, 20)
  testthat::expect_equal(wb_mock$green_consump_mm, 30)
  testthat::expect_equal(wb_mock$aet_blue_mm, wb_mock$aet_mm * 0.4)
})

testthat::test_that("get_soc_climate_drivers wires mocked pin, CRU, HWSD, soil_temp, and calendar invariants", {
  # Calendar leap-year & century-year invariants.
  testthat::expect_equal(sum(whep:::.days_in_month(1900L, 1:12)), 365)
  testthat::expect_equal(whep:::.days_in_month(1900L, 2L), 28)
  testthat::expect_equal(sum(whep:::.days_in_month(2000L, 1:12)), 366)
  testthat::expect_equal(whep:::.days_in_month(2000L, 2L), 29)
  testthat::expect_equal(sum(whep:::.days_in_month(2001L, 1:12)), 365)
  testthat::expect_equal(whep:::.days_in_month(2004L, 2L), 29)
  testthat::expect_equal(
    whep:::.days_in_month(c(1900L, 2000L, 2001L, 2004L), c(2L, 2L, 2L, 2L)),
    c(28, 29, 28, 29)
  )
  testthat::expect_true(is.na(whep:::.days_in_month(NA_integer_, 2L)))

  # Mocked pin + CRU + HWSD path (zero network, zero env vars).
  withr::local_envvar(WHEP_LPJML_RUN_DIR = "")
  cells <- tibble::tibble(lon = -3.25, lat = 40.25)
  months <- tidyr::expand_grid(cells, year = 2000L, month = 1L:12L)
  pin_tbl <- dplyr::mutate(
    months,
    swc_topsoil = 0.45,
    prec_mm = 60,
    irrig_mm = 10
  )
  pin_res <- whep::whep_carry_access(
    dplyr::mutate(pin_tbl, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  cru_tmp <- dplyr::mutate(months, value = 10 + 0.5 * .data$month)
  cru_pet <- dplyr::mutate(months, value = 2.0)
  hyd_tbl <- dplyr::mutate(
    cells,
    t_field = 0.30,
    t_wilt = 0.12,
    porosity = 0.44
  )
  clay_tbl <- dplyr::mutate(cells, clay_pct = 24)
  cp_tbl <- tibble::tribble(
    ~lon,  ~lat,  ~polity_code,
    -3.25, 40.25, "ESP-1978-2025",
    -3.25, 40.25, "PRT-1975-2025"
  )

  rec <- new.env(parent = emptyenv())
  rec$pin_n <- 0L
  rec$cru_vars <- character(0L)
  rec$hyd_n <- 0L
  testthat::local_mocked_bindings(
    .read_lpjml_pin = function(alias, years = NULL, ...) {
      rec$pin_n <- rec$pin_n + 1L
      rec$pin_alias <- alias
      pin_res
    },
    read_cru_climate = function(var, years = NULL, ...) {
      rec$cru_vars <- c(rec$cru_vars, var)
      if (identical(var, "tmp")) cru_tmp else cru_pet
    },
    read_soil_hydraulic = function(data = list(), ...) {
      rec$hyd_n <- rec$hyd_n + 1L
      hyd_tbl
    },
    .package = "whep"
  )

  drv <- whep::get_soc_climate_drivers(
    years = 2000L,
    data = list(clay = clay_tbl, cell_polity = cp_tbl)
  )
  testthat::expect_identical(rec$pin_n, 1L)
  testthat::expect_identical(rec$pin_alias, "lpjml-soc-hydrology")
  testthat::expect_setequal(rec$cru_vars, c("tmp", "pet"))
  testthat::expect_identical(rec$hyd_n, 1L)
  testthat::expect_identical(whep::whep_data_access(drv), "restricted")

  # Surplus, annual balance, and theta conservation invariants across polities.
  testthat::expect_equal(
    drv$water_minus_pet_mm,
    (drv$precip_mm + 10) - drv$pet_mm,
    tolerance = 1e-12
  )
  testthat::expect_equal(drv$theta, drv$swc_topsoil * drv$porosity)
  per_pol <- dplyr::summarise(
    drv,
    sum_surplus = sum(.data$water_minus_pet_mm),
    annual_wb = dplyr::first(.data$water_balance_mm),
    n_unique_wb = dplyr::n_distinct(.data$water_balance_mm),
    .by = "polity_code"
  )
  testthat::expect_true(all(per_pol$n_unique_wb == 1L))
  testthat::expect_equal(
    per_pol$sum_surplus,
    per_pol$annual_wb,
    tolerance = 1e-10
  )
  testthat::expect_equal(per_pol$annual_wb[[1L]], per_pol$annual_wb[[2L]])

  # Parity with direct injection and idempotency.
  direct <- whep::get_soc_climate_drivers(
    years = 2000L,
    data = list(
      temp = cru_tmp,
      pet = cru_pet,
      prec = dplyr::mutate(months, value = 60),
      irrig = dplyr::mutate(months, value = 10),
      swc = dplyr::mutate(months, layer = 1L, value = 0.45),
      clay = clay_tbl,
      cell_polity = cp_tbl,
      soil_hydraulic = hyd_tbl
    )
  )
  testthat::expect_identical(
    whep::get_soc_climate_drivers(
      years = 2000L,
      data = list(
        temp = cru_tmp,
        pet = cru_pet,
        prec = dplyr::mutate(months, value = 60),
        irrig = dplyr::mutate(months, value = 10),
        swc = dplyr::mutate(months, layer = 1L, value = 0.45),
        clay = clay_tbl,
        cell_polity = cp_tbl,
        soil_hydraulic = hyd_tbl
      )
    ),
    direct
  )
  testthat::expect_equal(
    dplyr::as_tibble(drv),
    direct,
    ignore_attr = TRUE
  )

  # Mocked run_dir soiltemp1/soiltemp2 depth-weighted blend (2/3, 1/3) + empty layer drop.
  st1 <- whep::whep_carry_access(
    dplyr::mutate(months, value = 12, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  st2 <- dplyr::mutate(months, value = 9)
  testthat::local_mocked_bindings(
    read_lpjml_hydrology = function(var, ...) {
      if (identical(var, "soiltemp1")) st1 else st2
    },
    .package = "whep"
  )
  drv_st <- whep::get_soc_climate_drivers(
    run_dir = "/mock/run",
    years = 2000L,
    data = list(
      temp = cru_tmp,
      pet = cru_pet,
      prec = dplyr::mutate(months, value = 60),
      irrig = dplyr::mutate(months, value = 10),
      swc = dplyr::mutate(months, layer = 1L, value = 0.45),
      clay = clay_tbl,
      cell_polity = cp_tbl,
      soil_hydraulic = hyd_tbl
    )
  )
  testthat::expect_true("temp_soil_c" %in% names(drv_st))
  testthat::expect_equal(drv_st$temp_soil_c, rep(11, nrow(drv_st)))
  testthat::expect_identical(whep::whep_data_access(drv_st), "restricted")

  # If soiltemp2 returns 0 rows, temp_soil_c is omitted (not fabricated as 0).
  testthat::local_mocked_bindings(
    read_lpjml_hydrology = function(var, ...) {
      if (identical(var, "soiltemp1")) st1 else st2[0L, ]
    },
    .package = "whep"
  )
  drv_no_st <- whep::get_soc_climate_drivers(
    run_dir = "/mock/run",
    years = 2000L,
    data = list(
      temp = cru_tmp,
      pet = cru_pet,
      prec = dplyr::mutate(months, value = 60),
      irrig = dplyr::mutate(months, value = 10),
      swc = dplyr::mutate(months, layer = 1L, value = 0.45),
      clay = clay_tbl,
      cell_polity = cp_tbl,
      soil_hydraulic = hyd_tbl
    )
  )
  testthat::expect_false("temp_soil_c" %in% names(drv_no_st))

  # Missing required inputs & invalid partial_year abort cleanly.
  syn <- .socd_synthetic()
  testthat::expect_error(
    whep::get_soc_climate_drivers(
      data = utils::modifyList(syn, list(clay = NULL))
    ),
    "clay"
  )
  testthat::expect_error(
    whep::get_soc_climate_drivers(
      data = utils::modifyList(syn, list(cell_polity = NULL))
    ),
    "cell_polity"
  )
  testthat::expect_error(
    whep::get_soc_climate_drivers(data = syn, partial_year = "ignore"),
    class = "rlang_error"
  )
})

testthat::test_that("water_balance builders preserve data.table immutability without selfref leaks", {
  cells <- tibble::tibble(lon = -3.25, lat = 40.25)
  months <- tidyr::expand_grid(cells, year = 2000L, month = 1L:12L)
  wb_in <- list(
    transp = dplyr::mutate(months, value = 20),
    evap = dplyr::mutate(months, value = 10),
    interc = dplyr::mutate(months, value = 5),
    prec = dplyr::mutate(months, value = 55),
    irrig = dplyr::mutate(months, value = 5),
    runoff = dplyr::mutate(months, value = 25),
    seepage = dplyr::mutate(months, value = 10),
    swc = dplyr::mutate(months, layer = 1L, value = 0.4),
    cft_consump_water_b = dplyr::mutate(
      cells,
      year = 2000L,
      band_name = "irrigated maize",
      value = 40
    ),
    cft_consump_water_g = dplyr::mutate(
      cells,
      year = 2000L,
      band_name = "irrigated maize",
      value = 160
    ),
    stand_frac = dplyr::mutate(
      cells,
      year = 2000L,
      band_name = "irrigated maize",
      value = 0.5
    ),
    cell_polity = tibble::tibble(
      lon = -3.25,
      lat = 40.25,
      polity_code = "ESP-1978-2025",
      polity_frac = 1,
      cell_area_ha = 30000
    )
  )
  wb_dt <- lapply(wb_in, data.table::as.data.table)
  wb_snaps <- lapply(wb_dt, data.table::copy)
  for (res in c("grid", "polity")) {
    out <- whep::build_water_balance(resolution = res, data = wb_dt)
    testthat::expect_s3_class(out, "tbl_df")
    testthat::expect_false(inherits(out, "data.table"))
    testthat::expect_null(attr(out, ".internal.selfref", exact = TRUE))
  }
  for (nm in names(wb_dt)) {
    testthat::expect_identical(wb_dt[[nm]], wb_snaps[[nm]])
  }

  sc_in <- list(
    temp = dplyr::mutate(months, value = 12),
    pet = dplyr::mutate(months, value = 2),
    prec = dplyr::mutate(months, value = 50),
    irrig = dplyr::mutate(months, value = 5),
    swc = dplyr::mutate(months, layer = 1L, value = 0.45),
    soil_temp = dplyr::mutate(months, temp_soil_c = 11),
    clay = dplyr::mutate(cells, clay_pct = 25),
    cell_polity = tibble::tibble(
      lon = -3.25,
      lat = 40.25,
      polity_code = "ESP-1978-2025"
    ),
    soil_hydraulic = dplyr::mutate(
      cells,
      t_field = 0.30,
      t_wilt = 0.12,
      porosity = 0.42
    )
  )
  sc_dt <- lapply(sc_in, data.table::as.data.table)
  sc_snaps <- lapply(sc_dt, data.table::copy)
  out_sc <- whep::get_soc_climate_drivers(data = sc_dt)
  testthat::expect_s3_class(out_sc, "tbl_df")
  testthat::expect_false(inherits(out_sc, "data.table"))
  testthat::expect_null(attr(out_sc, ".internal.selfref", exact = TRUE))
  for (nm in names(sc_dt)) {
    testthat::expect_identical(sc_dt[[nm]], sc_snaps[[nm]])
  }
})

testthat::test_that("get_soc_climate_drivers returns typed 0-row schema on empty or non-overlapping years (WB-1)", {
  cells <- tibble::tibble(lon = -3.25, lat = 40.25)
  m <- tidyr::expand_grid(cells, year = 2000L, month = 1L:12L)
  sc <- list(
    temp = dplyr::mutate(m, value = 10),
    pet = dplyr::mutate(m, value = 2),
    prec = dplyr::mutate(m, value = 50),
    irrig = dplyr::mutate(m, value = 5),
    swc = dplyr::mutate(m, layer = 1L, value = 0.45),
    clay = dplyr::mutate(cells, clay_pct = 25),
    cell_polity = dplyr::mutate(cells, polity_code = "ESP-1978-2025"),
    soil_hydraulic = dplyr::mutate(
      cells,
      t_field = 0.3,
      t_wilt = 0.12,
      porosity = 0.42
    )
  )
  ref <- whep::get_soc_climate_drivers(years = 2000L, data = sc)

  out_miss <- whep::get_soc_climate_drivers(years = 1999L, data = sc)
  testthat::expect_s3_class(out_miss, "tbl_df")
  testthat::expect_identical(nrow(out_miss), 0L)
  testthat::expect_identical(names(out_miss), names(ref))
  testthat::expect_identical(
    vapply(out_miss, typeof, character(1L)),
    vapply(ref, typeof, character(1L))
  )

  sc_empty <- lapply(sc, \(df) df[0L, ])
  out_empty <- whep::get_soc_climate_drivers(data = sc_empty)
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_identical(names(out_empty), names(ref))

  sc_res <- sc
  sc_res$prec <- whep::whep_carry_access(
    dplyr::mutate(sc$prec, data_access = "restricted")
  ) |>
    dplyr::select(-"data_access")
  out_res <- whep::get_soc_climate_drivers(years = 1999L, data = sc_res)
  testthat::expect_identical(nrow(out_res), 0L)
  testthat::expect_identical(whep::whep_data_access(out_res), "restricted")
})

testthat::test_that("partial_year = drop excludes entire cell-year when any swc layer misses boundary (WB-2)", {
  cells <- tibble::tibble(lon = -3.25, lat = 40.25)
  m <- tidyr::expand_grid(cells, year = 2000L:2001L, month = 1L:12L)
  swc <- tidyr::expand_grid(
    cells,
    year = 2000L:2001L,
    month = c(1L, 12L),
    layer = 1L:2L
  ) |>
    dplyr::mutate(value = ifelse(.data$month == 1L, 0.5, 0.4))
  d <- list(
    transp = dplyr::mutate(m, value = 30),
    evap = dplyr::mutate(m, value = 10),
    interc = dplyr::mutate(m, value = 5),
    prec = dplyr::mutate(m, value = 60),
    irrig = dplyr::mutate(m, value = 5),
    runoff = dplyr::mutate(m, value = 20),
    seepage = dplyr::mutate(m, value = 10),
    swc = dplyr::filter(
      swc,
      !(.data$year == 2000L & .data$layer == 1L & .data$month == 12L)
    ),
    cell_polity = dplyr::mutate(
      cells,
      polity_code = "ESP-1978-2025",
      polity_frac = 1,
      cell_area_ha = 30000
    )
  )
  out <- whep::build_water_balance(
    method = list(blue_green = "irrig_share", partial_year = "drop"),
    data = d
  )
  testthat::expect_identical(out$year, 2001L)
  testthat::expect_equal(out$soil_water_change_mm, -20)
})

testthat::test_that(".wb_swc_change falls back to Dec minus Jan across non-consecutive year gaps (WB-3)", {
  swc_nc <- tibble::tribble(
    ~lon,  ~lat,  ~year, ~month, ~layer, ~value,
    -3.25, 40.25, 2000L, 1L,     1L,     0.5,
    -3.25, 40.25, 2000L, 12L,    1L,     0.4,
    -3.25, 40.25, 2005L, 1L,     1L,     0.6,
    -3.25, 40.25, 2005L, 12L,    1L,     0.6,
    -3.25, 40.25, 2006L, 1L,     1L,     0.55,
    -3.25, 40.25, 2006L, 12L,    1L,     0.5
  )
  out <- whep:::.wb_swc_change(swc_nc)
  # 2000 uses Jan baseline (-8 mm), 2005 resets across the 5-year gap (0 mm),
  # and 2006 lags consecutive Dec 2005 (-8 mm).
  testthat::expect_equal(out$soil_water_change_mm, c(-8, 0, -8))
})

testthat::test_that(".wb_warn_rainfed_blue handles Inf without crashing (WB-4)", {
  testthat::expect_warning(
    whep:::.wb_warn_rainfed_blue(
      tibble::tibble(band_name = "rainfed maize", value = Inf),
      tibble::tibble(band_name = "rainfed maize", value = 100)
    ),
    class = "whep_rainfed_blue_water"
  )
  testthat::expect_no_error(
    whep:::.wb_warn_rainfed_blue(
      tibble::tibble(band_name = "rainfed maize", value = Inf),
      tibble::tibble(band_name = "rainfed maize", value = Inf)
    )
  )
  testthat::expect_no_error(
    whep:::.wb_warn_rainfed_blue(
      tibble::tibble(band_name = "rainfed maize", value = Inf),
      tibble::tibble(band_name = "rainfed maize", value = -Inf)
    )
  )
})

testthat::test_that("swc layer validation aborts on invalid layers and topsoil ignores NA layers (WB-5)", {
  for (bad_lay in list(NA_integer_, 0L, 7L, -1L, 1.5, Inf)) {
    swc_bad <- tibble::tibble(
      lon = 0.25,
      lat = 40.25,
      year = 2000L,
      month = c(1L, 12L),
      layer = rep(bad_lay, 2L),
      value = c(0.5, 0.4)
    )
    testthat::expect_error(
      whep:::.wb_swc_change(swc_bad),
      class = "whep_wb_invalid_layer"
    )
  }

  top_mix <- whep:::.wb_swc_topsoil(
    list(
      swc = tibble::tibble(
        lon = 0.25,
        lat = 40.25,
        year = 2000L,
        month = 1L,
        layer = c(1L, NA_integer_),
        value = c(0.45, 0.3)
      )
    ),
    NULL,
    NULL
  )
  testthat::expect_identical(nrow(top_mix), 1L)
  testthat::expect_equal(top_mix$swc_topsoil, 0.45)

  top_na <- testthat::expect_no_warning(
    whep:::.wb_swc_topsoil(
      list(
        swc = tibble::tibble(
          lon = 0.25,
          lat = 40.25,
          year = 2000L,
          month = 1L,
          layer = NA_integer_,
          value = 0.3
        )
      ),
      NULL,
      NULL
    )
  )
  testthat::expect_identical(nrow(top_na), 0L)
})

testthat::test_that(".socd_soil_temp requires both soil temperature layers per cell-month (WB-6)", {
  st1 <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 40.25,
    year = 2000L,
    month = 1L,
    value = c(12, 18)
  )
  st2 <- tibble::tibble(
    lon = 0.25,
    lat = 40.25,
    year = 2000L,
    month = 1L,
    value = 9
  )
  out <- testthat::with_mocked_bindings(
    whep:::.socd_soil_temp(list(), run_dir = "/fake", years = 2000L),
    read_lpjml_hydrology = function(var, ...) {
      if (var == "soiltemp1") st1 else st2
    },
    .package = "whep"
  )
  testthat::expect_identical(nrow(out), 1L)
  testthat::expect_equal(out$lon, 0.25)
  testthat::expect_equal(out$temp_soil_c, 11)

  st2_disjoint <- dplyr::mutate(st2, lon = 1.25)
  out_none <- testthat::with_mocked_bindings(
    whep:::.socd_soil_temp(list(), run_dir = "/fake", years = 2000L),
    read_lpjml_hydrology = function(var, ...) {
      if (var == "soiltemp1") st1 else st2_disjoint
    },
    .package = "whep"
  )
  testthat::expect_null(out_none)
})

testthat::test_that(".wb_resolve_method rejects bad shapes/keys and .socd_report_cell_loss guards n_grid == 0 (WB-7)", {
  testthat::expect_error(
    whep:::.wb_resolve_method(list(drain = "residual")),
    class = "whep_wb_invalid_method"
  )
  testthat::expect_error(
    whep:::.wb_resolve_method("seepage"),
    class = "whep_wb_invalid_method"
  )
  testthat::expect_error(
    whep:::.wb_resolve_method(list("seepage")),
    class = "whep_wb_invalid_method"
  )
  testthat::expect_error(
    whep:::.wb_resolve_method(tibble::tibble(drainage = "seepage")),
    class = "whep_wb_invalid_method"
  )

  sf_zero <- tibble::tibble(
    year = 2000L:2001L,
    n_grid = c(0L, 1000L),
    n_lost = c(0L, 1L),
    temp = c(0L, 1L),
    pet = 0L,
    irrig = 0L
  )
  testthat::expect_message(
    whep:::.socd_report_cell_loss(sf_zero),
    class = "whep_socd_cell_shortfall"
  )
  sf_over <- dplyr::mutate(sf_zero, n_lost = c(0L, 5L))
  testthat::expect_error(
    whep:::.socd_report_cell_loss(sf_over),
    class = "whep_socd_cell_loss"
  )
})

testthat::test_that(".wb_aggregate_polity excludes double-negative polity weights (WB-8b)", {
  grid <- tibble::tibble(
    lon = c(0.25, 0.75),
    lat = 40.25,
    year = 2000L,
    polity_code = "ESP-1978-2025",
    polity_frac = c(1, -1),
    cell_area_ha = c(100, -100),
    water_input_mm = c(500, 1000),
    prec_mm = c(500, 1000),
    irrig_mm = c(0, 0),
    pet_mm = c(NA_real_, NA_real_),
    aet_mm = c(270, 540),
    aet_blue_mm = c(0, 0),
    aet_green_mm = c(270, 540),
    blue_consump_mm = c(0, 0),
    green_consump_mm = c(270, 540),
    cft_nir_mm = c(NA_real_, NA_real_),
    drainage_mm = c(80, 160),
    runoff_mm = c(150, 300),
    soil_water_change_mm = c(0, 0),
    method_water = "aet:components|drain:seepage|runoff:total_minus_seepage|bg:irrig_share"
  )
  out <- whep:::.wb_aggregate_polity(grid)
  testthat::expect_equal(out$water_input_mm, 500)
  testthat::expect_equal(out$aet_mm, 270)
})

testthat::test_that(".socd_fast_base & .socd_fast_assemble match general path bit-for-bit (#353)", {
  cells <- tibble::tribble(
    ~lon,  ~lat,
    -3.25, 40.25,
    9.25,  47.75,
    20.25, -10.25
  )
  # Include leap year (2000) and non-leap year (2001) + border cell (9.25, 47.75)
  # split across two polities + non-trivial SWC order (shuffled pin order).
  base_grid <- tidyr::expand_grid(
    year = c(2000L, 2001L),
    month = 1L:12L,
    cells
  )
  n_row <- nrow(base_grid)
  pin_ord <- c(seq.int(2L, n_row, by = 2L), seq.int(1L, n_row, by = 2L))
  pin_grid <- base_grid[pin_ord, ]

  make_val <- function(df, offset) {
    offset + 0.1 * df$lon - 0.05 * df$lat + 0.5 * df$month + (df$year - 2000L)
  }
  d <- list(
    swc = dplyr::mutate(pin_grid, value = 0.35 + 0.01 * .data$month),
    prec = dplyr::mutate(pin_grid, value = abs(make_val(pin_grid, 40))),
    irrig = dplyr::mutate(pin_grid, value = 5 + (.data$month %% 3L)),
    temp = dplyr::mutate(base_grid, value = make_val(base_grid, 12)),
    pet = dplyr::mutate(base_grid, value = abs(make_val(base_grid, 3)) / 10),
    clay = dplyr::mutate(cells, clay_pct = c(22, 30, 15)),
    soil_hydraulic = dplyr::mutate(
      cells,
      t_field = c(0.29, 0.31, 0.25),
      t_wilt = c(0.14, 0.16, 0.11),
      porosity = c(0.43, 0.45, 0.40)
    ),
    cell_polity = tibble::tribble(
      ~lon,  ~lat,   ~polity_code,
      -3.25, 40.25,  "ESP-1978-2025",
      9.25,  47.75,  "DEU-1990-2025",
      9.25,  47.75,  "CHE-1800-2025",
      20.25, -10.25, "AGO-1975-2025"
    )
  )

  # Direct comparison between fast path and explicit general path.
  swc <- whep:::.wb_swc_topsoil(d, NULL, 2000L:2001L, NULL)
  sources <- whep:::.socd_monthly_sources(d, NULL, 2000L:2001L, NULL)
  fb <- whep:::.socd_fast_base(swc, sources, "abort", NULL)
  testthat::expect_false(is.null(fb))

  pol_n <- whep:::.wb_normalize_cell_polity(d$cell_polity)
  fast_out <- whep:::.socd_fast_assemble(
    fb,
    d$clay,
    pol_n,
    d$soil_hydraulic,
    NULL
  )
  gen_monthly <- whep:::.socd_monthly_from_sources(sources, NULL, "abort")
  gen_out <- whep:::.assemble_soc_drivers(
    swc,
    gen_monthly,
    d$clay,
    pol_n,
    d$soil_hydraulic,
    NULL
  )
  testthat::expect_identical(fast_out, gen_out)
  testthat::expect_null(attr(fast_out, ".internal.selfref", exact = TRUE))

  # NA_real_ value inside temp is kept (not dropped as a missing row).
  d_na <- d
  d_na$temp$value[[5L]] <- NA_real_
  src_na <- whep:::.socd_monthly_sources(d_na, NULL, 2000L:2001L, NULL)
  fb_na <- whep:::.socd_fast_base(swc, src_na, "abort", NULL)
  testthat::expect_false(is.null(fb_na))
  testthat::expect_identical(
    whep:::.socd_fast_assemble(fb_na, d$clay, pol_n, d$soil_hydraulic, NULL),
    whep:::.assemble_soc_drivers(
      swc,
      whep:::.socd_monthly_from_sources(src_na, NULL, "abort"),
      d$clay,
      pol_n,
      d$soil_hydraulic,
      NULL
    )
  )

  # Restricted access propagates through fast path.
  d_r <- d
  d_r$temp <- whep::whep_carry_access(
    d_r$temp,
    tibble::tibble(data_access = "restricted")
  )
  out_r <- whep::get_soc_climate_drivers(years = 2000L:2001L, data = d_r)
  testthat::expect_identical(whep::whep_data_access(out_r), "restricted")

  # Soil temperature (lpjml) and legacy area_code polity both match general path.
  d_st <- d
  d_st$soil_temp <- dplyr::mutate(
    base_grid,
    temp_soil_c = 10 + 0.5 * .data$month
  )
  out_st <- whep:::.socd_fast_assemble(
    fb,
    d$clay,
    pol_n,
    d$soil_hydraulic,
    d_st$soil_temp
  )
  gen_st <- whep:::.assemble_soc_drivers(
    swc,
    gen_monthly,
    d$clay,
    pol_n,
    d$soil_hydraulic,
    d_st$soil_temp
  )
  testthat::expect_identical(out_st, gen_st)

  d_ac <- d
  d_ac$cell_polity <- tibble::tribble(
    ~lon,  ~lat,   ~area_code,
    -3.25, 40.25,  203L,
    9.25,  47.75,  79L,
    20.25, -10.25, 7L
  )
  pol_ac <- whep:::.wb_normalize_cell_polity(d_ac$cell_polity)
  testthat::expect_identical(
    whep:::.socd_fast_assemble(fb, d$clay, pol_ac, d$soil_hydraulic, NULL),
    whep:::.assemble_soc_drivers(
      swc,
      gen_monthly,
      d$clay,
      pol_ac,
      d$soil_hydraulic,
      NULL
    )
  )

  # Fallback guards: partial year, shuffled temp months, duplicate keys, off-grid.
  d_part <- d
  d_part$temp <- d_part$temp[
    !(d_part$temp$lon == -3.25 & d_part$temp$month == 12L),
  ]
  src_part <- whep:::.socd_monthly_sources(d_part, NULL, 2000L:2001L, NULL)
  testthat::expect_null(whep:::.socd_fast_base(swc, src_part, "drop", NULL))
  dropped <- whep::get_soc_climate_drivers(
    years = 2000L:2001L,
    partial_year = "drop",
    data = d_part
  )
  testthat::expect_false(any(dropped$lon == -3.25))

  d_shuf <- d
  d_shuf$temp <- d_shuf$temp[rev(seq_len(nrow(d_shuf$temp))), ]
  src_shuf <- whep:::.socd_monthly_sources(d_shuf, NULL, 2000L:2001L, NULL)
  testthat::expect_null(whep:::.socd_fast_base(swc, src_shuf, "abort", NULL))

  d_off <- d
  d_off$swc$lon <- d_off$swc$lon + 0.1
  d_off$prec$lon <- d_off$prec$lon + 0.1
  d_off$irrig$lon <- d_off$irrig$lon + 0.1
  d_off$temp$lon <- d_off$temp$lon + 0.1
  d_off$pet$lon <- d_off$pet$lon + 0.1
  src_off <- whep:::.socd_monthly_sources(d_off, NULL, 2000L:2001L, NULL)
  swc_off <- whep:::.wb_swc_topsoil(d_off, NULL, 2000L:2001L, NULL)
  testthat::expect_null(whep:::.socd_fast_base(swc_off, src_off, "abort", NULL))

  # Shortfall exceeding threshold aborts with whep_socd_cell_loss (1 of 3 = 33%).
  d_loss <- d
  d_loss$temp <- d_loss$temp[d_loss$temp$lon != 20.25, ]
  testthat::expect_error(
    whep::get_soc_climate_drivers(years = 2000L:2001L, data = d_loss),
    class = "whep_socd_cell_loss"
  )
})
