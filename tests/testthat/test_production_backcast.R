testthat::test_that("build_primary_production defaults to ssm_proxy with auto federation_land and validates args", {
  fmls <- formals(whep::build_primary_production)
  testthat::expect_equal(eval(fmls$backcast_method)[[1L]], "ssm_proxy")
  testthat::expect_equal(eval(fmls$federation_land)[[1L]], "auto")
  testthat::expect_false(eval(fmls$include_uncertainty))

  testthat::expect_error(
    build_primary_production(example = TRUE, backcast_method = "magic"),
    "backcast_method"
  )
  testthat::expect_error(
    build_primary_production(example = TRUE, include_uncertainty = "yes"),
    "include_uncertainty"
  )

  ex_plain <- build_primary_production(example = TRUE)
  ex_unc <- build_primary_production(example = TRUE, include_uncertainty = TRUE)
  testthat::expect_false("value_sd_log" %in% names(ex_plain))
  testthat::expect_true(all(
    c("imputation_status", "value_sd_log", "value_lower", "value_upper") %in%
      names(ex_unc)
  ))
  testthat::expect_equal(ex_unc$value, ex_plain$value)
  testthat::expect_true(all(
    ex_unc$value_lower <= ex_unc$value & ex_unc$value <= ex_unc$value_upper,
    na.rm = TRUE
  ))
})

testthat::test_that("federation_land = 'auto' resolves to successor_union for ssm_proxy and none for legacy", {
  seen <- list()
  stub_raw <- tibble::tibble(
    year = c(2015L, 2016L),
    area = c("Spain", "Spain"),
    area_code = c(203L, 203L),
    item_prod = c("Wheat", "Wheat"),
    item_prod_code = c(15, 15),
    item_cbs = c("Wheat and products", "Wheat and products"),
    item_cbs_code = c(2511L, 2511L),
    live_anim = c(NA_character_, NA_character_),
    live_anim_code = c(NA_real_, NA_real_),
    unit = c("tonnes", "tonnes"),
    value = c(6000, 6200),
    source = c("FAOSTAT_prod", "FAOSTAT_prod"),
    fao_flag = c("A", "A")
  )
  testthat::local_mocked_bindings(
    .read_production = function(
      start_year,
      end_year,
      historical_data,
      federation_land,
      land_method,
      fodder_split,
      meat_nes_backcast,
      backcast_method
    ) {
      seen[[length(seen) + 1L]] <<- list(
        backcast_method = backcast_method,
        federation_land = federation_land
      )
      stub_raw
    },
    .package = "whep"
  )

  suppressMessages(build_primary_production(start_year = 2015, end_year = 2015))
  suppressMessages(build_primary_production(
    start_year = 2015,
    end_year = 2015,
    backcast_method = "legacy"
  ))
  suppressMessages(build_primary_production(
    start_year = 2015,
    end_year = 2015,
    backcast_method = "ssm_proxy",
    federation_land = "none"
  ))
  suppressMessages(build_primary_production(
    start_year = 2015,
    end_year = 2015,
    backcast_method = "legacy",
    federation_land = "successor_union"
  ))

  testthat::expect_equal(seen[[1L]]$backcast_method, "ssm_proxy")
  testthat::expect_equal(seen[[1L]]$federation_land, "successor_union")
  testthat::expect_equal(seen[[2L]]$backcast_method, "legacy")
  testthat::expect_equal(seen[[2L]]$federation_land, "none")
  testthat::expect_equal(seen[[3L]]$federation_land, "none")
  testthat::expect_equal(seen[[4L]]$federation_land, "successor_union")
})

testthat::test_that("build_primary_production .raw_data attaches flag-based uncertainty cleanly", {
  raw <- tibble::tibble(
    year = c(2015L, 2016L),
    area = c("Spain", "Spain"),
    area_code = c(203L, 203L),
    item_prod = c("Wheat", "Wheat"),
    item_prod_code = c(15, 15),
    item_cbs = c("Wheat and products", "Wheat and products"),
    item_cbs_code = c(2511L, 2511L),
    live_anim = c(NA_character_, NA_character_),
    live_anim_code = c(NA_real_, NA_real_),
    unit = c("tonnes", "tonnes"),
    value = c(6000, 6200),
    source = c("FAOSTAT_prod", "FAOSTAT_prod"),
    fao_flag = c("A", "I")
  )
  plain <- suppressMessages(build_primary_production(.raw_data = raw))
  unc <- suppressMessages(build_primary_production(
    .raw_data = raw,
    include_uncertainty = TRUE
  ))
  testthat::expect_false("value_sd_log" %in% names(plain))
  testthat::expect_equal(unc$value, plain$value)
  testthat::expect_equal(unc$imputation_status, c("observed", "observed"))
  testthat::expect_equal(unc$value_sd_log, c(0.03, 0.25), tolerance = 1e-12)
  testthat::expect_true(
    unc$value_upper[2L] - unc$value_lower[2L] >
      unc$value_upper[1L] - unc$value_lower[1L]
  )
})

testthat::test_that("ssm_proxy backcast splits crops, grazers, granivores, and livestock yields with exact conservation", {
  yrs <- 1955:1965
  n <- length(yrs)
  crop_land <- seq(0.5, 1.0, length.out = n)
  past_land <- seq(1.0, 1.0, length.out = n)
  agri_land <- crop_land + past_land
  pop_vec <- seq(100, 200, length.out = n)
  gdppc_vec <- seq(1000, 2000, length.out = n)

  land_areas <- dplyr::bind_rows(
    tibble::tibble(
      year = yrs,
      area_code = 203L,
      area = "Spain",
      iso3c = "ESP",
      Land_Use = "c3ann",
      Area_Mha = crop_land
    ),
    tibble::tibble(
      year = yrs,
      area_code = 203L,
      area = "Spain",
      iso3c = "ESP",
      Land_Use = "pastr",
      Area_Mha = past_land
    )
  )
  pop_wide <- tibble::tibble(
    year = yrs,
    area_code = 203L,
    pop = pop_vec,
    gdppc = gdppc_vec
  )

  anchor_yrs <- 1961:1965
  mk_rows <- function(
    item_prod,
    item_prod_code,
    live_anim,
    live_anim_code,
    unit,
    vals
  ) {
    tibble::tibble(
      year = anchor_yrs,
      area = "Spain",
      area_code = 203L,
      item_prod = item_prod,
      item_prod_code = item_prod_code,
      item_cbs = item_prod,
      item_cbs_code = item_prod_code,
      live_anim = live_anim,
      live_anim_code = live_anim_code,
      unit = unit,
      value = vals,
      source = "FAOSTAT_prod",
      fao_flag = "A"
    )
  }

  idx_a <- match(anchor_yrs, yrs)
  cattle_h_true <- 1000 *
    sqrt(agri_land * pop_vec) /
    sqrt(agri_land[7L] * pop_vec[7L])
  cattle_y_true <- 0.20 * (gdppc_vec / gdppc_vec[7L])^0.25
  cattle_t_true <- cattle_h_true * cattle_y_true
  pig_h_true <- 500 * (pop_vec / pop_vec[7L])
  wheat_ha_true <- 4000 * (crop_land / crop_land[7L])

  primary_raw2 <- dplyr::bind_rows(
    mk_rows("Wheat", 15, NA_character_, NA_real_, "ha", wheat_ha_true[idx_a]),
    mk_rows("Cattle", 866, "Cattle", 866, "heads", cattle_h_true[idx_a]),
    mk_rows(
      "Meat of cattle",
      867,
      "Cattle",
      866,
      "t_head",
      cattle_y_true[idx_a]
    ),
    mk_rows(
      "Meat of cattle",
      867,
      "Cattle",
      866,
      "tonnes",
      cattle_t_true[idx_a]
    ),
    mk_rows("Pigs", 1034, "Pigs", 1034, "heads", pig_h_true[idx_a])
  )

  res <- whep:::.extend_historical(
    primary_raw2,
    years_df = tibble::tibble(year = yrs),
    land_areas = land_areas,
    backcast_method = "ssm_proxy",
    pop_wide = pop_wide
  )

  w55 <- res[res$item_prod_code == 15 & res$unit == "ha" & res$year == 1955L, ]
  testthat::expect_equal(w55$source, "LUH2_SSM_cropland")
  testthat::expect_equal(w55$value, wheat_ha_true[1L], tolerance = 1e-2)

  p55 <- res[
    res$item_prod_code == 1034 & res$unit == "heads" & res$year == 1955L,
  ]
  testthat::expect_equal(p55$source, "SSM_pop")
  testthat::expect_equal(p55$value, pig_h_true[1L], tolerance = 1e-2)

  ch55 <- res[
    res$item_prod_code == 866 & res$unit == "heads" & res$year == 1955L,
  ]
  cy55 <- res[
    res$item_prod_code == 867 & res$unit == "t_head" & res$year == 1955L,
  ]
  ct55 <- res[
    res$item_prod_code == 867 & res$unit == "tonnes" & res$year == 1955L,
  ]
  testthat::expect_equal(ch55$source, "LUH2_SSM_agriland_pop")
  testthat::expect_equal(cy55$source, "SSM_gdppc_yield")
  testthat::expect_equal(ch55$value, cattle_h_true[1L], tolerance = 1e-2)
  testthat::expect_equal(cy55$value, cattle_y_true[1L], tolerance = 1e-2)
  testthat::expect_equal(ct55$value, ch55$value * cy55$value, tolerance = 1e-2)

  # Uncertainty widens monotonically further back from 1961
  w_pre <- res[
    res$item_prod_code == 15 & res$unit == "ha" & res$year <= 1960L,
  ]
  w_pre <- w_pre[order(w_pre$year), ]
  testthat::expect_true(all(is.finite(w_pre$.backcast_sd_log)))
  testthat::expect_true(all(diff(w_pre$.backcast_sd_log) < 0))
})

testthat::test_that("Policy 8 robust anchor dampens 1961 drought/famine shock while keeping raw 1961 intact and ignoring trends", {
  yrs <- 1955:1968
  n <- length(yrs)
  crop_land <- rep(10, n)

  land_areas <- tibble::tibble(
    year = yrs,
    area_code = 203L,
    area = "Spain",
    iso3c = "ESP",
    Land_Use = "c3ann",
    Area_Mha = crop_land
  )

  # 1961 drought shock: -30% dip in 1961 (flag A), normal 100 in 1962-1968
  shock_vals <- c(70, 100, 101, 99, 100, 100, 101, 100)
  # Flagged E 1961 anomaly vs official A 1962-1968
  flag_vals <- c(75, 100, 100, 100, 100, 100, 100, 100)
  # Smooth monotonic upward trend (must NOT be mistaken for a 1961 shock)
  trend_vals <- 100 * exp(0.05 * (0:7))

  mk_crop <- function(code, name, vals, flags = rep("A", length(vals))) {
    tibble::tibble(
      year = 1961:1968,
      area = "Spain",
      area_code = 203L,
      item_prod = name,
      item_prod_code = code,
      item_cbs = name,
      item_cbs_code = code,
      live_anim = NA_character_,
      live_anim_code = NA_real_,
      unit = "ha",
      value = vals,
      source = "FAOSTAT_prod",
      fao_flag = flags
    )
  }

  primary_raw2 <- dplyr::bind_rows(
    mk_crop(15L, "Wheat", shock_vals),
    mk_crop(56L, "Maize", flag_vals, c("E", rep("A", 7L))),
    mk_crop(44L, "Barley", trend_vals)
  )

  res <- whep:::.extend_historical(
    primary_raw2,
    years_df = tibble::tibble(year = yrs),
    land_areas = land_areas,
    backcast_method = "ssm_proxy"
  )

  # Raw 1961 observed values are NEVER overwritten (Policy 8)
  w61 <- res[res$item_prod_code == 15L & res$year == 1961L, ]
  testthat::expect_equal(w61$value, 70)
  testthat::expect_equal(w61$source, "FAOSTAT_prod")

  # 1955 backcast for the -30% 1961 drought shock stays near normal ~100, NOT 70
  w55 <- res[res$item_prod_code == 15L & res$year == 1955L, ]
  testthat::expect_gt(w55$value, 95)
  testthat::expect_lt(w55$value, 103)

  # Flagged E 1961 point is also strongly pulled toward official 1962-1968 ~100
  m55 <- res[res$item_prod_code == 56L & res$year == 1955L, ]
  testthat::expect_gt(m55$value, 95)

  # Pure monotonic trend is NOT falsely inflated as a 1961 shock: stays near 100
  b_sd <- whep:::.compute_robust_anchor_sd(
    data.table::data.table(
      area_code = 203L,
      item_prod_code = 44L,
      year = 1961:1968,
      value = trend_vals,
      ..proxy = rep(10, 8L),
      ..proxy_beta = rep(1.0, 8L),
      fao_flag = rep("A", 8L)
    ),
    group_cols = c("area_code", "item_prod_code"),
    value_col = "value",
    proxy_col = "..proxy",
    beta_col = "..proxy_beta",
    flag_col = "fao_flag"
  )
  testthat::expect_equal(b_sd[[1L]], 0.03, tolerance = 1e-12)
})

testthat::test_that("Policy 8 leaves pre-1961 historical anchors untouched", {
  dt <- data.table::data.table(
    area_code = 203L,
    item_prod_code = 15L,
    year = c(1955L, 1961:1965),
    value = c(90, 60, 100, 100, 100, 100),
    ..proxy = rep(10, 6L),
    ..proxy_beta = rep(1.0, 6L),
    fao_flag = rep("A", 6L)
  )
  sd_out <- whep:::.compute_robust_anchor_sd(
    dt,
    group_cols = c("area_code", "item_prod_code"),
    value_col = "value",
    proxy_col = "..proxy",
    beta_col = "..proxy_beta",
    flag_col = "fao_flag"
  )
  testthat::expect_equal(sd_out, rep(0.03, 6L), tolerance = 1e-12)
})

testthat::test_that("ssm_proxy falls back to pop when LUH2 cropland is zero and honors meat_nes_backcast", {
  yrs <- 1958:1962
  land_areas <- tibble::tibble(
    year = yrs,
    area_code = 200L,
    area = "TinyIsland",
    iso3c = "TIS",
    Land_Use = "c3ann",
    Area_Mha = rep(0, length(yrs))
  )
  pop_wide <- tibble::tibble(
    year = yrs,
    area_code = 200L,
    pop = seq(80, 120, length.out = length(yrs)),
    gdppc = rep(NA_real_, length(yrs))
  )
  primary_raw2 <- dplyr::bind_rows(
    tibble::tibble(
      year = 1961:1962,
      area = "TinyIsland",
      area_code = 200L,
      item_prod = "Wheat",
      item_prod_code = 15,
      item_cbs = "Wheat",
      item_cbs_code = 2511L,
      live_anim = NA_character_,
      live_anim_code = NA_real_,
      unit = "ha",
      value = c(110, 120),
      source = "FAOSTAT_prod",
      fao_flag = "A"
    ),
    tibble::tibble(
      year = 1961:1962,
      area = "TinyIsland",
      area_code = 200L,
      item_prod = "Meat nes",
      item_prod_code = 1166L,
      item_cbs = "Meat, Other",
      item_cbs_code = 2735L,
      live_anim = "Animals live nes",
      live_anim_code = 1171,
      unit = "tonnes",
      value = c(50, 55),
      source = "FAOSTAT_prod",
      fao_flag = "A"
    )
  )

  res <- suppressWarnings(whep:::.extend_historical(
    primary_raw2,
    years_df = tibble::tibble(year = yrs),
    land_areas = land_areas,
    meat_nes_backcast = "none",
    backcast_method = "ssm_proxy",
    pop_wide = pop_wide
  ))

  w58 <- res[res$item_prod_code == 15 & res$year == 1958L, ]
  testthat::expect_equal(nrow(w58), 1L)
  testthat::expect_equal(w58$source, "SSM_pop")
  testthat::expect_true(is.finite(w58$value) && w58$value > 0)

  meat_pre <- res[res$item_prod_code == 1166L & res$year < 1961L, ]
  testthat::expect_equal(nrow(meat_pre), 0L)
})

testthat::test_that("ssm_proxy falls back to ssm_local for livestock yields without covariates", {
  yrs <- 1958:1963
  land_areas <- tibble::tibble(
    year = yrs,
    area_code = 203L,
    area = "Spain",
    iso3c = "ESP",
    Land_Use = "pastr",
    Area_Mha = rep(1.0, length(yrs))
  )
  primary_raw2 <- tibble::tibble(
    year = 1961:1963,
    area = "Spain",
    area_code = 203L,
    item_prod = "Meat of cattle",
    item_prod_code = 867,
    item_cbs = "Bovine Meat",
    item_cbs_code = 2731L,
    live_anim = "Cattle",
    live_anim_code = 866,
    unit = "t_head",
    value = c(0.18, 0.20, 0.21),
    source = "FAOSTAT_prod",
    fao_flag = "A"
  )

  res <- whep:::.extend_historical(
    primary_raw2,
    years_df = tibble::tibble(year = yrs),
    land_areas = land_areas,
    backcast_method = "ssm_proxy",
    pop_wide = NULL
  )
  y58 <- res[res$year == 1958L, ]
  testthat::expect_equal(nrow(y58), 1L)
  testthat::expect_equal(y58$source, "SSM_local_yield")
  testthat::expect_true(is.finite(y58$value) && y58$value > 0)
  testthat::expect_true(is.finite(y58$.backcast_sd_log))
})

testthat::test_that("ssm_proxy crop yields use int_yields with pop^0.50 fallback and propagate uncertainty to tonnes", {
  yrs <- 1958:1965
  pop_wide <- tibble::tibble(
    year = yrs,
    area_code = 203L,
    pop = seq(80, 130, length.out = length(yrs)),
    gdppc = seq(1000, 1600, length.out = length(yrs))
  )
  # Realistic int_yields stopping at 1961 (synchronized to 1961 FAOSTAT)
  int_yields <- tibble::tibble(
    year = 1958:1961,
    area_code = 203L,
    item_prod_code = 15,
    yield = c(1.5, 1.6, 1.7, 1.8)
  )

  prod_long <- dplyr::bind_rows(
    tibble::tibble(
      year = yrs,
      area = "Spain",
      area_code = 203L,
      item_prod = "Wheat",
      item_prod_code = 15,
      item_cbs = "Wheat",
      item_cbs_code = 2511L,
      land_use = "Cropland",
      live_anim = NA_character_,
      live_anim_code = NA_real_,
      unit = "ha",
      value = rep(1000, length(yrs)),
      source = ifelse(yrs < 1961L, "LUH2_SSM_cropland", "FAOSTAT_prod"),
      fao_flag = ifelse(yrs < 1961L, NA_character_, "A"),
      .backcast_sd_log = ifelse(yrs < 1961L, 0.10, NA_real_)
    ),
    tibble::tibble(
      year = yrs,
      area = "Spain",
      area_code = 203L,
      item_prod = "Wheat",
      item_prod_code = 15,
      item_cbs = "Wheat",
      item_cbs_code = 2511L,
      land_use = "Cropland",
      live_anim = NA_character_,
      live_anim_code = NA_real_,
      unit = "tonnes",
      # 1961 drought dip (1.8 vs 2.4 in 1962-65), already reflected in int_yields
      value = c(rep(1800, 3L), 1800, 2400, 2400, 2400, 2400),
      source = ifelse(yrs < 1961L, "LUH2_SSM_cropland", "FAOSTAT_prod"),
      fao_flag = ifelse(yrs < 1961L, NA_character_, "A"),
      .backcast_sd_log = ifelse(yrs < 1961L, 0.10, NA_real_)
    ),
    tibble::tibble(
      year = yrs,
      area = "Spain",
      area_code = 203L,
      item_prod = "Olives",
      item_prod_code = 260,
      item_cbs = "Olives",
      item_cbs_code = 2563L,
      land_use = "Cropland",
      live_anim = NA_character_,
      live_anim_code = NA_real_,
      unit = "ha",
      value = rep(500, length(yrs)),
      source = ifelse(yrs < 1961L, "LUH2_SSM_cropland", "FAOSTAT_prod"),
      fao_flag = ifelse(yrs < 1961L, NA_character_, "A"),
      .backcast_sd_log = ifelse(yrs < 1961L, 0.12, NA_real_)
    ),
    tibble::tibble(
      year = yrs,
      area = "Spain",
      area_code = 203L,
      item_prod = "Olives",
      item_prod_code = 260,
      item_cbs = "Olives",
      item_cbs_code = 2563L,
      land_use = "Cropland",
      live_anim = NA_character_,
      live_anim_code = NA_real_,
      unit = "tonnes",
      value = rep(500, length(yrs)),
      source = ifelse(yrs < 1961L, "LUH2_SSM_cropland", "FAOSTAT_prod"),
      fao_flag = ifelse(yrs < 1961L, NA_character_, "A"),
      .backcast_sd_log = ifelse(yrs < 1961L, 0.12, NA_real_)
    )
  )

  wide_res <- whep:::.add_historical_yields(
    prod_long,
    int_yields = int_yields,
    backcast_method = "ssm_proxy",
    pop_wide = pop_wide
  )
  w58 <- wide_res[wide_res$item_prod_code == 15 & wide_res$year == 1958L, ]
  o58 <- wide_res[wide_res$item_prod_code == 260 & wide_res$year == 1958L, ]
  # Wheat follows int_yields exactly without spurious zero-drift pull from 1962
  testthat::expect_equal(w58$t_ha, 1.5, tolerance = 1e-6)
  testthat::expect_equal(w58$tonnes, w58$ha * w58$t_ha, tolerance = 1e-8)
  # Olives (no int_yields) falls back to pop^0.50
  testthat::expect_true(o58$t_ha < 1.0)
  testthat::expect_true(is.finite(w58$.sd_log_t_ha) && w58$.sd_log_t_ha > 0)

  unc_lkp <- whep:::.production_uncertainty_lookup(prod_long, wide_res)
  w58_t_sd <- unc_lkp$`.sd_log`[
    unc_lkp$item_prod_code == 15 &
      unc_lkp$year == 1958L &
      unc_lkp$unit == "tonnes"
  ]
  testthat::expect_equal(
    w58_t_sd,
    sqrt(0.10^2 + w58$.sd_log_t_ha^2),
    tolerance = 1e-12
  )
})

testthat::test_that(".build_backcast_pop_wide uses polity_area_crosswalk natively and falls back to successor union", {
  # Native SUN/CSK/YUG/BLX rows map via polity_area_crosswalk
  pop_native <- tibble::tibble(
    Year = c(1950L, 1950L, 1950L, 1950L, 1950L, 1950L),
    area_code = c("SUN", "CSK", "YUG", "BLX", "CZE", "SDN"),
    pop = c(178835, 12382, 18044, 8914, 8917, 6000),
    GDPpc = c(129113, 26144, 25360, 22084, 8748, 900)
  )
  land_areas <- tibble::tibble(
    year = c(1950L, 1950L),
    iso3c = c("CZE", "SVK"),
    area_code = c(167L, 199L),
    area = c("Czechia", "Slovakia"),
    Land_Use = c("c3ann", "c3ann"),
    Area_Mha = c(3.0, 1.5)
  )
  pw_nat <- whep:::.build_backcast_pop_wide(
    pop_native,
    land_areas = land_areas,
    federation_land = "successor_union"
  )
  # Native CSK (12382) wins over partial successor CZE (8917)
  testthat::expect_equal(pw_nat$pop[pw_nat$area_code == 51L], 12382)
  testthat::expect_equal(pw_nat$pop[pw_nat$area_code == 228L], 178835)
  testthat::expect_equal(pw_nat$pop[pw_nat$area_code == 248L], 18044)
  testthat::expect_equal(pw_nat$pop[pw_nat$area_code == 15L], 8914)
  # Year-aware split: SDN in 1950 resolves to Sudan (former) 206
  testthat::expect_equal(pw_nat$pop[pw_nat$area_code == 206L], 6000)

  # When native CSK row is absent, successor_union aggregates CZE + SVK -> 51
  pop_succ <- tibble::tibble(
    Year = c(1950L, 1950L),
    area_code = c("CZE", "SVK"),
    pop = c(9000, 3500),
    GDPpc = c(3000, 2000)
  )
  pw_fed <- whep:::.build_backcast_pop_wide(
    pop_succ,
    land_areas = land_areas,
    federation_land = "successor_union"
  )
  csk <- pw_fed[pw_fed$area_code == 51L & pw_fed$year == 1950L, ]
  testthat::expect_equal(nrow(csk), 1L)
  testthat::expect_equal(csk$pop, 12500, tolerance = 1e-8)
  testthat::expect_equal(
    csk$gdppc,
    (9000 * 3000 + 3500 * 2000) / 12500,
    tolerance = 1e-8
  )
})

testthat::test_that("paddy rice conversion covers SSM backcast sources and zero-ha crops emit no orphan t_ha", {
  testthat::expect_true(all(whep:::.rice_source_is_paddy(c(
    "LUH2_SSM_cropland",
    "LUH2_polity_SSM_cropland",
    "LUH2_SSM_agriland_pop",
    "SSM_pop"
  ))))

  wide_zero_ha <- data.table::data.table(
    year = 1959:1962,
    area = "Island",
    area_code = 200L,
    item_prod = "Wheat",
    item_prod_code = 15,
    ha = c(0, 0, 10, 10),
    tonnes = c(0, 0, 20, 22),
    t_ha = c(NA_real_, NA_real_, 2.0, 2.2),
    yield = c(1.8, 1.9, 2.0, NA_real_)
  )
  out_zero <- whep:::.backcast_crop_yields_ssm(wide_zero_ha, pop_wide = NULL)
  testthat::expect_true(all(is.na(out_zero$t_ha[out_zero$year < 1961L])))
})
