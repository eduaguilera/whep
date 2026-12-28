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

testthat::test_that("build_primary_production forwards gapfill_method to .read_production", {
  seen_gm <- character()
  stub_raw <- tibble::tibble(
    year = c(2015L, 2016L),
    area = c("Spain", "Spain"),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_prod = c("Wheat", "Wheat"),
    item_prod_code = c(15, 15),
    item_cbs = c("Wheat", "Wheat"),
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
      backcast_method,
      gapfill_method = "legacy"
    ) {
      seen_gm <<- c(seen_gm, gapfill_method)
      stub_raw
    },
    .package = "whep"
  )

  suppressMessages(build_primary_production(
    start_year = 2015,
    end_year = 2015
  ))
  suppressMessages(build_primary_production(
    start_year = 2015,
    end_year = 2015,
    gapfill_method = "ssm_peer"
  ))
  suppressMessages(build_primary_production(
    start_year = 2015,
    end_year = 2015,
    gapfill_method = "ssm_proxy"
  ))
  testthat::expect_identical(seen_gm, c("legacy", "ssm_peer", "ssm_proxy"))
})

testthat::test_that("Policy 11: .fill_pre_faostat_ssm and .backcast_crop_yields_ssm work on polity_code-only fixtures", {
  df_pol <- tibble::tibble(
    year = 1958L:1964L,
    area = rep("Spain", 7L),
    polity_code = rep("ESP-1800-2025", 7L),
    item_prod = rep("Wheat", 7L),
    item_prod_code = rep("15", 7L),
    item_cbs = rep("Wheat", 7L),
    item_cbs_code = rep(2511L, 7L),
    land_use = rep("Cropland", 7L),
    live_anim = rep(NA_character_, 7L),
    live_anim_code = rep(NA_character_, 7L),
    unit = rep("ha", 7L),
    value = c(NA_real_, NA_real_, NA_real_, 1000, 1020, 1040, 1060),
    source = c(rep(NA_character_, 3L), rep("FAOSTAT_prod", 4L)),
    fao_flag = c(rep(NA_character_, 3L), rep("A", 4L))
  )
  land_wide <- tibble::tibble(
    year = 1958L:1964L,
    polity_code = rep("ESP-1800-2025", 7L),
    Cropland = c(940, 960, 980, 1000, 1020, 1040, 1060),
    Pasture = rep(500, 7L),
    agriland = c(1440, 1460, 1480, 1500, 1520, 1540, 1560)
  )
  out_ha <- whep:::.fill_pre_faostat_ssm(
    df_pol,
    land_wide = land_wide,
    join_keys = c("year", "polity_code"),
    land_label = "LUH2"
  )
  testthat::expect_false("area_code" %in% names(out_ha))
  testthat::expect_true(all(1958L:1964L %in% out_ha$year))
  testthat::expect_equal(
    out_ha$value[out_ha$year >= 1961L],
    c(1000, 1020, 1040, 1060),
    tolerance = 1e-12
  )
  pre_rows <- out_ha[out_ha$year < 1961L, ]
  testthat::expect_true(all(pre_rows$value > 0))
  testthat::expect_true(all(is.finite(pre_rows$.backcast_sd_log)))

  wide_pol <- data.table::data.table(
    year = 1958L:1964L,
    area = rep("Spain", 7L),
    polity_code = rep("ESP-1800-2025", 7L),
    item_prod = rep("Wheat", 7L),
    item_prod_code = rep("15", 7L),
    ha = c(940, 960, 980, 1000, 1020, 1040, 1060),
    tonnes = c(NA_real_, NA_real_, NA_real_, 2000, 2080, 2160, 2240),
    t_ha = c(NA_real_, NA_real_, NA_real_, 2.00, 2.04, 2.08, 2.11),
    yield = c(1.85, 1.90, 1.95, 2.00, 2.04, 2.08, 2.11)
  )
  out_y <- whep:::.backcast_crop_yields_ssm(wide_pol, pop_wide = NULL)
  testthat::expect_false("area_code" %in% names(out_y))
  testthat::expect_true(all(is.finite(out_y$t_ha[out_y$year < 1961L])))
  testthat::expect_true(all(out_y$t_ha[out_y$year < 1961L] > 0))
  testthat::expect_equal(
    out_y$t_ha[out_y$year >= 1961L],
    c(2.00, 2.04, 2.08, 2.11),
    tolerance = 1e-12
  )
})

testthat::test_that(".prod_gapfill_panel_dt handles empty, all-observed, zero, NA-year, and missing-proxy edges", {
  # Empty input
  empty_dt <- data.table::data.table(
    year = integer(),
    polity_code = character(),
    item_prod_code = character(),
    value = numeric()
  )
  res_empty <- whep:::.prod_gapfill_panel_dt(
    empty_dt,
    value_col = "value",
    by_cols = c("polity_code", "item_prod_code"),
    item_col = "item_prod_code",
    gapfill_method = "ssm_peer"
  )
  testthat::expect_equal(nrow(res_empty), 0L)
  testthat::expect_true("source_value" %in% names(res_empty))

  # All-observed input leaves values untouched
  obs_dt <- data.table::data.table(
    year = 2010L:2012L,
    polity_code = rep("ESP-1800-2025", 3L),
    item_prod_code = rep("15", 3L),
    value = c(100, 110, 120)
  )
  res_obs <- whep:::.prod_gapfill_panel_dt(
    obs_dt,
    value_col = "value",
    by_cols = c("polity_code", "item_prod_code"),
    item_col = "item_prod_code",
    gapfill_method = "ssm_local"
  )
  testthat::expect_equal(res_obs$value, c(100, 110, 120))
  testthat::expect_identical(res_obs$source_value, rep("Original", 3L))

  # Mixed zero, positive, NA, and NA-year rows + ssm_proxy without proxy -> SSM_peer
  edge_dt <- data.table::data.table(
    year = c(2010L, 2011L, 2012L, 2013L, NA_integer_),
    polity_code = rep("ESP-1800-2025", 5L),
    item_prod_code = rep("15", 5L),
    value = c(100, 0, NA_real_, 120, NA_real_)
  )
  res_edge <- whep:::.prod_gapfill_panel_dt(
    edge_dt,
    value_col = "value",
    by_cols = c("polity_code", "item_prod_code"),
    item_col = "item_prod_code",
    gapfill_method = "ssm_proxy",
    proxy_col = NULL
  )
  testthat::expect_equal(res_edge$value[c(1L, 2L, 4L)], c(100, 0, 120))
  testthat::expect_identical(
    res_edge$source_value[c(1L, 2L, 4L)],
    rep("Original", 3L)
  )
  testthat::expect_true(is.finite(res_edge$value[3L]) && res_edge$value[3L] > 0)
  testthat::expect_identical(res_edge$source_value[3L], "SSM_peer")
  testthat::expect_true(
    is.finite(res_edge$.backcast_sd_log[3L]) &&
      res_edge$.backcast_sd_log[3L] > 0
  )
  testthat::expect_true(is.na(res_edge$value[5L]))
})

testthat::test_that(".merge_post1961_uncertainty and .production_uncertainty_lookup preserve post-1961 uncertainty", {
  prod_long <- tibble::tribble(
    ~year, ~area,   ~polity_code,    ~item_prod, ~item_prod_code, ~item_cbs, ~item_cbs_code, ~live_anim,    ~live_anim_code, ~unit,    ~value, ~source,                     ~fao_flag,
    2015L, "Spain", "ESP-1800-2025", "Wheat",    "15",            "Wheat",   2511L,          NA_character_, NA_character_,   "tonnes", 6000,   "FAOSTAT_prod",              "A",
    2015L, "Spain", "ESP-1800-2025", "Wheat",    "15",            "Wheat",   2511L,          NA_character_, NA_character_,   "t_ha",   3.0,    "imputed_yield:SSM_peer",    NA_character_,
    2015L, "Spain", "ESP-1800-2025", "Maize",    "636",           "Fodder",  2555L,          NA_character_, NA_character_,   "ha",     500,    "DM_yield_estimate_ssm_peer", NA_character_,
    2015L, "Spain", "ESP-1800-2025", "Horses",   "1096",          "Horses",  1096L,          NA_character_, NA_character_,   "heads",  1200,   "SSM_peer_stock",            NA_character_
  )
  primary_raw <- tibble::tibble(
    year = c(2015L, 2015L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_prod_code = c("636", "1096"),
    unit = c("ha", "heads"),
    .backcast_sd_log = c(0.18, 0.12)
  )
  yield_all <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    unit = "t_ha",
    t = 6000,
    fu = 2000,
    .backcast_sd_log = 0.09
  )
  merged <- whep:::.merge_post1961_uncertainty(
    prod_long,
    primary_raw,
    yield_all
  )
  # Observed FAOSTAT_prod tonnes must NOT inherit imputed sd_log
  testthat::expect_true(is.na(merged$.backcast_sd_log[merged$unit == "tonnes"]))
  testthat::expect_equal(merged$.backcast_sd_log[merged$unit == "t_ha"], 0.09)
  testthat::expect_equal(merged$.backcast_sd_log[merged$unit == "ha"], 0.18)
  testthat::expect_equal(merged$.backcast_sd_log[merged$unit == "heads"], 0.12)

  # Pre-1961 wide_with_y_sd must NOT drop post-1961 t_ha uncertainty
  wide_y <- tibble::tibble(
    year = 1959L,
    area = "Spain",
    polity_code = "ESP-1800-2025",
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat",
    item_cbs_code = 2511L,
    live_anim = NA_character_,
    live_anim_code = NA_character_,
    ha = 1000,
    tonnes = 2000,
    .sd_log_t_ha = 0.25
  )
  unc_lut <- whep:::.production_uncertainty_lookup(merged, wide_y)
  t_ha_2015 <- unc_lut[unc_lut$year == 2015L & unc_lut$unit == "t_ha", ]
  testthat::expect_equal(nrow(t_ha_2015), 1L)
  testthat::expect_equal(t_ha_2015$.sd_log, 0.09)

  attached <- whep:::.attach_production_uncertainty(prod_long, unc_lut)
  final <- whep:::.finalise_prod_uncertainty(attached)
  imp_rows <- final[final$unit != "tonnes", ]
  testthat::expect_identical(imp_rows$imputation_status, rep("imputed", 3L))
  testthat::expect_true(all(
    is.finite(imp_rows$value_sd_log) & imp_rows$value_sd_log > 0
  ))
  testthat::expect_true(all(imp_rows$value_lower < imp_rows$value))
  testthat::expect_true(all(imp_rows$value < imp_rows$value_upper))
  obs_row <- final[final$unit == "tonnes", ]
  testthat::expect_identical(obs_row$imputation_status, "observed")
})

testthat::test_that("meat_nes_backcast default matches agriland and none drops only pre-1962 proxy 1166 under ssm_proxy and legacy", {
  yrs <- 1958:1963
  land_areas <- tibble::tibble(
    year = rep(yrs, 2L),
    polity_code = rep(c("JPN-1952-2025", "NOR-1800-2025"), each = length(yrs)),
    area = rep(c("Japan", "Norway"), each = length(yrs)),
    Land_Use = "pastr",
    Area_Mha = c(
      seq(0.8, 1.0, length.out = length(yrs)),
      seq(0.9, 1.0, length.out = length(yrs))
    )
  )
  pop_wide <- tibble::tibble(
    year = yrs,
    polity_code = "JPN-1952-2025",
    pop = seq(90, 96, length.out = length(yrs)),
    gdppc = seq(3000, 4000, length.out = length(yrs))
  )
  primary_raw2 <- tibble::tribble(
    ~year, ~area,    ~polity_code,    ~item_prod, ~item_prod_code, ~item_cbs,     ~item_cbs_code, ~live_anim,         ~live_anim_code, ~unit,    ~value, ~source,             ~fao_flag,
    1959L, "Japan",  "JPN-1952-2025", "Meat nes", 1166L,           "Meat, Other", 2735L,          "Animals live nes", 1171,            "tonnes", 120,    "historical_census", NA_character_,
    1961L, "Japan",  "JPN-1952-2025", "Meat nes", 1166L,           "Meat, Other", 2735L,          "Animals live nes", 1171,            "tonnes", 179,    "FAOSTAT_prod",      "A",
    1962L, "Japan",  "JPN-1952-2025", "Meat nes", 1166L,           "Meat, Other", 2735L,          "Animals live nes", 1171,            "tonnes", 226,    "FAOSTAT_prod",      "A",
    1963L, "Japan",  "JPN-1952-2025", "Meat nes", 1166L,           "Meat, Other", 2735L,          "Animals live nes", 1171,            "tonnes", 193,    "FAOSTAT_prod",      "A",
    1961L, "Norway", "NOR-1800-2025", "Meat nes", 1166L,           "Meat, Other", 2735L,          "Animals live nes", 1171,            "tonnes", 4.8,    "FAOSTAT_prod",      "A",
    1962L, "Norway", "NOR-1800-2025", "Meat nes", 1166L,           "Meat, Other", 2735L,          "Animals live nes", 1171,            "tonnes", 26.9,   "FAOSTAT_prod",      "A",
    1963L, "Norway", "NOR-1800-2025", "Meat nes", 1166L,           "Meat, Other", 2735L,          "Animals live nes", 1171,            "tonnes", 27.7,   "FAOSTAT_prod",      "A",
    1961L, "Japan",  "JPN-1952-2025", "Snails",   1176L,           "Meat, Other", 2735L,          "Animals live nes", 1171,            "tonnes", 10,     "FAOSTAT_prod",      "A",
    1962L, "Japan",  "JPN-1952-2025", "Snails",   1176L,           "Meat, Other", 2735L,          "Animals live nes", 1171,            "tonnes", 11,     "FAOSTAT_prod",      "A",
    1963L, "Japan",  "JPN-1952-2025", "Snails",   1176L,           "Meat, Other", 2735L,          "Animals live nes", 1171,            "tonnes", 12,     "FAOSTAT_prod",      "A"
  )

  for (bm in c("ssm_proxy", "legacy")) {
    res_def <- whep:::.extend_historical(
      primary_raw2,
      years_df = tibble::tibble(year = yrs),
      land_areas = land_areas,
      backcast_method = bm,
      pop_wide = pop_wide
    )
    res_agri <- whep:::.extend_historical(
      primary_raw2,
      years_df = tibble::tibble(year = yrs),
      land_areas = land_areas,
      meat_nes_backcast = "agriland",
      backcast_method = bm,
      pop_wide = pop_wide
    )
    res_none <- whep:::.extend_historical(
      primary_raw2,
      years_df = tibble::tibble(year = yrs),
      land_areas = land_areas,
      meat_nes_backcast = "none",
      backcast_method = bm,
      pop_wide = pop_wide
    )

    testthat::expect_identical(res_def, res_agri)

    # Under default ("agriland"), both Japan (agriland+pop) and Norway
    # (agriland-only) receive pre-1961 proxy back-cast rows for 1166.
    jpn_pre_agri <- res_agri[
      res_agri$polity_code == "JPN-1952-2025" &
        res_agri$item_prod_code == 1166L &
        res_agri$year %in% c(1958L, 1960L),
    ]
    nor_pre_agri <- res_agri[
      res_agri$polity_code == "NOR-1800-2025" &
        res_agri$item_prod_code == 1166L &
        res_agri$year < 1961L,
    ]
    testthat::expect_equal(nrow(jpn_pre_agri), 2L)
    testthat::expect_equal(nrow(nor_pre_agri), 3L)

    # Under "none", proxy back-cast rows of 1166 are dropped in both polities,
    # while Japan's observed 1959 historical_census row and all >= 1961 rows
    # survive unchanged.
    jpn_none <- res_none[
      res_none$polity_code == "JPN-1952-2025" &
        res_none$item_prod_code == 1166L,
    ]
    testthat::expect_equal(sort(jpn_none$year), c(1959L, 1961L, 1962L, 1963L))
    testthat::expect_equal(
      jpn_none$value[jpn_none$year == 1959L],
      120
    )
    testthat::expect_identical(
      jpn_none$source[jpn_none$year == 1959L],
      "historical_census"
    )

    nor_none <- res_none[
      res_none$polity_code == "NOR-1800-2025" &
        res_none$item_prod_code == 1166L,
    ]
    testthat::expect_equal(sort(nor_none$year), c(1961L, 1962L, 1963L))

    # All >= 1961 rows of 1166 and all rows of Snails (1176) are identical.
    testthat::expect_identical(
      res_none[res_none$item_prod_code == 1166L & res_none$year >= 1961L, ],
      res_agri[res_agri$item_prod_code == 1166L & res_agri$year >= 1961L, ]
    )
    testthat::expect_identical(
      res_none[res_none$item_prod_code == 1176L, ],
      res_agri[res_agri$item_prod_code == 1176L, ]
    )
  }

  testthat::expect_error(
    whep:::.drop_meat_nes_backcast(primary_raw2, meat_nes_backcast = "bad"),
    class = "rlang_error"
  )
})

testthat::test_that("diagnose_meat_nes_backcast flags whaling collapse and sums pre-1961 exposure", {
  prod <- tibble::tribble(
    ~year, ~polity_code,       ~item_prod_code, ~unit,              ~value, ~source,
    1958L, "JPN-1952-2025",    1166L,           "tonnes",           160,    "LUH2_SSM_agriland_pop",
    1959L, "JPN-1952-2025",    1166L,           "tonnes",           165,    "LUH2_SSM_agriland_pop",
    1960L, "JPN-1952-2025",    1166L,           "tonnes",           175,    "LUH2_SSM_agriland_pop",
    1961L, "JPN-1952-2025",    1166L,           "tonnes",           179,    "FAOSTAT_prod",
    1965L, "JPN-1952-2025",    1166L,           "tonnes",           218,    "FAOSTAT_prod",
    1987L, "JPN-1952-2025",    1166L,           "tonnes",           5,      "FAOSTAT_prod",
    1990L, "JPN-1952-2025",    1166L,           "tonnes",           4,      "FAOSTAT_prod",
    2000L, "JPN-1952-2025",    1166L,           "tonnes",           3,      "FAOSTAT_prod",
    1961L, "JPN-1952-2025",    1166L,           "slaughtered_heads", 9999,  "FAOSTAT_prod",
    1961L, "JPN-1952-2025",    1176L,           "tonnes",           50,     "FAOSTAT_prod",
    1960L, "NOR-1800-2025",    1166L,           "tonnes",           4.5,    "LUH2_agriland",
    1961L, "NOR-1800-2025",    1166L,           "tonnes",           4.8,    "FAOSTAT_prod",
    1963L, "NOR-1800-2025",    1166L,           "tonnes",           27.7,   "FAOSTAT_prod",
    1987L, "NOR-1800-2025",    1166L,           "tonnes",           2.8,    "FAOSTAT_prod",
    1995L, "NOR-1800-2025",    1166L,           "tonnes",           2.0,    "FAOSTAT_prod",
    1959L, "FRA-1919-2025",    1166L,           "tonnes",           130,    "historical_census",
    1960L, "FRA-1919-2025",    1166L,           "tonnes",           135,    "LUH2_SSM_agriland_pop",
    1961L, "FRA-1919-2025",    1166L,           "tonnes",           140,    "FAOSTAT_prod",
    1965L, "FRA-1919-2025",    1166L,           "tonnes",           185,    "FAOSTAT_prod",
    1987L, "FRA-1919-2025",    1166L,           "tonnes",           178,    "FAOSTAT_prod",
    2000L, "FRA-1919-2025",    1166L,           "tonnes",           95,     "FAOSTAT_prod",
    1960L, "PAK-WP-1949-1971", 1166L,           "tonnes",           9,      "LUH2_agriland",
    1961L, "PAK-WP-1949-1971", 1166L,           "tonnes",           10,     "FAOSTAT_prod"
  )

  diag <- whep::diagnose_meat_nes_backcast(prod)
  testthat::expect_s3_class(diag, "tbl_df")
  testthat::expect_equal(nrow(diag), 4L)
  testthat::expect_identical(
    diag$polity_code,
    c("JPN-1952-2025", "NOR-1800-2025", "FRA-1919-2025", "PAK-WP-1949-1971")
  )

  jpn <- diag[diag$polity_code == "JPN-1952-2025", ]
  testthat::expect_equal(jpn$anchor_1961, 179)
  testthat::expect_equal(jpn$peak_1961_1965, 218)
  testthat::expect_equal(jpn$post_1986_median, 4)
  testthat::expect_identical(jpn$n_post_1986, 3L)
  testthat::expect_equal(jpn$collapse_ratio, 4 / 179, tolerance = 1e-12)
  testthat::expect_equal(jpn$peak_collapse_ratio, 4 / 218, tolerance = 1e-12)
  testthat::expect_equal(jpn$pre_1961_backcast_mass, 500)
  testthat::expect_identical(jpn$pre_1961_backcast_rows, 3L)
  testthat::expect_true(jpn$moratorium_collapse_flag)

  # Norway collapses from 1961-1965 peak (27.7 -> 2.4 median, ratio 0.0866).
  nor <- diag[diag$polity_code == "NOR-1800-2025", ]
  testthat::expect_equal(nor$collapse_ratio, 2.4 / 4.8, tolerance = 1e-12)
  testthat::expect_equal(nor$peak_collapse_ratio, 2.4 / 27.7, tolerance = 1e-12)
  testthat::expect_true(nor$moratorium_collapse_flag)

  # France does not collapse and its observed historical_census row is excluded
  # from pre_1961_backcast_mass.
  fra <- diag[diag$polity_code == "FRA-1919-2025", ]
  testthat::expect_equal(fra$pre_1961_backcast_mass, 135)
  testthat::expect_identical(fra$pre_1961_backcast_rows, 1L)
  testthat::expect_false(fra$moratorium_collapse_flag)

  # Polity ending before 1987 has NA post-1986 stats and is NOT flagged.
  pak <- diag[diag$polity_code == "PAK-WP-1949-1971", ]
  testthat::expect_true(is.na(pak$post_1986_median))
  testthat::expect_identical(pak$n_post_1986, 0L)
  testthat::expect_true(is.na(pak$collapse_ratio))
  testthat::expect_false(pak$moratorium_collapse_flag)

  summ <- attr(diag, "summary")
  testthat::expect_identical(summ$n_polities, 4L)
  testthat::expect_identical(summ$n_flagged, 2L)
  testthat::expect_equal(summ$total_pre_1961_backcast_mass, 648.5)
  testthat::expect_equal(summ$flagged_pre_1961_backcast_mass, 504.5)
  testthat::expect_equal(
    summ$flagged_share_of_backcast,
    504.5 / 648.5,
    tolerance = 1e-12
  )

  testthat::skip_if_not_installed("pointblank")
  pointblank::expect_col_exists(diag, "polity_code")
  pointblank::expect_col_exists(diag, "moratorium_collapse_flag")
  pointblank::expect_col_vals_not_null(diag, "polity_code")
  pointblank::expect_col_vals_not_null(diag, "moratorium_collapse_flag")
})

testthat::test_that("diagnose_meat_nes_backcast supports area_code fallback, source-absent frames, and thresholds", {
  # area_code fallback without polity_code or source columns, plus character code
  area_df <- tibble::tribble(
    ~year, ~area_code, ~item_prod_code, ~value,
    1959L, 110L,       "1166",          170,
    1960L, 110L,       "1166",          175,
    1961L, 110L,       "1166",          179,
    1987L, 110L,       "1166",          5,
    1961L, 49L,        "1166",          0.02,
    1987L, 49L,        "1166",          0
  )

  diag <- whep::diagnose_meat_nes_backcast(area_df)
  testthat::expect_true("JPN-1952-2025" %in% diag$polity_code)
  jpn <- diag[diag$polity_code == "JPN-1952-2025", ]
  testthat::expect_equal(jpn$pre_1961_backcast_mass, 345)
  testthat::expect_identical(jpn$pre_1961_backcast_rows, 2L)
  testthat::expect_true(jpn$moratorium_collapse_flag)

  # min_anchor_value suppresses tiny anchors such as Cuba (0.02 kt).
  diag_min <- whep::diagnose_meat_nes_backcast(area_df, min_anchor_value = 1)
  cub <- diag_min[diag_min$polity_code == "CUB-1800-2025", ]
  testthat::expect_false(cub$moratorium_collapse_flag)
  testthat::expect_true(
    diag_min$moratorium_collapse_flag[diag_min$polity_code == "JPN-1952-2025"]
  )

  # reporting_polity_code promotion when polity_code is absent
  rep_df <- tibble::tribble(
    ~year, ~reporting_polity_code, ~item_prod_code, ~value,
    1961L, "JPN-1952-2025",        1166L,           179,
    1987L, "JPN-1952-2025",        1166L,           5
  )
  diag_rep <- whep::diagnose_meat_nes_backcast(rep_df)
  testthat::expect_identical(diag_rep$polity_code, "JPN-1952-2025")
  testthat::expect_true(diag_rep$moratorium_collapse_flag)
})

testthat::test_that("diagnose_meat_nes_backcast handles empty, missing-item, pre-1961-only, and invalid inputs", {
  empty_in <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    item_prod_code = integer(),
    value = numeric(),
    source = character()
  )
  res_empty <- whep::diagnose_meat_nes_backcast(empty_in)
  testthat::expect_s3_class(res_empty, "tbl_df")
  testthat::expect_equal(nrow(res_empty), 0L)
  testthat::expect_identical(
    names(res_empty),
    c(
      "polity_code",
      "anchor_1961",
      "peak_1961_1965",
      "post_1986_median",
      "n_post_1986",
      "collapse_ratio",
      "peak_collapse_ratio",
      "pre_1961_backcast_mass",
      "pre_1961_backcast_rows",
      "moratorium_collapse_flag"
    )
  )
  testthat::expect_true(is.na(
    attr(res_empty, "summary")$flagged_share_of_backcast
  ))

  other_item <- tibble::tibble(
    year = 1961L,
    polity_code = "JPN-1952-2025",
    item_prod_code = 1176L,
    value = 10
  )
  testthat::expect_equal(nrow(whep::diagnose_meat_nes_backcast(other_item)), 0L)

  pre_only <- tibble::tibble(
    year = c(1959L, 1960L),
    polity_code = "JPN-1952-2025",
    item_prod_code = 1166L,
    value = c(100, 110),
    source = "LUH2_agriland"
  )
  res_pre <- whep::diagnose_meat_nes_backcast(pre_only)
  testthat::expect_equal(nrow(res_pre), 1L)
  testthat::expect_true(is.na(res_pre$anchor_1961))
  testthat::expect_equal(res_pre$pre_1961_backcast_mass, 210)
  testthat::expect_identical(res_pre$pre_1961_backcast_rows, 2L)
  testthat::expect_false(res_pre$moratorium_collapse_flag)

  testthat::expect_error(
    whep::diagnose_meat_nes_backcast(list(year = 1961L)),
    class = "whep_error_meat_nes_diag_input"
  )
  testthat::expect_error(
    whep::diagnose_meat_nes_backcast(tibble::tibble(
      year = 1961L,
      polity_code = "JPN-1952-2025"
    )),
    class = "whep_error_meat_nes_diag_input"
  )
  testthat::expect_error(
    whep::diagnose_meat_nes_backcast(tibble::tibble(
      year = 1961L,
      item_prod_code = 1166L,
      value = 10
    )),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::diagnose_meat_nes_backcast(pre_only, item_code = NA_integer_),
    class = "whep_error_meat_nes_diag_input"
  )
  testthat::expect_error(
    whep::diagnose_meat_nes_backcast(pre_only, collapse_ratio_threshold = 0),
    class = "whep_error_meat_nes_diag_input"
  )
  testthat::expect_error(
    whep::diagnose_meat_nes_backcast(pre_only, min_anchor_value = -5),
    class = "whep_error_meat_nes_diag_input"
  )

  mixed_units <- tibble::tibble(
    year = c(1961L, 1961L),
    polity_code = "JPN-1952-2025",
    item_prod_code = 1166L,
    unit = c("t", "An"),
    value = c(179, 500)
  )
  testthat::expect_error(
    whep::diagnose_meat_nes_backcast(mixed_units),
    class = "rlang_error"
  )
})

testthat::test_that(".bc_median3/4/6 match stats::median across ties and permutations", {
  set.seed(42L)
  m3 <- matrix(sample(c(-2, 0, 1, 1, 5, 9), 300L, replace = TRUE), ncol = 3L)
  ref3 <- apply(m3, 1L, stats::median)
  testthat::expect_identical(
    whep:::.bc_median3(m3[, 1L], m3[, 2L], m3[, 3L]),
    ref3
  )

  m4 <- matrix(sample(c(-3, 0, 2, 2, 7, 11), 400L, replace = TRUE), ncol = 4L)
  ref4 <- apply(m4, 1L, stats::median)
  testthat::expect_identical(
    whep:::.bc_median4(m4[, 1L], m4[, 2L], m4[, 3L], m4[, 4L]),
    ref4
  )

  m6 <- matrix(
    sample(c(-4, 0, 1, 1, 3, 8, 12), 600L, replace = TRUE),
    ncol = 6L
  )
  ref6 <- apply(m6, 1L, stats::median)
  testthat::expect_identical(
    whep:::.bc_median6(
      m6[, 1L],
      m6[, 2L],
      m6[, 3L],
      m6[, 4L],
      m6[, 5L],
      m6[, 6L]
    ),
    ref6
  )
})

testthat::test_that(".compute_robust_anchor_sd handles empty, 4/5-yr fast paths, >5-yr and dup fallbacks", {
  empty_dt <- data.table::data.table(
    polity_code = character(),
    item_prod_code = character(),
    year = integer(),
    value = numeric(),
    source = character(),
    fao_flag = character()
  )
  testthat::expect_identical(
    whep:::.compute_robust_anchor_sd(
      empty_dt,
      group_cols = c("polity_code", "item_prod_code"),
      value_col = "value",
      flag_col = "fao_flag"
    ),
    numeric(0L)
  )

  # 5-yr spike (fast path), 4-yr spike (fast path), >5-yr window (fallback),
  # duplicate year in window (fallback), and pre-1961 historical anchor (skip).
  dt <- data.table::data.table(
    polity_code = c(
      rep("ESP-1800-2025", 5L),
      rep("FRA-1800-2025", 4L),
      rep("DEU-1800-2025", 6L),
      rep("ITA-1800-2025", 5L),
      rep("PRT-1800-2025", 6L)
    ),
    item_prod_code = "15",
    year = c(
      1961L:1965L,
      c(1961L, 1962L, 1964L, 1965L),
      1961L:1966L,
      c(1961L, 1961L, 1962L, 1963L, 1964L),
      c(1955L, 1961L:1965L)
    ),
    value = c(
      c(500, 100, 101, 100, 99),
      c(400, 100, 100, 101),
      c(500, 100, 101, 100, 99, 100),
      c(500, 500, 100, 101, 100),
      c(95, 500, 100, 101, 100, 99)
    ),
    source = c(
      rep("FAOSTAT_prod", 20L),
      "historical_x",
      rep("FAOSTAT_prod", 5L)
    ),
    fao_flag = "A"
  )

  sd_5 <- whep:::.compute_robust_anchor_sd(
    dt,
    group_cols = c("polity_code", "item_prod_code"),
    value_col = "value",
    flag_col = "fao_flag",
    anchor_window = 1961L:1966L
  )
  # ESP (5 obs), FRA (4 obs), DEU (6 obs >5 fallback), ITA (dup yr fallback)
  # all inflate 1961 above baseline 0.03; PRT has historical_x so stays 0.03.
  testthat::expect_gt(sd_5[1L], 0.03)
  testthat::expect_gt(sd_5[6L], 0.03)
  testthat::expect_gt(sd_5[10L], 0.03)
  testthat::expect_gt(sd_5[16L], 0.03)
  testthat::expect_equal(sd_5[22L], 0.03)
})

testthat::test_that(".attach_production_uncertainty and .finalise_prod_uncertainty keep caller DT immutable and carry access", {
  df_dt <- data.table::data.table(
    year = c(1950L, 1970L),
    area = c("Spain", "Spain"),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_prod = c("Wheat", "Wheat"),
    item_prod_code = c("15", "15"),
    item_cbs = c("Wheat and products", "Wheat and products"),
    item_cbs_code = c("2511", "2511"),
    live_anim = c(NA_character_, NA_character_),
    live_anim_code = c(NA_character_, NA_character_),
    unit = c("tonnes", "tonnes"),
    value = c(100, 200),
    source = c("LUH2_SSM_cropland", "FAOSTAT_prod"),
    fao_flag = c(NA_character_, "A")
  )
  attr(df_dt, "whep_access") <- "restricted"
  orig <- data.table::copy(df_dt)

  # All-NA lookup years edge case must not warn.
  na_lu <- data.table::data.table(
    year = NA_integer_,
    area = "Spain",
    polity_code = "ESP-1800-2025",
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat and products",
    item_cbs_code = "2511",
    live_anim = NA_character_,
    live_anim_code = NA_character_,
    unit = "tonnes",
    .sd_log = 0.25
  )
  testthat::expect_no_warning(
    att_na <- whep:::.attach_production_uncertainty(df_dt, na_lu)
  )
  testthat::expect_identical(df_dt, orig)
  testthat::expect_true(data.table::is.data.table(df_dt))
  testthat::expect_identical(attr(att_na, "whep_access"), "restricted")

  lu <- data.table::copy(na_lu)
  lu[, year := 1950L]
  att <- whep:::.attach_production_uncertainty(df_dt, lu)
  testthat::expect_identical(df_dt, orig)
  testthat::expect_equal(att$.backcast_sd_log, c(0.25, NA_real_))
  testthat::expect_identical(attr(att, "whep_access"), "restricted")

  att_orig <- data.table::copy(att)
  fin <- whep:::.finalise_prod_uncertainty(att)
  testthat::expect_identical(att, att_orig)
  testthat::expect_true(data.table::is.data.table(att))
  testthat::expect_s3_class(fin, "tbl_df")
  testthat::expect_null(attr(fin, ".internal.selfref"))
  testthat::expect_identical(attr(fin, "whep_access"), "restricted")
})

testthat::test_that("diagnose_meat_nes_backcast obeys summary conservation, boundary years, duplicate summation, and DT immutability", {
  prod <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value,   ~source,
    # 1849 excluded; 1850 & 1960 included; SSM_pop & historical_SSM_pop counted
    1849L, "JPN-1952-2025", 1166L,           "tonnes", 999,      "LUH2_agriland",
    1850L, "JPN-1952-2025", 1166L,           "tonnes", 10,       "SSM_pop",
    1960L, "JPN-1952-2025", 1166L,           "tonnes", 20,       "historical_SSM_pop",
    1960L, "JPN-1952-2025", 1166L,           "tonnes", 30,       "LUH2_SSM_agriland_pop",
    # Non-finite values and NA polity ignored cleanly
    1960L, "JPN-1952-2025", 1166L,           "tonnes", Inf,      "LUH2_agriland",
    1960L, "JPN-1952-2025", 1166L,           "tonnes", NaN,      "LUH2_agriland",
    1960L, "JPN-1952-2025", 1166L,           "tonnes", NA_real_, "LUH2_agriland",
    1960L, NA_character_,   1166L,           "tonnes", 500,      "LUH2_agriland",
    # Duplicate 1961 & 1987 rows sum into annual totals; 1966/1986/2001 outside windows
    1961L, "JPN-1952-2025", 1166L,           "tonnes", 100,      "FAOSTAT_prod",
    1961L, "JPN-1952-2025", 1166L,           "tonnes", 100,      "FAOSTAT_prod",
    1966L, "JPN-1952-2025", 1166L,           "tonnes", 9999,     "FAOSTAT_prod",
    1986L, "JPN-1952-2025", 1166L,           "tonnes", 9999,     "FAOSTAT_prod",
    1987L, "JPN-1952-2025", 1166L,           "tonnes", 20,       "FAOSTAT_prod",
    1987L, "JPN-1952-2025", 1166L,           "tonnes", 30,       "FAOSTAT_prod",
    2001L, "JPN-1952-2025", 1166L,           "tonnes", 9999,     "FAOSTAT_prod",
    # Anchor == 0 in 1961, peak > 0 in 1963 -> peak_collapse_ratio triggers flag
    1961L, "NOR-1800-2025", 1166L,           "tonnes", 0,        "FAOSTAT_prod",
    1963L, "NOR-1800-2025", 1166L,           "tonnes", 40,       "FAOSTAT_prod",
    1990L, "NOR-1800-2025", 1166L,           "tonnes", 5,        "FAOSTAT_prod",
    # Exact threshold boundary: collapse_ratio == 0.25 IS flagged; 0.26 is NOT
    1961L, "ISL-1944-2025", 1166L,           "tonnes", 100,      "FAOSTAT_prod",
    1990L, "ISL-1944-2025", 1166L,           "tonnes", 26,       "FAOSTAT_prod",
    # Post-2000-only polity stays unflagged with NA anchor
    2015L, "ESP-1800-2025", 1166L,           "tonnes", 50,       "FAOSTAT_prod"
  )

  diag <- whep::diagnose_meat_nes_backcast(
    prod,
    collapse_ratio_threshold = 0.25
  )
  jpn <- diag[diag$polity_code == "JPN-1952-2025", ]
  nor <- diag[diag$polity_code == "NOR-1800-2025", ]
  isl <- diag[diag$polity_code == "ISL-1944-2025", ]
  esp <- diag[diag$polity_code == "ESP-1800-2025", ]

  testthat::expect_equal(jpn$anchor_1961, 200, tolerance = 1e-12)
  testthat::expect_equal(jpn$peak_1961_1965, 200, tolerance = 1e-12)
  testthat::expect_equal(jpn$post_1986_median, 50, tolerance = 1e-12)
  testthat::expect_equal(jpn$collapse_ratio, 0.25, tolerance = 1e-12)
  testthat::expect_equal(jpn$pre_1961_backcast_mass, 60, tolerance = 1e-12)
  testthat::expect_identical(jpn$pre_1961_backcast_rows, 3L)
  testthat::expect_true(jpn$moratorium_collapse_flag)

  testthat::expect_true(is.na(nor$collapse_ratio))
  testthat::expect_equal(nor$peak_collapse_ratio, 5 / 40, tolerance = 1e-12)
  testthat::expect_true(nor$moratorium_collapse_flag)
  testthat::expect_false(isl$moratorium_collapse_flag)
  testthat::expect_false(esp$moratorium_collapse_flag)
  testthat::expect_true(is.na(esp$anchor_1961))

  # Exact min_anchor_value boundary: strict ">" excludes anchor == 200.
  diag_200 <- whep::diagnose_meat_nes_backcast(prod, min_anchor_value = 200)
  testthat::expect_false(
    diag_200$moratorium_collapse_flag[diag_200$polity_code == "JPN-1952-2025"]
  )

  # Summary attribute conserves all component totals identically.
  sm <- attr(diag, "summary")
  testthat::expect_identical(sm$n_polities, nrow(diag))
  testthat::expect_identical(sm$n_flagged, sum(diag$moratorium_collapse_flag))
  testthat::expect_equal(
    sm$total_pre_1961_backcast_mass,
    sum(diag$pre_1961_backcast_mass),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sm$flagged_pre_1961_backcast_mass,
    sum(diag$pre_1961_backcast_mass[diag$moratorium_collapse_flag]),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sm$total_anchor_1961,
    sum(diag$anchor_1961, na.rm = TRUE),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sm$flagged_anchor_1961,
    sum(diag$anchor_1961[diag$moratorium_collapse_flag], na.rm = TRUE),
    tolerance = 1e-12
  )

  # Single non-tonnes unit and all-NA unit accepted; DT input stays immutable.
  dt_t <- data.table::as.data.table(dplyr::mutate(prod, unit = "t"))
  dt_orig <- data.table::copy(dt_t)
  diag_dt <- whep::diagnose_meat_nes_backcast(dt_t)
  testthat::expect_s3_class(diag_dt, "tbl_df")
  testthat::expect_null(attr(diag_dt, ".internal.selfref"))
  testthat::expect_identical(dt_t, dt_orig)
  testthat::expect_equal(diag_dt$anchor_1961, diag$anchor_1961)

  na_unit <- tibble::tibble(
    year = c(1961L, 1987L),
    polity_code = "JPN-1952-2025",
    item_prod_code = 1166L,
    unit = c(NA_character_, NA_character_),
    value = c(100, 10)
  )
  testthat::expect_true(
    whep::diagnose_meat_nes_backcast(na_unit)$moratorium_collapse_flag
  )

  # Additional argument and blank-polity guards.
  testthat::expect_error(
    whep::diagnose_meat_nes_backcast(dplyr::mutate(na_unit, polity_code = "")),
    class = "whep_invalid_polity_key"
  )
  testthat::expect_error(
    whep::diagnose_meat_nes_backcast(prod, item_code = 1166.5),
    class = "whep_error_meat_nes_diag_input"
  )
  testthat::expect_error(
    whep::diagnose_meat_nes_backcast(prod, item_code = c(1166L, 1176L)),
    class = "whep_error_meat_nes_diag_input"
  )
  testthat::expect_error(
    whep::diagnose_meat_nes_backcast(prod, collapse_ratio_threshold = 1.1),
    class = "whep_error_meat_nes_diag_input"
  )
  testthat::expect_error(
    whep::diagnose_meat_nes_backcast(prod, min_anchor_value = Inf),
    class = "whep_error_meat_nes_diag_input"
  )
})

testthat::test_that(".read_backcast_covariates and .build_backcast_pop_wide work offline with mocked reader and weighted GDPpc", {
  pop_ok <- tibble::tribble(
    ~Year, ~area_code, ~pop,  ~GDPpc,
    1950L, "CZE",      9000,  3000,
    1950L, "SVK",      3000,  NA_real_,
    1950L, "ESP",      28000, 2000,
    1950L, "BAD",      0,     5000,
    1950L, "",         1000,  5000
  )
  land_static <- tibble::tribble(
    ~iso3c, ~area_code, ~polity_code,
    "CZE",  167L,       "CZE-1993-2025",
    "SVK",  199L,       "SVK-1993-2025"
  )

  # Mock .read_input to cover success, 0-row, NULL, and error fallback offline.
  mode_env <- new.env(parent = emptyenv())
  mode_env$mode <- "ok"
  testthat::local_mocked_bindings(
    .read_input = function(name, years = NULL, year_col = NULL) {
      if (identical(mode_env$mode, "ok")) {
        return(pop_ok)
      }
      if (identical(mode_env$mode, "empty")) {
        return(pop_ok[0L, ])
      }
      if (identical(mode_env$mode, "null")) {
        return(NULL)
      }
      stop("offline reader unavailable")
    },
    .package = "whep"
  )

  pw_ok <- whep:::.read_backcast_covariates(
    years = 1950L,
    land_areas = land_static,
    federation_land = "successor_union"
  )
  testthat::expect_true(data.table::is.data.table(pw_ok))
  csk <- pw_ok[pw_ok$area_code == 51L & pw_ok$year == 1950L, ]
  testthat::expect_equal(csk$pop, 12000, tolerance = 1e-12)
  # Only CZE has finite positive GDPpc, so weighted GDPpc is NOT diluted by SVK.
  testthat::expect_equal(csk$gdppc, 3000, tolerance = 1e-12)

  # federation_land = "none" does not synthesize CSK when native row is absent.
  pw_none <- whep:::.build_backcast_pop_wide(
    pop_ok,
    land_areas = land_static,
    federation_land = "none"
  )
  testthat::expect_false(51L %in% pw_none$area_code)

  mode_env$mode <- "empty"
  testthat::expect_null(whep:::.read_backcast_covariates(1950L))
  mode_env$mode <- "null"
  testthat::expect_null(whep:::.read_backcast_covariates(1950L))
  mode_env$mode <- "err"
  testthat::expect_null(whep:::.read_backcast_covariates(1950L))

  # Missing required columns or all non-positive pop returns NULL; missing GDPpc works.
  testthat::expect_null(
    whep:::.build_backcast_pop_wide(dplyr::select(pop_ok, -"pop"))
  )
  testthat::expect_null(
    whep:::.build_backcast_pop_wide(dplyr::mutate(pop_ok, pop = 0))
  )
  pw_nogdp <- whep:::.build_backcast_pop_wide(dplyr::select(pop_ok, -"GDPpc"))
  testthat::expect_true(all(is.na(pw_nogdp$gdppc)))
  testthat::expect_true(all(pw_nogdp$pop > 0))
})

testthat::test_that(".bc_group_id, .bc_has_both_masks, .bc_typed_match, .theil_sen_slope, and .yield_flag_lookup satisfy edge invariants", {
  # Group id assignment and dual-mask series eligibility.
  dt0 <- data.table::data.table(a = character(), b = integer())
  testthat::expect_identical(whep:::.bc_group_id(dt0, c("a", "b")), integer(0L))
  testthat::expect_identical(
    whep:::.bc_has_both_masks(integer(0L), 0L, logical(0L), logical(0L)),
    logical(0L)
  )
  gdt <- data.table::data.table(
    a = c("x", "x", "y", "y", NA_character_, NA_character_),
    b = c(1L, 1L, 1L, 1L, 1L, 1L)
  )
  gid <- whep:::.bc_group_id(gdt, c("a", "b"))
  testthat::expect_equal(length(unique(gid)), 3L)
  testthat::expect_identical(gid[5L], gid[6L])
  both <- whep:::.bc_has_both_masks(
    gid,
    max(gid),
    c(TRUE, FALSE, TRUE, FALSE, FALSE, FALSE),
    c(FALSE, TRUE, FALSE, FALSE, TRUE, FALSE)
  )
  testthat::expect_identical(both, c(TRUE, TRUE, FALSE, FALSE, FALSE, FALSE))

  # .bc_typed_match across factor/character, int/double, logical-NA, and 0-row
  lhs <- data.table::data.table(
    k1 = factor(c("a", "b", NA)),
    k2 = c(1L, 2L, 3L)
  )
  rhs <- data.table::data.table(
    k1 = c("b", "a", "a", NA),
    k2 = c(2.0, 1.0, 1.0, 3.0)
  )
  lhs_orig <- data.table::copy(lhs)
  rhs_orig <- data.table::copy(rhs)
  testthat::expect_identical(
    whep:::.bc_typed_match(lhs, rhs, c("k1", "k2")),
    c(2L, 1L, 4L)
  )
  testthat::expect_identical(lhs, lhs_orig)
  testthat::expect_identical(rhs, rhs_orig)
  testthat::expect_identical(
    whep:::.bc_typed_match(lhs[0L], rhs, c("k1", "k2")),
    integer(0L)
  )
  testthat::expect_identical(
    whep:::.bc_typed_match(lhs, rhs[0L], c("k1", "k2")),
    rep(NA_integer_, 3L)
  )

  # .theil_sen_slope exact linear recovery with outlier and degenerate inputs
  testthat::expect_equal(whep:::.theil_sen_slope(numeric(), numeric()), 0)
  testthat::expect_equal(whep:::.theil_sen_slope(1961, 10), 0)
  testthat::expect_equal(
    whep:::.theil_sen_slope(c(1961, 1961, 1961), c(1, 2, 3)),
    0
  )
  xs <- c(1961, 1962, 1963, 1964, 1965)
  ys <- 10 + 2.5 * (xs - 1961)
  ys[3L] <- 1000
  testthat::expect_equal(
    whep:::.theil_sen_slope(xs, ys),
    2.5,
    tolerance = 1e-12
  )

  # .yield_flag_lookup: unanimous flags kept, conflicting flags dropped, "t" & "tonnes" matched
  testthat::expect_null(
    whep:::.yield_flag_lookup(tibble::tibble(year = 2010L, unit = "tonnes"))
  )
  yf_in <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~fao_flag,
    2010L, "ESP-1800-2025", "15",            "tonnes", "A",
    2010L, "ESP-1800-2025", "15",            "t",      "A",
    2011L, "ESP-1800-2025", "15",            "tonnes", "A",
    2011L, "ESP-1800-2025", "15",            "tonnes", "I",
    2012L, "ESP-1800-2025", "15",            "ha",     "A"
  )
  yf <- whep:::.yield_flag_lookup(yf_in)
  testthat::expect_equal(nrow(yf), 1L)
  testthat::expect_identical(yf$year, 2010L)
  testthat::expect_identical(yf$fao_flag, "A")
})

testthat::test_that(".compute_robust_anchor_sd fast paths match scalar formula bit-for-bit and guard edges", {
  scalar_ref <- function(yrs, vals, pxs, beta, base_sd) {
    z <- log(vals) - beta * log(pxs)
    sl <- whep:::.theil_sen_slope(yrs[-1L], z[-1L])
    sl_cap <- max(-0.15, min(0.15, sl))
    z_tr <- stats::median(z[-1L] - sl_cap * (yrs[-1L] - yrs[1L]))
    z_lv <- stats::median(z[-1L])
    dev <- min(abs(z[1L] - z_tr), abs(z[1L] - z_lv))
    res <- z[-1L] - (z_tr + sl_cap * (yrs[-1L] - yrs[1L]))
    sc <- max(0.025, 1.4826 * stats::median(abs(res)))
    if (is.finite(dev) && dev > max(0.08, 3.0 * sc)) {
      sqrt(base_sd^2 + (2.0 * dev)^2)
    } else {
      base_sd
    }
  }

  # 4-year fast path (g4) and 5-year fast path (g5) vs scalar reference.
  dt_both <- data.table::data.table(
    polity_code = c(rep("ESP-1800-2025", 4L), rep("FRA-1800-2025", 5L)),
    item_prod_code = "15",
    year = c(c(1961L, 1962L, 1964L, 1965L), 1961L:1965L),
    value = c(c(450, 100, 108, 114), c(35, 100, 103, 99, 104)),
    ..proxy = c(c(10, 10, 10.5, 11), c(20, 20, 20.5, 20.2, 21)),
    ..proxy_beta = c(rep(1.0, 4L), rep(0.5, 5L)),
    fao_flag = c(rep("A", 4L), c("UNKNOWN_FLAG", rep("A", 4L)))
  )
  got <- whep:::.compute_robust_anchor_sd(
    dt_both,
    group_cols = c("polity_code", "item_prod_code"),
    value_col = "value",
    proxy_col = "..proxy",
    beta_col = "..proxy_beta",
    flag_col = "fao_flag"
  )
  ref4 <- scalar_ref(
    c(1961L, 1962L, 1964L, 1965L),
    c(450, 100, 108, 114),
    c(10, 10, 10.5, 11),
    1.0,
    0.03
  )
  ref5 <- scalar_ref(
    1961L:1965L,
    c(35, 100, 103, 99, 104),
    c(20, 20, 20.5, 20.2, 21),
    0.5,
    0.20
  )
  testthat::expect_equal(got[1L], ref4, tolerance = 1e-14)
  testthat::expect_equal(got[5L], ref5, tolerance = 1e-14)
  testthat::expect_equal(got[c(2L:4L, 6L:9L)], rep(0.03, 7L), tolerance = 1e-14)

  # < 4 observations in window, non-finite beta, and flag_col = NULL stay at baseline.
  dt_small <- data.table::data.table(
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    year = c(1961L, 1962L, 1963L),
    value = c(900, 100, 100),
    ..proxy = c(10, 10, 10),
    ..proxy_beta = c(NA_real_, Inf, 1.0)
  )
  got_s <- whep:::.compute_robust_anchor_sd(
    dt_small,
    group_cols = c("polity_code", "item_prod_code"),
    value_col = "value",
    proxy_col = "..proxy",
    beta_col = "..proxy_beta",
    flag_col = NULL
  )
  testthat::expect_equal(got_s, rep(0.03, 3L), tolerance = 1e-14)
})

testthat::test_that(".assign_ssm_backcast_proxies and .fill_pre_faostat_ssm cover all routing branches and edges", {
  # Variable .land_label, livestock tonnes with/without yield_px, t_LU pop fallback,
  # granivore agriland fallback, grazer pop-only fallback.
  panel <- data.table::data.table(
    year = rep(c(1959L, 1961L), 6L),
    polity_code = rep(
      c("P1", "P2", "P3", "P4", "P5", "P6"),
      each = 2L
    ),
    item_prod = c(
      "Wheat",
      "Wheat",
      "Pigs",
      "Pigs",
      "Cattle",
      "Cattle",
      "Meat of cattle",
      "Meat of cattle",
      "Meat of cattle",
      "Meat of cattle",
      "Meat of cattle",
      "Meat of cattle"
    ),
    item_prod_code = c(
      15,
      15,
      1034,
      1034,
      866,
      866,
      867,
      867,
      867,
      867,
      867,
      867
    ),
    item_cbs = "X",
    item_cbs_code = 1L,
    land_use = c("Cropland", "Cropland", rep("Pasture", 10L)),
    live_anim = c(NA, NA, "Pigs", "Pigs", rep("Cattle", 8L)),
    live_anim_code = c(NA, NA, 1034, 1034, rep(866, 8L)),
    unit = c(
      "ha",
      "ha",
      "heads",
      "heads",
      "heads",
      "heads",
      "tonnes",
      "tonnes",
      "t_LU",
      "t_LU",
      "tonnes",
      "tonnes"
    ),
    Cropland = c(10, 20, rep(NA_real_, 10L)),
    agriland = c(10, 20, 30, 40, NA, NA, 50, 60, NA, NA, 70, 80),
    pop = c(NA, NA, NA, NA, 100, 120, 200, 250, 300, 350, NA, NA),
    gdppc = c(rep(NA_real_, 6L), 1000, 1200, NA, NA, NA, NA),
    .land_label = c("LUH2", "LUH2", rep("LUH2_polity", 10L))
  )
  fill_cols <- c(
    "polity_code",
    "item_prod",
    "item_prod_code",
    "item_cbs",
    "item_cbs_code",
    "land_use",
    "unit"
  )
  assigned <- whep:::.assign_ssm_backcast_proxies(
    panel,
    fill_cols = fill_cols,
    livestock_units = c("t_head", "t_LU"),
    land_label = "LUH2"
  )

  # P1 crop -> LUH2_SSM_cropland; P2 granivore no pop -> LUH2_polity_SSM_agriland
  testthat::expect_identical(assigned$..ssm_source[1L], "LUH2_SSM_cropland")
  testthat::expect_identical(
    assigned$..ssm_source[3L],
    "LUH2_polity_SSM_agriland"
  )
  # P3 grazer no agriland -> SSM_pop
  testthat::expect_identical(assigned$..ssm_source[5L], "SSM_pop")
  # P4 livestock tonnes with agriland + pop + gdppc -> sqrt(agri*pop) * gdppc^0.25
  testthat::expect_equal(
    assigned$..proxy[7L],
    sqrt(50 * 200) * (1000^0.25),
    tolerance = 1e-12
  )
  # P5 livestock yield (t_LU) without gdppc -> SSM_pop_yield with beta = 0.25
  testthat::expect_identical(assigned$..ssm_source[9L], "SSM_pop_yield")
  testthat::expect_equal(assigned$..proxy_beta[9L], 0.25, tolerance = 1e-12)
  # P6 livestock tonnes without yield_px -> pure stock_px (agriland)
  testthat::expect_equal(assigned$..proxy[11L], 70, tolerance = 1e-12)

  # 0-row panel returns 0 rows cleanly.
  empty_asg <- whep:::.assign_ssm_backcast_proxies(
    panel[0L],
    fill_cols = fill_cols,
    livestock_units = c("t_head", "t_LU"),
    land_label = "LUH2"
  )
  testthat::expect_equal(nrow(empty_asg), 0L)

  # .fill_pre_faostat_ssm edges: 0-row, post-1961-only, all-NA, historical_ prefix.
  df_base <- tibble::tibble(
    year = 1958L:1962L,
    area = rep("Spain", 5L),
    polity_code = rep("ESP-1800-2025", 5L),
    item_prod = rep("Wheat", 5L),
    item_prod_code = rep("15", 5L),
    item_cbs = rep("Wheat", 5L),
    item_cbs_code = rep(2511L, 5L),
    land_use = rep("Cropland", 5L),
    live_anim = rep(NA_character_, 5L),
    live_anim_code = rep(NA_character_, 5L),
    unit = rep("ha", 5L),
    value = c(NA_real_, 950, NA_real_, 1000, 1020),
    source = c(
      NA_character_,
      "historical_census",
      NA_character_,
      "FAOSTAT_prod",
      "FAOSTAT_prod"
    ),
    fao_flag = c(NA_character_, NA_character_, NA_character_, "A", "A")
  )
  lw <- tibble::tibble(
    year = 1958L:1962L,
    polity_code = rep("ESP-1800-2025", 5L),
    Cropland = c(920, 950, 975, 1000, 1020),
    agriland = c(1420, 1450, 1475, 1500, 1520)
  )

  # 0-row and post-1961-only short circuits
  out0 <- whep:::.fill_pre_faostat_ssm(df_base[0L, ], lw[0L, ])
  testthat::expect_equal(nrow(out0), 0L)
  testthat::expect_true(".backcast_sd_log" %in% names(out0))

  out_post <- whep:::.fill_pre_faostat_ssm(df_base[df_base$year > 1961L, ], lw)
  testthat::expect_equal(nrow(out_post), 1L)
  testthat::expect_true(is.na(out_post$.backcast_sd_log))

  # All-NA series stays NA without error
  out_na <- whep:::.fill_pre_faostat_ssm(
    dplyr::mutate(df_base, value = NA_real_, source = NA_character_),
    lw
  )
  testthat::expect_true(all(is.na(out_na$value)))

  # historical_ anchor keeps observed 1959 value/source and prefixes imputed rows
  out_hist <- whep:::.fill_pre_faostat_ssm(df_base, lw)
  r59 <- out_hist[out_hist$year == 1959L, ]
  r58 <- out_hist[out_hist$year == 1958L, ]
  testthat::expect_equal(r59$value, 950, tolerance = 1e-12)
  testthat::expect_identical(r59$source, "historical_census")
  testthat::expect_true(is.na(r59$.backcast_sd_log))
  testthat::expect_identical(r58$source, "historical_LUH2_SSM_cropland")
  testthat::expect_true(
    is.finite(r58$.backcast_sd_log) && r58$.backcast_sd_log > 0
  )
})

testthat::test_that(".backcast_crop_yields_ssm, .production_uncertainty_lookup, and .finalise_prod_uncertainty satisfy math invariants", {
  # .backcast_crop_yields_ssm: 0-row, no yield column (pop^0.50), double year, caller DT immutability
  wide_no_y <- data.table::data.table(
    year = as.double(1959:1963),
    area = rep("Spain", 5L),
    polity_code = rep("ESP-1800-2025", 5L),
    item_prod = rep("Wheat", 5L),
    item_prod_code = rep("15", 5L),
    ha = rep(1000, 5L),
    tonnes = c(NA_real_, NA_real_, 2000, 2100, 2200),
    t_ha = c(NA_real_, NA_real_, 2.0, 2.1, 2.2)
  )
  wide_orig <- data.table::copy(wide_no_y)
  pw <- tibble::tibble(
    year = 1959L:1963L,
    polity_code = rep("ESP-1800-2025", 5L),
    pop = c(90, 95, 100, 105, 110),
    gdppc = rep(1000, 5L)
  )
  cy0 <- whep:::.backcast_crop_yields_ssm(wide_no_y[0L], pop_wide = pw)
  testthat::expect_equal(nrow(cy0), 0L)
  testthat::expect_true(".sd_log_t_ha" %in% names(cy0))

  cy_pop <- whep:::.backcast_crop_yields_ssm(wide_no_y, pop_wide = pw)
  testthat::expect_identical(wide_no_y, wide_orig)
  testthat::expect_true(all(
    is.finite(cy_pop$t_ha[cy_pop$year < 1961]) &
      cy_pop$t_ha[cy_pop$year < 1961] > 0
  ))
  testthat::expect_true(all(
    is.finite(cy_pop$.sd_log_t_ha[cy_pop$year < 1961])
  ))

  # .production_uncertainty_lookup: missing col -> empty DT; missing ha sd falls back to sd_y
  no_sd <- tibble::tibble(year = 1959L, polity_code = "ESP-1800-2025")
  testthat::expect_equal(nrow(whep:::.production_uncertainty_lookup(no_sd)), 0L)

  prod_na_sd <- tibble::tibble(
    year = 1959L,
    area = "Spain",
    polity_code = "ESP-1800-2025",
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat",
    item_cbs_code = 2511L,
    live_anim = NA_character_,
    live_anim_code = NA_character_,
    unit = "ha",
    .backcast_sd_log = NA_real_
  )
  wide_y <- tibble::tibble(
    year = 1959L,
    area = "Spain",
    polity_code = "ESP-1800-2025",
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat",
    item_cbs_code = 2511L,
    live_anim = NA_character_,
    live_anim_code = NA_character_,
    ha = 1000,
    tonnes = 2000,
    .sd_log_t_ha = 0.22
  )
  ul_y <- whep:::.production_uncertainty_lookup(prod_na_sd, wide_y)
  testthat::expect_equal(
    ul_y$.sd_log[ul_y$unit == "tonnes"],
    0.22,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    ul_y$.sd_log[ul_y$unit == "t_ha"],
    0.22,
    tolerance = 1e-12
  )

  # .finalise_prod_uncertainty: exact log-normal symmetry, level monotonicity, status map, and edges
  fin_in <- tibble::tribble(
    ~year, ~polity_code,    ~unit,    ~value,    ~source,             ~fao_flag, ~.backcast_sd_log,
    2000L, "ESP-1800-2025", "tonnes", 100,       "FAOSTAT_prod",      "A",       NA_real_,
    2001L, "ESP-1800-2025", "tonnes", 100,       "historical_census", NA_character_, NA_real_,
    2002L, "ESP-1800-2025", "tonnes", 100,       "LUH2_grassland",    NA_character_, NA_real_,
    2003L, "ESP-1800-2025", "tonnes", 100,       "Estimated",         NA_character_, 0.20,
    2004L, "ESP-1800-2025", "t_ha",   2.5,       "EuropeAgriDB",      NA_character_, NA_real_,
    2005L, "ESP-1800-2025", "tonnes", 0,         "FAOSTAT_prod",      "A",       NA_real_,
    2006L, "ESP-1800-2025", "tonnes", -10,       "FAOSTAT_prod",      "A",       NA_real_,
    2007L, "ESP-1800-2025", "tonnes", Inf,       "FAOSTAT_prod",      "A",       NA_real_,
    2008L, "ESP-1800-2025", "tonnes", NaN,       "FAOSTAT_prod",      "A",       NA_real_,
    2009L, "ESP-1800-2025", "tonnes", NA_real_,  "FAOSTAT_prod",      "A",       NA_real_
  )
  f50 <- whep:::.finalise_prod_uncertainty(fin_in, level = 0.50)
  f90 <- whep:::.finalise_prod_uncertainty(fin_in, level = 0.90)
  f95 <- whep:::.finalise_prod_uncertainty(fin_in, level = 0.95)

  testthat::expect_false(".backcast_sd_log" %in% names(f90))
  testthat::expect_identical(
    f90$imputation_status[1L:5L],
    c("observed", "observed", "derived", "imputed", "derived")
  )
  # Observed without fao_flag defaults to 0.15 SD.
  testthat::expect_equal(f90$value_sd_log[2L], 0.15, tolerance = 1e-12)
  # Geometric mean exactness & exact z-score inversion on positive finite rows.
  z90 <- stats::qnorm(0.95)
  pos_i <- c(1L, 2L, 4L)
  testthat::expect_equal(
    sqrt(f90$value_lower[pos_i] * f90$value_upper[pos_i]),
    f90$value[pos_i],
    tolerance = 1e-12
  )
  testthat::expect_equal(
    log(f90$value_upper[pos_i] / f90$value_lower[pos_i]) / (2 * z90),
    f90$value_sd_log[pos_i],
    tolerance = 1e-12
  )
  # Width monotonicity in confidence level: 50% < 90% < 95%.
  w50 <- f50$value_upper[pos_i] - f50$value_lower[pos_i]
  w90 <- f90$value_upper[pos_i] - f90$value_lower[pos_i]
  w95 <- f95$value_upper[pos_i] - f95$value_lower[pos_i]
  testthat::expect_true(all(w50 < w90 & w90 < w95))

  # Zero -> (0, 0, 0); negative / Inf / NaN / NA -> NA bounds.
  testthat::expect_equal(f90$value_sd_log[6L], 0)
  testthat::expect_equal(f90$value_lower[6L], 0)
  testthat::expect_equal(f90$value_upper[6L], 0)
  testthat::expect_true(all(is.na(f90$value_lower[7L:10L])))
  testthat::expect_true(all(is.na(f90$value_upper[7L:10L])))
})

testthat::test_that(".prod_gapfill_panel_dt and .merge_post1961_uncertainty cover peer/proxy/unit edges", {
  # Invalid gapfill_method aborts cleanly.
  testthat::expect_error(
    whep:::.prod_gapfill_panel_dt(
      data.table::data.table(
        year = 2010L,
        polity_code = "ESP-1800-2025",
        item_prod_code = "15",
        value = 10
      ),
      value_col = "value",
      by_cols = c("polity_code", "item_prod_code"),
      item_col = "item_prod_code",
      gapfill_method = "bogus"
    ),
    class = "rlang_error"
  )

  # ssm_proxy with valid positive proxy_col uses SSM_proxy and preserves caller DT.
  px_dt <- data.table::data.table(
    year = 2010L:2015L,
    polity_code = rep("ZZZ-9999-9999", 6L),
    item_prod_code = rep("15", 6L),
    value = c(100, 110, NA_real_, 130, 140, 150),
    px = c(10, 11, 12, 13, 14, 15)
  )
  px_orig <- data.table::copy(px_dt)
  res_px <- whep:::.prod_gapfill_panel_dt(
    px_dt,
    value_col = "value",
    by_cols = c("polity_code", "item_prod_code"),
    item_col = "item_prod_code",
    gapfill_method = "ssm_proxy",
    proxy_col = "px"
  )
  testthat::expect_identical(px_dt, px_orig)
  testthat::expect_identical(res_px$source_value[3L], "SSM_proxy")
  testthat::expect_equal(res_px$value[3L], 120, tolerance = 2)
  testthat::expect_equal(
    res_px$value[-3L],
    px_orig$value[-3L],
    tolerance = 1e-12
  )

  # ssm_peer includes complete regional peer (PRT) while keeping PRT unchanged.
  peer_dt <- data.table::data.table(
    year = rep(2010L:2014L, 2L),
    polity_code = rep(c("ESP-1800-2025", "PRT-1975-2025"), each = 5L),
    item_prod_code = rep("15", 10L),
    value = c(100, NA_real_, 140, 160, 180, 50, 60, 70, 80, 90)
  )
  res_peer <- whep:::.prod_gapfill_panel_dt(
    peer_dt,
    value_col = "value",
    by_cols = c("polity_code", "item_prod_code"),
    item_col = "item_prod_code",
    gapfill_method = "ssm_peer"
  )
  prt_rows <- res_peer[res_peer$polity_code == "PRT-1975-2025", ]
  testthat::expect_equal(
    prt_rows$value,
    c(50, 60, 70, 80, 90),
    tolerance = 1e-12
  )
  testthat::expect_identical(prt_rows$source_value, rep("Original", 5L))
  testthat::expect_true(all(is.na(prt_rows$.backcast_sd_log)))
  testthat::expect_identical(res_peer$source_value[2L], "SSM_peer")
  testthat::expect_true(res_peer$value[2L] > 100 && res_peer$value[2L] < 140)

  # .merge_post1961_uncertainty: "t" -> "tonnes", yield_all -> tonnes/ha propagation,
  # t_head does NOT propagate to ha, and pre-existing .backcast_sd_log is never overwritten.
  pl <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~source,        ~.backcast_sd_log,
    2015L, "ESP-1800-2025", "15",            "tonnes", "Estimated",    NA_real_,
    2015L, "ESP-1800-2025", "56",            "tonnes", "Estimated",    0.50,
    2015L, "ESP-1800-2025", "44",            "ha",     "Estimated",    NA_real_,
    2015L, "ESP-1800-2025", "867",           "ha",     "Estimated",    NA_real_,
    2015L, "ESP-1800-2025", "27",            "tonnes", "Estimated",    NA_real_
  )
  pr <- tibble::tibble(
    year = c(2015L, 2015L),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_prod_code = c("15", "56"),
    unit = c("t", "t"),
    .backcast_sd_log = c(0.14, 0.99)
  )
  ya <- tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~t,       ~fu,      ~.backcast_sd_log,
    2015L, "ESP-1800-2025", "27",            "t_ha",   NA_real_, 1000,     0.21,
    2015L, "ESP-1800-2025", "44",            "t_ha",   2000,     NA_real_, 0.17,
    2015L, "ESP-1800-2025", "867",           "t_head", 2000,     NA_real_, 0.33
  )
  m <- whep:::.merge_post1961_uncertainty(pl, pr, ya)
  testthat::expect_equal(m$.backcast_sd_log[m$item_prod_code == "15"], 0.14)
  # Pre-existing 0.50 on item 56 is preserved untouched.
  testthat::expect_equal(m$.backcast_sd_log[m$item_prod_code == "56"], 0.50)
  # yield_all is.na(t) & !is.na(fu) -> tonnes (item 27); t_ha & is.na(fu) & !is.na(t) -> ha (item 44).
  testthat::expect_equal(m$.backcast_sd_log[m$item_prod_code == "27"], 0.21)
  testthat::expect_equal(m$.backcast_sd_log[m$item_prod_code == "44"], 0.17)
  # t_head does NOT propagate to ha (item 867).
  testthat::expect_true(is.na(m$.backcast_sd_log[m$item_prod_code == "867"]))

  # NULL inputs leave prod_long unchanged.
  m_null <- whep:::.merge_post1961_uncertainty(pl, NULL, NULL)
  testthat::expect_equal(m_null$.backcast_sd_log, pl$.backcast_sd_log)
})

testthat::test_that("production_backcast regression guards: 0-row finalise, level validation, meat_nes provenance & overflow", {
  mk_r <- function(df) {
    whep::whep_carry_access(df, tibble::tibble(data_access = "restricted"))
  }

  # Bug 1: .finalise_prod_uncertainty() on 0-row inputs (public, restricted tbl, restricted DT).
  empty_in <- tibble::tibble(
    year = integer(),
    polity_code = character(),
    unit = character(),
    value = double(),
    source = character(),
    fao_flag = character(),
    .backcast_sd_log = double()
  )
  fin0 <- whep:::.finalise_prod_uncertainty(empty_in)
  testthat::expect_s3_class(fin0, "tbl_df")
  testthat::expect_equal(nrow(fin0), 0L)
  testthat::expect_false(".backcast_sd_log" %in% names(fin0))
  testthat::expect_identical(typeof(fin0$imputation_status), "character")
  testthat::expect_identical(typeof(fin0$value_sd_log), "double")
  testthat::expect_identical(typeof(fin0$value_lower), "double")
  testthat::expect_identical(typeof(fin0$value_upper), "double")
  testthat::expect_null(attr(fin0, ".internal.selfref"))

  fin0_r <- whep:::.finalise_prod_uncertainty(mk_r(empty_in))
  testthat::expect_equal(nrow(fin0_r), 0L)
  testthat::expect_identical(whep::whep_data_access(fin0_r), "restricted")
  testthat::expect_s3_class(fin0_r, "whep_restricted_tbl")

  dt0_r <- whep::whep_carry_access(
    data.table::as.data.table(empty_in),
    mk_r(empty_in)
  )
  fin0_dt_r <- whep:::.finalise_prod_uncertainty(dt0_r)
  testthat::expect_equal(nrow(fin0_dt_r), 0L)
  testthat::expect_identical(whep::whep_data_access(fin0_dt_r), "restricted")
  testthat::expect_s3_class(fin0_dt_r, "whep_restricted_tbl")
  testthat::expect_null(attr(fin0_dt_r, ".internal.selfref"))

  # Bug 7: .finalise_prod_uncertainty() validates level strictly in (0, 1).
  fin_one <- tibble::tibble(
    year = 2000L,
    polity_code = "ESP-1800-2025",
    unit = "tonnes",
    value = 100,
    source = "FAOSTAT_prod",
    fao_flag = "A"
  )
  for (bad_lvl in list(
    0,
    1,
    -0.1,
    1.5,
    NA_real_,
    NaN,
    Inf,
    "0.9",
    c(0.5, 0.9)
  )) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep:::.finalise_prod_uncertainty(fin_one, level = bad_lvl),
        class = "whep_error_invalid_argument"
      )
    )
  }

  # Bug 2: diagnose_meat_nes_backcast() preserves restricted provenance on non-empty & empty returns.
  prod_r <- mk_r(tibble::tribble(
    ~year, ~polity_code,    ~item_prod_code, ~unit,    ~value, ~source,
    1960L, "JPN-1952-2025", 1166L,           "tonnes", 170,    "LUH2_agriland",
    1961L, "JPN-1952-2025", 1166L,           "tonnes", 180,    "FAOSTAT_prod",
    1990L, "JPN-1952-2025", 1166L,           "tonnes", 5,      "FAOSTAT_prod"
  ))
  diag_r <- whep::diagnose_meat_nes_backcast(prod_r)
  testthat::expect_identical(whep::whep_data_access(diag_r), "restricted")
  testthat::expect_s3_class(diag_r, "whep_restricted_tbl")
  testthat::expect_identical(attr(diag_r, "summary")$n_polities, 1L)

  diag_empty_item <- whep::diagnose_meat_nes_backcast(prod_r, item_code = 9999L)
  testthat::expect_equal(nrow(diag_empty_item), 0L)
  testthat::expect_identical(
    whep::whep_data_access(diag_empty_item),
    "restricted"
  )
  testthat::expect_s3_class(diag_empty_item, "whep_restricted_tbl")

  diag_empty_in <- whep::diagnose_meat_nes_backcast(prod_r[0L, ])
  testthat::expect_equal(nrow(diag_empty_in), 0L)
  testthat::expect_identical(
    whep::whep_data_access(diag_empty_in),
    "restricted"
  )
  testthat::expect_s3_class(diag_empty_in, "whep_restricted_tbl")

  # Bug 3: .validate_meat_nes_diag() rejects integer-overflow item_code cleanly without warnings.
  for (bad_ic in list(1e12, -1e12, 2147483648, -2147483648)) {
    testthat::expect_no_warning(
      testthat::expect_error(
        whep::diagnose_meat_nes_backcast(prod_r, item_code = bad_ic),
        class = "whep_error_meat_nes_diag_input"
      )
    )
  }
})

testthat::test_that("production_backcast regression guards: theil_sen ordering, dup flag_lookup, and helper restricted provenance", {
  # Bug 5: .theil_sen_slope() is invariant to x ordering (descending & permuted) and skips NA x.
  xs <- c(1961, 1962, 1963, 1964, 1965)
  ys <- 10 + 2.5 * (xs - 1961)
  ys[3L] <- 1000
  testthat::expect_equal(
    whep:::.theil_sen_slope(rev(xs), rev(ys)),
    2.5,
    tolerance = 1e-12
  )
  perm <- c(4L, 1L, 5L, 2L, 3L)
  testthat::expect_equal(
    whep:::.theil_sen_slope(xs[perm], ys[perm]),
    2.5,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    whep:::.theil_sen_slope(c(1963, NA_real_, 1961), c(15, 99, 10)),
    2.5,
    tolerance = 1e-12
  )

  # Bug 4: .backcast_crop_yields_ssm() handles duplicate flag_lookup keys without crashing.
  wide_base <- tibble::tibble(
    year = 1959L:1965L,
    area = rep("Spain", 7L),
    polity_code = rep("ESP-1800-2025", 7L),
    item_prod = rep("Wheat", 7L),
    item_prod_code = rep("15", 7L),
    ha = rep(1000, 7L),
    tonnes = c(NA_real_, NA_real_, 2000, 2100, 2200, 2300, 2400),
    t_ha = c(NA_real_, NA_real_, 2.0, 2.1, 2.2, 2.3, 2.4)
  )
  pw_base <- tibble::tibble(
    year = 1959L:1965L,
    polity_code = rep("ESP-1800-2025", 7L),
    pop = c(90, 95, 100, 105, 110, 115, 120),
    gdppc = rep(1000, 7L)
  )
  fl_uniq <- tibble::tibble(
    year = 1961L:1965L,
    polity_code = rep("ESP-1800-2025", 5L),
    item_prod_code = rep("15", 5L),
    fao_flag = rep("A", 5L)
  )
  fl_dup_same <- dplyr::bind_rows(fl_uniq, fl_uniq[1L:2L, ])
  fl_dup_conflict <- dplyr::bind_rows(
    fl_uniq,
    tibble::tibble(
      year = 1961L,
      polity_code = "ESP-1800-2025",
      item_prod_code = "15",
      fao_flag = "I"
    )
  )
  cy_ref <- whep:::.backcast_crop_yields_ssm(
    wide_base,
    pop_wide = pw_base,
    flag_lookup = fl_uniq
  )
  cy_dup <- whep:::.backcast_crop_yields_ssm(
    wide_base,
    pop_wide = pw_base,
    flag_lookup = fl_dup_same
  )
  cy_conf <- whep:::.backcast_crop_yields_ssm(
    wide_base,
    pop_wide = pw_base,
    flag_lookup = fl_dup_conflict
  )
  testthat::expect_equal(cy_dup, cy_ref, tolerance = 1e-12)
  testthat::expect_equal(nrow(cy_conf), nrow(wide_base))
  testthat::expect_true(all(is.finite(cy_conf$t_ha[cy_conf$year < 1961L])))

  # Bug 6: internal backcast & uncertainty helpers preserve restricted provenance & S3 class.
  mk_r <- function(df) {
    whep::whep_carry_access(df, tibble::tibble(data_access = "restricted"))
  }

  # 6a. .build_backcast_pop_wide (restricted pop_raw and restricted land_areas).
  pop_raw <- tibble::tribble(
    ~Year, ~area_code, ~pop,  ~GDPpc,
    1950L, "ESP",      28000, 2000
  )
  la_tbl <- tibble::tribble(
    ~iso3c, ~area_code, ~polity_code,
    "ESP",  203L,       "ESP-1800-2025"
  )
  bp_r1 <- whep:::.build_backcast_pop_wide(mk_r(pop_raw), land_areas = la_tbl)
  bp_r2 <- whep:::.build_backcast_pop_wide(pop_raw, land_areas = mk_r(la_tbl))
  testthat::expect_identical(whep::whep_data_access(bp_r1), "restricted")
  testthat::expect_s3_class(bp_r1, "whep_restricted_dt")
  testthat::expect_identical(whep::whep_data_access(bp_r2), "restricted")
  testthat::expect_s3_class(bp_r2, "whep_restricted_dt")

  # 6b. .fill_pre_faostat_ssm (restricted df, restricted land_wide, restricted pop_wide, early return).
  df_ssm <- tibble::tibble(
    year = 1959L:1962L,
    area = rep("Spain", 4L),
    polity_code = rep("ESP-1800-2025", 4L),
    item_prod = rep("Wheat", 4L),
    item_prod_code = rep("15", 4L),
    item_cbs = rep("Wheat", 4L),
    item_cbs_code = rep(2511L, 4L),
    land_use = rep("Cropland", 4L),
    live_anim = rep(NA_character_, 4L),
    live_anim_code = rep(NA_character_, 4L),
    unit = rep("ha", 4L),
    value = c(NA_real_, NA_real_, 1000, 1020),
    source = c(NA_character_, NA_character_, "FAOSTAT_prod", "FAOSTAT_prod"),
    fao_flag = c(NA_character_, NA_character_, "A", "A")
  )
  lw_ssm <- tibble::tibble(
    year = 1959L:1962L,
    polity_code = rep("ESP-1800-2025", 4L),
    Cropland = c(950, 975, 1000, 1020),
    agriland = c(1450, 1475, 1500, 1520)
  )
  f_r1 <- whep:::.fill_pre_faostat_ssm(mk_r(df_ssm), lw_ssm)
  f_r2 <- whep:::.fill_pre_faostat_ssm(df_ssm, mk_r(lw_ssm))
  f_r3 <- whep:::.fill_pre_faostat_ssm(df_ssm, lw_ssm, pop_wide = mk_r(pw_base))
  f_r0 <- whep:::.fill_pre_faostat_ssm(
    mk_r(df_ssm[df_ssm$year > 1961L, ]),
    lw_ssm
  )
  for (obj in list(f_r1, f_r2, f_r3, f_r0)) {
    testthat::expect_identical(whep::whep_data_access(obj), "restricted")
    testthat::expect_s3_class(obj, "whep_restricted_tbl")
  }

  # 6c. .backcast_crop_yields_ssm (restricted wide, pop_wide, flag_lookup, early return).
  cy_r1 <- whep:::.backcast_crop_yields_ssm(mk_r(wide_base), pop_wide = pw_base)
  cy_r2 <- whep:::.backcast_crop_yields_ssm(wide_base, pop_wide = mk_r(pw_base))
  cy_r3 <- whep:::.backcast_crop_yields_ssm(
    wide_base,
    pop_wide = pw_base,
    flag_lookup = mk_r(fl_uniq)
  )
  cy_r0 <- whep:::.backcast_crop_yields_ssm(
    mk_r(wide_base[wide_base$year >= 1961L, ]),
    pop_wide = pw_base
  )
  for (obj in list(cy_r1, cy_r2, cy_r3, cy_r0)) {
    testthat::expect_identical(whep::whep_data_access(obj), "restricted")
    testthat::expect_s3_class(obj, "whep_restricted_tbl")
  }

  # 6d. .production_uncertainty_lookup (restricted prod_long, wide_with_y_sd, early returns).
  pl_sd <- tibble::tibble(
    year = 1959L,
    area = "Spain",
    polity_code = "ESP-1800-2025",
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat",
    item_cbs_code = 2511L,
    live_anim = NA_character_,
    live_anim_code = NA_character_,
    unit = "ha",
    .backcast_sd_log = 0.20
  )
  wy_sd <- tibble::tibble(
    year = 1959L,
    area = "Spain",
    polity_code = "ESP-1800-2025",
    item_prod = "Wheat",
    item_prod_code = "15",
    item_cbs = "Wheat",
    item_cbs_code = 2511L,
    live_anim = NA_character_,
    live_anim_code = NA_character_,
    ha = 1000,
    tonnes = 2000,
    .sd_log_t_ha = 0.15
  )
  ul_r1 <- whep:::.production_uncertainty_lookup(mk_r(pl_sd), wy_sd)
  ul_r2 <- whep:::.production_uncertainty_lookup(pl_sd, mk_r(wy_sd))
  ul_r3 <- whep:::.production_uncertainty_lookup(mk_r(pl_sd), NULL)
  ul_r0 <- whep:::.production_uncertainty_lookup(
    mk_r(dplyr::select(pl_sd, -".backcast_sd_log"))
  )
  for (obj in list(ul_r1, ul_r2, ul_r3, ul_r0)) {
    testthat::expect_identical(whep::whep_data_access(obj), "restricted")
    testthat::expect_s3_class(obj, "whep_restricted_dt")
  }

  # 6e. .attach_production_uncertainty (restricted tibble df, restricted unc_lookup, early return).
  att_df <- tibble::tibble(
    year = c(1959L, 1970L),
    area = c("Spain", "Spain"),
    polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
    item_prod = c("Wheat", "Wheat"),
    item_prod_code = c("15", "15"),
    item_cbs = c("Wheat", "Wheat"),
    item_cbs_code = c(2511L, 2511L),
    live_anim = c(NA_character_, NA_character_),
    live_anim_code = c(NA_character_, NA_character_),
    unit = c("ha", "ha"),
    value = c(1000, 1200)
  )
  ul_pub <- whep:::.production_uncertainty_lookup(pl_sd, NULL)
  at_r1 <- whep:::.attach_production_uncertainty(mk_r(att_df), ul_pub)
  at_r2 <- whep:::.attach_production_uncertainty(att_df, ul_r3)
  at_r0 <- whep:::.attach_production_uncertainty(mk_r(att_df[0L, ]), ul_pub)
  for (obj in list(at_r1, at_r2, at_r0)) {
    testthat::expect_identical(whep::whep_data_access(obj), "restricted")
    testthat::expect_s3_class(obj, "whep_restricted_tbl")
  }

  # 6f. .merge_post1961_uncertainty (restricted prod_long, primary_raw, yield_all, early return).
  m_pl <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    unit = "tonnes",
    source = "Estimated",
    .backcast_sd_log = NA_real_
  )
  m_pr <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    unit = "t",
    .backcast_sd_log = 0.14
  )
  m_ya <- tibble::tibble(
    year = 2015L,
    polity_code = "ESP-1800-2025",
    item_prod_code = "15",
    unit = "t_ha",
    t = NA_real_,
    fu = 1000,
    .backcast_sd_log = 0.21
  )
  mp_r1 <- whep:::.merge_post1961_uncertainty(mk_r(m_pl), m_pr, NULL)
  mp_r2 <- whep:::.merge_post1961_uncertainty(m_pl, mk_r(m_pr), NULL)
  mp_r3 <- whep:::.merge_post1961_uncertainty(m_pl, NULL, mk_r(m_ya))
  mp_r0 <- whep:::.merge_post1961_uncertainty(mk_r(m_pl), NULL, NULL)
  for (obj in list(mp_r1, mp_r2, mp_r3, mp_r0)) {
    testthat::expect_identical(whep::whep_data_access(obj), "restricted")
    testthat::expect_s3_class(obj, "whep_restricted_tbl")
  }
})

testthat::test_that(".finalise_prod_uncertainty marks LUH2_grassland_held as imputed (#2256)", {
  fin_in <- tibble::tribble(
    ~year, ~polity_code,    ~unit,    ~value, ~source,                ~fao_flag,     ~.backcast_sd_log,
    2022L, "ESP-1800-2025", "ha",     100,    "LUH2_grassland",       NA_character_, NA_real_,
    2023L, "ESP-1800-2025", "ha",     100,    "LUH2_grassland_held",  NA_character_, NA_real_,
    1900L, "ESP-1800-2025", "tonnes", 50,     "LUH2_polity_cropland", NA_character_, NA_real_,
    1900L, "ESP-1800-2025", "tonnes", 25,     "LUH2_polity_agriland", NA_character_, NA_real_
  )
  fin_out <- whep:::.finalise_prod_uncertainty(fin_in)
  testthat::expect_identical(
    fin_out$imputation_status,
    c("derived", "imputed", "imputed", "imputed")
  )
})
