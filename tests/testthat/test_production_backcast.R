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
