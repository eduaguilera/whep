# Offline tests for R/carbon_depth_profile.R (eduaguilera/whep#902).

test_that("split_soc_inputs_by_depth conserves carbon mass within 1e-12", {
  inputs <- tibble::tribble(
    ~row_id, ~land_use,   ~c_input_t_ha,
    1L,      "cropland",  2.5,
    2L,      "grassland", 4.0,
    3L,      "natural",   7.3,
    4L,      "urban",     0.0
  )
  shares <- c(
    "0-30 cm" = 1 / 3,
    "30-100 cm" = 1 / 3,
    "100-300 cm" = 1 / 3
  )

  res <- whep::split_soc_inputs_by_depth(inputs, depth_shares = shares)

  expect_s3_class(res, "tbl_df")
  expect_equal(nrow(res), nrow(inputs) * length(shares))
  expect_true(all(res$method_depth_split == "uniform_depth_shares"))

  rebuilt <- res |>
    dplyr::summarise(
      total_horizon = sum(.data$horizon_c_input),
      total_share = sum(.data$depth_share),
      orig_input = dplyr::first(.data$c_input_t_ha),
      .by = "row_id"
    )
  expect_lte(max(abs(rebuilt$total_horizon - rebuilt$orig_input)), 1e-12)
  expect_lte(max(abs(rebuilt$total_share - 1)), 1e-12)
  expect_lte(
    abs(sum(res$horizon_c_input) - sum(inputs$c_input_t_ha)),
    1e-12
  )
})

test_that("split_soc_inputs_by_depth accepts symbolic and quoted input_col", {
  inputs <- tibble::tribble(
    ~land_use,   ~c_input_mgc_ha_yr,
    "cropland",  3.2,
    "grassland", 5.1
  )
  shares <- c("0-30 cm" = 0.42, "30-300 cm" = 0.58)

  res_sym <- whep::split_soc_inputs_by_depth(
    inputs,
    depth_shares = shares,
    input_col = c_input_mgc_ha_yr
  )
  res_chr <- whep::split_soc_inputs_by_depth(
    inputs,
    depth_shares = shares,
    input_col = "c_input_mgc_ha_yr"
  )

  expect_identical(res_sym, res_chr)
  expect_equal(
    res_sym$horizon_c_input,
    c(3.2 * 0.42, 3.2 * 0.58, 5.1 * 0.42, 5.1 * 0.58),
    tolerance = 1e-12
  )
})

test_that("split_soc_inputs_by_depth applies class-specific depth profiles", {
  inputs <- tibble::tribble(
    ~row_id, ~land_use,   ~c_input_t_ha,
    1L,      "cropland",  2.0,
    2L,      "grassland", 4.0,
    3L,      "natural",   6.0
  )
  class_shares <- list(
    cropland = c("0-30 cm" = 0.47, "30-100 cm" = 0.33, "100-300 cm" = 0.20),
    grassland = c("0-30 cm" = 0.45, "30-100 cm" = 0.35, "100-300 cm" = 0.20),
    natural = c("0-30 cm" = 0.44, "30-300 cm" = 0.56)
  )

  res <- whep::split_soc_inputs_by_depth(inputs, depth_shares = class_shares)

  expect_equal(nrow(res), 3L + 3L + 2L)
  expect_true(all(res$method_depth_split == "class_depth_shares"))

  top_rows <- res |>
    dplyr::filter(.data$depth_horizon == "0-30 cm")
  expect_equal(
    top_rows$horizon_c_input,
    c(2.0 * 0.47, 4.0 * 0.45, 6.0 * 0.44),
    tolerance = 1e-12
  )

  totals <- res |>
    dplyr::summarise(
      horizon_sum = sum(.data$horizon_c_input),
      orig = dplyr::first(.data$c_input_t_ha),
      .by = "row_id"
    )
  expect_lte(max(abs(totals$horizon_sum - totals$orig)), 1e-12)

  # Custom land_use_col works symbolically and as a string.
  renamed <- dplyr::rename(inputs, cover_class = "land_use")
  res_custom <- whep::split_soc_inputs_by_depth(
    renamed,
    depth_shares = class_shares,
    land_use_col = cover_class
  )
  expect_equal(res_custom$horizon_c_input, res$horizon_c_input)
})

test_that("split_soc_inputs_by_depth handles empty inputs cleanly", {
  empty <- tibble::tibble(
    land_use = character(),
    c_input_t_ha = numeric()
  )
  shares <- c("0-30 cm" = 0.42, "30-300 cm" = 0.58)
  res_u <- whep::split_soc_inputs_by_depth(empty, depth_shares = shares)
  expect_equal(nrow(res_u), 0L)
  expect_true(all(
    c(
      "depth_horizon",
      "depth_share",
      "horizon_c_input",
      "method_depth_split"
    ) %in%
      names(res_u)
  ))

  res_c <- whep::split_soc_inputs_by_depth(
    empty,
    depth_shares = list(cropland = shares)
  )
  expect_equal(nrow(res_c), 0L)
  expect_identical(names(res_c), names(res_u))
})

test_that("diagnose_soc_depth_profile obeys linear steady-state scaling", {
  tbl <- tibble::tribble(
    ~land_use,   ~stock_mgc_ha, ~c_input_mgc_ha, ~mineralization_mgc_ha,
    "cropland",  50.0,          2.5,             2.5,
    "grassland", 80.0,          4.0,             3.2,
    "natural",   120.0,         6.0,             3.0
  )

  for (f_top in c(0.25, 0.42, 0.65, 1.0)) {
    diag <- whep::diagnose_soc_depth_profile(tbl, topsoil_input_share = f_top)
    expect_equal(
      diag$adjusted_eq_stock_mgc_ha / diag$baseline_eq_stock_mgc_ha,
      rep(f_top, nrow(tbl)),
      tolerance = 1e-12
    )
    expect_equal(
      diag$eq_stock_shift_pct,
      rep(100 * (f_top - 1), nrow(tbl)),
      tolerance = 1e-12
    )
    expect_equal(
      diag$input_overallocation_ratio,
      rep(1 / f_top, nrow(tbl)),
      tolerance = 1e-12
    )
    expect_lte(
      max(abs(
        diag$topsoil_c_input_mgc_ha +
          diag$subsoil_c_input_mgc_ha -
          tbl$c_input_mgc_ha
      )),
      1e-12
    )
  }
})

test_that("topsoil_input_share = 1 reproduces baseline identically", {
  bal <- whep::build_carbon_balance(example = TRUE)

  diag_fixed <- whep::diagnose_soc_depth_profile(bal, topsoil_input_share = 1)
  expect_equal(diag_fixed$adjusted_stock_mgc_ha, bal$stock_mgc_ha)
  expect_equal(diag_fixed$stock_shift_mgc_ha, rep(0, nrow(bal)))
  expect_equal(diag_fixed$stock_shift_pct, rep(0, nrow(bal)))
  expect_equal(
    diag_fixed$adjusted_eq_stock_mgc_ha,
    diag_fixed$baseline_eq_stock_mgc_ha
  )
  expect_equal(diag_fixed$eq_stock_shift_mgc_ha, rep(0, nrow(bal)))
  expect_equal(diag_fixed$topsoil_c_input_mgc_ha, bal$c_input_mgc_ha)
  expect_equal(diag_fixed$subsoil_c_input_mgc_ha, rep(0, nrow(bal)))
  expect_equal(diag_fixed$input_overallocation_ratio, rep(1, nrow(bal)))
  expect_equal(diag_fixed$stock_shift_mgc, rep(0, nrow(bal)))

  diag_scaled <- whep::diagnose_soc_depth_profile(
    bal,
    topsoil_input_share = 1,
    options = list(init_mode = "scaled_equilibrium")
  )
  expect_equal(diag_scaled$adjusted_stock_mgc_ha, bal$stock_mgc_ha)
  expect_equal(diag_scaled$stock_shift_mgc_ha, rep(0, nrow(bal)))

  # RothC identity at topsoil_input_share = 1.
  rothc_base <- whep::calculate_soc_rothc(50, 2.5, years = 5, clay_pct = 20)
  rothc_tbl <- tibble::tibble(
    year = rothc_base$year + 2000L,
    land_use = "cropland",
    stock_mgc_ha = rothc_base$soc_total,
    c_input_mgc_ha = 2.5,
    clay_pct = 20,
    climate_modifier = 1
  )
  diag_r <- whep::diagnose_soc_depth_profile(
    rothc_tbl,
    topsoil_input_share = 1,
    kinetics = "rothc"
  )
  expect_equal(diag_r$adjusted_stock_mgc_ha, rothc_tbl$stock_mgc_ha)
  expect_equal(diag_r$stock_shift_mgc_ha, rep(0, nrow(rothc_tbl)))
  expect_equal(
    diag_r$adjusted_eq_stock_mgc_ha,
    diag_r$baseline_eq_stock_mgc_ha
  )
})

test_that("first-order multi-year march matches closed-form analytical curve", {
  k <- 0.05
  c_in <- 2.5
  s_eq <- c_in / k
  f_top <- 0.42
  yrs <- c(2000L, 2001L, 2002L, 2003L, 2008L)
  t_rel <- yrs - yrs[1L]

  # Deliberately scramble row order to verify chronological march + order kept.
  ord <- c(4L, 1L, 5L, 2L, 3L)
  tbl <- tibble::tibble(
    polity_code = "ESP-1978-2025",
    land_use = "cropland",
    year = yrs[ord],
    stock_mgc_ha = rep(s_eq, length(yrs)),
    c_input_mgc_ha = rep(c_in, length(yrs)),
    mineralization_mgc_ha = rep(c_in, length(yrs))
  )

  diag_fixed <- whep::diagnose_soc_depth_profile(
    tbl,
    topsoil_input_share = f_top,
    options = list(init_mode = "fixed_opening")
  )
  expected_fixed <- s_eq * (f_top + (1 - f_top) * (1 - k)^t_rel)
  expect_equal(
    diag_fixed$adjusted_stock_mgc_ha,
    expected_fixed[ord],
    tolerance = 1e-12
  )
  expect_identical(diag_fixed$year, tbl$year)

  diag_scaled <- whep::diagnose_soc_depth_profile(
    tbl,
    topsoil_input_share = f_top,
    options = list(init_mode = "scaled_equilibrium")
  )
  expect_equal(
    diag_scaled$adjusted_stock_mgc_ha,
    rep(s_eq * f_top, length(yrs)),
    tolerance = 1e-12
  )
})

test_that("RothC kinetics matches calculate_soc_rothc oracle to 1e-12", {
  s0 <- 50
  c_in <- 2.5
  f_top <- 0.42
  clay <- 22
  cm <- 1.15
  n_yr <- 8L

  base_traj <- whep::calculate_soc_rothc(
    initial_soc_mgc_ha = s0,
    c_input_mgc_ha_yr = c_in,
    years = n_yr,
    clay_pct = clay,
    climate_modifier = cm
  )
  oracle_adj <- whep::calculate_soc_rothc(
    initial_soc_mgc_ha = s0,
    c_input_mgc_ha_yr = c_in * f_top,
    years = n_yr,
    clay_pct = clay,
    climate_modifier = cm
  )

  tbl <- tibble::tibble(
    year = base_traj$year + 2000L,
    land_use = "cropland",
    stock_mgc_ha = base_traj$soc_total,
    c_input_mgc_ha = c_in,
    clay_pct = clay,
    climate_modifier = cm
  )

  diag <- whep::diagnose_soc_depth_profile(
    tbl,
    topsoil_input_share = f_top,
    kinetics = "rothc"
  )

  expect_equal(
    diag$adjusted_stock_mgc_ha,
    oracle_adj$soc_total,
    tolerance = 1e-12
  )
  expect_true(all(diag$method_depth_kinetics == "rothc"))
  expect_true(all(diag$method_decay_rate == "rothc_supplied_climate"))

  # Active steady-state pools scale linearly while Falloon IOM is constant.
  iom <- 0.049 * s0^1.139
  expect_equal(
    (diag$adjusted_eq_stock_mgc_ha - iom) /
      (diag$baseline_eq_stock_mgc_ha - iom),
    rep(f_top, nrow(tbl)),
    tolerance = 1e-12
  )
})

test_that("depth_stock_ratios quantifies unmodelled subsoil accurately", {
  tbl <- tibble::tribble(
    ~land_use,   ~area_ha, ~stock_mgc_ha, ~c_input_mgc_ha, ~decay_rate_yr,
    "cropland",  100.0,    79.7,          1.7,             0.05,
    "grassland", 200.0,    107.8,         4.0,             0.04,
    "natural",   300.0,    133.4,         7.3,             0.03
  )

  # Named land-use ratios (LPJmL 6.1.1 0-30 cm / 0-300 cm from whep#902).
  ratios_lu <- c(cropland = 0.470, grassland = 0.453, natural = 0.448)
  diag_lu <- whep::diagnose_soc_depth_profile(
    tbl,
    topsoil_input_share = c(cropland = 0.47, grassland = 0.45, natural = 0.44),
    depth_stock_ratios = ratios_lu
  )
  expect_equal(
    diag_lu$stock_mgc_ha + diag_lu$unmodelled_subsoil_mgc_ha,
    diag_lu$implied_profile_stock_mgc_ha,
    tolerance = 1e-12
  )
  expect_equal(
    diag_lu$stock_mgc_ha / diag_lu$implied_profile_stock_mgc_ha,
    unname(ratios_lu),
    tolerance = 1e-12
  )
  expect_equal(
    diag_lu$unmodelled_subsoil_mgc,
    diag_lu$unmodelled_subsoil_mgc_ha * tbl$area_ha,
    tolerance = 1e-12
  )

  # Boundary ratio = 1 implies zero unmodelled subsoil.
  diag_one <- whep::diagnose_soc_depth_profile(
    tbl,
    topsoil_input_share = 0.5,
    depth_stock_ratios = 1
  )
  expect_equal(diag_one$unmodelled_subsoil_mgc_ha, c(0, 0, 0))
  expect_equal(diag_one$implied_profile_stock_mgc_ha, tbl$stock_mgc_ha)

  # Multi-depth uniform data frame (0-100 cm vs 0-300 cm).
  depth_df <- tibble::tribble(
    ~profile_depth, ~topsoil_stock_ratio,
    "0-100 cm",     0.665,
    "0-300 cm",     0.451
  )
  diag_md <- whep::diagnose_soc_depth_profile(
    tbl,
    topsoil_input_share = 0.42,
    depth_stock_ratios = depth_df
  )
  expect_equal(nrow(diag_md), nrow(tbl) * nrow(depth_df))
  expect_setequal(unique(diag_md$profile_depth), c("0-100 cm", "0-300 cm"))
  expect_equal(
    diag_md$stock_mgc_ha + diag_md$unmodelled_subsoil_mgc_ha,
    diag_md$implied_profile_stock_mgc_ha,
    tolerance = 1e-12
  )

  # Class-specific multi-depth data frame.
  class_depth_df <- tibble::tribble(
    ~land_use,   ~profile_depth, ~topsoil_stock_ratio,
    "cropland",  "0-100 cm",     0.680,
    "cropland",  "0-300 cm",     0.470,
    "grassland", "0-300 cm",     0.453,
    "natural",   "0-300 cm",     0.448
  )
  diag_cmd <- whep::diagnose_soc_depth_profile(
    tbl,
    topsoil_input_share = 0.42,
    depth_stock_ratios = class_depth_df
  )
  expect_equal(nrow(diag_cmd), 4L)
  expect_equal(
    diag_cmd$unmodelled_subsoil_mgc_ha[diag_cmd$profile_depth == "0-300 cm"],
    diag_lu$unmodelled_subsoil_mgc_ha,
    tolerance = 1e-12
  )
})

test_that("diagnose_soc_depth_profile handles zero-flux and empty inputs", {
  # Structural zero row (e.g. urban class with zero stock, miner, and input).
  with_zero <- tibble::tribble(
    ~land_use,  ~stock_mgc_ha, ~c_input_mgc_ha, ~mineralization_mgc_ha,
    "cropland", 40.0,          2.0,             2.0,
    "urban",    0.0,           0.0,             0.0
  )
  res_z <- whep::diagnose_soc_depth_profile(
    with_zero,
    topsoil_input_share = 0.42
  )
  expect_equal(res_z$baseline_eq_stock_mgc_ha[2L], 0)
  expect_equal(res_z$adjusted_eq_stock_mgc_ha[2L], 0)
  expect_equal(res_z$eq_stock_shift_pct[2L], 0)
  expect_equal(res_z$stock_shift_pct[2L], 0)

  # Empty input with and without area_ha.
  empty_soc <- tibble::tibble(
    land_use = character(),
    area_ha = numeric(),
    stock_mgc_ha = numeric(),
    c_input_mgc_ha = numeric(),
    mineralization_mgc_ha = numeric()
  )
  res_e <- whep::diagnose_soc_depth_profile(
    empty_soc,
    topsoil_input_share = 0.42,
    depth_stock_ratios = 0.451
  )
  expect_equal(nrow(res_e), 0L)
  expect_true(all(
    c(
      "topsoil_input_share",
      "input_overallocation_ratio",
      "adjusted_eq_stock_mgc_ha",
      "unmodelled_subsoil_mgc_ha",
      "unmodelled_subsoil_mgc",
      "method_depth_kinetics"
    ) %in%
      names(res_e)
  ))

  empty_no_area <- dplyr::select(empty_soc, -"area_ha")
  res_e2 <- whep::diagnose_soc_depth_profile(
    empty_no_area,
    topsoil_input_share = 0.42,
    kinetics = "rothc",
    options = list(clay_pct = 20)
  )
  expect_equal(nrow(res_e2), 0L)
  expect_false("unmodelled_subsoil_mgc" %in% names(res_e2))
})

test_that("diagnose_soc_depth_profile satisfies pointblank schema checks", {
  skip_if_not_installed("pointblank")
  bal <- whep::build_carbon_balance(example = TRUE)
  res <- whep::diagnose_soc_depth_profile(
    bal,
    topsoil_input_share = 0.42,
    depth_stock_ratios = c(Cropland = 0.470, NonCropland = 0.451)
  )
  pointblank::expect_col_exists(res, "topsoil_input_share")
  pointblank::expect_col_exists(res, "input_overallocation_ratio")
  pointblank::expect_col_exists(res, "adjusted_eq_stock_mgc_ha")
  pointblank::expect_col_exists(res, "unmodelled_subsoil_mgc_ha")
  pointblank::expect_col_vals_not_null(res, "adjusted_stock_mgc_ha")
  pointblank::expect_col_vals_in_set(
    res,
    "method_depth_kinetics",
    set = c("first_order", "rothc")
  )
})

test_that("split_soc_inputs_by_depth aborts with typed errors on bad inputs", {
  inputs <- tibble::tibble(land_use = "cropland", c_input_t_ha = 2.0)

  expect_error(
    whep::split_soc_inputs_by_depth(list(a = 1), c("0-30 cm" = 1)),
    class = "whep_cdp_bad_input"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(inputs, c("0-30 cm" = 1), tol = -1),
    class = "whep_cdp_bad_tol"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(inputs, c("0-30 cm" = 1), input_col = 123),
    class = "whep_cdp_bad_column"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(
      inputs,
      c("0-30 cm" = 1),
      input_col = "missing_col"
    ),
    class = "whep_cdp_missing_column"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(
      tibble::tibble(c_input_t_ha = -1),
      c("0-30 cm" = 1)
    ),
    class = "whep_cdp_bad_input_values"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(
      tibble::tibble(c_input_t_ha = NA_real_),
      c("0-30 cm" = 1)
    ),
    class = "whep_cdp_bad_input_values"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(
      tibble::tibble(c_input_t_ha = 2, depth_horizon = "0-30 cm"),
      c("0-30 cm" = 1)
    ),
    class = "whep_cdp_col_collision"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(
      inputs,
      c("0-30 cm" = 0.4, "30-100 cm" = 0.4)
    ),
    class = "whep_cdp_bad_depth_shares"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(inputs, c(0.5, 0.5)),
    class = "whep_cdp_bad_depth_shares"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(
      inputs,
      c("0-30 cm" = 1.2, "30-100 cm" = -0.2)
    ),
    class = "whep_cdp_bad_depth_shares"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(
      inputs,
      list(grassland = c("0-30 cm" = 1))
    ),
    class = "whep_cdp_unmatched_land_use"
  )
})

test_that("diagnose_soc_depth_profile aborts with typed errors on bad inputs", {
  base <- tibble::tibble(
    land_use = "cropland",
    year = 2000L,
    stock_mgc_ha = 50.0,
    c_input_mgc_ha = 2.5,
    mineralization_mgc_ha = 2.5
  )

  expect_error(
    whep::diagnose_soc_depth_profile("not_a_df", topsoil_input_share = 0.5),
    class = "whep_cdp_bad_input"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(base, topsoil_input_share = 0),
    class = "whep_cdp_bad_topsoil_share"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(base, topsoil_input_share = 1.2),
    class = "whep_cdp_bad_topsoil_share"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(base, topsoil_input_share = c(0.4, 0.6)),
    class = "whep_cdp_bad_topsoil_share"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      base,
      topsoil_input_share = c(grassland = 0.45)
    ),
    class = "whep_cdp_unmatched_land_use"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      base,
      topsoil_input_share = 0.5,
      depth_stock_ratios = 0
    ),
    class = "whep_cdp_bad_stock_ratios"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      base,
      topsoil_input_share = 0.5,
      depth_stock_ratios = tibble::tibble(profile_depth = "0-300 cm")
    ),
    class = "whep_cdp_bad_stock_ratios"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      base,
      topsoil_input_share = 0.5,
      options = list(unknown_opt = TRUE)
    ),
    class = "whep_cdp_bad_options"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      dplyr::select(base, -"mineralization_mgc_ha"),
      topsoil_input_share = 0.5
    ),
    class = "whep_cdp_missing_decay_rate"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      base,
      topsoil_input_share = 0.5,
      options = list(decay_rate = 1.5)
    ),
    class = "whep_cdp_bad_decay_rate"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      dplyr::mutate(base, mineralization_mgc_ha = 0),
      topsoil_input_share = 0.5
    ),
    class = "whep_cdp_nonfinite_equilibrium"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      base,
      topsoil_input_share = 0.5,
      kinetics = "rothc"
    ),
    class = "whep_cdp_missing_rothc_inputs"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      dplyr::mutate(base, year = 2000.5),
      topsoil_input_share = 0.5
    ),
    class = "whep_cdp_bad_year"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      dplyr::bind_rows(base, base),
      topsoil_input_share = 0.5
    ),
    class = "whep_cdp_duplicate_year"
  )
})

test_that("carbon depth profile carries restricted access and matches single-series marches on jagged series", {
  # Jagged multi-series table: series A has 3 years with non-unit gap (2000, 2002, 2005);
  # series B has 1 year; series C has 2 years with high climate_modifier (n_sub > 1).
  soc <- tibble::tribble(
    ~lon,  ~lat,  ~land_use,   ~year, ~stock_mgc_ha, ~c_input_mgc_ha, ~mineralization_mgc_ha, ~clay_pct, ~climate_modifier,
    -3.75, 40.25, "cropland",  2005L, 42,            2.2,             1.2,                    20,        1.0,
    -3.75, 40.25, "cropland",  2000L, 40,            2.0,             1.0,                    20,        0.8,
    -3.75, 40.25, "cropland",  2002L, 41,            2.1,             1.1,                    20,        2.2,
    -1.25, 41.75, "grassland", 2000L, 65,            3.5,             1.5,                    35,        1.1,
     0.25, 42.25, "natural",   2000L, 90,            5.0,             1.8,                    15,        2.8,
     0.25, 42.25, "natural",   2001L, 91,            5.2,             1.9,                    15,        1.2
  )
  soc_res <- whep::whep_carry_access(
    dplyr::mutate(soc, data_access = "restricted")
  )
  ratios <- tibble::tribble(
    ~land_use,   ~profile_depth, ~topsoil_stock_ratio,
    "cropland",  "0-100 cm",     0.65,
    "cropland",  "0-300 cm",     0.47,
    "grassland", "0-300 cm",     0.45,
    "natural",   "0-100 cm",     0.60,
    "natural",   "0-300 cm",     0.44
  )
  shares <- c(cropland = 0.45, grassland = 0.42, natural = 0.40)

  for (kin in c("first_order", "rothc")) {
    for (im in c("fixed_opening", "scaled_equilibrium")) {
      joint <- whep::diagnose_soc_depth_profile(
        soc_res,
        topsoil_input_share = shares,
        depth_stock_ratios = ratios,
        kinetics = kin,
        options = list(init_mode = im)
      )
      expect_identical(whep::whep_data_access(joint), "restricted")
      expect_null(attr(joint, ".internal.selfref"))

      # Verify each individual series matches independent evaluation identically.
      for (lu in unique(soc$land_use)) {
        sub_soc <- dplyr::filter(soc, .data$land_use == lu)
        sub_rat <- dplyr::filter(ratios, .data$land_use == lu)
        single <- whep::diagnose_soc_depth_profile(
          sub_soc,
          topsoil_input_share = shares,
          depth_stock_ratios = sub_rat,
          kinetics = kin,
          options = list(init_mode = im)
        )
        got_sub <- dplyr::filter(joint, .data$land_use == lu)
        expect_equal(
          got_sub$adjusted_stock_mgc_ha,
          single$adjusted_stock_mgc_ha,
          tolerance = 1e-13
        )
        expect_equal(
          got_sub$implied_profile_stock_mgc_ha,
          single$implied_profile_stock_mgc_ha,
          tolerance = 1e-13
        )
      }
    }
  }

  # Restricted provenance through split_soc_inputs_by_depth().
  depth_list <- list(
    cropland = c("0-30 cm" = 0.47, "30-300 cm" = 0.53),
    grassland = c("0-30 cm" = 0.45, "30-100 cm" = 0.35, "100-300 cm" = 0.20),
    natural = c("0-30 cm" = 0.44, "30-300 cm" = 0.56)
  )
  split_out <- whep::split_soc_inputs_by_depth(
    soc_res,
    depth_shares = depth_list,
    input_col = "c_input_mgc_ha"
  )
  expect_identical(whep::whep_data_access(split_out), "restricted")
  expect_null(attr(split_out, ".internal.selfref"))
})

test_that("split_soc_inputs_by_depth supports boundary shares and custom tol", {
  inputs <- tibble::tribble(
    ~row_id, ~land_use,   ~c_input_t_ha,
    1L,      "cropland",  3.5,
    2L,      "grassland", 0.0
  )

  # Single-horizon 100% share preserves row count and carbon mass identically.
  one_h <- whep::split_soc_inputs_by_depth(
    inputs,
    depth_shares = c("0-300 cm" = 1)
  )
  expect_identical(nrow(one_h), nrow(inputs))
  expect_equal(one_h$horizon_c_input, inputs$c_input_t_ha, tolerance = 1e-12)

  # Zero-share horizon carries exact zero while preserving mass conservation.
  zero_h <- whep::split_soc_inputs_by_depth(
    inputs,
    depth_shares = c("0-30 cm" = 1, "30-300 cm" = 0)
  )
  expect_equal(
    zero_h$horizon_c_input[zero_h$depth_horizon == "30-300 cm"],
    c(0, 0)
  )
  expect_equal(
    sum(zero_h$horizon_c_input),
    sum(inputs$c_input_t_ha),
    tolerance = 1e-12
  )

  # Custom tol accepts small rounding drift that default tol = 1e-12 rejects.
  drifted <- c("0-30 cm" = 0.42, "30-300 cm" = 0.58 + 1e-6)
  expect_error(
    whep::split_soc_inputs_by_depth(inputs, depth_shares = drifted),
    class = "whep_cdp_bad_depth_shares"
  )
  res_tol <- whep::split_soc_inputs_by_depth(
    inputs,
    depth_shares = drifted,
    tol = 1e-5
  )
  expect_identical(nrow(res_tol), 4L)
})

test_that("split_soc_inputs_by_depth rejects malformed tol, columns, and share structures", {
  inputs <- tibble::tibble(land_use = "cropland", c_input_t_ha = 2.0)

  expect_error(
    whep::split_soc_inputs_by_depth(inputs, c("0-30 cm" = 1), tol = 1),
    class = "whep_cdp_bad_tol"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(inputs, c("0-30 cm" = 1), tol = NA_real_),
    class = "whep_cdp_bad_tol"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(
      tibble::tibble(land_use = "cropland", c_input_t_ha = "two"),
      c("0-30 cm" = 1)
    ),
    class = "whep_cdp_bad_input_values"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(
      tibble::tibble(land_use = "cropland", c_input_t_ha = Inf),
      c("0-30 cm" = 1)
    ),
    class = "whep_cdp_bad_input_values"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(inputs, "not_numeric"),
    class = "whep_cdp_bad_depth_shares"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(inputs, numeric()),
    class = "whep_cdp_bad_depth_shares"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(
      inputs,
      c("0-30 cm" = 0.5, "0-30 cm" = 0.5)
    ),
    class = "whep_cdp_bad_depth_shares"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(inputs, c("0-30 cm" = NA_real_)),
    class = "whep_cdp_bad_depth_shares"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(inputs, list()),
    class = "whep_cdp_bad_depth_shares"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(inputs, list(c("0-30 cm" = 1))),
    class = "whep_cdp_bad_depth_shares"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(
      inputs,
      list(cropland = c("0-30 cm" = 1), cropland = c("0-30 cm" = 1))
    ),
    class = "whep_cdp_bad_depth_shares"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(
      tibble::tibble(c_input_t_ha = 2),
      list(cropland = c("0-30 cm" = 1))
    ),
    class = "whep_cdp_missing_column"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(
      tibble::tibble(land_use = NA_character_, c_input_t_ha = 2),
      list(cropland = c("0-30 cm" = 1))
    ),
    class = "whep_cdp_unmatched_land_use"
  )
  expect_error(
    whep::split_soc_inputs_by_depth(
      inputs,
      list(cropland = c("0-30 cm" = 1)),
      land_use_col = 42
    ),
    class = "whep_cdp_bad_column"
  )
})

test_that("diagnose_soc_depth_profile follows decay-rate precedence and boundary kinetics", {
  # Precedence: options$decay_rate > decay_rate_yr > mineralization / stock.
  tbl <- tibble::tribble(
    ~land_use,  ~year, ~stock_mgc_ha, ~c_input_mgc_ha, ~mineralization_mgc_ha, ~decay_rate_yr,
    "cropland", 2000L, 50,            2.5,             1.0,                    0.04,
    "cropland", 2001L, 50,            2.5,             1.0,                    0.04
  )

  d_arg <- whep::diagnose_soc_depth_profile(
    tbl,
    topsoil_input_share = 0.5,
    options = list(decay_rate = 0.1)
  )
  expect_true(all(d_arg$method_decay_rate == "argument_decay_rate"))
  expect_equal(d_arg$decay_rate_yr, c(0.1, 0.1))
  expect_equal(d_arg$baseline_eq_stock_mgc_ha, c(25, 25))

  d_col <- whep::diagnose_soc_depth_profile(tbl, topsoil_input_share = 0.5)
  expect_true(all(d_col$method_decay_rate == "supplied_decay_rate"))
  expect_equal(d_col$decay_rate_yr, c(0.04, 0.04))

  d_imp <- whep::diagnose_soc_depth_profile(
    dplyr::select(tbl, -"decay_rate_yr"),
    topsoil_input_share = 0.5
  )
  expect_true(all(d_imp$method_decay_rate == "implied_from_balance"))
  expect_equal(d_imp$decay_rate_yr, c(0.02, 0.02))

  # Boundary decay_rate = 1 reaches new steady state in a single year step.
  d_one <- whep::diagnose_soc_depth_profile(
    tbl,
    topsoil_input_share = 0.4,
    options = list(decay_rate = 1)
  )
  expect_equal(d_one$adjusted_stock_mgc_ha[1L], 50, tolerance = 1e-12)
  expect_equal(
    d_one$adjusted_stock_mgc_ha[2L],
    50 + (0.4 - 1) * 2.5,
    tolerance = 1e-12
  )

  # Boundary zero decay rate with zero flux holds constant shift across years.
  tbl_zero_k <- tibble::tribble(
    ~land_use, ~year, ~stock_mgc_ha, ~c_input_mgc_ha, ~mineralization_mgc_ha,
    "urban",   2000L, 10,            0,               0,
    "urban",   2005L, 10,            0,               0
  )
  d_zk <- whep::diagnose_soc_depth_profile(
    tbl_zero_k,
    topsoil_input_share = 0.5,
    options = list(init_mode = "scaled_equilibrium")
  )
  expect_equal(d_zk$decay_rate_yr, c(0, 0))
  expect_equal(d_zk$adjusted_stock_mgc_ha, c(5, 5), tolerance = 1e-12)
})

test_that("diagnose_soc_depth_profile handles yearless, single-series, and custom-schema tables", {
  # Yearless snapshot table: fixed_opening keeps stock, scaled_equilibrium scales it.
  snap <- tibble::tribble(
    ~land_use,   ~stock_mgc_ha, ~c_input_mgc_ha, ~mineralization_mgc_ha,
    "cropland",  60,            3.0,             3.0,
    "grassland", 90,            4.5,             3.6
  )
  s_fix <- whep::diagnose_soc_depth_profile(snap, topsoil_input_share = 0.4)
  s_sca <- whep::diagnose_soc_depth_profile(
    snap,
    topsoil_input_share = 0.4,
    options = list(init_mode = "scaled_equilibrium")
  )
  expect_equal(s_fix$adjusted_stock_mgc_ha, snap$stock_mgc_ha)
  expect_equal(s_sca$adjusted_stock_mgc_ha, 0.4 * snap$stock_mgc_ha)
  expect_equal(
    s_fix$adjusted_eq_stock_mgc_ha,
    0.4 * s_fix$baseline_eq_stock_mgc_ha
  )

  # Single-series table with no group columns at all (length(gcols) == 0L).
  single_ts <- tibble::tribble(
    ~year, ~stock_mgc_ha, ~c_input_mgc_ha, ~mineralization_mgc_ha,
    2002L, 50,            2.5,             2.5,
    2000L, 50,            2.5,             2.5,
    2001L, 50,            2.5,             2.5
  )
  d_single <- whep::diagnose_soc_depth_profile(
    single_ts,
    topsoil_input_share = 0.5
  )
  k <- 0.05
  exp_s <- 50 * (0.5 + 0.5 * (1 - k)^c(2, 0, 1))
  expect_equal(d_single$adjusted_stock_mgc_ha, exp_s, tolerance = 1e-12)

  # Duplicate year in a single-series table aborts with whep_cdp_duplicate_year.
  expect_error(
    whep::diagnose_soc_depth_profile(
      dplyr::bind_rows(single_ts, single_ts[1L, ]),
      topsoil_input_share = 0.5
    ),
    class = "whep_cdp_duplicate_year"
  )

  # Custom column names + explicit options$group_cols.
  custom <- tibble::tribble(
    ~site_id, ~cover,     ~yr,   ~soc, ~cin, ~min_c, ~area_ha,
    "S1",     "cropland", 2000L, 40,   2.0,  2.0,    100,
    "S1",     "cropland", 2001L, 40,   2.0,  2.0,    100,
    "S2",     "cropland", 2000L, 80,   4.0,  4.0,    50,
    "S2",     "cropland", 2001L, 80,   4.0,  4.0,    50
  )
  d_cust <- whep::diagnose_soc_depth_profile(
    custom,
    topsoil_input_share = c(cropland = 0.5),
    depth_stock_ratios = NULL,
    options = list(
      stock_col = "soc",
      input_col = "cin",
      mineralization_col = "min_c",
      land_use_col = "cover",
      year_col = "yr",
      group_cols = c("site_id", "cover")
    )
  )
  expect_true(all(is.na(d_cust$profile_depth)))
  expect_true(all(is.na(d_cust$unmodelled_subsoil_mgc_ha)))
  expect_true(all(is.na(d_cust$unmodelled_subsoil_mgc)))
  expect_equal(
    d_cust$baseline_stock_mgc,
    custom$soc * custom$area_ha,
    tolerance = 1e-12
  )
  expect_equal(
    d_cust$adjusted_stock_mgc - d_cust$baseline_stock_mgc,
    d_cust$stock_shift_mgc,
    tolerance = 1e-12
  )
})

test_that("diagnose_soc_depth_profile RothC option drivers, neutral climate, and scaled_equilibrium work", {
  s0 <- 50
  c_in <- 2.5
  f_top <- 0.45
  clay <- 25
  base_neu <- whep::calculate_soc_rothc(
    s0,
    c_in,
    years = 4,
    clay_pct = clay,
    climate_modifier = 1
  )
  adj_neu <- whep::calculate_soc_rothc(
    s0,
    c_in * f_top,
    years = 4,
    clay_pct = clay,
    climate_modifier = 1
  )
  tbl <- tibble::tibble(
    year = base_neu$year + 2000L,
    land_use = "cropland",
    stock_mgc_ha = base_neu$soc_total,
    c_input_mgc_ha = c_in
  )

  # Neutral climate default when neither column nor option is supplied.
  d_neu <- whep::diagnose_soc_depth_profile(
    tbl,
    topsoil_input_share = f_top,
    kinetics = "rothc",
    options = list(clay_pct = clay)
  )
  expect_true(all(d_neu$method_decay_rate == "rothc_neutral_climate"))
  expect_equal(
    d_neu$adjusted_stock_mgc_ha,
    adj_neu$soc_total,
    tolerance = 1e-12
  )

  # Supplied options$climate_modifier overrides neutral default.
  cm_opt <- 1.4
  base_cm <- whep::calculate_soc_rothc(
    s0,
    c_in,
    years = 4,
    clay_pct = clay,
    climate_modifier = cm_opt
  )
  adj_cm <- whep::calculate_soc_rothc(
    s0,
    c_in * f_top,
    years = 4,
    clay_pct = clay,
    climate_modifier = cm_opt
  )
  tbl_cm <- dplyr::mutate(tbl, stock_mgc_ha = base_cm$soc_total)
  d_cm <- whep::diagnose_soc_depth_profile(
    tbl_cm,
    topsoil_input_share = f_top,
    kinetics = "rothc",
    options = list(clay_pct = clay, climate_modifier = cm_opt)
  )
  expect_true(all(d_cm$method_decay_rate == "rothc_supplied_climate"))
  expect_equal(
    d_cm$adjusted_stock_mgc_ha,
    adj_cm$soc_total,
    tolerance = 1e-12
  )

  # scaled_equilibrium scales opening active SOC while leaving Falloon IOM intact.
  d_sca <- whep::diagnose_soc_depth_profile(
    tbl,
    topsoil_input_share = f_top,
    kinetics = "rothc",
    options = list(clay_pct = clay, init_mode = "scaled_equilibrium")
  )
  iom <- 0.049 * s0^1.139
  expect_equal(
    d_sca$adjusted_stock_mgc_ha[1L],
    iom + f_top * (s0 - iom),
    tolerance = 1e-12
  )

  # Zero opening stock with positive input stays finite without NaN.
  tbl_zero <- tibble::tibble(
    year = c(2000L, 2001L),
    land_use = "cropland",
    stock_mgc_ha = c(0, 1.5),
    c_input_mgc_ha = c(2.0, 2.0)
  )
  d_zero <- whep::diagnose_soc_depth_profile(
    tbl_zero,
    topsoil_input_share = 0.5,
    kinetics = "rothc",
    options = list(clay_pct = 20)
  )
  expect_true(all(is.finite(d_zero$adjusted_stock_mgc_ha)))
  expect_true(all(d_zero$adjusted_stock_mgc_ha >= 0))
  expect_equal(d_zero$stock_shift_pct[1L], 0)
})

test_that("diagnose_soc_depth_profile covers all remaining typed error guards", {
  base <- tibble::tibble(
    land_use = "cropland",
    year = 2000L,
    stock_mgc_ha = 50,
    c_input_mgc_ha = 2.5,
    mineralization_mgc_ha = 2.5
  )

  # Options validation.
  expect_error(
    whep::diagnose_soc_depth_profile(base, 0.5, options = "bad"),
    class = "whep_cdp_bad_options"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(base, 0.5, options = list("unnamed")),
    class = "whep_cdp_bad_options"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(base, 0.5, options = list(stock_col = "")),
    class = "whep_cdp_bad_options"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      base,
      0.5,
      options = list(group_cols = 123)
    ),
    class = "whep_cdp_bad_options"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      base,
      0.5,
      options = list(group_cols = "no_such_col")
    ),
    class = "whep_cdp_missing_column"
  )

  # topsoil_input_share validation.
  expect_error(
    whep::diagnose_soc_depth_profile(base, "0.5"),
    class = "whep_cdp_bad_topsoil_share"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(base, NA_real_),
    class = "whep_cdp_bad_topsoil_share"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(base, c(cropland = 0.4, cropland = 0.5)),
    class = "whep_cdp_bad_topsoil_share"
  )

  # depth_stock_ratios validation.
  expect_error(
    whep::diagnose_soc_depth_profile(base, 0.5, depth_stock_ratios = "bad"),
    class = "whep_cdp_bad_stock_ratios"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      base,
      0.5,
      depth_stock_ratios = c(0.4, 0.5)
    ),
    class = "whep_cdp_bad_stock_ratios"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      base,
      0.5,
      depth_stock_ratios = tibble::tibble(
        profile_depth = character(),
        topsoil_stock_ratio = numeric()
      )
    ),
    class = "whep_cdp_bad_stock_ratios"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      base,
      0.5,
      depth_stock_ratios = tibble::tibble(
        profile_depth = c("0-100 cm", "0-100 cm"),
        topsoil_stock_ratio = c(0.6, 0.7)
      )
    ),
    class = "whep_cdp_bad_stock_ratios"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      base,
      0.5,
      depth_stock_ratios = tibble::tibble(
        profile_depth = "",
        topsoil_stock_ratio = 0.5
      )
    ),
    class = "whep_cdp_bad_stock_ratios"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      base,
      0.5,
      depth_stock_ratios = tibble::tibble(
        land_use = c("cropland", "cropland"),
        profile_depth = c("0-100 cm", "0-100 cm"),
        topsoil_stock_ratio = c(0.6, 0.7)
      )
    ),
    class = "whep_cdp_bad_stock_ratios"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      base,
      0.5,
      depth_stock_ratios = tibble::tibble(
        land_use = "grassland",
        profile_depth = "0-300 cm",
        topsoil_stock_ratio = 0.45
      )
    ),
    class = "whep_cdp_unmatched_land_use"
  )

  # Decay-rate & area_ha guards.
  expect_error(
    whep::diagnose_soc_depth_profile(
      dplyr::mutate(base, decay_rate_yr = 1.2),
      0.5
    ),
    class = "whep_cdp_bad_decay_rate"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      dplyr::mutate(base, stock_mgc_ha = 0, mineralization_mgc_ha = 1),
      0.5
    ),
    class = "whep_cdp_bad_decay_rate"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      dplyr::mutate(base, stock_mgc_ha = 1, mineralization_mgc_ha = 2),
      0.5
    ),
    class = "whep_cdp_bad_decay_rate"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      dplyr::mutate(base, area_ha = -10),
      0.5
    ),
    class = "whep_cdp_bad_input_values"
  )

  # RothC driver guards.
  expect_error(
    whep::diagnose_soc_depth_profile(
      dplyr::mutate(base, clay_pct = 120),
      0.5,
      kinetics = "rothc"
    ),
    class = "whep_cdp_missing_rothc_inputs"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      base,
      0.5,
      kinetics = "rothc",
      options = list(clay_pct = -5)
    ),
    class = "whep_cdp_missing_rothc_inputs"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      base,
      0.5,
      kinetics = "rothc",
      options = list(clay_pct = 20, climate_modifier = 0)
    ),
    class = "whep_cdp_missing_rothc_inputs"
  )
  expect_error(
    whep::diagnose_soc_depth_profile(
      dplyr::mutate(base, clay_pct = 20, climate_modifier = 0),
      0.5,
      kinetics = "rothc"
    ),
    class = "whep_cdp_bad_input_values"
  )
})
