# Offline mathematical-axiom and boundary invariant tests for:
#   1. LMDI decomposition (`calculate_lmdi()`, `decompose_weighted_ratio()`)
#   2. Food Gini (`calculate_food_gini()`, `disaggregate_ussr()`)
#   3. SJOS-N (`normalize_nourishment()`, `classify_sjos_n()`,
#      `build_n_boundary_exceedance()`, `build_n_boundary_country()`,
#      `build_sjos_n_footprint()`, `build_sjos_nitrogen()`)
#
# Every fixture is constructed in memory; no pins, network, or WHEP_* env vars
# are touched.

# ---- Shared offline fixtures & helpers -------------------------------------

.inv_lmdi_kaya <- function() {
  tibble::tribble(
    ~year, ~region, ~pop, ~affluence, ~energy_int, ~carbon_int,
    2000L, "North", 100,  20.0,       0.50,        0.80,
    2005L, "North", 108,  24.0,       0.44,        0.75,
    2010L, "North", 115,  22.5,       0.40,        0.70,
    2015L, "North", 120,  27.0,       0.36,        0.62,
    2000L, "South", 200,  8.0,        0.65,        0.90,
    2005L, "South", 225,  10.5,       0.60,        0.88,
    2010L, "South", 250,  13.0,       0.58,        0.92,
    2015L, "South", 270,  15.5,       0.52,        0.85
  ) |>
    dplyr::mutate(
      emissions = .data$pop *
        .data$affluence *
        .data$energy_int *
        .data$carbon_int
    )
}

.inv_lmdi_struct <- function() {
  tibble::tribble(
    ~year, ~country, ~sector, ~activity, ~emissions,
    2010L, "ESP",    "crops", 400,       80,
    2010L, "ESP",    "livst", 250,       125,
    2010L, "ESP",    "fores", 150,       15,
    2011L, "ESP",    "crops", 440,       79.2,
    2011L, "ESP",    "livst", 220,       121,
    2011L, "ESP",    "fores", 180,       16.2,
    2012L, "ESP",    "crops", 420,       71.4,
    2012L, "ESP",    "livst", 260,       130,
    2012L, "ESP",    "fores", 200,       20,
    2013L, "ESP",    "crops", 480,       76.8,
    2013L, "ESP",    "livst", 240,       115.2,
    2013L, "ESP",    "fores", 210,       18.9,
    2010L, "FRA",    "crops", 600,       90,
    2010L, "FRA",    "livst", 300,       120,
    2010L, "FRA",    "fores", 100,       12,
    2011L, "FRA",    "crops", 630,       100.8,
    2011L, "FRA",    "livst", 280,       106.4,
    2011L, "FRA",    "fores", 140,       15.4,
    2012L, "FRA",    "crops", 610,       91.5,
    2012L, "FRA",    "livst", 310,       117.8,
    2012L, "FRA",    "fores", 160,       16,
    2013L, "FRA",    "crops", 650,       97.5,
    2013L, "FRA",    "livst", 290,       104.4,
    2013L, "FRA",    "fores", 170,       15.3
  )
}

.inv_struct_id <- paste0(
  "emissions:activity*(activity[sector]/activity)*",
  "(emissions[sector]/activity[sector])"
)

# Order-free pairwise mean-absolute-difference definition of weighted Gini:
# G = sum_i sum_j p_i p_j |v_i - v_j| / (2 * (sum_i p_i) * (sum_i p_i v_i))
.inv_gini_pairwise <- function(value, pop) {
  diff_mat <- abs(outer(value, value, "-"))
  weight_mat <- outer(pop, pop, "*")
  sum(weight_mat * diff_mat) / (2 * sum(pop) * sum(pop * value))
}

.inv_sjos_surplus <- function(with_regime = FALSE) {
  base <- tibble::tribble(
    ~lon,  ~lat, ~polity_code,    ~item_cbs_code, ~year, ~area_ha, ~surplus_n_t, ~n_input_std_t, ~production_n_t,
    0.25,  0.25, "AUS-1901-2025", 2511L,          2010L, 60,       5.0,          10.0,           5.0,
    0.25,  0.25, "AUS-1901-2025", 2513L,          2010L, 40,       3.0,          6.0,            3.0,
    0.75,  0.25, "AUS-1901-2025", 2511L,          2010L, 100,      2.0,          8.0,            6.0,
    1.25,  0.25, "BWA-1966-2025", 2511L,          2010L, 50,       1.5,          4.0,            2.5,
    1.25,  0.25, "BWA-1966-2025", 2513L,          2010L, 50,       0.5,          3.0,            2.5
  )
  if (!with_regime) {
    return(base)
  }
  dplyr::mutate(
    base,
    water_regime = c(
      "irrigated",
      "rainfed",
      "rainfed",
      "irrigated",
      "rainfed"
    )
  )
}

# Cell (0.25, 0.25): critical +50 kg/ha on 100 ha = +5 t allowance (actual 8 t -> 3 t overshoot)
# Cell (0.75, 0.25): critical -10 kg/ha on 100 ha = -1 t allowance (negative critical!)
# Cell (1.25, 0.25): critical +20 kg/ha on 100 ha = +2 t allowance (actual 2 t -> 0 t overshoot;
#   under separate regimes: irrigated 1.5 > 1.0 -> 0.5 t overshoot, rainfed 0.5 < 1.0 -> 0)
.inv_sjos_critical <- function() {
  tibble::tribble(
    ~lon, ~lat, ~value, ~source_area_ha, ~image_region, ~critical_var,        ~critical_land_use, ~critical_year, ~impact_scope,
    0.25, 0.25, 50,     100,             11L,           "critical_n_surplus", "ara",              2010L,          "mi",
    0.75, 0.25, -10,    100,             11L,           "critical_n_surplus", "ara",              2010L,          "mi",
    1.25, 0.25, 20,     100,             11L,           "critical_n_surplus", "ara",              2010L,          "mi"
  )
}

.inv_sjos_ag_land <- function() {
  tibble::tribble(
    ~polity_code,    ~year, ~area_ha,
    "AUS-1901-2025", 2010L, 200,
    "BWA-1966-2025", 2010L, 100
  )
}

.inv_sjos_nourish <- function() {
  tibble::tribble(
    ~year, ~polity_code,    ~nourish,
    2010L, "AUS-1901-2025", "Over",
    2010L, "BWA-1966-2025", "Under"
  )
}

# ============================================================================
# 1. LMDI MATHEMATICAL AXIOMS & BOUNDARY INVARIANTS
# ============================================================================

testthat::test_that("LMDI 4-factor Kaya and rolling structural models satisfy closure, bridge, and telescoping", {
  kaya <- .inv_lmdi_kaya()
  res_kaya <- whep::calculate_lmdi(
    kaya,
    identity = "emissions:pop*affluence*energy_int*carbon_int",
    .by = "region",
    output_format = "total",
    verbose = FALSE
  )

  # Per group-period exact additive closure, multiplicative closure, and
  # LMDI-I additive-to-multiplicative log-mean bridge.
  groups <- dplyr::distinct(res_kaya, .data$region, .data$period)
  purrr::pwalk(groups, function(region, period) {
    sub <- dplyr::filter(
      res_kaya,
      .data$region == !!region,
      .data$period == !!period
    )
    fac <- dplyr::filter(sub, .data$component_type == "factor")
    tgt <- dplyr::filter(sub, .data$component_type == "target")
    y0 <- tgt$target_initial
    y1 <- tgt$target_final

    testthat::expect_equal(sum(fac$additive), y1 - y0, tolerance = 1e-11)
    testthat::expect_equal(tgt$additive, y1 - y0, tolerance = 1e-11)
    testthat::expect_equal(prod(fac$multiplicative), y1 / y0, tolerance = 1e-11)
    testthat::expect_equal(
      sum(fac$multiplicative_log),
      log(y1 / y0),
      tolerance = 1e-11
    )

    lm_y <- (y1 - y0) / log(y1 / y0)
    testthat::expect_equal(
      fac$additive,
      lm_y * fac$multiplicative_log,
      tolerance = 1e-11
    )
  })

  # Exact multi-period telescoping over a 4-year non-monotonic trajectory
  # where all four factors move simultaneously.
  purrr::walk(c("North", "South"), function(reg) {
    sub_fac <- dplyr::filter(
      res_kaya,
      .data$region == reg,
      .data$component_type == "factor"
    )
    reg_raw <- dplyr::filter(kaya, .data$region == reg) |>
      dplyr::arrange(.data$year)
    y_first <- reg_raw$emissions[1L]
    y_last <- reg_raw$emissions[nrow(reg_raw)]

    testthat::expect_equal(
      sum(sub_fac$additive),
      y_last - y_first,
      tolerance = 1e-11
    )
    testthat::expect_equal(
      prod(sub_fac$multiplicative),
      y_last / y_first,
      tolerance = 1e-11
    )
  })

  # Rolling-mean structural decomposition (k = 3) preserves exact closure
  # and additive-multiplicative bridge across all groups and periods.
  res_roll <- whep::calculate_lmdi(
    .inv_lmdi_struct(),
    identity = .inv_struct_id,
    .by = "country",
    rolling_mean = 3,
    output_format = "total",
    verbose = FALSE
  )
  roll_groups <- dplyr::distinct(res_roll, .data$country, .data$period)
  purrr::pwalk(roll_groups, function(country, period) {
    sub <- dplyr::filter(
      res_roll,
      .data$country == !!country,
      .data$period == !!period
    )
    fac <- dplyr::filter(sub, .data$component_type == "factor")
    tgt <- dplyr::filter(sub, .data$component_type == "target")
    y0 <- tgt$target_initial
    y1 <- tgt$target_final

    testthat::expect_equal(sum(fac$additive), y1 - y0, tolerance = 1e-10)
    testthat::expect_equal(prod(fac$multiplicative), y1 / y0, tolerance = 1e-10)
    testthat::expect_equal(
      sum(fac$multiplicative_log),
      log(y1 / y0),
      tolerance = 1e-10
    )
  })
})

testthat::test_that("LMDI time-reversal antisymmetry holds under simultaneous sector entry and exit", {
  # Sector "coal" exits to zero, "solar" enters from zero, "gas" persists.
  df_fwd <- tibble::tribble(
    ~year, ~sector, ~activity, ~emissions,
    2010L, "coal",  300,       180,
    2010L, "gas",   500,       150,
    2010L, "solar", 0,         0,
    2015L, "coal",  0,         0,
    2015L, "gas",   620,       155,
    2015L, "solar", 280,       28
  )
  df_rev <- dplyr::mutate(
    df_fwd,
    year = dplyr::if_else(.data$year == 2010L, 2015L, 2010L)
  )

  res_fwd <- whep::calculate_lmdi(
    df_fwd,
    identity = .inv_struct_id,
    output_format = "total",
    zero_method = "limit",
    verbose = FALSE
  ) |>
    dplyr::arrange(.data$component_type, .data$factor_label)

  res_rev <- whep::calculate_lmdi(
    df_rev,
    identity = .inv_struct_id,
    output_format = "total",
    zero_method = "limit",
    verbose = FALSE
  ) |>
    dplyr::arrange(.data$component_type, .data$factor_label)

  testthat::expect_identical(res_fwd$factor_label, res_rev$factor_label)
  testthat::expect_equal(
    res_fwd$additive,
    -res_rev$additive,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    res_fwd$multiplicative * res_rev$multiplicative,
    rep(1, nrow(res_fwd)),
    tolerance = 1e-11
  )
  testthat::expect_equal(
    res_fwd$multiplicative_log,
    -res_rev$multiplicative_log,
    tolerance = 1e-11
  )

  # Weighted-ratio time reversal: Kitagawa and LMDI negate themselves;
  # weights_first and ratios_first cross-negate each other.
  wr_fwd <- tibble::tribble(
    ~year, ~grp, ~num, ~den,
    2000L, "a",  180,  30,
    2000L, "b",  520,  40,
    2000L, "c",  90,   30,
    2020L, "a",  270,  45,
    2020L, "b",  480,  30,
    2020L, "c",  200,  50
  )
  wr_rev <- dplyr::mutate(
    wr_fwd,
    year = dplyr::if_else(.data$year == 2000L, 2020L, 2000L)
  )
  out_fwd <- whep::decompose_weighted_ratio(
    wr_fwd,
    year,
    grp,
    num / den,
    method = "all"
  ) |>
    dplyr::filter(.data$component_type == "summary")
  out_rev <- whep::decompose_weighted_ratio(
    wr_rev,
    year,
    grp,
    num / den,
    method = "all"
  ) |>
    dplyr::filter(.data$component_type == "summary")

  purrr::walk(c("kitagawa", "lmdi"), function(m) {
    f_row <- dplyr::filter(out_fwd, .data$method == m)
    r_row <- dplyr::filter(out_rev, .data$method == m)
    testthat::expect_equal(
      f_row$between_contribution,
      -r_row$between_contribution,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      f_row$within_contribution,
      -r_row$within_contribution,
      tolerance = 1e-12
    )
    testthat::expect_equal(
      f_row$between_contribution + f_row$within_contribution,
      f_row$total_change,
      tolerance = 1e-12
    )
  })

  wf_fwd <- dplyr::filter(out_fwd, .data$method == "weights_first")
  rf_rev <- dplyr::filter(out_rev, .data$method == "ratios_first")
  rf_fwd <- dplyr::filter(out_fwd, .data$method == "ratios_first")
  wf_rev <- dplyr::filter(out_rev, .data$method == "weights_first")
  testthat::expect_equal(
    wf_fwd$between_contribution,
    -rf_rev$between_contribution,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    rf_fwd$within_contribution,
    -wf_rev$within_contribution,
    tolerance = 1e-12
  )
})

testthat::test_that("LMDI satisfies scale invariance, target homogeneity, and sector-splitting invariance", {
  # 1. Conjugate 4-factor rescaling leaves all Kaya effects strictly invariant.
  kaya <- .inv_lmdi_kaya()
  base_kaya <- whep::calculate_lmdi(
    kaya,
    identity = "emissions:pop*affluence*energy_int*carbon_int",
    .by = "region",
    periods = c(2000L, 2015L),
    output_format = "total",
    verbose = FALSE
  )
  scaled_kaya <- kaya |>
    dplyr::mutate(
      pop = .data$pop * 1e-3,
      affluence = .data$affluence * 40,
      energy_int = .data$energy_int * 25,
      carbon_int = .data$carbon_int / (1e-3 * 40 * 25)
    ) |>
    whep::calculate_lmdi(
      identity = "emissions:pop*affluence*energy_int*carbon_int",
      .by = "region",
      periods = c(2000L, 2015L),
      output_format = "total",
      verbose = FALSE
    )
  testthat::expect_equal(
    scaled_kaya$additive,
    base_kaya$additive,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    scaled_kaya$multiplicative,
    base_kaya$multiplicative,
    tolerance = 1e-11
  )

  # 2. Structural denominator scale invariance and degree-1 target homogeneity
  #    with an entering zero sector present.
  panel <- tibble::tribble(
    ~year, ~sector, ~activity, ~emissions,
    2010L, "s1",    400,       80,
    2010L, "s2",    200,       60,
    2010L, "s3",    0,         0,
    2015L, "s1",    450,       72,
    2015L, "s2",    180,       63,
    2015L, "s3",    120,       18
  )
  base_str <- whep::calculate_lmdi(
    panel,
    identity = .inv_struct_id,
    output_format = "total",
    zero_method = "limit",
    verbose = FALSE
  )
  purrr::walk(c(1e-4, 3.7, 1e5), function(k_act) {
    res_act <- panel |>
      dplyr::mutate(activity = .data$activity * k_act) |>
      whep::calculate_lmdi(
        identity = .inv_struct_id,
        output_format = "total",
        zero_method = "limit",
        verbose = FALSE
      )
    testthat::expect_equal(
      res_act$additive,
      base_str$additive,
      tolerance = 1e-11
    )
    testthat::expect_equal(
      res_act$multiplicative,
      base_str$multiplicative,
      tolerance = 1e-11
    )
  })

  lambda <- 12.5
  res_tgt <- panel |>
    dplyr::mutate(emissions = .data$emissions * lambda) |>
    whep::calculate_lmdi(
      identity = .inv_struct_id,
      output_format = "total",
      zero_method = "limit",
      verbose = FALSE
    )
  testthat::expect_equal(
    res_tgt$additive,
    lambda * base_str$additive,
    tolerance = 1e-10
  )
  testthat::expect_equal(
    res_tgt$multiplicative,
    base_str$multiplicative,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    res_tgt$multiplicative_log,
    base_str$multiplicative_log,
    tolerance = 1e-11
  )

  # 3. Aggregation consistency (proportional sector-splitting invariance):
  #    splitting sector "s1" into three homogeneous sub-sectors with constant
  #    shares (0.2, 0.3, 0.5) leaves every aggregate LMDI effect unchanged.
  s1_rows <- dplyr::filter(panel, .data$sector == "s1")
  split_s1 <- purrr::map2(
    c("s1_a", "s1_b", "s1_c"),
    c(0.2, 0.3, 0.5),
    function(nm, sh) {
      dplyr::mutate(
        s1_rows,
        sector = nm,
        activity = .data$activity * sh,
        emissions = .data$emissions * sh
      )
    }
  ) |>
    dplyr::bind_rows()
  panel_split <- dplyr::bind_rows(
    dplyr::filter(panel, .data$sector != "s1"),
    split_s1
  )
  res_split <- whep::calculate_lmdi(
    panel_split,
    identity = .inv_struct_id,
    output_format = "total",
    zero_method = "limit",
    verbose = FALSE
  )
  testthat::expect_equal(
    res_split$additive,
    base_str$additive,
    tolerance = 1e-11
  )
  testthat::expect_equal(
    res_split$multiplicative,
    base_str$multiplicative,
    tolerance = 1e-11
  )
})

testthat::test_that("LMDI zero-value and single-group boundaries satisfy exact closure and collapse", {
  # 1. Single-sector structural decomposition collapses exactly to 2-factor
  #    aggregate decomposition with zero structure effect.
  df_1sec <- tibble::tribble(
    ~year, ~sector, ~activity, ~emissions,
    2010L, "only",  120,       24,
    2011L, "only",  180,       45
  )
  res_struct1 <- whep::calculate_lmdi(
    df_1sec,
    identity = .inv_struct_id,
    output_format = "total",
    verbose = FALSE
  )
  res_agg2 <- whep::calculate_lmdi(
    df_1sec,
    identity = "emissions:activity*(emissions/activity)",
    output_format = "total",
    verbose = FALSE
  )
  share_row <- dplyr::filter(
    res_struct1,
    .data$factor_label == "activity[sector]/activity"
  )
  testthat::expect_equal(share_row$additive, 0, tolerance = 1e-14)
  testthat::expect_equal(share_row$multiplicative, 1, tolerance = 1e-14)
  testthat::expect_equal(
    dplyr::filter(res_struct1, .data$factor_label == "activity")$additive,
    dplyr::filter(res_agg2, .data$factor_label == "activity")$additive,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    dplyr::filter(
      res_struct1,
      .data$factor_label == "emissions[sector]/activity[sector]"
    )$additive,
    dplyr::filter(
      res_agg2,
      .data$factor_label == "emissions/activity"
    )$additive,
    tolerance = 1e-12
  )

  # 2. Single .by group matches ungrouped (.by = NULL) identically.
  df_1by <- dplyr::mutate(df_1sec, country = "ESP")
  res_1by <- whep::calculate_lmdi(
    df_1by,
    identity = .inv_struct_id,
    .by = "country",
    output_format = "total",
    verbose = FALSE
  )
  testthat::expect_equal(
    res_1by$additive,
    res_struct1$additive,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    res_1by$multiplicative,
    res_struct1$multiplicative,
    tolerance = 1e-14
  )

  # 3. Single-group all-zero start, all-zero end, and all-zero both under
  #    zero_method = "limit" close additively and satisfy time reversal.
  df_01 <- tibble::tribble(
    ~year, ~sector, ~activity, ~emissions,
    2010L, "only",  0,         0,
    2011L, "only",  150,       36
  )
  df_10 <- tibble::tribble(
    ~year, ~sector, ~activity, ~emissions,
    2010L, "only",  150,       36,
    2011L, "only",  0,         0
  )
  df_00 <- tibble::tribble(
    ~year, ~sector, ~activity, ~emissions,
    2010L, "only",  0,         0,
    2011L, "only",  0,         0
  )
  r01 <- whep::calculate_lmdi(
    df_01,
    identity = .inv_struct_id,
    zero_method = "limit",
    verbose = FALSE
  )
  r10 <- whep::calculate_lmdi(
    df_10,
    identity = .inv_struct_id,
    zero_method = "limit",
    verbose = FALSE
  )
  r00 <- whep::calculate_lmdi(
    df_00,
    identity = .inv_struct_id,
    zero_method = "limit",
    verbose = FALSE
  )
  f01 <- dplyr::filter(r01, .data$component_type == "factor")
  f10 <- dplyr::filter(r10, .data$component_type == "factor")
  f00 <- dplyr::filter(r00, .data$component_type == "factor")

  testthat::expect_equal(sum(f01$additive), 36, tolerance = 1e-12)
  testthat::expect_equal(sum(f10$additive), -36, tolerance = 1e-12)
  testthat::expect_equal(f01$additive, -f10$additive, tolerance = 1e-12)
  testthat::expect_true(all(f00$additive == 0))

  # 4. Single-group and zero-numerator boundaries in decompose_weighted_ratio.
  wr_1grp <- tibble::tribble(
    ~year, ~grp, ~num, ~den,
    2000L, "g1", 100,  50,
    2010L, "g1", 210,  70
  )
  out_1grp <- whep::decompose_weighted_ratio(
    wr_1grp,
    year,
    grp,
    num / den,
    method = "all"
  ) |>
    dplyr::filter(.data$component_type == "summary")
  testthat::expect_true(all(abs(out_1grp$between_contribution) < 1e-14))
  testthat::expect_equal(
    out_1grp$within_contribution,
    rep(1, nrow(out_1grp)),
    tolerance = 1e-12
  )

  wr_zero <- tibble::tribble(
    ~year, ~grp, ~num, ~den,
    2000L, "a",  0,    50,
    2000L, "b",  100,  50,
    2010L, "a",  40,   40,
    2010L, "b",  120,  60
  )
  purrr::walk(c("kitagawa", "weights_first", "ratios_first"), function(m) {
    res_z <- whep::decompose_weighted_ratio(
      wr_zero,
      year,
      grp,
      num / den,
      method = m
    ) |>
      dplyr::filter(.data$component_type == "summary")
    testthat::expect_equal(
      res_z$between_contribution + res_z$within_contribution,
      res_z$total_change,
      tolerance = 1e-12
    )
  })
  testthat::expect_error(
    whep::decompose_weighted_ratio(
      wr_zero,
      year,
      grp,
      num / den,
      method = "lmdi"
    ),
    class = "whep_ratio_zero"
  )
})

# ============================================================================
# 2. FOOD GINI MATHEMATICAL AXIOMS
# ============================================================================

testthat::test_that("Food Gini satisfies [0, 1] bounds and exact pairwise/closed-form identities", {
  # Multi-year, unequal-population fixture including ties and skewness.
  x <- tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day, ~population,
    1990L, "AUS-1901-2025", 105.0,              17,
    1990L, "BWA-1966-2025", 52.0,               1.3,
    1990L, "ESP-1800-2025", 98.5,               39,
    1990L, "IND-1947-2025", 52.0,               870,
    1990L, "NGA-1960-2025", 41.0,               95,
    2010L, "AUS-1901-2025", 112.0,              22,
    2010L, "BWA-1966-2025", 64.0,               2.0,
    2010L, "ESP-1800-2025", 104.0,              47,
    2010L, "IND-1947-2025", 59.0,               1240,
    2010L, "NGA-1960-2025", 55.0,               160
  )
  out <- whep::calculate_food_gini(x)
  testthat::expect_true(all(out$gini >= 0 & out$gini <= 1))

  # Independent check against the order-free double-sum formula.
  purrr::walk(c(1990L, 2010L), function(yr) {
    sub <- dplyr::filter(x, .data$year == yr)
    expected <- .inv_gini_pairwise(sub$protein_g_cap_day, sub$population)
    got <- dplyr::filter(out, .data$year == yr)$gini
    testthat::expect_equal(got, expected, tolerance = 1e-14)
  })

  # Exact 2-country closed form: p_H * p_L * (v_H - v_L) / (P * total_mass).
  two <- tibble::tribble(
    ~year, ~polity_code,    ~protein_g_cap_day, ~population,
    2000L, "AUS-1901-2025", 95,                 30,
    2000L, "BWA-1966-2025", 35,                 70
  )
  g_two <- whep::calculate_food_gini(two)$gini
  expected_two <- (30 * 70 * (95 - 35)) / (100 * (30 * 95 + 70 * 35))
  testthat::expect_equal(g_two, expected_two, tolerance = 1e-14)

  # Extreme concentration: 1 positive holder with pop share p_1 / P gives
  # G = 1 - p_1 / P, approaching 1 monotonically as n increases.
  ns <- c(2L, 5L, 20L, 100L)
  g_conc <- vapply(
    ns,
    function(n) {
      tbl <- tibble::tibble(
        year = 2000L,
        protein_g_cap_day = c(80, rep(0, n - 1L)),
        population = rep(10, n)
      )
      whep::calculate_food_gini(tbl)$gini
    },
    numeric(1L)
  )
  testthat::expect_equal(g_conc, (ns - 1) / ns, tolerance = 1e-14)
  testthat::expect_true(all(diff(g_conc) > 0))
  testthat::expect_true(all(g_conc >= 0 & g_conc <= 1))
})

testthat::test_that("Food Gini is identically zero on equal, single-country, and zero-pop-augmented distributions", {
  # Equal per-capita intake across heterogeneous populations & scales.
  purrr::walk(c(1e-4, 42.5, 1e6), function(lvl) {
    eq_unequal_pop <- tibble::tibble(
      year = 2000L,
      protein_g_cap_day = rep(lvl, 6L),
      population = c(1, 5, 17, 120, 450, 1200)
    )
    testthat::expect_identical(
      whep::calculate_food_gini(eq_unequal_pop)$gini,
      0
    )
  })

  # Single-country distribution is trivially equal (G = 0).
  single <- tibble::tibble(
    year = 2000L,
    protein_g_cap_day = 73.2,
    population = 5e7
  )
  testthat::expect_identical(whep::calculate_food_gini(single)$gini, 0)

  # Zero-population outlier row has zero weight and leaves Gini unchanged.
  eq_with_zero_pop <- tibble::tribble(
    ~year, ~protein_g_cap_day, ~population,
    2000L, 50,                 100,
    2000L, 50,                 200,
    2000L, 9999,               0
  )
  testthat::expect_identical(
    whep::calculate_food_gini(eq_with_zero_pop)$gini,
    0
  )

  uneq_base <- tibble::tribble(
    ~year, ~protein_g_cap_day, ~population,
    2000L, 30,                 40,
    2000L, 70,                 60,
    2000L, 110,                20
  )
  uneq_plus_zero <- dplyr::bind_rows(
    uneq_base,
    tibble::tibble(year = 2000L, protein_g_cap_day = 500, population = 0)
  )
  testthat::expect_equal(
    whep::calculate_food_gini(uneq_plus_zero)$gini,
    whep::calculate_food_gini(uneq_base)$gini,
    tolerance = 1e-14
  )
})

testthat::test_that("Food Gini obeys Pigou-Dalton transfer axiom for equal and unequal populations", {
  # 1. Equal populations: escalating regressive transfers from poorer (20)
  #    to richer (80) strictly increase Gini while conserving total mass.
  make_eq_pop <- function(delta) {
    tibble::tribble(
      ~year, ~polity_code,    ~protein_g_cap_day, ~population,
      2000L, "A",             20 - delta,         100,
      2000L, "B",             45,                 100,
      2000L, "C",             60,                 100,
      2000L, "D",             80 + delta,         100
    )
  }
  d0 <- make_eq_pop(0)
  d1 <- make_eq_pop(3)
  d2 <- make_eq_pop(10)
  testthat::expect_equal(
    sum(d0$protein_g_cap_day * d0$population),
    sum(d2$protein_g_cap_day * d2$population)
  )
  g0 <- whep::calculate_food_gini(d0)$gini
  g1 <- whep::calculate_food_gini(d1)$gini
  g2 <- whep::calculate_food_gini(d2)$gini
  testthat::expect_lt(g0, g1)
  testthat::expect_lt(g1, g2)
  testthat::expect_true(all(c(g0, g1, g2) > 0 & c(g0, g1, g2) < 1))

  # 2. Unequal populations: mass-conserving transfer of delta total units
  #    between poor (pop = 80, v = 35) and rich (pop = 20, v = 90).
  base_un <- tibble::tribble(
    ~year, ~polity_code, ~protein_g_cap_day, ~population,
    2000L, "poor",       35,                 80,
    2000L, "mid1",       50,                 50,
    2000L, "mid2",       68,                 40,
    2000L, "rich",       90,                 20
  )
  delta_mass <- 400 # removes 5 g/cap/day from poor, adds 20 g/cap/day to rich
  regressive <- base_un |>
    dplyr::mutate(
      protein_g_cap_day = dplyr::case_when(
        .data$polity_code == "poor" ~
          .data$protein_g_cap_day - delta_mass / .data$population,
        .data$polity_code == "rich" ~
          .data$protein_g_cap_day + delta_mass / .data$population,
        .default = .data$protein_g_cap_day
      )
    )
  # Rank-preserving progressive transfer in the opposite direction
  delta_prog <- 160 # +2 g/cap/day to poor (37), -8 g/cap/day from rich (82)
  progressive <- base_un |>
    dplyr::mutate(
      protein_g_cap_day = dplyr::case_when(
        .data$polity_code == "poor" ~
          .data$protein_g_cap_day + delta_prog / .data$population,
        .data$polity_code == "rich" ~
          .data$protein_g_cap_day - delta_prog / .data$population,
        .default = .data$protein_g_cap_day
      )
    )

  # Total supply mass and world mean per-capita supply are strictly conserved.
  m_base <- sum(base_un$protein_g_cap_day * base_un$population)
  testthat::expect_equal(
    sum(regressive$protein_g_cap_day * regressive$population),
    m_base
  )
  testthat::expect_equal(
    sum(progressive$protein_g_cap_day * progressive$population),
    m_base
  )

  g_base <- whep::calculate_food_gini(base_un)$gini
  g_reg <- whep::calculate_food_gini(regressive)$gini
  g_prog <- whep::calculate_food_gini(progressive)$gini
  testthat::expect_lt(g_prog, g_base)
  testthat::expect_lt(g_base, g_reg)
})

testthat::test_that("Food Gini satisfies population-scale, intake-scale, permutation, and USSR-split invariance", {
  base <- tibble::tribble(
    ~year, ~polity_code,     ~protein_g_cap_day, ~population,
    1990L, "F228-1945-1991", 82.0,               290,
    1990L, "AUS-1901-2025",  105.0,              17,
    1990L, "IND-1947-2025",  52.0,               870,
    1990L, "NGA-1960-2025",  41.0,               95,
    1995L, "F228-1945-1991", 78.0,               285,
    1995L, "AUS-1901-2025",  108.0,              18,
    1995L, "IND-1947-2025",  55.0,               960,
    1995L, "NGA-1960-2025",  46.0,               108
  )
  g_base <- whep::calculate_food_gini(base)

  # 1. Population-scale invariance (k * pop) across 12 orders of magnitude.
  purrr::walk(c(1e-6, 0.37, 17, 1e6), function(k_pop) {
    g_pop <- base |>
      dplyr::mutate(population = .data$population * k_pop) |>
      whep::calculate_food_gini()
    testthat::expect_equal(g_pop$gini, g_base$gini, tolerance = 1e-14)
  })

  # 2. Income/intake-scale invariance (k * intake), including unit conversion
  #    from g/cap/day to kg/cap/year (365 / 1000).
  purrr::walk(c(1e-5, 365 / 1000, 2.5, 1e5), function(k_val) {
    g_val <- base |>
      dplyr::mutate(protein_g_cap_day = .data$protein_g_cap_day * k_val) |>
      whep::calculate_food_gini()
    testthat::expect_equal(g_val$gini, g_base$gini, tolerance = 1e-14)
  })

  # 3. Year-specific joint scaling of both population and intake.
  g_joint <- base |>
    dplyr::mutate(
      population = dplyr::if_else(
        .data$year == 1990L,
        .data$population * 0.013,
        .data$population * 9400
      ),
      protein_g_cap_day = dplyr::if_else(
        .data$year == 1990L,
        .data$protein_g_cap_day * 7.2,
        .data$protein_g_cap_day * 0.004
      )
    ) |>
    whep::calculate_food_gini()
  testthat::expect_equal(g_joint$gini, g_base$gini, tolerance = 1e-14)

  # 4. Row-order permutation invariance (interleaved years and reversed order).
  perm_idx <- c(5L, 2L, 8L, 1L, 6L, 4L, 7L, 3L)
  g_perm <- whep::calculate_food_gini(base[perm_idx, ])
  testthat::expect_equal(
    dplyr::arrange(g_perm, .data$year),
    dplyr::arrange(g_base, .data$year),
    tolerance = 1e-14
  )

  # 5. Dalton population-replication principle & USSR disaggregation invariance:
  #    splitting a polity into successor states inheriting its per-capita intake
  #    with pop_share summing to 1 leaves the between-country Gini identical.
  ussr_shares <- tibble::tribble(
    ~ussr_polity_code, ~successor_polity_code, ~pop_share,
    "F228-1945-1991",  "RUS-1991-2014",        0.52,
    "F228-1945-1991",  "UKR-1991-2014",        0.18,
    "F228-1945-1991",  "KAZ-1991-2025",        0.15,
    "F228-1945-1991",  "UZB-1991-2025",        0.15
  )
  split_tbl <- whep::disaggregate_ussr(base, ussr_shares, cutoff_year = 1992L)
  g_split <- whep::calculate_food_gini(split_tbl)
  testthat::expect_equal(g_split$gini, g_base$gini, tolerance = 1e-14)

  # Exact 3x population replication leaves Gini invariant.
  replicated <- dplyr::bind_rows(base, base, base)
  g_rep <- whep::calculate_food_gini(replicated)
  testthat::expect_equal(g_rep$gini, g_base$gini, tolerance = 1e-14)
})

testthat::test_that("Food Gini aborts on missing columns or invalid types and handles empty inputs", {
  valid <- tibble::tribble(
    ~year, ~protein_g_cap_day, ~population,
    2000L, 40,                 100,
    2000L, 80,                 100
  )

  # Dropping each required column aborts cleanly.
  purrr::walk(c("year", "protein_g_cap_day", "population"), function(col) {
    testthat::expect_error(
      whep::calculate_food_gini(dplyr::select(valid, -dplyr::all_of(col))),
      col
    )
  })

  # Non-data-frame and non-numeric column inputs abort with typed error class.
  testthat::expect_error(
    whep::calculate_food_gini(as.list(valid)),
    class = "whep_food_gini_invalid_input"
  )
  testthat::expect_error(
    whep::calculate_food_gini(dplyr::mutate(valid, protein_g_cap_day = "40")),
    class = "whep_food_gini_invalid_input"
  )
  testthat::expect_error(
    whep::calculate_food_gini(dplyr::mutate(valid, population = "100")),
    class = "whep_food_gini_invalid_input"
  )

  # Empty 0-row input and all-NA input return clean 0-row typed tibble.
  out_empty <- whep::calculate_food_gini(valid[0, ])
  testthat::expect_identical(nrow(out_empty), 0L)
  testthat::expect_named(out_empty, c("year", "gini"))
  testthat::expect_type(out_empty$gini, "double")

  all_na <- tibble::tribble(
    ~year, ~protein_g_cap_day, ~population,
    2000L, NA_real_,           100,
    2001L, 60,                 NA_real_
  )
  out_na <- whep::calculate_food_gini(all_na)
  testthat::expect_identical(nrow(out_na), 0L)
  testthat::expect_named(out_na, c("year", "gini"))
})

# ============================================================================
# 3. SJOS-N BOUNDARY / CLASSIFICATION INVARIANTS & ABORT PATHS
# ============================================================================

testthat::test_that("SJOS-N nourishment normalization is continuous, strictly monotone, and jointly scale-invariant", {
  nt <- whep::nourishment_thresholds
  fl <- nt$value[nt$metric == "protein" & nt$bound == "floor"]
  ce <- nt$value[nt$metric == "protein" & nt$bound == "ceiling"]
  eps <- 1e-7
  vals <- c(
    0,
    20,
    fl - eps,
    fl,
    fl + eps,
    (fl + ce) / 2,
    ce - eps,
    ce,
    ce + eps,
    120,
    2 * ce
  )
  df <- tibble::tibble(
    polity_code = paste0("P", seq_along(vals)),
    protein_g_cap_day = vals
  )
  out <- whep::normalize_nourishment(df)

  # Exact boundary knot values and classes.
  testthat::expect_equal(out$value_norm[1L], 0, tolerance = 1e-14)
  testthat::expect_identical(out$nourish[1L], "Under")
  testthat::expect_equal(out$value_norm[4L], 1, tolerance = 1e-14)
  testthat::expect_identical(out$nourish[4L], "Adequate")
  testthat::expect_equal(out$value_norm[6L], 1.5, tolerance = 1e-14)
  testthat::expect_identical(out$nourish[6L], "Adequate")
  testthat::expect_equal(out$value_norm[8L], 2, tolerance = 1e-14)
  testthat::expect_identical(out$nourish[8L], "Over")
  testthat::expect_equal(out$value_norm[11L], 3, tolerance = 1e-14)
  testthat::expect_identical(out$nourish[11L], "Over")

  # Continuity across both floor and ceiling knots and strict monotonicity.
  testthat::expect_lt(abs(out$value_norm[3L] - 1), 1e-6)
  testthat::expect_lt(abs(out$value_norm[5L] - 1), 1e-6)
  testthat::expect_lt(abs(out$value_norm[7L] - 2), 1e-6)
  testthat::expect_lt(abs(out$value_norm[9L] - 2), 1e-6)
  testthat::expect_true(all(diff(out$value_norm) > 0))

  # Joint scale invariance: scaling supply and thresholds by k > 0 preserves
  # value_norm (to machine precision) and nourish across every regime.
  df_exact <- tibble::tibble(
    polity_code = paste0("Q", seq_len(7L)),
    protein_g_cap_day = c(0, 30, 60, 70, 80, 100, 160)
  )
  out_exact <- whep::normalize_nourishment(
    df_exact,
    thresholds = c(floor = 60, ceiling = 80)
  )
  purrr::walk(c(0.25, 2, 16), function(k) {
    out_k <- whep::normalize_nourishment(
      dplyr::mutate(df_exact, protein_g_cap_day = .data$protein_g_cap_day * k),
      thresholds = c(floor = 60 * k, ceiling = 80 * k)
    )
    testthat::expect_equal(
      out_k$value_norm,
      out_exact$value_norm,
      tolerance = 1e-14
    )
    testthat::expect_identical(out_k$nourish, out_exact$nourish)
  })
  purrr::walk(c(0.01, 3.5, 1000), function(k) {
    out_k <- whep::normalize_nourishment(
      dplyr::mutate(df, protein_g_cap_day = .data$protein_g_cap_day * k),
      thresholds = c(floor = fl * k, ceiling = ce * k)
    )
    testthat::expect_equal(out_k$value_norm, out$value_norm, tolerance = 1e-14)
  })
})

testthat::test_that("classify_sjos_n exhaustively partitions all 6 SJOS-N classes, conserves mass, and is order-invariant", {
  # Covers all 6 {Within_boundary, Exceedance} x {Under, Adequate, Over} cells,
  # including exact zero, negative signed exceedance, and tiny positive 1e-12.
  exc <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~exceedance_n_t, ~within_boundary_n_t, ~actual_n_t,
    2010L, "AUS-1901-2025", 2511L,          1e-12,           4.0 - 1e-12,          4.0,
    2010L, "AUS-1901-2025", 2513L,          0.0,             3.0,                  3.0,
    2010L, "BWA-1966-2025", 2511L,          5.5,             2.5,                  8.0,
    2010L, "BWA-1966-2025", 2513L,          -1.5,            0.5,                  -1.0,
    2010L, "ESP-1800-2025", 2511L,          7.0,             3.0,                  10.0,
    2010L, "ESP-1800-2025", 2513L,          0.0,             6.0,                  6.0
  )
  nour <- tibble::tribble(
    ~year, ~polity_code,    ~nourish,
    2010L, "AUS-1901-2025", "Over",
    2010L, "BWA-1966-2025", "Under",
    2010L, "ESP-1800-2025", "Adequate"
  )

  out <- whep::classify_sjos_n(exc, nour)

  # Exact 6-level Cartesian partition and level ordering.
  testthat::expect_identical(levels(out$sjos_class), whep::sjos_levels$level)
  testthat::expect_setequal(
    as.character(out$sjos_class),
    whep::sjos_levels$level
  )
  testthat::expect_identical(
    as.character(out$sjos_class),
    paste(out$boundary_side, out$nourish)
  )

  # Negative signed exceedance share stays Within_boundary; 1e-12 is Exceedance.
  neg_row <- dplyr::filter(
    out,
    .data$polity_code == "BWA-1966-2025",
    .data$item_cbs_code == 2513L
  )
  tiny_row <- dplyr::filter(
    out,
    .data$polity_code == "AUS-1901-2025",
    .data$item_cbs_code == 2511L
  )
  testthat::expect_identical(neg_row$boundary_side, "Within_boundary")
  testthat::expect_identical(tiny_row$boundary_side, "Exceedance")

  # Exact row-wise and total mass conservation through classification.
  testthat::expect_equal(
    out$exceedance_n_t + out$within_boundary_n_t,
    out$actual_n_t,
    tolerance = 1e-14
  )
  testthat::expect_equal(sum(out$actual_n_t), sum(exc$actual_n_t))
  testthat::expect_equal(sum(out$exceedance_n_t), sum(exc$exceedance_n_t))

  # Row-order permutation invariance across both inputs.
  out_perm <- whep::classify_sjos_n(
    exc[rev(seq_len(nrow(exc))), ],
    nour[c(3L, 1L, 2L), ]
  )
  testthat::expect_identical(
    dplyr::arrange(
      out_perm,
      .data$year,
      .data$polity_code,
      .data$item_cbs_code
    ),
    dplyr::arrange(out, .data$year, .data$polity_code, .data$item_cbs_code)
  )
})

testthat::test_that("SJOS-N boundary exceedance obeys mass conservation, clamp dominance, regime subadditivity, and scale equivariance", {
  sur <- .inv_sjos_surplus(with_regime = FALSE)
  crit <- .inv_sjos_critical()
  ag <- .inv_sjos_ag_land()
  nour <- .inv_sjos_nourish()

  # 1. Exact grid-to-country conservation and negative-critical clamp dominance.
  g_keep <- whep::build_n_boundary_exceedance(
    surplus = sur,
    critical = crit,
    land_use = "ara",
    resolution = "grid",
    negative_critical = "keep",
    actual_year = 2010L,
    critical_reference_year = 2010L
  )
  c_keep <- whep::build_n_boundary_exceedance(
    surplus = sur,
    critical = crit,
    land_use = "ara",
    resolution = "country",
    negative_critical = "keep",
    actual_year = 2010L,
    critical_reference_year = 2010L
  )
  g_clamp <- whep::build_n_boundary_exceedance(
    surplus = sur,
    critical = crit,
    land_use = "ara",
    resolution = "grid",
    negative_critical = "clamp",
    actual_year = 2010L,
    critical_reference_year = 2010L
  )

  # Exact grid-country conservation and row-wise accounting identity.
  testthat::expect_equal(
    g_keep$exceedance_n_t + g_keep$within_boundary_n_t,
    g_keep$actual_n_t,
    tolerance = 1e-13
  )
  testthat::expect_equal(
    sum(g_keep$actual_n_t),
    sum(c_keep$actual_n_t),
    tolerance = 1e-13
  )
  testthat::expect_equal(
    sum(g_keep$exceedance_n_t),
    sum(c_keep$exceedance_n_t),
    tolerance = 1e-13
  )
  testthat::expect_equal(
    sum(g_keep$within_boundary_n_t),
    sum(c_keep$within_boundary_n_t),
    tolerance = 1e-13
  )

  # Negative-critical clamp dominance:
  # actual is identical; exceedance_clamp <= exceedance_keep (strictly < on
  # the negative-critical cell); within_boundary_clamp >= within_boundary_keep
  # and >= 0 for non-negative surplus crops.
  testthat::expect_equal(
    g_clamp$actual_n_t,
    g_keep$actual_n_t,
    tolerance = 1e-14
  )
  testthat::expect_true(all(g_clamp$exceedance_n_t <= g_keep$exceedance_n_t))
  testthat::expect_lt(sum(g_clamp$exceedance_n_t), sum(g_keep$exceedance_n_t))
  testthat::expect_true(all(
    g_clamp$within_boundary_n_t >= g_keep$within_boundary_n_t
  ))
  testthat::expect_true(all(g_clamp$within_boundary_n_t >= -1e-14))
  testthat::expect_true(all(g_clamp$exceedance_n_t <= g_clamp$actual_n_t))

  # 2. Regime-separate subadditivity: overshoot_separate >= overshoot_netted
  #    with exact conservation of total actual_n_t.
  sur_reg <- .inv_sjos_surplus(with_regime = TRUE)
  g_net <- whep::build_n_boundary_exceedance(
    surplus = sur_reg,
    critical = crit,
    land_use = "ara",
    resolution = "grid",
    negative_critical = "clamp",
    regime_comparison = "netted",
    actual_year = 2010L,
    critical_reference_year = 2010L
  )
  g_sep <- whep::build_n_boundary_exceedance(
    surplus = sur_reg,
    critical = crit,
    land_use = "ara",
    resolution = "grid",
    negative_critical = "clamp",
    regime_comparison = "separate",
    actual_year = 2010L,
    critical_reference_year = 2010L
  )
  testthat::expect_equal(
    sum(g_sep$actual_n_t),
    sum(g_net$actual_n_t),
    tolerance = 1e-13
  )
  testthat::expect_gt(sum(g_sep$exceedance_n_t), sum(g_net$exceedance_n_t))

  # 3. Scale equivariance and beyond_share_cut monotonicity in
  #    build_n_boundary_country().
  k_scale <- 4.25
  g_scaled <- whep::build_n_boundary_exceedance(
    surplus = dplyr::mutate(
      sur,
      surplus_n_t = .data$surplus_n_t * k_scale,
      n_input_std_t = .data$n_input_std_t * k_scale,
      production_n_t = .data$production_n_t * k_scale
    ),
    critical = dplyr::mutate(crit, value = .data$value * k_scale),
    land_use = "ara",
    resolution = "grid",
    negative_critical = "clamp",
    actual_year = 2010L,
    critical_reference_year = 2010L
  )
  testthat::expect_equal(
    g_scaled$exceedance_n_t,
    k_scale * g_clamp$exceedance_n_t,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    g_scaled$within_boundary_n_t,
    k_scale * g_clamp$within_boundary_n_t,
    tolerance = 1e-12
  )

  nbc_base <- whep::build_n_boundary_country(
    g_clamp,
    sur,
    ag,
    nourishment = nour,
    beyond_share_cut = 0.5
  )
  nbc_scaled <- whep::build_n_boundary_country(
    g_scaled,
    dplyr::mutate(
      sur,
      surplus_n_t = .data$surplus_n_t * k_scale,
      n_input_std_t = .data$n_input_std_t * k_scale,
      production_n_t = .data$production_n_t * k_scale
    ),
    ag,
    nourishment = nour,
    beyond_share_cut = 0.5
  )
  testthat::expect_equal(
    nbc_base$diagnostics$exceedance_gap_n_t,
    0,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    nbc_base$diagnostics$overshoot_without_surplus_n_t,
    0,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    nbc_scaled$country$beyond_share,
    nbc_base$country$beyond_share,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    nbc_scaled$country$exceedance_share_of_positive_surplus,
    nbc_base$country$exceedance_share_of_positive_surplus,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    nbc_scaled$country$boundary_side,
    nbc_base$country$boundary_side
  )
  testthat::expect_identical(
    nbc_scaled$country$sjos_class,
    nbc_base$country$sjos_class
  )

  # Threshold monotonicity: raising beyond_share_cut only shrinks Exceedance.
  # AUS has beyond_share = 1.0 (both cells exceed under clamp); BWA has 0.0.
  # Test exact boundary equality on a country with beyond_share = 0.8 (AUS
  # on 2 cells: cell1 surplus 8 exceeding, cell2 surplus 2 within).
  crit_mix <- dplyr::mutate(
    crit,
    value = c(50, 30, 20)
  )
  g_mix <- whep::build_n_boundary_exceedance(
    surplus = sur,
    critical = crit_mix,
    land_use = "ara",
    resolution = "grid",
    negative_critical = "clamp",
    actual_year = 2010L,
    critical_reference_year = 2010L
  )
  # AUS has positive_surplus = 10, exceeding_surplus = 8 -> beyond_share = 0.8
  nbc_below <- whep::build_n_boundary_country(
    g_mix,
    sur,
    ag,
    beyond_share_cut = 0.79
  )
  nbc_equal <- whep::build_n_boundary_country(
    g_mix,
    sur,
    ag,
    beyond_share_cut = 0.8
  )
  nbc_above <- whep::build_n_boundary_country(
    g_mix,
    sur,
    ag,
    beyond_share_cut = 0.85
  )
  aus_below <- dplyr::filter(
    nbc_below$country,
    .data$polity_code == "AUS-1901-2025"
  )
  aus_equal <- dplyr::filter(
    nbc_equal$country,
    .data$polity_code == "AUS-1901-2025"
  )
  aus_above <- dplyr::filter(
    nbc_above$country,
    .data$polity_code == "AUS-1901-2025"
  )
  testthat::expect_equal(aus_equal$beyond_share, 0.8, tolerance = 1e-14)
  testthat::expect_identical(aus_below$boundary_side, "Exceedance")
  testthat::expect_identical(aus_equal$boundary_side, "Within_boundary")
  testthat::expect_identical(aus_above$boundary_side, "Within_boundary")
})

testthat::test_that("SJOS-N footprint obeys domestic-traded conservation, food dominance, scale linearity, and flow reversal", {
  flows <- tibble::tribble(
    ~year, ~origin_polity_code, ~origin_item, ~target_polity_code, ~target_item, ~target_fd, ~value,
    2010L, "AUS-1901-2025",     2511L,        "AUS-1901-2025",     2511L,        "food",     4.0,
    2010L, "AUS-1901-2025",     2511L,        "AUS-1901-2025",     2511L,        "feed",     2.5,
    2010L, "AUS-1901-2025",     2511L,        "BWA-1966-2025",     2511L,        "food",     3.5,
    2010L, "BWA-1966-2025",     2513L,        "AUS-1901-2025",     2513L,        "other",    1.5
  )
  orig_cls <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~nourish, ~boundary_side,    ~sjos_class,
    2010L, "AUS-1901-2025", 2511L,          "Over",   "Exceedance",      "Exceedance Over",
    2010L, "BWA-1966-2025", 2513L,          "Under",  "Within_boundary", "Within_boundary Under"
  )
  targ_cls <- .inv_sjos_nourish()

  fp <- whep::build_sjos_n_footprint(
    data = list(
      fp_flows = flows,
      origin_classes = orig_cls,
      target_classes = targ_cls
    )
  )

  # Exact domestic + traded partition and non-negative food subset dominance.
  dom_tot <- sum(
    fp$fp_all$impact_u[fp$fp_all$origin == "Domestic consumption"]
  )
  trd_tot <- sum(fp$fp_all$impact_u[fp$fp_all$origin == "Traded"])
  all_tot <- sum(fp$fp_all$impact_u)
  food_tot <- sum(fp$fp_food$impact_u)

  testthat::expect_equal(dom_tot + trd_tot, all_tot, tolerance = 1e-14)
  testthat::expect_equal(all_tot, sum(flows$value), tolerance = 1e-14)
  testthat::expect_gte(food_tot, 0)
  testthat::expect_lte(food_tot, all_tot)
  testthat::expect_equal(food_tot, 7.5, tolerance = 1e-14)

  # Exact linearity under positive flow scaling.
  k <- 6.4
  fp_k <- whep::build_sjos_n_footprint(
    data = list(
      fp_flows = dplyr::mutate(flows, value = .data$value * k),
      origin_classes = orig_cls,
      target_classes = targ_cls
    )
  )
  testthat::expect_equal(
    fp_k$fp_all$impact_u,
    k * fp$fp_all$impact_u,
    tolerance = 1e-13
  )
  testthat::expect_equal(
    fp_k$fp_food$impact_u,
    k * fp$fp_food$impact_u,
    tolerance = 1e-13
  )
  testthat::expect_equal(
    fp_k$target_class_diag$impact_u,
    k * fp$target_class_diag$impact_u,
    tolerance = 1e-13
  )
  testthat::expect_identical(fp_k$fp_all$origin, fp$fp_all$origin)
  testthat::expect_identical(
    fp_k$fp_all$target_nourish,
    fp$fp_all$target_nourish
  )

  # Reversing bilateral origin <-> target preserves domestic & traded totals.
  flows_swapped <- dplyr::rename(
    flows,
    origin_polity_code = "target_polity_code",
    target_polity_code = "origin_polity_code"
  )
  fp_swap <- whep::build_sjos_n_footprint(
    data = list(fp_flows = flows_swapped)
  )
  testthat::expect_equal(
    sum(
      fp_swap$fp_all$impact_u[fp_swap$fp_all$origin == "Domestic consumption"]
    ),
    dom_tot,
    tolerance = 1e-14
  )
  testthat::expect_equal(
    sum(fp_swap$fp_all$impact_u[fp_swap$fp_all$origin == "Traded"]),
    trd_tot,
    tolerance = 1e-14
  )
})

testthat::test_that("SJOS-N functions abort cleanly on missing required columns and empty inputs", {
  # 1. classify_sjos_n(): every required column missing aborts; empty inputs
  #    preserve typed schema and 6-level sjos_class factor.
  exc <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~exceedance_n_t, ~within_boundary_n_t, ~actual_n_t,
    2010L, "AUS-1901-2025", 2511L,          5.0,             3.0,                  8.0
  )
  nour <- .inv_sjos_nourish()

  purrr::walk(
    c(
      "year",
      "polity_code",
      "item_cbs_code",
      "exceedance_n_t",
      "within_boundary_n_t",
      "actual_n_t"
    ),
    function(col) {
      testthat::expect_error(
        whep::classify_sjos_n(dplyr::select(exc, -dplyr::all_of(col)), nour)
      )
    }
  )
  purrr::walk(c("year", "polity_code", "nourish"), function(col) {
    testthat::expect_error(
      whep::classify_sjos_n(exc, dplyr::select(nour, -dplyr::all_of(col)))
    )
  })

  out_empty_both <- whep::classify_sjos_n(exc[0, ], nour[0, ])
  testthat::expect_identical(nrow(out_empty_both), 0L)
  testthat::expect_identical(
    levels(out_empty_both$sjos_class),
    whep::sjos_levels$level
  )

  out_empty_nour <- whep::classify_sjos_n(exc, nour[0, ])
  testthat::expect_identical(nrow(out_empty_nour), 1L)
  testthat::expect_identical(out_empty_nour$boundary_side, "Exceedance")
  testthat::expect_true(is.na(out_empty_nour$nourish))
  testthat::expect_true(is.na(out_empty_nour$sjos_class))

  # 2. build_sjos_n_footprint(): missing columns abort; 0-row flows return
  #    clean typed 0-row outputs.
  flows <- tibble::tribble(
    ~year, ~origin_polity_code, ~origin_item, ~target_polity_code, ~target_item, ~target_fd, ~value,
    2010L, "AUS-1901-2025",     2511L,        "BWA-1966-2025",     2511L,        "food",     2.0
  )
  purrr::walk(
    c(
      "year",
      "origin_polity_code",
      "origin_item",
      "target_polity_code",
      "target_item",
      "target_fd",
      "value"
    ),
    function(col) {
      testthat::expect_error(
        whep::build_sjos_n_footprint(
          data = list(fp_flows = dplyr::select(flows, -dplyr::all_of(col)))
        )
      )
    }
  )
  orig_cls <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~nourish,
    2010L, "AUS-1901-2025", 2511L,          "Over"
  )
  purrr::walk(c("year", "polity_code", "item_cbs_code"), function(col) {
    testthat::expect_error(
      whep::build_sjos_n_footprint(
        data = list(
          fp_flows = flows,
          origin_classes = dplyr::select(orig_cls, -dplyr::all_of(col))
        )
      )
    )
  })
  purrr::walk(c("year", "polity_code", "nourish"), function(col) {
    testthat::expect_error(
      whep::build_sjos_n_footprint(
        data = list(
          fp_flows = flows,
          target_classes = dplyr::select(nour, -dplyr::all_of(col))
        )
      )
    )
  })

  fp_empty <- whep::build_sjos_n_footprint(
    data = list(fp_flows = flows[0, ], target_classes = nour[0, ])
  )
  testthat::expect_identical(nrow(fp_empty$fp_all), 0L)
  testthat::expect_identical(nrow(fp_empty$fp_food), 0L)
  testthat::expect_identical(nrow(fp_empty$target_class_diag), 0L)

  # 3. build_n_boundary_exceedance(): NULL, empty, and missing columns abort.
  sur <- .inv_sjos_surplus()
  crit <- .inv_sjos_critical()

  testthat::expect_error(
    whep::build_n_boundary_exceedance(surplus = NULL, critical = crit)
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(surplus = sur, critical = NULL)
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surplus = sur[0, ],
      critical = crit,
      actual_year = 2010L,
      critical_reference_year = 2010L
    )
  )
  testthat::expect_error(
    whep::build_n_boundary_exceedance(
      surplus = sur,
      critical = crit[0, ],
      actual_year = 2010L,
      critical_reference_year = 2010L
    )
  )
  purrr::walk(
    c("lon", "lat", "polity_code", "item_cbs_code", "year", "area_ha"),
    function(col) {
      testthat::expect_error(
        whep::build_n_boundary_exceedance(
          surplus = dplyr::select(sur, -dplyr::all_of(col)),
          critical = crit,
          actual_year = 2010L,
          critical_reference_year = 2010L
        )
      )
    }
  )
  purrr::walk(
    c("lon", "lat", "source_area_ha"),
    function(col) {
      testthat::expect_error(
        whep::build_n_boundary_exceedance(
          surplus = sur,
          critical = dplyr::select(crit, -dplyr::all_of(col)),
          actual_year = 2010L,
          critical_reference_year = 2010L
        )
      )
    }
  )
  testthat::expect_error(
    suppressWarnings(whep::build_n_boundary_exceedance(
      surplus = sur,
      critical = dplyr::select(crit, -"value"),
      actual_year = 2010L,
      critical_reference_year = 2010L
    ))
  )

  # 4. build_n_boundary_country(): empty exceedance and missing columns abort.
  grid_ok <- whep::build_n_boundary_exceedance(
    surplus = sur,
    critical = crit,
    land_use = "ara",
    resolution = "grid",
    actual_year = 2010L,
    critical_reference_year = 2010L
  )
  ag <- .inv_sjos_ag_land()
  testthat::expect_error(
    whep::build_n_boundary_country(grid_ok[0, ], sur, ag),
    class = "whep_nbc_no_crop_rows"
  )
  testthat::expect_error(
    whep::build_n_boundary_country(
      dplyr::select(grid_ok, -"exceedance_n_t"),
      sur,
      ag
    )
  )
  testthat::expect_error(
    whep::build_n_boundary_country(
      grid_ok,
      dplyr::select(sur, -"n_input_std_t"),
      ag
    )
  )
  testthat::expect_error(
    whep::build_n_boundary_country(
      grid_ok,
      sur,
      dplyr::select(ag, -"area_ha")
    )
  )
  testthat::expect_error(
    whep::build_n_boundary_country(
      grid_ok,
      sur,
      ag,
      nourishment = dplyr::select(nour, -"nourish")
    )
  )

  # 5. build_sjos_nitrogen(): empty data list, non-list, and missing balance
  #    columns abort offline.
  testthat::expect_error(whep::build_sjos_nitrogen(data = list()))
  testthat::expect_error(whep::build_sjos_nitrogen(data = sur))
  testthat::expect_error(
    whep::build_sjos_nitrogen(
      data = list(balance = tibble::tibble(year = 2010L))
    )
  )
})
