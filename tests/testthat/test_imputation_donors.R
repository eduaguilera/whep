# Offline tests for Phase 2 donor-hierarchy imputation and overlap splicing

testthat::test_that("fill_donor_share falls back cleanly across L1 to L5 via polity_regions", {
  # Canonical polity_code values resolved solely via whep::polity_regions:
  # Southern Europe (OECD Europe, Europe): ESP, PRT, ITA, GRC
  # Western Europe  (OECD Europe, Europe): FRA, DEU, BEL
  # Eastern Europe  (Eastern Europe, Europe): POL, HUN, CZE
  # Non-Europe (global): USA, BRA, CHN

  # L1: same polity, sibling cereals auto-resolved from whep::items_prod_full
  l1_df <- tibble::tribble(
    ~polity_code,    ~item_prod_code, ~year, ~yield,
    "ESP-1800-2025", "15",            2020L, NA_real_,
    "ESP-1800-2025", "44",            2020L, 3.0,
    "ESP-1800-2025", "71",            2020L, 4.0,
    "ESP-1800-2025", "75",            2020L, 5.0,
    "PRT-1800-2025", "15",            2020L, 9.0,
    "ITA-1947-2025", "15",            2020L, 9.0,
    "GRC-1947-2025", "15",            2020L, 9.0
  )
  res_l1 <- fill_donor_share(
    l1_df,
    yield,
    method = "ratio_of_sums",
    options = list(item_col = "item_prod_code", min_donors = 3L)
  )
  esp_l1 <- res_l1 |>
    dplyr::filter(
      .data$polity_code == "ESP-1800-2025",
      .data$item_prod_code == "15"
    )
  testthat::expect_equal(esp_l1$donor_level, "L1_item_group")
  testthat::expect_equal(esp_l1$n_donors, 3L)
  testthat::expect_equal(esp_l1$yield, 4.0, tolerance = 1e-12)
  testthat::expect_equal(esp_l1$method_donor, "ratio_of_sums")

  # L2: Southern Europe (region_un_sub), ignoring Western Europe / Global
  l2_df <- tibble::tribble(
    ~polity_code,    ~year, ~yield,
    "ESP-1800-2025", 2020L, NA_real_,
    "PRT-1800-2025", 2020L, 3.0,
    "ITA-1947-2025", 2020L, 3.6,
    "GRC-1947-2025", 2020L, 4.2,
    "FRA-1919-2025", 2020L, 8.0,
    "USA-1959-2025", 2020L, 10.0
  )
  res_l2 <- fill_donor_share(l2_df, yield, options = list(min_donors = 3L))
  esp_l2 <- res_l2 |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp_l2$donor_level, "L2_region_un_sub")
  testthat::expect_equal(esp_l2$n_donors, 3L)
  testthat::expect_equal(esp_l2$yield, 3.6, tolerance = 1e-12)

  # L3: only 2 Southern Europe peers -> falls back to OECD Europe (region)
  l3_df <- tibble::tribble(
    ~polity_code,    ~year, ~yield,
    "ESP-1800-2025", 2020L, NA_real_,
    "PRT-1800-2025", 2020L, 2.0,
    "ITA-1947-2025", 2020L, 4.0,
    "FRA-1919-2025", 2020L, 6.0,
    "DEU-1990-2025", 2020L, 8.0,
    "POL-1945-2025", 2020L, 20.0,
    "USA-1959-2025", 2020L, 50.0
  )
  res_l3 <- fill_donor_share(l3_df, yield, options = list(min_donors = 3L))
  esp_l3 <- res_l3 |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp_l3$donor_level, "L3_region")
  testthat::expect_equal(esp_l3$n_donors, 4L)
  testthat::expect_equal(esp_l3$yield, 5.0, tolerance = 1e-12)

  # L4: only 2 OECD Europe peers -> falls back to Europe (continent)
  l4_df <- tibble::tribble(
    ~polity_code,    ~year, ~yield,
    "ESP-1800-2025", 2020L, NA_real_,
    "PRT-1800-2025", 2020L, 2.0,
    "FRA-1919-2025", 2020L, 4.0,
    "POL-1945-2025", 2020L, 6.0,
    "HUN-1947-2025", 2020L, 8.0,
    "USA-1959-2025", 2020L, 99.0
  )
  res_l4 <- fill_donor_share(l4_df, yield, options = list(min_donors = 3L))
  esp_l4 <- res_l4 |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp_l4$donor_level, "L4_continent")
  testthat::expect_equal(esp_l4$n_donors, 4L)
  testthat::expect_equal(esp_l4$yield, 5.0, tolerance = 1e-12)

  # L5: only 2 Europe peers -> falls back to global
  l5_df <- tibble::tribble(
    ~polity_code,    ~year, ~yield,
    "ESP-1800-2025", 2020L, NA_real_,
    "PRT-1800-2025", 2020L, 2.0,
    "POL-1945-2025", 2020L, 4.0,
    "USA-1959-2025", 2020L, 6.0,
    "BRA-1909-2025", 2020L, 8.0,
    "CHN-1950-2025", 2020L, 10.0
  )
  res_l5 <- fill_donor_share(l5_df, yield, options = list(min_donors = 3L))
  esp_l5 <- res_l5 |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp_l5$donor_level, "L5_global")
  testthat::expect_equal(esp_l5$n_donors, 5L)
  testthat::expect_equal(esp_l5$yield, 6.0, tolerance = 1e-12)
})

testthat::test_that("fill_donor_share skips NA regions and enforces min_donors", {
  # Historical polity ADC-1937-1967 has NA region_un_sub and region,
  # but continent == "Asia" in whep::polity_regions. It must not match
  # another NA-region polity in Africa (AEF-1910-1958) at L2/L3.
  hist_df <- tibble::tribble(
    ~polity_code,    ~year, ~yield,
    "ADC-1937-1967", 1950L, NA_real_,
    "AEF-1910-1958", 1950L, 99.0,
    "CHN-1950-2025", 1950L, 2.0,
    "IND-1949-2025", 1950L, 3.0,
    "JPN-1952-2025", 1950L, 4.0
  )
  res_hist <- fill_donor_share(
    hist_df,
    yield,
    options = list(min_donors = 3L)
  )
  adc <- res_hist |> dplyr::filter(.data$polity_code == "ADC-1937-1967")
  testthat::expect_equal(adc$donor_level, "L4_continent")
  testthat::expect_equal(adc$n_donors, 3L)
  testthat::expect_equal(adc$yield, 3.0, tolerance = 1e-12)

  # Per-level named min_donors: require 4 at L2 so L2 (3 peers) escalates to L3
  l2_l3 <- tibble::tribble(
    ~polity_code,    ~year, ~yield,
    "ESP-1800-2025", 2020L, NA_real_,
    "PRT-1800-2025", 2020L, 2.0,
    "ITA-1947-2025", 2020L, 3.0,
    "GRC-1947-2025", 2020L, 4.0,
    "FRA-1919-2025", 2020L, 7.0
  )
  res_named <- fill_donor_share(
    l2_l3,
    yield,
    options = list(
      min_donors = c(L2_region_un_sub = 4L, L3_region = 4L)
    )
  )
  esp_named <- res_named |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp_named$donor_level, "L3_region")
  testthat::expect_equal(esp_named$n_donors, 4L)
  testthat::expect_equal(esp_named$yield, 4.0, tolerance = 1e-12)

  # Insufficient donors everywhere leaves cell unfilled (n_donors = 0L)
  res_unfilled <- fill_donor_share(
    l2_l3,
    yield,
    options = list(min_donors = 5L)
  )
  esp_uf <- res_unfilled |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  testthat::expect_true(is.na(esp_uf$yield))
  testthat::expect_true(is.na(esp_uf$donor_level))
  testthat::expect_equal(esp_uf$n_donors, 0L)
  testthat::expect_true(is.na(esp_uf$donor_max_share))
  testthat::expect_true(is.na(esp_uf$donor_dominant))
})

testthat::test_that("fill_donor_share pools via ratio_of_sums, median, inverse_variance", {
  df <- tibble::tribble(
    ~polity_code,    ~year, ~food,    ~supply, ~flag, ~sd_obs,
    "ESP-1800-2025", 2020L, NA_real_, 200,     NA,    NA_real_,
    "PRT-1800-2025", 2020L, 20,       100,     "A",   0.03,
    "ITA-1947-2025", 2020L, 400,      1000,    "E",   0.15,
    "GRC-1947-2025", 2020L, 60,       100,     "I",   0.25
  )

  # Ratio of sums: (20 + 400 + 60) / (100 + 1000 + 100) = 480 / 1200 = 0.40
  # Target food = 0.40 * 200 = 80; Italy share of supply = 1000 / 1200
  r_ros <- fill_donor_share(
    df,
    food,
    method = "ratio_of_sums",
    options = list(denominator_col = "supply", min_donors = 3L)
  )
  esp_ros <- r_ros |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp_ros$food, 80, tolerance = 1e-12)
  testthat::expect_equal(
    esp_ros$donor_max_share,
    1000 / 1200,
    tolerance = 1e-12
  )
  testthat::expect_true(esp_ros$donor_dominant)

  # Median of ratios c(0.20, 0.40, 0.60) = 0.40; equal rank share 1/3
  r_med <- fill_donor_share(
    df,
    food,
    method = "median",
    options = list(denominator_col = "supply", min_donors = 3L)
  )
  esp_med <- r_med |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp_med$food, 80, tolerance = 1e-12)
  testthat::expect_equal(esp_med$donor_max_share, 1 / 3, tolerance = 1e-12)
  testthat::expect_false(esp_med$donor_dominant)

  # Inverse variance via flag_col (default_flag_reliability: A=0.03, E=0.15, I=0.25)
  w_prec <- 1 / c(0.03, 0.15, 0.25)^2
  w_norm <- w_prec / sum(w_prec)
  exp_ratio <- sum(w_norm * c(0.20, 0.40, 0.60))

  r_iv_flag <- fill_donor_share(
    df,
    food,
    method = "inverse_variance",
    options = list(
      denominator_col = "supply",
      flag_col = "flag",
      min_donors = 3L
    )
  )
  r_iv_sd <- fill_donor_share(
    df,
    food,
    method = "inverse_variance",
    options = list(
      denominator_col = "supply",
      sd_col = "sd_obs",
      min_donors = 3L
    )
  )
  esp_iv <- r_iv_flag |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  esp_iv_sd <- r_iv_sd |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp_iv$food, exp_ratio * 200, tolerance = 1e-12)
  testthat::expect_equal(esp_iv$food, esp_iv_sd$food, tolerance = 1e-12)
  testthat::expect_equal(esp_iv$donor_max_share, max(w_norm), tolerance = 1e-12)
  testthat::expect_true(esp_iv$donor_dominant)
})

testthat::test_that("fill_donor_share dominance escalation skips dominated subregions", {
  df <- tibble::tribble(
    ~polity_code,    ~year, ~yield,   ~area,
    "ESP-1800-2025", 2020L, NA_real_, 100,
    "PRT-1800-2025", 2020L, 2.0,      10,
    "ITA-1947-2025", 2020L, 5.0,      80,
    "GRC-1947-2025", 2020L, 2.0,      10,
    "FRA-1919-2025", 2020L, 7.0,      100,
    "DEU-1990-2025", 2020L, 8.0,      100
  )

  # Default on_dominance = "flag": stays at L2, Italy holds 80/100 = 0.80
  r_flag <- fill_donor_share(
    df,
    yield,
    method = "ratio_of_sums",
    options = list(weight_col = "area", min_donors = 3L, max_donor_share = 0.5)
  )
  esp_flag <- r_flag |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp_flag$donor_level, "L2_region_un_sub")
  testthat::expect_equal(esp_flag$donor_max_share, 0.80, tolerance = 1e-12)
  testthat::expect_true(esp_flag$donor_dominant)

  # on_dominance = "escalate": L2 (0.80 > 0.5) escalates to L3 (max = 100/300)
  r_esc <- fill_donor_share(
    df,
    yield,
    method = "ratio_of_sums",
    options = list(
      weight_col = "area",
      min_donors = 3L,
      max_donor_share = 0.5,
      on_dominance = "escalate"
    )
  )
  esp_esc <- r_esc |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp_esc$donor_level, "L3_region")
  testthat::expect_equal(esp_esc$n_donors, 5L)
  testthat::expect_equal(esp_esc$donor_max_share, 100 / 300, tolerance = 1e-12)
  testthat::expect_false(esp_esc$donor_dominant)
  exp_yield <- (2 * 10 + 5 * 80 + 2 * 10 + 7 * 100 + 8 * 100) / 300
  testthat::expect_equal(esp_esc$yield, exp_yield, tolerance = 1e-12)
})

testthat::test_that("fill_donor_share growth mode chains backward, forward, and bridges gaps", {
  # Donors grow by exact factors: 2018->2019 = 1.10, 2019->2020 = 1.20,
  # 2020->2021 = 1.25, 2021->2022 = 1.10.
  # Target ESP observed at 2019 (110) and 2021 (165 = 110 * 1.20 * 1.25).
  # Missing: 2018 (backcast -> 100), 2020 (interior -> 132), 2022 (forward -> 181.5).
  df <- tibble::tribble(
    ~polity_code,    ~year, ~val,
    "ESP-1800-2025", 2018L, NA_real_,
    "ESP-1800-2025", 2019L, 110,
    "ESP-1800-2025", 2020L, NA_real_,
    "ESP-1800-2025", 2021L, 165,
    "ESP-1800-2025", 2022L, NA_real_,
    "PRT-1800-2025", 2018L, 100,
    "PRT-1800-2025", 2019L, 110,
    "PRT-1800-2025", 2020L, 132,
    "PRT-1800-2025", 2021L, 165,
    "PRT-1800-2025", 2022L, 181.5,
    "ITA-1947-2025", 2018L, 200,
    "ITA-1947-2025", 2019L, 220,
    "ITA-1947-2025", 2020L, 264,
    "ITA-1947-2025", 2021L, 330,
    "ITA-1947-2025", 2022L, 363,
    "GRC-1947-2025", 2018L, 50,
    "GRC-1947-2025", 2019L, 55,
    "GRC-1947-2025", 2020L, 66,
    "GRC-1947-2025", 2021L, 82.5,
    "GRC-1947-2025", 2022L, 90.75
  )

  res <- fill_donor_share(
    df,
    val,
    method = "ratio_of_sums",
    include_uncertainty = TRUE,
    options = list(mode = "growth", min_donors = 3L)
  )
  esp <- res |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(
    esp$val,
    c(100, 110, 132, 165, 181.5),
    tolerance = 1e-10
  )
  testthat::expect_equal(
    esp$donor_level,
    c("L2_region_un_sub", NA, "L2_region_un_sub", NA, "L2_region_un_sub")
  )
  testthat::expect_equal(esp$n_donors, c(3L, NA_integer_, 3L, NA_integer_, 3L))
  testthat::expect_equal(
    esp$imputation_status,
    c("imputed", "observed", "imputed", "observed", "imputed")
  )

  # Multi-step chain fallback: GRC missing in 2022 so 2021->2022 escalates to L3
  df_chain <- df |>
    dplyr::mutate(
      val = dplyr::if_else(
        .data$polity_code == "GRC-1947-2025" & .data$year == 2022L,
        NA_real_,
        .data$val
      )
    ) |>
    dplyr::bind_rows(tibble::tribble(
      ~polity_code,    ~year, ~val,
      "ESP-1800-2025", 2023L, NA_real_,
      "PRT-1800-2025", 2023L, 199.65,
      "ITA-1947-2025", 2023L, 399.3,
      "GRC-1947-2025", 2023L, 99.825,
      "FRA-1919-2025", 2021L, 100,
      "FRA-1919-2025", 2022L, 110,
      "FRA-1919-2025", 2023L, 121
    ))

  res_chain <- fill_donor_share(
    df_chain,
    val,
    method = "median",
    options = list(mode = "growth", min_donors = 3L)
  )
  esp_23 <- res_chain |>
    dplyr::filter(.data$polity_code == "ESP-1800-2025", .data$year == 2023L)
  testthat::expect_equal(esp_23$donor_level, "L3_region")
  testthat::expect_equal(esp_23$n_donors, 3L)
  testthat::expect_equal(esp_23$val, 165 * 1.1 * 1.1, tolerance = 1e-10)
})

testthat::test_that("fill_donor_share respects observed fidelity, weak_obs, status, uncertainty", {
  df <- tibble::tribble(
    ~polity_code,    ~year, ~yield,   ~weak, ~status,
    "ESP-1800-2025", 2020L, NA_real_, FALSE, "missing",
    "ESP-1800-2025", 2021L, NA_real_, FALSE, "not_applicable",
    "ESP-1800-2025", 2022L, 0,        FALSE, "structural_zero",
    "PRT-1800-2025", 2020L, 2.0,      FALSE, "observed",
    "ITA-1947-2025", 2020L, 3.0,      FALSE, "observed",
    "GRC-1947-2025", 2020L, 4.0,      FALSE, "observed",
    "FRA-1919-2025", 2020L, 99.0,     TRUE,  "observed"
  )

  # Default include_uncertainty = FALSE omits uncertainty columns (Policy 8)
  r_lean <- fill_donor_share(
    df,
    yield,
    options = list(
      weak_obs_col = "weak",
      status_col = "status",
      min_donors = 3L
    )
  )
  unc_cols <- c(
    "imputation_status",
    "value_sd_log",
    "value_lower",
    "value_upper"
  )
  testthat::expect_false(any(unc_cols %in% names(r_lean)))

  # Opt-in include_uncertainty = TRUE adds all 4 columns and valid CIs
  r_unc <- fill_donor_share(
    df,
    yield,
    include_uncertainty = TRUE,
    options = list(
      weak_obs_col = "weak",
      status_col = "status",
      min_donors = 3L
    )
  )
  testthat::expect_true(all(unc_cols %in% names(r_unc)))

  esp_20 <- r_unc |>
    dplyr::filter(.data$polity_code == "ESP-1800-2025", .data$year == 2020L)
  esp_21 <- r_unc |>
    dplyr::filter(.data$polity_code == "ESP-1800-2025", .data$year == 2021L)
  esp_22 <- r_unc |>
    dplyr::filter(.data$polity_code == "ESP-1800-2025", .data$year == 2022L)
  fra_20 <- r_unc |>
    dplyr::filter(.data$polity_code == "FRA-1919-2025", .data$year == 2020L)

  testthat::expect_equal(esp_20$yield, 3.0, tolerance = 1e-12)
  testthat::expect_gt(esp_20$value_sd_log, 0)
  testthat::expect_lt(esp_20$value_lower, esp_20$yield)
  testthat::expect_gt(esp_20$value_upper, esp_20$yield)
  testthat::expect_equal(esp_20$imputation_status, "imputed")

  # Protected statuses stay untouched
  testthat::expect_true(is.na(esp_21$yield))
  testthat::expect_equal(esp_21$imputation_status, "not_applicable")
  testthat::expect_equal(esp_22$yield, 0)
  testthat::expect_equal(esp_22$imputation_status, "structural_zero")

  # Weak observation keeps its own observed value (Policy 8)
  testthat::expect_equal(fra_20$yield, 99.0)
  testthat::expect_equal(fra_20$imputation_status, "observed")

  # Row-order invariance and 0-row safety
  r_rev <- fill_donor_share(
    df[rev(seq_len(nrow(df))), ],
    yield,
    include_uncertainty = TRUE,
    options = list(
      weak_obs_col = "weak",
      status_col = "status",
      min_donors = 3L
    )
  )
  testthat::expect_equal(r_rev, r_unc, tolerance = 1e-12)

  r_empty <- fill_donor_share(df[0L, ], yield, include_uncertainty = TRUE)
  testthat::expect_equal(nrow(r_empty), 0L)
  testthat::expect_true(all(
    c("donor_level", "n_donors", unc_cols) %in% names(r_empty)
  ))
})

testthat::test_that("fill_donor_share supports item_group_col, .by strata, and bridged growth", {
  strat_df <- tibble::tribble(
    ~polity_code,    ~item_code, ~grp, ~element, ~year, ~val,
    "ESP-1800-2025", "wheat",    "G1", "yield",  2020L, NA_real_,
    "ESP-1800-2025", "barley",   "G1", "yield",  2020L, 2.0,
    "ESP-1800-2025", "oats",     "G1", "yield",  2020L, 4.0,
    "ESP-1800-2025", "rye",      "G1", "yield",  2020L, 6.0,
    "ESP-1800-2025", "barley",   "G1", "area",   2020L, 999.0,
    "ESP-1800-2025", "oats",     "G1", "area",   2020L, 999.0,
    "ESP-1800-2025", "rye",      "G1", "area",   2020L, 999.0
  )
  r_strat <- fill_donor_share(
    strat_df,
    val,
    options = list(
      item_col = "item_code",
      item_group_col = "grp",
      .by = "element",
      min_donors = 3L
    )
  )
  esp_y <- r_strat |>
    dplyr::filter(.data$item_code == "wheat", .data$element == "yield")
  testthat::expect_equal(esp_y$donor_level, "L1_item_group")
  testthat::expect_equal(esp_y$val, 4.0, tolerance = 1e-12)

  bridge_df <- tibble::tribble(
    ~polity_code,    ~year, ~val,     ~sd_obs,
    "ESP-1800-2025", 2018L, 100,      0.03,
    "ESP-1800-2025", 2019L, NA_real_, NA_real_,
    "ESP-1800-2025", 2020L, 144,      0.03,
    "ESP-1800-2025", 2021L, NA_real_, NA_real_,
    "ESP-1800-2025", 2022L, NA_real_, NA_real_,
    "PRT-1800-2025", 2018L, 100,      0.05,
    "PRT-1800-2025", 2019L, 110,      0.05,
    "PRT-1800-2025", 2020L, 121,      0.05,
    "PRT-1800-2025", 2021L, 133.1,    0.05,
    "PRT-1800-2025", 2022L, 146.41,   0.05,
    "ITA-1947-2025", 2018L, 100,      0.10,
    "ITA-1947-2025", 2019L, 115,      0.10,
    "ITA-1947-2025", 2020L, 132.25,   0.10,
    "ITA-1947-2025", 2021L, 152.0875, 0.10,
    "ITA-1947-2025", 2022L, 174.9006, 0.10,
    "GRC-1947-2025", 2018L, 100,      0.20,
    "GRC-1947-2025", 2019L, 105,      0.20,
    "GRC-1947-2025", 2020L, 110.25,   0.20,
    "GRC-1947-2025", 2021L, 115.7625, 0.20,
    "GRC-1947-2025", 2022L, 121.5506, 0.20
  )
  r_br <- fill_donor_share(
    bridge_df,
    val,
    method = "inverse_variance",
    include_uncertainty = TRUE,
    options = list(mode = "growth", sd_col = "sd_obs", min_donors = 3L)
  )
  esp_br <- r_br |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  testthat::expect_equal(esp_br$val[c(1L, 3L)], c(100, 144))
  testthat::expect_gt(esp_br$val[2L], 100)
  testthat::expect_lt(esp_br$val[2L], 144)
  testthat::expect_gt(esp_br$value_sd_log[5L], esp_br$value_sd_log[4L])
  testthat::expect_gt(esp_br$value_sd_log[4L], esp_br$value_sd_log[3L])
})

testthat::test_that("splice_panel_sources links ratio, difference, and interp across overlap", {
  old_df <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 1957:1963,
    value = c(60, 70, 80, 90, 100, 110, 120)
  )
  new_df <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 1961:1965,
    value = c(125, 137.5, 150, 162.5, 175)
  )

  r_rat <- splice_panel_sources(old_df, new_df, value, method = "ratio")
  r_dif <- splice_panel_sources(old_df, new_df, value, method = "difference")
  r_int <- splice_panel_sources(old_df, new_df, value, method = "interp")

  # Policy 8: default include_uncertainty = FALSE omits uncertainty columns
  unc_cols <- c(
    "imputation_status",
    "value_sd_log",
    "value_lower",
    "value_upper"
  )
  testthat::expect_false(any(unc_cols %in% names(r_rat)))

  testthat::expect_true(all(r_rat$splice_status == "linked"))
  testthat::expect_equal(unique(r_rat$n_overlap), 3L)
  testthat::expect_equal(unique(r_rat$seam_year), 1961L)
  testthat::expect_equal(
    unique(r_rat$seam_jump_log),
    log(1.25),
    tolerance = 1e-12
  )
  testthat::expect_equal(unique(r_rat$overlap_ratio), 1.25, tolerance = 1e-12)
  testthat::expect_equal(unique(r_rat$overlap_ratio_cv), 0, tolerance = 1e-12)

  pre_rat <- r_rat |> dplyr::filter(.data$year <= 1960L)
  pre_dif <- r_dif |> dplyr::filter(.data$year <= 1960L)
  pre_int <- r_int |> dplyr::filter(.data$year <= 1960L)

  testthat::expect_equal(
    pre_rat$value,
    c(60, 70, 80, 90) * 1.25,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    pre_dif$value,
    c(60, 70, 80, 90) + 27.5,
    tolerance = 1e-12
  )
  testthat::expect_equal(pre_int$value[1L], 60, tolerance = 1e-12)
  testthat::expect_equal(
    pre_int$value,
    c(60, 70, 80, 90) * (1.25^((1957:1960 - 1957) / (1961 - 1957))),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    pre_rat$splice_spread,
    abs(pre_rat$value - pre_int$value),
    tolerance = 1e-12
  )
  testthat::expect_equal(
    r_rat$value[r_rat$year >= 1961L],
    new_df$value,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    r_rat$source_splice,
    c(rep("old_spliced", 4L), rep("new", 5L))
  )

  # Signed / zero series works under method = "difference"
  old_signed <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2000:2004,
    value = c(-20, -10, 0, 10, 20)
  )
  new_signed <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2002:2006,
    value = c(5, 15, 25, 35, 45)
  )
  r_signed <- splice_panel_sources(
    old_signed,
    new_signed,
    value,
    method = "difference"
  )
  testthat::expect_true(all(r_signed$splice_status == "linked"))
  testthat::expect_equal(unique(r_signed$overlap_diff), 5, tolerance = 1e-12)
  testthat::expect_equal(
    r_signed$value[r_signed$year < 2002L],
    c(-15, -5),
    tolerance = 1e-12
  )
})

testthat::test_that("splice_panel_sources supports anchor='old', overlap_years, estimators", {
  old_df <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2008:2014,
    value = c(90, 95, 100, 110, 120, 130, 140)
  )
  new_df <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2010:2016,
    value = c(200, 220, 240, 260, 500, 300, 320)
  )
  # Restrict overlap to 2010:2013 (exact old/new = 0.50), keep old level
  res <- splice_panel_sources(
    old_df,
    new_df,
    value,
    method = "ratio",
    options = list(
      anchor = "old",
      overlap_years = 2010:2013,
      ratio_estimator = "median",
      ratio_bounds = c(0.2, 1.0)
    )
  )
  testthat::expect_true(all(res$splice_status == "linked"))
  testthat::expect_equal(unique(res$n_overlap), 4L)
  testthat::expect_equal(unique(res$seam_year), 2013L)
  testthat::expect_equal(unique(res$overlap_ratio), 0.5, tolerance = 1e-12)
  testthat::expect_equal(res$value[res$year <= 2014L], old_df$value)
  testthat::expect_equal(res$value[res$year >= 2015L], c(150, 160))
  testthat::expect_equal(
    res$source_splice[res$year >= 2015L],
    c("new_spliced", "new_spliced")
  )
})

testthat::test_that("splice_panel_sources enforces tolerances, records seams, propagates uncertainty", {
  old_df <- tibble::tibble(
    polity_code = c(
      rep("ESP-1800-2025", 5L),
      rep("PRT-1800-2025", 4L),
      rep("ITA-1947-2025", 5L),
      rep("GRC-1947-2025", 3L)
    ),
    year = c(1959:1963, 1959:1962, 1959:1963, 1959:1961),
    value = c(
      90,
      95,
      100,
      110,
      120,
      100,
      100,
      100,
      100,
      100,
      100,
      100,
      100,
      100,
      50,
      55,
      60
    ),
    flag = c(
      rep("A", 5L),
      rep("A", 4L),
      rep("A", 5L),
      rep("A", 3L)
    )
  )
  new_df <- tibble::tibble(
    polity_code = c(
      rep("ESP-1800-2025", 4L),
      rep("PRT-1800-2025", 3L),
      rep("ITA-1947-2025", 4L),
      rep("FRA-1919-2025", 3L)
    ),
    year = c(1961:1964, 1961:1963, 1961:1964, 1961:1963),
    value = c(
      115,
      132,
      150,
      165,
      150,
      150,
      150,
      100,
      200,
      50,
      120,
      200,
      210,
      220
    ),
    flag = c(
      rep("E", 4L),
      rep("A", 3L),
      rep("A", 4L),
      rep("A", 3L)
    )
  )

  res <- splice_panel_sources(
    old_df,
    new_df,
    value,
    method = "ratio",
    include_uncertainty = TRUE,
    options = list(min_overlap = 3L, max_ratio_cv = 0.25, flag_col = "flag")
  )

  # ESP: linked noisy overlap -> positive uncertainty on pre-overlap rows
  esp <- res |> dplyr::filter(.data$polity_code == "ESP-1800-2025")
  esp_pre <- esp |> dplyr::filter(.data$year < 1961L)
  esp_new <- esp |> dplyr::filter(.data$year >= 1961L)
  testthat::expect_true(all(esp$splice_status == "linked"))
  testthat::expect_true(all(esp_pre$imputation_status == "spliced"))
  testthat::expect_true(all(esp_new$imputation_status == "observed"))
  testthat::expect_true(all(esp_pre$value_sd_log > 0.03))
  testthat::expect_true(all(esp_pre$value_lower < esp_pre$value))
  testthat::expect_true(all(esp_pre$value_upper > esp_pre$value))
  testthat::expect_equal(esp_new$value_sd_log, rep(0.15, 4L), tolerance = 1e-12)

  # PRT: only 2 overlap years < 3 -> seam_unlinked, unadjusted pre-overlap
  prt <- res |> dplyr::filter(.data$polity_code == "PRT-1800-2025")
  testthat::expect_true(all(prt$splice_status == "seam_unlinked"))
  testthat::expect_equal(unique(prt$n_overlap), 2L)
  testthat::expect_equal(unique(prt$seam_jump_log), log(1.5), tolerance = 1e-12)
  testthat::expect_equal(prt$value[prt$year < 1961L], c(100, 100))
  testthat::expect_true(all(
    prt$imputation_status[prt$year < 1961L] == "seam_unlinked"
  ))
  testthat::expect_true(all(prt$value_sd_log[prt$year < 1961L] > abs(log(1.5))))

  # ITA: high ratio CV > 0.25 -> seam_unlinked
  ita <- res |> dplyr::filter(.data$polity_code == "ITA-1947-2025")
  testthat::expect_true(all(ita$splice_status == "seam_unlinked"))
  testthat::expect_gt(unique(ita$overlap_ratio_cv), 0.25)

  # GRC (old only) and FRA (new only) -> single_source, unmodified
  grc <- res |> dplyr::filter(.data$polity_code == "GRC-1947-2025")
  fra <- res |> dplyr::filter(.data$polity_code == "FRA-1919-2025")
  testthat::expect_true(all(grc$splice_status == "single_source"))
  testthat::expect_equal(grc$value, c(50, 55, 60))
  testthat::expect_true(all(fra$splice_status == "single_source"))
  testthat::expect_equal(fra$value, c(200, 210, 220))

  # Interp uncertainty widens monotonically from benchmark year toward seam
  res_int <- splice_panel_sources(
    old_df |> dplyr::filter(.data$polity_code == "ESP-1800-2025"),
    new_df |> dplyr::filter(.data$polity_code == "ESP-1800-2025"),
    value,
    method = "interp",
    include_uncertainty = TRUE
  )
  int_pre <- res_int |> dplyr::filter(.data$year < 1961L)
  testthat::expect_equal(int_pre$value_sd_log[1L], 0, tolerance = 1e-12)
  testthat::expect_gt(int_pre$value_sd_log[2L], int_pre$value_sd_log[1L])

  # Row-order invariance and empty input safety
  res_rev <- splice_panel_sources(
    old_df[rev(seq_len(nrow(old_df))), ],
    new_df[rev(seq_len(nrow(new_df))), ],
    value,
    method = "ratio",
    include_uncertainty = TRUE,
    options = list(min_overlap = 3L, max_ratio_cv = 0.25, flag_col = "flag")
  )
  testthat::expect_equal(res_rev, res, tolerance = 1e-12)

  res_empty <- splice_panel_sources(
    old_df[0L, ],
    new_df[0L, ],
    value,
    include_uncertainty = TRUE
  )
  testthat::expect_equal(nrow(res_empty), 0L)
  testthat::expect_true(all(
    c("seam_year", "seam_jump_log", "value_sd_log") %in% names(res_empty)
  ))

  # Disjoint zero-overlap seam records seam_year and seam_jump_log
  disj_old <- tibble::tibble(year = 1958:1960, value = c(80, 90, 100))
  disj_new <- tibble::tibble(year = 1961:1963, value = c(150, 160, 170))
  r_disj <- splice_panel_sources(disj_old, disj_new, value, .by = NULL)
  testthat::expect_true(all(r_disj$splice_status == "seam_unlinked"))
  testthat::expect_equal(unique(r_disj$n_overlap), 0L)
  testthat::expect_equal(unique(r_disj$seam_year), 1961L)
  testthat::expect_equal(
    unique(r_disj$seam_jump_log),
    log(1.5),
    tolerance = 1e-12
  )

  # max_ratio_spread rejects wide min-to-max range even if CV passes
  spread_old <- tibble::tibble(year = 1960:1964, value = rep(100, 5L))
  spread_new <- tibble::tibble(
    year = 1961:1965,
    value = c(90, 100, 100, 120, 125)
  )
  r_spr <- splice_panel_sources(
    spread_old,
    spread_new,
    value,
    .by = NULL,
    options = list(max_ratio_cv = 0.5, max_ratio_spread = 1.2)
  )
  testthat::expect_true(all(r_spr$splice_status == "seam_unlinked"))

  # max_diff_rel_sd rejects noisy difference overlap
  r_dif_bad <- splice_panel_sources(
    spread_old,
    spread_new,
    value,
    .by = NULL,
    method = "difference",
    options = list(max_diff_rel_sd = 0.05)
  )
  testthat::expect_true(all(r_dif_bad$splice_status == "seam_unlinked"))
})

testthat::test_that("pointblank schema invariants hold on donor and splice outputs", {
  testthat::skip_if_not_installed("pointblank")

  df <- tibble::tribble(
    ~polity_code,    ~year, ~yield,
    "ESP-1800-2025", 2020L, NA_real_,
    "PRT-1800-2025", 2020L, 3.0,
    "ITA-1947-2025", 2020L, 3.5,
    "GRC-1947-2025", 2020L, 4.0
  )
  d_out <- fill_donor_share(df, yield, include_uncertainty = TRUE)
  pointblank::expect_col_exists(
    d_out,
    c(
      "donor_level",
      "n_donors",
      "donor_max_share",
      "donor_dominant",
      "method_donor",
      "imputation_status",
      "value_sd_log",
      "value_lower",
      "value_upper"
    )
  )
  pointblank::expect_col_vals_in_set(
    d_out,
    "imputation_status",
    c("observed", "imputed", "unfilled")
  )

  old_df <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 1959:1963,
    value = c(80, 90, 100, 110, 120)
  )
  new_df <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 1961:1964,
    value = c(120, 132, 144, 156)
  )
  s_out <- splice_panel_sources(
    old_df,
    new_df,
    value,
    include_uncertainty = TRUE
  )
  pointblank::expect_col_exists(
    s_out,
    c(
      "splice_status",
      "method_splice",
      "seam_year",
      "seam_jump_log",
      "n_overlap",
      "overlap_ratio",
      "splice_spread",
      "imputation_status",
      "value_sd_log"
    )
  )
  pointblank::expect_col_vals_in_set(
    s_out,
    "splice_status",
    c("linked", "seam_unlinked", "single_source")
  )
})

testthat::test_that("fill_donor_share and splice_panel_sources validate bad inputs loudly", {
  ok_df <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "PRT-1800-2025"),
    year = c(2020L, 2020L),
    value = c(10, 20)
  )

  testthat::expect_error(fill_donor_share("not_df", value), "data frame")
  testthat::expect_error(fill_donor_share(ok_df, missing_col), "not found")
  testthat::expect_error(
    fill_donor_share(ok_df, value, include_uncertainty = "yes"),
    "TRUE"
  )
  testthat::expect_error(
    fill_donor_share(ok_df, value, method = "bogus"),
    "must be one of"
  )
  testthat::expect_error(
    fill_donor_share(ok_df, value, options = list(unknown_opt = 1)),
    "Unknown"
  )
  testthat::expect_error(
    fill_donor_share(ok_df, value, options = list(min_donors = 0L)),
    "positive integers"
  )
  testthat::expect_error(
    fill_donor_share(ok_df, value, options = list(max_donor_share = 1.5)),
    "\\(0, 1\\]"
  )
  testthat::expect_error(
    fill_donor_share(ok_df, value, options = list(levels = "L9_bogus")),
    "Unknown donor level"
  )
  testthat::expect_error(
    fill_donor_share(
      tibble::tibble(polity_code = "ESP-1800-2025", year = 2020L, value = -5),
      value,
      options = list(mode = "growth")
    ),
    "Negative"
  )
  testthat::expect_error(
    fill_donor_share(
      tibble::tibble(
        polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
        year = c(2020L, 2020L),
        value = c(1, 2)
      ),
      value
    ),
    "Duplicate"
  )
  testthat::expect_error(
    fill_donor_share(
      tibble::tibble(
        polity_code = "ESP-1800-2025",
        year = 2020L,
        value = 1,
        d = 2
      ),
      value,
      options = list(mode = "growth", denominator_col = "d")
    ),
    "denominator_col"
  )

  # splice_panel_sources error branches
  testthat::expect_error(
    splice_panel_sources("bad", ok_df, value),
    "data frame"
  )
  testthat::expect_error(
    splice_panel_sources(ok_df, ok_df, missing_col),
    "not found"
  )
  testthat::expect_error(
    splice_panel_sources(ok_df, ok_df, value, method = "bogus"),
    "must be one of"
  )
  testthat::expect_error(
    splice_panel_sources(ok_df, ok_df, value, include_uncertainty = NA),
    "TRUE"
  )
  testthat::expect_error(
    splice_panel_sources(ok_df, ok_df, value, options = list(min_overlap = 0L)),
    "integer >= 1"
  )
  testthat::expect_error(
    splice_panel_sources(
      ok_df,
      ok_df,
      value,
      options = list(ratio_bounds = c(2, 1))
    ),
    "ratio_bounds"
  )
  testthat::expect_error(
    splice_panel_sources(
      ok_df,
      ok_df,
      value,
      options = list(max_ratio_spread = 0.5)
    ),
    ">= 1"
  )
  testthat::expect_error(
    splice_panel_sources(
      ok_df,
      ok_df,
      value,
      options = list(sd_col = "nonexistent")
    ),
    "not found"
  )
  testthat::expect_error(
    splice_panel_sources(
      tibble::tibble(
        polity_code = c("ESP-1800-2025", "ESP-1800-2025"),
        year = c(2020L, 2020L),
        value = c(1, 2)
      ),
      ok_df,
      value
    ),
    "Duplicate"
  )
})

testthat::test_that("splice_panel_sources and fill_donor_share do not mutate inputs", {
  old_base <- tibble::tribble(
    ~polity_code,    ~year, ~value,
    "FRA-1870-1940", 1962L, 55,
    "ESP-1846-1914", 1960L, 90,
    "FRA-1870-1940", 1960L, 45,
    "ESP-1846-1914", 1962L, 110,
    "FRA-1870-1940", 1961L, 50,
    "ESP-1846-1914", 1961L, 100,
    "FRA-1870-1940", 1963L, 60,
    "ESP-1846-1914", 1963L, 120
  )
  new_base <- tibble::tribble(
    ~polity_code,    ~year, ~value,
    "FRA-1870-1940", 1964L, 78,
    "ESP-1846-1914", 1961L, 120,
    "FRA-1870-1940", 1961L, 60,
    "ESP-1846-1914", 1964L, 156,
    "FRA-1870-1940", 1962L, 66,
    "ESP-1846-1914", 1962L, 132,
    "FRA-1870-1940", 1963L, 72,
    "ESP-1846-1914", 1963L, 144
  )
  dnr_base <- tibble::tribble(
    ~polity_code,    ~year, ~yield,
    "GRC-1947-2025", 2020L, 4.0,
    "ESP-1800-2025", 2020L, NA_real_,
    "ITA-1947-2025", 2020L, 3.5,
    "PRT-1800-2025", 2020L, 3.0
  )

  converters <- list(
    tbl = tibble::as_tibble,
    df = as.data.frame,
    dt = data.table::as.data.table
  )

  ref_spl <- NULL
  ref_dnr <- NULL
  for (nm in names(converters)) {
    conv <- converters[[nm]]
    old_in <- conv(unserialize(serialize(old_base, NULL)))
    new_in <- conv(unserialize(serialize(new_base, NULL)))
    snap_old <- serialize(old_in, NULL)
    snap_new <- serialize(new_in, NULL)

    res <- splice_panel_sources(
      old_in,
      new_in,
      value,
      .by = "polity_code",
      method = "ratio"
    )
    testthat::expect_identical(serialize(old_in, NULL), snap_old)
    testthat::expect_identical(serialize(new_in, NULL), snap_new)
    if (is.null(ref_spl)) {
      ref_spl <- res
    } else {
      testthat::expect_equal(res, ref_spl, tolerance = 1e-12)
    }

    emp_in <- conv(unserialize(serialize(old_base[0L, ], NULL)))
    snap_emp <- serialize(emp_in, NULL)
    res_one <- splice_panel_sources(old_in, emp_in, value, .by = "polity_code")
    testthat::expect_identical(serialize(old_in, NULL), snap_old)
    testthat::expect_identical(serialize(emp_in, NULL), snap_emp)
    testthat::expect_true(all(res_one$splice_status == "single_source"))

    dnr_in <- conv(unserialize(serialize(dnr_base, NULL)))
    snap_dnr <- serialize(dnr_in, NULL)
    res_d <- fill_donor_share(dnr_in, yield)
    testthat::expect_identical(serialize(dnr_in, NULL), snap_dnr)
    if (is.null(ref_dnr)) {
      ref_dnr <- res_d
    } else {
      testthat::expect_equal(res_d, ref_dnr, tolerance = 1e-12)
    }
  }
})


testthat::test_that("growth donor mode handles trailing NULL steps and multi-group splice", {
  panel_g <- tibble::tribble(
    ~polity_code,    ~year, ~item_cbs_code, ~val,     ~w,
    "ESP-1800-2025", 2000L, 2511L,          100,      10,
    "ESP-1800-2025", 2001L, 2511L,          NA_real_, 10,
    "ESP-1800-2025", 2002L, 2511L,          121,      10,
    "ESP-1800-2025", 2003L, 2511L,          NA_real_, 10,
    "PRT-1800-2025", 2000L, 2511L,          50,       5,
    "PRT-1800-2025", 2001L, 2511L,          55,       5,
    "PRT-1800-2025", 2002L, 2511L,          60.5,     5,
    "PRT-1800-2025", 2003L, 2511L,          NA_real_, 5,
    "ITA-1947-2025", 2000L, 2511L,          80,       8,
    "ITA-1947-2025", 2001L, 2511L,          88,       8,
    "ITA-1947-2025", 2002L, 2511L,          96.8,     8,
    "ITA-1947-2025", 2003L, 2511L,          NA_real_, 8,
    "GRC-1947-2025", 2000L, 2511L,          40,       4,
    "GRC-1947-2025", 2001L, 2511L,          44,       4,
    "GRC-1947-2025", 2002L, 2511L,          48.4,     4,
    "GRC-1947-2025", 2003L, 2511L,          NA_real_, 4
  )

  res_g <- fill_donor_share(
    panel_g,
    val,
    method = "ratio_of_sums",
    include_uncertainty = TRUE,
    options = list(
      mode = "growth",
      item_col = "item_cbs_code",
      weight_col = "w",
      min_donors = 3L
    )
  )

  esp <- res_g[res_g$polity_code == "ESP-1800-2025", ]
  testthat::expect_equal(esp$val[[2L]], 110, tolerance = 1e-12)
  testthat::expect_identical(esp$imputation_status[[2L]], "imputed")
  testthat::expect_true(is.na(esp$val[[4L]]))
  testthat::expect_identical(esp$imputation_status[[4L]], "unfilled")
  testthat::expect_identical(esp$n_donors[[4L]], 0L)

  old_mix <- tibble::tribble(
    ~polity_code,    ~year, ~val,
    "ESP-1800-2025", 1998L, 80,
    "ESP-1800-2025", 1999L, 90,
    "ESP-1800-2025", 2000L, 100,
    "ESP-1800-2025", 2001L, 110,
    "ESP-1800-2025", 2002L, 120,
    "PRT-1800-2025", 1999L, 50,
    "PRT-1800-2025", 2000L, 60,
    "ITA-1947-2025", 1999L, 70,
    "ITA-1947-2025", 2000L, 75
  )
  new_mix <- tibble::tribble(
    ~polity_code,    ~year, ~val,
    "ESP-1800-2025", 2000L, 120,
    "ESP-1800-2025", 2001L, 132,
    "ESP-1800-2025", 2002L, 144,
    "ESP-1800-2025", 2003L, 156,
    "PRT-1800-2025", 2000L, 90,
    "PRT-1800-2025", 2001L, 95
  )

  for (meth in c("ratio", "interp", "difference")) {
    sp <- splice_panel_sources(
      old_mix,
      new_mix,
      val,
      .by = "polity_code",
      method = meth,
      include_uncertainty = TRUE
    )
    st_by_pol <- tapply(sp$splice_status, sp$polity_code, unique)
    testthat::expect_identical(unname(st_by_pol[["ESP-1800-2025"]]), "linked")
    testthat::expect_identical(
      unname(st_by_pol[["PRT-1800-2025"]]),
      "seam_unlinked"
    )
    testthat::expect_identical(
      unname(st_by_pol[["ITA-1947-2025"]]),
      "single_source"
    )
    esp_98 <- sp[sp$polity_code == "ESP-1800-2025" & sp$year == 1998L, ]
    testthat::expect_identical(esp_98$source_splice, "old_spliced")
    testthat::expect_true(is.finite(esp_98$val) && esp_98$val > 0)
  }

  r_new <- whep_carry_access(
    dplyr::mutate(new_mix, data_access = "restricted")
  ) |>
    dplyr::select(-dplyr::all_of("data_access"))
  sp_r <- splice_panel_sources(old_mix, r_new, val, .by = "polity_code")
  testthat::expect_identical(whep_data_access(sp_r), "restricted")
})

testthat::test_that("fill_donor_share resolves item_cbs_code L1, custom polity_regions, and levels", {
  # Auto-resolve comm_group from whep::items_full for item_cbs_code (Additives)
  cbs_df <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~year, ~val,
    "ESP-1800-2025", 4007L,          2020L, NA_real_,
    "ESP-1800-2025", 4010L,          2020L, 10,
    "ESP-1800-2025", 4012L,          2020L, 20,
    "ESP-1800-2025", 4013L,          2020L, 30,
    "PRT-1800-2025", 4007L,          2020L, 99,
    "ITA-1947-2025", 4007L,          2020L, 99,
    "GRC-1947-2025", 4007L,          2020L, 99
  )
  r_cbs <- whep::fill_donor_share(
    cbs_df,
    val,
    options = list(item_col = "item_cbs_code", min_donors = 3L)
  )
  esp_cbs <- r_cbs[
    r_cbs$polity_code == "ESP-1800-2025" & r_cbs$item_cbs_code == 4007L,
  ]
  testthat::expect_identical(esp_cbs$donor_level, "L1_item_group")
  testthat::expect_identical(esp_cbs$n_donors, 3L)
  testthat::expect_equal(esp_cbs$val, 20, tolerance = 1e-12)

  # Custom polity_regions override + custom column names (unquoted & string)
  custom_pr <- tibble::tribble(
    ~polity_code, ~region_un_sub, ~region, ~continent,
    "X1",         "sub_a",        "reg_a", "cont_1",
    "X2",         "sub_a",        "reg_a", "cont_1",
    "X3",         "sub_b",        "reg_a", "cont_1",
    "X4",         "sub_b",        "reg_a", "cont_1",
    "X5",         "sub_c",        "reg_b", "cont_2"
  )
  syn_df <- tibble::tribble(
    ~ent, ~yr,   ~metric,
    "X1", 2020L, NA_real_,
    "X2", 2020L, 10,
    "X3", 2020L, 20,
    "X4", 2020L, 30,
    "X5", 2020L, 999
  )
  r_unq <- whep::fill_donor_share(
    syn_df,
    metric,
    polity_col = ent,
    time_col = yr,
    options = list(polity_regions = custom_pr, min_donors = 3L)
  )
  r_str <- whep::fill_donor_share(
    syn_df,
    "metric",
    polity_col = "ent",
    time_col = "yr",
    options = list(polity_regions = custom_pr, min_donors = 3L)
  )
  testthat::expect_identical(r_unq, r_str)
  x1 <- r_unq[r_unq$ent == "X1", ]
  testthat::expect_identical(x1$donor_level, "L3_region")
  testthat::expect_equal(x1$metric, 20, tolerance = 1e-12)

  # Pre-existing region_un_sub column overrides lookup where non-NA and
  # coalesces from polity_regions where NA
  coal_df <- tibble::tribble(
    ~polity_code,    ~year, ~yield,   ~region_un_sub,
    "ESP-1800-2025", 2020L, NA_real_, NA_character_,
    "PRT-1800-2025", 2020L, 10,       NA_character_,
    "ITA-1947-2025", 2020L, 20,       NA_character_,
    "FRA-1919-2025", 2020L, 30,       "Southern Europe",
    "GRC-1947-2025", 2020L, 999,      "Custom Away"
  )
  r_coal <- whep::fill_donor_share(
    coal_df,
    yield,
    options = list(min_donors = 3L)
  )
  esp_coal <- r_coal[r_coal$polity_code == "ESP-1800-2025", ]
  testthat::expect_identical(esp_coal$donor_level, "L2_region_un_sub")
  testthat::expect_equal(esp_coal$yield, 20, tolerance = 1e-12)

  # Custom levels subset skips L2_region_un_sub directly to L3_region
  r_lvl <- whep::fill_donor_share(
    coal_df,
    yield,
    options = list(
      levels = c("L3_region", "L5_global"),
      min_donors = 3L
    )
  )
  esp_lvl <- r_lvl[r_lvl$polity_code == "ESP-1800-2025", ]
  testthat::expect_identical(esp_lvl$donor_level, "L3_region")
  testthat::expect_identical(esp_lvl$n_donors, 4L)
})

testthat::test_that("fill_donor_share enforces weight invariants, zeros, denominators, and SDs", {
  # Weight-rescaling invariance + donor_max_share in [1/n, 1] + CI level scaling
  w_df <- tibble::tribble(
    ~polity_code,    ~year, ~yield,   ~wt, ~sd_obs,
    "ESP-1800-2025", 2020L, NA_real_, 50,  NA_real_,
    "PRT-1800-2025", 2020L, 2.0,      10,  0.05,
    "ITA-1947-2025", 2020L, 4.0,      30,  0.10,
    "GRC-1947-2025", 2020L, 6.0,      10,  0.15,
    "MLT-1964-2025", 2020L, 99.0,     0,   0.05,
    "CYP-1960-2025", 2020L, 99.0,     NA,  0.05
  )
  r_w1 <- whep::fill_donor_share(
    w_df,
    yield,
    method = "ratio_of_sums",
    include_uncertainty = TRUE,
    options = list(
      weight_col = "wt",
      sd_col = "sd_obs",
      min_donors = 3L,
      level = 0.50
    )
  )
  r_w2 <- whep::fill_donor_share(
    dplyr::mutate(w_df, wt = .data$wt * 25),
    yield,
    method = "ratio_of_sums",
    include_uncertainty = TRUE,
    options = list(
      weight_col = "wt",
      sd_col = "sd_obs",
      min_donors = 3L,
      level = 0.50
    )
  )
  r_w95 <- whep::fill_donor_share(
    w_df,
    yield,
    method = "ratio_of_sums",
    include_uncertainty = TRUE,
    options = list(
      weight_col = "wt",
      sd_col = "sd_obs",
      min_donors = 3L,
      level = 0.95
    )
  )
  esp1 <- r_w1[r_w1$polity_code == "ESP-1800-2025", ]
  esp2 <- r_w2[r_w2$polity_code == "ESP-1800-2025", ]
  esp95 <- r_w95[r_w95$polity_code == "ESP-1800-2025", ]

  # MLT (wt=0) and CYP (wt=NA) excluded from pool -> exact 3 donors
  testthat::expect_identical(esp1$n_donors, 3L)
  testthat::expect_equal(esp1$yield, esp2$yield, tolerance = 1e-12)
  testthat::expect_equal(
    esp1$donor_max_share,
    esp2$donor_max_share,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    esp1$value_sd_log,
    esp2$value_sd_log,
    tolerance = 1e-12
  )
  testthat::expect_gte(esp1$donor_max_share, 1 / esp1$n_donors)
  testthat::expect_lte(esp1$donor_max_share, 1)
  testthat::expect_identical(esp1$donor_dominant, esp1$donor_max_share > 0.5)
  testthat::expect_equal(
    esp1$value_lower,
    esp1$yield * exp(-stats::qnorm(0.75) * esp1$value_sd_log),
    tolerance = 1e-12
  )
  testthat::expect_lt(esp95$value_lower, esp1$value_lower)
  testthat::expect_gt(esp95$value_upper, esp1$value_upper)

  # Identical donors: zero between-donor variance -> exact obs_var propagation
  eq_df <- tibble::tribble(
    ~polity_code,    ~year, ~yield,   ~flag,
    "ESP-1800-2025", 2020L, NA_real_, NA_character_,
    "PRT-1800-2025", 2020L, 5.0,      "F1",
    "ITA-1947-2025", 2020L, 5.0,      "F1",
    "GRC-1947-2025", 2020L, 5.0,      "UNMAPPED"
  )
  rel_tbl <- tibble::tibble(flag = "F1", obs_sd_log = 0.06)
  r_eq_nosd <- whep::fill_donor_share(
    eq_df,
    yield,
    include_uncertainty = TRUE,
    options = list(min_donors = 3L)
  )
  r_eq_rel <- whep::fill_donor_share(
    eq_df,
    yield,
    include_uncertainty = TRUE,
    options = list(
      flag_col = "flag",
      reliability = rel_tbl,
      default_sd = 0.12,
      min_donors = 3L
    )
  )
  testthat::expect_equal(
    r_eq_nosd$value_sd_log[r_eq_nosd$polity_code == "ESP-1800-2025"],
    0,
    tolerance = 1e-12
  )
  exp_obs_sd <- sqrt((1 / 9) * (0.06^2 + 0.06^2 + 0.12^2))
  testthat::expect_equal(
    r_eq_rel$value_sd_log[r_eq_rel$polity_code == "ESP-1800-2025"],
    exp_obs_sd,
    tolerance = 1e-12
  )

  # Denominator edge cases: target denom = NA (unfilled), target denom = 0
  # (filled as 0, sd_log = NA), donor denom = 0 or NA (excluded)
  den_df <- tibble::tribble(
    ~polity_code,    ~year, ~food,    ~supply,
    "ESP-1800-2025", 2020L, NA_real_, NA_real_,
    "ESP-1800-2025", 2021L, NA_real_, 0,
    "PRT-1800-2025", 2020L, 10,       100,
    "ITA-1947-2025", 2020L, 20,       100,
    "GRC-1947-2025", 2020L, 30,       100,
    "PRT-1800-2025", 2021L, 10,       100,
    "ITA-1947-2025", 2021L, 20,       100,
    "GRC-1947-2025", 2021L, 30,       100,
    "MLT-1964-2025", 2021L, 999,      0,
    "CYP-1960-2025", 2021L, 999,      NA_real_
  )
  r_den <- whep::fill_donor_share(
    den_df,
    food,
    include_uncertainty = TRUE,
    options = list(denominator_col = "supply", min_donors = 3L)
  )
  e20 <- r_den[r_den$polity_code == "ESP-1800-2025" & r_den$year == 2020L, ]
  e21 <- r_den[r_den$polity_code == "ESP-1800-2025" & r_den$year == 2021L, ]
  testthat::expect_identical(e20$imputation_status, "unfilled")
  testthat::expect_identical(e20$n_donors, 0L)
  testthat::expect_equal(e21$food, 0)
  testthat::expect_identical(e21$imputation_status, "imputed")
  testthat::expect_identical(e21$n_donors, 3L)
  testthat::expect_true(is.na(e21$value_sd_log))

  # All-zero donors (abs_sum == 0) & signed unweighted donors
  zero_df <- tibble::tribble(
    ~polity_code,    ~year, ~val,
    "ESP-1800-2025", 2020L, NA_real_,
    "PRT-1800-2025", 2020L, 0,
    "ITA-1947-2025", 2020L, 0,
    "GRC-1947-2025", 2020L, 0
  )
  r_z0 <- whep::fill_donor_share(
    zero_df,
    val,
    include_uncertainty = TRUE,
    options = list(min_donors = 3L)
  )
  ez0 <- r_z0[r_z0$polity_code == "ESP-1800-2025", ]
  testthat::expect_equal(ez0$val, 0)
  testthat::expect_equal(ez0$donor_max_share, 1 / 3, tolerance = 1e-12)
  testthat::expect_true(is.na(ez0$value_sd_log))

  sgn_df <- tibble::tribble(
    ~polity_code,    ~year, ~val,
    "ESP-1800-2025", 2020L, NA_real_,
    "PRT-1800-2025", 2020L, -10,
    "ITA-1947-2025", 2020L, 20,
    "GRC-1947-2025", 2020L, 50
  )
  r_sgn <- whep::fill_donor_share(sgn_df, val, options = list(min_donors = 3L))
  esgn <- r_sgn[r_sgn$polity_code == "ESP-1800-2025", ]
  testthat::expect_equal(esgn$val, 20, tolerance = 1e-12)
  testthat::expect_equal(esgn$donor_max_share, 50 / 80, tolerance = 1e-12)

  # published_zero is protected AND eligible to donate; weak NA treated FALSE
  pz_df <- tibble::tribble(
    ~polity_code,    ~year, ~val,     ~st,              ~wk,
    "ESP-1800-2025", 2020L, NA_real_, "missing",        FALSE,
    "PRT-1800-2025", 2020L, 0,        "published_zero", NA,
    "ITA-1947-2025", 2020L, 6,        "observed",       NA,
    "GRC-1947-2025", 2020L, 9,        "observed",       FALSE,
    "MLT-1964-2025", 2020L, 0,        "structural_zero", FALSE
  )
  r_pz <- whep::fill_donor_share(
    pz_df,
    val,
    include_uncertainty = TRUE,
    options = list(status_col = "st", weak_obs_col = "wk", min_donors = 3L)
  )
  testthat::expect_equal(
    r_pz$val[r_pz$polity_code == "ESP-1800-2025"],
    5,
    tolerance = 1e-12
  )
  testthat::expect_identical(
    r_pz$imputation_status[r_pz$polity_code == "PRT-1800-2025"],
    "published_zero"
  )

  # All-observed early exit, all-NA logical input, and single-row input
  obs_only <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "PRT-1800-2025"),
    year = c(2020L, 2020L),
    val = c(10, 20)
  )
  r_obs <- whep::fill_donor_share(obs_only, val, include_uncertainty = TRUE)
  testthat::expect_true(all(r_obs$imputation_status == "observed"))
  testthat::expect_true(all(is.na(r_obs$donor_level)))

  all_na <- tibble::tibble(
    polity_code = c("ESP-1800-2025", "PRT-1800-2025"),
    year = c(2020L, 2020L),
    val = c(NA, NA)
  )
  r_na <- whep::fill_donor_share(all_na, val, include_uncertainty = TRUE)
  testthat::expect_true(all(r_na$imputation_status == "unfilled"))
  testthat::expect_true(all(r_na$n_donors == 0L))

  one_row <- all_na[1L, ]
  r_one_s <- whep::fill_donor_share(one_row, val, include_uncertainty = TRUE)
  r_one_g <- whep::fill_donor_share(
    one_row,
    val,
    include_uncertainty = TRUE,
    options = list(mode = "growth")
  )
  testthat::expect_identical(r_one_s$imputation_status, "unfilled")
  testthat::expect_identical(r_one_g$imputation_status, "unfilled")
})

testthat::test_that("fill_donor_share growth mode covers L1, L4, L5, escalation, and bridging", {
  # L1_item_group in growth mode + escalation when dominated at L1
  l1_g <- tibble::tribble(
    ~polity_code,    ~item_code, ~grp, ~year, ~val,
    "ESP-1800-2025", "wheat",    "G1", 2019L, 100,
    "ESP-1800-2025", "wheat",    "G1", 2020L, NA_real_,
    "ESP-1800-2025", "barley",   "G1", 2019L, 800,
    "ESP-1800-2025", "barley",   "G1", 2020L, 960,
    "ESP-1800-2025", "oats",     "G1", 2019L, 100,
    "ESP-1800-2025", "oats",     "G1", 2020L, 120,
    "ESP-1800-2025", "rye",      "G1", 2019L, 100,
    "ESP-1800-2025", "rye",      "G1", 2020L, 120,
    "PRT-1800-2025", "wheat",    "G1", 2019L, 100,
    "PRT-1800-2025", "wheat",    "G1", 2020L, 150,
    "ITA-1947-2025", "wheat",    "G1", 2019L, 100,
    "ITA-1947-2025", "wheat",    "G1", 2020L, 150,
    "GRC-1947-2025", "wheat",    "G1", 2019L, 100,
    "GRC-1947-2025", "wheat",    "G1", 2020L, 150
  )
  r_l1_flag <- whep::fill_donor_share(
    l1_g,
    val,
    options = list(
      mode = "growth",
      item_col = "item_code",
      item_group_col = "grp",
      min_donors = 3L,
      max_donor_share = 0.5,
      on_dominance = "flag"
    )
  )
  r_l1_esc <- whep::fill_donor_share(
    l1_g,
    val,
    options = list(
      mode = "growth",
      item_col = "item_code",
      item_group_col = "grp",
      min_donors = 3L,
      max_donor_share = 0.5,
      on_dominance = "escalate"
    )
  )
  w_flag <- r_l1_flag[
    r_l1_flag$polity_code == "ESP-1800-2025" &
      r_l1_flag$item_code == "wheat" &
      r_l1_flag$year == 2020L,
  ]
  w_esc <- r_l1_esc[
    r_l1_esc$polity_code == "ESP-1800-2025" &
      r_l1_esc$item_code == "wheat" &
      r_l1_esc$year == 2020L,
  ]
  testthat::expect_identical(w_flag$donor_level, "L1_item_group")
  testthat::expect_true(w_flag$donor_dominant)
  testthat::expect_equal(w_flag$val, 120, tolerance = 1e-12)
  testthat::expect_identical(w_esc$donor_level, "L2_region_un_sub")
  testthat::expect_false(w_esc$donor_dominant)
  testthat::expect_equal(w_esc$val, 150, tolerance = 1e-12)

  # L4_continent and L5_global growth fallback + step_cache reuse across 2 pols
  l4_l5 <- tibble::tribble(
    ~polity_code,    ~year, ~val,
    "ESP-1800-2025", 2019L, 100,
    "ESP-1800-2025", 2020L, NA_real_,
    "PRT-1800-2025", 2019L, 50,
    "PRT-1800-2025", 2020L, NA_real_,
    "POL-1945-2025", 2019L, 100,
    "POL-1945-2025", 2020L, 120,
    "HUN-1947-2025", 2019L, 100,
    "HUN-1947-2025", 2020L, 120,
    "CZE-1993-2025", 2019L, 100,
    "CZE-1993-2025", 2020L, 120,
    "USA-1959-2025", 2019L, 100,
    "USA-1959-2025", 2020L, 200
  )
  r_l4 <- whep::fill_donor_share(
    l4_l5,
    val,
    options = list(mode = "growth", min_donors = 3L)
  )
  e4 <- r_l4[r_l4$polity_code == "ESP-1800-2025" & r_l4$year == 2020L, ]
  p4 <- r_l4[r_l4$polity_code == "PRT-1800-2025" & r_l4$year == 2020L, ]
  testthat::expect_identical(e4$donor_level, "L4_continent")
  testthat::expect_identical(p4$donor_level, "L4_continent")
  testthat::expect_equal(c(e4$val, p4$val), c(120, 60), tolerance = 1e-12)

  # Require 4 donors -> L4 Europe only has 3, so escalates to L5_global (4)
  r_l5 <- whep::fill_donor_share(
    l4_l5,
    val,
    options = list(mode = "growth", min_donors = 4L)
  )
  e5 <- r_l5[r_l5$polity_code == "ESP-1800-2025" & r_l5$year == 2020L, ]
  testthat::expect_identical(e5$donor_level, "L5_global")
  testthat::expect_identical(e5$n_donors, 4L)
  testthat::expect_equal(e5$val, 140, tolerance = 1e-12)

  # Exact irregular-grid 2-step interior bridging weight alpha = (t - t_l)/(t_r - t_l)
  irr_df <- tibble::tribble(
    ~polity_code,    ~year, ~val,     ~sd_obs,
    "ESP-1800-2025", 2000L, 100,      0.04,
    "ESP-1800-2025", 2002L, NA_real_, NA_real_,
    "ESP-1800-2025", 2005L, NA_real_, NA_real_,
    "ESP-1800-2025", 2010L, 400,      0.04,
    "PRT-1800-2025", 2000L, 100,      0.05,
    "PRT-1800-2025", 2002L, 100,      0.05,
    "PRT-1800-2025", 2005L, 100,      0.05,
    "PRT-1800-2025", 2010L, 100,      0.05,
    "ITA-1947-2025", 2000L, 100,      0.05,
    "ITA-1947-2025", 2002L, 100,      0.05,
    "ITA-1947-2025", 2005L, 100,      0.05,
    "ITA-1947-2025", 2010L, 100,      0.05,
    "GRC-1947-2025", 2000L, 100,      0.05,
    "GRC-1947-2025", 2002L, 100,      0.05,
    "GRC-1947-2025", 2005L, 100,      0.05,
    "GRC-1947-2025", 2010L, 100,      0.05
  )
  # Donors have zero growth (log_g = 0), so fwd_log = log(100), bwd_log = log(400)
  # Year 2002: alpha = 2/10 = 0.2 -> exp(0.8*log(100) + 0.2*log(400))
  # Year 2005: alpha = 5/10 = 0.5 -> exp(0.5*log(100) + 0.5*log(400)) = 200
  r_irr <- whep::fill_donor_share(
    irr_df,
    val,
    include_uncertainty = TRUE,
    options = list(mode = "growth", sd_col = "sd_obs", min_donors = 3L)
  )
  esp_i <- r_irr[r_irr$polity_code == "ESP-1800-2025", ]
  testthat::expect_equal(
    esp_i$val[[2L]],
    exp(0.8 * log(100) + 0.2 * log(400)),
    tolerance = 1e-12
  )
  testthat::expect_equal(esp_i$val[[3L]], 200, tolerance = 1e-12)

  # Zero-only anchor leaves missing row unfilled and preserves zero; weak_obs
  # excluded from growth donor pool
  z_anc <- tibble::tribble(
    ~polity_code,    ~year, ~val,     ~weak,
    "ESP-1800-2025", 2019L, 0,        FALSE,
    "ESP-1800-2025", 2020L, NA_real_, FALSE,
    "PRT-1800-2025", 2019L, 10,       FALSE,
    "PRT-1800-2025", 2020L, 12,       FALSE,
    "ITA-1947-2025", 2019L, 20,       FALSE,
    "ITA-1947-2025", 2020L, 24,       FALSE,
    "GRC-1947-2025", 2019L, 30,       TRUE,
    "GRC-1947-2025", 2020L, 900,      TRUE
  )
  r_za <- whep::fill_donor_share(
    z_anc,
    val,
    include_uncertainty = TRUE,
    options = list(mode = "growth", weak_obs_col = "weak", min_donors = 2L)
  )
  esp_za <- r_za[r_za$polity_code == "ESP-1800-2025", ]
  testthat::expect_equal(esp_za$val[[1L]], 0)
  testthat::expect_true(is.na(esp_za$val[[2L]]))
  testthat::expect_identical(esp_za$imputation_status[[2L]], "unfilled")
  testthat::expect_equal(
    r_za$val[r_za$polity_code == "GRC-1947-2025"],
    c(30, 900)
  )
})

testthat::test_that("splice_panel_sources covers estimators, bounds, benchmark_year, and zeros", {
  # Distinct overlap ratios (1.1, 1.2, 1.5) to separate geometric, median,
  # ratio_of_sums, and ratio_bounds clamping
  old_est <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 1999:2002,
    value = c(100, 100, 200, 100)
  )
  new_est <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2000:2003,
    value = c(110, 240, 150, 160)
  )

  r_geo <- whep::splice_panel_sources(
    old_est,
    new_est,
    value,
    options = list(ratio_estimator = "geometric", max_ratio_cv = 0.5)
  )
  r_med <- whep::splice_panel_sources(
    old_est,
    new_est,
    value,
    options = list(ratio_estimator = "median", max_ratio_cv = 0.5)
  )
  r_ros <- whep::splice_panel_sources(
    old_est,
    new_est,
    value,
    options = list(ratio_estimator = "ratio_of_sums", max_ratio_cv = 0.5)
  )
  r_hi <- whep::splice_panel_sources(
    old_est,
    new_est,
    value,
    options = list(
      ratio_estimator = "ratio_of_sums",
      ratio_bounds = c(0.5, 1.2),
      max_ratio_cv = 0.5
    )
  )
  r_lo <- whep::splice_panel_sources(
    old_est,
    new_est,
    value,
    options = list(
      ratio_estimator = "ratio_of_sums",
      ratio_bounds = c(1.4, 2.0),
      max_ratio_cv = 0.5
    )
  )
  testthat::expect_equal(
    unique(r_geo$overlap_ratio),
    (1.1 * 1.2 * 1.5)^(1 / 3),
    tolerance = 1e-12
  )
  testthat::expect_equal(unique(r_med$overlap_ratio), 1.2, tolerance = 1e-12)
  testthat::expect_equal(
    unique(r_ros$overlap_ratio),
    500 / 400,
    tolerance = 1e-12
  )
  testthat::expect_equal(unique(r_hi$overlap_ratio), 1.2, tolerance = 1e-12)
  testthat::expect_equal(unique(r_lo$overlap_ratio), 1.4, tolerance = 1e-12)
  testthat::expect_equal(r_lo$value[r_lo$year == 1999L], 140, tolerance = 1e-12)

  # diff_estimator = "median" vs "mean" with an outlier year
  r_dmean <- whep::splice_panel_sources(
    old_est,
    new_est,
    value,
    method = "difference",
    options = list(diff_estimator = "mean", max_diff_rel_sd = 1.0)
  )
  r_dmed <- whep::splice_panel_sources(
    old_est,
    new_est,
    value,
    method = "difference",
    options = list(diff_estimator = "median", max_diff_rel_sd = 1.0)
  )
  # Overlap diffs are (10, 40, 50): mean = 100/3, median = 40
  testthat::expect_equal(
    unique(r_dmean$overlap_diff),
    100 / 3,
    tolerance = 1e-12
  )
  testthat::expect_equal(unique(r_dmed$overlap_diff), 40, tolerance = 1e-12)

  # Explicit benchmark_year clamping for both anchor = "new" and anchor = "old"
  old_b <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 1957:1963,
    value = c(60, 70, 80, 90, 100, 110, 120)
  )
  new_b <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 1961:1966,
    value = c(125, 137.5, 150, 162.5, 175, 187.5)
  )
  r_bn <- whep::splice_panel_sources(
    old_b,
    new_b,
    value,
    method = "interp",
    options = list(anchor = "new", benchmark_year = 1958L)
  )
  # Years <= 1958 get weight 0 (unadjusted); 1959 gets 1/3; 1960 gets 2/3
  testthat::expect_equal(
    r_bn$value[r_bn$year %in% 1957:1960],
    c(60, 70, 80 * (1.25^(1 / 3)), 90 * (1.25^(2 / 3))),
    tolerance = 1e-12
  )

  r_bo <- whep::splice_panel_sources(
    old_b,
    new_b,
    value,
    method = "interp",
    options = list(anchor = "old", benchmark_year = 1965L)
  )
  # seam_year = 1963, ratio = 0.8: 1964 gets w = 0.5, 1965 & 1966 get w = 0
  testthat::expect_equal(
    r_bo$value[r_bo$year %in% 1964:1966],
    c(162.5 * (0.8^0.5), 175, 187.5),
    tolerance = 1e-12
  )

  # anchor = "old" with unlinked seam -> new_unadjusted
  r_ou <- whep::splice_panel_sources(
    old_b[old_b$year <= 1961L, ],
    new_b,
    value,
    include_uncertainty = TRUE,
    options = list(anchor = "old", min_overlap = 3L)
  )
  testthat::expect_true(all(r_ou$splice_status == "seam_unlinked"))
  testthat::expect_true(all(
    r_ou$source_splice[r_ou$year > 1961L] == "new_unadjusted"
  ))

  # Non-wedge interior NA in new_data filled by old_data under interp gets w = 1
  old_gap <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2000:2004,
    value = c(100, 110, 120, 130, 140)
  )
  new_gap <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2000:2004,
    value = c(120, 132, NA_real_, 156, 168)
  )
  r_gap <- whep::splice_panel_sources(
    old_gap,
    new_gap,
    value,
    method = "interp",
    options = list(min_overlap = 3L)
  )
  row_02 <- r_gap[r_gap$year == 2002L, ]
  testthat::expect_equal(row_02$value, 144, tolerance = 1e-12)
  testthat::expect_equal(row_02$splice_spread, 0, tolerance = 1e-12)

  # min_overlap = 1L single overlap year + sd_col only in old_data
  old_1 <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item = "w",
    year = c(2019L, 2020L),
    value = c(80, 100),
    obs_sd = c(0.05, NA_real_)
  )
  new_1 <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    item = "w",
    year = c(2020L, 2021L),
    value = c(120, 130)
  )
  r_1 <- whep::splice_panel_sources(
    old_1,
    new_1,
    value,
    .by = c("polity_code", "item"),
    include_uncertainty = TRUE,
    options = list(min_overlap = 1L, sd_col = "obs_sd")
  )
  testthat::expect_true(all(r_1$splice_status == "linked"))
  testthat::expect_equal(unique(r_1$overlap_ratio_cv), 0, tolerance = 1e-12)
  testthat::expect_equal(unique(r_1$overlap_diff_sd), 0, tolerance = 1e-12)
  testthat::expect_equal(
    r_1$value_sd_log[r_1$year == 2019L],
    0.05,
    tolerance = 1e-12
  )

  # All-zero overlap: ratio -> seam_unlinked; difference -> linked if d_sd == 0,
  # seam_unlinked if anchor == 0 and d_sd > 0
  z_old <- tibble::tibble(year = 2018:2022, value = c(10, 20, 0, 0, 0))
  z_new <- tibble::tibble(year = 2020:2023, value = c(0, 0, 0, 5))
  r_zr <- whep::splice_panel_sources(
    z_old,
    z_new,
    value,
    .by = NULL,
    method = "ratio"
  )
  r_zd <- whep::splice_panel_sources(
    z_old,
    z_new,
    value,
    .by = NULL,
    method = "difference",
    include_uncertainty = TRUE
  )
  testthat::expect_true(all(r_zr$splice_status == "seam_unlinked"))
  testthat::expect_true(all(r_zd$splice_status == "linked"))

  z_old_noisy <- tibble::tibble(year = 2019:2022, value = c(5, 1, 2, 3))
  r_zbad <- whep::splice_panel_sources(
    z_old_noisy,
    z_new,
    value,
    .by = NULL,
    method = "difference"
  )
  testthat::expect_true(all(r_zbad$splice_status == "seam_unlinked"))

  # Difference method CI when spliced value is negative -> sd_log = NA_real_
  old_neg <- tibble::tibble(year = 2018:2021, value = c(-50, 10, 20, 30))
  new_neg <- tibble::tibble(year = 2019:2022, value = c(15, 25, 35, 45))
  r_neg <- whep::splice_panel_sources(
    old_neg,
    new_neg,
    value,
    .by = NULL,
    method = "difference",
    include_uncertainty = TRUE
  )
  testthat::expect_equal(
    r_neg$value[r_neg$year == 2018L],
    -45,
    tolerance = 1e-12
  )
  testthat::expect_true(is.na(r_neg$value_sd_log[r_neg$year == 2018L]))

  # Both NA on same year -> source_splice = "missing"; 0-row old + non-empty new
  na_old <- tibble::tibble(year = 2018:2021, value = c(80, NA_real_, 100, 110))
  na_new <- tibble::tibble(year = 2019:2022, value = c(NA_real_, 120, 132, 144))
  r_both_na <- whep::splice_panel_sources(
    na_old,
    na_new,
    value,
    .by = NULL,
    include_uncertainty = TRUE,
    options = list(min_overlap = 2L)
  )
  testthat::expect_identical(
    r_both_na$source_splice[r_both_na$year == 2019L],
    "missing"
  )
  testthat::expect_identical(
    r_both_na$imputation_status[r_both_na$year == 2019L],
    "unfilled"
  )

  r_o0 <- whep::splice_panel_sources(
    na_old[0L, ],
    na_new,
    value,
    .by = NULL
  )
  testthat::expect_true(all(r_o0$splice_status == "single_source"))
  testthat::expect_identical(nrow(r_o0), nrow(na_new))
})

testthat::test_that("fill_donor_share and splice_panel_sources carry restricted provenance", {
  dnr_pub <- tibble::tribble(
    ~polity_code,    ~year, ~yield,
    "ESP-1800-2025", 2019L, 3.0,
    "ESP-1800-2025", 2020L, NA_real_,
    "PRT-1800-2025", 2019L, 3.0,
    "PRT-1800-2025", 2020L, 3.3,
    "ITA-1947-2025", 2019L, 3.5,
    "ITA-1947-2025", 2020L, 3.85,
    "GRC-1947-2025", 2019L, 4.0,
    "GRC-1947-2025", 2020L, 4.4
  )
  dnr_rest <- whep::whep_carry_access(
    dplyr::mutate(dnr_pub, data_access = "restricted")
  ) |>
    dplyr::select(-dplyr::all_of("data_access"))

  testthat::expect_false(
    inherits(whep::fill_donor_share(dnr_pub, yield), "whep_restricted_tbl")
  )
  for (md in c("share", "growth")) {
    out_r <- whep::fill_donor_share(dnr_rest, yield, options = list(mode = md))
    testthat::expect_s3_class(out_r, "whep_restricted_tbl")
    testthat::expect_identical(whep::whep_data_access(out_r), "restricted")
  }
  out_re <- whep::fill_donor_share(dnr_rest[0L, ], yield)
  testthat::expect_s3_class(out_re, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(out_re), "restricted")

  old_pub <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2000:2002,
    value = c(100, 110, 120)
  )
  new_pub <- tibble::tibble(
    polity_code = "ESP-1800-2025",
    year = 2001:2003,
    value = c(120, 132, 144)
  )
  old_rest <- whep::whep_carry_access(
    dplyr::mutate(old_pub, data_access = "restricted")
  ) |>
    dplyr::select(-dplyr::all_of("data_access"))

  sp_pub <- whep::splice_panel_sources(old_pub, new_pub, value)
  testthat::expect_false(inherits(sp_pub, "whep_restricted_tbl"))

  sp_old_r <- whep::splice_panel_sources(old_rest, new_pub, value)
  testthat::expect_s3_class(sp_old_r, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(sp_old_r), "restricted")

  sp_emp_r <- whep::splice_panel_sources(old_rest[0L, ], new_pub[0L, ], value)
  testthat::expect_s3_class(sp_emp_r, "whep_restricted_tbl")
  testthat::expect_identical(whep::whep_data_access(sp_emp_r), "restricted")
})

testthat::test_that("fill_donor_share and splice_panel_sources reject remaining invalid inputs", {
  ok_df <- tibble::tribble(
    ~polity_code,    ~year, ~value, ~w,  ~d,  ~sd_v,
    "ESP-1800-2025", 2020L, 10,     1,   10,  0.1,
    "PRT-1800-2025", 2020L, 20,     2,   20,  0.2
  )

  # fill_donor_share remaining option & column guards
  testthat::expect_error(whep::fill_donor_share(ok_df, NULL), "column name")
  testthat::expect_error(
    whep::fill_donor_share(ok_df, value, options = list(levels = character(0))),
    "unique non-empty"
  )
  testthat::expect_error(
    whep::fill_donor_share(
      ok_df,
      value,
      options = list(levels = c("L5_global", "L5_global"))
    ),
    "unique non-empty"
  )
  testthat::expect_error(
    whep::fill_donor_share(
      ok_df,
      value,
      options = list(min_donors = c(2L, 3L))
    ),
    "uniquely named"
  )
  testthat::expect_error(
    whep::fill_donor_share(
      ok_df,
      value,
      options = list(min_donors = c(L9_bad = 2L))
    ),
    "Unknown level"
  )
  testthat::expect_error(
    whep::fill_donor_share(ok_df, value, options = list(max_donor_share = 0)),
    "\\(0, 1\\]"
  )
  testthat::expect_error(
    whep::fill_donor_share(ok_df, value, options = list(default_sd = 0)),
    "range"
  )
  testthat::expect_error(
    whep::fill_donor_share(ok_df, value, options = list(level = 1)),
    "range"
  )
  testthat::expect_error(
    whep::fill_donor_share(
      ok_df,
      value,
      options = list(polity_regions = tibble::tibble(polity_code = "A"))
    ),
    "polity_regions"
  )
  testthat::expect_error(
    whep::fill_donor_share(ok_df, value, options = list(.by = c(""))),
    "character"
  )
  testthat::expect_error(
    whep::fill_donor_share(ok_df, value, options = list(.by = "missing")),
    "not found"
  )
  testthat::expect_error(
    whep::fill_donor_share(
      dplyr::mutate(ok_df, w = c(-1, 2)),
      value,
      options = list(weight_col = "w")
    ),
    "non-negative"
  )
  testthat::expect_error(
    whep::fill_donor_share(
      dplyr::mutate(ok_df, d = c(Inf, 2)),
      value,
      options = list(denominator_col = "d")
    ),
    "non-negative"
  )
  testthat::expect_error(
    whep::fill_donor_share(
      dplyr::mutate(ok_df, sd_v = c(0, 0.2)),
      value,
      options = list(sd_col = "sd_v")
    ),
    "positive"
  )
  testthat::expect_error(
    whep::fill_donor_share(
      dplyr::mutate(ok_df, value = c(Inf, 20)),
      value
    ),
    "Inf or NaN"
  )
  testthat::expect_error(
    whep::fill_donor_share(
      dplyr::mutate(ok_df, year = c(2020.5, 2020)),
      value
    ),
    "integer-valued"
  )
  testthat::expect_error(
    whep::fill_donor_share(
      dplyr::mutate(ok_df, polity_code = c(1L, 2L)),
      value
    ),
    "character"
  )

  # splice_panel_sources remaining option & column guards
  testthat::expect_error(
    whep::splice_panel_sources(
      ok_df,
      ok_df,
      value,
      options = list(overlap_years = integer(0))
    ),
    "non-empty"
  )
  testthat::expect_error(
    whep::splice_panel_sources(
      ok_df,
      ok_df,
      value,
      options = list(overlap_years = c(2020.5))
    ),
    "integer"
  )
  testthat::expect_error(
    whep::splice_panel_sources(
      ok_df,
      ok_df,
      value,
      options = list(benchmark_year = c(2019L, 2020L))
    ),
    "single integer"
  )
  testthat::expect_error(
    whep::splice_panel_sources(
      ok_df,
      ok_df,
      value,
      options = list(max_ratio_cv = 0)
    ),
    "range"
  )
  testthat::expect_error(
    whep::splice_panel_sources(
      ok_df,
      ok_df,
      value,
      options = list(max_diff_rel_sd = -0.1)
    ),
    "range"
  )
  testthat::expect_error(
    whep::splice_panel_sources(
      ok_df,
      ok_df,
      value,
      options = list(ratio_bounds = c(-1, 2))
    ),
    "ratio_bounds"
  )
  testthat::expect_error(
    whep::splice_panel_sources(
      ok_df,
      ok_df,
      value,
      options = list(sd_col = 123)
    ),
    "column name"
  )
  testthat::expect_error(
    whep::splice_panel_sources(
      dplyr::mutate(ok_df, sd_v = c("a", "b")),
      ok_df,
      value,
      options = list(sd_col = "sd_v")
    ),
    "numeric"
  )
  testthat::expect_error(
    whep::splice_panel_sources(
      dplyr::mutate(ok_df, sd_v = c(-0.1, 0.2)),
      ok_df,
      value,
      options = list(sd_col = "sd_v")
    ),
    "positive"
  )
  testthat::expect_error(
    whep::splice_panel_sources(
      ok_df,
      ok_df,
      value,
      options = list(flag_col = "missing_flag")
    ),
    "not found"
  )
  testthat::expect_error(
    whep::splice_panel_sources(
      ok_df,
      ok_df,
      value,
      options = list(flag_col = 123)
    ),
    "column name"
  )
  testthat::expect_error(
    whep::splice_panel_sources(ok_df, "bad_new", value),
    "data frame"
  )
})

testthat::test_that("fill_donor_share keeps NA keys isolated from series and literal 'NA'", {
  # 1. Growth mode: NA item_col must not fuse onto preceding non-NA item series
  df_item <- tibble::tribble(
    ~polity_code,    ~item,         ~year, ~val,
    "ESP-1800-2025", "wheat",       2020L, 100,
    "ESP-1800-2025", "wheat",       2021L, NA_real_,
    "ESP-1800-2025", NA_character_, 2021L, NA_real_,
    "PRT-1800-2025", "wheat",       2020L, 10,
    "PRT-1800-2025", "wheat",       2021L, 15,
    "ITA-1947-2025", "wheat",       2020L, 20,
    "ITA-1947-2025", "wheat",       2021L, 30,
    "GRC-1947-2025", "wheat",       2020L, 30,
    "GRC-1947-2025", "wheat",       2021L, 45
  )
  res_item <- whep::fill_donor_share(
    df_item,
    val,
    include_uncertainty = TRUE,
    options = list(mode = "growth", item_col = "item", min_donors = 3L)
  )
  esp_na_item <- res_item |>
    dplyr::filter(.data$polity_code == "ESP-1800-2025", is.na(.data$item))
  esp_wheat <- res_item |>
    dplyr::filter(
      .data$polity_code == "ESP-1800-2025",
      .data$item == "wheat",
      .data$year == 2021L
    )
  testthat::expect_true(is.na(esp_na_item$val))
  testthat::expect_true(is.na(esp_na_item$donor_level))
  testthat::expect_equal(esp_na_item$n_donors, 0L)
  testthat::expect_equal(esp_na_item$imputation_status, "unfilled")
  testthat::expect_equal(esp_wheat$val, 150, tolerance = 1e-12)
  testthat::expect_equal(esp_wheat$donor_level, "L2_region_un_sub")

  # 2. Growth mode: NA polity_code must not fuse onto preceding polity series
  df_pol <- tibble::tribble(
    ~polity_code,    ~year, ~val,
    "ZZZ-1800-2025", 2020L, 100,
    NA_character_,   2021L, NA_real_,
    "PRT-1800-2025", 2020L, 10,
    "PRT-1800-2025", 2021L, 15,
    "ITA-1947-2025", 2020L, 20,
    "ITA-1947-2025", 2021L, 30,
    "GRC-1947-2025", 2020L, 30,
    "GRC-1947-2025", 2021L, 45
  )
  res_pol <- whep::fill_donor_share(
    df_pol,
    val,
    include_uncertainty = TRUE,
    options = list(mode = "growth", min_donors = 3L)
  )
  na_pol_row <- res_pol |> dplyr::filter(is.na(.data$polity_code))
  testthat::expect_true(is.na(na_pol_row$val))
  testthat::expect_equal(na_pol_row$n_donors, 0L)
  testthat::expect_equal(na_pol_row$imputation_status, "unfilled")

  # 3. Growth mode: single and multi-column .by with NA must not fuse series
  df_by1 <- tibble::tribble(
    ~polity_code,    ~stratum,      ~year, ~val,
    "ESP-1800-2025", "a",           2020L, 100,
    "ESP-1800-2025", NA_character_, 2021L, NA_real_,
    "PRT-1800-2025", "a",           2020L, 10,
    "PRT-1800-2025", "a",           2021L, 15,
    "ITA-1947-2025", "a",           2020L, 20,
    "ITA-1947-2025", "a",           2021L, 30,
    "GRC-1947-2025", "a",           2020L, 30,
    "GRC-1947-2025", "a",           2021L, 45
  )
  res_by1 <- whep::fill_donor_share(
    df_by1,
    val,
    include_uncertainty = TRUE,
    options = list(mode = "growth", .by = "stratum", min_donors = 3L)
  )
  na_by1 <- res_by1 |> dplyr::filter(is.na(.data$stratum))
  testthat::expect_true(is.na(na_by1$val))
  testthat::expect_equal(na_by1$n_donors, 0L)
  testthat::expect_equal(na_by1$imputation_status, "unfilled")

  df_by2 <- tibble::tribble(
    ~polity_code,    ~s1,           ~s2, ~year, ~val,
    "ESP-1800-2025", "NA",          "x", 2020L, 100,
    "ESP-1800-2025", NA_character_, "x", 2021L, NA_real_,
    "PRT-1800-2025", "NA",          "x", 2020L, 10,
    "PRT-1800-2025", "NA",          "x", 2021L, 15,
    "ITA-1947-2025", "NA",          "x", 2020L, 20,
    "ITA-1947-2025", "NA",          "x", 2021L, 30,
    "GRC-1947-2025", "NA",          "x", 2020L, 30,
    "GRC-1947-2025", "NA",          "x", 2021L, 45
  )
  res_by2 <- whep::fill_donor_share(
    df_by2,
    val,
    include_uncertainty = TRUE,
    options = list(mode = "growth", .by = c("s1", "s2"), min_donors = 3L)
  )
  na_by2 <- res_by2 |> dplyr::filter(is.na(.data$s1))
  testthat::expect_true(is.na(na_by2$val))
  testthat::expect_equal(na_by2$n_donors, 0L)
  testthat::expect_equal(na_by2$imputation_status, "unfilled")

  # 4. No paste() NA -> "NA" donor collision in share or growth mode
  df_lit_sh <- tibble::tribble(
    ~polity_code,    ~item,         ~year, ~val,
    "ESP-1800-2025", NA_character_, 2020L, NA_real_,
    "ESP-1800-2025", "NA",          2020L, NA_real_,
    "PRT-1800-2025", "NA",          2020L, 10,
    "ITA-1947-2025", "NA",          2020L, 20,
    "GRC-1947-2025", "NA",          2020L, 30
  )
  res_lit_sh <- whep::fill_donor_share(
    df_lit_sh,
    val,
    include_uncertainty = TRUE,
    options = list(mode = "share", item_col = "item", min_donors = 3L)
  )
  sh_na <- res_lit_sh |> dplyr::filter(is.na(.data$item))
  sh_lit <- res_lit_sh |>
    dplyr::filter(.data$polity_code == "ESP-1800-2025", .data$item == "NA")
  testthat::expect_true(is.na(sh_na$val))
  testthat::expect_equal(sh_na$n_donors, 0L)
  testthat::expect_equal(sh_na$imputation_status, "unfilled")
  testthat::expect_equal(sh_lit$val, 20, tolerance = 1e-12)

  df_lit_gr <- tibble::tribble(
    ~polity_code,    ~item,         ~year, ~val,
    "ESP-1800-2025", NA_character_, 2020L, 100,
    "ESP-1800-2025", NA_character_, 2021L, NA_real_,
    "ESP-1800-2025", "NA",          2020L, 100,
    "ESP-1800-2025", "NA",          2021L, NA_real_,
    "PRT-1800-2025", "NA",          2020L, 10,
    "PRT-1800-2025", "NA",          2021L, 15,
    "ITA-1947-2025", "NA",          2020L, 20,
    "ITA-1947-2025", "NA",          2021L, 30,
    "GRC-1947-2025", "NA",          2020L, 30,
    "GRC-1947-2025", "NA",          2021L, 45
  )
  res_lit_gr <- whep::fill_donor_share(
    df_lit_gr,
    val,
    include_uncertainty = TRUE,
    options = list(mode = "growth", item_col = "item", min_donors = 3L)
  )
  gr_na <- res_lit_gr |>
    dplyr::filter(is.na(.data$item), .data$year == 2021L)
  gr_lit <- res_lit_gr |>
    dplyr::filter(
      .data$polity_code == "ESP-1800-2025",
      .data$item == "NA",
      .data$year == 2021L
    )
  testthat::expect_true(is.na(gr_na$val))
  testthat::expect_equal(gr_na$n_donors, 0L)
  testthat::expect_equal(gr_na$imputation_status, "unfilled")
  testthat::expect_equal(gr_lit$val, 150, tolerance = 1e-12)

  # 5. L1 share mode: NA polity_code must not collide with literal "NA" polity
  df_l1_pol <- tibble::tribble(
    ~polity_code,  ~item,  ~grp,      ~year, ~val,
    NA_character_, "a",    "cereals", 2020L, NA_real_,
    "NA",          "a",    "cereals", 2020L, NA_real_,
    "NA",          "b",    "cereals", 2020L, 10,
    "NA",          "c",    "cereals", 2020L, 20,
    "NA",          "d",    "cereals", 2020L, 30
  )
  res_l1_pol <- whep::fill_donor_share(
    df_l1_pol,
    val,
    include_uncertainty = TRUE,
    options = list(
      mode = "share",
      item_col = "item",
      item_group_col = "grp",
      levels = "L1_item_group",
      min_donors = 3L
    )
  )
  l1_na <- res_l1_pol |> dplyr::filter(is.na(.data$polity_code))
  l1_lit <- res_l1_pol |>
    dplyr::filter(.data$polity_code == "NA", .data$item == "a")
  testthat::expect_true(is.na(l1_na$val))
  testthat::expect_equal(l1_na$n_donors, 0L)
  testthat::expect_equal(l1_lit$val, 20, tolerance = 1e-12)
  testthat::expect_equal(l1_lit$donor_level, "L1_item_group")

  # 6. Share mode .by: NA stratum must not collide with literal "NA" stratum
  df_by_sh <- tibble::tribble(
    ~polity_code,    ~stratum,      ~year, ~val,
    "ESP-1800-2025", NA_character_, 2020L, NA_real_,
    "ESP-1800-2025", "NA",          2020L, NA_real_,
    "PRT-1800-2025", "NA",          2020L, 10,
    "ITA-1947-2025", "NA",          2020L, 20,
    "GRC-1947-2025", "NA",          2020L, 30
  )
  res_by_sh <- whep::fill_donor_share(
    df_by_sh,
    val,
    include_uncertainty = TRUE,
    options = list(mode = "share", .by = "stratum", min_donors = 3L)
  )
  by_sh_na <- res_by_sh |> dplyr::filter(is.na(.data$stratum))
  by_sh_lit <- res_by_sh |>
    dplyr::filter(.data$polity_code == "ESP-1800-2025", .data$stratum == "NA")
  testthat::expect_true(is.na(by_sh_na$val))
  testthat::expect_equal(by_sh_na$n_donors, 0L)
  testthat::expect_equal(by_sh_lit$val, 20, tolerance = 1e-12)

  # 7. Growth mode: NA polity_code must not pair across years as a donor polity
  df_na_donor <- tibble::tribble(
    ~polity_code,    ~year, ~val,
    "ESP-1800-2025", 2020L, 100,
    "ESP-1800-2025", 2021L, NA_real_,
    "PRT-1800-2025", 2020L, 10,
    "PRT-1800-2025", 2021L, 15,
    "ITA-1947-2025", 2020L, 20,
    "ITA-1947-2025", 2021L, 30,
    NA_character_,   2020L, 10,
    NA_character_,   2021L, 100
  )
  res_na_donor <- whep::fill_donor_share(
    df_na_donor,
    val,
    include_uncertainty = TRUE,
    options = list(mode = "growth", min_donors = 3L)
  )
  esp_nd <- res_na_donor |>
    dplyr::filter(.data$polity_code == "ESP-1800-2025", .data$year == 2021L)
  testthat::expect_true(is.na(esp_nd$val))
  testthat::expect_equal(esp_nd$n_donors, 0L)
  testthat::expect_equal(esp_nd$imputation_status, "unfilled")
})

testthat::test_that("fill_donor_share rejects NaN in sd_col like Inf", {
  mk <- function(s) {
    tibble::tibble(
      polity_code = rep(c("ESP-1800-2025", "FRA-1800-2025"), each = 4L),
      year = rep(2000L:2003L, 2L),
      value = c(10, NA_real_, 14, 16, 20, 22, 24, 26),
      sd = c(s, 0.1, 0.1, 0.1, 0.1, 0.1, 0.1, 0.1)
    )
  }
  for (bad_sd in c(Inf, NaN)) {
    testthat::expect_error(
      whep::fill_donor_share(
        mk(bad_sd),
        value,
        method = "inverse_variance",
        options = list(sd_col = "sd")
      ),
      "must be positive"
    )
  }
})
