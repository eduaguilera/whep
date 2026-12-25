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
