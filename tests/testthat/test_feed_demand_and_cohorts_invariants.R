# Offline mathematical, physical, and edge-case invariant tests for:
# - feed demand (folded R/feed_demand.R in R/feed_intake_build.R and
#   build_feed_demand() / demand-mix engine in R/feed_intake_redistribute.R)
# - R/livestock.R (get_feed_intake() and .validate_feed_intake_years())
# - R/livestock_cohorts.R (calculate_cohorts_systems() and helpers)
# - R/livestock_uncertainty.R (calculate_uncertainty_bounds() and helpers)
#   plus Monte Carlo propagation on livestock extensions.

# Local offline fixtures -------------------------------------------------------

.fdc_prod <- function(scale = 1, years = 2010L) {
  base <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code,
    ~unit,           ~value,
    "DEU-1990-2025", 960L,           NA_character_,   "960",
    "heads",         1.0e5 * scale,
    "DEU-1990-2025", 2848L,          "960",           "882",
    "t_head",        7.3,
    "DEU-1990-2025", 2848L,          "960",           "882",
    "tonnes",        7.3e5 * scale,
    "DEU-1990-2025", 961L,           NA_character_,   "961",
    "heads",         2.5e5 * scale,
    "DEU-1990-2025", 2731L,          "961",           "867",
    "tonnes",        6.0e4 * scale,
    "DEU-1990-2025", 976L,           NA_character_,   "976",
    "heads",         3.0e5 * scale,
    "DEU-1990-2025", 2732L,          "976",           "977",
    "tonnes",        8.0e3 * scale,
    "DEU-1990-2025", 2733L,          "1049",          "1035",
    "tonnes",        4.0e5 * scale,
    "DEU-1990-2025", 2734L,          "1053",          "1058",
    "tonnes",        1.5e5 * scale,
    "DEU-1990-2025", 2744L,          "1052",          "1062",
    "tonnes",        9.0e4 * scale,
    "DEU-1990-2025", 1096L,          NA_character_,   "1096",
    "heads",         4.0e4 * scale,
    "IND-1949-2025", 946L,           NA_character_,   "946",
    "heads",         2.0e5 * scale,
    "IND-1949-2025", 2731L,          "946",           "947",
    "tonnes",        2.5e4 * scale,
    "IND-1949-2025", 2848L,          "946",           "951",
    "tonnes",        3.0e5 * scale,
    "IND-1949-2025", 1016L,          NA_character_,   "1016",
    "heads",         5.0e5 * scale,
    "IND-1949-2025", 2732L,          "1016",          "1017",
    "tonnes",        1.2e4 * scale,
    "KEN-1963-2025", 1107L,          NA_character_,   "1107",
    "heads",         6.0e4 * scale,
    "KEN-1963-2025", 1110L,          NA_character_,   "1110",
    "heads",         1.5e4 * scale,
    "KEN-1963-2025", 1126L,          NA_character_,   "1126",
    "heads",         3.0e4 * scale,
    "ROW-1850-2025", 960L,           NA_character_,   "960",
    "heads",         2.0e4 * scale,
    "ROW-1850-2025", 2848L,          "960",           "882",
    "tonnes",        5.0e4 * scale
  )
  purrr::map(
    as.integer(years),
    \(yr) dplyr::mutate(base, year = yr, .before = 1L)
  ) |>
    dplyr::bind_rows()
}

.fdc_cbs <- function(scale = 1, years = 2010L) {
  base <- tibble::tribble(
    ~polity_code,    ~item_cbs_code, ~unit,    ~feed,
    "DEU-1990-2025", 2514L,          "tonnes", 8.0e5 * scale,
    "DEU-1990-2025", 2513L,          "tonnes", 6.0e5 * scale,
    "DEU-1990-2025", 2105L,          "tonnes", 3.0e5 * scale,
    "DEU-1990-2025", 2000L,          "tonnes", 2.0e5 * scale,
    "IND-1949-2025", 2511L,          "tonnes", 4.0e5 * scale,
    "IND-1949-2025", 2105L,          "tonnes", 5.0e5 * scale,
    "KEN-1963-2025", 2514L,          "tonnes", 1.5e5 * scale,
    "ROW-1850-2025", 2514L,          "tonnes", 8.0e4 * scale
  )
  purrr::map(
    as.integer(years),
    \(yr) dplyr::mutate(base, year = yr, .before = 1L)
  ) |>
    dplyr::bind_rows()
}

.fdc_residues <- function(years = 2010L) {
  base <- tibble::tribble(
    ~polity_code,    ~item_cbs_code_crop, ~item_cbs_code_residue,
    ~value,          ~value_dm,
    "DEU-1990-2025", 2511L,               2105L,
    10000,           8500,
    "IND-1949-2025", 2511L,               2105L,
    10000,           8500
  )
  purrr::map(
    as.integer(years),
    \(yr) dplyr::mutate(base, year = yr, .before = 1L)
  ) |>
    dplyr::bind_rows()
}

.fdc_pin_guard <- function(name, ...) {
  stop("Unexpected pin read in offline test: ", name, call. = FALSE)
}

.fdc_assert_zero_finite <- function(x) {
  testthat::expect_true(all(is.finite(x)))
  testthat::expect_false(any(is.nan(x)))
  testthat::expect_true(all(x == 0))
}

# 1. Feed demand: zero-head boundary, linearity, and energy/DM/CP invariants --

testthat::test_that("zero heads and output give exact zero feed demand", {
  prod_zero <- .fdc_prod(scale = 0, years = 2010L)
  testthat::local_mocked_bindings(
    get_primary_production = function(...) prod_zero,
    whep_read_file = .fdc_pin_guard,
    .package = "whep"
  )

  for (tier in c("ipcc", "fcr")) {
    d_cat <- whep::build_feed_demand(
      demand_tier = tier,
      by = "category",
      region_fallback = "member_mix"
    )
    testthat::expect_gt(nrow(d_cat), 0L)
    .fdc_assert_zero_finite(d_cat$demand_dm_t)

    d_ft <- whep::build_feed_demand(
      demand_tier = tier,
      by = "feed_type",
      region_fallback = "member_mix"
    )
    testthat::expect_identical(nrow(d_ft), 0L)
    testthat::expect_named(
      d_ft,
      c(
        "year",
        "territory",
        "sub_territory",
        "livestock_category",
        "item_cbs_code",
        "feed_group",
        "feed_quality",
        "demand_dm_t",
        "fixed_demand"
      )
    )
  }

  # Direct low-level .build_feed_demand() and .energy_to_dm() zero boundaries.
  data_fd <- whep:::.feed_demand_data("member_mix")
  fcr <- whep:::.build_bouwman_fcr(data_fd$conv_bouwman, 2010L)
  dem_aft <- whep:::.build_feed_demand(
    whep:::.normalise_feed_primary(prod_zero),
    data_fd$items_prod_full,
    data_fd$animals_codes,
    data_fd$conv_krausmann,
    whep:::.feed_region_of(data_fd),
    fcr
  )
  testthat::expect_gt(nrow(dem_aft), 0L)
  .fdc_assert_zero_finite(dem_aft$demand_aft)

  energy_zero <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~cohort_heads, ~gross_energy,
      ~diet_quality,
      2010L, "DEU-1990-2025", 960L,           0,             280,
      "High",
      2010L, "DEU-1990-2025", 961L,           0,             160,
      "Medium",
      2010L, "IND-1949-2025", 946L,           0,             190,
      "Low"
    )
  dm_zero <- whep:::.energy_to_dm(energy_zero)
  testthat::expect_identical(nrow(dm_zero), 3L)
  .fdc_assert_zero_finite(dm_zero$demand_dm_t)
})

testthat::test_that("feed demand scales linearly with heads and output", {
  prod_1 <- .fdc_prod(scale = 1, years = 2010L)
  scales <- c(0.5, 3.7)

  run_demand <- function(prod, tier, by) {
    testthat::local_mocked_bindings(
      get_primary_production = function(...) prod,
      whep_read_file = .fdc_pin_guard,
      .package = "whep"
    )
    whep::build_feed_demand(
      demand_tier = tier,
      by = by,
      region_fallback = "member_mix"
    )
  }

  for (tier in c("ipcc", "fcr")) {
    cat_1 <- run_demand(prod_1, tier, "category") |>
      dplyr::arrange(.data$year, .data$polity_code, .data$livestock_category)
    ft_1 <- run_demand(prod_1, tier, "feed_type") |>
      dplyr::arrange(
        .data$year,
        .data$territory,
        .data$livestock_category,
        .data$feed_quality
      )
    testthat::expect_true(all(cat_1$demand_dm_t > 0))
    testthat::expect_true(all(ft_1$demand_dm_t > 0))

    for (k in scales) {
      prod_k <- .fdc_prod(scale = k, years = 2010L)
      cat_k <- run_demand(prod_k, tier, "category") |>
        dplyr::arrange(
          .data$year,
          .data$polity_code,
          .data$livestock_category
        )
      ft_k <- run_demand(prod_k, tier, "feed_type") |>
        dplyr::arrange(
          .data$year,
          .data$territory,
          .data$livestock_category,
          .data$feed_quality
        )

      testthat::expect_identical(
        cat_k$livestock_category,
        cat_1$livestock_category
      )
      testthat::expect_identical(cat_k$method_demand, cat_1$method_demand)
      testthat::expect_equal(
        cat_k$demand_dm_t,
        cat_1$demand_dm_t * k,
        tolerance = 1e-9
      )

      testthat::expect_identical(ft_k$feed_quality, ft_1$feed_quality)
      testthat::expect_identical(ft_k$fixed_demand, ft_1$fixed_demand)
      testthat::expect_equal(
        ft_k$demand_dm_t,
        ft_1$demand_dm_t * k,
        tolerance = 1e-9
      )
    }
  }

  # Reverse-split code shares are 0-homogeneous (scale-invariant) and sum to 1
  # within every (year, polity_code, livestock_category).
  cw <- whep:::.livestock_crosswalk()
  sh_1 <- whep:::.build_feed_demand_codes(prod_1, "ipcc") |>
    whep:::.demand_code_shares(cw) |>
    dplyr::arrange(
      .data$year,
      .data$polity_code,
      .data$livestock_category,
      .data$live_anim_code
    )
  sh_k <- whep:::.build_feed_demand_codes(
    .fdc_prod(scale = 3.7, years = 2010L),
    "ipcc"
  ) |>
    whep:::.demand_code_shares(cw) |>
    dplyr::arrange(
      .data$year,
      .data$polity_code,
      .data$livestock_category,
      .data$live_anim_code
    )
  testthat::expect_equal(sh_k$code_share, sh_1$code_share, tolerance = 1e-12)
  sh_sums <- sh_1 |>
    dplyr::summarise(
      tot = sum(.data$code_share),
      .by = c("year", "polity_code", "livestock_category")
    )
  testthat::expect_equal(
    sh_sums$tot,
    rep(1, nrow(sh_sums)),
    tolerance = 1e-12
  )
})

testthat::test_that("energy, DM, and diet-quality/CP monotonicity hold", {
  # Feed characteristics table carries strictly positive DE%, GE, and CP%,
  # with High > Medium > Low for digestibility and crude protein.
  fc <- whep::feed_characteristics
  testthat::expect_true(all(fc$de_percent > 0 & fc$de_percent < 100))
  testthat::expect_true(all(fc$ge_content_mj_kg_dm > 0))
  testthat::expect_true(all(fc$cp_percent > 0 & fc$cp_percent < 100))
  de_by <- stats::setNames(fc$de_percent, fc$diet_quality)
  cp_by <- stats::setNames(fc$cp_percent, fc$diet_quality)
  testthat::expect_gt(de_by[["High"]], de_by[["Medium"]])
  testthat::expect_gt(de_by[["Medium"]], de_by[["Low"]])
  testthat::expect_gt(cp_by[["High"]], cp_by[["Medium"]])
  testthat::expect_gt(cp_by[["Medium"]], cp_by[["Low"]])

  # Exact energy-to-DM conversion identity and diet-quality monotonicity:
  # lower digestibility requires strictly more gross energy and DM for the
  # same animal, weight, and milk output.
  herd_dq <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~species,       ~cohort,
      ~heads, ~cohort_heads, ~weight, ~milk_yield_kg_day, ~fat_percent,
      ~diet_quality,
      2010L, "DEU-1990-2025", 960L,           "Dairy Cattle", "Adult Female",
      1000,   1000,          600,     20,                 4.0,
      "High",
      2010L, "DEU-1990-2025", 960L,           "Dairy Cattle", "Adult Female",
      1000,   1000,          600,     20,                 4.0,
      "Medium",
      2010L, "DEU-1990-2025", 960L,           "Dairy Cattle", "Adult Female",
      1000,   1000,          600,     20,                 4.0,
      "Low"
    )
  en <- whep::estimate_energy_demand(herd_dq)
  testthat::expect_true(all(en$gross_energy > 0))
  ge_dq <- stats::setNames(en$gross_energy, en$diet_quality)
  testthat::expect_gt(ge_dq[["Low"]], ge_dq[["Medium"]])
  testthat::expect_gt(ge_dq[["Medium"]], ge_dq[["High"]])

  # .energy_to_dm() matches cohort_heads * (GE / ge_content) * 365 / 1000.
  dm_vals <- purrr::map_dbl(c("High", "Medium", "Low"), \(dq) {
    sub <- en[en$diet_quality == dq, , drop = FALSE]
    whep:::.energy_to_dm(sub)$demand_dm_t
  })
  ge_dens <- stats::setNames(fc$ge_content_mj_kg_dm, fc$diet_quality)
  expected_dm <- 1000 *
    (ge_dq[c("High", "Medium", "Low")] /
      ge_dens[c("High", "Medium", "Low")]) *
    365 /
    1000
  testthat::expect_equal(dm_vals, unname(expected_dm), tolerance = 1e-10)
  testthat::expect_gt(dm_vals[[3L]], dm_vals[[2L]])
  testthat::expect_gt(dm_vals[[2L]], dm_vals[[1L]])

  # Higher milk yield strictly increases dairy cattle IPCC feed demand.
  p_low_milk <- tibble::tribble(
      ~year, ~polity_code,    ~item_cbs_code, ~live_anim_code, ~item_prod_code,
      ~unit,    ~value,
      2010L, "DEU-1990-2025", 960L,           NA_character_,   "960",
      "heads",  10000,
      2010L, "DEU-1990-2025", 2848L,          "960",           "882",
      "t_head", 2.0
    )
  p_high_milk <- dplyr::mutate(
    p_low_milk,
    value = dplyr::if_else(.data$unit == "t_head", 8.0, .data$value)
  )
  d_low <- whep:::.build_demand_energy(p_low_milk, 960L)
  d_high <- whep:::.build_demand_energy(p_high_milk, 960L)
  testthat::expect_gt(d_high$demand_dm_t, d_low$demand_dm_t)
})

testthat::test_that("Bouwman shares, DM conservation, and invariance hold", {
  # 1) All 17 Bouwman regions & anchor/interpolated/extrapolated years have
  #    shares in [0, 1] summing strictly to 1.
  yrs_check <- c(1950L, 1970L, 1985L, 1995L, 2010L, 2030L, 2050L)
  shares <- whep:::.bouwman_feedtype_shares(whep::conv_bouwman, yrs_check)
  testthat::expect_true(all(
    is.finite(shares$dm_share) &
      shares$dm_share >= 0 &
      shares$dm_share <= 1 + 1e-12
  ))
  sh_sums <- shares |>
    dplyr::summarise(
      tot = sum(.data$dm_share),
      .by = c("year", "region_bouwman", "item_bouwman")
    )
  testthat::expect_equal(
    sh_sums$tot,
    rep(1, nrow(sh_sums)),
    tolerance = 1e-12
  )

  g_shares <- whep:::.grazer_feedtype_shares(shares)
  testthat::expect_true(all(
    is.finite(g_shares$dm_share) &
      g_shares$dm_share >= 0 &
      g_shares$dm_share <= 1 + 1e-12
  ))
  g_sums <- g_shares |>
    dplyr::summarise(
      tot = sum(.data$dm_share),
      .by = c("year", "region_bouwman")
    )
  testthat::expect_equal(
    g_sums$tot,
    rep(1, nrow(g_sums)),
    tolerance = 1e-12
  )

  # 2) Rest-of-World fallback region weights are strictly positive & sum to 1.
  row_fb <- whep:::.feed_region_fallbacks_polity()
  testthat::expect_true(all(row_fb$region_weight > 0))
  testthat::expect_equal(sum(row_fb$region_weight), 1, tolerance = 1e-12)

  # 3) Exact DM conservation: codes -> category -> feed_type across all
  #    polities (including ROW-1850-2025) and both tiers.
  prod_2yr <- .fdc_prod(scale = 1, years = c(1990L, 2010L))
  testthat::local_mocked_bindings(
    get_primary_production = function(...) prod_2yr,
    whep_read_file = .fdc_pin_guard,
    .package = "whep"
  )
  for (tier in c("ipcc", "fcr")) {
    codes <- whep:::.build_feed_demand_codes(prod_2yr, tier)
    d_cat <- whep::build_feed_demand(
      demand_tier = tier,
      by = "category",
      region_fallback = "member_mix"
    )
    d_ft <- whep::build_feed_demand(
      demand_tier = tier,
      by = "feed_type",
      region_fallback = "member_mix"
    )
    testthat::expect_equal(
      sum(codes$demand_dm_t),
      sum(d_cat$demand_dm_t),
      tolerance = 1e-8
    )
    testthat::expect_equal(
      sum(d_cat$demand_dm_t),
      sum(d_ft$demand_dm_t),
      tolerance = 1e-6
    )

    # Per (year, polity, category) conservation across feed qualities.
    ft_agg <- d_ft |>
      dplyr::summarise(
        ft_dm = sum(.data$demand_dm_t),
        .by = c("year", "territory", "livestock_category")
      ) |>
      dplyr::arrange(.data$year, .data$territory, .data$livestock_category)
    cat_ord <- d_cat |>
      dplyr::arrange(.data$year, .data$polity_code, .data$livestock_category)
    testthat::expect_equal(
      ft_agg$ft_dm,
      cat_ord$demand_dm_t,
      tolerance = 1e-6
    )

    # fixed_demand invariant: TRUE iff feed_quality == "grass".
    testthat::expect_identical(
      d_ft$fixed_demand,
      d_ft$feed_quality == "grass"
    )
  }

  # 4) Multi-year independence & row-order invariance.
  cat_both <- whep::build_feed_demand(demand_tier = "ipcc", by = "category")
  prod_2010 <- prod_2yr[prod_2yr$year == 2010L, , drop = FALSE]
  testthat::local_mocked_bindings(
    get_primary_production = function(...) prod_2010,
    whep_read_file = .fdc_pin_guard,
    .package = "whep"
  )
  cat_single <- whep::build_feed_demand(demand_tier = "ipcc", by = "category")
  cat_slice <- cat_both[cat_both$year == 2010L, , drop = FALSE] |>
    dplyr::arrange(.data$polity_code, .data$livestock_category)
  cat_single_ord <- cat_single |>
    dplyr::arrange(.data$polity_code, .data$livestock_category)
  testthat::expect_equal(cat_slice, cat_single_ord, tolerance = 1e-12)

  prod_rev <- prod_2010[rev(seq_len(nrow(prod_2010))), , drop = FALSE]
  testthat::local_mocked_bindings(
    get_primary_production = function(...) prod_rev,
    whep_read_file = .fdc_pin_guard,
    .package = "whep"
  )
  cat_rev <- whep::build_feed_demand(demand_tier = "ipcc", by = "category") |>
    dplyr::arrange(.data$polity_code, .data$livestock_category)
  testthat::expect_equal(cat_rev, cat_single_ord, tolerance = 1e-12)
})

testthat::test_that("folded feed_demand Bouwman helpers keep invariants", {
  # Every livestock product in items_prod_full maps with row-count/order
  # preservation and buffalo dairy vs meat split.
  liv_prods <- whep::items_prod_full |>
    dplyr::filter(
      .data$group == "Livestock products",
      !is.na(.data$live_anim_code)
    ) |>
    dplyr::select("live_anim", "live_anim_code", "item_prod_code")

  out_all <- whep:::.assign_bouwman_feed_class(liv_prods)
  testthat::expect_identical(nrow(out_all), nrow(liv_prods))
  testthat::expect_identical(out_all$item_prod_code, liv_prods$item_prod_code)

  buf_codes <- whep:::.buffalo_dairy_product_codes()
  testthat::expect_identical(buf_codes, c("951", "952", "953"))
  buf_rows <- out_all[as.character(out_all$live_anim_code) == "946", ]
  buf_dairy <- buf_rows[buf_rows$item_prod_code %in% buf_codes, ]
  buf_other <- buf_rows[!buf_rows$item_prod_code %in% buf_codes, ]
  testthat::expect_gt(nrow(buf_dairy), 0L)
  testthat::expect_gt(nrow(buf_other), 0L)
  testthat::expect_true(all(buf_dairy$item_bouwman == "Dairy cattle"))
  testthat::expect_true(all(buf_other$item_bouwman == "Beef cattle"))

  # Stale item_bouwman column is overwritten cleanly with no suffix leak, and
  # duplicate rows in animals_codes do not fan out demand rows.
  stale <- tibble::tribble(
    ~live_anim, ~live_anim_code, ~item_prod_code, ~item_bouwman,
    "Buffalo",  946L,            "951",           "WRONG",
    "Pigs",     1049L,           "1035",          "WRONG",
    "Unknown",  NA_integer_,     "951",           "WRONG"
  )
  dup_anim <- dplyr::bind_rows(whep::animals_codes, whep::animals_codes)
  fixed <- whep:::.assign_bouwman_feed_class(stale, animals_codes = dup_anim)
  testthat::expect_identical(nrow(fixed), 3L)
  testthat::expect_false(any(
    c("item_bouwman.x", "item_bouwman.y") %in%
      names(fixed)
  ))
  testthat::expect_identical(
    fixed$item_bouwman,
    c("Dairy cattle", "Pigs", NA_character_)
  )

  # Missing any of the 3 column families aborts cleanly.
  testthat::expect_error(
    whep:::.assign_bouwman_feed_class(
      tibble::tibble(live_anim_code = 946L, item_prod_code = "951")
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.assign_bouwman_feed_class(
      tibble::tibble(live_anim = "Buffalo", item_prod_code = "951")
    ),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep:::.assign_bouwman_feed_class(
      tibble::tibble(live_anim = "Buffalo", live_anim_code = 946L)
    ),
    class = "rlang_error"
  )

  # .normalise_feed_class_code() empty, NA, and threshold parity (1000 vs 1001).
  testthat::expect_identical(
    whep:::.normalise_feed_class_code(character()),
    character()
  )
  v_1000 <- rep(c("946.0", "951.000", "1035", NA_character_), 250L)
  v_1004 <- rep(c("946.0", "951.000", "1035", NA_character_), 251L)
  testthat::expect_identical(
    whep:::.normalise_feed_class_code(v_1000),
    whep:::.normalise_feed_class_code(v_1004)[seq_len(1000L)]
  )

  # .safe_share() invariants: ignores NA/negative, sums to 1, uniform on zero.
  testthat::expect_equal(
    whep:::.safe_share(c(2, 6, NA, -5)),
    c(0.25, 0.75, 0, 0)
  )
  testthat::expect_equal(whep:::.safe_share(c(0, 0, 0, 0)), rep(0.25, 4))
  testthat::expect_equal(whep:::.safe_share(c(-1, NA, 0)), rep(1 / 3, 3))
})

# 2. R/livestock.R: get_feed_intake() invariants & edge cases ------------------

testthat::test_that("get_feed_intake() conserves DM and obeys bounds", {
  testthat::skip_if_not_installed("pointblank")

  prod <- .fdc_prod(scale = 1, years = c(2005L, 2010L))
  cbs <- .fdc_cbs(scale = 1, years = c(2005L, 2010L))
  res_tbl <- .fdc_residues(years = c(2005L, 2010L))
  testthat::local_mocked_bindings(
    get_primary_production = function(...) prod,
    get_wide_cbs = function(...) cbs,
    get_primary_residues = function(...) res_tbl,
    whep_read_file = .fdc_pin_guard,
    .package = "whep"
  )

  # 1) DM conservation across redistribute vs cbs formats under option combos.
  combos <- tibble::tribble(
      ~demand_tier, ~feed_mode,   ~feed_loss,  ~feed_eligibility,
      "ipcc",       "historical", "wirsenius", "feed_table",
      "ipcc",       "scenario",   "wirsenius", "feed_table",
      "ipcc",       "historical", "flat",      "feed_table",
      "ipcc",       "historical", "none",      "feed_table",
      "fcr",        "historical", "wirsenius", "none"
    )
  for (i in seq_len(nrow(combos))) {
    r_red <- whep::get_feed_intake(
      years = 2010L,
      demand_tier = combos$demand_tier[[i]],
      feed_mode = combos$feed_mode[[i]],
      feed_loss = combos$feed_loss[[i]],
      feed_eligibility = combos$feed_eligibility[[i]],
      format = "redistribute"
    )
    r_cbs <- whep::get_feed_intake(
      years = 2010L,
      demand_tier = combos$demand_tier[[i]],
      feed_mode = combos$feed_mode[[i]],
      feed_loss = combos$feed_loss[[i]],
      feed_eligibility = combos$feed_eligibility[[i]],
      format = "cbs"
    )
    testthat::expect_gt(nrow(r_red), 0L)
    testthat::expect_true(all(r_red$intake_dm_t >= 0))
    testthat::expect_true(all(r_cbs$intake_dry_matter >= 0))
    testthat::expect_equal(
      sum(r_red$intake_dm_t),
      sum(r_cbs$intake_dry_matter),
      tolerance = 1e-9
    )
  }

  # 2) Historical mode never exceeds demand on non-grass items, and scenario
  #    mode intake >= historical mode intake when CBS surplus exists.
  cbs_surplus <- .fdc_cbs(scale = 20, years = 2010L)
  testthat::local_mocked_bindings(
    get_primary_production = function(...) prod,
    get_wide_cbs = function(...) cbs_surplus,
    get_primary_residues = function(...) res_tbl,
    whep_read_file = .fdc_pin_guard,
    .package = "whep"
  )
  hist_out <- whep::get_feed_intake(
    years = 2010L,
    feed_mode = "historical",
    format = "redistribute"
  )
  scen_out <- whep::get_feed_intake(
    years = 2010L,
    feed_mode = "scenario",
    format = "redistribute"
  )
  hist_ng <- hist_out[hist_out$feed_quality != "grass", , drop = FALSE]
  scen_ng <- scen_out[scen_out$feed_quality != "grass", , drop = FALSE]
  testthat::expect_true(all(hist_ng$intake_dm_t <= hist_ng$demand_dm_t + 1e-8))
  testthat::expect_gte(sum(scen_ng$intake_dm_t), sum(hist_ng$intake_dm_t))

  # 3) Feed loss monotonicity under supply constraint (low CBS supply):
  #    none > wirsenius > flat; flat == 0.9 * none; wirsenius keeps 0% loss
  #    on maize (2514) and 10% loss on straw (2105).
  cbs_tight <- tibble::tribble(
    ~year, ~polity_code,    ~item_cbs_code, ~unit,    ~feed,
    2010L, "DEU-1990-2025", 2514L,          "tonnes", 10000,
    2010L, "DEU-1990-2025", 2105L,          "tonnes", 10000
  )
  testthat::local_mocked_bindings(
    get_primary_production = function(...) prod,
    get_wide_cbs = function(...) cbs_tight,
    get_primary_residues = function(...) res_tbl,
    whep_read_file = .fdc_pin_guard,
    .package = "whep"
  )
  loss_none <- whep::get_feed_intake(
    years = 2010L,
    feed_loss = "none",
    format = "redistribute"
  )
  loss_wirs <- whep::get_feed_intake(
    years = 2010L,
    feed_loss = "wirsenius",
    format = "redistribute"
  )
  loss_flat <- whep::get_feed_intake(
    years = 2010L,
    feed_loss = "flat",
    format = "redistribute"
  )
  cbs_only <- function(d) {
    sum(d$intake_dm_t[d$item_cbs_code %in% c(2514L, 2105L)], na.rm = TRUE)
  }
  item_sum <- function(d, code) {
    sum(d$intake_dm_t[d$item_cbs_code == code], na.rm = TRUE)
  }
  qual_sum <- function(d, q) {
    sum(d$intake_dm_t[d$feed_quality == q], na.rm = TRUE)
  }
  testthat::expect_gt(cbs_only(loss_none), cbs_only(loss_wirs))
  testthat::expect_gt(cbs_only(loss_wirs), cbs_only(loss_flat))
  testthat::expect_equal(
    cbs_only(loss_flat),
    cbs_only(loss_none) * 0.9,
    tolerance = 1e-8
  )
  testthat::expect_equal(
    item_sum(loss_wirs, 2514L),
    item_sum(loss_none, 2514L),
    tolerance = 1e-8
  )
  testthat::expect_equal(
    item_sum(loss_wirs, 2105L),
    item_sum(loss_none, 2105L) * 0.9,
    tolerance = 1e-8
  )
  # Non-CBS sources (grass and scavenging) carry zero loss under all methods.
  for (q in c("grass", "scavenging")) {
    testthat::expect_equal(
      qual_sum(loss_wirs, q),
      qual_sum(loss_none, q),
      tolerance = 1e-10
    )
    testthat::expect_equal(
      qual_sum(loss_flat, q),
      qual_sum(loss_none, q),
      tolerance = 1e-10
    )
  }

  # 4) Feed eligibility invariant: under feed_table, granivores never receive
  #    roughage items that lack a granivore_feedtype (straw 2105, fodder 2000).
  roughage_codes <- whep::feed_taxonomy |>
    dplyr::filter(
      !is.na(.data$grazer_feedtype),
      is.na(.data$granivore_feedtype)
    ) |>
    dplyr::pull("item_cbs_code") |>
    as.integer()
  graniv_rows <- loss_none[
    loss_none$livestock_category %in% c("Pigs", "Poultry"),
    ,
    drop = FALSE
  ]
  testthat::expect_false(any(graniv_rows$item_cbs_code %in% roughage_codes))

  # 5) Year-subset independence (documented guarantee in R/livestock.R).
  testthat::local_mocked_bindings(
    get_primary_production = function(...) prod,
    get_wide_cbs = function(...) cbs,
    get_primary_residues = function(...) res_tbl,
    whep_read_file = .fdc_pin_guard,
    .package = "whep"
  )
  both_yrs <- whep::get_feed_intake(years = c(2005L, 2010L))
  one_yr <- whep::get_feed_intake(years = 2010L)
  testthat::expect_equal(
    dplyr::filter(both_yrs, .data$year == 2010L),
    one_yr,
    tolerance = 1e-12
  )

  # 6) Nutrient/protein mass balance downstream via estimate_n_excretion():
  #    strictly positive N/C/VS flows, N excretion <= N intake, and linear
  #    scaling with intake_dm_t.
  excr <- whep::estimate_n_excretion(one_yr)
  excr |>
    pointblank::expect_col_vals_gt("n_intake", 0) |>
    pointblank::expect_col_vals_gt("n_excretion", 0) |>
    pointblank::expect_col_vals_gt("c_excretion", 0) |>
    pointblank::expect_col_vals_gt("vs_excretion", 0)
  testthat::expect_true(all(excr$n_excretion <= excr$n_intake + 1e-12))
  excr_2x <- whep::estimate_n_excretion(
    dplyr::mutate(one_yr, intake_dm_t = .data$intake_dm_t * 2)
  )
  testthat::expect_equal(excr_2x$n_intake, excr$n_intake * 2, tolerance = 1e-9)
  testthat::expect_equal(
    excr_2x$n_excretion,
    excr$n_excretion * 2,
    tolerance = 1e-9
  )

  # 7) Zero production/heads -> clean 0-row typed schema in both formats.
  prod_zero <- .fdc_prod(scale = 0, years = 2010L)
  testthat::local_mocked_bindings(
    get_primary_production = function(...) prod_zero,
    get_wide_cbs = function(...) cbs,
    get_primary_residues = function(...) res_tbl,
    whep_read_file = .fdc_pin_guard,
    .package = "whep"
  )
  z_red <- whep::get_feed_intake(years = 2010L, format = "redistribute")
  z_cbs <- whep::get_feed_intake(years = 2010L, format = "cbs")
  testthat::expect_identical(nrow(z_red), 0L)
  testthat::expect_identical(nrow(z_cbs), 0L)
  testthat::expect_true(all(
    c("year", "polity_code", "livestock_category", "intake_dm_t") %in%
      names(z_red)
  ))
  testthat::expect_true(all(
    c("year", "polity_code", "live_anim_code", "intake_dry_matter") %in%
      names(z_cbs)
  ))
})

testthat::test_that(".validate_feed_intake_years() guards year inputs", {
  testthat::expect_null(whep:::.validate_feed_intake_years(NULL))
  testthat::expect_identical(
    whep:::.validate_feed_intake_years(1850L),
    1850L
  )
  testthat::expect_identical(
    whep:::.validate_feed_intake_years(c(2010, 1990, 2010)),
    c(2010, 1990, 2010)
  )

  bad_inputs <- list(
    numeric(0),
    integer(0),
    character(0),
    logical(0),
    list(2010L),
    NA,
    NA_real_,
    NA_integer_,
    NaN,
    Inf,
    -Inf,
    c(2000, Inf),
    c(2000, -Inf),
    2000.01,
    -0.5,
    "2000"
  )
  for (bad in bad_inputs) {
    testthat::expect_error(
      whep:::.validate_feed_intake_years(bad),
      class = "rlang_error"
    )
  }
})

# 3. R/livestock_cohorts.R: demographic identities, balance, and edge cases ----

testthat::test_that("GLEAM age/sex cohort splits keep rational identities", {
  # 1) Cattle Dairy (uniform): 6 cohorts -> 3 Female (1/2) + 3 Male (1/2);
  #    Adult (2/6), Replacement (2/6), Surplus (2/6).
  dairy_u <- whep::calculate_cohorts_systems(
    tibble::tibble(species = "Cattle, dairy", heads = 6000),
    method_cohorts = "uniform"
  )
  testthat::expect_identical(nrow(dairy_u), 6L)
  testthat::expect_equal(
    sum(dairy_u$cohort_heads[grepl("Female", dairy_u$cohort)]),
    3000,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(dairy_u$cohort_heads[grepl("Male", dairy_u$cohort)]),
    3000,
    tolerance = 1e-12
  )
  for (stage in c("Adult", "Replacement", "Surplus")) {
    testthat::expect_equal(
      sum(dairy_u$cohort_heads[grepl(stage, dairy_u$cohort)]),
      2000,
      tolerance = 1e-12
    )
  }

  # 2) Cattle Beef: 5 cohorts -> 2 Female (2/5) + 2 Male (2/5) + 1 Fattening.
  beef <- whep::calculate_cohorts_systems(
    tibble::tibble(species = "Cattle, non-dairy", heads = 5000)
  )
  testthat::expect_identical(nrow(beef), 5L)
  testthat::expect_equal(
    sum(beef$cohort_heads[grepl("Female", beef$cohort)]),
    2000,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    sum(beef$cohort_heads[grepl("Male", beef$cohort)]),
    2000,
    tolerance = 1e-12
  )
  testthat::expect_equal(
    beef$cohort_heads[beef$cohort == "Fattening"],
    1000,
    tolerance = 1e-12
  )

  # 3) Aggregate Cattle combines 0.30 Dairy (6 cohorts) + 0.70 Beef (5 cohorts)
  #    = 11 cohorts; under both methods aggregate "Cattle" is not dairy-only
  #    and conserves total heads and system totals.
  agg_c <- whep::calculate_cohorts_systems(
    tibble::tibble(species = "Cattle", heads = 10000)
  )
  testthat::expect_identical(nrow(agg_c), 11L)
  sys_tot <- agg_c |>
    dplyr::summarise(
      frac = sum(.data$cohort_fraction),
      heads = sum(.data$cohort_heads),
      .by = "system"
    ) |>
    dplyr::arrange(.data$system)
  testthat::expect_equal(sys_tot$system, c("Beef", "Dairy"))
  testthat::expect_equal(sys_tot$frac, c(0.70, 0.30), tolerance = 1e-12)
  testthat::expect_equal(sys_tot$heads, c(7000, 3000), tolerance = 1e-10)

  # 4) Swine Breeding splits 50/50 Sows & Boars; Fattening is 100% Fattening.
  hogs <- whep::calculate_cohorts_systems(
    tibble::tibble(species = "Hogs", heads = 400)
  )
  testthat::expect_setequal(hogs$cohort, c("Sows", "Boars"))
  testthat::expect_equal(hogs$cohort_heads, c(200, 200), tolerance = 1e-12)

  pigs <- whep::calculate_cohorts_systems(
    tibble::tibble(species = "Pigs", heads = 900)
  )
  testthat::expect_identical(pigs$cohort, "Fattening")
  testthat::expect_equal(pigs$cohort_heads, 900, tolerance = 1e-12)
})

testthat::test_that("cohort expansion obeys additivity and milk balance", {
  # Splitting H = H1 + H2 into two rows and summing per cohort matches a
  # single combined row for both heads and weighted-average milk yield.
  h1 <- 350
  h2 <- 650
  y1 <- 0.3
  y2 <- 0.7
  y_avg <- (h1 * y1 + h2 * y2) / (h1 + h2)

  split_herds <- tibble::tribble(
      ~species,  ~heads, ~milk_yield_kg_day,
      "Sheep",   h1,     y1,
      "Sheep",   h2,     y2,
      "Buffalo", 200,    4.0,
      "Buffalo", 800,    6.0
    )
  merged_herds <- tibble::tribble(
      ~species,  ~heads,  ~milk_yield_kg_day,
      "Sheep",   h1 + h2, y_avg,
      "Buffalo", 1000,    (200 * 4.0 + 800 * 6.0) / 1000
    )

  out_split <- whep::calculate_cohorts_systems(split_herds) |>
    dplyr::mutate(
      milk_total = .data$cohort_heads * .data$milk_yield_kg_day
    ) |>
    dplyr::summarise(
      cohort_heads = sum(.data$cohort_heads),
      milk_total = sum(.data$milk_total),
      .by = c("species", "system", "cohort")
    ) |>
    dplyr::arrange(.data$species, .data$system, .data$cohort)

  out_merged <- whep::calculate_cohorts_systems(merged_herds) |>
    dplyr::mutate(
      milk_total = .data$cohort_heads * .data$milk_yield_kg_day
    ) |>
    dplyr::select(
      "species",
      "system",
      "cohort",
      "cohort_heads",
      "milk_total"
    ) |>
    dplyr::arrange(.data$species, .data$system, .data$cohort)

  testthat::expect_equal(out_split, out_merged, tolerance = 1e-10)
})

testthat::test_that("cohort boundaries, extreme heads, and aborts hold", {
  # 1) Boundary custom shares: 0% Dairy / 100% Beef conserves heads, and
  #    positive milk yield aborts because Dairy Adult Female gets 0 fraction.
  zero_dairy <- tibble::tribble(
      ~species_gen, ~system, ~system_share,
      "Cattle",     "Dairy", 0,
      "Cattle",     "Beef",  1
    )
  out_zd <- whep::calculate_cohorts_systems(
    tibble::tibble(species = "Cattle", heads = 1000),
    system_shares = zero_dairy
  )
  testthat::expect_equal(sum(out_zd$cohort_heads), 1000, tolerance = 1e-12)
  testthat::expect_true(all(
    out_zd$cohort_heads[out_zd$system == "Dairy"] == 0
  ))
  testthat::expect_equal(
    sum(out_zd$cohort_heads[out_zd$system == "Beef"]),
    1000,
    tolerance = 1e-12
  )
  testthat::expect_error(
    whep::calculate_cohorts_systems(
      tibble::tibble(
        species = "Cattle",
        heads = 1000,
        milk_yield_kg_day = 10
      ),
      system_shares = zero_dairy
    ),
    class = "whep_milk_without_milked_cohort"
  )

  # 2) Boundary 100% Dairy / 0% Beef conserves positive milk cleanly.
  full_dairy <- tibble::tribble(
      ~species_gen, ~system, ~system_share,
      "Cattle",     "Dairy", 1,
      "Cattle",     "Beef",  0
    )
  out_fd <- whep::calculate_cohorts_systems(
    tibble::tibble(
      species = "Cattle",
      heads = 600,
      milk_yield_kg_day = 15
    ),
    system_shares = full_dairy
  )
  testthat::expect_equal(sum(out_fd$cohort_heads), 600, tolerance = 1e-12)
  testthat::expect_equal(
    sum(out_fd$cohort_heads * out_fd$milk_yield_kg_day),
    600 * 15,
    tolerance = 1e-10
  )

  # 3) Non-unit custom system_shares scale cohort totals proportionally.
  scaled_sh <- tibble::tribble(
      ~species_gen, ~system, ~system_share,
      "Sheep",      "Dairy", 0.25,
      "Sheep",      "Meat",  0.50
    )
  out_sc <- whep::calculate_cohorts_systems(
    tibble::tibble(species = "Sheep", heads = 400),
    system_shares = scaled_sh
  )
  testthat::expect_equal(sum(out_sc$cohort_fraction), 0.75, tolerance = 1e-12)
  testthat::expect_equal(sum(out_sc$cohort_heads), 300, tolerance = 1e-12)

  # 4) Extreme small and large finite head counts conserve without underflow.
  extremes <- tibble::tribble(
      ~id, ~species, ~heads, ~tag,
      1L,  "Sheep",  1e-12,  "tiny",
      2L,  "Cattle", 1e12,   "huge"
    )
  out_ext <- whep::calculate_cohorts_systems(extremes)
  testthat::expect_true(all(is.finite(out_ext$cohort_heads)))
  ext_sums <- out_ext |>
    dplyr::summarise(
      tot = sum(.data$cohort_heads),
      .by = c("id", "tag", "heads")
    ) |>
    dplyr::arrange(.data$id)
  testthat::expect_equal(ext_sums$tot, extremes$heads, tolerance = 1e-10)
  testthat::expect_identical(ext_sums$tag, c("tiny", "huge"))

  # 5) Pre-existing method_milk_yield is preserved on non-routed species.
  pre_my <- tibble::tribble(
      ~species, ~heads, ~milk_yield_kg_day, ~method_milk_yield,
      "Pigs",   100,    1.5,                "custom_src",
      "Camels", 50,     2.0,                "custom_src",
      "Sheep",  200,    0.5,                "custom_src"
    )
  out_pm <- whep::calculate_cohorts_systems(pre_my)
  testthat::expect_true(all(
    out_pm$method_milk_yield[out_pm$species == "Pigs"] == "custom_src"
  ))
  testthat::expect_identical(
    out_pm$method_milk_yield[out_pm$species == "Camels"],
    "custom_src"
  )
  testthat::expect_setequal(
    out_pm$method_milk_yield[out_pm$species == "Sheep"],
    c("milked_cohort", "not_milked_cohort")
  )

  # 6) Missing columns on data / system_shares and invalid inputs abort.
  testthat::expect_error(
    whep::calculate_cohorts_systems(NULL),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_cohorts_systems(list(species = "Cattle")),
    class = "rlang_error"
  )
  testthat::expect_error(
    whep::calculate_cohorts_systems(c(1, 2)),
    class = "rlang_error"
  )
  valid_herd <- tibble::tibble(species = "Cattle", heads = 100)
  bad_shares <- list(
    tibble::tibble(system = "Dairy", system_share = 1),
    tibble::tibble(species_gen = "Cattle", system_share = 1),
    tibble::tibble(species_gen = "Cattle", system = "Dairy")
  )
  for (bs in bad_shares) {
    testthat::expect_error(
      whep::calculate_cohorts_systems(valid_herd, system_shares = bs),
      class = "rlang_error"
    )
  }
})

# 4. R/livestock_uncertainty.R & Monte Carlo propagation invariants ------------

testthat::test_that("calculate_uncertainty_bounds() keeps exact bounds", {
  # 1) Reference table invariants.
  ur <- whep::uncertainty_ranges
  testthat::expect_gt(nrow(ur), 0L)
  testthat::expect_false(anyDuplicated(ur$parameter) > 0L)
  testthat::expect_true(all(
    is.finite(ur$lower_mult) &
      is.finite(ur$upper_mult) &
      ur$lower_mult > 0 &
      ur$lower_mult < 1 &
      ur$upper_mult > 1
  ))

  # Normal parameters are additively symmetric around 1; lognormal EF_N2O is
  # multiplicatively symmetric (lower * upper == 1) and right-skewed.
  norm_ur <- ur[ur$distribution == "normal", , drop = FALSE]
  testthat::expect_equal(
    norm_ur$upper_mult - 1,
    1 - norm_ur$lower_mult,
    tolerance = 1e-12
  )
  ln_ur <- ur[ur$distribution == "lognormal", , drop = FALSE]
  testthat::expect_equal(
    ln_ur$lower_mult * ln_ur$upper_mult,
    rep(1, nrow(ln_ur)),
    tolerance = 1e-12
  )
  testthat::expect_true(all((ln_ur$upper_mult - 1) > (1 - ln_ur$lower_mult)))

  # 2) Exact bound ratios, ordering (0 <= lower <= central <= upper), and
  #    relative width ordering (EF_N2O > MCF > Ym) across all 9 columns.
  all9 <- tibble::tibble(
    enteric_ch4_tier1 = c(100, 0),
    enteric_ch4_tier2 = c(100, 0),
    manure_ch4_tier1 = c(100, 0),
    manure_ch4_tier2 = c(100, 0),
    manure_n2o_direct = c(100, 0),
    manure_n2o_indirect = c(100, 0),
    manure_n2o_direct_pasture = c(100, 0),
    manure_n2o_indirect_pasture = c(100, 0),
    manure_n2o_total = c(100, 0)
  )
  out <- whep::calculate_uncertainty_bounds(all9)

  for (col in names(all9)) {
    lo <- out[[paste0(col, "_lower")]]
    hi <- out[[paste0(col, "_upper")]]
    # Positive row: 0 < lower < central < upper.
    testthat::expect_gt(lo[[1L]], 0)
    testthat::expect_lt(lo[[1L]], 100)
    testthat::expect_gt(hi[[1L]], 100)
    # Zero row: exact zero lower, zero upper, zero spread.
    testthat::expect_identical(lo[[2L]], 0)
    testthat::expect_identical(hi[[2L]], 0)
    testthat::expect_identical(hi[[2L]] - lo[[2L]], 0)
  }

  w_ym <- (out$enteric_ch4_tier2_upper[[1L]] -
    out$enteric_ch4_tier2_lower[[1L]]) /
    100
  w_mcf <- (out$manure_ch4_tier2_upper[[1L]] -
    out$manure_ch4_tier2_lower[[1L]]) /
    100
  w_n2o <- (out$manure_n2o_total_upper[[1L]] -
    out$manure_n2o_total_lower[[1L]]) /
    100
  testthat::expect_equal(c(w_ym, w_mcf, w_n2o), c(0.30, 0.60, 1.50))
  testthat::expect_gt(w_n2o, w_mcf)
  testthat::expect_gt(w_mcf, w_ym)

  # 3) Idempotency: re-applying calculate_uncertainty_bounds() leaves result
  #    identical and creates no nested _lower_lower / _upper_upper columns.
  out2 <- whep::calculate_uncertainty_bounds(out)
  testthat::expect_identical(out2, out)

  # 4) Zero-uncertainty multiplier (lower = upper = 1) yields zero spread, and
  #    widening multipliers strictly increases interval width.
  base_df <- tibble::tibble(enteric_ch4_tier2 = c(50, 200))
  deltas <- c(0, 0.05, 0.15, 0.30, 0.50)
  spreads <- purrr::map_dbl(deltas, \(d) {
    testthat::local_mocked_bindings(
      .get_uncertainty_bounds = function(unc, param) {
        list(lower = 1 - d, upper = 1 + d)
      },
      .package = "whep"
    )
    res <- whep::calculate_uncertainty_bounds(base_df)
    if (d == 0) {
      testthat::expect_identical(
        res$enteric_ch4_tier2_lower,
        res$enteric_ch4_tier2
      )
      testthat::expect_identical(
        res$enteric_ch4_tier2_upper,
        res$enteric_ch4_tier2
      )
    }
    sum(res$enteric_ch4_tier2_upper - res$enteric_ch4_tier2_lower)
  })
  testthat::expect_identical(spreads[[1L]], 0)
  testthat::expect_true(all(diff(spreads) > 0))

  # 5) Unknown parameter aborts cleanly (no hardcoded fallback), while NA rows
  #    do not break lookup of valid parameters.
  unc_na <- tibble::tribble(
      ~parameter,    ~lower_mult, ~upper_mult,
      NA_character_, 0.5,         1.5,
      "Ym",          0.85,        1.15
    )
  testthat::expect_error(
    whep:::.get_uncertainty_bounds(unc_na, "UnknownParam"),
    class = "whep_uncertainty_param_missing"
  )
  testthat::expect_identical(
    whep:::.get_uncertainty_bounds(unc_na, "Ym"),
    list(lower = 0.85, upper = 1.15)
  )

  # 6) Edge cases: plain data.frame conversion, negative values, and
  #    non-data-frame guard on .get_emission_columns().
  plain_df <- as.data.frame(
    tibble::tibble(enteric_ch4_tier2 = c(100, -50, NaN))
  )
  out_plain <- whep::calculate_uncertainty_bounds(plain_df)
  testthat::expect_true(tibble::is_tibble(out_plain))
  testthat::expect_equal(out_plain$enteric_ch4_tier2_lower[[2L]], -50 * 0.85)
  testthat::expect_equal(out_plain$enteric_ch4_tier2_upper[[2L]], -50 * 1.15)
  testthat::expect_true(is.nan(out_plain$enteric_ch4_tier2_lower[[3L]]))
  testthat::expect_error(
    whep:::.get_emission_columns(list(enteric_ch4_tier2 = 1)),
    class = "rlang_error"
  )
})

testthat::test_that("cohorts -> emissions -> bounds scales linearly", {
  herd_1 <- tibble::tribble(
      ~polity_code,    ~species,            ~heads, ~milk_yield_kg_day,
      ~diet_quality,   ~temperature_c,
      "DEU-1990-2025", "Cattle, dairy",     1000,   20,
      "High",          10,
      "DEU-1990-2025", "Cattle, non-dairy", 2000,   0,
      "Medium",        10,
      "ESP-1800-2025", "Sheep",             3000,   0.5,
      "Medium",        15
    )
  k <- 3.5
  herd_k <- dplyr::mutate(herd_1, heads = .data$heads * k)

  pipe_run <- function(h) {
    h |>
      whep::calculate_cohorts_systems() |>
      whep::calculate_livestock_emissions(tier = 2) |>
      whep::calculate_uncertainty_bounds()
  }

  out_1 <- pipe_run(herd_1)
  out_k <- pipe_run(herd_k)

  emis_cols <- c(
    "enteric_ch4_tier2",
    "manure_ch4_tier2",
    "manure_n2o_direct",
    "manure_n2o_indirect",
    "manure_n2o_direct_pasture",
    "manure_n2o_indirect_pasture",
    "manure_n2o_total"
  )
  ur_map <- split(
    whep::uncertainty_ranges[, c("lower_mult", "upper_mult")],
    whep::uncertainty_ranges$parameter
  )
  param_for <- c(
    enteric_ch4_tier2 = "Ym",
    manure_ch4_tier2 = "MCF",
    manure_n2o_direct = "EF_N2O",
    manure_n2o_indirect = "EF_N2O",
    manure_n2o_direct_pasture = "EF_N2O",
    manure_n2o_indirect_pasture = "EF_N2O",
    manure_n2o_total = "EF_N2O"
  )

  for (col in emis_cols) {
    lo_col <- paste0(col, "_lower")
    hi_col <- paste0(col, "_upper")
    testthat::expect_equal(out_k[[col]], out_1[[col]] * k, tolerance = 1e-9)
    testthat::expect_equal(
      out_k[[lo_col]],
      out_1[[lo_col]] * k,
      tolerance = 1e-9
    )
    testthat::expect_equal(
      out_k[[hi_col]],
      out_1[[hi_col]] * k,
      tolerance = 1e-9
    )

    # Aggregated across cohorts, lower/central and upper/central equal exact
    # IPCC multipliers whenever total > 0.
    tot_c <- sum(out_1[[col]], na.rm = TRUE)
    if (tot_c > 0) {
      mults <- ur_map[[param_for[[col]]]]
      testthat::expect_equal(
        sum(out_1[[lo_col]], na.rm = TRUE) / tot_c,
        mults$lower_mult,
        tolerance = 1e-12
      )
      testthat::expect_equal(
        sum(out_1[[hi_col]], na.rm = TRUE) / tot_c,
        mults$upper_mult,
        tolerance = 1e-12
      )
    }
  }
})

testthat::test_that("MC livestock uncertainty obeys CV and seed rules", {
  # Derive realistic offline per-species emission extensions from cohorts +
  # Tier-2 emissions, then propagate uncertainty via propagate_fp_uncertainty.
  herd <- tibble::tribble(
      ~polity_code,    ~species,            ~heads, ~milk_yield_kg_day,
      ~diet_quality,   ~temperature_c,
      "DEU-1990-2025", "Cattle, dairy",     1000,   20,
      "High",          10,
      "ESP-1800-2025", "Sheep",             3000,   0.5,
      "Medium",        15,
      "IND-1949-2025", "Buffalo",           800,    5.0,
      "Low",           25
    )
  sp_emis <- herd |>
    whep::calculate_cohorts_systems() |>
    whep::calculate_livestock_emissions(tier = 2) |>
    dplyr::summarise(
      ch4 = sum(.data$enteric_ch4_tier2, na.rm = TRUE),
      .by = c("polity_code", "species")
    ) |>
    dplyr::arrange(.data$polity_code, .data$species)

  ext_base <- sp_emis$ch4
  testthat::expect_true(all(ext_base > 0))

  run_liv_fp <- function(ext) {
    tibble::tibble(
      polity_code = sp_emis$polity_code,
      species = sp_emis$species,
      value = ext
    )
  }

  # 1) Zero CV -> zero spread (sd = 0, cv = 0, quantiles == base).
  mc_zero <- whep::propagate_fp_uncertainty(
    run_liv_fp,
    extensions = ext_base,
    cov = 0,
    options = list(
      n = 50L,
      probs = c(0.05, 0.50, 0.95),
      by = c("polity_code", "species"),
      seed = 42L
    )
  ) |>
    dplyr::arrange(.data$polity_code, .data$species)
  testthat::expect_equal(mc_zero$mean, ext_base, tolerance = 1e-12)
  testthat::expect_equal(mc_zero$sd, rep(0, 3L), tolerance = 1e-12)
  testthat::expect_equal(mc_zero$cv, rep(0, 3L), tolerance = 1e-12)
  testthat::expect_equal(mc_zero$q_low, ext_base, tolerance = 1e-12)
  testthat::expect_equal(mc_zero$q_med, ext_base, tolerance = 1e-12)
  testthat::expect_equal(mc_zero$q_high, ext_base, tolerance = 1e-12)

  # 2) Seed determinism, seed sensitivity, and caller .Random.seed isolation.
  set.seed(777L)
  seed_before <- .Random.seed
  mc_a <- whep::propagate_fp_uncertainty(
    run_liv_fp,
    extensions = ext_base,
    cov = 0.15,
    options = list(
      n = 300L,
      probs = c(0.05, 0.50, 0.95),
      by = c("polity_code", "species"),
      seed = 123L
    )
  ) |>
    dplyr::arrange(.data$polity_code, .data$species)
  testthat::expect_identical(.Random.seed, seed_before)

  mc_b <- whep::propagate_fp_uncertainty(
    run_liv_fp,
    extensions = ext_base,
    cov = 0.15,
    options = list(
      n = 300L,
      probs = c(0.05, 0.50, 0.95),
      by = c("polity_code", "species"),
      seed = 123L
    )
  ) |>
    dplyr::arrange(.data$polity_code, .data$species)
  testthat::expect_identical(mc_a, mc_b)

  mc_diff <- whep::propagate_fp_uncertainty(
    run_liv_fp,
    extensions = ext_base,
    cov = 0.15,
    options = list(
      n = 300L,
      probs = c(0.05, 0.50, 0.95),
      by = c("polity_code", "species"),
      seed = 999L
    )
  ) |>
    dplyr::arrange(.data$polity_code, .data$species)
  testthat::expect_false(identical(mc_a$q_med, mc_diff$q_med))

  # 3) Quantile ordering: 0 <= p05 <= median <= p95 and strict width > 0.
  testthat::expect_true(all(mc_a$q_low >= 0))
  testthat::expect_true(all(mc_a$q_low <= mc_a$q_med))
  testthat::expect_true(all(mc_a$q_med <= mc_a$q_high))
  testthat::expect_true(all(mc_a$q_high > mc_a$q_low))

  # 4) Monotonicity of spread (sd, cv, quantile width) with input CV.
  cvs <- c(0, 0.05, 0.15, 0.35)
  runs <- purrr::map(cvs, \(cv_val) {
    whep::propagate_fp_uncertainty(
      run_liv_fp,
      extensions = ext_base,
      cov = cv_val,
      options = list(
        n = 400L,
        probs = c(0.05, 0.50, 0.95),
        by = c("polity_code", "species"),
        seed = 2026L
      )
    ) |>
      dplyr::arrange(.data$polity_code, .data$species)
  })
  for (j in seq_len(length(cvs) - 1L)) {
    lo_r <- runs[[j]]
    hi_r <- runs[[j + 1L]]
    testthat::expect_true(all(hi_r$sd > lo_r$sd))
    testthat::expect_true(all(hi_r$cv > lo_r$cv))
    testthat::expect_true(all(
      (hi_r$q_high - hi_r$q_low) > (lo_r$q_high - lo_r$q_low)
    ))
  }

  # 5) Homogeneity in base extension scale k: mean/sd/quantiles scale by k
  #    while cv stays invariant.
  k <- 4
  mc_scaled <- whep::propagate_fp_uncertainty(
    run_liv_fp,
    extensions = ext_base * k,
    cov = 0.15,
    options = list(
      n = 300L,
      probs = c(0.05, 0.50, 0.95),
      by = c("polity_code", "species"),
      seed = 123L
    )
  ) |>
    dplyr::arrange(.data$polity_code, .data$species)
  testthat::expect_equal(mc_scaled$mean, mc_a$mean * k, tolerance = 1e-10)
  testthat::expect_equal(mc_scaled$sd, mc_a$sd * k, tolerance = 1e-10)
  testthat::expect_equal(mc_scaled$q_low, mc_a$q_low * k, tolerance = 1e-10)
  testthat::expect_equal(mc_scaled$q_med, mc_a$q_med * k, tolerance = 1e-10)
  testthat::expect_equal(mc_scaled$q_high, mc_a$q_high * k, tolerance = 1e-10)
  testthat::expect_equal(mc_scaled$cv, mc_a$cv, tolerance = 1e-12)

  # 6) Quadrature CV aggregation (combine_cov) invariants & negative guard.
  testthat::expect_equal(whep::combine_cov(c(0, 0.3), c(0, 0.4)), c(0, 0.5))
  testthat::expect_error(
    whep::combine_cov(c(-0.1, 0.2), c(0.1, 0.2)),
    class = "rlang_error"
  )
})
